# NCBI answers through the exported functions. PMIDs and PMCIDs use the fake
# services in helper-fake_services.R; the accession tests answer with bodies
# captured from E-utilities on 2026-12-06.


testthat::test_that(
  "NCBI metadata fills the doi, pmid and pmcid columns (B1)",
  {
    local_fake_services()

    out <- id_metadata(
      c("23193287", "PMC3531190", "1"),
      provider = "ncbi",
      quiet = TRUE
    )

    testthat::expect_identical(out$provider, rep("ncbi", 3L))
    testthat::expect_identical(
      out$doi,
      c(
        "10.1093/nar/gks1195",
        "10.1093/nar/gks1195",
        "10.1016/0006-2944(75)90147-7"
      )
    )
    testthat::expect_identical(out$pmid, c("23193287", "23193287", "1"))
    testthat::expect_identical(out$pmcid, c("PMC3531190", "PMC3531190", NA))
  }
)


testthat::test_that(
  "NCBI links a PMID that is not in PMC to its DOI, like id_convert() (B6)",
  {
    calls <- local_fake_services()

    links <- id_links(c("1", "23193287"), quiet = TRUE)

    testthat::expect_identical(links$query, c("1", "23193287", "23193287"))
    testthat::expect_identical(
      links$linked_id,
      c("10.1016/0006-2944(75)90147-7", "PMC3531190", "10.1093/nar/gks1195")
    )
    testthat::expect_identical(unique(links$provider), "ncbi")
    testthat::expect_identical(
      id_convert(c("1", "23193287"), to = "doi", quiet = TRUE),
      links$linked_id[links$linked_type == "doi"]
    )
    testthat::expect_false(any(grepl("europepmc", calls$urls, fixed = TRUE)))
  }
)


testthat::test_that(
  "the PMC ID Converter is asked at its new address (B19)",
  {
    calls <- local_fake_services()

    # The service gives PMIDs as JSON numbers.
    testthat::expect_identical(
      id_convert(c("PMC6784763", "PMC3531190"), to = "pmid", quiet = TRUE),
      c("31469695", "23193287")
    )
    testthat::expect_identical(
      calls$urls,
      paste0(
        "https://pmc.ncbi.nlm.nih.gov/tools/idconv/api/v1/articles/",
        "?format=json&ids=PMC6784763%2CPMC3531190&tool=scholidonline"
      )
    )
  }
)


# Answers E-utilities requests: ESummary with an accession gets the "Invalid
# uid" answer NCBI gives, and ESearch gets `esearch` (a body, or NULL for a
# 503).
local_accession_responses <- function(
    esearch,
    env = parent.frame()
) {
  local_no_throttle(env = env)

  httr2::local_mocked_responses(
    function(req) {
      query <- httr2::url_parse(req$url)$query

      if (grepl("esearch\\.fcgi", req$url)) {
        if (is.null(esearch)) {
          return(httr2::response(status_code = 503L))
        }

        return(httr2::response_json(body = esearch))
      }

      httr2::response_json(
        body = list(
          header = list(type = "esummary", version = "0.3"),
          error = paste0("Invalid uid ", query$id, " at position= 0"),
          result = list(uids = list())
        )
      )
    },
    env = env
  )
}


testthat::test_that(
  "an accession is unknown, not missing, when ESearch fails (B4)",
  {
    accessions <- c(
      "PRJNA257197",
      "SRR390728",
      "GSE2034",
      "GCF_000001405.40"
    )

    local_accession_responses(esearch = NULL)

    testthat::expect_identical(
      id_exists(accessions, quiet = TRUE),
      rep(NA, 4L)
    )

    local_accession_responses(
      esearch = list(
        esearchresult = list(count = "0", retmax = "0", idlist = list())
      )
    )

    testthat::expect_identical(
      id_exists(accessions, quiet = TRUE),
      rep(FALSE, 4L)
    )
  }
)


testthat::test_that(
  "RefSeq records match by their exact field names (B18)",
  {
    local_no_throttle()

    record <- list(
      uid = "1808862652",
      caption = "NM_000546",
      title = paste(
        "Homo sapiens tumor protein p53 (TP53), transcript variant 1,",
        "mRNA"
      ),
      accessionversion = "NM_000546.6"
    )

    respond_with <- function(record) {
      httr2::local_mocked_responses(
        function(req) {
          httr2::response_json(
            body = list(
              header = list(type = "esummary", version = "0.3"),
              result = list(uids = list("1808862652"), `1808862652` = record)
            )
          )
        },
        env = parent.frame()
      )
    }

    respond_with(record)
    testthat::expect_true(id_exists("NM_000546.6", quiet = TRUE))

    # A second field starting with "accession" made `rec$accession` match
    # nothing.
    respond_with(c(record, list(accessiontype = "mRNA")))
    testthat::expect_true(id_exists("NM_000546.6", quiet = TRUE))
  }
)
