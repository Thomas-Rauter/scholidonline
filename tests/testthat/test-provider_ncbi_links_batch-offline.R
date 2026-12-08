# .links_pmid_ncbi_batch() reads PubMed ESummary records and
# .links_pmcid_ncbi_batch() the PMC ID Converter. The parsing tests use the
# fake services in helper-fake_services.R.


links_batch_functions <- list(
  pmid = .links_pmid_ncbi_batch,
  pmcid = .links_pmcid_ncbi_batch
)


testthat::test_that(
  "the NCBI link batch providers reject bad arguments",
  {
    for (fun in links_batch_functions) {
      testthat::expect_error(
        fun(x = "31469695", unused = TRUE, quiet = TRUE)
      )
      testthat::expect_error(
        fun(x = 31469695, quiet = TRUE),
        "`x` must be a character vector.",
        fixed = TRUE
      )
    }
  }
)


testthat::test_that(
  "the NCBI link batch providers give no rows without an answer",
  {
    responses <- list(
      "no valid input" = NULL,
      "request failure" = list(
        .scholidonline_req_perform_safe = function(req) NULL
      ),
      "HTTP error" = list(
        .scholidonline_req_perform_safe = function(req) "response",
        .scholidonline_resp_status = function(resp) 500L
      ),
      "JSON parse failure" = list(
        .scholidonline_req_perform_safe = function(req) "response",
        .scholidonline_resp_status = function(resp) 200L,
        .scholidonline_resp_body_json = function(resp, ...) {
          stop("bad json", call. = FALSE)
        }
      ),
      "empty answer" = list(
        .scholidonline_req_perform_safe = function(req) "response",
        .scholidonline_resp_status = function(resp) 200L,
        .scholidonline_resp_body_json = function(resp, ...) {
          list(records = list(), result = list(uids = list()))
        }
      )
    )

    rows <- function(bindings, type) {
      x <- if (identical(type, "pmcid")) "PMC6784763" else "31469695"

      if (is.null(bindings)) {
        x <- c(NA_character_, "")
      } else {
        do.call(
          testthat::local_mocked_bindings,
          c(
            bindings,
            list(.ncbi_rate_limit = function(...) NULL, .env = environment())
          )
        )
      }

      out <- links_batch_functions[[type]](x = x, quiet = TRUE)
      testthat::expect_s3_class(out, "data.frame")
      nrow(out)
    }

    for (case in names(responses)) {
      for (type in names(links_batch_functions)) {
        testthat::expect_identical(
          rows(responses[[case]], type),
          0L,
          info = paste(type, case)
        )
      }
    }
  }
)


testthat::test_that(
  ".links_pmid_ncbi_batch() reads the PMCID and DOI from PubMed (B6)",
  {
    calls <- local_fake_services()

    out <- .links_pmid_ncbi_batch(
      x = c("23193287", "1", "99999999", NA_character_),
      quiet = TRUE
    )

    testthat::expect_identical(
      out,
      data.frame(
        query_id = c("23193287", "23193287", "1"),
        linked_type = c("pmcid", "doi", "doi"),
        linked_value = c(
          "PMC3531190",
          "10.1093/nar/gks1195",
          "10.1016/0006-2944(75)90147-7"
        ),
        provider = "ncbi",
        stringsAsFactors = FALSE
      )
    )
    testthat::expect_identical(
      calls$urls,
      paste0(
        "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esummary.fcgi",
        "?db=pubmed&id=23193287%2C1%2C99999999&retmode=json",
        "&tool=scholidonline"
      )
    )
  }
)


testthat::test_that(
  ".links_pmcid_ncbi_batch() reads the PMID and DOI from the ID Converter",
  {
    calls <- local_fake_services()

    out <- .links_pmcid_ncbi_batch(
      x = c("PMC6784763", "PMC999999999", "PMC3531190"),
      quiet = TRUE
    )

    testthat::expect_identical(
      out,
      data.frame(
        query_id = c("PMC6784763", "PMC6784763", "PMC3531190", "PMC3531190"),
        linked_type = c("pmid", "doi", "pmid", "doi"),
        linked_value = c(
          "31469695",
          "10.1097/EDE.0000000000001091",
          "23193287",
          "10.1093/nar/gks1195"
        ),
        provider = "ncbi",
        stringsAsFactors = FALSE
      )
    )
    testthat::expect_length(calls$urls, 1L)
  }
)
