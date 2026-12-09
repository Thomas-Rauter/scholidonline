# provider = "auto" through the exported functions, against the fake services
# in helper-fake_services.R: each identifier goes to the next provider in the
# registry's `auto` list only if the previous one had no answer for it, on
# every path, and only the last provider tried may warn.


testthat::test_that(
  "with NCBI down, auto asks Europe PMC for PMIDs and PMCIDs (B9)",
  {
    calls <- local_fake_services(down = "ncbi")

    # A single identifier and a vector of one type took the batch path,
    # which never fell back.
    testthat::expect_true(id_exists("23193287", quiet = TRUE))
    testthat::expect_identical(
      id_exists(c("23193287", "PMC3531190", "99999999"), quiet = TRUE),
      c(TRUE, TRUE, FALSE)
    )
    testthat::expect_identical(
      id_exists(c("23193287", "31469695"), type = "pmid", quiet = TRUE),
      c(TRUE, TRUE)
    )

    # NCBI got each of its 4 requests twice: the HTTP layer sends a request
    # that gets HTTP 503 once more.
    epmc <- grepl("^https://www\\.ebi\\.ac\\.uk/", calls$urls)
    testthat::expect_identical(sum(!epmc), 8L)
    testthat::expect_identical(sum(epmc), 6L)
  }
)


testthat::test_that(
  "with NCBI down, auto gets metadata, links and conversions from Europe PMC",
  {
    local_fake_services(down = "ncbi")

    meta <- id_metadata(c("23193287", "PMC6784763"), quiet = TRUE)
    testthat::expect_identical(meta$provider, c("epmc", "epmc"))
    testthat::expect_identical(meta$title[[1]], "GenBank.")
    testthat::expect_identical(meta$year, c(2013L, 2019L))

    links <- id_links("PMC3531190", quiet = TRUE)
    testthat::expect_setequal(
      links$linked_id,
      c("23193287", "10.1093/nar/gks1195")
    )
    testthat::expect_identical(unique(links$provider), "epmc")

    testthat::expect_identical(
      id_convert(
        c("23193287", "10.1097/EDE.0000000000001091", "99999999"),
        to = "pmcid",
        quiet = TRUE
      ),
      c("PMC3531190", "PMC6784763", NA)
    )
  }
)


testthat::test_that(
  "auto warns only when the last provider it tries fails too",
  {
    local_fake_services(down = "ncbi")

    testthat::expect_no_warning(
      out <- id_exists(c("23193287", "PMC3531190"), quiet = FALSE)
    )
    testthat::expect_identical(out, c(TRUE, TRUE))

    local_fake_services(down = c("ncbi", "epmc"))

    warnings <- character()
    out <- withCallingHandlers(
      id_exists("23193287", quiet = FALSE),
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )

    testthat::expect_identical(out, NA)
    testthat::expect_length(warnings, 1L)
    testthat::expect_match(warnings, "Europe PMC", fixed = TRUE)

    testthat::expect_no_warning(
      out <- id_exists("23193287", quiet = TRUE)
    )
    testthat::expect_identical(out, NA)
  }
)


testthat::test_that(
  "an identifier the first provider answers isn't sent to the next",
  {
    calls <- local_fake_services()

    testthat::expect_identical(
      id_exists(c("23193287", "99999999"), type = "pmid", quiet = TRUE),
      c(TRUE, FALSE)
    )
    testthat::expect_false(any(grepl("europepmc", calls$urls, fixed = TRUE)))
  }
)


testthat::test_that(
  "DOI metadata falls back to doi.org for DOIs Crossref doesn't have (F2)",
  {
    calls <- local_fake_services()

    testthat::expect_no_warning(
      meta <- id_metadata(
        c("10.1093/nar/gks1195", fake_datacite_doi),
        quiet = FALSE
      )
    )

    testthat::expect_identical(meta$provider, c("crossref", "doi.org"))
    testthat::expect_identical(
      meta$title,
      c("GenBank", "Etat de l'art sur l'application des bandits multi-bras")
    )
    testthat::expect_identical(meta$year, c(2012L, 2021L))
    testthat::expect_identical(
      calls$urls,
      c(
        "https://api.crossref.org/works/10.1093%2Fnar%2Fgks1195",
        "https://api.crossref.org/works/10.48550%2FarXiv.2101.00001",
        "https://doi.org/10.48550%2FarXiv.2101.00001"
      )
    )
  }
)


testthat::test_that("an explicit provider gets no fallback", {
  calls <- local_fake_services(down = "ncbi")

  testthat::expect_identical(
    id_exists("23193287", provider = "ncbi", quiet = TRUE),
    NA
  )
  testthat::expect_false(any(grepl("europepmc", calls$urls, fixed = TRUE)))

  calls <- local_fake_services()

  meta <- id_metadata(fake_datacite_doi, provider = "crossref", quiet = TRUE)

  testthat::expect_identical(meta$provider, NA_character_)
  testthat::expect_identical(
    calls$urls,
    "https://api.crossref.org/works/10.48550%2FarXiv.2101.00001"
  )
})


testthat::test_that(
  "DOI existence asks doi.org alone, as Crossref has only its own DOIs",
  {
    calls <- local_fake_services()

    testthat::expect_identical(
      id_exists(c(fake_datacite_doi, "10.1000/missing"), quiet = TRUE),
      c(TRUE, FALSE)
    )

    calls_down <- local_fake_services(down = "doi.org")

    testthat::expect_identical(
      id_exists(fake_datacite_doi, quiet = TRUE),
      NA
    )

    # Two requests while doi.org was up, and one while it was down, sent
    # twice because it got HTTP 503.
    urls <- c(calls$urls, calls_down$urls)
    testthat::expect_length(urls, 4L)
    testthat::expect_true(all(startsWith(urls, "https://doi.org/")))
  }
)
