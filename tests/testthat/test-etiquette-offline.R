# The contact email and the NCBI API key (F4), through the exported
# functions. Which requests carry them is tested for every provider in
# test-http_helpers-offline.R.


# The api_key parameter of each URL, NA where it has none.
ncbi_api_keys <- function(urls) {
  vapply(
    urls,
    function(url) httr2::url_parse(url)$query$api_key %||% NA_character_,
    character(1),
    USE.NAMES = FALSE
  )
}


testthat::test_that(
  "the NCBI API key comes from the option, or else from ENTREZ_KEY",
  {
    old <- Sys.getenv("ENTREZ_KEY", unset = NA)
    on.exit(
      if (is.na(old)) {
        Sys.unsetenv("ENTREZ_KEY")
      } else {
        Sys.setenv(ENTREZ_KEY = old)
      },
      add = TRUE
    )
    Sys.setenv(ENTREZ_KEY = "ENVKEY")

    calls <- local_fake_services()
    lookup <- function() {
      id_exists(c("23193287", "PMC3531190"), quiet = TRUE)
    }

    rlang::local_options(scholidonline.ncbi.api_key = NULL)
    testthat::expect_identical(lookup(), c(TRUE, TRUE))

    rlang::local_options(scholidonline.ncbi.api_key = "OPTIONKEY")
    testthat::expect_identical(lookup(), c(TRUE, TRUE))

    # An empty option sends no key, even with ENTREZ_KEY set.
    rlang::local_options(scholidonline.ncbi.api_key = "")
    testthat::expect_identical(lookup(), c(TRUE, TRUE))

    # Each call asks E-utilities for the PMID and the PMC ID Converter for
    # the PMCID, which gets no key.
    testthat::expect_identical(
      ncbi_api_keys(calls$urls),
      c("ENVKEY", NA, "OPTIONKEY", NA, NA, NA)
    )
    testthat::expect_identical(
      startsWith(calls$urls, "https://eutils.ncbi.nlm.nih.gov/"),
      rep(c(TRUE, FALSE), 3L)
    )
  }
)


testthat::test_that(
  "an NCBI API key shortens the NCBI throttle to 0.11 seconds",
  {
    rlang::local_options(scholidonline.ncbi.api_key = "")
    testthat::expect_identical(
      .scholidonline_rate_limit_service_config("ncbi")$default_interval,
      0.34
    )

    rlang::local_options(scholidonline.ncbi.api_key = "KEY")
    testthat::expect_identical(
      .scholidonline_rate_limit_service_config("ncbi")$default_interval,
      0.11
    )
  }
)


testthat::test_that(
  "a rejected NCBI API key gives NA and a warning that names its source",
  {
    local_no_throttle()
    local_no_contact()
    # What E-utilities answered to an invalid key on 2026-12-08.
    httr2::local_mocked_responses(
      function(req) {
        httr2::response(
          status_code = 400L,
          headers = list(`Content-Type` = "application/json"),
          body = charToRaw(
            paste0(
              "{\"error\":\"API key invalid\",\"api-key\":\"BADKEY\",",
              "\"type\":\"invalid\",\"status\":\"unknown\"}"
            )
          )
        )
      }
    )

    rlang::local_options(scholidonline.ncbi.api_key = "BADKEY")
    testthat::expect_warning(
      out <- id_exists("23193287", provider = "ncbi"),
      paste(
        "NCBI request returned HTTP 400. Check the NCBI API key, which comes",
        "from `options(scholidonline.ncbi.api_key)` or else the `ENTREZ_KEY`",
        "environment variable."
      ),
      fixed = TRUE
    )
    testthat::expect_identical(out, NA)

    rlang::local_options(scholidonline.ncbi.api_key = "")
    testthat::expect_warning(
      out <- id_exists("23193287", provider = "ncbi"),
      "^NCBI request returned HTTP 400\\.$"
    )
    testthat::expect_identical(out, NA)
  }
)


testthat::test_that(
  "a contact option that is not a single string is an error",
  {
    calls <- local_fake_services()

    rlang::local_options(scholidonline.email = c("a@b.org", "c@d.org"))
    testthat::expect_error(
      id_exists("23193287", provider = "ncbi"),
      "`options(scholidonline.email)` must be a single string.",
      fixed = TRUE
    )

    rlang::local_options(
      scholidonline.email = NULL,
      scholidonline.ncbi.api_key = 123
    )
    testthat::expect_error(
      id_exists("23193287", provider = "ncbi"),
      "`options(scholidonline.ncbi.api_key)` must be a single string.",
      fixed = TRUE
    )

    # NA sends no email and no key, as "" does.
    rlang::local_options(
      scholidonline.email = NA,
      scholidonline.ncbi.api_key = NA
    )
    testthat::expect_true(id_exists("23193287", provider = "ncbi"))
    testthat::expect_identical(
      calls$urls,
      paste0(
        "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esummary.fcgi",
        "?db=pubmed&id=23193287&retmode=json&tool=scholidonline"
      )
    )
  }
)
