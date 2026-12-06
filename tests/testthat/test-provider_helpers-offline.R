http_json_bindings <- function(result = list(ok = TRUE)) {
  calls <- new.env(parent = emptyenv())
  calls$url <- NULL
  calls$service <- NULL
  calls$quiet <- NULL

  list(
    bindings = list(
      .scholidonline_http_json = function(url, service, quiet, ...) {
        calls$url <- url
        calls$service <- service
        calls$quiet <- quiet
        result
      },
      .package = "scholidonline"
    ),
    calls = calls
  )
}


testthat::test_that(
  ".scholidonline_epmc_search() uses defaults and forwards args",
  {
    mock <- http_json_bindings(result = list(hitCount = 1L))
    do.call(testthat::local_mocked_bindings, mock$bindings)

    out <- .scholidonline_epmc_search(
      query = "EXT_ID:123"
    )

    testthat::expect_identical(out, list(hitCount = 1L))
    testthat::expect_identical(
      mock$calls$url,
      paste0(
        "https://www.ebi.ac.uk/europepmc/webservices/rest/search",
        "?query=EXT_ID%3A123&format=json&pageSize=1"
      )
    )
    testthat::expect_identical(mock$calls$service, "epmc")
    testthat::expect_false(mock$calls$quiet)
  }
)


testthat::test_that(
  ".scholidonline_epmc_search() respects pageSize, format, and quiet",
  {
    mock <- http_json_bindings()
    do.call(testthat::local_mocked_bindings, mock$bindings)

    out <- .scholidonline_epmc_search(
      query = "PMID:12345",
      pageSize = 5L,
      format = "xml",
      quiet = TRUE
    )

    testthat::expect_identical(out, list(ok = TRUE))
    testthat::expect_identical(
      mock$calls$url,
      paste0(
        "https://www.ebi.ac.uk/europepmc/webservices/rest/search",
        "?query=PMID%3A12345&format=xml&pageSize=5"
      )
    )
    testthat::expect_true(mock$calls$quiet)
  }
)


testthat::test_that(
  ".scholidonline_pmc_idconv() builds expected request",
  {
    mock <- http_json_bindings(result = list(records = list()))
    do.call(testthat::local_mocked_bindings, mock$bindings)

    out <- .scholidonline_pmc_idconv(
      ids = "PMC12345",
      tool = "scholidonline",
      email = "x@example.org",
      quiet = TRUE
    )

    testthat::expect_identical(out, list(records = list()))
    testthat::expect_identical(
      mock$calls$url,
      paste0(
        "https://pmc.ncbi.nlm.nih.gov/tools/idconv/api/v1/articles/",
        "?format=json&ids=PMC12345&tool=scholidonline",
        "&email=x%40example.org"
      )
    )
    testthat::expect_identical(mock$calls$service, "ncbi")
    testthat::expect_true(mock$calls$quiet)
  }
)


testthat::test_that(
  ".scholidonline_esummary_pubmed() builds expected request",
  {
    mock <- http_json_bindings(result = list(result = list()))
    do.call(testthat::local_mocked_bindings, mock$bindings)

    out <- .scholidonline_esummary_pubmed(
      id = "12345",
      api_key = "abc",
      version = "2.0",
      quiet = FALSE
    )

    testthat::expect_identical(out, list(result = list()))
    testthat::expect_identical(
      mock$calls$url,
      paste0(
        "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esummary.fcgi",
        "?db=pubmed&id=12345&retmode=json&api_key=abc&version=2.0"
      )
    )
    testthat::expect_identical(mock$calls$service, "ncbi")
    testthat::expect_false(mock$calls$quiet)
  }
)
