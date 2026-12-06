testthat::test_that(
  ".convert_pmid_to_doi() dispatches explicit providers",
  {
    testthat::local_mocked_bindings(
      .convert_pmid_to_doi_ncbi = function(x, ..., quiet = FALSE) {
        testthat::expect_identical(x, "31469695")
        testthat::expect_identical(quiet, TRUE)
        "10.1/ncbi"
      },
      .convert_pmid_to_doi_epmc = function(x, ..., quiet = FALSE) {
        testthat::expect_identical(x, "31469695")
        testthat::expect_identical(quiet, TRUE)
        "10.1/epmc"
      }
    )
    
    testthat::expect_identical(
      .convert_pmid_to_doi(
        x = "31469695",
        from = "pmid",
        to = "doi",
        provider = "ncbi",
        quiet = TRUE
      ),
      "10.1/ncbi"
    )
    
    testthat::expect_identical(
      .convert_pmid_to_doi(
        x = "31469695",
        from = "pmid",
        to = "doi",
        provider = "epmc",
        quiet = TRUE
      ),
      "10.1/epmc"
    )
  }
)

testthat::test_that(
  "batch conversion dispatchers reject non-character input",
  {
    testthat::expect_error(
      .convert_pmid_to_doi_batch(
        x = 1,
        from = "pmid",
        to = "doi",
        provider = "ncbi",
        quiet = TRUE
      ),
      "`x` must be a character vector.",
      fixed = TRUE
    )
    
    testthat::expect_error(
      .convert_doi_to_pmid_batch(
        x = 1,
        from = "doi",
        to = "pmid",
        provider = "ncbi",
        quiet = TRUE
      ),
      "`x` must be a character vector.",
      fixed = TRUE
    )
    
    testthat::expect_error(
      .convert_pmid_to_pmcid_batch(
        x = 1,
        from = "pmid",
        to = "pmcid",
        provider = "ncbi",
        quiet = TRUE
      ),
      "`x` must be a character vector.",
      fixed = TRUE
    )
    
    testthat::expect_error(
      .convert_pmcid_to_pmid_batch(
        x = 1,
        from = "pmcid",
        to = "pmid",
        provider = "ncbi",
        quiet = TRUE
      ),
      "`x` must be a character vector.",
      fixed = TRUE
    )
    
    testthat::expect_error(
      .convert_pmcid_to_doi_batch(
        x = 1,
        from = "pmcid",
        to = "doi",
        provider = "ncbi",
        quiet = TRUE
      ),
      "`x` must be a character vector.",
      fixed = TRUE
    )
    
    testthat::expect_error(
      .convert_doi_to_pmcid_batch(
        x = 1,
        from = "doi",
        to = "pmcid",
        provider = "ncbi",
        quiet = TRUE
      ),
      "`x` must be a character vector.",
      fixed = TRUE
    )
  }
)

testthat::test_that(
  "batch conversion dispatchers return NULL for unsupported explicit provider",
  {
    testthat::expect_null(
      .convert_pmid_to_doi_batch(
        x = "1",
        from = "pmid",
        to = "doi",
        provider = "epmc",
        quiet = TRUE
      )
    )
    
    testthat::expect_null(
      .convert_doi_to_pmid_batch(
        x = "10.1/a",
        from = "doi",
        to = "pmid",
        provider = "epmc",
        quiet = TRUE
      )
    )
    
    testthat::expect_null(
      .convert_pmid_to_pmcid_batch(
        x = "1",
        from = "pmid",
        to = "pmcid",
        provider = "epmc",
        quiet = TRUE
      )
    )
    
    testthat::expect_null(
      .convert_pmcid_to_pmid_batch(
        x = "PMC1",
        from = "pmcid",
        to = "pmid",
        provider = "epmc",
        quiet = TRUE
      )
    )
    
    testthat::expect_null(
      .convert_pmcid_to_doi_batch(
        x = "PMC1",
        from = "pmcid",
        to = "doi",
        provider = "epmc",
        quiet = TRUE
      )
    )
    
    testthat::expect_null(
      .convert_doi_to_pmcid_batch(
        x = "10.1/a",
        from = "doi",
        to = "pmcid",
        provider = "epmc",
        quiet = TRUE
      )
    )
  }
)
