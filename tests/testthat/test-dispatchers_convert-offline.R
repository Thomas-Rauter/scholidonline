mock_scalar_chr_check <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    .scholidonline_check_scalar_chr = function(x) invisible(x),
    .env = env
  )
}

testthat::test_that(
  "explicit provider dispatch works for DOI -> PMID",
  {
    mock_scalar_chr_check()
    
    testthat::local_mocked_bindings(
      .convert_doi_to_pmid_ncbi = function(x, ..., quiet = FALSE) {
        "111"
      },
      .convert_doi_to_pmid_epmc = function(x, ..., quiet = FALSE) {
        "222"
      }
    )
    
    testthat::expect_equal(
      .convert_doi_to_pmid(
        x = "10.1000/xyz",
        from = "doi",
        to = "pmid",
        provider = "ncbi"
      ),
      "111"
    )
    
    testthat::expect_equal(
      .convert_doi_to_pmid(
        x = "10.1000/xyz",
        from = "doi",
        to = "pmid",
        provider = "epmc"
      ),
      "222"
    )
  }
)


testthat::test_that(
  "unknown provider aborts for PMCID -> PMID and DOI -> PMCID",
  {
    mock_scalar_chr_check()
    
    testthat::expect_error(
      .convert_pmcid_to_pmid(
        x = "PMC123",
        from = "pmcid",
        to = "pmid",
        provider = "bogus"
      ),
      "Unknown provider: bogus"
    )
    
    testthat::expect_error(
      .convert_doi_to_pmcid(
        x = "10.1000/xyz",
        from = "doi",
        to = "pmcid",
        provider = "bogus"
      ),
      "Unknown provider: bogus"
    )
  }
)


mock_scalar_chr_check <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    .scholidonline_check_scalar_chr = function(x) invisible(x),
    .env = env
  )
}


testthat::test_that(
  ".convert_pmcid_to_pmid dispatches explicit providers",
  {
    mock_scalar_chr_check()
    
    testthat::local_mocked_bindings(
      .convert_pmcid_to_pmid_ncbi = function(x, ..., quiet = FALSE) {
        "111"
      },
      .convert_pmcid_to_pmid_epmc = function(x, ..., quiet = FALSE) {
        "222"
      }
    )
    
    testthat::expect_equal(
      .convert_pmcid_to_pmid(
        x = "PMC123",
        from = "pmcid",
        to = "pmid",
        provider = "ncbi"
      ),
      "111"
    )
    
    testthat::expect_equal(
      .convert_pmcid_to_pmid(
        x = "PMC123",
        from = "pmcid",
        to = "pmid",
        provider = "epmc"
      ),
      "222"
    )
  }
)


testthat::test_that(
  ".convert_pmcid_to_doi dispatches explicit providers",
  {
    mock_scalar_chr_check()
    
    testthat::local_mocked_bindings(
      .convert_pmcid_to_doi_ncbi = function(x, ..., quiet = FALSE) {
        "10.1000/ncbi"
      },
      .convert_pmcid_to_doi_epmc = function(x, ..., quiet = FALSE) {
        "10.1000/epmc"
      }
    )
    
    testthat::expect_equal(
      .convert_pmcid_to_doi(
        x = "PMC123",
        from = "pmcid",
        to = "doi",
        provider = "ncbi"
      ),
      "10.1000/ncbi"
    )
    
    testthat::expect_equal(
      .convert_pmcid_to_doi(
        x = "PMC123",
        from = "pmcid",
        to = "doi",
        provider = "epmc"
      ),
      "10.1000/epmc"
    )
  }
)


testthat::test_that(
  ".convert_pmid_to_pmcid dispatches explicit providers",
  {
    mock_scalar_chr_check()
    
    testthat::local_mocked_bindings(
      .convert_pmid_to_pmcid_ncbi = function(x, ..., quiet = FALSE) {
        "PMC111"
      },
      .convert_pmid_to_pmcid_epmc = function(x, ..., quiet = FALSE) {
        "PMC222"
      }
    )
    
    testthat::expect_equal(
      .convert_pmid_to_pmcid(
        x = "123",
        from = "pmid",
        to = "pmcid",
        provider = "ncbi"
      ),
      "PMC111"
    )
    
    testthat::expect_equal(
      .convert_pmid_to_pmcid(
        x = "123",
        from = "pmid",
        to = "pmcid",
        provider = "epmc"
      ),
      "PMC222"
    )
  }
)


testthat::test_that(
  ".convert_doi_to_pmcid dispatches explicit providers",
  {
    mock_scalar_chr_check()
    
    testthat::local_mocked_bindings(
      .convert_doi_to_pmcid_ncbi = function(x, ..., quiet = FALSE) {
        "PMC111"
      },
      .convert_doi_to_pmcid_epmc = function(x, ..., quiet = FALSE) {
        "PMC222"
      }
    )
    
    testthat::expect_equal(
      .convert_doi_to_pmcid(
        x = "10.1000/xyz",
        from = "doi",
        to = "pmcid",
        provider = "ncbi"
      ),
      "PMC111"
    )
    
    testthat::expect_equal(
      .convert_doi_to_pmcid(
        x = "10.1000/xyz",
        from = "doi",
        to = "pmcid",
        provider = "epmc"
      ),
      "PMC222"
    )
  }
)


testthat::test_that(
  "all convert dispatchers abort on unknown provider",
  {
    mock_scalar_chr_check()
    
    testthat::expect_error(
      .convert_pmid_to_doi(
        x = "123",
        from = "pmid",
        to = "doi",
        provider = "bogus"
      ),
      "Unknown provider: bogus"
    )
    
    testthat::expect_error(
      .convert_doi_to_pmid(
        x = "10.1000/xyz",
        from = "doi",
        to = "pmid",
        provider = "bogus"
      ),
      "Unknown provider: bogus"
    )
    
    testthat::expect_error(
      .convert_pmcid_to_pmid(
        x = "PMC123",
        from = "pmcid",
        to = "pmid",
        provider = "bogus"
      ),
      "Unknown provider: bogus"
    )
    
    testthat::expect_error(
      .convert_pmcid_to_doi(
        x = "PMC123",
        from = "pmcid",
        to = "doi",
        provider = "bogus"
      ),
      "Unknown provider: bogus"
    )
    
    testthat::expect_error(
      .convert_pmid_to_pmcid(
        x = "123",
        from = "pmid",
        to = "pmcid",
        provider = "bogus"
      ),
      "Unknown provider: bogus"
    )
    
    testthat::expect_error(
      .convert_doi_to_pmcid(
        x = "10.1000/xyz",
        from = "doi",
        to = "pmcid",
        provider = "bogus"
      ),
      "Unknown provider: bogus"
    )
  }
)
