testthat::test_that(
  "id_exists (CRAN/offline): checks DOI existence with declared type",
  {
    testthat::local_mocked_bindings(
      .scholidonline_run_unary = function(
        x,
        operation,
        type,
        provider,
        ...,
        quiet
      ) {
        testthat::expect_identical(operation, "exists")
        testthat::expect_identical(type, "doi")
        testthat::expect_identical(provider, "auto")
        testthat::expect_identical(quiet, FALSE)
        list(TRUE)
      },
    .package = "scholidonline"
    )
    
    out <- scholidonline::id_exists(
      x = "10.1000/182",
      type = "doi"
    )
    
    testthat::expect_type(out, "logical")
    testthat::expect_length(out, 1L)
    testthat::expect_identical(out, TRUE)
  }
)


testthat::test_that(
  "id_exists (CRAN/offline): vectorizes over declared type input",
  {
    testthat::local_mocked_bindings(
      .scholidonline_run_unary = function(
        x,
        operation,
        type,
        provider,
        ...,
        quiet
      ) {
        testthat::expect_identical(operation, "exists")
        testthat::expect_identical(type, rep("doi", 2L))
        list(TRUE, FALSE)
      },
    .package = "scholidonline"
    )
    
    out <- scholidonline::id_exists(
      x = c("10.1000/182", "10.9999/nope"),
      type = "doi"
    )
    
    testthat::expect_type(out, "logical")
    testthat::expect_length(out, 2L)
    testthat::expect_identical(out, c(TRUE, FALSE))
  }
)


testthat::test_that(
  "id_exists (CRAN/offline): infers type per element when type is NULL",
  {
    testthat::local_mocked_bindings(
      .scholidonline_run_unary = function(
        x,
        operation,
        type,
        provider,
        ...,
        quiet
      ) {
        testthat::expect_identical(operation, "exists")
        testthat::expect_identical(
          type,
          c("doi", "pmid", "pmcid")
        )
        list(TRUE, TRUE, FALSE)
      },
    .package = "scholidonline"
    )
    
    out <- scholidonline::id_exists(
      x = c(
        "10.1000/182",
        "12345678",
        "PMC12345"
      ),
      type = NULL
    )
    
    testthat::expect_type(out, "logical")
    testthat::expect_identical(out, c(TRUE, TRUE, FALSE))
  }
)


testthat::test_that(
  "id_exists (CRAN/offline): unsupported inferred types yield NA",
  {
    testthat::local_mocked_bindings(
      .scholidonline_run_unary = function(
        x,
        operation,
        type,
        provider,
        ...,
        quiet
      ) {
        testthat::expect_identical(x, c("10.1000/182", "12345678"))
        testthat::expect_identical(type, c("doi", "pmid"))
        list(TRUE, FALSE)
      },
    .package = "scholidonline"
    )
    
    out <- scholidonline::id_exists(
      x = c(
        "10.1000/182",
        "12345678",
        "not-an-id"
      ),
      type = NULL
    )
    
    testthat::expect_type(out, "logical")
    testthat::expect_length(out, 3L)
    testthat::expect_identical(out, c(TRUE, FALSE, NA))
  }
)


testthat::test_that(
  "id_exists (CRAN/offline): NA inputs yield NA outputs",
  {
    testthat::local_mocked_bindings(
      .scholidonline_run_unary = function(
        x,
        operation,
        type,
        provider,
        ...,
        quiet
      ) {
        testthat::expect_identical(x, "10.1000/182")
        testthat::expect_identical(type, "doi")
        list(TRUE)
      },
    .package = "scholidonline"
    )
    
    out <- scholidonline::id_exists(
      x = c(NA, "10.1000/182"),
      type = c("doi")[1]
    )
    
    testthat::expect_type(out, "logical")
    testthat::expect_identical(out, c(NA, TRUE))
  }
)


testthat::test_that(
  "id_exists (CRAN/offline): normalization failures yield NA",
  {
    testthat::local_mocked_bindings(
      .scholidonline_run_unary = function(
        x,
        operation,
        type,
        provider,
        ...,
        quiet
      ) {
        testthat::expect_identical(x, "10.1000/182")
        testthat::expect_identical(type, "doi")
        list(TRUE)
      },
    .package = "scholidonline"
    )
    
    out <- scholidonline::id_exists(
      x = c("10.1000/182", "not-a-doi"),
      type = "doi"
    )
    
    testthat::expect_type(out, "logical")
    testthat::expect_identical(out, c(TRUE, NA))
  }
)


testthat::test_that(
  "id_exists (CRAN/offline): returns all NA when nothing is classifiable",
  {
    testthat::local_mocked_bindings(
      .scholidonline_run_unary = function(...) {
        testthat::fail(
          "Unary engine should not be called when no inputs are usable."
          )
      },
      .package = "scholidonline"
    )
    
    out <- scholidonline::id_exists(
      x = c("not-an-id", NA),
      type = NULL
    )
    
    testthat::expect_type(out, "logical")
    testthat::expect_identical(out, c(NA, NA))
  }
)


testthat::test_that(
  "id_exists (CRAN/offline): passes quiet through to unary engine",
  {
    testthat::local_mocked_bindings(
      .scholidonline_run_unary = function(
        x,
        operation,
        type,
        provider,
        ...,
        quiet
      ) {
        testthat::expect_true(quiet)
        list(TRUE)
      },
    .package = "scholidonline"
    )
    
    out <- scholidonline::id_exists(
      x = "10.1000/182",
      type = "doi",
      quiet = TRUE
    )
    
    testthat::expect_identical(out, TRUE)
  }
)


testthat::test_that(
  "id_exists (CRAN/offline): passes explicit provider through to unary engine",
  {
    testthat::local_mocked_bindings(
      .scholidonline_run_unary = function(
        x,
        operation,
        type,
        provider,
        ...,
        quiet
      ) {
        testthat::expect_identical(provider, "crossref")
        list(TRUE)
      },
    .package = "scholidonline"
    )
    
    out <- scholidonline::id_exists(
      x = "10.1000/182",
      type = "doi",
      provider = "crossref"
    )
    
    testthat::expect_identical(out, TRUE)
  }
)


testthat::test_that(
  "id_exists (CRAN/offline): errors on invalid type",
  {
    testthat::expect_error(
      scholidonline::id_exists(
        x = "10.1000/182",
        type = "notatype"
      ),
      "'arg' should be one of",
      fixed = TRUE
    )
  }
)


testthat::test_that(
  "id_exists (CRAN/offline): errors on invalid quiet",
  {
    testthat::expect_error(
      scholidonline::id_exists(
        x = "10.1000/182",
        type = "doi",
        quiet = NA
      ),
      "quiet",
      ignore.case = TRUE
    )
  }
)


testthat::test_that(
  "id_exists (CRAN/offline): errors on invalid provider before dispatch",
  {
    testthat::expect_error(
      scholidonline::id_exists(
        x = "10.1000/182",
        type = "doi",
        provider = "notaprovider"
      ),
      "'arg' should be one of",
      ignore.case = TRUE
    )
  }
)


# tests/testthat/test-id_exists-arxiv-batch.R

testthat::test_that("id_exists uses arXiv batch helper for vectors", {
  testthat::local_mocked_bindings(
    .exists_arxiv_arxiv_batch = function(x, ..., quiet = FALSE) {
      testthat::expect_identical(
        x,
        c("hep-ex/0307015", "0706.0001", "1234.12345")
      )
      
      c(TRUE, TRUE, FALSE)
    }
  )
  
  testthat::expect_identical(
    id_exists(
      c("hep-ex/0307015", "0706.0001", "1234.12345", NA_character_),
      type = "arxiv",
      quiet = TRUE
    ),
    c(TRUE, TRUE, FALSE, NA)
  )
})

testthat::test_that(
  "id_exists (CRAN/offline): reads resolver URLs and CURIEs",
  {
    seen <- new.env(parent = emptyenv())

    testthat::local_mocked_bindings(
      .scholidonline_run_unary = function(
        x,
        operation,
        type,
        provider,
        ...,
        quiet
      ) {
        seen$x <- c(seen$x, x)
        seen$type <- c(seen$type, type)
        as.list(rep(TRUE, length(x)))
      },
      .package = "scholidonline"
    )

    out <- scholidonline::id_exists(
      x = c(
        "https://pubmed.ncbi.nlm.nih.gov/31452104/",
        "pubmed:31452104",
        "https://pmc.ncbi.nlm.nih.gov/articles/PMC6784763/",
        "https://www.ncbi.nlm.nih.gov/pmc/articles/PMC6784763/",
        "pmc:PMC6784763",
        "openalex:W2741809807"
      )
    )

    testthat::expect_identical(out, rep(TRUE, 6L))
    testthat::expect_identical(
      seen$x,
      c(
        "31452104",
        "31452104",
        "PMC6784763",
        "PMC6784763",
        "PMC6784763",
        "W2741809807"
      )
    )
    testthat::expect_identical(
      seen$type,
      c("pmid", "pmid", "pmcid", "pmcid", "pmcid", "openalex")
    )

    seen$x <- NULL
    seen$type <- NULL

    out <- scholidonline::id_exists(
      x = "10.48550/arXiv.2101.00001",
      type = "arxiv"
    )

    testthat::expect_identical(out, TRUE)
    testthat::expect_identical(seen$x, "2101.00001")
    testthat::expect_identical(seen$type, "arxiv")
  }
)


testthat::test_that(
  "id_exists (CRAN/offline): auto-detects PMIDs that pass the ISSN checksum",
  {
    # scholid 0.2.0 detected these PMIDs as ISSNs, so they gave NA.
    seen <- new.env(parent = emptyenv())

    testthat::local_mocked_bindings(
      .scholidonline_run_unary = function(
        x,
        operation,
        type,
        provider,
        ...,
        quiet
      ) {
        seen$x <- x
        seen$type <- type
        list(TRUE, TRUE)
      },
      .package = "scholidonline"
    )

    out <- scholidonline::id_exists(
      x = c("29456894", "17170141")
    )

    testthat::expect_identical(out, c(TRUE, TRUE))
    testthat::expect_identical(seen$x, c("29456894", "17170141"))
    testthat::expect_identical(seen$type, c("pmid", "pmid"))
  }
)
