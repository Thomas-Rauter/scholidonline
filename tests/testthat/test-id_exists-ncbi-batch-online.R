testthat::test_that("id_exists checks PMID vectors with NCBI", {
  skip_if_no_internet_for_live_tests()
  
  x <- c(
    "31452104",
    "999999999",
    NA_character_
  )
  
  probe <- .exists_pmid_ncbi_batch(
    x,
    quiet = TRUE
  )
  
  skip_if_ncbi_live_unavailable(probe)
  
  testthat::local_mocked_bindings(
    .exists_pmid_ncbi_batch = function(x, ..., quiet = FALSE) {
      probe[seq_along(x)]
    }
  )
  
  out <- id_exists(
    x,
    type = "pmid",
    provider = "ncbi",
    quiet = TRUE
  )
  
  testthat::expect_identical(
    out,
    c(TRUE, FALSE, NA)
  )
})

testthat::test_that("id_exists checks PMCID vectors with NCBI", {
  skip_if_no_internet_for_live_tests()
  
  out <- id_exists(
    c("PMC6784763", "PMC999999999", NA_character_),
    type = "pmcid",
    provider = "ncbi",
    quiet = TRUE
  )
  
  testthat::expect_identical(
    out,
    c(TRUE, FALSE, NA)
  )
})

testthat::test_that(
  "id_exists() answers NCBI batches larger than one request takes (B3)",
  {
    skip_if_no_internet_for_live_tests()

    # 201 each, one more than a request takes. Checked 2026-12-08: all
    # exist but PMID 31452238.
    pmid <- as.character(31452104:31452304)
    pmcid <- paste0("PMC", 6784974:6785174)
    testthat::expect_gt(length(pmid), .scholidonline_max_ids$ncbi)
    testthat::expect_gt(length(pmcid), .scholidonline_max_ids$ncbi)

    testthat::expect_identical(
      id_exists(
        pmid,
        type = "pmid",
        provider = "ncbi",
        quiet = TRUE
      ),
      pmid != "31452238"
    )

    testthat::expect_identical(
      id_exists(
        pmcid,
        type = "pmcid",
        provider = "ncbi",
        quiet = TRUE
      ),
      rep(TRUE, length(pmcid))
    )
  }
)
