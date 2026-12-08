# tests/testthat/test-id_convert-ncbi-batch-online.R

testthat::test_that("id_convert checks PMID to PMCID vectors with NCBI", {
  skip_if_no_internet_for_live_tests()
  
  out <- id_convert(
    c("31469695", "999999999", NA_character_),
    from = "pmid",
    to = "pmcid",
    provider = "ncbi",
    quiet = TRUE
  )
  
  testthat::expect_identical(
    out,
    c("PMC6784763", NA_character_, NA_character_)
  )
})

testthat::test_that("id_convert checks PMCID to PMID vectors with NCBI", {
  skip_if_no_internet_for_live_tests()
  
  out <- id_convert(
    c("PMC6784763", "PMC999999999", NA_character_),
    from = "pmcid",
    to = "pmid",
    provider = "ncbi",
    quiet = TRUE
  )
  
  testthat::expect_identical(
    out,
    c("31469695", NA_character_, NA_character_)
  )
})

testthat::test_that("id_convert checks PMCID to DOI vectors with NCBI", {
  skip_if_no_internet_for_live_tests()
  
  out <- id_convert(
    c("PMC6784763", "PMC999999999", NA_character_),
    from = "pmcid",
    to = "doi",
    provider = "ncbi",
    quiet = TRUE
  )
  
  testthat::expect_identical(
    out,
    c(
      "10.1097/EDE.0000000000001091",
      NA_character_,
      NA_character_
    )
  )
})

testthat::test_that("id_convert checks DOI to PMCID vectors with NCBI", {
  skip_if_no_internet_for_live_tests()
  
  out <- id_convert(
    c(
      "10.1097/EDE.0000000000001091",
      "10.0000/not-real",
      NA_character_
    ),
    from = "doi",
    to = "pmcid",
    provider = "ncbi",
    quiet = TRUE
  )
  
  testthat::expect_identical(
    out,
    c("PMC6784763", NA_character_, NA_character_)
  )
})

testthat::test_that("id_convert batches NCBI conversions with auto provider", {
  skip_if_no_internet_for_live_tests()
  
  out <- id_convert(
    c("31469695", "999999999", NA_character_),
    from = "pmid",
    to = "pmcid",
    provider = "auto",
    quiet = TRUE
  )
  
  testthat::expect_identical(
    out,
    c("PMC6784763", NA_character_, NA_character_)
  )
})


testthat::test_that("id_convert checks PMID to DOI vectors with NCBI", {
  skip_if_no_internet_for_live_tests()
  
  out <- id_convert(
    c("31469695", "999999999", NA_character_),
    from = "pmid",
    to = "doi",
    provider = "ncbi",
    quiet = TRUE
  )
  
  testthat::expect_identical(
    out,
    c(
      "10.1097/EDE.0000000000001091",
      NA_character_,
      NA_character_
    )
  )
})


testthat::test_that("id_convert checks DOI to PMID vectors with NCBI", {
  skip_if_no_internet_for_live_tests()
  
  out <- id_convert(
    c(
      "10.1097/EDE.0000000000001091",
      "10.0000/not-real",
      NA_character_
    ),
    from = "doi",
    to = "pmid",
    provider = "ncbi",
    quiet = TRUE
  )
  
  testthat::expect_identical(
    out,
    c("31469695", NA_character_, NA_character_)
  )
})

testthat::test_that(
  "id_convert() converts NCBI batches larger than one request takes (B3)",
  {
    skip_if_no_internet_for_live_tests()

    # 201 each, one more than a request takes. Checked 2026-12-08: every
    # PMID has a DOI but 31452238, which doesn't exist, and every PMCID
    # has a PMID but PMC6785148.
    pmid <- as.character(31452104:31452304)
    pmcid <- paste0("PMC", 6784974:6785174)
    testthat::expect_gt(length(pmid), .scholidonline_max_ids$ncbi)

    doi <- id_convert(
      pmid,
      from = "pmid",
      to = "doi",
      provider = "ncbi",
      quiet = TRUE
    )

    testthat::expect_identical(is.na(doi), pmid == "31452238")

    # DOI to PMID searches take fewer DOIs per request than the others.
    has_doi <- !is.na(doi)
    testthat::expect_gt(sum(has_doi), .scholidonline_max_ids$ncbi_doi_search)

    testthat::expect_identical(
      id_convert(
        doi[has_doi],
        from = "doi",
        to = "pmid",
        provider = "ncbi",
        quiet = TRUE
      ),
      pmid[has_doi]
    )

    out <- id_convert(
      pmcid,
      from = "pmcid",
      to = "pmid",
      provider = "ncbi",
      quiet = TRUE
    )

    testthat::expect_identical(is.na(out), pmcid == "PMC6785148")
  }
)
