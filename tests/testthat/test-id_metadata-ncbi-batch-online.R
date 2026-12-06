testthat::test_that("id_metadata checks PMID vectors with NCBI", {
  skip_if_no_internet_for_live_tests()
  
  out <- id_metadata(
    c("31452104", "999999999", NA_character_),
    type = "pmid",
    provider = "ncbi",
    quiet = TRUE
  )
  
  testthat::expect_identical(
    out$provider,
    c("ncbi", NA_character_, NA_character_)
  )
  
  testthat::expect_true(
    grepl("Molegro Virtual Docker", out$title[[1]])
  )
  
  testthat::expect_identical(
    out$year,
    c(2019L, NA_integer_, NA_integer_)
  )
  
  testthat::expect_identical(
    out$pmid,
    c("31452104", NA_character_, NA_character_)
  )
  
  testthat::expect_identical(
    out$url[[1]],
    "https://pubmed.ncbi.nlm.nih.gov/31452104/"
  )
})


testthat::test_that("id_metadata checks PMCID vectors with NCBI", {
  skip_if_no_internet_for_live_tests()
  
  out <- id_metadata(
    c("PMC6784763", "PMC999999999", NA_character_),
    type = "pmcid",
    provider = "ncbi",
    quiet = TRUE
  )
  
  testthat::expect_identical(
    out$provider,
    c("ncbi", NA_character_, NA_character_)
  )
  
  testthat::expect_true(
    grepl("Talc, Asbestos", out$title[[1]])
  )
  
  testthat::expect_identical(
    out$year,
    c(2019L, NA_integer_, NA_integer_)
  )
  
  testthat::expect_identical(
    out$pmcid,
    c("PMC6784763", NA_character_, NA_character_)
  )
  
  testthat::expect_identical(
    out$url[[1]],
    paste0(
      "https://www.ncbi.nlm.nih.gov/pmc/articles/",
      "PMC6784763/"
    )
  )
})

testthat::test_that("NCBI metadata fills the cross-identifier columns (B1)", {
  skip_if_no_internet_for_live_tests()

  # 31452104 is in PubMed but not in PMC.
  out <- id_metadata(
    c("31469695", "PMC6784763", "31452104"),
    provider = "ncbi",
    quiet = TRUE
  )

  testthat::expect_identical(
    out$doi,
    c(
      "10.1097/EDE.0000000000001091",
      "10.1097/EDE.0000000000001091",
      "10.1007/978-1-4939-9752-7_10"
    )
  )
  testthat::expect_identical(out$pmid, c("31469695", "31469695", "31452104"))
  testthat::expect_identical(out$pmcid, c("PMC6784763", "PMC6784763", NA))
})
