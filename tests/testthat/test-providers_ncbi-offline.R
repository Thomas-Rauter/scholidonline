# The scalar NCBI providers, which the registry names, give their batch
# provider's answer for one identifier. The batch providers are tested in
# test-provider_ncbi_*_batch-offline.R; these tests use the fake services in
# helper-fake_services.R.


testthat::test_that(
  "scalar NCBI existence checks answer for one identifier",
  {
    local_fake_services()

    testthat::expect_true(.exists_pmid_ncbi("23193287", quiet = TRUE))
    testthat::expect_true(.exists_pmid_ncbi("1", quiet = TRUE))
    testthat::expect_false(.exists_pmid_ncbi("99999999", quiet = TRUE))
    testthat::expect_true(.exists_pmcid_ncbi("PMC3531190", quiet = TRUE))
    testthat::expect_false(.exists_pmcid_ncbi("PMC999999999", quiet = TRUE))
  }
)


testthat::test_that(
  "scalar NCBI metadata has no row for a PMID that doesn't exist (B5)",
  {
    local_fake_services()

    out <- .meta_pmid_ncbi("99999999", quiet = TRUE)

    testthat::expect_s3_class(out, "data.frame")
    testthat::expect_identical(nrow(out), 0L)
    testthat::expect_identical(
      nrow(.meta_pmcid_ncbi("PMC999999999", quiet = TRUE)),
      0L
    )
  }
)


testthat::test_that(
  "scalar NCBI metadata fills the DOI, PMID and PMCID columns (B1)",
  {
    local_fake_services()

    testthat::expect_identical(
      .meta_pmid_ncbi("23193287", quiet = TRUE),
      data.frame(
        title = "GenBank.",
        year = 2013L,
        container = "Nucleic Acids Res",
        doi = "10.1093/nar/gks1195",
        pmid = "23193287",
        pmcid = "PMC3531190",
        url = "https://pubmed.ncbi.nlm.nih.gov/23193287/",
        provider = "ncbi",
        stringsAsFactors = FALSE
      )
    )
    testthat::expect_identical(
      .meta_pmcid_ncbi("PMC3531190", quiet = TRUE),
      data.frame(
        title = "GenBank.",
        year = 2013L,
        container = "Nucleic Acids Res",
        doi = "10.1093/nar/gks1195",
        pmid = "23193287",
        pmcid = "PMC3531190",
        url = "https://www.ncbi.nlm.nih.gov/pmc/articles/PMC3531190/",
        provider = "ncbi",
        stringsAsFactors = FALSE
      )
    )
  }
)


testthat::test_that(
  "scalar NCBI links have no self-link and no row without links (B6)",
  {
    local_fake_services()

    testthat::expect_identical(
      .links_pmid_ncbi("1", quiet = TRUE),
      data.frame(
        linked_type = "doi",
        linked_value = "10.1016/0006-2944(75)90147-7",
        provider = "ncbi",
        stringsAsFactors = FALSE
      )
    )
    testthat::expect_identical(
      .links_pmcid_ncbi("PMC3531190", quiet = TRUE),
      data.frame(
        linked_type = c("pmid", "doi"),
        linked_value = c("23193287", "10.1093/nar/gks1195"),
        provider = "ncbi",
        stringsAsFactors = FALSE
      )
    )
    testthat::expect_identical(
      nrow(.links_pmid_ncbi("99999999", quiet = TRUE)),
      0L
    )
  }
)


testthat::test_that(
  "scalar NCBI conversions answer for one identifier",
  {
    local_fake_services()

    convert <- function(fun, x) fun(x, quiet = TRUE)

    testthat::expect_identical(
      c(
        convert(.convert_pmid_to_doi_ncbi, "1"),
        convert(.convert_doi_to_pmid_ncbi, "10.1093/NAR/GKS1195"),
        convert(.convert_pmcid_to_pmid_ncbi, "PMC6784763"),
        convert(.convert_pmcid_to_doi_ncbi, "PMC6784763"),
        convert(.convert_pmid_to_pmcid_ncbi, "23193287"),
        convert(.convert_doi_to_pmcid_ncbi, "10.1093/nar/gks1195")
      ),
      c(
        "10.1016/0006-2944(75)90147-7",
        "23193287",
        "31469695",
        "10.1097/EDE.0000000000001091",
        "PMC3531190",
        "PMC3531190"
      )
    )
    testthat::expect_identical(
      c(
        convert(.convert_pmid_to_doi_ncbi, "99999999"),
        convert(.convert_doi_to_pmid_ncbi, "10.1000/missing"),
        convert(.convert_pmid_to_pmcid_ncbi, "1"),
        convert(.convert_doi_to_pmcid_ncbi, "10.1000/missing")
      ),
      rep(NA_character_, 4L)
    )
  }
)
