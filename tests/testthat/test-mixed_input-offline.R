# Mixed, repeated and single inputs through the exported functions, against
# the fake services in helper-fake_services.R. Every element must get the
# answer it gets alone, and each type's identifiers must reach their service
# together, once each.


# The same identifiers, each once found and once not, with repeats, a
# missing value and a value that is no identifier.
mixed_ids <- c(
  "31469695", "PMC6784763", "1207.7214", "99999999", "PMC999999999",
  "2101.99999", "23193287", "PMC3531190", "2101.00001", "31469695",
  "PMC6784763", "1207.7214v2", NA, "not an id", "23193287"
)


one_at_a_time <- function(fun, x, ...) {
  out <- lapply(x, fun, ..., quiet = TRUE)

  if (is.data.frame(out[[1]])) {
    out <- do.call(rbind, out)
    rownames(out) <- NULL
    return(out)
  }

  unlist(out)
}


testthat::test_that(
  "id_exists() gives each element of a mixed vector its own answer (B15)",
  {
    local_fake_services()

    mixed <- id_exists(mixed_ids, quiet = TRUE)

    testthat::expect_identical(
      mixed,
      c(
        TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE, TRUE,
        TRUE, TRUE, NA, NA, TRUE
      )
    )
    testthat::expect_identical(mixed, one_at_a_time(id_exists, mixed_ids))
  }
)


testthat::test_that(
  "id_metadata() gives each element of a mixed vector its own row (B15, B5)",
  {
    local_fake_services()

    mixed <- id_metadata(mixed_ids, quiet = TRUE)

    testthat::expect_identical(
      mixed$title[c(1, 4, 7, 8, 12)],
      c(
        fake_articles$title[[1]],
        NA,
        "GenBank.",
        "GenBank.",
        paste(
          "Observation of a new particle in the search for the Standard",
          "Model Higgs boson with the ATLAS detector at the LHC"
        )
      )
    )
    testthat::expect_identical(
      mixed$provider,
      c(
        "ncbi", "ncbi", "arxiv", NA, NA, NA, "ncbi", "ncbi", "arxiv",
        "ncbi", "ncbi", "arxiv", NA, NA, "ncbi"
      )
    )
    testthat::expect_identical(mixed, one_at_a_time(id_metadata, mixed_ids))
  }
)


testthat::test_that(
  "id_links() gives each element of a mixed vector its own rows (B15)",
  {
    local_fake_services()

    mixed <- id_links(mixed_ids, quiet = TRUE)
    rownames(mixed) <- NULL

    testthat::expect_identical(
      unique(mixed$query),
      c(
        "31469695", "PMC6784763", "1207.7214", "23193287", "PMC3531190",
        "1207.7214v2"
      )
    )
    testthat::expect_identical(
      mixed$linked_id[mixed$query == "1207.7214"],
      "10.1016/j.physletb.2012.08.020"
    )
    testthat::expect_identical(mixed, one_at_a_time(id_links, mixed_ids))
  }
)


testthat::test_that(
  "id_convert() gives each element of a mixed vector its own answer (B15)",
  {
    local_fake_services()

    x <- c(
      "31469695", "PMC3531190", "10.1093/nar/gks1195", "99999999",
      "PMC999999999", "10.1000/missing", "10.1097/EDE.0000000000001091",
      "31469695", NA
    )

    for (to in c("doi", "pmid", "pmcid")) {
      mixed <- id_convert(x, to = to, quiet = TRUE)
      testthat::expect_identical(
        mixed,
        one_at_a_time(id_convert, x, to = to),
        info = to
      )
    }

    testthat::expect_identical(
      id_convert(x, to = "pmcid", quiet = TRUE),
      c(
        "PMC6784763", "PMC3531190", "PMC3531190", NA, "PMC999999999", NA,
        "PMC6784763", "PMC6784763", NA
      )
    )
  }
)


testthat::test_that(
  "a mixed vector sends each type to its service in one request (B15)",
  {
    calls <- local_fake_services()

    out <- id_exists(
      c("31469695", "PMC6784763", "23193287", "PMC3531190"),
      quiet = TRUE
    )

    testthat::expect_identical(out, rep(TRUE, 4L))
    testthat::expect_identical(
      calls$urls,
      c(
        paste0(
          "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esummary.fcgi",
          "?db=pubmed&id=31469695%2C23193287&retmode=json",
          "&tool=scholidonline"
        ),
        paste0(
          "https://pmc.ncbi.nlm.nih.gov/tools/idconv/api/v1/articles/",
          "?format=json&ids=PMC6784763%2CPMC3531190&tool=scholidonline"
        )
      )
    )
  }
)


testthat::test_that("repeated identifiers are sent once (F3)", {
  calls <- local_fake_services()

  out <- id_exists(
    c("31469695", "31469695", "23193287", "31469695", "pubmed:23193287"),
    type = "pmid",
    quiet = TRUE
  )

  testthat::expect_identical(out, rep(TRUE, 5L))
  testthat::expect_identical(
    calls$urls,
    paste0(
      "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esummary.fcgi",
      "?db=pubmed&id=31469695%2C23193287&retmode=json&tool=scholidonline"
    )
  )
})


testthat::test_that(
  "id_links() skips auto-detected types without link discovery (B13)",
  {
    local_fake_services()

    out <- id_links(c("31469695", "P12345"), quiet = TRUE)

    testthat::expect_identical(unique(out$query), "31469695")
    testthat::expect_setequal(
      out$linked_id,
      c("PMC6784763", "10.1097/EDE.0000000000001091")
    )
  }
)


testthat::test_that(
  "id_links() still errors for an explicit type without link discovery",
  {
    testthat::expect_error(
      id_links("P12345", type = "uniprot"),
      "Operation `links` not supported for type `uniprot`\\."
    )
  }
)
