testthat::test_that(
  ".scholidonline_exists_meta() returns metadata for supported type",
  {
    reg <- list(
      doi = list(
        exists = list(
          providers = c("crossref", "doi.org"),
          default_provider = "crossref"
        )
      )
    )
    
    bindings <- list(
      .scholidonline_match_type = function(x, arg = "x") {
        testthat::expect_identical(arg, "type")
        "doi"
      },
      .scholidonline_registry = function() {
        reg
      },
      .package = "scholidonline"
    )
    do.call(testthat::local_mocked_bindings, bindings)
    
    out <- scholidonline:::.scholidonline_exists_meta(
      type = "doi"
    )
    
    testthat::expect_identical(
      out,
      list(
        providers = c("crossref", "doi.org"),
        default_provider = "crossref"
      )
    )
  }
)


testthat::test_that(
  ".scholidonline_exists_meta() errors when exists is unsupported",
  {
    reg <- list(
      orcid = list(
        exists = NULL
      )
    )
    
    bindings <- list(
      .scholidonline_match_type = function(x, arg = "x") {
        testthat::expect_identical(arg, "type")
        "orcid"
      },
      .scholidonline_registry = function() {
        reg
      },
      .package = "scholidonline"
    )
    do.call(testthat::local_mocked_bindings, bindings)
    
    testthat::expect_error(
      scholidonline:::.scholidonline_exists_meta(
        type = "orcid"
      ),
      "Existence checking is not supported for `orcid`.",
      fixed = TRUE
    )
  }
)


testthat::test_that(
  ".scholidonline_conversion_meta() returns metadata for supported pair",
  {
    reg <- list(
      pmid = list(
        convert = list(
          doi = list(
            providers = c("ncbi", "epmc"),
            default_provider = "ncbi"
          )
        )
      )
    )
    
    seen <- new.env(parent = emptyenv())
    seen$args <- character()
    
    bindings <- list(
      .scholidonline_match_type = function(x, arg = "x") {
        seen$args <- c(seen$args, arg)
        x
      },
      .scholidonline_registry = function() {
        reg
      },
      .package = "scholidonline"
    )
    do.call(testthat::local_mocked_bindings, bindings)
    
    out <- scholidonline:::.scholidonline_conversion_meta(
      from = "pmid",
      to = "doi"
    )
    
    testthat::expect_identical(seen$args, c("from", "to"))
    testthat::expect_identical(
      out,
      list(
        providers = c("ncbi", "epmc"),
        default_provider = "ncbi"
      )
    )
  }
)


testthat::test_that(
  ".scholidonline_conversion_meta() errors for unsupported pair",
  {
    reg <- list(
      pmid = list(
        convert = list(
          doi = NULL
        )
      )
    )
    
    bindings <- list(
      .scholidonline_match_type = function(x, arg = "x") {
        x
      },
      .scholidonline_registry = function() {
        reg
      },
      .package = "scholidonline"
    )
    do.call(testthat::local_mocked_bindings, bindings)
    
    testthat::expect_error(
      scholidonline:::.scholidonline_conversion_meta(
        from = "pmid",
        to = "doi"
      ),
      "Unsupported conversion: pmid -> doi.",
      fixed = TRUE
    )
  }
)


testthat::test_that(
  ".scholidonline_match_type() returns matched type unchanged",
  {
    bindings <- list(
      scholidonline_types = function() {
        c("doi", "pmid", "pmcid")
      },
      .package = "scholidonline"
    )
    do.call(testthat::local_mocked_bindings, bindings)
    
    out <- scholidonline:::.scholidonline_match_type(
      x = "doi"
    )
    
    testthat::expect_identical(out, "doi")
  }
)


testthat::test_that(
  ".scholidonline_match_type() supports partial matching via match.arg()",
  {
    bindings <- list(
      scholidonline_types = function() {
        c("doi", "pmid", "pmcid")
      },
      .package = "scholidonline"
    )
    do.call(testthat::local_mocked_bindings, bindings)
    
    out <- scholidonline:::.scholidonline_match_type(
      x = "pmid"
    )
    
    testthat::expect_identical(out, "pmid")
  }
)


testthat::test_that(
  ".scholidonline_match_type() errors for non-character input",
  {
    testthat::expect_error(
      scholidonline:::.scholidonline_match_type(
        x = 1,
        arg = "type"
      ),
      "`type` must be a single, non-missing character string.",
      fixed = TRUE
    )
  }
)


testthat::test_that(
  ".scholidonline_match_type() errors for zero-length character",
  {
    testthat::expect_error(
      scholidonline:::.scholidonline_match_type(
        x = character(),
        arg = "type"
      ),
      "`type` must be a single, non-missing character string.",
      fixed = TRUE
    )
  }
)


testthat::test_that(
  ".scholidonline_match_type() errors for length > 1 character",
  {
    testthat::expect_error(
      scholidonline:::.scholidonline_match_type(
        x = c("doi", "pmid"),
        arg = "type"
      ),
      "`type` must be a single, non-missing character string.",
      fixed = TRUE
    )
  }
)


testthat::test_that(
  ".scholidonline_match_type() errors for missing character input",
  {
    testthat::expect_error(
      scholidonline:::.scholidonline_match_type(
        x = NA_character_,
        arg = "type"
      ),
      "`type` must be a single, non-missing character string.",
      fixed = TRUE
    )
  }
)


testthat::test_that(
  ".scholidonline_match_type() errors for unsupported type",
  {
    bindings <- list(
      scholidonline_types = function() {
        c("doi", "pmid", "pmcid")
      },
      .package = "scholidonline"
    )
    do.call(testthat::local_mocked_bindings, bindings)
    
    testthat::expect_error(
      scholidonline:::.scholidonline_match_type(
        x = "isbn",
        arg = "type"
      ),
      "'arg' should be one of",
      fixed = TRUE
    )
  }
)


testthat::test_that(
  ".scholidonline_build_registry() adds auto, defaults and dispatchers",
  {
    spec <- list(
      pmid = list(
        exists = c("ncbi", "epmc"),
        convert = list(
          doi = "ncbi"
        )
      ),
      doi = list(
        exists = list(
          providers = c("doi.org", "crossref"),
          auto = "doi.org"
        ),
        meta = c("crossref", "doi.org")
      )
    )

    out <- scholidonline:::.scholidonline_build_registry(spec = spec)

    testthat::expect_identical(
      out,
      list(
        doi = list(
          exists = list(
            providers = c("auto", "doi.org", "crossref"),
            default_provider = "doi.org",
            auto = "doi.org",
            dispatcher = ".exists_doi"
          ),
          meta = list(
            providers = c("auto", "crossref", "doi.org"),
            default_provider = "crossref",
            auto = c("crossref", "doi.org"),
            dispatcher = ".meta_doi"
          ),
          convert = list()
        ),
        pmid = list(
          exists = list(
            providers = c("auto", "ncbi", "epmc"),
            default_provider = "ncbi",
            auto = c("ncbi", "epmc"),
            dispatcher = ".exists_pmid"
          ),
          convert = list(
            doi = list(
              providers = c("auto", "ncbi"),
              default_provider = "ncbi",
              auto = "ncbi",
              dispatcher = ".convert_pmid_to_doi"
            )
          )
        )
      )
    )
  }
)


testthat::test_that(
  ".scholidonline_build_registry() rejects auto providers it can't use",
  {
    bad <- list(
      c("doi.org", "nope"),
      "crossref",
      character()
    )

    for (auto in bad) {
      spec <- list(
        doi = list(
          meta = list(
            providers = c("doi.org", "crossref"),
            auto = auto
          )
        )
      )

      testthat::expect_error(
        scholidonline:::.scholidonline_build_registry(spec = spec),
        paste(
          "The providers `auto` tries for `.meta_doi` must be some of its",
          "providers, starting with the default."
        ),
        fixed = TRUE,
        info = paste(auto, collapse = ", ")
      )
    }
  }
)


testthat::test_that(
  "registry names match the dispatcher and provider functions both ways",
  {
    # A dispatcher is .<operation>_<type> or .convert_<from>_to_<to>; its
    # providers are <dispatcher>_<provider>, with "." written as "_".
    ns <- asNamespace("scholidonline")
    reg <- scholidonline:::.scholidonline_registry()

    is_function <- function(name) {
      exists(name, envir = ns, mode = "function", inherits = FALSE)
    }

    blocks <- unlist(
      lapply(reg, function(entry) {
        c(entry[setdiff(names(entry), "convert")], entry$convert)
      }),
      recursive = FALSE
    )

    registered <- unlist(
      lapply(blocks, function(block) {
        providers <- setdiff(block$providers, "auto")
        c(
          block$dispatcher,
          paste0(
            block$dispatcher,
            "_",
            gsub(".", "_", providers, fixed = TRUE)
          )
        )
      }),
      use.names = FALSE
    )

    # Every registered name is implemented.
    testthat::expect_identical(
      registered[!vapply(registered, is_function, logical(1))],
      character()
    )

    # Every function named like a dispatcher or provider is registered.
    types <- scholidonline_types()
    dispatchers <- c(
      outer(c(".exists_", ".links_", ".meta_"), types, paste0),
      outer(paste0(".convert_", types, "_to_"), types, paste0)
    )
    providers <- gsub(
      ".",
      "_",
      scholidonline:::.scholidonline_providers(),
      fixed = TRUE
    )
    candidates <- c(
      dispatchers,
      outer(paste0(dispatchers, "_"), providers, paste0)
    )
    found <- candidates[vapply(candidates, is_function, logical(1))]

    testthat::expect_identical(setdiff(found, registered), character())
  }
)
