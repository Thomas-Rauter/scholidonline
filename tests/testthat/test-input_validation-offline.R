testthat::test_that(".scholidonline_check_x validates main input classes", {
  testthat::expect_no_error(
    .scholidonline_check_x(c("a", "b"))
  )
  
  testthat::expect_error(
    .scholidonline_check_x(),
    "`x` is required"
  )
  
  testthat::expect_error(
    .scholidonline_check_x(NULL),
    "`x` must not be NULL"
  )
  
  testthat::expect_error(
    .scholidonline_check_x(data.frame(x = "a")),
    "`x` must not be a data frame"
  )
  
  testthat::expect_error(
    .scholidonline_check_x(1:3),
    "`x` must be a character vector"
  )
})


testthat::test_that(
  ".scholidonline_conversion_providers returns choices and errors",
  {
    out <- .scholidonline_conversion_providers("pmid", "doi")
    
    testthat::expect_true(is.character(out))
    testthat::expect_true(all(c("auto", "ncbi", "epmc") %in% out))
    
    testthat::expect_error(
      .scholidonline_conversion_providers("foo", "bar"),
      "Unsupported conversion: foo -> bar"
    )
  }
)


testthat::test_that(
  ".scholidonline_check_provider validates provider and choices",
  {
    testthat::expect_no_error(
      .scholidonline_check_provider(
        provider = "ncbi",
        choices = c("auto", "ncbi", "epmc")
      )
    )
    
    testthat::expect_error(
      .scholidonline_check_provider(
        provider = NA_character_,
        choices = c("auto", "ncbi", "epmc")
      ),
      "must be a single, non-empty character string"
    )
    
    testthat::expect_error(
      .scholidonline_check_provider(
        provider = "ncbi",
        choices = character()
      ),
      "`choices` must be a non-empty character vector"
    )
    
    testthat::expect_error(
      .scholidonline_check_provider(
        provider = "bogus",
        choices = c("auto", "ncbi", "epmc")
      ),
      "`provider` must be one of"
    )
  }
)


testthat::test_that(".scholidonline_check_quiet validates scalar logical", {
  testthat::expect_no_error(
    .scholidonline_check_quiet(TRUE)
  )
  
  testthat::expect_error(
    .scholidonline_check_quiet(NA),
    "`quiet` must be a single TRUE or FALSE value"
  )
  
  testthat::expect_error(
    .scholidonline_check_quiet(c(TRUE, FALSE)),
    "`quiet` must be a single TRUE or FALSE value"
  )
  
  testthat::expect_error(
    .scholidonline_check_quiet("TRUE"),
    "`quiet` must be a single TRUE or FALSE value"
  )
})


testthat::test_that(
  ".scholidonline_check_type_provider accepts valid combinations",
  {
    testthat::expect_no_error(
      .scholidonline_check_type_provider("auto", "ncbi")
    )
    
    testthat::expect_no_error(
      .scholidonline_check_type_provider("pmid", "ncbi")
    )
  }
)


testthat::test_that(
  ".scholidonline_check_type_provider errors on invalid combination",
  {
    testthat::expect_error(
      .scholidonline_check_type_provider("pmid", "totallybogus"),
      "is not supported for type 'pmid'"
    )
  }
)


testthat::test_that(
  ".scholidonline_providers returns sorted unique non-auto providers",
  {
    out <- .scholidonline_providers()
    
    testthat::expect_true(is.character(out))
    testthat::expect_false("auto" %in% out)
    testthat::expect_equal(out, sort(unique(out)))
    testthat::expect_true(all(c("ncbi", "epmc") %in% out))
  }
)


testthat::test_that(
  ".scholidonline_check_conversion_pair handles identity and errors",
  {
    testthat::expect_true(
      isTRUE(.scholidonline_check_conversion_pair("pmid", "pmid"))
    )
    
    testthat::expect_true(
      isTRUE(.scholidonline_check_conversion_pair("pmid", "doi"))
    )
    
    testthat::expect_error(
      .scholidonline_check_conversion_pair("pmid", "foobar"),
      "Unsupported conversion: pmid -> foobar"
    )
  }
)


testthat::test_that(".scholidonline_check_scalar_chr validates scalar text", {
  testthat::expect_identical(
    .scholidonline_check_scalar_chr("abc"),
    invisible("abc")
  )
  
  testthat::expect_error(
    .scholidonline_check_scalar_chr(c("a", "b")),
    "must be a single, non-missing character string"
  )
  
  testthat::expect_error(
    .scholidonline_check_scalar_chr(NA_character_),
    "must be a single, non-missing character string"
  )
  
  testthat::expect_error(
    .scholidonline_check_scalar_chr(1),
    "must be a single, non-missing character string"
  )
})


testthat::test_that(
  ".scholidonline_detect_types keeps only online types",
  {
    # The digits of the PMIDs 29456894 and 17170141 pass the ISSN checksum.
    # scholid 0.2.0 detected them as ISSNs, so auto mode lost them.
    out <- .scholidonline_detect_types(
      x = c(
        "29456894",
        "17170141",
        "2434-561X",
        "9780306406157",
        "10.1000/182",
        NA
      )
    )

    testthat::expect_identical(
      out,
      c("pmid", "pmid", NA, NA, "doi", NA)
    )
  }
)


testthat::test_that(
  ".scholidonline_prepare_inputs reads every type's URL and CURIE",
  {
    # One identifier per online type. scholid::format_scholid() writes its
    # resolver URL and CURIE; the type and the identifier must come back.
    ids <- c(
      arxiv = "2101.00001",
      assembly = "GCF_000001405.40",
      bioproject = "PRJNA257197",
      doi = "10.1000/182",
      geo = "GSE2034",
      openalex = "W2741809807",
      orcid = "0000-0002-1825-0097",
      pmcid = "PMC6784763",
      pmid = "31452104",
      refseq = "NM_000546.6",
      ror = "05dxps055",
      sra = "SRR000001",
      uniprot = "P69905"
    )
    testthat::expect_setequal(names(ids), scholidonline_types())

    types <- rep(names(ids), each = 2L)
    x <- unlist(lapply(
      names(ids),
      FUN = function(type) {
        c(
          scholid::format_scholid(ids[[type]], type = type, as = "url"),
          scholid::format_scholid(ids[[type]], type = type, as = "curie")
        )
      }
    ))

    auto <- .scholidonline_prepare_inputs(
      x = x,
      type = "auto"
    )
    testthat::expect_identical(auto$type_vec, types)
    testthat::expect_identical(auto$x_norm, unname(ids[types]))

    given <- vapply(
      seq_along(x),
      FUN = function(i) {
        .scholidonline_prepare_inputs(
          x = x[[i]],
          type = types[[i]]
        )$x_norm
      },
      FUN.VALUE = character(1)
    )
    testthat::expect_identical(given, unname(ids[types]))
  }
)
