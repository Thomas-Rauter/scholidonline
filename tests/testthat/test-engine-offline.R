# The engine (R/engine.R) with fake dispatchers: first on a small fake
# registry, then on the real registry, for every type, operation and
# provider.


# The answer a fake dispatcher gives for one identifier. It names the
# dispatcher, the identifier and the provider, so a test can see which
# dispatcher answered for which element.
fake_answer <- function(
    name,
    x,
    provider,
    operation
) {
  label <- paste(name, x, provider, sep = "|")

  switch(
    operation,
    exists = nchar(x) %% 2L == 0L,
    meta = data.frame(title = label, stringsAsFactors = FALSE),
    links = data.frame(
      linked_type = "doi",
      linked_value = label,
      provider = provider,
      stringsAsFactors = FALSE
    ),
    convert = label
  )
}


# Replaces the dispatcher lookups with fakes that record every call. The
# batch dispatcher exists where `has_batch(name)` is TRUE and returns NULL
# for the providers in `batch_null_for`.
local_fake_dispatchers <- function(
    has_batch = function(name) FALSE,
    batch_null_for = character(),
    env = parent.frame()
) {
  calls <- new.env(parent = emptyenv())
  calls$log <- list()

  operation_of <- function(name) {
    sub("^\\.([a-z]+)_.*$", "\\1", name)
  }

  record <- function(name, x, provider, quiet, from, to, dots) {
    calls$log[[length(calls$log) + 1L]] <- list(
      name = name,
      x = x,
      provider = provider,
      quiet = quiet,
      from = from,
      to = to,
      dots = dots
    )
  }

  make_scalar <- function(name) {
    force(name)

    function(x, provider, ..., quiet) {
      dots <- list(...)
      record(
        name = name,
        x = x,
        provider = provider,
        quiet = quiet,
        from = dots$from,
        to = dots$to,
        dots = dots[setdiff(names(dots), c("from", "to"))]
      )
      fake_answer(
        name = name,
        x = x,
        provider = provider,
        operation = operation_of(name)
      )
    }
  }

  make_batch <- function(name) {
    force(name)

    function(x, provider, ..., quiet) {
      dots <- list(...)
      record(
        name = paste0(name, "_batch"),
        x = x,
        provider = provider,
        quiet = quiet,
        from = dots$from,
        to = dots$to,
        dots = dots[setdiff(names(dots), c("from", "to"))]
      )

      if (provider %in% batch_null_for) {
        return(NULL)
      }

      out <- lapply(
        x,
        function(xi) {
          fake_answer(
            name = name,
            x = xi,
            provider = provider,
            operation = operation_of(name)
          )
        }
      )

      if (identical(operation_of(name), "convert")) {
        out <- unlist(out)
      }

      out
    }
  }

  testthat::local_mocked_bindings(
    .scholidonline_get_dispatcher = function(name) {
      make_scalar(name)
    },
    .scholidonline_get_batch_dispatcher = function(meta) {
      if (!has_batch(meta$dispatcher)) {
        return(NULL)
      }
      make_batch(meta$dispatcher)
    },
    .package = "scholidonline",
    .env = env
  )

  calls
}


# A registry with two types. Type `aa` has every operation and converts to
# `bb`; type `bb` has no `links` and no conversions.
fake_registry <- function() {
  block <- function(providers, dispatcher) {
    list(
      providers = c("auto", providers),
      default_provider = providers[[1L]],
      dispatcher = dispatcher
    )
  }

  list(
    aa = list(
      exists = block("p1", ".exists_aa"),
      links = block("p1", ".links_aa"),
      meta = block("p1", ".meta_aa"),
      convert = list(bb = block("p1", ".convert_aa_to_bb"))
    ),
    bb = list(
      exists = block(c("p2", "p1b"), ".exists_bb"),
      meta = block("p2", ".meta_bb"),
      convert = list()
    )
  )
}


local_fake_registry <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    .scholidonline_registry = fake_registry,
    .package = "scholidonline",
    .env = env
  )
}


call_names <- function(calls) {
  vapply(calls$log, function(call) call$name, character(1))
}


call_ids <- function(calls) {
  lapply(calls$log, function(call) call$x)
}


testthat::test_that(
  ".scholidonline_run() gives each type's group to its batch dispatcher once",
  {
    local_fake_registry()
    calls <- local_fake_dispatchers(
      has_batch = function(name) identical(name, ".exists_aa")
    )

    out <- .scholidonline_run(
      x = c("1", "22", "333", "4444"),
      type = c("aa", "bb", "aa", "bb"),
      operation = "exists",
      provider = "auto",
      quiet = TRUE
    )

    testthat::expect_identical(out, list(FALSE, TRUE, FALSE, TRUE))
    testthat::expect_identical(
      call_names(calls),
      c(".exists_aa_batch", ".exists_bb", ".exists_bb")
    )
    testthat::expect_identical(
      call_ids(calls),
      list(c("1", "333"), "22", "4444")
    )
  }
)


testthat::test_that(
  ".scholidonline_run() sends each distinct identifier once",
  {
    local_fake_registry()
    calls <- local_fake_dispatchers(
      has_batch = function(name) identical(name, ".meta_aa")
    )

    out <- .scholidonline_run(
      x = c("1", "1", "22", "1", "22", "1"),
      type = c("aa", "aa", "bb", "aa", "bb", "bb"),
      operation = "meta",
      provider = "auto",
      quiet = FALSE
    )

    testthat::expect_identical(
      vapply(out, function(df) df$title, character(1)),
      c(
        ".meta_aa|1|auto",
        ".meta_aa|1|auto",
        ".meta_bb|22|auto",
        ".meta_aa|1|auto",
        ".meta_bb|22|auto",
        ".meta_bb|1|auto"
      )
    )
    testthat::expect_identical(
      call_names(calls),
      c(".meta_aa_batch", ".meta_bb", ".meta_bb")
    )
    testthat::expect_identical(call_ids(calls), list("1", "22", "1"))
  }
)


testthat::test_that(
  ".scholidonline_run() asks the dispatcher when the batch one returns NULL",
  {
    local_fake_registry()
    calls <- local_fake_dispatchers(
      has_batch = function(name) TRUE,
      batch_null_for = "p1b"
    )

    out <- .scholidonline_run(
      x = c("22", "1", "22"),
      type = "bb",
      operation = "exists",
      provider = "p1b",
      quiet = TRUE
    )

    testthat::expect_identical(out, list(TRUE, FALSE, TRUE))
    testthat::expect_identical(
      call_names(calls),
      c(".exists_bb_batch", ".exists_bb", ".exists_bb")
    )
    testthat::expect_identical(call_ids(calls), list(c("22", "1"), "22", "1"))
  }
)


testthat::test_that(
  ".scholidonline_run() gives types without the operation an empty result",
  {
    local_fake_registry()
    calls <- local_fake_dispatchers()

    out <- .scholidonline_run(
      x = c("1", "22", "333"),
      type = c("aa", "bb", "aa"),
      operation = "links",
      provider = "auto",
      quiet = TRUE
    )

    testthat::expect_identical(out[[2]], data.frame())
    testthat::expect_identical(
      out[[3]]$linked_value,
      ".links_aa|333|auto"
    )
    testthat::expect_identical(call_names(calls), c(".links_aa", ".links_aa"))
  }
)


testthat::test_that(
  ".scholidonline_run() returns a conversion to the same type unchanged",
  {
    local_fake_registry()
    calls <- local_fake_dispatchers(
      has_batch = function(name) TRUE
    )

    out <- .scholidonline_run_binary(
      x = c("1", "22", "1"),
      from = c("aa", "bb", "aa"),
      to = "bb",
      provider = "auto",
      quiet = TRUE
    )

    testthat::expect_identical(
      out,
      c(".convert_aa_to_bb|1|auto", "22", ".convert_aa_to_bb|1|auto")
    )
    testthat::expect_identical(call_names(calls), ".convert_aa_to_bb_batch")
    testthat::expect_identical(calls$log[[1]]$from, "aa")
    testthat::expect_identical(calls$log[[1]]$to, "bb")
  }
)


testthat::test_that(
  ".scholidonline_run() checks every group's provider before dispatching",
  {
    local_fake_registry()
    calls <- local_fake_dispatchers()

    testthat::expect_error(
      .scholidonline_run(
        x = c("1", "22"),
        type = c("aa", "bb"),
        operation = "exists",
        provider = "p1",
        quiet = TRUE
      ),
      "Provider `p1` is not supported"
    )
    testthat::expect_length(calls$log, 0L)
  }
)


testthat::test_that(
  ".scholidonline_run() passes provider, quiet and dots to dispatchers",
  {
    local_fake_registry()
    calls <- local_fake_dispatchers(
      has_batch = function(name) identical(name, ".exists_aa")
    )

    .scholidonline_run(
      x = c("1", "22"),
      type = c("aa", "bb"),
      operation = "exists",
      provider = "auto",
      api_key = "k",
      quiet = FALSE
    )

    for (call in calls$log) {
      testthat::expect_identical(call$provider, "auto")
      testthat::expect_identical(call$quiet, FALSE)
      testthat::expect_identical(call$dots, list(api_key = "k"))
      testthat::expect_null(call$from)
      testthat::expect_null(call$to)
    }

    .scholidonline_run_binary(
      x = "1",
      from = "aa",
      to = "bb",
      provider = "p1",
      api_key = "k",
      quiet = TRUE
    )

    call <- calls$log[[3]]
    testthat::expect_identical(call$name, ".convert_aa_to_bb")
    testthat::expect_identical(call$provider, "p1")
    testthat::expect_identical(call$quiet, TRUE)
    testthat::expect_identical(call$from, "aa")
    testthat::expect_identical(call$to, "bb")
    testthat::expect_identical(call$dots, list(api_key = "k"))
  }
)


testthat::test_that(
  ".scholidonline_run() gives missing values an empty result without dispatch",
  {
    local_fake_registry()
    calls <- local_fake_dispatchers()

    testthat::expect_identical(
      .scholidonline_run_unary(
        x = c(NA, "1", "22"),
        operation = "exists",
        type = c("aa", NA, "aa"),
        provider = "auto",
        quiet = TRUE
      ),
      list(NA, NA, TRUE)
    )
    testthat::expect_identical(
      .scholidonline_run_binary(
        x = NA_character_,
        from = "aa",
        to = "bb",
        provider = "auto",
        quiet = TRUE
      ),
      NA_character_
    )
    testthat::expect_identical(call_ids(calls), list("22"))
  }
)


testthat::test_that(".scholidonline_run() handles zero-length input", {
  calls <- local_fake_dispatchers()

  testthat::expect_identical(
    .scholidonline_run_unary(
      x = character(),
      operation = "exists",
      type = "pmid",
      provider = "auto",
      quiet = TRUE
    ),
    list()
  )
  testthat::expect_identical(
    .scholidonline_run_binary(
      x = character(),
      from = "pmid",
      to = "doi",
      provider = "auto",
      quiet = TRUE
    ),
    character()
  )
  testthat::expect_length(calls$log, 0L)
})


testthat::test_that(".scholidonline_run() errors on a type of wrong length", {
  testthat::expect_error(
    .scholidonline_run_unary(
      x = c("a", "b"),
      operation = "exists",
      type = c("pmid", "doi", "pmcid"),
      provider = "auto",
      quiet = TRUE
    ),
    "`type` must have length 1 or length\\(x\\)\\."
  )
})


testthat::test_that(".scholidonline_run() checks batch dispatcher results", {
  local_fake_registry()

  run_with_batch <- function(batch, operation, to = NULL) {
    testthat::local_mocked_bindings(
      .scholidonline_get_batch_dispatcher = function(meta) batch,
      .package = "scholidonline"
    )

    .scholidonline_run(
      x = c("1", "22"),
      type = "aa",
      operation = operation,
      to = to,
      provider = "auto",
      quiet = TRUE
    )
  }

  testthat::expect_error(
    run_with_batch(function(...) list(TRUE), "exists"),
    "Batch dispatcher output must have one element per identifier\\."
  )
  testthat::expect_error(
    run_with_batch(function(...) c(TRUE, FALSE), "exists"),
    "Batch dispatchers must return a list\\."
  )
  testthat::expect_error(
    run_with_batch(function(...) list(TRUE, "yes"), "exists"),
    "Provider implementation must return a single logical value\\."
  )
  testthat::expect_error(
    run_with_batch(function(...) list("a", "b"), "convert", to = "bb"),
    "Conversion batch dispatchers must return a character vector\\."
  )
  testthat::expect_error(
    run_with_batch(function(...) list(data.frame(), "a"), "meta"),
    "`x` must be a data.frame, NULL, or a scalar list object\\."
  )
})


testthat::test_that(".scholidonline_run() checks what dispatchers return", {
  local_fake_registry()
  testthat::local_mocked_bindings(
    .scholidonline_get_dispatcher = function(name) {
      function(...) c("a", "b")
    },
    .scholidonline_get_batch_dispatcher = function(meta) NULL,
    .package = "scholidonline"
  )

  testthat::expect_error(
    .scholidonline_run_binary(
      x = "1",
      from = "aa",
      to = "bb",
      provider = "auto",
      quiet = TRUE
    ),
    "Provider implementation must return a single character value\\."
  )
})


testthat::test_that(
  "every registry entry answers per element, in any mix of inputs",
  {
    # For every operation, every provider and every type that has them, a
    # vector mixing all those types, with repeats, must give each element the
    # answer it gets alone, from its own type's dispatcher, and must send
    # each distinct identifier to a dispatcher once.
    reg <- .scholidonline_registry()
    has_batch <- function(name) {
      exists(
        paste0(name, "_batch"),
        envir = asNamespace("scholidonline"),
        mode = "function"
      )
    }

    cases <- list()

    for (operation in c("exists", "meta", "links")) {
      for (type in names(reg)) {
        block <- reg[[type]][[operation]]

        if (is.null(block)) {
          next
        }

        for (provider in block$providers) {
          cases[[length(cases) + 1L]] <- list(
            operation = operation,
            to = NULL,
            type = type,
            provider = provider
          )
        }
      }
    }

    for (to in names(reg)) {
      for (type in names(reg)) {
        block <- reg[[type]]$convert[[to]]

        if (is.null(block)) {
          next
        }

        for (provider in block$providers) {
          cases[[length(cases) + 1L]] <- list(
            operation = "convert",
            to = to,
            type = type,
            provider = provider
          )
        }
      }
    }

    groups <- split(
      cases,
      vapply(
        cases,
        function(case) {
          paste(case$operation, case$to, case$provider)
        },
        character(1)
      )
    )

    for (group in groups) {
      operation <- group[[1]]$operation
      to <- group[[1]]$to
      provider <- group[[1]]$provider
      types <- vapply(group, function(case) case$type, character(1))

      x <- rep(paste0(types, "-id"), each = 2L)
      x[c(TRUE, FALSE)] <- paste0(x[c(TRUE, FALSE)], "1")
      x <- c(x, rev(x))
      type <- c(rep(types, each = 2L), rev(rep(types, each = 2L)))

      if (identical(operation, "convert")) {
        x <- c(x, paste0(to, "-same"))
        type <- c(type, to)
      }

      calls <- local_fake_dispatchers(has_batch = has_batch)

      mixed <- .scholidonline_run(
        x = x,
        type = type,
        operation = operation,
        to = to,
        provider = provider,
        quiet = TRUE
      )

      sent <- unlist(call_ids(calls))
      expected_sent <- unique(x[type != (to %||% "")])
      testthat::expect_setequal(sent, expected_sent)
      testthat::expect_length(sent, length(expected_sent))

      single <- lapply(
        seq_along(x),
        function(i) {
          .scholidonline_run(
            x = x[[i]],
            type = type[[i]],
            operation = operation,
            to = to,
            provider = provider,
            quiet = TRUE
          )[[1]]
        }
      )

      testthat::expect_identical(
        mixed,
        single,
        info = paste(operation, to, provider)
      )

      for (i in seq_along(x)) {
        if (identical(type[[i]], to)) {
          testthat::expect_identical(mixed[[i]], x[[i]])
          next
        }

        dispatcher <- reg[[type[[i]]]][[operation]]$dispatcher %||%
          reg[[type[[i]]]]$convert[[to]]$dispatcher
        expected <- fake_answer(
          name = dispatcher,
          x = x[[i]],
          provider = provider,
          operation = operation
        )
        testthat::expect_identical(
          mixed[[i]],
          expected,
          info = paste(operation, to, provider, type[[i]])
        )
      }
    }
  }
)
