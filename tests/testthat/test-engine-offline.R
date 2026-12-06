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


# The result a fake dispatcher gives for one identifier: its answer, or no
# answer where `no_answer(provider, x)` is TRUE.
fake_result <- function(
    name,
    x,
    provider,
    operation,
    no_answer
) {
  if (isTRUE(no_answer(provider, x))) {
    return(.scholidonline_empty_result(operation = operation))
  }

  fake_answer(
    name = name,
    x = x,
    provider = provider,
    operation = operation
  )
}


# Replaces the dispatcher lookups with fakes that record every call. The
# batch dispatcher exists where `has_batch(name)` is TRUE and returns NULL
# for the providers in `batch_null_for`. A provider has no answer for an
# identifier where `no_answer(provider, x)` is TRUE.
local_fake_dispatchers <- function(
    has_batch = function(name) FALSE,
    batch_null_for = character(),
    no_answer = function(provider, x) FALSE,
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
      fake_result(
        name = name,
        x = x,
        provider = provider,
        operation = operation_of(name),
        no_answer = no_answer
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
          fake_result(
            name = name,
            x = xi,
            provider = provider,
            operation = operation_of(name),
            no_answer = no_answer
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
# `bb`; type `bb` has no `links` and no conversions. With `provider =
# "auto"`, `bb` tries p2 and then p1b, except for `exists`, which tries only
# p2.
fake_registry <- function() {
  block <- function(providers, dispatcher, auto = providers) {
    list(
      providers = c("auto", providers),
      default_provider = providers[[1L]],
      auto = auto,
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
      exists = block(c("p2", "p1b"), ".exists_bb", auto = "p2"),
      meta = block(c("p2", "p1b"), ".meta_bb"),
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


call_providers <- function(calls) {
  vapply(calls$log, function(call) call$provider, character(1))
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
        ".meta_aa|1|p1",
        ".meta_aa|1|p1",
        ".meta_bb|22|p2",
        ".meta_aa|1|p1",
        ".meta_bb|22|p2",
        ".meta_bb|1|p2"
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
      ".links_aa|333|p1"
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
      c(".convert_aa_to_bb|1|p1", "22", ".convert_aa_to_bb|1|p1")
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

    testthat::expect_identical(call_providers(calls), c("p1", "p2"))

    for (call in calls$log) {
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
  "with auto, an identifier goes to the next provider only without an answer",
  {
    local_fake_registry()
    calls <- local_fake_dispatchers(
      no_answer = function(provider, x) {
        identical(provider, "p2") && x != "22"
      }
    )

    out <- .scholidonline_run(
      x = c("1", "22", "333"),
      type = "bb",
      operation = "meta",
      provider = "auto",
      quiet = FALSE
    )

    testthat::expect_identical(
      vapply(out, function(df) df$title, character(1)),
      c(".meta_bb|1|p1b", ".meta_bb|22|p2", ".meta_bb|333|p1b")
    )
    testthat::expect_identical(
      call_providers(calls),
      c("p2", "p2", "p2", "p1b", "p1b")
    )
    testthat::expect_identical(
      call_ids(calls),
      list("1", "22", "333", "1", "333")
    )

    # Only the last provider warns: a failure the next one makes up for
    # isn't worth one.
    testthat::expect_identical(
      vapply(calls$log, function(call) call$quiet, logical(1)),
      c(TRUE, TRUE, TRUE, FALSE, FALSE)
    )
  }
)


testthat::test_that(
  "with auto, an identifier no provider answers gets the empty result",
  {
    local_fake_registry()
    calls <- local_fake_dispatchers(
      no_answer = function(provider, x) TRUE
    )

    out <- .scholidonline_run(
      x = "1",
      type = "bb",
      operation = "meta",
      provider = "auto",
      quiet = TRUE
    )

    testthat::expect_identical(out, list(data.frame()))
    testthat::expect_identical(call_providers(calls), c("p2", "p1b"))
  }
)


testthat::test_that(
  "with auto, FALSE is an answer, and only the registry's auto list is tried",
  {
    local_fake_registry()
    calls <- local_fake_dispatchers(
      no_answer = function(provider, x) identical(x, "333")
    )

    # bb's exists lists p2 and p1b, but auto tries only p2.
    out <- .scholidonline_run(
      x = c("1", "333"),
      type = "bb",
      operation = "exists",
      provider = "auto",
      quiet = TRUE
    )

    testthat::expect_identical(out, list(FALSE, NA))
    testthat::expect_identical(call_providers(calls), c("p2", "p2"))
  }
)


testthat::test_that(
  "an explicit provider is the only one tried, with the caller's quiet",
  {
    local_fake_registry()
    calls <- local_fake_dispatchers(
      no_answer = function(provider, x) TRUE
    )

    out <- .scholidonline_run(
      x = "1",
      type = "bb",
      operation = "meta",
      provider = "p2",
      quiet = FALSE
    )

    testthat::expect_identical(out, list(data.frame()))
    testthat::expect_identical(call_providers(calls), "p2")
    testthat::expect_identical(calls$log[[1]]$quiet, FALSE)
  }
)


testthat::test_that(
  "with auto, each provider gets the batch dispatcher or the dispatcher",
  {
    local_fake_registry()
    calls <- local_fake_dispatchers(
      has_batch = function(name) TRUE,
      batch_null_for = "p1b",
      no_answer = function(provider, x) {
        identical(provider, "p2") && x != "22"
      }
    )

    out <- .scholidonline_run(
      x = c("1", "22", "333"),
      type = "bb",
      operation = "meta",
      provider = "auto",
      quiet = TRUE
    )

    testthat::expect_identical(
      vapply(out, function(df) df$title, character(1)),
      c(".meta_bb|1|p1b", ".meta_bb|22|p2", ".meta_bb|333|p1b")
    )
    testthat::expect_identical(
      call_names(calls),
      c(".meta_bb_batch", ".meta_bb_batch", ".meta_bb", ".meta_bb")
    )
    testthat::expect_identical(
      call_providers(calls),
      c("p2", "p1b", "p1b", "p1b")
    )
    testthat::expect_identical(
      call_ids(calls),
      list(c("1", "22", "333"), c("1", "333"), "1", "333")
    )
  }
)


testthat::test_that(
  "every registry entry answers per element, in any mix of inputs",
  {
    # For every operation, every provider and every type that has them, a
    # vector mixing all those types, with repeats, must give each element the
    # answer it gets alone, and must send each distinct identifier to each
    # provider at most once. The answer comes from the element's own
    # dispatcher and from the first provider that has one: with "auto", the
    # first in the registry's `auto` list. The test runs twice: once with an
    # answer from every provider, and once where only Europe PMC and doi.org
    # answer for the identifiers ending in 1.
    reg <- .scholidonline_registry()
    has_batch <- function(name) {
      exists(
        paste0(name, "_batch"),
        envir = asNamespace("scholidonline"),
        mode = "function"
      )
    }

    scenarios <- list(
      all_answer = function(provider, x) FALSE,
      some_fall_back = function(provider, x) {
        grepl("1$", x) && !provider %in% c("epmc", "doi.org")
      }
    )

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

    for (scenario in names(scenarios)) {
      no_answer <- scenarios[[scenario]]

      for (group in groups) {
        operation <- group[[1]]$operation
        to <- group[[1]]$to
        provider <- group[[1]]$provider
        types <- vapply(group, function(case) case$type, character(1))
        info <- paste(scenario, operation, to, provider)

        x <- rep(paste0(types, "-id"), each = 2L)
        x[c(TRUE, FALSE)] <- paste0(x[c(TRUE, FALSE)], "1")
        x <- c(x, rev(x))
        type <- c(rep(types, each = 2L), rev(rep(types, each = 2L)))

        if (identical(operation, "convert")) {
          x <- c(x, paste0(to, "-same"))
          type <- c(type, to)
        }

        calls <- local_fake_dispatchers(
          has_batch = has_batch,
          no_answer = no_answer
        )

        mixed <- .scholidonline_run(
          x = x,
          type = type,
          operation = operation,
          to = to,
          provider = provider,
          quiet = TRUE
        )

        sent <- unlist(
          lapply(calls$log, function(call) paste(call$provider, call$x))
        )
        testthat::expect_false(anyDuplicated(sent) > 0L, info = info)
        testthat::expect_setequal(
          unlist(call_ids(calls)),
          unique(x[type != (to %||% "")])
        )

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

        testthat::expect_identical(mixed, single, info = info)

        for (i in seq_along(x)) {
          if (identical(type[[i]], to)) {
            testthat::expect_identical(mixed[[i]], x[[i]])
            next
          }

          block <- if (identical(operation, "convert")) {
            reg[[type[[i]]]]$convert[[to]]
          } else {
            reg[[type[[i]]]][[operation]]
          }
          tried <- if (identical(provider, "auto")) block$auto else provider
          expected <- .scholidonline_empty_result(operation = operation)

          for (p in tried) {
            if (!no_answer(p, x[[i]])) {
              expected <- fake_answer(
                name = block$dispatcher,
                x = x[[i]],
                provider = p,
                operation = operation
              )
              break
            }
          }

          testthat::expect_identical(
            mixed[[i]],
            expected,
            info = paste(info, type[[i]])
          )
        }
      }
    }
  }
)
