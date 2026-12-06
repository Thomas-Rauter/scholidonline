# The engine: runs one operation over a vector of normalized identifiers.
#
# It sends each distinct identifier once, groups the identifiers by type, and
# gives each group to the type's batch dispatcher, or, where there is none,
# to its dispatcher one identifier at a time. With `provider = "auto"` it
# tries the registry's providers for the operation in turn, each on the
# identifiers the previous ones had no answer for. A result therefore doesn't
# depend on what else is in the vector.


# Level 1 function (functions called by exported functions) definitions --------


#' Run an operation on one identifier at a time
#'
#' @description
#' Entry point of the engine for `exists`, `meta` and `links`, used by
#' `id_exists()`, `id_metadata()` and `id_links()`. See
#' `.scholidonline_run()`.
#'
#' @param x A character vector of normalized identifiers.
#' @param operation A single operation string: `"exists"`, `"meta"` or
#'   `"links"`.
#' @param type A character vector of identifier types, of length 1 or
#'   `length(x)`.
#' @param provider A single provider string or `"auto"`.
#' @param ... Passed to the dispatchers.
#' @param quiet Logical flag passed to the dispatchers.
#'
#' @return A list with one result per element of `x`: a single logical
#'   value for `exists`, a data frame for `meta` and `links`.
#'
#' @noRd
.scholidonline_run_unary <- function(
    x,
    operation,
    type,
    provider,
    ...,
    quiet
) {
  .scholidonline_run(
    x = x,
    type = type,
    operation = operation,
    provider = provider,
    ...,
    quiet = quiet
  )
}


#' Run a conversion
#'
#' @description
#' Entry point of the engine for `convert`, used by `id_convert()`. See
#' `.scholidonline_run()`.
#'
#' @param x A character vector of normalized identifiers.
#' @param from A character vector of source identifier types, of length 1 or
#'   `length(x)`.
#' @param to A single target identifier type string.
#' @param provider A single provider string or `"auto"`.
#' @param ... Passed to the dispatchers.
#' @param quiet Logical flag passed to the dispatchers.
#'
#' @return A character vector with one converted identifier, or
#'   `NA_character_`, per element of `x`.
#'
#' @noRd
.scholidonline_run_binary <- function(
    x,
    from,
    to,
    provider,
    ...,
    quiet
) {
  out <- .scholidonline_run(
    x = x,
    type = from,
    operation = "convert",
    to = to,
    provider = provider,
    ...,
    quiet = quiet
  )

  vapply(
    X = out,
    FUN = function(value) value,
    FUN.VALUE = character(1),
    USE.NAMES = FALSE
  )
}


# Level 2 function (functions called by level 1 functions) definitions ---------


#' Run an operation on a vector of identifiers
#'
#' @description
#' The engine. It assumes that the front end has validated the arguments and
#' normalized `x`, and:
#'
#' 1. gives elements with a missing identifier or type the operation's empty
#'    result;
#' 2. keeps one copy of each distinct pair of type and identifier;
#' 3. groups the distinct identifiers by type and, for each group, looks the
#'    operation up in the registry and checks `provider`, before any request
#'    is sent;
#' 4. runs each group: a type without the operation gets the empty result, a
#'    conversion to the same type returns the identifiers, and otherwise the
#'    group goes to its providers in turn (see
#'    `.scholidonline_run_group()`);
#' 5. copies each result back to every element it belongs to.
#'
#' @param x A character vector of normalized identifiers.
#' @param type A character vector of identifier types, of length 1 or
#'   `length(x)`.
#' @param operation A single operation string: `"exists"`, `"meta"`,
#'   `"links"` or `"convert"`.
#' @param to For `"convert"`, the single target identifier type string.
#' @param provider A single provider string or `"auto"`.
#' @param ... Passed to the dispatchers.
#' @param quiet Logical flag passed to the dispatchers.
#'
#' @return A list with one result per element of `x`.
#'
#' @noRd
.scholidonline_run <- function(
    x,
    type,
    operation,
    to = NULL,
    provider,
    ...,
    quiet
) {
  n <- length(x)

  if (length(type) == 1L) {
    type <- rep(
      x = type,
      times = n
    )
  } else if (length(type) != n) {
    rlang::abort("`type` must have length 1 or length(x).")
  }

  empty <- .scholidonline_empty_result(operation = operation)

  out <- rep(
    x = list(empty),
    times = n
  )

  usable <- which(!is.na(x) & !is.na(type))

  if (length(usable) == 0L) {
    return(out)
  }

  key <- paste(type[usable], x[usable], sep = "\r")
  first <- usable[!duplicated(key)]
  unique_x <- x[first]
  unique_type <- type[first]

  plans <- lapply(
    X = unique(unique_type),
    FUN = .scholidonline_plan_group,
    operation = operation,
    to = to,
    provider = provider
  )

  unique_out <- rep(
    x = list(empty),
    times = length(first)
  )

  for (plan in plans) {
    members <- which(unique_type == plan$type)

    unique_out[members] <- .scholidonline_run_group(
      x = unique_x[members],
      plan = plan,
      operation = operation,
      empty = empty,
      to = to,
      ...,
      quiet = quiet
    )
  }

  out[usable] <- unique_out[match(key, key[!duplicated(key)])]

  out
}


# Level 3 function (functions called by level 2 functions) definitions ---------


#' The result an operation gives when it has no answer
#'
#' @param operation A single operation string.
#'
#' @return `NA` for `"exists"`, `NA_character_` for `"convert"`, and an empty
#'   data frame for `"meta"` and `"links"`.
#'
#' @noRd
.scholidonline_empty_result <- function(
    operation
) {
  switch(
    operation,
    exists = NA,
    meta = data.frame(),
    links = data.frame(),
    convert = NA_character_,
    rlang::abort(paste0("Unknown operation: `", operation, "`."))
  )
}


#' Plan how the engine runs one type's group
#'
#' @description
#' Looks the operation up in the registry for one type and checks `provider`
#' against it, so that an unsupported provider aborts before any request is
#' sent. `"auto"` becomes the providers the registry lists for it. A type
#' without the operation, and a conversion to the same type, need no
#' dispatcher.
#'
#' @param type A single identifier type string.
#' @param operation A single operation string.
#' @param to For `"convert"`, the single target identifier type string.
#' @param provider A single provider string or `"auto"`.
#'
#' @return A list with `type`, `mode` (`"dispatch"`, `"unsupported"` or
#'   `"identity"`), and for `"dispatch"` also `providers` (the providers to
#'   try, in order), `dispatcher` (the dispatcher's name) and `batch` (the
#'   batch dispatcher, or `NULL`).
#'
#' @noRd
.scholidonline_plan_group <- function(
    type,
    operation,
    to,
    provider
) {
  if (identical(operation, "convert") && identical(type, to)) {
    return(list(type = type, mode = "identity"))
  }

  meta <- .scholidonline_operation_meta(
    type = type,
    operation = operation,
    to = to
  )

  if (is.null(meta)) {
    return(list(type = type, mode = "unsupported"))
  }

  provider <- .scholidonline_resolve_provider(
    provider = provider,
    meta = meta
  )

  list(
    type = type,
    mode = "dispatch",
    providers = if (identical(provider, "auto")) meta$auto else provider,
    dispatcher = meta$dispatcher,
    batch = .scholidonline_get_batch_dispatcher(meta = meta)
  )
}


#' Run one type's group of distinct identifiers
#'
#' @description
#' Gives the identifiers to the plan's providers in turn. Each provider gets
#' the identifiers that the ones before it had no answer for (see
#' `.scholidonline_has_answer()`). All but the last run quietly, so that a
#' failure the next provider makes up for doesn't warn.
#'
#' @param x A character vector of distinct normalized identifiers of one
#'   type.
#' @param plan The group's plan from `.scholidonline_plan_group()`.
#' @param operation A single operation string.
#' @param empty The operation's empty result.
#' @param to For `"convert"`, the single target identifier type string.
#' @param ... Passed to the dispatchers.
#' @param quiet Logical flag passed to the dispatchers.
#'
#' @return A list with one checked result per element of `x`.
#'
#' @noRd
.scholidonline_run_group <- function(
    x,
    plan,
    operation,
    empty,
    to,
    ...,
    quiet
) {
  if (identical(plan$mode, "identity")) {
    return(as.list(x))
  }

  out <- rep(list(empty), length(x))

  if (identical(plan$mode, "unsupported")) {
    return(out)
  }

  todo <- seq_along(x)
  n_providers <- length(plan$providers)

  for (i in seq_len(n_providers)) {
    out[todo] <- .scholidonline_run_provider(
      x = x[todo],
      plan = plan,
      provider = plan$providers[[i]],
      operation = operation,
      to = to,
      ...,
      quiet = if (i < n_providers) TRUE else quiet
    )

    todo <- todo[!.scholidonline_has_answer(x = out[todo])]

    if (length(todo) == 0L) {
      break
    }
  }

  out
}


# Level 4 function (functions called by level 3 functions) definitions ---------


#' Run one provider on identifiers of one type
#'
#' @description
#' Gives the identifiers to the batch dispatcher `<dispatcher>_batch`, or, if
#' there is none or it returns `NULL` for this provider, to the dispatcher
#' once per identifier.
#'
#' @param x A character vector of distinct normalized identifiers of one
#'   type.
#' @param plan The group's plan from `.scholidonline_plan_group()`.
#' @param provider A single provider string.
#' @param operation A single operation string.
#' @param to For `"convert"`, the single target identifier type string.
#' @param ... Passed to the dispatchers.
#' @param quiet Logical flag passed to the dispatchers.
#'
#' @return A list with one checked result per element of `x`.
#'
#' @noRd
.scholidonline_run_provider <- function(
    x,
    plan,
    provider,
    operation,
    to,
    ...,
    quiet
) {
  if (!is.null(plan$batch)) {
    res <- .scholidonline_call_dispatcher(
      fun = plan$batch,
      x = x,
      type = plan$type,
      operation = operation,
      to = to,
      provider = provider,
      ...,
      quiet = quiet
    )

    if (!is.null(res)) {
      return(
        .scholidonline_check_batch_result(
          x = res,
          operation = operation,
          n = length(x)
        )
      )
    }
  }

  dispatcher <- .scholidonline_get_dispatcher(name = plan$dispatcher)

  lapply(
    X = x,
    FUN = function(xi) {
      .scholidonline_check_result(
        x = .scholidonline_call_dispatcher(
          fun = dispatcher,
          x = xi,
          type = plan$type,
          operation = operation,
          to = to,
          provider = provider,
          ...,
          quiet = quiet
        ),
        operation = operation
      )
    }
  )
}


#' Tell which results are answers
#'
#' @description
#' A result is an answer unless it is `NA` (`exists`, `convert`) or a data
#' frame without rows (`meta`, `links`). `FALSE` from `exists` is an answer:
#' the service says the record doesn't exist.
#'
#' @param x A list of checked results of one operation.
#'
#' @return A logical vector, one value per element of `x`.
#'
#' @noRd
.scholidonline_has_answer <- function(
    x
) {
  vapply(
    X = x,
    FUN = function(value) {
      if (is.data.frame(value)) {
        return(nrow(value) > 0L)
      }

      !is.na(value)
    },
    FUN.VALUE = logical(1),
    USE.NAMES = FALSE
  )
}


#' Look an operation up in the registry
#'
#' @param type A single identifier type string.
#' @param operation A single operation string.
#' @param to For `"convert"`, the single target identifier type string.
#'
#' @return The registry's operation block (`providers`, `default_provider`,
#'   `auto` and `dispatcher`), or `NULL` if the type doesn't support the
#'   operation.
#'
#' @noRd
.scholidonline_operation_meta <- function(
    type,
    operation,
    to = NULL
) {
  entry <- .scholidonline_registry()[[type]]

  if (identical(operation, "convert")) {
    return(entry$convert[[to]])
  }

  entry[[operation]]
}


# Level 5 function (functions called by level 4 functions) definitions ---------


#' Call a dispatcher with the arguments its operation takes
#'
#' @description
#' Conversion dispatchers also take `from` and `to`; the others take neither,
#' and would pass them on to the provider in `...`.
#'
#' @param fun A dispatcher or batch dispatcher.
#' @param x One identifier, or a vector of them for a batch dispatcher.
#' @param type A single identifier type string.
#' @param operation A single operation string.
#' @param to For `"convert"`, the single target identifier type string.
#' @param provider A single provider string or `"auto"`.
#' @param ... Passed to `fun`.
#' @param quiet Logical flag passed to `fun`.
#'
#' @return What `fun` returns.
#'
#' @noRd
.scholidonline_call_dispatcher <- function(
    fun,
    x,
    type,
    operation,
    to,
    provider,
    ...,
    quiet
) {
  if (identical(operation, "convert")) {
    return(
      fun(
        x = x,
        from = type,
        to = to,
        provider = provider,
        ...,
        quiet = quiet
      )
    )
  }

  fun(
    x = x,
    provider = provider,
    ...,
    quiet = quiet
  )
}


#' Check a batch dispatcher's result
#'
#' @param x The value a batch dispatcher returned: a list for `exists`,
#'   `meta` and `links`, a character vector for `convert`.
#' @param operation A single operation string.
#' @param n The number of identifiers the batch dispatcher was given.
#'
#' @return A list with one checked result per identifier.
#'
#' @noRd
.scholidonline_check_batch_result <- function(
    x,
    operation,
    n
) {
  if (identical(operation, "convert")) {
    if (!is.character(x)) {
      rlang::abort(
        "Conversion batch dispatchers must return a character vector."
      )
    }

    x <- as.list(x)
  } else if (!is.list(x) || is.data.frame(x)) {
    rlang::abort("Batch dispatchers must return a list.")
  }

  if (length(x) != n) {
    rlang::abort(
      "Batch dispatcher output must have one element per identifier."
    )
  }

  lapply(
    X = x,
    FUN = .scholidonline_check_result,
    operation = operation
  )
}


#' Check one result against its operation's return contract
#'
#' @param x The value a dispatcher returned for one identifier.
#' @param operation A single operation string.
#'
#' @return `x`, or an empty data frame for a `NULL` result of `meta` or
#'   `links`.
#'
#' @noRd
.scholidonline_check_result <- function(
    x,
    operation
) {
  switch(
    operation,
    exists = .scholidonline_as_logical_scalar(x),
    meta = .scholidonline_as_list_scalar(x),
    links = .scholidonline_as_list_scalar(x),
    convert = .scholidonline_as_character_scalar(x),
    rlang::abort(paste0("Unknown operation: `", operation, "`."))
  )
}
