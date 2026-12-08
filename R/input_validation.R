# Input validation helpers for scholidonline


# Level 1 function (functions called by exported functions) definitions --------


#' Validate identifier input vector
#'
#' @description
#' Internal helper for validating inputs expected to be character vectors of
#' identifiers.
#'
#' @param x An input expected to be a character vector.
#' @param arg Name of the argument, used in error messages.
#'
#' @return Invisibly returns `NULL` if validation succeeds.
#'
#' @noRd
.scholidonline_check_x <- function(
    x,
    arg = "x"
) {
  if (missing(x)) {
    rlang::abort(
      paste0("`", arg, "` is required.")
    )
  }
  
  if (is.null(x)) {
    rlang::abort(
      paste0("`", arg, "` must not be NULL.")
    )
  }
  
  if (is.data.frame(x)) {
    rlang::abort(
      paste0("`", arg, "` must not be a data frame.")
    )
  }
  
  if (!is.atomic(x) || !is.character(x)) {
    cls <- paste(class(x), collapse = "/")
    rlang::abort(
      paste0("`", arg, "` must be a character vector, not ", cls, ".")
    )
  }
  
  invisible(NULL)
}


#' Lookup allowed providers for a conversion pair
#'
#' @description
#' Internal helper that returns the providers registered for a conversion
#' from `from` to `to`, including `"auto"` where applicable.
#'
#' @param from A single source identifier type string.
#' @param to A single target identifier type string.
#'
#' @return A character vector of provider names.
#'
#' @noRd
.scholidonline_conversion_providers <- function(
    from,
    to
) {
  reg <- .scholidonline_registry()
  meta <- reg[[from]]$convert[[to]]

  if (is.null(meta)) {
    stop(
      "Unsupported conversion: ",
      from,
      " -> ",
      to,
      ".",
      call. = FALSE
    )
  }

  meta$providers
}


#' Validate provider argument
#'
#' @description
#' Internal helper that validates a provider argument against a set of
#' allowed providers.
#'
#' This function performs strict validation only. It does not modify or
#' normalize the input.
#'
#' @param provider A candidate provider string.
#' @param arg Name of the argument used in error messages.
#' @param choices Character vector of allowed providers.
#'
#' @return Invisibly returns `NULL` if validation succeeds.
#'
#' @noRd
.scholidonline_check_provider <- function(
    provider,
    arg = "provider",
    choices
) {
  
  if (!is.character(provider) || length(provider) != 1L ||
      is.na(provider) || !nzchar(provider)) {
    rlang::abort(
      paste0("`", arg, "` must be a single, non-empty character string.")
    )
  }
  
  if (!is.character(choices) || length(choices) == 0L ||
      anyNA(choices) || any(!nzchar(choices))) {
    rlang::abort(
      "`choices` must be a non-empty character vector ",
      "without missing or empty values."
    )
  }
  
  if (!provider %in% choices) {
    rlang::abort(
      paste0(
        "`", arg, "` must be one of: ",
        paste0("`", choices, "`", collapse = ", "),
        "."
      )
    )
  }
  
  invisible(NULL)
}


#' Validate a quiet flag
#'
#' Internal helper used to validate `quiet` arguments in front-end
#' functions.
#'
#' @param quiet Logical flag indicating whether warnings/messages should
#'   be suppressed.
#' @param arg Name of the calling argument.
#'
#' @return Invisibly returns `NULL` if validation succeeds.
#'
#' @details
#' Ensures that the `quiet` argument is a single logical value.
#'
#' @noRd
.scholidonline_check_quiet <- function(
    quiet,
    arg = "quiet"
) {
  if (!is.logical(quiet) || length(quiet) != 1L || is.na(quiet)) {
    rlang::abort(
      paste0("`", arg, "` must be a single TRUE or FALSE value.")
    )
  }

  invisible(NULL)
}


#' Check that the target type of a conversion was given
#'
#' @description
#' `id_convert()` has no default target type. This check comes before
#' `match.arg()`, which would turn a `NULL` into the first type in
#' `scholidonline_types()` and convert to that.
#'
#' @param to The `to` argument of `id_convert()`.
#'
#' @return Invisibly returns `NULL` if validation succeeds.
#'
#' @noRd
.scholidonline_check_to <- function(
    to
) {
  if (missing(to)) {
    rlang::abort(
      "`to` is required: the identifier type to convert to, such as \"doi\"."
    )
  }

  if (!is.character(to) || length(to) != 1L || is.na(to)) {
    rlang::abort(
      "`to` must be a single identifier type string, such as \"doi\"."
    )
  }

  invisible(NULL)
}


#' Check whether `type` and `provider` are compatible
#'
#' Validates that a given identifier `type` can be used with a given
#' `provider`, according to the internal Scholidonline registry returned
#' by .scholidonline_registry().
#'
#' This function assumes that `type` and `provider` have already passed
#' general input validation (for example via `match.arg()`). It only checks
#' whether the combination is allowed by the registry.
#'
#' The special value `"auto"` is treated like any other provider value and
#' is valid only if it appears in the registry for the given `type`.
#'
#' @param type A length-1 character string giving the identifier type.
#' @param provider A length-1 character string giving the provider.
#'
#' @return `TRUE` invisibly if the combination is valid.
#'
#' @noRd
.scholidonline_check_type_provider <- function(
    type,
    provider
) {
  reg <- .scholidonline_registry()
  
  if (identical(type, "auto")) {
    invisible(NULL)
    return()
  }
  
  allowed_providers <- unique(c(
    reg[[type]][["exists"]][["providers"]],
    reg[[type]][["links"]][["providers"]],
    unlist(
      lapply(
        reg[[type]][["convert"]],
        function(x) x[["providers"]]
      ),
      use.names = FALSE
    )
  ))
  
  if (!provider %in% allowed_providers) {
    rlang::abort(
      paste0(
        "Provider '", provider, "' is not supported for type '",
        type, "'. Allowed providers are: ",
        paste(allowed_providers, collapse = ", "),
        "."
      )
    )
  }
  
  invisible(NULL)
}


#' Check that an explicit `type` supports an operation
#'
#' @description
#' With `type = "auto"`, an element whose type lacks the operation gives the
#' operation's empty result. With an explicit `type`, asking for an operation
#' the type doesn't have is an argument error.
#'
#' @param type A single identifier type string, or `"auto"`.
#' @param operation A single operation string: `"exists"`, `"meta"` or
#'   `"links"`.
#'
#' @return Invisibly returns `NULL` if validation succeeds.
#'
#' @noRd
.scholidonline_check_type_operation <- function(
    type,
    operation
) {
  if (identical(type, "auto")) {
    return(invisible(NULL))
  }

  if (is.null(.scholidonline_registry()[[type]][[operation]])) {
    rlang::abort(
      paste0(
        "Operation `",
        operation,
        "` not supported for type `",
        type,
        "`."
      )
    )
  }

  invisible(NULL)
}


#' Return all providers defined in the registry
#'
#' Extracts all providers from the internal Scholidonline registry returned
#' by .scholidonline_registry().
#'
#' Providers are collected across `exists`, `links`, and all `convert`
#' entries, deduplicated, sorted, and returned. The value `"auto"` is
#' always removed because it represents a dispatch mode rather than a
#' real provider.
#'
#' @return A character vector of provider names.
#'
#' @noRd
.scholidonline_providers <- function() {
  reg <- .scholidonline_registry()
  providers <- unlist(
    lapply(reg, function(type_entry) {
      c(
        type_entry[["exists"]][["providers"]],
        type_entry[["links"]][["providers"]],
        unlist(
          lapply(
            type_entry[["convert"]],
            function(convert_entry) convert_entry[["providers"]]
          ),
          use.names = FALSE
        )
      )
    }),
    use.names = FALSE
  )
  
  providers <- sort(unique(providers))
  providers <- setdiff(providers, "auto")
  
  providers
}


#' Validate a scholidonline conversion pair
#'
#' @description
#' Internal helper used by the scholidonline engine to validate that a
#' conversion between two identifier types is supported.
#'
#' This helper checks whether a conversion from `from` to `to` is defined in
#' the central registry. If the conversion is not available, a descriptive
#' error is thrown.
#'
#' Identity mappings (i.e. `from == to`) are always considered valid and are
#' returned without further checks.
#'
#' @param from A single source identifier type string.
#' @param to A single target identifier type string.
#'
#' @return Invisibly returns `TRUE` if the conversion is valid.
#'
#' @noRd
.scholidonline_check_conversion_pair <- function(
    from,
    to
) {
  reg <- .scholidonline_registry()
  
  if (identical(from, to)) {
    return(invisible(TRUE))
  }
  
  if (is.null(reg[[from]]$convert[[to]])) {
    stop(
      "Unsupported conversion: ",
      from,
      " -> ",
      to,
      ".",
      call. = FALSE
    )
  }
  
  invisible(TRUE)
}


#' Validate a scalar character input
#'
#' @description
#' Internal helper used to enforce that an input argument is a single,
#' non-missing character string.
#'
#' This helper is typically used in provider implementations and dispatchers
#' to validate normalized identifier inputs before further processing.
#'
#' @param x The value to validate.
#' @param arg A single string giving the argument name, used in error messages.
#'
#' @return Invisibly returns `x` if validation succeeds.
#'
#' @noRd
.scholidonline_check_scalar_chr <- function(
    x,
    arg = "x"
) {
  if (!is.character(x) || length(x) != 1L || is.na(x)) {
    stop(
      "`",
      arg,
      "` must be a single, non-missing character string.",
      call. = FALSE
    )
  }
  
  invisible(x)
}


#' Prepare normalized identifier inputs for engine dispatch
#'
#' @description
#' Internal helper that resolves identifier types, normalizes inputs, and
#' returns a mask of usable elements for unary and binary front-end functions.
#' Each type's identifiers are normalized together, in one call to
#' `scholid::normalize_scholid()`.
#'
#' @param x A character vector of identifiers.
#' @param type A single identifier type string, or `"auto"` to infer the type
#'   for each element of `x`.
#' @param to An optional single target identifier type string. When non-`NULL`
#'   and `type = "auto"`, inferred source types are restricted to values that
#'   can be converted to `to`.
#'
#' @return A list with elements `type_vec`, `x_norm`, `ok`, and `ok_idx`.
#'
#' @noRd
.scholidonline_prepare_inputs <- function(
    x,
    type = "auto",
    to = NULL
) {
  n <- length(x)

  if (identical(type, "auto")) {
    type_vec <- .scholidonline_detect_types(x = x)

    if (!is.null(to)) {
      reg <- .scholidonline_registry()
      convertible <- names(reg)[vapply(
        X = names(reg),
        FUN = function(from) {
          identical(from, to) || !is.null(reg[[from]]$convert[[to]])
        },
        FUN.VALUE = logical(1)
      )]

      type_vec[!type_vec %in% convertible] <- NA_character_
    }
  } else {
    type_vec <- rep(
      x = type,
      times = n
    )
  }

  x_norm <- rep(
    x = NA_character_,
    times = n
  )

  for (type_i in unique(type_vec[!is.na(type_vec)])) {
    idx <- which(type_vec == type_i & !is.na(x))

    x_norm[idx] <- scholid::normalize_scholid(
      x = x[idx],
      type = type_i
    )
  }

  ok <- !is.na(x_norm) & !is.na(type_vec)

  list(
    type_vec = type_vec,
    x_norm = x_norm,
    ok = ok,
    ok_idx = which(ok)
  )
}


#' Detect online-capable identifier types
#'
#' @description
#' Internal helper for auto-mode type inference. Detects types with
#' `scholid::detect_scholid_type()` and keeps only the online types this
#' package supports.
#'
#' @param x A character vector of identifiers.
#'
#' @return A character vector of the same length as `x`, with online type names
#'   or `NA_character_` when no supported online type can be inferred.
#'
#' @noRd
.scholidonline_detect_types <- function(x) {
  detected <- scholid::detect_scholid_type(x = x)
  detected[!detected %in% scholidonline_types()] <- NA_character_
  detected
}
