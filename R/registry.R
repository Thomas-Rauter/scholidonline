# scholidonline identifier registry
#
# Which identifier types the package supports, which operations each type
# has, and which providers serve each operation. Edit
# `.scholidonline_registry_spec`; the registry is derived from it once, when
# the package is built (see the end of this file).


#' Registry specification
#'
#' @description
#' Declares each supported identifier type, its operations and their
#' providers. `.scholidonline_build_registry()` derives everything else.
#'
#' Each element is named by type and lists operations. `exists`, `links` and
#' `meta` give the providers of that operation; `convert` is a named list
#' giving the providers for each target type. The first provider is the
#' default for `provider = "auto"`. Leave out `"auto"` and the dispatcher
#' names, which the builder adds.
#'
#' @noRd
.scholidonline_registry_spec <- list(
  arxiv = list(
    exists = "arxiv",
    links = "arxiv",
    meta = "arxiv"
  ),
  assembly = list(
    exists = "ncbi",
    meta = "ncbi"
  ),
  bioproject = list(
    exists = "ncbi",
    meta = "ncbi"
  ),
  doi = list(
    exists = c("doi.org", "crossref"),
    links = "crossref",
    meta = c("crossref", "doi.org"),
    convert = list(
      pmid = c("ncbi", "epmc"),
      pmcid = c("ncbi", "epmc")
    )
  ),
  geo = list(
    exists = "ncbi",
    meta = "ncbi"
  ),
  openalex = list(
    exists = "openalex",
    links = "openalex",
    meta = "openalex",
    convert = list(
      doi = "openalex",
      pmid = "openalex"
    )
  ),
  orcid = list(
    exists = "orcid",
    links = "orcid",
    meta = "orcid"
  ),
  pmcid = list(
    exists = c("ncbi", "epmc"),
    links = c("ncbi", "epmc"),
    meta = c("ncbi", "epmc"),
    convert = list(
      pmid = c("ncbi", "epmc"),
      doi = c("ncbi", "epmc")
    )
  ),
  pmid = list(
    exists = c("ncbi", "epmc"),
    links = c("ncbi", "epmc"),
    meta = c("ncbi", "epmc"),
    convert = list(
      doi = c("ncbi", "epmc"),
      pmcid = c("ncbi", "epmc")
    )
  ),
  refseq = list(
    exists = "ncbi",
    meta = "ncbi"
  ),
  ror = list(
    exists = "ror",
    meta = "ror"
  ),
  sra = list(
    exists = "ncbi",
    meta = "ncbi"
  ),
  uniprot = list(
    exists = "uniprot",
    meta = "uniprot"
  )
)


#' Supported scholidonline identifier types
#'
#' @description
#' Return the set of identifier types supported by the scholidonline package.
#'
#' This is the set of identifier types for which scholidonline provides
#' registry-backed functionality. Available operations vary by type; use
#' [scholidonline_capabilities()] to see which of existence checks,
#' metadata retrieval, link discovery, and identifier conversion are
#' supported for each type.
#'
#' @return A character vector of supported identifier type strings.
#'
#' @examples
#' scholidonline_types()
#' "doi" %in% scholidonline_types()
#'
#' @export
scholidonline_types <- function() {
    names(.scholidonline_registry())
}


# Level 1 function (functions called by exported functions) definitions --------


#' scholidonline registry
#'
#' @description
#' Internal accessor for the registry, which the engines,
#' `scholidonline_types()` and `scholidonline_capabilities()` read. The
#' registry is built from `.scholidonline_registry_spec` once, when the
#' package is built. Tests substitute a registry by mocking this function.
#'
#' @return
#' A named list with one element per identifier type, ordered alphabetically.
#' Each element holds an operation block for each of `exists`, `links` and
#' `meta` that the type supports, and `convert`, a named list, possibly
#' empty, with an operation block per target type. An operation block is a
#' list of:
#'
#' \itemize{
#'   \item \code{providers}: \code{"auto"} followed by the providers
#'   \item \code{default_provider}: the provider used when
#'     \code{provider = "auto"}
#'   \item \code{dispatcher}: the name of the dispatcher function,
#'     \code{.<operation>_<type>} or \code{.convert_<from>_to_<to>}
#' }
#'
#' @noRd
.scholidonline_registry <- function() {
  .scholidonline_registry_data
}


#' Read existence-check metadata from a registry object
#'
#' @param type A single identifier type string.
#' @param reg A scholidonline registry object.
#'
#' @return A list with `providers` and `default_provider`.
#'
#' @noRd
.scholidonline_registry_exists_meta <- function(
    type,
    reg = .scholidonline_registry()
) {
  meta <- reg[[type]]$exists

  if (is.null(meta)) {
    rlang::abort(
      paste0("Existence checking is not supported for `", type, "`.")
    )
  }

  meta
}


#' Get existence-check metadata for an identifier type
#'
#' @param type A single identifier type string.
#'
#' @return A list with `providers` and `default_provider`.
#'
#' @noRd
.scholidonline_exists_meta <- function(type) {
  type <- .scholidonline_match_type(type, arg = "type")
  .scholidonline_registry_exists_meta(type)
}


#' Read conversion metadata from a registry object
#'
#' @param from A single source identifier type string.
#' @param to A single target identifier type string.
#' @param reg A scholidonline registry object.
#'
#' @return A list with `providers` and `default_provider`.
#'
#' @noRd
.scholidonline_registry_conversion_meta <- function(
    from,
    to,
    reg = .scholidonline_registry()
) {
  meta <- reg[[from]]$convert[[to]]

  if (is.null(meta)) {
    rlang::abort(
      paste0("Unsupported conversion: ", from, " -> ", to, ".")
    )
  }

  meta
}


#' Get conversion metadata for a source/target type pair
#'
#' @param from A single source identifier type string.
#' @param to A single target identifier type string.
#'
#' @return A list with `providers` and `default_provider`.
#'
#' @noRd
.scholidonline_conversion_meta <- function(
    from,
    to
) {
  from <- .scholidonline_match_type(from, arg = "from")
  to   <- .scholidonline_match_type(to, arg = "to")
  .scholidonline_registry_conversion_meta(from, to)
}


# Level 2 function (functions called by level 1 functions) definitions ---------


#' Match and validate a scholidonline identifier type
#'
#' @description
#' Internal helper used to validate and normalize identifier type arguments
#' such as `from` and `to`.
#'
#' This function matches the input against the set of supported identifier
#' types defined by `scholidonline_types()` using `match.arg()`, ensuring that
#' only valid types are accepted.
#'
#' @param x A single character string specifying an identifier type.
#' @param arg Name of the argument being validated (used for error messages).
#'
#' @return A single, validated identifier type string.
#'
#' @noRd
.scholidonline_match_type <- function(
    x,
    arg = "x"
) {
  
  if (!is.character(x) || length(x) != 1L || is.na(x)) {
    stop(
      "`", arg, "` must be a single, non-missing character string.",
      call. = FALSE
    )
  }
  
  match.arg(
    arg = x,
    choices = scholidonline_types()
  )
}


# Registry construction (runs once, when the package is built) -----------------


#' Build the registry from its specification
#'
#' @description
#' Internal helper that expands a registry specification into the registry
#' that `.scholidonline_registry()` returns. It adds `"auto"` to each
#' operation's providers, makes the first provider the default, derives the
#' dispatcher names, gives every type a `convert` list, and sorts the types.
#'
#' @param spec A list in the form of `.scholidonline_registry_spec`.
#'
#' @return A registry, as described for `.scholidonline_registry()`.
#'
#' @noRd
.scholidonline_build_registry <- function(
    spec
) {
  reg <- lapply(
    X = names(spec),
    FUN = function(type) {
      ops <- spec[[type]]
      entry <- list()

      for (op in setdiff(names(ops), "convert")) {
        entry[[op]] <- .scholidonline_registry_block(
          providers = ops[[op]],
          dispatcher = paste0(".", op, "_", type)
        )
      }

      targets <- names(ops$convert)
      entry$convert <- lapply(
        X = targets,
        FUN = function(to) {
          .scholidonline_registry_block(
            providers = ops$convert[[to]],
            dispatcher = paste0(".convert_", type, "_to_", to)
          )
        }
      )
      names(entry$convert) <- targets

      entry
    }
  )
  names(reg) <- names(spec)

  reg[order(names(reg), method = "radix")]
}


#' Make one operation block of the registry
#'
#' @param providers A character vector of providers, the default first.
#' @param dispatcher A single dispatcher function name.
#'
#' @return A list with `providers` (`"auto"` first), `default_provider` and
#'   `dispatcher`.
#'
#' @noRd
.scholidonline_registry_block <- function(
    providers,
    dispatcher
) {
  list(
    providers = c("auto", providers),
    default_provider = providers[[1L]],
    dispatcher = dispatcher
  )
}


#' The registry, built from `.scholidonline_registry_spec`
#'
#' @noRd
.scholidonline_registry_data <- .scholidonline_build_registry(
  spec = .scholidonline_registry_spec
)
