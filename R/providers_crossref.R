#' Crossref: check whether a DOI exists
#'
#' @param x A single, normalized DOI string.
#' @param ... Unused.
#' @param quiet Logical.
#'
#' @return A single logical value.
#'
#' @noRd
.exists_doi_crossref <- function(
    x,
    ...,
    quiet = FALSE
) {
  
  .scholidonline_check_scalar_chr(x = x)
  
  url <- .scholidonline_url(
    base = .scholidonline_endpoint$crossref_works,
    path = x
  )
  
  .scholidonline_http_exists(
    url = url,
    service = "crossref",
    quiet = quiet
  )
}


#' Crossref: return identifiers linked to a DOI
#'
#' @description
#' Provider adapter returning the identifiers that a DOI's Crossref record
#' relates to the same work, such as its preprint, another version or a
#' translation (`.crossref_same_work_relations`). Relations to other works,
#' such as references and reviews, are left out, and so are identifiers of a
#' type this package doesn't support, such as URIs. Crossref records hold no
#' PMID or PMCID of the work itself.
#'
#' @param x A single, normalized DOI string.
#' @param ... Unused.
#' @param quiet Logical; if `TRUE`, suppress provider warnings/messages.
#'
#' @return A data.frame with columns `linked_type`, `linked_value`,
#'   `provider`, or an empty data.frame without links.
#'
#' @noRd
.links_doi_crossref <- function(
    x,
    ...,
    quiet = FALSE
) {
  .scholidonline_check_scalar_chr(x = x)

  json <- .scholidonline_http_json(
    url = .scholidonline_url(
      base = .scholidonline_endpoint$crossref_works,
      path = x
    ),
    service = "crossref",
    quiet = quiet,
    silent_404 = TRUE
  )

  if (!is.list(json) || !is.list(json[["message"]])) {
    return(data.frame())
  }

  .crossref_same_work_links(relation = json[["message"]][["relation"]])
}


#' Crossref: retrieve metadata for a DOI
#'
#' @description
#' Provider implementation for retrieving metadata for a DOI using the
#' Crossref API.
#'
#' @param x A single, normalized DOI string.
#' @param ... Unused.
#' @param quiet Logical; if `TRUE`, suppress provider warnings/messages where
#'   possible.
#'
#' @return A data.frame containing metadata for the DOI.
#'
#' @noRd
.meta_doi_crossref <- function(
    x,
    ...,
    quiet = FALSE
) {
  .scholidonline_check_scalar_chr(x = x)

  json <- .scholidonline_http_json(
    url = .scholidonline_url(
      base = .scholidonline_endpoint$crossref_works,
      path = x
    ),
    service = "crossref",
    quiet = quiet,
    silent_404 = TRUE
  )

  if (!is.list(json) || !is.list(json[["message"]])) {
    return(data.frame())
  }

  .scholidonline_doi_meta_row(
    rec = json[["message"]],
    doi = x,
    provider = "crossref"
  )
}


# Helpers ----------------------------------------------------------------------


#' Relations between instances of the same work
#'
#' @description
#' Crossref's intra-work relation types, written as its REST API writes
#' them. Its schema (https://www.crossref.org/schemas/relations.xsd)
#' describes them as "relations between items that are essentially the same
#' work but may differ in some way that impacts citation, for example a
#' difference in format, language, or revision". Inter-work relations, such
#' as `references`, `has-review` and `is-supplemented-by`, are left out.
#'
#' @noRd
.crossref_same_work_relations <- c(
  "is-translation-of",
  "has-translation",
  "is-preprint-of",
  "has-preprint",
  "is-manuscript-of",
  "has-manuscript",
  "is-expression-of",
  "has-expression",
  "is-manifestation-of",
  "has-manifestation",
  "is-replaced-by",
  "replaces",
  "is-same-as",
  "is-identical-to",
  "is-variant-form-of",
  "is-original-form-of",
  "is-version-of",
  "has-version",
  "is-format-of",
  "has-format"
)


#' Read the same-work links of a Crossref record
#'
#' @description
#' Each relation entry names its identifier's type in `id-type`. Entries of
#' a type that is also a scholidonline type, such as `doi` or `arxiv`, are
#' kept and normalized with scholid; an identifier scholid rejects is left
#' out, as are repeated ones.
#'
#' @param relation The `relation` object of a Crossref work, parsed without
#'   simplification: one list of entries per relation type.
#'
#' @return A data.frame with columns `linked_type`, `linked_value` and
#'   `provider`, or an empty data.frame without links.
#'
#' @noRd
.crossref_same_work_links <- function(relation) {
  entries <- unlist(
    unname(relation[intersect(names(relation), .crossref_same_work_relations)]),
    recursive = FALSE
  )

  type <- vapply(
    entries,
    .crossref_relation_field,
    character(1),
    field = "id-type"
  )
  id <- vapply(
    entries,
    .crossref_relation_field,
    character(1),
    field = "id"
  )
  value <- rep(NA_character_, length(id))

  for (id_type in intersect(type, scholidonline_types())) {
    idx <- which(type == id_type & !is.na(id))
    value[idx] <- scholid::normalize_scholid(
      x = id[idx],
      type = id_type
    )
  }

  keep <- !is.na(value) & !duplicated(paste(type, value))

  if (!any(keep)) {
    return(data.frame())
  }

  data.frame(
    linked_type = type[keep],
    linked_value = value[keep],
    provider = "crossref",
    stringsAsFactors = FALSE
  )
}


#' Read one field of a Crossref relation entry
#'
#' @param entry A relation entry, a list with `id-type`, `id` and
#'   `asserted-by`.
#' @param field The field name.
#'
#' @return A single non-empty string, or `NA_character_`.
#'
#' @noRd
.crossref_relation_field <- function(
    entry,
    field
) {
  value <- if (is.list(entry)) entry[[field]]

  if (
    !is.character(value) ||
      length(value) != 1L ||
      is.na(value) ||
      !nzchar(value)
  ) {
    return(NA_character_)
  }

  value
}
