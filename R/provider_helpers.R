# Helpers that several provider functions share: requests to shared
# endpoints, which go through the HTTP layer in R/http_helpers.R, and the
# metadata row of a DOI record.


#' Europe PMC search helper
#'
#' @description
#' Internal helper for querying the Europe PMC REST search API.
#'
#' This function constructs and executes a search query against Europe PMC and
#' returns the parsed JSON response. It is used by provider implementations for
#' identifier conversion and metadata retrieval.
#'
#' The helper supports a minimal subset of query parameters via `...`, notably:
#' - `pageSize`: number of results to return (default: 1)
#' - `format`: response format (default: `"json"`)
#'
#' @param query A single search query string.
#' @param ... Additional query parameters passed to the API.
#' @param quiet Logical; if `TRUE`, suppress warnings on failed requests.
#'
#' @return A parsed JSON object (list), or `NULL` on failure.
#'
#' @importFrom rlang %||%
#'
#' @noRd
.scholidonline_epmc_search <- function(query, ..., quiet = FALSE) {
  dots <- list(...)
  page_size <- dots$pageSize %||% 1L
  format <- dots$format %||% "json"

  .scholidonline_http_json(
    url = .scholidonline_url(
      base = .scholidonline_endpoint$epmc_search,
      query = list(query = query, format = format, pageSize = page_size)
    ),
    service = "epmc",
    quiet = quiet
  )
}


#' Query the NCBI PMC ID conversion API
#'
#' @description
#' Internal helper used by scholidonline provider implementations to query
#' the NCBI PMC ID conversion API.
#'
#' This helper performs a request to the PMC `idconv` endpoint and returns
#' the parsed JSON response. It is typically used to retrieve mappings
#' between identifiers such as PMCID, PMID, and DOI.
#'
#' Additional query parameters can be supplied via `...` and are forwarded
#' to the API request.
#'
#' @param ids A character vector of identifiers to convert, at most
#'   `.scholidonline_max_ids$ncbi`.
#' @param ... Additional query parameters passed to the API.
#' @param quiet A single logical value; if `TRUE`, suppress warnings on
#'   failed HTTP requests.
#'
#' @return A parsed JSON object (list), or `NULL` on failure.
#'
#' @noRd
.scholidonline_pmc_idconv <- function(
    ids,
    ...,
    quiet = FALSE
) {
  .scholidonline_http_json(
    url = .scholidonline_url(
      base = .scholidonline_endpoint$ncbi_idconv,
      query = c(list(format = "json", ids = ids), list(...))
    ),
    service = "ncbi",
    quiet = quiet
  )
}


#' Query the NCBI PubMed ESummary API
#'
#' @description
#' Internal helper used by scholidonline provider implementations to query
#' the NCBI Entrez ESummary API for PubMed records.
#'
#' This helper performs a request to the PubMed `esummary` endpoint and
#' returns the parsed JSON response. It is typically used to retrieve
#' structured metadata summaries for one or more PubMed identifiers.
#'
#' Additional query parameters can be supplied via `...` and are forwarded
#' to the API request.
#'
#' @param id A character vector of PubMed identifiers, at most
#'   `.scholidonline_max_ids$ncbi`.
#' @param ... Additional query parameters passed to the API.
#' @param quiet A single logical value; if `TRUE`, suppress warnings on
#'   failed HTTP requests.
#'
#' @return A parsed JSON object (list), or `NULL` on failure.
#'
#' @noRd
.scholidonline_esummary_pubmed <- function(
    id,
    ...,
    quiet = FALSE
) {
  .scholidonline_http_json(
    url = .scholidonline_url(
      base = .scholidonline_endpoint$ncbi_esummary,
      query = c(list(db = "pubmed", id = id, retmode = "json"), list(...))
    ),
    service = "ncbi",
    quiet = quiet
  )
}


#' Build a metadata row from a Crossref work or a CSL JSON record
#'
#' @description
#' Crossref works and the CSL JSON records that doi.org serves name their
#' fields alike. Crossref gives `title` and `container-title` as arrays,
#' which can be empty (a bioRxiv preprint has no `container-title`), and CSL
#' JSON gives strings or arrays, so each column takes the first non-empty
#' value. The year is the first date part of `issued`.
#'
#' @param rec The record, parsed without simplification.
#' @param doi The DOI that was looked up, for a record without `DOI`.
#' @param provider The provider name for the `provider` column.
#'
#' @return A one-row data.frame with the metadata columns.
#'
#' @noRd
.scholidonline_doi_meta_row <- function(
    rec,
    doi,
    provider
) {
  rec_doi <- .scholidonline_first_text(rec[["DOI"]])

  data.frame(
    title = .scholidonline_first_text(rec[["title"]]),
    year = .scholidonline_csl_year(rec[["issued"]]),
    container = .scholidonline_first_text(rec[["container-title"]]),
    doi = if (is.na(rec_doi)) doi else rec_doi,
    pmid = NA_character_,
    pmcid = NA_character_,
    url = .scholidonline_first_text(rec[["URL"]]),
    provider = provider,
    stringsAsFactors = FALSE
  )
}


#' First non-empty string of a JSON value
#'
#' @param value A string, an array of strings parsed as a list, or `NULL`.
#'
#' @return A single string, or `NA_character_` if `value` has none.
#'
#' @noRd
.scholidonline_first_text <- function(value) {
  for (item in as.list(value)) {
    if (
      is.character(item) &&
        length(item) == 1L &&
        !is.na(item) &&
        nzchar(item)
    ) {
      return(item)
    }
  }

  NA_character_
}


#' Year of a CSL date
#'
#' @param issued A CSL date object, such as `issued`, whose `date-parts` hold
#'   one array per date, year first. The year is null for a work without a
#'   date.
#'
#' @return A single integer, or `NA_integer_`.
#'
#' @noRd
.scholidonline_csl_year <- function(issued) {
  parts <- if (is.list(issued)) issued[["date-parts"]]
  first <- if (length(parts) >= 1L) parts[[1L]]
  year <- if (length(first) >= 1L) first[[1L]]

  if (length(year) != 1L || !(is.numeric(year) || is.character(year))) {
    return(NA_integer_)
  }

  suppressWarnings(as.integer(year))
}
