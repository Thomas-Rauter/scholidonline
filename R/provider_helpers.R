# Request helpers for endpoints that several provider functions share. They
# send their requests through the HTTP layer in R/http_helpers.R.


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
