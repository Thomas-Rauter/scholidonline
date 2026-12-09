# The HTTP layer
#
# Every request the package sends goes through .scholidonline_http_perform().
# It throttles the service (R/rate_limit.R), adds the query parameters the
# service asks clients to send (NCBI's tool, the contact email and the NCBI
# API key, from the options read in .scholidonline_service_query()), and the
# request it sends carries the package's User-Agent and a timeout
# (.scholidonline_request() in R/http-wrappers.R). A request that the service
# turns away with HTTP 429 or 503 is sent once more, after the wait the
# service asks for. A request that fails for any reason gives NULL, never an
# error. Providers build URLs with .scholidonline_url(), which percent-encodes
# every path segment and query value, and read the answer with
# .scholidonline_http_json(), .scholidonline_http_exists() or
# .scholidonline_http_string_from_response(). Batch providers split long
# inputs with .scholidonline_in_chunks().


# Constants --------------------------------------------------------------------


#' Request timeout
#'
#' @description
#' Seconds a request may take before it counts as failed. It bounds a
#' stalled connection, which would otherwise hang the call.
#'
#' @noRd
.scholidonline_http_timeout <- 60


#' Statuses after which a request is sent once more
#'
#' @description
#' HTTP 429 (too many requests) and 503 (service unavailable) say that the
#' service turned the request away for now, not that the request is wrong.
#' NCBI answers 429 with `Retry-After: 2` when requests arrive faster than
#' its rate limit, and Europe PMC answers 503 for a moment now and then.
#'
#' @noRd
.scholidonline_http_retry_statuses <- c(429L, 503L)


#' Longest wait before a request is sent once more
#'
#' @description
#' Seconds. A service that asks for a longer wait in its `Retry-After`
#' header gets no second request, so that one call never stalls for long.
#'
#' @noRd
.scholidonline_http_retry_max_wait <- 10


#' Wait before a request is sent once more, if the service doesn't say
#'
#' @description
#' Seconds, for a response without a `Retry-After` header.
#'
#' @noRd
.scholidonline_http_retry_default_wait <- 1


#' Service endpoints
#'
#' @description
#' Base URLs of the service APIs the package calls. Paths and queries are
#' added with `.scholidonline_url()`.
#'
#' @noRd
.scholidonline_endpoint <- list(
  arxiv_query = "https://export.arxiv.org/api/query",
  crossref_works = "https://api.crossref.org/works",
  doi_org = "https://doi.org",
  epmc_search = "https://www.ebi.ac.uk/europepmc/webservices/rest/search",
  ncbi_esearch = "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esearch.fcgi",
  ncbi_esummary = "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esummary.fcgi",
  ncbi_idconv = "https://pmc.ncbi.nlm.nih.gov/tools/idconv/api/v1/articles/",
  openalex = "https://api.openalex.org",
  orcid = "https://pub.orcid.org/v3.0",
  ror = "https://api.ror.org/v2/organizations",
  uniprot = "https://rest.uniprot.org/uniprotkb"
)


#' Most identifiers sent in one request
#'
#' @description
#' Batch providers split longer inputs into chunks of at most this many
#' identifiers. `ncbi` covers ESummary and the PMC ID Converter, which
#' answers HTTP 400 to more than 200 identifiers. `ncbi_doi_search` covers
#' the DOIs joined into one ESearch term, which goes in the URL. `arxiv`
#' covers the `id_list` of the arXiv API.
#'
#' @noRd
.scholidonline_max_ids <- list(
  arxiv = 100L,
  ncbi = 200L,
  ncbi_doi_search = 50L
)


#' Service names in messages
#'
#' @description
#' The label each provider's service has in warnings, by provider name as
#' in the registry.
#'
#' @noRd
.scholidonline_service_labels <- c(
  arxiv = "arXiv",
  crossref = "Crossref",
  doi.org = "DOI.org",
  epmc = "Europe PMC",
  ncbi = "NCBI",
  openalex = "OpenAlex",
  orcid = "ORCID",
  ror = "ROR",
  uniprot = "UniProt"
)


#' Name the package gives itself to NCBI
#'
#' @description
#' The `tool` parameter that NCBI asks applications to send with every
#' request: the application's name, without spaces.
#'
#' @noRd
.scholidonline_ncbi_tool <- "scholidonline"


# Level 1 function (functions called by provider functions) definitions --------


#' Build a request URL
#'
#' @description
#' Appends path segments and a query to a base URL. Every segment and query
#' value is percent-encoded, so an identifier always reaches the service as
#' one literal value, whatever characters it contains. A query value with
#' several elements becomes a comma-separated list. `NULL` query values are
#' dropped.
#'
#' @param base A single base URL, without a trailing slash when `path` is
#'   given.
#' @param path Optional character vector of path segments.
#' @param query Optional named list of query values.
#'
#' @return A single URL string.
#'
#' @noRd
.scholidonline_url <- function(
    base,
    path = NULL,
    query = NULL
) {
  url <- base

  if (length(path) > 0L) {
    url <- paste0(
      url,
      "/",
      paste(.scholidonline_url_encode(path), collapse = "/")
    )
  }

  .scholidonline_url_add_query(
    url = url,
    query = query
  )
}


#' Perform a GET request and parse its JSON body
#'
#' @param url A single URL string, as built by `.scholidonline_url()`.
#' @param service The provider whose service is called, as in the registry
#'   (for example `"ncbi"`). It selects the throttle and the label in
#'   warnings.
#' @param quiet Logical; if `TRUE`, suppress warnings.
#' @param headers Optional named character vector of request headers.
#' @param silent_404 If `TRUE`, HTTP 404 returns `NULL` without a warning.
#' @param simplifyVector Passed to `httr2::resp_body_json()`.
#'
#' @return Parsed JSON, or `NULL` when the request failed, the status was not
#'   2xx, or the body is not JSON. Each of these warns unless `quiet` is
#'   `TRUE` (or, for 404, `silent_404` is).
#'
#' @noRd
.scholidonline_http_json <- function(
    url,
    service,
    quiet,
    headers = NULL,
    silent_404 = FALSE,
    simplifyVector = FALSE
) {
  resp <- .scholidonline_http_perform(
    url = url,
    service = service,
    quiet = quiet,
    headers = headers
  )
  provider_label <- .scholidonline_service_label(service)

  if (is.null(resp)) {
    .scholidonline_http_warn_failed(
      provider_label = provider_label,
      quiet = quiet
    )
    return(NULL)
  }

  status <- .scholidonline_resp_status(resp = resp)

  if (silent_404 && status == 404L) {
    return(NULL)
  }

  if (status < 200L || status >= 300L) {
    .scholidonline_http_warn_status(
      provider_label = provider_label,
      status = status,
      quiet = quiet,
      hint = .scholidonline_http_status_hint(
        url = url,
        status = status
      )
    )
    return(NULL)
  }

  args <- list(resp = resp)

  if (!identical(simplifyVector, FALSE)) {
    args$simplifyVector <- simplifyVector
  }

  json <- tryCatch(
    do.call(.scholidonline_resp_body_json, args),
    error = function(e) NULL
  )

  if (is.null(json) && !isTRUE(quiet)) {
    rlang::warn(
      paste0(provider_label, " response could not be parsed as JSON.")
    )
  }

  json
}


#' Perform a GET request and read the status as an existence answer
#'
#' @inheritParams .scholidonline_http_json
#'
#' @return `TRUE` for a 2xx status, `FALSE` for 404, and `NA` otherwise.
#'
#' @noRd
.scholidonline_http_exists <- function(
    url,
    service,
    quiet,
    headers = NULL
) {
  resp <- .scholidonline_http_perform(
    url = url,
    service = service,
    quiet = quiet,
    headers = headers
  )

  .scholidonline_http_exists_from_response(
    resp = resp,
    quiet = quiet,
    provider_label = .scholidonline_service_label(service)
  )
}


#' Perform a GET request
#'
#' @description
#' The one place that sends requests. It adds the query parameters the
#' service asks clients to send (`.scholidonline_service_query()`), waits
#' for the service's throttle, never lets httr2 turn an HTTP status into an
#' error, and returns `NULL` when the request fails (no connection, timeout,
#' ...). When the service turns the request away with a status in
#' `.scholidonline_http_retry_statuses`, it waits as long as
#' `.scholidonline_http_retry_wait()` says and sends the request once more,
#' through the throttle again, and returns that second response.
#'
#' @inheritParams .scholidonline_http_json
#'
#' @return An httr2 response object, or `NULL` on error.
#'
#' @noRd
.scholidonline_http_perform <- function(
    url,
    service,
    quiet,
    headers = NULL
) {
  url <- .scholidonline_url_add_query(
    url = url,
    query = .scholidonline_service_query(
      url = url,
      service = service
    )
  )
  req <- .scholidonline_request(url)

  if (length(headers) > 0L) {
    req <- do.call(
      .scholidonline_req_headers,
      c(list(req = req), as.list(headers))
    )
  }

  req <- .scholidonline_req_error(
    req = req,
    is_error = function(resp) FALSE
  )

  .scholidonline_http_throttle(
    service = service,
    quiet = quiet
  )

  resp <- .scholidonline_req_perform_safe(req = req)
  wait <- .scholidonline_http_retry_wait(resp = resp)

  if (is.null(wait)) {
    return(resp)
  }

  .scholidonline_http_retry_sleep(seconds = wait)

  .scholidonline_http_throttle(
    service = service,
    quiet = quiet
  )

  .scholidonline_req_perform_safe(req = req)
}


#' Decide whether, and after how long, to send a request once more
#'
#' @description
#' A response with a status in `.scholidonline_http_retry_statuses` gets a
#' second request after the number of seconds in its `Retry-After` header,
#' or `.scholidonline_http_retry_default_wait` without one. A wait longer
#' than `.scholidonline_http_retry_max_wait`, or a `Retry-After` that is not
#' a number of seconds (it may also be a date), gives no second request.
#'
#' @param resp An httr2 response object, or `NULL` for a failed request.
#'
#' @return Seconds to wait, or `NULL` for no second request.
#'
#' @noRd
.scholidonline_http_retry_wait <- function(resp) {
  if (is.null(resp)) {
    return(NULL)
  }

  status <- .scholidonline_resp_status(resp = resp)

  if (!status %in% .scholidonline_http_retry_statuses) {
    return(NULL)
  }

  after <- .scholidonline_resp_header(
    resp = resp,
    header = "Retry-After"
  )

  if (is.null(after)) {
    return(.scholidonline_http_retry_default_wait)
  }

  if (!grepl("^\\s*[0-9]+\\s*$", after)) {
    return(NULL)
  }

  wait <- as.numeric(after)

  if (wait > .scholidonline_http_retry_max_wait) {
    return(NULL)
  }

  wait
}


#' Wait before a request is sent once more
#'
#' @description
#' A function of its own so that offline tests can replace the wait.
#'
#' @param seconds Seconds to wait.
#'
#' @return Invisibly returns `NULL`.
#'
#' @noRd
.scholidonline_http_retry_sleep <- function(seconds) {
  Sys.sleep(seconds)
  invisible(NULL)
}


#' Read a string body from an HTTP response
#'
#' @param resp An httr2 response object or `NULL`.
#' @param quiet Logical.
#' @param provider_label Provider label used in warning text.
#' @param require_success If `TRUE`, non-2xx responses return `NULL`.
#'
#' @return Response body string, or `NULL`.
#'
#' @noRd
.scholidonline_http_string_from_response <- function(
    resp,
    quiet,
    provider_label,
    require_success = TRUE
) {
  if (is.null(resp)) {
    .scholidonline_http_warn_failed(
      provider_label = provider_label,
      quiet = quiet
    )
    return(NULL)
  }

  status <- .scholidonline_resp_status(resp = resp)

  if (require_success && (status < 200L || status >= 300L)) {
    .scholidonline_http_warn_status(
      provider_label = provider_label,
      status = status,
      quiet = quiet
    )
    return(NULL)
  }

  tryCatch(
    .scholidonline_resp_body_string(resp = resp),
    error = function(e) NULL
  )
}


#' Run a batch provider on chunks of its input
#'
#' @description
#' Calls `fun` on consecutive chunks of `x` of at most `size` elements and
#' combines the results in input order: data frames by row, vectors by
#' concatenation. Each chunk is a separate request, so a failed chunk gives
#' missing results for its own elements only.
#'
#' @param x A character vector of identifiers.
#' @param size Most elements per chunk, from `.scholidonline_max_ids`.
#' @param fun A batch provider function taking the chunk as its first
#'   argument.
#' @param ... Passed to `fun`.
#'
#' @return The combined results of `fun`.
#'
#' @noRd
.scholidonline_in_chunks <- function(
    x,
    size,
    fun,
    ...
) {
  chunks <- unname(split(x, ceiling(seq_along(x) / size)))
  out <- lapply(chunks, fun, ...)

  if (all(vapply(out, is.data.frame, logical(1)))) {
    return(do.call(rbind, out))
  }

  do.call(c, out)
}


# Level 2 function (functions called by level 1 functions) definitions ---------


#' Add a query to a URL
#'
#' @description
#' Appends query parameters to a URL that may already have a query. Each
#' value is percent-encoded, and a value with several elements becomes a
#' comma-separated list. `NULL` values are dropped, and so are parameters
#' the URL already has, so a value a provider set is never sent twice.
#'
#' @param url A single URL string.
#' @param query A named list of query values, or `NULL`.
#'
#' @return A single URL string.
#'
#' @noRd
.scholidonline_url_add_query <- function(
    url,
    query
) {
  query <- query[!vapply(query, is.null, logical(1))]
  query <- query[!names(query) %in% .scholidonline_url_query_names(url)]

  if (length(query) == 0L) {
    return(url)
  }

  values <- vapply(
    X = query,
    FUN = function(value) {
      paste(.scholidonline_url_encode(value), collapse = ",")
    },
    FUN.VALUE = character(1)
  )

  paste0(
    url,
    if (grepl("?", url, fixed = TRUE)) "&" else "?",
    paste0(names(query), "=", values, collapse = "&")
  )
}


#' Query parameters a service asks clients to send
#'
#' @description
#' NCBI asks every application to send its name as `tool` and a contact
#' address as `email`, and E-utilities take an API key as `api_key`, which
#' raises their rate limit. Crossref serves requests that carry a contact
#' address as `mailto` from its polite pool, which has a higher rate limit.
#' The address comes from `options(scholidonline.email)` and the key from
#' `.scholidonline_ncbi_api_key()`. The key goes only to E-utilities: the
#' PMC ID Converter ignores it. No other service gets any of these.
#'
#' @param url The request URL, which tells E-utilities from the PMC ID
#'   Converter.
#' @param service A provider name.
#'
#' @return A named list of query values; `NULL` values are not sent.
#'
#' @noRd
.scholidonline_service_query <- function(
    url,
    service
) {
  switch(
    service,
    ncbi = list(
      tool = .scholidonline_ncbi_tool,
      email = .scholidonline_contact_email(),
      api_key = if (.scholidonline_is_ncbi_eutils(url)) {
        .scholidonline_ncbi_api_key()
      }
    ),
    crossref = list(
      mailto = .scholidonline_contact_email()
    ),
    list()
  )
}


#' Hint to add to a warning about an HTTP status
#'
#' @description
#' E-utilities answer HTTP 400 to every request with an invalid API key.
#' The key may come from `ENTREZ_KEY`, which the user may have set for
#' another package, so the warning names where it comes from.
#'
#' @param url The request URL, as the provider built it.
#' @param status HTTP status code.
#'
#' @return A single string, or `NULL`.
#'
#' @noRd
.scholidonline_http_status_hint <- function(
    url,
    status
) {
  if (
    status == 400L &&
      .scholidonline_is_ncbi_eutils(url) &&
      !is.null(.scholidonline_ncbi_api_key())
  ) {
    return(
      paste(
        "Check the NCBI API key, which comes from",
        "`options(scholidonline.ncbi.api_key)` or else the `ENTREZ_KEY`",
        "environment variable."
      )
    )
  }

  NULL
}


#' The package's User-Agent string
#'
#' @description
#' Identifies the package, its version and its home page to the services,
#' for example `"scholidonline/0.3.0 (+https://...)"`. The version and the
#' first URL come from `DESCRIPTION`.
#'
#' @return A single string.
#'
#' @noRd
.scholidonline_user_agent <- function() {
  desc <- utils::packageDescription(
    pkg = "scholidonline",
    fields = c("Version", "URL")
  )
  home <- strsplit(desc$URL, "[[:space:],]+")[[1L]][[1L]]

  paste0("scholidonline/", desc$Version, " (+", home, ")")
}


#' Throttle a request to a service
#'
#' @description
#' Calls the service's rate limiter from `R/rate_limit.R`, if it has one.
#'
#' @param service A provider name.
#' @param quiet Logical.
#'
#' @return Invisibly returns `NULL`.
#'
#' @noRd
.scholidonline_http_throttle <- function(
    service,
    quiet
) {
  switch(
    service,
    arxiv = .arxiv_rate_limit(quiet = quiet),
    epmc = .epmc_rate_limit(quiet = quiet),
    ncbi = .ncbi_rate_limit(quiet = quiet)
  )

  invisible(NULL)
}


#' Label of a service in messages
#'
#' @param service A provider name.
#'
#' @return A single string.
#'
#' @noRd
.scholidonline_service_label <- function(service) {
  label <- .scholidonline_service_labels[service]

  if (is.na(label)) {
    rlang::abort(paste0("Unknown service: ", service, "."))
  }

  unname(label)
}


#' Interpret an HTTP response for existence checks
#'
#' @param resp An httr2 response object or `NULL`.
#' @param quiet Logical.
#' @param provider_label Provider label used in warning text.
#'
#' @return `TRUE`, `FALSE`, or `NA`.
#'
#' @noRd
.scholidonline_http_exists_from_response <- function(
    resp,
    quiet,
    provider_label
) {
  if (is.null(resp)) {
    .scholidonline_http_warn_failed(
      provider_label = provider_label,
      quiet = quiet
    )
    return(NA)
  }

  status <- .scholidonline_resp_status(resp = resp)

  if (status >= 200L && status < 300L) {
    return(TRUE)
  }

  if (status == 404L) {
    return(FALSE)
  }

  .scholidonline_http_warn_status(
    provider_label = provider_label,
    status = status,
    quiet = quiet
  )

  NA
}


#' Warn that an HTTP request failed
#'
#' @param provider_label Provider label used in warning text.
#' @param quiet Logical.
#'
#' @return Invisibly returns `NULL`.
#'
#' @noRd
.scholidonline_http_warn_failed <- function(
    provider_label,
    quiet
) {
  if (!isTRUE(quiet)) {
    rlang::warn(
      paste0(provider_label, " request failed.")
    )
  }

  invisible(NULL)
}


#' Warn about a non-success HTTP status
#'
#' @param provider_label Provider label used in warning text.
#' @param status HTTP status code.
#' @param quiet Logical.
#' @param hint Optional sentence added to the warning, from
#'   `.scholidonline_http_status_hint()`.
#'
#' @return Invisibly returns `NULL`.
#'
#' @noRd
.scholidonline_http_warn_status <- function(
    provider_label,
    status,
    quiet,
    hint = NULL
) {
  if (!isTRUE(quiet)) {
    rlang::warn(
      paste(
        c(
          paste0(provider_label, " request returned HTTP ", status, "."),
          hint
        ),
        collapse = " "
      )
    )
  }

  invisible(NULL)
}


# Level 3 function (functions called by level 2 functions) definitions ---------


#' Percent-encode URL components
#'
#' @description
#' Encodes every character outside the unreserved set of RFC 3986, including
#' `/`, `%` and `#`. `repeated = TRUE` makes [utils::URLencode()] encode a
#' value that already contains `%XX`, which is literal text in an
#' identifier.
#'
#' @param x A vector of URL components.
#'
#' @return A character vector of the same length.
#'
#' @noRd
.scholidonline_url_encode <- function(x) {
  vapply(
    X = enc2utf8(as.character(x)),
    FUN = utils::URLencode,
    FUN.VALUE = character(1),
    reserved = TRUE,
    repeated = TRUE,
    USE.NAMES = FALSE
  )
}


#' Names of the query parameters a URL has
#'
#' @param url A single URL string.
#'
#' @return A character vector, empty if the URL has no query.
#'
#' @noRd
.scholidonline_url_query_names <- function(url) {
  if (!grepl("?", url, fixed = TRUE)) {
    return(character())
  }

  query <- sub("^[^?]*[?]", "", url)
  query <- sub("#.*$", "", query)

  sub("=.*$", "", strsplit(query, "&", fixed = TRUE)[[1L]])
}


#' Test whether a URL is an NCBI E-utilities request
#'
#' @param url A single URL string.
#'
#' @return A single logical value.
#'
#' @noRd
.scholidonline_is_ncbi_eutils <- function(url) {
  any(
    startsWith(
      x = url,
      prefix = c(
        .scholidonline_endpoint$ncbi_esearch,
        .scholidonline_endpoint$ncbi_esummary
      )
    )
  )
}


#' Contact email address
#'
#' @description
#' Reads `options(scholidonline.email)`, the address sent to NCBI and
#' Crossref (`.scholidonline_service_query()`).
#'
#' @return A single string, or `NULL` if the option is unset or `""`.
#'
#' @noRd
.scholidonline_contact_email <- function() {
  email <- .scholidonline_option_string("scholidonline.email")

  if (is.null(email) || !nzchar(email)) NULL else email
}


#' NCBI API key
#'
#' @description
#' Reads `options(scholidonline.ncbi.api_key)`, or if it is unset, the
#' `ENTREZ_KEY` environment variable, which rentrez reads too. Setting the
#' option to `""` sends no key even when `ENTREZ_KEY` is set.
#'
#' @return A single string, or `NULL` for no key.
#'
#' @noRd
.scholidonline_ncbi_api_key <- function() {
  key <- .scholidonline_option_string("scholidonline.ncbi.api_key")

  if (is.null(key)) {
    key <- Sys.getenv("ENTREZ_KEY")
  }

  if (nzchar(key)) key else NULL
}


# Level 4 function (functions called by level 3 functions) definitions ---------


#' Read an option that holds a string
#'
#' @param name The option's name.
#'
#' @return The option's value, `NULL` if it is unset, or `""` if it is `NA`.
#'   Any other value that is not a single string is an error.
#'
#' @noRd
.scholidonline_option_string <- function(name) {
  value <- getOption(name)

  if (is.null(value)) {
    return(NULL)
  }

  if (length(value) == 1L && is.atomic(value) && is.na(value)) {
    return("")
  }

  if (!is.character(value) || length(value) != 1L) {
    rlang::abort(
      paste0("`options(", name, ")` must be a single string.")
    )
  }

  value
}
