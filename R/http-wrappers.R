# Thin wrappers around httr2. This is the only file that calls httr2, so the
# offline tests can replace any step of a request by mocking these functions.
# The rest of the HTTP layer is in http_helpers.R.


#' HTTP request wrapper
#'
#' @description
#' Creates a request with the package's User-Agent and timeout, so every
#' request the package sends carries both.
#'
#' @param url A single URL string.
#'
#' @return An httr2 request object.
#'
#' @noRd
.scholidonline_request <- function(url) {
  req <- httr2::request(url)
  req <- httr2::req_user_agent(
    req = req,
    string = .scholidonline_user_agent()
  )

  httr2::req_timeout(
    req = req,
    seconds = .scholidonline_http_timeout
  )
}


#' HTTP header wrapper
#'
#' @param req An httr2 request object.
#' @param ... Header fields.
#'
#' @return An httr2 request object.
#'
#' @noRd
.scholidonline_req_headers <- function(
    req,
    ...
) {
  httr2::req_headers(
    .req = req,
    ...
  )
}


#' HTTP error policy wrapper
#'
#' @param req An httr2 request object.
#' @param is_error A function taking a response and returning logical.
#'
#' @return An httr2 request object.
#'
#' @noRd
.scholidonline_req_error <- function(
    req,
    is_error = function(resp) FALSE
) {
  httr2::req_error(
    req = req,
    is_error = is_error
  )
}


#' HTTP perform wrapper
#'
#' @param req An httr2 request object.
#'
#' @return An httr2 response object.
#'
#' @noRd
.scholidonline_req_perform <- function(req) {
  httr2::req_perform(req = req)
}


#' Safe HTTP perform wrapper
#'
#' @param req An httr2 request object.
#'
#' @return An httr2 response object, or `NULL` on error.
#'
#' @noRd
.scholidonline_req_perform_safe <- function(req) {
  tryCatch(
    .scholidonline_req_perform(req),
    error = function(e) NULL
  )
}


#' HTTP status wrapper
#'
#' @param resp An httr2 response object.
#'
#' @return A single integer HTTP status code.
#'
#' @noRd
.scholidonline_resp_status <- function(resp) {
  httr2::resp_status(resp = resp)
}


#' HTTP header wrapper
#'
#' @param resp An httr2 response object.
#' @param header A single header name; case is ignored.
#'
#' @return The header's value as a single string, or `NULL` if the response
#'   has no such header.
#'
#' @noRd
.scholidonline_resp_header <- function(
    resp,
    header
) {
  httr2::resp_header(
    resp = resp,
    header = header
  )
}


#' HTTP JSON body wrapper
#'
#' @param resp An httr2 response object.
#' @param ... Passed to `httr2::resp_body_json()`.
#'
#' @return A parsed JSON object.
#'
#' @noRd
.scholidonline_resp_body_json <- function(
    resp,
    ...
) {
  httr2::resp_body_json(
    resp = resp,
    ...
  )
}


#' HTTP JSON body safe wrapper
#'
#' @description
#' Parse an HTTP response body as JSON, returning `NULL` instead of throwing
#' when the response body cannot be parsed.
#'
#' This helper is intended for provider implementations where malformed or
#' non-JSON provider responses should be treated as unavailable data rather
#' than as package errors.
#'
#' @param resp An httr2 response object.
#' @param ... Passed to `httr2::resp_body_json()`.
#' @param quiet Logical; if `TRUE`, suppress warnings.
#'
#' @return A parsed JSON object, or `NULL` on parse failure.
#'
#' @noRd
.scholidonline_resp_body_json_safe <- function(
    resp,
    ...,
    quiet = FALSE
) {
  tryCatch(
    .scholidonline_resp_body_json(
      resp = resp,
      ...
    ),
    error = function(e) {
      if (!isTRUE(quiet)) {
        rlang::warn("HTTP response could not be parsed as JSON.")
      }
      
      NULL
    }
  )
}


#' HTTP string body wrapper
#'
#' @param resp An httr2 response object.
#' @param ... Passed to `httr2::resp_body_string()`.
#'
#' @return A single character string.
#'
#' @noRd
.scholidonline_resp_body_string <- function(
    resp,
    ...
) {
  httr2::resp_body_string(
    resp = resp,
    ...
  )
}