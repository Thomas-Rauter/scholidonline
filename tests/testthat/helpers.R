#' Conditionally skip live internet tests
#'
#' @description
#' Skips unless the machine is online and `RUN_LIVE_TESTS` is `"true"`. If
#' the test runs, lets it send real requests until it ends; the guard in
#' `setup-network-guard.R` blocks them everywhere else.
#'
#' @param env The frame of the test that may use the network. A fixture
#'   function that calls this helper passes `parent.frame()`.
#'
#' @return Invisibly returns `NULL`.
#' @keywords internal
skip_if_no_internet_for_live_tests <- function(env = parent.frame()) {
  testthat::skip_if_offline()

  if (!identical(Sys.getenv("RUN_LIVE_TESTS"), "true")) {
    testthat::skip(
      paste(
        "Skipping live internet tests.",
        "To enable them in this R session, run:",
        'Sys.setenv(RUN_LIVE_TESTS = "true")'
      )
    )
  }

  rlang::local_options(
    scholidonline.tests.allow_network = TRUE,
    .frame = env
  )

  invisible(NULL)
}


#' Conditionally skip when arXiv is temporarily unavailable
#'
#' @return Invisibly returns `NULL`.
#' @keywords internal
skip_if_arxiv_live_unavailable <- function(txt) {
  if (is.null(txt)) {
    testthat::skip(
      paste(
        "Skipping live arXiv test because arXiv returned no usable",
        "response, likely due to rate limiting or temporary downtime."
      )
    )
  }
  
  invisible(NULL)
}


#' Conditionally skip when NCBI live tests cannot get a usable response
#'
#' @param out A result vector returned by an NCBI live helper.
#'
#' @return Invisibly returns `NULL`.
#' @keywords internal
skip_if_ncbi_live_unavailable <- function(out) {
  if (length(out) < 1L || is.na(out[[1L]])) {
    testthat::skip(
      paste(
        "Skipping live NCBI test because NCBI returned no usable",
        "response, likely due to temporary service unavailability."
      )
    )
  }
  
  invisible(NULL)
}


#' Send requests without a contact email or NCBI API key
#'
#' @description
#' Unsets `scholidonline.email` and `scholidonline.openalex.mailto`, and sets
#' `scholidonline.ncbi.api_key` to `""`, which also keeps a key in
#' `ENTREZ_KEY` out of the requests, so tests that compare request URLs pass
#' whatever the developer has set.
#'
#' @param env The frame of the test the options are for.
#'
#' @return Invisibly returns `NULL`.
#' @keywords internal
local_no_contact <- function(env = parent.frame()) {
  rlang::local_options(
    scholidonline.email = NULL,
    scholidonline.openalex.mailto = NULL,
    scholidonline.ncbi.api_key = "",
    .frame = env
  )

  invisible(NULL)
}


#' Replace the throttles and the wait before a retry with stubs that record
#'
#' @description
#' Lets offline tests send many mocked requests without sleeping between
#' them, also when a mocked HTTP 429 or 503 makes the HTTP layer send a
#' request once more, and shows which requests were throttled.
#'
#' @param env The frame of the test the stubs are for.
#'
#' @return An environment whose `services` element lists, in order, the
#'   service of every throttled request, and whose `waits` element lists the
#'   seconds of every wait before a retry.
#' @keywords internal
local_no_throttle <- function(env = parent.frame()) {
  calls <- new.env(parent = emptyenv())
  calls$services <- character()
  calls$waits <- numeric()

  record <- function(service) {
    force(service)
    function(quiet = FALSE) {
      calls$services <- c(calls$services, service)
      invisible(NULL)
    }
  }

  testthat::local_mocked_bindings(
    .arxiv_rate_limit = record("arxiv"),
    .epmc_rate_limit = record("epmc"),
    .ncbi_rate_limit = record("ncbi"),
    .scholidonline_http_retry_sleep = function(seconds) {
      calls$waits <- c(calls$waits, seconds)
      invisible(NULL)
    },
    .package = "scholidonline",
    .env = env
  )

  calls
}
