# Offline tests must never reach the network. On CRAN a real request can
# fail, hang, or get another answer than the mocked one, and a test that
# quietly goes online passes on a developer machine and breaks there.
#
# This guard turns every real HTTP request during the test run into an
# error, unless the test called skip_if_no_internet_for_live_tests()
# (helpers.R), which allows requests for the rest of that test. It sits in
# httr2's own mock hook, below the wrappers in R/http-wrappers.R, so tests
# that mock those wrappers, or httr2 itself, never reach it.
#
# Some code paths turn a failed request into NA, which would hide the
# error, so the guard also warns. A warning or error that starts with
# "Offline test tried to reach the network" means a mock is missing.
#
# A setup file, unlike helpers.R, is not sourced by devtools::load_all(),
# so the guard never blocks requests in an interactive session.

httr2::local_mocked_responses(
  function(req) {
    if (isTRUE(getOption("scholidonline.tests.allow_network"))) {
      return(NULL)
    }

    msg <- paste0(
      "Offline test tried to reach the network: ",
      req$url,
      "\nMock the request, or call skip_if_no_internet_for_live_tests() ",
      "if this is a live test."
    )
    rlang::warn(msg)
    rlang::abort(msg)
  },
  env = testthat::teardown_env()
)
