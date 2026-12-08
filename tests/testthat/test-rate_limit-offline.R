# Throttle messages through the exported functions, against the fake
# services in helper-fake_services.R with the real throttles.


testthat::test_that(
  "throttled requests print no wait message unless asked to (B17)",
  {
    local_fake_services(throttle = TRUE)
    rlang::local_options(
      scholidonline.rate_limit = TRUE,
      scholidonline.ncbi.min_interval = 0.3,
      scholidonline.epmc.min_interval = 0.3,
      scholidonline.rate_limit.verbose = NULL
    )

    # Each call sends two requests to one service, so the second one waits.
    ncbi_call <- function() {
      id_metadata(
        c("23193287", "PMC3531190"),
        provider = "ncbi"
      )
    }
    epmc_call <- function() {
      id_metadata(
        c("23193287", "31469695"),
        provider = "epmc"
      )
    }

    .ncbi_rate_limit_reset()
    .epmc_rate_limit_reset()
    testthat::expect_no_message(ncbi_call())
    testthat::expect_no_message(epmc_call())

    rlang::local_options(scholidonline.rate_limit.verbose = TRUE)

    .ncbi_rate_limit_reset()
    .epmc_rate_limit_reset()
    testthat::expect_message(
      ncbi_call(),
      regexp = "^Waiting [0-9.]+ seconds before NCBI request\\.$"
    )
    testthat::expect_message(
      epmc_call(),
      regexp = "^Waiting [0-9.]+ seconds before Europe PMC request\\.$"
    )
  }
)
