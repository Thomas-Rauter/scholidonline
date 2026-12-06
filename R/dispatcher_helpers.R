# Shared helper for dispatchers whose providers are NCBI and Europe PMC


#' Dispatch a scalar operation to an explicit NCBI or Europe PMC provider
#'
#' @param x A single normalized identifier.
#' @param provider Provider name (`"ncbi"` or `"epmc"`).
#' @param ncbi_fn NCBI provider function.
#' @param epmc_fn Europe PMC provider function.
#' @param on_unknown Function called with the unknown provider name.
#' @param quiet Logical; forwarded to provider functions.
#' @param ... Passed to provider functions.
#'
#' @return Provider result.
#'
#' @noRd
.dispatch_ncbi_epmc_provider <- function(
    x,
    provider,
    ncbi_fn,
    epmc_fn,
    on_unknown,
    quiet = FALSE,
    ...
) {
  switch(
    provider,
    ncbi = ncbi_fn(
      x = x,
      ...,
      quiet = quiet
    ),
    epmc = epmc_fn(
      x = x,
      ...,
      quiet = quiet
    ),
    on_unknown(provider)
  )
}
