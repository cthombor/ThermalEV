#' Estimate the expected values of the square of a sampled function, using
#' a rolling three-point quadratic fit to the samples.  The result lags
#' the input by one sampling interval.  The approximation is biased if
#' the samples are irregularly timed.

#' @param x numeric, sampled values of a time-varying function
#'
#' @returns numeric
#' @export
#'
#' @examples
#' est_msq(c(0:10)/10)
#' est_msq(c(10,c(0:10)/10))

est_msq <- function(x) {
  lagged_x <- dplyr::lag(x, default = x[1])
  lagged_lagged_x <- dplyr::lag(x, 2, default = x[1])
  lagged_slope_x <- (x - lagged_lagged_x) / 2
  lagged_delta2_x <- lagged_lagged_x - 2 * lagged_x + x
  return(
    lagged_x ^ 2 +
      lagged_x * lagged_slope_x / 2 +
      lagged_delta2_x ^ 2
  )
}
