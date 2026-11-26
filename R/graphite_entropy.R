#' Evaluates an approximation of the entropic shift in the graphite anode of a
#' lithium-ion storage battery as a function of its SOC.  Ref: Mei et al, 2019,
#' DOI: 10.1039/c8se00503f This approximation is apparently a curve-fit by
#' COMSOL to experimental data.  The low-voltage and high-voltage rails on SOC
#' in this experimentation are surely different to those used by the BMS in a
#' Nissan EV, so lSOC is a biased proxy for SOC in this function.

#' @param SOC in 0-1
#'
#' @returns numeric, units mV/K
#' @export
#'
#' @examples
#' plot(c(0:100)/100, graphite_entropy(c(0:100)/100))

graphite_entropy <- function(SOC = 0.5) {
  x <- SOC
  -1.25571e-4 + 4.66239e-5 /
      (sqrt(2 * pi) * 0.98567 * x) *
      exp( - (log(x / 0.08017)) ** 2 /
             (2 * 0.98567 ** 2)) ** 5 * 1000
}
