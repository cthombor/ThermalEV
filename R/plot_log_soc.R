#' plot_log_soc: plots lsoc - est_soc, by samplenum per segment
#'
#' @param m a thmodel
#' @param from_date starting date/time
#' @param to_date ending date/time
#' @param colour_by_temp, F: colour by lSOC, T: colour by temp
#'
#' @returns an Environment
#' @export
#'
#' @examples
#' plot_log_soc(eNV50kWh)
plot_log_soc <- function(m,
                     from_date = NULL,
                     to_date = NULL,
                     colour_by_temp = F)
{
  # all logs "should" be sorted on date-time... but just in case...
  plotdata <- m$logdata |>
    arrange(date_time)
  # curiously, xts insists on UTC for stored dates & times
  from_date <- ifelse(is.null(from_date),
                      dplyr::first(plotdata$date_time),
                      from_date)
  to_date <- ifelse(is.null(to_date),
                    dplyr::last(plotdata$date_time),
                    to_date)
  from_idx <- dplyr::first(
    which(plotdata$date_time >= as.POSIXct(from_date, tz = "UTC")))
  to_idx <- dplyr::last(
    which(plotdata$date_time <= as.POSIXct(to_date, tz = "UTC")))
  stopifnot(!is.na(from_idx) && !is.na(to_idx) && (from_idx < to_idx))

  pd <- plotdata |>
    slice(from_idx:to_idx) |>
    group_by(segnum) |>
    mutate(samplect = 1,
           samplenum = cumsum(samplect),
           temp = pack_avg_temp,
           `lSOC - SOC` = 100 * (lSOC - est_soc),
           plsoc = 100 * lSOC
           ) |>
    filter_out(segnum == 0) |>
    ungroup()

  segnum <- as.factor(pd$segnum)

  ggplot(pd, aes(x = samplenum, y = `lSOC - SOC`, group = segnum)) +
    theme(palette.colour.continuous = "Okabe-Ito") +
    geom_line(aes(colour = if (colour_by_temp) temp else plsoc)) +
    labs(
      title =
        paste0(
          "plot_log_soc(",
          m$name,
          "): from ",
          from_date,
          " to ",
          to_date,
          ". R = ",
          format(m$parameters$effective_pack_resistance, digits = 3),
          # n.b. U+2009 is a thin space
          "\u2009mΩ, Rp = ",
          format(m$parameters$polarisation_Rp, digits = 3),
          "\u2009mΩ, R2 = ",
          format(m$parameters$polarisation_R2, digits = 3),
          "\u2009mΩ, eh1 = ",
          format(m$parameters$entropic_h1, digits = 3),
          "\u2009V, eh2 = ",
          format(m$parameters$entropic_h2, digits = 3),
          "\u2009V,\n  ev1 = ",
          format(m$parameters$entropic_v1, digits = 1),
          "\u2009V, λ1 = ",
          round(m$parameters$lambda1_polarisation, 1),
          "\u2009s, λ2 = ",
          round(m$parameters$lambda2_polarisation, 1),
          "\u2009s, λp = ",
          format(m$parameters$lambda_module_to_ambient, digits = 3),
          # passive
          "\u2009h, λa = ",
          format(m$parameters$lambda_module_AC_to_ambient, digits = 3),
          # A/C
          "\u2009h, hyst = ",
          format(m$parameters$hysteresis, digits = 3),
          "\u2009mV, fanp = ",
          format(m$parameters$fan_power, digits = 3),
          "\u2009W, COP = ",
          format(m$parameters$COP, digits = 3),
          ", c = ",
          format(m$parameters$heat_capacity, digits = 3),
          "\u2009kJ/K, a1 = ",
          format(m$parameters$arrhenius_resistance, digits = 3),
          ", a2 = ",
          format(m$parameters$arrhenius_R2, digits = 3)
        ),
      x = "Sample number",
      y = "LeafSpy %SOC - Estimated %SOC",
      colour = if (colour_by_temp) "Pack Temperature" else "LeafSpy %SOC"
    )

}
