#' plot_soc_lsoc: plot of lSOC - est_soc
#'
#' @param m a thmodel
#' @param nexclude number of est_soc to exclude at start of each segment
#' @param from_date starting date/time
#' @param to_date ending date/time
#' @param from_idx starting index in thmodel, ignored if !is.null(from_date)
#' @param to_idx ending index in thmodel, ignored if !is.null(to_date)
#' @param from_temp lower limit of battry temps to be analysed
#' @param to_temp upper limit of battery temps to be analysed
#' @param max_amps limiting amperage for plotted points
#' @param scatter TRUE for scatterplot, FALSE for box and whiskers
#' @param nboxes controls the SOC precision of boxplots
#' @param by_amps colours indicate pack_temp (F), pack_amps (T)
#'
#' @returns an Environment
#' @export
#'
#' @examples
#' plot_soc_lsoc(eNV50kWh)
plot_soc_lsoc <- function(m,
                          nexclude = 10,
                          from_date = NULL,
                          to_date = NULL,
                          from_idx = NULL,
                          to_idx = NULL,
                          from_temp = NULL,
                          to_temp = NULL,
                          max_amps = NULL,
                          nboxes = 10,
                          scatter = FALSE,
                          by_amps = TRUE)
{
  pd <- select(m$logdata,
               date_time,
               pack_volts,
               pack_amps,
               lSOC,
               est_soc,
               hx,
               pack_avg_temp,
               segnum
               )
  # curiously, xts insists on UTC for stored dates & times
  from_idx <- ifelse(is.null(from_date),
                     ifelse(is.null(from_idx), 1, from_idx),
                     dplyr::first(which(
                       pd$date_time >= as.POSIXct(from_date, tz = "UTC")
                     )))
  to_idx <- ifelse(is.null(to_date),
                   ifelse(is.null(to_idx), nrow(m$logdata), to_idx),
                   dplyr::last(which(
                     pd$date_time <= as.POSIXct(to_date, tz = "UTC")
                   )))
  if (is.na(from_idx) || is.na(to_idx)) {
    warning("Date out of range")
  } else if (from_idx >= to_idx) {
    warning("from_date is not before to_date")
  }

  pd <- pd |>
    slice(from_idx:to_idx) |>
    filter_out(segnum == 0) |>
    group_by(segnum) |>
    mutate(
      samplect = 1,
      samplenum = cumsum(samplect)
    ) |> ungroup()

  missings <- is.na(pd$pack_volts) |
    is.na(pd$lSOC) |
    is.na(pd$pack_avg_temp) |
    is.na(pd$pack_amps) |
    is.na(pd$est_soc)
  unstable <- (pd$samplenum <= nexclude)
  min_temp <- if (is.null(from_temp)) -30 else from_temp
  max_temp <- if (is.null(to_temp)) 100 else to_temp
  extreme_temps <- (pd$pack_avg_temp < min_temp) | (pd$pack_avg_temp > max_temp)
  high_amps <- if (is.null(max_amps))
    rep(F, length(pd$pack_amps)) else
      (abs(pd$pack_amps) > max_amps)
  cat("Filtering out",
      sum(unstable, na.rm = T), "unstable estimates of SOC,",
      sum(high_amps, na.rm = T), "high-amp records,",
      sum(extreme_temps, na.rm = T), "extreme-temp records, and",
      sum(missings, na.rm = T), "incomplete records\n")
  pd <- pd |>
    filter_out(missings | extreme_temps | high_amps | unstable)

  stopifnot(nrow(pd) > 0)

  min_Hx <- round(min(pd$hx), 0)
  max_Hx <- round(max(pd$hx), 0)
  temp_levels <- c(0, 10, 20, 30, 40)
  amperage_levels <- quantile(pd$pack_amps)
  min_amps <- floor(min(pd$pack_amps, na.rm = T))
  max_amps <- ceiling(max(pd$pack_amps, na.rm = T))

  pd <- pd |> mutate(
    amperages = cut(pack_amps,
                    breaks = c(min_amps, -10, 0, 10, max_amps),
                    include.lowest = T),
    temps = as_factor(round(pack_avg_temp / 10, 0) * 10),
    socdiff = lSOC - est_soc,
    eSOC = as_factor(round(nboxes * est_soc, 0) / nboxes)
    )
  suppressWarnings(
    pd <- pd |> mutate(
      temps = fct_recode(
        temps,
        "< 5\u2009°C" = "0",
        "[5, 15)\u2009°C" = "10",
        "[15, 25)\u2009°C" = "20",
        "[25, 35)\u2009°C" = "30",
        "> 35\u2009°C" = "40")))
  mycolors = c("< 5\u2009°C"  = "violet",
               "[5, 15)\u2009°C" = "blue",
               "[15, 25)\u2009°C" = "green",
               "[25, 35)\u2009°C" = "orange",
               "> 35\u2009°C" = "red")
  if (scatter) {
    e <- ggplot(pd, aes(x = est_soc, y = socdiff)) +
      theme(palette.colour.continuous = "Okabe-Ito")
    if (by_amps) {
      e <- e + geom_point(aes(colour = pack_amps))
    } else {
      e <- e + geom_point(aes(colour = pack_avg_temp))
    }
  } else {
    e <- ggplot(pd, aes(eSOC, y = socdiff))
    if (by_amps) {
      e <- e + geom_boxplot(aes(colour = amperages), outliers = F)
    } else {
      e <- e + geom_boxplot(aes(colour = temps), outliers = F) +
        scale_color_manual(values = mycolors)
    }
  }

  e + labs(
    title =
      paste0(
        "plot_soc_lsoc(",
        m$name,
        ", ",
        nexclude,
        "): from #",
        from_idx,
        " to #",
        to_idx,
        ifelse(is.null(from_temp) && is.null(to_temp),
               "",
               paste0(
                 ifelse(is.null(from_temp),
                        ", temp",
                        paste0(", ", from_temp, " ≤ temp")),
                 ifelse(is.null(to_temp),
                        "",
                        paste0(" ≤ ", to_temp))
               )),
        ifelse(is.null(max_amps),
               "",
               paste0(", amps ≤ ", max_amps)),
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
        format(m$parameters$lambda_module_to_ambient, digits = 3), # passive
        "\u2009h, λa = ",
        format(m$parameters$lambda_module_AC_to_ambient, digits = 3), # A/C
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
    x = "Estimated SOC",
    y = "LeafSpy SOC - Estimated SOC",
    colour = if (by_amps) "Pack Amperage" else "Pack Temperature"
  )

}
