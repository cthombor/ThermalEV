#' plot_ocv: scatterplot of estimated OCV by lSOC or sGIDs, scale coloured by
#' pack average temp, pack amperage, or pack kW.

#' @param m a thmodel with predictions (requires m$pack_avg_temp)
#' @param plot_by "lSOC" or "sGIDs"
#' @param from_date starting date/time
#' @param to_date ending date/time
#' @param from_idx starting index in thmodel, ignored if !is.null(from_date)
#' @param to_idx ending index in thmodel, ignored if !is.null(to_date)
#' @param min_sgids high-pass filter on scaled gids (to examine non-linearity)
#' @param max_sgids low-pass filter on scaled gids (to examine non-linearity)
#' @param volts_per_cell: T to divide pack_volts by the number of cell(pair)s
#' @param scale_colours: "temp", "amps", or "kW"
#'
#' @returns an Environment
#' @export
#'
#' @examples
#' plot_ocv(eNV200ac24kWh_2025)
plot_ocv <- function(m,
                     plot_by = "lSOC",
                     from_date = NULL,
                     to_date = NULL,
                     from_idx = NULL,
                     to_idx = NULL,
                     min_sgids = NULL,
                     max_sgids = NULL,
                     volts_per_cell = T,
                     scale_colours = "temp")
{
  pd <- m$logdata |> arrange(date_time)
  # curiously, xts insists on UTC for stored dates & times
  if (!is.null(from_date)) {
    from_date <- as.POSIXct(from_date, tz = "UTC")
  }
  if (!is.null(to_date)) {
    to_date <- as.POSIXct(to_date, tz = "UTC")
  }
  from_idx <- ifelse(is.null(from_date),
                     ifelse(is.null(from_idx), 1, from_idx),
                     dplyr::first(which(pd$date_time >= from_date)))
  to_idx <- ifelse(is.null(to_date),
                   ifelse(is.null(to_idx), nrow(m$logdata), to_idx),
                   dplyr::last(which(pd$date_time <= to_date)))
  if (is.na(from_idx) || is.na(to_idx))
    warning("Date out of range")
  stopifnot (from_idx <= to_idx)

  pd <- pd |>
    slice(from_idx:to_idx)


  missings <- is.na(pd$gids) |
    is.na(pd$soc) |
    is.na(pd$soh) |
    is.na(pd$pack_avg_temp) |
    is.na(pd$pack_amps) |
    is.na(pd$pack_volts) |
    is.na(pd$avg_cp_m_v) |
    is.na(pd$est_ocv_from_pack_behaviour) |
    is.na(pd$lSOC) |
    (pd$segnum == 0)
  wonky <- (pd$pack_volts < 300) | (pd$pack_volts == 0)

  cat("Filtering out",
      sum(wonky, na.rm = TRUE), "wonky records, and",
      sum(missings, na.rm = TRUE), "incomplete records\n")
  pd <- pd |>
    filter_out(
      wonky |
      missings)
  stopifnot(nrow(pd) > 0)

  min_Hx <- round(min(pd$hx), 0)
  max_Hx <- round(max(pd$hx), 0)
  min_SOH <- round(min(pd$soh), 0)
  max_SOH <- round(max(pd$soh), 0)

  pd <- pd |>
    mutate(
      sGIDs = ifelse(gids == 0, NA, gids / (soh / 100)),
      soc = soc / 1e4,
      pack_kW = pack_amps * pack_volts / 1000,
      OCV = if (volts_per_cell)
        est_ocv_from_pack_behaviour / 96
      else
        est_ocv_from_pack_behaviour
    )

  if (!is.null(max_sgids))
    pd <- pd[(pd$sGIDs <= max_sgids), ]
  if (!is.null(min_sgids))
    pd <- pd[(pd$sGIDs >= min_sgids), ]

  if (plot_by == "lSOC") {
    e <- ggplot(pd, aes(x = lSOC, y = OCV))
  } else {
    e <- ggplot(pd, aes(x = sGIDs, y = OCV))
  }

  e <- e + theme(palette.colour.continuous = "Okabe-Ito")

  if (scale_colours == "temp") {
    e <- e + geom_point(aes(colour = pack_avg_temp))
  } else if (scale_colours == "amps") {
    e <- e + geom_point(aes(colour = pack_amps))
  } else {
    e <- e + geom_point(aes(colour = pack_kW))
  }

  e + labs(
    title =
      paste0(
      "plot_ocv(",
      m$name,
      "): from #",
      from_idx,
      " to #",
      to_idx,
      ". Hx in (",
      min_Hx,
      ", ",
      max_Hx,
      "), SOH in (",
      min_SOH,
      ", ",
      max_SOH,
      "), scaled GIDs in (",
      round(min(pd$sGIDs), 1),
      ", ",
      round(max(pd$sGIDs), 1),
      ").\n  R = ",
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
      "\u2009V, ev1 = ",
      format(m$parameters$entropic_v1, digits = 1),
      "\u2009V, λ1 = ",
      round(m$parameters$lambda1_polarisation, 1),
      "\u2009s, λ2 = ",
      round(m$parameters$lambda2_polarisation, 1),
      "\u2009s,\n  λp = ",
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
    x = plot_by,
    y = if (volts_per_cell) "Pack OCV / 96" else "Pack OCV"
  )
}
