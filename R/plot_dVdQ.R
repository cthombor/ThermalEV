#' plot_dVdQ: plot delta OCV / delta pack-Q, by lSOC (or by OCV).
#' TODO: add options for plotting dQ_dSOC, dWs_dlSOC, dWs_dGIDs.
#'
#' @param m a thmodel with predictions
#' @param nexclude number of est_soc to exclude at start of each segment
#' @param plot_type "LOWESS", LOESS", "box-whiskers" (by lSOC)
#' @param fit_to "lSOC", "OCV"
#' @param nbins for box-whiskers plot
#' @param from_date starting date/time
#' @param to_date ending date/time
#' @param from_idx starting index in thmodel, ignored if !is.null(from_date)
#' @param to_idx ending index in thmodel, ignored if !is.null(to_date)
#' @param min_dQ in As, filter for low-precision (high-variance) dVdQ datapoints
#' @param max_dVdQ filter for plotting extremals (resulting from tiny dQ)
#' @param min_sgids high-pass filter on scaled gids (to examine non-linearity)
#' @param max_sgids low-pass filter on scaled gids (to examine non-linearity)
#' @param volts_per_cell: T to divide pack_volts by the number of cell(pair)s
#'
#' @returns an Environment
#' @export
#'
#' @examples
#' plot_dVdQ(eNV50kWh)
#' plot_dVdQ(eNV50kWh, max_sgids = 75)
plot_dVdQ <- function(m,
                      nexclude = 10,
                      plot_type = "LOWESS",
                      fit_to = "lSOC",
                      nbins = 10,
                      from_date = NULL,
                      to_date = NULL,
                      from_idx = NULL,
                      to_idx = NULL,
                      min_dQ = 2,
                      max_dVdQ = 0.003,
                      min_sgids = 0,
                      max_sgids = 1000,
                      volts_per_cell = T)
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
    slice(from_idx:to_idx) |>
    group_by(segnum) |>
    mutate(samplect = 1, samplenum = cumsum(samplect)) |>
    ungroup()

  unstable <- (pd$samplenum <= nexclude)
  missings <- is.na(pd$gids) |
    is.na(pd$est_soc) |
    is.na(pd$pack_avg_temp) |
    is.na(pd$pack_amps) |
    is.na(pd$pack_volts) |
    is.na(pd$est_ocv_from_pack_behaviour) |
    (pd$pack_volts == 0)
  unreliable <- pd$segnum == 0
  wonky <- (pd$pack_volts < 300) | (pd$gids == 0)
  pd <- pd |>
    slice(from_idx:to_idx) |>
    mutate(
      gids_scaled = gids / (soh / 100),
      OCV = if (volts_per_cell)
        est_ocv_from_pack_behaviour / 96
      else
        est_ocv_from_pack_behaviour,
      volts = if (volts_per_cell)
        pack_volts / 96
      else
        pack_volts,
      pack_W = pack_amps * pack_volts,
      # TODO: mitigate bias in pack_W by estimating cov(pack_amps, pack_volts)
      pack_kW = pack_W / 1000,
    )
  minsg <- if (is.null(min_sgids)) 0 else min_sgids
  maxsg <- if (is.null(max_sgids)) pd$capacity / 0.08 else max_sgids
  extreme_gids <- (pd$gids_scaled < min_sgids) | (pd$gids_scaled > max_sgids)

  cat("Filtering out",
      sum(unstable, na.rm = T), "unstable estimates of SOC,",
      sum(unreliable, na.rm = TRUE), "unreliable records,",
      sum(extreme_gids, na.rm = TRUE), "extreme-GID records,",
      sum(wonky, na.rm = TRUE), "wonky records, and",
      sum(missings, na.rm = TRUE), "incomplete records\n")
  pd <- pd |>
    filter_out(
      extreme_gids |
      unreliable |
      wonky |
      missings |
      unstable |
      segnum == 0
      )
  stopifnot(nrow(pd) > 0)

  min_Hx <- round(min(pd$hx), 0)
  max_Hx <- round(max(pd$hx), 0)
  min_SOH <- round(min(pd$soh), 0)
  max_SOH <- round(max(pd$soh), 0)
  pd <- pd |>
    group_by(segnum) |>
    mutate(
      deltaOCV = OCV - dplyr::lag(OCV, default = first(OCV)),
      meanIarp = 0.5 *
        (est_amperage_p +
           dplyr::lag(est_amperage_p, default = first(est_amperage_p))),
      deltaQ = delta_t * meanIarp,
      dVdQ = if_else(deltaQ == 0, NA, deltaOCV / deltaQ),
      deltaSOC = est_soc - dplyr::lag(est_soc, default = first(est_soc)),
      dQ_dSOC = if_else(est_soc == 0,
                         NA,
                         deltaQ / deltaSOC
      ),

      delta_lSOC = lSOC - dplyr::lag(lSOC, default = first(lSOC)),
      dQ_dlSOC = if_else(delta_lSOC == 0,
                         NA,
                         deltaQ / delta_lSOC
      ),
      # TODO: confirm that est_soc correlates with the usable As remaining

      dWs_dlSOC = if_else(delta_lSOC == 0,
                          NA,
                          pack_W * delta_t / delta_lSOC
      ),
      # TODO: confirm that lSOC is an estimate of usable As remaining

      deltaGIDs = gids - dplyr::lag(gids, default = first(gids)),
      sub_segnum = cumsum(deltaGIDs)
      # n.b. GIDs are constant within a subsegment
    ) |>
    group_by(segnum, sub_segnum) |>
    mutate(
      subseg_Ws = cumsum(pack_W * delta_t),
      dWs_dGIDs = if_else(sub_segnum == 0,
                         NA,
                         subseg_Ws / (last(gids) - first(gids))
      )
    ) |>
    ungroup()

  data <-
    select(pd, OCV, lSOC, dVdQ, deltaQ) |>
    dplyr::filter_out(is.na(dVdQ) | abs(deltaQ) < min_dQ) |>
    arrange(OCV)

  if (plot_type == "LOESS") {
    if (fit_to == "OCV") {
      l_model <- loess(dVdQ ~ OCV, data, degree = 2,
                       weights = abs(data$deltaQ)
      )
      fitted_dVdQ <- tibble(OCV = data$OCV, dVdQ = l_model$fitted)
      e <- ggplot(fitted_dVdQ, aes(x = OCV, y = dVdQ)) +
        geom_point()
    } else {
      l_model <- loess(dVdQ ~ lSOC, data, degree = 1,
                       weights = abs(data$deltaQ))
      fitted_dVdQ <- tibble(lSOC = data$lSOC, dVdQ = l_model$fitted)
      e <- ggplot(fitted_dVdQ, aes(x = lSOC, y = dVdQ)) +
        geom_point()
    }
  } else if(plot_type == "LOWESS") {
    if (fit_to == "OCV") {
      l_model <- lowess(x = data$OCV, y = data$dVdQ)
      l_tbl <- tibble(OCV = l_model$x, dVdQ = l_model$y)
      e <- ggplot(l_tbl, aes(x = OCV, y = dVdQ)) +
        geom_point()
    } else {
      l_model <- lowess(x = data$lSOC, y = data$dVdQ)
      l_tbl <- tibble(lSOC = l_model$x, dVdQ = l_model$y)
      e <- ggplot(l_tbl, aes(x = lSOC, y = dVdQ)) +
        geom_point()
    }
  } else {
    if (fit_to == "OCV") {
      data <- data |>
        dplyr::filter_out(abs(dVdQ) < max_dVdQ) |>
        mutate(
          bin = cut_number(OCV, n = nbins)
        )
    } else {
      data <- data |>
        dplyr::filter_out(abs(dVdQ) < max_dVdQ) |>
        mutate(
          bin = cut_number(lSOC, n = nbins)
        )
    }
    e <- ggplot(data, aes(x = bin, y = dVdQ)) +
      geom_boxplot()
  }

  e +
    labs(
      title = paste0(
        "plot_dVdQ(",
        m$name,
        ", ",
        nexclude,
        ", ",
        plot_type,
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
        "),\nscaled GIDs in (",
        round(min(pd$gids_scaled), 1),
        ", ",
        round(max(pd$gids_scaled), 1),
        "), cell voltage in (",
        min(pd$min_cp_m_v / 1000),
        ", ",
        max(pd$max_cp_m_v / 1000),
        ")."
      ),
      x = fit_to,
      y = if (volts_per_cell)
        "Cell dVdQ"
      else
        "Pack dVdQ"
    )

}
