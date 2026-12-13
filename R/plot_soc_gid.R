#' plot_soc_gid: plot an estimated SOC or the LeafSpy-reported SOC against gid
#'
#' @param m a thmodel
#' @param soc_type "lSOC" (from LeafSpy) or "est_soc" (from predict_temp())
#' @param suppress_outliers if TRUE, don't plot the reported outliers
#' @param from_date starting date/time for plotting & analysis
#' @param to_date ending date/time
#' @param from_idx starting index in thmodel, ignored if !is.null(from_date)
#' @param to_idx ending index in thmodel, ignored if !is.null(to_date)
#' @param min_soc high-pass filter on soc (to examine non-linearity)
#' @param max_soc low-pass filter on soc (to examine non-linearity)
#'
#' @returns an Environment
#' @export
#'
#' @examples
#' plot_soc_gid(eNV200ac24kWh_2025)
#' plot_soc_gid(eNV200ac24kWh_2025, max_soc_filter = 25)
plot_soc_gid <- function(m,
                         soc_type = "est_soc",
                         suppress_outliers = FALSE,
                         from_date = NULL,
                         to_date = NULL,
                         from_idx = NULL,
                         to_idx = NULL,
                         min_soc = NULL,
                         max_soc = NULL)
{
  # The LeafSpy-reported SOC drops from 100% to 0%, linearly in gids,
  # with 0% at min_gid.  At 100% SOC, the pack's usable capacity is
  # max_sgid * SOH.  When new (at 100% SOH), the pack's (nominal!)
  # usable capacity is max_sgid.
  #
  # We define a "scaled gid" as gid / SOH, and we use sgid to reference
  # this derived unit.  Note that this definition allows us to perform
  # a linear regression on the pack's reported gid and its reported SOC,
  # parameterised on the nominal original capacity of the pack, and
  # on the (presumably) invariant number of gids which are always
  # held in reserve, i.e. are unusable to drive the vehicle, but important
  # to mitigate the risk of "bricking" the pack if any cell's voltage
  # drops below its minimum-allowable value.
  #
  # It is widely believed that the Nissan BMS is designed to report its
  # best estimate of usable kWh in units (called the "gid" by the author
  # of LeafSpy) of 80 Wh.
  #
  # Any BMS *may* revise its current estimate of usable kWh, if its
  # estimate of the "resting voltage" of the pack, given its current
  # estimate of the average temperature of its cells, is inconsistent with
  # its current estimate for usable kWh.  There is normally a lookup
  # table in a BMS for this purpose, with entries derived from a
  # cell-manufacturer's spec sheet or from an empirical observation of
  # typical cell-behaviour in a current batch of cells.  I doubt any
  # automotive BMS will use a heuristic method to update its lookup
  # table based on the data it has collected from its pack's behaviour --
  # that could become quite unsafe!  Instead I think the method used
  # in a Nissan BMS is to make incremental corrections to its current estimate
  # for the gids remaining in the pack when there's a shift in its
  # temperature (and possibly in its average cell-voltage differential);
  # to adjust its estimated SOH (i.e. the pack's capacity) whenever
  # the pack has been discharged almost fully -- and perhaps the SOH is
  # adjusted at other times.
  #
  # n.b. the SOC as reported to me on my dashboard is rather different to the
  # SOC recorded by LeafSpy.  To estimate the "real" SOC, one might scale the
  # dashboard readout by 0.8 and add 15.  Thus: 100% SOC on the dash is thus
  # approx 95% of the pack's capacity, and there's still about 15% of the
  # capacity available with a "flat" battery.  The substantial bottom margin
  # is presumably to mitigate the risk of catastrophic damage due to
  # undervoltage due to self-discharge after a turtling incident.  See
  # https://cthombor.wpcomstaging.com/50kwh-upgrade-to-my-e-nv200/50kwh-upgrade-to-my-24kwh-2014-nissan-e-nv200-part-3-estimation-of-usable-kwh/

  pd <- m$logdata |>
    select(date_time, gids, lSOC, est_soc, soh) |>
    mutate(
      gids_scaled = gids / (soh / 100),
      soc = if(soc_type == "est_soc") est_soc else lSOC
    ) |>
    arrange(date_time)

  # curiously, xts insists on UTC for all stored time/date data. Our goal is to
  # interpret from_date and to_date consistently with the x-axis-labels of
  # plot.xts, and we refuse to display date/times that are actually in UTC. What
  # a muddle!

  # Warning: the date/time comparisons below are hazardous, as they may depend
  # on difficult-to-discover environment variables (such as the *nix-ish TZ,
  # which doesn't have an exact translation in a Win11 environment due to its
  # weak support for client-server computing).  They may also depend on the
  # order of loading library(tidyverse) and library(xts).  What a muddle!
  from_idx <- ifelse(is.null(from_date),
                     ifelse(is.null(from_idx), 1, from_idx),
                     dplyr::first(which(
                       pd$date_time >= as.POSIXct(from_date)
                     )))
  to_idx <- ifelse(is.null(to_date),
                   ifelse(is.null(to_idx), nrow(m$logdata), to_idx),
                   dplyr::last(which(
                     pd$date_time <= as.POSIXct(to_date)
                   )))
  if (is.na(from_idx) || is.na(to_idx)) {
    warning("Date out of range")
  } else if (from_idx >= to_idx) {
    warning("from_date is not before to_date")
  }
  pd <- pd |> slice(from_idx:to_idx)

  min_soc <- if (is.null(min_soc)) 0 else min_soc
  max_soc <- if (is.null(max_soc)) 1 else max_soc
  extreme_socs <- (pd$soc < min_soc) | (pd$soc > max_soc)
  missings <- is.na(pd$soc) | is.na(pd$gids_scaled)
  cat("Filtering out",
      sum(missings, na.rm = TRUE), "incomplete records, and",
      sum(extreme_socs, na.rm = TRUE), "extreme-soc records\n")
  pd <- pd |>
    filter_out(extreme_socs | missings)

  stopifnot(nrow(pd) > 0)

  max_soh <- max(pd$soh, na.rm = TRUE)
  min_soh <- min(pd$soh, na.rm = TRUE)

  mod <- lm(pd$soc ~ pd$gids_scaled)
  min_s <- mod$coefficients["(Intercept)"]
  slope_s <- mod$coefficients["pd$gids_scaled"]

  pd <- pd |> mutate(computed_soc = min_s + slope_s * gids)
  ggplot(pd, aes(x = gids_scaled, y = soc)) +
    labs(y = soc_type, x = "GIDS / SOH") +
    geom_point() +
    labs(
      title = paste0(
        m$name,
        ": from #",
        from_idx,
        " to #",
        to_idx,
        if (min_soc == 0)
          ""
        else
          paste0(", ", min_soc, " ≤ SOC", ), if (max_soc == 1)
            ""
        else
          if (min_soc == 0)
            paste0(", SOC ≤ ", max_soc)
        else
          paste0(" ≤ ", max_soc),
        ". SOH = ",
        min_soh,
        "% to ",
        max_soh,
        "%"),
      subtitle = paste0("Best-fit SOC = ",
                        round(min_s, 3),
                        " + ",
                        round(slope_s, 5),
                        " * gids / SOH")
      ) +
    geom_line(
      data = pd,
      colour = "red",
      mapping = aes(x = gids, y = computed_soc)
    ) +
    theme(legend.position = "none") +
    theme(plot.subtitle=element_text(color="red"))
}
