#' plot_gid_ahr: explore kwh v ahr v gid
#'
#' Plots reveal that gid is a biased estimate of Ah remaining, with
#' a multiplicative factor of pack_volts explaining most of the variance.
#' 1 GID = 80 Wh is a good estimate, except when there's a recalibration
#' or adjustment for a change in pack temperature.
#'
#'
#'
#' @param m a thmodel
#' @param from_date starting date/time
#' @param to_date ending date/time
#' @param from_idx starting index in thmodel, ignored if !is.null(from_date)
#' @param to_idx ending index in thmodel, ignored if !is.null(to_date)
#'
#' @returns an Environment
#' @export
#'
#' @examples
#' plot_gid_ahr(eNV200ac24kWh_2025)
#' plot_gid_ahr(eNV200ac24kWh_2025, min_soc = 70)
plot_gid_ahr <- function(m,
                     from_date = NULL,
                     to_date = NULL,
                     from_idx = NULL,
                     to_idx = NULL)
{
  pd <- m$logdata |>
    arrange(date_time) |>
    group_by(segnum) |>
    select(
      date_time,
      segnum,
      gids,
      soc,
      soh,
      a_hr,
      pack_volts,
      pack_amps,
      pack_avg_temp,
      est_Joule_heating_kWh,
      est_polarisation_heating_kWh,
      est_entropic_heating_kWh,
      est_soc,
      x12v_bat_volts,
      x12v_bat_amps,
      delta_t
    ) |>
    mutate(
      gids_scaled = gids / (soh / 100),
      'Volts - 340' = pack_volts - 340,
      soc = soc / 1e4,
      # BMS scaling
      A_hr = a_hr / 1e4,
      # BMS scaling
      kWh_remaining_from_gids = gids * 0.08,
      # assuming 1 gid = 80 Wh
      delta_kWh = if_else(
        segnum == 0,
        0,
        -pack_amps * pack_volts * delta_t / 3.6e6
      ),
      delta_Ah = if_else(
        segnum == 0,
        0,
        -pack_amps * delta_t / 3600
      ),
      LVDC_amps = as.numeric(x12v_bat_volts),
      LVDC_volts = as.numeric(x12v_bat_volts),
      delta_LVDC_kWh = if_else(
        segnum == 0,
        0,
        LVDC_amps * LVDC_volts * delta_t / 3.6e6
      ),

    ) |>
    ungroup() |>
    mutate( # sum across all segments
      cumsum_delta_Ah = cumsum(delta_Ah),
      cumsum_delta_kWh = cumsum(delta_kWh),
      cumsum_delta_LVDC_kWh = cumsum(delta_LVDC_kWh)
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
      group_by(segnum) |>
      mutate(
        segment_cumsum_delta_kWh = cumsum_delta_kWh -
          first(cumsum_delta_kWh) +
          first(kWh_remaining_from_gids), # normalise
        segment_cumsum_delta_Ah = cumsum_delta_Ah -
          first(cumsum_delta_Ah),
        segment_elec_heating_kWh = est_Joule_heating_kWh +
          est_polarisation_heating_kWh -
          first(est_Joule_heating_kWh +
                  est_polarisation_heating_kWh +
                  est_entropic_heating_kWh),
        # excludes A/C cooling
        segment_cumsum_delta_LVDC_kWh = cumsum_delta_LVDC_kWh -
          first(cumsum_delta_LVDC_kWh),
        segment_est_charge_kWh = segment_cumsum_delta_kWh -
          segment_elec_heating_kWh - segment_cumsum_delta_LVDC_kWh,
        'kWh from gids * 80Wh' = kWh_remaining_from_gids,
        'LeafSpy %soc * %soh * 48.5 kWh' =
          (soc / 100) * (soh / 100) * 48.5,
        'Est. %soc * %soh * 47 kWh' =
          est_soc * (soh / 100) * 47,
        'segment_cumsum_delta_Ah * kV' =
          segment_cumsum_delta_Ah * pack_volts / 1000 -
          first(segment_cumsum_delta_Ah * pack_volts / 1000) +
          first(kWh_remaining_from_gids)
      ) |>
      ungroup() |>
      filter_out(segnum == 0)

  if (nrow(pd) == 0) {
    warning("No data to plot!")
  }

  pdts <- pd |>
    select(date_time,
           'kWh from gids * 80Wh',
           segment_est_charge_kWh,
           segment_elec_heating_kWh,
           segment_cumsum_delta_LVDC_kWh,
           'LeafSpy %soc * %soh * 48.5 kWh',
           'Est. %soc * %soh * 47 kWh',
           'segment_cumsum_delta_Ah * kV',
           pack_avg_temp
           ) |>
    xts::as.xts()
  plot(pdts,
       type = "p",
       legend.loc = "top",
       main = m$name)

}
