#' Onset and peak of drought events at a shorter time scale
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Drought events detected at long time scales (e.g. SPEI-12) start and peak
#' late because of the accumulation window. For each event detected at
#' `vname`, this function finds its onset and peak at a shorter time scale
#' (`vname_short`) and returns the lags in months.
#'
#' @param df A `data.frame` or `tibble`, as in [droughts()].
#' @param vname Column with the long time scale used to detect events.
#' @param vname_short Column with the short time scale (e.g. `"spei3"`).
#' @param threshold,min_duration,max_gap Detection parameters for `vname`,
#'   as in [droughts()].
#' @param threshold_short Threshold for `vname_short`. Defaults to
#'   `threshold`.
#' @param lookback Number of months before `date_start` in which the onset
#'   at the short scale is searched. Default `12`. It should not be longer
#'   than the time scale of `vname`: a short-scale deficit older than the
#'   accumulation window cannot contribute to the long-scale event.
#'
#' @details
#' All drought runs at the short scale are used (no minimum duration, no
#' pooling). The onset (`onset_short`) is the start of the first short-scale
#' run that overlaps the window from `date_start - lookback` months to
#' `date_end`. If that run started before the window, its real start is
#' used. Runs that start before the end of the previous event are not used,
#' so a short-scale run is never assigned to two events.
#'
#' `onset_type` is `"new"` when a short-scale run starts in the window,
#' `"continued"` when no run starts in the window but a run that started
#' during the previous event is still active when the event starts, and
#' `"none"` when there is no short-scale run. Onset, peak and lags are `NA`
#' unless `onset_type` is `"new"`. An event with `onset_type = "none"` is
#' usually carried by the accumulation window of the long time scale,
#' without a new short-term deficit.
#'
#' The peak (`peak_short`) is the month with the lowest short-scale value
#' between `onset_short` and `date_peak`, so `lag_peak` is never negative.
#' It is `NA` when the onset comes after `date_peak`.
#'
#' Lags are positive when the short scale leads the long scale. A negative
#' `lag_onset` means that the long scale crosses the threshold first. This
#' typically happens when an event starts shortly after a previous one
#' (small `gap_previous`): the long scale still carries the earlier
#' deficit, so the new event is a re-intensification rather than a new
#' drought.
#'
#' @return The `drought_assessment` of `vname` as a tibble, with extra
#'   columns `onset_short`, `peak_short`, `peak_short_value`, `n_runs_short`
#'   (number of short-scale runs in the window), `onset_type`, `gap_previous` (months
#'   between the end of the previous event and the start of the event; `NA`
#'   for the first event), `lag_onset` and `lag_peak` (in months).
#'
#' @seealso [droughts()]
#'
#' @examples
#' data(spei_granada)
#' tm <- drought_timing(spei_granada, vname = "spei12", vname_short = "spei3")
#' tm[, c("date_start", "onset_short", "lag_onset",
#'        "date_peak", "peak_short", "lag_peak")]
#'
#' @importFrom lubridate %m-% %m+%
#' @export
drought_timing <- function(df, vname, vname_short,
                           threshold = -1.28,
                           threshold_short = threshold,
                           min_duration = 2,
                           max_gap = 0,
                           lookback = 12) {

  if (!is.character(vname_short) || length(vname_short) != 1 ||
      !vname_short %in% names(df)) {
    cli::cli_abort("{.arg vname_short} must be a single column of {.arg df}.")
  }

  if (!is.numeric(lookback) || length(lookback) != 1 || is.na(lookback) ||
      lookback < 0 || lookback != round(lookback)) {
    cli::cli_abort("{.arg lookback} must be a single non-negative integer.")
  }

  # Reference events at the long time scale
  ref <- droughts(df, vname = vname, threshold = threshold,
                  min_duration = min_duration,
                  max_gap = max_gap)$drought_assessment
  ref <- dplyr::as_tibble(ref)

  # All drought runs at the short time scale (no minimum duration, no pooling)
  short <- droughts(df, vname = vname_short, threshold = threshold_short,
                    min_duration = 1, max_gap = 0)
  runs <- short$drought_assessment
  series <- short$data[, c("date", vname_short)]

  empty_row <- data.frame(onset_short = as.Date(NA), peak_short = as.Date(NA),
                          peak_short_value = NA_real_, n_runs_short = 0L,
                          onset_type = NA_character_)

  timing <- lapply(seq_len(nrow(ref)), function(i) {
    # Search window: runs that overlap the lookback window keep their real
    # start, but runs that started during the previous event are excluded,
    # so a short-scale run is never assigned to two events
    window_start <- ref$date_start[i] %m-% months(lookback)
    r <- runs[runs$date_end >= window_start &
                runs$date_start <= ref$date_end[i], ]
    if (i > 1) {
      r <- r[r$date_start > ref$date_end[i - 1], ]
    }
    if (nrow(r) == 0) {
      # No new run: check whether a run that started during the previous
      # event is still active when this event starts
      continued <- i > 1 && any(runs$date_start <= ref$date_end[i - 1] &
                                  runs$date_end >= ref$date_start[i])
      out <- empty_row
      out$onset_type <- if (continued) "continued" else "none"
      return(out)
    }

    onset <- min(r$date_start)
    # Short-scale peak: lowest value between the onset and the long-scale
    # peak (NA if the onset comes after the long-scale peak)
    s <- series[series$date >= onset & series$date <= ref$date_peak[i], ]
    k <- which.min(s[[vname_short]])
    has_peak <- length(k) == 1

    data.frame(onset_short = onset,
               peak_short = if (has_peak) s$date[k] else as.Date(NA),
               peak_short_value = if (has_peak) s[[vname_short]][k] else NA_real_,
               n_runs_short = nrow(r),
               onset_type = "new")
  })
  # empty_row[0, ] keeps the columns when there are no events
  timing <- dplyr::bind_rows(c(list(empty_row[0, ]), timing))

  # Lags in months (positive: the short scale leads the long scale)
  month_index <- function(d) {
    as.integer(format(d, "%Y")) * 12L + as.integer(format(d, "%m"))
  }

  dplyr::bind_cols(ref, timing) |>
    dplyr::mutate(
      gap_previous = month_index(.data$date_start) -
        month_index(dplyr::lag(.data$date_end)) - 1L,
      lag_onset = month_index(.data$date_start) - month_index(.data$onset_short),
      lag_peak = month_index(.data$date_peak) - month_index(.data$peak_short)
    )
}
