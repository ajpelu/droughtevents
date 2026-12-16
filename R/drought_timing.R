#' Onset and peak of drought events at a shorter time scale
#'
#' @description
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
#'   at the short scale is searched. Default `12`.
#'
#' @details
#' All drought runs at the short scale are used (no minimum duration, no
#' pooling). The onset (`onset_short`) is the start of the first short-scale
#' run that overlaps the window from `date_start - lookback` months to
#' `date_end`. If that run started before the window, its real start is
#' used. The peak (`peak_short`) is the month with the lowest short-scale
#' value between `onset_short` and `date_end`. Lags are positive when the
#' short scale leads the long scale. Events without any short-scale drought
#' run in the window get `NA` and `n_runs_short = 0`.
#' Runs that start before the end of the previous event are not used, so a
#' short-scale run is never assigned to two events.
#' Negative lags mean that the long scale crosses the threshold first. This
#' typically happens when an event starts shortly after a previous one: the
#' long scale still carries the earlier deficit, so the new event is a
#' re-intensification rather than a new drought.
#'
#' @return The `drought_assessment` of `vname` as a tibble, with extra
#'   columns `onset_short`, `peak_short`, `peak_short_value`, `n_runs_short`
#'   (number of short-scale runs in the window), `lag_onset` and `lag_peak`
#'   (in months).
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
                          peak_short_value = NA_real_, n_runs_short = 0L)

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
    if (nrow(r) == 0) return(empty_row)

    onset <- min(r$date_start)
    s <- series[series$date >= onset & series$date <= ref$date_end[i], ]
    k <- which.min(s[[vname_short]])

    data.frame(onset_short = onset,
               peak_short = s$date[k],
               peak_short_value = s[[vname_short]][k],
               n_runs_short = nrow(r))
  })
  # empty_row[0, ] keeps the columns when there are no events
  timing <- dplyr::bind_rows(c(list(empty_row[0, ]), timing))

  # Lags in months (positive: the short scale leads the long scale)
  month_index <- function(d) {
    as.integer(format(d, "%Y")) * 12L + as.integer(format(d, "%m"))
  }

  dplyr::bind_cols(ref, timing) |>
    dplyr::mutate(
      lag_onset = month_index(.data$date_start) - month_index(.data$onset_short),
      lag_peak = month_index(.data$date_peak) - month_index(.data$peak_short)
    )
}
