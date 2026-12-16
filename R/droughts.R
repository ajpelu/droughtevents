#' @title Detect and summarize drought events from SPEI droughts index time series
#'
#' @description
#' Identifies drought events following run theory: an event is a run of consecutive
#' months in which the index falls below `threshold`, lasting at least `min_duration`
#' months. Optionally, drought runs separated by short non-drought periods can be
#' pooled into a single event (`max_gap`). Returns the processed dataset, the
#' detected drought events, and a summary of their characteristics.
#'
#' @param df A `data.frame` or `tibble` containing the time series data.
#' Must include either:
#' - a `date` column of class `Date` or `POSIXct`, or
#' - separate `year` and `month` columns.
#' - a numeric column specified by `vname` that contains the drought index values.
#' @param vname A string indicating the name of the numeric column to be evaluated (e.g., `"spei12"`).
#' @param threshold A numeric threshold below which values are considered part of a drought event.
#' @param min_duration Minimum number of consecutive months below `threshold` for a run to be considered a drought event.
#' A single integer >= 1.
#' @param max_gap Maximum number of consecutive non-drought months allowed
#'   between two drought runs for them to be pooled into a single event
#'   (inter-event time criterion). Pooling is applied before `min_duration`.
#'   Default `0` (no pooling). Comparable to `tmin` in [lfstat::pool_it()],
#'   which is expressed in days.
#'
#' @return A named list of class `"droughts"` with three elements:
#' * `data`: the input data frame with helper columns: `is_drought`
#'   (1 if below `threshold`), `run_id`, `bridge` (non-drought month pooled
#'   into an event), `in_event`, `event_id` and `drought_duration`.
#' * `drought_events`: only the rows that belong to drought events
#'   (`drought_duration >= min_duration`), including pooled gap months.
#' * `drought_assessment`: a tibble with one row per event and columns:
#'   - `event_id`: event identifier.
#'   - `date_start`, `date_end`, `date_peak`: first, last and peak month
#'     (first day of the month).
#'   - `d_duration`: event duration in months (full span, including pooled
#'     gap months).
#'   - `d_severity`: `-sum(x)` over the event (positive values in pooled gaps
#'     reduce it).
#'   - `d_intensity`: mean index value over the event.
#'   - `peak`: lowest index value in the event.
#'   - `d_duration_dry`: number of months below `threshold`.
#'   - `d_severity_dry`: `-sum(x)` over months below `threshold` only.
#'   - `n_pooled`: number of drought runs pooled into the event
#'     (1 if not pooled).
#'
#' @details
#' * A month is classified as drought when the index is strictly below `threshold`
#'   (`x < threshold`); values equal to the threshold are not drought.
#' * Some sources round the index (for example, to one decimal). With
#'   rounded data, values equal to `threshold` are common, and they are
#'   not drought months. Use data with full precision when possible.
#' * Missing values (`NA`) terminate a drought event. Gaps are not interpolated.
#' * If the minimum index value occurs in more than one month of an event,
#'   `date_peak` refers to the first of them.
#' * Events at the start or end of the series are kept, even if they may be truncated.
#' * If no event is detected, `drought_assessment` is an empty tibble with all
#'   columns.
#'
#' **Pooling of dependent events.** If `max_gap > 0`, drought runs separated
#' by `max_gap` or fewer consecutive non-drought months are pooled into a
#' single event (inter-event time criterion; Tallaksen et al. 1997;
#' Fleig et al. 2006). Pooling is applied before `min_duration`, so two
#' short runs may form a valid event. For a pooled event, `d_duration`,
#' `d_severity`, `d_intensity` and `peak` are computed over the full span,
#' including the non-drought months of the gap. Positive values in the gap
#' therefore reduce `d_severity`, and `d_intensity` can be above `threshold`.
#' `d_duration_dry` and `d_severity_dry` use only the months below
#' `threshold`. NA values are never bridged: an NA always ends an event.
#' `max_gap` is comparable to `tmin` in [lfstat::pool_it()], but `tmin` is
#' expressed in days; with monthly data, `max_gap = 2` corresponds to
#' approximately `tmin = 106`.
#' As a consequence, pooling can increase the number of events: short runs
#' that do not reach `min_duration` alone may form a valid pooled event.
#'
#' **Severity.** `d_severity` is `-sum(x)` over the event, the convention
#' used for standardised indices (e.g. Spinoni et al. 2019). It does not
#' depend on `threshold`, so the severity of the same event can be compared
#' across thresholds. In hydrology, severity is often the deficit below the
#' threshold, `sum(threshold - x)`. For an event without pooling, the
#' deficit is `d_severity + d_duration * threshold`. This does not hold for
#' pooled events, because the months of the gap are above the threshold.
#'
#' @examples
#' data(spei_granada)
#'
#' # Drought events in the SPEI-12 series (threshold = 10th percentile)
#' r <- droughts(spei_granada, vname = "spei12", threshold = -1.28)
#' head(r$drought_assessment)
#'
#' # Pool events separated by up to 2 non-drought months
#' r_pooled <- droughts(spei_granada, vname = "spei12", threshold = -1.28,
#'                      max_gap = 2)
#' nrow(r$drought_assessment)
#' nrow(r_pooled$drought_assessment)
#'
#' # Pooled events and their dry-month metrics
#' subset(r_pooled$drought_assessment, n_pooled > 1,
#'        select = c(date_start, date_end, d_duration, d_duration_dry,
#'                   n_pooled, d_severity, d_severity_dry))
#'
#' @references
#' Tallaksen, L. M., Madsen, H., & Clausen, B. (1997). On the definition and
#' modelling of streamflow drought duration and deficit volume.
#' *Hydrological Sciences Journal*, 42(1), 15-33.
#' \doi{10.1080/02626669709492003}
#'
#' Fleig, A. K., Tallaksen, L. M., Hisdal, H., & Demuth, S. (2006). A global
#' evaluation of streamflow drought characteristics. *Hydrology and Earth
#' System Sciences*, 10(4), 535-552. \doi{10.5194/hess-10-535-2006}
#'
#' Spinoni, J., Barbosa, P., De Jager, A., McCormick, N., Naumann, G.,
#' Vogt, J. V., Magni, D., Masante, D., & Mazzeschi, M. (2019). A new global
#' database of meteorological drought events from 1951 to 2016. *Journal of
#' Hydrology: Regional Studies*, 22, 100593.
#' \doi{10.1016/j.ejrh.2019.100593}
#'
#' @importFrom lubridate make_date
#' @importFrom dplyr mutate group_by summarise filter ungroup
#' @importFrom rlang .data
#' @export

droughts <- function(df, vname, threshold, min_duration = 2, max_gap = 0) {

  if (!inherits(df, "data.frame")) {
    cli::cli_abort("{.arg df} must be a data frame or tibble.")
  }

  if (!vname %in% names(df)) {
    cli::cli_abort("Variable {.val {vname}} not found in the data frame.")
  }

  if (!is.numeric(df[[vname]])) {
    cli::cli_abort("Variable {.val {vname}} must be numeric.")
    }

  if (!is.numeric(threshold)) {
    cli::cli_abort("{.arg threshold} must be a numeric value.")
  }

  if (!is.numeric(min_duration) || length(min_duration) != 1 ||
      is.na(min_duration) || min_duration < 1 ||
      min_duration != round(min_duration)) {
    cli::cli_abort("{.arg min_duration} must be a single integer >= 1.")
  }

  if (!is.numeric(max_gap) || length(max_gap) != 1 || is.na(max_gap) ||
      max_gap < 0 || max_gap != round(max_gap)) {
    cli::cli_abort("{.arg max_gap} must be a single non-negative integer.")
  }

  df <- .check_date(df)

  aux <- df |>
    dplyr::mutate(
      is_drought = ifelse(.data[[vname]] < threshold, 1, 0),
      date = lubridate::make_date(.data$year, .data$month)
    )

  # Runs of consecutive drought / non-drought months
  events_computation <- aux |>
    dplyr::mutate(run_id = .rleid(.data$is_drought))

  # Inter-event time (IT) pooling: a non-drought run of length <= max_gap
  # between two drought runs is merged into a single event.
  # NA runs are never bridged (NA terminates an event).
  runs <- events_computation |>
    dplyr::group_by(.data$run_id) |>
    dplyr::summarise(
      run_type = dplyr::first(.data$is_drought),
      run_length = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      bridge = .data$run_type %in% 0 &
        .data$run_length <= max_gap &
        dplyr::lag(.data$run_type) %in% 1 &
        dplyr::lead(.data$run_type) %in% 1
    )

  events_computation <- events_computation |>
    dplyr::left_join(dplyr::select(runs, "run_id", "bridge"), by = "run_id") |>
    dplyr::mutate(
      in_event = .data$is_drought %in% 1 | .data$bridge,
      event_id = .rleid(.data$in_event)
    ) |>
    dplyr::group_by(.data$event_id) |>
    dplyr::mutate(drought_duration = ifelse(.data$in_event, dplyr::n(), 0)) |>
    dplyr::ungroup()

  is_drought_event <- events_computation |>
    dplyr::filter(.data$drought_duration >= min_duration)

  if (nrow(is_drought_event) == 0) {
    # No events detected, build empty summary with the right columns
    da <- dplyr::tibble(
      event_id = integer(0),
      d_duration = integer(0),
      d_duration_dry = numeric(0),
      n_pooled = integer(0),
      d_intensity = numeric(0),
      d_severity = numeric(0),
      d_severity_dry = numeric(0),
      peak = numeric(0),
      date_start = as.Date(character(0)),
      date_end   = as.Date(character(0)),
      date_peak  = as.Date(character(0))
    )
  } else {
    da <- is_drought_event |>
      dplyr::group_by(.data$event_id) |>
      dplyr::summarise(
        d_duration = dplyr::n(),
        d_duration_dry = sum(.data$is_drought),
        n_pooled = dplyr::n_distinct(.data$run_id[.data$is_drought == 1]),
        d_intensity = mean(.data[[vname]], na.rm = TRUE),
        d_severity = -sum(.data[[vname]], na.rm = TRUE),
        d_severity_dry = -sum(.data[[vname]][.data$is_drought == 1], na.rm = TRUE),
        peak = min(.data[[vname]]),
        date_start = min(.data$date),
        date_end   = max(.data$date),
        date_peak  = .data$date[which.min(.data[[vname]])],
        .groups = "drop"
      )
  }

  assessment_cols <- c("event_id", "date_start", "date_end", "date_peak",
                       "d_duration", "d_severity", "d_intensity", "peak",
                       "d_duration_dry", "d_severity_dry", "n_pooled")
  da <- da[, assessment_cols]

  out <- list(
    data = events_computation,
    drought_events = is_drought_event,
    drought_assessment = da)

  class(out) <- c("droughts", "list")

  return(out)
}









