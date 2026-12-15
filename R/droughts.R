#' @title Detect and summarize drought events from SPEI droughts index time series
#'
#' @description
#' Identifies drought events following run theory: an event is a run of consecutive
#' months in which the index falls below `threshold`, lasting at least `min_duration`
#' months. Returns the processed dataset, the detected drought events, and a summary
#' of their characteristics.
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
#'   Default `0` (no pooling). Equivalent to `tmin - 1` in `lfstat::pool_it()`.
#'
#' @return A named list with three elements:
#' * `data`: the original data frame with drought flags and durations.
#' * `drought_events`: only the rows that are part of drought events (duration >= `min_duration`).
#' * `drought_assessment`: one row per event with its duration, intensity, severity,
#'   peak (lowest index value), and timing (`date_start`, `date_end`, `date_peak`,
#'   `month_peak`, `minyear`, `maxyear`, `rangeDate`).
#'
#' @details
#' * A month is classified as drought when the index is strictly below `threshold`
#'   (`x < threshold`); values equal to the threshold are not drought.
#' * Missing values (`NA`) terminate a drought event. Gaps are not interpolated.
#' * If the minimum index value occurs in more than one month of an event,
#'   `date_peak` and `month_peak` refer to the first of them.
#' * Events at the start or end of the series are kept, even if they may be truncated.
#' * If no event is detected, `drought_assessment` is an empty data frame with all
#'   columns.
#'
#' @examples
#' data(spei_granada)
#' # Detect droughts in the SPEI-12 time series with a threshold of -1.28
#' droughts_result <- droughts(spei_granada, vname = "spei12", threshold = -1.28)
#'
#' @importFrom lubridate make_date
#' @importFrom dplyr mutate group_by summarise filter ungroup
#' @importFrom data.table rleid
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

  events_computation <- aux |>
    dplyr::group_by(index_events = data.table::rleid(.data$is_drought)) |>
    dplyr::mutate(drought_duration = sum(.data$is_drought)) |>
    dplyr::ungroup()

  is_drought_event <- events_computation |>
    dplyr::filter(.data$drought_duration >= min_duration)

  if (nrow(is_drought_event) == 0) {
    # No events detected, build empty summary with the right columns
    da <- data.frame(
      index_events = integer(0),
      d_duration = numeric(0),
      d_intensity = numeric(0),
      d_severity = numeric(0),
      peak = numeric(0),
      month_peak = integer(0),
      minyear = integer(0),
      maxyear = integer(0),
      rangeDate = character(0),
      date_start = as.Date(character(0)),
      date_end   = as.Date(character(0)),
      date_peak  = as.Date(character(0))
    )
  } else {
    da <- is_drought_event |>
      dplyr::group_by(.data$index_events) |>
      dplyr::summarise(
        d_duration = unique(.data$drought_duration),
        d_intensity = mean(.data[[vname]], na.rm = TRUE),
        d_severity = sum(abs(.data[[vname]]), na.rm = TRUE),
        peak = min(.data[[vname]]),
        month_peak = .data$month[which.min(.data[[vname]])],
        minyear = min(.data$year),
        maxyear = max(.data$year),
        rangeDate = paste(
          format(min(.data$date, na.rm = TRUE), "%b"),
          "-",
          format(max(.data$date, na.rm = TRUE), "%b")
        ),
        date_start = min(.data$date),
        date_end   = max(.data$date),
        date_peak  = .data$date[which.min(.data[[vname]])],
        .groups = "drop"
      )
  }

  out <- list(
    data = events_computation,
    drought_events = is_drought_event,
    drought_assessment = da)

  class(out) <- c("droughts", "list")

  return(out)
}









