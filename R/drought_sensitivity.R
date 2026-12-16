#' Sensitivity of drought events to detection parameters
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Runs [droughts()] over all combinations of index time scale (`vname`),
#' `threshold`, `min_duration` and `max_gap`, and summarises the detected
#' events for each combination.
#'
#' @param df A `data.frame` or `tibble`, as in [droughts()].
#' @param vname Character vector with one or more index columns
#'   (e.g. different time scales: `c("spei6", "spei12", "spei24")`).
#' @param threshold Numeric vector of thresholds.
#' @param min_duration Integer vector of minimum durations (months).
#' @param max_gap Integer vector of maximum gaps for pooling (months).
#' @param return_events Logical. If `TRUE`, also return all events.
#'
#' @return If `return_events = FALSE` (default), a tibble with one row per
#'   combination and columns `vname`, `threshold`, `min_duration`, `max_gap`,
#'   `n_events`, `total_months` (sum of `d_duration`), `total_months_dry`, `mean_duration`,
#'   `max_duration`, `max_severity` and `date_max_severity` (`date_start` of
#'   the most severe event). Combinations with no events have `n_events = 0`,
#'   `total_months = 0` and `NA` in the other metrics.
#'
#'   If `return_events = TRUE`, a list with `summary` (the tibble above) and
#'   `events` (the `drought_assessment` of every combination, with the
#'   parameter columns added).
#'
#' @seealso [droughts()]
#'
#' @examples
#' data(spei_granada)
#' s <- drought_sensitivity(
#'   spei_granada,
#'   vname = c("spei6", "spei12", "spei24"),
#'   threshold = c(-1, -1.28, -1.5),
#'   min_duration = 2,
#'   max_gap = c(0, 2)
#' )
#' s
#'
#' @export
drought_sensitivity <- function(df, vname,
                                threshold = c(-1, -1.28, -1.5),
                                min_duration = c(1, 2, 3),
                                max_gap = c(0, 1, 2),
                                return_events = FALSE) {

  missing_vars <- setdiff(vname, names(df))
  if (length(missing_vars) > 0) {
    cli::cli_abort("Variable{?s} {.val {missing_vars}} not found in the data frame.")
  }

  if (!is.logical(return_events) || length(return_events) != 1 ||
      is.na(return_events)) {
    cli::cli_abort("{.arg return_events} must be TRUE or FALSE.")
  }

  # All parameter combinations (vname varies slowest)
  grid <- expand.grid(
    max_gap = max_gap,
    min_duration = min_duration,
    threshold = threshold,
    vname = vname,
    stringsAsFactors = FALSE,
    KEEP.OUT.ATTRS = FALSE
  )
  grid <- dplyr::as_tibble(grid[, c("vname", "threshold", "min_duration", "max_gap")])

  # Run droughts() once per combination
  assessments <- lapply(seq_len(nrow(grid)), function(i) {
    droughts(df,
             vname = grid$vname[i],
             threshold = grid$threshold[i],
             min_duration = grid$min_duration[i],
             max_gap = grid$max_gap[i])$drought_assessment
  })

  # Summary metric, NA when there are no events
  metric <- function(f) {
    vapply(assessments, function(x) if (nrow(x) == 0) NA_real_ else f(x),
           numeric(1))
  }

  summary <- grid |>
    dplyr::mutate(
      n_events = vapply(assessments, nrow, integer(1)),
      total_months = vapply(assessments, function(x) sum(x$d_duration),
                            numeric(1)),
      total_months_dry = vapply(assessments, function(x) sum(x$d_duration_dry),
                                numeric(1)),
      mean_duration = metric(function(x) mean(x$d_duration)),
      max_duration = metric(function(x) max(x$d_duration)),
      max_severity = metric(function(x) max(x$d_severity)),
      date_max_severity = do.call(c, lapply(assessments, function(x) {
        if (nrow(x) == 0) as.Date(NA) else x$date_start[which.max(x$d_severity)]
      }))
    )

  if (!return_events) {
    return(summary)
  }

  events <- dplyr::bind_rows(lapply(seq_along(assessments), function(i) {
    params <- grid[rep(i, nrow(assessments[[i]])), ]
    dplyr::bind_cols(params, dplyr::as_tibble(assessments[[i]]))
  }))

  list(summary = summary, events = events)
}
