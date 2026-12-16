#' Robustness of drought events to detection parameters
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' For each drought event detected with a reference configuration, computes
#' how often an overlapping event is detected across alternative
#' combinations of `threshold`, `min_duration` and `max_gap`, for a single
#' index time scale.
#'
#' @param df A `data.frame` or `tibble`, as in [droughts()].
#' @param vname A single index column (one time scale).
#' @param reference A list with `threshold`, `min_duration` and `max_gap`
#'   defining the reference configuration.
#' @param threshold,min_duration,max_gap Vectors of alternative values, as in
#'   [drought_sensitivity()]. The reference configuration is excluded if it
#'   is part of the grid.
#'
#' @details
#' A reference event is detected in a configuration when at least one event
#' of that configuration shares at least one month with it. The Jaccard
#' index is the number of shared months divided by the number of months in
#' the union of the reference event and the overlapping events.
#' Robustness is not computed across time scales, because events at longer
#' scales are lagged by construction.
#' Robustness is relative to the grid of alternative configurations: short
#' events are not detected by configurations with a larger `min_duration`
#' or a stricter `threshold` than their peak, so their robustness is lower
#' partly by construction. Report the grid together with the results.
#'
#' @return The reference `drought_assessment` as a tibble, with four extra
#'   columns: `n_configs` (alternative configurations), `n_detected`,
#'   `robustness` (`n_detected / n_configs`) and `mean_jaccard` (mean Jaccard
#'   index over the configurations where the event is detected; `NA` if
#'   never detected).
#'
#' @seealso [drought_sensitivity()], [droughts()]
#'
#' @examples
#' data(spei_granada)
#' r <- drought_robustness(spei_granada, vname = "spei12")
#' r[, c("date_start", "date_end", "d_duration", "robustness", "mean_jaccard")]
#'
#' @export
drought_robustness <- function(df, vname,
                               reference = list(threshold = -1.28,
                                                min_duration = 2,
                                                max_gap = 0),
                               threshold = c(-1, -1.28, -1.5),
                               min_duration = c(1, 2, 3),
                               max_gap = c(0, 1, 2)) {

  if (!is.character(vname) || length(vname) != 1) {
    cli::cli_abort("{.arg vname} must be a single column name (one time scale).")
  }

  ref_names <- c("threshold", "min_duration", "max_gap")
  if (!is.list(reference) || !all(ref_names %in% names(reference))) {
    cli::cli_abort("{.arg reference} must be a list with {.val {ref_names}}.")
  }

  # Reference events
  ref <- droughts(df, vname = vname,
                  threshold = reference$threshold,
                  min_duration = reference$min_duration,
                  max_gap = reference$max_gap)$drought_assessment
  ref <- dplyr::as_tibble(ref)

  # Alternative configurations (reference excluded)
  sens <- drought_sensitivity(df, vname = vname, threshold = threshold,
                              min_duration = min_duration, max_gap = max_gap,
                              return_events = TRUE)
  configs <- sens$summary[, ref_names]
  is_ref <- configs$threshold == reference$threshold &
    configs$min_duration == reference$min_duration &
    configs$max_gap == reference$max_gap
  configs <- configs[!is_ref, ]

  if (nrow(configs) == 0) {
    cli::cli_abort("No alternative configurations to compare with the reference.")
  }

  events <- sens$events
  month_seq <- function(start, end) seq(start, end, by = "month")

  # For each reference event: Jaccard index with each configuration
  # (NA if there is no overlapping event in that configuration)
  jaccard <- lapply(seq_len(nrow(ref)), function(i) {
    ref_months <- month_seq(ref$date_start[i], ref$date_end[i])
    vapply(seq_len(nrow(configs)), function(k) {
      if (nrow(events) == 0) return(NA_real_)
      ev <- events[events$threshold == configs$threshold[k] &
                     events$min_duration == configs$min_duration[k] &
                     events$max_gap == configs$max_gap[k] &
                     events$date_start <= ref$date_end[i] &
                     events$date_end >= ref$date_start[i], ]
      if (nrow(ev) == 0) return(NA_real_)
      cfg_months <- do.call(c, lapply(seq_len(nrow(ev)), function(j) {
        month_seq(ev$date_start[j], ev$date_end[j])
      }))
      length(intersect(ref_months, cfg_months)) /
        length(union(ref_months, cfg_months))
    }, numeric(1))
  })

  ref |>
    dplyr::mutate(
      n_configs = nrow(configs),
      n_detected = vapply(jaccard, function(j) sum(!is.na(j)), integer(1)),
      robustness = .data$n_detected / .data$n_configs,
      mean_jaccard = vapply(jaccard, function(j) {
        if (all(is.na(j))) NA_real_ else mean(j, na.rm = TRUE)
      }, numeric(1))
    )
}
