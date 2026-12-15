#' Plot the sensitivity of drought events to detection parameters
#'
#' @description
#' Heatmap of a metric from [drought_sensitivity()]: `threshold` on the x axis,
#' `min_duration` on the y axis, one panel per index time scale (rows) and
#' `max_gap` value (columns).
#'
#' @param x Output of [drought_sensitivity()]: the summary tibble, or the list
#'   returned with `return_events = TRUE`.
#' @param metric Metric used for the fill colour. One of `"n_events"`
#'   (default), `"total_months"`, `"total_months_dry"`, `"mean_duration"`,
#'   `"max_duration"` or `"max_severity"`.
#' @param label Logical. If `TRUE` (default), print the value in each tile.
#'
#' @return A `ggplot` object.
#'
#' @seealso [drought_sensitivity()]
#'
#' @examples
#' data(spei_granada)
#' s <- drought_sensitivity(spei_granada,
#'                          vname = c("spei6", "spei12", "spei24"),
#'                          max_gap = c(0, 2))
#' plot_sensitivity(s)
#' plot_sensitivity(s, metric = "max_duration")
#'
#' @export
plot_sensitivity <- function(x,
                             metric = c("n_events", "total_months",
                                        "total_months_dry", "mean_duration",
                                        "max_duration", "max_severity"),
                             label = TRUE) {

  if (is.list(x) && !is.data.frame(x) && "summary" %in% names(x)) {
    x <- x$summary
  }

  required_cols <- c("vname", "threshold", "min_duration", "max_gap")
  if (!is.data.frame(x) || !all(required_cols %in% names(x))) {
    cli::cli_abort("{.arg x} must be the output of {.fn drought_sensitivity}.")
  }

  metric <- match.arg(metric)
  if (!metric %in% names(x)) {
    cli::cli_abort("Column {.val {metric}} not found in {.arg x}.")
  }

  # Thresholds from least to most strict (left to right)
  x$threshold_f <- factor(x$threshold,
                          levels = sort(unique(x$threshold), decreasing = TRUE))
  x$min_duration_f <- factor(x$min_duration)

  # Keep the order given by the user (not alphabetical)
  x$vname <- factor(x$vname, levels = unique(x$vname))

  p <- ggplot2::ggplot(
    x,
    ggplot2::aes(x = .data$threshold_f, y = .data$min_duration_f,
                 fill = .data[[metric]])
  ) +
    ggplot2::geom_tile(colour = "white") +
    ggplot2::facet_grid(
      vname ~ max_gap,
      labeller = ggplot2::labeller(max_gap = function(v) paste("max_gap =", v))
    ) +
    ggplot2::scale_fill_distiller(palette = "YlOrRd", direction = 1,
                                  na.value = "grey90") +
    ggplot2::labs(x = "Threshold", y = "Minimum duration (months)",
                  fill = metric) +
    ggplot2::theme_bw() +
    ggplot2::theme(panel.grid = ggplot2::element_blank())

  if (label) {
    p <- p + ggplot2::geom_text(
      ggplot2::aes(label = round(.data[[metric]], 1)),
      size = 3, na.rm = TRUE
    )
  }

  p
}
