#' Plot the robustness of drought events
#'
#' @description
#' Plots the output of [drought_robustness()]: one bar per reference event,
#' spanning its months, with height equal to `robustness` and fill equal to
#' `mean_jaccard`.
#'
#' @param x Output of [drought_robustness()].
#' @param title Optional plot title.
#'
#' @return A `ggplot` object. It can be combined with [plot_drought_ts()]
#'   (e.g. with the patchwork package) to show the index and the robustness
#'   of each event on the same time axis.
#'
#' @seealso [drought_robustness()]
#'
#' @examples
#' data(spei_granada)
#' r <- drought_robustness(spei_granada, vname = "spei12")
#' plot_robustness(r, title = "SPEI-12, Granada")
#'
#' @importFrom lubridate %m+%
#' @export
plot_robustness <- function(x, title = NULL) {

  required_cols <- c("date_start", "date_end", "robustness", "mean_jaccard")
  if (!is.data.frame(x) || !all(required_cols %in% names(x))) {
    cli::cli_abort("{.arg x} must be the output of {.fn drought_robustness}.")
  }

  # Bars cover whole months: from the first day of the first month
  # to the first day of the month after the last one
  x$xmin <- as.Date(x$date_start)
  x$xmax <- as.Date(x$date_end %m+% months(1))

  ggplot2::ggplot(x) +
    ggplot2::geom_rect(
      ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax,
                   ymin = 0, ymax = .data$robustness,
                   fill = .data$mean_jaccard),
      colour = "grey30", linewidth = 0.2
    ) +
    ggplot2::geom_hline(yintercept = 1, linetype = "dashed",
                        colour = "grey50") +
    ggplot2::scale_fill_distiller(palette = "YlGnBu", direction = 1,
                                  limits = c(0, 1), na.value = "grey80",
                                  name = "Mean Jaccard") +
    ggplot2::scale_y_continuous(limits = c(0, 1), expand = c(0, 0.02)) +
    ggplot2::scale_x_date(breaks = decade_breaks, date_labels = "%Y") +
    ggplot2::labs(x = NULL, y = "Robustness", title = title) +
    ggplot2::theme_bw()
}

# Breaks at round decades (1950, 1960, ...) covering the axis limits
decade_breaks <- function(lim) {
  y <- as.numeric(format(lim, "%Y"))
  as.Date(paste0(seq(floor(y[1] / 10) * 10, ceiling(y[2] / 10) * 10, by = 10),
                 "-01-01"))
}
