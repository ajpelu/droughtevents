make_sens_df <- function() {
  data.frame(year = 2000, month = 1:12,
             a = c(0, -1.5, -1.6, 0.5, -1.7, -1.8, 0, 0, 0, -1.5, -1.5, 0),
             b = c(0, -1.1, -1.2, 0, 0, 0, 0, -2, -2, -2, 0, 0))
}

sens <- function(...) {
  drought_sensitivity(make_sens_df(), vname = c("a", "b"),
                      threshold = c(-1, -1.28), min_duration = c(1, 2),
                      max_gap = c(0, 1), ...)
}

test_that("returns a ggplot with one tile per combination", {
  p <- plot_sensitivity(sens())
  expect_s3_class(p, "ggplot")
  expect_equal(nrow(ggplot2::layer_data(p, 1)), 16)
})

test_that("facets by vname and max_gap", {
  p <- plot_sensitivity(sens())
  expect_s3_class(p$facet, "FacetGrid")
  expect_equal(nrow(ggplot2::ggplot_build(p)$layout$layout), 4)
})

test_that("metric selects the fill variable", {
  p <- plot_sensitivity(sens(), metric = "max_duration")
  expect_equal(p$labels$fill, "max_duration")
})

test_that("accepts the list returned with return_events = TRUE", {
  expect_s3_class(plot_sensitivity(sens(return_events = TRUE)), "ggplot")
})

test_that("label = FALSE removes the text layer", {
  expect_length(plot_sensitivity(sens())$layers, 2)
  expect_length(plot_sensitivity(sens(), label = FALSE)$layers, 1)
})

test_that("invalid inputs give errors", {
  expect_error(plot_sensitivity(data.frame(a = 1)), "drought_sensitivity")
  expect_error(plot_sensitivity(sens(), metric = "zzz"))
})

test_that("facet rows keep the order of vname", {
  s <- drought_sensitivity(make_sens_df(), vname = c("b", "a"),
                           threshold = -1.28, min_duration = 2, max_gap = 0)
  layout <- ggplot2::ggplot_build(plot_sensitivity(s))$layout$layout
  expect_equal(as.character(layout$vname), c("b", "a"))
})
