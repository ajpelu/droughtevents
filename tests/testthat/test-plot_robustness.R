make_rob_df <- function() {
  data.frame(year = 2000, month = 1:12,
             a = c(0, -1.5, -1.6, 0.5, -1.7, -1.8, 0, 0, 0, -1.5, -1.5, 0))
}

rob <- function() {
  drought_robustness(make_rob_df(), vname = "a",
                     threshold = c(-1.28, -1.6), min_duration = 2,
                     max_gap = c(0, 1))
}

test_that("returns a ggplot with one bar per event", {
  p <- plot_robustness(rob())
  expect_s3_class(p, "ggplot")
  expect_equal(nrow(ggplot2::layer_data(p, 1)), 3)
})

test_that("bar heights are the robustness values", {
  ld <- ggplot2::layer_data(plot_robustness(rob()), 1)
  expect_equal(ld$ymax, c(1/3, 1, 1/3))
})

test_that("bars cover whole months", {
  ld <- ggplot2::layer_data(plot_robustness(rob()), 1)
  expect_equal(as.Date(ld$xmin[1]), as.Date("2000-02-01"))
  expect_equal(as.Date(ld$xmax[1]), as.Date("2000-04-01"))
})

test_that("invalid input gives an error", {
  expect_error(plot_robustness(data.frame(a = 1)), "drought_robustness")
})

test_that("the x axis is a date scale", {
  p <- plot_robustness(rob())
  expect_s3_class(ggplot2::layer_scales(p)$x, "ScaleContinuousDate")
})
