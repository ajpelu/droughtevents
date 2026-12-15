# 12 monthly values (year 2000):
# events at months 2-3, 5-6 and 10-11; gaps of 1 and 3 months
make_pool_series <- function() {
  data.frame(
    year  = 2000,
    month = 1:12,
    spei  = c(0, -1.5, -1.6, 0.5, -1.7, -1.8, 0, 0, 0, -1.5, -1.5, 0)
  )
}

test_that("max_gap = 1 pools events using the full span (IT method)", {
  d <- make_pool_series()
  r <- droughts(d, vname = "spei", threshold = -1.28,
                min_duration = 2, max_gap = 1)
  ev <- r$drought_assessment

  expect_equal(nrow(ev), 2)
  expect_equal(ev$n_pooled, c(2, 1))
  expect_equal(ev$d_duration, c(5, 2))
  expect_equal(ev$d_duration_dry, c(4, 2))
  # full span: -1.5 - 1.6 + 0.5 - 1.7 - 1.8 = -6.1
  expect_equal(ev$d_severity[1], 6.1)
  expect_equal(ev$d_intensity[1], -6.1 / 5)
  # dry months only: 1.5 + 1.6 + 1.7 + 1.8 = 6.6
  expect_equal(ev$d_severity_dry[1], 6.6)
  expect_equal(ev$peak[1], -1.8)
  expect_equal(ev$date_start[1], as.Date("2000-02-01"))
  expect_equal(ev$date_end[1], as.Date("2000-06-01"))
  expect_equal(ev$date_peak[1], as.Date("2000-06-01"))
})

test_that("max_gap = 3 pools all events into one", {
  d <- make_pool_series()
  r <- droughts(d, vname = "spei", threshold = -1.28,
                min_duration = 2, max_gap = 3)
  ev <- r$drought_assessment

  expect_equal(nrow(ev), 1)
  expect_equal(ev$n_pooled, 3)
  expect_equal(ev$d_duration, 10)
  expect_equal(ev$d_duration_dry, 6)
  expect_equal(ev$d_severity, 9.1)
  expect_equal(ev$d_severity_dry, 9.6)
  expect_equal(ev$d_intensity, -0.91)
})

test_that("max_gap = 0 (default) does not pool events", {
  d <- make_pool_series()
  r <- droughts(d, vname = "spei", threshold = -1.28, min_duration = 2)
  ev <- r$drought_assessment

  expect_equal(nrow(ev), 3)
  expect_equal(ev$d_duration, c(2, 2, 2))
  expect_equal(ev$n_pooled, c(1, 1, 1))
})

test_that("pooling is applied before min_duration", {
  d <- data.frame(year = 2000, month = 1:5,
                  spei = c(0, -1.5, 0.5, -1.5, 0))

  # without pooling, both 1-month events are dropped
  r0 <- droughts(d, vname = "spei", threshold = -1.28,
                 min_duration = 2, max_gap = 0)
  expect_equal(nrow(r0$drought_assessment), 0)

  # with pooling, they form one 3-month event
  r1 <- droughts(d, vname = "spei", threshold = -1.28,
                 min_duration = 2, max_gap = 1)
  ev <- r1$drought_assessment
  expect_equal(nrow(ev), 1)
  expect_equal(ev$d_duration, 3)
  expect_equal(ev$d_duration_dry, 2)
  expect_equal(ev$n_pooled, 2)
})

test_that("invalid max_gap gives an error", {
  d <- make_pool_series()
  expect_error(droughts(d, vname = "spei", threshold = -1.28, max_gap = -1))
  expect_error(droughts(d, vname = "spei", threshold = -1.28, max_gap = 1.5))
})


test_that("empty and non-empty assessments have the same columns", {
  d <- make_pool_series()
  full  <- droughts(d, vname = "spei", threshold = -1.28)$drought_assessment
  empty <- droughts(d, vname = "spei", threshold = -5)$drought_assessment
  expect_equal(names(empty), names(full))
})
