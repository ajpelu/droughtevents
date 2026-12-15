# Two index columns:
# a: three 2-month events (months 2-3, 5-6, 10-11)
# b: months 2-3 between -1 and -1.28, one 3-month event at months 8-10
make_sens_df <- function() {
  data.frame(
    year  = 2000,
    month = 1:12,
    a = c(0, -1.5, -1.6, 0.5, -1.7, -1.8, 0, 0, 0, -1.5, -1.5, 0),
    b = c(0, -1.1, -1.2, 0, 0, 0, 0, -2, -2, -2, 0, 0)
  )
}

test_that("returns one row per parameter combination", {
  s <- drought_sensitivity(make_sens_df(), vname = c("a", "b"),
                           threshold = c(-1, -1.28),
                           min_duration = c(1, 2), max_gap = c(0, 1))
  expect_s3_class(s, "tbl_df")
  expect_equal(nrow(s), 16)
  expect_true(all(c("vname", "threshold", "min_duration", "max_gap",
                    "n_events", "total_months", "mean_duration",
                    "max_duration", "max_severity",
                    "date_max_severity", "total_months_dry") %in% names(s)))
})

test_that("summary metrics are correct for a single combination", {
  s <- drought_sensitivity(make_sens_df(), vname = "a", threshold = -1.28,
                           min_duration = 2, max_gap = 0)
  expect_equal(nrow(s), 1)
  expect_equal(s$n_events, 3)
  expect_equal(s$total_months, 6)
  expect_equal(s$total_months_dry, 6)
  expect_equal(s$max_duration, 2)
  expect_equal(s$max_severity, 3.5)
  expect_equal(s$date_max_severity, as.Date("2000-05-01"))
})

test_that("n_events matches droughts() for every combination", {
  d <- make_sens_df()
  s <- drought_sensitivity(d, vname = c("a", "b"),
                           threshold = c(-1, -1.28),
                           min_duration = c(1, 2), max_gap = c(0, 1))
  for (i in seq_len(nrow(s))) {
    r <- droughts(d, vname = s$vname[i], threshold = s$threshold[i],
                  min_duration = s$min_duration[i], max_gap = s$max_gap[i])
    expect_equal(s$n_events[i], nrow(r$drought_assessment))
  }
})

test_that("the time scale (vname) changes the result", {
  s <- drought_sensitivity(make_sens_df(), vname = c("a", "b"),
                           threshold = -1.28, min_duration = 2, max_gap = 0)
  expect_equal(s$n_events[s$vname == "a"], 3)
  expect_equal(s$n_events[s$vname == "b"], 1)
})

test_that("combinations without events return 0 and NA", {
  s <- drought_sensitivity(make_sens_df(), vname = "a", threshold = -5,
                           min_duration = 2, max_gap = 0)
  expect_equal(s$n_events, 0)
  expect_equal(s$total_months, 0)
  expect_true(is.na(s$max_duration))
  expect_true(is.na(s$max_severity))
  expect_true(is.na(s$date_max_severity))
})

test_that("return_events = TRUE returns summary and events", {
  s <- drought_sensitivity(make_sens_df(), vname = c("a", "b"),
                           threshold = c(-1, -1.28), return_events = TRUE)
  expect_named(s, c("summary", "events"))
  expect_equal(nrow(s$events), sum(s$summary$n_events))
  expect_true(all(c("vname", "threshold", "min_duration", "max_gap",
                    "d_duration", "date_start") %in% names(s$events)))
})

test_that("invalid inputs give errors", {
  d <- make_sens_df()
  expect_error(drought_sensitivity(d, vname = "zzz"), "zzz")
  expect_error(drought_sensitivity(d, vname = "a", max_gap = -1), "max_gap")
  expect_error(drought_sensitivity(d, vname = "a", threshold = "x"))
})
