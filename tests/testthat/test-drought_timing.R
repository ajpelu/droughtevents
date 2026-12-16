# long:  event Jul-Dec 2000, peak in Sep
# short: dry runs in Jan, Apr-Aug (min -2.5 in May) and Oct 2000
make_timing_df <- function() {
  data.frame(
    year  = rep(2000:2001, each = 12),
    month = rep(1:12, 2),
    long  = c(0, 0, 0, 0, 0, 0, -1.5, -1.6, -2, -1.6, -1.5, -1.4, rep(0, 12)),
    short = c(-1.6, 0, 0, -2, -2.5, -1.5, -1.5, -1.5, 0, -1.5, 0, 0, rep(0, 12)),
    flat  = 0
  )
}

test_that("one row per long-scale event with timing columns", {
  r <- drought_timing(make_timing_df(), vname = "long", vname_short = "short",
                      lookback = 3)
  expect_equal(nrow(r), 1)
  expect_true(all(c("onset_short", "peak_short", "peak_short_value",
                    "n_runs_short", "lag_onset", "lag_peak") %in% names(r)))
})

test_that("onset and peak at the short scale", {
  r <- drought_timing(make_timing_df(), vname = "long", vname_short = "short",
                      lookback = 3)
  expect_equal(r$onset_short, as.Date("2000-04-01"))
  expect_equal(r$peak_short, as.Date("2000-05-01"))
  expect_equal(r$peak_short_value, -2.5)
  expect_equal(r$n_runs_short, 2)
  expect_equal(r$lag_onset, 3)  # Jul - Apr
  expect_equal(r$lag_peak, 4)   # Sep - May
})

test_that("lookback controls how far back the onset is searched", {
  r <- drought_timing(make_timing_df(), vname = "long", vname_short = "short",
                      lookback = 12)
  expect_equal(r$onset_short, as.Date("2000-01-01"))
  expect_equal(r$n_runs_short, 3)
  expect_equal(r$lag_onset, 6)
})

test_that("no drought at the short scale gives NA", {
  r <- drought_timing(make_timing_df(), vname = "long", vname_short = "flat")
  expect_true(is.na(r$onset_short))
  expect_true(is.na(r$lag_onset))
  expect_equal(r$n_runs_short, 0)
})

test_that("no long-scale events gives an empty tibble with all columns", {
  r <- drought_timing(make_timing_df(), vname = "flat", vname_short = "short")
  expect_equal(nrow(r), 0)
  expect_true(all(c("onset_short", "lag_onset", "lag_peak") %in% names(r)))
})

test_that("invalid inputs give errors", {
  d <- make_timing_df()
  expect_error(drought_timing(d, vname = "long", vname_short = "zzz"),
               "vname_short")
  expect_error(drought_timing(d, vname = "long", vname_short = "short",
                              lookback = -1), "lookback")
})

test_that("short-scale runs of a previous event are not reused", {
  d <- data.frame(
    year = 2000, month = 1:12,
    long  = c(0, -1.5, -1.5, 0, 0, 0, 0, 0, 0, -1.5, -1.5, 0),
    short = c(-1.5, -1.5, 0, 0, 0, 0, 0, 0, -1.5, 0, 0, 0)
  )
  r <- drought_timing(d, vname = "long", vname_short = "short", lookback = 12)
  expect_equal(r$onset_short, as.Date(c("2000-01-01", "2000-09-01")))
  expect_equal(r$lag_onset, c(1, 1))
})

test_that("a short-scale run is not assigned to two events", {
  df <- data.frame(
    date = seq(as.Date("2000-01-16"), by = "month", length.out = 24),
    long = 0, short = 0
  )
  df$long[c(3:4, 7:8)] <- -1.5
  df$short[4:6] <- -1.5
  tm <- drought_timing(df, vname = "long", vname_short = "short")
  expect_equal(nrow(tm), 2)
  expect_equal(tm$onset_short[1], as.Date("2000-04-01"))
  expect_equal(tm$lag_onset[1], -1L)
  expect_true(is.na(tm$onset_short[2]))
  expect_equal(tm$n_runs_short[2], 0L)
})

test_that("gap_previous counts the months between events", {
  df <- data.frame(
    date = seq(as.Date("2000-01-16"), by = "month", length.out = 24),
    long = 0, short = 0
  )
  df$long[c(3:4, 7:8)] <- -1.5
  tm <- drought_timing(df, vname = "long", vname_short = "short")
  expect_equal(tm$gap_previous, c(NA, 2L))
})

test_that("onset_type classifies onsets", {
  df <- data.frame(
    date = seq(as.Date("2000-01-16"), by = "month", length.out = 24),
    long = 0, short = 0
  )
  df$long[c(3:4, 7:8)] <- -1.5
  df$short[4:8] <- -1.5
  tm <- drought_timing(df, vname = "long", vname_short = "short")
  expect_equal(tm$onset_type, c("new", "continued"))
  expect_true(is.na(tm$lag_onset[2]))

  df$short <- 0
  tm <- drought_timing(df, vname = "long", vname_short = "short")
  expect_equal(tm$onset_type, c("none", "none"))
})

test_that("peak_short is searched up to the long-scale peak", {
  df <- data.frame(
    date = seq(as.Date("2000-01-16"), by = "month", length.out = 24),
    long = 0, short = 0
  )
  df$long[3:8] <- -1.5
  df$long[4] <- -2
  df$short[2:8] <- -1.5
  df$short[3] <- -2
  df$short[7] <- -3
  tm <- drought_timing(df, vname = "long", vname_short = "short")
  expect_equal(tm$peak_short, as.Date("2000-03-01"))
  expect_equal(tm$lag_peak, 1L)
})
