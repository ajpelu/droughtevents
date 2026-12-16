# aux
make_drought_df <- function() {
  data.frame(
    year  = rep(1990:1992, each = 12),
    month = rep(1:12, times = 3),
    index = c(
      0, 0, 0, 0, -2, -2, -2, 0, 0, 0, 0, 0,   # 1990: drought at months 5-7 (3 consecutive)
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,       # 1991: no drought
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0        # 1992: no drought
    )
  )
}

test_that("df is a data frame", {
  expect_error(
    droughts(df = list(a = 1), vname = "index", threshold = -1),
    "must be a data frame or tibble"
  )
})

test_that("vname is a column in df", {
  expect_error(
    droughts(df = make_drought_df(), vname = "unnamed_column", threshold = -1),
    "not found in the data frame"
  )
})

test_that("vname column is numeric", {
  df <- make_drought_df()
  df$index <- as.character(df$index)
  expect_error(
    droughts(df = df, vname = "index", threshold = -1),
    "must be numeric"
  )
})

test_that("threshold is numeric", {
  expect_error(
    droughts(df = make_drought_df(), vname = "index", threshold = "no_number"),
    "threshold.*must be a numeric value"
  )
})

test_that("min_duration is numeric", {
  expect_error(
    droughts(df = make_drought_df(), vname = "index", threshold = -1, min_duration = "dos"),
    "min_duration"
  )
})


test_that("droughts returns a list with class 'droughts' with right names", {
  result <- droughts(df = make_drought_df(), vname = "index", threshold = -1)

  expect_s3_class(result, "droughts")
  expect_named(result, c("data", "drought_events", "drought_assessment"))
})

test_that("droughts detects exactly one drought event with correct stats", {
  result <- droughts(df = make_drought_df(), vname = "index", threshold = -1)
  da <- result$drought_assessment

  expect_equal(nrow(da), 1)
  expect_equal(da$d_duration, 3)
  expect_equal(da$peak, -2)
  expect_equal(lubridate::year(da$date_start), 1990)
  expect_equal(da$date_peak, as.Date("1990-05-01"))
})

test_that("droughts returns no events when nothing crosses the threshold", {
  df <- make_drought_df()
  df$index <- 0  # nothing below threshold

  result <- droughts(df = df, vname = "index", threshold = -1)

  expect_equal(nrow(result$drought_assessment), 0)
})


test_that("droughts returns no events when nothing crosses the threshold, without warnings", {
  df <- make_drought_df()
  df$index <- 0

  expect_no_warning(
    result <- droughts(df = df, vname = "index", threshold = -1)
  )
  expect_equal(nrow(result$drought_assessment), 0)
})


test_that("min_duration controls the minimum length required for an event", {
  df <- make_drought_df()

  # if min_duration = 2 (default), the may-jul 1990 event is considered
  result_default <- droughts(df = df, vname = "index", threshold = -1)
  expect_equal(nrow(result_default$drought_assessment), 1)

  # with min_duration = 3, the 3-month event is still kept
  result_strict <- droughts(df = df, vname = "index", threshold = -1, min_duration = 3)
  expect_equal(nrow(result_strict$drought_assessment), 1)

  # with min_duration = 4, it is dropped
  result_stricter <- droughts(df = df, vname = "index", threshold = -1, min_duration = 4)
  expect_equal(nrow(result_stricter$drought_assessment), 0)
})

test_that("duration, peak and severity include the last month of each event", {
  x <- data.frame(
    date = seq(as.Date("2000-01-01"), by = "month", length.out = 10),
    v    = c(0, -1.5, -1.6, -1.9, 0, 0, -1.4, -1.3, -2.0, 0.5)
  )
  r <- droughts(x, vname = "v", threshold = -1.28, min_duration = 2)$drought_assessment
  expect_equal(nrow(r), 2)
  expect_equal(r$d_duration, c(3, 3))
  expect_equal(r$peak, c(-1.9, -2.0))  # peak of the 2nd event is its last month
  expect_equal(r$d_severity, c(5.0, 4.7))
})

test_that("events at the start and at the end of the series are detected", {
  x <- data.frame(
    date = seq(as.Date("2000-01-01"), by = "month", length.out = 6),
    v    = c(-1.5, -1.5, 0, 0, -1.4, -1.6)
  )
  r <- droughts(x, vname = "v", threshold = -1.28)$drought_assessment
  expect_equal(r$d_duration, c(2, 2))
})

make_series <- function(v) {
  data.frame(date = seq(as.Date("2000-01-01"), by = "month", length.out = length(v)), v = v)
}

test_that("NA values terminate a drought event", {
  r <- droughts(make_series(c(-1.5, -1.5, NA, -1.5, -1.5)), vname = "v", threshold = -1.28)$drought_assessment
  expect_equal(r$d_duration, c(2, 2))
})

test_that("ties at the peak return the first month with the minimum value", {
  r <- droughts(make_series(c(0, -1.5, -2, -2, 0)), vname = "v", threshold = -1.28)$drought_assessment
  expect_equal(r$date_peak, as.Date("2000-03-01"))
})

test_that("values equal to the threshold are not considered drought", {
  r <- droughts(make_series(c(0, -1.28, -1.28, 0)), vname = "v", threshold = -1.28)$drought_assessment
  expect_equal(nrow(r), 0)
})

test_that("an all-wet series returns an empty assessment with all columns", {
  r <- droughts(make_series(rep(1, 12)), vname = "v", threshold = -1.28)$drought_assessment
  expect_equal(nrow(r), 0)
  expect_true(all(c("d_duration", "d_severity", "date_start", "date_end", "date_peak") %in% names(r)))
})

test_that("an all-dry series returns a single event spanning the whole series", {
  r <- droughts(make_series(rep(-2, 12)), vname = "v", threshold = -1.28)$drought_assessment
  expect_equal(nrow(r), 1)
  expect_equal(r$d_duration, 12)
  expect_equal(r$date_start, as.Date("2000-01-01"))
  expect_equal(r$date_end, as.Date("2000-12-01"))
})

test_that("min_duration = 1 keeps single-month events", {
  r <- droughts(make_series(c(0, -1.5, 0, -1.5, -1.5, 0)), vname = "v", threshold = -1.28, min_duration = 1)$drought_assessment
  expect_equal(r$d_duration, c(1, 2))
})


test_that("invalid min_duration gives an error", {
  for (bad in list(0, -1, 1.5, NA, c(2, 3), "2")) {
    expect_error(
      droughts(df = make_drought_df(), vname = "index", threshold = -1,
               min_duration = bad),
      "min_duration"
    )
  }
})

test_that("drought_assessment has the expected columns in order", {
  cols <- c("event_id", "date_start", "date_end", "date_peak",
            "d_duration", "d_severity", "d_intensity", "peak",
            "d_duration_dry", "d_severity_dry", "n_pooled")

  r <- droughts(spei_granada, vname = "spei12", threshold = -1.28)
  expect_named(r$drought_assessment, cols)

  # empty case: same columns
  r0 <- droughts(spei_granada, vname = "spei12", threshold = -10)
  expect_equal(nrow(r0$drought_assessment), 0)
  expect_named(r0$drought_assessment, cols)
  expect_s3_class(r0$drought_assessment, "tbl_df")
})

test_that("event identifier is called event_id in all outputs", {
  r <- droughts(spei_granada, vname = "spei12", threshold = -1.28)
  expect_true("event_id" %in% names(r$data))
  expect_true("event_id" %in% names(r$drought_events))
  expect_false("index_events" %in% names(r$data))
})
