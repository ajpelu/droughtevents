test_that("event durations match lfstat::find_droughts() on spei_granada", {
  skip_if_not_installed("lfstat")
  skip_if_not_installed("xts")
  skip_on_cran()

  d <- spei_granada[!is.na(spei_granada$spei12), ]

  # droughtevents
  ours <- droughts(d, vname = "spei12", threshold = -1.28, min_duration = 2)$drought_assessment

  # lfstat (designed for streamflow, used here with a constant threshold)
  x  <- xts::xts(d$spei12, order.by = as.Date(format(d$date, "%Y-%m-15")))
  lf <- lfstat::find_droughts(x, threshold = -1.28, varying = "constant", interval = "month")
  ev <- as.numeric(lf$event.no)
  lf_dur <- as.vector(table(ev[ev > 0]))
  lf_dur <- lf_dur[lf_dur >= 2]

  expect_equal(length(lf_dur), nrow(ours))
  expect_equal(lf_dur, ours$d_duration)
})

test_that("pooled events match lfstat::pool_it()", {
  skip_if_not_installed("lfstat")
  skip_if_not_installed("xts")
  skip_on_cran()

  d <- spei_granada
  x <- xts::xts(d$spei12, order.by = as.Date(format(d$date, "%Y-%m-15")))
  dr <- suppressWarnings(
    lfstat::find_droughts(x, threshold = -1.28,
                          varying = "constant", interval = "month")
  )
  # lfstat measures the inter-event time in days. With monthly data,
  # a gap of g months is about 30.4 * (g + 1) - 1 days, so tmin = 106
  # pools gaps of <= 2 months but not gaps of 3 months.
  lf <- summary(lfstat::pool_it(dr, tmin = 106), drop_minor = 0)
  lf <- lf[lf$duration >= 2, ]

  de <- droughts(d, vname = "spei12", threshold = -1.28,
                 max_gap = 2)$drought_assessment

  expect_equal(nrow(de), nrow(lf))
  expect_equal(de$d_duration, as.numeric(lf$duration))
  expect_equal(de$d_duration_dry, as.numeric(lf$dbt))
  expect_equal(format(de$date_start, "%Y-%m"),
               format(as.Date(lf$start), "%Y-%m"))
})
