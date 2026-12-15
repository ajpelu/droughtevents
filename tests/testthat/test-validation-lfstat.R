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
