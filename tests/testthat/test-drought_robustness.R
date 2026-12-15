# Reference (-1.28, min_duration 2, max_gap 0): events Feb-Mar, May-Jun, Oct-Nov.
# Alternatives: (-1.28, gap 1) -> Feb-Jun + Oct-Nov; (-1.6, gap 0/1) -> May-Jun
make_rob_df <- function() {
  data.frame(year = 2000, month = 1:12,
             a = c(0, -1.5, -1.6, 0.5, -1.7, -1.8, 0, 0, 0, -1.5, -1.5, 0),
             b = c(0, -1.1, -1.2, 0, 0, 0, 0, -2, -2, -2, 0, 0))
}

rob <- function() {
  drought_robustness(make_rob_df(), vname = "a",
                     threshold = c(-1.28, -1.6), min_duration = 2,
                     max_gap = c(0, 1))
}

test_that("one row per reference event with robustness columns", {
  r <- rob()
  expect_s3_class(r, "tbl_df")
  expect_equal(nrow(r), 3)
  expect_true(all(c("n_configs", "n_detected", "robustness",
                    "mean_jaccard") %in% names(r)))
})

test_that("the reference configuration is excluded from n_configs", {
  expect_equal(rob()$n_configs, c(3, 3, 3))
})

test_that("robustness and mean_jaccard are correct", {
  r <- rob()
  expect_equal(r$n_detected, c(1, 3, 1))
  expect_equal(r$robustness, c(1/3, 1, 1/3))
  # Feb-Mar vs Feb-Jun: 2/5; May-Jun: (2/5 + 1 + 1) / 3; Oct-Nov: 1
  expect_equal(r$mean_jaccard, c(0.4, 0.8, 1))
})

test_that("no reference events returns an empty tibble", {
  r <- drought_robustness(make_rob_df(), vname = "a",
                          reference = list(threshold = -5, min_duration = 2,
                                           max_gap = 0),
                          threshold = c(-1.28, -1.6), min_duration = 2,
                          max_gap = 0)
  expect_equal(nrow(r), 0)
  expect_true(all(c("n_configs", "robustness") %in% names(r)))
})

test_that("invalid inputs give errors", {
  d <- make_rob_df()
  expect_error(drought_robustness(d, vname = c("a", "b")), "vname")
  expect_error(drought_robustness(d, vname = "a",
                                  reference = list(threshold = -1.28)),
               "reference")
  expect_error(drought_robustness(d, vname = "a", threshold = -1.28,
                                  min_duration = 2, max_gap = 0),
               "alternative")
})
