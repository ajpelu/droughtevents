test_that("spei_pinus has the expected structure", {
  expect_s3_class(spei_pinus, "tbl_df")
  expect_named(spei_pinus, c("site", "lat", "lon", "date",
                             "spei1", "spei3", "spei6", "spei12"))
  expect_equal(levels(spei_pinus$site), c("baza", "pfynwald", "hyytiala"))
  expect_equal(nrow(spei_pinus), 3 * 75 * 12)   # 3 sites x 1950-2024
})

test_that("spei_pinus covers 1950-2024 without missing values", {
  expect_equal(format(range(spei_pinus$date), "%Y-%m"), c("1950-01", "2024-12"))
  expect_false(anyNA(spei_pinus[, c("spei1", "spei3", "spei6", "spei12")]))
})

test_that("droughts() runs on each site of spei_pinus", {
  for (s in levels(spei_pinus$site)) {
    d <- spei_pinus[spei_pinus$site == s, ]
    r <- droughts(d, vname = "spei12", threshold = -1.28)
    expect_s3_class(r, "droughts")
  }
})
