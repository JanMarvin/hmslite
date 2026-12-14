test_that("rounding by secs", {
  x <- hms(c(3671.4, -3671.4))
  expect_identical(round_hms(x, secs = 60), hms(c(3660, -3660)))
  expect_identical(trunc_hms(x, secs = 60), hms(c(3660, -3660)))
  expect_identical(floor_hms(x, secs = 60), hms(c(3660, -3720)))
  expect_identical(ceiling_hms(x, secs = 60), hms(c(3720, -3660)))
})

test_that("rounding by digits", {
  x <- hms(3671.46)
  expect_equal(as.numeric(round_hms(x, digits = 1)), 3671.5)
  expect_equal(as.numeric(round_hms(x, digits = 0)), 3671)
  expect_equal(as.numeric(round_hms(x, digits = -1)), 3670)
  expect_equal(as.numeric(round_hms(x, digits = -2)), 3660)
  expect_equal(as.numeric(round_hms(x, digits = -3)), 3600)
  expect_equal(as.numeric(round_hms(hms(hours = 5), digits = -4)), 18000)
  expect_equal(as.numeric(floor_hms(hms(hours = 25), digits = -5)), 20 * 3600)
  expect_equal(as.numeric(ceiling_hms(hms(hours = 25), digits = -5)), 30 * 3600)
})

test_that("rounding validates arguments", {
  x <- hms(1)
  expect_error(round_hms(x), "Exactly one")
  expect_error(round_hms(x, secs = 1, digits = 1), "Exactly one")
  expect_error(round_hms(x, digits = 1.5), "whole number")
  expect_error(round_hms(x, digits = NA_real_), "whole number")
  expect_error(round_hms(x, digits = c(1, 2)), "whole number")
})

test_that("rounding keeps NA and the class", {
  expect_identical(round_hms(hms(NA), digits = 0), hms(NA))
  expect_s3_class(round_hms(hms(1.2), digits = 0), "hms")
})
