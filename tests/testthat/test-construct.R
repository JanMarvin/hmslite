test_that("hms() combines components", {
  expect_equal(as.numeric(hms(1, 2, 3, 4)), 1 + 120 + 3 * 3600 + 4 * 86400)
  expect_equal(as.numeric(hms(hours = 1:3)), c(3600, 7200, 10800))
  expect_equal(as.numeric(hms(minutes = 2)), 120)
  expect_equal(as.numeric(hms(1:2, 1)), c(61, 62))
})

test_that("hms() returns an empty vector without input", {
  expect_identical(hms(), new_hms(numeric()))
  expect_identical(hms(numeric()), new_hms(numeric()))
  expect_length(hms(hours = numeric(), minutes = 1), 0L)
})

test_that("hms() propagates NA", {
  expect_true(is.na(hms(NA)))
  expect_true(is.na(hms(1, NA, 1)))
})

test_that("hms() validates input", {
  expect_error(hms("a"), "must be <numeric>")
  expect_error(hms(seconds = 1, hours = 1), "Can't pass only seconds, hours")
  expect_error(hms(1:2, 1:3), "Can't recycle")
})

test_that("class and units are set", {
  x <- hms(1)
  expect_s3_class(x, c("hms", "difftime"))
  expect_identical(attr(x, "units"), "secs")
  expect_true(is_hms(x))
  expect_false(is_hms(1))
  expect_error(new_hms("a"), "numeric")
  expect_type(new_hms(1L), "double")
})

test_that("units<- keeps seconds", {
  x <- hms(1)
  expect_warning(units(x) <- "mins", "seconds")
  expect_identical(attr(x, "units"), "secs")
  expect_silent(units(x) <- "secs")
})
