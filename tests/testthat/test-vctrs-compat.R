test_that("vctrs casts POSIXt to hms", {
  skip_if_not_installed("vctrs")

  ct <- as.POSIXct("2026-12-14 13:26:05", tz = "UTC")
  expected <- hms(5, 26, 13)
  expect_identical(vctrs::vec_cast(ct, hms()), expected)
  expect_identical(vctrs::vec_cast(as.POSIXlt(ct), hms()), expected)
})

test_that("first-level vctrs methods dispatch on the second argument", {
  expect_identical(vec_ptype2.hms(hms(1), hms(2)), hms())
  mins <- as.difftime(1, units = "mins")
  expect_identical(vec_ptype2.hms(hms(1), mins), hms())
  expect_identical(vec_cast.hms(1, hms()), hms(1))
  expect_identical(vec_cast.hms(hms(1), hms()), hms(1))
})

test_that("unsupported combinations fall through to vctrs defaults", {
  skip_if_not_installed("vctrs")

  expect_error(vec_ptype2.hms(hms(1), "a"))
  expect_error(vec_cast.hms(Sys.Date(), hms()))
})
