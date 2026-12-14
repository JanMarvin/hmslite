test_that("vctrs combines hms with compatible types", {
  skip_if_not_installed("vctrs")

  expect_identical(vctrs$vec_c(hms(1), hms(2)), hms(1:2))
  expect_identical(
    vctrs$vec_c(hms(1), as.difftime(1, units = "mins")),
    hms(c(1, 60))
  )
  expect_identical(
    vctrs$vec_c(as.difftime(1, units = "mins"), hms(1)),
    hms(c(60, 1))
  )
  expect_identical(vctrs$vec_ptype2(hms(1), hms(2)), hms())
  expect_error(vctrs$vec_ptype2(hms(1), "a"))
})

test_that("vctrs casts to and from hms", {
  skip_if_not_installed("vctrs")

  expect_identical(vctrs$vec_cast(1, hms()), hms(1))
  expect_identical(vctrs$vec_cast(1L, hms()), hms(1))
  expect_identical(vctrs$vec_cast("00:00:01", hms()), hms(1))
  expect_identical(vctrs$vec_cast(NA, hms()), hms(NA))
  expect_identical(vctrs$vec_cast(hms(1), character()), "00:00:01")
  expect_identical(vctrs$vec_cast(hms(1), double()), 1)
  expect_identical(vctrs$vec_cast(hms(1), integer()), 1L)
  expect_s3_class(vctrs$vec_cast(hms(1), as.POSIXct(0, tz = "UTC")), "POSIXct")
  expect_s3_class(vctrs$vec_cast(hms(1), as.POSIXlt(0, tz = "UTC")), "POSIXlt")
  expect_s3_class(vctrs$vec_cast(hms(1), as.difftime(1, units = "mins")),
                  "difftime")
  expect_error(vctrs$vec_cast(TRUE, hms()))
})

test_that("vctrs reports a short type name", {
  skip_if_not_installed("vctrs")

  expect_identical(vctrs$vec_ptype_abbr(hms()), "time")
  expect_identical(vctrs$vec_ptype_full(hms()), "time")
})

test_that("deprecated aliases warn once and work", {
  state <- hmslite:::deprecation_state
  rm(list = ls(state), envir = state)
  expect_warning(out <- as.hms(1), "as_hms")
  expect_identical(out, hms(1))
  expect_silent(as.hms(2))
  expect_warning(is.hms(hms(1)), "is_hms")
  expect_true(suppressWarnings(is.hms(hms(1))))
})
