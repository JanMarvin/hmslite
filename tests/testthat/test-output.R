test_that("as.character() formats time of day", {
  expect_identical(as.character(hms(1, 2, 3)), "03:02:01")
  expect_identical(as.character(hms(0)), "00:00:00")
  expect_identical(as.character(hms(hours = 100)), "100:00:00")
  expect_identical(as.character(-hms(5)), "-00:00:05")
  expect_identical(as.character(hms(NA)), NA_character_)
  expect_identical(as.character(hms()), character())
})

test_that("fractional seconds share a common number of digits", {
  expect_identical(as.character(hms(1.5)), "00:00:01.5")
  expect_identical(
    as.character(hms(c(1.5, 2))),
    c("00:00:01.5", "00:00:02.0")
  )
  expect_identical(as.character(hms(0.000001)), "00:00:00.000001")
  expect_identical(as.character(hms(59.9999999)), "00:01:00.000000")
  expect_identical(as.character(hms()), character())
})

test_that("format() and print() right-justify", {
  x <- hms(hours = c(1, 100))
  expect_identical(format(x), c(" 01:00:00", "100:00:00"))
  expect_identical(format(hms()), "hms()")
  expect_output(print(x), "100:00:00", fixed = TRUE)
  expect_identical(capture.output(print(hms())), "hms()")
  res <- NULL
  capture.output(res <- withVisible(print(x)))
  expect_false(res$visible)
  expect_identical(res$value, x)
})

test_that("conversion to POSIXct and POSIXlt uses the epoch date", {
  x <- hms(hours = 13, minutes = 26)
  ct <- as.POSIXct(x)
  expect_s3_class(ct, "POSIXct")
  expect_identical(format(ct, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
                   "1970-01-01 13:26:00")
  lt <- as.POSIXlt(x)
  expect_equal(lt$hour, 13L)
  expect_equal(lt$min, 26L)
})

test_that("hours are padded to a common width in vectors", {
  expect_identical(
    as.character(hms(hours = c(1, 100))),
    c(" 01:00:00", "100:00:00")
  )
  expect_identical(as.character(hms(-3601)), "-01:00:01")
})

test_that("tiny residues print as zero fractions", {
  expect_identical(as.character(hms(1e-7)), "00:00:00.000000")
})
