test_that("as_hms() converts numeric input", {
  expect_identical(as_hms(3661), hms(1, 1, 1))
  expect_identical(as_hms(3661L), hms(1, 1, 1))
  expect_identical(as_hms(hms(1)), hms(1))
})

test_that("as_hms() converts logical NA only", {
  expect_identical(as_hms(NA), hms(NA))
  expect_error(as_hms(TRUE), "logical")
})

test_that("as_hms() converts difftime in any unit", {
  expect_identical(as_hms(as.difftime(2, units = "mins")), hms(120))
  expect_identical(as_hms(as.difftime(1, units = "hours")), hms(hours = 1))
})

test_that("as_hms() converts character", {
  expect_identical(as_hms("01:02:03"), hms(3, 2, 1))
  expect_identical(as_hms(c("01:00:00", NA)), c(hms(hours = 1), hms(NA)))
  expect_error(as_hms("foo"), "position\\(s\\) 1")
  expect_error(as_hms(c("a", "01:00:00", "b")), "1, 3")
})

test_that("as_hms() reports many lossy positions compactly", {
  expect_error(as_hms(rep("x", 8)), "and 3 more")
})

test_that("as_hms() extracts time of day from POSIXt", {
  ct <- as.POSIXct("2026-12-14 13:26:05.5", tz = "UTC")
  expect_equal(as.numeric(as_hms(ct)), 13 * 3600 + 26 * 60 + 5.5)
  lt <- as.POSIXlt(ct)
  expect_equal(as.numeric(as_hms(lt)), 13 * 3600 + 26 * 60 + 5.5)
  expect_error(as_hms(ct, tz = "Etc/GMT-1"), "must be used")
  expect_error(as_hms(1, foo = 2, 3), "\\.\\.2 = 3")
})

test_that("as_hms() rejects unsupported classes", {
  expect_error(as_hms(list()), "list")
  expect_error(as_hms(Sys.Date()), "<date>")
})

test_that("parse_hms() and parse_hm() parse text", {
  expect_identical(parse_hms("12:34:56"), hms(56, 34, 12))
  expect_equal(as.numeric(parse_hms("00:00:01.25")), 1.25)
  expect_identical(parse_hm("12:34"), hms(0, 34, 12))
  expect_identical(parse_hms("24:00:00"), hms(hours = 24))
  expect_true(is.na(parse_hms("foo")))
  expect_true(is.na(parse_hms("25:00:00")))
  expect_identical(parse_hms(character()), hms())
  expect_identical(parse_hms(NA_character_), hms(NA))
})

test_that("as_hms() handles NULL and names unsupported types", {
  expect_null(as_hms(NULL))
  expect_error(as_hms(factor("a")), "<factor")
  utc <- as.POSIXct("2020-01-01", tz = "UTC")
  expect_error(c(hms(1), utc), "<datetime<UTC>>")
  local_time <- as.POSIXct("2020-01-01", tz = "")
  expect_error(c(hms(1), local_time), "<datetime<local>>")
})

test_that("deprecated as.hms() accepts tz for POSIXt input", {
  ct <- as.POSIXct("2026-12-14 13:26:05", tz = "UTC")
  suppressWarnings({
    expect_identical(as.hms(3661), hms(1, 1, 1))
    expect_equal(as.numeric(as.hms(ct, tz = "UTC")), 13 * 3600 + 26 * 60 + 5)
    expect_equal(
      as.numeric(as.hms(as.POSIXlt(ct), tz = "Etc/GMT-1")),
      14 * 3600 + 26 * 60 + 5
    )
  })
})
