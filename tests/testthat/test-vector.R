test_that("subsetting keeps the class", {
  x <- hms(1:3)
  expect_identical(x[2], hms(2))
  expect_identical(x[[2]], hms(2))
  expect_identical(x[-1], hms(2:3))
  expect_identical(rev(x), hms(3:1))
  expect_identical(sort(hms(c(3, 1, 2))), x)
})

test_that("assignment casts the value", {
  x <- hms(1:3)
  x[2] <- 10
  expect_identical(x, hms(c(1, 10, 3)))
  x[3] <- as.difftime(1, units = "mins")
  expect_identical(x, hms(c(1, 10, 60)))
  x[1] <- NA
  expect_identical(x, hms(c(NA, 10, 60)))
  x[] <- "00:00:07"
  expect_identical(x, hms(c(7, 7, 7)))
  expect_error(x[1] <- "foo", "Lossy")
})

test_that("c() combines and casts", {
  expect_identical(c(hms(1), hms(2)), hms(1:2))
  expect_error(c(hms(1), 2), "Can't combine `..1` <time> and `..2` <double>")
  expect_identical(c(hms(1), NA), hms(c(1, NA)))
  expect_identical(c(hms(1), NULL), hms(1))
  expect_identical(c(hms(1), as.difftime(1, units = "mins")), hms(c(1, 60)))
  expect_identical(c(hms(), hms()), hms())
})

test_that("rep() and unique() keep the class", {
  expect_identical(rep(hms(1:2), 2), hms(c(1, 2, 1, 2)))
  expect_identical(rep(hms(1), times = 3), hms(c(1, 1, 1)))
  expect_identical(unique(hms(c(1, 2, 1, NA, NA))), hms(c(1, 2, NA)))
})

test_that("seq() creates sequences", {
  expect_identical(seq(hms(1), hms(3)), hms(1:3))
  expect_identical(seq(hms(0), hms(10), by = hms(5)), hms(c(0, 5, 10)))
  expect_identical(
    seq(hms(0), hms(120), by = as.difftime(1, units = "mins")),
    hms(c(0, 60, 120))
  )
  expect_identical(seq(hms(0), hms(4), length.out = 3), hms(c(0, 2, 4)))
  expect_error(seq(hms(1), 3), "to")
  expect_error(seq(hms(1), hms(3), by = 1), "by")
})

test_that("arithmetic works on seconds", {
  expect_equal(as.numeric(hms(1) + hms(2)), 3)
  expect_equal(as.numeric(hms(1) - hms(2)), -1)
  expect_equal(as.numeric(2 * hms(1)), 2)
  expect_equal(as.numeric(hms(hours = 1) / 2), 1800)
  expect_equal(as.numeric(-hms(1)), -1)
  expect_equal(as.Date("2016-03-31") + hms(days = 1), as.Date("2016-04-01"))
  expect_true(hms(1) < hms(2))
})

test_that("hms columns survive in data frames", {
  df <- data.frame(a = hms(1:2))
  expect_s3_class(df$a, "hms")
  expect_identical(df$a[2], hms(2))
})

test_that("names are not required", {
  expect_identical(names(hms(1:2)), NULL)
})
