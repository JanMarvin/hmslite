err <- function(expr) {
  tryCatch({
    expr
    ""
  }, error = function(e) conditionMessage(e))
}

x <- hms(1:3)
assert(
  "subsetting keeps the class",
  identical(x[2], hms(2)),
  identical(x[[2]], hms(2)),
  identical(x[-1], hms(2:3)),
  identical(rev(x), hms(3:1)),
  identical(sort(hms(c(3, 1, 2))), x)
)

x <- hms(1:3)
x[2] <- 10
step1 <- x
x[3] <- as.difftime(1, units = "mins")
step2 <- x
x[1] <- NA
step3 <- x
x[] <- "00:00:07"
step4 <- x
assert(
  "assignment casts the value",
  identical(step1, hms(c(1, 10, 3))),
  identical(step2, hms(c(1, 10, 60))),
  identical(step3, hms(c(NA, 10, 60))),
  identical(step4, hms(c(7, 7, 7))),
  grepl("Lossy", err(x[1] <- "foo"), fixed = TRUE)
)

assert(
  "c() combines and casts",
  identical(c(hms(1), hms(2)), hms(1:2)),
  grepl("Can't combine `..1` <time> and `..2` <double>",
        err(c(hms(1), 2)), fixed = TRUE),
  identical(c(hms(1), NA), hms(c(1, NA))),
  identical(c(hms(1), NULL), hms(1)),
  identical(c(hms(1), as.difftime(1, units = "mins")), hms(c(1, 60))),
  identical(c(hms(), hms()), hms())
)

assert(
  "rep() and unique() keep the class",
  identical(rep(hms(1:2), 2), hms(c(1, 2, 1, 2))),
  identical(rep(hms(1), times = 3), hms(c(1, 1, 1))),
  identical(unique(hms(c(1, 2, 1, NA, NA))), hms(c(1, 2, NA)))
)

assert(
  "seq() creates sequences",
  identical(seq(hms(1), hms(3)), hms(1:3)),
  identical(seq(hms(0), hms(10), by = hms(5)), hms(c(0, 5, 10))),
  identical(
    seq(hms(0), hms(120), by = as.difftime(1, units = "mins")),
    hms(c(0, 60, 120))
  ),
  identical(seq(hms(0), hms(4), length.out = 3), hms(c(0, 2, 4))),
  grepl("to", err(seq(hms(1), 3)), fixed = TRUE),
  grepl("by", err(seq(hms(1), hms(3), by = 1)), fixed = TRUE)
)

assert(
  "arithmetic works on seconds",
  as.numeric(hms(1) + hms(2)) == 3,
  as.numeric(hms(1) - hms(2)) == -1,
  as.numeric(2 * hms(1)) == 2,
  as.numeric(hms(hours = 1) / 2) == 1800,
  as.numeric(-hms(1)) == -1,
  as.Date("2016-03-31") + hms(days = 1) == as.Date("2016-04-01"),
  hms(1) < hms(2)
)

df <- data.frame(a = hms(1:2))
assert(
  "hms columns survive in data frames",
  inherits(df$a, "hms"),
  identical(df$a[2], hms(2))
)

assert(
  "names are not required",
  is.null(names(hms(1:2)))
)

x <- hms(1:3)
assert(
  "assigning NULL is an error",
  identical(err(x[1] <- NULL), "`x` must be a vector, not `NULL`.")
)
