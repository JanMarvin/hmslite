err <- function(expr) {
  tryCatch({
    expr
    ""
  }, error = function(e) conditionMessage(e))
}

assert(
  "as.character() formats time of day",
  identical(as.character(hms(1, 2, 3)), "03:02:01"),
  identical(as.character(hms(0)), "00:00:00"),
  identical(as.character(hms(hours = 100)), "100:00:00"),
  identical(as.character(-hms(5)), "-00:00:05"),
  identical(as.character(hms(NA)), NA_character_),
  identical(as.character(hms()), logical())
)

assert(
  "fractional seconds share a common number of digits",
  identical(as.character(hms(1.5)), "00:00:01.5"),
  identical(as.character(hms(c(1.5, 2))), c("00:00:01.5", "00:00:02.0")),
  identical(as.character(hms(0.000001)), "00:00:00.000001"),
  identical(as.character(hms(59.9999999)), "00:01:00.000000")
)

x <- hms(hours = c(1, 100))
printed <- NULL
shown <- capture.output(printed <- withVisible(print(x)))
assert(
  "format() and print() right-justify",
  identical(format(x), c(" 01:00:00", "100:00:00")),
  identical(format(hms()), "hms()"),
  any(grepl("100:00:00", shown, fixed = TRUE)),
  identical(capture.output(print(hms())), "hms()"),
  !printed$visible,
  identical(printed$value, x)
)

x <- hms(hours = 13, minutes = 26)
ct <- as.POSIXct(x)
lt <- as.POSIXlt(x)
assert(
  "conversion to POSIXct and POSIXlt uses the epoch date",
  inherits(ct, "POSIXct"),
  identical(format(ct, "%Y-%m-%d %H:%M:%S", tz = "UTC"), "1970-01-01 13:26:00"),
  lt$hour == 13L,
  lt$min == 26L
)

assert(
  "hours are padded to a common width in vectors",
  identical(
    as.character(hms(hours = c(1, 100))),
    c(" 01:00:00", "100:00:00")
  ),
  identical(as.character(hms(-3601)), "-01:00:01")
)

assert(
  "tiny residues print as zero fractions",
  identical(as.character(hms(1e-7)), "00:00:00.000000")
)

assert(
  "empty input has no fraction digits",
  identical(tic_strings(numeric()), character())
)

assert(
  "formatting fails on non-numeric data as it does for hms",
  identical(
    err(format(structure("a", units = "secs", class = c("hms", "difftime")))),
    "non-numeric argument to binary operator"
  ),
  identical(
    err(format(structure(1i, units = "secs", class = c("hms", "difftime")))),
    "invalid comparison with complex values"
  )
)
