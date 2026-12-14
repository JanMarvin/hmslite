err <- function(expr) {
  tryCatch({
    expr
    ""
  }, error = function(e) conditionMessage(e))
}

assert(
  "hms() combines components",
  isTRUE(all.equal(
    as.numeric(hms(1, 2, 3, 4)),
    1 + 120 + 3 * 3600 + 4 * 86400
  )),
  isTRUE(all.equal(as.numeric(hms(hours = 1:3)), c(3600, 7200, 10800))),
  isTRUE(all.equal(as.numeric(hms(minutes = 2)), 120)),
  isTRUE(all.equal(as.numeric(hms(1:2, 1)), c(61, 62)))
)

assert(
  "hms() returns an empty vector without input",
  identical(hms(), new_hms(numeric())),
  identical(hms(numeric()), new_hms(numeric())),
  length(hms(hours = numeric(), minutes = 1)) == 0L
)

assert(
  "hms() propagates NA",
  is.na(hms(NA)),
  is.na(hms(1, NA, 1))
)

assert(
  "hms() validates input",
  grepl("must be <numeric>", err(hms("a")), fixed = TRUE),
  grepl("Can't pass only seconds and hours", err(hms(seconds = 1, hours = 1)),
        fixed = TRUE),
  grepl("Can't recycle", err(hms(1:2, 1:3)), fixed = TRUE)
)

x <- hms(1)
assert(
  "class and units are set",
  inherits(x, c("hms", "difftime"), which = TRUE) > 0L,
  identical(attr(x, "units"), "secs"),
  is_hms(x),
  !is_hms(1),
  grepl("type <double>", err(new_hms("a")), fixed = TRUE),
  grepl("type <double>", err(new_hms(1L)), fixed = TRUE)
)

x <- hms(1)
warned <- tryCatch(
  {
    units(x) <- "mins"
    ""
  },
  warning = function(w) conditionMessage(w)
)
assert(
  "units<- keeps seconds",
  grepl("seconds", warned, fixed = TRUE),
  identical(attr(x, "units"), "secs"),
  !has_warning(units(x) <- "secs")
)

assert(
  "argument errors list names like hms",
  grepl("Can't pass only seconds, minutes, and days",
        err(hms(seconds = 1, minutes = 1, days = 1)), fixed = TRUE),
  grepl("Can't recycle `seconds` (size 3) to match `minutes` (size 2)",
        err(hms(1:3, 1:2)), fixed = TRUE)
)

assert(
  "character NA is rejected like hms",
  grepl("non-numeric", err(hms(NA_character_)), fixed = TRUE)
)

assert(
  "attribute order matches hms",
  identical(names(attributes(hms(1))), c("units", "class"))
)
