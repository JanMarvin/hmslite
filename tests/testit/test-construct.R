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

assert(
  "hms() reports sizes that do not recycle as hms does",
  identical(
    err(hms(1:2, 1:3)),
    "Can't recycle `seconds` (size 2) to match `minutes` (size 3)."
  ),
  identical(
    err(hms(minutes = 1:2, hours = 1:3)),
    "Can't recycle `minutes` (size 2) to match `hours` (size 3)."
  ),
  identical(
    err(hms(1, numeric(), 1:2)),
    "Can't recycle `minutes` (size 0) to match `hours` (size 2)."
  ),
  identical(
    err(hms(1, 1, 1:2, 1:3)),
    "Can't recycle `hours` (size 2) to match `days` (size 3)."
  ),
  identical(
    err(hms("a", numeric())),
    "non-numeric argument to binary operator"
  ),
  identical(
    err(hms(NA_character_, 1)),
    "non-numeric argument to binary operator"
  )
)

assert(
  "new_hms() names the type of rejected input",
  grepl("`x` must be a vector, not `NULL`.", err(new_hms(NULL)), fixed = TRUE),
  grepl("faq_error_scalar_type", err(new_hms(NULL)), fixed = TRUE),
  grepl("type <time>", err(new_hms(hms(1))), fixed = TRUE),
  grepl(
    "type <duration<mins>>",
    err(new_hms(as.difftime(1, units = "mins"))),
    fixed = TRUE
  ),
  grepl("type <date>", err(new_hms(as.Date(1))), fixed = TRUE),
  grepl(
    "type <POSIXlt<UTC>>",
    err(new_hms(as.POSIXlt(as.POSIXct(1, tz = "UTC")))),
    fixed = TRUE
  ),
  grepl(
    "type <double[,2]>",
    err(new_hms(matrix(c(1, 2, 3, 4), 2))),
    fixed = TRUE
  )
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
