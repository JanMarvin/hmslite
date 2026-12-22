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
    err("a" * 1)
  ),
  identical(
    err(hms(NA_character_, 1)),
    err("a" * 1)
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
  grepl("type <date>", err(new_hms(as.Date("1970-01-02"))), fixed = TRUE),
  grepl(
    "type <POSIXlt<UTC>>",
    err(new_hms(as.POSIXlt("1970-01-01", tz = "UTC"))),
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
  identical(err(hms(NA_character_)), err("a" * 1))
)

assert(
  "attribute order matches hms",
  identical(names(attributes(hms(1))), c("units", "class"))
)

op <- options(cli.unicode = TRUE)
unicode_null <- err(new_hms(NULL))
unicode_dots <- err(as_hms(1, a = 2))
options(cli.unicode = FALSE)
ascii_null <- err(new_hms(NULL))
ascii_dots <- err(as_hms(1, a = 2))
options(op)

assert(
  "ascii bullets are used without unicode",
  grepl("i Read our FAQ", ascii_null, fixed = TRUE),
  grepl("x Problematic argument:\n* a = 2\ni Did", ascii_dots, fixed = TRUE)
)

if (l10n_info()[["UTF-8"]]) {
  assert(
    "unicode bullets are used with unicode",
    grepl("\u2139 Read our FAQ", unicode_null, fixed = TRUE),
    grepl(
      "\u2716 Problematic argument:\n\u2022 a = 2\n\u2139 Did",
      unicode_dots,
      fixed = TRUE
    )
  )
}

assert(
  "new_hms() rejects attributes other than names",
  identical(names(new_hms(c(a = 1))), "a"),
  grepl("type <double>", err(new_hms(structure(1, units = "mins"))),
        fixed = TRUE),
  grepl("type <double[1d]>", err(new_hms(array(1, 2))), fixed = TRUE)
)

s3_list <- structure(list(1), class = "foo")
assert(
  "objects that are not vectors are named in errors",
  grepl("not a primitive function.", err(new_hms(sum)), fixed = TRUE),
  grepl("not a function.", err(as_hms(function(x) x)), fixed = TRUE),
  grepl("not a symbol.", err(as_hms(quote(a))), fixed = TRUE),
  grepl("not a call.", err(as_hms(quote(a + b))), fixed = TRUE),
  grepl("not an environment.", err(as_hms(globalenv())), fixed = TRUE),
  grepl("not an expression vector.", err(as_hms(expression(a))), fixed = TRUE),
  grepl("not a <formula> object.", err(as_hms(y ~ x)), fixed = TRUE),
  grepl("incompatible scalar S3 list", err(as_hms(s3_list)), fixed = TRUE),
  grepl("`minutes` must be a vector", err(hms(1, sum)), fixed = TRUE)
)

m <- matrix(1:4, 2)
assert(
  "hms() recycles rows of matrices",
  identical(hms(m, 1:2), hms(c(61, 122, 63, 124))),
  identical(hms(m, 1), hms(c(61, 62, 63, 64))),
  identical(hms(matrix(1:2, 1), 1:3), hms(c(61, 121, 181, 62, 122, 182))),
  identical(hms(array(1:2, c(1, 1, 2)), 1:2), hms(c(61, 121, 62, 122))),
  grepl("`seconds` (size 2) to match `minutes` (size 4)", err(hms(m, 1:4)),
        fixed = TRUE)
)

assert(
  "one NA does not make other types acceptable",
  grepl("must be <numeric>", err(hms(c("a", NA))), fixed = TRUE),
  grepl("must be <numeric>", err(hms(c(TRUE, NA), 1)), fixed = TRUE)
)

assert(
  "hms() rejects lists",
  has_error(hms(list(NA))),
  identical(err(hms(m, matrix(1:6, 2), "a", numeric())),
            "Can't recycle `seconds` (size 2) to match `days` (size 0)."),
  identical(err(hms(m, matrix(1:6, 2), NA_character_)), err("a" * 1)),
  has_error(hms(list()))
)

local({
  setClass("hmslite_slot", representation(time = "hms"))
  setGeneric("hmslite_generic", function(x) standardGeneric("hmslite_generic"))
  setMethod("hmslite_generic", "difftime", function(x) "difftime")
}, envir = globalenv())
assert(
  "hms is known to S4 and extends difftime",
  identical(new("hmslite_slot", time = hms(1))@time, hms(1)),
  identical(get("hmslite_generic", globalenv())(hms(1)), "difftime"),
  is(hms(1), "difftime")
)
