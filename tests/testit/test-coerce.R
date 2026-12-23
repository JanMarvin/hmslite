err <- function(expr) {
  tryCatch({
    expr
    ""
  }, error = function(e) conditionMessage(e))
}

assert(
  "as_hms() converts numeric input",
  identical(as_hms(3661), hms(1, 1, 1)),
  identical(as_hms(3661L), hms(1, 1, 1)),
  identical(as_hms(hms(1)), hms(1))
)

assert(
  "as_hms() converts logical NA only",
  identical(as_hms(NA), hms(NA)),
  grepl("logical", err(as_hms(TRUE)), fixed = TRUE)
)

assert(
  "as_hms() converts difftime in any unit",
  identical(as_hms(as.difftime(2, units = "mins")), hms(120)),
  identical(as_hms(as.difftime(1, units = "hours")), hms(hours = 1))
)

assert(
  "as_hms() converts character",
  identical(as_hms("01:02:03"), hms(3, 2, 1)),
  identical(as_hms(c("01:00:00", NA)), c(hms(hours = 1), hms(NA))),
  grepl("position(s) 1", err(as_hms("foo")), fixed = TRUE),
  grepl("1, 3", err(as_hms(c("a", "01:00:00", "b"))), fixed = TRUE)
)

assert(
  "as_hms() reports many lossy positions compactly",
  grepl("and 3 more", err(as_hms(rep("x", 8))), fixed = TRUE)
)

ct <- as.POSIXct("2026-12-14 13:26:05.5", tz = "UTC")
assert(
  "as_hms() extracts time of day from POSIXt",
  isTRUE(all.equal(as.numeric(as_hms(ct)), 13 * 3600 + 26 * 60 + 5.5)),
  isTRUE(all.equal(
    as.numeric(as_hms(as.POSIXlt(ct))), 13 * 3600 + 26 * 60 + 5.5
  )),
  grepl("must be used", err(as_hms(ct, tz = "Etc/GMT-1")), fixed = TRUE),
  grepl("..2 = 3", err(as_hms(1, foo = 2, 3)), fixed = TRUE)
)

assert(
  "as_hms() rejects unsupported classes",
  grepl("list", err(as_hms(list())), fixed = TRUE),
  grepl("<date>", err(as_hms(Sys.Date())), fixed = TRUE)
)

assert(
  "parse_hms() and parse_hm() parse text",
  identical(parse_hms("12:34:56"), hms(56, 34, 12)),
  isTRUE(all.equal(as.numeric(parse_hms("00:00:01.25")), 1.25)),
  identical(parse_hm("12:34"), hms(0, 34, 12)),
  identical(parse_hms("24:00:00"), hms(hours = 24)),
  is.na(parse_hms("foo")),
  is.na(parse_hms("25:00:00")),
  identical(parse_hms(character()), hms()),
  identical(parse_hms(NA_character_), hms(NA)),
  identical(
    unclass(parse_hms("01:37:06.619")),
    structure(6.619 + 37 * 60 + 1 * 3600, units = "secs")
  )
)

assert(
  "as_hms() handles NULL and names unsupported types",
  is.null(as_hms(NULL)),
  grepl("<factor", err(as_hms(factor("a"))), fixed = TRUE),
  grepl("<datetime<UTC>>",
        err(c(hms(1), as.POSIXct("2020-01-01", tz = "UTC"))), fixed = TRUE),
  grepl("<datetime<local>>",
        err(c(hms(1), as.POSIXct("2020-01-01", tz = ""))), fixed = TRUE)
)

ct <- as.POSIXct("2026-12-14 13:26:05", tz = "UTC")
suppressWarnings({
  from_num <- as.hms(3661)
  from_ct <- as.hms(ct, tz = "UTC")
  from_lt <- as.hms(as.POSIXlt(ct), tz = "Etc/GMT-1")
})
assert(
  "deprecated as.hms() accepts tz for POSIXt input",
  identical(from_num, hms(1, 1, 1)),
  isTRUE(all.equal(as.numeric(from_ct), 13 * 3600 + 26 * 60 + 5)),
  isTRUE(all.equal(as.numeric(from_lt), 14 * 3600 + 26 * 60 + 5))
)

assert(
  "factor errors carry a hash when rlang is available",
  !is_installed("rlang") ||
    grepl("<factor<", err(as_hms(factor("a"))), fixed = TRUE)
)

with_mock <- function(name, fun, expr) {
  ns <- asNamespace("hmslite")
  old <- get(name, envir = ns)
  unlockBinding(name, ns)
  assign(name, fun, envir = ns)
  on.exit({
    assign(name, old, envir = ns)
    lockBinding(name, ns)
  })
  expr
}
with_mock("is_installed", function(pkg) FALSE, {
  msg <- err(as_hms(factor("a")))
})
assert(
  "factor errors work without rlang",
  grepl("<factor> to <time>", msg, fixed = TRUE)
)

assert(
  "repeated and missing strings keep their positions when parsing",
  identical(
    parse_hms(c("01:00:00", "x", "01:00:00", NA, "00:00:01.5")),
    hms(c(3600, NA, 3600, NA, 1.5))
  )
)

assert(
  "as_hms() keeps names of doubles only",
  identical(names(as_hms(c(a = 1, b = 2))), c("a", "b")),
  is.null(names(as_hms(c(a = 1L, b = 2L))))
)

distinct <- sprintf("%02d:%02d:%02d", 0L, rep(0:59, each = 60), rep(0:59, 60))
distinct <- c(distinct, "bad")
assert(
  "parse_hms() handles many distinct and many repeated strings",
  identical(parse_hms(distinct)[3601], hms(NA_real_)),
  identical(parse_hms(distinct)[61], hms(0, 1)),
  identical(parse_hms(rep("01:02:03", 2000)), hms(rep(3723, 2000))),
  identical(parse_hm(rep(c("01:02", "x"), 1000))[1:2], hms(c(3720, NA)))
)

assert(
  "as_hms() needs x and ignores empty arguments",
  grepl("\"x\"", err(as_hms()), fixed = TRUE),
  identical(as_hms(1, ), hms(1))
)

assert(
  "one TRUE or FALSE among NA is an error",
  grepl("<logical> to <time>", err(as_hms(c(NA, TRUE))), fixed = TRUE)
)

assert(
  "lossy positions are listed exactly",
  identical(
    err(as_hms(rep("x", 5))),
    "Lossy cast from <character> to <hms> at position(s) 1, 2, 3, 4, 5"
  ),
  identical(
    err(as_hms(rep("x", 6))),
    paste(
      "Lossy cast from <character> to <hms> at position(s)",
      "1, 2, 3, 4, 5, ... (and 1 more)"
    )
  )
)

assert(
  "one and several unused arguments are counted",
  grepl("Problematic argument:", err(as_hms(1, a = 2)), fixed = TRUE),
  grepl("Problematic arguments:", err(as_hms(1, a = 2, 3)), fixed = TRUE)
)

assert(
  "as_hms() unwraps I()",
  identical(as_hms(I(1)), hms(1)),
  identical(as_hms(I("01:02:03")), hms(3, 2, 1)),
  identical(as_hms(I(hms(1))), hms(1))
)

assert(
  "as_hms() accepts plain logical NA vectors only",
  identical(names(attributes(as_hms(NA))), c("class", "units")),
  grepl("<logical> to <time>", err(as_hms(logical())), fixed = TRUE),
  grepl("<logical[,1]>", err(as_hms(matrix(NA))), fixed = TRUE),
  identical(
    as.numeric(as_hms(structure(c(NA, NA), class = "vctrs_unspecified"))),
    c(NA_real_, NA_real_)
  )
)

setClass("hmslite_num", contains = "numeric",
         where = globalenv())
assert(
  "type names in errors use the first class",
  grepl("<hmslite_num> to", err(as_hms(new("hmslite_num", 1))), fixed = TRUE),
  grepl("<foo> to", err(as_hms(structure(1, class = "foo"))), fixed = TRUE),
  grepl("<data.frame> to", err(as_hms(data.frame(a = 1))), fixed = TRUE),
  grepl("<integer64> to", err(as_hms(structure(1, class = "integer64"))),
        fixed = TRUE),
  grepl("type <I<double>>", err(new_hms(I(1))), fixed = TRUE),
  grepl("<ordered", err(as_hms(ordered("a"))), fixed = TRUE),
  grepl("type <logical>",
        err(new_hms(structure(NA, class = "vctrs_unspecified"))), fixed = TRUE),
  grepl("<factor<>>", err(as_hms(factor(NA))), fixed = TRUE)
)

extended <- structure(1, units = "secs", class = c("foo", "hms", "difftime"))
mins <- structure(1, units = "mins", class = c("foo", "difftime"))
time <- structure(1, class = c("foo", "POSIXct", "POSIXt"))
assert(
  "classes extending a supported class are rejected as in hms",
  grepl("<foo> to <time>", err(as_hms(extended)), fixed = TRUE),
  grepl("<foo> to <time>", err(as_hms(mins)), fixed = TRUE),
  grepl("<foo> to <time>", err(as_hms(time)), fixed = TRUE),
  grepl("<foo> to <time>",
        err(as_hms(structure("01:02:03", class = c("foo", "character")))),
        fixed = TRUE),
  grepl("<foo> to <time>",
        err(as_hms(structure(NA, class = c("foo", "logical")))), fixed = TRUE),
  grepl("<foo> to <character>", err(format(extended)), fixed = TRUE),
  grepl("<foo> to <datetime", err(as.POSIXct(extended)), fixed = TRUE),
  grepl("<foo> to <time>", err(seq(hms(1), extended)), fixed = TRUE),
  grepl("<foo> to <time>", err(c(extended)), fixed = TRUE),
  grepl("`..1` <foo> and `..2` <time>", err(c(extended, hms(1))), fixed = TRUE),
  grepl("`..1` <time> and `..2` <foo>", err(c(hms(1), extended)), fixed = TRUE),
  grepl("`value` <foo> to <time>", err(subassign_hms(hms(1), 1, extended)),
        fixed = TRUE)
)

int_hms <- structure(1L, units = "secs", class = c("hms", "difftime"))
assert(
  "c() rejects hms objects that are not double",
  grepl("type <integer>", err(c(hms(1), int_hms)), fixed = TRUE)
)

assert(
  "hms objects wrapped in I() can be converted and printed",
  identical(as.character(I(hms(1))), "00:00:01"),
  identical(as.POSIXct(I(hms(1))), as.POSIXct(hms(1))),
  any(grepl("00:00:01", capture.output(print(data.frame(a = I(hms(1))))),
            fixed = TRUE)),
  grepl("<foo>", err(c(hms(1), structure(NA, class = c("foo", "logical")))),
        fixed = TRUE)
)

if (is_installed("pkgconfig")) {
  config <- asNamespace("pkgconfig")
  tokyo <- as.POSIXct("1970-01-01 09:00:00", tz = "Asia/Tokyo")
  config$set_config_in("hms::default_tz" = "UTC", .in = globalenv())
  from_ct <- suppressWarnings(as.hms(tokyo))
  from_lt <- as.hms(as.POSIXlt(tokyo))
  explicit <- as.hms(tokyo, tz = "Asia/Tokyo")
  config$set_config_in("hms::default_tz" = "", .in = globalenv())
  assert(
    "deprecated as.hms() uses the time zone set with pkgconfig",
    identical(from_ct, hms(0)),
    identical(from_lt, hms(0)),
    identical(explicit, hms(hours = 9))
  )
}

few_repeats <- c(
  sprintf("01:%02d:%02d", rep(0:32, each = 60), 0:59), "01:00:00"
)
half_repeats <- rep(few_repeats[1:1000], 2)
assert(
  "parsing gives the same result however many strings repeat",
  identical(parse_hms(few_repeats), hms(c(3600 + 0:1979, 3600))),
  identical(parse_hms(half_repeats), hms(rep(3600 + 0:999, 2))),
  identical(parse_hms(rev(half_repeats)), hms(rev(rep(3600 + 0:999, 2))))
)
