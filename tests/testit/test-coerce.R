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
