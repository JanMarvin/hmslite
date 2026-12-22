if (is_installed("vctrs")) {
  vctrs <- asNamespace("vctrs")
  mins <- as.difftime(1, units = "mins")
  epoch <- as.POSIXct("1970-01-01", tz = "UTC")

  assert(
    "vctrs combines hms with compatible types",
    identical(vctrs$vec_c(hms(1), hms(2)), hms(1:2)),
    identical(vctrs$vec_c(hms(1), mins), hms(c(1, 60))),
    identical(vctrs$vec_c(mins, hms(1)), hms(c(60, 1))),
    identical(vctrs$vec_ptype2(hms(1), hms(2)), hms()),
    has_error(vctrs$vec_ptype2(hms(1), "a"))
  )

  named <- hms(c(1.5, 62))
  names(named) <- c("a", "b")
  assert(
    "vctrs casts keep names",
    identical(names(vctrs$vec_cast(named, double())), c("a", "b")),
    identical(names(vctrs$vec_cast(named, character())), c("a", "b"))
  )

  assert(
    "vctrs casts to and from hms",
    identical(vctrs$vec_cast(1, hms()), hms(1)),
    identical(vctrs$vec_cast(1L, hms()), hms(1)),
    identical(vctrs$vec_cast("00:00:01", hms()), hms(1)),
    identical(vctrs$vec_cast(NA, hms()), hms(NA)),
    identical(vctrs$vec_cast(hms(1), character()), "00:00:01"),
    identical(vctrs$vec_cast(hms(1), double()), 1),
    identical(vctrs$vec_cast(hms(1), integer()), 1L),
    inherits(vctrs$vec_cast(hms(1), epoch), "POSIXct"),
    inherits(vctrs$vec_cast(hms(1), as.POSIXlt(epoch)), "POSIXlt"),
    inherits(vctrs$vec_cast(hms(1), mins), "difftime"),
    has_error(vctrs$vec_cast(TRUE, hms()))
  )

  assert(
    "vctrs reports a short type name",
    identical(vctrs$vec_ptype_abbr(hms()), "time"),
    identical(vctrs$vec_ptype_full(hms()), "time")
  )

  ct <- as.POSIXct("2026-12-14 13:26:05", tz = "UTC")
  expected <- hms(5, 26, 13)
  assert(
    "vctrs casts POSIXt to hms",
    identical(vctrs$vec_cast(ct, hms()), expected),
    identical(vctrs$vec_cast(as.POSIXlt(ct), hms()), expected)
  )

  assert(
    "unsupported combinations fall through to vctrs defaults",
    has_error(vec_ptype2.hms(hms(1), "a")),
    has_error(vec_cast.hms(Sys.Date(), hms()))
  )
}

mins <- as.difftime(1, units = "mins")
assert(
  "first-level vctrs methods dispatch on the second argument",
  identical(vec_ptype2.hms(hms(1), hms(2)), hms()),
  identical(vec_ptype2.hms(hms(1), mins), hms()),
  identical(vec_cast.hms(1, hms()), hms(1)),
  identical(vec_cast.hms(hms(1), hms()), hms(1))
)

state <- deprecation_state
rm(list = ls(state), envir = state)
first <- tryCatch(as.hms(1), warning = function(w) conditionMessage(w))
rm(list = ls(state), envir = state)
out <- suppressWarnings(as.hms(1))
assert(
  "deprecated as.hms() warns once and works",
  grepl("as_hms", first, fixed = TRUE),
  identical(out, hms(1)),
  !has_warning(as.hms(2))
)

rm(list = ls(state), envir = state)
first <- tryCatch(is.hms(hms(1)), warning = function(w) conditionMessage(w))
assert(
  "deprecated is.hms() warns once and works",
  grepl("is_hms", first, fixed = TRUE),
  !has_warning(is.hms(hms(1))),
  isTRUE(suppressWarnings(is.hms(hms(1))))
)

if (is_installed("vctrs")) {
  arr <- hms(1:2)
  dim(arr) <- c(1, 2)
  assert(
    "vctrs casts to double keep dimensions",
    identical(vctrs$vec_cast(arr, double()), matrix(c(1, 2), 1))
  )
}

if (is_installed("vctrs")) {
  registerS3method("vec_cast.hms", "hmslite_foo", function(x, to, ...) hms(42),
                   envir = asNamespace("hmslite"))
  assert(
    "other packages can add methods for their own classes",
    identical(
      vctrs$vec_cast(structure(1, class = "hmslite_foo"), hms()), hms(42)
    )
  )
}
