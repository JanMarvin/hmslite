err <- function(expr) {
  tryCatch({
    expr
    ""
  }, error = function(e) conditionMessage(e))
}

x <- hms(c(3671.4, -3671.4))
assert(
  "rounding by secs",
  identical(round_hms(x, secs = 60), hms(c(3660, -3660))),
  identical(trunc_hms(x, secs = 60), hms(c(3660, -3660))),
  identical(floor_hms(x, secs = 60), hms(c(3660, -3720))),
  identical(ceiling_hms(x, secs = 60), hms(c(3720, -3660)))
)

x <- hms(3671.46)
secs <- function(v) as.numeric(v)
assert(
  "rounding by digits",
  isTRUE(all.equal(secs(round_hms(x, digits = 1)), 3671.5)),
  isTRUE(all.equal(secs(round_hms(x, digits = 0)), 3671)),
  isTRUE(all.equal(secs(round_hms(x, digits = -1)), 3670)),
  isTRUE(all.equal(secs(round_hms(x, digits = -2)), 3660)),
  isTRUE(all.equal(secs(round_hms(x, digits = -3)), 3600)),
  isTRUE(all.equal(secs(round_hms(hms(hours = 5), digits = -4)), 18000)),
  isTRUE(all.equal(secs(floor_hms(hms(hours = 25), digits = -5)), 20 * 3600)),
  isTRUE(all.equal(secs(ceiling_hms(hms(hours = 25), digits = -5)), 30 * 3600))
)

x <- hms(1)
assert(
  "rounding validates arguments",
  grepl("Exactly one", err(round_hms(x)), fixed = TRUE),
  grepl("Exactly one", err(round_hms(x, secs = 1, digits = 1)), fixed = TRUE),
  grepl("whole number", err(round_hms(x, digits = 1.5)), fixed = TRUE),
  grepl("whole number", err(round_hms(x, digits = NA_real_)), fixed = TRUE),
  grepl("whole number", err(round_hms(x, digits = c(1, 2))), fixed = TRUE)
)

assert(
  "rounding keeps NA and the class",
  identical(round_hms(hms(NA), digits = 0), hms(NA)),
  inherits(round_hms(hms(1.2), digits = 0), "hms")
)

assert(
  "integer64 digits are rejected",
  grepl("whole number",
        err(round_hms(hms(5), digits = structure(1, class = "integer64"))),
        fixed = TRUE)
)

assert(
  "data frames are not rounded",
  all(vapply(
    list(round_hms, trunc_hms, floor_hms, ceiling_hms),
    function(f) grepl("data frame", err(f(data.frame(a = 1), 1)), fixed = TRUE),
    logical(1)
  ))
)
