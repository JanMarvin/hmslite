# Differential fuzzer: hms against hmslite.
#
#   Rscript tools/fuzz.R <hms|hmslite> <out.rds> [n = 20000] [seed = 1]
#
# The expressions depend only on the seed, so running the script once with hms
# and once with hmslite (in separate R processes, with the library path set so
# that the requested package is found) evaluates identical code. Compare the two
# result files with tools/fuzz-compare.R.

args <- commandArgs(TRUE)
lib <- args[[1]]
out <- args[[2]]
n <- if (length(args) >= 3L) as.integer(args[[3]]) else 20000L
seed <- if (length(args) >= 4L) as.integer(args[[4]]) else 1L

set.seed(seed)

lit <- function(x) paste(deparse(x, control = "digits17"), collapse = "")
pick <- function(x) x[[sample.int(length(x), 1L)]]

## input generators: each returns R code as a string ---------------------------

edge <- c(
  0, 1, 0.5, 59.999999, 60, 3599.9999, 3600, 86399, 86400, 90000, 3.6e6, -1,
  -0.25, -3661.5, 1e-6, 1e-7, 5e-7, 1 / 3, 2 / 3, 1e10, -1e10, NA, NaN, Inf,
  -Inf, 2^31, 1e-300
)

num_one <- function() {
  switch(
    sample.int(8L, 1L),
    pick(edge),
    round(runif(1L, -100, 100), sample(0:8, 1L)),
    round(runif(1L, 0, 9e4), sample(0:8, 1L)),
    round(runif(1L, -4e6, 4e6), sample(0:8, 1L)),
    rnorm(1L, 0, 1e4),
    as.numeric(sample(-5:100000, 1L)),
    rexp(1L, 1 / 1000),
    runif(1L, 0, 60)
  )
}

num_code <- function() {
  len <- pick(c(0L, 1L, 1L, 1L, 2L, 3L, 4L, 6L))
  x <- vapply(seq_len(len), function(i) num_one(), numeric(1))
  if (len > 0L && runif(1L) < 0.25) {
    x[sample.int(len, 1L)] <- NA
  }
  if (runif(1L) < 0.15) {
    x <- suppressWarnings(as.integer(round(x)))
  }
  lit(x)
}

pad <- function(x, w) formatC(x, width = w, flag = "0", format = "d")

chr_one <- function() {
  switch(
    sample.int(7L, 1L),
    sprintf("%s:%s:%s", pad(sample(0:48, 1L), 2), pad(sample(0:59, 1L), 2),
            pad(sample(0:59, 1L), 2)),
    {
      digits <- sample(1:9, 1L)
      sec <- sprintf(paste0("%0", digits + 3L, ".", digits, "f"), runif(1L, 0, 59.9999))
      sprintf("%s:%s:%s", pad(sample(0:48, 1L), 2), pad(sample(0:59, 1L), 2), sec)
    },
    sprintf("%d:%d:%d", sample(0:30, 1L), sample(0:59, 1L), sample(0:59, 1L)),
    sprintf("%d:%s", sample(0:30, 1L), pad(sample(0:59, 1L), 2)),
    pick(c(
      "", "abc", " 01:02:03", "01:02:03 ", "-01:00:00", "01:02:03 PM",
      "12:34:56,5", "T01:02:03", "1", "24:00:00", "23:59:60", "25:00:00",
      "99:99:99", "01:02:03abc", "01:02", "00:00:00.000001", NA_character_
    )),
    pick(c("3661", "1.5", "-1", "1e3", "NaN", "Inf")),
    sprintf("%s:%s:%s.%d", pad(sample(0:99, 1L), 2), pad(sample(0:59, 1L), 2),
            pad(sample(0:59, 1L), 2), sample(0:999999, 1L))
  )
}

chr_code <- function() {
  len <- pick(c(0L, 1L, 1L, 2L, 3L, 5L))
  lit(vapply(seq_len(len), function(i) chr_one(), character(1)))
}

diff_code <- function() {
  sprintf("as.difftime(%s, units = %s)", num_code(),
          lit(pick(c("secs", "mins", "hours", "days", "weeks"))))
}

time_code <- function() {
  tz <- lit(pick(c("UTC", "", "Europe/Berlin", "America/New_York")))
  value <- lit(round(runif(sample(1:3, 1L), -1e9, 2e9), sample(0:6, 1L)))
  switch(
    sample.int(3L, 1L),
    sprintf("as.POSIXct(%s, origin = '1970-01-01', tz = %s)", value, tz),
    sprintf("as.POSIXlt(as.POSIXct(%s, origin = '1970-01-01', tz = %s))", value, tz),
    sprintf("as.Date(%s)", lit(round(runif(2L, -1e4, 3e4))))
  )
}

hms_code <- function() {
  switch(
    sample.int(7L, 1L),
    sprintf("hms(%s)", num_code()),
    sprintf("new_hms(%s)", num_code()),
    sprintf("hms(%s)", lit(round(runif(sample(1:5, 1L), 0, 9e4), sample(0:6, 1L)))),
    sprintf("{x <- hms(%s); names(x) <- paste0('n', seq_along(x)); x}", num_code()),
    sprintf("{x <- new_hms(%s); names(x) <- c('a', NA, '')[seq_along(x)]; x}", num_code()),
    sprintf("{x <- hms(%s); attr(x, 'extra') <- 'e'; x}", num_code()),
    sprintf("{x <- hms(%s); names(x) <- rep(c(NA, ''), length.out = length(x)); x}", num_code())
  )
}

misc_code <- function() {
  pick(c(
    "NULL", "NA", "TRUE", "c(NA, NA)", "factor(c('a', 'b'))", "list(1)", "'a'",
    "1L", "1i", "character()", "numeric()", "NA_character_", "FALSE",
    "matrix(1:4, 2)", "c(a = 1, b = 2)", "c(u = NA)", "I(1)", "I('01:02:03')",
    "I(hms(1))", "I(NA)", "logical()", "matrix(NA, 1, 2)", "array(1, 2)",
    "matrix('a')", "structure(1, foo = 'x')", "structure(1, class = 'foo')",
    "structure(list(1), class = 'foo')", "unspecified(2)", "unspecified()", "sum",
    "function(x) x", "quote(a)", "quote(a + b)", "y ~ x", "expression(a)",
    "globalenv()", "raw(1)", "ordered('a')", "factor(NA)", "list()", "list(NA)",
    "package_version('1.0')",
    "structure(1, units = 'secs', class = c('foo', 'difftime'))",
    "structure('01:02:03', class = c('foo', 'character'))",
    "structure(1, class = c('foo', 'POSIXct', 'POSIXt'))",
    "structure(NA, class = c('foo', 'logical'))", "structure(1:2, names = c('p', 'q'), class = 'difftime', units = 'secs')"
  ))
}

any_code <- function() {
  switch(
    sample.int(7L, 1L),
    num_code(), chr_code(), diff_code(), time_code(), hms_code(), hms_code(),
    misc_code()
  )
}

index_code <- function() {
  pick(c("1", "2", "0", "-1", "5", "NA", "c(1, 2)", "TRUE", "c(TRUE, FALSE)",
         "integer()", "'a'", "numeric()", "c(1, NA)", "-(1:2)"))
}

secs_arg <- function() pick(c("0.5", "1", "60", "3600", "0", "-1", "NA", "'a'", "1e-3", "2.5"))

## operations: each returns code ---------------------------------------------

hms_call <- function() {
  given <- sample(c("seconds", "minutes", "hours", "days"), sample.int(4L, 1L))
  given <- c("seconds", "minutes", "hours", "days")[c("seconds", "minutes", "hours", "days") %in% given]
  if (runif(1L) < 0.15) given <- given[-1L]
  if (length(given) == 0L) return("hms()")
  values <- vapply(given, function(g) {
    if (runif(1L) < 0.15) {
      pick(c(
        "'a'", "NA_character_", "character()", "NULL", "TRUE", "list(NA)", "list()",
        "sum", "factor(NA)", "matrix(1:4, 2)", "matrix(1:2, 1)", "array(1:2, 2)",
        "array(1:4, c(1, 2, 2))", "I(1)", "hms(1)", "logical()"
      ))
    } else {
      num_code()
    }
  }, character(1))
  if (runif(1L) < 0.5) {
    sprintf("hms(%s)", paste0(given, " = ", values, collapse = ", "))
  } else {
    sprintf("hms(%s)", paste(values, collapse = ", "))
  }
}

ops <- list(
  parse_hms = function() sprintf("parse_hms(%s)", chr_code()),
  parse_hm = function() sprintf("parse_hm(%s)", chr_code()),
  parse_other = function() sprintf("parse_hms(%s)", any_code()),
  as_hms = function() sprintf("as_hms(%s)", any_code()),
  as_hms_dots = function() sprintf("as_hms(%s, %s)", any_code(), pick(c("1", "tz = 'UTC'", "a = 1, 2"))),
  hms = hms_call,
  new_hms = function() sprintf("new_hms(%s)", any_code()),
  is_hms = function() sprintf("is_hms(%s)", any_code()),
  round = function() {
    sprintf("%s(%s, %s)", pick(c("round_hms", "trunc_hms", "floor_hms", "ceiling_hms")),
            hms_code(), pick(c(
              paste0("secs = ", secs_arg()),
              paste0("digits = ", pick(c(-6:9, "NA", "1.5", "'a'"))),
              "",
              paste0("secs = ", secs_arg(), ", digits = 1")
            )))
  },
  format = function() sprintf("format(%s)", hms_code()),
  as_character = function() sprintf("as.character(%s)", hms_code()),
  print = function() sprintf("capture.output(print(%s))", hms_code()),
  paste = function() sprintf("paste(%s)", hms_code()),
  c = function() sprintf("c(%s, %s)", hms_code(), any_code()),
  c_rev = function() sprintf("c(%s, %s)", any_code(), hms_code()),
  c_named = function() sprintf("c(%s, %s = %s)", hms_code(), pick(c("a", "b", "`a b`", "recursive")), any_code()),
  c_ptype = function() sprintf("c(%s, .ptype = %s)", hms_code(), pick(c("hms()", "double()", "character()", "NULL"))),
  as_is = function() sprintf(pick(c(
    "as.character(I(%s))", "format(I(%s))", "as.POSIXct(I(%s))",
    "capture.output(print(data.frame(a = I(%s))))"
  )), hms_code()),
  as_hms_empty = function() pick(c("as_hms()", "as_hms(1, )", "as_hms(1, , 2)", "as_hms(1, a = )")),
  dims = function() sprintf(
    "{x <- hms(%s); dim(x) <- c(1, length(x)); %s}", num_code(),
    pick(c("as.character(x)", "format(x)", "x[1] <- 1", "x[[1]]", "round_hms(x, 5)", "vec_cast(x, 1)", "x[1, ]"))
  ),
  s4 = function() sprintf(pick(c(
    "is(%s, 'difftime')", "is(%s)",
    "{setClass('S', representation(t = 'hms')); new('S', t = %s)@t}",
    "{setGeneric('g', function(z) standardGeneric('g')); setMethod('g', 'difftime', function(z) 'dt'); g(%s)}"
  )), hms_code()),
  as_list = function() sprintf("as.list(%s)", hms_code()),
  c_three = function() sprintf("c(%s, %s, %s)", hms_code(), any_code(), hms_code()),
  rep = function() sprintf("rep(%s, %s)", hms_code(), pick(c(
    "2", "times = 3", "each = 2", "length.out = 5", "0", "times = c(1, 2)", "NA"
  ))),
  rev_sort = function() sprintf("%s(%s)", pick(c("rev", "sort", "unique", "order", "rank")), hms_code()),
  subset = function() sprintf("%s[%s]", hms_code(), index_code()),
  subset2 = function() sprintf("%s[[%s]]", hms_code(), index_code()),
  assign = function() sprintf("{x <- %s; x[%s] <- %s; x}", hms_code(), index_code(), any_code()),
  assign2 = function() sprintf("{x <- %s; x[[%s]] <- %s; x}", hms_code(), index_code(), any_code()),
  units = function() sprintf("{x <- %s; units(x) <- %s; x}", hms_code(),
                             lit(pick(c("secs", "mins", "hours", "days", "weeks", "years", "x")))),
  seq_by = function() sprintf("seq(%s, by = hms(%s), length.out = %d)", hms_code(),
                              lit(round(runif(1L, -100, 100), 1)), sample(0:5, 1L)),
  seq_to = function() {
    from <- round(runif(1L, 0, 1000))
    by <- pick(c(1, 10, 60, 0.5, -1, 0))
    sprintf("seq(hms(%s), hms(%s), by = hms(%s))", lit(from), lit(from + sample(0:20, 1L) * by), lit(by))
  },
  seq_other = function() sprintf("seq(%s, %s)", hms_code(), pick(c(
    "length.out = 3", "by = 1", "to = hms(5), by = hms(-1e5)", "hms(10), length.out = 2", "by = hms(1e5), to = hms(3)"
  ))),
  arith = function() sprintf("%s %s %s", hms_code(), pick(c("+", "-", "*", "/", "%%", "^")), any_code()),
  arith_rev = function() sprintf("%s %s %s", any_code(), pick(c("+", "-", "*", "/")), hms_code()),
  compare = function() sprintf("%s %s %s", hms_code(), pick(c("<", "==", "!=", ">=")), any_code()),
  summary = function() sprintf("%s(%s)", pick(c("sum", "mean", "median", "range", "min", "max", "diff", "cumsum", "abs", "sign", "round", "floor")), hms_code()),
  numeric = function() sprintf("as.numeric(%s%s)", hms_code(), pick(c("", ", units = 'mins'", ", units = 'hours'"))),
  as_posix = function() sprintf("%s(%s%s)", pick(c("as.POSIXct", "as.POSIXlt")), hms_code(), pick(c("", ", tz = 'UTC'", ", origin = '1970-01-01'"))),
  as_difftime = function() sprintf("as.difftime(%s)", hms_code()),
  predicates = function() sprintf("%s(%s)", pick(c("is.na", "length", "names", "anyNA", "is.numeric", "is.double", "typeof", "mode", "class", "inherits")), hms_code()),
  names = function() sprintf("{x <- %s; names(x) <- letters[seq_along(x)]; x}", hms_code()),
  attrs = function() sprintf("attributes(%s)", hms_code()),
  df = function() sprintf("data.frame(x = %s)", hms_code()),
  df_print = function() sprintf("capture.output(print(data.frame(x = %s, y = 1)))", hms_code()),
  tibble = function() sprintf("capture.output(print(tibble(x = %s)))", hms_code()),
  tibble_color = function() sprintf(
    "{op <- options(cli.num_colors = 256L, crayon.enabled = TRUE); r <- capture.output(print(tibble(x = %s))); options(op); r}",
    hms_code()
  ),
  shaft = function() sprintf("format(pillar::pillar_shaft(%s), width = %d)", hms_code(), sample(c(4, 6, 8, 10, 14, 30), 1L)),
  vec_c = function() sprintf("vec_c(%s, %s)", hms_code(), any_code()),
  vec_cast = function() sprintf("vec_cast(%s, %s)", any_code(), hms_code()),
  vec_cast_to = function() sprintf("vec_cast(%s, %s)", hms_code(), pick(c(
    "numeric()", "integer()", "character()", "as.difftime(1, units = 'secs')", "as.POSIXct(1)", "logical()"
  ))),
  vec_ptype2 = function() sprintf("vec_ptype2(%s, %s)", hms_code(), any_code()),
  vec_misc = function() sprintf("%s(%s)", pick(c("vec_ptype_abbr", "vec_ptype_full", "vec_unique", "vec_size", "vec_ptype", "vec_proxy", "vec_restore")), hms_code()),
  vec_slice = function() sprintf("vec_slice(%s, %s)", hms_code(), pick(c("1", "c(2, 1)", "integer()", "NA_integer_", "2:3"))),
  vec_rep = function() sprintf("vec_rep(%s, %d)", hms_code(), sample(0:3, 1L)),
  deprecated = function() sprintf("%s(%s)", pick(c("as.hms", "is.hms")), any_code()),
  deprecated_config = function() sprintf(
    "{pkgconfig::set_config('hms::default_tz' = '%s'); tryCatch(as.hms(%s), finally = pkgconfig::set_config('hms::default_tz' = ''))}",
    pick(c("UTC", "Asia/Tokyo", "America/New_York")), time_code()
  ),
  deprecated_tz = function() sprintf("as.hms(%s, tz = 'UTC')", time_code()),
  type = function() sprintf("{x <- %s; list(is.double(x), is.numeric(x), is.integer(x))}", hms_code())
)

op_names <- names(ops)
weights <- rep(1, length(ops))
weights[op_names %in% c("parse_hms", "parse_hm", "as_hms", "hms", "c", "round", "format", "tibble")] <- 3

codes <- character(n)
labels <- character(n)
for (i in seq_len(n)) {
  k <- sample.int(length(ops), 1L, prob = weights)
  labels[i] <- op_names[[k]]
  codes[i] <- ops[[k]]()
}
names(codes) <- sprintf("%s_%d", labels, seq_len(n))

## evaluation ------------------------------------------------------------------

suppressMessages({
  if (lib == "hms") library(hms) else library(hmslite)
  library(vctrs)
  library(tibble)
})
options(cli.num_colors = 1L, crayon.enabled = FALSE, width = 80L, pillar.width = 80L)

strip <- function(x) gsub("\033\\[[0-9;]*m", "", x)

run <- function(code) {
  warns <- character()
  setTimeLimit(elapsed = 10, transient = TRUE)
  val <- withCallingHandlers(
    tryCatch(
      eval(parse(text = code), globalenv()),
      error = function(e) structure(strip(conditionMessage(e)), class = "FUZZ_ERROR")
    ),
    warning = function(w) {
      warns <<- c(warns, strip(conditionMessage(w)))
      invokeRestart("muffleWarning")
    },
    message = function(m) {
      warns <<- c(warns, paste0("MESSAGE: ", strip(conditionMessage(m))))
      invokeRestart("muffleMessage")
    }
  )
  setTimeLimit(elapsed = Inf)
  if (inherits(val, "FUZZ_ERROR")) {
    return(list(error = as.character(unclass(val)), warnings = warns))
  }
  list(
    class = class(val),
    print = tryCatch(capture.output(print(val)), error = function(e) paste("PRINT ERROR:", conditionMessage(e))),
    deparse = tryCatch(
      paste(deparse(val, control = c("keepNA", "keepInteger", "niceNames", "showAttributes", "digits17")), collapse = " "),
      error = function(e) "DEPARSE ERROR"
    ),
    warnings = warns
  )
}

res <- lapply(codes, run)
saveRDS(list(code = codes, result = res, lib = lib, seed = seed), out)
cat(lib, length(res), "expressions, seed", seed, "\n")
