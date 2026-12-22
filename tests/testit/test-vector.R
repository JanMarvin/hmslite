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
  grepl("`x` must be a vector, not `NULL`.", err(x[1] <- NULL), fixed = TRUE)
)

x <- hms(c(1.5, 62))
names(x) <- c("a", "b")
y <- hms(c(5, 6))
assigned <- x
assigned[1] <- y[1]
extended <- x
extended["q"] <- y[1]
assert(
  "names are kept where hms keeps them",
  identical(names(format(x)), c("a", "b")),
  identical(names(as.character(x)), c("a", "b")),
  identical(names(assigned), c("a", "b")),
  identical(names(extended), c("a", "b", "q")),
  identical(names(-x), c("a", "b")),
  identical(names(c(x, y)), c("a", "b", "", "")),
  identical(names(c(y, x)), c("", "", "a", "b")),
  identical(names(c(x, NA)), c("a", "b", "")),
  is.null(names(c(y, y))),
  is.null(names(round_hms(x, 1)))
)

assert(
  "c() with a single part keeps names, class and units in hms order",
  identical(names(attributes(c(x))), c("names", "class", "units")),
  identical(names(attributes(c(y, NULL))), c("class", "units")),
  identical(names(attributes(c(y, y))), c("units", "class"))
)

z <- y
attr(z, "extra") <- "e"
assert(
  "rounding and [[ keep other attributes",
  identical(attr(round_hms(z, 1), "extra"), "e"),
  identical(attr(floor_hms(z, 1), "extra"), "e"),
  identical(attr(z[[1]], "extra"), "e"),
  is.null(attr(z[1], "extra")),
  identical(round_hms(1.4, 1), 1),
  identical(class(round_hms(as.difftime(1.4, units = "mins"), 1)), "difftime")
)

assert(
  "c() uses argument names",
  identical(names(c(hms(1), b = hms(2))), c("", "b")),
  identical(names(c(hms(1), b = NA)), c("", "b")),
  identical(names(c(hms(1), b = hms())), ""),
  grepl("`a` with a vector of length > 1", err(c(hms(1), a = hms(1:2))),
        fixed = TRUE),
  grepl("`a` with a named vector", err(c(hms(1), a = x[1])), fixed = TRUE),
  grepl("`..1` <time> and `b` <double>", err(c(hms(1), b = 3)), fixed = TRUE)
)

mins <- structure(1, units = "mins", class = c("hms", "difftime"))
assert(
  "c() checks its input",
  identical(attr(c(mins), "units"), "mins"),
  grepl("<logical>", err(c(hms(1), logical())), fixed = TRUE),
  grepl("<logical>", err(c(hms(1), c(NA, TRUE))), fixed = TRUE),
  grepl("<logical[,1]>", err(c(hms(1), matrix(NA))), fixed = TRUE),
  grepl("<double>", err(c(hms(1), I(hms(2)))), fixed = TRUE),
  grepl("not a primitive function", err(c(hms(1), sum)), fixed = TRUE),
  identical(as.numeric(c(I(hms(1)))), 1),
  grepl("`..1` <double> and `..2` <time>", err(c(I(hms(1)), hms(2))),
        fixed = TRUE)
)

if (is_installed("vctrs")) {
  assert(
    "c() leaves vctrs arguments to vctrs",
    identical(c(hms(1), .ptype = hms()), c(hms(1))),
    identical(c(hms(1), hms(2), .ptype = double()), c(1, 2))
  )
}

arr <- hms(1:2)
dim(arr) <- c(1, 2)
dimnames(arr) <- list("r", c("p", "q"))
empty <- hms()
dim(empty) <- c(0, 2)
assert(
  "as.character() and format() keep dimensions",
  identical(dim(as.character(arr)), 1:2),
  identical(dimnames(format(arr)), list("r", c("p", "q"))),
  identical(dim(as.character(empty)), c(0L, 2L)),
  grepl("type <double[,2]>", err(arr[1] <- 1), fixed = TRUE)
)

named <- hms()
names(named) <- character()
blank <- hms(1)
names(blank) <- ""
assert(
  "empty names are kept",
  identical(names(as.character(named)), character()),
  identical(names(c(hms(1), blank)), c("", "")),
  identical(names(c(hms(1), b = blank)), c("", "b"))
)

x <- hms(1:2)
assert(
  "assigning a function is an error",
  grepl("`value` must be a vector, not a primitive", err(x[1] <- sum),
        fixed = TRUE)
)
x[1] <- -hms(3)
assert("a negated value can be assigned", identical(x, hms(c(-3, 2))))

nx <- hms(1:2)
names(nx) <- c("a", "b")
assert(
  "rep() and as.list() methods keep class, units and names",
  identical(rep.hms(nx, 2), rep(nx, 2)),
  identical(names(rep.hms(nx, 2)), c("a", "b", "a", "b")),
  identical(as.list.hms(hms(1:2)), as.list(hms(1:2))),
  identical(as.list(hms(1:2)), list(hms(1), hms(2)))
)
