#' Construct a time-of-day vector
#'
#' `hms()` creates a vector of class `hms` from numeric components.
#' `new_hms()` wraps a numeric vector of seconds without further checks.
#' `is_hms()` tests for the class.
#'
#' All components are optional, but if several are given they must be
#' consecutive: `seconds`, then `minutes`, then `hours`, then `days`.
#' Components are recycled to a common length.
#'
#' @param seconds,minutes,hours,days Numeric components, or `NULL`.
#' @param x A double vector of seconds for `new_hms()`, any object for
#'   `is_hms()`.
#' @return An object of class `c("hms", "difftime")` with units `"secs"`.
#' @examples
#' hms(56, 34, 12)
#' hms(hours = 1:3)
#' @export
hms <- function(seconds = NULL, minutes = NULL, hours = NULL, days = NULL) {
  args <- list(
    seconds = seconds,
    minutes = minutes,
    hours = hours,
    days = days
  )
  given <- !vapply(args, is.null, logical(1))

  for (nm in names(args)[given]) {
    arg <- args[[nm]]
    if (!(is.numeric(arg) || all(is.na(arg)))) {
      stop("All arguments must be <numeric> or NA", call. = FALSE)
    }
    if (is.character(arg)) {
      stop("non-numeric argument to binary operator", call. = FALSE)
    }
  }

  if (any(diff(which(given)) != 1L)) {
    shown <- names(args)[given]
    joined <- if (length(shown) == 2L) {
      paste(shown, collapse = " and ")
    } else {
      paste0(
        paste(shown[-length(shown)], collapse = ", "),
        ", and ",
        shown[length(shown)]
      )
    }
    stop("Can't pass only ", joined, " to `hms()`.", call. = FALSE)
  }

  lens <- lengths(args[given])
  nonone <- which(lens != 1L)
  n <- if (length(lens) == 0L) {
    0L
  } else if (length(nonone) == 0L) {
    1L
  } else {
    lens[[nonone[1]]]
  }
  bad <- nonone[lens[nonone] != n]
  if (length(bad) > 0L) {
    stop(
      sprintf(
        "Can't recycle `%s` (size %d) to match `%s` (size %d).",
        names(lens)[nonone[1]], n, names(lens)[bad[1]], lens[[bad[1]]]
      ),
      call. = FALSE
    )
  }

  factors <- c(seconds = 1, minutes = 60, hours = 3600, days = 86400)
  secs <- rep(0, n)
  for (nm in names(args)[given]) {
    secs <- secs + rep_len(as.numeric(args[[nm]]), n) * factors[[nm]]
  }

  new_hms(secs)
}

#' @rdname hms
#' @export
new_hms <- function(x = numeric()) {
  if (!is.double(x)) {
    stop(
      sprintf(
        "`x` must be a vector with type <double>.\nInstead, it has type <%s>.",
        typeof(x)
      ),
      call. = FALSE
    )
  }
  structure(x, units = "secs", class = c("hms", "difftime"))
}

#' @rdname hms
#' @export
is_hms <- function(x) {
  inherits(x, "hms")
}
