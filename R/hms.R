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
  n_given <- sum(!c(
    is.null(seconds), is.null(minutes), is.null(hours), is.null(days)
  ))
  leading <- switch(
    n_given + 1L,
    list(),
    list(seconds),
    list(seconds, minutes),
    list(seconds, minutes, hours),
    list(seconds, minutes, hours, days)
  )
  lens <- lengths(leading)
  if (
    n_given > 0L &&
      all(lens > 0L & (lens == 1L | lens == max(lens))) &&
      all(vapply(leading, is.numeric, logical(1))) &&
      !any(vapply(leading, is.object, logical(1)))
  ) {
    secs <- as.numeric(seconds) * 1
    if (n_given > 1L) {
      secs <- secs + as.numeric(minutes) * 60
    }
    if (n_given > 2L) {
      secs <- secs + as.numeric(hours) * 3600
    }
    if (n_given > 3L) {
      secs <- secs + as.numeric(days) * 86400
    }
    return(new_hms(secs))
  }

  args <- list(
    seconds = seconds,
    minutes = minutes,
    hours = hours,
    days = days
  )
  given <- !vapply(args, is.null, logical(1))

  lens <- lengths(args[given])
  first <- which(lens != 1L)[1]
  if (!is.na(first)) {
    later <- seq_along(lens) > first & lens != 1L & lens != lens[[first]]
    if (any(later)) {
      bad <- which(later)[1]
      stop(
        sprintf(
          "Can't recycle `%s` (size %d) to match `%s` (size %d).",
          names(lens)[first], lens[[first]], names(lens)[bad], lens[[bad]]
        ),
        call. = FALSE
      )
    }
  }

  if (!any(lens == 0L)) {
    for (nm in names(args)[given]) {
      arg <- args[[nm]]
      if (!(is.numeric(arg) || all(is.na(arg)))) {
        stop("All arguments must be <numeric> or NA", call. = FALSE)
      }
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

  for (nm in names(args)[given]) {
    if (is.character(args[[nm]])) {
      stop("non-numeric argument to binary operator", call. = FALSE)
    }
  }

  n <- if (length(lens) == 0L) {
    0L
  } else if (any(lens == 0L)) {
    0L
  } else {
    max(lens)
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
  if (is.null(x)) {
    stop(null_message(), call. = FALSE)
  }
  if (!is.double(x) || is.object(x) || length(dim(x)) > 1L) {
    stop(
      sprintf(
        "`x` must be a vector with type <double>.\nInstead, it has type <%s>.",
        type_name(x)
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

bullet_symbols <- function() {
  unicode <- getOption("cli.unicode")
  if (is.null(unicode)) {
    unicode <- l10n_info()[["UTF-8"]]
  }
  if (isTRUE(unicode)) {
    c(info = "\u2139", cross = "\u2716", bullet = "\u2022")
  } else {
    c(info = "i", cross = "x", bullet = "*")
  }
}

null_message <- function() {
  paste0(
    "`x` must be a vector, not `NULL`.\n",
    bullet_symbols()[["info"]], " Read our FAQ about scalar types ",
    "(`?vctrs::faq_error_scalar_type`) to learn more."
  )
}
