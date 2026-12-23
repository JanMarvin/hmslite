#' Round, truncate, floor and ceiling time-of-day values
#'
#' `round_hms()`, `trunc_hms()`, `floor_hms()` and `ceiling_hms()` round
#' time-of-day values to a unit given in seconds or as a number of digits.
#'
#' @details
#' Exactly one of `secs` and `digits` must be given. `digits` counts
#' decimal places of seconds for non-negative values, `-1` is tens of
#' seconds, `-2` minutes, `-3` ten minutes, `-4` hours, `-5` ten hours and
#' so on.
#'
#' @param x An object of class `hms`.
#' @param secs Size of the unit to round to, in seconds.
#' @param digits Number of digits, see Details.
#' @return `x` with the rounded values; attributes other than names are kept.
#' @examples
#' round_hms(hms(3671.4), digits = -1)
#' trunc_hms(hms(3671.4), secs = 60)
#' @export
round_hms <- function(x, secs = NULL, digits = NULL) {
  secs <- digits_to_secs(secs, digits)
  if (is.data.frame(x)) {
    stop("`x` must be a vector, not a data frame.", call. = FALSE)
  }
  attrs <- attributes(x)
  if (identical(attrs$class, c("hms", "difftime"))) {
    attributes(x) <- NULL
  }
  out <- round(as.numeric(x) / secs) * secs
  attrs[c("names", "dim", "dimnames")] <- NULL
  attributes(out) <- attrs
  out
}

#' @rdname round_hms
#' @export
trunc_hms <- function(x, secs = NULL, digits = NULL) {
  secs <- digits_to_secs(secs, digits)
  if (is.data.frame(x)) {
    stop("`x` must be a vector, not a data frame.", call. = FALSE)
  }
  attrs <- attributes(x)
  if (identical(attrs$class, c("hms", "difftime"))) {
    attributes(x) <- NULL
  }
  out <- trunc(as.numeric(x) / secs) * secs
  attrs[c("names", "dim", "dimnames")] <- NULL
  attributes(out) <- attrs
  out
}

#' @rdname round_hms
#' @export
ceiling_hms <- function(x, secs = NULL, digits = NULL) {
  secs <- digits_to_secs(secs, digits)
  if (is.data.frame(x)) {
    stop("`x` must be a vector, not a data frame.", call. = FALSE)
  }
  attrs <- attributes(x)
  if (identical(attrs$class, c("hms", "difftime"))) {
    attributes(x) <- NULL
  }
  out <- ceiling(as.numeric(x) / secs) * secs
  attrs[c("names", "dim", "dimnames")] <- NULL
  attributes(out) <- attrs
  out
}

#' @rdname round_hms
#' @export
floor_hms <- function(x, secs = NULL, digits = NULL) {
  secs <- digits_to_secs(secs, digits)
  if (is.data.frame(x)) {
    stop("`x` must be a vector, not a data frame.", call. = FALSE)
  }
  attrs <- attributes(x)
  if (identical(attrs$class, c("hms", "difftime"))) {
    attributes(x) <- NULL
  }
  out <- floor(as.numeric(x) / secs) * secs
  attrs[c("names", "dim", "dimnames")] <- NULL
  attributes(out) <- attrs
  out
}

digits_to_secs <- function(secs, digits) {
  if (is.null(secs) == is.null(digits)) {
    stop("Exactly one of `secs` or `digits` is required.", call. = FALSE)
  }

  if (!is.null(secs)) {
    return(secs)
  }

  if (!is.numeric(digits) || inherits(digits, "integer64") ||
        length(digits) != 1L || is.na(digits) || digits != round(digits)) {
    stop("`digits` must be a whole number", call. = FALSE)
  }

  if (digits >= -1) {
    10^-digits
  } else if (digits == -2) {
    60
  } else if (digits == -3) {
    600
  } else {
    3600 * 10^(-digits - 4)
  }
}
