#' Convert to a time-of-day vector
#'
#' @param x An object to convert: a numeric vector of seconds, a character
#'   vector of the form `"HH:MM:SS"`, a `difftime`, a `POSIXt` vector, or a
#'   logical vector consisting of `NA` only.
#' @param tz Time zone used to extract the time of day from `POSIXt`
#'   input. The default uses the time zone of `x`.
#' @param ... Unused.
#' @return An object of class `hms`.
#' @examples
#' as_hms(3661)
#' as_hms("01:01:01")
#' as_hms(as.POSIXct("2026-12-14 13:26:00", tz = "UTC"))
#' @export
as_hms <- function(x, ...) {
  UseMethod("as_hms")
}

#' @rdname as_hms
#' @export
as_hms.default <- function(x, ...) {
  stop(
    sprintf("Can't convert <%s> to <hms>.", class(x)[1]),
    call. = FALSE
  )
}

#' @rdname as_hms
#' @export
as_hms.hms <- function(x, ...) {
  x
}

#' @rdname as_hms
#' @export
as_hms.numeric <- function(x, ...) {
  new_hms(x)
}

#' @rdname as_hms
#' @export
as_hms.logical <- function(x, ...) {
  if (!all(is.na(x))) {
    stop("Can't convert non-missing <logical> to <hms>.", call. = FALSE)
  }
  new_hms(as.numeric(x))
}

#' @rdname as_hms
#' @export
as_hms.difftime <- function(x, ...) {
  units(x) <- "secs"
  new_hms(as.numeric(x))
}

#' @rdname as_hms
#' @export
as_hms.character <- function(x, ...) {
  out <- parse_hms(x)
  lossy <- which(is.na(out) & !is.na(x))
  if (length(lossy) > 0L) {
    shown <- utils::head(lossy, 5L)
    more <- length(lossy) - length(shown)
    msg <- paste0(
      "Lossy cast from <character> to <hms> at position(s) ",
      paste(shown, collapse = ", "),
      if (more > 0L) paste0(", ... (and ", more, " more)") else ""
    )
    stop(msg, call. = FALSE)
  }
  out
}

#' @rdname as_hms
#' @export
as_hms.POSIXt <- function(x, tz = NULL, ...) {
  lt <- if (is.null(tz)) as.POSIXlt(x) else as.POSIXlt(x, tz = tz)
  hms(seconds = lt$sec, minutes = lt$min, hours = lt$hour)
}

#' @exportS3Method NULL
as.POSIXct.hms <- function(x, tz = "UTC", ...) {
  structure(
    as.numeric(x),
    tzone = tz,
    class = c("POSIXct", "POSIXt")
  )
}

#' @exportS3Method NULL
as.POSIXlt.hms <- function(x, tz = "UTC", ...) {
  as.POSIXlt(as.POSIXct(x, tz = "UTC"), tz = tz)
}
