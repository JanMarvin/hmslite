#' Convert to a time-of-day vector
#'
#' `as_hms()` converts numeric seconds, text, `difftime`, `POSIXt` and
#' all-`NA` logical vectors to class `hms`. `POSIXt` input is not converted
#' between time zones: the time of day is taken as printed.
#' `as.hms()` is a deprecated alias that additionally accepts `tz`, and
#' warns once per session.
#'
#' @param x An object to convert: a numeric vector of seconds, a character
#'   vector of the form `"HH:MM:SS"`, a `difftime`, a `POSIXt` vector, or a
#'   logical vector consisting of `NA` only.
#' @param ... Unused. Supplying arguments here is an error.
#' @return An object of class `hms`.
#' @examples
#' as_hms(3661)
#' as_hms("01:01:01")
#' as_hms(as.POSIXct("2026-12-14 13:26:00", tz = "UTC"))
#' @export
as_hms <- function(x, ...) {
  if (...length() > 0L) {
    dots <- as.list(substitute(list(...)))[-1L]
    shown <- vapply(
      seq_along(dots),
      function(i) {
        label <- paste(deparse(dots[[i]]), collapse = "")
        nm <- names(dots)[i]
        if (is.null(nm) || !nzchar(nm)) nm <- paste0("..", i)
        paste(nm, "=", label)
      },
      character(1)
    )
    symbols <- bullet_symbols()
    stop(
      "Arguments in `...` must be used.\n",
      symbols[["cross"]], " Problematic argument",
      if (length(shown) > 1L) "s",
      ":\n",
      paste0(symbols[["bullet"]], " ", shown, collapse = "\n"),
      "\n", symbols[["info"]], " Did you misspell an argument name?",
      call. = FALSE
    )
  }
  UseMethod("as_hms")
}

#' @rdname as_hms
#' @export
as_hms.default <- function(x, ...) {
  stop(
    sprintf("Can't convert `x` <%s> to <time>.", type_name(x)),
    call. = FALSE
  )
}

#' @rdname as_hms
#' @export
as_hms.NULL <- function(x, ...) {
  NULL
}

#' @rdname as_hms
#' @export
as_hms.hms <- function(x, ...) {
  x
}

#' @rdname as_hms
#' @export
as_hms.numeric <- function(x, ...) {
  if (is.double(x)) {
    return(new_hms(x))
  }
  new_hms(as.numeric(x))
}

#' @rdname as_hms
#' @export
as_hms.logical <- function(x, ...) {
  if (!all(is.na(x))) {
    stop("Can't convert `x` <logical> to <time>.", call. = FALSE)
  }
  structure(
    as.numeric(x),
    class = c("hms", "difftime"),
    units = "secs"
  )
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
as_hms.POSIXt <- function(x, ...) {
  lt <- as.POSIXlt(x)
  hms(seconds = lt$sec, minutes = lt$min, hours = lt$hour)
}

#' @exportS3Method NULL
as.POSIXct.hms <- function(x, ...) {
  structure(
    as.numeric(x),
    tzone = "UTC",
    class = c("POSIXct", "POSIXt")
  )
}

#' @exportS3Method NULL
as.POSIXlt.hms <- function(x, ...) {
  as.POSIXlt(as.POSIXct(x))
}

type_name <- function(x) {
  tz <- attr(x, "tzone")[1]
  if (is.null(tz) || is.na(tz) || !nzchar(tz)) {
    tz <- "local"
  }

  if (inherits(x, "hms")) {
    "time"
  } else if (inherits(x, "difftime")) {
    paste0("duration<", attr(x, "units"), ">")
  } else if (inherits(x, "Date")) {
    "date"
  } else if (inherits(x, "POSIXct")) {
    paste0("datetime<", tz, ">")
  } else if (inherits(x, "POSIXlt")) {
    paste0("POSIXlt<", tz, ">")
  } else if (length(dim(x)) > 1L) {
    base <- if (is.double(x)) "double" else typeof(x)
    paste0(base, "[", paste(c("", dim(x)[-1L]), collapse = ","), "]")
  } else if (is.factor(x)) {
    sub("<>", "", paste0("factor<", factor_hash(x), ">"), fixed = TRUE)
  } else if (is.double(x)) {
    "double"
  } else {
    typeof(x)
  }
}

factor_hash <- function(x) {
  if (!is_installed("rlang")) {
    return("")
  }
  hash <- getExportedValue("rlang", "hash")
  substr(hash(levels(x)), 1L, 5L)
}
