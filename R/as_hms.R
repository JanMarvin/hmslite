#' Convert to a time-of-day vector
#'
#' `as_hms()` converts numeric seconds, text, `difftime`, `POSIXt` and
#' all-`NA` logical vectors to class `hms`. As in hms, classes that extend one
#' of these are an error. `POSIXt` input is not converted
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
  dots <- list()
  if (...length() > 0L) {
    dots <- as.list(substitute(list(...)))[-1L]
    given <- vapply(
      seq_along(dots),
      function(i) !identical(dots[[i]], quote(expr = )),
      logical(1)
    )
    dots <- dots[given]
  }
  if (length(dots) > 0L) {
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
  force(x)
  UseMethod("as_hms")
}

#' @rdname as_hms
#' @export
as_hms.default <- function(x, ...) {
  if (inherits(x, "vctrs_unspecified")) {
    return(structure(
      rep(NA_real_, length(x)),
      class = c("hms", "difftime"),
      units = "secs"
    ))
  }
  msg <- scalar_message(x, "x")
  if (!is.null(msg)) {
    stop(msg, call. = FALSE)
  }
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
as_hms.AsIs <- function(x, ...) {
  oldClass(x) <- setdiff(oldClass(x), "AsIs")
  as_hms(x)
}

#' @rdname as_hms
#' @export
as_hms.hms <- function(x, ...) {
  if (class(x)[1] != "hms") {
    return(as_hms.default(x))
  }
  x
}

#' @rdname as_hms
#' @export
as_hms.numeric <- function(x, ...) {
  if (is.object(x)) {
    return(as_hms.default(x))
  }
  if (is.double(x)) {
    return(new_hms(x))
  }
  new_hms(as.numeric(x))
}

#' @rdname as_hms
#' @export
as_hms.logical <- function(x, ...) {
  if (is.object(x)) {
    return(as_hms.default(x))
  }
  if (length(x) == 0L || !is.null(dim(x)) || !all(is.na(x))) {
    stop(
      sprintf("Can't convert `x` <%s> to <time>.", type_name(x)),
      call. = FALSE
    )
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
  if (class(x)[1] != "difftime") {
    return(as_hms.default(x))
  }
  units(x) <- "secs"
  attributes(x) <- NULL
  new_hms(as.numeric(x))
}

#' @rdname as_hms
#' @export
as_hms.character <- function(x, ...) {
  if (is.object(x)) {
    return(as_hms.default(x))
  }
  out <- parse_hms(x)
  lossy <- which(is.na(out) & !is.na(x))
  if (length(lossy) > 0L) {
    shown <- lossy[seq_len(min(length(lossy), 5L))]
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
  if (!(class(x)[1] %in% c("POSIXct", "POSIXlt"))) {
    return(as_hms.default(x))
  }
  lt <- as.POSIXlt(x)
  hms(seconds = lt$sec, minutes = lt$min, hours = lt$hour)
}

#' @exportS3Method NULL
as.POSIXct.hms <- function(x, ...) {
  if (class(x)[1] != "hms" && setdiff(class(x), "AsIs")[1] != "hms") {
    stop(
      sprintf("Can't convert `x` <%s> to <datetime<local>>.", type_name(x)),
      call. = FALSE
    )
  }
  attributes(x) <- NULL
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
  shape <- if (length(dim(x)) == 1L) {
    "[1d]"
  } else if (length(dim(x)) > 1L) {
    paste0("[,", paste(dim(x)[-1L], collapse = ","), "]")
  }

  if (!is.object(x)) {
    return(paste0(typeof(x), shape))
  }
  switch(
    class(x)[1],
    hms = "time",
    difftime = paste0("duration<", attr(x, "units"), ">"),
    Date = "date",
    POSIXct = paste0("datetime<", tz, ">"),
    POSIXlt = paste0("POSIXlt<", tz, ">"),
    factor = ,
    ordered = {
      hash <- factor_hash(x)
      paste0(class(x)[1], if (!is.na(hash)) paste0("<", hash, ">"), shape)
    },
    AsIs = paste0("I<", typeof(x), shape, ">"),
    integer64 = ,
    table = paste0(class(x)[1], shape),
    vctrs_unspecified = typeof(x),
    class(x)[1]
  )
}

factor_hash <- function(x) {
  if (length(levels(x)) == 0L) {
    return("")
  }
  if (!is_installed("rlang")) {
    return(NA_character_)
  }
  tryCatch(
    substr(getExportedValue("rlang", "hash")(levels(x)), 1L, 5L),
    error = function(e) NA_character_
  )
}
