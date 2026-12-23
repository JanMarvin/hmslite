deprecation_state <- new.env(parent = emptyenv())

#' @rdname as_hms
#' @param tz Time zone used by the deprecated `as.hms()` for `POSIXt` input. If
#'   not given, the pkgconfig setting `hms::default_tz` is used if there is one,
#'   otherwise the current time zone.
#' @export
as.hms <- function(x, ...) {
  if (is.null(deprecation_state$as_hms)) {
    deprecation_state$as_hms <- TRUE
    warning(
      paste0(
        "`as.hms()` was deprecated in hms 1.2.0.\n",
        bullet_symbols()[["info"]], " Please use `as_hms()` instead."
      ),
      call. = FALSE
    )
  }
  UseMethod("as.hms", x)
}

#' @rdname as_hms
#' @export
as.hms.default <- function(x, ...) {
  as_hms(x)
}

#' @rdname as_hms
#' @export
as.hms.POSIXt <- function(x, tz = "", ...) {
  if (missing(tz) && is_loaded("pkgconfig")) {
    tz <- getExportedValue("pkgconfig", "get_config")("hms::default_tz", "")
  }
  as_hms(as.POSIXlt(x, tz = tz))
}

#' @rdname as_hms
#' @export
as.hms.POSIXlt <- function(x, tz = "", ...) {
  if (missing(tz) && is_loaded("pkgconfig")) {
    tz <- getExportedValue("pkgconfig", "get_config")("hms::default_tz", "")
  }
  as_hms(as.POSIXlt(as.POSIXct(x), tz = tz))
}

#' @rdname hms
#' @export
is.hms <- function(x) {
  if (is.null(deprecation_state$is_hms)) {
    deprecation_state$is_hms <- TRUE
    warning(
      paste0(
        "`is.hms()` was deprecated in hms 1.2.0.\n",
        bullet_symbols()[["info"]], " Please use `is_hms()` instead."
      ),
      call. = FALSE
    )
  }
  is_hms(x)
}
