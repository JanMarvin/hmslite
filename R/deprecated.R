deprecation_state <- new.env(parent = emptyenv())

#' @rdname as_hms
#' @export
as.hms <- function(x, ...) {
  if (is.null(deprecation_state$as_hms)) {
    deprecation_state$as_hms <- TRUE
    warning("`as.hms()` is deprecated, use `as_hms()`.", call. = FALSE)
  }
  as_hms(x, ...)
}

#' @rdname hms
#' @export
is.hms <- function(x) {
  if (is.null(deprecation_state$is_hms)) {
    deprecation_state$is_hms <- TRUE
    warning("`is.hms()` is deprecated, use `is_hms()`.", call. = FALSE)
  }
  is_hms(x)
}
