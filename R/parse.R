#' Parse text into time-of-day values
#'
#' `parse_hms()` expects `"HH:MM:SS"` with optional fractional seconds,
#' `parse_hm()` expects `"HH:MM"`. Input that does not match yields `NA`.
#'
#' @param x A character vector.
#' @return An object of class `hms`.
#' @examples
#' parse_hms("12:34:56.5")
#' parse_hm("12:34")
#' @export
parse_hms <- function(x) {
  parse_time(x, "%H:%M:%OS")
}

#' @rdname parse_hms
#' @export
parse_hm <- function(x) {
  parse_time(x, "%H:%M")
}

parse_time <- function(x, format) {
  if (length(x) == 0L) {
    return(hms())
  }

  x <- as.character(x)
  keys <- unique(x)
  parsed <- strptime(
    paste("1970-01-01", keys),
    format = paste("%Y-%m-%d", format),
    tz = "UTC"
  )

  new_hms(as.numeric(as.POSIXct(parsed))[match(x, keys)])
}
