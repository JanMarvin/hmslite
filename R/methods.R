#' @exportS3Method NULL
as.character.hms <- function(x, ...) {
  tics <- round(as.numeric(x) * 1e6)
  ok <- !is.na(tics)
  neg <- tics[ok] < 0
  tics <- abs(tics[ok])

  hrs <- tics %/% 3.6e9
  rest <- tics %% 3.6e9
  mins <- rest %/% 6e7
  rest <- rest %% 6e7
  secs <- rest %/% 1e6
  frac <- rest %% 1e6

  ndigits <- rep(6L, length(frac))
  for (k in 1:6) {
    ndigits[frac %% 10^k == 0] <- 6L - k
  }
  ndigits <- if (length(frac) > 0L) max(ndigits) else 0L

  fstr <- ""
  if (ndigits > 0L) {
    fstr <- paste0(
      ".",
      substr(
        formatC(frac, format = "f", digits = 0, width = 6, flag = "0"),
        1L,
        ndigits
      )
    )
  }

  out <- rep(NA_character_, length(ok))
  out[ok] <- paste0(
    ifelse(neg, "-", ""),
    formatC(hrs, format = "f", digits = 0, width = 2, flag = "0"),
    ":",
    formatC(mins, format = "f", digits = 0, width = 2, flag = "0"),
    ":",
    formatC(secs, format = "f", digits = 0, width = 2, flag = "0"),
    fstr
  )
  out
}

#' @exportS3Method NULL
format.hms <- function(x, ...) {
  if (length(x) == 0L) {
    return("hms()")
  }
  format(as.character(x), justify = "right")
}

#' @exportS3Method NULL
print.hms <- function(x, ...) {
  cat(format(x), sep = "\n")
  invisible(x)
}

#' @exportS3Method NULL
`[[.hms` <- function(x, ...) {
  new_hms(NextMethod())
}

#' @noRd
subassign_hms <- function(x, i, value) {
  if (missing(i)) {
    i <- TRUE
  }
  secs <- as.numeric(x)
  secs[i] <- as.numeric(as_hms(value))
  new_hms(secs)
}

#' @exportS3Method NULL
c.hms <- function(x, ...) {
  parts <- lapply(list(x, ...), function(p) as.numeric(as_hms(p)))
  new_hms(unlist(parts))
}

#' @exportS3Method NULL
rep.hms <- function(x, ...) {
  new_hms(rep(as.numeric(x), ...))
}

#' @exportS3Method NULL
unique.hms <- function(x, incomparables = FALSE, ...) {
  new_hms(unique(as.numeric(x), incomparables = incomparables, ...))
}

#' @exportS3Method NULL
seq.hms <- function(from = hms(1), to = hms(1), by = NULL, ...) {
  if (!is_hms(to)) {
    stop(
      sprintf(
        "`to` isn't of class `hms` (current class: `%s`).",
        class(to)[1]
      ),
      call. = FALSE
    )
  }

  from <- as.numeric(as_hms(from))
  to <- as.numeric(to)

  if (is.null(by)) {
    return(new_hms(seq(from, to, ...)))
  }

  if (!inherits(by, "difftime")) {
    stop(
      sprintf(
        "`by` isn't of class `hms` or `difftime` (current class: `%s`).",
        class(by)[1]
      ),
      call. = FALSE
    )
  }

  by <- as.numeric(as_hms(by))
  new_hms(seq(from, to, by = by, ...))
}

#' @noRd
set_units_hms <- function(x, value) {
  if (!identical(value, "secs")) {
    warning("hmslite always uses seconds as unit.", call. = FALSE)
  }
  x
}
