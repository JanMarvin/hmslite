decompose_hms <- function(x) {
  scaled <- as.numeric(x) * 1e6
  tics <- round(scaled)
  ok <- !is.na(tics)
  magnitude <- abs(tics)

  fraction <- magnitude %% 1e6
  inexact <- ok & fraction == 0 & tics != scaled
  fraction[inexact] <- 0.25

  list(
    sign = ok & tics < 0,
    hours = magnitude %/% 3.6e9,
    minute_of_hour = magnitude %% 3.6e9 %/% 6e7,
    second_of_minute = magnitude %% 6e7 %/% 1e6,
    tics = fraction
  )
}

two_digits <- function(x) {
  formatC(x, format = "f", digits = 0, width = 2, flag = "0")
}

tic_strings <- function(tics) {
  if (length(tics) == 0L) {
    return(character())
  }
  secs <- tics / 1e6
  shown <- format(secs, scientific = FALSE, digits = 7L)
  digits <- max(min(max(nchar(shown) - 2L), 6L), 0L)
  out <- formatC(secs, format = "f", digits = digits)
  sub("^0", "", out)
}

#' @exportS3Method NULL
as.character.hms <- function(x, ...) {
  if (length(x) == 0L) {
    return(character())
  }
  p <- decompose_hms(x)
  hours <- format(two_digits(p$hours), justify = "right")

  out <- paste0(
    ifelse(p$sign, "-", ""),
    hours,
    ":",
    two_digits(p$minute_of_hour),
    ":",
    two_digits(p$second_of_minute),
    tic_strings(p$tics)
  )
  out[is.na(x)] <- NA_character_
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
  value <- tryCatch(
    as_hms(value),
    error = function(e) {
      msg <- sub("`x`", "`value`", conditionMessage(e), fixed = TRUE)
      stop(msg, call. = FALSE)
    }
  )
  secs[i] <- as.numeric(value)
  new_hms(secs)
}

#' @exportS3Method NULL
c.hms <- function(x, ...) {
  parts <- Filter(Negate(is.null), list(x, ...))
  secs <- vector("list", length(parts))
  for (i in seq_along(parts)) {
    part <- parts[[i]]
    if (inherits(part, "difftime") ||
          (is.logical(part) && all(is.na(part)))) {
      secs[[i]] <- as.numeric(as_hms(part))
    } else {
      stop(
        sprintf(
          "Can't combine `..1` <time> and `..%d` <%s>.",
          i, type_name(part)
        ),
        call. = FALSE
      )
    }
  }
  new_hms(as.numeric(unlist(secs)))
}

#' @exportS3Method NULL
rep.hms <- function(x, ...) {
  structure(
    rep(as.numeric(x), ...),
    class = c("hms", "difftime"),
    units = "secs"
  )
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
    return(new_hms(as.numeric(seq(from, to, ...))))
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
  new_hms(as.numeric(seq(from, to, by = by, ...)))
}

#' @noRd
set_units_hms <- function(x, value) {
  if (!identical(value, "secs")) {
    warning("hms always uses seconds as unit.", call. = FALSE)
  }
  x
}
