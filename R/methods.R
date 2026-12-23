decompose_hms <- function(x) {
  scaled <- unclass(x)
  attr(scaled, "units") <- NULL
  scaled <- scaled * 1e6
  tics <- round(scaled)

  sign <- tics < 0 & !is.na(tics)
  hours <- trunc(tics / 3.6e9)
  minutes <- trunc(tics / 6e7)
  seconds <- trunc(tics / 1e6)

  out <- list(
    sign = sign,
    hours = abs(hours),
    minute_of_hour = abs(minutes - hours * 60),
    second_of_minute = abs(seconds - minutes * 60),
    tics = abs(tics - seconds * 1e6)
  )

  fake_zero <- out$tics == 0 & tics != scaled
  out$tics[fake_zero] <- 0.25

  out
}

two_digits <- function(x) {
  values <- unique(x)
  shown <- formatC(values, format = "f", digits = 0, width = 2, flag = "0")
  shown[match(x, values)]
}

tic_strings <- function(tics) {
  if (length(tics) == 0L) {
    return(character())
  }
  values <- unique(tics)
  secs <- values / 1e6
  shown <- format(secs, scientific = FALSE, digits = 7L)
  digits <- max(min(max(nchar(shown) - 2L), 6L), 0L)
  out <- sub("^0", "", formatC(secs, format = "f", digits = digits))
  out[match(tics, values)]
}

#' @exportS3Method NULL
as.character.hms <- function(x, ...) {
  if (class(x)[1] != "hms" && setdiff(class(x), "AsIs")[1] != "hms") {
    stop(
      sprintf("Can't convert `x` <%s> to <character>.", type_name(x)),
      call. = FALSE
    )
  }
  if (length(x) == 0L) {
    out <- logical()
    if (is.null(dim(x))) {
      names(out) <- names(x)
    } else {
      dim(out) <- dim(x)
    }
    return(out)
  }
  p <- decompose_hms(x)
  hours <- format(two_digits(p$hours), justify = "right")

  out <- paste0(
    c("", "-")[p$sign + 1L],
    hours,
    ":",
    two_digits(p$minute_of_hour),
    ":",
    two_digits(p$second_of_minute),
    tic_strings(p$tics)
  )
  out[is.na(x)] <- NA_character_
  if (is.null(dim(x))) {
    names(out) <- names(x)
  } else {
    dim(out) <- dim(x)
    dimnames(out) <- dimnames(x)
  }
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
  out <- NextMethod()
  attrs <- attributes(x)
  attrs[c("names", "dim", "dimnames")] <- NULL
  attributes(out) <- attrs
  out
}

#' @noRd
subassign_hms <- function(x, i, value) {
  if (missing(i)) {
    i <- TRUE
  }
  secs <- x
  attributes(secs) <- NULL
  secs <- as.numeric(secs)
  if (is.null(dim(x))) {
    names(secs) <- names(x)
  } else {
    dim(secs) <- dim(x)
  }
  if (is.null(value)) {
    stop(scalar_message(value, "x"), call. = FALSE)
  }
  if (identical(class(value), "numeric")) {
    attr(value, "units") <- NULL
  }
  value <- tryCatch(
    as_hms(value),
    error = function(e) {
      msg <- sub(
        "Can't convert `x`", "Can't convert `value`", conditionMessage(e),
        fixed = TRUE
      )
      if (!is.object(value)) {
        msg <- sub(
          "`x` must be a vector, not", "`value` must be a vector, not", msg,
          fixed = TRUE
        )
      }
      stop(msg, call. = FALSE)
    }
  )
  secs[i] <- value
  new_hms(secs)
}

#' @exportS3Method NULL
c.hms <- function(x, ...) {
  vctrs_args <- c(
    ".ptype", ".name_spec", ".name_repair", ".error_arg", ".error_call"
  )
  if (any(names(list(...)) %in% vctrs_args)) {
    return(getExportedValue("vctrs", "vec_c")(x, ...))
  }

  parts <- Filter(Negate(is.null), list(x, ...))
  outer <- names(parts)
  if (is.null(outer)) {
    outer <- rep("", length(parts))
  }
  if (class(x)[1] != "hms") {
    if (length(parts) > 1L) {
      stop(
        sprintf(
          "Can't combine `..1` <%s> and `%s` <%s>.",
          if (inherits(x, "AsIs")) typeof(x) else type_name(x),
          if (nzchar(outer[2])) outer[2] else "..2",
          type_name(parts[[2]])
        ),
        call. = FALSE
      )
    }
    parts[[1]] <- as_hms(x)
  }
  secs <- vector("list", length(parts))
  for (i in seq_along(parts)) {
    part <- parts[[i]]
    as_is <- inherits(part, "AsIs")
    if (class(part)[1] == "hms") {
      attributes(part) <- NULL
      new_hms(part)
      secs[[i]] <- part
    } else if (class(part)[1] == "difftime") {
      secs[[i]] <- as.numeric(as_hms(part))
    } else if (
      is.logical(part) && is.null(dim(part)) && all(is.na(part)) && (
        inherits(part, "vctrs_unspecified") ||
          (!is.object(part) && length(part) > 0L)
      )
    ) {
      secs[[i]] <- rep(NA_real_, length(part))
    } else {
      msg <- scalar_message(part, "x")
      if (!is.null(msg)) {
        stop(msg, call. = FALSE)
      }
      stop(
        sprintf(
          "Can't combine `..1` <time> and `%s` <%s>.",
          if (nzchar(outer[i])) outer[i] else paste0("..", i),
          if (as_is) typeof(part) else type_name(part)
        ),
        call. = FALSE
      )
    }
  }
  out <- as.numeric(unlist(secs))
  nms <- lapply(parts, names)
  combined <- NULL
  if (any(nzchar(outer)) || !all(vapply(nms, is.null, logical(1)))) {
    for (i in seq_along(parts)) {
      if (nzchar(outer[i]) && length(secs[[i]]) > 0L) {
        inner <- nms[[i]]
        if (length(secs[[i]]) > 1L || any(!is.na(inner) & nzchar(inner))) {
          stop(
            sprintf(
              "Can't merge the outer name `%s` with a %s.\n%s",
              outer[i],
              if (length(secs[[i]]) > 1L) {
                "vector of length > 1"
              } else {
                "named vector"
              },
              "Please supply a `.name_spec` specification."
            ),
            call. = FALSE
          )
        }
        nms[[i]] <- outer[i]
      }
      if (is.null(nms[[i]])) {
        nms[[i]] <- rep("", length(secs[[i]]))
      }
    }
    combined <- unlist(nms)
    combined[is.na(combined)] <- ""
  }

  if (length(parts) == 1L) {
    names(out) <- combined
    return(structure(
      out,
      class = c("hms", "difftime"),
      units = attr(parts[[1]], "units")
    ))
  }

  res <- new_hms(out)
  names(res) <- combined
  res
}

#' @exportS3Method NULL
rep.hms <- function(x, ...) {
  structure(rep(unclass(x), ...), class = oldClass(x), units = attr(x, "units"))
}

#' @exportS3Method NULL
as.list.hms <- function(x, ...) {
  lapply(
    unclass(x), structure,
    class = oldClass(x), units = attr(x, "units")
  )
}

#' @exportS3Method NULL
unique.hms <- function(x, incomparables = FALSE, ...) {
  attributes(x) <- NULL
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
  to <- as.numeric(as_hms(to))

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
