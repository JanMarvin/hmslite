#' Construct a time-of-day vector
#'
#' `hms()` creates a vector of class `hms` from numeric components.
#' `new_hms()` wraps a double vector of seconds. Names are kept, any other
#' attribute is an error.
#' `is_hms()` tests for the class.
#'
#' All components are optional, but if several are given they must be
#' consecutive: `seconds`, then `minutes`, then `hours`, then `days`.
#' Components are recycled to a common length.
#'
#' @param seconds,minutes,hours,days Numeric components, or `NULL`.
#' @param x A double vector of seconds for `new_hms()`, any object for
#'   `is_hms()`.
#' @return An object of class `c("hms", "difftime")` with units `"secs"`.
#' @examples
#' hms(56, 34, 12)
#' hms(hours = 1:3)
#' @export
hms <- function(seconds = NULL, minutes = NULL, hours = NULL, days = NULL) {
  n_given <- sum(!c(
    is.null(seconds), is.null(minutes), is.null(hours), is.null(days)
  ))
  leading <- switch(
    n_given + 1L,
    list(),
    list(seconds),
    list(seconds, minutes),
    list(seconds, minutes, hours),
    list(seconds, minutes, hours, days)
  )
  lens <- lengths(leading)
  if (
    n_given > 0L &&
      all(lens > 0L & (lens == 1L | lens == max(lens))) &&
      all(vapply(leading, is.numeric, logical(1))) &&
      !any(vapply(leading, is.object, logical(1))) &&
      all(vapply(leading, function(v) is.null(dim(v)), logical(1)))
  ) {
    n <- max(lens)
    secs <- rep_len(as.numeric(seconds), n) * 1
    if (n_given > 1L) {
      secs <- secs + rep_len(as.numeric(minutes), n) * 60
    }
    if (n_given > 2L) {
      secs <- secs + rep_len(as.numeric(hours), n) * 3600
    }
    if (n_given > 3L) {
      secs <- secs + rep_len(as.numeric(days), n) * 86400
    }
    return(new_hms(secs))
  }

  args <- list(
    seconds = seconds,
    minutes = minutes,
    hours = hours,
    days = days
  )
  given <- !vapply(args, is.null, logical(1))

  lens <- vapply(args[given], NROW, integer(1))
  first <- which(lens != 1L)[1]
  bad <- which(seq_along(lens) > first & lens != 1L & lens != lens[first])[1]

  checked <- if (is.na(bad)) names(lens) else names(lens)[seq_len(bad)]
  for (nm in checked) {
    msg <- scalar_message(args[[nm]], nm)
    if (!is.null(msg)) {
      stop(msg, call. = FALSE)
    }
  }
  if (!is.na(bad)) {
    stop(
      sprintf(
        "Can't recycle `%s` (size %d) to match `%s` (size %d).",
        names(lens)[first], lens[[first]], names(lens)[bad], lens[[bad]]
      ),
      call. = FALSE
    )
  }

  if (!any(lens == 0L)) {
    for (nm in names(args)[given]) {
      arg <- args[[nm]]
      if (!(is.numeric(arg) || all(is.na(arg)))) {
        stop("All arguments must be <numeric> or NA", call. = FALSE)
      }
    }
  }

  if (any(diff(which(given)) != 1L)) {
    shown <- names(args)[given]
    joined <- if (length(shown) == 2L) {
      paste(shown, collapse = " and ")
    } else {
      paste0(
        paste(shown[-length(shown)], collapse = ", "),
        ", and ",
        shown[length(shown)]
      )
    }
    stop("Can't pass only ", joined, " to `hms()`.", call. = FALSE)
  }

  n <- if (length(lens) == 0L) {
    0L
  } else if (any(lens == 0L)) {
    0L
  } else {
    max(lens)
  }

  factors <- c(seconds = 1, minutes = 60, hours = 3600, days = 86400)
  parts <- list()
  for (nm in names(args)[given]) {
    arg <- args[[nm]]
    if (lens[[nm]] != n) {
      rows <- rep_len(1L, n)
      if (length(dim(arg)) == 2L) {
        arg <- arg[rows, , drop = FALSE]
      } else if (length(dim(arg)) > 2L) {
        arg <- array(rep(arg, each = n), c(n, dim(arg)[-1L]))
      } else {
        arg <- arg[rows]
      }
    }
    parts[[nm]] <- arg * factors[[nm]]
  }

  new_hms(as.numeric(Reduce(`+`, parts)))
}

#' @importFrom methods setOldClass
setOldClass(c("hms", "difftime"))

#' @rdname hms
#' @export
new_hms <- function(x = numeric()) {
  if (
    !is.double(x) ||
      !(is.null(attributes(x)) || identical(names(attributes(x)), "names"))
  ) {
    msg <- scalar_message(x, "x")
    if (!is.null(msg)) {
      stop(msg, call. = FALSE)
    }
    stop(
      sprintf(
        "`x` must be a vector with type <double>.\nInstead, it has type <%s>.",
        type_name(x)
      ),
      call. = FALSE
    )
  }
  structure(x, units = "secs", class = c("hms", "difftime"))
}

#' @rdname hms
#' @export
is_hms <- function(x) {
  inherits(x, "hms")
}

bullet_symbols <- function() {
  unicode <- getOption("cli.unicode")
  if (is.null(unicode)) {
    unicode <- l10n_info()[["UTF-8"]]
  }
  if (isTRUE(unicode)) {
    c(info = "\u2139", cross = "\u2716", bullet = "\u2022")
  } else {
    c(info = "i", cross = "x", bullet = "*")
  }
}

scalar_message <- function(x, arg) {
  symbols <- bullet_symbols()
  what <- switch(
    typeof(x),
    "NULL" = "`NULL`",
    builtin = ,
    special = "a primitive function",
    closure = "a function",
    symbol = "a symbol",
    language = "a call",
    environment = "an environment",
    expression = "an expression vector",
    pairlist = "a pairlist node"
  )
  s3_list <- is.list(x) && is.object(x) && !inherits(
    x,
    c("list", "AsIs", "data.frame", "POSIXlt", "numeric_version", "vctrs_vctr")
  )
  if (is.null(what) && !s3_list) {
    return(NULL)
  }
  if (is.object(x)) {
    what <- paste0("a <", class(x)[1], "> object")
  }

  paste0(
    "`", arg, "` must be a vector, not ", what, ".\n",
    if (s3_list) {
      paste0(
        symbols[["cross"]], " Detected incompatible scalar S3 list. ",
        "To be treated as a vector, the object must explicitly inherit from ",
        "<list> or should implement a `vec_proxy()` method. ",
        "Class: <", paste(class(x), collapse = "/"), ">.\n",
        symbols[["info"]], " If this object comes from a package, please ",
        "report this error to the package author.\n"
      )
    },
    symbols[["info"]], " Read our FAQ about ",
    if (s3_list) {
      "creating vector types (`?vctrs::howto_faq_fix_scalar_type_error`)"
    } else {
      "scalar types (`?vctrs::faq_error_scalar_type`)"
    },
    " to learn more."
  )
}
