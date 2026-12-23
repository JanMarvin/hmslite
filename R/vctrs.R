#' vctrs methods
#'
#' First-level methods for `vctrs::vec_ptype2()` and `vctrs::vec_cast()`.
#' They are exported, as in hms, so that other packages can add methods for
#' their own classes. They are not meant to be called directly.
#'
#' @param x,y,to Vectors.
#' @param ... Passed on to methods.
#' @param x_arg,y_arg Argument names used in error messages.
#' @return For `vec_ptype2.hms()` an empty `hms` vector, for `vec_cast.hms()`
#'   an `hms` vector.
#' @examples
#' vec_ptype2.hms(hms(1), hms(2))
#' vec_cast.hms(1, hms())
#' @keywords internal
#' @name hms-vctrs
#' @export vec_ptype2.hms
vec_ptype2.hms <- function(x, y, ..., x_arg = "", y_arg = "") {  # nolint
  UseMethod("vec_ptype2.hms", y)
}

#' @export
vec_ptype2.hms.hms <- function(x, y, ...) {
  new_hms()
}

#' @export
vec_ptype2.hms.difftime <- function(x, y, ...) {
  new_hms()
}

#' @export
vec_ptype2.hms.default <- function(x, y, ..., x_arg = "", y_arg = "") {
  default <- getExportedValue("vctrs", "vec_default_ptype2")
  default(x, y, ..., x_arg = x_arg, y_arg = y_arg)
}

#' @rdname hms-vctrs
#' @export vec_cast.hms
vec_cast.hms <- function(x, to, ...) {  # nolint
  UseMethod("vec_cast.hms")
}

#' @export
vec_cast.hms.hms <- function(x, to, ...) {
  x
}

#' @export
vec_cast.hms.difftime <- function(x, to, ...) {
  as_hms(x)
}

#' @export
vec_cast.hms.double <- function(x, to, ...) {
  new_hms(x)
}

#' @export
vec_cast.hms.integer <- function(x, to, ...) {
  new_hms(as.numeric(x))
}

#' @export
vec_cast.hms.character <- function(x, to, ...) {
  as_hms(x)
}

#' @export
vec_cast.hms.POSIXct <- function(x, to, ...) {
  as_hms(x)
}

#' @export
vec_cast.hms.POSIXlt <- function(x, to, ...) {
  as_hms(x)
}

#' @export
vec_cast.hms.default <- function(x, to, ...) {
  default <- getExportedValue("vctrs", "vec_default_cast")
  default(x, to, ...)
}

vctrs_methods <- function() {
  list(
    list("vec_ptype2", "hms", vec_ptype2.hms),
    list("vec_ptype2.difftime", "hms", function(x, y, ...) new_hms()),
    list("vec_cast", "hms", vec_cast.hms),
    list("vec_cast.difftime", "hms", function(x, to, ...) {
      class(x) <- "difftime"
      getExportedValue("vctrs", "vec_cast")(x, to, ...)
    }),
    list("vec_cast.POSIXct", "hms", function(x, to, ...) {
      attributes(x) <- NULL
      structure(as.numeric(x), tzone = "UTC", class = c("POSIXct", "POSIXt"))
    }),
    list("vec_cast.POSIXlt", "hms", function(x, to, ...) {
      as.POSIXlt(x, tz = "UTC")
    }),
    list("vec_cast.character", "hms", function(x, to, ...) {
      as.character(x)
    }),
    list("vec_cast.double", "hms", function(x, to, ...) {
      attrs <- attributes(x)
      attributes(x) <- attrs[names(attrs) %in% c("names", "dim", "dimnames")]
      x
    }),
    list("vec_cast.integer", "hms", function(x, to, ...) {
      as.integer(unclass(x))
    }),
    list("vec_ptype_abbr", "hms", function(x, ...) "time"),
    list("vec_ptype_full", "hms", function(x, ...) "time")
  )
}

lazy_methods <- function() {
  list(vctrs = vctrs_methods(), pillar = pillar_methods())
}

register_lazy <- function(pkg) {
  pkg_ns <- asNamespace(pkg)
  for (m in lazy_methods()[[pkg]]) {
    registerS3method(m[[1]], m[[2]], m[[3]], envir = pkg_ns)
  }

  invisible(NULL)
}
