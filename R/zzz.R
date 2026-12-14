is_loaded <- function(pkg) {
  isNamespaceLoaded(pkg)
}

is_installed <- function(pkg) {
  nzchar(system.file(package = pkg))
}

base_hms_methods <- function() {
  c(
    as.POSIXct = "as.POSIXct.hms",
    as.POSIXlt = "as.POSIXlt.hms",
    as.character = "as.character.hms",
    c = "c.hms",
    format = "format.hms",
    print = "print.hms",
    rep = "rep.hms",
    seq = "seq.hms",
    unique = "unique.hms",
    `[[` = "[[.hms",
    `[<-` = "subassign_hms",
    `units<-` = "set_units_hms"
  )
}

.onLoad <- function(libname, pkgname) {
  if (!is_loaded("hms")) {
    methods <- base_hms_methods()
    for (generic in names(methods)) {
      registerS3method(
        generic, "hms", methods[[generic]], envir = asNamespace(pkgname)
      )
    }
  }

  for (pkg in names(lazy_methods())) {
    if (is_loaded(pkg)) {
      register_lazy(pkg)
    }
    setHook(
      packageEvent(pkg, "onLoad"),
      local({
        hooked <- pkg
        function(...) {
          if (is_loaded("hmslite")) {
            register_lazy(hooked)
          }
        }
      })
    )
  }
}

.onUnload <- function(libpath) {
  ns <- topenv()

  base_table <- get(".__S3MethodsTable__.", envir = asNamespace("base"))
  for (generic in names(base_hms_methods())) {
    name <- paste0(generic, ".hms")
    if (exists(name, envir = base_table, inherits = FALSE)) {
      method <- get(name, envir = base_table)
      if (identical(topenv(environment(method)), ns)) {
        rm(list = name, envir = base_table)
      }
    }
  }

  for (pkg in names(lazy_methods())) {
    if (!is_loaded(pkg)) {
      next
    }
    pkg_table <- get(".__S3MethodsTable__.", envir = asNamespace(pkg))
    for (m in lazy_methods()[[pkg]]) {
      name <- paste(m[[1]], m[[2]], sep = ".")
      if (exists(name, envir = pkg_table, inherits = FALSE)) {
        method <- get(name, envir = pkg_table)
        if (identical(topenv(environment(method)), ns)) {
          rm(list = name, envir = pkg_table)
        }
      }
    }
  }

  invisible(NULL)
}
