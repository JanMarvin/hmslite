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
  if (!isNamespaceLoaded("hms")) {
    methods <- base_hms_methods()
    for (generic in names(methods)) {
      registerS3method(
        generic, "hms", methods[[generic]], envir = asNamespace(pkgname)
      )
    }
  }

  if (isNamespaceLoaded("vctrs")) {
    register_vctrs()
  }
  setHook(
    packageEvent("vctrs", "onLoad"),
    function(...) {
      if (isNamespaceLoaded("hmslite")) {
        register_vctrs()
      }
    }
  )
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

  if (isNamespaceLoaded("vctrs")) {
    vctrs_table <- get(".__S3MethodsTable__.", envir = asNamespace("vctrs"))
    for (m in vctrs_methods()) {
      name <- paste(m[[1]], m[[2]], sep = ".")
      if (exists(name, envir = vctrs_table, inherits = FALSE)) {
        method <- get(name, envir = vctrs_table)
        if (identical(topenv(environment(method)), ns)) {
          rm(list = name, envir = vctrs_table)
        }
      }
    }
  }

  invisible(NULL)
}
