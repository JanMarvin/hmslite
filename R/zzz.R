hook_state <- new.env(parent = emptyenv())

is_loaded <- function(pkg) {
  isNamespaceLoaded(pkg)
}

is_installed <- function(pkg) {
  nzchar(system.file(package = pkg))
}

base_hms_methods <- function() {
  methods <- c(
    as.POSIXct = "as.POSIXct.hms",
    as.POSIXlt = "as.POSIXlt.hms",
    as.character = "as.character.hms",
    c = "c.hms",
    format = "format.hms",
    print = "print.hms",
    seq = "seq.hms",
    unique = "unique.hms",
    `[[` = "[[.hms",
    `[<-` = "subassign_hms",
    `units<-` = "set_units_hms"
  )
  # base R gained these difftime methods after R 3.5
  later <- c(rep = "rep.hms", as.list = "as.list.hms")
  in_base <- vapply(
    paste0(names(later), ".difftime"), exists, logical(1),
    envir = baseenv(), inherits = FALSE
  )
  c(methods, later[!in_base])
}

# hms is in charge once its methods are registered. While it is still loading
# (and may fail), or when it is about to be unloaded, hmslite has to provide
# them.
hms_in_charge <- function() {
  if (!is_loaded("hms")) {
    return(FALSE)
  }
  base_table <- get(".__S3MethodsTable__.", envir = asNamespace("base"))
  for (generic in names(base_hms_methods())) {
    method <- get0(paste0(generic, ".hms"), base_table, inherits = FALSE)
    if (
      is.function(method) &&
        environmentName(topenv(environment(method))) == "hms"
    ) {
      return(TRUE)
    }
  }
  FALSE
}

register_base <- function() {
  methods <- base_hms_methods()
  for (generic in names(methods)) {
    registerS3method(generic, "hms", methods[[generic]], envir = topenv())
  }
}

remove_methods <- function() {
  ns <- topenv()
  registered <- list(base = paste0(names(base_hms_methods()), ".hms"))
  for (pkg in names(lazy_methods())) {
    if (is_loaded(pkg)) {
      registered[[pkg]] <- vapply(
        lazy_methods()[[pkg]],
        function(m) paste(m[[1]], m[[2]], sep = "."),
        character(1)
      )
    }
  }

  for (pkg in names(registered)) {
    methods_table <- get(".__S3MethodsTable__.", envir = asNamespace(pkg))
    for (name in registered[[pkg]]) {
      method <- get0(name, envir = methods_table, inherits = FALSE)
      if (is.function(method) && identical(topenv(environment(method)), ns)) {
        rm(list = name, envir = methods_table)
      }
    }
  }
}

.onLoad <- function(libname, pkgname) {
  in_charge <- !hms_in_charge()
  if (in_charge) {
    register_base()
  }

  hook_state$hooks <- list()
  for (pkg in names(lazy_methods())) {
    if (in_charge && is_loaded(pkg)) {
      register_lazy(pkg)
    }
    event <- packageEvent(pkg, "onLoad")
    hook_state$hooks[[event]] <- local({
      hooked <- pkg
      function(...) {
        if (is_loaded("hmslite") && !hms_in_charge()) {
          register_lazy(hooked)
        }
      }
    })
    setHook(event, hook_state$hooks[[event]])
  }

  # methods that hms does not have itself would stay registered otherwise
  event <- packageEvent("hms", "onLoad")
  hook_state$hooks[[event]] <- function(...) {
    if (is_loaded("hmslite")) {
      remove_methods()
    }
  }
  setHook(event, hook_state$hooks[[event]])

  event <- packageEvent("hms", "onUnload")
  hook_state$hooks[[event]] <- function(...) {
    if (is_loaded("hmslite")) {
      register_base()
      for (pkg in names(lazy_methods())) {
        if (is_loaded(pkg)) {
          register_lazy(pkg)
        }
      }
    }
  }
  setHook(event, hook_state$hooks[[event]])
}

.onUnload <- function(libpath) {
  remove_methods()

  for (event in names(hook_state$hooks)) {
    mine <- hook_state$hooks[[event]]
    others <- Filter(function(h) !identical(h, mine), getHook(event))
    setHook(event, others, "replace")
  }
  hook_state$hooks <- list()

  invisible(NULL)
}
