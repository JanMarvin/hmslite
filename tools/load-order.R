# Random sequences of loading and unloading hmslite, hms, vctrs and pillar.
# After each step every method has to belong to the right, loaded package.
#
#   Rscript tools/load-order.R [seed = 1] [steps = 300]

args <- commandArgs(TRUE)
set.seed(if (length(args) >= 1L) as.integer(args[[1]]) else 1L)
steps <- if (length(args) >= 2L) as.integer(args[[2]]) else 300L

packages <- c("hmslite", "hms", "vctrs", "pillar")
base_methods <- paste0(
  c("as.POSIXct", "as.POSIXlt", "as.character", "c", "format", "print", "seq",
    "unique", "[[", "[<-", "units<-"),
  ".hms"
)
vctrs_methods <- paste0(
  c("vec_ptype2", "vec_ptype2.difftime", "vec_cast", "vec_cast.difftime",
    "vec_cast.POSIXct", "vec_cast.POSIXlt", "vec_cast.character",
    "vec_cast.double", "vec_cast.integer", "vec_ptype_abbr", "vec_ptype_full"),
  ".hms"
)

owner <- function(methods, pkg) {
  table <- get(".__S3MethodsTable__.", envir = asNamespace(pkg))
  vapply(methods, function(name) {
    method <- get0(name, envir = table, inherits = FALSE)
    if (is.null(method)) return("none")
    ns <- topenv(environment(method))
    from <- environmentName(ns)
    current <- isNamespaceLoaded(from) && identical(ns, asNamespace(from))
    if (current) from else paste("stale", from)
  }, character(1))
}

invisible(capture.output(suppressMessages({
  setGeneric("s4_probe", function(x) standardGeneric("s4_probe"))
  setMethod("s4_probe", "difftime", function(x) "difftime")
})))
x <- structure(c(1, 62), units = "secs", class = c("hms", "difftime"))

done <- character()
failed <- FALSE
for (k in seq_len(steps)) {
  pkg <- sample(packages, 1L, prob = c(3, 3, 2, 1))
  unload <- isNamespaceLoaded(pkg)
  ok <- tryCatch({
    suppressMessages(if (unload) unloadNamespace(pkg) else loadNamespace(pkg))
    TRUE
  }, error = function(e) FALSE)
  # a package that others still import cannot be unloaded
  if (!ok) next
  done <- c(done, paste0(if (unload) "-" else "+", pkg))

  lite <- isNamespaceLoaded("hmslite")
  hms <- isNamespaceLoaded("hms")
  found <- owner(base_methods, "base")
  base_table <- get(".__S3MethodsTable__.", envir = asNamespace("base"))
  others <- setdiff(ls(base_table, pattern = "[.]hms$"), base_methods)
  found <- c(found, owner(others, "base"))
  if (isNamespaceLoaded("vctrs")) {
    found <- c(found, owner(vctrs_methods, "vctrs"))
  }
  if (isNamespaceLoaded("pillar")) {
    found <- c(found, owner("pillar_shaft.hms", "pillar"))
  }

  problems <- character()
  if (hms && any(found != "hms")) {
    problems <- c(problems, "hms is loaded, but not in charge")
  }
  if (lite && !hms && any(found != "hmslite")) {
    problems <- c(problems, "hmslite is loaded, but not in charge")
  }
  if (!lite && any(grepl("hmslite", found, fixed = TRUE))) {
    problems <- c(problems, "hmslite left methods behind")
  }
  events <- c(
    packageEvent("vctrs", "onLoad"), packageEvent("pillar", "onLoad"),
    packageEvent("hms", "onLoad"), packageEvent("hms", "onUnload")
  )
  for (event in events) {
    from <- vapply(
      getHook(event),
      function(h) environmentName(topenv(environment(h))), character(1)
    )
    if (sum(from == "hmslite") != lite) {
      problems <- c(problems, paste("wrong number of hooks for", event))
    }
  }
  if (lite || hms) {
    if (!identical(format(x), c("00:00:01", "00:01:02"))) {
      problems <- c(problems, "format() is wrong")
    }
    if (!identical(s4_probe(x), "difftime")) {
      problems <- c(problems, "S4 dispatch is wrong")
    }
  }
  if (length(problems) > 0L) {
    failed <- TRUE
    cat("after", tail(done, 6L), ":", paste(problems, collapse = "; "), "\n")
    print(table(found))
    break
  }
}
cat(length(done), "transitions,", if (failed) "failed" else "all fine", "\n")
if (failed) quit(status = 1L)
