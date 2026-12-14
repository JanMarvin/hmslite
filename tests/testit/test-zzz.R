with_mock <- function(name, fun, expr) {
  ns <- asNamespace("hmslite")
  old <- get(name, envir = ns)
  unlockBinding(name, ns)
  assign(name, fun, envir = ns)
  on.exit({
    assign(name, old, envir = ns)
    lockBinding(name, ns)
  })
  expr
}

base_table <- get(".__S3MethodsTable__.", envir = asNamespace("base"))
registered <- function(name, table = base_table) {
  exists(name, envir = table, inherits = FALSE)
}

if (!is_loaded("hms")) {
  owned <- vapply(
    paste0(names(base_hms_methods()), ".hms"),
    function(name) {
      registered(name) &&
        identical(
          topenv(environment(get(name, envir = base_table))),
          asNamespace("hmslite")
        )
    },
    logical(1)
  )
  assert("methods are registered while hms is not loaded", all(owned))

  .onUnload()
  gone_format <- !registered("format.hms")
  gone_assign <- !registered("[<-.hms")
  .onLoad("", "hmslite")
  back <- registered("format.hms")

  foreign <- function(x, ...) "foreign"
  environment(foreign) <- globalenv()
  registerS3method("format", "hms", foreign)
  .onUnload()
  kept <- identical(get("format.hms", envir = base_table), foreign)
  rm(list = "format.hms", envir = base_table)
  .onLoad("", "hmslite")
  assert(
    ".onUnload removes only methods registered by hmslite",
    isTRUE(gone_format), isTRUE(gone_assign), isTRUE(back), isTRUE(kept)
  )

  if (is_installed("vctrs")) {
    vctrs_table <- get(".__S3MethodsTable__.", envir = asNamespace("vctrs"))
    present <- registered("vec_cast.hms", vctrs_table)
    load_event <- packageEvent("vctrs", "onLoad")
    hooks <- getHook(load_event)
    .onUnload()
    hook_removed <- length(getHook(load_event)) == length(hooks) - 1L
    removed <- !registered("vec_cast.hms", vctrs_table) &&
      !registered("vec_ptype_abbr.hms", vctrs_table)
    for (hook in hooks) {
      hook()
    }
    hooked <- registered("vec_cast.hms", vctrs_table)
    .onLoad("", "hmslite")
    assert(
      "vctrs methods are removed on unload and restored by the load hook",
      isTRUE(present), isTRUE(removed), isTRUE(hooked)
    )
    assert("the load hook is removed on unload", isTRUE(hook_removed))

    .onUnload()
    with_mock("is_loaded", function(pkg) pkg == "hms", {
      .onLoad("", "hmslite")
      skipped <- is.null(register_lazy("vctrs"))
    })
    none <- !registered("format.hms") &&
      !registered("vec_cast.hms", vctrs_table)
    .onUnload()
    .onLoad("", "hmslite")
    assert(
      "nothing is registered when hms is already loaded",
      isTRUE(skipped), isTRUE(none)
    )
  }

  .onUnload()
  with_mock("is_loaded", function(pkg) FALSE, {
    unloaded <- is.null(.onUnload())
  })
  .onLoad("", "hmslite")
  assert("unloading skips packages that are not loaded", isTRUE(unloaded))
}
