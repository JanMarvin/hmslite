base_table <- get(".__S3MethodsTable__.", envir = asNamespace("base"))

test_that("methods are registered while hms is not loaded", {
  skip_if(isNamespaceLoaded("hms"))

  for (name in paste0(names(hmslite:::base_hms_methods()), ".hms")) {
    expect_true(exists(name, envir = base_table, inherits = FALSE), info = name)
    method <- get(name, envir = base_table)
    expect_identical(topenv(environment(method)), asNamespace("hmslite"))
  }
})

test_that(".onUnload removes only methods registered by hmslite", {
  skip_if(isNamespaceLoaded("hms"))
  on.exit(hmslite:::.onLoad("", "hmslite"))

  hmslite:::.onUnload()
  expect_false(exists("format.hms", envir = base_table, inherits = FALSE))
  expect_false(exists("[<-.hms", envir = base_table, inherits = FALSE))

  hmslite:::.onLoad("", "hmslite")
  expect_true(exists("format.hms", envir = base_table, inherits = FALSE))

  foreign <- function(x, ...) "foreign"
  environment(foreign) <- globalenv()
  registerS3method("format", "hms", foreign)
  hmslite:::.onUnload()
  expect_identical(get("format.hms", envir = base_table), foreign)
})

test_that(".onUnload removes vctrs methods registered by hmslite", {
  skip_if_not_installed("vctrs")
  skip_if(isNamespaceLoaded("hms"))
  on.exit(hmslite:::.onLoad("", "hmslite"))

  vctrs_table <- get(".__S3MethodsTable__.", envir = asNamespace("vctrs"))
  expect_true(exists("vec_cast.hms", envir = vctrs_table, inherits = FALSE))

  hmslite:::.onUnload()
  expect_false(exists("vec_cast.hms", envir = vctrs_table, inherits = FALSE))
  expect_false(
    exists("vec_ptype_abbr.hms", envir = vctrs_table, inherits = FALSE)
  )
})

test_that("nothing is registered when hms is already loaded", {
  skip_if_not_installed("vctrs")
  skip_if(isNamespaceLoaded("hms"))
  on.exit(hmslite:::.onLoad("", "hmslite"))

  vctrs_table <- get(".__S3MethodsTable__.", envir = asNamespace("vctrs"))
  hmslite:::.onUnload()

  testthat::with_mocked_bindings(
    {
      hmslite:::.onLoad("", "hmslite")
      expect_null(hmslite:::register_lazy("vctrs"))
    },
    isNamespaceLoaded = function(name) name == "hms",
    .package = "base"
  )
  expect_false(exists("format.hms", envir = base_table, inherits = FALSE))
  expect_false(exists("vec_cast.hms", envir = vctrs_table, inherits = FALSE))
})

test_that("the vctrs load hook registers the vctrs methods", {
  skip_if_not_installed("vctrs")
  skip_if(isNamespaceLoaded("hms"))
  on.exit(hmslite:::.onLoad("", "hmslite"))

  vctrs_table <- get(".__S3MethodsTable__.", envir = asNamespace("vctrs"))
  hmslite:::.onUnload()
  expect_false(exists("vec_cast.hms", envir = vctrs_table, inherits = FALSE))

  for (hook in getHook(packageEvent("vctrs", "onLoad"))) {
    hook()
  }
  expect_true(exists("vec_cast.hms", envir = vctrs_table, inherits = FALSE))
})

test_that("unloading skips packages that are not loaded", {
  skip_if(isNamespaceLoaded("hms"))
  on.exit(hmslite:::.onLoad("", "hmslite"))

  testthat::with_mocked_bindings(
    expect_null(hmslite:::.onUnload()),
    isNamespaceLoaded = function(name) FALSE,
    .package = "base"
  )
})
