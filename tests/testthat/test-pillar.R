skip_if_not(nzchar(system.file(package = "pillar")))
pillar <- asNamespace("pillar")

shaft <- function(x) {
  old <- options(cli.num_colors = 1L, crayon.enabled = FALSE)
  on.exit(options(old))
  as.character(format(pillar$pillar_shaft(x), width = 30))
}

test_that("pillar_shaft() is registered lazily", {
  skip_if(isNamespaceLoaded("hms"))
  tbl <- get(".__S3MethodsTable__.", envir = pillar)
  expect_true(exists("pillar_shaft.hms", envir = tbl, inherits = FALSE))
})

test_that("values without hours use minutes and seconds", {
  expect_identical(
    trimws(shaft(hms(c(5, 65.5)))),
    c("00'05.0\"", "01'05.5\"")
  )
})

test_that("values with hours drop unneeded seconds", {
  expect_identical(
    trimws(shaft(hms(hours = 1:2))),
    c("01:00", "02:00")
  )
})

test_that("negative values and NA are handled", {
  out <- shaft(hms(c(-65, NA, 3700)))
  expect_length(out, 3L)
  expect_match(out[1], "-")
  expect_match(out[2], "NA")
})

test_that("tibbles print like hms", {
  skip_if_not(nzchar(system.file(package = "tibble")))
  tibble <- asNamespace("tibble")$tibble
  out <- capture.output(print(tibble(x = hms(c(1.5, NA)))))
  expect_true(any(grepl("<time>", out, fixed = TRUE)))
})

test_that("pillar methods are not registered when hms is loaded", {
  testthat::with_mocked_bindings(
    isNamespaceLoaded = function(name) identical(name, "hms"),
    .package = "base",
    expect_null(register_lazy("pillar"))
  )
})
