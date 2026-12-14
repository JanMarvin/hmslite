test_that("factor errors carry a hash when rlang is available", {
  expect_error(as_hms(factor("a")), "<factor<")
})

test_that("factor errors work without rlang", {
  testthat::with_mocked_bindings(
    expect_error(as_hms(factor("a")), "<factor> to <time>"),
    system.file = function(...) "",
    .package = "base"
  )
})
