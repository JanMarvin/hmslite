if (is_installed("pillar")) {
  pillar <- asNamespace("pillar")
  old <- options(cli.num_colors = 1L, crayon.enabled = FALSE)

  shaft <- function(x) {
    as.character(format(pillar$pillar_shaft(x), width = 30))
  }

  if (!is_loaded("hms")) {
    table <- get(".__S3MethodsTable__.", envir = pillar)
    assert(
      "pillar_shaft() is registered lazily",
      exists("pillar_shaft.hms", envir = table, inherits = FALSE)
    )
  }

  assert(
    "values without hours use minutes and seconds",
    identical(trimws(shaft(hms(c(5, 65.5)))), c("00'05.0\"", "01'05.5\""))
  )

  assert(
    "values with hours drop unneeded seconds",
    identical(trimws(shaft(hms(hours = 1:2))), c("01:00", "02:00"))
  )

  out <- shaft(hms(c(-65, NA, 3700)))
  assert(
    "negative values and NA are handled",
    length(out) == 3L,
    grepl("-", out[1], fixed = TRUE),
    grepl("NA", out[2], fixed = TRUE)
  )

  assert(
    "an empty vector gives a shaft without warnings",
    !has_warning(pillar$pillar_shaft(hms()))
  )

  if (is_installed("tibble")) {
    tibble <- asNamespace("tibble")$tibble
    out <- capture.output(print(tibble(x = hms(c(1.5, NA)))))
    assert(
      "tibbles print like hms",
      any(grepl("<time>", out, fixed = TRUE))
    )
  }

  options(old)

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
  with_mock("is_loaded", function(pkg) pkg == "hms", {
    skipped <- is.null(register_lazy("pillar"))
  })
  assert(
    "pillar methods are not registered when hms is loaded",
    isTRUE(skipped)
  )
}
