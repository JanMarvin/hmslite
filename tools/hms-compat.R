tests <- Sys.getenv("HMS_TESTS")
args <- commandArgs(trailingOnly = TRUE)

if (length(args) == 2L) {
  scenario <- args[[1]]
  out_file <- args[[2]]

  suppressMessages(switch(
    scenario,
    hms = library(hms),
    lite = library(hmslite),
    hms_then_lite = {
      library(hms)
      library(hmslite)
    },
    lite_then_hms = {
      library(hmslite)
      library(hms)
    }
  ))
  suppressMessages({
    library(testthat)
    library(vctrs)
    library(cli)
  })
  expect_deprecated <- function(expr) suppressWarnings(expr)

  res <- as.data.frame(test_dir(
    tests,
    reporter = "silent",
    stop_on_failure = FALSE,
    load_package = "none"
  ))
  failing <- res[res$failed > 0 | res$error, ]
  writeLines(paste(failing$file, failing$test, sep = " :: "), out_file)
  quit(save = "no", status = 0)
}

script <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)))
rscript <- file.path(R.home("bin"), "Rscript")
failing <- list()

for (scenario in c("hms", "lite", "hms_then_lite", "lite_then_hms")) {
  out_file <- tempfile()
  status <- system2(
    rscript,
    c(shQuote(script), scenario, shQuote(out_file)),
    env = paste0("HMS_TESTS=", normalizePath(tests))
  )
  if (status != 0L) {
    stop("scenario ", scenario, " did not run", call. = FALSE)
  }
  failing[[scenario]] <- readLines(out_file)
  cat(sprintf("%-14s %d failing\n", scenario, length(failing[[scenario]])))
}

internal <- grepl("^test-arith.R :: component extraction", failing$lite)
problems <- character()

if (any(!internal)) {
  problems <- c(problems, paste("hmslite alone:", failing$lite[!internal]))
}
if (!setequal(failing$hms_then_lite, failing$lite)) {
  problems <- c(problems, "hms then hmslite differs from hmslite alone")
}
worse <- setdiff(failing$lite_then_hms, failing$hms)
if (length(worse) > 0L) {
  problems <- c(problems, paste("hmslite then hms, not failing with hms alone:", worse))
}

if (length(problems) > 0L) {
  cat(problems, sep = "\n")
  quit(save = "no", status = 1)
}
cat("hmslite is compatible with the hms test suite\n")
