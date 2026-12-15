# Compare two result files written by tools/fuzz.R.
#
#   Rscript tools/fuzz-compare.R <hms.rds> <hmslite.rds> [examples per operation = 2]

args <- commandArgs(TRUE)
a <- readRDS(args[[1]])
b <- readRDS(args[[2]])
shown <- if (length(args) >= 3L) as.integer(args[[3]]) else 2L

stopifnot(identical(a$code, b$code))

different <- !vapply(
  seq_along(a$code),
  function(i) identical(a$result[[i]], b$result[[i]]),
  logical(1)
)
op <- sub("_[0-9]+$", "", names(a$code))
errors <- vapply(a$result, function(r) !is.null(r$error), logical(1))

cat(sprintf(
  "%d expressions (%d raise an error in %s), seed %d: %d differ\n",
  length(a$code), sum(errors), a$lib, a$seed, sum(different)
))

if (any(different)) {
  print(sort(table(op[different]), decreasing = TRUE))
  show <- function(r) {
    if (!is.null(r$error)) {
      return(paste("ERROR:", r$error, if (length(r$warnings)) paste("| warnings:", paste(r$warnings, collapse = " / "))))
    }
    paste(
      c(paste("class:", paste(r$class, collapse = "/")),
        paste("print:", paste(r$print, collapse = " | ")),
        paste("deparse:", r$deparse),
        if (length(r$warnings)) paste("warnings:", paste(r$warnings, collapse = " / "))),
      collapse = "\n  "
    )
  }
  for (o in unique(op[different])) {
    for (i in head(which(different & op == o), shown)) {
      cat("\n---", names(a$code)[i], "\n", a$code[[i]], "\n")
      cat(a$lib, ":\n  ", show(a$result[[i]]), "\n", sep = "")
      cat(b$lib, ":\n  ", show(b$result[[i]]), "\n", sep = "")
    }
  }
  quit(status = 1L)
}
