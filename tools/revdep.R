# Check the reverse dependencies of hms twice, once with hms and once with
# hmslite in its place, and report what changes.
#
# Usage: Rscript tools/revdep.R [shard] [number of shards]
#
# hmslite is put in place with a package that is called hms, but only
# re-exports the functions of hmslite. The checked packages stay unmodified.

args <- as.integer(commandArgs(TRUE))
shard <- if (length(args) > 0L) args[1] else 1L
shards <- if (length(args) > 1L) args[2] else 1L

db <- available.packages(type = "source")
revdeps <- sort(tools::package_dependencies(
  "hms", db,
  which = "all", reverse = TRUE
)[[1]])
revdeps <- revdeps[(seq_along(revdeps) - 1L) %% shards + 1L == shard]

needed <- unlist(tools::package_dependencies(revdeps, db, which = "all"))
needed <- intersect(c("hms", "vctrs", needed), rownames(db))
missing <- setdiff(needed, rownames(installed.packages()))
if (length(missing) > 0L) {
  install.packages(missing)
}

out <- file.path(getwd(), "revdep")
unlink(out, recursive = TRUE)
lib <- file.path(out, "lib")
shim <- file.path(out, "shim")
for (dir in c("hms", "hmslite", "hms-again", "lib", "shim/R", "src")) {
  dir.create(file.path(out, dir), recursive = TRUE)
}

exports <- getNamespaceExports("hms")
writeLines(c(
  "Package: hms",
  "Title: Stand-in for 'hms' Backed by 'hmslite'",
  paste("Version:", packageVersion("hms")),
  "Description: Re-exports 'hmslite' under the name of 'hms'.",
  "Author: hmslite authors",
  "Maintainer: hmslite authors <none@example.com>",
  "License: MIT",
  "Imports: hmslite"
), file.path(shim, "DESCRIPTION"))
writeLines(c(
  sprintf("importFrom(hmslite, %s)", exports),
  sprintf("export(%s)", exports)
), file.path(shim, "NAMESPACE"))
# hmslite would step aside as soon as a package called hms is loaded
writeLines(c(
  ".onLoad <- function(libname, pkgname) {",
  "  setHook(packageEvent(\"hms\", \"onLoad\"), NULL, \"replace\")",
  "}"
), file.path(shim, "R", "zzz.R"))
# the help pages keep links to hms intact
file.copy("man", shim, recursive = TRUE)
unlink(file.path(shim, "man", "figures"), recursive = TRUE)
unlink(file.path(shim, "man", "hmslite-package.Rd"))
writeLines(c(
  "\\name{hms-package}",
  "\\alias{hms-package}",
  "\\title{Stand-in for hms}",
  "\\description{Re-exports hmslite.}"
), file.path(shim, "man", "hms-package.Rd"))

r <- file.path(R.home("bin"), "R")
for (pkg in c(".", shim)) {
  status <- system2(
    r, c("CMD", "INSTALL", "-l", shQuote(lib), shQuote(pkg)),
    env = paste0("R_LIBS=", shQuote(lib))
  )
  stopifnot(status == 0L)
}
status <- system2(
  file.path(R.home("bin"), "Rscript"),
  c("-e", shQuote(paste(
    "x <- format(hms::hms(1));",
    "m <- environment(getS3method('format', 'hms'));",
    "stopifnot(x == '00:00:01', environmentName(m) == 'hmslite')"
  ))),
  env = paste0("R_LIBS=", shQuote(lib))
)
stopifnot(status == 0L)

tarballs <- download.packages(
  revdeps, file.path(out, "src"),
  available = db, type = "source"
)

Sys.setenv(
  "_R_CHECK_FORCE_SUGGESTS_" = "false",
  "_R_CHECK_CRAN_INCOMING_" = "false",
  "_R_CHECK_ELAPSED_TIMEOUT_" = "15m"
)
run_checks <- function(tarballs, with) {
  libs <- if (with == "hmslite") lib else ""
  parallel::mclapply(tarballs, function(tarball) {
    system2(
      r,
      c(
        "CMD", "check", "--no-manual", "--ignore-vignettes",
        "-o", shQuote(file.path(out, with)), shQuote(tarball)
      ),
      env = paste0("R_LIBS=", shQuote(libs)), stdout = FALSE, stderr = FALSE
    )
  }, mc.cores = parallel::detectCores(), mc.preschedule = FALSE)

  dir <- file.path(out, with)
  logs <- Sys.glob(file.path(dir, "*.Rcheck", "00check.log"))
  res <- tools::check_packages_in_dir_details(logs = logs, drop_ok = FALSE)
  output <- gsub(dir, "", res$Output, fixed = TRUE)
  output <- gsub("Rtmp[[:alnum:]]{6}", "Rtmp", output)
  data.frame(
    Package = res$Package, Check = res$Check,
    Result = trimws(paste(res$Status, output, sep = "\n"))
  )
}

changes <- merge(
  run_checks(tarballs[, 2], "hms"), run_checks(tarballs[, 2], "hmslite"),
  by = c("Package", "Check"), all = TRUE,
  suffixes = c(".hms", ".hmslite")
)
changes[is.na(changes)] <- "OK"
changes <- changes[changes$Result.hms != changes$Result.hmslite, ]

# Some checks give another result every time, or depend on files that an earlier
# run left behind. Drop what a second run with hms shows as well.
if (nrow(changes) > 0L) {
  again <- run_checks(
    tarballs[tarballs[, 1] %in% changes$Package, 2], "hms-again"
  )
  changes <- merge(changes, again, by = c("Package", "Check"), all.x = TRUE)
  changes$Result[is.na(changes$Result)] <- "OK"
  changes <- changes[changes$Result != changes$Result.hmslite, ]
}

checked <- lapply(c("hms", "hmslite"), function(with) {
  logs <- Sys.glob(file.path(out, with, "*.Rcheck", "00check.log"))
  done <- vapply(
    logs, function(log) any(startsWith(readLines(log), "Status:")), logical(1)
  )
  sub(".Rcheck", "", basename(dirname(logs[done])), fixed = TRUE)
})
unfinished <- setdiff(revdeps, intersect(checked[[1]], checked[[2]]))
changes <- changes[!(changes$Package %in% unfinished), ]

report <- c(
  sprintf("Shard %d of %d: %d packages", shard, shards, length(revdeps)),
  paste("Packages:", toString(revdeps)),
  paste("Not checked:", toString(unfinished)),
  sprintf("Checks that change with hmslite: %d", nrow(changes)),
  sprintf(
    "\n%s, %s\n--- hms\n%s\n--- hmslite\n%s",
    changes$Package, changes$Check, changes$Result.hms, changes$Result.hmslite
  )
)
writeLines(report)
writeLines(report, file.path(out, "report.txt"))

for (pkg in setdiff(revdeps, c(changes$Package, unfinished))) {
  unlink(
    file.path(out, c("hms", "hmslite", "hms-again"), paste0(pkg, ".Rcheck")),
    recursive = TRUE
  )
}
if (nrow(changes) > 0L) {
  quit(status = 1L)
}
