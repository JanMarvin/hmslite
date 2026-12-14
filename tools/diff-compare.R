a <- readRDS("/tmp/diff/f_hms.rds"); b <- readRDS("/tmp/diff/f_hmslite.rds")
diffs <- names(a)[!vapply(names(a), function(n) identical(a[[n]], b[[n]]), logical(1))]
cat("total:", length(a), " differing:", length(diffs), "\n")
print(table(sub("_[0-9]+$", "", diffs)))
saveRDS(diffs, "/tmp/diff/fdiffs.rds")
