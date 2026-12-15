out <- if (length(commandArgs(TRUE))) commandArgs(TRUE)[[1]] else "site"
dir.create(out, showWarnings = FALSE)

vignettes <- list.files("vignettes", pattern = "\\.Rmd$", full.names = TRUE)
for (v in vignettes) {
  html <- file.path(out, sub("\\.Rmd$", ".html", basename(v)))
  litedown::fuse(v, output = html)
}

index <- c(
  "---",
  "title: hmslite",
  "---",
  "",
  "A slim drop-in replacement for [hms](https://hms.tidyverse.org/), using base R only.",
  "",
  "- [Why hmslite?](hmslite.html)",
  "- [How hmslite works](internals.html)",
  "- [Source code and issues](https://github.com/JanMarvin/hmslite)"
)
writeLines(index, file.path(out, "index.md"))
litedown::mark(file.path(out, "index.md"), output = file.path(out, "index.html"))
unlink(file.path(out, "index.md"))
