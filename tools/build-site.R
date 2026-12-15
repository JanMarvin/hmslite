out <- if (length(commandArgs(TRUE))) commandArgs(TRUE)[[1]] else "site"
dir.create(file.path(out, "reference"), recursive = TRUE, showWarnings = FALSE)

vignettes <- list.files("vignettes", pattern = "\\.Rmd$", full.names = TRUE)
for (v in vignettes) {
  html <- file.path(out, sub("\\.Rmd$", ".html", basename(v)))
  litedown::fuse(v, output = html)
}

rd_files <- sort(list.files("man", pattern = "\\.Rd$", full.names = TRUE))
topics <- list()
links <- character()
for (f in rd_files) {
  rd <- tools::parse_Rd(f)
  tags <- vapply(rd, function(e) attr(e, "Rd_tag"), character(1))
  name <- trimws(as.character(rd[[which(tags == "\\name")[1]]]))
  title <- trimws(paste(unlist(rd[[which(tags == "\\title")[1]]]), collapse = ""))
  aliases <- vapply(rd[tags == "\\alias"], function(e) trimws(as.character(e)), character(1))
  topics[[name]] <- list(file = f, title = title, aliases = aliases)
  links[aliases] <- paste0(name, ".html")
}

for (name in names(topics)) {
  f <- topics[[name]]$file
  rd <- tools::parse_Rd(f)
  tags <- vapply(rd, function(e) attr(e, "Rd_tag"), character(1))
  keep <- rd[tags != "\\examples"]
  attributes(keep) <- attributes(rd)[setdiff(names(attributes(rd)), "names")]
  class(keep) <- class(rd)

  tmp <- tempfile(fileext = ".html")
  tools::Rd2HTML(keep, out = tmp, Links = links, stylesheet = "")
  page <- readLines(tmp, warn = FALSE)
  body <- page[(grep("<body", page)[1] + 1L):(grep("</body>", page)[1] - 1L)]
  body <- body[!grepl("<div class=\"container\">|^</div>$", body)]
  body <- body[!grepl("R Documentation</td></tr></table>", body, fixed = TRUE)]

  ex <- tempfile(fileext = ".R")
  tools::Rd2ex(f, out = ex)
  code <- if (file.exists(ex)) readLines(ex, warn = FALSE) else character()
  code <- code[!grepl("^### ", code)]
  code <- code[cumsum(nzchar(code)) > 0L]

  md <- c("---", paste0("title: \"", name, "\""), "---", "", "RDBODYPLACEHOLDER", "")
  if (length(code) > 0L) {
    md <- c(md, "## Examples", "", "```{r}", code, "```", "")
  }
  md <- c(md, "[Reference index](index.html)")

  src <- file.path(out, "reference", paste0(name, ".Rmd"))
  writeLines(md, src)
  html <- litedown::fuse(src, output = "html")
  unlink(src)
  html <- sub("<p>RDBODYPLACEHOLDER</p>", paste(body, collapse = "\n"), html, fixed = TRUE)
  writeLines(html, file.path(out, "reference", paste0(name, ".html")))
}

ref <- c("---", "title: Reference", "---", "")
for (name in names(topics)) {
  ref <- c(ref, paste0("- [`", name, "`](", name, ".html): ", topics[[name]]$title))
}
ref_md <- file.path(out, "reference", "index.md")
writeLines(ref, ref_md)
litedown::mark(ref_md, output = file.path(out, "reference", "index.html"))
unlink(ref_md)

index <- c(
  "---",
  "title: hmslite",
  "---",
  "",
  "A slim drop-in replacement for [hms](https://hms.tidyverse.org/), using base R only.",
  "",
  "- [Why hmslite?](hmslite.html)",
  "- [How hmslite works](internals.html)",
  "- [Reference](reference/index.html)",
  "- [Source code and issues](https://github.com/JanMarvin/hmslite)"
)
writeLines(index, file.path(out, "index.md"))
litedown::mark(file.path(out, "index.md"), output = file.path(out, "index.html"))
unlink(file.path(out, "index.md"))
