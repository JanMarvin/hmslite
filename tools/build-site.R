out <- if (length(commandArgs(TRUE))) commandArgs(TRUE)[[1]] else "site"
dir.create(file.path(out, "reference"), recursive = TRUE, showWarnings = FALSE)

file.copy("man/figures/logo.png", out, overwrite = TRUE)

vignettes <- list.files("vignettes", pattern = "\\.Rmd$", full.names = TRUE)
# local css files are looked up next to the output
file.copy("vignettes/dark.css", out)
for (v in vignettes) {
  html <- file.path(out, sub("\\.Rmd$", ".html", basename(v)))
  litedown::fuse(v, output = html)
}
unlink(file.path(out, "dark.css"))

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
  body <- gsub("../help/figures/", "../", body, fixed = TRUE)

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
  "<img src=\"logo.png\" align=\"right\" height=\"139\" alt=\"\" />",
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

titles <- character()
for (v in vignettes) {
  line <- grep("^title:", readLines(v, n = 10L), value = TRUE)[1]
  titles[[sub("\\.Rmd$", ".html", basename(v))]] <- gsub("^title: *\"?|\"?$", "", line)
}

nav_css <- paste(
  "<style>",
  ".sitenav { display: flex; flex-wrap: wrap; align-items: baseline; gap: .25em 1.2em;",
  "  padding: .6em 0; margin-bottom: 1.5em; border-bottom: 1px solid #ccc;",
  "  font-size: .95em; }",
  ".sitenav .brand { font-weight: bold; font-size: 1.1em; }",
  ".sitenav .group { color: #666; text-transform: uppercase; font-size: .75em;",
  "  letter-spacing: .05em; }",
  ".sitenav a { text-decoration: none; }",
  ".sitenav a[aria-current] { font-weight: bold; border-bottom: 2px solid currentColor; }",
  ".sitenav.topics { border-bottom: none; margin-top: -1.2em; font-size: .85em; }",
  "</style>",
  sep = "\n"
)

dark_css <- c("<style>", readLines("vignettes/dark.css"), "</style>")
dark_css <- paste(dark_css, collapse = "\n")

pages <- list.files(out, pattern = "\\.html$", recursive = TRUE)
for (page in pages) {
  in_reference <- startsWith(page, "reference/")
  root <- if (in_reference) "../" else ""
  link <- function(label, href, target) {
    current <- if (identical(target, page)) " aria-current=\"page\"" else ""
    paste0("<a href=\"", root, href, "\"", current, ">", label, "</a>")
  }

  nav <- c(
    "<nav class=\"sitenav\">",
    paste0("<span class=\"brand\">", link("hmslite", "index.html", "index.html"), "</span>"),
    "<span class=\"group\">Vignettes</span>"
  )
  for (h in names(titles)) {
    nav <- c(nav, link(titles[[h]], h, h))
  }
  nav <- c(
    nav,
    "<span class=\"group\">Reference</span>",
    link("Functions", "reference/index.html", "reference/index.html"),
    "<a href=\"https://github.com/JanMarvin/hmslite\">GitHub</a>",
    "</nav>"
  )

  if (in_reference) {
    nav <- c(nav, "<nav class=\"sitenav topics\">")
    for (name in names(topics)) {
      nav <- c(nav, link(paste0("<code>", name, "</code>"), paste0("reference/", name, ".html"),
                         paste0("reference/", name, ".html")))
    }
    nav <- c(nav, "</nav>")
  }

  path <- file.path(out, page)
  html <- paste(readLines(path, warn = FALSE), collapse = "\n")
  # the vignettes include dark.css themselves
  css <- if (page %in% names(titles)) nav_css else paste0(nav_css, "\n", dark_css)
  icon <- paste0("<link rel=\"icon\" type=\"image/png\" href=\"", root, "logo.png\">")
  html <- sub("</head>", paste0(css, "\n", icon, "\n</head>"), html, fixed = TRUE)
  html <- sub("<body>", paste0("<body>\n", paste(nav, collapse = "\n")), html, fixed = TRUE)
  writeLines(html, path)
}
