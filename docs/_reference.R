# Make reference/, a page per function and the lists of them, from the help pages with pkgdown.
#
# Run it before `quarto render docs`: reference.qmd includes the lists. ../_pkgdown.yml says which functions. pkgdown
# writes a website of its own, so its pages are turned into Quarto pages here. The Python package's _reference.py writes
# pages of the same form from its docstrings: change both together.

library(xml2)
if (basename(getwd()) != "docs") setwd("docs")  # run from the package or from docs/

site <- tempfile("pkgdown")
pkgdown::build_reference(pkgdown::as_pkgdown("..", override = list(destination = site)), examples = FALSE)

# the html of nodes as Quarto markdown; links to other help pages go to their .qmd
markdown <- function(nodes) {
  xml_remove(xml_find_all(nodes, ".//a[@class='anchor']"))
  xml_set_attr(xml_find_all(nodes, "descendant-or-self::a"), "class", NULL)
  for (a in xml_find_all(nodes, ".//a[starts-with(@href, 'ggp_')]")) xml_attr(a, "href") <- sub("html$", "qmd", xml_attr(a, "href"))
  for (dt in xml_find_all(nodes, "descendant-or-self::dt")) xml_replace(dt, as_xml_document(list(dt = list(code = list(xml_text(dt))))))
  for (p in xml_find_all(nodes, "descendant-or-self::pre")) {  # plain code: Quarto colours it
    code <- sub("\n?$", "", xml_text(p))
    code <- sub("^if \\(FALSE\\) \\{ # \\\\dontrun\\{\n", "", sub("\n\\} # \\}$", "", code))
    plain <- as_xml_document(list(pre = list(code)))
    xml_set_attr(plain, "class", "r")
    xml_replace(p, plain)
  }
  html <- tempfile(fileext = ".html")
  on.exit(unlink(html))
  writeLines(paste(as.character(nodes), collapse = "\n"), html, useBytes = TRUE)
  out <- system2("quarto", c("pandoc", "-f", "html-native_divs-native_spans", "-t", "markdown-smart", "--wrap=none", shQuote(html)),
                 stdout = TRUE)
  paste(enc2utf8(out), collapse = "\n")
}

write <- function(x, file) writeLines(enc2utf8(x), file.path("reference", file), useBytes = TRUE)

unlink("reference", recursive = TRUE)  # also the pages of functions that are gone
dir.create("reference")

# one section of a help page, without its heading
section <- function(page, id) xml_find_all(page, sprintf("//div[h2[@id='%s']]/*[not(self::h2)]", id))

reference <- yaml::read_yaml("../_pkgdown.yml")$reference
order <- unlist(lapply(reference, `[[`, "contents"))  # for previous and next

for (file in list.files(file.path(site, "reference"), "^ggp_.*\\.html$", full.names = TRUE)) {
  page <- read_html(file, encoding = "UTF-8")
  name <- tools::file_path_sans_ext(basename(file))
  source <- xml_find_first(page, "//small[contains(@class, 'dont-index')]/a")
  description <- xml_find_all(page, "//div[contains(@class, 'ref-description')]/*")
  parts <- list(Usage = section(page, "ref-usage"), Details = c(description, section(page, "details")),
                Arguments = section(page, "arguments"), Returns = section(page, "value"),
                Examples = section(page, "ref-examples"))
  for (part in c("Usage", "Returns", "Examples"))
    if (!length(parts[[part]])) stop(name, ": no ", part, " in its help page")
  text <- vapply(parts, \(x) if (length(x)) paste(vapply(x, \(n) markdown(n), ""), collapse = "\n\n") else "", "")
  text <- text[nzchar(trimws(text))]
  write(paste0("---\ntitle: ", name, "()\nsubtitle: ", xml_text(xml_find_first(page, "//h1")), "\norder: ", match(name, order),
               "\nrepo-actions: false\n---\n\nSource: ",
               markdown(source), "\n\n", paste0("## ", names(text), "\n\n", text, collapse = "\n\n")), paste0(name, ".qmd"))
}

index <- read_html(file.path(site, "reference", "index.html"), encoding = "UTF-8")
groups <- lapply(reference, \(g) {
  titles <- vapply(g$contents, \(f) xml_text(xml_find_first(index, sprintf("//dt[.//a[@href='%s.html']]/following-sibling::dd[1]", f)), trim = TRUE), "")
  paste0("## ", g$title, "\n\n", g$desc, "\n\n| Function | What it does |\n|:-----|:---------|\n",
         paste0("| [`", g$contents, "()`](reference/", g$contents, ".qmd) | ", titles, " |", collapse = "\n"))
})
write(paste(groups, collapse = "\n\n"), "_index.md")
