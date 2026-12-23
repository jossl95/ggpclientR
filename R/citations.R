# The dataset citations on the GGP website's citation guidelines page: parsing only, no network, no database.

CITATIONS_PATH <- "/data/citation-guidelines/"

# the page's country headings: the only place that names the country of a citation without a DOI
COUNTRIES <- c(
  "Argentina" = "AR", "Austria" = "AT", "Belarus" = "BY", "Croatia" = "HR", "Czech Republic" = "CZ", "Czechia" = "CZ",
  "Denmark" = "DK", "Estonia" = "EE", "Finland" = "FI", "France" = "FR", "Germany" = "DE", "Hong Kong" = "HK",
  "Iceland" = "IS", "Kazakhstan" = "KZ", "Latvia" = "LV", "Moldova" = "MD", "Netherlands" = "NL", "Norway" = "NO",
  "Poland" = "PL", "Sweden" = "SE", "Taiwan" = "TW", "United Kingdom" = "GB", "Uruguay" = "UY"
)
RELEASE_RE <- "Round (?<round>II?), Wave (?<wave>[0-9]+)\\b.*\\(Version (?<ver>[0-9]+(?:\\.[0-9]+)*)\\)"

# shortcut: only the entities the website's templates write, use xml2 if the page ever has others
unescape <- function(x) {
  for (e in list(c("&#x27;", "'"), c("&#39;", "'"), c("&quot;", "\""), c("&nbsp;", " "), c("&lt;", "<"), c("&gt;", ">"),
                 c("&amp;", "&"))) { # &amp; last: "&amp;lt;" is the text "&lt;"
    x <- gsub(e[1], e[2], x, fixed = TRUE)
  }
  x
}

#' The page's citations and those left out: list(found = a data frame with the catalogue's round, wave, country and
#' version and the citation, skipped = list(citation = reason))
#'
#' The citations are the data-cite-text of the page's copy buttons; the h3 before them names the country.
#' @noRd
parse_citations <- function(html) {
  parts <- regmatches(html, gregexpr("(?s)<h3\\b.*?</h3>|data-cite-text=\"[^\"]*\"", html, perl = TRUE))[[1]]
  found <- list()
  skipped <- list()
  heading <- ""
  for (x in parts) {
    if (startsWith(x, "<h3")) {
      heading <- squish(unescape(gsub("<[^>]*>", "", x)))
      next
    }
    text <- squish(unescape(sub("\"$", "", sub("^data-cite-text=\"", "", x))))
    m <- re_match(RELEASE_RE, text)
    name <- gsub("\u00ef", "i", sub(" \\(.*$", "", heading)) # "Argentina (Buenos Aires)", "Taiwan" with a diaeresis
    country <- unname(COUNTRIES[name]) %|NA|% toupper(re_match("/ggs[0-9]\\.(?<cc>[a-z]{2})\\.", text)[["cc"]] %||% NA)
    if (is.null(m)) {
      skipped[[text]] <- "no round, wave and version in it"
    } else if (is.na(country)) {
      skipped[[text]] <- sprintf("unknown country '%s'", heading)
    } else {
      row <- data.frame(round = nchar(m[["round"]]), wave = paste0("w", m[["wave"]]), country = country,
                        version = m[["ver"]], citation = text)
      found[[paste(row[1:4], collapse = " ")]] <- row
    }
  }
  list(found = do.call(rbind, unname(found)), skipped = skipped)
}
