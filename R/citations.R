# Citations: those on the GGP website's citation guidelines page, the DOIs on DataCite, the study description on a
# dataset's own page (GGP takes it from Colectica), and a citation made of these. No network, no database.

CITATIONS_PATH <- "/data/citation-guidelines/"
# shortcut: one page of at most 1000 DOIs (52 in December 2026), follow links$`next` when there are more
DATACITE_URL <- "https://api.datacite.org/dois?prefix=10.71560&page%5Bsize%5D=1000"
RELEASE_DOI <- "^10\\.71560/ggs(?<round>[0-9])\\.(?<cc>[a-z]{2})\\.(?<wave>w[0-9]+)\\.v(?<ver>[0-9]+(?:\\.[0-9]+)*)$"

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
                 c("&ndash;", "\u2013"), c("&amp;", "&"))) { # &amp; last: "&amp;lt;" is the text "&lt;"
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

# a release as one string, the same for the rows of the page, DataCite and the catalogue
release_key <- function(round, wave, country, version) paste(round, wave, country, version)

#' The releases with a DOI: a named list (release_key) of list(doi, authors, year)
#' @noRd
parse_datacite <- function(json) {
  out <- list()
  for (d in jsonlite::parse_json(json)$data) {
    a <- d$attributes
    m <- re_match(RELEASE_DOI, tolower(a$doi))
    if (!is.null(m)) {
      out[[release_key(m[["round"]], m[["wave"]], toupper(m[["cc"]]), m[["ver"]])]] <- list(
        doi = paste0("https://doi.org/", a$doi), authors = paste(vapply(a$creators, \(x) x$name, ""), collapse = "; "),
        year = a$publicationYear)
    }
  }
  out
}

# the page's citations, with the DOI of DataCite at the end of those that have none
add_dois <- function(found, datacite) {
  for (i in seq_len(nrow(found))) {
    d <- datacite[[release_key(found$round[i], found$wave[i], found$country[i], found$version[i])]]
    if (!is.null(d) && !grepl("doi.org/", found$citation[i], fixed = TRUE)) {
      found$citation[i] <- paste(found$citation[i], d$doi)
    }
  }
  found
}

html_text <- function(x) squish(unescape(gsub("<[^>]*>", " ", x)))

# "Monday, October 31, 2022" as "2022-10-31", else NA (month.name: as.Date reads months in the system's language)
page_date <- function(x) {
  m <- re_match("(?<m>[A-Z][a-z]+) (?<d>[0-9]{1,2}), (?<y>[0-9]{4})$", x)
  month <- match(m["m"], month.name)
  if (is.null(m) || is.na(month)) NA_character_ else sprintf("%s-%02d-%02d", m[["y"]], month, as.integer(m[["d"]]))
}

#' The study description on a dataset's page, by the catalogue's columns, or NULL if it is not a dataset page
#'
#' The dates are left out when the study covers several waves ("Wave 1 & Wave 2"): they are not this wave's.
#' @noRd
parse_dataset <- function(html) {
  all_of <- \(re, x = html) regmatches(x, gregexpr(re, x, perl = TRUE, ignore.case = TRUE))[[1]]
  h1 <- all_of("(?s)<h1\\b.*?</h1>")
  title <- if (length(h1)) html_text(h1[1]) else ""
  if (!grepl(" \u2013 ", title, fixed = TRUE)) {
    return(NULL)
  }
  link <- all_of("href=\"https://ggp\\.colectica\\.org/item/[^\"]+\"[^>]*>\\s*Explore Dataset")
  pairs <- all_of("(?s)<dt\\b[^>]*>.*?</dt>\\s*<dd\\b[^>]*>.*?</dd>")
  fields <- stats::setNames(html_text(sub("(?s)^.*?</dt>", "", pairs, perl = TRUE)),
                            html_text(sub("(?s)</dt>.*$", "", pairs, perl = TRUE)))
  dates <- if (grepl("&", fields["Title"], fixed = TRUE)) "" else fields["Data Collection Date"] %|NA|% ""
  dates <- strsplit(dates, " - ", fixed = TRUE)[[1]]
  list(title = title, country_name = strsplit(title, " \u2013 ", fixed = TRUE)[[1]][1],
       colectica_url = if (length(link)) unescape(sub("^href=\"([^\"]+)\".*$", "\\1", link[1], ignore.case = TRUE)) else NA_character_,
       collected_from = page_date(dates[1] %|NA|% ""), collected_to = page_date(dates[2] %|NA|% ""))
}

#' The creators of the studies on Colectica, for the releases without a citation, as parse_datacite()
#'
#' Colectica needs a login, so they are in a file (the Python package has the same one). Its date is that of the first
#' release: later ones have no year.
#' @noRd
study_authors <- function() {
  # shortcut: read by hand on 23 December 2026, add a row when a new release has no citation
  x <- utils::read.csv(system.file("extdata", "authors.csv", package = "ggpclient"), colClasses = "character",
                       encoding = "UTF-8", na.strings = "")
  stats::setNames(lapply(rows_of(x), \(r) list(authors = r$authors, year = if (!is.na(r$year)) r$year)),
                  release_key(x$round, x$wave, x$country, x$version))
}

#' A citation of catalogue row r in the format of the page's, or NA if its dataset page has not been read
#'
#' Authors, year and DOI are those in known, by release (parse_datacite(), study_authors()). They are never guessed:
#' without authors the programme is the author, without a year there is no date (n.d.), and without a DOI the link is the
#' dataset's page, where the DOIs lead as well.
#' @noRd
generate_citation <- function(r, known) {
  if (is.na(r$title)) {
    return(NA_character_)
  }
  d <- known[[release_key(r$round, r$wave, r$country, r$version)]]
  name <- sub("\\s+v[0-9.]+$", "", sub("^.*? \u2013 ", "", r$title, perl = TRUE)) # "Wave 1", "Pilot", "The Family and Fertility Survey"
  if (r$project == "GGS") {
    years <- substr(c(r$collected_from, r$collected_to), 1, 4)
    years <- paste(sort(unique(years[!is.na(years)])), collapse = "\u2013")
    name <- paste0(r$country_name, " Harmonized Generations and Gender Survey - Round ", strrep("I", r$round), ", ", name,
                   if (nzchar(years)) paste0(" (", years, ")"))
  } else {
    name <- paste(r$country_name, "-", name)
  }
  slug <- r$slug
  if (!is.na(r$version)) {
    name <- paste0(name, " (Version ", r$version, ")")
    # the page of this release: the one without a version moves on to the next
    if (r$is_latest) slug <- paste0(slug, "-v", gsub(".", "-", r$version, fixed = TRUE))
  }
  authors <- if (nzchar(d$authors %||% "")) d$authors else "Generations and Gender Programme"
  paste0(sub("[.]$", "", authors), ". (", d$year %||% "n.d.", "). ", name, " [Data set]. GGP Data Archive. ",
         d$doi %||% paste0("https://www.ggp-i.org/dataset/", slug, "/"))
}
