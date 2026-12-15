# Pure parsing and naming helpers: no network, no database.

ggp_base <- function() sub("/+$", "", getOption("ggpclient.base", "https://www.ggp-i.org"))
FILES_PATH <- "/api/v1/files" # every file of every release; the key adds what only it may see
# the catalogue's download_url: a file pinned to its SHA-256, so a changed file fails instead of being saved
DOWNLOAD_PATH <- "^/api/v1/files/[0-9]+/download[?]sha256=([0-9a-f]{64})$"
SAFE_ID <- "^[a-z0-9]+(?:-[a-z0-9]+)*$" # API dataset ids become folder names: nothing else gets in
SAFE_VERSION <- "^[0-9]+(?:\\.[0-9]+)*$"

# slug key -> project, round, series folder name
SERIES <- list(
  ggs1 = list("GGS", 1L, "GGS-I"),
  ggs2 = list("GGS", 2L, "GGS-II"),
  ffs = list("FFS", NA_integer_, "FFS")
)
NO_WAVE <- "thefamilyandfertilitysurvey" # FFS is one survey per country
NO_COUNTRY <- c("hh", "other") # Harmonized Histories and Additional Datasets, as older versions named them

# ggs2-at-wave1, ggs2-at-wave1-v1-0 (older version), upcoming-ggs2-fr-wave1
SLUG_RE <- paste0("^(?<upcoming>upcoming-)?(?<key>[a-z0-9]+)-(?<cc>[a-z]{2})-",
                  "(?<wave>[a-z0-9]+?)(?:-v(?<ver>\\d+(?:-\\d+)*))?$")

# the named capture groups of the first match of pattern in x, or NULL
re_match <- function(pattern, x, ignore.case = FALSE) {
  m <- regexpr(pattern, x, perl = TRUE, ignore.case = ignore.case)
  if (m == -1L) {
    return(NULL)
  }
  start <- attr(m, "capture.start")[1, ]
  len <- attr(m, "capture.length")[1, ]
  out <- substring(x, start, start + len - 1L)
  out[start == -1L] <- ""
  names(out) <- attr(m, "capture.names")
  out
}

squish <- function(x) trimws(gsub("\\s+", " ", x))

#' Dataset slug from a link, or NA
#'
#' The strict character set keeps slugs safe as path parts.
#' @noRd
slug_from_href <- function(href) {
  host <- ""
  path <- href
  m <- re_match("^(?:[a-zA-Z][a-zA-Z0-9+.-]*:)?//(?<host>[^/?#]*)(?<path>.*)$", href)
  if (!is.null(m)) {
    host <- tolower(m[["host"]])
    path <- m[["path"]]
  }
  path <- sub("[?#].*$", "", path)
  base_host <- tolower(sub("^[a-z]+://", "", ggp_base()))
  if (!host %in% c("", "www.ggp-i.org", "ggp-i.org", base_host)) {
    return(NA_character_)
  }
  m <- re_match("^/dataset/(?<slug>[A-Za-z0-9_-]+)/?$", path)
  if (is.null(m)) NA_character_ else tolower(m[["slug"]])
}

slugs_from_hrefs <- function(hrefs) {
  vapply(hrefs, slug_from_href, character(1), USE.NAMES = FALSE)
}

parse_slug <- function(slug) {
  key <- sub("-.*$", "", slug)
  name <- sub("^[^-]*-?", "", slug)
  if (key %in% NO_COUNTRY) { # hh-..., other-...: no country or wave, the name stands in for the wave
    return(list(key = key, project = toupper(key), round = NA_integer_, series = toupper(key), country = "",
                wave = name, version = NA_character_, upcoming = FALSE))
  }
  m <- re_match(SLUG_RE, slug)
  if (is.null(m)) { # unknown pattern: still indexed, under OTHER
    return(list(key = NA_character_, project = "OTHER", round = NA_integer_, series = "OTHER", country = "",
                wave = slug, version = NA_character_, upcoming = FALSE))
  }
  s <- SERIES[[m[["key"]]]] %||% list(toupper(m[["key"]]), NA_integer_, toupper(m[["key"]]))
  list(key = m[["key"]], project = s[[1]], round = s[[2]], series = s[[3]], country = toupper(m[["cc"]]),
       wave = if (m[["wave"]] %in% NO_WAVE) "" else sub("^wave", "w", m[["wave"]]),
       version = if (nzchar(m[["ver"]])) gsub("-", ".", m[["ver"]], fixed = TRUE) else NA_character_,
       upcoming = nzchar(m[["upcoming"]]))
}

#' Folder and file stem, both lowercase, e.g. "ggs-ii/w1/at" and "ggs2_w1_at_v1.1"
#' @noRd
naming <- function(p, slug, version) {
  v <- if (is.na(version)) "" else paste0("_v", version)
  if (is.na(p$key)) {
    return(list(rel_dir = "other", stem = paste0(slug, v)))
  }
  stem <- paste0(paste(Filter(nzchar, c(p$key, p$wave, tolower(p$country))), collapse = "_"), v)
  wave <- sub("^(w[0-9]+|pilot)(?=[a-z])", "\\1/", p$wave, perl = TRUE) # w2pilot is w2/pilot, pilotfollowup pilot/followup
  list(rel_dir = tolower(paste(Filter(nzchar, c(p$series, wave, p$country)), collapse = "/")), stem = stem)
}

#' Slugs in catalogue order: project, round, wave, country, slug
#' @noRd
sort_slugs <- function(slugs) {
  p <- lapply(slugs, parse_slug)
  pick <- function(f, na = "") vapply(p, \(x) as.character(x[[f]] %|NA|% na), character(1))
  round <- vapply(p, \(x) if (is.na(x$round)) 0L else x$round, integer(1))
  slugs[order(pick("project"), round, pick("wave"), pick("country"), slugs, method = "radix")]
}

`%|NA|%` <- function(x, y) if (length(x) == 0 || is.na(x)) y else x

version_key <- function(v) {
  as.integer(strsplit(if (is.null(v) || is.na(v) || !nzchar(v)) "0" else v, ".", fixed = TRUE)[[1]])
}

# a before b, as Python compares tuples: number by number, a shorter one that is a prefix first
version_less <- function(a, b) {
  for (i in seq_len(min(length(a), length(b)))) {
    if (a[i] != b[i]) {
      return(a[i] < b[i])
    }
  }
  length(a) < length(b)
}

#' The API's file list as datasets by slug, and the files left out: list(found = list(slug = dataset),
#' skipped = list(file = reason))
#'
#' A dataset id (ggs2-at-wave1) lists every release. The newest is the dataset itself, an older one gets
#' -v<version> (ggs2-at-wave1-v1-0), as the portal names its pages. Files of one release are one dataset with
#' several files. A file without a checksum-pinned download_url (awaiting verification) is left out, and so is one
#' whose id or version could not be a folder name.
#' @noRd
parse_files <- function(entries) {
  ok <- list()
  skipped <- list()
  for (e in entries) {
    ver <- e$version %||% ""
    name <- sub("  ", " ", sprintf("%s %s (file %s)", e$dataset_id %||% "None", ver, e$id %||% "None"), fixed = TRUE)
    url <- e$download_url %||% ""
    pinned <- grepl(DOWNLOAD_PATH, url, perl = TRUE) && identical(sub(DOWNLOAD_PATH, "\\1", url, perl = TRUE), e$sha256)
    if (!pinned) {
      skipped[[name]] <- "no checksum-pinned download link yet (awaiting verification)"
    } else if (!grepl(SAFE_ID, e$dataset_id %||% "", perl = TRUE) ||
               !grepl(SAFE_VERSION, if (nzchar(ver)) ver else "0", perl = TRUE)) {
      skipped[[name]] <- "dataset id or version is not a safe folder name"
    } else {
      ok[[length(ok) + 1L]] <- e
    }
  }
  newest <- list()
  for (e in ok) {
    k <- version_key(e$version)
    if (is.null(newest[[e$dataset_id]]) || version_less(newest[[e$dataset_id]], k)) newest[[e$dataset_id]] <- k
  }
  found <- list()
  for (e in ok[order(vapply(ok, \(e) as.numeric(e$id), numeric(1)))]) {
    ds <- e$dataset_id
    version <- if (nzchar(e$version %||% "")) e$version else NA_character_
    latest <- identical(version_key(version), newest[[ds]])
    slug <- if (latest) ds else paste0(ds, "-v", gsub(".", "-", version %|NA|% "0", fixed = TRUE))
    d <- found[[slug]] %||% list(title = NA_character_, country_name = NA_character_, version = version,
                                  collected_from = NA_character_, collected_to = NA_character_,
                                  colectica_url = NA_character_, files = list(),
                                  page_url = sprintf("%s/api/v1/datasets/%s/%s", ggp_base(), ds,
                                                     if (latest) "latest" else paste0("v", version)))
    d$files[[length(d$files) + 1L]] <- list(download_id = as.integer(e$id), url = paste0(ggp_base(), e$download_url),
                                            label = e$filename %||% NA_character_, size_mb = NA_real_, sha256 = e$sha256)
    found[[slug]] <- d
  }
  list(found = found, skipped = skipped)
}
