# SQLite catalogue: one row per dataset release (version), one row per download file.
# The same schema as the Python package: a catalogue.sqlite made by either is read by both.

SCHEMA <- c(
  "CREATE TABLE IF NOT EXISTS dataset (
     id INTEGER PRIMARY KEY AUTOINCREMENT,
     slug TEXT NOT NULL UNIQUE,
     project TEXT NOT NULL, round INTEGER, series TEXT NOT NULL, wave TEXT NOT NULL,
     country TEXT NOT NULL, country_name TEXT, version TEXT,
     is_latest INTEGER NOT NULL, upcoming INTEGER NOT NULL,
     title TEXT, collected_from TEXT, collected_to TEXT,
     colectica_url TEXT, page_url TEXT NOT NULL,
     rel_dir TEXT NOT NULL, stem TEXT NOT NULL, synced_at TEXT NOT NULL,
     generated_citation TEXT)",
  "CREATE TABLE IF NOT EXISTS file (
     download_id INTEGER PRIMARY KEY,
     dataset_id INTEGER NOT NULL REFERENCES dataset(id),
     label TEXT, size_mb REAL, url TEXT NOT NULL,
     sha256 TEXT,
     can_download INTEGER,
     local_path TEXT,
     fetched TEXT,
     downloaded_at TEXT)",
  # by release, not dataset id: a slug moves on to the next version
  "CREATE TABLE IF NOT EXISTS citation (
     round INTEGER NOT NULL, wave TEXT NOT NULL, country TEXT NOT NULL, version TEXT NOT NULL,
     citation TEXT NOT NULL,
     PRIMARY KEY (round, wave, country, version))"
)

db_connect <- function(path) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbExecute(con, "PRAGMA busy_timeout = 10000") # background steps share the file: wait, do not fail
  for (s in SCHEMA) DBI::dbExecute(con, s)
  have <- DBI::dbGetQuery(con, "PRAGMA table_info(file)")$name
  cols <- c(fetched = "TEXT", sha256 = "TEXT", can_download = "INTEGER")
  for (col in setdiff(names(cols), have)) { # made by an older version
    DBI::dbExecute(con, sprintf("ALTER TABLE file ADD COLUMN %s %s", col, cols[[col]]))
  }
  if (!"generated_citation" %in% DBI::dbGetQuery(con, "PRAGMA table_info(dataset)")$name) {
    DBI::dbExecute(con, "ALTER TABLE dataset ADD COLUMN generated_citation TEXT")
  }
  con
}

# what ggp_cite() reads from a dataset's page: sync does not know it
STUDY <- c("title", "country_name", "colectica_url", "collected_from", "collected_to")

now_utc <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%S+00:00", tz = "UTC")

#' Insert or refresh a dataset (keeping its id) and its files (keeping local_path)
#' @noRd
db_upsert <- function(con, slug, d) {
  p <- describe(slug, d)
  version <- if (is.na(d$version)) p$version else d$version
  nm <- naming(p, slug, version)
  row <- list(
    slug = slug, project = p$project, round = p$round, series = p$series, wave = p$wave,
    country = p$country, country_name = d$country_name, version = version,
    is_latest = as.integer(is.na(p$version)), upcoming = as.integer(p$upcoming), title = d$title,
    collected_from = d$collected_from, collected_to = d$collected_to,
    colectica_url = d$colectica_url, page_url = d$page_url %||% paste0(ggp_base(), FILES_PATH),
    rel_dir = nm$rel_dir, stem = nm$stem, synced_at = now_utc()
  )
  cols <- setdiff(names(row), c("slug", STUDY))
  kept <- c(STUDY, "generated_citation") # while the slug is the same release
  sets <- paste(c(sprintf("%s=excluded.%s", cols, cols),
                  sprintf("%s=CASE WHEN version IS excluded.version THEN %s END", kept, kept)), collapse = ", ")
  DBI::dbExecute(con, sprintf("INSERT INTO dataset(%s) VALUES(%s) ON CONFLICT(slug) DO UPDATE SET %s",
                              paste(names(row), collapse = ", "), paste0(":", names(row), collapse = ", "), sets),
                 params = row)
  id <- DBI::dbGetQuery(con, "SELECT id FROM dataset WHERE slug = ?", params = list(slug))$id
  for (f in d$files) {
    DBI::dbExecute(con, "INSERT INTO file(download_id, dataset_id, label, size_mb, url, sha256, can_download)
                         VALUES(?,?,?,?,?,?,?) ON CONFLICT(download_id) DO UPDATE SET dataset_id=excluded.dataset_id,
                         label=excluded.label, size_mb=excluded.size_mb, url=excluded.url, sha256=excluded.sha256,
                         can_download=excluded.can_download",
                   params = list(f$download_id, id, f$label, f$size_mb, f$url, f$sha256 %||% NA_character_,
                                 if (is.null(f$can_download)) NA_integer_ else as.integer(f$can_download)))
  }
  if (length(d$files)) { # a file replaced in the catalogue
    keep <- vapply(d$files, \(f) f$download_id, integer(1))
    DBI::dbExecute(con, sprintf("DELETE FROM file WHERE dataset_id = ? AND download_id NOT IN (%s)",
                                paste(rep("?", length(keep)), collapse = ",")), params = c(list(id), as.list(keep)))
  }
  invisible()
}

#' Remove datasets and files absent from the current API catalogue
#' @noRd
db_prune <- function(con, slugs) {
  slugs <- unique(as.character(slugs))
  slugs <- slugs[!is.na(slugs) & nzchar(slugs)]
  if (!length(slugs)) {
    cli::cli_abort("refusing to empty the catalogue", class = "ggp_error")
  }
  marks <- paste(rep("?", length(slugs)), collapse = ",")
  stale <- sprintf("(SELECT id FROM dataset WHERE slug NOT IN (%s))", marks)
  DBI::dbExecute(con, paste("DELETE FROM file WHERE dataset_id IN", stale), params = as.list(slugs))
  DBI::dbExecute(con, sprintf("DELETE FROM dataset WHERE slug NOT IN (%s)", marks), params = as.list(slugs))
  invisible()
}

#' Replace the stored citations by found (see parse_citations)
#' @noRd
db_save_citations <- function(con, found) {
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "DELETE FROM citation")
    DBI::dbAppendTable(con, "citation", found)
  })
  invisible()
}

#' Store what the dataset pages say: a list of parse_dataset() results, named by dataset id
#'
#' A release whose page has no link to Colectica gets the one of another release of the same country and wave: it is
#' the same study.
#' @noRd
db_save_studies <- function(con, studies) {
  DBI::dbWithTransaction(con, {
    for (id in names(studies)) {
      DBI::dbExecute(con, sprintf("UPDATE dataset SET %s WHERE id = :id", paste(sprintf("%s = :%s", STUDY, STUDY), collapse = ", ")),
                     params = c(studies[[id]][STUDY], list(id = as.integer(id))))
    }
    DBI::dbExecute(con, "UPDATE dataset SET colectica_url = (SELECT o.colectica_url FROM dataset o WHERE o.project =
                         dataset.project AND o.round = dataset.round AND o.wave = dataset.wave AND o.country =
                         dataset.country AND o.colectica_url IS NOT NULL ORDER BY o.is_latest DESC, o.id DESC LIMIT 1)
                         WHERE colectica_url IS NULL")
  })
  invisible()
}

#' Record the folder and what is in it: `kept` (datafile types, "raw", "meta")
#' @noRd
db_mark_downloaded <- function(con, download_id, rel_path, kept) {
  DBI::dbExecute(con, "UPDATE file SET local_path=?, fetched=?, downloaded_at=? WHERE download_id=?",
                 params = list(rel_path, paste(sort(unique(kept)), collapse = " "), now_utc(), download_id))
  invisible()
}

#' '3-7,10' as list(c(3, 7), c(10, 10)); a reversed range '7-3' is read as 3-7
#' @noRd
parse_ids <- function(spec) {
  lapply(strsplit(spec, ",")[[1]], \(part) {
    bounds <- as.integer(strsplit(trimws(part), "-")[[1]])
    sort(c(bounds[1], bounds[length(bounds)]))
  })
}

norm_round <- function(v) {
  v <- tolower(as.character(v))
  r <- c(i = 1L, ii = 2L)[v]
  as.integer(ifelse(is.na(r), suppressWarnings(as.integer(v)), r))
}
norm_wave <- function(v) {
  v <- tolower(as.character(v))
  ifelse(grepl("^[0-9]+$", v), paste0("w", v), v)
}

#' Rows (one per file; datasets without a file appear once) matching all given filters
#'
#' project, round, wave and country each take one value, several values, or NULL for all. Values are
#' case-insensitive and are the names used in the download folders: project "ggs", round 2 (or "ii"),
#' wave "w1" (or 1), country "nl". A value that matches nothing is an error.
#' @noRd
db_select <- function(con, project = NULL, round = NULL, wave = NULL, country = NULL, ids = NULL,
                      all_versions = FALSE, downloadable = FALSE) {
  where <- character()
  args <- list()
  isin <- function(name, norm, vals) {
    vals <- unique(norm(unlist(vals)))
    if (!length(vals)) {
      return()
    }
    known <- DBI::dbGetQuery(con, sprintf("SELECT DISTINCT %s AS v FROM dataset WHERE %s IS NOT NULL AND %s != ''",
                                          name, name, name))$v
    bad <- setdiff(as.character(vals), as.character(known))
    if (length(known) && length(bad)) { # a typo would otherwise silently select nothing
      cli::cli_abort(c("unknown {name} {.val {bad}}", "i" = "choose from {.val {sort(as.character(known))}}"),
                     class = "ggp_error")
    }
    where <<- c(where, sprintf("d.%s IN (%s)", name, paste(rep("?", length(vals)), collapse = ",")))
    args <<- c(args, as.list(vals))
  }
  isin("project", toupper, project)
  isin("round", norm_round, round)
  isin("wave", norm_wave, wave)
  isin("country", toupper, country)
  if (length(ids)) {
    ranges <- if (is.character(ids)) parse_ids(ids) else lapply(ids, \(i) c(i, i))
    where <- c(where, paste0("(", paste(rep("d.id BETWEEN ? AND ?", length(ranges)), collapse = " OR "), ")"))
    args <- c(args, as.list(unlist(ranges)))
  }
  if (!all_versions) where <- c(where, "d.is_latest = 1")
  if (downloadable) { # a checksum-pinned link from the API, that your key may download (unknown: synced by 0.3.0)
    where <- c(where, "f.sha256 IS NOT NULL", "COALESCE(f.can_download, 1) = 1")
  }
  sql <- paste("SELECT d.*, f.download_id, f.label, f.size_mb, f.url, f.sha256, f.can_download, f.local_path, f.fetched,",
               "COALESCE(c.citation, d.generated_citation) AS citation,", # NA until ggp_cite() has run
               "(SELECT COUNT(*) FROM file WHERE dataset_id = d.id) AS n_files",
               "FROM dataset d LEFT JOIN file f ON f.dataset_id = d.id",
               "LEFT JOIN citation c ON c.round = d.round AND c.wave = d.wave AND c.country = d.country",
               "AND c.version = d.version")
  if (length(where)) sql <- paste(sql, "WHERE", paste(where, collapse = " AND "))
  DBI::dbGetQuery(con, paste(sql, "ORDER BY d.id, f.download_id"), params = if (length(args)) args)
}
