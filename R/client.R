# Access to the GGP data API: sync the catalogue, download, verify and unpack files.
USER_AGENT <- paste0("ggpclient/", utils::packageVersion("ggpclient"))

# run a step of the client in a background R process (mirai): the console stays free, several steps can run at once
utils::globalVariables(c("run", "a")) # the names inside the mirai expression

# what the background process runs: the same client, rebuilt from its settings (a connection cannot be sent)
async_run <- function(dir, api_key, concurrency, force, fn, args, base) {
  options(ggpclient.base = base)
  q <- ggpclient::ggp_client(dir, api_key = api_key, concurrency = concurrency, force = force, auto_sync = FALSE)
  do.call(getExportedValue("ggpclient", fn), c(list(q), args))
}

# run a step of the client in a background R process (mirai): the console stays free, several steps can run at once.
# A step that fails comes back as a mirai error value (see mirai::is_error_value), not as a ggp_result.
async_step <- function(p, fn, args) {
  if (!requireNamespace("mirai", quietly = TRUE)) {
    cli::cli_abort("{.code async = TRUE} needs the mirai package", class = "ggp_error")
  }
  mirai::mirai(do.call(run, a), run = async_run,
               a = list(dir = p$dir, api_key = p$api_key(), concurrency = p$concurrency, force = p$force, fn = fn,
                        args = args, base = ggp_base())) # the rows are chosen here and sent along: no second sync
}

#' A client for the GGP data API
#'
#' Holds the catalogue (`data_dir/catalogue.sqlite`), the files you chose, and your API key. Making it syncs the
#' catalogue from the API ([ggp_sync()]); if the API cannot be reached the catalogue on disk is used, with a warning, and
#' a key the API refuses is an error.
#'
#' The steps choose the files; pass the client to them with the pipe. A step without filters works on the last choice; before any choice, [ggp_preprocess()], [ggp_consolidate()] and
#' [ggp_stata()] work on everything already downloaded. The client changes in place: `ggp_rows(p)` shows the rows as
#' they are after the last step.
#'
#' Steps are logged to
#' `data_dir/ggpclient.log`; set `options(ggpclient.verbose = TRUE)` to see every line on screen too. Downloads go to
#' `data_dir/download/raw`, FFS conversions and parquet files to `data_dir/download/processed`, stacked files to
#' `data_dir/download/consolidated`; the catalogue and log stay in `data_dir`.
#'
#' @param data_dir Where everything is kept.
#' @param api_key Your personal API key, created on the portal under your account. Default: the `GGP_API_KEY`
#'   environment variable, the better place for it, else `GGP_API_KEY` in a `.env` file in the working directory.
#'   Without a key, [ggp_sync()] lists the public catalogue and only its open files can be downloaded. It works like a password: it is never logged, stored or shown, and is sent to
#'   the GGP API only.
#' @param concurrency How many downloads, and how many files processed, at a time.
#' @param force Download and process again, overwriting files that already exist. By default existing files are never
#'   touched.
#' @param auto_sync Sync the catalogue now (default). `FALSE` uses the catalogue on disk as it is.
#' @return A `ggp_client`.
#' @examples
#' \dontrun{
#' p <- ggp_client()
#' p |> ggp_download(project = "ggs", round = 2, ext = "dta")
#' p |> ggp_preprocess()   # the files ggp_download() chose
#' p |> ggp_consolidate()
#' }
#' @export
ggp_client <- function(data_dir = "data", api_key = NULL, concurrency = 4, force = FALSE, auto_sync = TRUE) {
  if (concurrency < 1) {
    cli::cli_abort("{.arg concurrency} must be 1 or more", class = "ggp_error") # 0 would wait forever
  }
  dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
  p <- new.env(parent = emptyenv())
  p$dir <- data_dir
  p$downloads <- file.path(data_dir, "download", "raw")
  p$processed <- file.path(data_dir, "download", "processed")
  p$consolidated <- file.path(data_dir, "download", "consolidated")
  key <- if (is.null(api_key) || is.na(api_key)) Sys.getenv("GGP_API_KEY", "") else api_key
  key <- trimws(key)
  if (!nzchar(key)) key <- key_from_env_file()
  p$api_key <- local({ # a function, so that printing or str() of the client never shows the key
    k <- key
    function() k
  })
  p$concurrency <- concurrency
  p$force <- force
  p$filters <- NULL # the last choice of files, as arguments of db_select; NULL: none yet
  p$con <- db_connect(file.path(data_dir, "catalogue.sqlite"))
  p$log <- file.path(data_dir, "ggpclient.log")
  reg.finalizer(p, \(e) try(DBI::dbDisconnect(e$con), silent = TRUE), onexit = TRUE)
  class(p) <- "ggp_client"
  if (auto_sync) {
    tryCatch(ggp_sync(p), error = \(e) {
      if (inherits(e, "ggp_api_key_error") || !nrow(db_select(p$con, all_versions = TRUE))) stop(e)
      ggp_log(p$log, "warning", "sync failed, using the catalogue on disk: %s", conditionMessage(e))
    })
  }
  refresh(p)
  p
}

#' GGP_API_KEY from a .env file (lines NAME=value, spaces and quotes allowed), else NA
#' @noRd
key_from_env_file <- function(path = ".env") {
  lines <- tryCatch(suppressWarnings(readLines(path, warn = FALSE, encoding = "UTF-8")), error = \(e) character())
  m <- regmatches(lines, regexec("^\\s*(?:export\\s+)?GGP_API_KEY\\s*=\\s*(.*?)\\s*$", lines, perl = TRUE))
  m <- Filter(length, m)
  if (!length(m)) {
    return(NA_character_)
  }
  v <- m[[1]][2]
  q <- substr(v, 1, 1)
  if (nchar(v) >= 2 && q %in% c("'", "\"") && substr(v, nchar(v), nchar(v)) == q) {
    v <- substr(v, 2, nchar(v) - 1)
  } else {
    v <- sub("\\s+#.*$", "", v) # a comment after the value
  }
  v <- trimws(v)
  if (nzchar(v)) v else NA_character_
}

#' @export
print.ggp_client <- function(x, ...) {
  f <- Filter(length, x$filters[c("project", "round", "wave", "country", "ids")])
  what <- if (is.null(x$filters)) " downloaded" else if (!length(f)) " (all)" else
    paste0(" (", paste(names(f), vapply(f, paste, "", collapse = ","), sep = " ", collapse = ", "), ")")
  cat(sprintf("<ggp_client> %s: %d files%s\n", x$dir, nrow(ggp_rows(x)), what))
  invisible(x)
}

# the rows of the last choice that your key may download or that are downloaded already; before any choice, those
# already downloaded
refresh <- function(p) {
  if (is.null(p$filters)) {
    r <- db_select(p$con, all_versions = TRUE)
    keep <- !is.na(r$local_path)
  } else {
    r <- do.call(db_select, c(list(p$con), p$filters))
    keep <- !is.na(r$local_path) | (!is.na(r$sha256) & (is.na(r$can_download) | r$can_download != 0L))
  }
  r <- r[keep, , drop = FALSE]
  rownames(r) <- NULL
  p$rows <- r
  invisible(p)
}

# whether filters choose anything: a project, round, wave, country or ids (all_versions alone does not)
chosen <- function(f) any(lengths(f[c("project", "round", "wave", "country", "ids")]) > 0)

# the rows of a step: `rows` if given; else filters f (or everything) become the client's choice, without either the
# last choice stays. Checks the values; a download needs a choice (`required`).
step_rows <- function(p, rows, f, everything = FALSE, required = FALSE) {
  if (!is.null(rows)) {
    return(rows)
  }
  f <- Filter(Negate(is.null), f)
  if (chosen(f) || everything) {
    do.call(db_select, c(list(p$con), f)) # an error for a value that is not in the catalogue
    p$filters <- if (chosen(f)) f else list(all_versions = isTRUE(f$all_versions))
    if (required) warn_blocked(p)
  } else if (required && is.null(p$filters)) {
    cli::cli_abort(paste("choose what to download: {.arg project}, {.arg round}, {.arg wave}, {.arg country} or",
                         "{.arg ids}, or {.code all = TRUE}"), class = "ggp_error", call = NULL)
  }
  if (required) do.call(db_select, c(list(p$con), p$filters, list(downloadable = TRUE))) else refresh(p)$rows
}

# a warning that names the chosen datasets your key may not download
warn_blocked <- function(p) {
  all <- do.call(db_select, c(list(p$con), p$filters))
  blocked <- unique(all$slug[!is.na(all$sha256) & !is.na(all$can_download) & all$can_download == 0L]) # catalogue order
  if (length(blocked)) {
    ggp_log(p$log, "warning", "%d of the datasets you chose are left out of downloads, %s: %s%s",
            length(blocked), if (is.na(p$api_key())) "they need your personal API key (GGP_API_KEY)" else
              "they need an approved data agreement", paste(utils::head(blocked, 10), collapse = ", "),
            if (length(blocked) > 10) sprintf(" and %d more", length(blocked) - 10L) else "")
  }
}

#' The files a client works on
#'
#' @param p A [ggp_client()].
#' @inheritParams ggp_download
#' @return A data frame with one row per file: those of the last choice that your key may download or that are
#'   downloaded already (files that need an approved data agreement, or an API key, are left out), or, before any
#'   choice, those already downloaded. With
#'   filters: the files your key may download that they select, without changing the choice. Each row holds its
#'   dataset (`slug`, `project`, `round`, `series`, `wave`, `country`, `version`, ...), the file (`download_id`, `url`,
#'   `sha256`, `can_download`) and where it is on disk (`local_path`, `fetched`). Read from the catalogue each time, so
#'   it is current after [ggp_download()] too, also when that ran in the background.
#' @examples
#' \dontrun{
#' nrow(ggp_rows(p, project = "ggs", round = 2))  # what a download of GGS-II would get
#' ggp_rows(p)[c("slug", "local_path")]          # the last choice
#' }
#' @export
ggp_rows <- function(p, project = NULL, round = NULL, wave = NULL, country = NULL, ids = NULL, all_versions = FALSE) {
  f <- list(project = project, round = round, wave = wave, country = country, ids = ids, all_versions = all_versions)
  if (chosen(f)) {
    return(do.call(db_select, c(list(p$con), f, list(downloadable = TRUE))))
  }
  refresh(p)$rows # a background step may have changed the catalogue
}

api_request <- function(p, path) {
  req <- httr2::request(if (startsWith(path, "https://")) path else paste0(ggp_base(), path)) |>
    httr2::req_user_agent(USER_AGENT) |>
    httr2::req_timeout(60) |>
    httr2::req_error(is_error = \(resp) FALSE) # statuses are handled here
  if (!is.na(p$api_key()) && startsWith(path, "/api/")) { # not to the website's pages or DataCite
    req <- httr2::req_auth_bearer_token(req, p$api_key())
  }
  req
}

# the API's error text ({"detail": ...}), else the HTTP reason
api_detail <- function(resp) {
  d <- tryCatch(httr2::resp_body_json(resp)$detail, error = \(e) NULL)
  if (is.null(d)) httr2::resp_status_desc(resp) %|NA|% "error" else as.character(d)
}

#' The body of one API answer; transport errors, server errors and rate limits are tried three times
#' @noRd
fetch_body <- function(p, path) {
  for (attempt in 1:3) {
    resp <- tryCatch(httr2::req_perform(api_request(p, path)), error = \(e) e)
    if (inherits(resp, "error")) {
      problem <- class(resp)[1]
    } else if (httr2::resp_status(resp) == 401) {
      cli::cli_abort("{api_detail(resp)} (GGP_API_KEY)", class = c("ggp_api_key_error", "ggp_error"), call = NULL)
    } else if (httr2::resp_status(resp) < 500 && httr2::resp_status(resp) != 429) {
      if (httr2::resp_status(resp) >= 400) {
        cli::cli_abort("{path}: HTTP {httr2::resp_status(resp)}: {api_detail(resp)}", class = "ggp_error")
      }
      return(httr2::resp_body_string(resp))
    } else {
      problem <- sprintf("HTTP %d", httr2::resp_status(resp))
    }
    ggp_log(p$log, "warning", "%s: %s, attempt %d of 3", path, problem, attempt)
    if (attempt < 3) Sys.sleep(2^(attempt - 1))
  }
  cli::cli_abort("giving up on {path}: {problem}", class = "ggp_error")
}

#' Index the catalogue
#'
#' Reads the API's file list (`/api/v1/files`) and stores it in `data_dir/catalogue.sqlite`: every release of every
#' dataset, with its checksum-pinned download link. The newest release of a dataset is the dataset itself
#' (`ggs2-at-wave1`), older ones get their version (`ggs2-at-wave1-v1-0`). Without an API key the public catalogue
#' is listed; with one, also what only your key may see. Files listed without a download link (awaiting verification)
#' are left out, with a warning. A successful sync makes the catalogue a current mirror of the usable API response:
#' missing entries are removed from SQLite, but downloaded files stay on disk. A failed, empty, or unusable response
#' leaves the existing catalogue unchanged. A key the API does not accept is an error of class `ggp_api_key_error`.
#'
#' @param p A [ggp_client()].
#' @param dump A folder to save the API's answer in (`files.json`, for tests and bug reports).
#' @return A `ggp_result`: `done` is the number of datasets indexed, `skipped` the number of files left out (which,
#'   and why, in `left_out`), `found` holds what was parsed.
#' @examples
#' \dontrun{
#' ggp_sync(p)$done  # the number of datasets
#' }
#' @export
ggp_sync <- function(p, dump = NULL) {
  body <- fetch_body(p, FILES_PATH)
  if (!is.null(dump)) {
    dir.create(dump, recursive = TRUE, showWarnings = FALSE)
    writeLines(body, file.path(dump, "files.json"), useBytes = TRUE)
  }
  x <- parse_files(jsonlite::parse_json(body))
  if (!length(x$found)) {
    cli::cli_abort("the API returned no usable datasets; catalogue not changed", class = "ggp_error")
  }
  for (name in names(x$skipped)) ggp_log(p$log, "warning", "sync: %s left out: %s", name, x$skipped[[name]])
  found <- x$found
  slugs <- sort_slugs(names(found), found)
  DBI::dbWithTransaction(p$con, {
    for (slug in slugs) db_upsert(p$con, slug, found[[slug]])
    db_prune(p$con, slugs)
  })
  refresh(p)
  ggp_log(p$log, "info", "sync: indexed %d datasets (%d files), %d files left out%s", length(found),
          sum(vapply(found, \(d) length(d$files), integer(1))), length(x$skipped),
          if (is.na(p$api_key())) "; no API key: public catalogue only" else "")
  new_result("sync", length(found), length(x$skipped), found = found,
             left_out = failures(names(x$skipped), unlist(x$skipped, use.names = FALSE)))
}

# the file name of a Content-Disposition header (filename*=UTF-8''... and quoting as well), or NULL
disposition_filename <- function(header) {
  if (is.null(header) || is.na(header)) {
    return(NULL)
  }
  m <- re_match("filename\\*\\s*=\\s*[^']*'[^']*'(?<n>[^;]+)", header, ignore.case = TRUE)
  if (!is.null(m)) {
    return(utils::URLdecode(trimws(m[["n"]])))
  }
  m <- re_match("filename\\s*=\\s*(?:\"(?<q>[^\"]*)\"|(?<t>[^;]+))", header, ignore.case = TRUE)
  if (is.null(m)) NULL else trimws(paste0(m[["q"]], m[["t"]]))
}

#' The job of one worker: download one file to disk, check its SHA-256 and unpack it. Returns list(n, size) or
#' list(error)
#'
#' The link carries the checksum, so the API refuses a file that changed (HTTP 409) and a file that arrives damaged
#' fails the check here. A dropped connection, a server error or a rate limit (HTTP 429) is tried again by httr2; a
#' failed check by this loop, 3 times in all.
#' @noRd
download_one <- function(j) {
  if (is.null(j$sha256)) {
    return(list(error = "no checksum-pinned download link: run sync"))
  }
  problem <- NULL
  for (attempt in 1:3) {
    req <- httr2::request(j$url) |>
      httr2::req_user_agent(USER_AGENT) |>
      httr2::req_retry(max_tries = 5, retry_on_failure = TRUE, backoff = \(i) j$wait * 2^(i - 1),
                       is_transient = \(r) httr2::resp_status(r) == 429 || httr2::resp_status(r) >= 500) |>
      httr2::req_error(is_error = \(r) FALSE)
    if (!is.na(j$key)) req <- httr2::req_auth_bearer_token(req, j$key)
    resp <- tryCatch(httr2::req_perform(req, path = j$part), error = \(e) e)
    if (inherits(resp, "error")) {
      unlink(j$part)
      return(list(error = paste("download failed:", class(resp)[1])))
    }
    status <- httr2::resp_status(resp)
    if (status >= 400) {
      detail <- tryCatch(jsonlite::read_json(j$part)$detail, error = \(e) NULL) %||% httr2::resp_status_desc(resp)
      unlink(j$part)
      hint <- switch(as.character(status),
                     "401" = if (is.na(j$key)) " (set GGP_API_KEY to your personal API key)" else " (GGP_API_KEY)",
                     "403" = " (request access to this dataset on the portal, then run sync)",
                     "409" = " (the file changed since the last sync: run sync)", "")
      return(list(error = sprintf("HTTP %d: %s%s", status, detail %|NA|% "error", hint)))
    }
    if (identical(sha256_hex(file(j$part)), j$sha256)) {
      problem <- NULL
      break
    }
    problem <- "checksum mismatch"
    unlink(j$part)
  }
  if (!is.null(problem)) {
    return(list(error = sprintf("download failed: %s, 3 attempts", problem)))
  }
  name <- disposition_filename(httr2::resp_header(resp, "content-disposition")) %||% (j$label %|NA|% j$stem)
  size <- file.size(j$part)
  n <- tryCatch(
    if (j$ffs) {
      unpack_ffs(j$part, name, j$dest, j$stem, j$want, j$metadata, j$convert, j$force, j$converted_dir, j$log)
    } else {
      unpack_dataset(j$part, name, j$dest, j$stem, j$want, j$metadata, j$force)
    },
    error = \(e) e)
  unlink(j$part)
  if (inherits(n, "error")) {
    return(list(error = conditionMessage(n)))
  }
  if (n == 0) {
    return(list(error = sprintf("no matching files in the archive (looked for %s)", paste(sort(j$want), collapse = ", "))))
  }
  list(n = n, size = size)
}

# the download path of a stored link and the checksum it pins, or NULL: the key is only ever sent to the API
pinned_link <- function(url) {
  base <- ggp_base()
  path <- if (!is.na(url) && startsWith(url, base)) substring(url, nchar(base) + 1L) else ""
  if (!grepl(DOWNLOAD_PATH, path, perl = TRUE)) {
    return(NULL)
  }
  list(url = paste0(base, path), sha256 = sub(DOWNLOAD_PATH, "\\1", path, perl = TRUE))
}

#' Download the files
#'
#' Downloads the files you choose with the filters with your API key, checks each against its SHA-256, and unpacks
#' them under `root` (default
#' `data_dir/download/raw`). A file that was already unpacked for these options is skipped; asking for more later
#' (another `ext`, or `metadata`) downloads it again and adds the missing files to the folder. Files that already
#' exist are never overwritten, unless the client was made with `force = TRUE`.
#'
#' FFS: the `.dat`, `.sps` and `.tbl` files are kept under `root` as `ffs/<cc>/<stem>.dat` etc., and the data is
#' converted, with variable and value labels, to
#' `data_dir/download/processed/ffs/<cc>/converted_data_<dataset-stem>.<ext>`: dta and/or sav as `ext` names them,
#' else dta.
#'
#' The filters become the client's choice, which the steps after it work on. Without filters the last choice is
#' downloaded; without a last choice that is an error: choose, or pass `all = TRUE`. Files your key may not download
#' are left out, with a warning.
#'
#' @param p A [ggp_client()].
#' @param project,round,wave,country Filters: one value, several, or `NULL` for all. Case does not matter:
#'   `project = "ggs"`, `round = 2` (or `"ii"`), `wave = "w1"` (or `1`), `country = c("nl", "at")`. A value that is
#'   not in the catalogue is an error.
#' @param ids Catalogue numbers, as `"3-12,20"` or a vector.
#' @param all_versions Also superseded versions (default: the latest only).
#' @param all Every file your key may download, instead of filters.
#' @param ext The datafile type(s) to keep: `"dta"`, `"sav"`, `"csv"`, several, or `NULL` for all three.
#' @param metadata Also keep the non-data files (documentation, codebooks) from the archives.
#' @param rows,root Other rows than the client's, another folder.
#' @param async Run in a background R process (needs the mirai package) and return a mirai at once; `m[]` waits for
#'   the result. A step that fails returns an error value (`mirai::is_error_value()`), not a result. Several steps can run at the same time, for example
#'   downloads of one round while another is processed.
#' @return A `ggp_result`: the numbers `done` and `skipped`, and `failed`, a data frame with the `name` and `error` of each
#'   file that failed.
#' @examples
#' \dontrun{
#' p |> ggp_download(project = "ggs", round = 2, ext = "dta")
#' }
#' @export
ggp_download <- function(p, project = NULL, round = NULL, wave = NULL, country = NULL, ids = NULL,
                         all_versions = FALSE, all = FALSE, ext = NULL, metadata = FALSE, rows = NULL, root = NULL,
                         async = FALSE) {
  rows <- step_rows(p, rows, list(project = project, round = round, wave = wave, country = country, ids = ids,
                                  all_versions = all_versions), everything = all, required = TRUE)
  if (async) return(async_step(p, "ggp_download", list(ext = ext, metadata = metadata, rows = rows, root = root)))
  root <- root %||% p$downloads
  want <- norm_ext(ext)
  convert <- sort(intersect(want, c("dta", "sav")))  # FFS: labelled types only
  if (!length(unlist(ext)) || !length(convert)) convert <- "dta"
  meta <- if (metadata) "meta" else character()
  kept <- union(want, meta)
  ggp_log(p$log, "info", "download: %d files, keeping %s", nrow(rows), paste(sort(kept), collapse = " "))

  todo <- list()
  skipped <- 0L
  for (r in rows_of(rows)) {
    k <- if (r$project == "FFS") union(c("raw", convert), meta) else kept
    lp <- file.path(root, r$local_path)
    there <- !is.na(r$local_path) && any(startsWith(list.files(dirname(lp), all.files = TRUE), basename(lp))) # its files, or its old folder
    prev <- if (there) strsplit(r$fetched %|NA|% "", " ")[[1]] else character() # a deleted folder holds nothing
    if (!p$force && there && all(k %in% prev)) {
      skipped <- skipped + 1L
      ggp_log(p$log, "info", "skipped %s: already in %s", r$slug, r$local_path)
    } else {
      todo[[length(todo) + 1]] <- list(r = r, k = k, prev = prev)
    }
  }

  failed <- failures(character(), character())
  jobs <- lapply(todo, \(t) {
    r <- t$r
    stem <- paste0(r$stem, if (r$n_files > 1) paste0("_", r$download_id) else "")
    dest <- file.path(root, r$rel_dir) # the country folder: its files are named after the dataset, <stem>.dta
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    ggp_log(p$log, "info", "downloading %s (file %d)", r$slug, r$download_id)
    link <- pinned_link(r$url)
    list(t = t, url = link$url, sha256 = link$sha256, key = p$api_key(), wait = getOption("ggpclient.retry_wait", 2),
         label = r$label, stem = stem, ffs = r$project == "FFS", rel = paste0(r$rel_dir, "/", stem),
         dest = dest, part = file.path(dirname(dest), paste0(stem, ".part")), want = want, metadata = metadata,
         convert = convert, force = p$force, converted_dir = file.path(p$processed, r$rel_dir), log = p$log)
  })

  # each worker downloads its file and unpacks it at once, `concurrency` at a time: no pile of archives on disk.
  # Record each result as soon as it finishes, so an interrupted run keeps every completed download.
  done <- 0L
  parallel_each(jobs, download_one, p$concurrency, function(i, result) {
    j <- jobs[[i]]
    out <- result$value
    msg <- result$error %||% out$error
    if (!is.null(msg)) {
      failed <<- rbind(failed, failures(j$t$r$slug, msg))
      ggp_log(p$log, "error", "failed %s: %s", j$t$r$slug, msg)
    } else {
      keep <- c(j$t$k, if (identical(j$rel, j$t$r$local_path)) j$t$prev)
      db_mark_downloaded(p$con, j$t$r$download_id, j$rel, keep)
      done <<- done + 1L
      ggp_log(p$log, "info", "downloaded %s: %.1f MB, %d files kept in %s", j$t$r$slug, out$size / 1e6, out$n, j$rel)
    }
  })
  ggp_log(p$log, "info", "download: %d done, %d skipped, %d failed", done, skipped, nrow(failed))
  refresh(p) # local_path and fetched changed
  new_result("download", done, skipped, failed)
}

#' Save the downloaded data as parquet
#'
#' Saves the downloaded datafiles you choose (default: the client's rows, see [ggp_client()]) as parquet in
#' `data_dir/download/processed`, one file per datafile at the same path as in `download/raw`, `concurrency` at a
#' time (in background processes). Next to each parquet of a Stata or SPSS file goes a `.meta.json` with
#' its variable and value labels. The columns `ggp_project`, `ggp_round`, `ggp_series`, `ggp_wave`, `ggp_country`,
#' `ggp_version` and `ggp_file` say where each row came from. Existing files are kept unless the client has
#' `force = TRUE`.
#'
#' @param p A [ggp_client()].
#' @inheritParams ggp_download
#' @param rows Other rows than the client's.
#' @param async Run in a background R process (needs the mirai package) and return a mirai at once; `m[]` waits for
#'   the result. A step that fails returns an error value (`mirai::is_error_value()`), not a result. Several steps can run at the same time, for example
#'   downloads of one round while another is processed.
#' @return A `ggp_result`: the numbers `done` and `skipped`, and `failed`, a data frame with the `name` and `error` of each
#'   file that failed.
#' @examples
#' \dontrun{
#' p |> ggp_preprocess()                            # the last choice
#' p |> ggp_preprocess(project = "ggs", round = 2)  # or choose
#' }
#' @export
ggp_preprocess <- function(p, project = NULL, round = NULL, wave = NULL, country = NULL, ids = NULL,
                           all_versions = FALSE, rows = NULL, async = FALSE) {
  rows <- step_rows(p, rows, list(project = project, round = round, wave = wave, country = country, ids = ids,
                                  all_versions = all_versions))
  if (async) return(async_step(p, "ggp_preprocess", list(rows = rows)))
  preprocess_rows(rows, p$downloads, p$processed, p$force, p$concurrency, p$log)
}

#' Stack the countries of each round and wave
#'
#' Stacks the preprocessed files you choose (default: the client's rows, see [ggp_client()]) per series and wave into
#' `data_dir/download/consolidated/<series>_<wave>.parquet` (for example `ggs-ii_w1.parquet`), with the harmonized
#' labels in `<series>_<wave>.meta.json`. Columns are matched by name; a column a country lacks is `NA` there, and
#' a column with different types gets the type that holds both. Variables named after one country (such as
#' `aut01a_2101` for Austria) are left out. An existing result is kept while it holds exactly these files and is
#' newer than all of them.
#'
#' The labels are harmonized over the countries, each country voting once: a variable gets the label most countries
#' use; a value gets the label more than half of the countries use, else all labels joined with `" / "`. Codes never
#' change. `original_labels` in the meta file lists every wording and the files that use it.
#'
#' One group is held in memory at a time: GGS-II wave 1 (185,660 rows, 4,001 columns) needs about 6 GB.
#'
#' @param p A [ggp_client()].
#' @inheritParams ggp_download
#' @param rows Other rows than the client's.
#' @param async Run in a background R process (needs the mirai package) and return a mirai at once; `m[]` waits for
#'   the result. A step that fails returns an error value (`mirai::is_error_value()`), not a result. Several steps can run at the same time, for example
#'   downloads of one round while another is processed.
#' @return A `ggp_result`: the numbers `done` and `skipped`, and `failed`, a data frame with the `name` and `error` of each
#'   file that failed.
#' @examples
#' \dontrun{
#' p |> ggp_consolidate()                            # the last choice
#' p |> ggp_consolidate(project = "ggs", round = 2)  # or choose
#' }
#' @export
ggp_consolidate <- function(p, project = NULL, round = NULL, wave = NULL, country = NULL, ids = NULL,
                            all_versions = FALSE, rows = NULL, async = FALSE) {
  rows <- step_rows(p, rows, list(project = project, round = round, wave = wave, country = country, ids = ids,
                                  all_versions = all_versions))
  if (async) return(async_step(p, "ggp_consolidate", list(rows = rows)))
  consolidate_rows(rows, p$downloads, p$processed, p$consolidated, p$force, p$log)
}

#' Write the consolidated data as Stata files
#'
#' Writes `<series>_<wave>.dta` next to each consolidated parquet, with the variable and value labels of its
#' `.meta.json` applied. Stata labels whole numbers only, so value labels go on whole-number columns. Kept while newer
#' than the parquet, unless the client has `force = TRUE`. Each file is held whole in memory while it is written:
#' keep `concurrency` at 1 for the large waves (two at once can need 20 GB).
#'
#' @param p A [ggp_client()].
#' @inheritParams ggp_download
#' @param rows Other rows than the client's.
#' @param concurrency Files at a time (default 1).
#' @param async Run in a background R process (needs the mirai package) and return a mirai at once; `m[]` waits for
#'   the result. A step that fails returns an error value (`mirai::is_error_value()`), not a result. Several steps can run at the same time, for example
#'   downloads of one round while another is processed.
#' @return A `ggp_result`: the numbers `done` and `skipped`, and `failed`, a data frame with the `name` and `error` of each
#'   file that failed.
#' @examples
#' \dontrun{
#' p |> ggp_stata()                            # the last choice
#' p |> ggp_stata(project = "ggs", round = 2)  # or choose
#' }
#' @export
ggp_stata <- function(p, project = NULL, round = NULL, wave = NULL, country = NULL, ids = NULL,
                      all_versions = FALSE, rows = NULL, concurrency = 1, async = FALSE) {
  rows <- step_rows(p, rows, list(project = project, round = round, wave = wave, country = country, ids = ids,
                                  all_versions = all_versions))
  if (async) return(async_step(p, "ggp_stata", list(rows = rows, concurrency = concurrency)))
  names <- names(consolidation_groups(rows, p$downloads, p$processed))
  files <- file.path(p$consolidated, paste0(names, ".parquet"))
  stata_files(files[file.exists(files)], p$force, concurrency, p$log)
}

#' How to cite the downloaded datasets
#'
#' Reads the citations and the links to the studies on [Colectica](https://ggp.colectica.org) into the catalogue, for all
#' datasets, and returns the downloaded ones you choose.
#'
#' The citation is the one on the GGP's
#' [citation guidelines page](https://www.ggp-i.org/data/citation-guidelines/), with the DOI of DataCite if it has none.
#' The page lists GGS-II only, and not every release. The others get a citation in the same format, made from DataCite
#' and the study description on the dataset's own GGP page. The authors are the creators of the study on Colectica, as of
#' December 2026. Studies without creators there (FFS, the pilots and a few others) have the programme as author, and the
#' year is "n.d." if it is not known. Check these before you publish.
#'
#' The first time this reads the page of every dataset, which takes a minute; after that only those of new releases
#' (all with `ggp_client(force = TRUE)`). If the guidelines page cannot be read, what was read earlier is used, with a
#' warning.
#'
#' @param p A [ggp_client()].
#' @inheritParams ggp_download
#' @return A data frame like that of [ggp_rows()], with one row for each downloaded dataset you choose (default: the
#'   client's rows, see [ggp_client()]). `generated_citation` is `NA` if the `citation` is the GGP's own, and
#'   `colectica_url` if the GGP links no study (FFS, the pilots and a few others).
#' @examples
#' \dontrun{
#' ggp_cite(p)[c("stem", "citation", "colectica_url")]
#' writeLines(na.omit(ggp_cite(p, project = "ggs", round = 2)$citation))
#' }
#' @export
ggp_cite <- function(p, project = NULL, round = NULL, wave = NULL, country = NULL, ids = NULL, all_versions = FALSE) {
  x <- tryCatch({
    x <- parse_citations(fetch_body(p, CITATIONS_PATH))
    if (is.null(x$found)) cli::cli_abort("no citations found on {ggp_base()}{CITATIONS_PATH}", class = "ggp_error")
    x
  }, error = \(e) {
    if (!DBI::dbGetQuery(p$con, "SELECT COUNT(*) AS n FROM citation")$n) stop(e)
    ggp_log(p$log, "warning", "cite: using the citations read earlier: %s", conditionMessage(e))
    NULL
  })
  if (!is.null(x)) {
    for (text in names(x$skipped)) ggp_log(p$log, "warning", "cite: left out: %s: %s", x$skipped[[text]], text)
    link_studies(p, x$found)
  }
  rows <- step_rows(p, NULL, list(project = project, round = round, wave = wave, country = country, ids = ids,
                                  all_versions = all_versions))
  rows <- rows[!is.na(rows$local_path) & !duplicated(rows$slug), , drop = FALSE]
  rownames(rows) <- NULL
  rows
}

# store the page's citations (found) and the study of every dataset, and generate the citations missing
link_studies <- function(p, found) {
  datacite <- tryCatch(parse_datacite(fetch_body(p, DATACITE_URL)), error = \(e) {
    ggp_log(p$log, "warning", "cite: no DOIs added, DataCite cannot be read: %s", conditionMessage(e))
    list()
  })
  db_save_citations(p$con, add_dois(found, datacite))
  todo <- DBI::dbGetQuery(p$con, paste("SELECT id, slug FROM dataset", if (!p$force) "WHERE title IS NULL", "ORDER BY id"))
  ggp_log(p$log, "info", "cite: reading the pages of %d datasets", nrow(todo))
  reqs <- lapply(todo$slug, \(s) httr2::req_retry(api_request(p, paste0("/dataset/", s, "/")), max_tries = 3))
  resps <- httr2::req_perform_parallel(reqs, on_error = "continue", progress = FALSE, max_active = p$concurrency)
  studies <- list()
  for (i in seq_along(resps)) {
    ok <- inherits(resps[[i]], "httr2_response") && httr2::resp_status(resps[[i]]) == 200
    study <- if (ok) parse_dataset(httr2::resp_body_string(resps[[i]]))
    if (is.null(study)) {
      ggp_log(p$log, "warning", "cite: no study information for %s: its page cannot be read", todo$slug[i])
    } else {
      studies[[as.character(todo$id[i])]] <- study
    }
  }
  db_save_studies(p$con, studies)
  sources <- utils::modifyList(study_authors(), datacite)
  known <- release_key(found$round, found$wave, found$country, found$version)
  DBI::dbWithTransaction(p$con, for (r in rows_of(DBI::dbGetQuery(p$con, "SELECT * FROM dataset"))) {
    new <- if (release_key(r$round, r$wave, r$country, r$version) %in% known) NA_character_ else generate_citation(r, sources)
    DBI::dbExecute(p$con, "UPDATE dataset SET generated_citation = ? WHERE id = ?", params = list(new, r$id))
  })
}

#' Convert one FFS dataset to Stata or SPSS
#'
#' Reads an FFS `.dat` with the layout and labels of its `.sps` and saves it, with variable and value labels, next
#' to the `.sps`. Every `$` in a variable name becomes `_` (Stata does not allow `$`), and names are lower case
#' (`IND01$01` becomes `ind01_01`). Missing value codes stay in the data; sav also marks them as missing, as SPSS would.
#'
#' @param sps The `.sps` file; its `.dat` is the one of the same name, or the only one next to it.
#' @param ext `"dta"`, `"sav"`, `"csv"` (codes only), or several.
#' @param force Overwrite existing files.
#' @return The files written, invisibly.
#' @examples
#' \dontrun{
#' ggp_convert_ffs("AUSTRIA.SPS", ext = c("dta", "sav"))
#' }
#' @export
ggp_convert_ffs <- function(sps, ext = "dta", force = FALSE) {
  d <- lower_case(read_ffs(sps, dat_of(sps)), basename(sps))
  targets <- file.path(dirname(sps), paste0(tools::file_path_sans_ext(basename(sps)), ".", norm_ext(ext)))
  for (t in targets) write_data(d$df, d$meta, t, force)
  invisible(targets)
}
