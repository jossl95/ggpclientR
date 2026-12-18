read_text <- function(path) rawToChar(readBin(path, "raw", file.size(path)))

test_that("a client syncs, and the steps choose the files", {
  local_api()
  d <- withr::local_tempdir()
  p <- suppressMessages(ggp_client(d, KEY))  # syncs
  expect_equal(DBI::dbGetQuery(p$con, "SELECT COUNT(*) AS n FROM dataset")$n, 5L)
  expect_null(p$filters)
  expect_equal(nrow(ggp_rows(p)), 0L)  # nothing chosen, nothing downloaded
  expect_output(print(p), "0 files downloaded")
  chosen <- list(project = "ggs", round = 2, wave = 1, country = c("at", "nl"))
  expect_equal(do.call(ggp_rows, c(list(p), chosen))$slug, "ggs2-at-wave1")  # a look: NL needs an agreement
  expect_null(p$filters)  # looking does not choose
  expect_error(ggp_download(p), "choose what to download")
  expect_error(ggp_download(p, country = "xx"), "unknown country")
  r <- suppressMessages(do.call(ggp_download, c(list(p), chosen, list(ext = "dta"))))
  expect_equal(c(r$done, r$skipped, nrow(r$failed)), c(1L, 0L, 0L))
  expect_equal(ggp_rows(p)$slug, "ggs2-at-wave1")  # the choice
  expect_output(print(p), "1 files (project ggs, round 2, wave 1, country at,nl)", fixed = TRUE)
  r <- suppressMessages(ggp_download(p, ext = "dta"))  # no filters: the last choice
  expect_equal(c(r$done, r$skipped), c(0L, 1L))
  expect_equal(ggp_rows(ggp_client(d, KEY, auto_sync = FALSE))$slug, "ggs2-at-wave1")  # a new client: what is downloaded
  expect_match(read_text(file.path(d, "ggpclient.log")),
               "WARNING 1 of the datasets you chose are left out of downloads, they need an approved data agreement",
               fixed = TRUE)
  expect_equal(formals(ggp_client)$data_dir, "data")
  expect_error(ggp_client(d, concurrency = 0), "concurrency")
  expect_false(grepl(KEY, paste(capture.output(str(p), print(p)), collapse = "\n"), fixed = TRUE))  # never shows the key
})

test_that("without the API the catalogue on disk is used", {
  local_api()
  d <- withr::local_tempdir()
  down <- list(ggpclient.base = "http://127.0.0.1:9")  # nothing listens there
  expect_error(withr::with_options(down, suppressMessages(ggp_client(d, KEY))), "giving up")  # nothing on disk yet
  expect_equal(nrow(ggp_rows(suppressMessages(ggp_client(d, KEY)), project = "ggs")), 1L)
  p <- withr::with_options(down, suppressMessages(ggp_client(d, KEY)))  # synced before: used as it is
  expect_equal(nrow(ggp_rows(p, project = "ggs")), 1L)
  expect_match(read_text(file.path(d, "ggpclient.log")), "WARNING sync failed, using the catalogue on disk")
})

test_that("sync indexes the catalogue, download unpacks it, and every step can be repeated", {
  local_api()
  d <- withr::local_tempdir()
  p <- ggp_client(d, KEY, concurrency = 2, auto_sync = FALSE)  # 5 downloads in 3 batches
  s <- suppressMessages(ggp_sync(p))
  expect_equal(c(s$done, s$skipped), c(5L, 2L))  # FR awaits verification, ../evil is no folder name
  expect_equal(s$left_out$name, c("ggs2-fr-wave1 1.0 (file 99)", "../evil 1.0 (file 98)"))
  con <- p$con
  all <- db_select(con, all_versions = TRUE)  # ids follow project, round, wave, country: FFS first, then GGS-II
  ids <- stats::setNames(all$id, all$slug)
  expect_equal(ids[!duplicated(names(ids))],
               c("ffs-us-thefamilyandfertilitysurvey" = 1L, "ggs2-at-wave1" = 2L, "ggs2-at-wave1-v1-0" = 3L,
                 "ggs2-nl-wave1" = 4L, "teaching-xt-starter" = 5L))
  slugs <- \(...) db_select(con, ...)$slug
  expect_equal(slugs(), c("ffs-us-thefamilyandfertilitysurvey", "ggs2-at-wave1", "ggs2-nl-wave1",
                          "teaching-xt-starter", "teaching-xt-starter"))  # one row per file: two for teaching
  expect_equal(slugs(country = "nl"), slugs(country = "NL"))  # one value, any case
  expect_equal(slugs(country = c("nl", "at")), c("ggs2-at-wave1", "ggs2-nl-wave1"))
  expect_equal(slugs(project = "teaching", wave = "starter"), rep("teaching-xt-starter", 2))
  expect_equal(slugs(round = "ii"), slugs(round = 2))
  expect_error(db_select(con, round = 1), "unknown round")  # no GGS-I in this catalogue
  expect_error(db_select(con, country = c("nl", "xx")), "unknown country")

  # NL needs an agreement (can_download false): listed, but not downloadable
  expect_equal(db_select(con, country = "nl")$can_download, 0L)
  expect_equal(slugs(country = c("nl", "at"), downloadable = TRUE), "ggs2-at-wave1")

  dl <- file.path(d, "dl")
  r <- suppressMessages(ggp_download(p, rows = db_select(con, downloadable = TRUE), root = dl))
  expect_equal(c(r$done, r$skipped, nrow(r$failed)), c(4L, 0L, 0L))

  at_dir <- file.path(dl, "ggs-ii/w1/at")  # the country folder: files named after the dataset
  ffs_dir <- file.path(dl, "ffs/us")
  conv_dir <- file.path(d, "download/processed/ffs/us")
  expect_equal(tree(at_dir), c("ggs2_w1_at_v1.1.dta", "ggs2_w1_at_v1.1.sav"))
  expect_equal(tree(ffs_dir), c("ffs_us.dat", "ffs_us.sps", "ffs_us.tbl"))  # FFS: raw here
  expect_equal(tree(conv_dir), "converted_data.dta")  # and converted (dta by default) in download/processed
  sps <- read_text(file.path(ffs_dir, "ffs_us.sps"))  # rewritten: names with _, FILE= the new .dat
  expect_true(startsWith(sps, "DATA LIST FILE='ffs_us.dat' records=2\r\n"))
  expect_true(grepl("V004_01  15-16", sps, fixed = TRUE) && grepl("\r\n V005_01\r\n", sps, fixed = TRUE))
  expect_true(grepl('"Caseweight in US$"', sps, fixed = TRUE) && !grepl("$01", sps, fixed = TRUE))
  expect_equal(read_text(file.path(ffs_dir, "ffs_us.tbl")), "TABLE 4 BY IND01_01\r\nincome US$ 100\r\n")  # names only
  expect_equal(read_text(file.path(at_dir, "ggs2_w1_at_v1.1.dta")), "dta")
  got <- DBI::dbGetQuery(con, "SELECT local_path, fetched FROM file WHERE download_id = 95")
  expect_equal(unlist(got, use.names = FALSE), c("ggs-ii/w1/at/ggs2_w1_at_v1.1", "csv dta sav"))
  expect_length(list.files(d, pattern = "\\.part$", recursive = TRUE, all.files = TRUE), 0)

  withr::local_envvar(GGP_API_KEY = KEY)
  again <- function(force = FALSE, ...) {  # a new client: the key comes from the environment
    r <- suppressMessages(ggp_download(ggp_client(d, force = force), root = dl, all = TRUE, ...))
    c(r$done, r$skipped)
  }
  expect_equal(tree(file.path(dl, "teaching/starter/xt")),
               c("teaching_starter_xt_v1.0_117.dta", "teaching_starter_xt_v1.0_150.dta"))  # two files: the id tells them apart
  expect_equal(again(), c(0, 4))  # same request: nothing to do
  expect_equal(again(ext = "dta"), c(0, 4))  # a subset for the others; FFS already has its dta
  expect_equal(again(ext = "csv"), c(0, 4))  # FFS converts to dta or sav only: csv means its default dta
  expect_equal(again(ext = "sav"), c(1, 3))  # FFS converted to sav as well
  expect_equal(tree(conv_dir), c("converted_data.dta", "converted_data.sav"))
  writeBin(charToRaw("my edits"), file.path(at_dir, "ggs2_w1_at_v1.1.dta"))
  expect_equal(again(metadata = TRUE), c(4, 0))
  expect_equal(read_text(file.path(at_dir, "ggs2_w1_at_v1.1.dta")), "my edits")  # fetched again for the docs: file kept
  expect_equal(tree(at_dir), c("ggs2_w1_at_v1.1.dta", "ggs2_w1_at_v1.1.sav", "ggs2_w1_at_v1.1/docs/Codebook.pdf"))  # documents: a folder
  expect_equal(tree(ffs_dir), c("docs/readme.txt", "ffs_us.dat", "ffs_us.sps", "ffs_us.tbl"))
  expect_length(list.files(dirname(ffs_dir), pattern = "^\\.unpack-", all.files = TRUE), 0)  # the temporary folder is gone
  expect_equal(again(metadata = TRUE), c(0, 4))
  expect_equal(again(force = TRUE), c(4, 0))  # force: everything again, existing files overwritten
  expect_equal(read_text(file.path(at_dir, "ggs2_w1_at_v1.1.dta")), "dta")
  unlink(ffs_dir, recursive = TRUE)  # raw files deleted by hand: downloaded again
  expect_equal(again(), c(1, 3))
  expect_equal(again(ext = "dta"), c(0, 4))  # no ext converts to dta too
  expect_true("ffs_us.dat" %in% tree(ffs_dir) && "converted_data.dta" %in% tree(conv_dir))

  # every run is in the log next to the data, the key never is
  text <- read_text(file.path(d, "ggpclient.log"))
  for (line in c("INFO sync: indexed 5 datasets (6 files), 2 files left out",
                 "WARNING sync: ggs2-fr-wave1 1.0 (file 99) left out: no checksum-pinned download link",
                 "INFO downloaded ggs2-at-wave1: ", "files kept in ggs-ii/w1/at/ggs2_w1_at_v1.1",
                 paste("WARNING 1 of the datasets you chose are left out of downloads, they need an approved",
                       "data agreement: ggs2-nl-wave1"),
                 "INFO skipped ffs-us-thefamilyandfertilitysurvey: already in ffs/us/ffs_us")) {
    expect_true(grepl(line, text, fixed = TRUE), info = line)
  }
  for (f in list.files(d, all.files = TRUE, no.. = TRUE, full.names = TRUE)) {  # the catalogue too
    if (!dir.exists(f)) expect_length(grepRaw(KEY, readBin(f, "raw", file.size(f)), fixed = TRUE), 0)
  }
})

test_that("an ext without matches fails and leaves no folder", {
  local_api()
  d <- withr::local_tempdir()
  p <- suppressMessages(ggp_client(d, KEY))
  r <- suppressMessages(ggp_download(p, country = "at", root = file.path(d, "dl"), ext = "csv"))
  expect_equal(r$done, 0L)
  expect_match(r$failed$error, "looked for csv")
  expect_false(dir.exists(file.path(d, "dl/ggs-ii/w1/at/ggs2_w1_at_v1.1")))
  expect_true(is.na(DBI::dbGetQuery(p$con, "SELECT local_path FROM file WHERE download_id = 95")[[1]]))
})

test_that("without a key, sync works and downloads say what is missing", {
  local_api()
  d <- withr::local_tempdir()
  withr::local_dir(d)  # no .env here
  p <- suppressMessages(ggp_client(d))
  expect_equal(suppressMessages(ggp_download(p, project = "ggs"))$done, 0L)
  expect_equal(nrow(ggp_rows(p)), 0L)  # listed, but nothing may be downloaded
  r <- suppressMessages(ggp_download(p, rows = db_select(p$con, country = "at"), ext = "dta"))  # tried anyway
  expect_equal(r$done, 0L)
  expect_match(r$failed$error, "A personal API key is required. (set GGP_API_KEY", fixed = TRUE)
  text <- read_text(file.path(d, "ggpclient.log"))
  expect_match(text, "indexed 5 datasets")
  expect_match(text, "no API key: public catalogue only")
  expect_match(text, "left out of downloads, they need your personal API key (GGP_API_KEY): ggs2-at-wave1, ggs2-nl-wave1",
               fixed = TRUE)
})

test_that("a file without an agreement says why if tried", {
  local_api()
  d <- withr::local_tempdir()
  p <- suppressMessages(ggp_client(d, KEY))
  expect_equal(nrow(ggp_rows(p, country = "nl")), 0L)
  r <- suppressMessages(ggp_download(p, rows = db_select(p$con, country = "nl")))  # tried anyway: the API refuses
  expect_match(r$failed$error, "HTTP 403: Sign the data agreement for this dataset first. (request access", fixed = TRUE)
})

test_that("the key comes from a .env file if not set", {
  withr::local_envvar(GGP_API_KEY = NA)
  d <- withr::local_tempdir()
  withr::local_dir(d)
  expect_true(is.na(key_from_env_file()))  # no .env
  for (line in c(paste0("GGP_API_KEY=", KEY), paste0("GGP_API_KEY = ", KEY), sprintf('export GGP_API_KEY="%s"', KEY),
                 sprintf("GGP_API_KEY='%s'  ", KEY), paste0("GGP_API_KEY=", KEY, "  # mine"))) {
    writeLines(c("# keys", "OTHER=x", line), ".env")
    expect_equal(key_from_env_file(), KEY, info = line)
  }
  expect_equal(ggp_client(file.path(d, "x"), auto_sync = FALSE)$api_key(), KEY)
  expect_equal(ggp_client(file.path(d, "x"), "given", auto_sync = FALSE)$api_key(), "given")  # an argument or GGP_API_KEY first
  withr::local_envvar(GGP_API_KEY = "from-env")
  expect_equal(ggp_client(file.path(d, "x"), auto_sync = FALSE)$api_key(), "from-env")
  writeLines("GGP_API_KEY=", ".env")
  expect_true(is.na(key_from_env_file()))
})

test_that("a wrong key stops sync and is never shown", {
  local_api()
  d <- withr::local_tempdir()
  e <- expect_error(ggp_client(d, "wr0ng-k3y"), "Invalid or expired API key", class = "ggp_api_key_error")  # it syncs
  expect_false(grepl("wr0ng", conditionMessage(e)))
  log <- file.path(d, "ggpclient.log")
  expect_false(file.exists(log) && grepl("wr0ng", read_text(log)))
})

test_that("the key goes to the API only", {
  local_api()
  d <- withr::local_tempdir()
  p <- suppressMessages(ggp_client(d, KEY))
  DBI::dbExecute(p$con, "UPDATE file SET url = 'https://evil.example/api/v1/files/95/download?sha256=' || sha256")
  r <- suppressMessages(ggp_download(p, country = "at"))
  expect_equal(r$done, 0L)
  expect_match(r$failed$error, "no checksum-pinned download link")
})

test_that("a download is tried again until the checksum matches", {
  d <- withr::local_tempdir()
  run <- function(mode) {
    local_api(mode = mode)
    p <- suppressMessages(ggp_client(file.path(d, mode), KEY))
    r <- suppressMessages(ggp_download(p, country = "at", ext = "dta"))
    list(r = r)
  }
  x <- run("flaky")  # a rate limit, then cut short, then whole
  expect_equal(c(x$r$done, nrow(x$r$failed)), c(1L, 0L))
  x <- run("damaged")  # always damaged: fails after 3 attempts, says why
  expect_equal(x$r$done, 0L)
  expect_match(x$r$failed$error, "checksum mismatch, 3 attempts", fixed = TRUE)
  expect_length(list.files(file.path(d, "damaged"), pattern = "\\.part$", recursive = TRUE, all.files = TRUE), 0)
  x <- run("changed")  # a file that changed on the server since the sync: refused at once
  expect_match(x$r$failed$error, "HTTP 409: The file has changed. (the file changed since the last sync: run sync)",
               fixed = TRUE)
})

test_that("rows from an older version are not downloadable until synced", {
  local_api()
  d <- withr::local_tempdir()
  old <- DBI::dbConnect(RSQLite::SQLite(), file.path(d, "catalogue.sqlite"))  # the file table as version 0.2 made it
  for (s in SCHEMA) DBI::dbExecute(old, sub("sha256 TEXT,", "", s, fixed = TRUE))
  DBI::dbDisconnect(old)
  con <- db_connect(file.path(d, "catalogue.sqlite"))
  db_upsert(con, "ggs2-at-wave1", list(version = "1.1", country_name = NA_character_, title = NA_character_,
                                       collected_from = NA_character_, collected_to = NA_character_,
                                       colectica_url = NA_character_,
                                       files = list(list(download_id = 95L, label = "a", size_mb = 1, url = "/form/download/95/"))))
  expect_equal(nrow(db_select(con, downloadable = TRUE)), 0L)  # an old portal link: run sync first
  DBI::dbDisconnect(con)
  p <- suppressMessages(ggp_client(d, KEY))
  expect_equal(ggp_rows(p, country = "at")$download_id, 95L)  # the same file id, now with its pinned link
})

test_that("Content-Disposition file names", {
  expect_equal(disposition_filename('attachment; filename="AT w1.zip"'), "AT w1.zip")
  expect_equal(disposition_filename("attachment; filename*=UTF-8''AT%20w1.zip"), "AT w1.zip")
  expect_equal(disposition_filename("attachment; filename=plain.zip; size=3"), "plain.zip")
  expect_null(disposition_filename(NA_character_))
})

test_that("every client logs to its own file", {
  a <- withr::local_tempdir()
  b <- withr::local_tempdir()
  pa <- ggp_client(a, auto_sync = FALSE)
  pb <- ggp_client(b, auto_sync = FALSE)
  ggp_preprocess(pa)
  ggp_log(pb$log, "info", "only b")
  expect_false(file.exists(pa$log) && grepl("only b", read_text(pa$log)))
  expect_match(read_text(pb$log), "only b")
})
