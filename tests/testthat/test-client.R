read_text <- function(path) rawToChar(readBin(path, "raw", file.size(path)))

test_that("the User-Agent follows the package version", {
  expect_identical(USER_AGENT, paste0("ggpclient/", utils::packageVersion("ggpclient")))
  p <- ggp_client(withr::local_tempdir(), auto_sync = FALSE)
  expect_identical(api_request(p, FILES_PATH)$options$useragent, USER_AGENT)
})

test_that("db_prune removes only stale catalogue rows and rejects empty input", {
  con <- db_connect(file.path(withr::local_tempdir(), "catalogue.sqlite"))
  withr::defer(DBI::dbDisconnect(con))
  found <- parse_files(api_files())$found
  for (slug in names(found)) db_upsert(con, slug, found[[slug]])
  db_mark_downloaded(con, 95L, "ggs-ii/w1/at/ggs2_w1_at_v1.1", c("dta", "sav"))

  db_prune(con, "ggs2-at-wave1")
  datasets <- DBI::dbGetQuery(con, "SELECT slug FROM dataset")$slug
  files <- DBI::dbGetQuery(con, "SELECT download_id, local_path FROM file")
  expect_equal(datasets, "ggs2-at-wave1")
  expect_equal(files$download_id, 95L)
  expect_equal(files$local_path, "ggs-ii/w1/at/ggs2_w1_at_v1.1")

  expect_error(db_prune(con, character()), "refusing to empty", class = "ggp_error")
  expect_error(db_prune(con, c("", NA_character_)), "refusing to empty", class = "ggp_error")
  expect_equal(DBI::dbGetQuery(con, "SELECT slug FROM dataset")$slug, datasets)
  expect_equal(DBI::dbGetQuery(con, "SELECT download_id FROM file")$download_id, files$download_id)
})

test_that("successful sync mirrors the API and rejected responses preserve the catalogue", {
  d <- withr::local_tempdir()
  p <- ggp_client(d, KEY, auto_sync = FALSE)
  response_body <- function(entries) as.character(jsonlite::toJSON(entries, auto_unbox = TRUE, null = "null"))
  sync_entries <- function(entries) {
    testthat::with_mocked_bindings(
      suppressMessages(ggp_sync(p)),
      fetch_body = function(...) response_body(entries),
      .package = "ggpclient"
    )
  }

  sync_entries(api_files())
  expect_equal(DBI::dbGetQuery(p$con, "SELECT COUNT(*) AS n FROM dataset")$n, 5L)
  downloaded <- file.path(d, "download", "raw", "ggs-ii", "w1", "nl", "kept.dta")
  dir.create(dirname(downloaded), recursive = TRUE)
  writeLines("licensed data", downloaded)
  db_mark_downloaded(p$con, 96L, "ggs-ii/w1/nl/kept", "dta")

  current <- Filter(\(x) identical(x$dataset_id, "ggs2-at-wave1") && identical(x$version, "1.1"), api_files())
  sync_entries(current)
  expect_equal(DBI::dbGetQuery(p$con, "SELECT slug FROM dataset")$slug, "ggs2-at-wave1")
  expect_equal(DBI::dbGetQuery(p$con, "SELECT download_id FROM file")$download_id, 95L)
  expect_true(file.exists(downloaded))

  changed <- current
  changed[[1]]$can_download <- FALSE
  expect_error(
    testthat::with_mocked_bindings(
      suppressMessages(ggp_sync(p)),
      fetch_body = function(...) response_body(changed),
      db_prune = function(...) cli::cli_abort("forced prune failure", class = "ggp_error"),
      .package = "ggpclient"
    ),
    "forced prune failure",
    class = "ggp_error"
  )
  expect_equal(DBI::dbGetQuery(p$con, "SELECT can_download FROM file")$can_download, 1L)

  unusable <- utils::modifyList(api_files()[[1]], list(dataset_id = "../unsafe"))
  expect_error(sync_entries(list(unusable)), "no usable datasets", class = "ggp_error")
  expect_equal(DBI::dbGetQuery(p$con, "SELECT slug FROM dataset")$slug, "ggs2-at-wave1")
  expect_error(sync_entries(list()), "no usable datasets", class = "ggp_error")
  expect_equal(DBI::dbGetQuery(p$con, "SELECT download_id FROM file")$download_id, 95L)
})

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
  expect_equal(tree(conv_dir), "converted_data_ffs_us.dta")  # and converted (dta by default) in download/processed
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
  expect_equal(tree(conv_dir), c("converted_data_ffs_us.dta", "converted_data_ffs_us.sav"))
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
  expect_true("ffs_us.dat" %in% tree(ffs_dir) && "converted_data_ffs_us.dta" %in% tree(conv_dir))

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

test_that("cite links the page's citations to the downloaded releases", {
  quote <- \(version, tail = "") paste0(
    '<div data-cite-text="O&#x27;Hara, A., &amp; B. (2024). Harmonized Generations and Gender Survey - Round II, ',
    "Wave 1 (2022) (Version ", version, ") [Data set]. GGP Data Archive.", tail, '"></div>')
  page <- paste0("<h3><b>Austria</b></h3>", quote("1.0"), quote("1.1", " https://doi.org/10.71560/ggs2.at.w1.v1.1"),
                 "<h3>Ta\u00efwan</h3>", quote("1.0"), "<h3>Argentina (Buenos Aires)</h3>", quote("1.2"),
                 "<h3>Newland</h3>", quote("1.0", " https://doi.org/10.71560/ggs2.zz.w1.v1.0"),
                 "<h3>Oldland</h3>", quote("1.0"), '<p data-cite-text="no release"></p>')
  x <- parse_citations(page)
  expect_equal(do.call(paste, x$found[1:4]), c("2 w1 AT 1.0", "2 w1 AT 1.1", "2 w1 TW 1.0", "2 w1 AR 1.2", "2 w1 ZZ 1.0"))
  expect_match(x$found$citation[1], "^O'Hara, A., & B. \\(2024\\)\\.")
  expect_equal(unlist(x$skipped, use.names = FALSE), c("unknown country 'Oldland'", "no round, wave and version in it"))

  local_api()
  p <- suppressMessages(ggp_client(withr::local_tempdir(), KEY))
  expect_true("Authorization" %in% names(api_request(p, FILES_PATH)$headers))
  expect_false("Authorization" %in% names(api_request(p, CITATIONS_PATH)$headers))  # the key goes to the API only
  suppressMessages(ggp_download(p, country = c("at", "us"), all_versions = TRUE))
  expect_error(suppressMessages(ggp_cite(p)), "HTTP 404", class = "ggp_error")  # no page, and none read before
  cite <- \(body, ...) testthat::with_mocked_bindings(suppressMessages(ggp_cite(p, ...)), fetch_body = \(...) body,
                                                      .package = "ggpclient")
  r <- cite(page)
  expect_equal(r$citation[match(c("ggs2-at-wave1", "ggs2-at-wave1-v1-0", "ffs-us-thefamilyandfertilitysurvey"), r$slug)],
               c(x$found$citation[2:1], NA))
  expect_equal(nrow(r), 3L)
  expect_equal(cite("<p>redesigned</p>", country = "at")$citation, x$found$citation[2])  # those read before stay
  expect_equal(suppressMessages(ggp_cite(p))$citation, x$found$citation[2])
  expect_equal(nrow(cite(page, country = "nl")), 0L)  # not downloaded
})

test_that("a study description: no link, and the dates of several waves", {
  d <- parse_dataset(paste0("<h1>Austria &ndash; Wave 1\n<span>v1.0</span></h1><dt>Title</dt>\n<dd>GGS Wave 1 &amp; Wave 2</dd>",
                            "<dt>Data Collection Date</dt><dd>Monday, October 31, 2022 - Sunday, March 12, 2023</dd>"))
  expect_equal(d, list(title = "Austria \u2013 Wave 1 v1.0", country_name = "Austria", colectica_url = NA_character_,
                       collected_from = NA_character_, collected_to = NA_character_))
  expect_null(parse_dataset("<h1>Page not found</h1>"))
})

test_that("cite generates what the page lacks and links the studies", {
  local_api()
  p <- suppressMessages(ggp_client(withr::local_tempdir(), KEY))
  suppressMessages(ggp_download(p, country = c("at", "us"), all_versions = TRUE))
  quote <- "A. (2024). Harmonized Generations and Gender Survey - Round II, Wave 1 (2022) (Version 1.0) [Data set]."
  doi <- \(id) list(attributes = list(doi = paste0("10.71560/ggs2.", id), publicationYear = 2025,
                                     creators = list(list(name = "Ann Author"), list(name = "Bo Writer"))))
  dois <- list(doi("at.w1"), doi("at.w1.v1.0"))  # the first covers all versions: no release
  cite <- function() {
    r <- testthat::with_mocked_bindings(suppressMessages(ggp_cite(p)), fetch_body = \(p, path) {
      if (path == DATACITE_URL) as.character(jsonlite::toJSON(list(data = dois), auto_unbox = TRUE)) else
        paste0('<h3>Austria</h3><p data-cite-text="', quote, '"></p>')
    }, .package = "ggpclient")
    r[match(c("ggs2-at-wave1", "ggs2-at-wave1-v1-0", "ffs-us-thefamilyandfertilitysurvey"), r$slug), ]
  }
  title <- paste("Austria Harmonized Generations and Gender Survey - Round II, Wave 1 (2022\u20132023) (Version 1.1)",
                 "[Data set]. GGP Data Archive. ")
  generated <- paste0("Generations and Gender Programme. (n.d.). ", title, "https://www.ggp-i.org/dataset/ggs2-at-wave1-v1-1/")
  r <- cite()
  expect_equal(r$citation, c(generated, paste(quote, "https://doi.org/10.71560/ggs2.at.w1.v1.0"), NA))  # FFS: its page is 404
  expect_equal(r$generated_citation, c(generated, NA, NA))
  expect_equal(r$colectica_url, c(rep("https://ggp.colectica.org/item/int.ggp/abc", 2), NA))

  suppressMessages(ggp_sync(p))  # keeps what cite read
  dois <- c(dois, list(doi("AT.W1.V1.1")))
  expect_equal(cite()$citation[1], paste0("Ann Author; Bo Writer. (2025). ", title, "https://doi.org/10.71560/ggs2.AT.W1.V1.1"))
  n_read <- \() sub(".*pages of ([0-9]+) datasets.*", "\\1", utils::tail(grep("cite: reading", readLines(p$log), value = TRUE), 1))
  expect_equal(n_read(), "3")  # those whose page is 404: the two Austrian ones were read before
  p$force <- TRUE
  cite()
  expect_equal(n_read(), "5")

  d <- parse_files(api_files())$found[["ggs2-at-wave1"]]
  d$version <- "1.2"
  db_upsert(p$con, "ggs2-at-wave1", d)  # another release: nothing of the old one stays
  row <- DBI::dbGetQuery(p$con, "SELECT title, colectica_url, generated_citation FROM dataset WHERE slug = 'ggs2-at-wave1'")
  expect_true(all(is.na(row)))
})

test_that("generated citations name the creators of the study", {
  row <- list(title = "Estonia \u2013 Wave 1 v4.3", country_name = "Estonia", project = "GGS", round = 1L, wave = "w1",
              country = "EE", version = "4.3", slug = "ggs1-ee-wave1", is_latest = 1L, collected_from = NA, collected_to = NA)
  expect_match(generate_citation(row, study_authors()), "^Katus, K\\. \\(n\\.d\\.\\)\\. Estonia Harmonized Generations")  # one full stop
  row[c("title", "round", "country", "version")] <- list("Finland \u2013 Wave 1 v1.0", 2L, "FI", "1.0")
  expect_match(generate_citation(row, study_authors()), "^Population Research Institute of Family Federation of Finland\\. \\(2023\\)\\. ")
})
