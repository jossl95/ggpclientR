test_that("read, preprocess and consolidate", {
  d <- withr::local_tempdir()
  root <- file.path(d, "download/raw")
  pre <- file.path(d, "download/processed")
  out <- file.path(d, "download/consolidated")
  at <- file.path(root, "ggs-ii/w1/at/ggs2_w1_at_v1.1/[raw data]")  # brackets in a folder name must not matter
  nl <- file.path(root, "ggs-ii/w1/nl/ggs2_w1_nl_v1.0")
  ffs <- file.path(root, "ffs/us")
  labelled_dta(file.path(at, "AT.dta"), data.frame(id = c(1, 2), age = c(30, 40), aut01_2101 = c(1, 1)),
               labels = list(id = "id", age = "Age", aut01_2101 = "AT only"), value_labels = list(age = c(thirty = 30)))
  dir.create(dirname(file.path(at, "AT.sav")), recursive = TRUE, showWarnings = FALSE)
  haven::write_sav(data.frame(id = 9, age = 99), file.path(at, "AT.sav"))  # the same file: dta is read
  dir.create(nl, recursive = TRUE)
  utils::write.csv(data.frame(id = 3, age = "n/a", x = 1.5, dem07_1801 = 5, att12_2101 = 7), file.path(nl, "NL.csv"), row.names = FALSE)
  dir.create(ffs, recursive = TRUE)
  writeLines("raw", file.path(ffs, "ffs_us.sps"))
  labelled_dta(file.path(pre, "ffs/us/converted_data_ffs_us.dta"), data.frame(V1 = 1), labels = list(V1 = "Age"))

  ffs_row <- row_of(project = "FFS", round = NA_integer_, series = "FFS", wave = "", country = "US",
                    local_path = "ffs/us/ffs_us")
  s <- sources(ffs_row, root, pre)  # the labelled copy in processed, not the raw .sps
  expect_equal(c(basename(s$path), s$rel), c("converted_data_ffs_us.dta", "ffs/us/converted_data_ffs_us.dta"))
  r <- preprocess_rows(ffs_row, root, pre)  # parquet and meta.json next to the dta
  expect_equal(c(r$done, r$skipped, nrow(r$failed)), c(1, 0, 0))
  expect_equal(tree(file.path(pre, "ffs/us")),
               c("converted_data_ffs_us.dta", "converted_data_ffs_us.meta.json", "converted_data_ffs_us.parquet"))
  r <- preprocess_rows(ffs_row, root, pre)  # its own parquet is not a source
  expect_equal(c(r$done, r$skipped), c(0, 1))

  rows <- rbind(row_of(local_path = "ggs-ii/w1/at/ggs2_w1_at_v1.1"),
                row_of(country = "NL", local_path = "ggs-ii/w1/nl/ggs2_w1_nl_v1.0"),
                row_of(project = "", series = "", wave = "", country = "", version = ""))  # not downloaded: ignored
  expect_equal(basename(datafiles(at)), "AT.dta")
  expect_equal(ggp_read(file.path(at, "AT.sav"), labelled = FALSE)$age, 99)
  expect_equal(ggp_read(file.path(nl, "NL.csv"))$age, "n/a")

  r <- preprocess_rows(rows[1, ], root, pre)
  expect_equal(c(r$done, r$skipped), c(1, 0))
  r <- preprocess_rows(rows, root, pre, concurrency = 2)  # AT is already there
  expect_equal(c(r$done, r$skipped, nrow(r$failed)), c(1, 1, 0))
  at_parquet <- list.files(pre, "^AT\\.parquet$", recursive = TRUE, full.names = TRUE)
  df <- ggp_read(at_parquet)
  expect_equal(df$age, c(30, 40))
  expect_equal(unique(df$ggp_country), "AT")
  expect_equal(df$ggp_file[1], "ggs-ii/w1/at/ggs2_w1_at_v1.1/[raw data]/AT.dta")
  expect_equal(df$ggp_round[1], 2L)
  meta_file <- list.files(pre, "^AT\\.meta\\.json$", recursive = TRUE, full.names = TRUE)
  m <- jsonlite::read_json(meta_file)
  expect_equal(c(m$column_labels$age, m$value_labels$age[["30"]]), c("Age", "thirty"))
  expect_length(list.files(pre, "^NL\\.meta\\.json$", recursive = TRUE), 0)  # csv has no labels
  unlink(meta_file)
  r <- preprocess_rows(rows, root, pre)  # a missing meta.json is made again
  expect_equal(c(r$done, r$skipped), c(1, 1))

  r <- consolidate_rows(rows, root, pre, out)
  expect_equal(c(r$done, r$skipped, nrow(r$failed)), c(1, 0, 0))
  w1 <- ggp_read(file.path(out, "ggs-ii_w1.parquet"))
  expect_equal(sort(w1$age), sort(c("30.0", "40.0", "n/a")))  # a number and a text column become text
  expect_equal(sum(is.na(w1$x)), 2L)
  expect_false(any(c("aut01_2101", "dem07_1801") %in% names(w1)))  # country-specific: left out
  expect_equal(w1$att12_2101[w1$ggp_country == "NL"], 7)  # Austria's number, not NL's
  r <- consolidate_rows(rows, root, pre, out)  # up to date: kept
  expect_equal(c(r$done, r$skipped), c(0, 1))
  r <- consolidate_rows(rows[2, ], root, pre, out)  # other files: made again
  expect_equal(c(r$done, r$skipped), c(1, 0))
  expect_equal(ggp_read(file.path(out, "ggs-ii_w1.parquet"))$ggp_country, "NL")
  r <- consolidate_rows(rows, root, pre, out)  # AT back in, not "already present"
  expect_equal(c(r$done, r$skipped), c(1, 0))
  expect_equal(sort(unique(ggp_read(file.path(out, "ggs-ii_w1.parquet"))$ggp_country)), c("AT", "NL"))
  nl_parquet <- list.files(pre, "^NL\\.parquet$", recursive = TRUE, full.names = TRUE)
  Sys.setFileTime(file.path(out, "ggs-ii_w1.parquet"), file.mtime(nl_parquet) - 10)  # as if NL was preprocessed again after it
  expect_equal(consolidate_rows(rows, root, pre, out)$done, 1L)  # an input newer than the result
  expect_equal(consolidate_rows(rows, root, pre, out)$skipped, 1L)

  # a country not in COUNTRY_NUMBERS: its number from its own `country` variable, if the file has one country
  f <- tempfile(fileext = ".parquet")
  arrow::write_parquet(data.frame(country = c(55, 55), v1_5501 = 1:2, v1_2101 = 1:2), f)
  expect_equal(country_columns(f, "XX"), "v1_5501")
  arrow::write_parquet(data.frame(country = c(55, 56), v1_5501 = 1:2), f)
  expect_equal(country_columns(f, ""), character())
  # the file's own country variable (21) wins over the table (DE is 14); the table is the fallback without one
  arrow::write_parquet(data.frame(country = 21, v1_2101 = 1, v1_1401 = 1), f)
  expect_equal(country_columns(f, "DE"), "v1_2101")
  arrow::write_parquet(data.frame(v1_2101 = 1, v1_1401 = 1), f)
  expect_equal(country_columns(f, "DE"), "v1_1401")
  cz <- file.path(d, "own", "ggs-ii/pilot/cz") # two versions side by side: each row takes its own files
  dir.create(cz, recursive = TRUE)
  for (f in c("ggs2_pilot_cz.dta", "ggs2_pilot_cz_part.dta", "ggs2_pilot_cz_v0.3.dta",
              "ggs2_pilot_cz_v0.3_part.dta", "ggs2_pilot_cz_v0.3.sav", "ggs2_pilot_cz_v0.2.dta")) {
    writeLines("x", file.path(cz, f))
  }
  expect_equal(basename(own_files(file.path(d, "own"), "ggs-ii/pilot/cz/ggs2_pilot_cz_v0.3")),
               c("ggs2_pilot_cz_v0.3.dta", "ggs2_pilot_cz_v0.3_part.dta"))
  expect_equal(basename(own_files(file.path(d, "own"), "ggs-ii/pilot/cz/ggs2_pilot_cz")),
               c("ggs2_pilot_cz.dta", "ggs2_pilot_cz_part.dta"))

  versions <- file.path(d, "versions")
  for (f in c("converted_data_ffs_us_v1.0.dta", "converted_data_ffs_us_v2.0.dta", "converted_data.dta")) {
    labelled_dta(file.path(versions, "ffs/us", f), data.frame(V1 = 1))
  }
  r1 <- row_of(project = "FFS", local_path = "ffs/us/ffs_us_v1.0")
  r2 <- row_of(project = "FFS", local_path = "ffs/us/ffs_us_v2.0")
  legacy <- row_of(project = "FFS", local_path = "ffs/us/ffs_us")
  expect_equal(basename(sources(r1, root, versions)$path), "converted_data_ffs_us_v1.0.dta")
  expect_equal(basename(sources(r2, root, versions)$path), "converted_data_ffs_us_v2.0.dta")
  expect_equal(basename(sources(legacy, root, versions)$path), "converted_data.dta")
  expect_length(list.files(d, "\\.part", recursive = TRUE, all.files = TRUE), 0)
})

test_that("the GGS pipeline: download, preprocess, consolidate, Stata", {
  d <- withr::local_tempdir()
  dta <- file.path(d, "AT_w1.dta")  # a real labelled file in the fake AT download
  labelled_dta(dta, data.frame(age = c(1, 2, NA), aut01_2101 = c(1, 1, 1), note = c("a", "b", strrep("x", 3000))),
               labels = list(age = "Age group", aut01_2101 = "AT only", note = "Note"), value_labels = list(age = c(young = 1, old = 2)))
  local_api(at_zip = make_zip(list("Data/AT_w1.dta" = readBin(dta, "raw", file.size(dta)), "Data/AT_w1.sav" = "sav")))
  unlink(dta)
  data <- file.path(d, "data")
  run <- function() {
    p <- ggp_client(data, KEY)  # syncs
    list(download = ggp_download(p, project = "ggs", ext = "dta"), preprocess = ggp_preprocess(p), consolidate = ggp_consolidate(p),
         stata = ggp_stata(p))
  }
  steps <- suppressMessages(run())
  expect_equal(nrow(steps$download$failed), 0L)  # the fake NL file needs an agreement: left out of the downloads
  expect_equal(c(steps$download$done, steps$stata$done), c(1, 1))
  expect_equal(tree(file.path(data, "download/raw")), "ggs-ii/w1/at/ggs2_w1_at_v1.1.dta")  # GGS only, dta only
  cons <- file.path(data, "download/consolidated")
  expect_equal(tree(cons), c("ggs-ii_w1.dta", "ggs-ii_w1.meta.json", "ggs-ii_w1.parquet"))
  meta <- jsonlite::read_json(file.path(cons, "ggs-ii_w1.meta.json"))
  expect_equal(meta$value_labels$age, list(`1` = "young", `2` = "old"))
  expect_false("aut01_2101" %in% names(meta$column_labels))
  expect_false("aut01_2101" %in% parquet_columns(file.path(cons, "ggs-ii_w1.parquet")))  # country-specific: left out
  st <- haven::read_dta(file.path(cons, "ggs-ii_w1.dta"))
  expect_equal(attr(st$age, "labels"), c(young = 1, old = 2))  # not the "a" of an extended missing value
  expect_equal(attr(st$age, "label"), "Age group")
  expect_equal(as.vector(st$ggp_country), rep("AT", 3))
  expect_equal(nchar(as.vector(st$note)[3]), 3000)  # haven writes long text whole
  again <- suppressMessages(run())
  expect_equal(c(again$stata$done, again$stata$skipped), c(0, 1))  # up to date: kept
  expect_equal(c(again$preprocess$done, again$consolidate$done), c(0, 0))
})

test_that("steps can run in the background", {
  skip_if_not_installed("mirai")
  skip_if_not(requireNamespace("ggpclient", quietly = TRUE) && "auto_sync" %in% names(formals(ggpclient::ggp_client)),
              "the installed ggpclient is not this version")
  d <- withr::local_tempdir()
  labelled_dta(file.path(d, "download/raw/ggs-ii/w1/at/ggs2_w1_at_v1.1/a.dta"), data.frame(age = c(30, 40)))
  con <- db_connect(file.path(d, "catalogue.sqlite"))
  db_upsert(con, "ggs2-at-wave1", parse_files(api_files())$found[["ggs2-at-wave1"]])
  db_mark_downloaded(con, 95L, "ggs-ii/w1/at/ggs2_w1_at_v1.1", "dta")
  DBI::dbDisconnect(con)
  p <- ggp_client(d, auto_sync = FALSE)
  m <- ggp_preprocess(p, async = TRUE)  # returns at once; nothing chosen: what is downloaded
  expect_true(inherits(m, "mirai"))
  r <- m[]
  expect_s3_class(r, "ggp_result")
  expect_equal(r$done, 1L)
  m2 <- ggp_consolidate(p, async = TRUE)
  expect_equal(m2[]$done, 1L)
  expect_true(file.exists(file.path(d, "download/consolidated/ggs-ii_w1.parquet")))
})
