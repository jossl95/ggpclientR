test_that("preprocessing writes lower-case names, in the parquet and its meta.json", {
  d <- withr::local_tempdir()
  root <- file.path(d, "raw")
  out <- file.path(d, "processed")
  labelled_dta(file.path(root, "at", "AT.dta"), data.frame(DEM01 = c(1, 2), Age = c(30, 40)),
               labels = list(DEM01 = "Gender", Age = "Age"), value_labels = list(DEM01 = c(Male = 1, Female = 2)))
  r <- row_of(local_path = "at")
  expect_equal(preprocess_rows(r, root, out)$done, 1L)
  pq <- file.path(out, "at", "AT.parquet")
  expect_equal(head(parquet_columns(pq), 2), c("dem01", "age"))
  m <- jsonlite::fromJSON(meta_of(pq), simplifyVector = FALSE)
  expect_equal(names(m$column_labels), c("dem01", "age"))
  expect_equal(m$value_labels, list(dem01 = list(`1` = "Male", `2` = "Female")))
  expect_setequal(names(m$original_types), c("dem01", "age"))
  expect_equal(preprocess_rows(r, root, out)$skipped, 1L) # lower case already: kept

  old <- arrow::read_parquet(pq)
  names(old)[1] <- "DEM01" # as an older version wrote it
  arrow::write_parquet(old, pq)
  expect_equal(preprocess_rows(r, root, out)$done, 1L) # upper-case names: made again
  expect_equal(parquet_columns(pq)[1], "dem01")
})

META <- list(
  column_labels = list(edu = "Education", sex = "Sex", id = NULL),
  value_labels = list(edu = list(`1` = "Elementary school", `2` = "Elementary school", `3` = "University", a = "Refused"),
                      sex = list(M = "Male", F = "Female"))
)
