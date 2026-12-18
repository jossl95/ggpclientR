test_that("labels come out as JSON-ready lists with text codes", {
  d <- withr::local_tempdir()
  x <- data.frame(sex = haven::labelled(c(1, 2, 100000), c(Male = 1, Female = 2, Big = 100000), label = "Gender"), n = 1:3)
  haven::write_dta(x, file.path(d, "a.dta"))
  m <- ggp_meta(file.path(d, "a.dta"))
  expect_equal(m$column_labels, list(sex = "Gender", n = NA_character_))
  expect_equal(m$value_labels, list(sex = list(`1` = "Male", `2` = "Female", `100000` = "Big")))  # "100000", not "1e+05"
  expect_equal(names(m), c("file_label", "column_labels", "value_labels", "missing_ranges", "original_types"))
  expect_null(ggp_meta(file.path(d, "a.csv")))
  json <- jsonlite::toJSON(m, auto_unbox = TRUE, na = "null")
  expect_match(json, '"missing_ranges":{}', fixed = TRUE)  # an empty object, as in the Python package
  expect_match(json, '"value_labels":{"sex":{"1":"Male"', fixed = TRUE)

  s <- data.frame(q = haven::labelled_spss(c(1, 98), c(Yes = 1), na_values = 98, label = "Q"))
  haven::write_sav(s, file.path(d, "a.sav"))
  expect_equal(ggp_meta(file.path(d, "a.sav"))$missing_ranges, list(q = list(98)))
  expect_equal(ggp_read(file.path(d, "a.sav"), labelled = FALSE)$q, c(1, NA))  # user-defined missing is NA when reading
})

test_that("dta and sav are read with haven: labelled by default, codes on request", {
  d <- withr::local_tempdir()
  labelled_dta(file.path(d, "a.dta"), data.frame(sex = c(1, 2)), labels = list(sex = "Gender"), value_labels = list(sex = c(Male = 1, Female = 2)))
  x <- ggp_read(file.path(d, "a.dta"))
  expect_s3_class(x$sex, "haven_labelled")
  expect_equal(as.character(haven::as_factor(x$sex)), c("Male", "Female"))
  expect_equal(attr(x$sex, "label"), "Gender")
  expect_equal(ggp_read(file.path(d, "a.dta"), labelled = FALSE)$sex, c(1, 2))
})
