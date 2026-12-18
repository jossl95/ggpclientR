test_that("unpack filters, mirrors nested zips and stays inside", {
  z <- make_zip(list(
    "A/x.dta" = "1", "A/x.sav" = "2", "A/README" = "r",
    "A/Sub.ZIP" = make_zip(list("y.csv" = "3", "doc.pdf" = "4")),
    "../evil.dta" = "x", "/abs.dta" = "x", "__MACOSX/A/._x.dta" = "x"
  ))
  root <- withr::local_tempdir()
  zip_file <- save_raw(z, file.path(root, "in.zip"))
  for (case in list(list("d", c("dta", "csv"), FALSE, c("a/sub/y.csv", "a/x.dta")),  # nested zip: lowercase folder
                    list("m", "dta", TRUE, c("a/README", "a/sub/doc.pdf", "a/x.dta")))) {  # metadata: non-data too
    expect_equal(unpack(zip_file, file.path(root, case[[1]]), case[[2]], case[[3]]), length(case[[4]]))
    expect_equal(tree(file.path(root, case[[1]])), case[[4]])
  }
  expect_false(file.exists(file.path(root, "evil.dta")))
  expect_true(all(grepl("^(d/|m/|in\\.zip)", tree(root))))  # nothing escaped
})

test_that("7z archives like the portal serves them", {
  seven <- make_7z(list("Data/AT.dta" = "1", "Docs/cb.pdf" = "2", "More.zip" = make_zip(list("y.sav" = "3"))))
  root <- withr::local_tempdir()
  f <- save_raw(seven, file.path(root, "dl.part"))
  expect_equal(unpack_file(f, "GGS_Wave1_Austria_V.4.4.7z", file.path(root, "a"), c("dta", "sav"), FALSE), 2L)
  expect_equal(tree(file.path(root, "a")), c("data/at.dta", "more/y.sav"))  # datafile names lower case
  f <- save_raw(make_zip(list("Inner.7z" = seven)), f)  # a 7z inside a zip
  expect_equal(unpack_file(f, "x.zip", file.path(root, "b"), "dta", TRUE), 2L)
  expect_equal(tree(file.path(root, "b")), c("inner/data/at.dta", "inner/docs/cb.pdf"))
  f <- save_raw(make_zip(list("Fake.7z" = make_zip(list("z.dta" = "5")))), f)  # content decides, not the extension
  expect_equal(unpack_file(f, "x.zip", file.path(root, "c"), "dta", FALSE), 1L)
  expect_equal(tree(file.path(root, "c")), "fake/z.dta")
})

test_that("archive extraction enforces member and shared total limits", {
  root <- withr::local_tempdir()
  member <- save_raw(make_zip(list("large.dta" = strrep("x", 20))), file.path(root, "member.zip"))
  withr::local_options(ggpclient.max_member_bytes = 10, ggpclient.max_total_bytes = 1000)
  expect_error(unpack_dataset(member, "member.zip", file.path(root, "member"), "dataset", "dta", FALSE),
               "member.*exceeds the extraction limit")
  expect_false(dir.exists(file.path(root, "member")))

  total <- save_raw(make_zip(list("a.dta" = strrep("a", 8), "b.dta" = strrep("b", 8))), file.path(root, "total.zip"))
  withr::local_options(ggpclient.max_member_bytes = 1000, ggpclient.max_total_bytes = 12)
  expect_error(unpack_dataset(total, "total.zip", file.path(root, "total"), "dataset", "dta", FALSE),
               "total limit")
  expect_false(dir.exists(file.path(root, "total")))

  inner <- make_zip(list("nested.dta" = strrep("n", 10)))
  nested <- save_raw(make_zip(list("inner.zip" = inner)), file.path(root, "nested.zip"))
  withr::local_options(ggpclient.max_member_bytes = 10000, ggpclient.max_total_bytes = length(inner) + 5)
  expect_error(unpack_dataset(nested, "nested.zip", file.path(root, "nested"), "dataset", "dta", FALSE),
               "total limit")
  expect_length(list.files(root, pattern = "^\\.unpack-", all.files = TRUE), 0)
})

test_that("datafile collisions use parent paths or fail before moving", {
  root <- withr::local_tempdir()
  z <- save_raw(make_zip(list("A/x.dta" = "a", "B/x.dta" = "b")), file.path(root, "collision.zip"))
  expect_equal(unpack_dataset(z, "collision.zip", file.path(root, "out"), "dataset", "dta", FALSE), 2L)
  expect_equal(tree(file.path(root, "out")), c("dataset_x_a.dta", "dataset_x_b.dta"))

  bad <- save_raw(make_zip(list("A-B/x.dta" = "a", "A B/x.dta" = "b")), file.path(root, "ambiguous.zip"))
  expect_error(unpack_dataset(bad, "ambiguous.zip", file.path(root, "bad"), "dataset", "dta", FALSE),
               "map to the same destination")
  expect_false(dir.exists(file.path(root, "bad")))
})
