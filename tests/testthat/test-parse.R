test_that("the API's files become datasets", {
  x <- parse_files(api_files())
  expect_equal(sort(names(x$found)), c("ffs-us-thefamilyandfertilitysurvey", "ggs2-at-wave1", "ggs2-at-wave1-v1-0",
                                       "ggs2-nl-wave1", "teaching-xt-starter"))  # the newest release is the dataset itself
  at <- x$found[["ggs2-at-wave1"]]
  expect_equal(at$version, "1.1")
  expect_equal(at$page_url, paste0(ggp_base(), "/api/v1/datasets/ggs2-at-wave1/latest"))
  expect_match(x$found[["ggs2-at-wave1-v1-0"]]$page_url, "/datasets/ggs2-at-wave1/v1.0$")
  f <- at$files[[1]]
  expect_equal(c(f$download_id, f$label), c(95, "ggs2-at-wave1-v1-1.zip"))
  expect_equal(f$url, sprintf("%s/api/v1/files/95/download?sha256=%s", ggp_base(), f$sha256))
  expect_equal(vapply(x$found[["teaching-xt-starter"]]$files, `[[`, integer(1), "download_id"), c(117L, 150L))
  expect_true(is.na(x$found[["ffs-us-thefamilyandfertilitysurvey"]]$version))
  expect_equal(sort(names(x$skipped)), c("../evil 1.0 (file 98)", "ggs2-fr-wave1 1.0 (file 99)"))
  e <- api_files()[[1]]  # a link whose checksum is not the file's is no pinned link
  e$download_url <- paste0("/api/v1/files/95/download?sha256=", strrep("0", 64))
  y <- parse_files(list(e))
  expect_equal(c(length(y$found), names(y$skipped)), list(0L, "ggs2-at-wave1 1.1 (file 95)") |> unlist())
  two <- list(utils::modifyList(api_files()[[1]], list(id = 1L, version = "1.9")),
              utils::modifyList(api_files()[[1]], list(id = 2L, version = "1.10")))  # 1.10 is newer than 1.9
  expect_equal(sort(names(parse_files(two)$found)), c("ggs2-at-wave1", "ggs2-at-wave1-v1-9"))
})
