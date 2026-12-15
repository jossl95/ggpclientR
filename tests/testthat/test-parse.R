test_that("slugs and naming", {
  p <- parse_slug("ggs2-at-wave1")
  expect_equal(c(p$project, p$round, p$series, p$wave, p$country), c("GGS", "2", "GGS-II", "w1", "AT"))
  expect_equal(naming(p, "ggs2-at-wave1", "1.1"), list(rel_dir = "ggs-ii/w1/at", stem = "ggs2_w1_at_v1.1"))
  expect_equal(parse_slug("ggs2-at-wave1-v1-0")$version, "1.0")
  expect_equal(parse_slug("ggs2-se-wave1register")$wave, "w1register")
  folder <- \(slug) naming(parse_slug(slug), slug, "1.0")$rel_dir
  expect_equal(folder("ggs2-ee-wave2pilot"), "ggs-ii/w2/pilot/ee")
  expect_equal(folder("ggs2-se-wave1register"), "ggs-ii/w1/register/se")
  expect_equal(folder("ggs2-cz-pilotfollowup"), "ggs-ii/pilot/followup/cz")
  expect_equal(folder("ggs2-cz-pilot"), "ggs-ii/pilot/cz")
  expect_true(parse_slug("upcoming-ggs2-fr-wave1")$upcoming)
  ffs <- parse_slug("ffs-us-thefamilyandfertilitysurvey")
  expect_equal(naming(ffs, "x", "1.0"), list(rel_dir = "ffs/us", stem = "ffs_us_v1.0"))
  expect_equal(parse_slug("weird")$project, "OTHER")
  expect_equal(parse_slug("hh-harmonized-histories")$wave, "harmonized-histories")
})

test_that("teaching datasets and versions with more numbers", {
  t <- parse_slug("teaching-xt-starter")
  expect_equal(c(t$project, t$country, t$wave), c("TEACHING", "XT", "starter"))
  expect_equal(naming(t, "teaching-xt-starter", "1.0"), list(rel_dir = "teaching/starter/xt", stem = "teaching_starter_xt_v1.0"))
  expect_equal(parse_slug("ggs2-cz-wave2pilot-v1-0-1")$version, "1.0.1")
})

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

test_that("the slug order is the catalogue order", {
  expect_equal(sort_slugs(c("ggs2-nl-wave1", "ffs-us-thefamilyandfertilitysurvey", "ggs2-at-wave1", "ggs1-at-wave1")),
               c("ffs-us-thefamilyandfertilitysurvey", "ggs1-at-wave1", "ggs2-at-wave1", "ggs2-nl-wave1"))
})
