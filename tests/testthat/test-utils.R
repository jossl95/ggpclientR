test_that("parallel_each reports jobs in completion order", {
  skip_if_not_installed("mirai")
  withr::defer(ggp_stop_workers())
  got <- numeric()
  parallel_each(c(0.2, 0.01, 0.01), \(seconds) {
    Sys.sleep(seconds)
    seconds
  }, 2, \(i, result) {
    got <<- c(got, result$value)
  })
  expect_equal(got[1], 0.01)
  expect_equal(sort(got), c(0.01, 0.01, 0.2))
})
