test_that("packaged autoplay benchmark data loads", {
  env <- new.env(parent = emptyenv())
  data("autoplay_benchmark_results", package = "mergeGridR", envir = env)

  expect_true(exists("autoplay_benchmark_results", envir = env, inherits = FALSE))
  result <- env$autoplay_benchmark_results

  expect_named(result, c("summary", "runs", "settings", "config", "seed"))
  expect_s3_class(result$summary, "data.frame")
  expect_s3_class(result$runs, "data.frame")
  expect_equal(result$settings$setting_id, autoplay_benchmark_settings("fast")$setting_id)
  expect_equal(result$seed, 20260609L)
})
