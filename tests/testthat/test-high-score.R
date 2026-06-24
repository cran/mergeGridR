test_that("high scores persist and reset in the configured cache directory", {
  cache_dir <- tempfile("mergeGridR-cache-")
  legacy_path <- file.path(cache_dir, "high-score.txt")
  old_cache <- Sys.getenv("MERGEGRIDR_CACHE_DIR", unset = NA_character_)
  Sys.setenv(MERGEGRIDR_CACHE_DIR = cache_dir)
  on.exit({
    if (is.na(old_cache)) {
      Sys.unsetenv("MERGEGRIDR_CACHE_DIR")
    } else {
      Sys.setenv(MERGEGRIDR_CACHE_DIR = old_cache)
    }
  }, add = TRUE)

  dir.create(cache_dir, recursive = TRUE)
  writeLines("999", legacy_path)

  expect_equal(get_high_score(), 0)
  mergeGridR:::set_high_score(128)
  expect_equal(get_high_score(), 128)
  expect_equal(get_high_score(preview_horizon = 2L), 0)
  mergeGridR:::set_high_score(256, preview_horizon = 2L)
  expect_equal(get_high_score(), 128)
  expect_equal(get_high_score(preview_horizon = 2L), 256)
  expect_equal(reset_high_score(preview_horizon = 2L), 0)
  expect_equal(get_high_score(preview_horizon = 2L), 0)
  expect_equal(get_high_score(), 128)
  expect_equal(reset_high_score(), 0)
  expect_equal(get_high_score(), 0)
  expect_equal(readLines(legacy_path, warn = FALSE), "999")
  expect_error(get_high_score(preview_horizon = 0L), "preview_horizon")
})
