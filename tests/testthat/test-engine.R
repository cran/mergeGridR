test_that("new games are reproducible by seed", {
  first <- new_game(seed = 42L)
  second <- new_game(seed = 42L)

  expect_equal(first$board, matrix(0L, nrow = 7, ncol = 5))
  expect_equal(first$next_tiles, 2L)
  expect_equal(first$next_tiles, second$next_tiles)
  expect_equal(first$rng_seed, second$rng_seed)
  expect_equal(first$last_drop$component_sizes, integer())
  expect_equal(first$continues_used, 0L)
  expect_equal(first$continues_remaining, 3L)
  expect_equal(first$max_observed_tile, 2L)
  expect_equal(first$last_continue$cleared_rows, 0L)
})

test_that("new games start from the dynamic tile floor", {
  config <- game_config(next_count = 5L)
  state <- new_game(config, seed = 7L)

  expect_equal(state$next_tiles, rep(2L, 5L))
})

test_that("tiles drop into the lowest open row and queue advances", {
  state <- new_game(seed = 1L)
  state$next_tiles <- c(2L, 4L, 8L)

  out <- drop_tile(state, 3L)

  expect_equal(out$board[1, 3], 2L)
  expect_equal(out$score, 0)
  expect_equal(out$next_tiles[1:2], c(4L, 8L))
  expect_equal(out$last_drop$column, 3L)
  expect_equal(out$last_drop$row, 1L)
})

test_that("plain drops include a final-state animation trace", {
  state <- new_game(seed = 1L)
  state$next_tiles <- c(2L, 4L, 8L)

  out <- drop_tile(state, 3L)
  final_frame <- out$animation$frames[[out$animation$final_frame]]

  expect_true(out$animation$frame_count > 1L)
  expect_true(all(c("drop", "landed", "final") %in% out$animation$phases))
  expect_equal(final_frame$board, out$board)
  expect_equal(out$score, 0)
  expect_equal(out$next_tiles[1:2], c(4L, 8L))
})

test_that("equal vertical neighbors merge into one doubled tile", {
  state <- new_game(seed = 1L)
  state$board[1, 1] <- 2L
  state$next_tiles <- c(2L, 4L, 8L)

  out <- drop_tile(state, 1L)

  expect_equal(out$board[1, 1], 4L)
  expect_equal(sum(out$board > 0L), 1L)
  expect_equal(out$score, 4)
  expect_equal(out$last_drop$created, 4L)
  expect_equal(out$last_drop$component_sizes, 2L)
})

test_that("merge animations highlight sources and end at final board", {
  state <- new_game(seed = 1L)
  state$board[1, 1] <- 2L
  state$next_tiles <- c(2L, 4L, 8L)

  out <- drop_tile(state, 1L)
  merge_frames <- out$animation$frames[out$animation$phases == "merge"]
  final_frame <- out$animation$frames[[out$animation$final_frame]]

  expect_length(merge_frames, 1L)
  expect_true(sum(merge_frames[[1L]]$highlight > 0L) >= 2L)
  expect_equal(final_frame$board, out$board)
})

test_that("three-block components merge to four times the tile value", {
  state <- new_game(seed = 1L)
  state$board[1, 1] <- 2L
  state$board[1, 2] <- 2L
  state$next_tiles <- c(2L, 4L, 8L)

  out <- drop_tile(state, 1L)

  expect_equal(out$board[1, 1], 8L)
  expect_equal(out$board[1, 2], 0L)
  expect_equal(sum(out$board > 0L), 1L)
  expect_equal(out$score, 8)
  expect_equal(out$last_drop$created, 8L)
  expect_equal(out$last_drop$component_sizes, 3L)
  expect_equal(out$animation$frames[[out$animation$final_frame]]$board, out$board)
})

test_that("cascades repeat until the active tile is stable", {
  state <- new_game(seed = 1L)
  state$board[1, 1] <- 2L
  state$board[1, 2] <- 4L
  state$next_tiles <- c(2L, 4L, 8L)

  out <- drop_tile(state, 1L)

  expect_equal(out$board[1, 1], 8L)
  expect_equal(out$board[1, 2], 0L)
  expect_equal(out$score, 12)
  expect_equal(out$last_drop$created, c(4L, 8L))
  expect_equal(out$last_drop$component_sizes, c(2L, 2L))
})

test_that("by-product cascades merge components away from the active tile", {
  config <- game_config(rows = 4L, cols = 4L, next_count = 3L)
  state <- new_game(config, seed = 1L)
  state$board[1, 1] <- 2L
  state$board[1, 2] <- 2L
  state$board[2, 2] <- 128L
  state$board[1, 3] <- 128L
  state$next_tiles <- c(2L, 4L, 8L)

  out <- drop_tile(state, 1L)

  expect_equal(out$board[1, 1], 8L)
  expect_equal(out$board[1, 2], 256L)
  expect_equal(out$board[1, 3], 0L)
  expect_equal(out$score, 264)
  expect_equal(out$last_drop$created, c(8L, 256L))
  expect_equal(out$last_drop$component_sizes, c(3L, 2L))
  expect_equal(out$animation$frames[[out$animation$final_frame]]$board, out$board)
})

test_that("global by-product cascades can trigger further active merges", {
  config <- game_config(rows = 3L, cols = 4L, next_count = 3L)
  state <- new_game(config, seed = 1L)
  state$board[1, 1] <- 4L
  state$board[1, 2] <- 2L
  state$board[1, 3] <- 2L
  state$next_tiles <- c(16L, 2L, 2L)

  out <- drop_tile(state, 4L)

  expect_equal(out$board[1, 1], 0L)
  expect_equal(out$board[1, 2], 8L)
  expect_equal(out$board[1, 4], 16L)
  expect_equal(out$score, 12)
  expect_equal(out$last_drop$created, c(4L, 8L))
  expect_equal(out$last_drop$component_sizes, c(2L, 2L))
})

test_that("multiple by-product components resolve in deterministic scan order", {
  config <- game_config(rows = 3L, cols = 5L, next_count = 3L)
  state <- new_game(config, seed = 1L)
  state$board[1, 1] <- 2L
  state$board[1, 2] <- 2L
  state$board[2, 4] <- 8L
  state$board[2, 5] <- 8L
  state$next_tiles <- c(64L, 2L, 2L)

  out <- drop_tile(state, 3L)

  expect_equal(out$last_drop$created, c(4L, 16L))
  expect_equal(out$last_drop$component_sizes, c(2L, 2L))
  expect_equal(out$board[1, 1], 4L)
  expect_equal(out$board[1, 4], 16L)
  expect_equal(out$board[1, 3], 64L)
  expect_equal(out$score, 20)
})

test_that("replacement tiles follow the current board maximum", {
  state <- new_game(seed = 1L)
  state$next_tiles <- c(2L, 2L, 2L)

  out <- drop_tile(state, 3L)

  expect_equal(out$next_tiles[[3L]], 2L)

  state <- new_game(seed = 1L)
  state$board[1, 2] <- 8L
  state$next_tiles <- c(2L, 2L, 2L)

  out <- drop_tile(state, 3L)

  expect_true(out$next_tiles[[3L]] %in% c(2L, 4L, 8L))
  expect_equal(out$max_observed_tile, 8L)
})

test_that("continue_game validates state and consumes available continues", {
  state <- new_game(seed = 1L)

  expect_error(continue_game(state), "not over")

  state$over <- TRUE
  for (remaining in 2:0) {
    state <- continue_game(state)
    expect_false(state$over)
    expect_equal(state$continues_remaining, remaining)
    state$over <- TRUE
  }

  expect_error(continue_game(state), "No continues remain")
})

test_that("continue_game clears configured top rows and preserves game progress", {
  config <- game_config(rows = 5L, cols = 3L, next_count = 3L, continue_clear_rows = 3L)
  state <- new_game(config, seed = 1L)
  state$board <- matrix(seq_len(15L), nrow = 5L, ncol = 3L)
  state$score <- 1234
  state$moves <- 9L
  state$next_tiles <- c(2L, 4L, 8L)
  state$rng_seed <- 77
  state$max_observed_tile <- 1024L
  state$over <- TRUE

  out <- continue_game(state)

  expect_false(out$over)
  expect_equal(out$score, state$score)
  expect_equal(out$moves, state$moves)
  expect_equal(out$next_tiles, state$next_tiles)
  expect_equal(out$rng_seed, state$rng_seed)
  expect_true(all(out$board[3:5, ] == 0L))
  expect_equal(out$board[1:2, ], state$board[1:2, ])
  expect_equal(out$continues_used, 1L)
  expect_equal(out$continues_remaining, 2L)
  expect_equal(out$last_continue$cleared_rows, 3L)
  expect_equal(out$max_observed_tile, 1024L)
})

test_that("continue_game preserves max observed spawn cap after clearing largest tile", {
  config <- game_config(
    rows = 5L,
    cols = 3L,
    next_count = 3L,
    spawn_distribution = "uniform"
  )
  state <- new_game(config, seed = 1L)
  state$board[5L, ] <- c(256L, 64L, 32L)
  state$over <- TRUE
  state$next_tiles <- c(2L, 2L, 2L)
  state$max_observed_tile <- 256L

  continued <- continue_game(state)
  expect_equal(max(continued$board), 0L)
  expect_equal(continued$max_observed_tile, 256L)

  observed <- integer()
  for (seed in 1:200) {
    continued$rng_seed <- seed
    out <- drop_tile(continued, 1L)
    observed <- c(observed, out$next_tiles[[3L]])
  }

  expect_true(all(observed %in% (2L ^ seq_len(8))))
  expect_true(any(observed > 2L))
})

test_that("legacy states get default continue metadata", {
  state <- new_game(game_config(rows = 4L, cols = 2L), seed = 1L)
  state$board[4L, ] <- c(128L, 64L)
  state$over <- TRUE
  state$continues_used <- NULL
  state$continues_remaining <- NULL
  state$max_observed_tile <- NULL
  state$last_continue <- NULL

  out <- continue_game(state)

  expect_equal(out$continues_used, 1L)
  expect_equal(out$continues_remaining, 2L)
  expect_equal(out$max_observed_tile, 128L)
})

test_that("replacement tiles are capped at the configured maximum", {
  state <- new_game(seed = 1L)
  state$board[1, 2] <- 1024L
  state$next_tiles <- c(2L, 2L, 2L)

  observed <- integer()
  for (seed in 1:40) {
    state$rng_seed <- seed
    out <- drop_tile(state, 3L)
    observed <- c(observed, out$next_tiles[[3L]])
  }

  expect_true(all(observed %in% (2L ^ seq_len(8))))
  expect_true(all(observed <= 256L))
})

test_that("dynamic spawn distributions are reproducible by seed", {
  weighted <- new_game(game_config(spawn_distribution = "weighted"), seed = 9L)
  weighted$board[1, 2] <- 8L
  weighted$next_tiles <- c(2L, 2L, 2L)

  weighted_high <- new_game(game_config(spawn_distribution = "weighted_high"), seed = 9L)
  weighted_high$board[1, 2] <- 8L
  weighted_high$next_tiles <- c(2L, 2L, 2L)

  uniform <- new_game(game_config(spawn_distribution = "uniform"), seed = 9L)
  uniform$board[1, 2] <- 8L
  uniform$next_tiles <- c(2L, 2L, 2L)

  expect_equal(drop_tile(weighted, 3L)$next_tiles, drop_tile(weighted, 3L)$next_tiles)
  expect_equal(
    drop_tile(weighted_high, 3L)$next_tiles,
    drop_tile(weighted_high, 3L)$next_tiles
  )
  expect_equal(drop_tile(uniform, 3L)$next_tiles, drop_tile(uniform, 3L)$next_tiles)
})

test_that("weighted high spawning favors larger allowed replacement tiles", {
  make_state <- function(distribution, seed) {
    state <- new_game(game_config(spawn_distribution = distribution), seed = seed)
    state$board[1, 2] <- 8L
    state$next_tiles <- c(2L, 2L, 2L)
    state
  }

  low_replacements <- vapply(seq_len(200), function(seed) {
    drop_tile(make_state("weighted", seed), 3L)$next_tiles[[3L]]
  }, integer(1L))
  high_replacements <- vapply(seq_len(200), function(seed) {
    drop_tile(make_state("weighted_high", seed), 3L)$next_tiles[[3L]]
  }, integer(1L))

  expect_true(all(high_replacements %in% c(2L, 4L, 8L)))
  expect_gt(mean(high_replacements), mean(low_replacements))
  expect_gte(sum(high_replacements == 8L), sum(low_replacements == 8L))
})

test_that("full columns cannot receive a tile but open columns remain playable", {
  state <- new_game(seed = 1L)
  state$board[, 1] <- c(2L, 4L, 8L, 16L, 32L, 64L, 128L)
  state$next_tiles <- c(2L, 2L, 2L)

  expect_error(drop_tile(state, 1L), "Column is full")

  out <- drop_tile(state, 2L)

  expect_false(out$over)
  expect_gt(out$board[1, 2], 0L)
  expect_equal(out$last_drop$column, 2L)
})

test_that("game ends when no column has an open top cell", {
  config <- game_config(rows = 2L, cols = 2L, next_count = 1L)
  state <- new_game(config, seed = 1L)
  state$board[1, 1] <- 4L
  state$board[2, 1] <- 8L
  state$board[1, 2] <- 16L
  state$next_tiles <- 2L

  out <- drop_tile(state, 2L)

  expect_true(out$over)
  expect_equal(out$message, "Game over.")
})

test_that("a full left column does not prevent dropping into an open third column", {
  state <- new_game(seed = 1L)
  state$board <- matrix(
    c(
      128L, 512L, 1024L, 64L, 32L, 8L, 64L,
      8192L, 4096L, 2048L, 512L, 128L, 16L, 0L,
      256L, 2048L, 512L, 32L, 4L, 0L, 0L,
      4096L, 2L, 1024L, 128L, 256L, 8L, 0L,
      1024L, 32L, 256L, 64L, 16L, 128L, 0L
    ),
    nrow = 7L,
    ncol = 5L
  )
  state$next_tiles <- c(64L, 2L, 2L)

  out <- drop_tile(state, 3L)

  expect_equal(out$board[6L, 3L], 64L)
  expect_equal(out$last_drop$row, 6L)
  expect_false(out$over)
})
