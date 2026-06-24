test_that("autoplay strategies return legal candidate moves", {
  state <- new_game(seed = 1L)
  state$next_tiles <- c(2L, 4L, 8L)

  for (strategy in c("greedy", "lookahead", "growth_lookahead", "monte_carlo")) {
    move <- autoplay_move(
      state,
      strategy = strategy,
      depth = 2L,
      simulations = 3L,
      horizon = 4L,
      seed = 11L
    )

    expect_true(move$column %in% seq_len(ncol(state$board)))
    expect_equal(move$strategy, strategy)
    expect_equal(move$future_mode, "visible")
    expect_s3_class(move$candidates, "data.frame")
    expect_true(all(move$candidates$column %in% seq_len(ncol(state$board))))
    if (identical(strategy, "growth_lookahead")) {
      expect_true("growth_bonus" %in% names(move$candidates))
    }
  }
})

test_that("greedy autoplay prefers an immediate merge", {
  state <- new_game(seed = 1L)
  state$board[1, 1] <- 4L
  state$board[1, 2] <- 2L
  state$board[1, 3] <- 4L
  state$next_tiles <- c(2L, 4L, 8L)

  move <- autoplay_move(state, strategy = "greedy", seed = 7L)

  expect_equal(move$column, 2L)
  expect_gt(move$candidates$score_gain[move$candidates$column == 2L], 0)
})

test_that("growth lookahead prefers large three-tile merge opportunities", {
  state <- new_game(seed = 1L)
  state$board[1, 1] <- 64L
  state$board[1, 3] <- 64L
  state$board[1, 4] <- 32L
  state$board[1, 5] <- 64L
  state$next_tiles <- c(64L, 2L, 2L)

  move <- autoplay_move(
    state,
    strategy = "growth_lookahead",
    depth = 2L,
    beam_width = 5L,
    seed = 19L
  )

  expect_equal(move$column, 2L)
  expect_equal(move$candidates$growth_bonus[move$candidates$column == 2L], 2560)
  expect_equal(move$candidates$score_gain[move$candidates$column == 2L], 256)
  expect_gt(
    move$candidates$score_estimate[move$candidates$column == 2L],
    move$candidates$score_estimate[move$candidates$column == 5L]
  )
})

test_that("autoplay excludes full columns and handles game-over states", {
  state <- new_game(seed = 1L)
  state$board[, 1] <- c(2L, 4L, 8L, 16L, 32L, 64L, 128L)

  move <- autoplay_move(state, strategy = "lookahead", depth = 2L, seed = 3L)

  expect_false(1L %in% move$candidates$column)

  state$over <- TRUE
  over_move <- autoplay_move(state, strategy = "growth_lookahead")

  expect_true(is.na(over_move$column))
  expect_equal(nrow(over_move$candidates), 0L)
  expect_true("growth_bonus" %in% names(over_move$candidates))
})

test_that("visible-future planning ignores the state's hidden RNG seed", {
  first <- new_game(seed = 1L)
  first$next_tiles <- c(2L, 4L, 8L)
  second <- first
  first$rng_seed <- 11
  second$rng_seed <- 999999

  move_a <- autoplay_move(first, strategy = "growth_lookahead", depth = 5L, future_mode = "visible", seed = 31L)
  move_b <- autoplay_move(second, strategy = "growth_lookahead", depth = 5L, future_mode = "visible", seed = 31L)

  expect_equal(move_a$column, move_b$column)
  expect_equal(move_a$candidates, move_b$candidates)
})

test_that("rng future mode is reproducible for the same state", {
  state <- new_game(seed = 12L)
  state$next_tiles <- c(2L, 4L, 8L)

  move_a <- autoplay_move(
    state,
    strategy = "monte_carlo",
    simulations = 4L,
    horizon = 5L,
    future_mode = "rng",
    seed = 44L
  )
  move_b <- autoplay_move(
    state,
    strategy = "monte_carlo",
    simulations = 4L,
    horizon = 5L,
    future_mode = "rng",
    seed = 44L
  )

  expect_equal(move_a$column, move_b$column)
  expect_equal(move_a$candidates, move_b$candidates)

  growth_a <- autoplay_move(
    state,
    strategy = "growth_lookahead",
    depth = 2L,
    beam_width = 4L,
    future_mode = "rng",
    seed = 44L
  )
  growth_b <- autoplay_move(
    state,
    strategy = "growth_lookahead",
    depth = 2L,
    beam_width = 4L,
    future_mode = "rng",
    seed = 44L
  )

  expect_equal(growth_a$column, growth_b$column)
  expect_equal(growth_a$candidates, growth_b$candidates)
})

test_that("fast drops match final animated drops without trace data", {
  state <- new_game(seed = 1L)
  state$board[1, 1] <- 2L
  state$next_tiles <- c(2L, 4L, 8L)

  animated <- drop_tile(state, 1L)
  fast <- mergeGridR:::drop_tile_fast(state, 1L)

  expect_equal(fast$board, animated$board)
  expect_equal(fast$score, animated$score)
  expect_equal(fast$next_tiles, animated$next_tiles)
  expect_equal(fast$rng_seed, animated$rng_seed)
  expect_equal(fast$last_drop, animated$last_drop)
  expect_equal(fast$animation$frame_count, 0L)
})

test_that("autoplay_game plays legal monotone-score histories", {
  state <- new_game(seed = 5L)

  game <- autoplay_game(
    state,
    strategy = "growth_lookahead",
    max_moves = 6L,
    depth = 2L,
    beam_width = 5L,
    keep_states = TRUE,
    seed = 9L
  )

  expect_lte(nrow(game$history), 6L)
  expect_equal(game$final_state$moves, nrow(game$history))
  expect_true(all(game$history$score_after >= game$history$score_before))
  expect_equal(length(game$states), nrow(game$history) + 1L)
})
