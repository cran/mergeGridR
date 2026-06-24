test_that("Shiny server accepts browser-style drop input", {
  cache_dir <- tempfile("mergeGridR-cache-")
  old_cache <- Sys.getenv("MERGEGRIDR_CACHE_DIR", unset = NA_character_)
  Sys.setenv(MERGEGRIDR_CACHE_DIR = cache_dir)
  on.exit({
    if (is.na(old_cache)) {
      Sys.unsetenv("MERGEGRIDR_CACHE_DIR")
    } else {
      Sys.setenv(MERGEGRIDR_CACHE_DIR = old_cache)
    }
  }, add = TRUE)

  shiny::testServer(mergeGridR:::drop_number_server, {
    expect_equal(active_config()$next_count, 1L)
    expect_length(state()$next_tiles, 1L)
    expect_equal(visible_next_tiles(), state()$next_tiles)

    session$setInputs(drop_column = list(column = 3, nonce = 0.1))
    session$flushReact()

    expect_equal(state()$moves, 1L)
    expect_equal(sum(state()$board > 0L), 1L)
    expect_equal(visible_next_tiles(), state()$next_tiles)
    expect_equal(message(), "Dropped.")
  })
})

test_that("Shiny server advances the visible preview immediately after accepted drops", {
  cache_dir <- tempfile("mergeGridR-cache-")
  old_cache <- Sys.getenv("MERGEGRIDR_CACHE_DIR", unset = NA_character_)
  Sys.setenv(MERGEGRIDR_CACHE_DIR = cache_dir)
  on.exit({
    if (is.na(old_cache)) {
      Sys.unsetenv("MERGEGRIDR_CACHE_DIR")
    } else {
      Sys.setenv(MERGEGRIDR_CACHE_DIR = old_cache)
    }
  }, add = TRUE)

  shiny::testServer(mergeGridR:::drop_number_server, {
    session$setInputs(animate = TRUE, preview_horizon = 3L)
    session$flushReact()

    current <- state()
    current$next_tiles <- c(2L, 4L, 8L)
    state(current)
    visible_next_tiles(current$next_tiles)
    old_preview <- visible_next_tiles()

    session$setInputs(drop_column = list(column = 3L, nonce = 0.11))
    session$flushReact()

    expect_equal(state()$moves, 1L)
    expect_equal(visible_next_tiles()[1:2], old_preview[2:3])
    expect_equal(visible_next_tiles(), state()$next_tiles)

    visible_before_rejected_drop <- visible_next_tiles()
    current <- state()
    current$board[, 1L] <- c(2L, 4L, 8L, 16L, 32L, 64L, 128L)
    state(current)
    clear_animation_lock()

    session$setInputs(drop_column = list(column = 1L, nonce = 0.12))
    session$flushReact()

    expect_equal(visible_next_tiles(), visible_before_rejected_drop)
    expect_match(message(), "Column is full")
  })
})

test_that("Shiny server accepts autoplay controls", {
  cache_dir <- tempfile("mergeGridR-cache-")
  old_cache <- Sys.getenv("MERGEGRIDR_CACHE_DIR", unset = NA_character_)
  Sys.setenv(MERGEGRIDR_CACHE_DIR = cache_dir)
  on.exit({
    if (is.na(old_cache)) {
      Sys.unsetenv("MERGEGRIDR_CACHE_DIR")
    } else {
      Sys.setenv(MERGEGRIDR_CACHE_DIR = old_cache)
    }
  }, add = TRUE)

  shiny::testServer(mergeGridR:::drop_number_server, {
    session$setInputs(
      animate = FALSE,
      autoplay_strategy = "greedy",
      autoplay_future_mode = "visible"
    )

    session$setInputs(autoplay_hint = 1)
    session$flushReact()

    expect_true(selected_col() %in% seq_len(config$cols))
    expect_match(message(), "Hint: column")

    moves_before <- state()$moves
    session$setInputs(autoplay_step = 1)
    session$flushReact()

    expect_equal(state()$moves, moves_before + 1L)

    moves_before <- state()$moves
    session$setInputs(autoplay_run = TRUE)
    session$flushReact()

    expect_true(autoplay_running())
    expect_gte(state()$moves, moves_before + 1L)

    session$setInputs(autoplay_run = FALSE)
    session$flushReact()

    expect_false(autoplay_running())

    expect_equal(autoplay_speed(), 1L)
    expect_equal(autoplay_delay_ms(), 250L)
    session$setInputs(autoplay_speed_up = 1)
    session$flushReact()

    expect_equal(autoplay_speed(), 2L)
    expect_equal(autoplay_delay_ms(), 125L)
    expect_match(message(), "Autoplay speed x2")

    moves_before <- state()$moves
    session$setInputs(autoplay_instant = 1)
    session$flushReact()

    expect_gt(state()$moves, moves_before)
    expect_true(state()$over)
    expect_false(autoplay_running())
    expect_equal(visible_next_tiles(), state()$next_tiles)

    session$setInputs(restart = 1)
    session$flushReact()

    expect_equal(state()$moves, 0L)
    expect_equal(selected_col(), ceiling(config$cols / 2))
    expect_false(autoplay_running())
    expect_equal(autoplay_speed(), 1L)
    expect_equal(visible_next_tiles(), state()$next_tiles)
  })
})

test_that("Shiny server continues game-over states and restart resets counters", {
  cache_dir <- tempfile("mergeGridR-cache-")
  old_cache <- Sys.getenv("MERGEGRIDR_CACHE_DIR", unset = NA_character_)
  Sys.setenv(MERGEGRIDR_CACHE_DIR = cache_dir)
  on.exit({
    if (is.na(old_cache)) {
      Sys.unsetenv("MERGEGRIDR_CACHE_DIR")
    } else {
      Sys.setenv(MERGEGRIDR_CACHE_DIR = old_cache)
    }
  }, add = TRUE)

  shiny::testServer(mergeGridR:::drop_number_server, {
    current <- state()
    current$board[nrow(current$board), ] <- c(2L, 4L, 8L, 16L, 32L)
    current$over <- TRUE
    current$score <- 999
    current$moves <- 12L
    current$next_tiles <- c(2L)
    state(current)
    visible_next_tiles(current$next_tiles)
    session$flushReact()
    next_tiles_before_continue <- visible_next_tiles()

    expect_match(paste(as.character(output$game_over), collapse = "\n"), "Continue")

    session$setInputs(continue_game = 1L)
    session$flushReact()

    expect_false(state()$over)
    expect_equal(state()$score, 999)
    expect_equal(state()$moves, 12L)
    expect_equal(state()$continues_used, 1L)
    expect_equal(state()$continues_remaining, 2L)
    expect_true(all(state()$board[5:7, ] == 0L))
    expect_equal(visible_next_tiles(), next_tiles_before_continue)
    expect_equal(visible_next_tiles(), state()$next_tiles)
    expect_match(message(), "Continued")

    session$setInputs(restart = 1L)
    session$flushReact()

    expect_equal(state()$moves, 0L)
    expect_equal(state()$continues_used, 0L)
    expect_equal(state()$continues_remaining, 3L)
    expect_equal(visible_next_tiles(), state()$next_tiles)
  })
})

test_that("Shiny preview horizon applies before play and defers after play starts", {
  cache_dir <- tempfile("mergeGridR-cache-")
  old_cache <- Sys.getenv("MERGEGRIDR_CACHE_DIR", unset = NA_character_)
  Sys.setenv(MERGEGRIDR_CACHE_DIR = cache_dir)
  on.exit({
    if (is.na(old_cache)) {
      Sys.unsetenv("MERGEGRIDR_CACHE_DIR")
    } else {
      Sys.setenv(MERGEGRIDR_CACHE_DIR = old_cache)
    }
  }, add = TRUE)

  mergeGridR:::set_high_score(111, preview_horizon = 1L)
  mergeGridR:::set_high_score(333, preview_horizon = 3L)

  shiny::testServer(mergeGridR:::drop_number_server, {
    session$setInputs(preview_horizon = 3L)
    session$flushReact()

    expect_equal(active_config()$next_count, 3L)
    expect_length(state()$next_tiles, 3L)
    expect_length(visible_next_tiles(), 3L)
    expect_equal(visible_next_tiles(), state()$next_tiles)
    expect_equal(best_score(), 333)

    session$setInputs(drop_column = list(column = 1L, nonce = 0.2))
    session$flushReact()
    expect_equal(state()$moves, 1L)

    session$setInputs(preview_horizon = 2L)
    session$flushReact()

    expect_equal(active_config()$next_count, 3L)
    expect_length(state()$next_tiles, 3L)
    expect_length(visible_next_tiles(), 3L)
    expect_equal(best_score(), 333)
    expect_match(message(), "Preview 2 will apply on restart")

    session$setInputs(restart = 1L)
    session$flushReact()

    expect_equal(active_config()$next_count, 2L)
    expect_length(state()$next_tiles, 2L)
    expect_length(visible_next_tiles(), 2L)
    expect_equal(visible_next_tiles(), state()$next_tiles)
    expect_equal(state()$moves, 0L)
    expect_equal(best_score(), 0)
  })
})
