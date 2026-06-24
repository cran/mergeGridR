test_that("autoplay benchmark presets have the expected schema", {
  quality <- autoplay_benchmark_settings("quality")
  fast <- autoplay_benchmark_settings("fast")
  required <- c("setting_id", "strategy", "depth", "beam_width", "simulations", "horizon")

  expect_equal(names(quality), required)
  expect_equal(names(fast), required)
  expect_equal(
    quality$setting_id,
    c(
      "greedy",
      "lookahead_d2_b5",
      "lookahead_d3_b10",
      "lookahead_d4_b15",
      "growth_lookahead_d3_b10",
      "growth_lookahead_d4_b15",
      "mc_s10_h12",
      "mc_s25_h20",
      "mc_s50_h30"
    )
  )
  expect_equal(
    fast$setting_id,
    c("greedy", "lookahead_d2_b5", "growth_lookahead_d2_b5", "mc_s10_h12")
  )
})

test_that("autoplay benchmark returns summary and run rows", {
  settings <- autoplay_benchmark_settings("fast")
  result <- benchmark_autoplay_strategies(
    n_games = 2L,
    max_moves = 10L,
    settings = settings,
    seed = 123L,
    workers = 1L
  )

  expect_named(result, c("summary", "runs", "settings", "config", "seed"))
  expect_equal(nrow(result$runs), nrow(settings) * 2L)
  expect_equal(nrow(result$summary), nrow(settings))
  expect_true(all(result$runs$setting_id %in% settings$setting_id))
  expect_true(all(result$runs$moves <= 10L))
  expect_true(all(result$runs$score >= 0))
  expect_true(all(c("score_rank", "speed_rank", "efficiency_rank") %in% names(result$summary)))
})

test_that("autoplay benchmark is reproducible for seeded sequential runs", {
  settings <- autoplay_benchmark_settings("fast")
  first <- benchmark_autoplay_strategies(
    n_games = 2L,
    max_moves = 10L,
    settings = settings,
    seed = 456L,
    workers = 1L
  )
  second <- benchmark_autoplay_strategies(
    n_games = 2L,
    max_moves = 10L,
    settings = settings,
    seed = 456L,
    workers = 1L
  )

  stable_run_cols <- setdiff(names(first$runs), "elapsed_sec")
  expect_equal(first$runs[stable_run_cols], second$runs[stable_run_cols])
  expect_equal(first$settings, second$settings)
  expect_equal(first$seed, second$seed)
})

test_that("autoplay benchmark summary matches run rows", {
  settings <- autoplay_benchmark_settings("fast")
  result <- benchmark_autoplay_strategies(
    n_games = 3L,
    max_moves = 10L,
    settings = settings,
    seed = 789L,
    workers = 1L
  )

  for (setting_id in settings$setting_id) {
    runs <- result$runs[result$runs$setting_id == setting_id, , drop = FALSE]
    summary <- result$summary[result$summary$setting_id == setting_id, , drop = FALSE]

    expect_equal(summary$n_games, nrow(runs))
    expect_equal(summary$score_mean, mean(runs$score))
    expect_equal(summary$moves_mean, mean(runs$moves))
    expect_equal(summary$game_over_rate, mean(runs$over))
    expect_equal(summary$max_tile_max, max(runs$max_tile))
  }
})

test_that("autoplay benchmark can run with base parallel workers", {
  skip_on_cran()
  skip_if(
    !length(find.package("mergeGridR", quiet = TRUE, lib.loc = .libPaths())),
    "mergeGridR must be installed for PSOCK worker tests"
  )
  skip_if(parallel::detectCores(logical = FALSE) < 2L)

  settings <- autoplay_benchmark_settings("fast")[1:2, , drop = FALSE]
  sequential <- benchmark_autoplay_strategies(
    n_games = 1L,
    max_moves = 5L,
    settings = settings,
    seed = 321L,
    workers = 1L
  )
  parallel <- benchmark_autoplay_strategies(
    n_games = 1L,
    max_moves = 5L,
    settings = settings,
    seed = 321L,
    workers = 2L
  )

  stable_run_cols <- setdiff(names(sequential$runs), "elapsed_sec")
  expect_equal(sequential$runs[stable_run_cols], parallel$runs[stable_run_cols])
})
