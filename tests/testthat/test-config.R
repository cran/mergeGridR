test_that("game_config validates board and spawn settings", {
  config <- game_config()
  expect_equal(config$rows, 7L)
  expect_equal(config$next_count, 1L)
  expect_equal(config$spawn_distribution, "weighted")
  expect_equal(config$spawn_weight_decay, 0.55)
  expect_equal(config$max_spawn_value, 256L)
  expect_equal(config$max_continues, 3L)
  expect_equal(config$continue_clear_rows, 3L)

  expect_error(game_config(rows = 1L), "rows")
  expect_error(game_config(spawn_distribution = "other"), "arg")
  expect_error(game_config(spawn_weight_decay = 0), "spawn_weight_decay")
  expect_error(game_config(spawn_weight_decay = 1.5), "spawn_weight_decay")
  expect_error(game_config(max_spawn_value = 3L), "power of two")
  expect_error(game_config(max_continues = -1L), "max_continues")
  expect_error(game_config(continue_clear_rows = 0L), "continue_clear_rows")
  expect_equal(game_config(spawn_distribution = "uniform")$spawn_distribution, "uniform")
  expect_equal(
    game_config(spawn_distribution = "weighted_high")$spawn_distribution,
    "weighted_high"
  )
})
