test_that("board widgets construct with and without animation", {
  state <- new_game(seed = 1L)
  state$next_tiles <- c(2L, 4L, 8L)
  state <- drop_tile(state, 3L)

  static <- mergeGridR:::board_widget(state, selected_col = 3L, animate = FALSE)
  animated <- mergeGridR:::board_widget(state, selected_col = 3L, animate = TRUE)

  expect_s3_class(static, "ggWebGL")
  expect_s3_class(static, "htmlwidget")
  expect_s3_class(animated, "ggWebGL")
  expect_s3_class(animated, "htmlwidget")
})
