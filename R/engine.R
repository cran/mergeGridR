normalize_seed <- function(seed) {
  if (is.null(seed)) {
    return(sample.int(.Machine$integer.max, 1L))
  }
  if (length(seed) != 1L || is.na(seed) || seed != as.integer(seed) || seed <= 0) {
    stop("seed must be NULL or a single positive integer.", call. = FALSE)
  }
  as.integer(seed)
}

#' Start a new Merge Grid game
#'
#' @param config A configuration list created by [game_config()].
#' @param seed Optional positive integer seed for reproducible tile queues.
#'
#' @return A game-state list containing the board, score, queue, and status.
#' @export
new_game <- function(config = game_config(), seed = NULL) {
  # Rebuild through game_config() so partial user-supplied lists are normalized.
  config <- normalize_game_config(config)
  .cpp_new_game(config, normalize_seed(seed))
}

normalize_game_state <- function(state) {
  if (!is.list(state) || !is.matrix(state$board)) {
    stop("state must be a game-state list returned by new_game().", call. = FALSE)
  }
  state$config <- normalize_game_config(if (is.null(state$config)) game_config() else state$config)
  state
}

#' Drop the next tile into a column
#'
#' @param state A game-state list returned by [new_game()] or this function.
#' @param column One-based column index.
#'
#' @return The updated game-state list.
#' @export
drop_tile <- function(state, column) {
  state <- normalize_game_state(state)
  column <- as_int_scalar(column, "column", min = 1L)
  .cpp_drop_tile(state, column)
}

drop_tile_fast <- function(state, column) {
  state <- normalize_game_state(state)
  column <- as_int_scalar(column, "column", min = 1L)
  .cpp_drop_tile_fast(state, column)
}

#' Continue after game over
#'
#' Clears the configured number of top rows after a game-over state while
#' preserving score, moves, queue, random-number state, and the largest observed
#' tile used for future spawning.
#'
#' @param state A game-state list returned by [new_game()], [drop_tile()], or
#'   this function.
#'
#' @return The continued game-state list.
#' @export
continue_game <- function(state) {
  state <- normalize_game_state(state)
  .cpp_continue_game(state)
}
