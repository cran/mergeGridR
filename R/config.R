as_int_scalar <- function(value, name, min = 1L) {
  if (length(value) != 1L || is.na(value) || value != as.integer(value) ||
      value < min) {
    stop(name, " must be a single integer >= ", min, ".", call. = FALSE)
  }
  as.integer(value)
}

as_number_scalar <- function(value, name, min = -Inf, max = Inf) {
  if (length(value) != 1L || is.na(value) || !is.finite(value) ||
      value < min || value > max) {
    stop(name, " must be a single finite number between ", min, " and ", max, ".",
         call. = FALSE)
  }
  as.numeric(value)
}

game_config_names <- function() {
  c(
    "rows", "cols", "next_count", "spawn_distribution",
    "spawn_weight_decay", "max_spawn_value",
    "max_continues", "continue_clear_rows"
  )
}

normalize_game_config <- function(config) {
  if (!is.list(config)) {
    stop("config must be created by game_config().", call. = FALSE)
  }
  args <- config[intersect(names(config), game_config_names())]
  do.call(game_config, args)
}

#' Create Merge Grid game configuration
#'
#' @param rows,cols Board size. Row 1 is the bottom row.
#' @param next_count Preview horizon: number of upcoming tiles kept in the
#'   queue.
#' @param spawn_distribution Sampling strategy for newly provided tiles.
#' @param spawn_weight_decay Geometric weight decay for `"weighted"` and
#'   `"weighted_high"` spawning. Smaller values more strongly favor the chosen
#'   end of the allowed tile range.
#' @param max_spawn_value Maximum tile value that can enter the queue.
#' @param max_continues Number of manual continues available after game over.
#' @param continue_clear_rows Number of top rows cleared by each continue.
#'
#' @return A list used by [new_game()].
#' @export
game_config <- function(rows = 7L,
                        cols = 5L,
                        next_count = 1L,
                        spawn_distribution = c("weighted", "uniform", "weighted_high"),
                        spawn_weight_decay = 0.55,
                        max_spawn_value = 256L,
                        max_continues = 3L,
                        continue_clear_rows = 3L) {
  rows <- as_int_scalar(rows, "rows", min = 2L)
  cols <- as_int_scalar(cols, "cols", min = 2L)
  next_count <- as_int_scalar(next_count, "next_count", min = 1L)
  spawn_distribution <- match.arg(spawn_distribution)
  spawn_weight_decay <- as_number_scalar(
    spawn_weight_decay,
    "spawn_weight_decay",
    min = .Machine$double.eps,
    max = 1
  )
  max_spawn_value <- as_int_scalar(max_spawn_value, "max_spawn_value", min = 2L)
  max_continues <- as_int_scalar(max_continues, "max_continues", min = 0L)
  continue_clear_rows <- as_int_scalar(
    continue_clear_rows,
    "continue_clear_rows",
    min = 1L
  )

  if (max_spawn_value != 2L ^ round(log2(max_spawn_value))) {
    stop("max_spawn_value must be a power of two.", call. = FALSE)
  }

  list(
    rows = rows,
    cols = cols,
    next_count = next_count,
    spawn_distribution = spawn_distribution,
    spawn_weight_decay = spawn_weight_decay,
    max_spawn_value = max_spawn_value,
    max_continues = max_continues,
    continue_clear_rows = continue_clear_rows
  )
}
