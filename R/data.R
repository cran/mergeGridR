#' Example autoplay benchmark results
#'
#' A small deterministic benchmark produced by [benchmark_autoplay_strategies()]
#' using `autoplay_benchmark_settings("fast")`, `n_games = 5`,
#' `max_moves = 50`, and `seed = 20260609`.
#'
#' @format A list with five elements:
#' \describe{
#'   \item{summary}{Aggregate metrics by autoplay setting.}
#'   \item{runs}{One row per simulated game and setting.}
#'   \item{settings}{The benchmark settings grid.}
#'   \item{config}{The game configuration.}
#'   \item{seed}{The top-level benchmark seed.}
#' }
"autoplay_benchmark_results"
