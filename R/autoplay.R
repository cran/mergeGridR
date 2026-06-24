AUTOPLAY_DEFAULT_SEED <- 104729L

normalize_autoplay_seed <- function(seed) {
  if (is.null(seed)) {
    return(AUTOPLAY_DEFAULT_SEED)
  }
  if (length(seed) != 1L || is.na(seed) || seed != as.integer(seed) || seed <= 0) {
    stop("seed must be NULL or a single positive integer.", call. = FALSE)
  }
  as.integer(seed)
}

next_autoplay_seed <- function(seed) {
  out <- (1664525 * as.numeric(seed) + 1013904223) %% .Machine$integer.max
  out <- as.integer(out)
  if (out <= 0L) 1L else out
}

autoplay_seed_at <- function(seed, index) {
  out <- normalize_autoplay_seed(seed)
  for (i in seq_len(as_int_scalar(index, "index", min = 1L))) {
    out <- next_autoplay_seed(out)
  }
  out
}

autoplay_state <- function(state, future_mode, seed) {
  if (identical(future_mode, "visible")) {
    state$rng_seed <- as.numeric(normalize_autoplay_seed(seed))
  }
  state
}

legal_columns <- function(state) {
  if (isTRUE(state$over)) {
    return(integer())
  }
  board <- state$board
  which(board[nrow(board), ] == 0L)
}

column_heights <- function(board) {
  vapply(seq_len(ncol(board)), function(col) {
    filled <- which(board[, col] > 0L)
    if (length(filled)) max(filled) else 0L
  }, integer(1L))
}

board_holes <- function(board, heights) {
  sum(vapply(seq_len(ncol(board)), function(col) {
    height <- heights[[col]]
    if (height <= 0L) {
      return(0L)
    }
    sum(board[seq_len(height), col] == 0L)
  }, integer(1L)))
}

merge_potential <- function(board) {
  total <- 0
  if (nrow(board) > 1L) {
    vertical <- board[-nrow(board), , drop = FALSE] == board[-1L, , drop = FALSE] &
      board[-nrow(board), , drop = FALSE] > 0L
    total <- total + sum(log2(board[-nrow(board), , drop = FALSE][vertical]))
  }
  if (ncol(board) > 1L) {
    horizontal <- board[, -ncol(board), drop = FALSE] == board[, -1L, drop = FALSE] &
      board[, -ncol(board), drop = FALSE] > 0L
    total <- total + sum(log2(board[, -ncol(board), drop = FALSE][horizontal]))
  }
  as.numeric(total)
}

board_quality <- function(state) {
  board <- state$board
  heights <- column_heights(board)
  values <- board[board > 0L]
  empty <- sum(board == 0L)
  total_height <- sum(heights)
  max_height <- max(heights)
  bumpiness <- if (length(heights) > 1L) sum(abs(diff(heights))) else 0L
  holes <- board_holes(board, heights)
  max_tile <- if (length(values)) log2(max(values)) else 0

  empty * 5 +
    merge_potential(board) * 6 +
    max_tile * 4 -
    total_height * 1.2 -
    max_height * 3 -
    bumpiness * 1.5 -
    holes * 8
}

state_value <- function(state, base_score) {
  penalty <- if (isTRUE(state$over)) -10000 else 0
  (as.numeric(state$score) - as.numeric(base_score)) * 20 + board_quality(state) + penalty
}

growth_merge_bonus <- function(state) {
  last_drop <- state$last_drop
  if (!is.list(last_drop) ||
      is.null(last_drop$created) ||
      is.null(last_drop$component_sizes)) {
    return(0)
  }

  created <- as.numeric(last_drop$created)
  sizes <- as.numeric(last_drop$component_sizes)
  n <- min(length(created), length(sizes))
  if (!n) {
    return(0)
  }

  created <- created[seq_len(n)]
  sizes <- sizes[seq_len(n)]
  keep <- !is.na(created) & !is.na(sizes) & sizes >= 3 & created > 0
  if (!any(keep)) {
    return(0)
  }

  sum(pmax(sizes[keep] - 2, 0) * created[keep] * ifelse(created[keep] >= 64, 10, 4))
}

growth_path_value <- function(state, base_score, cumulative_growth_bonus) {
  state_value(state, base_score) + cumulative_growth_bonus
}

empty_candidates <- function(growth = FALSE) {
  candidates <- data.frame(
    column = integer(),
    score_estimate = numeric(),
    score_gain = numeric(),
    heuristic = numeric(),
    depth = integer(),
    simulations = integer()
  )
  if (isTRUE(growth)) {
    candidates$growth_bonus <- numeric()
  }
  candidates
}

candidate_row <- function(column,
                          estimate,
                          score_gain,
                          heuristic,
                          depth,
                          simulations,
                          growth_bonus = NULL) {
  candidate <- data.frame(
    column = as.integer(column),
    score_estimate = as.numeric(estimate),
    score_gain = as.numeric(score_gain),
    heuristic = as.numeric(heuristic),
    depth = as.integer(depth),
    simulations = as.integer(simulations)
  )
  if (!is.null(growth_bonus)) {
    candidate$growth_bonus <- as.numeric(growth_bonus)
  }
  candidate
}

rank_candidates <- function(candidates) {
  if (!nrow(candidates)) {
    return(candidates)
  }
  if ("growth_bonus" %in% names(candidates)) {
    return(candidates[
      order(-candidates$score_estimate, -candidates$growth_bonus, -candidates$score_gain, candidates$column),
      ,
      drop = FALSE
    ])
  }
  candidates[order(-candidates$score_estimate, -candidates$score_gain, candidates$column), , drop = FALSE]
}

greedy_candidates <- function(state, future_mode, seed) {
  state <- autoplay_state(state, future_mode, seed)
  cols <- legal_columns(state)
  if (!length(cols)) {
    return(empty_candidates())
  }
  base_score <- state$score
  rows <- lapply(cols, function(col) {
    out <- drop_tile_fast(state, col)
    heuristic <- board_quality(out)
    candidate_row(
      col,
      state_value(out, base_score),
      out$score - base_score,
      heuristic,
      1L,
      NA_integer_
    )
  })
  rank_candidates(do.call(rbind, rows))
}

lookahead_value <- function(state, remaining_depth, beam_width, base_score) {
  if (remaining_depth <= 0L || isTRUE(state$over)) {
    return(state_value(state, base_score))
  }

  fringe <- list(state)
  for (level in seq_len(remaining_depth)) {
    expanded <- list()
    for (candidate in fringe) {
      cols <- legal_columns(candidate)
      if (!length(cols)) {
        expanded[[length(expanded) + 1L]] <- candidate
        next
      }
      for (col in cols) {
        expanded[[length(expanded) + 1L]] <- drop_tile_fast(candidate, col)
      }
    }
    if (!length(expanded)) {
      break
    }
    estimates <- vapply(expanded, state_value, numeric(1L), base_score = base_score)
    keep <- order(-estimates)
    keep <- keep[seq_len(min(length(keep), beam_width))]
    fringe <- expanded[keep]
  }

  max(vapply(fringe, state_value, numeric(1L), base_score = base_score))
}

lookahead_candidates <- function(state, depth, beam_width, future_mode, seed) {
  state <- autoplay_state(state, future_mode, seed)
  cols <- legal_columns(state)
  if (!length(cols)) {
    return(empty_candidates())
  }
  base_score <- state$score
  rows <- lapply(cols, function(col) {
    out <- drop_tile_fast(state, col)
    estimate <- lookahead_value(out, depth - 1L, beam_width, base_score)
    candidate_row(
      col,
      estimate,
      out$score - base_score,
      board_quality(out),
      depth,
      NA_integer_
    )
  })
  rank_candidates(do.call(rbind, rows))
}

growth_lookahead_value <- function(state,
                                   remaining_depth,
                                   beam_width,
                                   base_score,
                                   cumulative_growth_bonus) {
  if (remaining_depth <= 0L || isTRUE(state$over)) {
    return(growth_path_value(state, base_score, cumulative_growth_bonus))
  }

  fringe <- list(list(state = state, growth_bonus = cumulative_growth_bonus))
  for (level in seq_len(remaining_depth)) {
    expanded <- list()
    for (candidate in fringe) {
      cols <- legal_columns(candidate$state)
      if (!length(cols)) {
        expanded[[length(expanded) + 1L]] <- candidate
        next
      }
      for (col in cols) {
        out <- drop_tile_fast(candidate$state, col)
        expanded[[length(expanded) + 1L]] <- list(
          state = out,
          growth_bonus = candidate$growth_bonus + growth_merge_bonus(out)
        )
      }
    }
    if (!length(expanded)) {
      break
    }
    estimates <- vapply(expanded, function(candidate) {
      growth_path_value(candidate$state, base_score, candidate$growth_bonus)
    }, numeric(1L))
    keep <- order(-estimates)
    keep <- keep[seq_len(min(length(keep), beam_width))]
    fringe <- expanded[keep]
  }

  max(vapply(fringe, function(candidate) {
    growth_path_value(candidate$state, base_score, candidate$growth_bonus)
  }, numeric(1L)))
}

growth_lookahead_candidates <- function(state, depth, beam_width, future_mode, seed) {
  state <- autoplay_state(state, future_mode, seed)
  cols <- legal_columns(state)
  if (!length(cols)) {
    return(empty_candidates(growth = TRUE))
  }
  base_score <- state$score
  rows <- lapply(cols, function(col) {
    out <- drop_tile_fast(state, col)
    bonus <- growth_merge_bonus(out)
    estimate <- growth_lookahead_value(out, depth - 1L, beam_width, base_score, bonus)
    candidate_row(
      col,
      estimate,
      out$score - base_score,
      board_quality(out),
      depth,
      NA_integer_,
      growth_bonus = bonus
    )
  })
  rank_candidates(do.call(rbind, rows))
}

rollout_greedy_column <- function(state, base_score) {
  cols <- legal_columns(state)
  if (!length(cols)) {
    return(NA_integer_)
  }
  estimates <- vapply(cols, function(col) {
    out <- drop_tile_fast(state, col)
    state_value(out, base_score)
  }, numeric(1L))
  cols[order(-estimates, cols)][[1L]]
}

rollout_score <- function(state, horizon, base_score) {
  if (horizon <= 0L || isTRUE(state$over)) {
    return(state_value(state, base_score))
  }
  for (step in seq_len(horizon)) {
    column <- rollout_greedy_column(state, base_score)
    if (is.na(column)) {
      break
    }
    state <- drop_tile_fast(state, column)
    if (isTRUE(state$over)) {
      break
    }
  }
  state_value(state, base_score)
}

monte_carlo_candidates <- function(state, simulations, horizon, future_mode, seed) {
  cols <- legal_columns(state)
  if (!length(cols)) {
    return(empty_candidates())
  }
  base_score <- state$score
  rows <- lapply(cols, function(col) {
    estimates <- numeric(simulations)
    gains <- numeric(simulations)
    heuristics <- numeric(simulations)
    for (simulation in seq_len(simulations)) {
      sim_seed <- autoplay_seed_at(seed, simulation)
      sim_state <- autoplay_state(state, future_mode, sim_seed)
      out <- drop_tile_fast(sim_state, col)
      estimates[[simulation]] <- rollout_score(out, horizon - 1L, base_score)
      gains[[simulation]] <- out$score - base_score
      heuristics[[simulation]] <- board_quality(out)
    }
    candidate_row(
      col,
      mean(estimates),
      mean(gains),
      mean(heuristics),
      1L,
      simulations
    )
  })
  rank_candidates(do.call(rbind, rows))
}

autoplay_no_move <- function(strategy, future_mode) {
  list(
    column = NA_integer_,
    strategy = strategy,
    future_mode = future_mode,
    score_estimate = NA_real_,
    candidates = empty_candidates(growth = identical(strategy, "growth_lookahead"))
  )
}

#' Choose an autoplay move
#'
#' `autoplay_move()` scores the legal columns for a game state and returns the
#' recommended column without changing the state. The default strategy is a
#' depth-limited lookahead search. `future_mode = "visible"` plays fairly from
#' the visible queue and uses independent planning seeds for unknown future
#' tiles; `future_mode = "rng"` allows simulations to use the state's internal
#' deterministic random-number stream.
#'
#' @param state A game-state list returned by [new_game()] or [drop_tile()].
#' @param strategy Move-selection strategy: `"lookahead"`,
#'   `"growth_lookahead"`, `"monte_carlo"`, or `"greedy"`.
#' @param depth Lookahead depth for the `"lookahead"` and
#'   `"growth_lookahead"` strategies.
#' @param simulations Number of rollout simulations for `"monte_carlo"`.
#' @param horizon Maximum rollout length for `"monte_carlo"`.
#' @param beam_width Number of states retained per lookahead layer.
#' @param future_mode Whether planning uses only visible future information or
#'   the state's deterministic RNG stream.
#' @param seed Optional positive integer seed for visible-future planning.
#'
#' @return A list with `column`, `strategy`, `future_mode`, `score_estimate`,
#'   and a `candidates` data frame.
#'
#' @section Reinforcement-learning extensions:
#' Natural next steps include tabular Q-learning on handcrafted board features,
#' approximate Q-learning using the current heuristic features, Deep Q-Networks
#' with legal-action masks, PPO or actor-critic policy gradients, MCTS/UCT
#' rollouts over the deterministic engine, and evolution strategies for tuning
#' heuristic weights before introducing neural models.
#'
#' @export
autoplay_move <- function(state,
                          strategy = c("lookahead", "growth_lookahead", "monte_carlo", "greedy"),
                          depth = 3L,
                          simulations = 100L,
                          horizon = 30L,
                          beam_width = 10L,
                          future_mode = c("visible", "rng"),
                          seed = NULL) {
  if (!is.list(state) || !is.matrix(state$board)) {
    stop("state must be a game-state list returned by new_game().", call. = FALSE)
  }
  strategy <- match.arg(strategy)
  future_mode <- match.arg(future_mode)
  depth <- as_int_scalar(depth, "depth", min = 1L)
  simulations <- as_int_scalar(simulations, "simulations", min = 1L)
  horizon <- as_int_scalar(horizon, "horizon", min = 1L)
  beam_width <- as_int_scalar(beam_width, "beam_width", min = 1L)

  if (!length(legal_columns(state))) {
    return(autoplay_no_move(strategy, future_mode))
  }

  candidates <- switch(
    strategy,
    greedy = greedy_candidates(state, future_mode, seed),
    lookahead = lookahead_candidates(state, depth, beam_width, future_mode, seed),
    growth_lookahead = growth_lookahead_candidates(state, depth, beam_width, future_mode, seed),
    monte_carlo = monte_carlo_candidates(state, simulations, horizon, future_mode, seed)
  )
  candidates <- rank_candidates(candidates)
  if (!nrow(candidates)) {
    return(autoplay_no_move(strategy, future_mode))
  }

  list(
    column = as.integer(candidates$column[[1L]]),
    strategy = strategy,
    future_mode = future_mode,
    score_estimate = as.numeric(candidates$score_estimate[[1L]]),
    candidates = candidates
  )
}

empty_autoplay_history <- function() {
  data.frame(
    move = integer(),
    column = integer(),
    strategy = character(),
    future_mode = character(),
    score_before = numeric(),
    score_after = numeric(),
    score_gain = numeric(),
    score_estimate = numeric(),
    over = logical(),
    stringsAsFactors = FALSE
  )
}

#' Play a game with autoplay
#'
#' @param state Initial game state.
#' @param strategy Strategy passed to [autoplay_move()].
#' @param max_moves Maximum number of moves to play.
#' @param keep_states If `TRUE`, include each intermediate state in the result.
#' @param ... Additional arguments passed to [autoplay_move()].
#'
#' @return A list with `final_state`, `history`, and `states`.
#' @export
autoplay_game <- function(state = new_game(),
                          strategy = "lookahead",
                          max_moves = 1000L,
                          keep_states = FALSE,
                          ...) {
  if (!is.list(state) || !is.matrix(state$board)) {
    stop("state must be a game-state list returned by new_game().", call. = FALSE)
  }
  max_moves <- as_int_scalar(max_moves, "max_moves", min = 1L)
  keep_states <- isTRUE(keep_states)

  history <- vector("list", max_moves)
  kept_states <- if (keep_states) list(state) else NULL
  played <- 0L

  for (move_index in seq_len(max_moves)) {
    if (isTRUE(state$over)) {
      break
    }
    decision <- autoplay_move(state, strategy = strategy, ...)
    if (is.na(decision$column)) {
      break
    }

    score_before <- state$score
    state <- drop_tile_fast(state, decision$column)
    played <- played + 1L
    history[[played]] <- data.frame(
      move = played,
      column = decision$column,
      strategy = decision$strategy,
      future_mode = decision$future_mode,
      score_before = score_before,
      score_after = state$score,
      score_gain = state$score - score_before,
      score_estimate = decision$score_estimate,
      over = isTRUE(state$over),
      stringsAsFactors = FALSE
    )
    if (keep_states) {
      kept_states[[length(kept_states) + 1L]] <- state
    }
  }

  list(
    final_state = state,
    history = if (played) do.call(rbind, history[seq_len(played)]) else empty_autoplay_history(),
    states = kept_states
  )
}
