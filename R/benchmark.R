benchmark_seed_stream <- function(seed, n) {
  n <- as_int_scalar(n, "n", min = 1L)
  out <- integer(n)
  current <- normalize_seed(seed)
  for (i in seq_len(n)) {
    current <- next_autoplay_seed(current)
    out[[i]] <- current
  }
  out
}

required_benchmark_columns <- function() {
  c("setting_id", "strategy", "depth", "beam_width", "simulations", "horizon")
}

validate_benchmark_settings <- function(settings) {
  if (!is.data.frame(settings)) {
    stop("settings must be a data frame.", call. = FALSE)
  }

  required <- required_benchmark_columns()
  missing <- setdiff(required, names(settings))
  if (length(missing)) {
    stop("settings is missing required columns: ", paste(missing, collapse = ", "),
         call. = FALSE)
  }
  if (!nrow(settings)) {
    stop("settings must contain at least one row.", call. = FALSE)
  }

  settings <- settings[, required, drop = FALSE]
  settings$setting_id <- as.character(settings$setting_id)
  settings$strategy <- as.character(settings$strategy)
  if (any(!nzchar(settings$setting_id)) || anyNA(settings$setting_id)) {
    stop("settings$setting_id must contain non-empty identifiers.", call. = FALSE)
  }
  if (anyDuplicated(settings$setting_id)) {
    stop("settings$setting_id values must be unique.", call. = FALSE)
  }

  valid_strategies <- c("greedy", "lookahead", "growth_lookahead", "monte_carlo")
  if (any(!settings$strategy %in% valid_strategies)) {
    stop("settings$strategy must contain greedy, lookahead, growth_lookahead, or monte_carlo.",
         call. = FALSE)
  }

  for (name in c("depth", "beam_width", "simulations", "horizon")) {
    values <- as.integer(settings[[name]])
    if (length(values) != nrow(settings) || anyNA(values) || any(values < 1L)) {
      stop("settings$", name, " must contain positive integers.", call. = FALSE)
    }
    settings[[name]] <- values
  }
  rownames(settings) <- NULL
  settings
}

#' Autoplay benchmark setting presets
#'
#' @param preset Preset grid to return. `"quality"` compares a broader set of
#'   stronger settings; `"fast"` keeps the grid small for quick checks.
#'
#' @return A data frame with columns `setting_id`, `strategy`, `depth`,
#'   `beam_width`, `simulations`, and `horizon`.
#' @export
autoplay_benchmark_settings <- function(preset = c("quality", "fast")) {
  preset <- match.arg(preset)
  settings <- switch(
    preset,
    quality = data.frame(
      setting_id = c(
        "greedy",
        "lookahead_d2_b5",
        "lookahead_d3_b10",
        "lookahead_d4_b15",
        "growth_lookahead_d3_b10",
        "growth_lookahead_d4_b15",
        "mc_s10_h12",
        "mc_s25_h20",
        "mc_s50_h30"
      ),
      strategy = c(
        "greedy",
        "lookahead",
        "lookahead",
        "lookahead",
        "growth_lookahead",
        "growth_lookahead",
        "monte_carlo",
        "monte_carlo",
        "monte_carlo"
      ),
      depth = c(1L, 2L, 3L, 4L, 3L, 4L, 1L, 1L, 1L),
      beam_width = c(1L, 5L, 10L, 15L, 10L, 15L, 1L, 1L, 1L),
      simulations = c(1L, 1L, 1L, 1L, 1L, 1L, 10L, 25L, 50L),
      horizon = c(1L, 1L, 1L, 1L, 1L, 1L, 12L, 20L, 30L),
      stringsAsFactors = FALSE
    ),
    fast = data.frame(
      setting_id = c("greedy", "lookahead_d2_b5", "growth_lookahead_d2_b5", "mc_s10_h12"),
      strategy = c("greedy", "lookahead", "growth_lookahead", "monte_carlo"),
      depth = c(1L, 2L, 2L, 1L),
      beam_width = c(1L, 5L, 5L, 1L),
      simulations = c(1L, 1L, 1L, 10L),
      horizon = c(1L, 1L, 1L, 12L),
      stringsAsFactors = FALSE
    )
  )
  validate_benchmark_settings(settings)
}

benchmark_one_game <- function(task) {
  setting <- task$setting
  started <- proc.time()[["elapsed"]]
  initial <- new_game(task$config, seed = task$seed)
  game <- autoplay_game(
    initial,
    strategy = setting$strategy,
    max_moves = task$max_moves,
    keep_states = FALSE,
    depth = setting$depth,
    beam_width = setting$beam_width,
    simulations = setting$simulations,
    horizon = setting$horizon,
    future_mode = task$future_mode,
    seed = task$seed
  )
  elapsed <- proc.time()[["elapsed"]] - started
  final <- game$final_state
  values <- final$board[final$board > 0L]

  data.frame(
    setting_id = setting$setting_id,
    game = task$game,
    seed = task$seed,
    strategy = setting$strategy,
    future_mode = task$future_mode,
    depth = setting$depth,
    beam_width = setting$beam_width,
    simulations = setting$simulations,
    horizon = setting$horizon,
    score = as.numeric(final$score),
    moves = as.integer(final$moves),
    max_tile = if (length(values)) max(values) else 0L,
    over = isTRUE(final$over),
    elapsed_sec = as.numeric(elapsed),
    stringsAsFactors = FALSE
  )
}

benchmark_summary_row <- function(runs) {
  elapsed_total <- sum(runs$elapsed_sec)
  data.frame(
    setting_id = runs$setting_id[[1L]],
    strategy = runs$strategy[[1L]],
    future_mode = runs$future_mode[[1L]],
    depth = runs$depth[[1L]],
    beam_width = runs$beam_width[[1L]],
    simulations = runs$simulations[[1L]],
    horizon = runs$horizon[[1L]],
    n_games = nrow(runs),
    score_mean = mean(runs$score),
    score_sd = if (nrow(runs) > 1L) stats::sd(runs$score) else 0,
    score_median = stats::median(runs$score),
    score_min = min(runs$score),
    score_max = max(runs$score),
    moves_mean = mean(runs$moves),
    moves_sd = if (nrow(runs) > 1L) stats::sd(runs$moves) else 0,
    max_tile_mean = mean(runs$max_tile),
    max_tile_max = max(runs$max_tile),
    game_over_rate = mean(runs$over),
    elapsed_sec_total = elapsed_total,
    elapsed_sec_mean = mean(runs$elapsed_sec),
    games_per_sec = if (elapsed_total > 0) nrow(runs) / elapsed_total else Inf,
    score_per_sec = if (elapsed_total > 0) sum(runs$score) / elapsed_total else Inf,
    stringsAsFactors = FALSE
  )
}

benchmark_summary <- function(runs) {
  parts <- split(runs, runs$setting_id)
  summary <- do.call(rbind, lapply(parts, benchmark_summary_row))
  summary <- summary[order(-summary$score_mean, summary$elapsed_sec_total), , drop = FALSE]
  summary$score_rank <- seq_len(nrow(summary))
  speed_order <- order(-summary$games_per_sec, -summary$score_mean)
  summary$speed_rank <- integer(nrow(summary))
  summary$speed_rank[speed_order] <- seq_len(nrow(summary))
  efficiency_order <- order(-summary$score_per_sec, -summary$score_mean)
  summary$efficiency_rank <- integer(nrow(summary))
  summary$efficiency_rank[efficiency_order] <- seq_len(nrow(summary))
  rownames(summary) <- NULL
  summary
}

benchmark_tasks <- function(config, settings, n_games, max_moves, future_mode, seed) {
  seeds <- benchmark_seed_stream(seed, n_games)
  tasks <- vector("list", nrow(settings) * n_games)
  index <- 0L
  for (setting_index in seq_len(nrow(settings))) {
    setting <- settings[setting_index, , drop = FALSE]
    for (game in seq_len(n_games)) {
      index <- index + 1L
      tasks[[index]] <- list(
        config = config,
        setting = setting,
        game = game,
        seed = seeds[[game]],
        max_moves = max_moves,
        future_mode = future_mode
      )
    }
  }
  tasks
}

#' Benchmark autoplay strategies
#'
#' Runs repeated seeded games for each autoplay strategy/settings row and
#' returns both per-game runs and aggregate summaries. Parallel execution uses
#' base R PSOCK clusters when `workers > 1`; sequential execution is the
#' default for reproducible package checks.
#'
#' @param config A configuration list created by [game_config()].
#' @param n_games Number of games to run for each setting.
#' @param max_moves Maximum moves per game.
#' @param settings Strategy/settings grid from [autoplay_benchmark_settings()]
#'   or a compatible data frame.
#' @param future_mode Future-tile handling passed to [autoplay_move()].
#' @param seed Optional positive integer seed for deterministic game seeds. If
#'   `NULL`, a seed is drawn from R's current random-number stream.
#' @param workers Number of PSOCK workers. Use `1` for sequential execution.
#'
#' @return A list with `summary`, `runs`, `settings`, `config`, and `seed`.
#' @export
benchmark_autoplay_strategies <- function(config = game_config(),
                                          n_games = 50L,
                                          max_moves = 1000L,
                                          settings = autoplay_benchmark_settings("quality"),
                                          future_mode = c("visible", "rng"),
                                          seed = NULL,
                                          workers = 1L) {
  if (!is.list(config)) {
    stop("config must be created by game_config().", call. = FALSE)
  }
  config <- normalize_game_config(config)
  n_games <- as_int_scalar(n_games, "n_games", min = 1L)
  max_moves <- as_int_scalar(max_moves, "max_moves", min = 1L)
  seed <- normalize_seed(seed)
  workers <- as_int_scalar(workers, "workers", min = 1L)
  future_mode <- match.arg(future_mode)
  settings <- validate_benchmark_settings(settings)

  tasks <- benchmark_tasks(config, settings, n_games, max_moves, future_mode, seed)
  if (workers > 1L) {
    if (!length(find.package("mergeGridR", quiet = TRUE, lib.loc = .libPaths()))) {
      stop("workers > 1 requires mergeGridR to be installed in .libPaths().",
           call. = FALSE)
    }
    cluster <- parallel::makeCluster(workers)
    on.exit(parallel::stopCluster(cluster), add = TRUE)
    parallel::clusterCall(cluster, function(paths) .libPaths(paths), .libPaths())
    parallel::clusterEvalQ(cluster, library(mergeGridR))
    runs <- parallel::parLapply(cluster, tasks, benchmark_one_game)
  } else {
    runs <- lapply(tasks, benchmark_one_game)
  }
  runs <- do.call(rbind, runs)
  rownames(runs) <- NULL

  list(
    summary = benchmark_summary(runs),
    runs = runs,
    settings = settings,
    config = config,
    seed = seed
  )
}
