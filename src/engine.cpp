#include <Rcpp.h>
#include <algorithm>
#include <cstdint>
#include <queue>
#include <string>
#include <utility>
#include <vector>

using namespace Rcpp;

struct MergeResult {
  bool merged;
  int active_row;
  int active_col;
  int created_value;
  std::vector<std::pair<int, int> > component;
  IntegerMatrix source_board;
  IntegerMatrix result_board;
};

uint32_t sanitize_seed(double seed) {
  uint32_t out = static_cast<uint32_t>(seed);
  return out == 0u ? 1u : out;
}

uint32_t next_seed(uint32_t seed) {
  uint32_t out = 1664525u * seed + 1013904223u;
  return out == 0u ? 1u : out;
}

double random_unit(uint32_t& seed) {
  seed = next_seed(seed);
  return static_cast<double>(seed) / 4294967296.0;
}

int draw_tile(const IntegerVector& values, const NumericVector& weights, uint32_t& seed) {
  if (values.size() == 1L) {
    return values[0];
  }
  double total = 0.0;
  for (double weight : weights) {
    total += weight;
  }
  double mark = random_unit(seed) * total;
  double running = 0.0;
  for (R_xlen_t i = 0; i < values.size(); ++i) {
    running += weights[i];
    if (mark <= running) {
      return values[i];
    }
  }
  return values[values.size() - 1L];
}

int board_max_value(const IntegerMatrix& board) {
  int max_value = 2;
  for (int row = 0; row < board.nrow(); ++row) {
    for (int col = 0; col < board.ncol(); ++col) {
      if (board(row, col) > max_value) {
        max_value = board(row, col);
      }
    }
  }
  return max_value;
}

bool has_name(const List& list, const char* target) {
  CharacterVector names = list.names();
  for (R_xlen_t i = 0; i < names.size(); ++i) {
    String name = names[i];
    if (name != NA_STRING && std::string(name) == target) {
      return true;
    }
  }
  return false;
}

int list_int_or(const List& list, const char* name, int fallback) {
  if (!has_name(list, name)) {
    return fallback;
  }
  SEXP value = list[name];
  if (Rf_isNull(value)) {
    return fallback;
  }
  IntegerVector values(value);
  if (values.size() < 1L || values[0] == NA_INTEGER) {
    return fallback;
  }
  return values[0];
}

double list_double_or(const List& list, const char* name, double fallback) {
  if (!has_name(list, name)) {
    return fallback;
  }
  SEXP value = list[name];
  if (Rf_isNull(value)) {
    return fallback;
  }
  NumericVector values(value);
  if (values.size() < 1L || NumericVector::is_na(values[0])) {
    return fallback;
  }
  return values[0];
}

List list_field_or_empty(const List& list, const char* name) {
  if (!has_name(list, name)) {
    return List::create();
  }
  SEXP value = list[name];
  if (Rf_isNull(value)) {
    return List::create();
  }
  return as<List>(value);
}

IntegerVector spawn_values_for_observed(const List& config, int max_observed_tile) {
  int cap = std::min(std::max(max_observed_tile, 2), as<int>(config["max_spawn_value"]));
  if (cap < 2) {
    cap = 2;
  }

  std::vector<int> values;
  for (int value = 2; value <= cap; value *= 2) {
    values.push_back(value);
    if (value > cap / 2) {
      break;
    }
  }
  return IntegerVector(values.begin(), values.end());
}

NumericVector spawn_weights_for_values(const List& config, int count) {
  NumericVector weights(count);
  std::string distribution = as<std::string>(config["spawn_distribution"]);
  if (distribution == "uniform") {
    std::fill(weights.begin(), weights.end(), 1.0);
    return weights;
  }

  double decay = as<double>(config["spawn_weight_decay"]);
  double weight = 1.0;
  for (int i = 0; i < count; ++i) {
    if (distribution == "weighted_high") {
      weights[count - i - 1] = weight;
    } else {
      weights[i] = weight;
    }
    weight *= decay;
  }
  return weights;
}

int draw_tile_for_board(const List& config, const IntegerMatrix& board, uint32_t& seed) {
  IntegerVector values = spawn_values_for_observed(config, board_max_value(board));
  NumericVector weights = spawn_weights_for_values(config, values.size());
  return draw_tile(values, weights, seed);
}

int draw_tile_for_observed(const List& config, int max_observed_tile, uint32_t& seed) {
  IntegerVector values = spawn_values_for_observed(config, max_observed_tile);
  NumericVector weights = spawn_weights_for_values(config, values.size());
  return draw_tile(values, weights, seed);
}

IntegerVector draw_queue(const List& config, const IntegerMatrix& board, uint32_t& seed) {
  int next_count = as<int>(config["next_count"]);
  IntegerVector queue(next_count);
  for (int i = 0; i < next_count; ++i) {
    queue[i] = draw_tile_for_board(config, board, seed);
  }
  return queue;
}

bool board_is_over(const IntegerMatrix& board) {
  int rows = board.nrow();
  int cols = board.ncol();
  for (int col = 0; col < cols; ++col) {
    if (board(rows - 1, col) == 0) {
      return false;
    }
  }
  return true;
}

int apply_gravity(IntegerMatrix& board, int active_row, int active_col) {
  int rows = board.nrow();
  int cols = board.ncol();
  int new_active_row = active_row;

  for (int col = 0; col < cols; ++col) {
    std::vector<int> values;
    std::vector<bool> active_flags;
    values.reserve(rows);
    active_flags.reserve(rows);

    for (int row = 0; row < rows; ++row) {
      int value = board(row, col);
      if (value != 0) {
        values.push_back(value);
        active_flags.push_back(row == active_row && col == active_col);
      }
    }

    for (int row = 0; row < rows; ++row) {
      board(row, col) = 0;
    }

    for (std::size_t i = 0; i < values.size(); ++i) {
      board(static_cast<int>(i), col) = values[i];
      if (active_flags[i]) {
        new_active_row = static_cast<int>(i);
      }
    }
  }

  return new_active_row;
}

MergeResult no_merge_result(int active_row, int active_col) {
  MergeResult result;
  result.merged = false;
  result.active_row = active_row;
  result.active_col = active_col;
  result.created_value = 0;
  return result;
}

std::vector<std::pair<int, int> > find_component(const IntegerMatrix& board,
                                                  int start_row,
                                                  int start_col) {
  int rows = board.nrow();
  int cols = board.ncol();
  std::vector<std::pair<int, int> > component;
  int value = board(start_row, start_col);
  if (value == 0) {
    return component;
  }

  std::vector<std::vector<bool> > seen(rows, std::vector<bool>(cols, false));
  std::queue<std::pair<int, int> > pending;
  pending.push(std::make_pair(start_row, start_col));
  seen[start_row][start_col] = true;

  const int dr[4] = {1, -1, 0, 0};
  const int dc[4] = {0, 0, 1, -1};
  while (!pending.empty()) {
    std::pair<int, int> cell = pending.front();
    pending.pop();
    component.push_back(cell);

    for (int i = 0; i < 4; ++i) {
      int nr = cell.first + dr[i];
      int nc = cell.second + dc[i];
      if (nr < 0 || nr >= rows || nc < 0 || nc >= cols || seen[nr][nc]) {
        continue;
      }
      if (board(nr, nc) == value) {
        seen[nr][nc] = true;
        pending.push(std::make_pair(nr, nc));
      }
    }
  }

  return component;
}

std::pair<int, int> component_anchor(const std::vector<std::pair<int, int> >& component) {
  std::pair<int, int> anchor = component[0];
  for (const auto& cell : component) {
    if (cell.first < anchor.first ||
        (cell.first == anchor.first && cell.second < anchor.second)) {
      anchor = cell;
    }
  }
  return anchor;
}

MergeResult merge_component(IntegerMatrix& board,
                            const std::vector<std::pair<int, int> >& component,
                            int anchor_row,
                            int anchor_col,
                            bool capture_trace = true) {
  int value = board(component[0].first, component[0].second);
  IntegerMatrix source_board;
  if (capture_trace) {
    source_board = clone(board);
  }
  for (const auto& cell : component) {
    board(cell.first, cell.second) = 0;
  }
  int created_value = value;
  for (std::size_t i = 1; i < component.size(); ++i) {
    created_value *= 2;
  }
  board(anchor_row, anchor_col) = created_value;
  int new_active_row = apply_gravity(board, anchor_row, anchor_col);

  MergeResult result;
  result.merged = true;
  result.active_row = new_active_row;
  result.active_col = anchor_col;
  result.created_value = created_value;
  result.component = component;
  if (capture_trace) {
    result.source_board = source_board;
    result.result_board = clone(board);
  }
  return result;
}

IntegerMatrix empty_highlight(int rows, int cols) {
  return IntegerMatrix(rows, cols);
}

IntegerMatrix component_highlight(int rows,
                                  int cols,
                                  const std::vector<std::pair<int, int> >& component,
                                  int marker) {
  IntegerMatrix highlight(rows, cols);
  for (const auto& cell : component) {
    highlight(cell.first, cell.second) = marker;
  }
  return highlight;
}

IntegerMatrix cell_highlight(int rows, int cols, int row, int col, int marker) {
  IntegerMatrix highlight(rows, cols);
  if (row >= 0 && row < rows && col >= 0 && col < cols) {
    highlight(row, col) = marker;
  }
  return highlight;
}

void add_frame(std::vector<IntegerMatrix>& boards,
               std::vector<IntegerMatrix>& highlights,
               std::vector<std::string>& phases,
               const IntegerMatrix& board,
               const IntegerMatrix& highlight,
               const std::string& phase) {
  boards.push_back(clone(board));
  highlights.push_back(clone(highlight));
  phases.push_back(phase);
}

List make_animation(const std::vector<IntegerMatrix>& boards,
                    const std::vector<IntegerMatrix>& highlights,
                    const std::vector<std::string>& phases,
                    int fps = 8) {
  int n = static_cast<int>(boards.size());
  List frames(n);
  CharacterVector phase_values(n);

  for (int i = 0; i < n; ++i) {
    phase_values[i] = phases[i];
    frames[i] = List::create(
      _["frame"] = i + 1,
      _["phase"] = phases[i],
      _["board"] = boards[i],
      _["highlight"] = highlights[i]
    );
  }

  return List::create(
    _["frames"] = frames,
    _["frame_count"] = n,
    _["fps"] = fps,
    _["final_frame"] = n,
    _["phases"] = phase_values
  );
}

List empty_animation(int fps = 8) {
  return List::create(
    _["frames"] = List::create(),
    _["frame_count"] = 0L,
    _["fps"] = fps,
    _["final_frame"] = 0L,
    _["phases"] = CharacterVector()
  );
}

MergeResult try_merge(IntegerMatrix& board,
                      int active_row,
                      int active_col,
                      bool capture_trace = true) {
  int value = board(active_row, active_col);
  if (value == 0) {
    return no_merge_result(active_row, active_col);
  }

  std::vector<std::pair<int, int> > component = find_component(board, active_row, active_col);
  if (component.size() < 2u) {
    return no_merge_result(active_row, active_col);
  }

  return merge_component(board, component, active_row, active_col, capture_trace);
}

MergeResult find_global_merge(IntegerMatrix& board, bool capture_trace = true) {
  int rows = board.nrow();
  int cols = board.ncol();

  for (int row = 0; row < rows; ++row) {
    for (int col = 0; col < cols; ++col) {
      if (board(row, col) == 0) {
        continue;
      }
      std::vector<std::pair<int, int> > component = find_component(board, row, col);
      if (component.size() < 2u) {
        continue;
      }
      std::pair<int, int> anchor = component_anchor(component);
      return merge_component(board, component, anchor.first, anchor.second, capture_trace);
    }
  }

  return no_merge_result(0, 0);
}

List make_state(const IntegerMatrix& board,
                double score,
                const IntegerVector& next_tiles,
                uint32_t rng_seed,
                bool over,
                int moves,
                const List& config,
                const List& last_drop,
                const List& animation,
                int continues_used,
                int continues_remaining,
                int max_observed_tile,
                const List& last_continue,
                const std::string& message) {
  return List::create(
    _["board"] = board,
    _["score"] = score,
    _["next_tiles"] = next_tiles,
    _["rng_seed"] = static_cast<double>(rng_seed),
    _["over"] = over,
    _["moves"] = moves,
    _["config"] = config,
    _["last_drop"] = last_drop,
    _["animation"] = animation,
    _["continues_used"] = continues_used,
    _["continues_remaining"] = continues_remaining,
    _["max_observed_tile"] = max_observed_tile,
    _["last_continue"] = last_continue,
    _["message"] = message
  );
}

// [[Rcpp::export(name = ".cpp_new_game")]]
List cpp_new_game(List config, int seed) {
  int rows = as<int>(config["rows"]);
  int cols = as<int>(config["cols"]);
  uint32_t rng_seed = sanitize_seed(seed);
  IntegerMatrix board(rows, cols);
  IntegerVector next_tiles = draw_queue(config, board, rng_seed);

  List last_drop = List::create(
    _["column"] = NA_INTEGER,
    _["row"] = NA_INTEGER,
    _["value"] = NA_INTEGER,
    _["final_value"] = NA_INTEGER,
    _["merges"] = 0L,
    _["created"] = IntegerVector(),
    _["component_sizes"] = IntegerVector()
  );
  int max_continues = as<int>(config["max_continues"]);
  List last_continue = List::create(
    _["cleared_rows"] = 0L,
    _["continues_used"] = 0L,
    _["continues_remaining"] = max_continues
  );

  return make_state(
    board,
    0.0,
    next_tiles,
    rng_seed,
    false,
    0,
    config,
    last_drop,
    empty_animation(),
    0,
    max_continues,
    2,
    last_continue,
    "Ready."
  );
}

List drop_tile_impl(List state, int column, bool include_animation) {
  IntegerMatrix board = clone(as<IntegerMatrix>(state["board"]));
  List config = state["config"];
  int rows = board.nrow();
  int cols = board.ncol();
  if (column < 1 || column > cols) {
    stop("column is outside the board.");
  }
  if (as<bool>(state["over"])) {
    stop("Game is over. Start a new game.");
  }
  if (board_is_over(board)) {
    stop("Game is over. Start a new game.");
  }

  int active_col = column - 1;
  if (board(rows - 1, active_col) != 0) {
    stop("Column is full.");
  }

  int max_continues = as<int>(config["max_continues"]);
  int continues_used = list_int_or(state, "continues_used", 0);
  int continues_remaining = list_int_or(
    state,
    "continues_remaining",
    std::max(0, max_continues - continues_used)
  );
  int max_observed_tile = std::max(
    list_int_or(state, "max_observed_tile", board_max_value(board)),
    board_max_value(board)
  );
  List last_continue = list_field_or_empty(state, "last_continue");

  IntegerMatrix initial_board = include_animation ? clone(board) : IntegerMatrix(rows, cols);
  IntegerVector next_tiles = clone(as<IntegerVector>(state["next_tiles"]));
  if (next_tiles.size() < 1L) {
    stop("state must contain at least one next tile.");
  }
  int dropped_value = next_tiles[0];
  int active_row = 0;
  while (active_row < rows && board(active_row, active_col) != 0) {
    ++active_row;
  }

  std::vector<IntegerMatrix> animation_boards;
  std::vector<IntegerMatrix> animation_highlights;
  std::vector<std::string> animation_phases;
  if (include_animation) {
    for (int row = rows - 1; row >= active_row; --row) {
      IntegerMatrix drop_board = clone(initial_board);
      drop_board(row, active_col) = dropped_value;
      add_frame(
        animation_boards,
        animation_highlights,
        animation_phases,
        drop_board,
        cell_highlight(rows, cols, row, active_col, 2),
        "drop"
      );
    }
  }

  board(active_row, active_col) = dropped_value;
  if (include_animation) {
    add_frame(
      animation_boards,
      animation_highlights,
      animation_phases,
      board,
      cell_highlight(rows, cols, active_row, active_col, 2),
      "landed"
    );
  }

  double score = as<double>(state["score"]);
  std::vector<int> created_values;
  std::vector<int> component_sizes;
  int safety_limit = rows * cols + 1;
  for (int step = 0; step < safety_limit; ++step) {
    MergeResult result = try_merge(board, active_row, active_col, include_animation);
    if (!result.merged) {
      result = find_global_merge(board, include_animation);
      if (!result.merged) {
        break;
      }
    }
    if (include_animation) {
      add_frame(
        animation_boards,
        animation_highlights,
        animation_phases,
        result.source_board,
        component_highlight(rows, cols, result.component, 1),
        "merge"
      );
      add_frame(
        animation_boards,
        animation_highlights,
        animation_phases,
        result.result_board,
        cell_highlight(rows, cols, result.active_row, result.active_col, 2),
        "result"
      );
    }
    active_row = result.active_row;
    active_col = result.active_col;
    score += result.created_value;
    created_values.push_back(result.created_value);
    component_sizes.push_back(static_cast<int>(result.component.size()));
  }

  uint32_t rng_seed = sanitize_seed(as<double>(state["rng_seed"]));
  for (R_xlen_t i = 0; i < next_tiles.size() - 1L; ++i) {
    next_tiles[i] = next_tiles[i + 1L];
  }
  max_observed_tile = std::max(max_observed_tile, board_max_value(board));
  next_tiles[next_tiles.size() - 1L] = draw_tile_for_observed(config, max_observed_tile, rng_seed);

  bool over = board_is_over(board);
  int moves = as<int>(state["moves"]) + 1;
  IntegerVector created(created_values.begin(), created_values.end());
  IntegerVector sizes(component_sizes.begin(), component_sizes.end());
  int final_value = board(active_row, active_col);
  List last_drop = List::create(
    _["column"] = column,
    _["row"] = active_row + 1L,
    _["value"] = dropped_value,
    _["final_value"] = final_value,
    _["merges"] = static_cast<int>(created_values.size()),
    _["created"] = created,
    _["component_sizes"] = sizes
  );

  std::string message = created_values.empty() ? "Dropped." : "Merged.";
  if (over) {
    message = "Game over.";
  }
  if (include_animation) {
    add_frame(
      animation_boards,
      animation_highlights,
      animation_phases,
      board,
      empty_highlight(rows, cols),
      "final"
    );
  }

  return make_state(
    board,
    score,
    next_tiles,
    rng_seed,
    over,
    moves,
    config,
    last_drop,
    include_animation ?
      make_animation(animation_boards, animation_highlights, animation_phases) :
      empty_animation(),
    continues_used,
    continues_remaining,
    max_observed_tile,
    last_continue,
    message
  );
}

// [[Rcpp::export(name = ".cpp_drop_tile")]]
List cpp_drop_tile(List state, int column) {
  return drop_tile_impl(state, column, true);
}

// [[Rcpp::export(name = ".cpp_drop_tile_fast")]]
List cpp_drop_tile_fast(List state, int column) {
  return drop_tile_impl(state, column, false);
}

// [[Rcpp::export(name = ".cpp_continue_game")]]
List cpp_continue_game(List state) {
  IntegerMatrix board = clone(as<IntegerMatrix>(state["board"]));
  List config = state["config"];
  int rows = board.nrow();
  int cols = board.ncol();

  if (!as<bool>(state["over"])) {
    stop("Game is not over.");
  }

  int max_continues = as<int>(config["max_continues"]);
  int continues_used = list_int_or(state, "continues_used", 0);
  int continues_remaining = list_int_or(
    state,
    "continues_remaining",
    std::max(0, max_continues - continues_used)
  );
  if (continues_remaining <= 0) {
    stop("No continues remain.");
  }

  int max_observed_tile = std::max(
    list_int_or(state, "max_observed_tile", board_max_value(board)),
    board_max_value(board)
  );
  int clear_rows = as<int>(config["continue_clear_rows"]);
  int cleared_rows = std::min(rows, std::max(1, clear_rows));
  int first_cleared_row = rows - cleared_rows;
  for (int row = first_cleared_row; row < rows; ++row) {
    for (int col = 0; col < cols; ++col) {
      board(row, col) = 0;
    }
  }

  continues_used += 1;
  continues_remaining -= 1;
  List last_continue = List::create(
    _["cleared_rows"] = cleared_rows,
    _["continues_used"] = continues_used,
    _["continues_remaining"] = continues_remaining
  );
  std::string message = "Continued. Cleared top rows.";

  return make_state(
    board,
    list_double_or(state, "score", 0.0),
    clone(as<IntegerVector>(state["next_tiles"])),
    sanitize_seed(list_double_or(state, "rng_seed", 1.0)),
    false,
    list_int_or(state, "moves", 0),
    config,
    list_field_or_empty(state, "last_drop"),
    empty_animation(),
    continues_used,
    continues_remaining,
    max_observed_tile,
    last_continue,
    message
  );
}
