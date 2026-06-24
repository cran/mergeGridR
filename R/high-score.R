normalize_preview_horizon <- function(preview_horizon) {
  as_int_scalar(preview_horizon, "preview_horizon", min = 1L)
}

high_score_path <- function(preview_horizon = 1L) {
  preview_horizon <- normalize_preview_horizon(preview_horizon)
  cache_dir <- Sys.getenv("MERGEGRIDR_CACHE_DIR", unset = "")
  if (!nzchar(cache_dir)) {
    cache_dir <- tools::R_user_dir("mergeGridR", "cache")
  }
  file.path(cache_dir, sprintf("high-score-preview-%s.txt", preview_horizon))
}

#' Read the local high score
#'
#' @param preview_horizon Preview horizon whose local high score should be read.
#'
#' @return A non-negative numeric score. Missing or invalid files return zero.
#' @export
get_high_score <- function(preview_horizon = 1L) {
  path <- high_score_path(preview_horizon)
  if (!file.exists(path)) {
    return(0)
  }
  value <- suppressWarnings(as.numeric(readLines(path, warn = FALSE, n = 1L)))
  if (length(value) != 1L || is.na(value) || value < 0) {
    return(0)
  }
  value
}

set_high_score <- function(score, preview_horizon = 1L) {
  score <- as.numeric(score)
  if (length(score) != 1L || is.na(score) || score < 0) {
    stop("score must be a single non-negative number.", call. = FALSE)
  }
  path <- high_score_path(preview_horizon)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(format(score, scientific = FALSE, trim = TRUE), path, useBytes = TRUE)
  invisible(score)
}

#' Reset the local high score
#'
#' @param preview_horizon Preview horizon whose local high score should be
#'   reset.
#'
#' @return Invisibly returns zero.
#' @export
reset_high_score <- function(preview_horizon = 1L) {
  path <- high_score_path(preview_horizon)
  if (file.exists(path)) {
    unlink(path)
  }
  invisible(0)
}
