#' Export the standalone static app
#'
#' Copies the packaged standalone browser app to an HTML file. The exported app
#' runs entirely in the browser, including game rules, rendering, preview
#' horizon handling, autoplay-lite controls, and browser-local high scores.
#'
#' @param path Output HTML file path. This must be supplied explicitly. If
#'   `path` is an existing directory, the file is written as
#'   `mergeGridR-static.html` inside that directory.
#' @param overwrite Whether to replace an existing file.
#'
#' @return Invisibly returns the normalized output path.
#' @export
#'
#' @examples
#' out <- tempfile(fileext = ".html")
#' export_static_app(out)
export_static_app <- function(path, overwrite = FALSE) {
  if (missing(path)) {
    stop("path must be supplied explicitly.", call. = FALSE)
  }
  if (length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("path must be a single non-empty file path.", call. = FALSE)
  }
  if (length(overwrite) != 1L || is.na(overwrite)) {
    stop("overwrite must be TRUE or FALSE.", call. = FALSE)
  }

  path <- path.expand(path)
  if (dir.exists(path)) {
    path <- file.path(path, "mergeGridR-static.html")
  }

  source <- system.file(
    "static",
    "mergeGridR.html",
    package = "mergeGridR",
    mustWork = TRUE
  )

  output_dir <- dirname(path)
  if (!dir.exists(output_dir)) {
    ok <- dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
    if (!ok && !dir.exists(output_dir)) {
      stop("Could not create output directory: ", output_dir, call. = FALSE)
    }
  }

  if (file.exists(path) && !isTRUE(overwrite)) {
    stop("File already exists: ", path, ". Use overwrite = TRUE to replace it.",
         call. = FALSE)
  }

  ok <- file.copy(
    from = source,
    to = path,
    overwrite = isTRUE(overwrite),
    copy.mode = FALSE,
    copy.date = FALSE
  )
  if (!ok) {
    stop("Could not copy static app to: ", path, call. = FALSE)
  }

  invisible(normalizePath(path, winslash = "/", mustWork = TRUE))
}
