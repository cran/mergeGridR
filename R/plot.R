tile_palette <- function(values) {
  values <- sort(unique(as.integer(values[values > 0L])))
  if (!length(values)) {
    return(stats::setNames(character(), character()))
  }
  base <- c(
    "2" = "#39A7D8", "4" = "#51B97A", "8" = "#F2B84B", "16" = "#EF7E4A",
    "32" = "#D9546B", "64" = "#8C62D6", "128" = "#3D7DD8",
    "256" = "#24A39A", "512" = "#B9892A", "1024" = "#D45AA4",
    "2048" = "#6877E8", "4096" = "#A85533"
  )
  missing <- setdiff(as.character(values), names(base))
  if (length(missing)) {
    extra <- grDevices::hcl.colors(length(missing), "Dark 3")
    names(extra) <- missing
    base <- c(base, extra)
  }
  base[as.character(values)]
}

board_matrix_tiles <- function(board, frame = 1L) {
  cells <- which(board > 0L, arr.ind = TRUE)
  if (!nrow(cells)) {
    return(data.frame(
      row = integer(),
      col = integer(),
      value = integer(),
      label = character(),
      frame = integer()
    ))
  }
  data.frame(
    row = cells[, "row"],
    col = cells[, "col"],
    value = as.integer(board[cells]),
    label = as.character(as.integer(board[cells])),
    frame = rep(as.integer(frame), nrow(cells)),
    stringsAsFactors = FALSE
  )
}

board_tiles <- function(state) {
  board_matrix_tiles(state$board)
}

highlight_matrix_tiles <- function(highlight, frame = 1L) {
  cells <- which(highlight > 0L, arr.ind = TRUE)
  if (!nrow(cells)) {
    return(data.frame(
      row = integer(),
      col = integer(),
      kind = integer(),
      frame = integer()
    ))
  }
  data.frame(
    row = cells[, "row"],
    col = cells[, "col"],
    kind = as.integer(highlight[cells]),
    frame = rep(as.integer(frame), nrow(cells)),
    stringsAsFactors = FALSE
  )
}

empty_animation_data <- function() {
  list(
    tiles = data.frame(
      row = integer(),
      col = integer(),
      value = integer(),
      label = character(),
      frame = integer()
    ),
    highlights = data.frame(
      row = integer(),
      col = integer(),
      kind = integer(),
      frame = integer()
    )
  )
}

animation_data <- function(animation) {
  if (!is.list(animation) || !length(animation$frames)) {
    return(empty_animation_data())
  }

  tile_parts <- vector("list", length(animation$frames))
  highlight_parts <- vector("list", length(animation$frames))
  for (i in seq_along(animation$frames)) {
    frame <- animation$frames[[i]]
    frame_id <- as.integer(frame$frame %||% i)
    tile_parts[[i]] <- board_matrix_tiles(frame$board, frame_id)
    highlight_parts[[i]] <- highlight_matrix_tiles(frame$highlight, frame_id)
  }

  list(
    tiles = do.call(rbind, tile_parts),
    highlights = do.call(rbind, highlight_parts)
  )
}

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

board_widget <- function(state, selected_col = NULL, animate = FALSE) {
  rows <- nrow(state$board)
  cols <- ncol(state$board)
  grid <- expand.grid(col = seq_len(cols), row = seq_len(rows))
  selected <- data.frame(col = integer(), row = integer())
  if (!is.null(selected_col) && selected_col >= 1L && selected_col <= cols) {
    selected <- data.frame(col = rep(selected_col, rows), row = seq_len(rows))
  }

  animation <- if (isTRUE(animate)) animation_data(state$animation) else empty_animation_data()
  use_animation <- isTRUE(animate) &&
    nrow(animation$tiles) > 0L &&
    length(unique(animation$tiles$frame)) > 1L
  tiles <- if (use_animation) animation$tiles else board_tiles(state)
  highlights <- if (use_animation) animation$highlights else empty_animation_data()$highlights
  source_highlights <- highlights[highlights$kind == 1L, , drop = FALSE]
  result_highlights <- highlights[highlights$kind == 2L, , drop = FALSE]
  frame_values <- sort(unique(tiles$frame))
  timeline <- NULL
  if (use_animation) {
    timeline <- ggWebGL::animation_spec(
      frames = frame_values,
      filter = "exact",
      autoplay = TRUE,
      loop = FALSE,
      controls = FALSE,
      fps = state$animation$fps %||% 8L
    )
  }

  plot <- ggplot2::ggplot() +
    ggWebGL::geom_tile_webgl(
      data = grid,
      ggplot2::aes(x = col, y = row),
      width = 0.92,
      height = 0.92,
      fill = "#172130",
      colour = "#2E3E52",
      linewidth = 0.5
    ) +
    ggWebGL::geom_tile_webgl(
      data = selected,
      ggplot2::aes(x = col, y = row),
      width = 0.92,
      height = 0.92,
      fill = "#20384B",
      alpha = 0.55
    ) +
    ggWebGL::geom_tile_webgl(
      data = source_highlights,
      ggplot2::aes(x = col, y = row, frame = frame),
      width = 0.92,
      height = 0.92,
      fill = "#FDE68A",
      alpha = 0.45
    ) +
    ggWebGL::geom_tile_webgl(
      data = result_highlights,
      ggplot2::aes(x = col, y = row, frame = frame),
      width = 0.92,
      height = 0.92,
      fill = "#E0F2FE",
      alpha = 0.52
    ) +
    ggWebGL::geom_tile_webgl(
      data = tiles,
      ggplot2::aes(x = col, y = row, fill = factor(value), frame = frame),
      width = 0.84,
      height = 0.84,
      colour = "#0B111C",
      linewidth = 0.5
    ) +
    ggWebGL::geom_text_webgl(
      data = tiles,
      ggplot2::aes(x = col, y = row, label = label, frame = frame),
      colour = "#F8FAFC",
      fontface = "bold",
      size = 5
    ) +
    ggplot2::scale_x_continuous(
      limits = c(0.5, cols + 0.5),
      breaks = seq_len(cols),
      expand = c(0, 0)
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0.5, rows + 0.5),
      breaks = seq_len(rows),
      expand = c(0, 0)
    ) +
    ggplot2::coord_fixed() +
    ggplot2::scale_fill_manual(values = tile_palette(tiles$value), guide = "none") +
    ggWebGL::theme_webgl(timeline = timeline) +
    ggplot2::theme(
      panel.background = ggplot2::element_rect(fill = "#0B111C", colour = NA),
      plot.background = ggplot2::element_rect(fill = "#0B111C", colour = NA),
      axis.title = ggplot2::element_blank(),
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(6, 6, 6, 6)
    )

  ggWebGL::ggplot_webgl(plot, width = "100%", height = 560)
}
