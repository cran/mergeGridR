app_styles <- function() {
  shiny::tags$style(shiny::HTML("
    html, body { background: #08111f; color: #edf2f7; }
    .game-shell {
      min-height: 100vh;
      background:
        radial-gradient(circle at 15% 12%, rgba(57, 167, 216, 0.16), transparent 32%),
        linear-gradient(145deg, #08111f 0%, #101b2b 50%, #162134 100%);
      padding: 18px;
      font-family: Inter, -apple-system, BlinkMacSystemFont, 'Segoe UI', sans-serif;
    }
    .game-layout {
      width: min(1080px, 100%);
      margin: 0 auto;
      display: grid;
      grid-template-columns: minmax(320px, 680px) minmax(240px, 320px);
      gap: 18px;
      align-items: start;
    }
    .game-title { margin: 0 0 12px; font-size: 28px; font-weight: 800; letter-spacing: 0; }
    .board-panel, .side-panel {
      background: rgba(10, 18, 31, 0.86);
      border: 1px solid rgba(148, 163, 184, 0.18);
      border-radius: 8px;
      box-shadow: 0 20px 60px rgba(0, 0, 0, 0.26);
    }
    .board-panel { padding: 12px; }
    #board_zone { cursor: pointer; touch-action: manipulation; }
    .side-panel { padding: 16px; }
    .stat-grid {
      display: grid;
      grid-template-columns: 1fr 1fr;
      gap: 10px;
      margin-bottom: 16px;
    }
    .stat-box {
      background: #111c2e;
      border: 1px solid rgba(148, 163, 184, 0.16);
      border-radius: 8px;
      padding: 12px;
    }
    .stat-label { color: #9fb0c4; font-size: 12px; text-transform: uppercase; letter-spacing: 0.08em; }
    .stat-value { font-size: 25px; font-weight: 800; line-height: 1.2; }
    .next-row, .column-row {
      display: grid;
      grid-template-columns: repeat(5, minmax(0, 1fr));
      gap: 8px;
      margin-top: 10px;
    }
    .next-tile {
      min-height: 48px;
      border-radius: 8px;
      display: flex;
      align-items: center;
      justify-content: center;
      font-weight: 800;
      border: 1px solid rgba(255, 255, 255, 0.14);
      background: #20384b;
    }
    .column-row .btn {
      min-width: 0;
      border-radius: 8px;
      background: #172130;
      color: #edf2f7;
      border: 1px solid rgba(148, 163, 184, 0.24);
      font-weight: 700;
    }
    .column-row .btn.selected {
      background: #39a7d8;
      color: #06101d;
      border-color: #79d0f2;
    }
    .restart-button {
      width: 100%;
      border-radius: 8px;
      border: 0;
      background: #51b97a;
      color: #05120b;
      font-weight: 800;
      margin: 16px 0;
    }
    .continue-button {
      width: 100%;
      border-radius: 8px;
      border: 0;
      background: #39a7d8;
      color: #06101d;
      font-weight: 800;
      margin-top: 10px;
    }
    .solver-panel {
      margin-top: 14px;
      padding-top: 14px;
      border-top: 1px solid rgba(148, 163, 184, 0.16);
    }
    .solver-actions {
      display: grid;
      grid-template-columns: 1fr 1fr;
      gap: 8px;
      margin: 8px 0 4px;
    }
    .solver-actions .btn {
      min-width: 0;
      border-radius: 8px;
      background: #20384b;
      color: #edf2f7;
      border: 1px solid rgba(148, 163, 184, 0.24);
      font-weight: 750;
    }
    .side-panel .form-group { margin-bottom: 10px; }
    .message {
      min-height: 28px;
      color: #dbe7f5;
      font-weight: 650;
    }
    .game-over {
      border: 1px solid rgba(239, 126, 74, 0.45);
      background: rgba(239, 126, 74, 0.14);
      color: #ffd6c2;
      border-radius: 8px;
      padding: 10px 12px;
      margin-top: 12px;
      font-weight: 750;
    }
    @media (max-width: 840px) {
      .game-shell { padding: 10px; }
      .game-layout { grid-template-columns: 1fr; }
      .game-title { font-size: 23px; }
    }
  "))
}

app_scripts <- function() {
  shiny::tags$script(shiny::HTML("
    function columnCount() {
      const buttons = document.querySelectorAll('.column-row button').length;
      return buttons || 5;
    }
    function animationLocked() {
      return window.mergeGridRAnimationLocked === true;
    }
    function setAnimationLock(milliseconds) {
      window.mergeGridRAnimationLocked = Number(milliseconds) > 0;
      if (window.mergeGridRAnimationTimer) {
        window.clearTimeout(window.mergeGridRAnimationTimer);
      }
      if (window.mergeGridRAnimationLocked) {
        window.mergeGridRAnimationTimer = window.setTimeout(function() {
          window.mergeGridRAnimationLocked = false;
        }, Math.max(0, Number(milliseconds) || 0));
      }
    }
    function installAnimationLockHandler() {
      if (!window.Shiny || window.mergeGridRAnimationHandlerBound === true) return;
      window.mergeGridRAnimationHandlerBound = true;
      Shiny.addCustomMessageHandler('mergeGridRAnimationLock', function(message) {
        setAnimationLock(message && message.milliseconds);
      });
    }
    function sendDropColumn(column) {
      if (animationLocked()) return;
      if (window.Shiny && Number.isFinite(column)) {
        Shiny.setInputValue('drop_column', {
          column: column,
          nonce: Math.random()
        }, {priority: 'event'});
      }
    }
    function sendKeyAction(action) {
      if (animationLocked() && action === 'drop') return;
      if (window.Shiny) {
        Shiny.setInputValue('key_action', {
          action: action,
          nonce: Math.random()
        }, {priority: 'event'});
      }
    }
    function boardColumnFromEvent(zone, event) {
      const rect = zone.getBoundingClientRect();
      const x = event.clientX - rect.left;
      const cols = columnCount();
      return Math.max(1, Math.min(cols, Math.floor(x / rect.width * cols) + 1));
    }
    function installBoardPointerHandler() {
      const zone = document.getElementById('board_zone');
      if (!zone || zone.dataset.dropBound === 'true') return;
      zone.dataset.dropBound = 'true';
      zone.addEventListener('pointerdown', function(event) {
        sendDropColumn(boardColumnFromEvent(zone, event));
        event.preventDefault();
      }, {capture: true});
    }
    document.addEventListener('DOMContentLoaded', installBoardPointerHandler);
    document.addEventListener('DOMContentLoaded', installAnimationLockHandler);
    document.addEventListener('shiny:connected', installBoardPointerHandler);
    document.addEventListener('shiny:connected', installAnimationLockHandler);
    document.addEventListener('keydown', function(event) {
      if (event.target && ['INPUT', 'TEXTAREA', 'SELECT'].includes(event.target.tagName)) return;
      const cols = columnCount();
      if (/^[1-9]$/.test(event.key) && parseInt(event.key, 10) <= cols) {
        sendDropColumn(parseInt(event.key, 10));
        event.preventDefault();
      } else if (event.key === 'ArrowLeft') {
        sendKeyAction('left');
        event.preventDefault();
      } else if (event.key === 'ArrowRight') {
        sendKeyAction('right');
        event.preventDefault();
      } else if (event.key === ' ' || event.key === 'Enter') {
        sendKeyAction('drop');
        event.preventDefault();
      }
    });
  "))
}

drop_number_ui <- function() {
  shiny::fluidPage(
    app_styles(),
    app_scripts(),
    shiny::div(
      class = "game-shell",
      shiny::div(
        class = "game-layout",
        shiny::div(
          shiny::h1(class = "game-title", "mergeGridR"),
          shiny::div(
            class = "board-panel",
            shiny::div(
              id = "board_zone",
              ggWebGL::ggWebGLOutput("board", height = "580px")
            ),
            shiny::uiOutput("column_buttons")
          )
        ),
        shiny::div(
          class = "side-panel",
          shiny::div(
            class = "stat-grid",
            shiny::div(
              class = "stat-box",
              shiny::div(class = "stat-label", "Score"),
              shiny::div(class = "stat-value", shiny::textOutput("score", inline = TRUE))
            ),
            shiny::div(
              class = "stat-box",
              shiny::div(class = "stat-label", "Best"),
              shiny::div(class = "stat-value", shiny::textOutput("best", inline = TRUE))
            )
          ),
          shiny::numericInput(
            "preview_horizon",
            "Preview",
            value = 1L,
            min = 1L,
            step = 1L,
            width = "100%"
          ),
          shiny::div(class = "stat-label", "Next"),
          shiny::uiOutput("next_tiles"),
          shiny::checkboxInput("animate", "Animate", value = TRUE),
          shiny::div(
            class = "solver-panel",
            shiny::div(class = "stat-label", "Autoplay"),
            shiny::selectInput(
              "autoplay_strategy",
              "Strategy",
              choices = c(
                "Lookahead" = "lookahead",
                "Growth Lookahead" = "growth_lookahead",
                "Monte Carlo" = "monte_carlo",
                "Greedy" = "greedy"
              ),
              selected = "lookahead",
              width = "100%"
            ),
            shiny::selectInput(
              "autoplay_future_mode",
              "Future",
              choices = c("Visible queue" = "visible", "RNG preview" = "rng"),
              selected = "visible",
              width = "100%"
            ),
            shiny::div(
              class = "solver-actions",
              shiny::actionButton("autoplay_hint", "Hint"),
              shiny::actionButton("autoplay_step", "Auto Move"),
              shiny::uiOutput("autoplay_speed_button"),
              shiny::actionButton("autoplay_instant", "Instant")
            ),
            shiny::checkboxInput("autoplay_run", "Autoplay", value = FALSE)
          ),
          shiny::actionButton("restart", "Restart", class = "restart-button"),
          shiny::div(class = "message", shiny::textOutput("message")),
          shiny::uiOutput("game_over")
        )
      )
    )
  )
}

drop_number_server <- function(input, output, session) {
  config <- game_config()
  initial_state <- new_game(config)
  active_config <- shiny::reactiveVal(config)
  state <- shiny::reactiveVal(initial_state)
  visible_next_tiles <- shiny::reactiveVal(initial_state$next_tiles)
  selected_col <- shiny::reactiveVal(ceiling(config$cols / 2))
  best_score <- shiny::reactiveVal(get_high_score(config$next_count))
  message <- shiny::reactiveVal("")
  animation_lock_until <- shiny::reactiveVal(as.POSIXct(0, origin = "1970-01-01"))
  autoplay_running <- shiny::reactiveVal(FALSE)
  autoplay_speeds <- c(1L, 2L, 4L, 8L)
  autoplay_speed_index <- shiny::reactiveVal(1L)

  update_best <- function(score) {
    if (score > best_score()) {
      set_high_score(score, preview_horizon = active_config()$next_count)
      best_score(score)
    }
  }

  selected_preview_horizon <- function() {
    value <- input$preview_horizon %||% active_config()$next_count
    tryCatch(
      as_int_scalar(value, "preview_horizon", min = 1L),
      error = function(err) active_config()$next_count
    )
  }

  config_for_preview <- function(preview_horizon) {
    game_config(
      rows = config$rows,
      cols = config$cols,
      next_count = preview_horizon,
      spawn_distribution = config$spawn_distribution,
      spawn_weight_decay = config$spawn_weight_decay,
      max_spawn_value = config$max_spawn_value,
      max_continues = config$max_continues,
      continue_clear_rows = config$continue_clear_rows
    )
  }

  start_new_game <- function(preview_horizon, clear_message = TRUE) {
    new_config <- config_for_preview(preview_horizon)
    updated <- new_game(new_config)
    active_config(new_config)
    state(updated)
    visible_next_tiles(updated$next_tiles)
    selected_col(ceiling(new_config$cols / 2))
    best_score(get_high_score(new_config$next_count))
    if (isTRUE(clear_message)) {
      message("")
    }
    invisible(new_config)
  }

  autoplay_settings <- function() {
    list(
      strategy = input$autoplay_strategy %||% "lookahead",
      future_mode = input$autoplay_future_mode %||% "visible"
    )
  }

  format_estimate <- function(value) {
    format(round(value, 1), big.mark = ",", trim = TRUE)
  }

  describe_autoplay <- function(label, decision) {
    sprintf(
      "%s column %s (%s, estimate %s).",
      label,
      decision$column,
      gsub("_", " ", decision$strategy),
      format_estimate(decision$score_estimate)
    )
  }

  compute_autoplay_move <- function() {
    settings <- autoplay_settings()
    tryCatch(
      autoplay_move(
        state(),
        strategy = settings$strategy,
        future_mode = settings$future_mode,
        depth = 3L,
        simulations = 50L,
        horizon = 24L,
        beam_width = 10L
      ),
      error = function(err) {
        message(conditionMessage(err))
        NULL
      }
    )
  }

  autoplay_speed <- function() {
    autoplay_speeds[[autoplay_speed_index()]]
  }

  autoplay_delay_ms <- function() {
    as.integer(max(50L, round(250 / autoplay_speed())))
  }

  set_autoplay_running <- function(value) {
    value <- isTRUE(value)
    autoplay_running(value)
    shiny::updateCheckboxInput(session, "autoplay_run", value = value)
  }

  clear_animation_lock <- function() {
    animation_lock_until(as.POSIXct(0, origin = "1970-01-01"))
    session$sendCustomMessage("mergeGridRAnimationLock", list(milliseconds = 0L))
  }

  reset_run_controls <- function() {
    clear_animation_lock()
    set_autoplay_running(FALSE)
    autoplay_speed_index(1L)
  }

  run_instant_autoplay <- function(max_moves = 1000L) {
    set_autoplay_running(FALSE)
    animation_lock_until(as.POSIXct(0, origin = "1970-01-01"))
    session$sendCustomMessage("mergeGridRAnimationLock", list(milliseconds = 0L))

    current <- state()
    if (isTRUE(current$over)) {
      if (isTRUE(as.integer(current$continues_remaining %||% 0L) > 0L)) {
        message("Game over. Continue or restart to play again.")
      } else {
        message("Game over. Restart to play again.")
      }
      return(invisible(FALSE))
    }

    settings <- autoplay_settings()
    result <- tryCatch(
      autoplay_game(
        current,
        strategy = settings$strategy,
        max_moves = max_moves,
        future_mode = settings$future_mode,
        depth = 3L,
        simulations = 50L,
        horizon = 24L,
        beam_width = 10L
      ),
      error = function(err) {
        message(conditionMessage(err))
        NULL
      }
    )
    if (is.null(result)) {
      return(invisible(FALSE))
    }

    state(result$final_state)
    visible_next_tiles(result$final_state$next_tiles)
    update_best(result$final_state$score)
    if (nrow(result$history)) {
      selected_col(result$history$column[[nrow(result$history)]])
    }

    played <- nrow(result$history)
    if (isTRUE(result$final_state$over)) {
      message(sprintf("Instant autoplay played %s moves. No open columns remain.", played))
    } else {
      message(sprintf("Instant autoplay stopped after %s moves.", played))
    }
    invisible(TRUE)
  }

  continue_current_game <- function() {
    reset_run_controls()
    current <- state()
    updated <- tryCatch(
      continue_game(current),
      error = function(err) {
        message(conditionMessage(err))
        NULL
      }
    )
    if (is.null(updated)) {
      return(invisible(FALSE))
    }
    state(updated)
    visible_next_tiles(updated$next_tiles)
    message(sprintf(
      "Continued. Cleared %s top rows; %s continues remain.",
      updated$last_continue$cleared_rows,
      updated$continues_remaining
    ))
    invisible(TRUE)
  }

  try_drop <- function(column) {
    if (isTRUE(input$animate) && Sys.time() < animation_lock_until()) {
      return(invisible(FALSE))
    }
    column <- max(1L, min(active_config()$cols, as.integer(column)))
    selected_col(column)
    current <- state()
    if (isTRUE(current$over)) {
      message("Game over. Restart to play again.")
      return(invisible(FALSE))
    }
    updated <- tryCatch(
      drop_tile(current, column),
      error = function(err) {
        message(conditionMessage(err))
        NULL
      }
    )
    if (is.null(updated)) {
      return(invisible(FALSE))
    }
    visible_next_tiles(updated$next_tiles)
    state(updated)
    update_best(updated$score)
    lock_animation(updated)
    if (isTRUE(updated$over)) {
      message("No open columns remain.")
      set_autoplay_running(FALSE)
    } else if (updated$last_drop$merges > 0L) {
      message(sprintf("Merged to %s.", updated$last_drop$final_value))
    } else {
      message("Dropped.")
    }
    invisible(TRUE)
  }

  input_column <- function(value) {
    if (is.list(value) && !is.null(value[["column"]])) {
      value <- value[["column"]]
    }
    as.integer(value)[[1L]]
  }

  animation_duration_ms <- function(updated) {
    if (!isTRUE(input$animate) || !is.list(updated$animation)) {
      return(0L)
    }
    frames <- as.integer(updated$animation$frame_count %||% 0L)
    fps <- as.numeric(updated$animation$fps %||% 8)
    if (is.na(frames) || is.na(fps) || frames <= 1L || fps <= 0) {
      return(0L)
    }
    as.integer(ceiling((frames / fps) * 1000) + 100L)
  }

  lock_animation <- function(updated) {
    duration <- animation_duration_ms(updated)
    if (duration <= 0L) {
      return(invisible(FALSE))
    }
    animation_lock_until(Sys.time() + duration / 1000)
    session$sendCustomMessage("mergeGridRAnimationLock", list(milliseconds = duration))
    invisible(TRUE)
  }

  output$board <- ggWebGL::renderGgWebGL({
    board_widget(state(), selected_col(), animate = isTRUE(input$animate))
  })

  output$score <- shiny::renderText(format(state()$score, big.mark = ",", trim = TRUE))
  output$best <- shiny::renderText(format(best_score(), big.mark = ",", trim = TRUE))

  output$next_tiles <- shiny::renderUI({
    tiles <- visible_next_tiles()
    shiny::div(
      class = "next-row",
      style = sprintf(
        "grid-template-columns: repeat(%s, minmax(0, 1fr));",
        max(1L, min(length(tiles), 5L))
      ),
      lapply(seq_along(tiles), function(i) {
        value <- tiles[[i]]
        colour <- unname(tile_palette(value))
        shiny::div(
          class = "next-tile",
          style = sprintf("background: %s;", colour),
          value
        )
      })
    )
  })

  output$column_buttons <- shiny::renderUI({
    cols <- seq_len(active_config()$cols)
    shiny::div(
      class = "column-row",
      lapply(cols, function(col) {
        class <- if (identical(col, selected_col())) "selected" else ""
        shiny::actionButton(
          inputId = paste0("col_", col),
          label = col,
          class = class
        )
      })
    )
  })

  output$game_over <- shiny::renderUI({
    if (!isTRUE(state()$over)) {
      return(NULL)
    }
    remaining <- as.integer(state()$continues_remaining %||% 0L)
    children <- list(
      shiny::div("Game over"),
      shiny::div(sprintf("Continues remaining: %s", remaining))
    )
    if (remaining > 0L) {
      children[[length(children) + 1L]] <- shiny::actionButton(
        "continue_game",
        "Continue",
        class = "continue-button"
      )
    }
    do.call(shiny::div, c(list(class = "game-over"), children))
  })

  output$autoplay_speed_button <- shiny::renderUI({
    shiny::actionButton("autoplay_speed_up", sprintf("Speed x%s", autoplay_speed()))
  })

  shiny::observeEvent(input$drop_column, {
    tryCatch(
      try_drop(input_column(input$drop_column)),
      error = function(err) message(conditionMessage(err))
    )
  })

  lapply(seq_len(config$cols), function(col) {
    shiny::observeEvent(input[[paste0("col_", col)]], {
      try_drop(col)
    }, ignoreInit = TRUE)
  })

  shiny::observeEvent(input$key_action, {
    action <- input$key_action$action
    if (identical(action, "left")) {
      selected_col(max(1L, selected_col() - 1L))
    } else if (identical(action, "right")) {
      selected_col(min(active_config()$cols, selected_col() + 1L))
    } else if (identical(action, "drop")) {
      try_drop(selected_col())
    }
  })

  shiny::observeEvent(input$autoplay_run, {
    autoplay_running(isTRUE(input$autoplay_run))
  }, ignoreInit = FALSE)

  shiny::observeEvent(input$preview_horizon, {
    preview_horizon <- selected_preview_horizon()
    if (isTRUE(state()$moves == 0L)) {
      reset_run_controls()
      start_new_game(preview_horizon)
    } else {
      message(sprintf("Preview %s will apply on restart.", preview_horizon))
    }
  }, ignoreInit = FALSE)

  shiny::observeEvent(input$autoplay_hint, {
    decision <- compute_autoplay_move()
    if (is.null(decision)) {
      return(invisible(FALSE))
    }
    if (is.na(decision$column)) {
      message("No autoplay move is available.")
      return(invisible(FALSE))
    }
    selected_col(decision$column)
    message(describe_autoplay("Hint:", decision))
    invisible(TRUE)
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$autoplay_step, {
    decision <- compute_autoplay_move()
    if (is.null(decision)) {
      return(invisible(FALSE))
    }
    if (is.na(decision$column)) {
      message("No autoplay move is available.")
      set_autoplay_running(FALSE)
      return(invisible(FALSE))
    }
    selected_col(decision$column)
    try_drop(decision$column)
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$autoplay_speed_up, {
    index <- min(length(autoplay_speeds), autoplay_speed_index() + 1L)
    autoplay_speed_index(index)
    message(sprintf("Autoplay speed x%s.", autoplay_speed()))
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$autoplay_instant, {
    run_instant_autoplay()
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$continue_game, {
    continue_current_game()
  }, ignoreInit = TRUE)

  shiny::observe({
    if (!isTRUE(autoplay_running())) {
      return(invisible(FALSE))
    }
    shiny::invalidateLater(autoplay_delay_ms(), session)
    if (isTRUE(input$animate) && Sys.time() < animation_lock_until()) {
      return(invisible(FALSE))
    }
    if (shiny::isolate(isTRUE(state()$over))) {
      set_autoplay_running(FALSE)
      return(invisible(FALSE))
    }
    decision <- shiny::isolate(compute_autoplay_move())
    if (is.null(decision)) {
      return(invisible(FALSE))
    }
    if (is.na(decision$column)) {
      message("No autoplay move is available.")
      set_autoplay_running(FALSE)
      return(invisible(FALSE))
    }
    shiny::isolate({
      selected_col(decision$column)
      try_drop(decision$column)
    })
  })

  shiny::observeEvent(input$restart, {
    reset_run_controls()
    start_new_game(selected_preview_horizon())
  })
}

drop_number_shiny_app <- function() {
  shiny::shinyApp(drop_number_ui(), drop_number_server)
}

#' Launch the mergeGridR Shiny app
#'
#' @param host Host interface passed to [shiny::runApp()].
#' @param port Optional port passed to [shiny::runApp()].
#' @param launch.browser Passed to [shiny::runApp()].
#'
#' @return The result of [shiny::runApp()].
#' @export
run_drop_number <- function(host = "127.0.0.1",
                            port = NULL,
                            launch.browser = interactive()) {
  app_dir <- system.file("app", package = "mergeGridR", mustWork = TRUE)
  shiny::runApp(
    appDir = app_dir,
    host = host,
    port = port,
    launch.browser = launch.browser
  )
}
