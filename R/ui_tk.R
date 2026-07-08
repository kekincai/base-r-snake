# Tcl/Tk 实时界面。
# tcltk 是 R 自带包；在 macOS 上通常需要 XQuartz 才能显示 Tk 窗口。

assert_tcltk_ready <- function() {
  if (!capabilities("tcltk")) {
    stop("当前 R 没有启用 tcltk，无法启动实时窗口。", call. = FALSE)
  }
  if (!requireNamespace("tcltk", quietly = TRUE)) {
    stop("无法加载 R 自带 tcltk。macOS 请安装并启动 XQuartz。", call. = FALSE)
  }
}

start_snake <- function(width = 26L, height = 18L, delay = 0.16, seed = NULL) {
  assert_tcltk_ready()

  size <- 30L
  panel_height <- 62L
  state <- new.env(parent = emptyenv())
  state$game <- new_game(width, height, seed)
  state$closed <- FALSE
  state$timer <- NULL

  window <- tcltk::tktoplevel()
  tcltk::tkwm.title(window, "Snake")
  tcltk::tkwm.resizable(window, FALSE, FALSE)

  canvas <- tcltk::tkcanvas(
    window,
    width = width * size,
    height = height * size + panel_height,
    background = "#020617",
    highlightthickness = 0
  )
  tcltk::tkpack(canvas, side = "top")

  redraw <- function() {
    draw_game(canvas, state$game, size, panel_height)
  }

  close_window <- function() {
    state$closed <- TRUE
    if (!is.null(state$timer)) {
      try(tcltk::tcl("after", "cancel", state$timer), silent = TRUE)
    }
    try(tcltk::tkdestroy(window), silent = TRUE)
    invisible()
  }

  schedule_next_tick <- function(callback) {
    state$timer <- tcltk::tcl(
      "after",
      as.integer(delay * 1000),
      tcltk::.Tcl.callback(callback)
    )
  }

  game_loop <- function() {
    state$timer <- NULL
    if (state$closed) {
      return(invisible())
    }

    state$game <- tick_game(state$game)
    redraw()

    if (!isTRUE(state$game$over)) {
      schedule_next_tick(game_loop)
    }
    invisible()
  }

  handle_key <- function(key) {
    if (key %in% c("q", "Q")) {
      close_window()
      return(invisible())
    }

    if (key %in% c("r", "R")) {
      state$game <- restart_game(state$game)
      redraw()
      if (is.null(state$timer)) {
        schedule_next_tick(game_loop)
      }
      return(invisible())
    }

    if (key %in% c("p", "P")) {
      state$game$paused <- !isTRUE(state$game$paused)
      state$game$note <- if (state$game$paused) "已暂停，按 P 继续" else ""
      redraw()
      return(invisible())
    }

    if (key %in% c("space", "Return")) {
      state$game$started <- TRUE
      state$game$paused <- FALSE
      state$game$note <- ""
      redraw()
      return(invisible())
    }

    map <- c(Up = "w", Left = "a", Down = "s", Right = "d")
    normalized <- if (key %in% names(map)) map[[key]] else key
    state$game <- set_next_direction(state$game, normalized)
    redraw()
    invisible()
  }

  bind_key <- function(pattern, key) {
    tcltk::tkbind(window, pattern, function() handle_key(key))
    tcltk::tkbind(canvas, pattern, function() handle_key(key))
  }

  bind_key("<KeyPress-w>", "w")
  bind_key("<KeyPress-W>", "w")
  bind_key("<KeyPress-a>", "a")
  bind_key("<KeyPress-A>", "a")
  bind_key("<KeyPress-s>", "s")
  bind_key("<KeyPress-S>", "s")
  bind_key("<KeyPress-d>", "d")
  bind_key("<KeyPress-D>", "d")
  bind_key("<KeyPress-Up>", "Up")
  bind_key("<KeyPress-Left>", "Left")
  bind_key("<KeyPress-Down>", "Down")
  bind_key("<KeyPress-Right>", "Right")
  bind_key("<KeyPress-space>", "space")
  bind_key("<KeyPress-Return>", "Return")
  bind_key("<KeyPress-p>", "p")
  bind_key("<KeyPress-P>", "p")
  bind_key("<KeyPress-r>", "r")
  bind_key("<KeyPress-R>", "r")
  bind_key("<KeyPress-q>", "q")
  bind_key("<KeyPress-Q>", "q")

  tcltk::tkwm.protocol(window, "WM_DELETE_WINDOW", close_window)
  redraw()
  tcltk::tkfocus(canvas)
  tcltk::tcl("focus", "-force", canvas)
  schedule_next_tick(game_loop)
  tcltk::tkwait.window(window)
  invisible(state$game)
}
