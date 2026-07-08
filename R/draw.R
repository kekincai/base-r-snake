# 负责绘制游戏所有画面。这里不改变游戏状态，只读取状态并画出来。

draw_background <- function(canvas, game, size, panel_height) {
  width_px <- game$width * size
  height_px <- game$height * size

  tcltk::tkcreate(canvas, "rectangle", 0, 0, width_px, height_px + panel_height,
                  fill = "#08111f", outline = "")
  tcltk::tkcreate(canvas, "rectangle", 0, panel_height, width_px,
                  height_px + panel_height, fill = "#0f1f1a", outline = "")

  # 棋盘采用深浅交替的格子，比纯网格更像现代休闲游戏。
  for (x in seq_len(game$width)) {
    for (y in seq_len(game$height)) {
      p <- board_to_pixel(game, size, x, y)
      y0 <- p[2L] + panel_height
      color <- if ((x + y) %% 2L == 0L) "#143227" else "#102a22"
      tcltk::tkcreate(canvas, "rectangle", p[1L], y0, p[1L] + size, y0 + size,
                      fill = color, outline = "#1f4639")
    }
  }

  tcltk::tkcreate(canvas, "rectangle", 2, panel_height + 2,
                  width_px - 2, height_px + panel_height - 2,
                  outline = "#7dd3fc", width = 3)
}

draw_hud <- function(canvas, game, size, panel_height) {
  width_px <- game$width * size
  tcltk::tkcreate(canvas, "text", 18, 22, anchor = "w",
                  text = paste0("SCORE  ", game$score),
                  fill = "#f8fafc")
  tcltk::tkcreate(canvas, "text", width_px - 18, 22, anchor = "e",
                  text = paste0("BEST  ", game$best_score),
                  fill = "#a7f3d0")

  hint <- "WASD / arrows turn    P pause    R restart    Q quit"
  if (!isTRUE(game$started)) {
    hint <- "Press Space, WASD, or arrows to start"
  } else if (isTRUE(game$paused)) {
    hint <- "Paused    Press P to resume"
  } else if (isTRUE(game$over)) {
    hint <- "Game over    Press R to restart"
  }
  tcltk::tkcreate(canvas, "text", width_px / 2, panel_height - 16, anchor = "center",
                  text = hint, fill = "#cbd5e1")
}

draw_board_items <- function(canvas, game, size, panel_height) {
  # 食物先画，蛇后画，避免蛇身被盖住。
  if (!is.null(game$food)) {
    draw_apple_shifted(canvas, game, size, panel_height)
  }

  for (i in rev(seq_len(nrow(game$snake)))) {
    segment <- game$snake[i, ]
    draw_snake_segment_shifted(canvas, game, size, segment[1L], segment[2L],
                               panel_height, head = i == 1L)
  }
}

draw_apple_shifted <- function(canvas, game, size, panel_height) {
  p <- board_to_pixel(game, size, game$food[1L, 1L], game$food[1L, 2L])
  x0 <- p[1L] + size * 0.18
  y0 <- p[2L] + panel_height + size * 0.18
  x1 <- p[1L] + size * 0.82
  y1 <- p[2L] + panel_height + size * 0.82

  draw_shadow(canvas, x0, y0, x1, y1, stipple = "gray50")
  tcltk::tkcreate(canvas, "oval", x0 - 4, y0 - 4, x1 + 4, y1 + 4,
                  fill = "#fb7185", outline = "", stipple = "gray25")
  tcltk::tkcreate(canvas, "oval", x0, y0, x1, y1,
                  fill = "#e11d48", outline = "#881337", width = 2)
  tcltk::tkcreate(canvas, "oval", x0 + 5, y0 + 5, x0 + 13, y0 + 13,
                  fill = "#ffe4e6", outline = "")
  tcltk::tkcreate(canvas, "line", (x0 + x1) / 2, y0 + 1,
                  (x0 + x1) / 2 + 6, y0 - 8, fill = "#713f12", width = 3)
  tcltk::tkcreate(canvas, "oval", (x0 + x1) / 2 + 5, y0 - 10,
                  (x0 + x1) / 2 + 16, y0 - 2, fill = "#22c55e", outline = "")
}

draw_snake_segment_shifted <- function(canvas, game, size, x, y, panel_height, head = FALSE) {
  p <- board_to_pixel(game, size, x, y)
  pad <- if (head) size * 0.08 else size * 0.13
  x0 <- p[1L] + pad
  y0 <- p[2L] + panel_height + pad
  x1 <- p[1L] + size - pad
  y1 <- p[2L] + panel_height + size - pad

  fill <- if (head) "#fbbf24" else "#14b8a6"
  edge <- if (head) "#f97316" else "#0f766e"
  shine <- if (head) "#fde68a" else "#5eead4"

  draw_shadow(canvas, x0, y0, x1, y1, stipple = "gray50")
  tcltk::tkcreate(canvas, "rectangle", x0, y0, x1, y1,
                  fill = fill, outline = edge, width = 2)
  tcltk::tkcreate(canvas, "line", x0 + 4, y0 + 4, x1 - 6, y0 + 4,
                  fill = shine, width = 2)

  if (head) {
    dir <- game$direction
    if (dir %in% c("left", "right")) {
      eye_x <- if (dir == "right") c(x1 - 9, x1 - 9) else c(x0 + 9, x0 + 9)
      eye_y <- c(y0 + 9, y1 - 9)
    } else {
      eye_x <- c(x0 + 9, x1 - 9)
      eye_y <- if (dir == "up") c(y0 + 9, y0 + 9) else c(y1 - 9, y1 - 9)
    }
    tcltk::tkcreate(canvas, "oval", eye_x[1] - 3, eye_y[1] - 3,
                    eye_x[1] + 3, eye_y[1] + 3, fill = "#111827", outline = "")
    tcltk::tkcreate(canvas, "oval", eye_x[2] - 3, eye_y[2] - 3,
                    eye_x[2] + 3, eye_y[2] + 3, fill = "#111827", outline = "")
  }
}

draw_start_screen <- function(canvas, game, size, panel_height) {
  width_px <- game$width * size
  height_px <- game$height * size + panel_height

  tcltk::tkcreate(canvas, "rectangle", 0, 0, width_px, height_px,
                  fill = "#020617", outline = "")
  tcltk::tkcreate(canvas, "text", width_px / 2, height_px * 0.24,
                  text = "S N A K E", fill = "#a7f3d0")
  # 启动画面上的装饰蛇，用基础图形模拟经典游戏封面。
  xs <- seq(width_px * 0.28, width_px * 0.72, length.out = 9)
  ys <- height_px * 0.52 + sin(seq(0, 2 * pi, length.out = 9)) * 28
  for (i in seq_along(xs)) {
    fill <- if (i == length(xs)) "#fbbf24" else "#14b8a6"
    tcltk::tkcreate(canvas, "oval", xs[i] - 16, ys[i] - 16,
                    xs[i] + 16, ys[i] + 16, fill = fill, outline = "#0f766e", width = 2)
  }
  tcltk::tkcreate(canvas, "oval", width_px * 0.77 - 12, height_px * 0.52 - 12,
                  width_px * 0.77 + 12, height_px * 0.52 + 12,
                  fill = "#e11d48", outline = "#881337", width = 2)

  tcltk::tkcreate(canvas, "text", width_px / 2, height_px * 0.72,
                  text = "PRESS SPACE / WASD / ARROWS",
                  fill = "#f8fafc")
  tcltk::tkcreate(canvas, "text", width_px / 2, height_px * 0.80,
                  text = "P PAUSE    R RESTART    Q QUIT",
                  fill = "#94a3b8")
}

draw_game <- function(canvas, game, size, panel_height) {
  tcltk::tkdelete(canvas, "all")

  if (!isTRUE(game$started) && !isTRUE(game$over)) {
    draw_start_screen(canvas, game, size, panel_height)
    return(invisible())
  }

  draw_background(canvas, game, size, panel_height)
  draw_hud(canvas, game, size, panel_height)
  draw_board_items(canvas, game, size, panel_height)
  invisible()
}
