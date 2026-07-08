# 负责绘制游戏所有画面。这里不改变游戏状态，只读取状态并画出来。

draw_background <- function(canvas, game, size, panel_height) {
  width_px <- game$width * size
  height_px <- game$height * size

  tcltk::tkcreate(canvas, "rectangle", 0, 0, width_px, height_px + panel_height,
                  fill = "#101010", outline = "")
  # 火焰纹章式战棋网格：每格有微弱地砖明暗，但不做棋盘跳色。
  tcltk::tkcreate(canvas, "rectangle", 0, panel_height, width_px,
                  height_px + panel_height, fill = "#19180f", outline = "")
  tile_palette <- c("#1b1a11", "#201e13", "#18170f", "#211f14")
  for (x in seq_len(game$width)) {
    for (y in seq_len(game$height)) {
      p <- board_to_pixel(game, size, x, y)
      y0 <- p[2L] + panel_height
      color <- tile_palette[((x * 7L + y * 11L) %% length(tile_palette)) + 1L]
      tcltk::tkcreate(canvas, "rectangle", p[1L], y0, p[1L] + size, y0 + size,
                      fill = color, outline = "#3a3518")
      tcltk::tkcreate(canvas, "line", p[1L] + 2, y0 + 2,
                      p[1L] + size - 3, y0 + 2, fill = "#4b431d")
      tcltk::tkcreate(canvas, "line", p[1L] + 2, y0 + 2,
                      p[1L] + 2, y0 + size - 3, fill = "#332f17")
    }
  }

  # 黄色警戒框和少量品红，形成 2077 式 UI 对比。
  tcltk::tkcreate(canvas, "rectangle", 3, panel_height + 3,
                  width_px - 3, height_px + panel_height - 3,
                  outline = "#fcee09", width = 5)
  tcltk::tkcreate(canvas, "rectangle", 8, panel_height + 8,
                  width_px - 8, height_px + panel_height - 8,
                  outline = "#111111", width = 2)
}

draw_hud <- function(canvas, game, size, panel_height) {
  width_px <- game$width * size
  tcltk::tkcreate(canvas, "text", 18, 22, anchor = "w",
                  text = paste0("SCORE  ", game$score),
                  fill = "#fcee09")
  tcltk::tkcreate(canvas, "text", width_px - 18, 22, anchor = "e",
                  text = paste0("BEST  ", game$best_score),
                  fill = "#fcee09")

  hint <- "WASD / arrows turn    P pause    R restart    Q quit"
  if (!isTRUE(game$started)) {
    hint <- "Press Space, WASD, or arrows to start"
  } else if (isTRUE(game$paused)) {
    hint <- "Paused    Press P to resume"
  } else if (isTRUE(game$over)) {
    hint <- "Game over    Press R to restart"
  }
  tcltk::tkcreate(canvas, "text", width_px / 2, panel_height - 16, anchor = "center",
                  text = hint, fill = "#d6d3c2")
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

  fill <- if (head) "#fcee09" else "#d7d10a"
  edge <- if (head) "#ff003c" else "#6f6a00"
  shine <- if (head) "#fff76a" else "#fff23d"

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

draw_pixel_word <- function(canvas, word, x, y, scale, fill, shadow = "#ff2bd6") {
  letters <- list(
    S = c("11111", "10000", "10000", "11110", "00001", "00001", "11110"),
    N = c("10001", "11001", "10101", "10011", "10001", "10001", "10001"),
    A = c("01110", "10001", "10001", "11111", "10001", "10001", "10001"),
    K = c("10001", "10010", "10100", "11000", "10100", "10010", "10001"),
    E = c("11111", "10000", "10000", "11110", "10000", "10000", "11111")
  )

  draw_block <- function(x0, y0, color) {
    tcltk::tkcreate(canvas, "rectangle", x0, y0, x0 + scale - 1, y0 + scale - 1,
                    fill = color, outline = "")
  }

  cursor <- x
  for (letter in strsplit(word, "")[[1]]) {
    pattern <- letters[[letter]]
    for (row in seq_along(pattern)) {
      bits <- strsplit(pattern[[row]], "")[[1]]
      for (col in seq_along(bits)) {
        if (bits[[col]] == "1") {
          draw_block(cursor + (col - 1L) * scale + 3, y + (row - 1L) * scale + 3, shadow)
          draw_block(cursor + (col - 1L) * scale, y + (row - 1L) * scale, fill)
        }
      }
    }
    cursor <- cursor + 6L * scale
  }
}

draw_start_screen <- function(canvas, game, size, panel_height) {
  width_px <- game$width * size
  height_px <- game$height * size + panel_height

  tcltk::tkcreate(canvas, "rectangle", 0, 0, width_px, height_px,
                  fill = "#101010", outline = "")

  # 首页也采用黑黄工业底色，但保留更大的留白。
  for (x in seq(0, width_px, by = 30)) {
    tcltk::tkcreate(canvas, "line", x, 0, x, height_px, fill = "#1d1b12")
  }
  for (y in seq(0, height_px, by = 30)) {
    tcltk::tkcreate(canvas, "line", 0, y, width_px, y, fill = "#1d1b12")
  }

  tcltk::tkcreate(canvas, "rectangle", 10, 10, width_px - 10, height_px - 10,
                  outline = "#fcee09", width = 4)
  tcltk::tkcreate(canvas, "rectangle", 17, 17, width_px - 17, height_px - 17,
                  outline = "#ff003c", width = 2)

  draw_pixel_word(canvas, "SNAKE", width_px / 2 - 15L * 9L, height_px * 0.18,
                  scale = 9L, fill = "#fcee09", shadow = "#ff003c")

  # 启动画面上的蛇也使用方格像素风，和游玩时保持一致。
  xs <- seq(width_px * 0.28, width_px * 0.72, length.out = 9)
  ys <- height_px * 0.52 + sin(seq(0, 2 * pi, length.out = 9)) * 28
  block <- 34
  for (i in seq_len(length(xs) - 1L)) {
    x0 <- xs[i] - block / 2
    y0 <- ys[i] - block / 2
    tcltk::tkcreate(canvas, "rectangle", x0 + 3, y0 + 4,
                    x0 + block + 3, y0 + block + 4,
                    fill = "#000000", outline = "", stipple = "gray50")
    tcltk::tkcreate(canvas, "rectangle", x0, y0, x0 + block, y0 + block,
                    fill = "#d7d10a", outline = "#6f6a00", width = 2)
    tcltk::tkcreate(canvas, "line", x0 + 5, y0 + 5,
                    x0 + block - 6, y0 + 5, fill = "#fff23d", width = 2)
  }

  head_x <- xs[length(xs)] - block / 2
  head_y <- ys[length(ys)] - block / 2
  tcltk::tkcreate(canvas, "rectangle", head_x + 3, head_y + 4,
                  head_x + block + 3, head_y + block + 4,
                  fill = "#000000", outline = "", stipple = "gray50")
  tcltk::tkcreate(canvas, "rectangle", head_x, head_y,
                  head_x + block, head_y + block,
                  fill = "#fcee09", outline = "#ff003c", width = 3)
  tcltk::tkcreate(canvas, "line", head_x + 5, head_y + 5,
                  head_x + block - 7, head_y + 5, fill = "#fef08a", width = 2)

  # 张开的嘴：黑色像素缺口 + 俏皮吐舌头。
  tcltk::tkcreate(canvas, "polygon",
                  head_x + block - 2, head_y + 9,
                  head_x + block + 18, head_y + block / 2,
                  head_x + block - 2, head_y + block - 9,
                  fill = "#101010", outline = "#ff003c", width = 2)
  tcltk::tkcreate(canvas, "line", head_x + block + 7, head_y + block / 2,
                  head_x + block + 31, head_y + block / 2,
                  fill = "#ff4d6d", width = 4)
  tcltk::tkcreate(canvas, "line", head_x + block + 24, head_y + block / 2,
                  head_x + block + 33, head_y + block / 2 - 7,
                  fill = "#ff4d6d", width = 3)
  tcltk::tkcreate(canvas, "oval", head_x + block - 11, head_y + 7,
                  head_x + block - 5, head_y + 13,
                  fill = "#111827", outline = "")
  tcltk::tkcreate(canvas, "oval", head_x + block - 11, head_y + block - 13,
                  head_x + block - 5, head_y + block - 7,
                  fill = "#111827", outline = "")

  tcltk::tkcreate(canvas, "text", width_px / 2, height_px * 0.72,
                  text = "PRESS SPACE / WASD / ARROWS",
                  fill = "#f8fafc")
  tcltk::tkcreate(canvas, "text", width_px / 2, height_px * 0.80,
                  text = "P PAUSE    R RESTART    Q QUIT",
                  fill = "#fcee09")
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
