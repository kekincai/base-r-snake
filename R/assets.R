# 视觉素材全部由 Tcl/Tk canvas 图形命令生成，不读取第三方图片。
# 这样既满足“只能用 base R”，也让画面有更像游戏的层次。

# canvas 坐标的 y 轴向下，这里把棋盘 y 坐标转换成 canvas 像素坐标。
board_to_pixel <- function(game, size, x, y) {
  c(
    (x - 1L) * size,
    (game$height - y) * size
  )
}

# 画柔和阴影，给食物和蛇身增加一点立体感。
draw_shadow <- function(canvas, x0, y0, x1, y1, color = "#000000", stipple = "gray25") {
  tcltk::tkcreate(
    canvas, "oval",
    x0 + 3, y0 + 4, x1 + 3, y1 + 4,
    fill = color, outline = "", stipple = stipple
  )
}

# 画一颗发光苹果，灵感来自常见移动端贪吃蛇游戏的红色奖励点。
draw_apple <- function(canvas, game, size) {
  p <- board_to_pixel(game, size, game$food[1L, 1L], game$food[1L, 2L])
  x0 <- p[1L] + size * 0.18
  y0 <- p[2L] + size * 0.18
  x1 <- p[1L] + size * 0.82
  y1 <- p[2L] + size * 0.82

  draw_shadow(canvas, x0, y0, x1, y1, stipple = "gray50")
  tcltk::tkcreate(canvas, "oval", x0 - 4, y0 - 4, x1 + 4, y1 + 4,
                  fill = "#ff4d6d", outline = "", stipple = "gray25")
  tcltk::tkcreate(canvas, "oval", x0, y0, x1, y1,
                  fill = "#e63946", outline = "#8d0801", width = 2)
  tcltk::tkcreate(canvas, "oval", x0 + 5, y0 + 5, x0 + 13, y0 + 13,
                  fill = "#ffd6df", outline = "")
  tcltk::tkcreate(canvas, "line", (x0 + x1) / 2, y0 + 2,
                  (x0 + x1) / 2 + 5, y0 - 7, fill = "#5c3d2e", width = 3)
  tcltk::tkcreate(canvas, "oval", (x0 + x1) / 2 + 4, y0 - 10,
                  (x0 + x1) / 2 + 15, y0 - 2, fill = "#52b788", outline = "")
}

# 画蛇身的一节：圆润方块、高光和深色描边。
draw_snake_segment <- function(canvas, game, size, x, y, head = FALSE) {
  p <- board_to_pixel(game, size, x, y)
  pad <- if (head) size * 0.08 else size * 0.12
  x0 <- p[1L] + pad
  y0 <- p[2L] + pad
  x1 <- p[1L] + size - pad
  y1 <- p[2L] + size - pad

  fill <- if (head) "#ffd166" else "#2dd4bf"
  edge <- if (head) "#f77f00" else "#0f766e"
  shine <- if (head) "#fff3b0" else "#99f6e4"

  draw_shadow(canvas, x0, y0, x1, y1, stipple = "gray50")
  tcltk::tkcreate(canvas, "rectangle", x0, y0, x1, y1,
                  fill = fill, outline = edge, width = 2)
  tcltk::tkcreate(canvas, "line", x0 + 4, y0 + 4, x1 - 6, y0 + 4,
                  fill = shine, width = 2)

  if (head) {
    # 根据方向摆放眼睛，让蛇头有“朝向”。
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
