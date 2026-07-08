source("R/state.R", encoding = "UTF-8")

check <- function(value, message) {
  if (!isTRUE(value)) {
    stop(message, call. = FALSE)
  }
}

same <- function(actual, expected, message) {
  if (!identical(actual, expected)) {
    stop(message, call. = FALSE)
  }
}

game <- new_game(width = 12L, height = 10L, seed = 1L)
same(game$width, 12L, "保存棋盘宽度")
same(game$height, 10L, "保存棋盘高度")
same(nrow(game$snake), 3L, "初始蛇长度为 3")
check(!game$started, "启动画面阶段游戏尚未开始")
check(!game$over, "新游戏没有结束")

game <- set_next_direction(game, "w")
same(game$next_direction, "up", "W 可以转向上方")
check(game$started, "第一次有效按键会开始游戏")

manual <- list(
  width = 12L,
  height = 10L,
  snake = matrix(c(5L, 5L, 4L, 5L, 3L, 5L), ncol = 2L, byrow = TRUE),
  direction = "right",
  next_direction = "right",
  food = matrix(c(9L, 9L), ncol = 2L),
  score = 0L,
  best_score = 0L,
  started = TRUE,
  paused = FALSE,
  over = FALSE,
  note = ""
)

moved <- tick_game(manual)
same(moved$snake, matrix(c(6L, 5L, 5L, 5L, 4L, 5L), ncol = 2L, byrow = TRUE),
     "普通移动会前进一步并丢掉尾巴")
same(moved$score, 0L, "没吃到食物时分数不变")

manual$food <- matrix(c(6L, 5L), ncol = 2L)
grown <- tick_game(manual, seed = 2L)
same(nrow(grown$snake), 4L, "吃到食物后蛇会增长")
same(grown$score, 1L, "吃到食物后加分")

wall <- manual
wall$snake <- matrix(c(12L, 5L, 11L, 5L, 10L, 5L), ncol = 2L, byrow = TRUE)
dead <- tick_game(wall)
check(dead$over, "撞墙会结束游戏")

self <- manual
self$snake <- matrix(
  c(5L, 5L, 5L, 6L, 4L, 6L, 4L, 5L, 3L, 5L),
  ncol = 2L,
  byrow = TRUE
)
self$direction <- "left"
self$next_direction <- "left"
self_dead <- tick_game(self)
check(self_dead$over, "撞到自己会结束游戏")

cat("All tests passed\n")
