# 贪吃蛇启动入口。
# 使用方法：
#   Rscript --vanilla snake.R
# 或在 R GUI 中：
#   source("snake.R")

source("R/state.R", encoding = "UTF-8")
source("R/assets.R", encoding = "UTF-8")
source("R/draw.R", encoding = "UTF-8")
source("R/ui_tk.R", encoding = "UTF-8")

play_snake <- function(width = 26L, height = 18L, delay = 0.16, seed = NULL) {
  start_snake(width = width, height = height, delay = delay, seed = seed)
}

if (sys.nframe() == 0L) {
  play_snake()
}
