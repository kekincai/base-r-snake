# 游戏规则与状态管理。
# 这个文件不依赖图形界面，所有函数都可以在命令行测试。

# 创建一个单格坐标矩阵，统一用整数存储，避免 R 自动转成 double 后比较麻烦。
make_cell <- function(x, y) {
  matrix(as.integer(c(x, y)), ncol = 2L)
}

# 把方向转换为坐标增量。棋盘坐标以左下角为 (1, 1)，向上 y 增加。
direction_delta <- function(direction) {
  switch(
    direction,
    up = c(0L, 1L),
    down = c(0L, -1L),
    left = c(-1L, 0L),
    right = c(1L, 0L),
    stop("未知方向：", direction, call. = FALSE)
  )
}

# 返回相反方向，用来禁止蛇 180 度掉头撞进身体。
opposite_direction <- function(direction) {
  switch(
    direction,
    up = "down",
    down = "up",
    left = "right",
    right = "left",
    stop("未知方向：", direction, call. = FALSE)
  )
}

# 在空格子里随机生成食物；seed 只用于测试，不污染外部随机数状态。
place_food <- function(width, height, snake, seed = NULL) {
  if (!is.null(seed)) {
    old_seed <- if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    } else {
      NULL
    }
    on.exit({
      if (is.null(old_seed)) {
        if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
          rm(".Random.seed", envir = .GlobalEnv)
        }
      } else {
        assign(".Random.seed", old_seed, envir = .GlobalEnv)
      }
    }, add = TRUE)
    set.seed(seed)
  }

  board <- expand.grid(x = seq_len(width), y = seq_len(height))
  occupied <- paste(snake[, 1L], snake[, 2L], sep = ":")
  free <- board[!paste(board$x, board$y, sep = ":") %in% occupied, , drop = FALSE]

  if (nrow(free) == 0L) {
    return(NULL)
  }

  picked <- free[sample.int(nrow(free), 1L), , drop = FALSE]
  make_cell(picked$x, picked$y)
}

# 创建一局新游戏。默认尺寸接近经典手机贪吃蛇，但留出足够空间展示细节。
new_game <- function(width = 26L, height = 18L, seed = NULL) {
  width <- as.integer(width)
  height <- as.integer(height)

  if (width < 10L || height < 10L) {
    stop("棋盘宽高至少都要为 10。", call. = FALSE)
  }

  start_x <- as.integer(width %/% 2L)
  start_y <- as.integer(height %/% 2L)
  snake <- matrix(
    c(start_x, start_y, start_x - 1L, start_y, start_x - 2L, start_y),
    ncol = 2L,
    byrow = TRUE
  )
  storage.mode(snake) <- "integer"

  list(
    width = width,
    height = height,
    snake = snake,
    direction = "right",
    next_direction = "right",
    food = place_food(width, height, snake, seed),
    score = 0L,
    best_score = 0L,
    started = FALSE,
    paused = FALSE,
    over = FALSE,
    note = "按空格或方向键开始"
  )
}

# 接收键盘输入并更新“下一步方向”。真正移动时再消费它，避免一帧内多次掉头。
set_next_direction <- function(game, key) {
  key_map <- c(
    w = "up", up = "up",
    a = "left", left = "left",
    s = "down", down = "down",
    d = "right", right = "right"
  )
  key <- key_map[[tolower(key)]]

  if (is.null(key)) {
    return(game)
  }

  if (key != opposite_direction(game$direction)) {
    game$next_direction <- key
  }
  game$started <- TRUE
  game$paused <- FALSE
  game$note <- ""
  game
}

# 重开时保留最高分。
restart_game <- function(game, seed = NULL) {
  best <- max(as.integer(game$best_score), as.integer(game$score))
  fresh <- new_game(game$width, game$height, seed)
  fresh$best_score <- best
  fresh
}

# 推进一帧：移动、吃食物、判定撞墙或撞自己。
tick_game <- function(game, seed = NULL) {
  if (!isTRUE(game$started) || isTRUE(game$paused) || isTRUE(game$over)) {
    return(game)
  }

  game$direction <- game$next_direction
  delta <- direction_delta(game$direction)
  head <- make_cell(game$snake[1L, 1L] + delta[1L], game$snake[1L, 2L] + delta[2L])

  hits_wall <- head[1L, 1L] < 1L ||
    head[1L, 1L] > game$width ||
    head[1L, 2L] < 1L ||
    head[1L, 2L] > game$height

  if (hits_wall) {
    game$over <- TRUE
    game$note <- "撞到墙了，按 R 重开"
    game$best_score <- max(game$best_score, game$score)
    return(game)
  }

  ate_food <- identical(as.integer(head), as.integer(game$food))
  body_to_check <- if (ate_food) {
    game$snake
  } else {
    game$snake[-nrow(game$snake), , drop = FALSE]
  }
  hits_self <- any(body_to_check[, 1L] == head[1L, 1L] &
                     body_to_check[, 2L] == head[1L, 2L])

  if (hits_self) {
    game$over <- TRUE
    game$note <- "咬到自己了，按 R 重开"
    game$best_score <- max(game$best_score, game$score)
    return(game)
  }

  game$snake <- rbind(head, game$snake)

  if (ate_food) {
    game$score <- as.integer(game$score + 1L)
    game$best_score <- max(game$best_score, game$score)
    game$food <- place_food(game$width, game$height, game$snake, seed)
    if (is.null(game$food)) {
      game$over <- TRUE
      game$note <- "你填满了棋盘，胜利！按 R 重开"
    }
  } else {
    game$snake <- game$snake[-nrow(game$snake), , drop = FALSE]
  }

  storage.mode(game$snake) <- "integer"
  game
}
