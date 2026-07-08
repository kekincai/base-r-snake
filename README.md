# Snake in base R

一个只使用 base R 与 R 自带 `tcltk` 的实时贪吃蛇小游戏。

## 运行

```sh
Rscript --vanilla snake.R
```

macOS 如果无法打开窗口，请先安装并启动 XQuartz，然后运行：

```sh
DISPLAY=:0 Rscript --vanilla snake.R
```

## 操作

- `W/A/S/D` 或方向键：开始游戏并转向
- `Space` / `Enter`：从启动画面开始
- `P`：暂停 / 继续
- `R`：重新开始
- `Q`：退出

## 结构

- `snake.R`：启动入口
- `R/state.R`：游戏规则、移动、碰撞、计分
- `R/assets.R`：用 base R 的 Tcl/Tk canvas 画蛇、苹果等素材
- `R/draw.R`：启动画面、棋盘、HUD 和游戏画面
- `R/ui_tk.R`：实时窗口、键盘绑定和定时器
- `tests/test_state.R`：核心规则测试

## 测试

```sh
Rscript --vanilla tests/test_state.R
```
