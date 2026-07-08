# Snake

![R](https://img.shields.io/badge/R-base%20only-276DC3)
![No third-party packages](https://img.shields.io/badge/packages-none-111111)
![License: MIT](https://img.shields.io/badge/license-MIT-fcee09)

一个只使用 base R 与 R 自带 `tcltk` 的实时贪吃蛇小游戏。规则逻辑、绘图和窗口控制分开实现，画面走像素风与 Cyberpunk 2077 风格的黄黑战棋 UI。

![启动画面](docs/start.png)

![游玩画面](docs/gameplay.png)

## 运行

```sh
Rscript --vanilla snake.R
```

macOS 如果无法打开窗口，请先安装并启动 XQuartz，然后运行：

```sh
DISPLAY=:0 Rscript --vanilla snake.R
```

如果刚安装完 XQuartz 后仍然无法打开窗口，重新登录 macOS 或重启终端后再试。

## 玩法

蛇会自动按固定节奏前进。你只需要控制转向，吃到苹果会增长并加分，撞墙或撞到自己则游戏结束。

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

核心规则不依赖图形窗口，因此可以直接用 `Rscript` 测试。窗口层只负责绘图、键盘事件和定时器。

## 测试

```sh
Rscript --vanilla tests/test_state.R
```

期望输出：

```text
All tests passed
```

## 约束

- 不使用 CRAN 或任何第三方 R 包
- 不读取外部素材文件
- 游戏图形全部由 R 自带 `tcltk` canvas 绘制
