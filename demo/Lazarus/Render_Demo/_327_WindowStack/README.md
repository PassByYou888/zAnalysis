# _327_WindowStack · Window Stack

**套件**：`Render_Demo`　**平台**：Lazarus / FMX　**编号**：327　**类型**：FMX

![_327_WindowStack — Window Stack](screenshot.jpg)

Window management: draggable title bars that bring a window to the front, corner-grip resizing with a minimum size, close boxes, cascaded NEW WINDOW frames, and a modal stack that refuses clicks behind it until dismissed.

- 源码入口：`_327_WindowStack.lpr`
- 套件索引：[Render_Demo 总索引](../README.md)

本图由 Lazarus 可执行程序以 `--shot` 实机捕获。

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_327_WindowStack.lpi`（先运行一次上述脚本生成或矫正）。
