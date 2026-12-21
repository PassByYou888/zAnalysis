# _326_UIKitchen · UI Kitchen

**套件**：`Render_Demo`　**平台**：Lazarus / FMX　**编号**：326　**类型**：FMX

![_326_UIKitchen — UI Kitchen](screenshot.jpg)

A single page exercising the ZUI control set: APPLY/RESET buttons, a live-update toggle, a text field with caret, selection and clipboard, a radio group, a slider with progress bar, a scrollable list, a drop-down menu and a status line.

- 源码入口：`_326_UIKitchen.lpr`
- 套件索引：[Render_Demo 总索引](../README.md)

本图由 Lazarus 可执行程序以 `--shot` 实机捕获。

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_326_UIKitchen.lpi`（先运行一次上述脚本生成或矫正）。
