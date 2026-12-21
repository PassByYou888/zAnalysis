# _330_MenuLab · Menu Lab

**套件**：`Render_Demo`　**平台**：Lazarus / FMX　**编号**：330　**类型**：FMX

![_330_MenuLab — Menu Lab](screenshot.jpg)

Menu bar, context menu, submenu and hint bubble: FILE/EDIT/VIEW menus with keyboard navigation, ticked and shortcut items, a BENCHMARKS submenu, a right-click context menu above the modal stack, and a timed hover hint.

- 源码入口：`_330_MenuLab.lpr`
- 套件索引：[Render_Demo 总索引](../README.md)

本图由 Lazarus 可执行程序以 `--shot` 实机捕获。

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_330_MenuLab.lpi`（先运行一次上述脚本生成或矫正）。
