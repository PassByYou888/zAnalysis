# _332_ItemList · Item List

**套件**：`Render_Demo`　**平台**：Lazarus / FMX　**编号**：332　**类型**：FMX

![_332_ItemList — Item List](screenshot.jpg)

A game-style listbox with a picture control beside it: rich rows with icon, label and right-hand detail column, multi-selection with Ctrl and Shift, an empty state, and TUIImage / TUIImageCache showing the selected row.

- 源码入口：`_332_ItemList.lpr`
- 套件索引：[Render_Demo 总索引](../README.md)

本图由 Lazarus 可执行程序以 `--shot` 实机捕获。

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_332_ItemList.lpi`（先运行一次上述脚本生成或矫正）。
