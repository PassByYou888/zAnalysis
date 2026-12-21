# _336_AutoSize · Auto Size

**套件**：`Render_Demo`　**平台**：Lazarus / FMX　**编号**：336　**类型**：FMX

![_336_AutoSize — Auto Size](screenshot.jpg)

A frame that measures itself and captions that end in an ellipsis: TUIWindow.AutoSize takes the union of its content within AutoFitMinWidth/MinHeight/MaxWidth/MaxHeight, and every control fits its own text.

- 源码入口：`_336_AutoSize.lpr`
- 套件索引：[Render_Demo 总索引](../README.md)

本图由 Lazarus 可执行程序以 `--shot` 实机捕获。

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_336_AutoSize.lpi`（先运行一次上述脚本生成或矫正）。
