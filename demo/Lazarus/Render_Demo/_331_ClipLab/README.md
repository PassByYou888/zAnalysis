# _331_ClipLab · Clip Lab

**套件**：`Render_Demo`　**平台**：Lazarus / FMX　**编号**：331　**类型**：FMX

![_331_ClipLab — Clip Lab](screenshot.jpg)

The host clip stack: two identical panes of artwork, only the right one drawn inside PushClip, four sliders moving the clip rectangle, MATCH LEFT / SHRINK / EXPAND controls, and F1/F2 switching software and GL rasterizers.

- 源码入口：`_331_ClipLab.lpr`
- 套件索引：[Render_Demo 总索引](../README.md)

本图由 Lazarus 可执行程序以 `--shot` 实机捕获。

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_331_ClipLab.lpi`（先运行一次上述脚本生成或矫正）。
