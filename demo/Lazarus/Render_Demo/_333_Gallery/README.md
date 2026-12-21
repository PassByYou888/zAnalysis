# _333_Gallery · Gallery

**套件**：`Render_Demo`　**平台**：Lazarus / FMX　**编号**：333　**类型**：FMX

![_333_Gallery — Gallery](screenshot.jpg)

The picture control on its own: TUIImage in Fit, Fill, Stretch and Tile modes, clickable thumbnails with hover ring and OnClick, a shared TUIImageCache decoding each file once, PREV/NEXT, fit combo and alpha slider.

- 源码入口：`_333_Gallery.lpr`
- 套件索引：[Render_Demo 总索引](../README.md)

本图由 Lazarus 可执行程序以 `--shot` 实机捕获。

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_333_Gallery.lpi`（先运行一次上述脚本生成或矫正）。
