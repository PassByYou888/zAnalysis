# _297_ShadowWallLab · Alpha Shadow Wall

**套件**：`Render_Demo`　**平台**：Delphi / FMX　**编号**：297　**类型**：FMX

![_297_ShadowWallLab — Alpha Shadow Wall](screenshot.jpg)

Stress case for TDETexture_FMX shadow casting: a wall of large photo cards with soft alpha silhouettes, every card shadowed through BeginCaptureShadow / EndCaptureShadow, with submit, flush, peak, fill and blur-cache timings on screen.

- 源码入口：`_297_ShadowWallLab.dpr`
- 套件索引：[Render_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_297_ShadowWallLab.dproj`（先运行一次上述脚本生成或矫正）。
