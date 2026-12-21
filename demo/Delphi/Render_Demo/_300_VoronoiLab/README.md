# _300_VoronoiLab · VORONOI FRACTURE

**套件**：`Render_Demo`　**平台**：Delphi / FMX　**编号**：300　**类型**：FMX

![_300_VoronoiLab — VORONOI FRACTURE](screenshot.jpg)

scattered sites -> per site rectangle clipped by every bisector (Sutherland-Hodg

- 源码入口：`_300_VoronoiLab.dpr`
- 套件索引：[Render_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_300_VoronoiLab.dproj`（先运行一次上述脚本生成或矫正）。
