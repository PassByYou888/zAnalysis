# _295_Chart_Effects3D_More · 3D effect gallery II

**套件**：`Chart_Demo`　**平台**：Delphi / FMX　**编号**：295　**类型**：FMX

![_295_Chart_Effects3D_More — 3D effect gallery II](screenshot.jpg)

`_295_Chart_Effects3D_More` adds four depth effects from `Z.DrawEngine.Chart.Solid3D.pas` and `Z.DrawEngine.Chart.Disc3D.pas`: solid matrix voxels, filled waterfall curtains, an extruded donut and trapezoid funnel stages with side walls.

- 源码入口：`_295_Chart_Effects3D_More.dpr`
- 套件索引：[Chart_Demo 总索引](../README.md)
- 详细笔记：[NOTES.md](NOTES.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Chart_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_295_Chart_Effects3D_More.dproj`（先运行一次上述脚本生成或矫正）。
