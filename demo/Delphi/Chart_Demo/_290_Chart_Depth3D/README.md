# _290_Chart_Depth3D · Depth 3D gallery

**套件**：`Chart_Demo`　**平台**：Delphi / FMX　**编号**：290　**类型**：FMX

![_290_Chart_Depth3D — Depth 3D gallery](screenshot.jpg)

`_290_Chart_Depth3D` is the runnable demo for the depth projectors in `Z.DrawEngine.Chart.Depth3D.pas`. Unlike the solid decorators in 289, these charts use Z as a real data dimension: the value column is displaced up-right and the flat X/Y plane is compressed into the remaining plot rectangle, so one card shows X, Y and Z without a camera or a second chart.

- 源码入口：`_290_Chart_Depth3D.dpr`
- 套件索引：[Chart_Demo 总索引](../README.md)
- 详细笔记：[NOTES.md](NOTES.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Chart_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_290_Chart_Depth3D.dproj`（先运行一次上述脚本生成或矫正）。
