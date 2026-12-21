# _292_Chart_Effects3D · 3D effect gallery

**套件**：`Chart_Demo`　**平台**：Delphi / FMX　**编号**：292　**类型**：FMX

![_292_Chart_Effects3D — 3D effect gallery](screenshot.jpg)

`_292_Chart_Effects3D` is the runnable demo for the four depth-effect series in `Z.DrawEngine.Chart.Effects3D.pas`. They reuse the oblique Z projection from 290 but change the mark: a wire lattice, quantized terraces, filled density ridges and an extruded gauge. X and Y stay measurable on the normal axes, except for the gauge, which deliberately has no Cartesian frame.

- 源码入口：`_292_Chart_Effects3D.dpr`
- 套件索引：[Chart_Demo 总索引](../README.md)
- 详细笔记：[NOTES.md](NOTES.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Chart_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_292_Chart_Effects3D.dproj`（先运行一次上述脚本生成或矫正）。
