# _285_Chart_Dashboard · Eleven small multiples

**套件**：`Chart_Demo`　**平台**：Delphi / FMX　**编号**：285　**类型**：FMX

![_285_Chart_Dashboard — Eleven small multiples](screenshot.jpg)

`_285_Chart_Dashboard` is a flat-type sampler: eleven real `TChart` instances on one 4 x 3 grid, one for each flat chart type. The twelfth cell is a small readme plate, not an empty panel. The four solid `*3d` types live in demo 289.

- 源码入口：`_285_Chart_Dashboard.dpr`
- 套件索引：[Chart_Demo 总索引](../README.md)
- 详细笔记：[NOTES.md](NOTES.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Chart_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_285_Chart_Dashboard.dproj`（先运行一次上述脚本生成或矫正）。
