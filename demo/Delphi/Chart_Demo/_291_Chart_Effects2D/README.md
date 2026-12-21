# _291_Chart_Effects2D · 2D effect gallery

**套件**：`Chart_Demo`　**平台**：Delphi / FMX　**编号**：291　**类型**：FMX

![_291_Chart_Effects2D — 2D effect gallery](screenshot.jpg)

`_291_Chart_Effects2D` is the runnable demo for the six 2D effect series in `Z.DrawEngine.Chart.Effects2D.pas`. These charts stay on the normal X/Y axes; the effect comes from the mark and its direct labels, not from a projection. All six are registered types and follow the shared theme palette.

- 源码入口：`_291_Chart_Effects2D.dpr`
- 套件索引：[Chart_Demo 总索引](../README.md)
- 详细笔记：[NOTES.md](NOTES.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Chart_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_291_Chart_Effects2D.dproj`（先运行一次上述脚本生成或矫正）。
