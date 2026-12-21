# _289_Chart_Solid3D · Solid 3D gallery

**套件**：`Chart_Demo`　**平台**：Delphi / FMX　**编号**：289　**类型**：FMX

![_289_Chart_Solid3D — Solid 3D gallery](screenshot.jpg)

`_289_Chart_Solid3D` is the runnable demo for the axonometric solid decorators in `Z.DrawEngine.Chart.Solid3D.pas`. The engine has no 3D camera: each series draws a front face plus a displaced top face, a side wall and, where it helps, a contact shadow. Data coordinates and axis ranges are the flat ones.

- 源码入口：`_289_Chart_Solid3D.dpr`
- 套件索引：[Chart_Demo 总索引](../README.md)
- 详细笔记：[NOTES.md](NOTES.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Chart_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_289_Chart_Solid3D.dproj`（先运行一次上述脚本生成或矫正）。
