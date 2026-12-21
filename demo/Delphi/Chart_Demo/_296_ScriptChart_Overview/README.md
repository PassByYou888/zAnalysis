# _296_ScriptChart_Overview · ScriptChart overview

**套件**：`Chart_Demo`　**平台**：Delphi / FMX　**编号**：296　**类型**：FMX

![_296_ScriptChart_Overview — ScriptChart overview](screenshot.jpg)

One window that demonstrates the whole `Z.DrawEngine.ScriptChart` family: a flow script becomes a node and edge diagram through `TScriptChart`, and a chart document becomes a real chart through `TScriptChartDoc`, which drives the `Z.DrawEngine.Chart*.pas` layer (facade, every registered series type, axes, legend, reference lines, annotations, CSV data).

- 源码入口：`_296_ScriptChart_Overview.dpr`
- 套件索引：[Chart_Demo 总索引](../README.md)
- 详细笔记：[NOTES.md](NOTES.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Chart_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_296_ScriptChart_Overview.dproj`（先运行一次上述脚本生成或矫正）。
