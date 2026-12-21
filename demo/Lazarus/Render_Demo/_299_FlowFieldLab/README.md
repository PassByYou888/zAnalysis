# _299_FlowFieldLab · CURL FLOW FIELD

**套件**：`Render_Demo`　**平台**：Lazarus / FMX　**编号**：299　**类型**：FMX

![_299_FlowFieldLab — CURL FLOW FIELD](screenshot.jpg)

fbm value noise -> angle field -> euler advection per frame -> five point trail

- 源码入口：`_299_FlowFieldLab.lpr`
- 套件索引：[Render_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\Render_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_299_FlowFieldLab.lpi`（先运行一次上述脚本生成或矫正）。
