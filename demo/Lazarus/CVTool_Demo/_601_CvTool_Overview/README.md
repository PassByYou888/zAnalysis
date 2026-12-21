# _601_CvTool_Overview · CVTOOL capability board

**套件**：`CVTool_Demo`　**平台**：Lazarus / FMX　**编号**：601　**类型**：FMX

![_601_CvTool_Overview — CVTOOL capability board](screenshot.jpg)

Five algorithm families in one page, plus the inventory of the ported library.

- 源码入口：`_601_CvTool_Overview.lpr`
- 套件索引：[CVTool_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\CVTool_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_601_CvTool_Overview.lpi`（先运行一次上述脚本生成或矫正）。
