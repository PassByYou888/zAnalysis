# _616_CvTool_Pipeline · One pipeline, end to end

**套件**：`CVTool_Demo`　**平台**：Lazarus / FMX　**编号**：616　**类型**：FMX

![_616_CvTool_Pipeline — One pipeline, end to end](screenshot.jpg)

Grey, Otsu, an open that has to be rejected, a close that is kept, connected components, a text line grouping built from those boxes, Canny checked against the same boxes, and the measured cost of every stage.

- 源码入口：`_616_CvTool_Pipeline.lpr`
- 套件索引：[CVTool_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\CVTool_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_616_CvTool_Pipeline.lpi`（先运行一次上述脚本生成或矫正）。
