# _604_CvTool_Edges · Edge operators

**套件**：`CVTool_Demo`　**平台**：Lazarus / FMX　**编号**：604　**类型**：FMX

![_604_CvTool_Edges — Edge operators](screenshot.jpg)

Sobel on both axes, the combined magnitude, then Canny over two threshold pairs and a Scharr variant.

- 源码入口：`_604_CvTool_Edges.lpr`
- 套件索引：[CVTool_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\CVTool_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_604_CvTool_Edges.lpi`（先运行一次上述脚本生成或矫正）。
