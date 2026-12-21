# _611_CvTool_Hough · Hough circles

**套件**：`CVTool_Demo`　**平台**：Lazarus / FMX　**编号**：611　**类型**：FMX

![_611_CvTool_Hough — Hough circles](screenshot.jpg)

HOUGH_GRADIENT over an accumulator sweep, scored against the four circles the plate was drawn with.

- 源码入口：`_611_CvTool_Hough.lpr`
- 套件索引：[CVTool_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\CVTool_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_611_CvTool_Hough.lpi`（先运行一次上述脚本生成或矫正）。
