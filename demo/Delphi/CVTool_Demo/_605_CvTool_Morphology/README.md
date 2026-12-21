# _605_CvTool_Morphology · Morphology operators

**套件**：`CVTool_Demo`　**平台**：Delphi / FMX　**编号**：605　**类型**：FMX

![_605_CvTool_Morphology — Morphology operators](screenshot.jpg)

Erode, dilate, open, close and gradient on a known shapes plate, then tophat and blackhat on two grey plates.

- 源码入口：`_605_CvTool_Morphology.dpr`
- 套件索引：[CVTool_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\CVTool_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_605_CvTool_Morphology.dproj`（先运行一次上述脚本生成或矫正）。
