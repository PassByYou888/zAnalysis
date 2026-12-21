# _639_CvTool_CannyParams · Canny: aperture, hysteresis, L1 or L2

**套件**：`CVTool_Demo`　**平台**：Delphi / FMX　**编号**：639　**类型**：FMX

![_639_CvTool_CannyParams — Canny: aperture, hysteresis, L1 or L2](screenshot.jpg)

The Sobel aperture decides how much noise the gradient sees, the threshold pair decides how much of the chain survives, and L2 changes the measure the ratio is applied to. Each card runs on the same plate.

- 源码入口：`_639_CvTool_CannyParams.dpr`
- 套件索引：[CVTool_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\CVTool_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_639_CvTool_CannyParams.dproj`（先运行一次上述脚本生成或矫正）。
