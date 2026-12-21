# _615_CvTool_MserBlobHog · MSER, blobs and HOG

**套件**：`CVTool_Demo`　**平台**：Delphi / FMX　**编号**：615　**类型**：FMX

![_615_CvTool_MserBlobHog — MSER, blobs and HOG](screenshot.jpg)

Region detectors drawn back onto their input with the ellipse geometry the unit reports, three blob selections on one image, and the raw HOG descriptor as a strip.

- 源码入口：`_615_CvTool_MserBlobHog.dpr`
- 套件索引：[CVTool_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\CVTool_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_615_CvTool_MserBlobHog.dproj`（先运行一次上述脚本生成或矫正）。
