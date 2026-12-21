# _610_CvTool_SiftSurf · SIFT and SURF

**套件**：`CVTool_Demo`　**平台**：Lazarus / FMX　**编号**：610　**类型**：FMX

![_610_CvTool_SiftSurf — SIFT and SURF](screenshot.jpg)

Scale space keypoints on a rotated copy, SIFT with the Lowe ratio test, SURF with the descriptor matcher.

- 源码入口：`_610_CvTool_SiftSurf.lpr`
- 套件索引：[CVTool_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Lazarus\CVTool_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_610_CvTool_SiftSurf.lpi`（先运行一次上述脚本生成或矫正）。
