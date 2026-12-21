# _609_CvTool_Matching · ORB and BRISK matching

**套件**：`CVTool_Demo`　**平台**：Delphi / FMX　**编号**：609　**类型**：FMX

![_609_CvTool_Matching — ORB and BRISK matching](screenshot.jpg)

A rotated copy of one plate, matched by ORB with and without cross check, then by BRISK.

- 源码入口：`_609_CvTool_Matching.dpr`
- 套件索引：[CVTool_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\CVTool_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_609_CvTool_Matching.dproj`（先运行一次上述脚本生成或矫正）。
