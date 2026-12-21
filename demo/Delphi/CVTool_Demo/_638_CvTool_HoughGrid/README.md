# _638_CvTool_HoughGrid · Hough accumulator resolution

**套件**：`CVTool_Demo`　**平台**：Delphi / FMX　**编号**：638　**类型**：FMX

![_638_CvTool_HoughGrid — Hough accumulator resolution](screenshot.jpg)

The theta step is in radians, so a one degree step is Pi/180. Each card moves one knob and measures it against three lines whose polar normal is known before the call runs.

- 源码入口：`_638_CvTool_HoughGrid.dpr`
- 套件索引：[CVTool_Demo 总索引](../README.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\CVTool_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_638_CvTool_HoughGrid.dproj`（先运行一次上述脚本生成或矫正）。
