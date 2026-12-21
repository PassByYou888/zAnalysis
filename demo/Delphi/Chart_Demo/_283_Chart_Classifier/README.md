# _283_Chart_Classifier · Classifier evidence

**套件**：`Chart_Demo`　**平台**：Delphi / FMX　**编号**：283　**类型**：FMX

![_283_Chart_Classifier — Classifier evidence](screenshot.jpg)

`_283_Chart_Classifier` presents one model report three ways: ranking quality as an ROC curve, errors as a confusion-matrix heatmap, and per-class precision, recall and F1 as grouped bars.

- 源码入口：`_283_Chart_Classifier.dpr`
- 套件索引：[Chart_Demo 总索引](../README.md)
- 详细笔记：[NOTES.md](NOTES.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Chart_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_283_Chart_Classifier.dproj`（先运行一次上述脚本生成或矫正）。
