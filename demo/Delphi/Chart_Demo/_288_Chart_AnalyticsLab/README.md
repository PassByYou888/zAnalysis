# _288_Chart_AnalyticsLab · Analytics workbench

**套件**：`Chart_Demo`　**平台**：Delphi / FMX　**编号**：288　**类型**：FMX

![_288_Chart_AnalyticsLab — Analytics workbench](screenshot.jpg)

`_288_Chart_AnalyticsLab` combines business analytics patterns: a revenue plan comparison, cohort retention, channel mix and latency percentiles.

- 源码入口：`_288_Chart_AnalyticsLab.dpr`
- 套件索引：[Chart_Demo 总索引](../README.md)
- 详细笔记：[NOTES.md](NOTES.md)

## 编译与运行

本目录的工程文件由 PascalMake（`pmmake`）脚本统一生成与矫正，全部使用相对路径：

```
pmmake demo\Delphi\Chart_Demo\pmmake.pms --build --mode=Release
```

也可以直接打开本目录的 `_288_Chart_AnalyticsLab.dproj`（先运行一次上述脚本生成或矫正）。
