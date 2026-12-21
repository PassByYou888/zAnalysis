# Chart_Demo — Delphi 示例套件

Z.DrawEngine.Chart.* 图表族演示：2D/3D 图表、趋势与分布、金融与仪表板、主题、压力测试、数据分析与 ScriptChart。

本套件在当前平台共收录 17 台 demo，每台都有独立的 `README.md` 与 `screenshot.jpg`；上层的 [demo/README.md](../../README.md) 汇总全部 7 套，仓库根目录的 [README.md](../../../README.md) 底部铺开了全部截图。

## 生成工程与编译

本套件用 PascalMake 脚本 `pmmake.pms` 维护全部 `.dpr/.dproj` 或 `.lpr/.lpi` 工程文件，单元路径全部相对化，不依赖机器上的全局库路径。在本目录执行：

```
pmmake pmmake.pms --build --mode=Release
```

脚本会枚举 `_*\*.dpr`，对缺失工程生成、对已有工程按脚本矫正；可执行文件输出到套件下的 `Binary/`，中间文件输出到 `Temp/lib/`（均不入库）。

## 示例索引

### 280 · Overview

`_280_Chart_Overview` — `_280_Chart_Overview` is the entry point of the suite. Four representative cards share one `TChart` facade and the header prints the registered-type inventory, so a reader sees the whole library before opening the other sixteen pages.

[查看说明与截图](_280_Chart_Overview/README.md)

### 281 · Trends, gaps and stacking

`_281_Chart_Trends` — `_281_Chart_Trends` concentrates on the series behaviour that changes the shape of a trend: a missing sample, smooth versus step curves, stacked bands and dense donut labels.

[查看说明与截图](_281_Chart_Trends/README.md)

### 282 · Distribution and uncertainty

`_282_Chart_Distribution` — `_282_Chart_Distribution` covers the statistical renderers: a histogram, a four-group box plot, an estimator with two-dimensional error bars and a numeric scatter with two clusters.

[查看说明与截图](_282_Chart_Distribution/README.md)

### 283 · Classifier evidence

`_283_Chart_Classifier` — `_283_Chart_Classifier` presents one model report three ways: ranking quality as an ROC curve, errors as a confusion-matrix heatmap, and per-class precision, recall and F1 as grouped bars.

[查看说明与截图](_283_Chart_Classifier/README.md)

### 284 · Financial views

`_284_Chart_Financial` — `_284_Chart_Financial` shows market-style series on category axes: OHLC candles with a moving average, stacked traded volume, an equity band around an explicit base and a negative drawdown area.

[查看说明与截图](_284_Chart_Financial/README.md)

### 285 · Eleven small multiples

`_285_Chart_Dashboard` — `_285_Chart_Dashboard` is a flat-type sampler: eleven real `TChart` instances on one 4 x 3 grid, one for each flat chart type. The twelfth cell is a small readme plate, not an empty panel. The four solid `*3d` types live in demo 289.

[查看说明与截图](_285_Chart_Dashboard/README.md)

### 286 · Chart theme laboratory

`_286_Chart_ThemeLab` — `_286_Chart_ThemeLab` is the visual proof page for the thirty-theme registry. It paints three charts and one audit panel, and all four react to the live theme.

[查看说明与截图](_286_Chart_ThemeLab/README.md)

### 287 · Dense data stress lab

`_287_Chart_StressLab` — `_287_Chart_StressLab` puts four large synthetic datasets through the same chart facade and reports the measured render time in the footer.

[查看说明与截图](_287_Chart_StressLab/README.md)

### 288 · Analytics workbench

`_288_Chart_AnalyticsLab` — `_288_Chart_AnalyticsLab` combines business analytics patterns: a revenue plan comparison, cohort retention, channel mix and latency percentiles.

[查看说明与截图](_288_Chart_AnalyticsLab/README.md)

### 289 · Solid 3D gallery

`_289_Chart_Solid3D` — `_289_Chart_Solid3D` is the runnable demo for the axonometric solid decorators in `Z.DrawEngine.Chart.Solid3D.pas`. The engine has no 3D camera: each series draws a front face plus a displaced top face, a side wall and, where it helps, a contact shadow. Data coordinates and axis ranges are the flat ones.

[查看说明与截图](_289_Chart_Solid3D/README.md)

### 290 · Depth 3D gallery

`_290_Chart_Depth3D` — `_290_Chart_Depth3D` is the runnable demo for the depth projectors in `Z.DrawEngine.Chart.Depth3D.pas`. Unlike the solid decorators in 289, these charts use Z as a real data dimension: the value column is displaced up-right and the flat X/Y plane is compressed into the remaining plot rectangle, so one card shows X, Y and Z without a camera or a second chart.

[查看说明与截图](_290_Chart_Depth3D/README.md)

### 291 · 2D effect gallery

`_291_Chart_Effects2D` — `_291_Chart_Effects2D` is the runnable demo for the six 2D effect series in `Z.DrawEngine.Chart.Effects2D.pas`. These charts stay on the normal X/Y axes; the effect comes from the mark and its direct labels, not from a projection. All six are registered types and follow the shared theme palette.

[查看说明与截图](_291_Chart_Effects2D/README.md)

### 292 · 3D effect gallery

`_292_Chart_Effects3D` — `_292_Chart_Effects3D` is the runnable demo for the four depth-effect series in `Z.DrawEngine.Chart.Effects3D.pas`. They reuse the oblique Z projection from 290 but change the mark: a wire lattice, quantized terraces, filled density ridges and an extruded gauge. X and Y stay measurable on the normal axes, except for the gauge, which deliberately has no Cartesian frame.

[查看说明与截图](_292_Chart_Effects3D/README.md)

### 293 · 2D effect gallery II

`_293_Chart_Effects2D_More` — `_293_Chart_Effects2D_More` demonstrates four additional flat effects from `Z.DrawEngine.Chart.Effects2D.More.pas`: a violin distribution, weighted Sankey ribbons, a radial sunburst hierarchy and a proportional conversion funnel.

[查看说明与截图](_293_Chart_Effects2D_More/README.md)

### 294 · 2D effect gallery III

`_294_Chart_Effects2D_Flow` — `_294_Chart_Effects2D_Flow` demonstrates four analytic flat layouts: rank changes, non-overlapping samples, hexagonal density bins and multi-axis profiles.

[查看说明与截图](_294_Chart_Effects2D_Flow/README.md)

### 295 · 3D effect gallery II

`_295_Chart_Effects3D_More` — `_295_Chart_Effects3D_More` adds four depth effects from `Z.DrawEngine.Chart.Solid3D.pas` and `Z.DrawEngine.Chart.Disc3D.pas`: solid matrix voxels, filled waterfall curtains, an extruded donut and trapezoid funnel stages with side walls.

[查看说明与截图](_295_Chart_Effects3D_More/README.md)

### 296 · ScriptChart overview

`_296_ScriptChart_Overview` — One window that demonstrates the whole `Z.DrawEngine.ScriptChart` family: a flow script becomes a node and edge diagram through `TScriptChart`, and a chart document becomes a real chart through `TScriptChartDoc`, which drives the `Z.DrawEngine.Chart*.pas` layer (facade, every registered series type, axes, legend, reference lines, annotations, CSV data).

[查看说明与截图](_296_ScriptChart_Overview/README.md)
