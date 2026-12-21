# Chart_Demo — Lazarus 示例套件

Z.DrawEngine.Chart.* 图表族演示：2D/3D 图表、趋势与分布、金融与仪表板、主题、压力测试、数据分析与 ScriptChart。

本套件在当前平台共收录 18 台 demo，每台都有独立的 `README.md` 与 `screenshot.jpg`；上层的 [demo/README.md](../../README.md) 汇总全部 7 套，仓库根目录的 [README.md](../../../README.md) 底部铺开了全部截图。

## 生成工程与编译

本套件用 PascalMake 脚本 `pmmake.pms` 维护全部 `.dpr/.dproj` 或 `.lpr/.lpi` 工程文件，单元路径全部相对化，不依赖机器上的全局库路径。在本目录执行：

```
pmmake pmmake.pms --build --mode=Release
```

脚本会枚举 `_*\*.lpr`，对缺失工程生成、对已有工程按脚本矫正；可执行文件输出到套件下的 `Binary/`，中间文件输出到 `Temp/lib/`（均不入库）。

## 示例索引

### 280 · Chart Capability Overview

`_280_Chart_Overview` — One TChart facade, forty-one registered types, two render paths

[查看说明与截图](_280_Chart_Overview/README.md)

### 281 · Trends, Gaps and Stacking

`_281_Chart_Trends` — Line, area, bar and pie behaviour under real chart conditions

[查看说明与截图](_281_Chart_Trends/README.md)

### 282 · Distribution and Uncertainty

`_282_Chart_Distribution` — Histogram, box, error bars and numeric scatter

[查看说明与截图](_282_Chart_Distribution/README.md)

### 283 · Classifier Evidence

`_283_Chart_Classifier` — ROC, AUC, confusion matrix and per-class metrics

[查看说明与截图](_283_Chart_Classifier/README.md)

### 284 · Market and Portfolio Views

`_284_Chart_Financial` — OHLC candles, volume, equity and drawdown

[查看说明与截图](_284_Chart_Financial/README.md)

### 285 · Eleven Small Multiples

`_285_Chart_Dashboard` — One facade, one data model, two render paths

[查看说明与截图](_285_Chart_Dashboard/README.md)

### 286 · Theme Laboratory

`_286_Chart_ThemeLab` — Thirty palettes, one semantic chart language

[查看说明与截图](_286_Chart_ThemeLab/README.md)

### 287 · Dense Data Stress Lab

`_287_Chart_StressLab` — Large series, missing points, OHLC and heatmap cells

[查看说明与截图](_287_Chart_StressLab/README.md)

### 288 · Analytics Workbench

`_288_Chart_AnalyticsLab` — Plan, retention, channel mix and percentile bands

[查看说明与截图](_288_Chart_AnalyticsLab/README.md)

### 289 · Solid 3D Chart Gallery

`_289_Chart_Solid3D` — Axonometric solids without a 3D camera: top faces, walls and shadows

[查看说明与截图](_289_Chart_Solid3D/README.md)

### 290 · Depth 3D Chart Gallery

`_290_Chart_Depth3D` — A real Z axis: surfaces, matrices, ribbons and clouds recede into depth

[查看说明与截图](_290_Chart_Depth3D/README.md)

### 291 · 2D Effect Gallery

`_291_Chart_Effects2D` — Waterfall, ranges, bullets, radar, streams and proportional tiles

[查看说明与截图](_291_Chart_Effects2D/README.md)

### 292 · 3D Effect Gallery

`_292_Chart_Effects3D` — Wireframes, contour terraces, density ridges and an extruded gauge

[查看说明与截图](_292_Chart_Effects3D/README.md)

### 293 · 2D Effect Gallery II

`_293_Chart_Effects2D_More` — Distributions, flows, hierarchies and conversion stages

[查看说明与截图](_293_Chart_Effects2D_More/README.md)

### 294 · 2D Effect Gallery III

`_294_Chart_Effects2D_Flow` — Ranks, swarms, density bins and parallel profiles

[查看说明与截图](_294_Chart_Effects2D_Flow/README.md)

### 295 · 3D Effect Gallery II

`_295_Chart_Effects3D_More` — Voxels, waterfall curtains, a camera donut and a funnel

[查看说明与截图](_295_Chart_Effects3D_More/README.md)

### 296 · Script Chart Overview

`_296_ScriptChart_Overview` — One window that demonstrates the whole `Z.DrawEngine.ScriptChart` family: a flow script becomes a node and edge diagram through `TScriptChart`, and a chart document becomes a real chart through `TScriptChartDoc`, which drives the `Z.DrawEngine.Chart*.pas` layer (facade, every registered series type, axes, legend, reference lines, annotations, CSV data).

[查看说明与截图](_296_ScriptChart_Overview/README.md)

### 297 · Chart Camera Lab

`_297_Chart_CameraLab` — One camera record, two lenses, one cutaway and a gauge row

[查看说明与截图](_297_Chart_CameraLab/README.md)
