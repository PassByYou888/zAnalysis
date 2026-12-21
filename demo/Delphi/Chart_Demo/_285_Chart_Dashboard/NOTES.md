# 285 - Eleven small multiples

`_285_Chart_Dashboard` is a flat-type sampler: eleven real `TChart` instances on
one 4 x 3 grid, one for each flat chart type. The twelfth cell is a small
readme plate, not an empty panel. The four solid `*3d` types live in demo 289.

## Grid

| Cell | Type | Mini data / parameters |
| --- | --- | --- |
| 01 | line | eight steps, circular markers |
| 02 | area | eight steps, semi-transparent fill |
| 03 | bar | five buckets, bordered bars |
| 04 | scatter | eight numeric X/Y pairs, diamond markers |
| 05 | pie | five slices, donut, percentage labels |
| 06 | histogram | twenty samples, automatic bins |
| 07 | candle | ten sessions with open/high/low columns and mixed colours |
| 08 | errorbar | six estimates with y error and caps |
| 09 | roc | seven points, fill and diagonal; the AUC caption is switched off for space |
| 10 | box | three groups, Tukey whiskers, outliers, mean diamonds |
| 11 | heatmap | 3 x 3 prediction matrix with in-cell values |
| 12 | readme | names the two render paths and the R / H shortcut |

## What this page demonstrates

- All eleven sampled types are registered by `Z.DrawEngine.Chart.All` and built
  through the same `TChart` facade; none of them is a static icon or a bitmap.
- Every mini chart owns an independent `TChartDataTable`. One list owns all
  eleven charts and frees them together.
- Compact card mode drops the detail line so each mini chart keeps enough plot
  height at small size; the caption row alone identifies the cell.
- Legends are off on the minis, category labels and card captions carry the
  naming instead.
- The page is the proof that the facade, the theme registry, the axis code and
  the data model scale down to small multiples, not only to full-page charts.

## Files

| File | Purpose |
| --- | --- |
| `_285_Chart_Dashboard.dpr` | FMX entry point |
| `_285_Chart_Dashboard.dproj` | relative search paths, `..\Binary` output, `..\Temp` DCUs |
| `DashboardForm.pas` / `DashboardForm.fmx` | minimal FMX form |
| `ChartDemo.Page.Dashboard.pas` | page identity, eleven mini charts, grid layout |
| `..\Common\ChartDemo.Common.pas` | `TDemoPage`, theme registry, drawing helpers |
| `..\Common\ChartDemo.Host.pas` | chrome, backends, keys, exit artefacts |

## Run

```bat
_285_Chart_Dashboard.exe
_285_Chart_Dashboard.exe --auto=40 --mode=raster --theme=light
```

Keys: `T` / `Shift+T` cycle themes, the footer THEME / RASTER / HARDWARE / SNAP / CLOSE buttons do the same with a mouse, `R` and
`H` switch backend, `S` writes the PNG and log on demand, `Esc` closes and
writes the exit artefacts. Build instructions, the data file format and the
thirty-theme table live in `..\Common\README.md`.

## Expected result

`charts=11` and `ok=true`. No caption may be clipped inside a cell, and the
readme plate must stay legible on a light theme.
