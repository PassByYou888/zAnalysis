# 280 - Overview

`_280_Chart_Overview` is the entry point of the suite. Four representative
cards share one `TChart` facade and the header prints the registered-type
inventory, so a reader sees the whole library before opening the other sixteen
pages.

## Cards

| Card | Chart | What it shows |
| --- | --- | --- |
| 01 Revenue trajectory | line | smoothed line with circular markers, a dashed horizontal target, one annotation with pixel offset |
| 02 Channel contribution | area | three stacked translucent bands, total implied by the stack, top legend |
| 03 Quarterly delivery | bar | grouped bars on a category axis with a dashed quota reference |
| 04 Portfolio mix | pie | donut hole, percentage labels, outside legend |

## What this page demonstrates

- `TChart.Create` plus a `TChartDataTable` built with `AddColumn`, `AddRow`,
  `SetText` and `SetNumber`.
- `AddSeries(type, xColumn, yColumn, params)` for `line`, `area`, `bar` and
  `pie`, including `stacked=true`, `fillalpha`, `smooth`, `donut`,
  `showpercent` and explicit legend positions.
- `AddReferenceLine` and `AddAnnotation`, including dashed and dotted styles.
- A missing sample in the line series: the actual series has no value for one
  month and breaks there instead of dropping to zero.

## Files

| File | Purpose |
| --- | --- |
| `_280_Chart_Overview.dpr` | FMX program entry, command-line notes in the header comment |
| `_280_Chart_Overview.dproj` | project with relative search paths, `..\Binary` output, `..\Temp` DCUs |
| `OverviewForm.pas` / `OverviewForm.fmx` | minimal FMX form; the host creates the paint surface |
| `ChartDemo.Page.Overview.pas` | page identity, four charts, card layout |
| `..\Common\ChartDemo.Common.pas` | `TDemoPage`, theme registry, drawing helpers |
| `..\Common\ChartDemo.Host.pas` | chrome, render backends, keys, exit artefacts |

## Run

```bat
_280_Chart_Overview.exe
_280_Chart_Overview.exe --auto=40 --mode=raster --theme=paper
```

`T` / `Shift+T` cycle the thirty themes, the footer THEME / RASTER / HARDWARE / SNAP / CLOSE buttons do the same with a mouse, `R`
and `H` switch backend, `S` writes `<exe>_screen.png` plus `<exe>_run.log`, and
`Esc` closes and writes the same pair again. The data file `<exe>_data.json` is
created on first run and rewritten on exit.

Build, data format, theme table and the full key list are documented once in
`..\Common\README.md`.

## Expected result

`charts=4` and `ok=true` in the log. All four cards stay inside a 1440 x 900
page; the raster path is deterministic, the hardware path paints through the FMX
canvas and can differ by one or two pixels of text placement.
