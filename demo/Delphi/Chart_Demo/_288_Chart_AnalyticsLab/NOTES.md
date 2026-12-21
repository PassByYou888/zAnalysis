# 288 - Analytics workbench

`_288_Chart_AnalyticsLab` combines business analytics patterns: a revenue plan
comparison, cohort retention, channel mix and latency percentiles.

## Cards

| Card | Chart | What it shows |
| --- | --- | --- |
| 01 Revenue versus plan | bar + line | one shared category axis, bars for actual, a line for plan, dashed target |
| 02 Cohort retention | heatmap | eight cohorts (2024Q1 .. 2025Q4), six periods, value labels |
| 03 Channel mix | pie | six palette slices, donut hole, outside legend |
| 04 Latency percentiles | area + lines | P99 as the filled envelope, P90 and P50 drawn as lines inside it, SLA reference |

The cohort labels are built as `2024Q1`, `2024Q2`, ... `2025Q4`, not plain row
indices. The heatmap uses `valueformat=0.0`, which is a Delphi `FormatFloat`
pattern; a printf-style pattern would be printed literally.

## What this page demonstrates

- A bar and a line share one category axis without duplicating the label set.
- Heatmap values are formatted per cell and stay readable at `fontsize=8`.
- A donut whose colours come from the theme palette, with six outside labels.
- The percentile card uses one filled envelope plus two lines on purpose:
  three independently filled bands would stack into a single grey mass and hide
  the ordering that the chart exists to show.
- The SLA reference crosses the envelope, which shows where reference lines sit
  in the paint order: above fills, below labels.

## Files

| File | Purpose |
| --- | --- |
| `_288_Chart_AnalyticsLab.dpr` | FMX entry point |
| `_288_Chart_AnalyticsLab.dproj` | relative search paths, `..\Binary` output, `..\Temp` DCUs |
| `AnalyticsLabForm.pas` / `AnalyticsLabForm.fmx` | minimal FMX form |
| `ChartDemo.Page.AnalyticsLab.pas` | page identity and the four analytics cards |
| `..\Common\ChartDemo.Common.pas` | `TDemoPage`, theme registry, drawing helpers |
| `..\Common\ChartDemo.Host.pas` | chrome, backends, keys, exit artefacts |

## Run

```bat
_288_Chart_AnalyticsLab.exe
_288_Chart_AnalyticsLab.exe --auto=40 --mode=hardware --theme=excel
```

Keys: `T` / `Shift+T` cycle themes, the footer THEME / RASTER / HARDWARE / SNAP / CLOSE buttons do the same with a mouse, `R` and
`H` switch backend, `S` writes the PNG and log on demand, `Esc` closes and
writes the exit artefacts. Build instructions, the data file format and the
thirty-theme table live in `..\Common\README.md`.

## Expected result

`charts=4` and `ok=true`. P99 must always be the outermost curve and P50 the
innermost; if the order inverts, the series were added back to front.
