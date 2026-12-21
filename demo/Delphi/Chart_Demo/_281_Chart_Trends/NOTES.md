# 281 - Trends, gaps and stacking

`_281_Chart_Trends` concentrates on the series behaviour that changes the shape
of a trend: a missing sample, smooth versus step curves, stacked bands and dense
donut labels.

## Cards

| Card | Chart | What it shows |
| --- | --- | --- |
| 01 Gaps, smooth and step | line | missing W06 sample, smoothed actual line, step baseline, vertical dotted reference, offset annotation |
| 02 Stacked sessions | area | three stacked bands with a total line on top, top legend, dashed capacity reference |
| 03 Revenue mix by quarter | bar | stacked columns on a category axis, dashed plan reference, top legend |
| 04 Ten-region donut | pie | ten slices, donut hole, percentage-only labels, outside legend |

## What this page demonstrates

- Missing numeric cells are gaps, not zeros: W06 has no value for `actual`, so
  the line breaks between W05 and W07.
- Line parameters `smooth=true`, `step=true`, `marker`, `markersize` and
  `linewidth`.
- Area stacking with `stacked=true` and `fillalpha`. The `total` column is its
  own line series, so the top edge is a real measurement rather than a computed
  stack label.
- Bar stacking with `barwidth` and `barborder`.
- Pie label collision handling: with ten narrow slices the names move to the
  outside legend and the ring keeps only percentages.
- Reference lines at 42 and 100, one vertical reference and one annotation.

## Files

| File | Purpose |
| --- | --- |
| `_281_Chart_Trends.dpr` | FMX entry point |
| `_281_Chart_Trends.dproj` | relative search paths, `..\Binary` output, `..\Temp` DCUs |
| `TrendsForm.pas` / `TrendsForm.fmx` | minimal FMX form; the host owns the paint surface |
| `ChartDemo.Page.Trends.pas` | page identity and the four trend cards |
| `..\Common\ChartDemo.Common.pas` | `TDemoPage`, theme registry, drawing helpers |
| `..\Common\ChartDemo.Host.pas` | chrome, backends, keys, exit artefacts |

## Run

```bat
_281_Chart_Trends.exe
_281_Chart_Trends.exe --auto=40 --mode=hardware --theme=paper
```

Keys: `T` / `Shift+T` cycle themes, the footer THEME / RASTER / HARDWARE / SNAP / CLOSE buttons do the same with a mouse, `R` and
`H` switch backend, `S` writes the PNG and log on demand, `Esc` closes and
writes the exit artefacts. Build instructions, the data file format and the
thirty-theme table live in `..\Common\README.md`.

## Expected result

`charts=4` and `ok=true`. The missing W06 sample is intentional: a continuous
line through that week would be a regression, not an improvement.
