# 287 - Dense data stress lab

`_287_Chart_StressLab` puts four large synthetic datasets through the same chart
facade and reports the measured render time in the footer.

## Cards

| Card | Chart | What it shows |
| --- | --- | --- |
| 01 2000-sample line | line | dense numeric x axis, no markers, six x ticks |
| 02 1200-point scatter | scatter | two clusters, half of each pair left empty to test gap handling |
| 03 240-session candles | candle | open/high/low/close, numeric session axis, thin bodies |
| 04 20 x 12 heatmap | heatmap | 240 cells, dual category axes, cell borders, value labels |

The data is deterministic: a seeded generator fills the line, scatter and candle
series, so two runs produce identical geometry and the timing comparison means
something. Missing scatter values are intentional — the renderer must draw
points, not zero-fill the gaps.

## What this page demonstrates

- The facade stays usable at 2000 line samples and 240 candles.
- Numeric axes choose a readable tick count instead of one tick per sample.
- Scatter with missing values keeps two visual clusters instead of collapsing
  into a single cloud.
- Heatmap `20 x 12` exercises cell borders, gap and value formatting.
- `render_ms` in the footer is the cost of one full repaint; the same number is
  written to the exit log, so a performance change shows up without a profiler.

## Files

| File | Purpose |
| --- | --- |
| `_287_Chart_StressLab.dpr` | FMX entry point |
| `_287_Chart_StressLab.dproj` | relative search paths, `..\Binary` output, `..\Temp` DCUs |
| `StressLabForm.pas` / `StressLabForm.fmx` | minimal FMX form |
| `ChartDemo.Page.StressLab.pas` | page identity, seeded data generators, four dense cards |
| `..\Common\ChartDemo.Common.pas` | `TDemoPage`, theme registry, drawing helpers |
| `..\Common\ChartDemo.Host.pas` | chrome, backends, keys, exit artefacts |

## Run

```bat
_287_Chart_StressLab.exe
_287_Chart_StressLab.exe --auto=40 --mode=raster --theme=dark
```

Keys: `T` / `Shift+T` cycle themes, the footer THEME / RASTER / HARDWARE / SNAP / CLOSE buttons do the same with a mouse, `R` and
`H` switch backend, `S` writes the PNG and log on demand, `Esc` closes and
writes the exit artefacts. Build instructions, the data file format and the
thirty-theme table live in `..\Common\README.md`.

## Expected result

`charts=4` and `ok=true`. A full frame costs tens of milliseconds on the raster
backend; a jump to hundreds of milliseconds means a per-sample allocation crept
in, not that the dataset grew.
