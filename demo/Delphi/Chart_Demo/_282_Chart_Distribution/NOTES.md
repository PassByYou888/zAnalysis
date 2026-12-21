# 282 - Distribution and uncertainty

`_282_Chart_Distribution` covers the statistical renderers: a histogram, a
four-group box plot, an estimator with two-dimensional error bars and a numeric
scatter with two clusters.

## Cards

| Card | Chart | What it shows |
| --- | --- | --- |
| 01 Latency histogram | histogram | automatic bins, integer count axis, vertical mean reference |
| 02 Four-group box plot | box | quartiles, Tukey 1.5 IQR whiskers, outlier dots, mean diamonds |
| 03 Estimator with uncertainty | errorbar | `yerr` and `xerr` columns, caps, connecting line, target reference |
| 04 Load versus latency | scatter | two numeric clusters, separate column pairs, vertical and horizontal references |

## What this page demonstrates

- `bins=auto` follows Sturges' rule. The source column is numeric `latency`;
  the `sample` column is only a row key. The count axis is forced to integer
  ticks by the renderer.
- `whisker=1.5` selects the Tukey fence, `minmax` would use the full range.
  `boxwidth`, `capwidth`, `showoutliers` and `showmean` control the geometry.
  The four groups are Alpha, Beta, Gamma and Delta.
- Error bars read `yerr` and `xerr` by column name. With both present the
  renderer draws vertical and horizontal whiskers, each with caps. The target
  reference is horizontal and dashed.
- Scatter series read independent X/Y column pairs. Rows that belong to the
  other cluster have missing cells and are skipped, never coerced to zero.
- The histogram peaks at sixteen rows while the y axis steps by five: that is
  the tick generator rounding, not a clipped bar.

## Files

| File | Purpose |
| --- | --- |
| `_282_Chart_Distribution.dpr` | FMX entry point |
| `_282_Chart_Distribution.dproj` | relative search paths, `..\Binary` output, `..\Temp` DCUs |
| `DistributionForm.pas` / `DistributionForm.fmx` | minimal FMX form |
| `ChartDemo.Page.Distribution.pas` | page identity and the four statistical cards |
| `..\Common\ChartDemo.Common.pas` | `TDemoPage`, theme registry, drawing helpers |
| `..\Common\ChartDemo.Host.pas` | chrome, backends, keys, exit artefacts |

## Run

```bat
_282_Chart_Distribution.exe
_282_Chart_Distribution.exe --auto=40 --mode=raster --theme=mono
```

Keys: `T` / `Shift+T` cycle themes, the footer THEME / RASTER / HARDWARE / SNAP / CLOSE buttons do the same with a mouse, `R` and
`H` switch backend, `S` writes the PNG and log on demand, `Esc` closes and
writes the exit artefacts. Build instructions, the data file format and the
thirty-theme table live in `..\Common\README.md`.

## Expected result

`charts=4` and `ok=true`. Box, error bar and scatter cards must keep their
geometric relationships under every theme; only the ink and the palette change.
