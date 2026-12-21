# 294 - 2D effect gallery III

`_294_Chart_Effects2D_Flow` demonstrates four analytic flat layouts: rank
changes, non-overlapping samples, hexagonal density bins and multi-axis
profiles.

## Cards

| Card | Type | What it shows |
| --- | --- | --- |
| 01 Product rank bump | `bump` | five years, five products, crossing rank paths, direct year and product captions |
| 02 Latency beeswarm | `beeswarm` | six channels, 22 samples, collision-free dot offsets |
| 03 Throughput hexbins | `hexbin` | 13 x 10 hex grid, count-driven heat ramp |
| 04 Model parallel axes | `parallel` | five normalised dimensions, ten model profiles |

## Series contract

```pascal
Chart.AddSeries('bump', 'product', '2021',
  'columns=2021|2022|2023|2024|2025;smooth=true;showlabels=true');

Chart.AddSeries('beeswarm', 'channel', 'latency',
  'markersize=3.0;fillalpha=0.58;showmedian=true;showlabels=false');

Chart.AddSeries('hexbin', 'x', 'y',
  'binsx=13;binsy=10;fillalpha=0.88;lowcolor=#214A7A;highcolor=#FFB03A');

Chart.AddSeries('parallel', 'model', 'SPEED',
  'columns=SPEED|QUALITY|COVERAGE|COST|NPS;showlabels=true;linealpha=0.34');
```

Type notes:

- `bump` expands `columns` into one series per year and only paints the instances
  whose Y column is the **first** entry of that list. Passing a later year as the
  series column therefore draws nothing — that was the reason this card used to
  come up blank. Rank 1 sits at the top, rank lines cross through the smoothing
  pass, and the year captions sit above the plot while the product names sit on
  the right edge; the legend is off because five year colours would not match
  five rank paths.
- `beeswarm` keeps dots from colliding by trying alternating horizontal offsets
  inside the category band; the median is a dashed horizontal mark.
- `hexbin` counts observations into `binsx` x `binsy` cells, offsets alternate
  rows by half a cell and paints a six-vertex cell with a low/high colour ramp.
- `parallel` computes a per-dimension min/max, draws one vertical axis per
  dimension and one normalised polyline per data row; colours cycle through the
  palette.

## Files

| File | Purpose |
| --- | --- |
| `_294_Chart_Effects2D_Flow.dpr` | FMX entry point |
| `_294_Chart_Effects2D_Flow.dproj` | relative search paths, `..\Binary` output, `..\Temp` DCUs |
| `Effects2DFlowForm.pas` / `Effects2DFlowForm.fmx` | minimal FMX form |
| `ChartDemo.Page.Effects2D.Flow.pas` | page identity and the four flow cards |
| `..\Common\ChartDemo.Common.pas` | `TDemoPage`, theme registry, drawing helpers |
| `..\Common\ChartDemo.Host.pas` | chrome, backends, keys, exit artefacts |

## Run

```bat
_294_Chart_Effects2D_Flow.exe
_294_Chart_Effects2D_Flow.exe --auto=40 --mode=raster --theme=learn
```

Keys: `T` / `Shift+T` cycle themes, the footer THEME / RASTER / HARDWARE / SNAP / CLOSE buttons do the same with a mouse, `R` and
`H` switch backend, `S` writes the PNG and log on demand, `Esc` closes and
writes the exit artefacts. Build instructions, the data file format and the
thirty-theme table live in `..\Common\README.md`.

## Expected result

`charts=4` and `ok=true`. Card 01 must show five crossing rank paths; an empty
plot means the bump series column is no longer the first `columns` entry.
