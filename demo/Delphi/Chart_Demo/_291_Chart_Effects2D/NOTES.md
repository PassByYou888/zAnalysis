# 291 - 2D effect gallery

`_291_Chart_Effects2D` is the runnable demo for the six 2D effect series in
`Z.DrawEngine.Chart.Effects2D.pas`. These charts stay on the normal X/Y axes;
the effect comes from the mark and its direct labels, not from a projection.
All six are registered types and follow the shared theme palette.

## Cards

| Card | Type | What it shows |
| --- | --- | --- |
| 01 Revenue bridge | `waterfall` | five cumulative steps, positive and negative bars, dashed connectors, direct delta labels |
| 02 Latency range | `dumbbell` | five low/high pairs, one range line per row, round endpoint markers |
| 03 SLA by team | `bullet` | two qualitative bands, actual bars, target ticks on a 0..100 track |
| 04 Product scorecard | `radar` | six dimensions, current and target polygons, shared ring grid, top legend |
| 05 Channel stream | `streamgraph` | four channels stacked symmetrically around a centreline over ten months |
| 06 Cloud spend tiles | `treemap` | eight proportional rectangles with names and percentages inside |

## Series contract

```pascal
Chart.AddSeries('waterfall', 'stage', 'delta',
  'downcolor=#F26D78;connectorcolor=#6B7A90;showvalues=true;barwidth=0.62');

Chart.AddSeries('dumbbell', 'service', 'low',
  'high=high;startcolor=#56D7A0;endcolor=#FFB04C;markersize=4.6;showvalues=true');

Chart.AddSeries('bullet', 'team', 'actual',
  'target=target;max=100;band1=50;band2=75;targetcolor=#FFB04C;showvalues=true');

Chart.AddSeries('radar', 'dimension', 'current',
  'columns=current|target;max=100;fillalpha=0.18;showlabels=true;rings=4');

Chart.AddSeries('streamgraph', 'month', 'organic',
  'columns=organic|paid|referral|direct;fillalpha=0.82;showlabels=false');

Chart.AddSeries('treemap', 'service', 'spend',
  'gap=3;showlabels=true;legend=false');
```

Type notes:

- `waterfall` accumulates the Y column row by row. `downcolor` paints negative
  steps, `connectorcolor` draws the dashed bridge from the previous endpoint to
  the next bar, `barwidth` is a fraction of the category band.
- `dumbbell` treats Y as the low endpoint and `high` (or `highcolumn`) as the
  high endpoint. `startcolor` / `endcolor` colour the two markers, the
  connecting line uses `connectcolor`.
- `bullet` maps the value to 0..`max`. `band1` and `band2` split the track into
  three qualitative zones and the target tick sits above the bar. The zones are
  tinted from the theme text colour at low alpha: a tint of the grid colour is
  invisible on a dark background and the bar degrades into a plain column.
- `radar` uses one Y column per series; `columns` lists them pipe-separated and
  `max` fixes a shared radius so the two series are comparable.
- `streamgraph` also uses `columns`, and stacks symmetrically around the
  centreline. Its in-plot series labels are switched off on purpose: four bands
  converge at the ends and the four captions landed on top of each other, so the
  legend carries the naming.
- `treemap` ignores axes and legends. It slices alternately horizontally and
  vertically, so a wide value range still produces readable rectangles.

## Layout

A 2 x 3 grid, six cards with a short body each. Radar and stream carry a top
legend, the other four use direct labels or no legend. Tick and legend font
sizes are pinned by the page so a theme switch cannot reflow the compact cards.

## Files

| File | Purpose |
| --- | --- |
| `_291_Chart_Effects2D.dpr` | FMX entry point |
| `_291_Chart_Effects2D.dproj` | relative search paths, `..\Binary` output, `..\Temp` DCUs |
| `Effects2DForm.pas` / `Effects2DForm.fmx` | minimal FMX form |
| `ChartDemo.Page.Effects2D.pas` | page identity and the six effect cards |
| `..\Common\ChartDemo.Common.pas` | `TDemoPage`, theme registry, drawing helpers |
| `..\Common\ChartDemo.Host.pas` | chrome, backends, keys, exit artefacts |

## Run

```bat
_291_Chart_Effects2D.exe
_291_Chart_Effects2D.exe --auto=40 --mode=raster --theme=learn
```

Keys: `T` / `Shift+T` cycle themes, the footer THEME / RASTER / HARDWARE / SNAP / CLOSE buttons do the same with a mouse, `R` and
`H` switch backend, `S` writes the PNG and log on demand, `Esc` closes and
writes the exit artefacts. Build instructions, the data file format and the
thirty-theme table live in `..\Common\README.md`.

## Expected result

`charts=6` and `ok=true`. The bullet card must show three visibly different
steps behind the bar on both a dark and a light theme; flat background there
means the band tint lost its contrast.
