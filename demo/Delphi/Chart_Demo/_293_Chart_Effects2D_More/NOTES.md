# 293 - 2D effect gallery II

`_293_Chart_Effects2D_More` demonstrates four additional flat effects from
`Z.DrawEngine.Chart.Effects2D.More.pas`: a violin distribution, weighted Sankey
ribbons, a radial sunburst hierarchy and a proportional conversion funnel.

## Cards

| Card | Type | What it shows |
| --- | --- | --- |
| 01 Latency violins | `violin` | five teams, 18 samples each, KDE silhouette with median |
| 02 Acquisition flows | `sankey` | five sources into six targets, curved weighted ribbons |
| 03 Cloud spend hierarchy | `sunburst` | two-level slash paths, rotated ring labels, centre total |
| 04 Conversion funnel | `funnel` | five stages, proportional trapezoids, percent callouts |

## Series contract

```pascal
Chart.AddSeries('violin', 'team', 'score',
  'width=0.76;bandwidth=0;fillalpha=0.26;showmedian=true');

Chart.AddSeries('sankey', 'source', 'value',
  'targetcolumn=target;nodewidth=70;gap=7;fillalpha=0.34;' +
  'showlabels=true;showvalues=false');

Chart.AddSeries('sunburst', 'path', 'spend',
  'inner=0.24;showlabels=true;centertext=SPEND;labelsize=7.0');

Chart.AddSeries('funnel', 'stage', 'users',
  'gap=5;showvalues=true;showpercent=true;fillalpha=0.90');
```

Type notes:

- `violin` groups samples by the X column and evaluates a Gaussian kernel per
  group; `bandwidth=0` uses Silverman's rule. The silhouette mirrors around the
  category centre and the median is a dashed line.
- `sankey` reads its target label from `targetcolumn` (or `target`). Sources and
  targets are stacked by total value, each flow is a smooth cubic band.
- `sunburst` splits the X text on `/` or `\`, accumulates leaf values into every
  ancestor and lays out proportional angular spans. `inner` is the hole ratio,
  `centertext` labels the hole.
- `funnel` uses the next stage's value as the bottom width, so a declining table
  produces a continuous taper; `showpercent` is relative to the first stage. The
  bottom caption can be slightly wider than the narrowest trapezoid, which is the
  renderer's label policy rather than a layout error.

## Layout

A 2 x 2 grid. The radial charts hide both axes; the violin keeps a category X
axis and a numeric Y axis. All four charts rebuild their colours in
`PrepareTheme`, so a theme probe exercises both light and dark surfaces.

## Files

| File | Purpose |
| --- | --- |
| `_293_Chart_Effects2D_More.dpr` | FMX entry point |
| `_293_Chart_Effects2D_More.dproj` | relative search paths, `..\Binary` output, `..\Temp` DCUs |
| `Effects2DMoreForm.pas` / `Effects2DMoreForm.fmx` | minimal FMX form |
| `ChartDemo.Page.Effects2D.More.pas` | page identity and the four effect cards |
| `..\Common\ChartDemo.Common.pas` | `TDemoPage`, theme registry, drawing helpers |
| `..\Common\ChartDemo.Host.pas` | chrome, backends, keys, exit artefacts |

## Run

```bat
_293_Chart_Effects2D_More.exe
_293_Chart_Effects2D_More.exe --auto=40 --mode=raster --theme=learn
```

Keys: `T` / `Shift+T` cycle themes, the footer THEME / RASTER / HARDWARE / SNAP / CLOSE buttons do the same with a mouse, `R` and
`H` switch backend, `S` writes the PNG and log on demand, `Esc` closes and
writes the exit artefacts. Build instructions, the data file format and the
thirty-theme table live in `..\Common\README.md`.

## Expected result

`charts=4` and `ok=true`. The Sankey ribbons must stay inside their card and the
violin medians must sit inside their silhouettes.
