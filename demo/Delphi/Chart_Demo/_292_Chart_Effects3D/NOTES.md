# 292 - 3D effect gallery

`_292_Chart_Effects3D` is the runnable demo for the four depth-effect series in
`Z.DrawEngine.Chart.Effects3D.pas`. They reuse the oblique Z projection from 290
but change the mark: a wire lattice, quantized terraces, filled density ridges
and an extruded gauge. X and Y stay measurable on the normal axes, except for
the gauge, which deliberately has no Cartesian frame.

## Cards

| Card | Type | What it shows |
| --- | --- | --- |
| 01 Demand wireframe | `mesh3d` | 12 months x 4 regions, X contours and Z ribs, sparse floor stems, no opaque fill |
| 02 Contour terraces | `contour3d` | the same matrix quantized into six height bands with rear and side curtains |
| 03 Density ridges | `ridge3d` | 31 latency bins x 5 time slices, filled curves on five Z planes, back to front |
| 04 Capacity gauge | `gauge3d` | four annular segments, an extruded wall, one value per hub |

## Series contract

```pascal
Chart.AddSeries('mesh3d', 'month', 'demand',
  'zcolumn=region;depthx=26;depthy=20;showframe=true;showlabels=true;' +
  'showstems=true;linealpha=0.90;stemalpha=0.40;linewidth=1.15;zlabels=N|S|E|W');

Chart.AddSeries('contour3d', 'month', 'demand',
  'zcolumn=quarter;depthx=64;depthy=72;showframe=true;showlabels=true;' +
  'showcurtains=true;levels=6;fillalpha=0.92;zlabels=Q1|Q2|Q3|Q4');

Chart.AddSeries('ridge3d', 'bin', 'density',
  'zcolumn=slot;zmin=0;zmax=4;depthx=78;depthy=88;showframe=true;' +
  'showlabels=true;smooth=true;fillalpha=0.48;zlabels=AM|MID|DAY|EVE|NIGHT');

Chart.AddSeries('gauge3d', 'label', 'value',
  'depth=15;inner=0.58;startangle=-120;sweep=240;showlabels=true;labelsize=8.4');
```

Type notes:

- `mesh3d` draws two line families: one contour along X for every Z row and one
  rib along Z for every X column. `showstems` adds faint floor anchors;
  `linealpha` and `stemalpha` keep the lattice from becoming a solid block.
  The depth step must stay small (26/20 pixels): at 58/66 the depth offset
  outweighed the data range and the ribs flew out of the frame as diagonals.
- `contour3d` quantizes each quad into one of `levels` colour steps.
  `showcurtains` paints the rear wall and both side walls down to
  `YAxis.MinValue`, so the surface reads as a solid terrain block.
- `ridge3d` fills each density curve back to the projected floor of its own Z
  plane, not to one screen-space baseline. `smooth` uses the canvas smoothing
  pass, `fillalpha` controls how much of the ridge behind shows through.
- `gauge3d` ignores axes. Every segment is an annular sector; the wall is the
  same arc drawn as a ring band between `inner` and the outer radius, so the
  back face cannot shed a stray wedge. `startangle=-120` with `sweep=240` opens
  the dial upward with zero at the top; `inner` sets the hole ratio and every
  hub prints its own value instead of one shared centre caption.

## Geometry notes

A 2 x 2 grid, so each card is taller than the six-card 2D page. `mesh3d` and
`contour3d` share the same month x region matrix with different marks;
`ridge3d` uses one series because a single series owns all five Z planes;
`gauge3d` is a single-series chart with `UsesAxes=False`.

Depth labels are painted on a theme-coloured chip so they stay readable where a
ribbon or column passes underneath.

## Files

| File | Purpose |
| --- | --- |
| `_292_Chart_Effects3D.dpr` | FMX entry point |
| `_292_Chart_Effects3D.dproj` | relative search paths, `..\Binary` output, `..\Temp` DCUs |
| `Effects3DForm.pas` / `Effects3DForm.fmx` | minimal FMX form |
| `ChartDemo.Page.Effects3D.pas` | page identity and the four depth-effect cards |
| `..\Common\ChartDemo.Common.pas` | `TDemoPage`, theme registry, drawing helpers |
| `..\Common\ChartDemo.Host.pas` | chrome, backends, keys, exit artefacts |

## Run

```bat
_292_Chart_Effects3D.exe
_292_Chart_Effects3D.exe --auto=40 --mode=raster --theme=nord
```

Keys: `T` / `Shift+T` cycle themes, the footer THEME / RASTER / HARDWARE / SNAP / CLOSE buttons do the same with a mouse, `R` and
`H` switch backend, `S` writes the PNG and log on demand, `Esc` closes and
writes the exit artefacts. Build instructions, the data file format and the
thirty-theme table live in `..\Common\README.md`.

## Expected result

`charts=4` and `ok=true`. All four gauges in card 04 must show a full half dial
with a visible track; a shape reduced to a small kite at the bottom edge means
the arc angles or the wall geometry regressed.
