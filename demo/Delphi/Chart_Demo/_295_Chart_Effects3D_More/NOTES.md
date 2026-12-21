# 295 - 3D effect gallery II

`_295_Chart_Effects3D_More` adds four depth effects from
`Z.DrawEngine.Chart.Solid3D.pas` and `Z.DrawEngine.Chart.Disc3D.pas`: solid
matrix voxels, filled waterfall curtains, an extruded donut and trapezoid funnel
stages with side walls.

## Cards

| Card | Type | What it shows |
| --- | --- | --- |
| 01 Load voxels | `voxel3d` | 6 months x 4 quarters of extruded cubes with shaded top and side faces |
| 02 Revenue curtains | `waterfall3d` | 12 months x 4 Z planes, filled value curtains and bright ridge lines |
| 03 Extruded donut | `donut3d` | five shares, dark back face, thickness wall and centre callout |
| 04 Conversion funnel 3D | `funnel3d` | five stages, trapezoid stages with side walls and value labels |

## Series contract

```pascal
Chart.AddSeries('voxel3d', 'month', 'load',
  'zcolumn=quarter;depthx=34;depthy=28;cube=0.58;' +
  'showframe=true;showlabels=true;zlabels=Q1|Q2|Q3|Q4');

Chart.AddSeries('waterfall3d', 'month', 'revenue',
  'zcolumn=quarter;depthx=54;depthy=64;showframe=true;showlabels=true;' +
  'fillalpha=0.52;zlabels=Q1|Q2|Q3|Q4');

Chart.AddSeries('donut3d', 'label', 'value',
  'depth=20;inner=0.46;startangle=-90;sweep=360;' +
  'centertext=SPEND;showlabels=true;labelsize=7.6');

Chart.AddSeries('funnel3d', 'stage', 'users',
  'gap=4;tilt=0.26;showlabels=true;showvalues=true;labelsize=7.6');
```

Type notes:

- `voxel3d` builds one cube per occupied X/Z cell. `cube` is the fraction of the
  cell footprint used by the cube, the top face is lightened, front and side
  faces are darkened, and the stacks are painted back to front. The cube body is
  capped at 16 percent of the plot height and the series reports its own lift to
  the axis range: without both, one cube takes the height of the whole chart and
  the far row is clipped by the frame.
- The depth step for this card is 34/28 pixels. At 56/64 the far quarter rose a
  full cube height above its value and left the plot rectangle.
- `waterfall3d` paints a filled curtain from the floor to the segment height at
  each Z plane, then a bright polyline along the top edge; overlapping planes are
  what produce the depth reading.
- `donut3d` is an axes-free radial chart. A dark copy is offset by
  `(depth, depth*0.55)`, the outer arc wall connects top and back faces, and the
  hole carries `centertext`.
- `funnel3d` narrows each stage from its own value to the next, draws the front
  trapezoid and extrudes a side wall. The extrusion is centred on the body, so
  the wall never runs out of the frame, and the depth is shallow by design: a
  deep lift turned the widest stage into a sail. A centre caption would collide
  with the middle stage label, so this page does not ask for one.

## Files

| File | Purpose |
| --- | --- |
| `_295_Chart_Effects3D_More.dpr` | FMX entry point |
| `_295_Chart_Effects3D_More.dproj` | relative search paths, `..\Binary` output, `..\Temp` DCUs |
| `Effects3DMoreForm.pas` / `Effects3DMoreForm.fmx` | minimal FMX form |
| `ChartDemo.Page.Effects3D.More.pas` | page identity and the four depth cards |
| `..\Common\ChartDemo.Common.pas` | `TDemoPage`, theme registry, drawing helpers |
| `..\Common\ChartDemo.Host.pas` | chrome, backends, keys, exit artefacts |

## Run

```bat
_295_Chart_Effects3D_More.exe
_295_Chart_Effects3D_More.exe --auto=40 --mode=hardware --theme=learn
```

Keys: `T` / `Shift+T` cycle themes, the footer THEME / RASTER / HARDWARE / SNAP / CLOSE buttons do the same with a mouse, `R` and
`H` switch backend, `S` writes the PNG and log on demand, `Esc` closes and
writes the exit artefacts. Build instructions, the data file format and the
thirty-theme table live in `..\Common\README.md`.

## Expected result

`charts=4` and `ok=true`. In card 01 every cube must sit fully inside the plot
and the four quarter rows must be distinguishable; in card 04 the five stages
must be trapezoids with a thin right wall and no wedge running to a frame corner.
