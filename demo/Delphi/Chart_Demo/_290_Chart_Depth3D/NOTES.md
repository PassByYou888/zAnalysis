# 290 - Depth 3D gallery

`_290_Chart_Depth3D` is the runnable demo for the depth projectors in
`Z.DrawEngine.Chart.Depth3D.pas`. Unlike the solid decorators in 289, these
charts use Z as a real data dimension: the value column is displaced up-right
and the flat X/Y plane is compressed into the remaining plot rectangle, so one
card shows X, Y and Z without a camera or a second chart.

## Cards

| Card | Type | What it shows |
| --- | --- | --- |
| 01 Demand surface | `surface3d` | 12 months x 4 regions, continuous height field, floor grid, depth ruler, terrain curtains |
| 02 Quarterly matrix | `bars3d` | 6 regions x 4 quarters, 24 columns with front/side/top faces, custom X and Z names |
| 03 Plan depth stack | `ribbon3d` | four plans on four Z planes, each band anchored at `base=40`, back to front |
| 04 Latency cloud | `cloud3d` | load bucketed into 5 percent slots x four tiers, floor stems and depth-scaled spheres |

## Projection

The depth frame keeps two rectangles: the base X/Y plot shrunk from the top and
right by `depthx` / `depthy`, and the Z displacement added up-right. Floor lines
and the front edge share one origin, so the floor reads as a plane rather than a
set of unrelated lines.

`showframe=true` paints the floor grid, the depth ruler, Z labels and X labels.
Only one series per chart owns the frame; four ribbons on one floor would paint
the grid four times.

## Series contract

```pascal
Chart.AddSeries('surface3d', 'month', 'demand',
  'zcolumn=region;depthx=44;depthy=52;showframe=true;showlabels=true;' +
  'showcurtains=true;fillalpha=0.88;zlabels=N|S|E|W;legend=false');

Chart.AddSeries('bars3d', 'region', 'units',
  'zcolumn=quarter;depthx=46;depthy=54;showframe=true;showlabels=true;' +
  'barwidth=0.60;zbarwidth=0.38;barborder=true;linewidth=0.7;' +
  'xlabels=NORTH|SOUTH|EAST|WEST|CENTRAL|OVERSEAS;zlabels=Q1|Q2|Q3|Q4');

Chart.AddSeries('ribbon3d', 'month', 'plan',
  'z=0;zmin=0;zmax=3;depthx=52;depthy=58;showframe=true;showlabels=false;' +
  'fillalpha=0.32;smooth=true;linewidth=2.4;base=40');

Chart.AddSeries('cloud3d', 'load', 'latency',
  'zcolumn=tier;depthx=56;depthy=64;showframe=true;showlabels=true;' +
  'markersize=5.4;zlabels=T1|T2|T3|T4;legend=false;' +
  'xlabels=5|10|15|...|95');
```

Shared parameters:

- `zcolumn` (alias `zcol`) — numeric Z column for `surface3d`, `bars3d` and
  `cloud3d`. `ribbon3d` uses `z` for its fixed plane instead.
- `zmin`, `zmax` — explicit depth range; every ribbon in a stack must share it.
- `depthx`, `depthy` — pixels reserved for the Z displacement. Surface defaults
  40/50, bars 46/54, ribbon 44/54, cloud 52/60.
- `showframe`, `showlabels` — floor and ruler painting, label painting.
- `showcurtains` — vertical terrain walls from the surface edge to the floor;
  only `surface3d` reads it.
- `fillalpha` — surface and ribbon fill opacity.
- `xlabels`, `zlabels` — pipe separated names for numeric grid positions.

Type specifics:

- `bars3d`: `barwidth` (0.58), `zbarwidth` (0.30), `barborder`. Requires a zero
  baseline.
- `ribbon3d`: `base` (0), `smooth`, `linewidth`, `marker`, `markersize`. With a
  base the band floats above the floor instead of filling from the axis
  minimum, which is what keeps four plans distinguishable.
- `cloud3d`: `markersize` (5.4); radius shrinks toward the back.

## Categories and limits

Depth geometry needs numeric X and Z. Text columns cannot be grid coordinates,
so the page stores region `1..6`, quarter `0..3` and tier `1..4`, then supplies
readable names through `xlabels` / `zlabels`.

The cloud card buckets a continuous load value into nineteen 5 percent slots
before plotting: with the raw float as X, the axis printed six-decimal numbers
that overlapped each other. This is why the page carries `DataRevision = 2` —
an old data file with the raw column no longer matches the signature and is
rebuilt instead of restored.

X labels are painted below the front floor edge, outside the normal axis label
row, so they do not sit on bar faces. Z labels sit above their ticks on a
plot-coloured chip, which keeps them legible where columns or ribbons pass
underneath.

## Files

| File | Purpose |
| --- | --- |
| `_290_Chart_Depth3D.dpr` | FMX entry point |
| `_290_Chart_Depth3D.dproj` | relative search paths, `..\Binary` output, `..\Temp` DCUs |
| `Depth3DForm.pas` / `Depth3DForm.fmx` | minimal FMX form |
| `ChartDemo.Page.Depth3D.pas` | page identity, bucketing, four depth cards |
| `..\Common\ChartDemo.Common.pas` | `TDemoPage`, theme registry, drawing helpers |
| `..\Common\ChartDemo.Host.pas` | chrome, backends, keys, exit artefacts |

## Run

```bat
_290_Chart_Depth3D.exe
_290_Chart_Depth3D.exe --auto=40 --mode=raster --theme=nord
```

Keys: `T` / `Shift+T` cycle themes, the footer THEME / RASTER / HARDWARE / SNAP / CLOSE buttons do the same with a mouse, `R` and
`H` switch backend, `S` writes the PNG and log on demand, `Esc` closes and
writes the exit artefacts. Build instructions, the data file format and the
thirty-theme table live in `..\Common\README.md`.

## Expected result

`charts=4` and `ok=true`. In card 03 the four bands must sit at different depths
and stay inside the frame; the first run after a data change should log
`regenerated (older data revision)`.
