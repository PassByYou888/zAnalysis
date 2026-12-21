# 289 - Solid 3D gallery

`_289_Chart_Solid3D` is the runnable demo for the axonometric solid decorators
in `Z.DrawEngine.Chart.Solid3D.pas`. The engine has no 3D camera: each series
draws a front face plus a displaced top face, a side wall and, where it helps, a
contact shadow. Data coordinates and axis ranges are the flat ones.

## Cards

| Card | Type | What it shows |
| --- | --- | --- |
| 01 Regional volume | `bar3d` | two grouped solids on one category axis, 14 px depth, lifted top face |
| 02 Share of wallet | `pie3d` | elliptical top, extruded outer and inner wall, donut hole, 18 px depth |
| 03 Adoption curve | `area3d` | two bands displaced from `base=40`, explicit 40..95 range, target reference |
| 04 Latency cloud | `scatter3d` | spheres with dark rim, lit cap, specular dot and floor shadow |

## Series contract

All four types are created through the normal facade:

```pascal
Chart.AddSeries('bar3d', 'region', 'direct',
  'name=Direct;barwidth=0.54;barborder=true;depth=14');
Chart.AddSeries('pie3d', 'segment', 'share',
  'donut=0.42;startangle=-90;showlabels=false;depth=18;tilt=0.55');
Chart.AddSeries('area3d', 'month', 'actual',
  'fillalpha=0.34;outline=true;depth=11;base=40');
Chart.AddSeries('scatter3d', 'load', 'latency',
  'markersize=8.2;depth=9');
```

Shared parameters:

- `depth=<pixels>` — extrusion distance: `bar3d` 12, `pie3d` 14, `area3d` 10,
  `scatter3d` 8 by default; `0` keeps the flat geometry.
- `pie3d` adds `tilt=<0.15..1.0>` for the ellipse height ratio.
- `bar3d` inherits `barwidth`, `barborder` and `borderwidth`.
- `area3d` inherits `fillalpha`, `base`, `outline`, `linewidth` and the smooth
  options. A non-zero base turns the ribbon into a band between base and value,
  and the base is part of the y range, which is why card 03 can pin 40..95 and
  still keep both ribbons inside the box.
- `scatter3d` inherits `markersize` and the shared stacking behaviour.

## Faces

The 3D faces are derived at paint time from the series colour: top face is the
body lightened by 0.22, the side wall darkened by 0.30, the outline darkened by
0.50, and the contact shadow is the plot background mixed toward black at alpha
0.24. Because every face derives from the series colour, a theme switch moves
the solids with the flat series.

## Files

| File | Purpose |
| --- | --- |
| `_289_Chart_Solid3D.dpr` | FMX entry point |
| `_289_Chart_Solid3D.dproj` | relative search paths, `..\Binary` output, `..\Temp` DCUs |
| `Solid3DForm.pas` / `Solid3DForm.fmx` | minimal FMX form |
| `ChartDemo.Page.Solid3D.pas` | page identity and the four solid cards |
| `..\Common\ChartDemo.Common.pas` | `TDemoPage`, theme registry, drawing helpers |
| `..\Common\ChartDemo.Host.pas` | chrome, backends, keys, exit artefacts |

## Run

```bat
_289_Chart_Solid3D.exe
_289_Chart_Solid3D.exe --auto=40 --mode=raster --theme=nord
```

Keys: `T` / `Shift+T` cycle themes, the footer THEME / RASTER / HARDWARE / SNAP / CLOSE buttons do the same with a mouse, `R` and
`H` switch backend, `S` writes the PNG and log on demand, `Esc` closes and
writes the exit artefacts. Build instructions, the data file format and the
thirty-theme table live in `..\Common\README.md`.

## Expected result

`charts=4` and `ok=true`. In card 03 the two ribbons must read as two separate
bands floating above the floor; a single merged blob means the area base is
being added to the value instead of anchoring it.
