# Chart_Demo shared layer

Two units support the seventeen pages in this suite. Every `.dpr` builds one
page unit plus these two; no page owns its own chrome, theme table or file I/O.

| Unit | Responsibility |
| --- | --- |
| `ChartDemo.Common.pas` | theme registry, page base class `TDemoPage`, drawing helpers, data file format |
| `ChartDemo.Host.pas` | window chrome, render backends, keyboard and command line, exit artefacts |

## Page contract

A page derives from `TDemoPage` and fills in the identity fields:

```pascal
Id          := 'trends';            // stable key, prefix of the data signature
Title       := 'Trends';
SubTitle    := '...';               // one line under the title
Description := '...';               // second line under the title
ReadmeLine  := '...';               // accent line under the description
TypeList    := 'TYPES ON THIS PAGE   line / area / bar / pie';
```

`Create` builds the `TChart` objects; `Render` draws them into the rectangles
returned by `DemoIntro` / `DemoGridCell` / `DemoCard`. The page never reads
environment paths: `LoadData` and `SaveData` always receive the one data file
the host passes in, which lives next to the executable.

## Themes

`DemoThemes[0..29]` maps thirty names to a `TChartTheme` preset plus explicit
chrome colours, so the page frame and the charts always agree:

```
learn dark light paper blueprint warm mono ocean slate candy
forest sunset plum mint nord dracula gruvbox solarized monokai github
tableau excel ggplot2 economist nature science catppuccin tokyo onedark bloomberg
```

Each entry stores `Preset` (the preset handed to `TChart.ApplyTheme`), `Bg`,
`Head`, `Panel`, `Raised`, `Border`, `Ink` and `Muted`. `SetDemoTheme(name)`
accepts any of the thirty names, `CycleDemoTheme(+1/-1)` walks the list in both
directions, and `DemoThemeNames` returns the list a page can print. Unknown
names fall back to `learn`.

Semantic accents are theme derived, not fixed: `DemoAccent`, `DemoGreen`,
`DemoAmber`, `DemoPink`, `DemoCyan`, `DemoViolet`. Light themes swap in darker
variants so a caption that reads on `learn` also reads on `paper`.

## Data file

The host owns exactly one data file per executable,
`<exe base>_data.json`, in the same directory as the `.exe`:

```json
{
  "demo": "trends",
  "signature": "trends:3",
  "title": "Trends",
  "theme": "learn",
  "exported": "2026-12-05 19:40:00",
  "charts": [
    { "index": 0,
      "columns": [ { "name": "month", "kind": "text", "values": ["JAN"] },
                   { "name": "revenue", "kind": "number", "values": [120.0] } ] }
  ]
}
```

Columns are matched by name and written back into the `TChartDataTable` the
page already built, so series bindings stay valid. `signature` is
`<Id>:<DataRevision>`; when a page changes the shape of its data it increments
`DataRevision`, the old file no longer matches, and the page rebuilds its data
and rewrites the file instead of restoring stale numbers.

## Exit artefacts

On close the host writes three files, all in the executable's directory and all
prefixed with the executable name:

| File | Content |
| --- | --- |
| `<exe>_data.json` | chart data snapshot, rewritten on exit |
| `<exe>_run.log` | page, charts, frame and render timings, `status=` and error text |
| `<exe>_screen.png` | the window as painted, captured by the program itself |

Nothing is written to an absolute path, so the `.exe` runs from any folder as
long as the files beside it travel with it.

## Command line

| Switch | Meaning |
| --- | --- |
| `--auto=<frames>` | paint N frames, write the exit artefacts, close |
| `--mode=raster\|hardware` | soft raster backend / FMX canvas backend |
| `--theme=<name>` | start on one of the thirty themes |
| `--click=<x>,<y>` | dispatch one left click at client pixel `x,y` after the first frame |
| `--no-shot` | skip the exit PNG |

`--auto` exists for unattended verification: the process terminates by itself
and the log records `status=ok` or the page error. `--click` pairs with it to
prove a footer button reacts without a human: the log line
`click=1180,887 hit=2` names the button the hit test resolved.

## Controls

The footer carries the controls, so the suite is usable with a mouse alone.
Each button is the same action as its key and lights up in the accent colour
while its backend is the active one.

| Button | Action |
| --- | --- |
| `THEME <name>` | next theme (`Shift+T` goes back) |
| `RASTER` | soft raster backend |
| `HARDWARE` | FMX canvas backend |
| `SNAP` | write the PNG and log on demand |
| `CLOSE` | close and write the exit artefacts |

Clicking the plot itself does nothing: a page is for reading, and a stray click
must not repaint the palette.

## Keys

| Key | Action |
| --- | --- |
| `T` / `Shift+T` | next / previous theme |
| `R` / `H` | raster / hardware backend |
| `S` | write the PNG and log on demand |
| `Esc` | close and write the exit artefacts |

## Build

The projects store relative paths only: sources in the project folder,
`..\Common` on the search path, DCUs in `..\Temp`, executable in `..\Binary`.
The Z sources live outside this tree, so they are supplied by the compiler
environment rather than by the project file:

```bat
dcc64 -B -Q -NS"System;System.Win;Data;Datasnap;Web;Soap;Xml;FMX;Vcl;Winapi" ^
  -U"..\Common;<core-lib>\;<core-lib>\ObjectData;<core-lib>\Render;<core-lib>\Render\DrawInterfaceInFMX;<core-lib>\h264;<core-lib>\h265;<core-lib>\mp3;<core-lib>\Snappy;<core-lib>\IntXLib;<core-lib>\Learn;<RTL Win64 release>" ^
  -I"<core-lib>\;<core-lib>\Render" ^
  -E"..\Binary" -NU"..\Temp\Win64\Release" _280_Chart_Overview.dpr
```

A bare `msbuild` run stops at `F2613: Unit 'Z.Core' not found` because the
project file deliberately carries no absolute search path.

## Drawing helpers

`DemoRect`, `DemoGridCell`, `DemoCard`, `DemoIntro`, `DemoText`, `DemoPill`,
`DemoFill`, `DAlpha` and `DemoCreateChartTheme` keep the seventeen pages
visually consistent. `DemoText` centres a caption in its row and compensates
for the raster font's low baseline; `DemoCard` returns the body rectangle a
chart is rendered into, so cards and charts cannot disagree about padding.
