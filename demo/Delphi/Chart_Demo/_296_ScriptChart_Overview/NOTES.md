# 296 - ScriptChart overview

One window that demonstrates the whole `Z.DrawEngine.ScriptChart` family: a flow
script becomes a node and edge diagram through `TScriptChart`, and a chart
document becomes a real chart through `TScriptChartDoc`, which drives the
`Z.DrawEngine.Chart*.pas` layer (facade, every registered series type, axes,
legend, reference lines, annotations, CSV data).

Both kinds are written as text, parsed once and rendered next to the script
itself, so a reader sees cause and effect on one screen.

## Files

| File | Purpose |
| --- | --- |
| `_296_ScriptChart_Overview.dpr` | program entry, FMX forms |
| `_296_ScriptChart_Overview.dproj` | project with relative search paths, `..\Binary` output, `..\Temp` DCUs |
| `_296_ScriptChart_Overview.res` | version resource |
| `ScriptOverviewForm.pas` / `.fmx` | the form; owns nothing but the host |
| `ScriptDemo.Host.pas` | window chrome, keys, both render paths, capture, exit artefacts |
| `ScriptDemo.Page.pas` | one page: parse, theme, render, metrics |
| `ScriptDemo.Pages.pas` | the fourteen scripts and their metadata |

Side-car data for the CSV page lives next to the executable, not in the source
tree, because the executable is the only thing that reads it:

| File | Purpose |
| --- | --- |
| `..\Binary\_296_ScriptChart_Overview_sales.csv` | the table the CSV page loads |
| `..\Binary\_296_ScriptChart_Overview_sales.chart` | the document whose `data:` line names that CSV |

## Run

```bat
_296_ScriptChart_Overview.exe
_296_ScriptChart_Overview.exe --page 6 --theme paper --mode hardware
_296_ScriptChart_Overview.exe --snapshot-all . --theme learn
```

| Option | Meaning |
| --- | --- |
| `--page <n\|id>` | open on page `n` (1-based) or on the page id, e.g. `chart_log` |
| `--theme <name>` | host palette; any of the thirty registry names |
| `--mode raster\|hardware` | `raster` draws into `TMRaster`, `hardware` uses the FMX control |
| `--snapshot <png>` | render the current page once, write the PNG and a log, exit |
| `--snapshot-all <dir>` | render every page once, write `<exe>_<nn>_<id>_<theme>.*`, exit |

Keys: `N` / `>` next page, `P` / `<` previous page, `T` / `Shift+T` theme,
`R` raster, `H` hardware, `S` snapshot, `A` every page, `Esc` quit. The header
buttons do the same with the mouse; their widths are measured from the caption
text, so a longer theme name cannot be clipped.

Every artefact carries the executable name as a prefix and lands in the
executable's directory: `<exe>_run.log` and `<exe>_screen.png` on exit,
`<exe>_<nn>_<id>_<theme>.png` plus `.log` and `.script.txt` for `--snapshot-all`.
Moving the `.exe` together with those files to another folder changes nothing.

## Pages

| # | id | Proves |
| --- | --- | --- |
| 01 | `flow_td` | top-down flow: decision, cylinder, subgraph, edge label, caption |
| 02 | `userflow_lr` | left-to-right user flow: rounded nodes, thick main path, dotted loop, cycle routing |
| 03 | `shapes` | all nine node silhouettes the model supports |
| 04 | `pipeline_block` | block layout, fan-in and fan-out, feedback edge, cylinder |
| 05 | `cjk_diagram` | CJK labels, branch labels and caption measured per glyph |
| 06 | `chart_combo` | `chart bar` plus a line series, a `ref:` target line and a `note:` point |
| 07 | `chart_stacked` | three series sharing `stack=main` on a category axis |
| 08 | `chart_pie` | doughnut chart with percentage labels and an outside legend |
| 09 | `chart_scatter` | scatter series plus a trend line over the same payload column |
| 10 | `chart_log` | log10 vertical axis, tick control, integer labels |
| 11 | `chart_heatmap` | long-form rows folded into a matrix, gradient stops, printed values |
| 12 | `chart_csv` | `data:` naming the CSV beside the executable, Chinese headers end to end |
| 13 | `chart_warnings` | three deliberate mistakes, three warnings, picture still drawn |
| 14 | `cjk_chart` | Chinese chart document whose script selects `theme: paper` |

Every page reports `0 warning(s)` except 13, which is the point of that page.

## Flow script (diagram dialect)

`<core-lib>\Render\Z.DrawEngine.ScriptChart.pas` holds the authoritative list; the short
form is one statement per line:

```
flowchart TD                 direction TD|LR|BT|RL
A(Order placed) > B(Check)   node with label, > chains
C -> D                       edge; -> -, --> thick, -.-> dotted, <--> both ends
subgraph audit [Audit trail] group with an id and a title
end                          closes a subgraph
note "..."                   chart caption
style R stroke=#c00          per node overrides
```

## Chart document

`Z.DrawEngine.ScriptChart.ChartDoc.pas` carries the full grammar in its unit
header. Shape of it:

```
chart bar                    header: default series type
title: Revenue by region
theme: paper                 light|dark|blueprint|paper|learn(dashboard)
x: Month | category          axis: title | flags | key=value
y: Revenue | zero
table                        inline CSV, header row first
month, revenue, plan
Jan, 120, 100
end
series revenue               one series per line, params after ':'
series plan: type=line; color=#8a8f98; linewidth=1.6; marker=circle
ref: 150 | y | SLA           reference line
note: 2,140 | spike          point annotation
data: sales.csv              table from a CSV beside the script
```

Reading rules worth knowing: only the first `:` splits keyword and value, so a
title keeps its colons; `//` starts a comment outside quotes; `%%` lines are
skipped as mermaid init comments; quoted values keep spaces and commas; unknown
keywords, columns and types are warnings rather than errors.

Themes are applied after all series exist, then colour overrides, then series
without an explicit colour take the theme palette. A `theme:` line in the script
wins over `--theme`; the footer then reports the page theme while the header
button still shows the host palette.

## Base-library corrections made while building this demo

Each was reproduced first, then fixed at the source; none is worked around inside
the demo.

1. **CSV read as ANSI when it is UTF-8 without BOM.** `TChartDataTable.LoadCSVFile`
   used `TStringList.LoadFromFile`, so a Chinese header decoded into mojibake and
   every column lookup failed silently. `Z.DrawEngine.Chart.Base` now owns
   `ChartDecodeTextBytes` / `ChartLoadTextFile` (strip BOM, decide UTF-8 by
   `IsValidUTF8Bytes`, otherwise the system code page), and both the data table
   and the ScriptChart reader use it - one encoding policy in the library.
2. **Category and log axes drew a full-height zero line.** `Chart.Axis.DrawGrid`
   now skips the zero grid line for `casCategory` and `casLog10`.
3. **Documents without a text column lost their x axis.** `DefaultXColumn` only
   accepted a text column, so `day, requests` fell back to row indices and the
   series plotted at `0..N-1` without a warning. It now prefers a text column and
   otherwise takes the first non-y column.
4. **A heatmap whose x and y came from the same column collapsed to a diagonal.**
   The document detects `x == ycat`, picks the first column that is neither axis,
   and warns when it cannot.
5. **Wrapped text lost its remaining words.** In `Layout.inc` (node labels) and
   `Render.inc` (captions) the candidate buffer was never reset after a line
   break, so every later measurement still counted earlier lines and labels
   degenerated into one character per line. Both rebuild the candidate from the
   current line, and captions break at the last space instead of mid-word.
6. **Only five theme names existed for charts.** `TChartTheme.Preset` knows
   `light/dark/blueprint/paper/learn`; this demo owns thirty palettes, so
   twenty-five of them used to render as `light` while the chrome changed.
   `TChart.ApplyThemeObject` and `TScriptChart.ApplyThemeObject` let the host hand
   over a theme it built itself, and this demo now builds every page theme from
   its own registry.

## Verification

- 14 pages captured through `--snapshot-all`, each with `.png`, `.log` and
  `.script.txt`; every log must read `STATUS=OK`.
- Two consecutive batches are byte identical: while a capture is in flight the
  footer prints `parse/draw: see .log` instead of live timings, because a
  millisecond figure would change one antialiased digit between runs. The numbers
  are in the log.
- All Pascal sources here are UTF-8 **with BOM**: `dcc64` reads a BOM-less file
  as CP936, which turns every CJK label into `?` and eats the `#10` inside
  multi-line scripts.
