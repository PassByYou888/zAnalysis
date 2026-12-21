# 283 - Classifier evidence

`_283_Chart_Classifier` presents one model report three ways: ranking quality as
an ROC curve, errors as a confusion-matrix heatmap, and per-class precision,
recall and F1 as grouped bars.

## Cards

| Card | Chart | What it shows |
| --- | --- | --- |
| 01 Ranking quality | roc | unit-box axes, AUC text for Model A, fill under the curve, diagonal, operating-point reference and note |
| 02 Confusion matrix | heatmap | predicted versus actual category axes, nine cells, in-cell counts, colour ramp |
| 03 Per-class scorecard | bar | grouped precision / recall / F1 bars, explicit 0..100 range, goal reference |

## What this page demonstrates

- `roc` defaults to a unit box; `showauc=true` measures the area. Model A uses
  `fill=1` with `fillalpha=0.16`, Model B is a line with circular markers.
- Only Model A asks the renderer for the AUC caption. Two requests would print
  both numbers into the same corner and the second would erase the first, so
  Model B carries its value in the series name (`Model B (0.718)`) instead.
  That number is the area actually measured for that curve.
- A vertical reference at FPR 0.10 marks the operating threshold and the
  annotation at (0.10, 0.72) labels that point.
- `heatmap` uses the X column as the predicted category, `ycolumn=actual` as the
  row category and the numeric column as the cell value. `showvalues`,
  `cellborder`, `fontsize` and `valueformat` are all exercised.
- The metric bars are grouped (`barwidth=0.52`), not stacked. The Y axis is
  pinned to 0..100 and the dashed goal line is a reference, not a series.

## Files

| File | Purpose |
| --- | --- |
| `_283_Chart_Classifier.dpr` | FMX entry point |
| `_283_Chart_Classifier.dproj` | relative search paths, `..\Binary` output, `..\Temp` DCUs |
| `ClassifierForm.pas` / `ClassifierForm.fmx` | minimal FMX form |
| `ChartDemo.Page.Classifier.pas` | page identity and the three report cards |
| `..\Common\ChartDemo.Common.pas` | `TDemoPage`, theme registry, drawing helpers |
| `..\Common\ChartDemo.Host.pas` | chrome, backends, keys, exit artefacts |

## Run

```bat
_283_Chart_Classifier.exe
_283_Chart_Classifier.exe --auto=40 --mode=raster --theme=github
```

Keys: `T` / `Shift+T` cycle themes, the footer THEME / RASTER / HARDWARE / SNAP / CLOSE buttons do the same with a mouse, `R` and
`H` switch backend, `S` writes the PNG and log on demand, `Esc` closes and
writes the exit artefacts. Build instructions, the data file format and the
thirty-theme table live in `..\Common\README.md`.

## Expected result

`charts=3` and `ok=true`. The ROC legend should show one AUC figure, on the
Model A row; a second figure in the same corner is the defect this page avoids.
