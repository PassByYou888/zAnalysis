# 284 - Financial views

`_284_Chart_Financial` shows market-style series on category axes: OHLC candles
with a moving average, stacked traded volume, an equity band around an explicit
base and a negative drawdown area.

## Cards

| Card | Chart | What it shows |
| --- | --- | --- |
| 01 OHLC and moving average | candle + line | open/high/low/close columns, mixed up/down colours, MA5 line, support reference, breakout note |
| 02 Traded volume | bar | stacked buy and sell bars on a category axis, average reference |
| 03 Equity curve | area | `base=94`, a band around the opening balance instead of a fill from zero, opening and event references |
| 04 Drawdown and risk | area | negative values, `base=0`, zero at the top of the plot, risk-limit reference |

## What this page demonstrates

- Candle columns are named by parameters (`open`, `high`, `low`); the series Y
  column is `close`. `upcolor` and `downcolor` are explicit so the candles keep
  their meaning on every theme.
- The candle bodies range over 2.4 to 2.6 points with 0.8 to 0.9 point wicks, so
  a rising body is visibly different from a falling one at card size.
  `bodywidth` and `wickwidth` control the geometry.
- The MA5 line is a second series on the same category axis, not a bitmap
  overlay.
- Volume bars use `stacked=true`, `barwidth=0.72` and `barborder=true`. The
  dashed average line is a reference.
- An area series with a non-zero `base` must be a band: the renderer draws from
  the base to the value and feeds the base into the y range. This page relies on
  that, so card 03 needs no hand-written `YAxis.SetRange`; the band is centred
  by the range it reports.
- The drawdown values are negative with `base=0`; the auto range therefore keeps
  zero at the top of the plot and the whole card reads as a descending area.

## Files

| File | Purpose |
| --- | --- |
| `_284_Chart_Financial.dpr` | FMX entry point |
| `_284_Chart_Financial.dproj` | relative search paths, `..\Binary` output, `..\Temp` DCUs |
| `FinancialForm.pas` / `FinancialForm.fmx` | minimal FMX form |
| `ChartDemo.Page.Financial.pas` | page identity and the four financial cards |
| `..\Common\ChartDemo.Common.pas` | `TDemoPage`, theme registry, drawing helpers |
| `..\Common\ChartDemo.Host.pas` | chrome, backends, keys, exit artefacts |

## Run

```bat
_284_Chart_Financial.exe
_284_Chart_Financial.exe --auto=40 --mode=hardware --theme=slate
```

Keys: `T` / `Shift+T` cycle themes, the footer THEME / RASTER / HARDWARE / SNAP / CLOSE buttons do the same with a mouse, `R` and
`H` switch backend, `S` writes the PNG and log on demand, `Esc` closes and
writes the exit artefacts. Build instructions, the data file format and the
thirty-theme table live in `..\Common\README.md`.

## Expected result

`charts=4` and `ok=true`. In card 03 the equity curve must sit in the upper half
of its box with a filled band under it; a curve that runs off the top of the box
means the area base is being added to the value again.
