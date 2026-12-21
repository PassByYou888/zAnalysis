# 286 - Chart theme laboratory

`_286_Chart_ThemeLab` is the visual proof page for the thirty-theme registry. It
paints three charts and one audit panel, and all four react to the live theme.

## Cards

| Card | Chart | What it shows |
| --- | --- | --- |
| 01 Six semantic series | line | six lines, one per semantic palette role, with a midline reference |
| 02 Role bars | bar | one category and six grouped series, proving role colours survive a bar renderer |
| 03 Palette slices | pie | no explicit slice colours, so the active theme palette reaches every slice |
| 04 Surface and contrast | audit | chrome surface ladder, ink-on-surface contrast ratio and the current registry name |

Cards 01-03 go through the normal `TChart` facade; card 04 is a direct
`TDrawEngine` painter, which is why it can show live colour chips and computed
ratios instead of a chart.

## What this page demonstrates

- Every theme carries a complete chrome set and a chart palette; the registry in
  `ChartDemo.Common.pas` keeps both halves in one record so they cannot drift.
- `TDemoPage.RefreshTheme` is virtual and this page overrides it: the six lines
  and the six bars are re-tinted from the semantic roles on every switch. Sample
  themes that differ in brightness show the change immediately, which is what
  makes this page a test rather than a screenshot.
- The pie card omits explicit colours, so `SetDefaultColor` pulls the active
  theme palette directly.
- `ContrastRatio` uses relative luminance and the WCAG `(L1 + 0.05) /
  (L2 + 0.05)` formula; the audit prints ink-on-surface for each surface.
- Page typography is applied after the theme assignment, so switching never
  resets the text sizes this page tuned.

## Files

| File | Purpose |
| --- | --- |
| `_286_Chart_ThemeLab.dpr` | FMX entry point |
| `_286_Chart_ThemeLab.dproj` | relative search paths, `..\Binary` output, `..\Temp` DCUs |
| `ThemeLabForm.pas` / `ThemeLabForm.fmx` | minimal FMX form |
| `ChartDemo.Page.ThemeLab.pas` | page identity, three charts, audit painter, `RefreshTheme` override |
| `..\Common\ChartDemo.Common.pas` | `TDemoPage`, the thirty-theme registry, drawing helpers |
| `..\Common\ChartDemo.Host.pas` | chrome, backends, keys, exit artefacts |

## Run

```bat
_286_Chart_ThemeLab.exe
_286_Chart_ThemeLab.exe --auto=40 --mode=raster --theme=paper
```

Keys: `T` / `Shift+T` cycle themes, the footer THEME / RASTER / HARDWARE / SNAP / CLOSE buttons do the same with a mouse, `R` and
`H` switch backend, `S` writes the PNG and log on demand, `Esc` closes and
writes the exit artefacts. Build instructions, the data file format and the
thirty-theme table live in `..\Common\README.md`.

## Expected result

`charts=3` and `ok=true`. Switch from `learn` to `paper`: the six line colours
and the six bar colours must both change, and the audit panel must report a
contrast ratio above 4.5 for body ink.
