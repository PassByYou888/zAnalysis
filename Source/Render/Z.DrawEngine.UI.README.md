# Z.DrawEngine.UI — the UI layer for Z.DrawEngine

A complete, self contained unit family: windows, controls, a focus ring, a modal stack and a
virtualised list, drawn by the engine's own primitives and by nothing else.

The units live **in this folder, next to `Z.DrawEngine.pas`, with no subdirectory** — the same
layout the engine already uses for `Z.DrawEngine.Chart.*` and `Z.DrawEngine.Coord3D.*`. The
standalone development copy they were written in is `<demos>\ZUI`; the two trees carry identical files.

Nothing outside this unit family was changed. `Z.DrawEngine.pas` is untouched, which is why the
100+ existing projects are unaffected: a project that adds `<core-lib>\Render` to its unit path (as every
Z.DrawEngine host already does) and never writes `uses Z.DrawEngine.UI.*` sees exactly the pixels it
saw before. The layer is pure addition — no engine unit, no existing demo, no shared include.

## Units

| unit | contents |
| --- | --- |
| `Z.DrawEngine.UI.Types` | pointer and key event records, virtual key codes, caret timing |
| `Z.DrawEngine.UI.Theme` | Dark and Light palettes, spacing, type sizes |
| `Z.DrawEngine.UI.Core` | `TUIView` tree, `TUIPanel`, `TUILabel`, `TUIScene`: hit testing, capture, the focus ring, the modal stack, invalidation |
| `Z.DrawEngine.UI.Widgets` | button, toggle, edit field with selection and clipboard, radio group, slider, progress, group box |
| `Z.DrawEngine.UI.Window` | title bar, close glyph, drag with clamping, resize grip with a minimum size, shadow, content area |
| `Z.DrawEngine.UI.List` | virtualised row list with a real scroll bar |
| `Z.DrawEngine.UI.Popup` | context menu with submenus, window menu bar, keyboard walk and shortcut column, hint bubble |
| `Z.DrawEngine.UI.Combo` | drop-down list: one line face plus a menu used as the popup |
| `Z.DrawEngine.UI.Text` | optional glyph cache: each string rasterised once by the CPU rasteriser and pasted 1:1 by both backends |

Types are shared with the engine, not duplicated: `TUIRect = TDERect`, `TUIPoint = TDEVec`,
colours are `TDEColor`. A host can mix UI and drawing calls without conversions.

## Minimal host

```pascal
uses Z.DrawEngine.UI.Core, Z.DrawEngine.UI.Theme, Z.DrawEngine.UI.Widgets,
     Z.DrawEngine.UI.Window;

Scene := TUIScene.Create(ClientWidth, ClientHeight);
Scene.Theme := TUITheme.Dark;

Win := TUIWindow.Create;
Win.Title := 'HELLO';
Win.Bounds := UIRectWH(40, 40, 480, 300);
Scene.Root.Add(Win);

Btn := TUIButton.Create;
Btn.Name := 'ok';
Btn.Caption := 'OK';
Btn.Bounds := UIRectWH(20, 16, 120, 34);
Btn.OnClick := DoOk;
Win.Content.Add(Btn);
```

Popups are the same idea, one layer up:

```pascal
  uses Z.DrawEngine.UI.Popup;

  Btn.Hint := 'Run the current settings';        { any view may carry a hint }

  Menu := TUIMenu.Create;                        { build once, reuse }
  Menu.AddItem('Apply', DoApply).Shortcut := 'Enter';
  Menu.AddItem('Quit', DoQuit);
  Menu.Popup(Scene, X, Y);                       { takes the modal stack }

  Bar := TUIMenuBar.Create;                      { a bar is a view, not a popup }
  Bar.Bounds := UIRectWH(0, 0, Win.Content.Width, 26);
  Bar.AddMenu('File', FileMenu);
  Win.Content.Add(Bar);                          { host moves its own controls down }

  Tip := TUIToolTip.Create;
  Tip.Attach(Scene);
  { once per frame, right after Scene.Tick }
  Tip.Tick(Dt);
```

A menu closes itself on a command, on Esc, or on the first press outside it; the
press that dismisses it is swallowed, so nothing behind it is clicked by accident.
`Menu.AddSubItem('Theme', SubMenu)` nests one menu in a row: the child opens to the
right on hover or `Right`, `Left` pops back to the parent, and a press outside
closes the whole stack.  TUIMenuBar sits at the top of a window's content area and
opens the menus it owns at its own bottom edge; a press on another title switches
menus instead of closing and reopening.
`TUICombo` puts one line of face and reuses `TUIMenu` as its drop-down, so the
keyboard, the outside press and the modal stack come for free; it reports the
selection **by index**, so two items with the same text never get crossed.
A hint appears after `Tip.Delay` (0.45 s) of the pointer resting on a view whose
`Hint` is set, and is never a hit target.

The core consequences are three, all additive: `TUIScene` calls
`ModalTop.DoOutsidePress(X, Y)` when a press lands outside every modal subtree (default
empty, so dialogs are unchanged); the hit test walks down the modal stack through
modals marked `PassThroughModal` (menus set it, dialogs do not, so a dialog still
blocks everything behind it); and `TUIScene.ForgetSubtree` drops hover, capture
and focus before a subtree leaves the scene, so a host may free a closed menu
safely. `Z.DrawEngine.pas` is still untouched.

Then, once per frame: `Scene.Paint(Engine); Engine.Flush;`
and per input event: `Scene.PointerDown/PointerMove/PointerUp/PointerWheel`,
`Scene.KeyDown/KeyUp/TextInput`, `Scene.Tick(ElapsedSeconds)`.

A modal dialog is `Scene.Root.Add(Dlg); Scene.PushModal(Dlg);`. While it is up every hit outside
its subtree is swallowed, and the ring is moved onto its first tab stop.

Two window facts worth knowing before wiring a host: `ClampToParent` defaults to **True**, so a
dragged window keeps its title bar and 80 px of body inside its parent (set it False for a free
floating frame); and a `TUIWindow` with `Resizable` keeps `MinWidth`/`MinHeight` even when the parent
is smaller, because a frame below its minimum has no grip left to grab.

## The one host rule that costs a day if missed

A dialog must not free itself inside its own click handler. `OnClose` should only record the intent;
the host performs the removal on the next tick, after the event that is still running has returned:

```pascal
procedure TDialogHost.Close;      // called from the dialog's close glyph or a button
begin
  FPending := True;
end;

procedure TDialogHost.Tick;
begin
  if FPending and (FDialog <> nil) then
  begin
    Scene.ClearFocus;
    Scene.PopModal;
    FreeAndNil(FDialog);
    FPending := False;
  end;
  Scene.Tick(0.016);
end;
```

Freeing inside the handler leaves the pointer-down event pointing at a destroyed window; the visible
symptom is a demo that paints fine, still takes the keyboard, and ignores every click afterwards.

## Verification

All three suites are compiled straight from **this** folder (engine and UI units both taken from
`<core-lib>\Render`, so the merge is what is being measured, not the development copy):

| suite | scope | result |
| --- | --- | --- |
| `ui_probe` | control set, theme, focus, capture, modal stack, z-order, clamped drag, list virtualisation, DPI scaler, glyph-cache bookkeeping | **117 assertions, 0 failures** |
| `uiflow` | full interaction flow: typing, selection, clipboard, sliders, resize grip, drop-down | **59 assertions, 0 failures** |
| `uipopup` | menus, submenus to three levels, menu bar, hint bubble, keyboard walk | **91 assertions, 0 failures** |

`ui_probe` returns its failure count as the exit code, so `ui_probe out.png` in a batch step is
enough. The build line used here:

```
fpc -Mdelphi -FuX:\Render -FuX:\h264 -FuX:\LingoFuse\pascal\ZNetV2\source -FuC:\swtest\dual\srcroot \
    -FUC:\swtest\d60\rd1 -oC:\swtest\d60\probe_r.exe <demos>\ZUI\demos\ui_probe\ui_probe.lpr
```

`<core-lib>\h264` is not optional: pointing the path at `<core-lib>\Render` makes the compiler take
`<core-lib>\Render\Z.MemoryRaster.pas` (instead of a prebuilt copy elsewhere), and that unit needs
`Z.h264.Common`. Every other Z.DrawEngine host in the tree carries the same folder.

Frames re-shot from the merged tree (`ui_shell.exe --shot|--shotbar|--shotcombo`) are pixel
identical to the frames shot from the development copy: `q10` and `q11` diff to
`changed=0`, and the menu-bar frame differs only inside the 13x13 px resize grip that was added in
the same batch.

Measured on 900x560, identical scene, both backends: 0.18 % of pixels over tolerance on the control
set, and every one of them is a glyph edge. Text sits on the same rows in both backends - the
remaining difference is glyph *reconstruction*, not placement: the atlas is baked at 28 px, UI text
is drawn at 9..15 px, the software backend minifies with a tapered area gather plus a contrast
curve, and the GL backend has only fixed function `GL_LINEAR`.

## The glyph cache: two backends, one text rendering

`Z.DrawEngine.UI.Text` closes that gap without touching the engine. A string is rasterised **once**
by the same CPU rasteriser the software backend uses, at exactly the size it will be shown, into a
small sheet; both backends then paste the sheet 1:1. Turn it on with

```pascal
UIGlyphCacheReady.Enabled := True;      { or `ui_shell --shot ... --glyphcache` }
```

and nothing else changes: the three text funnels in `Core` route through it, geometry included.

| frame (`--shotcombo`), 900x560 | mean channel delta | pixels over tolerance |
| --- | --- | --- |
| cache **off** (default) | 6.57 | 5.714 % |
| cache **on** | 2.93 | **0.129 %** |

Four details that make it exact rather than approximate:

1. The sheet is a **stencil**: colour constant, coverage in alpha. The rasteriser leaves the
   premultiplied colour behind (`rgb = coverage`), and pasting that straight loses ink by c² -
   measured as 3.5 % of the frame. Writing the colour back flat and keeping only the mask brings
   the ink delta to 0.17 %.
2. The **sub-pixel phase** of the real origin is baked into the sheet (quantised to 1/16 px), so the
   sheet is pasted at a whole pixel but the glyph still lands where the direct path would put it -
   no resampling anywhere.
3. The key is size + colour + phase + text; the cache holds 256 sheets and evicts the least recently
   used, so a field echoing keystrokes cannot grow it without bound.
4. It is **off by default**. Switched off, all three funnels call the engine exactly as before, which
   is why the 100+ existing projects keep their pixels. Switched on, the GL and the software frame
   paste the same sheets.

## DPI

Layout is explicit - the host owns every rectangle - so the library cannot scale a layout it does
not own. What it can do is put the metrics that must grow with the type behind one factor:

```pascal
Scene.Theme := UIThemeDefault.Scaled(1.5);   { metrics x1.5, colours unchanged }
```

`Stroke` stays a hairline (a 1 px frame scaled to 1.5 px would blur in both backends), and every
other metric - the three type sizes, row and title height, padding, gap, toggle box, track, thumb,
minimum sizes - is multiplied. The host multiplies the numbers it feeds `UIRectWH` by the same
factor. `Scaled(1)` returns an identical copy.


## Host clipping

The engine now owns a clip stack, so a host can cut a subtree without touching the widgets:

```pascal
D.PushClip(UI(40), UI(20), UI(200), UI(110));   { device pixels, same space as FillBox }
... draw ...
D.PopClip;
D.ResetClip;                                    { drop the whole stack }
```

`PushClip` intersects with the level below, `PopClip` restores it, `ResetClip` empties the stack, and
an empty stack means "no clip" - the state every existing project is in. The commands travel in the
draw queue, so they take effect in draw order together with the primitives they bound.

What each backend can cut:

| Primitive | Software raster | OpenGL |
|---|---|---|
| `FillRect` | exact | exact (`glScissor`) |
| `DrawPicture`, axis aligned | exact - the destination is cut and the source window moves by the same fraction | exact |
| lines, ellipses, polygons, `DrawText` | all-or-nothing: a primitive whose bounding box misses the box is dropped, one that touches it is drawn whole | exact |

The reason is below the engine: `TMRaster` has no clip rectangle of its own. A filled box is one run
per scan line and can be cut per line; glyphs and hairlines are stamped point by point, so cutting
one in half means rewriting the rasteriser. Turning on the glyph cache closes the gap for text:
a cached string is a picture, and pictures trim exactly on both backends.

`Z.DrawEngine.FMX.pas` and `Z.DrawEngine.SlowFMX.pas` inherit the stack but do not consult it yet,
so on those two backends a pushed clip is tracked and ignored.

Measured (900x560 shell frame, clip `0,0,900,280` and `0,0,450,560`): both backends change pixels
only on the far side of the requested edge - the diff box starts at row 280 for one and column 450
for the other - and nothing inside the clip moves, i.e. the cut is exact and no fragment leaks
across. The software side is covered by 36 assertions in `<workspace>\d61\clipcmp.lpr`
(stack arithmetic, four-edge cuts, pop restore, picture trim with a two-colour texture).


Design notes, the P0-P9 behaviour tables, the backend parity measurements and the build traps are in
`<demos>\ZUI\README.md`. The architecture chapter for the knowledge base is
`<core-lib>\Render\知识库\07_UI体系.md`.

## Painting under the tree: TUIScene.Opaque

Until P13 `TUIScene.Paint` began with `D.FillBox(D.ScreenRect, FTheme.FormBg)`, which made a host
backdrop impossible: a grid, a chart, a video frame or artwork painted before `Paint` was covered in
the same frame. `Opaque` is that fill behind a switch:

* `Opaque := True` is the default and keeps the released behaviour byte for byte - every existing
  page draws exactly what it drew before;
* `Opaque := False` leaves the surface alone, so the tree is composited onto whatever the host put
  there. The six pages 326..331 in `<demos>\Render_Demo` use it for their grid and their clip artwork.

A host that turns it off owns the background: its `PaintBackdrop` must fill the surface (with
`Theme.FormBg` if it wants the old look) before it draws anything else, otherwise the frame shows
whatever the previous frame left there.

Verified by `<workspace>\d63\ot\opaquetest.exe`: with a green backdrop under the scene, the default
route leaves `(10,13,18)` at the centre - the theme's FormBg, i.e. the backdrop was overwritten -
and `Opaque := False` leaves `(0,255,0)`, i.e. the backdrop survived.

## Driving a page from the command line

The demo host in `<demos>\Render_Demo\Common\ZUIDemo.Host.pas` takes

`
page.exe --shot out.png --script "down 114,126;move 114,126;up 114,126"
page.exe --shot out.png --script "down 296,92;text Ada;down 632,376;key 13"
`

Steps are separated by `;` and coordinates are logical scene units (the host multiplies by its
1.25 scale): `down x,y`, `move x,y`, `up x,y`, `rdown x,y` (right button, routed through the
demo's own context-menu hook first), `key code`, `text string`, `wait seconds`, `touch on|off`,
`theme n` (walk the palettes, since a script cannot press F1) and `dump` (print the visible tree
with screen rectangles - the only reliable way for a test to learn where a control really is).
The script runs on the **first timer tick**, not at shot time, so the ticks that follow turn a
synthetic press into real widget state (focus, caret, IME placement) before the still is taken.
The six UI pages were regression tested this way: the modal dialog in 327, the validator in 329,
the bar menu in 330 and the combo drop in 326 were all opened by a script and then compared
against their idle frames.

## P14: layout, palettes, touch, and the ink-metric bug

This pass answered the "make the window system feel finished" list. Everything below is in the
library, not in a demo page.

**Layout.** `TUIView.Anchors` (`[akLeft, akTop]` by default, so every existing page keeps its exact
pixels) decides what a parent resize does to a child. `Align` docks instead: `ualTop`, `ualBottom`,
`ualLeft`, `ualRight` claim a strip in child order and `ualClient` takes the rest, with `Margins`
keeping a docked view off the edge. One pass runs in `SetBounds`, before `DoBoundsChanged`, so a
window's content area is already arranged when the window measures itself.

**Auto size.** `AutoSize` plus `DoAutoSize`: a label fits its text, an edit takes a row height, a
combo takes a row, a list takes `VisibleRowsWanted` rows, a group box takes its stack of rows, and a
window fits the union of its content children (`FitToContent`, also fired by the content's
`OnChildLayout`). `MaxWidth` / `MaxHeight` clamp both a host assignment and the resize grip; the
minimum wins over the parent edge so a frame can always be grabbed back.

**Windows that behave.** A press on the title bar arms a drag and moves nothing until three pixels of
travel, so a click that wobbles does not shift the frame. A double click on the bar maximises to the
parent and restores. The host calls `SetCapture` while the scene holds a view, which is what keeps a
drag alive when the pointer leaves the canvas. `TUIScene.PointerLeave` drops hover but keeps a live
capture.

**Palettes.** `TUIThemes.Named(TUIThemeKind)` returns one of seven schemes - Dark, Light, Midnight,
Solarized Light, High Contrast, Forest, Paper - and `F1` walks them. Metrics are identical across
palettes, so switching never moves a control.

**Touch.** `TUIPointerEvent.Source` (`psMouse`, `psTouch`, `psPen`) tells a widget what is pressing.
`TUIScene.Tick` now walks the tree (`TUIView.DoTick`), which gives the list kinetic scrolling: a
flick keeps moving after the release and decays at `Exp(-6*t)` rows per second. The touch profile
also widens list bars and raises the geometry factor.

**The ink-metric bug (found, not hidden).** `UIDrawTextLeft` places a cell so its *ink* is centred,
which assumes the backend reports ink metrics. `TGDITextRenderer` reported the cell (ascent plus
descent) and pasted the cell at Y, so every string landed 10-15 px above its rectangle. Nothing
clipped, so nobody saw it until windows started clipping their children - then captions looked
chopped. The fix is in the backend: `TextMetrics` unions `GetGlyphOutline` black boxes (exact for
BMP glyphs, i.e. Latin and Chinese) and `Build` offsets `TextOutW` by `-InkTop`. `UITextCellTop` also
clamps a cell into a box shorter than its text, so a too-short label loses a descender instead of
losing its top.

**Shutdown with a popup open (the AV that took a debugger).** A popup such as a combo drop is owned
by one widget but lives as a child of the scene root, and the root frees its children on the way
down. With the drop still open, the root freed the menu first and the owner then freed the same
memory again: two `EAccessViolation` after the last frame, always on the page that had just picked a
row. The stack (gdb, `System._TObject_Free` <- `FreeAndNil` <- `TUICombo.Destroy`) showed it at once.
`TUIScene.Destroy` now walks the modal stack and calls the new `TUIView.Dismiss` (a `TUIMenu` closes
itself) *before* it detaches the tree, so the owner is the only one left holding the object. Any
press after the pick used to hide the bug because it closed the drop; nothing closes it at exit, and
that is exactly the path a person takes when they dismiss a dialog with the X.

**Menus on a touch screen.** `TUIMenu.DoMouseDown` now takes the row under the press. It used to
rely on the hover that a mouse produces before it clicks; a finger produces no hover, so the first
event a row ever saw was the release and the pick fell back to whatever the keyboard had selected.

**The IME candidate window.** `TUIEdit.CaretScreenRect` reports the caret bar the painter draws
(field padding, scroll offset, clamped into the field) without touching paint state, and the host
feeds it to `imm32` through `ZUIDemo.IME`: `ImmSetCompositionWindow` for the pre-edit line and
`ImmSetCandidateWindow` for the list, with the caret excluded so the list opens beside the text. The
two structures disagree about coordinates (composition is client, candidate is screen), and that
conversion lives in the unit, not in every host. Off Windows the unit compiles to a no-op.

**Row height from one measured line, not from a font size.** A row used to be `FontSize * 2.1`
rounded, i.e. a guess about a font the library never looked at. Two pages with the same theme could
therefore differ by a pixel depending on who measured last, and a taller CJK face had its descenders
clipped. The chain is now: `UILineHeight(D, Size)` asks the *painting* backend for the ink height of
`UI_LINE_PROBE` (`Hgjpq中1` - an ascender, a descender, a CJK square and a digit, so no single glyph
can hide a mistake); the theme declares only the air around that line (`RowPad`, `TitlePad`); and
`UICalibrateTheme(Th, D)` turns padding into `RowHeight := Round(Line + 2*RowPad)` and
`TitleHeight := Round(RowHeight + TitlePad)`. A host calls it once per palette, after its measurer
exists. Measured here with Microsoft YaHei UI: 12/13/15/18/20 px give a 14/14/16/19/21 px line, so the
16 px demo type yields `RowHeight=35`, `TitleHeight=41` (touch profile: pads 11/8, `39`/`47`, glyphs
drawn 1.25x). Two consequences worth knowing:

- `TUILabel.DoAutoSize` uses `UILineHeight` too, so a word with a descender and a word without get
  the same height; the page no longer jumps when the sample text changes.
- A window built before it joins a scene measured its chrome through *whatever theme was current in
  the process*. `TUIWindow.AttachScene` now re-runs `DoBoundsChanged` once the scene - and therefore
  the calibrated theme - is known. Without it a calibrated theme left the content one pixel high
  (more at 1.25x).

**Bytes are not characters (found in a demo, fixed where it showed).** Page 328 printed
`Length(Edit.Text)` as "chars". `TUIEdit.Text` is utf8 and the caret is a byte offset on purpose
(slicing, backspace, selection all work on bytes), so typing 中文 reported three characters. The
library already ships `UIUtf8Count` / `UIUtf8Next` / `UIUtf8Prev` in `Z.DrawEngine.UI.Types`; the page
now counts code points and converts the caret before showing it. Any host that prints a position does
the same: `UIUtf8Count(Copy(S, 1, CaretPos - 1)) + 1`.

**`dump` prints the metrics first.** The `dump` verb now writes one `theme=...` line (scheme, scale,
touch, fonts, rows, pads, measured line) before the tree, because a layout that drifted and a font
that drifted look identical when only rectangles are printed.

## Open issues (2026-12-12)

Both issues that were open in the morning are now closed; the evidence is in the P14 section above.

1. ~~Combo drop pick leaves two access violations at shutdown.~~ Fixed: the scene dismisses popups
   before it frees the tree (`TUIScene.Destroy` -> `TUIView.Dismiss`). The stack was taken with gdb
   on a temporary `-gl` build of page 326; the `.lpi` was restored to the standard output settings
   afterwards and the repro (open the drop, pick a row, exit) is clean over repeated runs.
2. ~~The IME composition window is not positioned.~~ Fixed: `TUIEdit.CaretScreenRect` plus
   `ZUIDemo.IME` (`ImmSetCompositionWindow` / `ImmSetCandidateWindow`). A round-trip probe reads the
   placement back out of imm32; the host logs `ime caret x,y wxh placed=TRUE` when
   `ZUI_IME_TRACE` is set. The one thing a machine cannot prove is how a *particular* IME draws its
   list - that needs a human at the keyboard with 微软拼音 or an equivalent.

Still true, and not a defect: an empty directory on an SMB share (`<demos>\render_demo\Temp`) cannot be
removed programmatically, only renamed or moved.

## Limits the six UI pages exposed (open, by design)

1. **Only a window clips its children, and a view clips only its own text.** `TUIView.ClipChildren`
   does the cutting, a window's content turns it on, and a label additionally clips to its own
   rectangle. This is deliberate, not a shortcut: combo drops and popups are children of the *scene*,
   so they are never cut by the frame they came from. A page that needs a clipping panel sets
   `ClipChildren := True` on it (page 331 does).
2. **The Z `Format` ignores the zero flag.** `Format('%02d', [1])` yields `'1'`, not `'01'`;
   width and precision (`%7.2f`) do work. Pad by hand where two digits matter.
3. **Text and lines clip at block granularity in the software backend.** `PushClip` cuts fills,
   pictures and rectangles exactly; a line or a cached text sheet is kept or dropped as a whole block.
   That is what page 331 shows on purpose.
## Where the old copy went

The layer was first merged as a subdirectory `<core-lib>\Render\UI` with `Z.UI.*` unit names. It now lives
here as `Z.DrawEngine.UI.*`; the retired directory was **renamed, not deleted**, to
`<core-lib>\Render\UI_merged_into_Render_20261212` and holds the previous `Z.UI.*` snapshots for reference.
