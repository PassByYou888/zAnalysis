# Z.DrawEngine.LCL.OpenGL

OpenGL presenter for `Z.DrawEngine` on Lazarus/LCL (FPC).  The backend keeps the
same public `TDrawEngineInterface` contract as the mature FMX/VCL presenters;
all actual output goes through OpenGL 1.1 fixed-function calls.  It is not a
Delphi/FMX unit and does not require Delphi.

## Files

```
src\Z.DrawEngine.LCL.OpenGL.pas   backend: TDrawEngineInterface_OpenGL + TDrawEngine_OpenGL
tests\opengl_test.lpi             Lazarus project (all unit paths are relative)
tests\opengl_test.lpr             program: interactive demo by default, --auto test mode
tests\opengl_test_main.pas        automated test form: 80 checks
tests\opengl_test_main.lfm        automated test form resource
tests\opengl_demo_main.pas        interactive demo form: six scenes, toolbar, capture
tests\opengl_demo_main.lfm        interactive demo form resource
build.ps1                         build script: lazbuild for the program, fpc for the unit
tests\lib\                        Lazarus unit output (must exist before the first build)
tests\bin\                        compiler output (opengl_test.exe, unit build objects)
tests\out\frame.png               main command-queue frame captured by the test
tests\out\frame_direct.png        direct-interface primitives captured by the test
tests\out\frame_picture.png       cropped/rotated pictures captured by the test
tests\out\frame_font.png          font pool and Unicode text captured by the test
tests\out\ui_capture.png          default screenshot path of the demo Save PNG button
tests\out\ui_scene_0..5.png       optional per-scene demo captures (development switch)
tests\out\ui_desktop.png          desktop proof that the interactive window stays open
tests\out\test_log.txt            automated test log
tests\out\fatal.txt               fatal exception report (only written on failure)
tests\out\build*.txt              build logs
```

## Requirements

* Lazarus 4.8 / FPC 3.2.2 x86_64-win64 installed at `<Lazarus>` (the toolchain
  paths are hard-coded in `build.ps1`; adjust them if your layout differs).
* The Z repository in `<core-lib>` (`\\fileserver\CoreLibrary`).  The `.lpi`
  contains only relative unit paths (`..\src`, `..\..\..` etc.).
* `LazOpenGLContext` sources under `<Lazarus>\components\opengl`.
* `tests\lib` must exist before the first lazbuild run.  The checked-in
  `tests\lib\readme.txt` keeps the directory present.
* Windows without a GPU driver works too: the implementation targets OpenGL
  1.1 and was verified on `GDI Generic` (software rasterizer).

FPC 3.2.2 cannot resolve Z units through the mapped share root `<core-lib>` or through
`\\fileserver\CoreLibrary`, although both paths are readable.  Build through
`<core-lib>` (the server's local path) or through
`\\fileserver\CoreLibrary`.

## Build

```powershell
& <core-lib>\Render\LCL_Opengl\build.ps1 -Clean -Target test
```

`-Target unit` performs a compile-only check of the backend with plain FPC.
The program is built with `lazbuild`, because the demo and test forms need the
LCL/Lazarus component set.

Two build facts must not be simplified away:

1. `tests\lib` must exist before the first build.
2. Mixing a unit-only compile and a program compile in one `.ppu` directory
   makes FPC 3.2.2 abort with `Internal error 200510011` inside
   `Z.h264.Common.pas`.  `build.ps1 -Target unit` therefore uses its own
   `tests\bin\obj_unit` directory; the Lazarus project owns `tests\lib`.

## Run

```powershell
& <core-lib>\Render\LCL_Opengl\tests\bin\opengl_test.exe
```

That is the **interactive demo** and it does not close by itself.  The window
title is `Z.DrawEngine OpenGL interactive demo`; the toolbar is:

| Control | Action |
| --- | --- |
| `Scene` | `Primitives`, `Pictures`, `Typography`, `Queued commands`, `Transforms`, `Reference vs Agg` |
| `Line width` | 1..8 pixels; affects stroked outlines and dashes |
| `Angle` | 0..359 degrees; also changed by horizontal mouse drag over the GL area |
| `Animate` | increments the angle every 33 ms |
| `Save PNG` | captures the current GL front/back buffer to `tests\out\ui_capture.png` |
| `Self-test` | runs this same executable with `--auto` and reports PASS/FAIL in the status bar |

The status bar shows `scene`, `angle`, `line`, `fps`, font page count, glyph count
and the total number of backend draw calls since startup.

Unattended use is still supported:

```powershell
& <core-lib>\Render\LCL_Opengl\tests\bin\opengl_test.exe --auto
# checks=80 failures=0, RESULT: PASS, exit code 0
```

The development-only scene capture switch opens the real interactive form,
renders the requested scene, saves one PNG and closes:

```powershell
& .\tests\bin\opengl_test.exe --scene=1 --shot=<core-lib>\Render\LCL_Opengl\tests\out\ui_scene_1.png
```

Without `--scene` / `--shot`, the executable never takes an automatic close
path.

## How to use in an application

Add `<core-lib>\Render\LCL_Opengl\src` to the project's unit path and:

```pascal
uses
  Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine, Z.DrawEngine.LCL.OpenGL;

procedure TForm1.FormCreate(Sender: TObject);
begin
  FGL := TDrawEngine_OpenGL.Create(Self);
  FGL.Parent := Self;
  FGL.Align := alClient;
  FGL.ClearColor := DEColor(0.06, 0.07, 0.09, 1);
  FGL.OnRender := @RenderScene;
end;

procedure TForm1.RenderScene(Sender: TObject);
begin
  FGL.Engine.FillBox(RectV2(20, 20, 220, 120), DEColor(0.2, 0.8, 0.3, 1));
  FGL.Engine.DrawText('Hello Z.DrawEngine', 24, RectV2(20, 140, 400, 180),
    DEColor(1, 1, 1, 1), False);
  FGL.Engine.DrawPicture(MyRaster, RectV2(0, 0, MyRaster.Width, MyRaster.Height),
    RectV2(300, 20, 500, 200), 1);
end;
```

The control clears the framebuffer, calls `OnRender`, flushes the engine and
swaps buffers.  Do not call `Flush` yourself inside `OnRender`.

Key members of `TDrawEngine_OpenGL`:

| Member | Meaning |
| --- | --- |
| `Engine: TDrawEngine` | queue drawing commands here |
| `GLInterface: TDrawEngineInterface_OpenGL` | backend, diagnostics, capture |
| `OnRender: TNotifyEvent` | queue the frame (after clear, before flush) |
| `OnAfterRender: TNotifyEvent` | after flush, before `SwapBuffers` |
| `Render` / `RenderAndPresent` | draw without / with buffer swap |
| `CaptureToRaster(Dst, FlipVertical)` | read the framebuffer into a BGRA raster; makes the control context current |
| `ClearColor`, `AutoClear`, `InvalidateGL` | presentation options |

Backend diagnostics: `LastGLError`, `GLErrorCount`, `LastErrorText`,
`LastPrimitive`, `LastPolygonTessellator` (`GLU` or `ear-clip-fallback`),
`GlyphCount`, `FontPageCount`, `DrawCallCount`, `MaxTexture`, `FontPageSize`,
`TextCoordinate` (identical record layout to `TDrawEngine_Raster.TextCoordinate`).

## Design decisions

### OpenGL 1.1 only

`GL_MAX_TEXTURE_SIZE` on `GDI Generic` is 1024, non-power-of-two textures are
rejected with `GL_INVALID_VALUE`, `GL_CLAMP_TO_EDGE` does not exist and
`GL_BGRA` uploads are unreliable.  The backend therefore uses POT textures,
`GL_CLAMP`, `GL_RGBA` uploads with an explicit BGRA to RGBA swap on the CPU, and
no shaders, `GL_COMBINE` or multitexture.

### Text

`Z.MemoryRaster`'s built-in bitmap font (Tahoma, 28 px, 5811x8704 atlas) cannot
become one GL texture.  Each used glyph is copied into a dynamic pool of
**256x256 RGBA** textures:

* every pool texture is exactly `GL_FONT_PAGE_SIZE = 256`; a page is created
  only when the shelf allocator cannot satisfy a glyph, and pages are never
  resized.  A glyph that does not fit is reported instead of silently growing
  the texture (`FontPageSize` exposes the actual allocated size for tests);
* texel = `(255, 255, 255, coverage)`, drawn with `glColor` + `GL_MODULATE`;
  a luminance-alpha texture would square the coverage during blending;
* a one pixel transparent border avoids `GL_LINEAR` bleeding;
* glyph pixel size is `(w+1) x (h+1)` and the source rect starts at `(X, Y)`,
  matching `TFontRaster.ComputeDrawBoundBox`;
* the glyph quad samples the page with its own normalized UV rectangle
  (`U0/V0/U1/V1`), so consecutive characters may come from different pages
  inside one `DrawText` call;
* pen position is `TFontRaster.ComputeDrawCoordinate(Text, Round(x), Round(y),
  RotateVec, Angle, Size, ...)`, the same integer snapping as
  `TDrawEngine_Raster`;
* font size is never rebuilt; the 28 px coverage is scaled by `Size / FontSize`,
  which is also what `TMRaster.TextSize` does.

The embedded font on this machine contains ASCII, CJK and full-width
punctuation, but no Latin-1 block (`ValidChar` is false for U+00A0..U+00FF).
The automated test selects supported non-ASCII code points from the BMP at run
time instead of hard-coding an accented range.

Text is iterated through `TUPascalString` by character.  This matters for UTF-8:
see the base-library note below.

### Strokes and polygons (mature-engine semantics)

Driver line width and stipple are only hints on OpenGL 1.1 and are clamped or
ignored by some implementations.  `DrawLine`, `DrawRect`, `DrawEllipse` and
`DrawDotLine` therefore emit an explicit triangle band with miter joints:

* width is `max(1, FLineWidth)` and is always the painted width;
* the miter offset is the angle bisector, capped at four half-widths, matching
  Agg's default miter limit;
* closed paths also miter the first/last corner;
* `DrawDotLine` generates real dash quads (`dash = max(2, 2*w)`,
  `gap = max(2, 1.5*w)`) rather than relying on `GL_LINE_STIPPLE`.

`FillPolygon` uses the Windows GLU tessellator with
`GLU_TESS_WINDING_NONZERO`, matching Agg's default non-zero fill rule.  The
begin/end/vertex/combine/error callbacks are registered explicitly; self
intersections produce combine vertices that are freed after
`gluTessEndPolygon`.  A small ear-clipping fallback remains only for a runtime
without `glu32.dll`; `LastPolygonTessellator` records which path ran.

Ellipses are polygonal approximations with 32..256 segments.  `FillEllipse`
emits an explicit triangle list rather than `GL_TRIANGLE_FAN`: the GDI Generic
1.1 driver produced a stray pale colour wedge for one fan configuration, while
the triangle list is deterministic and equally cheap at these segment counts.

### Pictures

`TMRaster` content is uploaded lazily in POT tiles of
`min(GL_PICTURE_TILE_LIMIT=1024, GL_MAX_TEXTURE_SIZE)` pixels with a replicated
one-pixel border.  The 1024 cap is a hard memory bound even on a 16K driver.
The destination mapping uses the parallelogram of `TV2Rect4`
(`LT + u*(RT-LT) + v*(LB-LT)`), exact for rotated destination rectangles.

Axis-aligned source crops are clipped against the raster and keep the original
source extent for UV mapping: a crop starting outside the image draws only the
intersection and leaves the rest of the destination at the background colour.
A **rotated source** rectangle is supported only when its bounding box fits one
tile; otherwise `DrawPicture` reports `rotated source outside image bounds` or
`rotated source spans multiple texture tiles` and draws nothing.

Texture ownership:

* `TDETexture_OpenGL` keeps tiles on the texture object and is installed as
  `DefaultTextureClass` while the unit is loaded.
* Rasters that are not `TDETexture_OpenGL` go through a pointer-keyed cache
  (`TMRaster.IsChanged` invalidates it).  Because `TCore_Object` has no free
  notification, a caller that frees such a raster should call
  `GLInterface.Invalidate_Texture(raster)`.
* Tiles are re-uploaded when the GL context token changes.

### State, clipping, coordinates

`BeginDraw` sets `glViewport(0,0,W,H)`, an orthographic projection
`(0,0)-(W,H)` with y growing down, identity modelview, blending
`SRC_ALPHA/ONE_MINUS_SRC_ALPHA`, and the scissor rect.  `SetSize` is the logical
clip size; the projection always keeps 1 unit = 1 pixel.

`DrawRect`/`FillRect` use `TV2Rect4.Init(r, Angle)` so rotation matches the
engine.

### Lifetime and capture

`TDrawEngine_OpenGL.Destroy` frees engine-owned textures while its context is
current, then releases pool/picture tiles.  `CaptureToRaster` makes the control
context current itself, so it is safe to call outside `OnAfterRender` as long as
the control has a native handle.  GL names are never deleted without a current
context.

### Error handling

GL errors are recorded (`LastGLError`, `GLErrorCount`, `LastErrorText`,
`LastPrimitive`) instead of raised, because `TDrawEngine.Flush` swallows
exceptions (see below).  A failed capture returns `False`.

## Test coverage

`opengl_test.exe --auto` creates a visible 640x480 control and renders four
independent test frames, each read back with `glReadPixels(GL_RGBA)`, converted
to BGRA top-down and saved:

1. `frame.png` - `TDrawEngine` command queue: fills, rotated fills, alpha, boxes,
   raster pictures, `TDETexture`, a tiled 1200x60 image, text, ellipses and a
   concave U polygon;
2. `frame_direct.png` - direct backend calls: stroked line/rect/ellipse,
   real dashes, filled ellipse, concave U and a self-intersecting five-point
   star filled through GLU;
3. `frame_picture.png` - source crops, a crop across all four quadrants,
   rotated destinations, rotated sources with transparent corners, rotated
   source plus destination, non-uniform scaling and an out-of-bounds crop;
4. `frame_font.png` - printable ASCII, supported non-ASCII UTF-8, rotated text
   and the 256x256 font pool across several pages.

The run validates 80 conditions and exits with code 0/1; it never needs user
interaction.  Current result on this machine:

```
checks=80 failures=0
RESULT: PASS
```

Notable checks:

* background, solid fill, rotated fill, 50% alpha blend, ellipse;
* direct stroked line width 6 paints six rows; line width 3 paints three
  columns; dot line produces separated dashes;
* four picture quadrants, `TDETexture` path, a 1200x60 image across two tiles,
  rotated destination, rotated source, and an out-of-bounds crop that keeps
  `(405,335)` background and `(450,360)` red;
* concave polygon arm filled while notch stays background;
* self-intersecting five-point star core is filled, outside AABB corner stays
  background, and `LastPolygonTessellator='GLU'`;
* white text and rotated yellow text produce the expected pixel counts;
* `TextCoordinate` has one entry per character (136 including 24 CJK/full-width
  code points), not per UTF-8 byte;
* glyph `DrawBox` and `BoundBox` are bit-identical to `TDrawEngine_Raster` for
  the ASCII strings;
* `GetTextSize` equals `TFontRaster.TextSize * Size/FontSize`;
* font pages report `FontPageSize=256x256`, 4 pages, 119 glyphs;
* no GL errors and no deferred backend error.

### Interactive demo evidence

Default launch leaves a live, operable window; a desktop capture is saved as
`tests\out\ui_desktop.png`.  The six scenes are also captured by the
development switch into `tests\out\ui_scene_0..5.png`:

* `0 Primitives`: filled/outlined/rotated rectangles, thick and thin lines,
  dashes, filled/outlined ellipses, a concave U and a self-intersecting star;
* `1 Pictures`: full/center-cropped/rotated pictures, a rotated diamond source,
  a wide non-uniform picture and a rotated checkerboard with alpha;
* `2 Typography`: ASCII, a coloured accent line, CJK/full-width UTF-8, centered
  heading/body, rotated text and live page/glyph counters;
* `3 Queued commands`: the same primitives and pictures through
  `TDrawEngine`'s command queue, including a queued rotated text command;
* `4 Transforms`: an animated ring of twelve alpha squares plus eight rotating
  checkerboard pictures, phase controlled by the angle/drag;
* `5 Reference vs Agg`: the same primitive set drawn side by side by
  `TDrawEngine_Raster` (CPU Agg) and by the OpenGL backend, for visual
  comparison of fills, outlines, ellipses, polygons, text and pictures.
  The reference surface is created with the plain `TDETexture` class and the
  OpenGL default texture class is restored immediately afterwards.

## Known limitations

* Single threaded: all drawing must happen on the GUI thread with the control's
  context current (the control handles `MakeCurrent` in `Render`).
* The backend assumes `SetSize` has origin `(0,0)`, which is what
  `TDrawEngine.SetDrawBounds` emits.
* Rotated source rectangles spanning several tiles are rejected instead of
  being stitched.
* Ellipses are polylines; very large radii are capped at 256 segments.
* Text supports BMP code points only; surrogate pairs (non-BMP) are skipped.
* The font pool grows on demand and has no eviction.  A glyph larger than a
  256x256 page is skipped with a status message.
* The embedded raster font has no Latin-1 block: accented Western text decodes
  correctly but produces no glyph quads.  CJK and full-width punctuation are
  present.
* `DefaultTextureClass` is process global.  The unit installs its class in
  `initialization` and restores `TDETexture` in `finalization`; call
  `Install_GL_Default_Texture_Class` / `Uninstall_GL_Default_Texture_Class`
  when switching backends at runtime.
* No `.lpk` package is shipped; add `src` to the project's unit path.

## Base library problems found (reported, not worked around silently)

1. **`TDrawEngine.Flush` swallows every exception.**  In `Z.DrawEngine.pas`
   (`procedure TDrawEngine.Flush`, around line 8957) the whole body is wrapped
   in `try ... except end` with an empty handler.  A backend exception aborts
   the rest of the frame and leaves the command queue half processed.  At
   minimum the handler should report class/message through `DoStatus`; a debug
   build should re-raise.

2. **`TDrawEngine_Raster.DrawText` indexes UTF-8 by byte.**  Around line 4861 it
   fills the per-character record with `info.C := Text[FirstCharPos + i]`.
   Under FPC `SystemString` is UTF-8, so Chinese text records stray bytes and can
   split code points.  The OpenGL backend indexes through `TUPascalString`.

3. **`TDrawEngine_Raster.DrawDotLine` draws a solid line.**  Around line 4793 it
   calls the same `FMemory.LineF(..., True)` as `DrawLine`; the last parameter
   is not a dash flag.  The FMX backend and this OpenGL backend draw real dashes.

4. **`TMRaster.FillEllipse(<repos> TRectV2)` calls `DrawEllipse`.**  Around line 3495
   in `Z.MemoryRaster.RasterClass.inc`, the overload fills with the outline
   routine instead of the fill routine.  Not exercised by this OpenGL backend,
   but it can produce empty ellipses in code that uses the raster primitive.

5. **Build tooling:** FPC 3.2.2 cannot resolve units through `<core-lib>` or
   `\\fileserver\CoreLibrary`; use `\\fileserver\CoreLibrary` or `<core-lib>`.
   Mixing unit-only and program builds in one `.ppu` folder triggers
   `Internal error 200510011`; separate output directories avoid it.

If any of these is fixed in the base library, re-run the automated test: the
glyph-box and pixel checks will catch changed layout or colours.

## Installing the control in the Lazarus IDE

`Z.DrawEngine.LCL.OpenGL.pas` only declares `procedure Register` (palette page
`Z DrawEngine LCL`, class `TDrawEngine_OpenGL`).  A form that contains the
control streams fine at run time because each demo form registers the class
itself, but the **form designer** needs the class registered inside the IDE.
That is what the package next to this file is for:

| file | role |
| --- | --- |
| `ZDrawEngineLCLOpenGL.lpk` | design-time + run-time package, requires `LCL` and `LazOpenGLContext` |
| `ZDrawEngineLCLOpenGL.pas` | generated by the package manager, do not edit |
| `lib\<cpu>-<os>\<widgetset>\` | package build output (`UnitOutputDirectory`) |

Install it once:

1. IDE: *Package -> Open Package File* -> `ZDrawEngineLCLOpenGL.lpk`,
   then *Use -> Install*, confirm the IDE rebuild, restart the IDE.
   Or from a shell: `lazbuild ZDrawEngineLCLOpenGL.lpk --add-package`,
   then `lazbuild --build-ide=`.
2. `TDrawEngine_OpenGL` then appears on the `Z DrawEngine LCL` palette page and
   `.lfm` files that contain it open in the designer.

Relative search paths in the package (`..` and `..\..`) point at
`<core-lib>\Render` and `<core-lib>`, so the package resolves the Z units without absolute
paths as long as it stays in this directory.

Note: the IDE has to be rebuilt after installing, and the shipped
`lazarus.exe` is stripped.  A plain `lazbuild --build-ide=` writes an
unstripped executable (300+ MB); strip it afterwards with
`fpc\3.2.2\bin\x86_64-win64\strip.exe --strip-all lazarus.exe`.

### External assembly objects (`Z.MD5`)

`Z.MD5.pas` links two prebuilt objects:

```pascal
{$L .\Z.MD5_32.obj}   // win32
{$L .\Z.MD5_64.obj}   // win64
```

The compiler records the name `.\Z.MD5_64.obj` inside `Z.MD5.ppu`; when a
program is linked later from a cached `.ppu`, the linker resolves that name
through the **unit search path**, so it only finds the object while the
directory that holds it (`<core-lib>`, i.e. `<workspace>\rootlink`) is reachable.  If that
drive is temporarily unavailable, the IDE rebuild stops with:

```
Warning: (9011) Object .\Z.MD5_64.obj not found, Linking may fail !
Error: Can't open object file: .\Z.MD5_64.obj
```

Because this package's output directory is on the compiler's unit path, the
two objects are kept next to the `.ppu` as a fallback — they are what makes the
IDE rebuild independent of `<core-lib>`.  Do not delete them:

* `lib\<cpu>-<os>\<widgetset>\Z.MD5_32.obj`
* `lib\<cpu>-<os>\<widgetset>\Z.MD5_64.obj`

If the output directory is wiped, copy them back from `<core-lib>` before the next IDE
rebuild.  The proper library-side fix is to stop depending on an external
object at link time (inline the transform as an `asm` block inside the unit, or
have the unit copy its objects into the output directory), because as long as
`Z.MD5.pas` ships `{$L .\...}` any consumer that reuses a cached `.ppu` inherits
the same drive dependency.
