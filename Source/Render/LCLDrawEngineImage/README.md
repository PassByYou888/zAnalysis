# LCLDrawEngineImage

LCL/FPC library for presenting a `TDrawEngine_Raster` directly through `TImage.Picture.Bitmap.RawImage.Data`.

## Files

- `src/Z.DrawEngine.LCL.Image.pas`: `TDrawEngineLCLImage`.
- `tests/image_test.lpr`: FPC/LCL test program.
- `LCLDrawEngineImage.lpk`: Lazarus package.
- `build.ps1`: package and test build entry point.

## API

- `TDrawEngineLCLImage.Image`: attached `TImage`; the library does not own it.
- `TDrawEngineLCLImage.Engine`: the `TDrawEngine` used for drawing commands.
- `TDrawEngineLCLImage.Rasterization`: the `TDrawEngine_Raster` instance.
- `TDrawEngineLCLImage.Bitmap`: the current `TImage.Picture.Bitmap`, or `nil` after detach.
- `TDrawEngineLCLImage.SetSize`: sizes `Picture.Bitmap`, rebuilds the raw mapping, and sets the engine size.
- `TDrawEngineLCLImage.BeginFrame`: prepares the surface and queues the engine draw bounds before drawing commands.
- `TDrawEngineLCLImage.Render`: wraps drawing in `TBitmap.BeginUpdate(False)` and `TBitmap.EndUpdate(False)`, remaps `RawImage.Data`, flushes, and invalidates `TImage`.
- `TDrawEngineLCLImage.Detach`: releases the image reference without freeing the image.
- `TDrawEngineLCLImage.LastRenderOK`: reports the result of the library-level render operation.
- `TDrawEngineLCLImage.LastError`: reports the last library-level error.
- `TDrawEngineLCLImage.RenderCount`: diagnostic counter.

## Required drawing order

```pascal
Presenter.BeginFrame;
Presenter.Engine.FillBox(...);
Presenter.Engine.DrawBox(...);
Presenter.Render;
```

`Render` remaps the raw pointer after `BeginUpdate(False)` because `UnshareImage` can replace the shared image. It calls `SetSize`, not `SetDrawBounds`, after the command queue has been populated. `SetDrawBounds` appends a `dctSetSize` command and must be called before drawing commands.

## Build and test

```powershell
.\build.ps1
```

`build.ps1` compiles the Lazarus package with `lazbuild`, compiles the test with FPC 3.2.2, runs the test, and fails unless the test output contains `PASS`. Both package and test builds use `ObjFPC` syntax mode.

The test verifies direct RawImage mapping, cached bitmap handle invalidation, and surface rebuild after resize.

## ZBase prerequisite

`..\ZBase` is a source mirror of the Z base units from `<core-lib>`. FPC 3.2.2 does not resolve `-FuX:\` as a unit search path on this machine, so the package and test build against `..\ZBase` instead. `ZBase` contains the upstream `.pas`, `.inc`, and `Z.MD5_64.obj` files. Refresh it whenever the Z base sources change.

The package also expects `..\Z.DrawEngine.pas`, `..\Z.MemoryRaster.pas`, and `..\..\h264`.

## Base library issues found

- `TDrawEngine.Flush` contains a bare `except end`. Drawing failures are silently swallowed and cannot be detected through `LastRenderOK`.
- `TDrawEngine.SetDrawBounds` queues a `dctSetSize` command. If called after drawing commands, the queued resize runs after the draw commands and clears the surface.
- `TImage.Picture.Bitmap` uses a cached GDI handle. Writing only to `RawImage.Data` is not enough; `BeginUpdate(False)` and `EndUpdate(False)` are required.
