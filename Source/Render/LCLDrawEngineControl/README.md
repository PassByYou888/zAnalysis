# LCLDrawEngineControl

LCL/FPC library for presenting a `TDrawEngine_Raster` through an LCL `TBitmap` and a `TCustomControl`.

## Files

- `src/Z.DrawEngine.LCL.Control.pas`: `TDrawEngineLCLBitmap` and `TDrawEngineLCLControl`.
- `tests/control_test.lpr`: FPC/LCL test program.
- `LCLDrawEngineControl.lpk`: Lazarus package.
- `build.ps1`: package and test build entry point.

## API

- `TDrawEngineLCLControl.Engine`: the `TDrawEngine` used for drawing commands.
- `TDrawEngineLCLControl.Rasterization`: the `TDrawEngine_Raster` instance.
- `TDrawEngineLCLControl.Bitmap`: the output `TBitmap`.
- `TDrawEngineLCLControl.BeginFrame`: prepares the bitmap and queues the engine draw bounds before drawing commands.
- `TDrawEngineLCLControl.Render`: prepares the surface, flushes the command queue, and invalidates the control.
- `TDrawEngineLCLControl.PaintToCanvas`: renders the current bitmap to an arbitrary `TCanvas`.
- `TDrawEngineLCLControl.LastFlushOK`: reports the result of the library's bitmap copy.
- `TDrawEngineLCLControl.LastError`: reports the last library-level error.
- `TDrawEngineLCLControl.FlushCount`: diagnostic counter for the copy operation.

## Required drawing order

```pascal
Control.BeginFrame;
Control.Engine.FillBox(...);
Control.Engine.DrawBox(...);
Control.Render;
```

`Render` uses `TDrawEngine.SetSize`, not `SetDrawBounds`, because `SetDrawBounds` appends a `dctSetSize` command. Calling `SetDrawBounds` after drawing commands can clear the surface during the flush. Use `BeginFrame` when explicit draw bounds are required.

## Build and test

```powershell
.\build.ps1
```

`build.ps1` compiles the Lazarus package with `lazbuild`, compiles the test with FPC 3.2.2, runs the test, and fails unless the test output contains `PASS`. Both package and test builds use `ObjFPC` syntax mode.

The test verifies the raster buffer, `TBitmap` copy, `TCustomControl` canvas path, window `PaintTo` path, and surface rebuild after a control resize.

## ZBase prerequisite

`..\ZBase` is a source mirror of the Z base units from `<core-lib>`. FPC 3.2.2 does not resolve `-FuX:\` as a unit search path on this machine, so the package and test build against `..\ZBase` instead. `ZBase` contains the upstream `.pas`, `.inc`, and `Z.MD5_64.obj` files. Refresh it whenever the Z base sources change.

The package also expects `..\Z.DrawEngine.pas`, `..\Z.MemoryRaster.pas`, and `..\..\h264`.

## Base library issues found

- `TDrawEngine.Flush` contains a bare `except end`. Drawing failures are silently swallowed and cannot be detected through `LastFlushOK`.
- `TDrawEngine.SetDrawBounds` queues a `dctSetSize` command. If called after drawing commands, the queued resize runs after the draw commands and clears the surface.
- `TDrawEngine_Raster.Flush` is an empty method by design; this library overrides it to copy `Memory` to the LCL bitmap.
