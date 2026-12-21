{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : 8-bit flood fill with optional barrier mask.         * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/floodfill.cpp, the 8-bit single channel * }
{ * floodFill path. The region grows from one seed through 4 or 8 neighbours.    * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ * - FixedRange compares every candidate with the seed pixel. Floating range    * }
{ *   compares it with the pixel it was reached from, which is the OpenCV        * }
{ *   neighbourhood rule. LoDiff and UpDiff are independent byte tolerances:     * }
{ *   (candidate - reference) must lie in [-LoDiff, +UpDiff].                    * }
{ * - The destination starts as a copy of the source; only the connected region  * }
{ *   is overwritten. Src and Dst may alias: an internal source copy keeps the   * }
{ *   comparison values stable while the destination is written.                 * }
{ * - A same-size binary mask blocks pixels whose mask byte is true, including a * }
{ *   true seed. The mask is read only; this port has no output-mask mode and no * }
{ *   FLOODFILL_MASK_ONLY flag.                                                  * }
{ * - The returned rectangle is half open [Left, Right) x [Top, Bottom), same    * }
{ *   convention as TRect in this library. An empty or out-of-bounds seed gives  * }
{ *   Area 0 and a zero rectangle, and leaves Dst as a copy of Src.              * }
{ * - The colour wrapper applies the same tolerance to each of R, G, B and A.    * }
{ *   Alpha is filled like any other channel.                                    * }
{ *                                                                              * }
{ * Deviations, deliberate and visible in the output                             * }
{ * - Breadth-first queue instead of OpenCV's scanline stack. The resulting      * }
{ *   region and rectangle are identical; only the visit order differs.          * }
{ * - The mask is a Boolean barrier, not OpenCV's 8-bit input/output mask with a * }
{ *   new-mask-value. A filled pixel is not marked in the caller's mask.         * }
{ * - No gradient fill, no floating mask value and no connectivity-0 special     * }
{ *   case. Only 4 and 8 connectivity are exposed.                               * }
{ * - A raster tolerance is a TRColor, one byte per channel, rather than OpenCV  * }
{ *   four double Scalar components.                                             * }
{ *                                                                              * }
{ * Determinism                                                                  * }
{ * - All comparisons and writes are integer. The queue and visited array make   * }
{ *   the result independent of memory layout and compiler optimisation.         * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.FloodFill;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster, Z.MemoryRaster.CVTOOL.Base;

type
  TCVTOOLFloodFillConnectivity = (ffc4, ffc8);

  TCVTOOLFloodFillResult = record
    Area: Int64;
    Rect: TRect;
    SeedX, SeedY: Integer;
    SeedValue: Byte;
    FillValue: Byte;
  end;

  TCVTOOLFloodFillColorResult = record
    Area: Int64;
    Rect: TRect;
    SeedX, SeedY: Integer;
    SeedColor: TRColor;
    FillColor: TRColor;
  end;

{ Fills the connected component of Src starting at (SeedX, SeedY) into Dst.
  Dst is resized and initialised as a copy of Src. A nil mask means no barrier.
  The returned Area is the number of filled pixels. }
function FloodFillPlaneTo(const Src, Dst: TRasterPlane8;
  const SeedX, SeedY: Integer; const FillValue, LoDiff, UpDiff: Byte;
  const Connectivity: TCVTOOLFloodFillConnectivity;
  const FixedRange: Boolean;
  const Mask: TMorphologyBinaryzation = nil): TCVTOOLFloodFillResult;

{ Allocating wrapper of FloodFillPlaneTo. Use FloodFillPlaneTo when the area and
  rectangle are needed. }
function FloodFillPlane(const Src: TRasterPlane8;
  const SeedX, SeedY: Integer; const FillValue, LoDiff, UpDiff: Byte;
  const Connectivity: TCVTOOLFloodFillConnectivity;
  const FixedRange: Boolean;
  const Mask: TMorphologyBinaryzation = nil): TRasterPlane8;

{ Colour version. LoDiff and UpDiff are per-channel tolerances; a nil mask means
  no barrier. }
function FloodFillRasterTo(const Src, Dst: TMRaster;
  const SeedX, SeedY: Integer; const FillColor, LoDiff, UpDiff: TRColor;
  const Connectivity: TCVTOOLFloodFillConnectivity;
  const FixedRange: Boolean;
  const Mask: TMorphologyBinaryzation = nil): TCVTOOLFloodFillColorResult;

function FloodFillRaster(const Src: TMRaster;
  const SeedX, SeedY: Integer; const FillColor, LoDiff, UpDiff: TRColor;
  const Connectivity: TCVTOOLFloodFillConnectivity;
  const FixedRange: Boolean;
  const Mask: TMorphologyBinaryzation = nil): TMRaster;

implementation

function PlaneTolerance(const Candidate, Reference: Byte;
  const LoDiff, UpDiff: Byte): Boolean;
var
  D: Integer;
begin
  D := Integer(Candidate) - Integer(Reference);
  Result := (D >= -Integer(LoDiff)) and (D <= Integer(UpDiff));
end;

function ColorTolerance(const Candidate, Reference: TRColor;
  const LoDiff, UpDiff: TRColor): Boolean;
var
  C, R, L, U: TRColorEntry;
begin
  C := TRColorEntry(Candidate);
  R := TRColorEntry(Reference);
  L := TRColorEntry(LoDiff);
  U := TRColorEntry(UpDiff);
  Result :=
    (Integer(C.R) - Integer(R.R) >= -Integer(L.R)) and
    (Integer(C.R) - Integer(R.R) <= Integer(U.R)) and
    (Integer(C.G) - Integer(R.G) >= -Integer(L.G)) and
    (Integer(C.G) - Integer(R.G) <= Integer(U.G)) and
    (Integer(C.B) - Integer(R.B) >= -Integer(L.B)) and
    (Integer(C.B) - Integer(R.B) <= Integer(U.B)) and
    (Integer(C.A) - Integer(R.A) >= -Integer(L.A)) and
    (Integer(C.A) - Integer(R.A) <= Integer(U.A));
end;

procedure InitResult(var Info: TCVTOOLFloodFillResult;
  const SeedX, SeedY: Integer);
begin
  Info.Area := 0;
  Info.Rect := Rect(0, 0, 0, 0);
  Info.SeedX := SeedX;
  Info.SeedY := SeedY;
  Info.SeedValue := 0;
  Info.FillValue := 0;
end;

procedure InitColorResult(var Info: TCVTOOLFloodFillColorResult;
  const SeedX, SeedY: Integer);
begin
  Info.Area := 0;
  Info.Rect := Rect(0, 0, 0, 0);
  Info.SeedX := SeedX;
  Info.SeedY := SeedY;
  Info.SeedColor := 0;
  Info.FillColor := 0;
end;

function FloodFillPlaneTo(const Src, Dst: TRasterPlane8;
  const SeedX, SeedY: Integer; const FillValue, LoDiff, UpDiff: Byte;
  const Connectivity: TCVTOOLFloodFillConnectivity;
  const FixedRange: Boolean;
  const Mask: TMorphologyBinaryzation): TCVTOOLFloodFillResult;
var
  Work, ReadSrc: TRasterPlane8;
  Visited: array of Byte;
  Queue: array of TPoint;
  W, H, Head, Tail, X, Y, NX, NY, I, Index: Integer;
  SeedValue, RefValue, CurValue: Byte;
  Dx, Dy: array [0 .. 7] of Integer;
  NeighborCount: Integer;
begin
  InitResult(Result, SeedX, SeedY);
  if Dst = nil then
      Exit;

  if (Src = nil) or Src.IsEmpty then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;

  if (SeedX < 0) or (SeedX >= Src.Width) or
    (SeedY < 0) or (SeedY >= Src.Height) then
    begin
      Dst.Assign(Src);
      Exit;
    end;

  if (Mask <> nil) and ((Mask.Width <> Src.Width) or
    (Mask.Height <> Src.Height)) then
      raise EArgumentException.CreateFmt(
        'FloodFillPlaneTo: mask is %dx%d, source is %dx%d',
        [Mask.Width, Mask.Height, Src.Width, Src.Height]);
  if (Mask <> nil) and Mask.Pixel[SeedX, SeedY] then
    begin
      Dst.Assign(Src);
      Exit;
    end;

  Work := nil;
  ReadSrc := Src;
  if Src = Dst then
    begin
      Work := Src.Clone;
      ReadSrc := Work;
    end;
  try
    if Src <> Dst then
        Dst.Assign(Src)
    else
        Dst.Assign(ReadSrc);

    W := ReadSrc.Width;
    H := ReadSrc.Height;
    SetLength(Visited, W * H);
    SetLength(Queue, W * H);

    if Connectivity = ffc8 then
      begin
        NeighborCount := 8;
        Dx[0] := -1; Dy[0] := -1;
        Dx[1] := 0;  Dy[1] := -1;
        Dx[2] := 1;  Dy[2] := -1;
        Dx[3] := -1; Dy[3] := 0;
        Dx[4] := 1;  Dy[4] := 0;
        Dx[5] := -1; Dy[5] := 1;
        Dx[6] := 0;  Dy[6] := 1;
        Dx[7] := 1;  Dy[7] := 1;
      end
    else
      begin
        NeighborCount := 4;
        Dx[0] := 0;  Dy[0] := -1;
        Dx[1] := -1; Dy[1] := 0;
        Dx[2] := 1;  Dy[2] := 0;
        Dx[3] := 0;  Dy[3] := 1;
      end;

    SeedValue := ReadSrc.Pixel[SeedX, SeedY];
    Result.SeedValue := SeedValue;
    Result.FillValue := FillValue;
    Result.Area := 1;
    Result.Rect := Rect(SeedX, SeedY, SeedX + 1, SeedY + 1);
    Dst.Pixel[SeedX, SeedY] := FillValue;
    Visited[SeedX + SeedY * W] := 1;
    Queue[0].X := SeedX;
    Queue[0].Y := SeedY;
    Head := 0;
    Tail := 1;

    while Head < Tail do
      begin
        X := Queue[Head].X;
        Y := Queue[Head].Y;
        Inc(Head);
        CurValue := ReadSrc.Pixel[X, Y];
        if FixedRange then
            RefValue := SeedValue
        else
            RefValue := CurValue;

        for I := 0 to NeighborCount - 1 do
          begin
            NX := X + Dx[I];
            NY := Y + Dy[I];
            if (NX < 0) or (NX >= W) or (NY < 0) or (NY >= H) then
                Continue;
            Index := NX + NY * W;
            if Visited[Index] <> 0 then
                Continue;
            if (Mask <> nil) and Mask.Pixel[NX, NY] then
                Continue;
            if not PlaneTolerance(ReadSrc.Pixel[NX, NY], RefValue,
              LoDiff, UpDiff) then
                Continue;

            Visited[Index] := 1;
            Dst.Pixel[NX, NY] := FillValue;
            Inc(Result.Area);
            if NX < Result.Rect.Left then
                Result.Rect.Left := NX;
            if NX + 1 > Result.Rect.Right then
                Result.Rect.Right := NX + 1;
            if NY < Result.Rect.Top then
                Result.Rect.Top := NY;
            if NY + 1 > Result.Rect.Bottom then
                Result.Rect.Bottom := NY + 1;
            Queue[Tail].X := NX;
            Queue[Tail].Y := NY;
            Inc(Tail);
          end;
      end;
  finally
    if Work <> nil then
        DisposeObject(Work);
  end;
end;

function FloodFillPlane(const Src: TRasterPlane8;
  const SeedX, SeedY: Integer; const FillValue, LoDiff, UpDiff: Byte;
  const Connectivity: TCVTOOLFloodFillConnectivity;
  const FixedRange: Boolean;
  const Mask: TMorphologyBinaryzation): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    FloodFillPlaneTo(Src, Result, SeedX, SeedY, FillValue, LoDiff, UpDiff,
      Connectivity, FixedRange, Mask);
  except
    DisposeObject(Result);
    raise;
  end;
end;

function FloodFillRasterTo(const Src, Dst: TMRaster;
  const SeedX, SeedY: Integer; const FillColor, LoDiff, UpDiff: TRColor;
  const Connectivity: TCVTOOLFloodFillConnectivity;
  const FixedRange: Boolean;
  const Mask: TMorphologyBinaryzation): TCVTOOLFloodFillColorResult;
var
  Work, ReadSrc: TMRaster;
  Visited: array of Byte;
  Queue: array of TPoint;
  W, H, Head, Tail, X, Y, NX, NY, I, Index: Integer;
  SeedColor, RefColor: TRColor;
  Dx, Dy: array [0 .. 7] of Integer;
  NeighborCount: Integer;
begin
  InitColorResult(Result, SeedX, SeedY);
  if Dst = nil then
      Exit;

  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Dst.SetSize(0, 0, RColor(0, 0, 0, 0));
      Exit;
    end;

  if (SeedX < 0) or (SeedX >= Src.Width) or
    (SeedY < 0) or (SeedY >= Src.Height) then
    begin
      Dst.Assign(Src);
      Exit;
    end;

  if (Mask <> nil) and ((Mask.Width <> Src.Width) or
    (Mask.Height <> Src.Height)) then
      raise EArgumentException.CreateFmt(
        'FloodFillRasterTo: mask is %dx%d, source is %dx%d',
        [Mask.Width, Mask.Height, Src.Width, Src.Height]);
  if (Mask <> nil) and Mask.Pixel[SeedX, SeedY] then
    begin
      Dst.Assign(Src);
      Exit;
    end;

  Work := nil;
  ReadSrc := Src;
  if Src = Dst then
    begin
      Work := Src.Clone;
      ReadSrc := Work;
    end;
  try
    if Src <> Dst then
        Dst.Assign(Src)
    else
        Dst.Assign(ReadSrc);

    W := ReadSrc.Width;
    H := ReadSrc.Height;
    SetLength(Visited, W * H);
    SetLength(Queue, W * H);

    if Connectivity = ffc8 then
      begin
        NeighborCount := 8;
        Dx[0] := -1; Dy[0] := -1;
        Dx[1] := 0;  Dy[1] := -1;
        Dx[2] := 1;  Dy[2] := -1;
        Dx[3] := -1; Dy[3] := 0;
        Dx[4] := 1;  Dy[4] := 0;
        Dx[5] := -1; Dy[5] := 1;
        Dx[6] := 0;  Dy[6] := 1;
        Dx[7] := 1;  Dy[7] := 1;
      end
    else
      begin
        NeighborCount := 4;
        Dx[0] := 0;  Dy[0] := -1;
        Dx[1] := -1; Dy[1] := 0;
        Dx[2] := 1;  Dy[2] := 0;
        Dx[3] := 0;  Dy[3] := 1;
      end;

    SeedColor := ReadSrc.Pixel[SeedX, SeedY];
    Result.SeedColor := SeedColor;
    Result.FillColor := FillColor;
    Result.Area := 1;
    Result.Rect := Rect(SeedX, SeedY, SeedX + 1, SeedY + 1);
    Dst.Pixel[SeedX, SeedY] := FillColor;
    Visited[SeedX + SeedY * W] := 1;
    Queue[0].X := SeedX;
    Queue[0].Y := SeedY;
    Head := 0;
    Tail := 1;

    while Head < Tail do
      begin
        X := Queue[Head].X;
        Y := Queue[Head].Y;
        Inc(Head);
        if FixedRange then
            RefColor := SeedColor
        else
            RefColor := ReadSrc.Pixel[X, Y];

        for I := 0 to NeighborCount - 1 do
          begin
            NX := X + Dx[I];
            NY := Y + Dy[I];
            if (NX < 0) or (NX >= W) or (NY < 0) or (NY >= H) then
                Continue;
            Index := NX + NY * W;
            if Visited[Index] <> 0 then
                Continue;
            if (Mask <> nil) and Mask.Pixel[NX, NY] then
                Continue;
            if not ColorTolerance(ReadSrc.Pixel[NX, NY], RefColor,
              LoDiff, UpDiff) then
                Continue;

            Visited[Index] := 1;
            Dst.Pixel[NX, NY] := FillColor;
            Inc(Result.Area);
            if NX < Result.Rect.Left then
                Result.Rect.Left := NX;
            if NX + 1 > Result.Rect.Right then
                Result.Rect.Right := NX + 1;
            if NY < Result.Rect.Top then
                Result.Rect.Top := NY;
            if NY + 1 > Result.Rect.Bottom then
                Result.Rect.Bottom := NY + 1;
            Queue[Tail].X := NX;
            Queue[Tail].Y := NY;
            Inc(Tail);
          end;
      end;
  finally
    if Work <> nil then
        DisposeObject(Work);
  end;
end;

function FloodFillRaster(const Src: TMRaster;
  const SeedX, SeedY: Integer; const FillColor, LoDiff, UpDiff: TRColor;
  const Connectivity: TCVTOOLFloodFillConnectivity;
  const FixedRange: Boolean;
  const Mask: TMorphologyBinaryzation): TMRaster;
begin
  Result := TMRaster.Create;
  try
    FloodFillRasterTo(Src, Result, SeedX, SeedY, FillColor, LoDiff, UpDiff,
      Connectivity, FixedRange, Mask);
  except
    DisposeObject(Result);
    raise;
  end;
end;

end.
