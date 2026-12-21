{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : exact rotations, concatenation, subpixel patches.   * }
{ *                                                                              * }
{ * Source of truth: modules/core/src/matrix_transform.cpp (rotate, hconcat,    * }
{ * vconcat) and modules/imgproc/src/samplers.cpp (getRectSubPix).               * }
{ *                                                                              * }
{ * Covered API                                                                  * }
{ *   - rotate 90 clockwise, 180, 270 clockwise for planes and rasters.         * }
{ *   - hconcat and vconcat for planes and rasters.                             * }
{ *   - getRectSubPix with bilinear sampling and replicated borders.            * }
{ *                                                                              * }
{ * Deliberate boundaries                                                       * }
{ *   - Rotate is exact; no interpolation is involved.                          * }
{ *   - hconcat/vconcat require matching non-empty dimensions and raise         * }
{ *     EArgumentException otherwise.                                            * }
{ *   - getRectSubPix uses the OpenCV center convention: the patch center is    * }
{ *     (CenterX, CenterY), and samples outside the source replicate the edge.  * }
{ *   - Only 8-bit planes and RGBA rasters; no 16-bit/float concatenation.      * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.GeometryExtra;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base;

type
  TCVTOOLRotateCode = (rc90Clockwise, rc180, rc270Clockwise);

procedure RotatePlaneTo(const Src, Dst: TRasterPlane8;
  const Code: TCVTOOLRotateCode);
function RotatePlane(const Src: TRasterPlane8;
  const Code: TCVTOOLRotateCode): TRasterPlane8;

procedure HConcatPlaneTo(const A, B, Dst: TRasterPlane8);
function HConcatPlane(const A, B: TRasterPlane8): TRasterPlane8;
procedure VConcatPlaneTo(const A, B, Dst: TRasterPlane8);
function VConcatPlane(const A, B: TRasterPlane8): TRasterPlane8;

procedure GetRectSubPixPlaneTo(const Src, Dst: TRasterPlane8;
  const CenterX, CenterY: Double; const PatchWidth, PatchHeight: Integer);
function GetRectSubPixPlane(const Src: TRasterPlane8;
  const CenterX, CenterY: Double;
  const PatchWidth, PatchHeight: Integer): TRasterPlane8;

procedure RotateRasterTo(const Src, Dst: TMRaster; const Code: TCVTOOLRotateCode);
function RotateRaster(const Src: TMRaster; const Code: TCVTOOLRotateCode): TMRaster;

procedure HConcatRasterTo(const A, B, Dst: TMRaster);
function HConcatRaster(const A, B: TMRaster): TMRaster;
procedure VConcatRasterTo(const A, B, Dst: TMRaster);
function VConcatRaster(const A, B: TMRaster): TMRaster;

procedure GetRectSubPixRasterTo(const Src, Dst: TMRaster;
  const CenterX, CenterY: Double; const PatchWidth, PatchHeight: Integer);
function GetRectSubPixRaster(const Src: TMRaster;
  const CenterX, CenterY: Double;
  const PatchWidth, PatchHeight: Integer): TMRaster;

implementation

procedure RotatePlaneTo(const Src, Dst: TRasterPlane8;
  const Code: TCVTOOLRotateCode);
var
  X, Y, SW, SH: Integer;
begin
  if Src = nil then
      raise EArgumentException.Create('rotate: source is nil');
  SW := Src.Width;
  SH := Src.Height;
  case Code of
    rc90Clockwise, rc270Clockwise: Dst.SetSize(SH, SW, 0);
    rc180: Dst.SetSize(SW, SH, 0);
  end;

  case Code of
    rc90Clockwise:
      for Y := 0 to Dst.Height - 1 do
        for X := 0 to Dst.Width - 1 do
            Dst.Pixel[X, Y] := Src.Pixel[Y, SH - 1 - X];
    rc180:
      for Y := 0 to Dst.Height - 1 do
        for X := 0 to Dst.Width - 1 do
            Dst.Pixel[X, Y] := Src.Pixel[SW - 1 - X, SH - 1 - Y];
    rc270Clockwise:
      for Y := 0 to Dst.Height - 1 do
        for X := 0 to Dst.Width - 1 do
            Dst.Pixel[X, Y] := Src.Pixel[SW - 1 - Y, X];
  end;
end;

function RotatePlane(const Src: TRasterPlane8;
  const Code: TCVTOOLRotateCode): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    RotatePlaneTo(Src, Result, Code);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure HConcatPlaneTo(const A, B, Dst: TRasterPlane8);
var
  X, Y: Integer;
begin
  if (A = nil) or (B = nil) then
      raise EArgumentException.Create('hconcat: source is nil');
  if (A.Height <> B.Height) or (A.Height <= 0) then
      raise EArgumentException.Create(
        'hconcat: heights must match and be positive');
  Dst.SetSize(A.Width + B.Width, A.Height, 0);
  for Y := 0 to A.Height - 1 do
    begin
      for X := 0 to A.Width - 1 do
          Dst.Pixel[X, Y] := A.Pixel[X, Y];
      for X := 0 to B.Width - 1 do
          Dst.Pixel[A.Width + X, Y] := B.Pixel[X, Y];
    end;
end;

function HConcatPlane(const A, B: TRasterPlane8): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    HConcatPlaneTo(A, B, Result);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure VConcatPlaneTo(const A, B, Dst: TRasterPlane8);
var
  X, Y: Integer;
begin
  if (A = nil) or (B = nil) then
      raise EArgumentException.Create('vconcat: source is nil');
  if (A.Width <> B.Width) or (A.Width <= 0) then
      raise EArgumentException.Create('vconcat: widths must match and be positive');
  Dst.SetSize(A.Width, A.Height + B.Height, 0);
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
        Dst.Pixel[X, Y] := A.Pixel[X, Y];
  for Y := 0 to B.Height - 1 do
    for X := 0 to B.Width - 1 do
        Dst.Pixel[X, A.Height + Y] := B.Pixel[X, Y];
end;

function VConcatPlane(const A, B: TRasterPlane8): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    VConcatPlaneTo(A, B, Result);
  except
    DisposeObject(Result);
    raise;
  end;
end;

function ClampIndex(const V, Len: Integer): Integer; inline;
begin
  if Len <= 0 then
      Result := 0
  else if V < 0 then
      Result := 0
  else if V >= Len then
      Result := Len - 1
  else
      Result := V;
end;

function SampleBilinear(const Src: TRasterPlane8; const X, Y: Double): Byte;
var
  X0, Y0, X1, Y1: Integer;
  FX, FY: Double;
  A, B, C, D: Double;
begin
  X0 := Floor(X);
  Y0 := Floor(Y);
  FX := X - X0;
  FY := Y - Y0;
  X1 := ClampIndex(X0 + 1, Src.Width);
  Y1 := ClampIndex(Y0 + 1, Src.Height);
  X0 := ClampIndex(X0, Src.Width);
  Y0 := ClampIndex(Y0, Src.Height);
  A := Src.Pixel[X0, Y0];
  B := Src.Pixel[X1, Y0];
  C := Src.Pixel[X0, Y1];
  D := Src.Pixel[X1, Y1];
  Result := Byte(Round((A * (1 - FX) + B * FX) * (1 - FY)
    + (C * (1 - FX) + D * FX) * FY));
end;

procedure GetRectSubPixPlaneTo(const Src, Dst: TRasterPlane8;
  const CenterX, CenterY: Double; const PatchWidth, PatchHeight: Integer);
var
  X, Y: Integer;
  SX, SY: Double;
begin
  if Src = nil then
      raise EArgumentException.Create('getRectSubPix: source is nil');
  if (PatchWidth <= 0) or (PatchHeight <= 0) then
      raise EArgumentException.Create('getRectSubPix: patch size must be positive');
  Dst.SetSize(PatchWidth, PatchHeight, 0);
  for Y := 0 to PatchHeight - 1 do
    begin
      SY := CenterY - (PatchHeight - 1) * 0.5 + Y;
      for X := 0 to PatchWidth - 1 do
        begin
          SX := CenterX - (PatchWidth - 1) * 0.5 + X;
          Dst.Pixel[X, Y] := SampleBilinear(Src, SX, SY);
        end;
    end;
end;

function GetRectSubPixPlane(const Src: TRasterPlane8;
  const CenterX, CenterY: Double;
  const PatchWidth, PatchHeight: Integer): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    GetRectSubPixPlaneTo(Src, Result, CenterX, CenterY, PatchWidth, PatchHeight);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure RotateRasterTo(const Src, Dst: TMRaster; const Code: TCVTOOLRotateCode);
var
  X, Y, SW, SH: Integer;
begin
  if Src = nil then
      raise EArgumentException.Create('rotate raster: source is nil');
  SW := Src.Width;
  SH := Src.Height;
  case Code of
    rc90Clockwise, rc270Clockwise: Dst.SetSize(SH, SW, 0);
    rc180: Dst.SetSize(SW, SH, 0);
  end;
  case Code of
    rc90Clockwise:
      for Y := 0 to Dst.Height - 1 do
        for X := 0 to Dst.Width - 1 do
            Dst.Pixel[X, Y] := Src.Pixel[Y, SH - 1 - X];
    rc180:
      for Y := 0 to Dst.Height - 1 do
        for X := 0 to Dst.Width - 1 do
            Dst.Pixel[X, Y] := Src.Pixel[SW - 1 - X, SH - 1 - Y];
    rc270Clockwise:
      for Y := 0 to Dst.Height - 1 do
        for X := 0 to Dst.Width - 1 do
            Dst.Pixel[X, Y] := Src.Pixel[SW - 1 - Y, X];
  end;
end;

function RotateRaster(const Src: TMRaster; const Code: TCVTOOLRotateCode): TMRaster;
begin
  Result := TMRaster.Create;
  try
    RotateRasterTo(Src, Result, Code);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure HConcatRasterTo(const A, B, Dst: TMRaster);
var
  X, Y: Integer;
begin
  if (A = nil) or (B = nil) then
      raise EArgumentException.Create('hconcat raster: source is nil');
  if (A.Height <> B.Height) or (A.Height <= 0) then
      raise EArgumentException.Create('hconcat raster: heights must match');
  Dst.SetSize(A.Width + B.Width, A.Height, 0);
  for Y := 0 to A.Height - 1 do
    begin
      for X := 0 to A.Width - 1 do
          Dst.Pixel[X, Y] := A.Pixel[X, Y];
      for X := 0 to B.Width - 1 do
          Dst.Pixel[A.Width + X, Y] := B.Pixel[X, Y];
    end;
end;

function HConcatRaster(const A, B: TMRaster): TMRaster;
begin
  Result := TMRaster.Create;
  try
    HConcatRasterTo(A, B, Result);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure VConcatRasterTo(const A, B, Dst: TMRaster);
var
  X, Y: Integer;
begin
  if (A = nil) or (B = nil) then
      raise EArgumentException.Create('vconcat raster: source is nil');
  if (A.Width <> B.Width) or (A.Width <= 0) then
      raise EArgumentException.Create('vconcat raster: widths must match');
  Dst.SetSize(A.Width, A.Height + B.Height, 0);
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
        Dst.Pixel[X, Y] := A.Pixel[X, Y];
  for Y := 0 to B.Height - 1 do
    for X := 0 to B.Width - 1 do
        Dst.Pixel[X, A.Height + Y] := B.Pixel[X, Y];
end;

function VConcatRaster(const A, B: TMRaster): TMRaster;
begin
  Result := TMRaster.Create;
  try
    VConcatRasterTo(A, B, Result);
  except
    DisposeObject(Result);
    raise;
  end;
end;

function SampleBilinearRaster(const Src: TMRaster; const X, Y: Double): TRColor;
var
  X0, Y0, X1, Y1: Integer;
  FX, FY: Double;
  A, B, C, D: TRColorEntry;
  E: TRColorEntry;
begin
  X0 := Floor(X);
  Y0 := Floor(Y);
  FX := X - X0;
  FY := Y - Y0;
  X1 := ClampIndex(X0 + 1, Src.Width);
  Y1 := ClampIndex(Y0 + 1, Src.Height);
  X0 := ClampIndex(X0, Src.Width);
  Y0 := ClampIndex(Y0, Src.Height);
  A.BGRA := Src.Pixel[X0, Y0];
  B.BGRA := Src.Pixel[X1, Y0];
  C.BGRA := Src.Pixel[X0, Y1];
  D.BGRA := Src.Pixel[X1, Y1];
  E.B := Byte(Round((A.B * (1 - FX) + B.B * FX) * (1 - FY)
    + (C.B * (1 - FX) + D.B * FX) * FY));
  E.G := Byte(Round((A.G * (1 - FX) + B.G * FX) * (1 - FY)
    + (C.G * (1 - FX) + D.G * FX) * FY));
  E.R := Byte(Round((A.R * (1 - FX) + B.R * FX) * (1 - FY)
    + (C.R * (1 - FX) + D.R * FX) * FY));
  E.A := Byte(Round((A.A * (1 - FX) + B.A * FX) * (1 - FY)
    + (C.A * (1 - FX) + D.A * FX) * FY));
  Result := E.BGRA;
end;

procedure GetRectSubPixRasterTo(const Src, Dst: TMRaster;
  const CenterX, CenterY: Double; const PatchWidth, PatchHeight: Integer);
var
  X, Y: Integer;
  SX, SY: Double;
begin
  if Src = nil then
      raise EArgumentException.Create('getRectSubPix raster: source is nil');
  if (PatchWidth <= 0) or (PatchHeight <= 0) then
      raise EArgumentException.Create('getRectSubPix raster: bad patch size');
  Dst.SetSize(PatchWidth, PatchHeight, 0);
  for Y := 0 to PatchHeight - 1 do
    begin
      SY := CenterY - (PatchHeight - 1) * 0.5 + Y;
      for X := 0 to PatchWidth - 1 do
        begin
          SX := CenterX - (PatchWidth - 1) * 0.5 + X;
          Dst.Pixel[X, Y] := SampleBilinearRaster(Src, SX, SY);
        end;
    end;
end;

function GetRectSubPixRaster(const Src: TMRaster;
  const CenterX, CenterY: Double;
  const PatchWidth, PatchHeight: Integer): TMRaster;
begin
  Result := TMRaster.Create;
  try
    GetRectSubPixRasterTo(Src, Result, CenterX, CenterY, PatchWidth, PatchHeight);
  except
    DisposeObject(Result);
    raise;
  end;
end;

end.
