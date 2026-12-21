{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : corner refinement and pre-corner response.          * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/corner.cpp (cornerSubPix,              * }
{ * preCornerDetect) and the OpenCV cornerSubPix sample equations.              * }
{ *                                                                              * }
{ * Covered API                                                                  * }
{ *   - cornerSubPix: iterative gradient-weighted corner refinement.            * }
{ *   - preCornerDetect: the Dx2*Dyy + Dy2*Dxx - 2*Dx*Dy*Dxy response.          * }
{ *                                                                              * }
{ * Deliberate boundaries                                                       * }
{ *   - cornerSubPix uses bilinear image and gradient samples, a rectangular    * }
{ *     window and the documented OpenCV normal equations; it stops on shift    * }
{ *     length or iteration count.                                              * }
{ *   - ZeroZone is supported as a weight mask; a zero zone excludes its centre * }
{ *     from the sums.                                                          * }
{ *   - preCornerDetect returns a single-precision response map. It uses the    * }
{ *     project's Sobel implementation, not OpenCV's fixed-point kernels.       * }
{ *   - Corners outside the image are clamped by the sampler; no ROI/mask API.  * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.CornerExtra;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Deriv,
  Z.MemoryRaster.CVTOOL.Corner;

type
  TCVTOOLTermCriteria = record
    MaxCount: Integer;
    Epsilon: Double;
  end;

function CVTOOLTermCriteria(const MaxCount: Integer;
  const Epsilon: Double): TCVTOOLTermCriteria;

{ Refines every input corner. WinSize is the half window; ZeroZone is the half
  size of the excluded centre (0 disables it). The result array has the same
  length as Corners. }
function CornerSubPixPlane(const Src: TRasterPlane8;
  const Corners: TCVTOOLCornerArray;
  const WinSize, ZeroZone: Integer;
  const Criteria: TCVTOOLTermCriteria): TCVTOOLCornerArray;

function CornerSubPixRaster(const Src: TMRaster;
  const Corners: TCVTOOLCornerArray;
  const WinSize, ZeroZone: Integer;
  const Criteria: TCVTOOLTermCriteria;
  const GrayMode: TCVTOOLGrayMode = gmAverage): TCVTOOLCornerArray;

{ KSize is the Sobel aperture (1, 3, 5 or 7; 1 uses a 3x3 kernel). }
function PreCornerDetectPlane(const Src: TRasterPlane8; const KSize: Integer;
  const Border: TCVTOOLBorderMode = bmReflect101): TCVTOOLFloatMap;

function PreCornerDetectRaster(const Src: TMRaster; const KSize: Integer;
  const Border: TCVTOOLBorderMode = bmReflect101;
  const GrayMode: TCVTOOLGrayMode = gmAverage): TCVTOOLFloatMap;

implementation

function CVTOOLTermCriteria(const MaxCount: Integer;
  const Epsilon: Double): TCVTOOLTermCriteria;
begin
  Result.MaxCount := MaxCount;
  Result.Epsilon := Epsilon;
end;

function SamplePlane(const Src: TRasterPlane8; const X, Y: Double): Double;
var
  X0, Y0, X1, Y1: Integer;
  FX, FY: Double;
begin
  X0 := Floor(X);
  Y0 := Floor(Y);
  FX := X - X0;
  FY := Y - Y0;
  X0 := Max(0, Min(Src.Width - 1, X0));
  Y0 := Max(0, Min(Src.Height - 1, Y0));
  X1 := Max(0, Min(Src.Width - 1, X0 + 1));
  Y1 := Max(0, Min(Src.Height - 1, Y0 + 1));
  Result := (Src.Pixel[X0, Y0] * (1 - FX) + Src.Pixel[X1, Y0] * FX)
    * (1 - FY) + (Src.Pixel[X0, Y1] * (1 - FX) + Src.Pixel[X1, Y1] * FX) * FY;
end;

function GradientX(const Src: TRasterPlane8; const X, Y: Double): Double;
begin
  Result := (SamplePlane(Src, X + 1, Y) - SamplePlane(Src, X - 1, Y)) * 0.5;
end;

function GradientY(const Src: TRasterPlane8; const X, Y: Double): Double;
begin
  Result := (SamplePlane(Src, X, Y + 1) - SamplePlane(Src, X, Y - 1)) * 0.5;
end;

function CornerSubPixPlane(const Src: TRasterPlane8;
  const Corners: TCVTOOLCornerArray;
  const WinSize, ZeroZone: Integer;
  const Criteria: TCVTOOLTermCriteria): TCVTOOLCornerArray;
var
  I, DX, DY, Iter, MaxIter, R, Z: Integer;
  CX, CY, GX, GY, V, Weight: Double;
  A, B, C, D, E, Det, ShiftX, ShiftY: Double;
  Done: Boolean;
begin
  if Src = nil then
      raise EArgumentException.Create('cornerSubPix: source is nil');
  if WinSize < 1 then
      raise EArgumentException.Create('cornerSubPix: window must be positive');
  SetLength(Result, Length(Corners));
  if Length(Corners) = 0 then
      Exit;
  R := WinSize;
  Z := Max(0, ZeroZone);
  MaxIter := Criteria.MaxCount;
  if MaxIter <= 0 then
      MaxIter := 100;

  for I := 0 to Length(Corners) - 1 do
    begin
      CX := Corners[I].X;
      CY := Corners[I].Y;
      Iter := 0;
      repeat
        A := 0; B := 0; C := 0; D := 0; E := 0;
        for DY := -R to R do
          for DX := -R to R do
            begin
              if (Z > 0) and (Abs(DX) <= Z) and (Abs(DY) <= Z) then
                  Continue;
              GX := GradientX(Src, CX + DX, CY + DY);
              GY := GradientY(Src, CX + DX, CY + DY);
              V := SamplePlane(Src, CX + DX, CY + DY);
              Weight := 1;
              A := A + GX * GX * Weight;
              B := B + GX * GY * Weight;
              C := C + GY * GY * Weight;
              D := D + GX * V * Weight;
              E := E + GY * V * Weight;
            end;
        Det := A * C - B * B;
        if Abs(Det) < 1e-12 then
            Break;
        { The normal equations for the first order brightness b = sum(Gx*I)
          read A*d = -b, because d is the correction that cancels that sum.
          Stepping by +A^-1 b instead walks off the saddle: the earlier version
          of this loop did exactly that and moved corners 100 px out of frame. }
        ShiftX := (B * E - C * D) / Det;
        ShiftY := (B * D - A * E) / Det;
        CX := CX + ShiftX;
        CY := CY + ShiftY;
        Inc(Iter);
        Done := (ShiftX * ShiftX + ShiftY * ShiftY)
          <= Criteria.Epsilon * Criteria.Epsilon;
      until Done or (Iter >= MaxIter);

      Result[I] := Corners[I];
      Result[I].X := CX;
      Result[I].Y := CY;
    end;
end;

function CornerSubPixRaster(const Src: TMRaster;
  const Corners: TCVTOOLCornerArray;
  const WinSize, ZeroZone: Integer;
  const Criteria: TCVTOOLTermCriteria;
  const GrayMode: TCVTOOLGrayMode): TCVTOOLCornerArray;
var
  Plane: TRasterPlane8;
begin
  Plane := TRasterPlane8.Create;
  try
    Plane.BuildFromRaster(Src, GrayMode);
    Result := CornerSubPixPlane(Plane, Corners, WinSize, ZeroZone, Criteria);
  finally
    DisposeObject(Plane);
  end;
end;

function PreCornerDetectPlane(const Src: TRasterPlane8; const KSize: Integer;
  const Border: TCVTOOLBorderMode): TCVTOOLFloatMap;
var
  DX, DY, DXX, DYY, DXY: TCVTOOLLabelMap;
  X, Y, KS: Integer;
  VX, VY, VXX, VYY, VXY, V: Double;
begin
  if Src = nil then
      raise EArgumentException.Create('preCornerDetect: source is nil');
  KS := KSize;
  if KS = 1 then
      KS := 3
  else if (KS <> 3) and (KS <> 5) and (KS <> 7) then
      raise EArgumentException.Create('preCornerDetect: ksize must be 1,3,5,7');
  DX := SobelPlane(Src, 1, 0, KS, 1, 0, Border);
  DY := SobelPlane(Src, 0, 1, KS, 1, 0, Border);
  DXX := SobelPlane(Src, 2, 0, KS, 1, 0, Border);
  DYY := SobelPlane(Src, 0, 2, KS, 1, 0, Border);
  DXY := SobelPlane(Src, 1, 1, KS, 1, 0, Border);
  Result := TCVTOOLFloatMap.Create;
  try
    Result.SetSize(Src.Width, Src.Height, 0);
    for Y := 0 to Src.Height - 1 do
      for X := 0 to Src.Width - 1 do
        begin
          VX := DX.Labels[X, Y];
          VY := DY.Labels[X, Y];
          VXX := DXX.Labels[X, Y];
          VYY := DYY.Labels[X, Y];
          VXY := DXY.Labels[X, Y];
          V := VX * VX * VYY + VY * VY * VXX - 2 * VX * VY * VXY;
          Result.Value[X, Y] := V;
        end;
  finally
    DisposeObject(DX);
    DisposeObject(DY);
    DisposeObject(DXX);
    DisposeObject(DYY);
    DisposeObject(DXY);
  end;
end;

function PreCornerDetectRaster(const Src: TMRaster; const KSize: Integer;
  const Border: TCVTOOLBorderMode;
  const GrayMode: TCVTOOLGrayMode): TCVTOOLFloatMap;
var
  Plane: TRasterPlane8;
begin
  Plane := TRasterPlane8.Create;
  try
    Plane.BuildFromRaster(Src, GrayMode);
    Result := PreCornerDetectPlane(Plane, KSize, Border);
  finally
    DisposeObject(Plane);
  end;
end;

end.
