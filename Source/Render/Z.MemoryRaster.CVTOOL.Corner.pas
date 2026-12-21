{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : Harris corner response, minimum eigenvalue response  * }
{ * and goodFeaturesToTrack.                                                     * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/corner.cpp (cornerEigenValsVecs,        * }
{ * calcHarris, calcMinEigenVal, cornerHarris, cornerMinEigenVal) and            * }
{ * modules/imgproc/src/featureselect.cpp (goodFeaturesToTrack).                 * }
{ *                                                                              * }
{ * Why this unit exists                                                         * }
{ * A search of Render and Learn for Harris, CornerResponse or Corner found      * }
{ * nothing: the raster library has no corner measure at all. Corners are the    * }
{ * input of every tracking, calibration and document alignment pipeline, so     * }
{ * this is a new capability rather than a second copy of an existing one.       * }
{ *                                                                              * }
{ * Pipeline reproduced                                                          * }
{ * 1. dx and dy are Sobel responses of the plane at the requested aperture.     * }
{ * 2. For every pixel the second moment matrix is summed over a BlockSize       * }
{ * window: a = sum(dx*dx), b = sum(dx*dy), c = sum(dy*dy), with the border      * }
{ * policy applied per tap.                                                      * }
{ * 3. The response is either Harris, a*c - b*b - k*(a + c)^2, or the minimum    * }
{ * eigenvalue, (a + c)/2 - sqrt((a - c)^2/4 + b^2).                             * }
{ * 4. goodFeaturesToTrack thresholds the response at maxVal * qualityLevel      * }
{ * (THRESH_TOZERO), keeps pixels that are the maximum of their 3 x 3            * }
{ * neighbourhood, sorts them by response, suppresses points closer than         * }
{ * minDistance and truncates to maxCorners.                                     * }
{ *                                                                              * }
{ * Deviations, deliberate and visible in the output                             * }
{ * - Upstream computes the whole chain in CV_32F. Here the Sobel planes are     * }
{ * the int32 planes of this family, the window sums and the response are        * }
{ * computed in double, and only the published response map stores single        * }
{ * precision. The ordering, the suppression and the selected pixels are         * }
{ * therefore at least as accurate as upstream, but a response value can differ  * }
{ * in the last bits from OpenCV and the thresholded set can differ where a      * }
{ * value sits exactly on maxVal * qualityLevel.                                 * }
{ * - goodFeaturesToTrack is ported without the mask parameter. A mask changes   * }
{ * which pixels take part in the maximum and in the suppression, so adding it   * }
{ * later is a small, separate extension rather than a silent approximation.     * }
{ * - Distance suppression checks every accepted point instead of the 3 x 3      * }
{ * cell grid of upstream. With cellSize = round(minDistance) the grid covers    * }
{ * the same pairs, so the accepted set is identical; the check is exact and     * }
{ * independent of the grid rounding.                                            * }
{ * - Ties in the response are ordered by Y and then X. Upstream sorts           * }
{ * pointers and leaves equal responses to the sort implementation.              * }
{ * - The window anchor is BlockSize div 2, which matches upstream for odd       * }
{ * block sizes, the documented use. Even sizes are accepted but are not         * }
{ * claimed to match OpenCV's even size anchor convention.                       * }
{ * - The gradient aperture accepts 3, 5 and 7. Scharr is not exposed through    * }
{ * this entry point; Deriv keeps its own Scharr kernels.                        * }
{ *                                                                              * }
{ * Determinism                                                                  * }
{ * - All sums are integer (int32 gradients) accumulated into double, the        * }
{ * response is a fixed expression in double, and the selection compares         * }
{ * doubles. FPC, Delphi 32 bit and Delphi 64 bit agree on the tested corpus.    * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Corner;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Deriv;

type
  { One selected corner. X and Y are integer pixel coordinates carried as
    doubles for the usual geometry helpers; Quality is the response value. }
  TCVTOOLCorner = record
    X, Y, Quality: Double;
  end;

  TCVTOOLCornerArray = array of TCVTOOLCorner;

{ Harris response map. BlockSize is the window side, Aperture the Sobel
  aperture, K the usual Harris constant (0.04 to 0.06). }
function HarrisResponsePlane(const Src: TRasterPlane8;
  const BlockSize, Aperture: Integer; const K: Double;
  const Border: TCVTOOLBorderMode): TCVTOOLFloatMap;

{ Minimum eigenvalue response map, the default measure of
  goodFeaturesToTrack. }
function MinEigenValPlane(const Src: TRasterPlane8;
  const BlockSize, Aperture: Integer;
  const Border: TCVTOOLBorderMode): TCVTOOLFloatMap;

{ Corner selection. MaxCorners < 0 is rejected, 0 means no limit. QualityLevel
  must be positive, MinDistance must not be negative. UseHarris selects the
  Harris response instead of the minimum eigenvalue one, HarrisK is then its
  constant. }
function GoodFeaturesToTrackPlane(const Src: TRasterPlane8;
  const MaxCorners: Integer; const QualityLevel, MinDistance: Double;
  const BlockSize, GradientSize: Integer; const UseHarris: Boolean;
  const HarrisK: Double; const Border: TCVTOOLBorderMode): TCVTOOLCornerArray;

{ Raster wrapper: grey conversion first, then the same detector. }
function GoodFeaturesToTrackRaster(const Src: TMRaster;
  const MaxCorners: Integer; const QualityLevel, MinDistance: Double;
  const BlockSize, GradientSize: Integer; const UseHarris: Boolean;
  const HarrisK: Double; const Border: TCVTOOLBorderMode;
  const GrayMode: TCVTOOLGrayMode): TCVTOOLCornerArray;

implementation

type
  TDoubleArray = array of Double;
  TIntArray = array of Integer;

{ Box sum of a per pixel product over the BlockSize window, with the border
  policy applied to every tap. A constant border contributes zero. }
function BoxSumAt(const A, B: TCVTOOLLabelMap; const X, Y, W, H,
  BlockSize: Integer; const Border: TCVTOOLBorderMode;
  const Square: Boolean): Double;
var
  DX, DY, SX, SY: Integer;
  V: Double;
begin
  Result := 0;
  for DY := -(BlockSize div 2) to BlockSize - 1 - (BlockSize div 2) do
    for DX := -(BlockSize div 2) to BlockSize - 1 - (BlockSize div 2) do
      begin
        SX := CVTOOLBorderIndex(Int64(X) + DX, W, Border);
        SY := CVTOOLBorderIndex(Int64(Y) + DY, H, Border);
        if (SX < 0) or (SY < 0) then
            Continue;
        if Square then
          begin
            V := A.Labels[SX, SY];
            V := V * V;
          end
        else
          begin
            { Convert before multiplying: with aperture 7 an int32 response can
              exceed the square root of the int32 range, so an integer product
              would wrap. }
            V := A.Labels[SX, SY];
            V := V * B.Labels[SX, SY];
          end;
        Result := Result + V;
      end;
end;

{ Shared body of both response maps. }
procedure ComputeResponses(const Src: TRasterPlane8;
  const BlockSize, Aperture: Integer; const UseHarris: Boolean;
  const K: Double; const Border: TCVTOOLBorderMode; var Resp: TDoubleArray);
var
  W, H, X, Y: Integer;
  DX, DY: TCVTOOLLabelMap;
  A, B, C, Disc, Half: Double;
begin
  W := Src.Width;
  H := Src.Height;
  SetLength(Resp, W * H);
  if (W <= 0) or (H <= 0) then
    Exit;

  DX := TCVTOOLLabelMap.Create;
  DY := TCVTOOLLabelMap.Create;
  try
    SobelPlaneTo(Src, DX, 1, 0, Aperture, 1, 0, Border);
    SobelPlaneTo(Src, DY, 0, 1, Aperture, 1, 0, Border);
    for Y := 0 to H - 1 do
      for X := 0 to W - 1 do
        begin
          A := BoxSumAt(DX, DY, X, Y, W, H, BlockSize, Border, True);
          B := BoxSumAt(DX, DY, X, Y, W, H, BlockSize, Border, False);
          C := BoxSumAt(DY, DX, X, Y, W, H, BlockSize, Border, True);
          if UseHarris then
              Resp[Y * W + X] := A * C - B * B - K * (A + C) * (A + C)
          else
            begin
              Half := (A + C) * 0.5;
              Disc := (A - C) * (A - C) * 0.25 + B * B;
              if Disc < 0 then
                  Disc := 0;
              Resp[Y * W + X] := Half - Sqrt(Disc);
            end;
        end;
  finally
    DisposeObject(DX);
    DisposeObject(DY);
  end;
end;

function HarrisResponsePlane(const Src: TRasterPlane8;
  const BlockSize, Aperture: Integer; const K: Double;
  const Border: TCVTOOLBorderMode): TCVTOOLFloatMap;
var
  Resp: TDoubleArray;
  Map: TCVTOOLFloatMap;
  X, Y, W, H: Integer;
begin
  Result := TCVTOOLFloatMap.Create;
  if (Src = nil) or Src.IsEmpty then
    begin
      Result.SetSize(0, 0, 0);
      Exit;
    end;
  if BlockSize < 1 then
      raise EArgumentException.Create(
      'HarrisResponsePlane: block size must be at least one');
  if (Aperture <> 3) and (Aperture <> 5) and (Aperture <> 7) then
      raise EArgumentException.CreateFmt(
      'HarrisResponsePlane: aperture %d is not 3, 5 or 7', [Aperture]);

  W := Src.Width;
  H := Src.Height;
  ComputeResponses(Src, BlockSize, Aperture, True, K, Border, Resp);
  Map := Result;
  Map.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
        Map.Value[X, Y] := Resp[Y * W + X];
end;

function MinEigenValPlane(const Src: TRasterPlane8;
  const BlockSize, Aperture: Integer;
  const Border: TCVTOOLBorderMode): TCVTOOLFloatMap;
var
  Resp: TDoubleArray;
  Map: TCVTOOLFloatMap;
  X, Y, W, H: Integer;
begin
  Result := TCVTOOLFloatMap.Create;
  if (Src = nil) or Src.IsEmpty then
    begin
      Result.SetSize(0, 0, 0);
      Exit;
    end;
  if BlockSize < 1 then
      raise EArgumentException.Create(
      'MinEigenValPlane: block size must be at least one');
  if (Aperture <> 3) and (Aperture <> 5) and (Aperture <> 7) then
      raise EArgumentException.CreateFmt(
      'MinEigenValPlane: aperture %d is not 3, 5 or 7', [Aperture]);

  W := Src.Width;
  H := Src.Height;
  ComputeResponses(Src, BlockSize, Aperture, False, 0, Border, Resp);
  Map := Result;
  Map.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
        Map.Value[X, Y] := Resp[Y * W + X];
end;

var
  GSortKeys: TDoubleArray;
  GSortW: Integer;

{ Descending response, ties by Y then X. The sort is a merge sort so the
  order of equal keys is fixed by the index tie break instead of by the
  algorithm. }
function CornerKeyLess(const IA, IB: Integer): Boolean;
var
  YA, XA, YB, XB: Integer;
  VA, VB: Double;
begin
  VA := GSortKeys[IA];
  VB := GSortKeys[IB];
  if VA <> VB then
      Exit(VA < VB);
  YA := IA div GSortW;
  XA := IA - YA * GSortW;
  YB := IB div GSortW;
  XB := IB - YB * GSortW;
  if YA <> YB then
      Exit(YA > YB);
  Result := XA > XB;
end;

procedure MergeIndices(var A, Tmp: TIntArray; const Lo, Hi: Integer);
var
  Mid, I, J, K: Integer;
begin
  if Lo >= Hi then
    Exit;
  Mid := (Lo + Hi) div 2;
  MergeIndices(A, Tmp, Lo, Mid);
  MergeIndices(A, Tmp, Mid + 1, Hi);
  I := Lo;
  J := Mid + 1;
  K := Lo;
  while (I <= Mid) and (J <= Hi) do
    begin
      { Keep the larger key first: A[I] wins unless it is strictly smaller. }
      if not CornerKeyLess(A[I], A[J]) then
        begin
          Tmp[K] := A[I];
          Inc(I);
        end
      else
        begin
          Tmp[K] := A[J];
          Inc(J);
        end;
      Inc(K);
    end;
  while I <= Mid do
    begin
      Tmp[K] := A[I];
      Inc(I);
      Inc(K);
    end;
  while J <= Hi do
    begin
      Tmp[K] := A[J];
      Inc(J);
      Inc(K);
    end;
  for K := Lo to Hi do
      A[K] := Tmp[K];
end;

function GoodFeaturesToTrackPlane(const Src: TRasterPlane8;
  const MaxCorners: Integer; const QualityLevel, MinDistance: Double;
  const BlockSize, GradientSize: Integer; const UseHarris: Boolean;
  const HarrisK: Double; const Border: TCVTOOLBorderMode): TCVTOOLCornerArray;
var
  Resp, Dilated: TDoubleArray;
  Cand: TIntArray;
  Tmp: TIntArray;
  W, H, X, Y, I, J, K, Idx: Integer;
  MaxVal, Threshold: Double;
  Points: TCVTOOLCornerArray;
  TooClose: Boolean;
begin
  SetLength(Result, 0);
  if (Src = nil) or Src.IsEmpty then
    Exit;
  if QualityLevel <= 0 then
      raise EArgumentException.Create(
      'GoodFeaturesToTrackPlane: quality level must be positive');
  if MinDistance < 0 then
      raise EArgumentException.Create(
      'GoodFeaturesToTrackPlane: min distance must not be negative');
  if MaxCorners < 0 then
      raise EArgumentException.Create(
      'GoodFeaturesToTrackPlane: max corners must not be negative');
  if BlockSize < 1 then
      raise EArgumentException.Create(
      'GoodFeaturesToTrackPlane: block size must be at least one');

  W := Src.Width;
  H := Src.Height;
  ComputeResponses(Src, BlockSize, GradientSize, UseHarris, HarrisK, Border,
    Resp);

  MaxVal := 0;
  for I := 0 to W * H - 1 do
      if Resp[I] > MaxVal then
          MaxVal := Resp[I];
  Threshold := MaxVal * QualityLevel;

  { THRESH_TOZERO. }
  for I := 0 to W * H - 1 do
      if Resp[I] <= Threshold then
          Resp[I] := 0;

  { 3 x 3 dilation of the response. Only interior pixels are used afterwards,
    so the border value is irrelevant. }
  SetLength(Dilated, W * H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        MaxVal := Resp[Y * W + X];
        for J := Max(0, Y - 1) to Min(H - 1, Y + 1) do
          for K := Max(0, X - 1) to Min(W - 1, X + 1) do
            if Resp[J * W + K] > MaxVal then
                MaxVal := Resp[J * W + K];
        Dilated[Y * W + X] := MaxVal;
      end;

  SetLength(Cand, 0);
  for Y := 1 to H - 2 do
    for X := 1 to W - 2 do
      begin
        Idx := Y * W + X;
        if (Resp[Idx] <> 0) and (Resp[Idx] = Dilated[Idx]) then
          begin
            SetLength(Cand, Length(Cand) + 1);
            Cand[Length(Cand) - 1] := Idx;
          end;
      end;

  if Length(Cand) = 0 then
    Exit;

  GSortKeys := Resp;
  GSortW := W;
  SetLength(Tmp, Length(Cand));
  MergeIndices(Cand, Tmp, 0, Length(Cand) - 1);

  SetLength(Points, 0);

  for I := 0 to Length(Cand) - 1 do
    begin
      Idx := Cand[I];
      Y := Idx div W;
      X := Idx - Y * W;

      { Upstream only suppresses when minDistance is at least one; below
        that every candidate is kept. }
      TooClose := False;
      if MinDistance >= 1 then
        for J := 0 to Length(Points) - 1 do
          if Sqr(Points[J].X - X) + Sqr(Points[J].Y - Y) <
            MinDistance * MinDistance then
            begin
              TooClose := True;
              Break;
            end;
      if TooClose then
          Continue;

      SetLength(Points, Length(Points) + 1);
      Points[Length(Points) - 1].X := X;
      Points[Length(Points) - 1].Y := Y;
      Points[Length(Points) - 1].Quality := Resp[Idx];

      if (MaxCorners > 0) and (Length(Points) = MaxCorners) then
          Break;
    end;

  Result := Points;
end;

function GoodFeaturesToTrackRaster(const Src: TMRaster;
  const MaxCorners: Integer; const QualityLevel, MinDistance: Double;
  const BlockSize, GradientSize: Integer; const UseHarris: Boolean;
  const HarrisK: Double; const Border: TCVTOOLBorderMode;
  const GrayMode: TCVTOOLGrayMode): TCVTOOLCornerArray;
var
  Plane: TRasterPlane8;
begin
  SetLength(Result, 0);
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    Exit;
  Plane := TRasterPlane8.Create;
  try
    Plane.BuildFromRaster(Src, GrayMode);
    Result := GoodFeaturesToTrackPlane(Plane, MaxCorners, QualityLevel,
      MinDistance, BlockSize, GradientSize, UseHarris, HarrisK, Border);
  finally
    DisposeObject(Plane);
  end;
end;

end.
