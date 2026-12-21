{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : SURF detector, orientation and descriptor.          * }
{ *                                                                              * }
{ * Source of truth: opencv/contrib/modules/xfeatures2d/src/surf.cpp, the        * }
{ * Liu Liu / Ian Mahon implementation, including the scale space sampling      * }
{ * rules, the Brown-Lowe 3D quadratic interpolation, the 64/128 bin descriptor  * }
{ * and the upright mode.                                                       * }
{ *                                                                              * }
{ * The determinant and trace of the Hessian are sampled from an Int64 integral  * }
{ * image with the same 9, 15, 21, ... Haar box patterns as upstream. The        * }
{ * descriptor uses the 20 x 20 gradient grid, a 20 tap Gaussian window and the  * }
{ * four by four cell layout; the patch itself is resampled to 21 x 21 with the  * }
{ * existing area resize.                                                       * }
{ *                                                                              * }
{ * Deviations, deliberate and visible in the output                             * }
{ * - All arithmetic is double precision. Upstream uses float32 for the         * }
{ * Hessian samples, the orientation sums and the descriptor, so a response     * }
{ * can differ in the last bits and a descriptor element can move by one ulp.    * }
{ * - Keypoint orientation uses atan2 instead of the fastAtan2 approximation    * }
{ * used by upstream. The angle is therefore exact within rounding, not the      * }
{ * piecewise approximation, and descriptors can rotate by a fraction of a      * }
{ * degree compared with OpenCV.                                                * }
{ * - The patch resize delegates to TCVTOOL.Resize area mode. Its integer       * }
{ * accumulators are the same port used by the rest of this family, not        * }
{ * OpenCV's float area path, so a patch pixel can differ by one level.         * }
{ * - A keypoint whose orientation window or descriptor patch cannot be        * }
{ * sampled is removed, exactly as upstream marks size -1 and filters it.       * }
{ * - The mask parameter is not ported. The caller can filter keypoints on the  * }
{ * original mask after detection without changing the detector.                * }
{ * - Keypoint ties are ordered by response, size, octave, then descending Y    * }
{ * and ascending X, the same order as KeypointGreater in surf.cpp.             * }
{ *                                                                              * }
{ * The SURF algorithm was patented; the patent has expired. This unit is a     * }
{ * source port for the same non commercial and commercial use the host        * }
{ * library already allows.                                                     * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Surf;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Features,
  Z.MemoryRaster.CVTOOL.Resize;

{ Detect SURF keypoints. HessianThreshold is the usual 100 default; Octaves is
  the number of scale octaves, OctaveLayers the middle layers per octave.
  Upright skips orientation assignment, which is faster and is what many
  tracking pipelines use. The returned keypoints carry their orientation in
  Angle and the Hessian determinant in Response. }
function SurfDetectPlane(const Src: TRasterPlane8;
  const HessianThreshold: Double = 100.0;
  const Octaves: Integer = 4; const OctaveLayers: Integer = 2;
  const Upright: Boolean = False): TCVTOOLKeyPointArray;

{ Detect and describe in one pass. Extended selects the 128 bin descriptor,
  otherwise 64 bins are produced. Descriptors are unit L2 vectors and are
  returned in the same order as Keys. The function returns the number of
  surviving keypoints. }
function SurfDetectAndComputePlane(const Src: TRasterPlane8;
  const HessianThreshold: Double;
  const Octaves: Integer; const OctaveLayers: Integer;
  const Extended: Boolean; const Upright: Boolean;
  out Keys: TCVTOOLKeyPointArray;
  out Descriptors: TCVTOOLDescriptorArray): Integer;

{ Diagnostic hook: determinant of the Hessian for one scale, sampled every
  Step pixels, with the same layout as the detector. Not part of the public
  detection contract; it exists so a probe can verify the integral Haar sums
  without duplicating the private pattern table. }
function SurfDebugDetMap(const Src: TRasterPlane8;
  const Size, Step: Integer): TCVTOOLFloatMap;

implementation

type
  TSurfHF = record
    X1, Y1, X2, Y2: Integer;
    W: Double;
  end;

  TSurfPattern = array [0 .. 3] of TSurfHF;
  TDoubleArray = array of Double;

const
  { Base Haar patterns, coordinates in the 9 x 9 or 4 x 4 reference box. }
  SURF_DX0: array [0 .. 4] of Integer = (0, 2, 3, 7, 1);
  SURF_DX1: array [0 .. 4] of Integer = (3, 2, 6, 7, -2);
  SURF_DX2: array [0 .. 4] of Integer = (6, 2, 9, 7, 1);
  SURF_DY0: array [0 .. 4] of Integer = (2, 0, 7, 3, 1);
  SURF_DY1: array [0 .. 4] of Integer = (2, 3, 7, 6, -2);
  SURF_DY2: array [0 .. 4] of Integer = (2, 6, 7, 9, 1);
  SURF_DXY0: array [0 .. 4] of Integer = (1, 1, 4, 4, 1);
  SURF_DXY1: array [0 .. 4] of Integer = (5, 1, 8, 4, -1);
  SURF_DXY2: array [0 .. 4] of Integer = (1, 5, 4, 8, -1);
  SURF_DXY3: array [0 .. 4] of Integer = (5, 5, 8, 8, 1);
  SURF_GX0: array [0 .. 4] of Integer = (0, 0, 2, 4, -1);
  SURF_GX1: array [0 .. 4] of Integer = (2, 0, 4, 4, 1);
  SURF_GY0: array [0 .. 4] of Integer = (0, 0, 4, 2, 1);
  SURF_GY1: array [0 .. 4] of Integer = (0, 2, 4, 4, -1);

  SURF_ORI_RADIUS = 6;
  SURF_ORI_WIN = 60;
  SURF_ORI_SEARCH_INC = 5;
  SURF_ORI_SIGMA = 2.5;
  SURF_DESC_SIGMA = 3.3;
  SURF_PATCH_SZ = 20;
  SURF_HAAR_SIZE0 = 9;
  SURF_HAAR_SIZE_INC = 6;

function CompareKeyPoint(const A, B: TCVTOOLKeyPoint): Integer;
begin
  if A.Response > B.Response then
      Exit(-1);
  if A.Response < B.Response then
      Exit(1);
  if A.Size > B.Size then
      Exit(-1);
  if A.Size < B.Size then
      Exit(1);
  if A.Octave > B.Octave then
      Exit(-1);
  if A.Octave < B.Octave then
      Exit(1);
  if A.Y > B.Y then
      Exit(-1);
  if A.Y < B.Y then
      Exit(1);
  if A.X < B.X then
      Exit(-1);
  if A.X > B.X then
      Exit(1);
  Result := 0;
end;

procedure SortKeyPointRange(var A: TCVTOOLKeyPointArray; L, R: Integer);
var
  I, J: Integer;
  Pivot, Temp: TCVTOOLKeyPoint;
begin
  I := L;
  J := R;
  Pivot := A[(L + R) div 2];
  repeat
    while CompareKeyPoint(A[I], Pivot) < 0 do
        Inc(I);
    while CompareKeyPoint(A[J], Pivot) > 0 do
        Dec(J);
    if I <= J then
      begin
        Temp := A[I];
        A[I] := A[J];
        A[J] := Temp;
        Inc(I);
        Dec(J);
      end;
  until I > J;
  if L < J then
      SortKeyPointRange(A, L, J);
  if I < R then
      SortKeyPointRange(A, I, R);
end;

procedure SortKeyPoints(var A: TCVTOOLKeyPointArray);
begin
  if Length(A) > 1 then
      SortKeyPointRange(A, 0, Length(A) - 1);
end;

procedure ScalePattern(const Src: array of Integer; const OldSize,
  NewSize: Integer; out P: TSurfHF);
var
  Ratio: Double;
  DX1, DY1, DX2, DY2, Area: Integer;
begin
  Ratio := NewSize / OldSize;
  DX1 := Round(Ratio * Src[0]);
  DY1 := Round(Ratio * Src[1]);
  DX2 := Round(Ratio * Src[2]);
  DY2 := Round(Ratio * Src[3]);
  P.X1 := DX1;
  P.Y1 := DY1;
  P.X2 := DX2;
  P.Y2 := DY2;
  Area := (DX2 - DX1) * (DY2 - DY1);
  if Area <> 0 then
      P.W := Src[4] / Area
  else
      P.W := 0;
end;

procedure BuildDetPatterns(const Size: Integer;
  out DX, DY, DXY: TSurfPattern);
begin
  ScalePattern(SURF_DX0, 9, Size, DX[0]);
  ScalePattern(SURF_DX1, 9, Size, DX[1]);
  ScalePattern(SURF_DX2, 9, Size, DX[2]);
  ScalePattern(SURF_DY0, 9, Size, DY[0]);
  ScalePattern(SURF_DY1, 9, Size, DY[1]);
  ScalePattern(SURF_DY2, 9, Size, DY[2]);
  ScalePattern(SURF_DXY0, 9, Size, DXY[0]);
  ScalePattern(SURF_DXY1, 9, Size, DXY[1]);
  ScalePattern(SURF_DXY2, 9, Size, DXY[2]);
  ScalePattern(SURF_DXY3, 9, Size, DXY[3]);
end;

procedure BuildGradPatterns(const Size: Integer;
  out GX, GY: TSurfPattern);
begin
  ScalePattern(SURF_GX0, 4, Size, GX[0]);
  ScalePattern(SURF_GX1, 4, Size, GX[1]);
  ScalePattern(SURF_GY0, 4, Size, GY[0]);
  ScalePattern(SURF_GY1, 4, Size, GY[1]);
end;

{ Haar response at image coordinate (X,Y). P coordinates are offsets in pixels
  and (X2,Y2) is exclusive, so BoxSum gets the last included pixel. }
function HaarSum(const II: TCVTOOLIntegralImage; const X, Y: Integer;
  const P: TSurfPattern; const Count: Integer): Double;
var
  K: Integer;
  S, V: Double;
begin
  S := 0;
  for K := 0 to Count - 1 do
    if P[K].W <> 0 then
      begin
        V := II.BoxSum(X + P[K].X1, Y + P[K].Y1,
          X + P[K].X2 - 1, Y + P[K].Y2 - 1);
        S := S + V * P[K].W;
      end;
  Result := S;
end;

{ Gaussian kernel used by orientation and descriptor weighting. The normalized
  continuous formula is enough here; SURF uses it only as a smooth window. }
function GaussianKernel1D(const N: Integer; const Sigma: Double): TDoubleArray;
var
  I, Center: Integer;
  S, V: Double;
begin
  SetLength(Result, 0);
  if (N <= 0) or (Sigma <= 0) then
      Exit;
  SetLength(Result, N);
  Center := (N - 1) div 2;
  S := 0;
  for I := 0 to N - 1 do
    begin
      V := Exp(-((I - Center) * (I - Center)) / (2 * Sigma * Sigma));
      Result[I] := V;
      S := S + V;
    end;
  if S <> 0 then
    for I := 0 to N - 1 do
        Result[I] := Result[I] / S;
end;

procedure CalcLayer(const II: TCVTOOLIntegralImage; const Size, Step: Integer;
  const Det, Trace: TCVTOOLFloatMap);
var
  DX, DY, DXY: TSurfPattern;
  SamplesI, SamplesJ, Margin, I, J, OriginX, OriginY: Integer;
  DxV, DyV, DxyV: Double;
begin
  if (Size > II.Width) or (Size > II.Height) then
      Exit;
  BuildDetPatterns(Size, DX, DY, DXY);
  SamplesI := 1 + (II.Height - Size) div Step;
  SamplesJ := 1 + (II.Width - Size) div Step;
  Margin := (Size div 2) div Step;
  for I := 0 to SamplesI - 1 do
    begin
      OriginY := I * Step;
      for J := 0 to SamplesJ - 1 do
        begin
          OriginX := J * Step;
          DxV := HaarSum(II, OriginX, OriginY, DX, 3);
          DyV := HaarSum(II, OriginX, OriginY, DY, 3);
          DxyV := HaarSum(II, OriginX, OriginY, DXY, 4);
          Det.Value[Margin + J, Margin + I] := DxV * DyV - 0.81 * DxyV * DxyV;
          Trace.Value[Margin + J, Margin + I] := DxV + DyV;
        end;
    end;
end;

function Solve3x3(const A: array of Double; const B: array of Double;
  out X: TDoubleArray): Boolean;
var
  M: array [0 .. 2, 0 .. 3] of Double;
  I, J, K, Pivot: Integer;
  T, F: Double;
begin
  SetLength(X, 0);
  for I := 0 to 2 do
    begin
      for J := 0 to 2 do
          M[I, J] := A[I * 3 + J];
      M[I, 3] := B[I];
    end;
  for K := 0 to 2 do
    begin
      Pivot := K;
      for I := K + 1 to 2 do
        if Abs(M[I, K]) > Abs(M[Pivot, K]) then
            Pivot := I;
      if Abs(M[Pivot, K]) < 1E-12 then
          Exit(False);
      if Pivot <> K then
        for J := K to 3 do
          begin
            T := M[K, J];
            M[K, J] := M[Pivot, J];
            M[Pivot, J] := T;
          end;
      for I := K + 1 to 2 do
        begin
          F := M[I, K] / M[K, K];
          if F <> 0 then
            for J := K to 3 do
                M[I, J] := M[I, J] - F * M[K, J];
        end;
    end;
  SetLength(X, 3);
  for I := 2 downto 0 do
    begin
      X[I] := M[I, 3];
      for J := I + 1 to 2 do
          X[I] := X[I] - M[I, J] * X[J];
      X[I] := X[I] / M[I, I];
    end;
  Result := True;
end;

function InterpolateKeyPoint(const N9: array of Double;
  const DX, DY, DS: Integer; var K: TCVTOOLKeyPoint): Boolean;
var
  A, B: array [0 .. 8] of Double;
  X: TDoubleArray;
begin
  B[0] := -(N9[1 * 9 + 5] - N9[1 * 9 + 3]) / 2;
  B[1] := -(N9[1 * 9 + 7] - N9[1 * 9 + 1]) / 2;
  B[2] := -(N9[2 * 9 + 4] - N9[0 * 9 + 4]) / 2;

  A[0] := N9[1 * 9 + 3] - 2 * N9[1 * 9 + 4] + N9[1 * 9 + 5];
  A[1] := (N9[1 * 9 + 8] - N9[1 * 9 + 6] - N9[1 * 9 + 2] + N9[1 * 9 + 0]) / 4;
  A[2] := (N9[2 * 9 + 5] - N9[2 * 9 + 3] - N9[0 * 9 + 5] + N9[0 * 9 + 3]) / 4;
  A[3] := A[1];
  A[4] := N9[1 * 9 + 1] - 2 * N9[1 * 9 + 4] + N9[1 * 9 + 7];
  A[5] := (N9[2 * 9 + 7] - N9[2 * 9 + 1] - N9[0 * 9 + 7] + N9[0 * 9 + 1]) / 4;
  A[6] := A[2];
  A[7] := A[5];
  A[8] := N9[0 * 9 + 4] - 2 * N9[1 * 9 + 4] + N9[2 * 9 + 4];

  if not Solve3x3(A, B, X) then
      Exit(False);
  if (X[0] = 0) and (X[1] = 0) and (X[2] = 0) then
      Exit(False);
  if (Abs(X[0]) > 1) or (Abs(X[1]) > 1) or (Abs(X[2]) > 1) then
      Exit(False);
  K.X := K.X + X[0] * DX;
  K.Y := K.Y + X[1] * DY;
  K.Size := Round(K.Size + X[2] * DS);
  Result := True;
end;

procedure DetectKeyPoints(const Src: TRasterPlane8;
  const Threshold: Double; const Octaves, OctaveLayers: Integer;
  var Keys: TCVTOOLKeyPointArray);
var
  II: TCVTOOLIntegralImage;
  Dets, Traces: array of TCVTOOLFloatMap;
  Sizes, Steps: array of Integer;
  O, L, Index, Total, W, H: Integer;
  Det, Trace: TCVTOOLFloatMap;
  I, J, Rows, Cols, Margin, Step, Size, SumI, SumJ, ClassId: Integer;
  Val0, TraceVal, CenterI, CenterJ, DS: Double;
  N9: array [0 .. 26] of Double;
  K: TCVTOOLKeyPoint;
  DSInt: Integer;
begin
  SetLength(Keys, 0);
  W := Src.Width;
  H := Src.Height;
  if (W < 5) or (H < 5) then
      Exit;
  II := TCVTOOLIntegralImage.Create;
  try
    II.Build(Src);
    Total := (OctaveLayers + 2) * Octaves;
    SetLength(Dets, Total);
    SetLength(Traces, Total);
    SetLength(Sizes, Total);
    SetLength(Steps, Total);
    try
      Index := 0;
      for O := 0 to Octaves - 1 do
        begin
          for L := 0 to OctaveLayers + 1 do
            begin
              Step := 1 shl O;
              Size := (SURF_HAAR_SIZE0 + SURF_HAAR_SIZE_INC * L) * Step;
              Dets[Index] := TCVTOOLFloatMap.Create;
              Traces[Index] := TCVTOOLFloatMap.Create;
              Dets[Index].SetSize(W div Step, H div Step, 0);
              Traces[Index].SetSize(W div Step, H div Step, 0);
              Sizes[Index] := Size;
              Steps[Index] := Step;
              CalcLayer(II, Size, Step, Dets[Index], Traces[Index]);
              Inc(Index);
            end;
        end;

      for O := 0 to Octaves - 1 do
        for L := 1 to OctaveLayers do
          begin
            Index := O * (OctaveLayers + 2) + L;
            Step := Steps[Index];
            Size := Sizes[Index];
            Rows := H div Step;
            Cols := W div Step;
            Margin := (Sizes[Index + 1] div 2) div Step + 1;
            if (Margin * 2 >= Rows) or (Margin * 2 >= Cols) then
                Continue;
            for I := Margin to Rows - Margin - 1 do
              for J := Margin to Cols - Margin - 1 do
                begin
                  Val0 := Dets[Index].Value[J, I];
                  if Val0 <= Threshold then
                      Continue;
                  for DSInt := 0 to 8 do
                    begin
                      N9[0 * 9 + DSInt] := Dets[Index - 1].Value[J - 1 + DSInt mod 3, I - 1 + DSInt div 3];
                      N9[1 * 9 + DSInt] := Dets[Index].Value[J - 1 + DSInt mod 3, I - 1 + DSInt div 3];
                      N9[2 * 9 + DSInt] := Dets[Index + 1].Value[J - 1 + DSInt mod 3, I - 1 + DSInt div 3];
                    end;
                  { The centre sample must be a strict maximum of all 26
                    neighbours, exactly the upstream test. }
                  if Val0 <= N9[0 * 9 + 0] then Continue;
                  if Val0 <= N9[0 * 9 + 1] then Continue;
                  if Val0 <= N9[0 * 9 + 2] then Continue;
                  if Val0 <= N9[0 * 9 + 3] then Continue;
                  if Val0 <= N9[0 * 9 + 4] then Continue;
                  if Val0 <= N9[0 * 9 + 5] then Continue;
                  if Val0 <= N9[0 * 9 + 6] then Continue;
                  if Val0 <= N9[0 * 9 + 7] then Continue;
                  if Val0 <= N9[0 * 9 + 8] then Continue;
                  if Val0 <= N9[1 * 9 + 0] then Continue;
                  if Val0 <= N9[1 * 9 + 1] then Continue;
                  if Val0 <= N9[1 * 9 + 2] then Continue;
                  if Val0 <= N9[1 * 9 + 3] then Continue;
                  if Val0 <= N9[1 * 9 + 5] then Continue;
                  if Val0 <= N9[1 * 9 + 6] then Continue;
                  if Val0 <= N9[1 * 9 + 7] then Continue;
                  if Val0 <= N9[1 * 9 + 8] then Continue;
                  if Val0 <= N9[2 * 9 + 0] then Continue;
                  if Val0 <= N9[2 * 9 + 1] then Continue;
                  if Val0 <= N9[2 * 9 + 2] then Continue;
                  if Val0 <= N9[2 * 9 + 3] then Continue;
                  if Val0 <= N9[2 * 9 + 4] then Continue;
                  if Val0 <= N9[2 * 9 + 5] then Continue;
                  if Val0 <= N9[2 * 9 + 6] then Continue;
                  if Val0 <= N9[2 * 9 + 7] then Continue;
                  if Val0 <= N9[2 * 9 + 8] then Continue;

                  SumI := Step * (I - (Size div 2) div Step);
                  SumJ := Step * (J - (Size div 2) div Step);
                  CenterI := SumI + (Size - 1) * 0.5;
                  CenterJ := SumJ + (Size - 1) * 0.5;
                  TraceVal := Traces[Index].Value[J, I];
                  ClassId := 0;
                  if TraceVal > 0 then
                      ClassId := 1
                  else if TraceVal < 0 then
                      ClassId := -1;
                  K.X := CenterJ;
                  K.Y := CenterI;
                  K.Size := Size;
                  K.Angle := 0;
                  K.Response := Val0;
                  K.Octave := O;
                  K.ClassId := ClassId;
                  DS := Size - Sizes[Index - 1];
                  DSInt := Round(DS);
                  if InterpolateKeyPoint(N9, Step, Step, DSInt, K) and (K.Size > 0) then
                    begin
                      SetLength(Keys, Length(Keys) + 1);
                      Keys[Length(Keys) - 1] := K;
                    end;
                end;
          end;
    finally
      for I := 0 to Length(Dets) - 1 do
        begin
          DisposeObject(Dets[I]);
          DisposeObject(Traces[I]);
        end;
    end;
  finally
    DisposeObject(II);
  end;
  SortKeyPoints(Keys);
end;

function NormalizeAngle(const Angle: Double): Double;
begin
  Result := Angle;
  while Result < 0 do
      Result := Result + 360;
  while Result >= 360 do
      Result := Result - 360;
end;

procedure PrepareOrientation(const Src: TRasterPlane8;
  const Upright, WantDescriptors, Extended: Boolean;
  var Keys: TCVTOOLKeyPointArray;
  out Descriptors: TCVTOOLDescriptorArray);
var
  II: TCVTOOLIntegralImage;
  GX, GY: TSurfPattern;
  AptX, AptY: array of Integer;
  AptW, DW, GK, GD: TDoubleArray;
  NAngle, I, J, K, X, Y, GradSize, WinSize, IX, IY, DSize: Integer;
  S, Rad, SinDir, CosDir, WinOffset, StartX, StartY, PixelX, PixelY: Double;
  A, B, V, VX, VY, SumX, SumY, BestX, BestY, BestMag, TempMag: Double;
  AngleV: array of Double;
  XV, YV: array of Double;
  DescriptorDir: Double;
  Win, Patch: TRasterPlane8;
  DX, DY: array [0 .. 399] of Double;
  P00, P10, P01, P11: Byte;
  Row: Integer;
  Desc: TCVTOOLDescriptor;
  SquareMag, Scale: Double;
  Base: Integer;
  CellX, CellY, PX, PY: Integer;
  TX, TY: Double;
  Ok: Boolean;
begin
  SetLength(Descriptors, Length(Keys));
  if Length(Keys) = 0 then
      Exit;
  II := TCVTOOLIntegralImage.Create;
  try
    II.Build(Src);
    { Orientation sample positions and Gaussian weights. }
    GK := GaussianKernel1D(2 * SURF_ORI_RADIUS + 1, SURF_ORI_SIGMA);
    SetLength(AptX, 0);
    SetLength(AptY, 0);
    SetLength(AptW, 0);
    for I := -SURF_ORI_RADIUS to SURF_ORI_RADIUS do
      for J := -SURF_ORI_RADIUS to SURF_ORI_RADIUS do
        if I * I + J * J <= SURF_ORI_RADIUS * SURF_ORI_RADIUS then
          begin
            SetLength(AptX, Length(AptX) + 1);
            SetLength(AptY, Length(AptY) + 1);
            SetLength(AptW, Length(AptW) + 1);
            AptX[Length(AptX) - 1] := I;
            AptY[Length(AptY) - 1] := J;
            AptW[Length(AptW) - 1] := GK[I + SURF_ORI_RADIUS] * GK[J + SURF_ORI_RADIUS];
          end;
    GD := GaussianKernel1D(SURF_PATCH_SZ, SURF_DESC_SIGMA);
    SetLength(DW, SURF_PATCH_SZ * SURF_PATCH_SZ);
    for I := 0 to SURF_PATCH_SZ - 1 do
      for J := 0 to SURF_PATCH_SZ - 1 do
          DW[I * SURF_PATCH_SZ + J] := GD[I] * GD[J];

    for K := 0 to Length(Keys) - 1 do
      begin
        S := Keys[K].Size * 1.2 / 9.0;
        GradSize := 2 * Round(2 * S);
        if (GradSize <= 0) or (GradSize > Src.Width) or (GradSize > Src.Height) then
          begin
            Keys[K].Size := -1;
            Continue;
          end;
        DescriptorDir := 270.0;
        if not Upright then
          begin
            BuildGradPatterns(GradSize, GX, GY);
            SetLength(XV, Length(AptX));
            SetLength(YV, Length(AptX));
            SetLength(AngleV, Length(AptX));
            NAngle := 0;
            for I := 0 to Length(AptX) - 1 do
              begin
                X := Round(Keys[K].X + AptX[I] * S - (GradSize - 1) / 2);
                Y := Round(Keys[K].Y + AptY[I] * S - (GradSize - 1) / 2);
                if (X < 0) or (Y < 0) or (X >= Src.Width - GradSize + 1) or
                  (Y >= Src.Height - GradSize + 1) then
                    Continue;
                VX := HaarSum(II, X, Y, GX, 2);
                VY := HaarSum(II, X, Y, GY, 2);
                XV[NAngle] := VX * AptW[I];
                YV[NAngle] := VY * AptW[I];
                Inc(NAngle);
              end;
            if NAngle = 0 then
              begin
                Keys[K].Size := -1;
                Continue;
              end;
            for I := 0 to NAngle - 1 do
                AngleV[I] := NormalizeAngle(RadToDeg(ArcTan2(YV[I], XV[I])));
            BestX := 0;
            BestY := 0;
            BestMag := 0;
            for I := 0 to 71 do
              begin
                SumX := 0;
                SumY := 0;
                for J := 0 to NAngle - 1 do
                  begin
                    DSize := Abs(Round(AngleV[J]) - I * SURF_ORI_SEARCH_INC);
                    if (DSize < SURF_ORI_WIN div 2) or
                      (DSize > 360 - SURF_ORI_WIN div 2) then
                      begin
                        SumX := SumX + XV[J];
                        SumY := SumY + YV[J];
                      end;
                  end;
                TempMag := SumX * SumX + SumY * SumY;
                if TempMag > BestMag then
                  begin
                    BestMag := TempMag;
                    BestX := SumX;
                    BestY := SumY;
                  end;
              end;
            DescriptorDir := NormalizeAngle(RadToDeg(ArcTan2(-BestY, BestX)));
          end;
        Keys[K].Angle := DescriptorDir;
        if not WantDescriptors then
            Continue;

        WinSize := Trunc((SURF_PATCH_SZ + 1) * S);
        if WinSize < 1 then
          begin
            Keys[K].Size := -1;
            Continue;
          end;
        Win := TRasterPlane8.Create;
        Patch := nil;
        try
          Win.SetSize(WinSize, WinSize, 0);
          if not Upright then
            begin
              Rad := DegToRad(DescriptorDir);
              SinDir := -Sin(Rad);
              CosDir := Cos(Rad);
              WinOffset := -(WinSize - 1) / 2;
              StartX := Keys[K].X + WinOffset * CosDir + WinOffset * SinDir;
              StartY := Keys[K].Y - WinOffset * SinDir + WinOffset * CosDir;
              for I := 0 to WinSize - 1 do
                begin
                  PixelX := StartX;
                  PixelY := StartY;
                  for J := 0 to WinSize - 1 do
                    begin
                      IX := Floor(PixelX);
                      IY := Floor(PixelY);
                      if (IX >= 0) and (IY >= 0) and (IX < Src.Width - 1) and
                        (IY < Src.Height - 1) then
                        begin
                          A := PixelX - IX;
                          B := PixelY - IY;
                          P00 := Src.Pixel[IX, IY];
                          P10 := Src.Pixel[IX + 1, IY];
                          P01 := Src.Pixel[IX, IY + 1];
                          P11 := Src.Pixel[IX + 1, IY + 1];
                          V := P00 * (1 - A) * (1 - B) + P10 * A * (1 - B) +
                            P01 * (1 - A) * B + P11 * A * B;
                          Win.Pixel[J, I] := Byte(CVTOOLClampInt(Round(V), 0, 255));
                        end
                      else
                        begin
                          IX := CVTOOLClampInt(Round(PixelX), 0, Src.Width - 1);
                          IY := CVTOOLClampInt(Round(PixelY), 0, Src.Height - 1);
                          Win.Pixel[J, I] := Src.Pixel[IX, IY];
                        end;
                      PixelX := PixelX + CosDir;
                      PixelY := PixelY - SinDir;
                    end;
                  StartX := StartX + SinDir;
                  StartY := StartY + CosDir;
                end;
            end
          else
            begin
              WinOffset := -(WinSize - 1) / 2;
              StartX := Round(Keys[K].X + WinOffset);
              StartY := Round(Keys[K].Y - WinOffset);
              for I := 0 to WinSize - 1 do
                begin
                  PixelX := StartX;
                  PixelY := StartY;
                  for J := 0 to WinSize - 1 do
                    begin
                      IX := CVTOOLClampInt(Round(PixelX), 0, Src.Width - 1);
                      IY := CVTOOLClampInt(Round(PixelY), 0, Src.Height - 1);
                      Win.Pixel[J, I] := Src.Pixel[IX, IY];
                      PixelY := PixelY - 1;
                    end;
                  StartX := StartX + 1;
                end;
            end;
          Patch := ResizePlane(Win, SURF_PATCH_SZ + 1, SURF_PATCH_SZ + 1,
            TCVTOOLResizeMethod(2));
          for I := 0 to SURF_PATCH_SZ - 1 do
            for J := 0 to SURF_PATCH_SZ - 1 do
              begin
                TX := Patch.Pixel[J + 1, I] - Patch.Pixel[J, I] +
                  Patch.Pixel[J + 1, I + 1] - Patch.Pixel[J, I + 1];
                TY := Patch.Pixel[J, I + 1] - Patch.Pixel[J, I] +
                  Patch.Pixel[J + 1, I + 1] - Patch.Pixel[J + 1, I];
                TX := TX * DW[I * SURF_PATCH_SZ + J];
                TY := TY * DW[I * SURF_PATCH_SZ + J];
                DX[I * SURF_PATCH_SZ + J] := TX;
                DY[I * SURF_PATCH_SZ + J] := TY;
              end;
          DSize := 64;
          if Extended then
              DSize := 128;
          SetLength(Desc, DSize);
          for I := 0 to DSize - 1 do
              Desc[I] := 0;
          SquareMag := 0;
          for CellY := 0 to 3 do
            for CellX := 0 to 3 do
              begin
                Base := (CellY * 4 + CellX) * (DSize div 16);
                for PY := CellY * 5 to CellY * 5 + 4 do
                  for PX := CellX * 5 to CellX * 5 + 4 do
                    begin
                      TX := DX[PY * SURF_PATCH_SZ + PX];
                      TY := DY[PY * SURF_PATCH_SZ + PX];
                      if Extended then
                        begin
                          if TY >= 0 then
                            begin
                              Desc[Base + 0] := Desc[Base + 0] + TX;
                              Desc[Base + 1] := Desc[Base + 1] + Abs(TX);
                            end
                          else
                            begin
                              Desc[Base + 2] := Desc[Base + 2] + TX;
                              Desc[Base + 3] := Desc[Base + 3] + Abs(TX);
                            end;
                          if TX >= 0 then
                            begin
                              Desc[Base + 4] := Desc[Base + 4] + TY;
                              Desc[Base + 5] := Desc[Base + 5] + Abs(TY);
                            end
                          else
                            begin
                              Desc[Base + 6] := Desc[Base + 6] + TY;
                              Desc[Base + 7] := Desc[Base + 7] + Abs(TY);
                            end;
                        end
                      else
                        begin
                          Desc[Base + 0] := Desc[Base + 0] + TX;
                          Desc[Base + 1] := Desc[Base + 1] + TY;
                          Desc[Base + 2] := Desc[Base + 2] + Abs(TX);
                          Desc[Base + 3] := Desc[Base + 3] + Abs(TY);
                        end;
                    end;
                for PX := 0 to (DSize div 16) - 1 do
                    SquareMag := SquareMag + Desc[Base + PX] * Desc[Base + PX];
              end;
          Scale := 1 / (Sqrt(SquareMag) + 1.1920929E-7);
          for I := 0 to DSize - 1 do
              Desc[I] := Desc[I] * Scale;
          Descriptors[K] := Desc;
        finally
          DisposeObject(Patch);
          DisposeObject(Win);
        end;
      end;
  finally
    DisposeObject(II);
  end;
end;

procedure RunSurf(const Src: TRasterPlane8; const HessianThreshold: Double;
  const Octaves, OctaveLayers: Integer; const Extended, Upright,
  WantDescriptors: Boolean; out Keys: TCVTOOLKeyPointArray;
  out Descriptors: TCVTOOLDescriptorArray);
var
  I, J: Integer;
begin
  SetLength(Keys, 0);
  SetLength(Descriptors, 0);
  if (Src = nil) or Src.IsEmpty then
      Exit;
  if HessianThreshold < 0 then
      raise EArgumentException.CreateFmt(
      'SURF: HessianThreshold must not be negative (given %f)',
      [HessianThreshold]);
  if Octaves <= 0 then
      raise EArgumentException.CreateFmt(
      'SURF: Octaves must be positive (given %d)', [Octaves]);
  if OctaveLayers <= 0 then
      raise EArgumentException.CreateFmt(
      'SURF: OctaveLayers must be positive (given %d)', [OctaveLayers]);
  DetectKeyPoints(Src, HessianThreshold, Octaves, OctaveLayers, Keys);
  PrepareOrientation(Src, Upright, WantDescriptors, Extended, Keys, Descriptors);
  { Remove keypoints whose orientation or descriptor could not be sampled. }
  J := 0;
  for I := 0 to Length(Keys) - 1 do
    if Keys[I].Size > 0 then
      begin
        if I <> J then
          begin
            Keys[J] := Keys[I];
            if WantDescriptors then
                Descriptors[J] := Descriptors[I];
          end;
        Inc(J);
      end;
  SetLength(Keys, J);
  if WantDescriptors then
      SetLength(Descriptors, J)
  else
      SetLength(Descriptors, 0);
end;

function SurfDetectPlane(const Src: TRasterPlane8;
  const HessianThreshold: Double; const Octaves, OctaveLayers: Integer;
  const Upright: Boolean): TCVTOOLKeyPointArray;
var
  Dummy: TCVTOOLDescriptorArray;
begin
  RunSurf(Src, HessianThreshold, Octaves, OctaveLayers, False, Upright, False,
    Result, Dummy);
end;

function SurfDetectAndComputePlane(const Src: TRasterPlane8;
  const HessianThreshold: Double; const Octaves, OctaveLayers: Integer;
  const Extended: Boolean; const Upright: Boolean;
  out Keys: TCVTOOLKeyPointArray;
  out Descriptors: TCVTOOLDescriptorArray): Integer;
begin
  RunSurf(Src, HessianThreshold, Octaves, OctaveLayers, Extended, Upright, True,
    Keys, Descriptors);
  Result := Length(Keys);
end;

function SurfDebugDetMap(const Src: TRasterPlane8;
  const Size, Step: Integer): TCVTOOLFloatMap;
var
  II: TCVTOOLIntegralImage;
  Trace: TCVTOOLFloatMap;
begin
  Result := TCVTOOLFloatMap.Create;
  Trace := TCVTOOLFloatMap.Create;
  try
    if (Src = nil) or Src.IsEmpty or (Step <= 0) then
        Exit;
    Result.SetSize(Src.Width div Step, Src.Height div Step, 0);
    Trace.SetSize(Result.Width, Result.Height, 0);
    II := TCVTOOLIntegralImage.Create;
    try
      II.Build(Src);
      CalcLayer(II, Size, Step, Result, Trace);
    finally
      DisposeObject(II);
    end;
  finally
    DisposeObject(Trace);
  end;
end;

end.
