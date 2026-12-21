{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : FAST corner detector (9_16, 7_12 and 5_8).           * }
{ *                                                                              * }
{ * Source of truth: opencv/modules/features2d/src/fast.cpp and fast_score.cpp.  * }
{ * The circular pattern, the three segment length K, the thresholded arc test   * }
{ * and the cornerScore contrast measure are reproduced for all three pattern    * }
{ * sizes. Non maximum suppression compares the score with the eight neighbours  * }
{ * exactly as FAST_t does through its three row score buffers.                  * }
{ *                                                                              * }
{ * Deviations, deliberate and visible in the output                             * }
{ * - The score map is a full Width x Height array of Integer instead of three   * }
{ * rotating row buffers. The compared pairs are identical, only memory layout   * }
{ * differs.                                                                    * }
{ * - Threshold is clamped to 0..255 like upstream. A non maximum suppressed     * }
{ * corner is kept only when its score is strictly greater than every compared   * }
{ * neighbour, so plateaus are not reported.                                     * }
{ * - Keypoints carry Size 7, Angle -1 and Octave 0, the same fixed fields as     * }
{ * upstream's scalar FAST path. Response is the cornerScore contrast.           * }
{ * - Results are sorted by Y then X so the transcript is deterministic on all   * }
{ * three targets; upstream's scalar path returns them row major.                * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Fast;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Features;

type
  { The three FAST patterns. 9_16 is the usual detector, 7_12 and 5_8 trade
    repeatability for speed on small images. }
  TCVTOOLFastPattern = (fpFast9_16, fpFast7_12, fpFast5_8);

{ Detect FAST corners on one 8 bit plane. Threshold is the contrast in
  grey levels, 0..255; NonMaxSuppression removes corners whose score is not a
  strict maximum of the eight neighbours. }
function FastDetectPlane(const Src: TRasterPlane8;
  const Threshold: Integer = 10;
  const NonMaxSuppression: Boolean = True;
  const Pattern: TCVTOOLFastPattern = fpFast9_16): TCVTOOLKeyPointArray;

{ Raster wrapper: grey conversion first, then the same detector. }
function FastDetectRaster(const Src: TMRaster;
  const Threshold: Integer = 10;
  const NonMaxSuppression: Boolean = True;
  const Pattern: TCVTOOLFastPattern = fpFast9_16;
  const GrayMode: TCVTOOLGrayMode = gmAverage): TCVTOOLKeyPointArray;

implementation

const
  FAST16_DX: array [0 .. 15] of Integer =
    (0, 1, 2, 3, 3, 3, 2, 1, 0, -1, -2, -3, -3, -3, -2, -1);
  FAST16_DY: array [0 .. 15] of Integer =
    (3, 3, 2, 1, 0, -1, -2, -3, -3, -3, -2, -1, 0, 1, 2, 3);
  FAST12_DX: array [0 .. 11] of Integer =
    (0, 1, 2, 2, 2, 1, 0, -1, -2, -2, -2, -1);
  FAST12_DY: array [0 .. 11] of Integer =
    (2, 2, 1, 0, -1, -2, -2, -2, -1, 0, 1, 2);
  FAST8_DX: array [0 .. 7] of Integer =
    (0, 1, 1, 1, 0, -1, -1, -1);
  FAST8_DY: array [0 .. 7] of Integer =
    (1, 1, 0, -1, -1, -1, 0, 1);

function PatternSizeOf(const Pattern: TCVTOOLFastPattern): Integer;
begin
  case Pattern of
    fpFast7_12: Result := 12;
    fpFast5_8: Result := 8;
  else
    Result := 16;
  end;
end;

procedure GetOffset(const Pattern: TCVTOOLFastPattern; const Index: Integer;
  out DX, DY: Integer);
begin
  case Pattern of
    fpFast7_12:
      begin
        DX := FAST12_DX[Index];
        DY := FAST12_DY[Index];
      end;
    fpFast5_8:
      begin
        DX := FAST8_DX[Index];
        DY := FAST8_DY[Index];
      end;
  else
    begin
      DX := FAST16_DX[Index];
      DY := FAST16_DY[Index];
    end;
  end;
end;

{ Contrast score of fast_score.cpp. D[k] = centre - ring[k]. The first pass
  finds the smallest positive arc contrast a0; the second the largest negative
  arc contrast b0; the returned score is -b0 - 1. }
function CornerScore(const Src: TRasterPlane8; const X, Y: Integer;
  const Pattern: TCVTOOLFastPattern; const Threshold: Integer): Integer;
var
  PS, K, N, I, J, A, B, A0, B0, V, Last, Early, MidEnd: Integer;
  D: array [0 .. 24] of Integer;
  DX, DY: Integer;
begin
  PS := PatternSizeOf(Pattern);
  K := PS div 2;
  N := K * 3 + 1;
  V := Src.Pixel[X, Y];
  for I := 0 to N - 1 do
    begin
      GetOffset(Pattern, I mod PS, DX, DY);
      D[I] := V - Src.Pixel[X + DX, Y + DY];
    end;
  case PS of
    16:
      begin
        Last := 9;
        Early := 5;
        MidEnd := 8;
      end;
    12:
      begin
        Last := 7;
        Early := 4;
        MidEnd := 6;
      end;
  else
    begin
      Last := 5;
      Early := 3;
      MidEnd := 4;
    end;
  end;

  A0 := Threshold;
  I := 0;
  while I < PS do
    begin
      A := Min(D[I + 1], D[I + 2]);
      A := Min(A, D[I + 3]);
      if A > A0 then
        begin
          for J := 4 to MidEnd do
              A := Min(A, D[I + J]);
          A0 := Max(A0, Min(A, D[I]));
          A0 := Max(A0, Min(A, D[I + Last]));
        end;
      Inc(I, 2);
    end;

  B0 := -A0;
  I := 0;
  while I < PS do
    begin
      B := Max(D[I + 1], D[I + 2]);
      B := Max(B, D[I + 3]);
      for J := 4 to Early do
          B := Max(B, D[I + J]);
      if B < B0 then
        begin
          for J := Early + 1 to MidEnd do
              B := Max(B, D[I + J]);
          B0 := Min(B0, Max(B, D[I]));
          B0 := Min(B0, Max(B, D[I + Last]));
        end;
      Inc(I, 2);
    end;
  Result := -B0 - 1;
end;

function IsCorner(const Src: TRasterPlane8; const X, Y, Threshold: Integer;
  const Pattern: TCVTOOLFastPattern): Boolean;
var
  PS, K, I, Count, V, VT: Integer;
  DX, DY: Integer;
begin
  PS := PatternSizeOf(Pattern);
  K := PS div 2;
  V := Src.Pixel[X, Y];
  Count := 0;
  for I := 0 to PS * 2 - 1 do
    begin
      GetOffset(Pattern, I mod PS, DX, DY);
      VT := Src.Pixel[X + DX, Y + DY];
      if VT > V + Threshold then
          Inc(Count)
      else
          Count := 0;
      if Count > K then
          Exit(True);
    end;
  Count := 0;
  for I := 0 to PS * 2 - 1 do
    begin
      GetOffset(Pattern, I mod PS, DX, DY);
      VT := Src.Pixel[X + DX, Y + DY];
      if VT < V - Threshold then
          Inc(Count)
      else
          Count := 0;
      if Count > K then
          Exit(True);
    end;
  Result := False;
end;

procedure SortFastKeyPoints(var A: TCVTOOLKeyPointArray);
var
  I, J: Integer;
  T: TCVTOOLKeyPoint;
begin
  for I := 1 to Length(A) - 1 do
    begin
      T := A[I];
      J := I - 1;
      while (J >= 0) and ((A[J].Y > T.Y) or
        ((A[J].Y = T.Y) and (A[J].X > T.X))) do
        begin
          A[J + 1] := A[J];
          Dec(J);
        end;
      A[J + 1] := T;
    end;
end;

function FastDetectPlane(const Src: TRasterPlane8;
  const Threshold: Integer; const NonMaxSuppression: Boolean;
  const Pattern: TCVTOOLFastPattern): TCVTOOLKeyPointArray;
var
  W, H, X, Y, T, PS, Score: Integer;
  Scores: array of Integer;
  IsCand: array of Boolean;
  K: TCVTOOLKeyPoint;
  Better: Boolean;
  NX, NY: Integer;
begin
  SetLength(Result, 0);
  if (Src = nil) or Src.IsEmpty then
      Exit;
  W := Src.Width;
  H := Src.Height;
  if (W < 7) or (H < 7) then
      Exit;
  T := CVTOOLClampInt(Threshold, 0, 255);
  PS := PatternSizeOf(Pattern);
  SetLength(Scores, W * H);
  SetLength(IsCand, W * H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        Scores[X + Y * W] := 0;
        IsCand[X + Y * W] := False;
      end;
  for Y := 3 to H - 4 do
    for X := 3 to W - 4 do
      if IsCorner(Src, X, Y, T, Pattern) then
        begin
          Score := CornerScore(Src, X, Y, Pattern, T);
          Scores[X + Y * W] := Score;
          IsCand[X + Y * W] := True;
        end;

  for Y := 3 to H - 4 do
    for X := 3 to W - 4 do
      if IsCand[X + Y * W] then
        begin
          Better := False;
          if NonMaxSuppression then
            for NY := Y - 1 to Y + 1 do
              for NX := X - 1 to X + 1 do
                if (NX <> X) or (NY <> Y) then
                  if (NX >= 0) and (NX < W) and (NY >= 0) and (NY < H) then
                    if Scores[NX + NY * W] > Scores[X + Y * W] then
                        Better := True;
          if not Better then
            begin
              K.X := X;
              K.Y := Y;
              K.Size := 7;
              K.Angle := -1;
              K.Response := Scores[X + Y * W];
              K.Octave := 0;
              K.ClassId := 0;
              SetLength(Result, Length(Result) + 1);
              Result[Length(Result) - 1] := K;
            end;
        end;
  SortFastKeyPoints(Result);
end;

function FastDetectRaster(const Src: TMRaster;
  const Threshold: Integer; const NonMaxSuppression: Boolean;
  const Pattern: TCVTOOLFastPattern;
  const GrayMode: TCVTOOLGrayMode): TCVTOOLKeyPointArray;
var
  Plane: TRasterPlane8;
begin
  SetLength(Result, 0);
  if Src = nil then
      Exit;
  Plane := TRasterPlane8.Create;
  try
    Plane.BuildFromRaster(Src, GrayMode);
    Result := FastDetectPlane(Plane, Threshold, NonMaxSuppression, Pattern);
  finally
    DisposeObject(Plane);
  end;
end;

end.
