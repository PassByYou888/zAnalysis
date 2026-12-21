{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : ORB oriented FAST keypoints and rBRIEF descriptors.  * }
{ *                                                                              * }
{ * Source of truth: modules/features2d/src/orb.cpp.                            * }
{ *                                                                              * }
{ * Pipeline reproduced                                                          * }
{ *   1. a scale pyramid of Levels images with ScaleFactor;                      * }
{ *   2. FAST 9_16 detection per level with FastThreshold and non maximum        * }
{ *      suppression;                                                            * }
{ *   3. an edge margin filter and a 7 x 7 Harris response used for ranking;     * }
{ *   4. the top MaxFeatures points across all levels;                           * }
{ *   5. orientation from the intensity centroid in a circular patch;            * }
{ *   6. the exact 256 pair bit_pattern_31 BRIEF pattern, rotated by the         * }
{ *      keypoint angle, packed as 32 descriptor bytes.                          * }
{ *                                                                              * }
{ * Deviations from OpenCV:                                                      * }
{ *   - pyramid levels use bilinear ResizePlane instead of the upstream resize   * }
{ *     with its own border handling;                                            * }
{ *   - FAST points come from the existing CVTOOL.Fast unit and are ranked by a   * }
{ *     local double Harris response instead of OpenCV's float path;             * }
{ *   - MaxFeatures is a global cap after the per level union, not the exact     * }
{ *     per level distribution used by ORB;                                      * }
{ *   - only WTA_K=2 and the 32 byte descriptor are exposed;                      * }
{ *   - descriptors are byte arrays and matching is Hamming, because the shared  * }
{ *     float L2 matcher is not meaningful for binary strings.                   * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Orb;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Features,
  Z.MemoryRaster.CVTOOL.Resize,
  Z.MemoryRaster.CVTOOL.Fast;

type
  TCVTOOLOrbDescriptor = array of Byte;
  TCVTOOLOrbDescriptorArray = array of TCVTOOLOrbDescriptor;

  TCVTOOLOrbMatch = record
    QueryIndex, TrainIndex, Distance: Integer;
  end;

  TCVTOOLOrbMatchArray = array of TCVTOOLOrbMatch;

{ Detect oriented FAST keypoints and compute one 32 byte rBRIEF descriptor per
  keypoint. The out parameters are first so FPC can keep every optional
  parameter at the end of the list. }
function OrbDetectAndComputePlane(const Src: TRasterPlane8;
  out Keys: TCVTOOLKeyPointArray;
  out Descriptors: TCVTOOLOrbDescriptorArray;
  const MaxFeatures: Integer = 500;
  const ScaleFactor: Double = 1.2;
  const Levels: Integer = 8;
  const FastThreshold: Integer = 20;
  const EdgeThreshold: Integer = 31;
  const PatchSize: Integer = 31;
  const HarrisK: Double = 0.04): Integer;

function OrbDetectPlane(const Src: TRasterPlane8;
  const MaxFeatures: Integer = 500;
  const ScaleFactor: Double = 1.2;
  const Levels: Integer = 8;
  const FastThreshold: Integer = 20;
  const EdgeThreshold: Integer = 31;
  const PatchSize: Integer = 31;
  const HarrisK: Double = 0.04): TCVTOOLKeyPointArray;

function OrbDescriptorDistance(const A, B: TCVTOOLOrbDescriptor): Integer;

{ Full scan Hamming nearest neighbour. CrossCheck keeps a pair only when each
  endpoint selected the other. Distances above MaxDistance are dropped. }
function MatchOrbDescriptorsHamming(const Query, Train: TCVTOOLOrbDescriptorArray;
  const CrossCheck: Boolean = True;
  const MaxDistance: Integer = 64): TCVTOOLOrbMatchArray;

implementation

type
  TOrbLevel = record
    Plane: TRasterPlane8;
    Scale: Double;
    Owned: Boolean;
  end;

  TOrbCandidate = record
    Key: TCVTOOLKeyPoint;
    Level: Integer;
    LocalX, LocalY: Double;
  end;

const
  ORB_PATTERN: array [0 .. 1023] of ShortInt = (
    8, -3, 9, 5, 4, 2, 7, -12, -11, 9, -8, 2, 7, -12, 12, -13,
    2, -13, 2, 12, 1, -7, 1, 6, -2, -10, -2, -4, -13, -13, -11, -8,
    -13, -3, -12, -9, 10, 4, 11, 9, -13, -8, -8, -9, -11, 7, -9, 12,
    7, 7, 12, 6, -4, -5, -3, 0, -13, 2, -12, -3, -9, 0, -7, 5,
    12, -6, 12, -1, -3, 6, -2, 12, -6, -13, -4, -8, 11, -13, 12, -8,
    4, 7, 5, 1, 5, -3, 10, -3, 3, -7, 6, 12, -8, -7, -6, -2,
    -2, 11, -1, -10, -13, 12, -8, 10, -7, 3, -5, -3, -4, 2, -3, 7,
    -10, -12, -6, 11, 5, -12, 6, -7, 5, -6, 7, -1, 1, 0, 4, -5,
    9, 11, 11, -13, 4, 7, 4, 12, 2, -1, 4, 4, -4, -12, -2, 7,
    -8, -5, -7, -10, 4, 11, 9, 12, 0, -8, 1, -13, -13, -2, -8, 2,
    -3, -2, -2, 3, -6, 9, -4, -9, 8, 12, 10, 7, 0, 9, 1, 3,
    7, -5, 11, -10, -13, -6, -11, 0, 10, 7, 12, 1, -6, -3, -6, 12,
    10, -9, 12, -4, -13, 8, -8, -12, -13, 0, -8, -4, 3, 3, 7, 8,
    5, 7, 10, -7, -1, 7, 1, -12, 3, -10, 5, 6, 2, -4, 3, -10,
    -13, 0, -13, 5, -13, -7, -12, 12, -13, 3, -11, 8, -7, 12, -4, 7,
    6, -10, 12, 8, -9, -1, -7, -6, -2, -5, 0, 12, -12, 5, -7, 5,
    3, -10, 8, -13, -7, -7, -4, 5, -3, -2, -1, -7, 2, 9, 5, -11,
    -11, -13, -5, -13, -1, 6, 0, -1, 5, -3, 5, 2, -4, -13, -4, 12,
    -9, -6, -9, 6, -12, -10, -8, -4, 10, 2, 12, -3, 7, 12, 12, 12,
    -7, -13, -6, 5, -4, 9, -3, 4, 7, -1, 12, 2, -7, 6, -5, 1,
    -13, 11, -12, 5, -3, 7, -2, -6, 7, -8, 12, -7, -13, -7, -11, -12,
    1, -3, 12, 12, 2, -6, 3, 0, -4, 3, -2, -13, -1, -13, 1, 9,
    7, 1, 8, -6, 1, -1, 3, 12, 9, 1, 12, 6, -1, -9, -1, 3,
    -13, -13, -10, 5, 7, 7, 10, 12, 12, -5, 12, 9, 6, 3, 7, 11,
    5, -13, 6, 10, 2, -12, 2, 3, 3, 8, 4, -6, 2, 6, 12, -13,
    9, -12, 10, 3, -8, 4, -7, 9, -11, 12, -4, -6, 1, 12, 2, -8,
    6, -9, 7, -4, 2, 3, 3, -2, 6, 3, 11, 0, 3, -3, 8, -8,
    7, 8, 9, 3, -11, -5, -6, -4, -10, 11, -5, 10, -5, -8, -3, 12,
    -10, 5, -9, 0, 8, -1, 12, -6, 4, -6, 6, -11, -10, 12, -8, 7,
    4, -2, 6, 7, -2, 0, -2, 12, -5, -8, -5, 2, 7, -6, 10, 12,
    -9, -13, -8, -8, -5, -13, -5, -2, 8, -8, 9, -13, -9, -11, -9, 0,
    1, -8, 1, -2, 7, -4, 9, 1, -2, 1, -1, -4, 11, -6, 12, -11,
    -12, -9, -6, 4, 3, 7, 7, 12, 5, 5, 10, 8, 0, -4, 2, 8,
    -9, 12, -5, -13, 0, 7, 2, 12, -1, 2, 1, 7, 5, 11, 7, -9,
    3, 5, 6, -8, -13, -4, -8, 9, -5, 9, -3, -3, -4, -7, -3, -12,
    6, 5, 8, 0, -7, 6, -6, 12, -13, 6, -5, -2, 1, -10, 3, 10,
    4, 1, 8, -4, -2, -2, 2, -13, 2, -12, 12, 12, -2, -13, 0, -6,
    4, 1, 9, 3, -6, -10, -3, -5, -3, -13, -1, 1, 7, 5, 12, -11,
    4, -2, 5, -7, -13, 9, -9, -5, 7, 1, 8, 6, 7, -8, 7, 6,
    -7, -4, -7, 1, -8, 11, -7, -8, -13, 6, -12, -8, 2, 4, 3, 9,
    10, -5, 12, 3, -6, -5, -6, 7, 8, -3, 9, -8, 2, -12, 2, 8,
    -11, -2, -10, 3, -12, -13, -7, -9, -11, 0, -10, -5, 5, -3, 11, 8,
    -2, -13, -1, 12, -1, -8, 0, 9, -13, -11, -12, -5, -10, -2, -10, 11,
    -3, 9, -2, -13, 2, -3, 3, 2, -9, -13, -4, 0, -4, 6, -3, -10,
    -4, 12, -2, -7, -6, -11, -4, 9, 6, -3, 6, 11, -13, 11, -5, 5,
    11, 11, 12, 6, 7, -5, 12, -2, -1, 12, 0, 7, -4, -8, -3, -2,
    -7, 1, -6, 7, -13, -12, -8, -13, -7, -2, -6, -8, -8, 5, -6, -9,
    -5, -1, -4, 5, -13, 7, -8, 10, 1, 5, 5, -13, 1, 0, 10, -13,
    9, 12, 10, -1, 5, -8, 10, -9, -1, 11, 1, -13, -9, -3, -6, 2,
    -1, -10, 1, 12, -13, 1, -8, -10, 8, -11, 10, -6, 2, -13, 3, -6,
    7, -13, 12, -9, -10, -10, -5, -7, -10, -8, -8, -13, 4, -6, 8, 5,
    3, 12, 8, -13, -4, 2, -3, -3, 5, -13, 10, -12, 4, -13, 5, -1,
    -9, 9, -4, 3, 0, 3, 3, -9, -12, 1, -6, 1, 3, 2, 4, -8,
    -10, -10, -10, 9, 8, -13, 12, 12, -8, -12, -6, -5, 2, 2, 3, 7,
    10, 6, 11, -8, 6, 8, 8, -12, -7, 10, -6, 5, -3, -9, -3, 9,
    -1, -13, -1, 5, -3, -7, -3, 4, -8, -2, -8, 3, 4, 2, 12, 12,
    2, -5, 3, 11, 6, -9, 11, -13, 3, -1, 7, 12, 11, -1, 12, 4,
    -3, 0, -3, 6, 4, -11, 4, 12, 2, -4, 2, 1, -10, -6, -8, 1,
    -13, 7, -11, 1, -13, 12, -11, -13, 6, 0, 11, -13, 0, -1, 1, 4,
    -13, 3, -9, -2, -9, 8, -6, -3, -13, -6, -8, -2, 5, -9, 8, 10,
    2, 7, 3, -9, -1, -6, -1, -1, 9, 5, 11, -2, 11, -3, 12, -8,
    3, 0, 3, 5, -1, 4, 0, 10, 3, -6, 4, 5, -13, 0, -10, 5,
    5, 8, 12, 11, 8, 9, 9, -6, 7, -4, 8, -12, -10, 4, -10, 9,
    7, 3, 12, 4, 9, -7, 10, -2, 7, 0, 12, -2, -1, -6, 0, -11
  );

function OrbNormalizeAngle(const A: Double): Double;
begin
  Result := A;
  while Result < 0 do
      Result := Result + 360;
  while Result >= 360 do
      Result := Result - 360;
end;

function OrbSample(const P: TRasterPlane8;
  const X, Y: Integer): Byte;
var
  CX, CY: Integer;
begin
  CX := CVTOOLClampInt(X, 0, P.Width - 1);
  CY := CVTOOLClampInt(Y, 0, P.Height - 1);
  Result := P.Pixel[CX, CY];
end;

function OrbHarrisResponse(const P: TRasterPlane8;
  const CX, CY, BlockSize: Integer; const K: Double): Double;
var
  I, J, PX, PY, IX, IY: Integer;
  A, B, C, Scale, Scale4: Double;
begin
  A := 0;
  B := 0;
  C := 0;
  for I := 0 to BlockSize - 1 do
    for J := 0 to BlockSize - 1 do
      begin
        PX := CX - BlockSize div 2 + J;
        PY := CY - BlockSize div 2 + I;
        IX := (Integer(P.Pixel[PX + 1, PY]) - Integer(P.Pixel[PX - 1, PY])) * 2
          + (Integer(P.Pixel[PX - 1, PY - 1]) - Integer(P.Pixel[PX + 1, PY - 1]))
          + (Integer(P.Pixel[PX - 1, PY + 1]) - Integer(P.Pixel[PX + 1, PY + 1]));
        IY := (Integer(P.Pixel[PX, PY + 1]) - Integer(P.Pixel[PX, PY - 1])) * 2
          + (Integer(P.Pixel[PX - 1, PY + 1]) - Integer(P.Pixel[PX - 1, PY - 1]))
          + (Integer(P.Pixel[PX + 1, PY + 1]) - Integer(P.Pixel[PX + 1, PY - 1]));
        A := A + IX * IX;
        B := B + IY * IY;
        C := C + IX * IY;
      end;
  Scale := 1 / ((1 shl 2) * BlockSize * 255);
  Scale4 := Scale * Scale * Scale * Scale;
  Result := (A * B - C * C - K * (A + B) * (A + B)) * Scale4;
end;

{ OpenCV's IC_Angle: intensity centroid in a circular patch. }
function OrbICAngle(const P: TRasterPlane8;
  const CX, CY, HalfK: Integer): Double;
var
  U, V, D, VSum, VPlus, VMinus, M01, M10: Integer;
begin
  M01 := 0;
  M10 := 0;
  for U := -HalfK to HalfK do
      M10 := M10 + U * Integer(P.Pixel[CX + U, CY]);
  for V := 1 to HalfK do
    begin
      D := Trunc(Sqrt(HalfK * HalfK - V * V));
      VSum := 0;
      for U := -D to D do
        begin
          VPlus := P.Pixel[CX + U, CY + V];
          VMinus := P.Pixel[CX + U, CY - V];
          VSum := VSum + (VPlus - VMinus);
          M10 := M10 + U * (VPlus + VMinus);
        end;
      M01 := M01 + V * VSum;
    end;
  Result := OrbNormalizeAngle(RadToDeg(ArcTan2(M01, M10)));
end;

function OrbDescriptorAt(const P: TRasterPlane8;
  const CX, CY: Integer; const Angle: Double): TCVTOOLOrbDescriptor;
var
  I, B, Base, X0, Y0, X1, Y1, IX, IY: Integer;
  T0, T1: Byte;
  V: Integer;
  C, S: Double;
begin
  SetLength(Result, 32);
  C := Cos(DegToRad(Angle));
  S := Sin(DegToRad(Angle));
  for I := 0 to 31 do
    begin
      V := 0;
      for B := 0 to 7 do
        begin
          Base := I * 16 + B * 4;
          X0 := ORB_PATTERN[Base];
          Y0 := ORB_PATTERN[Base + 1];
          X1 := ORB_PATTERN[Base + 2];
          Y1 := ORB_PATTERN[Base + 3];
          IX := Round(X0 * C - Y0 * S);
          IY := Round(X0 * S + Y0 * C);
          T0 := OrbSample(P, CX + IX, CY + IY);
          IX := Round(X1 * C - Y1 * S);
          IY := Round(X1 * S + Y1 * C);
          T1 := OrbSample(P, CX + IX, CY + IY);
          if T0 < T1 then
              V := V or (1 shl B);
        end;
      Result[I] := Byte(V);
    end;
end;

procedure OrbSortCandidates(var A: array of TOrbCandidate);
var
  I, J: Integer;
  T: TOrbCandidate;
begin
  for I := 1 to High(A) do
    begin
      T := A[I];
      J := I - 1;
      while (J >= 0) and ((A[J].Key.Response < T.Key.Response) or
        ((A[J].Key.Response = T.Key.Response) and
        (A[J].Key.Octave > T.Key.Octave))) do
        begin
          A[J + 1] := A[J];
          Dec(J);
        end;
      A[J + 1] := T;
    end;
end;

procedure OrbBuildPyramid(const Src: TRasterPlane8;
  const Levels: Integer; const ScaleFactor: Double;
  const PatchSize: Integer; out Lv: array of TOrbLevel;
  out Count: Integer);
var
  I, W, H: Integer;
  Scale: Double;
begin
  Count := 0;
  if (Levels < 1) or (Src = nil) or Src.IsEmpty then
      Exit;
  Scale := 1;
  for I := 0 to Levels - 1 do
    begin
      Lv[I].Plane := nil;
      Lv[I].Owned := False;
      Lv[I].Scale := Scale;
      if I = 0 then
        begin
          Lv[I].Plane := Src;
          Count := 1;
        end
      else
        begin
          W := Round(Src.Width / Scale);
          H := Round(Src.Height / Scale);
          if (W < PatchSize + 2) or (H < PatchSize + 2) then
              Break;
          Lv[I].Plane := ResizePlane(Src, W, H, rmLinear);
          Lv[I].Owned := True;
          Count := I + 1;
        end;
      Scale := Scale * ScaleFactor;
      if (I > 0) and (Lv[I].Plane = nil) then
          Break;
    end;
end;

function OrbDetectAndComputePlane(const Src: TRasterPlane8;
  out Keys: TCVTOOLKeyPointArray;
  out Descriptors: TCVTOOLOrbDescriptorArray;
  const MaxFeatures: Integer; const ScaleFactor: Double;
  const Levels: Integer; const FastThreshold: Integer;
  const EdgeThreshold: Integer; const PatchSize: Integer;
  const HarrisK: Double): Integer;
var
  Lv: array [0 .. 31] of TOrbLevel;
  LevelCount, I, J, N, Margin, HalfK, CX, CY: Integer;
  FastKeys: TCVTOOLKeyPointArray;
  Cand: array of TOrbCandidate;
  CCount, Keep, L: Integer;
  P: TRasterPlane8;
begin
  SetLength(Keys, 0);
  SetLength(Descriptors, 0);
  Result := 0;
  if (Src = nil) or Src.IsEmpty or (Levels <= 0) or (Levels > 32) or
    (ScaleFactor <= 1) or (PatchSize < 31) then
      Exit;
  Margin := Max(EdgeThreshold, PatchSize div 2 + 2);
  HalfK := PatchSize div 2;
  OrbBuildPyramid(Src, Levels, ScaleFactor, PatchSize, Lv, LevelCount);
  try
    SetLength(Cand, 0);
    CCount := 0;
    for L := 0 to LevelCount - 1 do
      begin
        P := Lv[L].Plane;
        FastKeys := FastDetectPlane(P, FastThreshold, True, fpFast9_16);
        for I := 0 to Length(FastKeys) - 1 do
          begin
            CX := Round(FastKeys[I].X);
            CY := Round(FastKeys[I].Y);
            if (CX < Margin) or (CY < Margin) or
              (CX >= P.Width - Margin) or (CY >= P.Height - Margin) then
                Continue;
            SetLength(Cand, CCount + 1);
            Cand[CCount].Key := FastKeys[I];
            Cand[CCount].Key.X := CX * Lv[L].Scale;
            Cand[CCount].Key.Y := CY * Lv[L].Scale;
            Cand[CCount].Key.Size := PatchSize * Lv[L].Scale;
            Cand[CCount].Key.Angle := 0;
            Cand[CCount].Key.Response := OrbHarrisResponse(P, CX, CY, 7, HarrisK);
            Cand[CCount].Key.Octave := L;
            Cand[CCount].Key.ClassId := 0;
            Cand[CCount].Level := L;
            Cand[CCount].LocalX := CX;
            Cand[CCount].LocalY := CY;
            Inc(CCount);
          end;
      end;
    OrbSortCandidates(Cand);
    if (MaxFeatures > 0) and (CCount > MaxFeatures) then
        CCount := MaxFeatures;
    Keep := CCount;
    SetLength(Keys, Keep);
    SetLength(Descriptors, Keep);
    for I := 0 to Keep - 1 do
      begin
        Keys[I] := Cand[I].Key;
        L := Cand[I].Level;
        P := Lv[L].Plane;
        Keys[I].Angle := OrbICAngle(P, Round(Cand[I].LocalX),
          Round(Cand[I].LocalY), HalfK);
        Descriptors[I] := OrbDescriptorAt(P, Round(Cand[I].LocalX),
          Round(Cand[I].LocalY), Keys[I].Angle);
      end;
    Result := Keep;
  finally
    for I := 1 to LevelCount - 1 do
      if Lv[I].Owned then
          Lv[I].Plane.Free;
  end;
end;

function OrbDetectPlane(const Src: TRasterPlane8;
  const MaxFeatures: Integer; const ScaleFactor: Double;
  const Levels: Integer; const FastThreshold: Integer;
  const EdgeThreshold: Integer; const PatchSize: Integer;
  const HarrisK: Double): TCVTOOLKeyPointArray;
var
  D: TCVTOOLOrbDescriptorArray;
begin
  OrbDetectAndComputePlane(Src, Result, D, MaxFeatures, ScaleFactor, Levels,
    FastThreshold, EdgeThreshold, PatchSize, HarrisK);
end;

function OrbDescriptorDistance(const A, B: TCVTOOLOrbDescriptor): Integer;
var
  I, V: Integer;
begin
  if Length(A) <> 32 then
      raise EArgumentException.CreateFmt(
      'OrbDescriptorDistance: left descriptor has %d bytes, expected 32',
      [Length(A)]);
  if Length(B) <> 32 then
      raise EArgumentException.CreateFmt(
      'OrbDescriptorDistance: right descriptor has %d bytes, expected 32',
      [Length(B)]);
  Result := 0;
  for I := 0 to 31 do
    begin
      V := A[I] xor B[I];
      while V <> 0 do
        begin
          Inc(Result);
          V := V and (V - 1);
        end;
    end;
end;

function MatchOrbDescriptorsHamming(const Query, Train: TCVTOOLOrbDescriptorArray;
  const CrossCheck: Boolean; const MaxDistance: Integer): TCVTOOLOrbMatchArray;
var
  Q, T, BestT, BestD, D, N: Integer;
  Reverse: array of Integer;
  M: TCVTOOLOrbMatch;
  I, J: Integer;
begin
  SetLength(Result, 0);
  if (Length(Query) = 0) or (Length(Train) = 0) then
      Exit;
  for Q := 0 to Length(Query) - 1 do
    if Length(Query[Q]) <> 32 then
        raise EArgumentException.CreateFmt(
        'MatchOrbDescriptorsHamming: query %d has %d bytes, expected 32',
        [Q, Length(Query[Q])]);
  for T := 0 to Length(Train) - 1 do
    if Length(Train[T]) <> 32 then
        raise EArgumentException.CreateFmt(
        'MatchOrbDescriptorsHamming: train %d has %d bytes, expected 32',
        [T, Length(Train[T])]);
  SetLength(Reverse, Length(Train));
  for T := 0 to High(Reverse) do
      Reverse[T] := -1;
  for Q := 0 to Length(Query) - 1 do
    begin
      BestT := -1;
      BestD := MaxInt;
      for T := 0 to Length(Train) - 1 do
        begin
          D := OrbDescriptorDistance(Query[Q], Train[T]);
          if D < BestD then
            begin
              BestD := D;
              BestT := T;
            end;
        end;
      if (BestT >= 0) and (BestD <= MaxDistance) then
        begin
          if (Reverse[BestT] < 0) or (BestD <
            OrbDescriptorDistance(Query[Reverse[BestT]], Train[BestT])) then
              Reverse[BestT] := Q;
        end;
    end;
  N := 0;
  for Q := 0 to Length(Query) - 1 do
    begin
      BestT := -1;
      BestD := MaxInt;
      for T := 0 to Length(Train) - 1 do
        begin
          D := OrbDescriptorDistance(Query[Q], Train[T]);
          if D < BestD then
            begin
              BestD := D;
              BestT := T;
            end;
        end;
      if (BestT >= 0) and (BestD <= MaxDistance) and
        ((not CrossCheck) or (Reverse[BestT] = Q)) then
        begin
          SetLength(Result, N + 1);
          Result[N].QueryIndex := Q;
          Result[N].TrainIndex := BestT;
          Result[N].Distance := BestD;
          Inc(N);
        end;
    end;
  for I := 1 to High(Result) do
    begin
      M := Result[I];
      J := I - 1;
      while (J >= 0) and ((Result[J].Distance > M.Distance) or
        ((Result[J].Distance = M.Distance) and
        (Result[J].QueryIndex > M.QueryIndex))) do
        begin
          Result[J + 1] := Result[J];
          Dec(J);
        end;
      Result[J + 1] := M;
    end;
end;

end.

