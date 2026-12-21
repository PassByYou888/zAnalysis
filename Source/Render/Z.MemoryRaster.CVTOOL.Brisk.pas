{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : BRISK keypoints and 512 bit binary descriptors.       * }
{ *                                                                              * }
{ * Source of truth: modules/features2d/src/brisk.cpp.                           * }
{ *                                                                              * }
{ * Pipeline reproduced                                                          * }
{ *   1. a scale pyramid with ScaleFactor and Levels;                            * }
{ *   2. FAST 9_16 corners per level with an edge margin;                        * }
{ *   3. orientation from the intensity centroid of the keypoint patch;          * }
{ *   4. a concentric ring sampling pattern rotated by the keypoint angle;       * }
{ *   5. 512 short pair intensity comparisons packed into 64 bytes.              * }
{ *                                                                              * }
{ * Deviations from OpenCV:                                                      * }
{ *   - the upstream AGAST scale-space detector is replaced by the existing      * }
{ *     CVTOOL.Fast detector on each pyramid level; the upstream sub-pixel      * }
{ *     scale refinement is not reproduced;                                      * }
{ *   - the 60 point ring layout and the 512 pair list are generated             * }
{ *     deterministically from the ring geometry instead of the fixed BRISK     * }
{ *     pattern table. The descriptor is therefore BRISK shaped, not bit         * }
{ *     identical to cv::BRISK;                                                  * }
{ *   - orientation uses the intensity centroid rather than the long pair        * }
{ *     gradient sum;                                                            * }
{ *   - MaxFeatures is a global response-ranked cap, 0 means unlimited.          * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Brisk;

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
  TCVTOOLBriskDescriptor = array of Byte;
  TCVTOOLBriskDescriptorArray = array of TCVTOOLBriskDescriptor;

  TCVTOOLBriskMatch = record
    QueryIndex, TrainIndex, Distance: Integer;
  end;

  TCVTOOLBriskMatchArray = array of TCVTOOLBriskMatch;

{ Detect BRISK keypoints and compute one 64 byte descriptor per keypoint.
  MaxFeatures = 0 keeps every surviving keypoint. }
function BriskDetectAndComputePlane(const Src: TRasterPlane8;
  out Keys: TCVTOOLKeyPointArray;
  out Descriptors: TCVTOOLBriskDescriptorArray;
  const MaxFeatures: Integer = 500;
  const Levels: Integer = 4;
  const FastThreshold: Integer = 20;
  const PatchRadius: Integer = 15): Integer;

function BriskDetectPlane(const Src: TRasterPlane8;
  const MaxFeatures: Integer = 500;
  const Levels: Integer = 4;
  const FastThreshold: Integer = 20;
  const PatchRadius: Integer = 15): TCVTOOLKeyPointArray;

function BriskDescriptorDistance(const A, B: TCVTOOLBriskDescriptor): Integer;

function MatchBriskDescriptorsHamming(const Query, Train:
  TCVTOOLBriskDescriptorArray; const CrossCheck: Boolean = True;
  const MaxDistance: Integer = 512): TCVTOOLBriskMatchArray;

implementation

const
  BRISK_RING_COUNT = 5;
  BRISK_POINT_COUNT = 60;
  BRISK_BITS = 512;
  BRISK_BYTES = 64;

type
  TBriskPoint = record
    X, Y: Double;
  end;

  TBriskPointArray = array[0..BRISK_POINT_COUNT - 1] of TBriskPoint;

function BriskNormalizeAngle(const A: Double): Double;
begin
  Result := A;
  while Result < 0 do Result := Result + 360;
  while Result >= 360 do Result := Result - 360;
end;

{ 60 points in five concentric rings: 4, 8, 12, 16 and 20 points. The radius
  grows linearly so the pattern has samples at every scale of the patch. }
procedure BriskBuildPattern(out Points: TBriskPointArray);
const
  RingCounts: array[0..BRISK_RING_COUNT - 1] of Integer = (4, 8, 12, 16, 20);
  RingRadii: array[0..BRISK_RING_COUNT - 1] of Double = (0.25, 0.45, 0.65, 0.82, 1.0);
var
  Ring, I, Index: Integer;
  A: Double;
begin
  Index := 0;
  for Ring := 0 to BRISK_RING_COUNT - 1 do
    for I := 0 to RingCounts[Ring] - 1 do
      begin
        A := 2 * Pi * I / RingCounts[Ring];
        Points[Index].X := RingRadii[Ring] * Cos(A);
        Points[Index].Y := RingRadii[Ring] * Sin(A);
        Inc(Index);
      end;
end;

function BriskSample(const P: TRasterPlane8; const X, Y: Double): Double;
var
  X0, Y0, X1, Y1: Integer;
  FX, FY: Double;
  CX, CY: Integer;
  A, B, C, D: Double;
begin
  X0 := Floor(X);
  Y0 := Floor(Y);
  FX := X - X0;
  FY := Y - Y0;
  X1 := X0 + 1;
  Y1 := Y0 + 1;
  CX := X0;
  CY := Y0;
  if CX < 0 then CX := 0 else if CX >= P.Width then CX := P.Width - 1;
  if CY < 0 then CY := 0 else if CY >= P.Height then CY := P.Height - 1;
  if X1 < 0 then X1 := 0 else if X1 >= P.Width then X1 := P.Width - 1;
  if Y1 < 0 then Y1 := 0 else if Y1 >= P.Height then Y1 := P.Height - 1;
  A := P.Pixel[CX, CY];
  B := P.Pixel[X1, CY];
  C := P.Pixel[CX, Y1];
  D := P.Pixel[X1, Y1];
  Result := (A * (1 - FX) + B * FX) * (1 - FY) +
    (C * (1 - FX) + D * FX) * FY;
end;

function BriskOrientation(const P: TRasterPlane8; const CX, CY: Double;
  const Radius: Double): Double;
var
  X, Y, R: Integer;
  DX, DY: Double;
  M10, M01, V: Double;
begin
  R := Ceil(Radius);
  if R < 1 then R := 1;
  M10 := 0;
  M01 := 0;
  for Y := -R to R do
    for X := -R to R do
      begin
        DX := X;
        DY := Y;
        if DX * DX + DY * DY > Radius * Radius then
            Continue;
        V := BriskSample(P, CX + DX, CY + DY);
        M10 := M10 + V * DX;
        M01 := M01 + V * DY;
      end;
  if (Abs(M10) < 1E-12) and (Abs(M01) < 1E-12) then
      Result := 0
  else
      Result := BriskNormalizeAngle(ArcTan2(M01, M10) * 180.0 / Pi);
end;

{ 512 pair comparisons. Pair indices are generated from two coprime strides so
  every ring participates and the pattern is stable across targets. }
function BriskCalcDescriptor(const P: TRasterPlane8; const CX, CY: Double;
  const Radius, Angle: Double; out Desc: TCVTOOLBriskDescriptor): Boolean;
var
  Points: TBriskPointArray;
  I, A, B, ByteIndex, BitIndex: Integer;
  CosA, SinA, AX, AY, BX, BY, TAX, TAY, TBX, TBY, VA, VB: Double;
  Sum: Double;
begin
  BriskBuildPattern(Points);
  SetLength(Desc, BRISK_BYTES);
  for I := 0 to BRISK_BYTES - 1 do Desc[I] := 0;
  CosA := Cos(DegToRad(Angle));
  SinA := Sin(DegToRad(Angle));
  Sum := 0;
  for I := 0 to BRISK_BITS - 1 do
    begin
      A := (I * 17 + 3) mod BRISK_POINT_COUNT;
      B := (I * 29 + 7) mod BRISK_POINT_COUNT;
      if A = B then B := (B + 1) mod BRISK_POINT_COUNT;
      AX := Points[A].X * Radius;
      AY := Points[A].Y * Radius;
      BX := Points[B].X * Radius;
      BY := Points[B].Y * Radius;
      { Rotate the two sample positions into the keypoint frame. }
      TAX := AX;
      TAY := AY;
      AX := TAX * CosA - TAY * SinA;
      AY := TAX * SinA + TAY * CosA;
      TBX := BX;
      TBY := BY;
      BX := TBX * CosA - TBY * SinA;
      BY := TBX * SinA + TBY * CosA;
      VA := BriskSample(P, CX + AX, CY + AY);
      VB := BriskSample(P, CX + BX, CY + BY);
      if VA > VB then
        begin
          ByteIndex := I shr 3;
          BitIndex := I and 7;
          Desc[ByteIndex] := Desc[ByteIndex] or (1 shl BitIndex);
          Sum := Sum + 1;
        end;
    end;
  Result := (Sum > 8) and (Sum < BRISK_BITS - 8);
end;

function BriskDetectAndComputePlane(const Src: TRasterPlane8;
  out Keys: TCVTOOLKeyPointArray;
  out Descriptors: TCVTOOLBriskDescriptorArray;
  const MaxFeatures, Levels: Integer; const FastThreshold: Integer;
  const PatchRadius: Integer): Integer;
var
  Level, X, Y, Count, I, J, N, Scale, R: Integer;
  Plane: TRasterPlane8;
  FK: TCVTOOLKeyPointArray;
  Key: TCVTOOLKeyPoint;
  Desc: TCVTOOLBriskDescriptor;
  Angle, Radius, S: Double;
  TempKey: TCVTOOLKeyPoint;
  TempDesc: TCVTOOLBriskDescriptor;
begin
  SetLength(Keys, 0);
  SetLength(Descriptors, 0);
  if (Src = nil) or (Src.Width < 16) or (Src.Height < 16) then
      Exit(0);
  if Levels < 1 then
      raise EArgumentException.Create('Brisk: Levels must be >= 1');
  if FastThreshold < 0 then
      raise EArgumentException.Create('Brisk: FastThreshold must be >= 0');
  if PatchRadius < 4 then
      raise EArgumentException.Create('Brisk: PatchRadius must be >= 4');

  Count := 0;
  SetLength(Keys, 16);
  SetLength(Descriptors, 16);
  for Level := 0 to Levels - 1 do
    begin
      Scale := 1 shl Level;
      if (Src.Width div Scale < 16) or (Src.Height div Scale < 16) then
          Continue;
      if Level = 0 then
          Plane := Src
      else
          Plane := ResizePlane(Src, Src.Width div Scale, Src.Height div Scale,
            rmLinear);
      try
        FK := FastDetectPlane(Plane, FastThreshold, True, fpFast9_16);
        R := PatchRadius + 2;
        for I := 0 to Length(FK) - 1 do
          begin
            if (FK[I].X < R) or (FK[I].Y < R) or
              (FK[I].X >= Plane.Width - R) or (FK[I].Y >= Plane.Height - R) then
                Continue;
            Angle := BriskOrientation(Plane, FK[I].X, FK[I].Y, PatchRadius);
            Radius := PatchRadius;
            if not BriskCalcDescriptor(Plane, FK[I].X, FK[I].Y, Radius, Angle,
              Desc) then
                Continue;
            Key.X := FK[I].X * Scale;
            Key.Y := FK[I].Y * Scale;
            Key.Size := 2 * PatchRadius * Scale;
            Key.Angle := Angle;
            Key.Response := FK[I].Response;
            Key.Octave := Level;
            Key.ClassId := 0;
            if Count >= Length(Keys) then
              begin
                SetLength(Keys, Length(Keys) * 2);
                SetLength(Descriptors, Length(Descriptors) * 2);
              end;
            Keys[Count] := Key;
            Descriptors[Count] := Desc;
            Inc(Count);
          end;
      finally
        if Level <> 0 then
            DisposeObject(Plane);
      end;
    end;

  SetLength(Keys, Count);
  SetLength(Descriptors, Count);
  if Count = 0 then
      Exit(0);
  for I := 1 to Count - 1 do
    begin
      TempKey := Keys[I];
      TempDesc := Descriptors[I];
      J := I - 1;
      while (J >= 0) and (Keys[J].Response < TempKey.Response) do
        begin
          Keys[J + 1] := Keys[J];
          Descriptors[J + 1] := Descriptors[J];
          Dec(J);
        end;
      Keys[J + 1] := TempKey;
      Descriptors[J + 1] := TempDesc;
    end;
  if (MaxFeatures > 0) and (Count > MaxFeatures) then
    begin
      Count := MaxFeatures;
      SetLength(Keys, Count);
      SetLength(Descriptors, Count);
    end;
  Result := Count;
end;

function BriskDetectPlane(const Src: TRasterPlane8; const MaxFeatures,
  Levels, FastThreshold, PatchRadius: Integer): TCVTOOLKeyPointArray;
var
  Descs: TCVTOOLBriskDescriptorArray;
begin
  BriskDetectAndComputePlane(Src, Result, Descs, MaxFeatures, Levels,
    FastThreshold, PatchRadius);
end;

function BriskDescriptorDistance(const A, B: TCVTOOLBriskDescriptor): Integer;
var
  I: Integer;
  V: Byte;
begin
  if Length(A) <> Length(B) then
      raise EArgumentException.CreateFmt(
      'BriskDescriptorDistance: length mismatch (%d vs %d)',
      [Length(A), Length(B)]);
  Result := 0;
  for I := 0 to Length(A) - 1 do
    begin
      V := A[I] xor B[I];
      while V <> 0 do
        begin
          Inc(Result, V and 1);
          V := V shr 1;
        end;
    end;
end;

function MatchBriskDescriptorsHamming(const Query, Train:
  TCVTOOLBriskDescriptorArray; const CrossCheck: Boolean;
  const MaxDistance: Integer): TCVTOOLBriskMatchArray;
var
  Q, T, BestT, BestQ, N, D, BestD, BestQD: Integer;
  Reverse: array of Integer;
  M: TCVTOOLBriskMatch;
  Temp: TCVTOOLBriskMatch;
begin
  SetLength(Result, 0);
  if (Length(Query) = 0) or (Length(Train) = 0) then
      Exit;
  N := Length(Query[0]);
  if N = 0 then
      raise EArgumentException.Create('MatchBriskDescriptorsHamming: empty descriptor');
  for Q := 0 to Length(Query) - 1 do
    if Length(Query[Q]) <> N then
        raise EArgumentException.CreateFmt(
        'MatchBriskDescriptorsHamming: query %d has length %d, expected %d',
        [Q, Length(Query[Q]), N]);
  for T := 0 to Length(Train) - 1 do
    if Length(Train[T]) <> N then
        raise EArgumentException.CreateFmt(
        'MatchBriskDescriptorsHamming: train %d has length %d, expected %d',
        [T, Length(Train[T]), N]);
  SetLength(Reverse, Length(Train));
  if CrossCheck then
    for T := 0 to Length(Train) - 1 do
      begin
        BestQ := -1;
        BestQD := 0;
        for Q := 0 to Length(Query) - 1 do
          begin
            D := BriskDescriptorDistance(Query[Q], Train[T]);
            if (BestQ < 0) or (D < BestQD) then
              begin
                BestQ := Q;
                BestQD := D;
              end;
          end;
        Reverse[T] := BestQ;
      end;
  for Q := 0 to Length(Query) - 1 do
    begin
      BestT := -1;
      BestD := 0;
      for T := 0 to Length(Train) - 1 do
        begin
          D := BriskDescriptorDistance(Query[Q], Train[T]);
          if (BestT < 0) or (D < BestD) then
            begin
              BestT := T;
              BestD := D;
            end;
        end;
      if BestT < 0 then
          Continue;
      if BestD > MaxDistance then
          Continue;
      if CrossCheck and (Reverse[BestT] <> Q) then
          Continue;
      M.QueryIndex := Q;
      M.TrainIndex := BestT;
      M.Distance := BestD;
      SetLength(Result, Length(Result) + 1);
      Result[Length(Result) - 1] := M;
    end;
  for Q := 1 to Length(Result) - 1 do
    begin
      Temp := Result[Q];
      T := Q - 1;
      while (T >= 0) and ((Result[T].Distance > Temp.Distance) or
        ((Result[T].Distance = Temp.Distance) and
        (Result[T].QueryIndex > Temp.QueryIndex))) do
        begin
          Result[T + 1] := Result[T];
          Dec(T);
        end;
      Result[T + 1] := Temp;
    end;
end;

end.
