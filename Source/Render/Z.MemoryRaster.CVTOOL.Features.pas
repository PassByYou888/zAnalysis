{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : shared feature point and descriptor containers.      * }
{ *                                                                              * }
{ * The feature family (SURF, FAST and later detectors) publishes the same       * }
{ * plain records so a caller can mix a detector from one unit with a descriptor  * }
{ * from another without depending on an object model. Descriptors are dense     * }
{ * single precision vectors, one dynamic array per keypoint, because the FPC    * }
{ * and Delphi targets both support that layout without generics.                 * }
{ *                                                                              * }
{ * Matching is deliberately small here: a full scan L2 nearest neighbour with    * }
{ * an optional cross check. FLANN style approximate indexes are a separate      * }
{ * concern and do not belong in the feature container unit.                      * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Features;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster;

type
  { One detected feature. X and Y are pixel coordinates, Size is the SURF style
    diameter in pixels (FAST reports a small fixed size), Angle is degrees in
    [0, 360), Response is the detector score and Octave is the scale level.
    ClassId is the sign of the Hessian trace for SURF and zero for detectors
    that do not publish it. }
  TCVTOOLKeyPoint = record
    X, Y, Size, Angle, Response: Double;
    Octave, ClassId: Integer;
  end;

  TCVTOOLKeyPointArray = array of TCVTOOLKeyPoint;

  { A dense descriptor: 64 or 128 floats for SURF, 32 bytes for ORB style
    descriptors when that unit is added. The length is the contract; no hidden
    header is stored in the vector. }
  TCVTOOLDescriptor = array of Single;
  TCVTOOLDescriptorArray = array of TCVTOOLDescriptor;

  { One nearest neighbour match. Distance is the L2 norm of the descriptor
    difference, not its square. }
  TCVTOOLDMatch = record
    QueryIndex, TrainIndex: Integer;
    Distance: Double;
  end;

  TCVTOOLDMatchArray = array of TCVTOOLDMatch;

{ Full scan nearest neighbour matching. Every descriptor must be non empty and
  all descriptors in one array must have the same length; a mismatch raises
  EArgumentException instead of silently comparing a prefix. CrossCheck keeps a
  pair only when each endpoint is the other's nearest neighbour. The result is
  sorted by distance and then by query index, so equal distances are stable. }
function MatchDescriptorsL2(const Query, Train: TCVTOOLDescriptorArray;
  const CrossCheck: Boolean = True): TCVTOOLDMatchArray;

{ Squared L2 distance between two descriptors of equal length. }
function DescriptorDistanceSquared(const A, B: TCVTOOLDescriptor): Double;

{ Euclidean norm of a descriptor. }
function DescriptorNorm(const A: TCVTOOLDescriptor): Double;

implementation

function DescriptorDistanceSquared(const A, B: TCVTOOLDescriptor): Double;
var
  I: Integer;
  D, S: Double;
begin
  if Length(A) <> Length(B) then
      raise EArgumentException.CreateFmt(
      'DescriptorDistanceSquared: length mismatch (%d vs %d)',
      [Length(A), Length(B)]);
  S := 0;
  for I := 0 to Length(A) - 1 do
    begin
      D := A[I] - B[I];
      S := S + D * D;
    end;
  Result := S;
end;

function DescriptorNorm(const A: TCVTOOLDescriptor): Double;
var
  I: Integer;
  S: Double;
begin
  S := 0;
  for I := 0 to Length(A) - 1 do
      S := S + A[I] * A[I];
  Result := Sqrt(S);
end;

function MatchDescriptorsL2(const Query, Train: TCVTOOLDescriptorArray;
  const CrossCheck: Boolean): TCVTOOLDMatchArray;
var
  Q, T, BestT, BestQ, N: Integer;
  D, BestD, BestQD: Double;
  Reverse: array of Integer;
  M: TCVTOOLDMatch;
  Temp: TCVTOOLDMatch;
begin
  SetLength(Result, 0);
  if (Length(Query) = 0) or (Length(Train) = 0) then
      Exit;
  N := Length(Query[0]);
  if N = 0 then
      raise EArgumentException.Create('MatchDescriptorsL2: empty descriptor');
  for Q := 0 to Length(Query) - 1 do
    if Length(Query[Q]) <> N then
        raise EArgumentException.CreateFmt(
        'MatchDescriptorsL2: query %d has length %d, expected %d',
        [Q, Length(Query[Q]), N]);
  for T := 0 to Length(Train) - 1 do
    if Length(Train[T]) <> N then
        raise EArgumentException.CreateFmt(
        'MatchDescriptorsL2: train %d has length %d, expected %d',
        [T, Length(Train[T]), N]);

  SetLength(Reverse, Length(Train));
  for T := 0 to Length(Train) - 1 do
    begin
      Reverse[T] := -1;
    end;
  if CrossCheck then
    for T := 0 to Length(Train) - 1 do
      begin
        BestQ := -1;
        BestQD := 0;
        for Q := 0 to Length(Query) - 1 do
          begin
            D := DescriptorDistanceSquared(Query[Q], Train[T]);
            if (BestQ < 0) or (D < BestQD) then
              begin
                BestQ := Q;
                BestQD := D;
              end;
          end;
        Reverse[T] := BestQ;
      end;

  SetLength(Result, 0);
  for Q := 0 to Length(Query) - 1 do
    begin
      BestT := -1;
      BestD := 0;
      for T := 0 to Length(Train) - 1 do
        begin
          D := DescriptorDistanceSquared(Query[Q], Train[T]);
          if (BestT < 0) or (D < BestD) then
            begin
              BestT := T;
              BestD := D;
            end;
        end;
      if BestT < 0 then
          Continue;
      if CrossCheck and (Reverse[BestT] <> Q) then
          Continue;
      M.QueryIndex := Q;
      M.TrainIndex := BestT;
      M.Distance := Sqrt(BestD);
      SetLength(Result, Length(Result) + 1);
      Result[Length(Result) - 1] := M;
    end;

  { Stable insertion sort by distance then query index. Match counts are small
    next to the descriptor scan, so this avoids a generic comparer dependency. }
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
