{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : MSER style stable region detector.                   * }
{ *                                                                              * }
{ * Source of truth: modules/features2d/src/mser.cpp.                           * }
{ *                                                                              * }
{ * This port uses the same threshold sweep and component statistics as MSER,    * }
{ * but keeps the implementation deliberately compact:                           * }
{ *   1. for every grey level, label the connected components of the           * }
{ *      thresholded plane (bright and dark polarity);                           * }
{ *   2. keep a small ring of recent Lab grids and compare the component       * }
{ *      containing each seed pixel with the component Delta levels earlier;     * }
{ *   3. accept regions whose area variation is below MaxVariation;              * }
{ *   4. fit an ellipse from the second order moments and suppress overlapping   * }
{ *      duplicates.                                                             * }
{ *                                                                              * }
{ * Deviations from OpenCV:                                                      * }
{ *   - OpenCV builds a component tree and evaluates stability on the tree;      * }
{ *     this port compares a Delta spaced ring of threshold grids. The same      * }
{ *     stability idea is measured, but the exact region set is not identical;   * }
{ *   - only one Delta (3 by default) and one variation threshold are exposed;  * }
{ *   - regions are returned as ellipses, not as the full point lists used by    * }
{ *     cv::MSER; callers that need pixels can mask the ellipse;                 * }
{ *   - duplicate suppression is a centroid/area rule, not the upstream         * }
{ *     tree diversity criterion.                                                * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Mser;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Features;

type
  { One stable region. X/Y is the centroid, Width/Height are the ellipse axes
    (not the bounding box), Angle is degrees in [0,180), Area is the pixel
    count at the accepted threshold and Response is 1 - area variation. }
  TCVTOOLMserRegion = record
    X, Y, Width, Height, Angle, Response: Double;
    Area, Threshold: Integer;
  end;

  TCVTOOLMserRegionArray = array of TCVTOOLMserRegion;

{ Detect stable regions on one 8 bit plane. Delta is the threshold spacing,
  MinArea/MaxArea are pixel counts (MaxArea 0 means half the image),
  MaxVariation is the allowed relative area change and MaxRegions 0 means
  unlimited. Both bright and dark polarities are scanned.

  This is the incremental (union-find) implementation: pixels are activated one
  grey level at a time and neighbouring components are merged as they join, so
  the cost is one pass over the pixels per polarity instead of one full
  connected-component labelling per grey level. }
function MserDetectPlane(const Src: TRasterPlane8;
  out Regions: TCVTOOLMserRegionArray;
  const Delta: Integer = 3;
  const MinArea: Integer = 10;
  const MaxArea: Integer = 0;
  const MaxVariation: Double = 0.25;
  const MaxRegions: Integer = 0): Integer;

{ The original level-by-level implementation, kept public as the reference the
  incremental path is checked against. It labels the whole plane once per grey
  level, so it is exact but slow: 6 s on 720x540 and 168 s on 760x1228, measured.
  Same parameters and same output convention as MserDetectPlane. }
function MserDetectPlaneReference(const Src: TRasterPlane8;
  out Regions: TCVTOOLMserRegionArray;
  const Delta: Integer = 3;
  const MinArea: Integer = 10;
  const MaxArea: Integer = 0;
  const MaxVariation: Double = 0.25;
  const MaxRegions: Integer = 0): Integer;

{ Convenience wrapper: one keypoint per accepted region. Size is the larger
  ellipse axis, Angle is the ellipse angle, Response is the stability score. }
function MserDetectKeyPointsPlane(const Src: TRasterPlane8;
  const Delta: Integer = 3;
  const MinArea: Integer = 10;
  const MaxArea: Integer = 0;
  const MaxVariation: Double = 0.25;
  const MaxRegions: Integer = 0): TCVTOOLKeyPointArray;

implementation

type
  TMserGrid = record
    W, H, Count: Integer;
    Labels: array of Integer;
    Areas: array of Integer;
    Seeds: array of Integer;
  end;
  TMserGridArray = array of TMserGrid;
  TMserDoubleArray = array of Double;
  TMserIntArray = array of Integer;

  TMserCandidate = record
    Region: TCVTOOLMserRegion;
    BX1, BY1, BX2, BY2: Integer;
  end;

  TMserCandidateArray = array of TMserCandidate;

procedure MserGridInit(var Grid: TMserGrid; const W, H: Integer);
var
  I: Integer;
begin
  Grid.W := W;
  Grid.H := H;
  Grid.Count := 0;
  SetLength(Grid.Labels, W * H);
  for I := 0 to Length(Grid.Labels) - 1 do
      Grid.Labels[I] := -1;
  SetLength(Grid.Areas, 0);
  SetLength(Grid.Seeds, 0);
end;

{ Labels the components of (value >= Threshold) or (value <= Threshold) and
  fills the per component area, bounding box and first/second moments. }
procedure MserLabel(const Src: TRasterPlane8; const Threshold: Integer;
  const Bright: Boolean; var Grid: TMserGrid;
  out SumX, SumY, SumX2, SumY2, SumXY: TMserDoubleArray;
  out BX1, BY1, BX2, BY2: TMserIntArray);
var
  X, Y, W, H, Index, Lab, StackTop, PIndex, NX, NY: Integer;
  Line: PByte;
  Stack: array of Integer;
  Seed: Byte;
begin
  W := Src.Width;
  H := Src.Height;
  MserGridInit(Grid, W, H);
  SetLength(Stack, W * H);
  SumX := nil; SumY := nil; SumX2 := nil; SumY2 := nil; SumXY := nil;
  BX1 := nil; BY1 := nil; BX2 := nil; BY2 := nil;
  for Y := 0 to H - 1 do
    begin
      Line := Src.ScanLine[Y];
      for X := 0 to W - 1 do
        begin
          Index := Y * W + X;
          if Grid.Labels[Index] >= 0 then
              Continue;
          Seed := Line[X];
          if Bright then
            begin
              if Seed < Threshold then Continue;
            end
          else
            begin
              if Seed > Threshold then Continue;
            end;

          Lab := Grid.Count;
          Inc(Grid.Count);
          if Length(Grid.Areas) < Grid.Count then
            begin
              SetLength(Grid.Areas, Grid.Count * 2);
              SetLength(Grid.Seeds, Grid.Count * 2);
              SetLength(SumX, Grid.Count * 2);
              SetLength(SumY, Grid.Count * 2);
              SetLength(SumX2, Grid.Count * 2);
              SetLength(SumY2, Grid.Count * 2);
              SetLength(SumXY, Grid.Count * 2);
              SetLength(BX1, Grid.Count * 2);
              SetLength(BY1, Grid.Count * 2);
              SetLength(BX2, Grid.Count * 2);
              SetLength(BY2, Grid.Count * 2);
            end;
          Grid.Areas[Lab] := 0;
          Grid.Seeds[Lab] := Index;
          SumX[Lab] := 0; SumY[Lab] := 0;
          SumX2[Lab] := 0; SumY2[Lab] := 0; SumXY[Lab] := 0;
          BX1[Lab] := X; BY1[Lab] := Y; BX2[Lab] := X; BY2[Lab] := Y;

          StackTop := 0;
          Stack[0] := Index;
          Grid.Labels[Index] := Lab;
          while StackTop >= 0 do
            begin
              PIndex := Stack[StackTop];
              Dec(StackTop);
              NX := PIndex mod W;
              NY := PIndex div W;
              Inc(Grid.Areas[Lab]);
              SumX[Lab] := SumX[Lab] + NX;
              SumY[Lab] := SumY[Lab] + NY;
              SumX2[Lab] := SumX2[Lab] + NX * NX;
              SumY2[Lab] := SumY2[Lab] + NY * NY;
              SumXY[Lab] := SumXY[Lab] + NX * NY;
              if NX < BX1[Lab] then BX1[Lab] := NX;
              if NY < BY1[Lab] then BY1[Lab] := NY;
              if NX > BX2[Lab] then BX2[Lab] := NX;
              if NY > BY2[Lab] then BY2[Lab] := NY;

              if NX > 0 then
                begin
                  PIndex := NY * W + NX - 1;
                  if Grid.Labels[PIndex] < 0 then
                    begin
                      Seed := Src.ScanLine[NY][NX - 1];
                      if (Bright and (Seed >= Threshold)) or
                        ((not Bright) and (Seed <= Threshold)) then
                        begin
                          Grid.Labels[PIndex] := Lab;
                          Inc(StackTop);
                          Stack[StackTop] := PIndex;
                        end;
                    end;
                end;
              if NX + 1 < W then
                begin
                  PIndex := NY * W + NX + 1;
                  if Grid.Labels[PIndex] < 0 then
                    begin
                      Seed := Src.ScanLine[NY][NX + 1];
                      if (Bright and (Seed >= Threshold)) or
                        ((not Bright) and (Seed <= Threshold)) then
                        begin
                          Grid.Labels[PIndex] := Lab;
                          Inc(StackTop);
                          Stack[StackTop] := PIndex;
                        end;
                    end;
                end;
              if NY > 0 then
                begin
                  PIndex := (NY - 1) * W + NX;
                  if Grid.Labels[PIndex] < 0 then
                    begin
                      Seed := Src.ScanLine[NY - 1][NX];
                      if (Bright and (Seed >= Threshold)) or
                        ((not Bright) and (Seed <= Threshold)) then
                        begin
                          Grid.Labels[PIndex] := Lab;
                          Inc(StackTop);
                          Stack[StackTop] := PIndex;
                        end;
                    end;
                end;
              if NY + 1 < H then
                begin
                  PIndex := (NY + 1) * W + NX;
                  if Grid.Labels[PIndex] < 0 then
                    begin
                      Seed := Src.ScanLine[NY + 1][NX];
                      if (Bright and (Seed >= Threshold)) or
                        ((not Bright) and (Seed <= Threshold)) then
                        begin
                          Grid.Labels[PIndex] := Lab;
                          Inc(StackTop);
                          Stack[StackTop] := PIndex;
                        end;
                    end;
                end;
            end;
        end;
    end;
  SetLength(Grid.Areas, Grid.Count);
  SetLength(Grid.Seeds, Grid.Count);
end;

function MserIoU(const A, B: TMserCandidate): Double;
var
  IX1, IY1, IX2, IY2, IA, AA, BA: Integer;
begin
  IX1 := Max(A.BX1, B.BX1);
  IY1 := Max(A.BY1, B.BY1);
  IX2 := Min(A.BX2, B.BX2);
  IY2 := Min(A.BY2, B.BY2);
  if (IX2 < IX1) or (IY2 < IY1) then
      Exit(0);
  IA := (IX2 - IX1 + 1) * (IY2 - IY1 + 1);
  AA := (A.BX2 - A.BX1 + 1) * (A.BY2 - A.BY1 + 1);
  BA := (B.BX2 - B.BX1 + 1) * (B.BY2 - B.BY1 + 1);
  if (AA + BA - IA) <= 0 then
      Exit(0);
  Result := IA / (AA + BA - IA);
end;

procedure MserAddCandidate(var List: TMserCandidateArray; var Count: Integer;
  const Candidate: TMserCandidate);
begin
  if Count >= Length(List) then
      SetLength(List, Max(16, Length(List) * 2));
  List[Count] := Candidate;
  Inc(Count);
end;

{ ---- incremental (union-find) MSER ---------------------------------------- }

type
  { Working state of one polarity pass. Every pixel owns one union-find node;
    a node is a root only while its Parent points at itself. Each root owns a
    fixed stride slice of RingPool holding its area at the last Stride levels,
    so the area Delta levels back is always one slot away. }
  TMserUnionState = record
    W, H, N, Stride, RootCount, RingPoolCount, RingFreeCount: Integer;
    Parent, AreaArr, RingBase, NextPx, PosInRoots, BucketHead: array of Integer;
    SumXArr, SumYArr, SumX2Arr, SumY2Arr, SumXYArr: array of Double;
    BX1Arr, BY1Arr, BX2Arr, BY2Arr: array of Integer;
    RingPool, RingFree, Roots: array of Integer;
  end;

procedure MserUfInit(var St: TMserUnionState; const W, H, Delta: Integer);
var
  I: Integer;
begin
  St.W := W;
  St.H := H;
  St.N := W * H;
  St.Stride := Delta + 1;
  SetLength(St.Parent, St.N);
  SetLength(St.AreaArr, St.N);
  SetLength(St.RingBase, St.N);
  SetLength(St.SumXArr, St.N);
  SetLength(St.SumYArr, St.N);
  SetLength(St.SumX2Arr, St.N);
  SetLength(St.SumY2Arr, St.N);
  SetLength(St.SumXYArr, St.N);
  SetLength(St.BX1Arr, St.N);
  SetLength(St.BY1Arr, St.N);
  SetLength(St.BX2Arr, St.N);
  SetLength(St.BY2Arr, St.N);
  SetLength(St.NextPx, St.N);
  SetLength(St.PosInRoots, St.N);
  SetLength(St.BucketHead, 256);
  for I := 0 to St.N - 1 do
    begin
      St.Parent[I] := -2;
      St.RingBase[I] := -1;
      St.PosInRoots[I] := -1;
    end;
  for I := 0 to 255 do
      St.BucketHead[I] := -1;
  St.RootCount := 0;
  St.RingPoolCount := 0;
  St.RingFreeCount := 0;
  SetLength(St.Roots, 16);
  SetLength(St.RingPool, 16);
  SetLength(St.RingFree, 16);
end;

{ Buckets every pixel by its grey value, in place: the chain is built out of
  NextPx, so no per level allocation happens later. }
procedure MserBuildBuckets(var St: TMserUnionState; const Src: TRasterPlane8);
var
  I, V: Integer;
begin
  for I := 0 to St.N - 1 do
    begin
      V := Src.Bits[I];
      St.NextPx[I] := St.BucketHead[V];
      St.BucketHead[V] := I;
    end;
end;

function MserUfFind(var St: TMserUnionState; X: Integer): Integer;
var
  R, P: Integer;
begin
  R := X;
  while St.Parent[R] <> R do
      R := St.Parent[R];
  { Path compression: every node on the way up now points at the root. }
  while St.Parent[X] <> R do
    begin
      P := St.Parent[X];
      St.Parent[X] := R;
      X := P;
    end;
  Result := R;
end;

function MserRingAlloc(var St: TMserUnionState): Integer;
var
  K: Integer;
begin
  if St.RingFreeCount > 0 then
    begin
      Dec(St.RingFreeCount);
      Result := St.RingFree[St.RingFreeCount];
    end
  else
    begin
      Result := St.RingPoolCount;
      Inc(St.RingPoolCount, St.Stride);
      SetLength(St.RingPool, St.RingPoolCount);
    end;
  for K := 0 to St.Stride - 1 do
      St.RingPool[Result + K] := 0;
end;

procedure MserRingFreeBase(var St: TMserUnionState; const Base: Integer);
begin
  if Base < 0 then
      Exit;
  if St.RingFreeCount >= Length(St.RingFree) then
      SetLength(St.RingFree, Max(16, St.RingFreeCount * 2));
  St.RingFree[St.RingFreeCount] := Base;
  Inc(St.RingFreeCount);
end;

procedure MserRootAdd(var St: TMserUnionState; const Root: Integer);
begin
  if St.RootCount >= Length(St.Roots) then
      SetLength(St.Roots, Max(16, St.RootCount * 2));
  St.Roots[St.RootCount] := Root;
  St.PosInRoots[Root] := St.RootCount;
  Inc(St.RootCount);
end;

{ Swap remove: the array is only a list of live roots, order does not matter. }
procedure MserRootRemove(var St: TMserUnionState; const Root: Integer);
var
  P, Last: Integer;
begin
  P := St.PosInRoots[Root];
  if P < 0 then
      Exit;
  Last := St.Roots[St.RootCount - 1];
  St.Roots[P] := Last;
  St.PosInRoots[Last] := P;
  Dec(St.RootCount);
  St.PosInRoots[Root] := -1;
end;

{ Merges two roots. The larger component absorbs the smaller one: moments, the
  bounding box and the whole ring are summed, which is exactly the area history
  of the merged region at every level it has seen. }
procedure MserUnion(var St: TMserUnionState; RA, RB: Integer);
var
  A, B, K, Ba, Bb, Tmp: Integer;
begin
  if RA = RB then
      Exit;
  A := RA;
  B := RB;
  if St.AreaArr[A] < St.AreaArr[B] then
    begin
      Tmp := A;
      A := B;
      B := Tmp;
    end;
  St.AreaArr[A] := St.AreaArr[A] + St.AreaArr[B];
  St.SumXArr[A] := St.SumXArr[A] + St.SumXArr[B];
  St.SumYArr[A] := St.SumYArr[A] + St.SumYArr[B];
  St.SumX2Arr[A] := St.SumX2Arr[A] + St.SumX2Arr[B];
  St.SumY2Arr[A] := St.SumY2Arr[A] + St.SumY2Arr[B];
  St.SumXYArr[A] := St.SumXYArr[A] + St.SumXYArr[B];
  if St.BX1Arr[B] < St.BX1Arr[A] then St.BX1Arr[A] := St.BX1Arr[B];
  if St.BY1Arr[B] < St.BY1Arr[A] then St.BY1Arr[A] := St.BY1Arr[B];
  if St.BX2Arr[B] > St.BX2Arr[A] then St.BX2Arr[A] := St.BX2Arr[B];
  if St.BY2Arr[B] > St.BY2Arr[A] then St.BY2Arr[A] := St.BY2Arr[B];
  Ba := St.RingBase[A];
  Bb := St.RingBase[B];
  if (Ba >= 0) and (Bb >= 0) then
    for K := 0 to St.Stride - 1 do
        St.RingPool[Ba + K] := St.RingPool[Ba + K] + St.RingPool[Bb + K];
  St.Parent[B] := A;
  MserRootRemove(St, B);
  MserRingFreeBase(St, Bb);
  St.RingBase[B] := -1;
end;

procedure MserActivate(var St: TMserUnionState; const Idx: Integer);
var
  X, Y, Nb, RA, RB: Integer;
begin
  X := Idx mod St.W;
  Y := Idx div St.W;
  St.Parent[Idx] := Idx;
  St.AreaArr[Idx] := 1;
  St.SumXArr[Idx] := X;
  St.SumYArr[Idx] := Y;
  St.SumX2Arr[Idx] := X * X;
  St.SumY2Arr[Idx] := Y * Y;
  St.SumXYArr[Idx] := X * Y;
  St.BX1Arr[Idx] := X;
  St.BY1Arr[Idx] := Y;
  St.BX2Arr[Idx] := X;
  St.BY2Arr[Idx] := Y;
  St.RingBase[Idx] := MserRingAlloc(St);
  MserRootAdd(St, Idx);

  { Four neighbours, the same connectivity the reference implementation uses. }
  if X > 0 then
    begin
      Nb := Idx - 1;
      if St.Parent[Nb] <> -2 then
        begin
          RA := MserUfFind(St, Idx);
          RB := MserUfFind(St, Nb);
          MserUnion(St, RA, RB);
        end;
    end;
  if X + 1 < St.W then
    begin
      Nb := Idx + 1;
      if St.Parent[Nb] <> -2 then
        begin
          RA := MserUfFind(St, Idx);
          RB := MserUfFind(St, Nb);
          MserUnion(St, RA, RB);
        end;
    end;
  if Y > 0 then
    begin
      Nb := Idx - St.W;
      if St.Parent[Nb] <> -2 then
        begin
          RA := MserUfFind(St, Idx);
          RB := MserUfFind(St, Nb);
          MserUnion(St, RA, RB);
        end;
    end;
  if Y + 1 < St.H then
    begin
      Nb := Idx + St.W;
      if St.Parent[Nb] <> -2 then
        begin
          RA := MserUfFind(St, Idx);
          RB := MserUfFind(St, Nb);
          MserUnion(St, RA, RB);
        end;
    end;
end;

{ One polarity pass of the incremental detector. Pixels are activated level by
  level, components merge as they touch, and every root keeps its area history
  in the shared ring, so the area Delta levels back is always one slot away. A
  root emits at most one candidate: the most stable state it ever reached. }
procedure MserPass(const Src: TRasterPlane8; const Bright: Boolean;
  const Delta, MinArea, MaxAreaEff: Integer; const MaxVariation: Double;
  var Cand: TMserCandidateArray; var CandCount: Integer;
  var CandOfNode: TMserIntArray);
var
  St: TMserUnionState;
  Head, Step, T, Idx, R, Root_, A, Aold, OldSlot: Integer;
  Variation, CX, CY, M20, M11, M02, MA, MB, MC, L1, L2, Angle: Double;
  Candidate: TMserCandidate;
  BestResp: Double;
begin
  MserUfInit(St, Src.Width, Src.Height, Delta);
  try
    MserBuildBuckets(St, Src);
    Head := 0;
    for Step := 0 to 255 do
      begin
        if Bright then
            T := 255 - Step
        else
            T := Step;
        Head := (Head + 1) mod St.Stride;
        { The slot about to be reused still holds the value from Stride levels
          ago; it must start at zero before this level is written into it. }
        for R := 0 to St.RootCount - 1 do
            St.RingPool[St.RingBase[St.Roots[R]] + Head] := 0;
        Idx := St.BucketHead[T];
        while Idx >= 0 do
          begin
            MserActivate(St, Idx);
            Idx := St.NextPx[Idx];
          end;
        for R := 0 to St.RootCount - 1 do
            St.RingPool[St.RingBase[St.Roots[R]] + Head] := St.AreaArr[St.Roots[R]];
        if Step >= Delta then
          for R := 0 to St.RootCount - 1 do
            begin
              Root_ := St.Roots[R];
              A := St.AreaArr[Root_];
              if (A < MinArea) or (A > MaxAreaEff) then
                  Continue;
              OldSlot := (Head - Delta + St.Stride) mod St.Stride;
              Aold := St.RingPool[St.RingBase[Root_] + OldSlot];
              if Aold <= 0 then
                  Continue;
              Variation := Abs(A - Aold) / A;
              if Variation > MaxVariation then
                  Continue;
              BestResp := 1 - Variation;
              { One candidate per node, refreshed only when the region becomes
                more stable. Without this a root would emit once per level and a
                page would produce thousands of near duplicates. }
              if CandOfNode[Root_] >= 0 then
                begin
                  if Cand[CandOfNode[Root_]].Region.Response >= BestResp then
                      Continue;
                end
              else
                  CandOfNode[Root_] := -1;

              CX := St.SumXArr[Root_] / A;
              CY := St.SumYArr[Root_] / A;
              M20 := St.SumX2Arr[Root_] / A - CX * CX;
              M02 := St.SumY2Arr[Root_] / A - CY * CY;
              M11 := St.SumXYArr[Root_] / A - CX * CY;
              MA := M20;
              MB := M11;
              MC := M02;
              Angle := 0.5 * ArcTan2(2 * MB, MA - MC) * 180 / Pi;
              if Angle < 0 then
                  Angle := Angle + 180;
              L1 := (MA + MC) * 0.5 + Sqrt(Max(0.0, (MA - MC) * (MA - MC) * 0.25 + MB * MB));
              L2 := (MA + MC) * 0.5 - Sqrt(Max(0.0, (MA - MC) * (MA - MC) * 0.25 + MB * MB));
              Candidate.Region.X := CX;
              Candidate.Region.Y := CY;
              Candidate.Region.Width := 4 * Sqrt(Max(0.0, L1));
              Candidate.Region.Height := 4 * Sqrt(Max(0.0, L2));
              Candidate.Region.Angle := Angle;
              Candidate.Region.Response := BestResp;
              Candidate.Region.Area := A;
              Candidate.Region.Threshold := T;
              Candidate.BX1 := St.BX1Arr[Root_];
              Candidate.BY1 := St.BY1Arr[Root_];
              Candidate.BX2 := St.BX2Arr[Root_];
              Candidate.BY2 := St.BY2Arr[Root_];
              if CandOfNode[Root_] >= 0 then
                  Cand[CandOfNode[Root_]] := Candidate
              else
                begin
                  CandOfNode[Root_] := CandCount;
                  MserAddCandidate(Cand, CandCount, Candidate);
                end;
            end;
      end;
  finally
    { Nothing here is reference counted by another object, so releasing the
      dynamic arrays is enough; keep the compiler from leaving them alive. }
    St.Parent := nil;
    St.Roots := nil;
    St.RingPool := nil;
    St.RingFree := nil;
  end;
end;

function MserDetectPlane(const Src: TRasterPlane8;
  out Regions: TCVTOOLMserRegionArray; const Delta, MinArea, MaxArea: Integer;
  const MaxVariation: Double; const MaxRegions: Integer): Integer;
var
  Candidates: TMserCandidateArray;
  CandOfNode: TMserIntArray;
  CandidateCount, I, J, MaxAreaEff: Integer;
  Candidate: TMserCandidate;
begin
  SetLength(Regions, 0);
  Result := 0;
  if (Src = nil) or (Src.Width < 8) or (Src.Height < 8) then
      Exit;
  if Delta < 1 then
      raise EArgumentException.Create('Mser: Delta must be >= 1');
  if MinArea < 1 then
      raise EArgumentException.Create('Mser: MinArea must be >= 1');
  if (MaxArea <> 0) and (MaxArea < MinArea) then
      raise EArgumentException.Create('Mser: MaxArea must be 0 or >= MinArea');
  if (MaxVariation <= 0) or (MaxVariation > 1) then
      raise EArgumentException.Create('Mser: MaxVariation must be in (0,1]');
  if MaxRegions < 0 then
      raise EArgumentException.Create('Mser: MaxRegions must be >= 0');

  if MaxArea = 0 then
      MaxAreaEff := (Src.Width * Src.Height) div 2
  else
      MaxAreaEff := MaxArea;

  CandidateCount := 0;
  SetLength(Candidates, 64);
  SetLength(CandOfNode, Src.Width * Src.Height);
  for I := 0 to Length(CandOfNode) - 1 do
      CandOfNode[I] := -1;
  try
    MserPass(Src, True, Delta, MinArea, MaxAreaEff, MaxVariation,
      Candidates, CandidateCount, CandOfNode);
    MserPass(Src, False, Delta, MinArea, MaxAreaEff, MaxVariation,
      Candidates, CandidateCount, CandOfNode);
  finally
    CandOfNode := nil;
  end;
  SetLength(Candidates, CandidateCount);

  { Same suppression and ranking the reference path applies, so the two
    implementations are comparable region for region. }
  I := 0;
  while I < CandidateCount do
    begin
      J := I + 1;
      while J < CandidateCount do
        begin
          if (MserIoU(Candidates[I], Candidates[J]) > 0.45) or
            ((Abs(Candidates[I].Region.X - Candidates[J].Region.X) < 3) and
            (Abs(Candidates[I].Region.Y - Candidates[J].Region.Y) < 3)) then
            begin
              if Candidates[J].Region.Response > Candidates[I].Region.Response then
                  Candidates[I] := Candidates[J];
              for MaxAreaEff := J to CandidateCount - 2 do
                  Candidates[MaxAreaEff] := Candidates[MaxAreaEff + 1];
              Dec(CandidateCount);
              SetLength(Candidates, CandidateCount);
            end
          else
              Inc(J);
        end;
      Inc(I);
    end;

  for I := 1 to CandidateCount - 1 do
    begin
      Candidate := Candidates[I];
      J := I - 1;
      while (J >= 0) and (Candidates[J].Region.Response <
        Candidate.Region.Response) do
        begin
          Candidates[J + 1] := Candidates[J];
          Dec(J);
        end;
      Candidates[J + 1] := Candidate;
    end;

  if (MaxRegions > 0) and (CandidateCount > MaxRegions) then
    begin
      CandidateCount := MaxRegions;
      SetLength(Candidates, CandidateCount);
    end;
  SetLength(Regions, CandidateCount);
  for I := 0 to CandidateCount - 1 do
      Regions[I] := Candidates[I].Region;
  Result := CandidateCount;
end;

function MserDetectPlaneReference(const Src: TRasterPlane8;
  out Regions: TCVTOOLMserRegionArray; const Delta, MinArea, MaxArea: Integer;
  const MaxVariation: Double; const MaxRegions: Integer): Integer;
var
  Bright: Boolean;
  T, X, Y, I, J, Count, CandidateCount, OldT, OldIndex, CurIndex, Lab,
    Area, OldArea: Integer;
  Grids: TMserGridArray;
  Grid: TMserGrid;
  Candidates: TMserCandidateArray;
  SumX, SumY, SumX2, SumY2, SumXY: TMserDoubleArray;
  BX1, BY1, BX2, BY2: TMserIntArray;
  MaxAreaEff: Integer;
  Candidate: TMserCandidate;
  Variation, CX, CY, M20, M11, M02, A, B, C, L1, L2, Angle: Double;
  OldGrid: TMserGrid;
begin
  SetLength(Regions, 0);
  if (Src = nil) or (Src.Width < 8) or (Src.Height < 8) then
      Exit(0);
  if Delta < 1 then
      raise EArgumentException.Create('Mser: Delta must be >= 1');
  if MinArea < 1 then
      raise EArgumentException.Create('Mser: MinArea must be >= 1');
  if (MaxArea <> 0) and (MaxArea < MinArea) then
      raise EArgumentException.Create('Mser: MaxArea must be 0 or >= MinArea');
  if (MaxVariation <= 0) or (MaxVariation > 1) then
      raise EArgumentException.Create('Mser: MaxVariation must be in (0,1]');
  if MaxRegions < 0 then
      raise EArgumentException.Create('Mser: MaxRegions must be >= 0');

  if MaxArea = 0 then
      MaxAreaEff := (Src.Width * Src.Height) div 2
  else
      MaxAreaEff := MaxArea;
  SetLength(Grids, Delta + 1);
  for I := 0 to Delta do
      MserGridInit(Grids[I], Src.Width, Src.Height);

  CandidateCount := 0;
  SetLength(Candidates, 16);
  for Bright := True downto False do
    for T := 0 to 255 do
      begin
        MserLabel(Src, T, Bright, Grid, SumX, SumY, SumX2, SumY2, SumXY,
          BX1, BY1, BX2, BY2);
        CurIndex := T mod (Delta + 1);
        Grids[CurIndex] := Grid;
        if T >= Delta then
          begin
            OldT := T - Delta;
            OldIndex := OldT mod (Delta + 1);
            OldGrid := Grids[OldIndex];
            for Lab := 0 to Grid.Count - 1 do
              begin
                Area := Grid.Areas[Lab];
                if (Area < MinArea) or (Area > MaxAreaEff) then
                    Continue;
                { The seed is the first pixel that created this component. }
                J := Grid.Seeds[Lab];
                if J < 0 then Continue;
                if OldGrid.Count <= 0 then Continue;
                if OldGrid.Labels[J] < 0 then Continue;
                OldArea := OldGrid.Areas[OldGrid.Labels[J]];
                if OldArea <= 0 then Continue;
                Variation := Abs(Area - OldArea) / Area;
                if Variation > MaxVariation then
                    Continue;
                CX := SumX[Lab] / Area;
                CY := SumY[Lab] / Area;
                M20 := SumX2[Lab] / Area - CX * CX;
                M02 := SumY2[Lab] / Area - CY * CY;
                M11 := SumXY[Lab] / Area - CX * CY;
                A := M20;
                B := M11;
                C := M02;
                Angle := 0.5 * ArcTan2(2 * B, A - C) * 180 / Pi;
                if Angle < 0 then Angle := Angle + 180;
                L1 := (A + C) * 0.5 + Sqrt(Max(0.0, (A - C) * (A - C) * 0.25 + B * B));
                L2 := (A + C) * 0.5 - Sqrt(Max(0.0, (A - C) * (A - C) * 0.25 + B * B));
                Candidate.Region.X := CX;
                Candidate.Region.Y := CY;
                Candidate.Region.Width := 4 * Sqrt(Max(0.0, L1));
                Candidate.Region.Height := 4 * Sqrt(Max(0.0, L2));
                Candidate.Region.Angle := Angle;
                Candidate.Region.Response := 1 - Variation;
                Candidate.Region.Area := Area;
                Candidate.Region.Threshold := T;
                Candidate.BX1 := BX1[Lab];
                Candidate.BY1 := BY1[Lab];
                Candidate.BX2 := BX2[Lab];
                Candidate.BY2 := BY2[Lab];
                MserAddCandidate(Candidates, CandidateCount, Candidate);
              end;
          end;
      end;

  SetLength(Candidates, CandidateCount);
  { Suppress overlapping duplicates. A later candidate replaces the earlier
    one only when its stability score is higher. }
  I := 0;
  while I < CandidateCount do
    begin
      J := I + 1;
      while J < CandidateCount do
        begin
          if (MserIoU(Candidates[I], Candidates[J]) > 0.45) or
            ((Abs(Candidates[I].Region.X - Candidates[J].Region.X) < 3) and
            (Abs(Candidates[I].Region.Y - Candidates[J].Region.Y) < 3)) then
            begin
              if Candidates[J].Region.Response > Candidates[I].Region.Response then
                  Candidates[I] := Candidates[J];
              for T := J to CandidateCount - 2 do
                  Candidates[T] := Candidates[T + 1];
              Dec(CandidateCount);
              SetLength(Candidates, CandidateCount);
            end
          else
              Inc(J);
        end;
      Inc(I);
    end;

  { Strongest stability first; this is also the order MaxRegions keeps. }
  for I := 1 to CandidateCount - 1 do
    begin
      Candidate := Candidates[I];
      J := I - 1;
      while (J >= 0) and (Candidates[J].Region.Response <
        Candidate.Region.Response) do
        begin
          Candidates[J + 1] := Candidates[J];
          Dec(J);
        end;
      Candidates[J + 1] := Candidate;
    end;

  if (MaxRegions > 0) and (CandidateCount > MaxRegions) then
    begin
      CandidateCount := MaxRegions;
      SetLength(Candidates, CandidateCount);
    end;
  SetLength(Regions, CandidateCount);
  for I := 0 to CandidateCount - 1 do
      Regions[I] := Candidates[I].Region;
  Result := CandidateCount;
end;

function MserDetectKeyPointsPlane(const Src: TRasterPlane8; const Delta,
  MinArea, MaxArea: Integer; const MaxVariation: Double;
  const MaxRegions: Integer): TCVTOOLKeyPointArray;
var
  R: TCVTOOLMserRegionArray;
  I, N: Integer;
begin
  N := MserDetectPlane(Src, R, Delta, MinArea, MaxArea, MaxVariation, MaxRegions);
  SetLength(Result, N);
  for I := 0 to N - 1 do
    begin
      Result[I].X := R[I].X;
      Result[I].Y := R[I].Y;
      Result[I].Size := Max(R[I].Width, R[I].Height);
      Result[I].Angle := R[I].Angle;
      Result[I].Response := R[I].Response;
      Result[I].Octave := 0;
      Result[I].ClassId := 0;
    end;
end;

end.

