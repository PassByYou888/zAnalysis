{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : homography and affine estimation.                   * }
{ *                                                                              * }
{ * Source of truth: modules/calib3d/src/fundam.cpp (findHomography),           * }
{ * modules/calib3d/src/estimateaffine.cpp (estimateAffine2D and partial).      * }
{ *                                                                              * }
{ * Covered API                                                                  * }
{ *   - FindHomography: normalized DLT with optional deterministic RANSAC.      * }
{ *   - EstimateAffine2D: normalized six-parameter least squares.                * }
{ *   - EstimateAffinePartial2D: four-parameter similarity least squares.        * }
{ *                                                                              * }
{ * Deliberate boundaries                                                       * }
{ *   - Point arrays use TCVTOOLPoint2F from the Warp unit.                     * }
{ *   - RANSAC is deterministic (fixed LCG seed), uses four-point minimal        * }
{ *     samples and forward reprojection error. LMEDS shares the RANSAC path.   * }
{ *   - Degenerate systems return a zero matrix and leave the inlier mask empty;* }
{ *     no exception is raised for a singular solve.                            * }
{ *   - EstimateAffine2D and EstimateAffinePartial2D use all correspondences;   * }
{ *     the method/ransac arguments are accepted for call-site compatibility but * }
{ *     do not select a robust path. The inlier mask is all ones.               * }
{ *   - No USAC/LO-RANSAC, no refinement of the inlier threshold model.         * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Homography;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Warp,
  Z.MemoryRaster.CVTOOL.Statistical;

type
  TCVTOOLPoint2FArray = array of TCVTOOLPoint2F;
  TCVTOOLByteArray = array of Byte;

function FindHomography(const Src, Dst: TCVTOOLPoint2FArray;
  out Inliers: TCVTOOLByteArray;
  const Method: Integer = 0; const RansacReprojThreshold: Double = 3.0):
  TCVTOOLPerspectiveMatrix;

function EstimateAffine2D(const Src, Dst: TCVTOOLPoint2FArray;
  out Inliers: TCVTOOLByteArray;
  const Method: Integer = 0; const RansacReprojThreshold: Double = 3.0;
  const MaxIters: Integer = 1000; const Confidence: Double = 0.99;
  const RefineIters: Integer = 10): TCVTOOLAffineMatrix;

function EstimateAffinePartial2D(const Src, Dst: TCVTOOLPoint2FArray;
  out Inliers: TCVTOOLByteArray;
  const Method: Integer = 0; const RansacReprojThreshold: Double = 3.0;
  const MaxIters: Integer = 1000; const Confidence: Double = 0.99;
  const RefineIters: Integer = 10): TCVTOOLAffineMatrix;

function CVTOOLZeroPerspective: TCVTOOLPerspectiveMatrix;
function CVTOOLZeroAffine: TCVTOOLAffineMatrix;

implementation

function CVTOOLZeroPerspective: TCVTOOLPerspectiveMatrix;
begin
  FillChar(Result, SizeOf(Result), 0);
end;

function CVTOOLZeroAffine: TCVTOOLAffineMatrix;
begin
  FillChar(Result, SizeOf(Result), 0);
end;

function Mul3(const A, B: TCVTOOLPerspectiveMatrix): TCVTOOLPerspectiveMatrix;
begin
  Result.M11 := A.M11 * B.M11 + A.M12 * B.M21 + A.M13 * B.M31;
  Result.M12 := A.M11 * B.M12 + A.M12 * B.M22 + A.M13 * B.M32;
  Result.M13 := A.M11 * B.M13 + A.M12 * B.M23 + A.M13 * B.M33;
  Result.M21 := A.M21 * B.M11 + A.M22 * B.M21 + A.M23 * B.M31;
  Result.M22 := A.M21 * B.M12 + A.M22 * B.M22 + A.M23 * B.M32;
  Result.M23 := A.M21 * B.M13 + A.M22 * B.M23 + A.M23 * B.M33;
  Result.M31 := A.M31 * B.M11 + A.M32 * B.M21 + A.M33 * B.M31;
  Result.M32 := A.M31 * B.M12 + A.M32 * B.M22 + A.M33 * B.M32;
  Result.M33 := A.M31 * B.M13 + A.M32 * B.M23 + A.M33 * B.M33;
end;

function Invert3(const M: TCVTOOLPerspectiveMatrix): TCVTOOLPerspectiveMatrix;
var
  Det: Double;
begin
  Det := M.M11 * (M.M22 * M.M33 - M.M23 * M.M32)
    - M.M12 * (M.M21 * M.M33 - M.M23 * M.M31)
    + M.M13 * (M.M21 * M.M32 - M.M22 * M.M31);
  if Abs(Det) < 1e-15 then
    begin
      Result := CVTOOLZeroPerspective;
      Exit;
    end;
  Det := 1 / Det;
  Result.M11 := (M.M22 * M.M33 - M.M23 * M.M32) * Det;
  Result.M12 := (M.M13 * M.M32 - M.M12 * M.M33) * Det;
  Result.M13 := (M.M12 * M.M23 - M.M13 * M.M22) * Det;
  Result.M21 := (M.M23 * M.M31 - M.M21 * M.M33) * Det;
  Result.M22 := (M.M11 * M.M33 - M.M13 * M.M31) * Det;
  Result.M23 := (M.M13 * M.M21 - M.M11 * M.M23) * Det;
  Result.M31 := (M.M21 * M.M32 - M.M22 * M.M31) * Det;
  Result.M32 := (M.M12 * M.M31 - M.M11 * M.M32) * Det;
  Result.M33 := (M.M11 * M.M22 - M.M12 * M.M21) * Det;
end;

{ Least squares through the normal equations. Design is rows x cols, B is
  rows x 1, Coeff is 1 x cols. }
function SolveLS(const Design, B: TCVTOOLFloatMap;
  out Coeff: TCVTOOLFloatMap): Boolean;
var
  AtA, AtB: TCVTOOLFloatMap;
  Rows, Cols, R, C, K: Integer;
  V: Double;
begin
  Rows := Design.Height;
  Cols := Design.Width;
  Coeff := nil;
  if (Rows < 1) or (Cols < 1) or (B.Height <> Rows) then
    begin
      Result := False;
      Exit;
    end;
  AtA := TCVTOOLFloatMap.Create;
  AtB := TCVTOOLFloatMap.Create;
  try
    AtA.SetSize(Cols, Cols, 0);
    AtB.SetSize(1, Cols, 0);
    for R := 0 to Rows - 1 do
      for C := 0 to Cols - 1 do
        begin
          V := Design.Value[C, R];
          if V = 0 then Continue;
          for K := 0 to Cols - 1 do
              AtA.Value[K, C] := AtA.Value[K, C] + V * Design.Value[K, R];
          AtB.Value[0, C] := AtB.Value[0, C] + V * B.Value[0, R];
        end;
    Coeff := TCVTOOLFloatMap.Create;
    if not SolveLinearSystem(AtA, AtB, Coeff) then
      begin
        DisposeObject(Coeff);
        Coeff := nil;
        Result := False;
        Exit;
      end;
    Result := True;
  finally
    DisposeObject(AtA);
    DisposeObject(AtB);
  end;
end;

function BuildNormalization(const P: TCVTOOLPoint2FArray;
  out Scale, CX, CY: Double): TCVTOOLPerspectiveMatrix;
var
  I: Integer;
  Dist: Double;
begin
  CX := 0; CY := 0;
  for I := 0 to Length(P) - 1 do
    begin
      CX := CX + P[I].X;
      CY := CY + P[I].Y;
    end;
  if Length(P) > 0 then
    begin
      CX := CX / Length(P);
      CY := CY / Length(P);
    end;
  Dist := 0;
  for I := 0 to Length(P) - 1 do
      Dist := Dist + Sqr(P[I].X - CX) + Sqr(P[I].Y - CY);
  if (Length(P) > 1) and (Dist > 0) then
      Scale := Sqrt(2 * Length(P) / Dist)
  else
      Scale := 1;
  if Scale <= 0 then
      Scale := 1;
  Result := CVTOOLIdentityPerspective;
  Result.M11 := Scale; Result.M13 := -Scale * CX;
  Result.M22 := Scale; Result.M23 := -Scale * CY;
end;

function NormPoint(const P: TCVTOOLPoint2F;
  const Scale, CX, CY: Double): TCVTOOLPoint2F;
begin
  Result.X := (P.X - CX) * Scale;
  Result.Y := (P.Y - CY) * Scale;
end;

function HomographyRaw(const NS, ND: TCVTOOLPoint2FArray;
  const Idx: array of Integer): TCVTOOLPerspectiveMatrix;
var
  Design, B, Coeff: TCVTOOLFloatMap;
  I, R, N: Integer;
begin
  N := Length(Idx);
  if N < 4 then
    begin
      Result := CVTOOLZeroPerspective;
      Exit;
    end;
  Design := TCVTOOLFloatMap.Create;
  B := TCVTOOLFloatMap.Create;
  try
    Design.SetSize(8, 2 * N, 0);
    B.SetSize(1, 2 * N, 0);
    for I := 0 to N - 1 do
      begin
        R := I * 2;
        Design.Value[0, R] := NS[Idx[I]].X;
        Design.Value[1, R] := NS[Idx[I]].Y;
        Design.Value[2, R] := 1;
        Design.Value[6, R] := -NS[Idx[I]].X * ND[Idx[I]].X;
        Design.Value[7, R] := -NS[Idx[I]].Y * ND[Idx[I]].X;
        B.Value[0, R] := ND[Idx[I]].X;
        Design.Value[3, R + 1] := NS[Idx[I]].X;
        Design.Value[4, R + 1] := NS[Idx[I]].Y;
        Design.Value[5, R + 1] := 1;
        Design.Value[6, R + 1] := -NS[Idx[I]].X * ND[Idx[I]].Y;
        Design.Value[7, R + 1] := -NS[Idx[I]].Y * ND[Idx[I]].Y;
        B.Value[0, R + 1] := ND[Idx[I]].Y;
      end;
    if not SolveLS(Design, B, Coeff) then
      begin
        Result := CVTOOLZeroPerspective;
        Exit;
      end;
    try
      Result := CVTOOLIdentityPerspective;
      Result.M11 := Coeff.Value[0, 0]; Result.M12 := Coeff.Value[0, 1];
      Result.M13 := Coeff.Value[0, 2];
      Result.M21 := Coeff.Value[0, 3]; Result.M22 := Coeff.Value[0, 4];
      Result.M23 := Coeff.Value[0, 5];
      Result.M31 := Coeff.Value[0, 6]; Result.M32 := Coeff.Value[0, 7];
      Result.M33 := 1;
    finally
      DisposeObject(Coeff);
    end;
  finally
    DisposeObject(Design);
    DisposeObject(B);
  end;
end;

function HomographyFromNormalized(const Hn: TCVTOOLPerspectiveMatrix;
  const T1, T2: TCVTOOLPerspectiveMatrix): TCVTOOLPerspectiveMatrix;
begin
  Result := Mul3(Invert3(T2), Mul3(Hn, T1));
end;

function ReprojectionError(const H: TCVTOOLPerspectiveMatrix;
  const P, Q: TCVTOOLPoint2F): Double;
var
  R: TCVTOOLPoint2F;
begin
  R := CVTOOLPerspectiveApply(H, P.X, P.Y);
  Result := Sqrt(Sqr(R.X - Q.X) + Sqr(R.Y - Q.Y));
end;

function FindHomography(const Src, Dst: TCVTOOLPoint2FArray;
  out Inliers: TCVTOOLByteArray;
  const Method: Integer; const RansacReprojThreshold: Double):
  TCVTOOLPerspectiveMatrix;
var
  I, J, K, N, Iter, BestCount, Count, Rnd, Seed: Integer;
  T1, T2, Hn, H, HBest: TCVTOOLPerspectiveMatrix;
  S1, C1X, C1Y, S2, C2X, C2Y: Double;
  NS, ND: TCVTOOLPoint2FArray;
  Sample: array[0..3] of Integer;
  Used: array[0..3] of Integer;
  AllIdx: array of Integer;
begin
  Inliers := nil;
  N := Min(Length(Src), Length(Dst));
  if N < 4 then
    begin
      Result := CVTOOLZeroPerspective;
      Exit;
    end;

  T1 := BuildNormalization(Src, S1, C1X, C1Y);
  T2 := BuildNormalization(Dst, S2, C2X, C2Y);
  SetLength(NS, N);
  SetLength(ND, N);
  for I := 0 to N - 1 do
    begin
      NS[I] := NormPoint(Src[I], S1, C1X, C1Y);
      ND[I] := NormPoint(Dst[I], S2, C2X, C2Y);
    end;

  if Method = 0 then
    begin
      SetLength(AllIdx, N);
      for I := 0 to N - 1 do AllIdx[I] := I;
      Hn := HomographyRaw(NS, ND, AllIdx);
      if Hn.M33 = 0 then
        begin
          Result := CVTOOLZeroPerspective;
          Exit;
        end;
      Result := HomographyFromNormalized(Hn, T1, T2);
      SetLength(Inliers, N);
      for I := 0 to N - 1 do Inliers[I] := 1;
      Exit;
    end;

  if (Method <> 4) and (Method <> 8) then
    begin
      Result := CVTOOLZeroPerspective;
      Exit;
    end;

  Seed := 12345;
  BestCount := -1;
  FillChar(HBest, SizeOf(HBest), 0);
  for Iter := 0 to 999 do
    begin
      for K := 0 to 3 do
        begin
          repeat
            Seed := (Seed * 1103515245 + 12345) and $7FFFFFFF;
            Rnd := Seed mod N;
            Used[K] := Rnd;
            for J := 0 to K - 1 do
              if Used[J] = Rnd then
                begin
                  Rnd := -1;
                  Break;
                end;
          until Rnd >= 0;
          Sample[K] := Rnd;
        end;
      Hn := HomographyRaw(NS, ND, Sample);
      if Hn.M33 = 0 then Continue;
      H := HomographyFromNormalized(Hn, T1, T2);
      Count := 0;
      for I := 0 to N - 1 do
        if ReprojectionError(H, Src[I], Dst[I]) <= RansacReprojThreshold then
            Inc(Count);
      if Count > BestCount then
        begin
          BestCount := Count;
          HBest := H;
        end;
    end;

  if BestCount < 4 then
    begin
      Result := CVTOOLZeroPerspective;
      Exit;
    end;

  SetLength(AllIdx, 0);
  for I := 0 to N - 1 do
    if ReprojectionError(HBest, Src[I], Dst[I]) <= RansacReprojThreshold then
      begin
        SetLength(AllIdx, Length(AllIdx) + 1);
        AllIdx[Length(AllIdx) - 1] := I;
      end;
  Hn := HomographyRaw(NS, ND, AllIdx);
  if Hn.M33 = 0 then
    begin
      Result := CVTOOLZeroPerspective;
      Exit;
    end;
  Result := HomographyFromNormalized(Hn, T1, T2);
  SetLength(Inliers, N);
  for I := 0 to N - 1 do
    if ReprojectionError(Result, Src[I], Dst[I]) <= RansacReprojThreshold then
        Inliers[I] := 1
    else
        Inliers[I] := 0;
end;

type
  TAffineIndexArray = array of Integer;

{ Least squares over an explicit index set. Partial selects the four parameter
  similarity model x' = a*x - b*y + tx, y' = b*x + a*y + ty; the six parameter
  model is the full affine. Returns False when the set is too small or the
  normal equations are singular, leaving M zeroed. }
function FitAffineSet(const Src, Dst: TCVTOOLPoint2FArray;
  const Idx: TAffineIndexArray; const Partial: Boolean;
  out M: TCVTOOLAffineMatrix): Boolean;
var
  Design, B, Coeff: TCVTOOLFloatMap;
  N, I, J, R: Integer;
  X, Y: Double;
begin
  Result := False;
  M := CVTOOLZeroAffine;
  N := Length(Idx);
  if Partial then
    begin
      if N < 2 then Exit;
    end
  else
    if N < 3 then Exit;
  Design := TCVTOOLFloatMap.Create;
  B := TCVTOOLFloatMap.Create;
  try
    if Partial then
        Design.SetSize(4, 2 * N, 0)
    else
        Design.SetSize(6, 2 * N, 0);
    B.SetSize(1, 2 * N, 0);
    for I := 0 to N - 1 do
      begin
        J := Idx[I];
        R := I * 2;
        X := Src[J].X;
        Y := Src[J].Y;
        if Partial then
          begin
            Design.Value[0, R] := X;
            Design.Value[1, R] := -Y;
            Design.Value[2, R] := 1;
            Design.Value[0, R + 1] := Y;
            Design.Value[1, R + 1] := X;
            Design.Value[3, R + 1] := 1;
          end
        else
          begin
            Design.Value[0, R] := X;
            Design.Value[1, R] := Y;
            Design.Value[2, R] := 1;
            Design.Value[3, R + 1] := X;
            Design.Value[4, R + 1] := Y;
            Design.Value[5, R + 1] := 1;
          end;
        B.Value[0, R] := Dst[J].X;
        B.Value[0, R + 1] := Dst[J].Y;
      end;
    if not SolveLS(Design, B, Coeff) then Exit;
    try
      if Partial then
        begin
          M.M11 := Coeff.Value[0, 0];
          M.M12 := -Coeff.Value[0, 1];
          M.M13 := Coeff.Value[0, 2];
          M.M21 := Coeff.Value[0, 1];
          M.M22 := Coeff.Value[0, 0];
          M.M23 := Coeff.Value[0, 3];
        end
      else
        begin
          M.M11 := Coeff.Value[0, 0];
          M.M12 := Coeff.Value[0, 1];
          M.M13 := Coeff.Value[0, 2];
          M.M21 := Coeff.Value[0, 3];
          M.M22 := Coeff.Value[0, 4];
          M.M23 := Coeff.Value[0, 5];
        end;
    finally
      DisposeObject(Coeff);
    end;
    Result := True;
  finally
    DisposeObject(Design);
    DisposeObject(B);
  end;
end;

function AffineError(const M: TCVTOOLAffineMatrix;
  const Sx, Sy, Dx, Dy: Double): Double;
var
  P: TCVTOOLPoint2F;
begin
  P := CVTOOLAffineApply(M, Sx, Sy);
  Result := Sqrt(Sqr(P.X - Dx) + Sqr(P.Y - Dy));
end;

{ Deterministic RANSAC over the correspondences. The minimal sample is three
  points for the six parameter model and two for the similarity, exactly the
  number the parameters need; a larger sample would already be a fit to points
  that were never tested. Each candidate is scored by the number of pairs
  inside the reprojection threshold, and the winner is refitted on its own
  consensus set, which is the two stage behaviour upstream estimateAffine2D
  advertises through these arguments. }
function AffineRansac(const Src, Dst: TCVTOOLPoint2FArray; const N: Integer;
  const Partial: Boolean; const Threshold: Double; const MaxIters: Integer;
  out Inliers: TCVTOOLByteArray): TCVTOOLAffineMatrix;
var
  MinSet, Iter, K, I, Rnd, Seed, BestCount, Count: Integer;
  Sample: TAffineIndexArray;
  Mask, BestMask: TCVTOOLByteArray;
  M, MBest: TCVTOOLAffineMatrix;
  Dup: Boolean;
begin
  MinSet := IfThen(Partial, 2, 3);
  Result := CVTOOLZeroAffine;
  Inliers := nil;
  Seed := 12345;
  BestCount := -1;
  MBest := CVTOOLZeroAffine;
  SetLength(Mask, N);
  SetLength(BestMask, N);
  SetLength(Sample, MinSet);
  for Iter := 0 to MaxIters - 1 do
    begin
      K := 0;
      while K < MinSet do
        begin
          Seed := (Seed * 1103515245 + 12345) and $7FFFFFFF;
          Rnd := Seed mod N;
          Dup := False;
          for I := 0 to K - 1 do
            if Sample[I] = Rnd then
                Dup := True;
          if not Dup then
            begin
              Sample[K] := Rnd;
              Inc(K);
            end;
        end;
      if not FitAffineSet(Src, Dst, Sample, Partial, M) then Continue;
      Count := 0;
      for I := 0 to N - 1 do
        if AffineError(M, Src[I].X, Src[I].Y, Dst[I].X, Dst[I].Y) <= Threshold then
          begin
            Inc(Count);
            Mask[I] := 1;
          end
        else
            Mask[I] := 0;
      if Count > BestCount then
        begin
          BestCount := Count;
          MBest := M;
          for I := 0 to N - 1 do
              BestMask[I] := Mask[I];
        end;
    end;
  if BestCount < MinSet then Exit;
  SetLength(Sample, 0);
  for I := 0 to N - 1 do
    if BestMask[I] <> 0 then
      begin
        SetLength(Sample, Length(Sample) + 1);
        Sample[High(Sample)] := I;
      end;
  if not FitAffineSet(Src, Dst, Sample, Partial, Result) then
      Result := MBest;
  Inliers := BestMask;
end;

function EstimateAffine2D(const Src, Dst: TCVTOOLPoint2FArray;
  out Inliers: TCVTOOLByteArray; const Method: Integer;
  const RansacReprojThreshold: Double; const MaxIters: Integer;
  const Confidence: Double; const RefineIters: Integer): TCVTOOLAffineMatrix;
var
  N, I: Integer;
  All: TAffineIndexArray;
begin
  Inliers := nil;
  N := Min(Length(Src), Length(Dst));
  if N < 3 then
    begin
      Result := CVTOOLZeroAffine;
      Exit;
    end;
  if (Method <> 0) and (Method <> 4) and (Method <> 8) then
    begin
      Result := CVTOOLZeroAffine;
      Exit;
    end;
  { Method 0 is the plain algebraic fit over every correspondence, the
    historical behaviour; 4 and 8 are the robust path, which is what the
    remaining arguments describe. }
  if Method = 0 then
    begin
      SetLength(All, N);
      for I := 0 to N - 1 do
          All[I] := I;
      if not FitAffineSet(Src, Dst, All, False, Result) then
          Result := CVTOOLZeroAffine
      else
        begin
          SetLength(Inliers, N);
          for I := 0 to N - 1 do
              Inliers[I] := 1;
        end;
      Exit;
    end;
  Result := AffineRansac(Src, Dst, N, False, RansacReprojThreshold, MaxIters,
    Inliers);
end;

function EstimateAffinePartial2D(const Src, Dst: TCVTOOLPoint2FArray;
  out Inliers: TCVTOOLByteArray; const Method: Integer;
  const RansacReprojThreshold: Double; const MaxIters: Integer;
  const Confidence: Double; const RefineIters: Integer): TCVTOOLAffineMatrix;
var
  N, I: Integer;
  All: TAffineIndexArray;
begin
  Inliers := nil;
  N := Min(Length(Src), Length(Dst));
  if N < 2 then
    begin
      Result := CVTOOLZeroAffine;
      Exit;
    end;
  if (Method <> 0) and (Method <> 4) and (Method <> 8) then
    begin
      Result := CVTOOLZeroAffine;
      Exit;
    end;
  if Method = 0 then
    begin
      SetLength(All, N);
      for I := 0 to N - 1 do
          All[I] := I;
      if not FitAffineSet(Src, Dst, All, True, Result) then
          Result := CVTOOLZeroAffine
      else
        begin
          SetLength(Inliers, N);
          for I := 0 to N - 1 do
              Inliers[I] := 1;
        end;
      Exit;
    end;
  Result := AffineRansac(Src, Dst, N, True, RansacReprojThreshold, MaxIters,
    Inliers);
end;

end.
