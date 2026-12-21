unit _463_Z.Learn.Texture;

{------------------------------------------------------------------------------
  _463_Z.Learn.Texture  --  general purpose measuring tools for a photograph of a
  repeating surface: cloth, mesh, screen, grill, tile, woven anything.

  The problem this grew out of is fabric inspection.  A woven or knitted cloth
  is a *statistically periodic* surface.  Almost every defect the trade names
  (fifty odd names in GB/T 17759) is, physically, a departure from that
  periodicity in exactly one quantity:

      colour / spectral reflectance      -> stain, oil, rust, foreign fibre
      second order texture energy        -> hole, burst yarn, ladder
      one dimensional ridge structure    -> snag, pull, float, crease
      surface normal (low frequency)     -> dent, emboss, press mark
      spatial frequency (local period)   -> thin place, thick place, barre
      local scale (single yarn bumps)    -> nep, slub, knot
      very low frequency colour drift    -> shade variation, side-to-side
      orientation field                  -> skew, bow

  So the useful library is not "a stain detector".  It is a set of estimators
  for those eight quantities, plus one honest way to turn an estimator into a
  decision: measure the estimator's own noise floor on this very image and put
  the threshold a fixed number of sigmas above it.  That is what makes one set
  of constants work on cotton, denim, knit and non woven without retuning.

  Everything here works in pixels.  Millimetres are the caller's business.

  Conventions: row major, V[Y * W + X].  Angles in degrees from +X towards +Y.
------------------------------------------------------------------------------}

{$IFDEF FPC}
{$MODE DELPHI}
{$ENDIF}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.MemoryRaster, _463_Z.Learn.Patch, _463_Z.Learn.Par;

type
  TTexPeak = record
    X, Y: Integer;
    Score: Single;
  end;

{ planes --------------------------------------------------------------- }
function TexLike(const P: TPatchPlane; const Value: Single): TPatchPlane;
function TexFromChannel(const R: TMRaster; const Which: Integer): TPatchPlane;
  { 0 = red, 1 = green, 2 = blue, 3 = max - min (saturation) }

function TexAdd(const A, B: TPatchPlane): TPatchPlane;
function TexSub(const A, B: TPatchPlane): TPatchPlane;
function TexMul(const A, B: TPatchPlane): TPatchPlane;
function TexScale(const A: TPatchPlane; const K: Single): TPatchPlane;
function TexAbs(const A: TPatchPlane): TPatchPlane;
function TexPos(const A: TPatchPlane): TPatchPlane;      { max(0, x) }
function TexReverse(const A: TPatchPlane): TPatchPlane;  { -x }
function TexClipPlane(const A: TPatchPlane; const Lo, Hi: Single): TPatchPlane;

{ filters -------------------------------------------------------------- }
function TexSmooth(const A: TPatchPlane; const Radius: Integer): TPatchPlane;
function TexHighPass(const A: TPatchPlane; const Radius: Integer): TPatchPlane;
function TexBandPass(const A: TPatchPlane; const Fine, Coarse: Integer): TPatchPlane;
function TexLocalEnergy(const A: TPatchPlane; const Radius: Integer): TPatchPlane;
procedure TexGrad(const A: TPatchPlane; const SmoothRadius: Integer;
  out Gx, Gy: TPatchPlane);
function TexStructure(const A: TPatchPlane; const GradRadius, WinRadius: Integer;
  out AngleDeg, Coherence: TPatchPlane): TPatchPlane;
function TexLaplaceSigned(const A: TPatchPlane; const SmoothRadius, WinRadius: Integer): TPatchPlane;
  { positive where the surface bulges towards the light }

{ statistics ----------------------------------------------------------- }
function TexMean(const A: TPatchPlane): Single;
function TexSigma(const A: TPatchPlane): Single;
function TexMedian(const A: TPatchPlane): Single;
function TexRobustSigma(const A: TPatchPlane): Single;
  { 1.4826 * median absolute deviation; survives a defect covering 5% of frame }

{ decisions ------------------------------------------------------------ }
function TexPeaks(const S: TPatchPlane; const MinScore, Suppress: Single;
  const MaxN: Integer): TArray<TTexPeak>;

{ 1-D profiles: mean over the other axis ------------------------------- }
function TexColumnMean(const A: TPatchPlane): TArray<Single>;
function TexRowMean(const A: TPatchPlane): TArray<Single>;
function TexSmooth1D(const V: TArray<Single>; const Radius: Integer): TArray<Single>;
function TexDetrend1D(const V: TArray<Single>): TArray<Single>;
  { removes a least squares straight line plus a parabola }

{ periodicity ---------------------------------------------------------- }
function TexPeriod(const A: TPatchPlane; const AlongY: Boolean;
  const MinP, MaxP: Integer; out Peak: Single): Single;
  { autocorrelation peak, in pixels; 0 when there is no period }

function TexPhaseDeviation(const A: TPatchPlane; const Period: Single;
  const WinRadius: Integer; out Polarity: TPatchPlane): TPatchPlane;
  { |p_local / p - 1|, from demodulating the carrier at the given period }

function TexPeriodProfile(const A: TPatchPlane; const BandH, MinP, MaxP: Integer;
  out Prof: TArray<Single>; const Step: Integer = 0): Boolean;
  { the vertical period measured strip by strip: Prof[i] is the pitch in the
    i-th horizontal strip of BandH rows.  False when no strip had a readable
    period at all. }

function TexMedian1D(const V: TArray<Single>): Single;
function PeakOf1D(const V: TArray<Single>): Single;

function TexFitSurface(const A: TPatchPlane; const Deg: Integer): TPatchPlane;
  { the quadratic surface that best explains the plane: this is the lamp and
    the lens, not the cloth.  Subtract it and what is left is the cloth. }

function TexRingRef(const A: TPatchPlane; const Radius: Integer): TPatchPlane;
  { the value a point should be compared against, measured on a ring around it
    rather than on a disc containing it, so that a defect cannot contaminate
    its own reference. }

implementation

{ the band bodies below reach into the planes through plain pointers }
{$POINTERMATH ON}

{ order the first N peaks by score, strongest first.  Shell sort: the list is
  short, only the score order matters, and it needs no generic comparer, which
  FPC cannot compile in the Delphi spelling used before. }
procedure SortPeaksDesc(var A: TArray<TTexPeak>; const N: Integer);
var
  Gap, I, J: Integer;
  V: TTexPeak;
begin
  if N < 2 then
      Exit;
  Gap := 1;
  while Gap < N div 3 do
      Gap := Gap * 3 + 1;
  while Gap >= 1 do
    begin
      for I := Gap to N - 1 do
        begin
          V := A[I];
          J := I - Gap;
          while (J >= 0) and (A[J].Score < V.Score) do
            begin
              A[J + Gap] := A[J];
              Dec(J, Gap);
            end;
          A[J + Gap] := V;
        end;
      Gap := Gap div 3;
    end;
end;

function TexLike(const P: TPatchPlane; const Value: Single): TPatchPlane;
var
  I: Integer;
begin
  Result := PatchPlane(P.W, P.H);
  for I := 0 to High(Result.V) do
      Result.V[I] := Value;
end;

function TexFromChannel(const R: TMRaster; const Which: Integer): TPatchPlane;
var
  X, Y, I, W, H: Integer;
  A, B, C: Integer;
begin
  W := R.Width;
  H := R.Height;
  Result := PatchPlane(W, H);
  I := 0;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        case Which of
          0: Result.V[I] := R.PixelRed[X, Y];
          1: Result.V[I] := R.PixelGreen[X, Y];
          2: Result.V[I] := R.PixelBlue[X, Y];
        else
          begin
            A := R.PixelRed[X, Y];
            B := R.PixelGreen[X, Y];
            C := R.PixelBlue[X, Y];
            Result.V[I] := Max(A, Max(B, C)) - Min(A, Min(B, C));
          end;
        end;
        Inc(I);
      end;
end;

{ --- plane algebra ---------------------------------------------------- }

{ The elementwise passes, split into bands.  A band writes only its own rows of
  the destination, so within a row the arithmetic order is the serial one and
  the result is bit for bit the same plane whatever the band count. }
type
  PBandBin = ^TBandBin;
  TBandBin = record
    A, B, D: PSingle;
    W, Kind: Integer;      { 0 add, 1 sub, 2 mul }
  end;

procedure BandBinRun(const Ctx: Pointer; const Band, Lo, Hi: Integer);
var
  S: PBandBin;
  X, Y, I: Integer;
begin
  S := Ctx;
  for Y := Lo to Hi - 1 do
    begin
      I := Y * S.W;
      case S.Kind of
        0:
          for X := 0 to S.W - 1 do
              S.D[I + X] := S.A[I + X] + S.B[I + X];
        1:
          for X := 0 to S.W - 1 do
              S.D[I + X] := S.A[I + X] - S.B[I + X];
      else
        for X := 0 to S.W - 1 do
            S.D[I + X] := S.A[I + X] * S.B[I + X];
      end;
    end;
end;

type
  PBandUn = ^TBandUn;
  TBandUn = record
    A, D: PSingle;
    W, Kind: Integer;      { 0 scale, 1 abs, 2 pos, 3 reverse, 4 clip }
    K, LoV, HiV: Single;
  end;

procedure BandUnRun(const Ctx: Pointer; const Band, Lo, Hi: Integer);
var
  S: PBandUn;
  X, Y, I: Integer;
begin
  S := Ctx;
  for Y := Lo to Hi - 1 do
    begin
      I := Y * S.W;
      case S.Kind of
        0:
          for X := 0 to S.W - 1 do
              S.D[I + X] := S.A[I + X] * S.K;
        1:
          for X := 0 to S.W - 1 do
              S.D[I + X] := Abs(S.A[I + X]);
        2:
          for X := 0 to S.W - 1 do
            if S.A[I + X] > 0 then
                S.D[I + X] := S.A[I + X];
        3:
          for X := 0 to S.W - 1 do
              S.D[I + X] := -S.A[I + X];
      else
        for X := 0 to S.W - 1 do
            S.D[I + X] := EnsureRange(S.A[I + X], S.LoV, S.HiV);
      end;
    end;
end;

function TexBinPlane(const A, B: TPatchPlane; const Kind: Integer): TPatchPlane;
var
  Band: TBandBin;
begin
  Result := PatchPlane(Min(A.W, B.W), Min(A.H, B.H));
  if (Result.W = 0) or (Result.H = 0) then
      Exit;
  Band.A := @A.V[0];
  Band.B := @B.V[0];
  Band.D := @Result.V[0];
  Band.W := Result.W;
  Band.Kind := Kind;
  if ParRunning and (Result.W * Result.H > 4096) then
      ParRows(Result.H, @Band, BandBinRun)
  else
      BandBinRun(@Band, 0, 0, Result.H);
end;

function TexUnPlane(const A: TPatchPlane; const Kind: Integer;
  const K, LoV, HiV: Single): TPatchPlane;
var
  Band: TBandUn;
begin
  Result := PatchPlane(A.W, A.H);
  if (A.W = 0) or (A.H = 0) then
      Exit;
  Band.A := @A.V[0];
  Band.D := @Result.V[0];
  Band.W := A.W;
  Band.Kind := Kind;
  Band.K := K;
  Band.LoV := LoV;
  Band.HiV := HiV;
  if ParRunning and (A.W * A.H > 4096) then
      ParRows(A.H, @Band, BandUnRun)
  else
      BandUnRun(@Band, 0, 0, A.H);
end;

function TexAdd(const A, B: TPatchPlane): TPatchPlane;
begin
  Result := TexBinPlane(A, B, 0);
end;

function TexSub(const A, B: TPatchPlane): TPatchPlane;
begin
  Result := TexBinPlane(A, B, 1);
end;

function TexMul(const A, B: TPatchPlane): TPatchPlane;
begin
  Result := TexBinPlane(A, B, 2);
end;

function TexScale(const A: TPatchPlane; const K: Single): TPatchPlane;
begin
  Result := TexUnPlane(A, 0, K, 0, 0);
end;

function TexAbs(const A: TPatchPlane): TPatchPlane;
begin
  Result := TexUnPlane(A, 1, 0, 0, 0);
end;

function TexPos(const A: TPatchPlane): TPatchPlane;
begin
  Result := TexUnPlane(A, 2, 0, 0, 0);
end;

function TexReverse(const A: TPatchPlane): TPatchPlane;
begin
  Result := TexUnPlane(A, 3, 0, 0, 0);
end;

function TexClipPlane(const A: TPatchPlane; const Lo, Hi: Single): TPatchPlane;
begin
  Result := TexUnPlane(A, 4, 0, Lo, Hi);
end;
{ --- filters ---------------------------------------------------------- }

function TexSmooth(const A: TPatchPlane; const Radius: Integer): TPatchPlane;
begin
  { one exact box, so that "radius 8" really means plus or minus 8 pixels.
    Cascading three boxes at the same radius would have made every call site
    think in the wrong units - a hole of 11 pixels would have been averaged
    over 49 and would have looked like cloth. }
  Result := PatchBoxMean(A, Max(1, Radius));
end;

function TexHighPass(const A: TPatchPlane; const Radius: Integer): TPatchPlane;
begin
  Result := TexSub(A, TexSmooth(A, Max(1, Radius)));
end;

function TexBandPass(const A: TPatchPlane; const Fine, Coarse: Integer): TPatchPlane;
var
  A_, B_: TPatchPlane;
begin
  A_ := TexSmooth(A, Max(1, Fine));
  B_ := TexSmooth(A, Max(Fine + 1, Coarse));
  Result := TexSub(A_, B_);
end;

function TexLocalEnergy(const A: TPatchPlane; const Radius: Integer): TPatchPlane;
begin
  Result := TexSmooth(TexAbs(A), Max(1, Radius));
end;

procedure TexGrad(const A: TPatchPlane; const SmoothRadius: Integer;
  out Gx, Gy: TPatchPlane);
var
  X, Y, W, H: Integer;
  S: TPatchPlane;
begin
  S := A;
  if SmoothRadius > 0 then
      S := TexSmooth(A, SmoothRadius);
  W := S.W;
  H := S.H;
  Gx := PatchPlane(W, H);
  Gy := PatchPlane(W, H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        if X = 0 then
            Gx.V[Y * W + X] := S.V[Y * W + X + 1] - S.V[Y * W + X]
        else if X = W - 1 then
            Gx.V[Y * W + X] := S.V[Y * W + X] - S.V[Y * W + X - 1]
        else
            Gx.V[Y * W + X] := (S.V[Y * W + X + 1] - S.V[Y * W + X - 1]) * 0.5;
        if Y = 0 then
            Gy.V[Y * W + X] := S.V[(Y + 1) * W + X] - S.V[Y * W + X]
        else if Y = H - 1 then
            Gy.V[Y * W + X] := S.V[Y * W + X] - S.V[(Y - 1) * W + X]
        else
            Gy.V[Y * W + X] := (S.V[(Y + 1) * W + X] - S.V[(Y - 1) * W + X]) * 0.5;
      end;
end;

function TexStructure(const A: TPatchPlane; const GradRadius, WinRadius: Integer;
  out AngleDeg, Coherence: TPatchPlane): TPatchPlane;
var
  Gx, Gy, Jxx, Jyy, Jxy, Diff: TPatchPlane;
  I, W, H: Integer;
  Ang, Coh, Den: Single;
begin
  W := A.W;
  H := A.H;
  TexGrad(A, GradRadius, Gx, Gy);
  Jxx := TexSmooth(TexMul(Gx, Gx), WinRadius);
  Jyy := TexSmooth(TexMul(Gy, Gy), WinRadius);
  Jxy := TexSmooth(TexMul(Gx, Gy), WinRadius);
  AngleDeg := PatchPlane(W, H);
  Coherence := PatchPlane(W, H);
  Diff := TexSub(Jxx, Jyy);
  for I := 0 to W * H - 1 do
    begin
      Ang := 0.5 * ArcTan2(2 * Jxy.V[I], Diff.V[I]) * 180 / Pi;
      Den := Jxx.V[I] + Jyy.V[I] + 1E-6;
      Coh := Sqrt(Sqr(Diff.V[I]) + 4 * Sqr(Jxy.V[I])) / Den;
      AngleDeg.V[I] := Ang;
      Coherence.V[I] := Coh;
    end;
  Result := AngleDeg;
end;

function TexLaplaceSigned(const A: TPatchPlane; const SmoothRadius, WinRadius: Integer): TPatchPlane;
var
  Gx, Gy, Gxs, Gys, Gxx, Gxy, Gyy, Dummy: TPatchPlane;
  I, W, H: Integer;
  S: TPatchPlane;
begin
  S := TexSmooth(A, Max(1, SmoothRadius));
  W := S.W;
  H := S.H;
  TexGrad(S, 0, Gx, Gy);
  Gxs := TexSmooth(Gx, Max(1, WinRadius));
  Gys := TexSmooth(Gy, Max(1, WinRadius));
  TexGrad(Gxs, 0, Gxx, Gxy);
  TexGrad(Gys, 0, Dummy, Gyy);
  Result := PatchPlane(W, H);
  { positive on a bulge that faces the lamp }
  for I := 0 to W * H - 1 do
      Result.V[I] := -(Gxx.V[I] + Gyy.V[I]);
end;

{ --- statistics ------------------------------------------------------- }

function TexMean(const A: TPatchPlane): Single;
var
  I, N: Integer;
  S: Double;
begin
  N := Length(A.V);
  if N = 0 then
      Exit(0);
  S := 0;
  for I := 0 to N - 1 do
      S := S + A.V[I];
  Result := S / N;
end;

function TexSigma(const A: TPatchPlane): Single;
var
  M: Single;
  I, N: Integer;
  S: Double;
begin
  N := Length(A.V);
  if N < 2 then
      Exit(0);
  M := TexMean(A);
  S := 0;
  for I := 0 to N - 1 do
      S := S + Sqr(A.V[I] - M);
  Result := Sqrt(S / (N - 1));
end;

function TexMedian(const A: TPatchPlane): Single;
var
  I, B, N, Target: Integer;
  Lo, Hi, Step_: Single;
  Hist: array[0..255] of Integer;
  Acc: Integer;
begin
  N := Length(A.V);
  if N = 0 then
      Exit(0);
  { a 256 bin histogram is exact enough for a noise floor and costs O(N)
    instead of the O(N log N) a full sort would cost on every call }
  Lo := A.V[0];
  Hi := A.V[0];
  for I := 1 to N - 1 do
    begin
      if A.V[I] < Lo then
          Lo := A.V[I];
      if A.V[I] > Hi then
          Hi := A.V[I];
    end;
  if Hi - Lo < 1E-9 then
      Exit(Lo);
  for I := 0 to 255 do
      Hist[I] := 0;
  Step_ := (Hi - Lo) / 256;
  for I := 0 to N - 1 do
    begin
      B := Trunc((A.V[I] - Lo) / Step_);
      if B < 0 then
          B := 0
      else if B > 255 then
          B := 255;
      Inc(Hist[B]);
    end;
  Target := N div 2;
  Acc := 0;
  for I := 0 to 255 do
    begin
      Acc := Acc + Hist[I];
      if Acc >= Target then
          Exit(Lo + (I + 0.5) * Step_);
    end;
  Result := Hi;
end;

function TexRobustSigma(const A: TPatchPlane): Single;
var
  M: Single;
  I: Integer;
  D: TPatchPlane;
begin
  M := TexMedian(A);
  D := PatchPlane(A.W, A.H);
  for I := 0 to High(A.V) do
      D.V[I] := Abs(A.V[I] - M);
  Result := 1.4826 * TexMedian(D);
end;

{ --- decisions -------------------------------------------------------- }

function TexPeaks(const S: TPatchPlane; const MinScore, Suppress: Single;
  const MaxN: Integer): TArray<TTexPeak>;
var
  X, Y, W, H, I, K, Count, N: Integer;
  IsMax: Boolean;
  Dx, Dy: Integer;
  Sx, Sy, Ss, D, T: Single;
  All: TArray<TTexPeak>;
begin
  SetLength(Result, 0);
  W := S.W;
  H := S.H;
  if (W < 3) or (H < 3) then
      Exit;
  { Every local maximum is collected first and sorted afterwards.  Capping the
    list in scan order used to throw away the strongest ridge in the frame when
    ten weak bumps happened to sit above it. }
  Count := 0;
  SetLength(All, 64);
  for Y := 1 to H - 2 do
    for X := 1 to W - 2 do
      begin
        Sx := S.V[Y * W + X];
        if Sx < MinScore then
            Continue;
        IsMax := True;
        for Dy := -1 to 1 do
          begin
            for Dx := -1 to 1 do
              begin
                if (Dx = 0) and (Dy = 0) then
                    Continue;
                if S.V[(Y + Dy) * W + X + Dx] > Sx then
                  begin
                    IsMax := False;
                    Break;
                  end;
              end;
            if not IsMax then
                Break;
          end;
        if not IsMax then
            Continue;
        if Count >= Length(All) then
            SetLength(All, Length(All) * 2);
        All[Count].X := X;
        All[Count].Y := Y;
        All[Count].Score := Sx;
        Inc(Count);
      end;
  { strongest first, so that a caller which only wants the top few is honest }
  SortPeaksDesc(All, Count);

  { greedy suppression, strongest kept }
  N := 0;
  for I := 0 to Count - 1 do
    begin
      if N >= MaxN then
          Break;
      IsMax := True;
      for K := 0 to N - 1 do
        begin
          D := Sqrt(Sqr(Result[K].X - All[I].X) + Sqr(Result[K].Y - All[I].Y));
          if D < Suppress then
            begin
              IsMax := False;
              Break;
            end;
        end;
      if not IsMax then
          Continue;
      SetLength(Result, N + 1);
      Result[N] := All[I];
      Inc(N);
    end;
end;

{ --- profiles --------------------------------------------------------- }

function TexColumnMean(const A: TPatchPlane): TArray<Single>;
var
  X, Y, W, H: Integer;
begin
  W := A.W;
  H := A.H;
  SetLength(Result, W);
  if (W = 0) or (H = 0) then
      Exit;
  for X := 0 to W - 1 do
    begin
      Result[X] := 0;
      for Y := 0 to H - 1 do
          Result[X] := Result[X] + A.V[Y * W + X];
      Result[X] := Result[X] / H;
    end;
end;

function TexRowMean(const A: TPatchPlane): TArray<Single>;
var
  X, Y, W, H: Integer;
begin
  W := A.W;
  H := A.H;
  SetLength(Result, H);
  if (W = 0) or (H = 0) then
      Exit;
  for Y := 0 to H - 1 do
    begin
      Result[Y] := 0;
      for X := 0 to W - 1 do
          Result[Y] := Result[Y] + A.V[Y * W + X];
      Result[Y] := Result[Y] / W;
    end;
end;

function TexSmooth1D(const V: TArray<Single>; const Radius: Integer): TArray<Single>;
var
  I, J, N, R: Integer;
  S: Double;
begin
  N := Length(V);
  SetLength(Result, N);
  R := Max(0, Radius);
  for I := 0 to N - 1 do
    begin
      S := 0;
      for J := Max(0, I - R) to Min(N - 1, I + R) do
          S := S + V[J];
      Result[I] := S / (Min(N - 1, I + R) - Max(0, I - R) + 1);
    end;
end;

function TexDetrend1D(const V: TArray<Single>): TArray<Single>;
var
  I, N: Integer;
  T, Den, A0, A1, A2, Mid: Double;
begin
  N := Length(V);
  SetLength(Result, N);
  if N < 8 then
    begin
      for I := 0 to N - 1 do
          Result[I] := 0;
      Exit;
    end;
  { least squares straight line }
  Mid := (N - 1) / 2;
  A0 := 0; A1 := 0; Den := 0;
  for I := 0 to N - 1 do
    begin
      A0 := A0 + V[I];
      A1 := A1 + (I - Mid) * V[I];
      Den := Den + Sqr(I - Mid);
    end;
  A0 := A0 / N;
  if Den > 1E-9 then
      A1 := A1 / Den;
  for I := 0 to N - 1 do
      Result[I] := V[I] - (A0 + A1 * (I - Mid));
  { least squares parabola on the residual, so a lamp hot spot does not read
    as a side to side shade trend }
  A2 := 0; Den := 0;
  for I := 0 to N - 1 do
    begin
      T := Sqr(I - Mid) - (N * N - 1) / 12;
      A2 := A2 + T * Result[I];
      Den := Den + T * T;
    end;
  if Den > 1E-9 then
    begin
      A2 := A2 / Den;
      for I := 0 to N - 1 do
          Result[I] := Result[I] - A2 * (Sqr(I - Mid) - (N * N - 1) / 12);
    end;
end;

{ --- periodicity ------------------------------------------------------ }

function TexPeriod(const A: TPatchPlane; const AlongY: Boolean;
  const MinP, MaxP: Integer; out Peak: Single): Single;
var
  W, H, Lag, X, Y, N, Best, Stride: Integer;
  Corr, BestCorr, Acc, VarA, VA, VB: Double;
  FirstAbove: Boolean;
  Corrs: TArray<Double>;
begin
  Result := 0;
  Peak := 0;
  W := A.W;
  H := A.H;
  if (W < 8) or (H < 8) then
      Exit;
  VarA := 0;
  N := 0;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        VarA := VarA + Sqr(A.V[Y * W + X]);
        Inc(N);
      end;
  if N = 0 then
      Exit;
  VarA := VarA / N;
  if VarA < 1E-9 then
      Exit;
  SetLength(Corrs, MaxP + 1);
  for Lag := 0 to MaxP do
      Corrs[Lag] := 0;
  { The lag axis keeps full resolution and only the scan is strided.  A period
    is a statistic of the whole frame, so reading every second pixel leaves the
    same autocorrelation peak at a quarter of the cost; striding the lag itself
    would quantise a five pixel weave to four or six, which is exactly the
    mistake that made the centre crop unusable. }
  if (W >= 24) and (H >= 24) then
      Stride := 2
  else
      Stride := 1;
  for Lag := MinP to MaxP do
    begin
      Acc := 0;
      N := 0;
      if AlongY then
        begin
          Y := 0;
          while Y <= H - 1 - Lag do
            begin
              X := 0;
              while X <= W - 1 do
                begin
                  VA := A.V[Y * W + X];
                  VB := A.V[(Y + Lag) * W + X];
                  Acc := Acc + VA * VB;
                  Inc(N);
                  Inc(X, Stride);
                end;
              Inc(Y, Stride);
            end;
        end
      else
        begin
          Y := 0;
          while Y <= H - 1 do
            begin
              X := 0;
              while X <= W - 1 - Lag do
                begin
                  VA := A.V[Y * W + X];
                  VB := A.V[Y * W + X + Lag];
                  Acc := Acc + VA * VB;
                  Inc(N);
                  Inc(X, Stride);
                end;
              Inc(Y, Stride);
            end;
        end;
      if N > 0 then
          Corrs[Lag] := Acc / N / VarA;
    end;
  BestCorr := 0;
  Best := 0;
  for Lag := MinP to MaxP do
      if Corrs[Lag] > BestCorr then
        begin
          BestCorr := Corrs[Lag];
          Best := Lag;
        end;
  { prefer the first strong local maximum: the second harmonic always scores
    higher on a textile, and half the period is the physical answer }
  FirstAbove := False;
  for Lag := MinP + 1 to MaxP - 1 do
      if (Corrs[Lag] >= 0.72 * BestCorr) and (Corrs[Lag] >= Corrs[Lag - 1]) and
        (Corrs[Lag] >= Corrs[Lag + 1]) then
        begin
          Best := Lag;
          BestCorr := Corrs[Lag];
          FirstAbove := True;
          Break;
        end;
  if not FirstAbove and (Best = 0) then
      Exit;
  { The peak below is located to a whole pixel.  That is enough for a gate, and
    it is not enough for anything phase locked: a pitch of five and a half
    reported as five slips half a pixel every eleven pixels, so a template built
    on it is a third of a period out by the far edge of an 800 pixel frame.
    Interpolating the peak to a fraction only moves the problem - the cloth is
    not a lattice either, see the note on the speck ratio in
    _463_Z.Industry.FabricDefect.  Keep this number as a scale, not as a phase. }
  Result := Best;
  Peak := BestCorr;
end;

function TexMedian1D(const V: TArray<Single>): Single;
var
  Buf: TArray<Single>;
begin
  if Length(V) = 0 then
      Exit(0);
  Buf := Copy(V, 0, Length(V));
  PatchSortSingles(Buf);
  Result := Buf[Length(Buf) div 2];
end;

function PeakOf1D(const V: TArray<Single>): Single;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(V) do
      if Abs(V[I]) > Result then
          Result := Abs(V[I]);
end;

type
  PBandRing = ^TBandRing;
  TBandRing = record
    A, Raw, D: PSingle;
    W, H, GW, GH, Step, NS: Integer;
    OffX, OffY: array[0..15] of Single;
  end;

{ the coarse grid: each cell takes sixteen samples round the ring, sorts them and
  keeps the middle pair.  Cells are independent, so a band owns its own rows of
  the grid. }
procedure RingGridRows(const Ctx: Pointer; const Band, Lo, Hi: Integer);
var
  S: PBandRing;
  Gy, Gx, X, Y, K, J, I: Integer;
  Buf: array[0..15] of Single;
  T: Single;
begin
  S := Ctx;
  for Gy := Lo to Hi - 1 do
    begin
      Y := Min(S.H - 1, Gy * S.Step);
      for Gx := 0 to S.GW - 1 do
        begin
          X := Min(S.W - 1, Gx * S.Step);
          for K := 0 to S.NS - 1 do
            begin
              I := EnsureRange(Round(Y + S.OffY[K]), 0, S.H - 1) * S.W +
                EnsureRange(Round(X + S.OffX[K]), 0, S.W - 1);
              Buf[K] := S.A[I];
            end;
          for K := 1 to S.NS - 1 do
            begin
              T := Buf[K];
              J := K - 1;
              while (J >= 0) and (Buf[J] > T) do
                begin
                  Buf[J + 1] := Buf[J];
                  Dec(J);
                end;
              Buf[J + 1] := T;
            end;
          S.Raw[Gy * S.GW + Gx] := 0.5 * (Buf[S.NS div 2 - 1] + Buf[S.NS div 2]);
        end;
    end;
end;

procedure RingBilinearRows(const Ctx: Pointer; const Band, Lo, Hi: Integer);
var
  S: PBandRing;
  X, Y, Gx, Gy: Integer;
  Fx, Fy, A00, A10, A01, A11: Single;
begin
  S := Ctx;
  for Y := Lo to Hi - 1 do
    begin
      Fy := Y / S.Step;
      Gy := Min(S.GH - 2, Floor(Fy));
      Fy := Fy - Gy;
      for X := 0 to S.W - 1 do
        begin
          Fx := X / S.Step;
          Gx := Min(S.GW - 2, Floor(Fx));
          Fx := Fx - Gx;
          A00 := S.Raw[Gy * S.GW + Gx];
          A10 := S.Raw[Gy * S.GW + Gx + 1];
          A01 := S.Raw[(Gy + 1) * S.GW + Gx];
          A11 := S.Raw[(Gy + 1) * S.GW + Gx + 1];
          S.D[Y * S.W + X] := (A00 * (1 - Fx) + A10 * Fx) * (1 - Fy) +
            (A01 * (1 - Fx) + A11 * Fx) * Fy;
        end;
    end;
end;

function TexRingRef(const A: TPatchPlane; const Radius: Integer): TPatchPlane;
const
  NS = 16;
  Step = 4;
var
  W, H, K, GW, GH: Integer;
  Raw: TArray<Single>;
  Band: TBandRing;
begin
  W := A.W;
  H := A.H;
  Result := PatchPlane(W, H);
  if (W = 0) or (H = 0) then
      Exit;
  Band.OffX[0] := 0;
  for K := 0 to NS - 1 do
    begin
      Band.OffX[K] := Radius * Cos(K * 2 * Pi / NS);
      Band.OffY[K] := Radius * Sin(K * 2 * Pi / NS);
    end;
  GW := (W + Step - 1) div Step + 1;
  GH := (H + Step - 1) div Step + 1;
  SetLength(Raw, GW * GH);
  Band.A := @A.V[0];
  Band.Raw := @Raw[0];
  Band.D := @Result.V[0];
  Band.W := W;
  Band.H := H;
  Band.GW := GW;
  Band.GH := GH;
  Band.Step := Step;
  Band.NS := NS;
  if ParRunning and (W * H > 4096) then
    begin
      ParRows(GH, @Band, RingGridRows);
      ParRows(H, @Band, RingBilinearRows);
    end
  else
    begin
      RingGridRows(@Band, 0, 0, GH);
      RingBilinearRows(@Band, 0, 0, H);
    end;
end;

function TexFitSurface(const A: TPatchPlane; const Deg: Integer): TPatchPlane;
const
  N = 6;
var
  M: array[0..N - 1, 0..N] of Double;
  B: array[0..N - 1] of Double;
  X, Y, I, J, K, W, H: Integer;
  U, V, Basis: array[0..5] of Double;
  Pivot, F, Row: Double;
  Pr: Integer;
begin
  W := A.W;
  H := A.H;
  Result := PatchPlane(W, H);
  if (W = 0) or (H = 0) then
      Exit;
  for I := 0 to N - 1 do
    begin
      for J := 0 to N do
          M[I, J] := 0;
      B[I] := 0;
    end;
  { normal equations for c0 + c1 u + c2 v + c3 u^2 + c4 u v + c5 v^2 }
  for Y := 0 to H - 1 do
    begin
      V[0] := 1;
      V[1] := 2 * Y / Max(1, H - 1) - 1;
      V[2] := V[1] * V[1];
      for X := 0 to W - 1 do
        begin
          U[0] := 1;
          U[1] := 2 * X / Max(1, W - 1) - 1;
          U[2] := U[1] * U[1];
          if Deg <= 1 then
            begin
              Basis[0] := 1;
              Basis[1] := U[1];
              Basis[2] := V[1];
              Basis[3] := 0;
              Basis[4] := 0;
              Basis[5] := 0;
            end
          else
            begin
              Basis[0] := 1;
              Basis[1] := U[1];
              Basis[2] := V[1];
              Basis[3] := U[2];
              Basis[4] := U[1] * V[1];
              Basis[5] := V[2];
            end;
          F := A.V[Y * W + X];
          for I := 0 to N - 1 do
            begin
              B[I] := B[I] + Basis[I] * F;
              for J := 0 to N - 1 do
                  M[I, J] := M[I, J] + Basis[I] * Basis[J];
            end;
        end;
    end;
  if Deg <= 1 then
    begin
      { keep the five quadratic terms out of the solve: add a unit ridge }
      for I := 3 to N - 1 do
          M[I, I] := M[I, I] + 1E9;
    end;
  { gaussian elimination with partial pivoting }
  for I := 0 to N - 1 do
    begin
      Pr := I;
      for K := I + 1 to N - 1 do
        if Abs(M[K, I]) > Abs(M[Pr, I]) then
            Pr := K;
      if Pr <> I then
        begin
          for J := 0 to N do
            begin
              Pivot := M[I, J];
              M[I, J] := M[Pr, J];
              M[Pr, J] := Pivot;
            end;
          Pivot := B[I];
          B[I] := B[Pr];
          B[Pr] := Pivot;
        end;
      if Abs(M[I, I]) < 1E-12 then
          Continue;
      for K := I + 1 to N - 1 do
        begin
          F := M[K, I] / M[I, I];
          if F = 0 then
              Continue;
          for J := I to N do
              M[K, J] := M[K, J] - F * M[I, J];
          B[K] := B[K] - F * B[I];
        end;
    end;
  for I := N - 1 downto 0 do
    begin
      Row := B[I];
      for J := I + 1 to N - 1 do
          Row := Row - M[I, J] * B[J];
      if Abs(M[I, I]) > 1E-12 then
          B[I] := Row / M[I, I]
      else
          B[I] := 0;
    end;
  for Y := 0 to H - 1 do
    begin
      V[0] := 1;
      V[1] := 2 * Y / Max(1, H - 1) - 1;
      V[2] := V[1] * V[1];
      for X := 0 to W - 1 do
        begin
          U[0] := 1;
          U[1] := 2 * X / Max(1, W - 1) - 1;
          U[2] := U[1] * U[1];
          if Deg <= 1 then
              Result.V[Y * W + X] := B[0] + B[1] * U[1] + B[2] * V[1]
          else
              Result.V[Y * W + X] := B[0] + B[1] * U[1] + B[2] * V[1] +
                B[3] * U[2] + B[4] * U[1] * V[1] + B[5] * V[2];
        end;
    end;
end;

function TexPeriodProfile(const A: TPatchPlane; const BandH, MinP, MaxP: Integer;
  out Prof: TArray<Single>; const Step: Integer): Boolean;
var
  W, H, Band, BandTop, BandBot, Lag, Y, X, Good, Best, Sub, WStep: Integer;
  Acc, VarA, BestCorr, PeakRow: Single;
  Corrs, Arr: TArray<Single>;
begin
  Result := False;
  SetLength(Prof, 0);
  W := A.W;
  H := A.H;
  if (W < 8) or (H < BandH * 2) then
      Exit;
  SetLength(Corrs, MaxP + 1);
  { a window taller than its step: the pitch of one yarn is only three or four
    periods in a twenty row strip, and the estimate scatters by six to eight
    percent from strip to strip - which is exactly the size of the defect a
    thin place plants, so the gate lands above the signal.  Overlapping
    windows buy periods without blurring the band: the window is thirty four
    rows, the step six, and a band shows up in five consecutive numbers
    instead of one. }
  if Step <= 0 then
      WStep := BandH
  else
      WStep := Step;
  SetLength(Prof, ((H - BandH) div WStep) + 1);
  if Length(Prof) = 0 then
      Exit;
  Good := 0;
  for Band := 0 to High(Prof) do
    begin
      BandTop := Band * WStep;
      BandBot := Min(H - 1, BandTop + BandH - 1);
      { the same estimator as TexPeriod, but on one strip only, so that a
        change of pitch down the cloth shows up as a change of number }
      VarA := 0;
      for Y := BandTop to Min(BandBot, H - 1 - MaxP) do
        for X := 0 to W - 1 do
            VarA := VarA + Sqr(A.V[Y * W + X]);
      Sub := (BandBot - BandTop + 1) * W;
      if Sub <= 0 then
          Sub := 1;
      VarA := VarA / Sub;
      Prof[Band] := 0;
      if VarA < 1E-6 then
          Continue;
      for Lag := 0 to MaxP do
          Corrs[Lag] := 0;
      BestCorr := 0;
      Best := 0;
      for Lag := MinP to MaxP do
        begin
          Acc := 0;
          for Y := BandTop to Min(BandBot, H - 1 - Lag) do
            for X := 0 to W - 1 do
                Acc := Acc + A.V[Y * W + X] * A.V[(Y + Lag) * W + X];
          if Sub > 0 then
              Acc := Acc / Sub / VarA;
          Corrs[Lag] := Acc;
          if Acc > BestCorr then
            begin
              BestCorr := Acc;
              Best := Lag;
            end;
        end;
      if BestCorr < 0.25 then
          Continue;
      { first strong maximum, not the harmonic }
      for Lag := MinP + 1 to MaxP - 1 do
        if (Corrs[Lag] >= 0.72 * BestCorr) and (Corrs[Lag] >= Corrs[Lag - 1]) and
          (Corrs[Lag] >= Corrs[Lag + 1]) then
          begin
            Best := Lag;
            Break;
          end;
      { sub-pixel, and this is the consumer the integer pitch was waiting for:
        a whole number pitch on a five pixel weave is a twenty percent step, which
        is twice the size of the defect being looked for, so the pitch profile was
        reading its own rounding as cloth.  The correlation peak is a parabola
        near its top, so three samples give the fraction. }
      if (Best > MinP) and (Best < MaxP) then
        begin
          Acc := Corrs[Best - 1] - 2 * Corrs[Best] + Corrs[Best + 1];
          if Abs(Acc) > 1E-9 then
              Prof[Band] := Best + 0.5 * (Corrs[Best - 1] - Corrs[Best + 1]) / Acc
          else
              Prof[Band] := Best;
        end
      else
          Prof[Band] := Best;
      Inc(Good);
    end;
  Result := Good >= 2;
  if not Result then
      Exit;
  { strips that had no readable period borrow the median of the ones that did }
  Arr := nil;
  SetLength(Arr, Good);
  X := 0;
  for Band := 0 to High(Prof) do
      if Prof[Band] > 0 then
        begin
          Arr[X] := Prof[Band];
          Inc(X);
        end;
  PatchSortSingles(Arr);
  PeakRow := Arr[Good div 2];
  for Band := 0 to High(Prof) do
      if Prof[Band] <= 0 then
          Prof[Band] := PeakRow;
end;

function TexPhaseDeviation(const A: TPatchPlane; const Period: Single;
  const WinRadius: Integer; out Polarity: TPatchPlane): TPatchPlane;
var
  W, H, X, Y, R, I: Integer;
  TC, TS, C_, S_: Single;
  Zx, Zy: TArray<Single>;
  Ph, PhNext, DPh: Double;
  PLocal: Double;
begin
  W := A.W;
  H := A.H;
  Result := PatchPlane(W, H);
  Polarity := PatchPlane(W, H);
  if Period < 2 then
      Exit;
  R := Max(2, WinRadius);
  SetLength(Zx, W * H);
  SetLength(Zy, W * H);
  for Y := 0 to H - 1 do
    begin
      TC := Cos(2 * Pi * Y / Period);
      TS := Sin(2 * Pi * Y / Period);
      for X := 0 to W - 1 do
        begin
          Zx[Y * W + X] := A.V[Y * W + X] * TC;
          Zy[Y * W + X] := A.V[Y * W + X] * TS;
        end;
    end;
  { vertical box smooth, per column: the phase is only meaningful over a few
    periods, and mixing columns would smear a horizontal band sideways }
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        C_ := 0;
        S_ := 0;
        for I := Max(0, Y - R) to Min(H - 1, Y + R) do
          begin
            C_ := C_ + Zx[I * W + X];
            S_ := S_ + Zy[I * W + X];
          end;
        Zx[Y * W + X] := C_ / (Min(H - 1, Y + R) - Max(0, Y - R) + 1);
        Zy[Y * W + X] := S_ / (Min(H - 1, Y + R) - Max(0, Y - R) + 1);
      end;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        Polarity.V[Y * W + X] := Sqrt(Sqr(Zx[Y * W + X]) + Sqr(Zy[Y * W + X]));
        if Y >= H - 1 then
          begin
            Result.V[Y * W + X] := 0;
            Continue;
          end;
        { angle of z[y+1] * conj(z[y]) is the phase step per pixel }
        Ph := ArcTan2(Zy[Y * W + X], Zx[Y * W + X]);
        PhNext := ArcTan2(Zy[(Y + 1) * W + X], Zx[(Y + 1) * W + X]);
        DPh := PhNext - Ph;
        while DPh > Pi do
            DPh := DPh - 2 * Pi;
        while DPh < -Pi do
            DPh := DPh + 2 * Pi;
        { 1/p_local = 1/p + dPhase/(2 pi) }
        PLocal := 1 / (1 / Period + DPh / (2 * Pi));
        if PLocal < 1 then
            PLocal := 1;
        Result.V[Y * W + X] := Abs(PLocal / Period - 1);
      end;
end;

end.
