unit Z.Industry.WeaveGeom;

{

  WeaveGeom - read the weave, then judge every yarn against the weave's own
  pitch template.

  Why a separate unit.

  Denim, canvas, webbing, airbag fabric: the defect that costs the mill most is
  the one a camera cannot see as an area.  A missing end - one warp yarn absent
  for ten centimetres - is 4 px wide in a 900 px frame, 0.4 % of the frame.
  Every area threshold in a conventional AOI drowns in the weave: the cloth is
  high contrast everywhere, so "more than 2 % dark" fires on clean fabric and
  "more than 6 %" never fires on the defect.  An operator at the inspection
  frame still beats the machine, and this is why.

  The way out is not a better threshold but a different question.  A woven
  surface repeats.  Averaging along the warp turns a strip of noisy rows into
  one clean cross-section - a gain of sqrt(rows) in signal to noise, and that is
  the margin the area method was missing.  Then the cross-section is a periodic
  sequence, the weave supplies its own template, and one broken yarn is the one
  pitch that does not match that template.

    1. estimate the warp tilt on a strip, not on the whole frame.  Cloth is
       never quite flat; over 900 rows half a degree of tilt walks a full yarn
       pitch and the average wipes the weave out.  On a 96 row strip the same
       tilt walks under one pixel, so the pitch survives.  The tilt whose
       pitches most resemble each other wins - not the tilt with the tallest
       autocorrelation peak, because a smeared cross-section has a flatter
       spectrum and a deceptively high peak.
    2. average the grey image along the warp at that tilt -> cross-section M(u).
    3. remove the lighting trend with a wide moving mean.  Mills light a web
       unevenly; without this step the left of the frame always looks faulty.
    4. autocorrelate M, take the FIRST strong peak, then re-fit the period by
       asking which period actually explains the strip.  At a 4 px pitch a 15 %
       lag error walks a full phase across a hundred pitches, so the integer
       lag is only a starting guess.
    5. resample every pitch to a fixed eight phase points and take the pointwise
       median as the template.  Resampling is what makes a fractional period
       usable: slicing at round(k*P) makes a pitch four samples wide one time
       and five the next, and that jitter alone reads as a defect on clean
       cloth.
    6. score every pitch twice against the template: distance (a missing end has
       no interlacing left, so its pitch flattens) and mean offset (a wrong end
       keeps the interlacing but sits in the wrong colour).  Both are ratios to
       the template swing, so nothing is tuned to a dye lot.
    7. vote across strips.  Faults run along the warp and appear in every strip;
       noise does not.  A pitch is only called when two thirds of the strips
       agree, which is what keeps a photograph of real cloth from reporting
       forty defects.

  What it cannot do, said plainly.  The cloth must fill the frame and be roughly
  flat to the sensor: at 30 degrees of perspective the pitch stretches across
  the frame and Ok goes false rather than inventing a number.  Fewer than twelve
  whole pitches in a strip is refused - with eight the template is mostly noise.
  A fault running across the warp (slub, pull, weft crack) is not this unit's
  business; it owns the warp-direction family: missing end, wrong end, end-out.
  And when more than a third of the pitches fail, the cloth is destroyed rather
  than defective, and the template stops meaning anything.

}

{$H+}
{ Because this unit uses TArray<..> in plain type positions, it needs delphi
  mode on fpc: without it the compiler demands 'specialize' at every use. }
{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}

interface

uses
  SysUtils, Math, Classes, Types,
  Generics.Collections,
  Z.Core, Z.MemoryRaster;

const
  WeaveMaxTilt = 12.0;     { degrees either side of vertical that we search }
  WeaveMinPitches = 12;    { below this the template is mostly noise }
  WeavePhasePts = 8;       { phase samples resampled from every pitch }
  WeaveResidMax = 0.35;    { distance from template, units of template swing }
  WeaveDriftMax = 0.45;    { mean offset, units of template swing }
  WeaveRatioMin = 1.8;     { and it must stand out against the typical pitch }
  WeaveAmpMin = 0.55;
  WeaveStrong = 0.20;
  WeaveNearMax = 0.80;
  WeaveNearRatio = 0.45;
  WeaveNearRefMin = 0.50;      { swing left in a pitch, against the template swing }
  WeaveStripRows = 96;     { default rows per strip }
  WeaveScanRows = 32;      { rows used to read tilt and pitch: short enough that a
                             six degree warp still holds phase across the strip }

type
  TWeaveGeom = record
    Ok: Boolean;
    Why: string;
    AngleDeg: Double;      { warp tilt against vertical }
    PeriodPx: Double;      { weft pitch: samples between two warp yarns }
    Peak: Double;          { first autocorrelation peak, 0..1 }
    Fit: Double;           { how well one pitch explains a strip }
    Pitches: Integer;      { whole pitches across the frame }
    Span: Integer;         { cross-section length in samples }
    Strips: Integer;       { how many strips were voted }
    Swing: Double;         { template swing, grey levels: how much weave survived }
  end;

  TWeaveFault = record
    Ok: Boolean;
    Why: string;
    Found: Boolean;
    Count: Integer;            { pitches called by the vote }
    WorstIdx: Integer;         { pitch with the largest median residual }
    WorstAtPx: Double;
    WorstResid: Double;
    WorstDrift: Double;
    Votes: Integer;            { strips that agreed on the worst pitch }
    Geom: TWeaveGeom;
    Profile: TArray<Double>;   { whole-frame cross-section, lighting kept }
    Template: TArray<Double>;  { the weave's own pitch template, phase sampled }
    Resid: TArray<Double>;     { per pitch, median residual over strips / swing }
    Drift: TArray<Double>;     { per pitch, median offset over strips / swing }
    Amp: TArray<Double>;       { per pitch swing, / template swing }
    AtPx: TArray<Double>;
    Flag: TArray<Byte>;        { 0 clean, 1 missing end, 2 wrong end }
  end;

{ grey copy as 0..1, longest side limited to MaxSide (0 keeps the source) }
function WeaveGray(const Ras: TMRaster; const MaxSide: Integer): TArray<Double>;
function WeaveW(const Ras: TMRaster; const MaxSide: Integer): Integer;
function WeaveH(const Ras: TMRaster; const MaxSide: Integer): Integer;

{ average along the warp tilted by PhiDeg, over rows Y0..Y1-1 }
procedure WeaveCrossSection(const G: TArray<Double>; const W, H: Integer;
  const PhiDeg: Double; const Y0, Y1: Integer; out M: TArray<Double>;
  out U0: Double); overload;
procedure WeaveCrossSection(const G: TArray<Double>; const W, H: Integer;
  const PhiDeg: Double; const Y0, Y1: Integer; out M: TArray<Double>); overload;
procedure WeaveCrossSection(const G: TArray<Double>; const W, H: Integer;
  const PhiDeg: Double; out M: TArray<Double>); overload;

{ first strong autocorrelation peak of a 1-D sequence, sub-pixel by parabola }
function WeaveFirstPeak(const M: TArray<Double>; const FromLag, ToLag: Integer;
  out ParabolicLag: Double): Double;

{ how well one period explains a cross-section, 0..1 }
function WeaveFoldFit(const M: TArray<Double>; const PeriodPx: Double): Double;

{ the swing left in a detrended cross-section, grey levels.  A section averaged
  half a yarn out of phase is flatter than the same section averaged on phase,
  and that difference is what pins the warp angle: the fold fit is blind to it. }
function WeaveSwing(const M: TArray<Double>): Double;

function MeasureWeave(const Ras: TMRaster; const MaxSide: Integer = 0;
  const AngleHint: Double = -999; const PitchHint: Double = 0): TWeaveGeom;
function DetectMissingEnd(const Ras: TMRaster; const MaxSide: Integer = 0;
  const AngleHint: Double = -999; const PitchHint: Double = 0): TWeaveFault;

{ judge one cross-section; a page can rerun a sub-region }
function WeaveJudge(const M: TArray<Double>; const PeriodPx: Double;
  const ResidMax, DriftMax, RatioMin: Double): TWeaveFault;

implementation

{ Ascending shell sort of a Double array, replacing Delphi's
  TArray.Sort<Double>, which fpc has no static generic to match.  Shell sort is
  chosen on purpose: no recursion, no allocation, and the arrays here are short
  profiles, so the coefficient in front of n log n does not matter while a
  stack overflow inside a GUI paint would.
  Sorting in place keeps the caller's code identical to the Delphi build. }
procedure WeaveSortAsc(var A: TArray<Double>);
var
  N, Gap, I, J: Integer;
  Tmp: Double;
begin
  N := Length(A);
  if N < 2 then
      Exit;
  Gap := N div 2;
  while Gap > 0 do
    begin
      for I := Gap to N - 1 do
        begin
          Tmp := A[I];
          J := I;
          while (J >= Gap) and (A[J - Gap] > Tmp) do
            begin
              A[J] := A[J - Gap];
              Dec(J, Gap);
            end;
          A[J] := Tmp;
        end;
      Gap := Gap div 2;
    end;
end;

function WeaveW(const Ras: TMRaster; const MaxSide: Integer): Integer;
begin
  if Ras = nil then
    Exit(0);
  if (MaxSide <= 0) or (Ras.Width <= MaxSide) then
    Result := Ras.Width
  else if Ras.Width >= Ras.Height then
    Result := MaxSide
  else
    Result := Round(Ras.Width * MaxSide / Ras.Height);
end;

function WeaveH(const Ras: TMRaster; const MaxSide: Integer): Integer;
begin
  if Ras = nil then
    Exit(0);
  if (MaxSide <= 0) or (Ras.Height <= MaxSide) then
    Result := Ras.Height
  else if Ras.Height >= Ras.Width then
    Result := MaxSide
  else
    Result := Round(Ras.Height * MaxSide / Ras.Width);
end;

function WeaveGray(const Ras: TMRaster; const MaxSide: Integer): TArray<Double>;
var
  W, H, X, Y, SX, SY: Integer;
  C: TRColor;
  RS, GS, BS: Double;
begin
  SetLength(Result, 0);
  if Ras = nil then
    Exit;
  W := WeaveW(Ras, MaxSide);
  H := WeaveH(Ras, MaxSide);
  if (W < 16) or (H < 16) then
    Exit;
  SetLength(Result, W * H);
  for Y := 0 to H - 1 do
    begin
      SY := Y * Ras.Height div H;
      for X := 0 to W - 1 do
        begin
          SX := X * Ras.Width div W;
          C := Ras.Pixel[SX, SY];
          RS := (C shr 16) and $FF;
          GS := (C shr 8) and $FF;
          BS := C and $FF;
          Result[Y * W + X] := (0.299 * RS + 0.587 * GS + 0.114 * BS) / 255;
        end;
    end;
end;

{ One cross-section over rows Y0..Y1-1.  The warp runs near vertical tilted by
  Phi, so its direction is (sin phi, cos phi); e = (cos phi, -sin phi) is across
  the weft.  Every pixel of one warp yarn lands in the same u bin, so the sum
  along the yarn is clean.  U0 reports where M[0] sits on that u axis: a strip
  trims the bins it does not reach, so without U0 two strips of a tilted warp
  index the same yarn four pitches apart, and the vote never agrees. }
procedure WeaveSectionCore(const G: TArray<Double>; const W, H: Integer;
  const PhiDeg: Double; const Y0, Y1: Integer; out M: TArray<Double>;
  out U0: Double);
var
  MaxN, I, X, Y, IU, First, Last, YA, YB: Integer;
  CX, CY, EX, EY, U, Phi: Double;
  Acc: TArray<Double>;
  Cnt: TArray<Integer>;
begin
  SetLength(M, 0);
  U0 := 0;
  if (W < 16) or (H < 16) or (Length(G) < W * H) then
    Exit;
  YA := Max(0, Y0);
  YB := Min(H, Y1);
  if YB - YA < 8 then
    Exit;
  MaxN := Ceil(Sqrt(W * W + H * H)) + 6;
  SetLength(Acc, MaxN);
  SetLength(Cnt, MaxN);
  CX := (W - 1) / 2;
  CY := (H - 1) / 2;
  Phi := PhiDeg * Pi / 180;
  EX := Cos(Phi);
  EY := -Sin(Phi);
  for Y := YA to YB - 1 do
    for X := 0 to W - 1 do
      begin
        U := (X - CX) * EX + (Y - CY) * EY;
        IU := Round(U) + MaxN div 2;
        if (IU < 0) or (IU >= MaxN) then
          Continue;
        Acc[IU] := Acc[IU] + G[Y * W + X];
        Inc(Cnt[IU]);
      end;
  First := -1;
  Last := -1;
  for I := 0 to MaxN - 1 do
    if Cnt[I] > 0 then
      begin
        if First < 0 then
          First := I;
        Last := I;
      end;
  if (First < 0) or (Last - First < 24) then
    Exit;
  U0 := First - MaxN div 2;
  SetLength(M, Last - First + 1);
  for I := 0 to High(M) do
    if Cnt[First + I] > 0 then
      M[I] := Acc[First + I] / Cnt[First + I]
    else if I > 0 then
      M[I] := M[I - 1]
    else
      M[I] := 0;
end;

procedure WeaveCrossSection(const G: TArray<Double>; const W, H: Integer;
  const PhiDeg: Double; const Y0, Y1: Integer; out M: TArray<Double>;
  out U0: Double); overload;
begin
  WeaveSectionCore(G, W, H, PhiDeg, Y0, Y1, M, U0);
end;

procedure WeaveCrossSection(const G: TArray<Double>; const W, H: Integer;
  const PhiDeg: Double; const Y0, Y1: Integer; out M: TArray<Double>); overload;
var
  U0: Double;
begin
  WeaveSectionCore(G, W, H, PhiDeg, Y0, Y1, M, U0);
end;

procedure WeaveCrossSection(const G: TArray<Double>; const W, H: Integer;
  const PhiDeg: Double; out M: TArray<Double>);
begin
  WeaveCrossSection(G, W, H, PhiDeg, 0, H, M);
end;

function WeaveFirstPeak(const M: TArray<Double>; const FromLag, ToLag: Integer;
  out ParabolicLag: Double): Double;
var
  N, I, K, L0, L1, Best: Integer;
  Mean, Den, S, A, B, C, D, Delta: Double;
  Z, R: TArray<Double>;
begin
  Result := 0;
  ParabolicLag := 0;
  N := Length(M);
  if N < 32 then
    Exit;
  Mean := 0;
  for I := 0 to N - 1 do
    Mean := Mean + M[I];
  Mean := Mean / N;
  SetLength(Z, N);
  Den := 0;
  for I := 0 to N - 1 do
    begin
      Z[I] := M[I] - Mean;
      Den := Den + Z[I] * Z[I];
    end;
  if Den < 1E-12 then
    Exit;
  L0 := Max(3, FromLag);
  L1 := Min(N div 2, ToLag);
  if L1 <= L0 + 2 then
    Exit;
  SetLength(R, L1 + 1);
  R[0] := 1;
  for I := L0 to L1 do
    begin
      S := 0;
      for K := 0 to N - I - 1 do
        S := S + Z[K] * Z[K + I];
      R[I] := S / Den;
    end;
  Best := -1;
  for I := L0 + 1 to L1 - 1 do
    if (R[I] > 0.15) and (R[I] >= R[I - 1]) and (R[I] >= R[I + 1]) then
      begin
        Best := I;
        Break;
      end;
  if Best < 0 then
    Exit;
  Result := R[Best];
  ParabolicLag := Best;
  A := R[Best - 1];
  B := R[Best];
  C := R[Best + 1];
  D := A - 2 * B + C;
  if Abs(D) > 1E-9 then
    begin
      Delta := 0.5 * (A - C) / D;
      if Abs(Delta) <= 1 then
        ParabolicLag := Best + Delta;
    end;
end;

{ rows per strip follow the tilt: a strip may drift over at most one yarn pitch
  before the average wipes the weave out, so a strongly tilted warp needs
  shorter strips }
function WeaveStripRowsFor(const PeriodPx, TiltDeg: Double): Integer;
var
  Slope: Double;
begin
  Slope := Abs(Tan(TiltDeg * Pi / 180));
  if Slope < 0.01 then
    Result := WeaveStripRows
  else
    Result := Round(PeriodPx / Slope);
  if Result < 24 then
    Result := 24;
  if Result > 160 then
    Result := 160;
end;

{ a 3.6 px pitch cannot carry eight phase samples: an eight point vector
  resamples the same pixel twice and reports sampling noise as a defect, so the
  count follows the pitch }
function WeaveNPts(const PeriodPx: Double): Integer;
begin
  Result := Round(PeriodPx);
  if Result < 4 then
    Result := 4;
  if Result > WeavePhasePts then
    Result := WeavePhasePts;
end;

{ distance from template, minimised over a one sample phase slide: at a
  fractional period the same waveform is sampled at a different sub-pixel
  offset from pitch to pitch, and without this slide that offset alone reads as
  a defect on clean cloth }
function WeavePitchDist(const V, Tpl: TArray<Double>): Double;
var
  J, JJ, Sh, NPts: Integer;
  S, Best: Double;
begin
  NPts := Length(V);
  Best := -1;
  for Sh := -1 to 1 do
    begin
      S := 0;
      for J := 0 to NPts - 1 do
        begin
          JJ := (J + Sh + NPts) mod NPts;
          S := S + Sqr(V[JJ] - Tpl[J]);
        end;
      if (Best < 0) or (S < Best) then
        Best := S;
    end;
  if Best < 0 then
    Best := 0;
  Result := Sqrt(Best / NPts);
end;

procedure WeavePitchVector(const D: TArray<Double>; const N: Integer;
  const P: Double; const K, NPts: Integer; out V: TArray<Double>);
var
  J, I0, I1: Integer;
  Pos, Frac: Double;
begin
  SetLength(V, NPts);
  for J := 0 to NPts - 1 do
    begin
      Pos := K * P + (J + 0.5) * P / NPts;
      if Pos < 0 then
        Pos := 0;
      if Pos > N - 1 then
        Pos := N - 1;
      I0 := Floor(Pos);
      if I0 > N - 1 then
        I0 := N - 1;
      I1 := Min(I0 + 1, N - 1);
      Frac := Pos - I0;
      V[J] := D[I0] * (1 - Frac) + D[I1] * Frac;
    end;
end;

procedure WeaveTemplate(const D: TArray<Double>; const N: Integer;
  const P: Double; const Cnt, NPts: Integer; out Tpl: TArray<Double>;
  out Swing: Double);
var
  K, J: Integer;
  Row: TArray<Double>;
  Grid: TArray<TArray<Double>>;
  Col: TArray<Double>;
  Hi, Lo: Double;
begin
  SetLength(Tpl, NPts);
  Swing := 0;
  if (Cnt < 2) or (NPts < 2) then
    Exit;
  SetLength(Grid, Cnt);
  for K := 0 to Cnt - 1 do
    begin
      WeavePitchVector(D, N, P, K, NPts, Row);
      Grid[K] := Row;
    end;
  for J := 0 to NPts - 1 do
    begin
      SetLength(Col, Cnt);
      for K := 0 to Cnt - 1 do
        Col[K] := Grid[K][J];
      WeaveSortAsc(Col);
      Tpl[J] := Col[Cnt div 2];
    end;
  Hi := Tpl[0];
  Lo := Tpl[0];
  for J := 1 to NPts - 1 do
    begin
      if Tpl[J] > Hi then
        Hi := Tpl[J];
      if Tpl[J] < Lo then
        Lo := Tpl[J];
    end;
  Swing := Hi - Lo;
end;

function WeaveSwing(const M: TArray<Double>): Double;
var
  N, I, Win, Half, Lo, Hi, J: Integer;
  Sum, S: Double;
begin
  Result := 0;
  N := Length(M);
  if N < 64 then
    Exit;
  Win := Max(9, N div 8);
  if Win mod 2 = 0 then
    Inc(Win);
  Half := Win div 2;
  S := 0;
  for I := 0 to N - 1 do
    begin
      Lo := Max(0, I - Half);
      Hi := Min(N - 1, I + Half);
      Sum := 0;
      for J := Lo to Hi do
        Sum := Sum + M[J];
      Sum := M[I] - Sum / (Hi - Lo + 1);
      S := S + Sum * Sum;
    end;
  Result := Sqrt(S / N);
end;

function WeaveFoldFit(const M: TArray<Double>; const PeriodPx: Double): Double;
var
  N, Cnt, K, J, NPts: Integer;
  P, Sw, S, T, Med: Double;
  D, Tpl, V: TArray<Double>;
  Res: TArray<Double>;
begin
  Result := 0;
  N := Length(M);
  if (N < 64) or (PeriodPx < 2.5) then
    Exit;
  Cnt := Trunc(N / PeriodPx);
  if Cnt < WeaveMinPitches then
    Exit;
  NPts := WeaveNPts(PeriodPx);
  P := PeriodPx;
  SetLength(D, N);
  S := 0;
  for K := 0 to N - 1 do
    S := S + M[K];
  S := S / N;
  for K := 0 to N - 1 do
    D[K] := M[K] - S;

  WeaveTemplate(D, N, P, Cnt, NPts, Tpl, Sw);
  if Sw < 1E-5 then
    Exit;
  SetLength(Res, Cnt);
  for K := 1 to Cnt - 2 do
    begin
      WeavePitchVector(D, N, P, K, NPts, V);
      Res[K] := WeavePitchDist(V, Tpl);
    end;
  Res[0] := Res[1];
  Res[Cnt - 1] := Res[Cnt - 2];
  WeaveSortAsc(Res);
  Med := Res[Cnt div 2];
  Result := Sw / (Sw + Med);
end;

{ Sharpness of one period: how alike the pitches are, scored on the MEAN
  residual instead of the median.  The median is what makes the report honest
  and what makes the period fit blind: one yarn out of a hundred is a half a
  percent of the pitches, so a smeared yarn never moves the median, and a period
  a thousandth of a pixel off still reads as a good fit while every window
  straddles a boundary.  The mean weights that yarn 1/107 instead of 0, which is
  what pins the period. }
function WeaveFitSharp(const M: TArray<Double>; const PeriodPx: Double): Double;
var
  N, Cnt, K, NPts: Integer;
  P, Sw, S, Sum: Double;
  D, Tpl, V: TArray<Double>;
begin
  Result := 0;
  N := Length(M);
  if (N < 64) or (PeriodPx < 2.5) then
    Exit;
  Cnt := Trunc(N / PeriodPx);
  if Cnt < WeaveMinPitches then
    Exit;
  NPts := WeaveNPts(PeriodPx);
  P := PeriodPx;
  SetLength(D, N);
  S := 0;
  for K := 0 to N - 1 do
    S := S + M[K];
  S := S / N;
  for K := 0 to N - 1 do
    D[K] := M[K] - S;
  WeaveTemplate(D, N, P, Cnt, NPts, Tpl, Sw);
  if Sw < 1E-5 then
    Exit;
  Sum := 0;
  for K := 1 to Cnt - 2 do
    begin
      WeavePitchVector(D, N, P, K, NPts, V);
      Sum := Sum + WeavePitchDist(V, Tpl);
    end;
  Sum := Sum / (Cnt - 2);
  Result := Sw / (Sw + Sum);
end;
{ Amplitude of one cosine of angular frequency Omega, fitted to Z.  The rotation
  is carried by a recurrence and re-seeded every 64 samples so it cannot drift. }
function WeaveSineAmp(const Z: TArray<Double>; const Omega: Double): Double;
var
  I, N: Integer;
  C, S, CC, SS, TC, TS, Tmp: Double;
begin
  N := Length(Z);
  if N < 2 then
    Exit(0);
  C := Cos(Omega);
  S := Sin(Omega);
  CC := 1;
  SS := 0;
  TC := 0;
  TS := 0;
  for I := 0 to N - 1 do
    begin
      TC := TC + Z[I] * CC;
      TS := TS + Z[I] * SS;
      Tmp := CC * C - SS * S;
      SS := SS * C + CC * S;
      CC := Tmp;
      if (I and 63) = 63 then
        begin
          CC := Cos(Omega * (I + 1));
          SS := Sin(Omega * (I + 1));
        end;
    end;
  Result := Sqrt(TC * TC + TS * TS) / N;
end;

{ The period has to be pinned to about a hundredth of a pixel.  Window sharpness
  was tried for this and it is biased: on a short strip of twenty pitches it
  settles 2.4 % short of the truth, the error walks half a yarn across the width,
  and a clean strap is then called five defects.  The periodogram has no window
  to misplace - it fits one cosine to the whole section and maximises its
  amplitude, and every pitch in the span sharpens the same peak.  A linear trend
  is removed first, because a lit strap carries a 22 % brightness ramp that would
  otherwise leak into the low frequencies. }
function WeavePeriodFine(const M: TArray<Double>; const P0: Double): Double;
var
  N, I, Steps, Best: Integer;
  F0, F1, DF, F, Mean, Slope, Stt, Sty, A, Den: Double;
  Z, Amps: TArray<Double>;
begin
  Result := P0;
  N := Length(M);
  if (N < 48) or (P0 < 2.5) then
    Exit;
  Mean := 0;
  for I := 0 to N - 1 do
    Mean := Mean + M[I];
  Mean := Mean / N;
  Stt := 0;
  Sty := 0;
  for I := 0 to N - 1 do
    begin
      Stt := Stt + Sqr(I - (N - 1) / 2) * Sqr(I - (N - 1) / 2);
      Sty := Sty + (M[I] - Mean) * (I - (N - 1) / 2);
    end;
  if Stt > 1E-9 then
    Slope := Sty / Stt
  else
    Slope := 0;
  SetLength(Z, N);
  Den := 0;
  for I := 0 to N - 1 do
    begin
      Z[I] := M[I] - Mean - Slope * (I - (N - 1) / 2);
      Den := Den + Z[I] * Z[I];
    end;
  if Den < 1E-9 then
    Exit;
  F0 := 1 / (P0 * 1.10);
  F1 := 1 / (P0 * 0.90);
  DF := 0.01 / N;
  Steps := Ceil((F1 - F0) / DF);
  if Steps < 8 then
    Steps := 8;
  DF := (F1 - F0) / Steps;
  SetLength(Amps, Steps + 1);
  Best := 0;
  for I := 0 to Steps do
    begin
      F := F0 + I * DF;
      Amps[I] := WeaveSineAmp(Z, 2 * Pi * F);
      if Amps[I] > Amps[Best] then
        Best := I;
    end;
  F := F0 + Best * DF;
  if (Best > 0) and (Best < Steps) then
    begin
      A := Amps[Best - 1] - 2 * Amps[Best] + Amps[Best + 1];
      if Abs(A) > 1E-12 then
        F := F + 0.5 * (Amps[Best - 1] - Amps[Best + 1]) / A * DF;
    end;
  if (F > 0) and (Abs(1 / F / P0 - 1) < 0.08) then
    Result := 1 / F;
end;

function MeasureWeave(const Ras: TMRaster; const MaxSide: Integer;
  const AngleHint: Double; const PitchHint: Double): TWeaveGeom;
var
  G, M, MB: TArray<Double>;
  W, H, N, NP, MaxLag, YA, YB: Integer;
  Phi, BestPhi, BestPeriod, Lag, Pk, Score, BestScore: Double;
  PProbe, BestP, BestFit, Sw, BestSwing: Double;
begin
  Result := Default(TWeaveGeom);
  Result.Ok := False;
  W := WeaveW(Ras, MaxSide);
  H := WeaveH(Ras, MaxSide);
  if (W < 48) or (H < 48) then
    begin
      Result.Why := 'frame too small for a weave reading';
      Exit;
    end;
  G := WeaveGray(Ras, MaxSide);
  if Length(G) < W * H then
    begin
      Result.Why := 'grey copy failed';
      Exit;
    end;
  MaxLag := 96;

  { tilt and pitch are read on a short middle strip: a long strip walks a whole
    yarn pitch at a few degrees of warp tilt and averages the weave away }
  if H >= WeaveScanRows then
    begin
      YA := (H - WeaveScanRows) div 2;
      YB := YA + WeaveScanRows;
    end
  else
    begin
      YA := 0;
      YB := H;
    end;

  BestScore := 0;
  BestPhi := 0;
  BestPeriod := 0;
  Result.Peak := 0;

  Phi := -WeaveMaxTilt;
  while Phi <= WeaveMaxTilt + 0.001 do
    begin
      WeaveCrossSection(G, W, H, Phi, YA, YB, M);
      if Length(M) > 64 then
        begin
          Pk := WeaveFirstPeak(M, 3, MaxLag, Lag);
          if Pk > 0.15 then
            begin
              Score := WeaveFoldFit(M, Lag) * Min(1.0, Lag / 3.5);
              if Score > BestScore then
                begin
                  BestScore := Score;
                  BestPhi := Phi;
                  BestPeriod := Lag;
                  Result.Peak := Pk;
                end;
            end;
        end;
      Phi := Phi + 2.0;
    end;

  if BestScore > 0 then
    begin
      Phi := BestPhi - 2.0;
      while Phi <= BestPhi + 2.0 + 0.001 do
        begin
          WeaveCrossSection(G, W, H, Phi, YA, YB, M);
          if Length(M) > 64 then
            begin
              Pk := WeaveFirstPeak(M, 3, MaxLag, Lag);
              if Pk > 0.15 then
                begin
                  Score := WeaveFoldFit(M, Lag) * Min(1.0, Lag / 3.5);
                  if Score > BestScore then
                    begin
                      BestScore := Score;
                      BestPhi := Phi;
                      BestPeriod := Lag;
                      Result.Peak := Pk;
                    end;
                end;
            end;
          Phi := Phi + 0.25;
        end;
    end;

  { The fold fit barely notices one yarn out of a hundred, so it cannot pin the
    angle.  At a six degree warp the search settles near 5.2, and the 0.7 degrees
    left over walk a whole pitch from the top of the frame to the bottom: the
    missing end is averaged into its two neighbours while the global fit still
    reads 0.84.  The swing does notice - a section averaged half a pitch out of
    phase is flatter - and over the whole frame the error has room to accumulate,
    so the angle is re-read on the swing. }
  Result.AngleDeg := BestPhi;
  BestSwing := 0;
  Phi := BestPhi - 1.5;
  while Phi <= BestPhi + 1.5 + 1E-9 do
    begin
      WeaveCrossSection(G, W, H, Phi, 0, H, M);
      Sw := WeaveSwing(M);
      if Sw > BestSwing then
        begin
          BestSwing := Sw;
          Result.AngleDeg := Phi;
        end;
      Phi := Phi + 0.1;
    end;
  Result.Swing := BestSwing;
  Result.Strips := Max(1, Min(8, H div WeaveStripRows));

  { whole-frame cross-section at the pinned angle: this is what the pages draw,
    and what the pitch count is taken from }
  WeaveCrossSection(G, W, H, Result.AngleDeg, 0, H, M);
  N := Length(M);
  Result.Span := N;
  Pk := WeaveFirstPeak(M, 3, MaxLag, Lag);
  if (Pk > 0.15) and (Lag > 2.5) then
    begin
      Result.PeriodPx := Lag;
      if Pk > Result.Peak then
        Result.Peak := Pk;
    end
  else if BestPeriod > 0 then
    Result.PeriodPx := BestPeriod;

  { A narrow fabric is bought by specification: 1/2 inch, 48 ends per inch, so
    the pitch at a known magnification is a free prior, not an unknown.  Handing
    it in is worth more than any estimator on 15 ends - the strap bench goes from
    9/12 with one false alarm to clean once the pitch is given. }
  if PitchHint > 2.5 then
    Result.PeriodPx := PitchHint;

  { the period needs the same precision as the angle, for the same reason: at a
    6 px pitch a hundredth of a pixel walks two pixels over a hundred pitches and
    the missing end starts to look like its neighbour again.  It is pinned on the
    periodogram of the whole-frame section, not on a window sweep, and the reason
    is written above WeavePeriodFine. }
  if Result.PeriodPx > 2.5 then
    begin
      if PitchHint <= 2.5 then
        begin
          BestP := WeavePeriodFine(M, Result.PeriodPx);
          if (BestP > 2.5) and (Abs(BestP / Result.PeriodPx - 1) < 0.07) then
            Result.PeriodPx := BestP;
        end;
      WeaveCrossSection(G, W, H, Result.AngleDeg, YA, YB, MB);
      Result.Fit := WeaveFoldFit(MB, Result.PeriodPx);
    end;
  NP := 0;
  if Result.PeriodPx > 1 then
    NP := Trunc(N / Result.PeriodPx);
  Result.Pitches := NP;

  Result.Ok := (Result.Peak >= 0.30) and (Result.PeriodPx >= 2.5) and
    (Result.Pitches >= WeaveMinPitches) and (Result.Fit >= 0.55);
  if not Result.Ok then
    begin
      if Result.Peak < 0.30 then
        Result.Why := 'no repeat found - not a woven surface, or out of focus'
      else if Result.PeriodPx < 2.5 then
        Result.Why := 'pitch under 2.5 px - the frame is too coarse for this cloth'
      else if Result.Pitches < WeaveMinPitches then
        Result.Why := Format('only %d whole pitches in frame - too few to judge',
          [Result.Pitches])
      else
        Result.Why := Format('strips do not repeat (fit %.2f) - shear, or the ' +
          'warp is not near vertical in this frame', [Result.Fit]);
    end
  else
    Result.Why := Format('warp tilt %.2f deg, pitch %.2f px, %d pitches, fit %.2f',
      [Result.AngleDeg, Result.PeriodPx, Result.Pitches, Result.Fit]);
end;

function WeaveJudge(const M: TArray<Double>; const PeriodPx: Double;
  const ResidMax, DriftMax, RatioMin: Double): TWeaveFault;
var
  N, I, K, Cnt, Half, Win, Lo, Hi, J, NPts, Bad: Integer;
  P, Sum, MedR, Best, Sw: Double;
  D, Trend, Tpl, V: TArray<Double>;
  RawRes, RawDrift, RawAmp, Sorted: TArray<Double>;
  AMn, AMx: Double;
begin
  Result := Default(TWeaveFault);
  Result.Ok := False;
  Result.Found := False;
  N := Length(M);
  P := PeriodPx;
  if (N < 64) or (P < 2.5) then
    begin
      Result.Why := 'cross-section too short or pitch too fine';
      Exit;
    end;
  Cnt := Trunc(N / P);
  if Cnt < WeaveMinPitches then
    begin
      Result.Why := Format('only %d whole pitches', [Cnt]);
      Exit;
    end;

  Win := Max(9, Round(P * 6));
  if Win mod 2 = 0 then
    Inc(Win);
  Half := Win div 2;
  SetLength(D, N);
  SetLength(Trend, N);
  for I := 0 to N - 1 do
    begin
      Lo := Max(0, I - Half);
      Hi := Min(N - 1, I + Half);
      Sum := 0;
      for J := Lo to Hi do
        Sum := Sum + M[J];
      Trend[I] := Sum / (Hi - Lo + 1);
      D[I] := M[I] - Trend[I];
    end;
  Result.Profile := Copy(D);

  NPts := WeaveNPts(P);
  WeaveTemplate(D, N, P, Cnt, NPts, Tpl, Sw);
  Result.Template := Copy(Tpl);
  if Sw < 4E-3 then
    begin
      Result.Why := Format('pitch template swings only %.4f grey levels - ' +
        'too flat to judge', [Sw]);
      Exit;
    end;

  SetLength(RawRes, Cnt);
  SetLength(RawDrift, Cnt);
  SetLength(RawAmp, Cnt);
  SetLength(Result.AtPx, Cnt);
  for K := 0 to Cnt - 1 do
    begin
      WeavePitchVector(D, N, P, K, NPts, V);
      RawRes[K] := WeavePitchDist(V, Tpl) / Sw;
      Sum := 0;
      AMn := V[0];
      AMx := V[0];
      for J := 0 to NPts - 1 do
        begin
          Sum := Sum + (V[J] - Tpl[J]);
          if V[J] < AMn then AMn := V[J];
          if V[J] > AMx then AMx := V[J];
        end;
      RawDrift[K] := (Sum / NPts) / Sw;
      RawAmp[K] := (AMx - AMn) / Sw;
      Result.AtPx[K] := (K + 0.5) * P;
    end;

  Sorted := Copy(RawRes);
  WeaveSortAsc(Sorted);
  MedR := Sorted[Cnt div 2];
  if MedR < 0.02 then
    MedR := 0.02;

  SetLength(Result.Resid, Cnt);
  SetLength(Result.Drift, Cnt);
  SetLength(Result.Amp, Cnt);
  SetLength(Result.Flag, Cnt);
  Bad := 0;
  Best := -1;
  Result.WorstIdx := 0;
  for K := 0 to Cnt - 1 do
    begin
      Result.Resid[K] := RawRes[K];
      Result.Drift[K] := RawDrift[K];
      Result.Amp[K] := RawAmp[K];
      Result.Flag[K] := 0;
      { the end pitches are cut by the frame corner and carry few pixels per
        bin; they are measured but never judged }
      if (K > 0) and (K < Cnt - 1) then
        begin
          if RawAmp[K] <= WeaveAmpMin then
            Result.Flag[K] := 1
          else if Abs(RawDrift[K]) >= DriftMax then
            Result.Flag[K] := 2;
          if Result.Flag[K] <> 0 then
            Inc(Bad);
        end;
      if RawRes[K] > Best then
        begin
          Best := RawRes[K];
          Result.WorstIdx := K;
        end;
    end;

  Result.Count := Bad;
  Result.WorstResid := Result.Resid[Result.WorstIdx];
  Result.WorstDrift := Result.Drift[Result.WorstIdx];
  Result.WorstAtPx := Result.AtPx[Result.WorstIdx];
  Result.Ok := True;
  Result.Found := Bad > 0;
  if Result.Found then
    Result.Why := Format('%d of %d pitches out of family, worst %.0f%% of swing at pitch %d',
      [Bad, Cnt, Result.WorstResid * 100, Result.WorstIdx])
  else
    Result.Why := Format('all %d pitches in family, worst %.0f%% of swing ' +
      '(swing %.4f, typical error %.4f)', [Cnt, Result.WorstResid * 100, Sw, MedR]);
end;

{ Detrended copy: the lighting ramp removed with a window six pitches wide.
  A lamp gradient left in makes one side of the cloth permanently suspect. }
procedure WeaveDetrend(const M: TArray<Double>; const P: Double;
  out D: TArray<Double>);
var
  N, I, J, Win, Half, Lo, Hi: Integer;
  Sum: Double;
begin
  N := Length(M);
  SetLength(D, N);
  if N = 0 then
    Exit;
  Win := Max(9, Round(P * 6));
  if Win mod 2 = 0 then
    Inc(Win);
  Half := Win div 2;
  for I := 0 to N - 1 do
    begin
      Lo := Max(0, I - Half);
      Hi := Min(N - 1, I + Half);
      Sum := 0;
      for J := Lo to Hi do
        Sum := Sum + M[J];
      D[I] := M[I] - Sum / (Hi - Lo + 1);
    end;
end;

{ Weave energy along the cloth: the rms of the detrended section inside a window
  one pitch wide, bin by bin.  Where the weave is intact the window holds a whole
  yarn boundary and the energy is full; where a yarn is missing the window holds
  a flat stretch and the energy collapses to a fifth of that.

  This replaces judging on a pitch grid, and the reason is worth writing down.
  A grid needs the period to a thousandth of a pixel: at a 6 px pitch a
  hundredth of a pixel drifts two pixels over a hundred pitches, every window
  then straddles a yarn boundary and the missing end reads as 70 % of a normal
  swing instead of 30 %, which is why the grid version missed it at six degrees
  while the geometry was already correct.  Sliding by position cannot drift. }
procedure WeaveEnergy(const M: TArray<Double>; const P: Double;
  out E: TArray<Double>; out Base: Double);
var
  N, I, J, W2, Lo, Hi: Integer;
  Sum, VarSum: Double;
  D, Sorted: TArray<Double>;
begin
  SetLength(E, 0);
  Base := 0;
  N := Length(M);
  if (N < 64) or (P < 2.5) then
    Exit;
  WeaveDetrend(M, P, D);
  W2 := Round(P);
  if W2 < 3 then
    W2 := 3;
  SetLength(E, N);
  for I := 0 to N - 1 do
    begin
      Lo := I - W2 div 2;
      Hi := Lo + W2 - 1;
      if Lo < 0 then
        begin
          Lo := 0;
          Hi := Min(N - 1, W2 - 1);
        end;
      if Hi > N - 1 then
        begin
          Hi := N - 1;
          Lo := Max(0, Hi - W2 + 1);
        end;
      { the window mean is removed first: a flat stretch that sits below the
        local average still has an rms, and counting it would read a missing
        end as two thirds of a healthy yarn instead of a fifth }
      Sum := 0;
      for J := Lo to Hi do
        Sum := Sum + D[J];
      Sum := Sum / (Hi - Lo + 1);
      VarSum := 0;
      for J := Lo to Hi do
        VarSum := VarSum + Sqr(D[J] - Sum);
      E[I] := Sqrt(VarSum / (Hi - Lo + 1));
    end;
  Sorted := Copy(E);
  WeaveSortAsc(Sorted);
  Base := Sorted[N div 2];
end;

function WeaveEnergyRatio(const M: TArray<Double>; const P: Double;
  out R: TArray<Double>): Boolean;
var
  E: TArray<Double>;
  Base: Double;
  I: Integer;
begin
  SetLength(R, 0);
  WeaveEnergy(M, P, E, Base);
  Result := Base > 1E-5;
  if not Result then
    Exit;
  SetLength(R, Length(E));
  for I := 0 to High(E) do
    R[I] := E[I] / Base;
end;

{ A broken yarn and a merely thin yarn both read as one low bin. What separates
  them is the neighbourhood: a break sits between two perfectly normal yarns, a
  thin yarn has thin neighbours because the quality of the weft/variation is
  shared. So a bin that is clearly below BOTH neighbours one pitch away counts
  as evidence even when its own energy is only 40-50 % of normal. }
function WeaveSandwich(const Amp: TArray<Double>; const I, PP: Integer): Boolean;
var
  Ref: Double;
begin
  Result := False;
  if (PP < 2) or (I < PP) or (I + PP > High(Amp)) then
    Exit;
  if Amp[I] > WeaveNearMax then
    Exit;
  Ref := Min(Amp[I - PP], Amp[I + PP]);
  if Ref < WeaveNearRefMin then
    Exit;
  Result := Amp[I] < WeaveNearRatio * Ref;
end;
{ Every strip is read on its own, then the strips vote.  A fault runs along the
  warp and is seen by every strip; a wrinkle, a light patch or a shadow is seen
  by one.  The vote is counted in the absolute cross-section coordinate, because
  two strips of a tilted warp that index from their own first bin disagree by
  four pitches - and then the vote is not a vote at all. }
function DetectMissingEnd(const Ras: TMRaster; const MaxSide: Integer;
  const AngleHint: Double; const PitchHint: Double): TWeaveFault;
var
  G, M, MAll, D: TArray<Double>;
  W, H, S, NSeg, YA, YB, RowH, Cnt, Needed, I, K, Gi, Run, Runs: Integer;
  U0, U0All, P, CX, Worst, Wire, RunAmp: Double;
  Geo: TWeaveGeom;
  All: TArray<Double>;
  Vote: TArray<Integer>;
  U0s: TArray<Double>;
  Rs: TArray<TArray<Double>>;
  OkAll: Boolean;
begin
  Result := Default(TWeaveFault);
  Result.Found := False;
  Geo := MeasureWeave(Ras, MaxSide, AngleHint, PitchHint);
  Result.Geom := Geo;
  if not Geo.Ok then
    begin
      Result.Why := Geo.Why;
      Exit;
    end;

  W := WeaveW(Ras, MaxSide);
  H := WeaveH(Ras, MaxSide);
  G := WeaveGray(Ras, MaxSide);
  P := Geo.PeriodPx;
  CX := (W - 1) / 2;

  WeaveSectionCore(G, W, H, Geo.AngleDeg, 0, H, MAll, U0All);
  if Length(MAll) < 64 then
    begin
      Result.Why := 'cross-section too short to judge';
      Exit;
    end;
  Cnt := Length(MAll);
  OkAll := WeaveEnergyRatio(MAll, P, All);
  WeaveDetrend(MAll, P, D);
  Result.Profile := Copy(D);

  { the template and the pitch table are still exported: the pages draw them,
    and a narrow fabric is sometimes better read on the grid }
  SetLength(Result.Amp, Cnt);
  SetLength(Result.AtPx, Cnt);
  SetLength(Result.Flag, Cnt);
  SetLength(Result.Resid, Cnt);
  SetLength(Result.Drift, Cnt);
  for I := 0 to Cnt - 1 do
    begin
      Result.AtPx[I] := U0All + I + CX;
      if OkAll then
        Result.Amp[I] := All[I]
      else
        Result.Amp[I] := 1;
      Result.Resid[I] := 1 - Result.Amp[I];
      Result.Drift[I] := 0;
      Result.Flag[I] := 0;
    end;

  RowH := WeaveStripRowsFor(P, Geo.AngleDeg);
  NSeg := Max(1, Min(8, H div RowH));
  RowH := H div NSeg;
  Needed := Max(2, (NSeg * 2 + 2) div 3);
  if Needed > NSeg then
    Needed := NSeg;

  SetLength(U0s, NSeg);
  SetLength(Rs, NSeg);
  SetLength(Vote, Cnt);
  for I := 0 to Cnt - 1 do
    Vote[I] := 0;

  for S := 0 to NSeg - 1 do
    begin
      YA := S * RowH;
      YB := YA + RowH;
      if S = NSeg - 1 then
        YB := H;
      WeaveSectionCore(G, W, H, Geo.AngleDeg, YA, YB, M, U0);
      U0s[S] := U0;
      if not WeaveEnergyRatio(M, P, Rs[S]) then
        SetLength(Rs[S], 0);
      for I := 0 to Length(Rs[S]) - 1 do
        begin
          Gi := Round(U0 + I - U0All);
          if (Gi < 0) or (Gi >= Cnt) then
            Continue;
          if Rs[S][I] < WeaveAmpMin then
            Inc(Vote[Gi]);
        end;
    end;

  { a run of bins where the vote holds is one defect, not one per pixel }
  Runs := 0;
  Worst := 9;
  Run := 0;
  Wire := 0;
  { Two ways to be sure. The vote is the safe one. The second is decisive
    evidence from the full-width profile: a yarn that keeps under a fifth of the
    normal weave energy is not interlacing at all, and on 18 clean cloths the
    weakest yarn never went below 76 % - so one strip is enough there. Without
    this, the drill at 5.2 px / -6 deg, which drops to 9 %, was let go because
    only two of eight strips reached the same bin. }
  for I := 0 to Cnt - 1 do
    if (I >= Max(2, Round(P))) and (I <= Cnt - 1 - Max(2, Round(P))) and
      ((Vote[I] >= Needed) or (Result.Amp[I] < WeaveStrong) or
       WeaveSandwich(Result.Amp, I, Round(P))) then
      begin
        Inc(Run);
        if Result.Amp[I] < RunAmp then
          RunAmp := Result.Amp[I];
        Result.Flag[I] := 1;
        if Result.Amp[I] < Worst then
          begin
            Worst := Result.Amp[I];
            Wire := Result.AtPx[I];
          end;
      end
    else if Run > 0 then
      begin
        { a yarn is about one pitch wide, so a real defect is several bins.
          One bin is normally thrown away as noise - unless that bin is a
          decisive collapse, which cannot be a stray pixel }
        if (Run >= 2) or (RunAmp < WeaveStrong) then
          Inc(Runs);
        Run := 0;
        RunAmp := 9;
      end;
  if (Run >= 2) or ((Run > 0) and (RunAmp < WeaveStrong)) then
    Inc(Runs);

  { with nothing flagged the report still has to name the weakest yarn, or it
    prints the sentinel instead and the page reads "900 % of normal" }
  if Runs = 0 then
    for I := 1 to Cnt - 2 do
      if Result.Amp[I] < Worst then
        begin
          Worst := Result.Amp[I];
          Wire := Result.AtPx[I];
        end;

  Result.Count := Runs;
  Result.Ok := True;
  Result.Found := Runs > 0;
  Result.WorstIdx := 0;
  Result.WorstAtPx := Wire;
  Result.WorstResid := Worst;
  Result.Votes := Needed;
  Result.Geom.Strips := NSeg;
  WeaveTemplate(D, Cnt, P, Trunc(Cnt / P), WeaveNPts(P), Result.Template,
    Result.Geom.Swing);
  if Result.Found then
    Result.Why := Format('%d missing end(s) called by %d of %d strips, worst at ' +
      '%.0f px with %.0f%% of the weave left', [Runs, Needed, NSeg, Wire,
      Worst * 100])
  else
    Result.Why := Format('all %d pitches hold across %d strips, weakest weave ' +
      '%.0f%% of normal', [Trunc(Cnt / P), NSeg, Worst * 100]);
end;

end.