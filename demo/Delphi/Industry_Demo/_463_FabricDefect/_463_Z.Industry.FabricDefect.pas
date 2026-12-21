unit _463_Z.Industry.FabricDefect;

{------------------------------------------------------------------------------
  _463_Z.Industry.FabricDefect  --  what a cloth defect is, in quantities.

  The trade names around fifty defects (GB/T 17759 lists them by warp, weft,
  severe, dyeing, fibre, form).  Naming them is useless to a machine; what a
  machine needs is the physical quantity each name deviates in.  There are
  eight, and this unit measures exactly those eight on one photograph:

    ffBlotch  spectral   colour and brightness depart from the cloth's own
                         surface              stain, oil, rust, foreign fibre
    ffHole    texture    the weave amplitude collapses
                                              hole, burst yarn, ladder
    ffLine    ridge      a one dimensional ridge the lattice cannot explain
                                              snag, pull, float, crease
    ffBump    normal     shading with a sign, reversing across the defect
                                              dent, emboss, press mark
    ffBand    frequency  the weave pitch changes  thin place, thick place
    ffSpeck   scale      one bump at yarn scale    nep, slub, knot
    ffDrift   colour     very low frequency drift across the width
                                              shade variation, side-centre
    ffSkew    orient     the orientation field bends  skew, bow

  Two gates, and both must pass:

    * an absolute floor, because a defect nobody can see is not a defect.
      The floors are in physical units: 4.5% of local brightness, 7 grey
      levels of ridge contrast, 2.5% of weave pitch, 3 degrees of skew;
    * K robust sigmas above this image's own noise floor.

  K is the only number a user may touch and it means the same thing on
  cotton, denim, knit and non woven: false alarms per frame.

  Units: pixels in, pixels out.  Scale (mm per pixel) is the caller's.
------------------------------------------------------------------------------}

{$IFDEF FPC}
{$MODE DELPHI}
{$ENDIF}

interface

uses
  { Plain unit names only: the System.* and Winapi.* prefixes are Delphi
    spellings FPC does not resolve, and Winapi.Windows made this industry unit
    impossible to build on Linux, macOS or FreeBSD for the sake of one
    millisecond clock.  Timing now comes from Z.Core, which reads the same
    clock on every platform the framework supports. }
  SysUtils, Math, Classes,
  Z.Core, Z.MemoryRaster, _463_Z.Learn.Patch, _463_Z.Learn.Texture, _463_Z.Learn.Par;

type
  TFabFamily = (ffBlotch, ffHole, ffLine, ffBump, ffBand, ffSpeck, ffDrift, ffSkew);

  TFabHit = record
    Family: TFabFamily;
    Cx, Cy: Double;
    X0, Y0, X1, Y1: Integer;
    Area: Integer;
    Score: Single;       { peak over the gate; 1.0 is exactly at the gate }
    Polarity: Integer;   { +1 dark / concave / thin, -1 bright / convex / thick }
    Sub: string;         { the trade name this hit would be filed under }
  end;

  TFabReport = record
    Ok: Boolean;
    Why: string;
    Hits: TArray<TFabHit>;
    PeriodX, PeriodY: Single;
    Noise: array[TFabFamily] of Single;   { robust sigma of the response }
    Gate: array[TFabFamily] of Single;
    Cand: array[TFabFamily] of Integer;   { candidate peaks above the gate }
    ResMax: array[TFabFamily] of Single;  { strongest response in the frame }
    FamMs: array[TFabFamily] of Double;   { where the time went }
    Points4: Integer;
    Ms: Double;
    Trace: TArray<string>;   { only filled when FabTrace is on: why peaks died }
  end;

  { a debugging switch: when True the decisions record one line per rejected
    candidate in TFabReport.Trace.  The demo never turns it on. }

  { everything the eight decisions look at, kept so a caller can also draw it:
    the demo paints these as heat maps, the bench reads them for calibration }
  TFabMeasures = record
    W, H: Integer;
    PeriodX, PeriodY: Single;
    Ebase, Enoise: Single;
    Luma: TPatchPlane;      { grey }
    Shade: TPatchPlane;     { fitted lamp surface }
    Rel: TPatchPlane;       { brightness relative to the fitted lamp }
    Chroma: TPatchPlane;    { local colour departure, per unit brightness }
    Energy: TPatchPlane;    { local weave amplitude }
    Hole: TPatchPlane;      { 0..3, texture collapse times darkness }
    Bump: TPatchPlane;      { signed shading, grey levels }
    Line: TPatchPlane;      { ridge response, grey levels }
    LineNoise: TPatchPlane; { the same response from one direction only }
    Speck: TPatchPlane;     { contrast over local weave amplitude }
    Angle: TPatchPlane;     { dominant orientation, degrees }
    Coherence: TPatchPlane; { how readable that orientation was, 0..1 }
    BandProf: TArray<Single>;   { weave pitch, one value per 20 row strip }
    DriftProf: TArray<Single>;  { brightness, detrended, one per column }
    SkewDeg: Single;            { absolute weft skew, degrees }
  end;

var
  { a debugging switch: when True the decisions record one line per rejected
    candidate in TFabReport.Trace.  The demo never turns it on. }
  FabTrace: Boolean = False;

  { a bench switch: when True FabricMeasure fills FabStageMs with the wall time
    of each stage, in milliseconds, so a profile is measured rather than argued.
    Off by default; one comparison per stage when on, on a 3 s frame. }
  FabProfileOn: Boolean = False;
  FabStageMs: array[0..9] of Double;

  { the clock the stage profile is read with, in microseconds.  GetTimeTick is
    the OS millisecond tick, and on Windows that tick is 15.6 ms: on a 224 x 224
    crop every stage rounds into one bucket and the profile says nothing.  A
    host with a real counter (QueryPerformanceCounter, clock_gettime) points
    this at it before turning FabProfileOn on; left nil, the millisecond tick is
    used and the numbers are only fit for a full frame. }
  FabStageUs: function: Int64 = nil;

  { the skew of a running cloth drifts by hundredths of a degree between
    consecutive bands.  A line driver that already holds the last angle can set
    it here and skip the thirty-slope coarse sweep, which is the single most
    expensive stage of FabricMeasure.  Off by default; FabSkewSeedUsed reports
    whether the narrow search held, so a caller can count its fallbacks. }
  FabSkewSeedOn: Boolean = False;
  FabSkewSeedDeg: Single = 0;
  FabSkewSeedUsed: Boolean = False;

  { the thirty-slope coarse sweep runs on a half-size copy of the luma when this
    is on.  Off by default while the bench compares the two answers; see the
    comment on FabSkewAngle. }
  FabSkewHalf: Boolean = False;

{ The public surface: one measurement pass, one decision pass, one wrapper
  that does both, and the planting helpers the bench and the demo scenes use.
  Everything else in this unit exists to serve those four calls. }
procedure FabricMeasure(const Img: TMRaster; out M: TFabMeasures);var W, H, I, X, Y, K, S1, S2, Ox, Oy, Sx1, Sy1, Sx2, Sy2: Integer;
procedure FabricDecide(const M: TFabMeasures; out R: TFabReport; const K: Single);
procedure FabricAnalyze(const Img: TMRaster; out R: TFabReport; const K: Single);
function FabReportText(const R: TFabReport): string;
function FabFamilyText(const F: TFabFamily): string;
function FabPoints(const H: TFabHit; const FrameWidth: Integer): Integer;
procedure FabPlantBlotch(var Img: TMRaster; const Cx, Cy, Rad: Integer; const Dark, ChromaAmt: Single; const Seed: Integer);
procedure FabPlantHole(var Img: TMRaster; const Cx, Cy, Rad: Integer; const Seed: Integer);
procedure FabPlantLine(var Img: TMRaster; const X1, Y1, X2, Y2: Integer; const Bright: Single);
procedure FabPlantBump(var Img: TMRaster; const Cx, Cy, Rad: Integer; const Depth: Single; const Sign: Integer);
procedure FabPlantBand(var Img: TMRaster; const Y0, BandH: Integer; const Factor: Single);
procedure FabPlantSpeck(var Img: TMRaster; const Cx, Cy, Rad: Integer; const Bright: Single);

implementation

{ the band bodies below reach into the planes through plain pointers }
{$POINTERMATH ON}

const
  Border = 48;
const
  RidgeHalfWidth = 4;
  FloorBlotch = 0.045;
  FloorHole = 0.55;
  FloorLine = 0.030;
  FloorBump = 1.6;
  FloorBand = 0.025;
  FloorSpeck = 2.5;
  FloorDrift = 0.025;
  FloorDriftC = 0.006;
  KG = 4.0;
  SymMax = 0.50;
  MergeGap = 170;
  MinWidth = 60;
  AreaPair = 0.25;
  FloorSkew = 2.0;
  BandRows = 20;
  { the band profile is read through a sliding window: thirty four rows, six
    rows apart, so one yarn pitch is four to eight periods and a twenty six row
    band lands in five consecutive numbers instead of one. }
  BandWin = 34;
  { the plateau reading: a contiguous segment of strips against both flanks }
  SegGate = 9.5;
  SegFloor = 0.010;
  { a point detector's yardstick is the weave period, and a band rewrites that
    period.  inside a band a point answer below twice its own gate is the band's
    own resampling, not a second defect: one shade band scored eleven extra
    times as hole, bump and speck.  twice the gate still goes through - a real
    hole in a loose place is a hole. }
  ArbWeak = 2.0;
  { a row whose pitch departed from the frame's own by five percent has lost the
    yardstick the point operators normalise by, whether or not the band family
    was confident enough to name it.  five percent is the floor the band family
    itself calls a defect. }
  PitchBad = 0.025;
  BandStep = 6;

function ClampB(const V: Single): Byte;
begin
  if V <= 0 then
      Result := 0
  else if V >= 255 then
      Result := 255
  else
      Result := Round(V);
end;

function PeakOf(const P: TPatchPlane): Single;
var
  I: Integer;
begin
  Result := -1E9;
  for I := 0 to High(P.V) do
      if P.V[I] > Result then
          Result := P.V[I];
end;

function RingMean(const S: TPatchPlane; const X0, Y0, X1, Y1, T: Integer): Single;
var
  X, Y, W, H, N: Integer;
  Acc: Single;
begin
  W := S.W;
  H := S.H;
  Acc := 0;
  N := 0;
  for Y := Max(0, Y0 - T) to Min(H - 1, Y1 + T) do
    for X := Max(0, X0 - T) to Min(W - 1, X1 + T) do
      if (X < X0) or (X > X1) or (Y < Y0) or (Y > Y1) then
        begin
          Acc := Acc + S.V[Y * W + X];
          Inc(N);
        end;
  if N = 0 then
      Exit(0);
  Result := Acc / N;
end;

function TouchesBorder(const X0, Y0, X1, Y1, W, H: Integer): Boolean;
begin
  { a defect that runs off the frame cannot be measured, so it is not reported }
  Result := (X0 <= 3) or (Y0 <= 3) or (X1 >= W - 4) or (Y1 >= H - 4);
end;

procedure BlobAround(const S: TPatchPlane; const Px, Py: Integer;
  const Thresh: Single; const MaxRad: Integer;
  out X0, Y0, X1, Y1, Area: Integer);
var
  X, Y, W, H: Integer;
begin
  W := S.W;
  H := S.H;
  X0 := Px;
  X1 := Px;
  Y0 := Py;
  Y1 := Py;
  Area := 0;
  for Y := Max(0, Py - MaxRad) to Min(H - 1, Py + MaxRad) do
    for X := Max(0, Px - MaxRad) to Min(W - 1, Px + MaxRad) do
      if S.V[Y * W + X] >= Thresh then
        begin
          Inc(Area);
          if X < X0 then
              X0 := X;
          if X > X1 then
              X1 := X;
          if Y < Y0 then
              Y0 := Y;
          if Y > Y1 then
              Y1 := Y;
        end;
  if Area = 0 then
    begin
      Area := 1;
      X0 := Px;
      X1 := Px;
      Y0 := Py;
      Y1 := Py;
    end;
end;

procedure AddHit(var R: TFabReport; const H: TFabHit);
var
  N: Integer;
begin
  N := Length(R.Hits);
  SetLength(R.Hits, N + 1);
  R.Hits[N] := H;
end;

type
  PBandDiv = ^TBandDiv;
  TBandDiv = record
    A, B, D: PSingle;
    W: Integer;
    Floor: Single;
  end;

procedure DivBandRows(const Ctx: Pointer; const Band, Lo, Hi: Integer);
var
  S: PBandDiv;
  X, Y, I: Integer;
  D: Single;
begin
  S := Ctx;
  for Y := Lo to Hi - 1 do
    begin
      I := Y * S.W;
      for X := 0 to S.W - 1 do
        begin
          D := S.B[I + X];
          if D < S.Floor then
              D := S.Floor;
          S.D[I + X] := S.A[I + X] / D;
        end;
    end;
end;

function Div0(const A, B: TPatchPlane; const Floor: Single): TPatchPlane;
var
  Band: TBandDiv;
begin
  Result := PatchPlane(A.W, A.H);
  if (A.W = 0) or (A.H = 0) then
      Exit;
  Band.A := @A.V[0];
  Band.B := @B.V[0];
  Band.D := @Result.V[0];
  Band.W := A.W;
  Band.Floor := Floor;
  if ParRunning and (A.W * A.H > 4096) then
      ParRows(A.H, @Band, DivBandRows)
  else
      DivBandRows(@Band, 0, 0, A.H);
end;

procedure ZeroBorder(var P: TPatchPlane; const Margin: Integer);
var
  X, Y, W, H, M: Integer;
begin
  W := P.W;
  H := P.H;
  M := Min(Margin, Min(W, H) div 3);
  for Y := 0 to Min(H - 1, M) do
    for X := 0 to W - 1 do
        P.V[Y * W + X] := 0;
  for Y := Max(0, H - 1 - M) to H - 1 do
    for X := 0 to W - 1 do
        P.V[Y * W + X] := 0;
  for Y := 0 to H - 1 do
    begin
      for X := 0 to Min(W - 1, M) do
          P.V[Y * W + X] := 0;
      for X := Max(0, W - 1 - M) to W - 1 do
          P.V[Y * W + X] := 0;
    end;
end;

function FabFamilyText(const F: TFabFamily): string;
begin
  case F of
    ffBlotch: Result := '污渍/油污/锈渍/异纤';
    ffHole: Result := '破洞/爆线/豁边';
    ffLine: Result := '抽丝/勾丝/跳纱';
    ffBump: Result := '凹痕/凸痕/轧痕';
    ffBand: Result := '稀路/密路/横档';
    ffSpeck: Result := '棉结/粗节/竹节';
    ffDrift: Result := '色差/色条/条花';
    ffSkew: Result := '纬斜/弓弧';
  else
    Result := '未知';
  end;
end;

function FabPoints(const H: TFabHit; const FrameWidth: Integer): Integer;
var
  DiamMm, AreaMm2, LenMm, WMm: Double;
begin
  { GB/T 17759 four point rule, applied to what the hit actually is }
  DiamMm := 2 * Sqrt(H.Area / Pi);
  AreaMm2 := H.Area * Sqr(0.25);
  LenMm := Max(H.X1 - H.X0, H.Y1 - H.Y0) * 0.25;
  WMm := (H.X1 - H.X0) * 0.25;
  case H.Family of
    ffHole:
      Result := 4;
    ffLine:
      if LenMm <= 80 then
          Result := 2
      else if LenMm <= 160 then
          Result := 3
      else
          Result := 4;
    ffBand:
      if WMm >= 0.5 * FrameWidth * 0.25 then
          Result := 4
      else
          Result := 2;
    ffSkew:
      Result := 2;
  else
    if (DiamMm < 5) and (AreaMm2 < 2) then
        Result := 1
    else if AreaMm2 < 10 then
        Result := 2
    else if AreaMm2 < 30 then
        Result := 3
    else
        Result := 4;
  end;
end;

{ --- measurement -------------------------------------------------------- }

function FabPitch(const HP: TPatchPlane; const AlongY: Boolean;
  const MinP, MaxP: Integer): Single;
  { TexPeriod costs thirty-eight shifts of the whole plane, which is 190 ms of a
    800 x 533 measure stage.  Running it on a central 400 x 300 patch would have
    made it cheap, but on denim and on knit that patch moved the estimate - 5 x 7
    became 8 x 11 - and the pitch feeds the speck comb, where one pixel of error
    leaves the lattice uncancelled.  So the exact full-plane estimate stays and
    the cost is paid: a wrong pitch is not a speed problem. }
var
  V: Single;
begin
  Result := TexPeriod(HP, AlongY, MinP, MaxP, V);
end;
// helper functions for absolute skew by row projection
type
  PFabSkewBand = ^TFabSkewBand;
  TFabSkewBand = record
    V: PSingle;
    W, H, Cx: Integer;
    K: Double;
    RowSum: PDouble;      { (Bands) x H, one slice per band }
    RowN: PInteger;
    Cnt: PInteger;        { columns each band contributed }
    Stride: Integer;      { H, the slice length }
  end;

procedure FabSkewBandRows(const Ctx: Pointer; const Band, Lo, Hi: Integer);
var
  S: PFabSkewBand;
  X, Y, Sy: Integer;
  RS: PDouble;
  RN: PInteger;
begin
  S := Ctx;
  RS := S.RowSum + Int64(Band) * S.Stride;
  RN := S.RowN + Int64(Band) * S.Stride;
  for Y := 0 to S.H - 1 do
    begin
      RS[Y] := 0;
      RN[Y] := 0;
    end;
  for X := Lo to Hi - 1 do
    begin
      { the sweep reads every second column, exactly as the serial one did }
      if (X and 1) <> 0 then
          Continue;
      if Abs(X - S.Cx) * Abs(S.K) >= S.H / 2 - 12 then
          Continue;
      Inc(S.Cnt[Band]);
      for Y := 8 to S.H - 9 do
        begin
          Sy := Round(Y + S.K * (X - S.Cx));
          if (Sy < 0) or (Sy > S.H - 1) then
              Continue;
          RS[Sy] := RS[Sy] + S.V[Y * S.W + X];
          RN[Sy] := RN[Sy] + 1;
        end;
    end;
end;

function FabSkewSharp(const P: TPatchPlane; const K: Single): Double;
var
  X, Y, Sy, Cx, Wd, Ht, N, S_, Bands, B: Integer;
  S, Mean, V: Double;
  Band: TFabSkewBand;
  RowSum, RowN: array of Double;
begin
  Result := 0;
  Wd := P.W;
  Ht := P.H;
  if (Wd < 64) or (Ht < 64) then
      Exit;
  Cx := Wd div 2;
  Bands := ParWorkers + 1;
  SetLength(RowSum, Ht);
  SetLength(RowN, Ht);
  Band.V := @P.V[0];
  Band.W := Wd;
  Band.H := Ht;
  Band.Cx := Cx;
  Band.K := K;
  Band.Stride := Ht;
  Band.RowSum := AllocMem(SizeOf(Double) * Ht * Bands);
  Band.RowN := AllocMem(SizeOf(Integer) * Ht * Bands);
  Band.Cnt := AllocMem(SizeOf(Integer) * Bands);
  try
    { the column sweep is the pass; each band projects its own columns and the
      caller adds the bands in order, so the row means are the same numbers up
      to the last bits of a float addition }
    ParRows(Wd, @Band, FabSkewBandRows);
    N := 0;
    for B := 0 to Bands - 1 do
        N := N + Band.Cnt[B];
    for Y := 0 to Ht - 1 do
      begin
        S := 0;
        for B := 0 to Bands - 1 do
            S := S + Band.RowSum[B * Ht + Y];
        RowSum[Y] := S;
        S_ := 0;
        for B := 0 to Bands - 1 do
            S_ := S_ + Band.RowN[B * Ht + Y];
        RowN[Y] := S_;
      end;
  finally
    FreeMem(Band.RowSum);
    FreeMem(Band.RowN);
    FreeMem(Band.Cnt);
  end;
  if N < 32 then
      Exit;
  S := 0;
  Mean := 0;
  for Y := 0 to Ht - 1 do
    if RowN[Y] > 0 then
      begin
        RowSum[Y] := RowSum[Y] / RowN[Y];
        Mean := Mean + RowSum[Y];
        S := S + 1;
      end;
  if S < 64 then
      Exit;
  Mean := Mean / S;
  V := 0;
  for Y := 0 to Ht - 1 do
    if RowN[Y] > 0 then
        V := V + Sqr(RowSum[Y] - Mean);
  Result := V / S;
end;

{ three point smoothing across the slope axis: a single noisy maximum six tenths
  of a degree wide is not a measurement, a weave that lines up does so over a
  band of slopes }
function FabSkewSmooth(const P: TPatchPlane; const K, H: Single): Double;
begin
  Result := (FabSkewSharp(P, K - H) + 2 * FabSkewSharp(P, K) +
    FabSkewSharp(P, K + H)) / 4;
end;
{ the weft angle in degrees: the slope at which the rows line up.  a cloth fed
  crooked tilts every row by the same amount, so this reads the absolute skew
  that a residual-of-median rule cannot see, and it does not care whether warp,
  weft or a twill float is the strongest line.  the score is smoothed across the
  slope axis, and a peak that does not stand clear of the curve's own median is
  not called a measurement: a twill (denim) has no row periodicity at all, and
  reporting four degrees because the curve wobbles is worse than reporting
  nothing. }
{ The skew search sweeps thirty slopes over the whole plane, which is the single
  most expensive thing in the measurement stage: on the 8K band it was 647 ns
  per pixel, a third of everything.  The answer it returns is a global angle,
  and an angle does not need every pixel: this half-size copy (2 x 2 box mean)
  gives the same slope at a quarter of the samples.  It is a measurement of the
  same quantity, not an approximation of the algorithm. }
function HalfPlane(const A: TPatchPlane): TPatchPlane;
var
  X, Y, W, H, W2, H2: Integer;
begin
  W := A.W;
  H := A.H;
  W2 := W div 2;
  H2 := H div 2;
  Result := PatchPlane(Max(1, W2), Max(1, H2));
  if (W2 < 1) or (H2 < 1) then
      Exit;
  for Y := 0 to H2 - 1 do
    for X := 0 to W2 - 1 do
        Result.V[Y * W2 + X] := 0.25 * (
          A.V[(Y * 2) * W + X * 2] + A.V[(Y * 2) * W + X * 2 + 1] +
          A.V[(Y * 2 + 1) * W + X * 2] + A.V[(Y * 2 + 1) * W + X * 2 + 1]);
end;
type
  PFabSweep = ^TFabSweep;
  TFabSweep = record
    V: PSingle;
    W, H, Cx, NK: Integer;
    Ks: PSingle;
    RowSum: PDouble;     { Bands * NK * H }
    RowN: PInteger;
    Cnt: PInteger;       { Bands * NK }
    Stride: Integer;     { NK * H }
  end;

{ one band of the whole slope grid.  The column is read once and scattered into
  every slope that accepts it, which is why this is not simply the old pass
  repeated: the plane is touched once per sweep instead of once per slope. }
procedure FabSweepRows(const Ctx: Pointer; const Band, Lo, Hi: Integer);
var
  S: PFabSweep;
  X, Y, K, J, Sy, Base, NKv, Dx: Integer;
  RS: PDouble;
  RN: PInteger;
  Pv: Single;
  KV: array[0..255] of Integer;
begin
  S := Ctx;
  RS := S.RowSum + Int64(Band) * S.Stride;
  RN := S.RowN + Int64(Band) * S.Stride;
  for K := 0 to S.Stride - 1 do
    begin
      RS[K] := 0;
      RN[K] := 0;
    end;
  for X := Lo to Hi - 1 do
    begin
      if (X and 1) <> 0 then
          Continue;
      Dx := X - S.Cx;
      NKv := 0;
      for K := 0 to S.NK - 1 do
        if Abs(Dx) * Abs(S.Ks[K]) < S.H / 2 - 12 then
          begin
            KV[NKv] := K;
            Inc(NKv);
            Inc(S.Cnt[Band * S.NK + K]);
          end;
      if NKv = 0 then
          Continue;
      for Y := 8 to S.H - 9 do
        begin
          Pv := S.V[Y * S.W + X];
          for J := 0 to NKv - 1 do
            begin
              K := KV[J];
              Sy := Round(Y + S.Ks[K] * Dx);
              if (Sy < 0) or (Sy > S.H - 1) then
                  Continue;
              Base := K * S.H + Sy;
              RS[Base] := RS[Base] + Pv;
              RN[Base] := RN[Base] + 1;
            end;
        end;
    end;
end;

{ the score of every slope in one sweep: 3 x NK entries, the smoothed triple of
  each requested slope, so the caller can do its own three point smoothing }
function SkewSweepScores(const P: TPatchPlane; const Ks: TArray<Single>;
  const HalfH: Single): TArray<Double>;
var
  NK, NAll, Bands, I, K, B, Y, N, Cx: Integer;
  Slopes: TArray<Single>;
  Band: TFabSweep;
  SumRow, SumN: array of Double;
  S_, Mean: Double;
  NB, Nr: Integer;
begin
  NK := Length(Ks);
  NAll := NK * 3;
  SetLength(Result, NAll);
  if (NK = 0) or (P.W < 64) or (P.H < 64) then
      Exit;
  Cx := P.W div 2;
  SetLength(Slopes, NAll);
  for I := 0 to NK - 1 do
    begin
      Slopes[I * 3] := Ks[I] - HalfH;
      Slopes[I * 3 + 1] := Ks[I];
      Slopes[I * 3 + 2] := Ks[I] + HalfH;
    end;
  Bands := ParWorkers + 1;
  Band.V := @P.V[0];
  Band.W := P.W;
  Band.H := P.H;
  Band.Cx := Cx;
  Band.NK := NAll;
  Band.Ks := @Slopes[0];
  Band.Stride := NAll * P.H;
  NB := Bands * Band.Stride;
  Band.RowSum := AllocMem(SizeOf(Double) * NB);
  Band.RowN := AllocMem(SizeOf(Integer) * NB);
  Band.Cnt := AllocMem(SizeOf(Integer) * Bands * NAll);
  try
    ParRows(P.W, @Band, FabSweepRows);
    SetLength(SumRow, P.H);
    SetLength(SumN, P.H);
    for K := 0 to NAll - 1 do
      begin
        N := 0;
        for B := 0 to Bands - 1 do
            N := N + Band.Cnt[B * NAll + K];
        if N < 32 then
            Continue;
        for Y := 0 to P.H - 1 do
          begin
            S_ := 0;
            NB := 0;
            for B := 0 to Bands - 1 do
              begin
                S_ := S_ + Band.RowSum[B * Band.Stride + K * P.H + Y];
                NB := NB + Band.RowN[B * Band.Stride + K * P.H + Y];
              end;
            SumRow[Y] := S_;
            SumN[Y] := NB;
          end;
        S_ := 0;
        Mean := 0;
        Nr := 0;
        for Y := 0 to P.H - 1 do
          if SumN[Y] > 0 then
            begin
              SumRow[Y] := SumRow[Y] / SumN[Y];
              Mean := Mean + SumRow[Y];
              Inc(Nr);
            end;
        if Nr < 64 then
            Continue;
        Mean := Mean / Nr;
        S_ := 0;
        for Y := 0 to P.H - 1 do
          if SumN[Y] > 0 then
              S_ := S_ + Sqr(SumRow[Y] - Mean);
        Result[K] := S_ / Nr;
      end;
  finally
    FreeMem(Band.RowSum);
    FreeMem(Band.RowN);
    FreeMem(Band.Cnt);
  end;
end;

function FabSkewAngleEx(const PF, PH: TPatchPlane): Single;
const
  CoarseLo = -0.12;
  CoarseHi = 0.12;
  CoarseStep = 0.012;
  SmoothH = 0.008;
  MinProm = 1.35;
var
  K, BestK, BestV, V, PrevV, NextV, Den, D, MedV, Prom: Double;
  Ks, Vs, Tmp: array of Double;
  CoarseK, FineK: array of Single;
  CoarseV, FineV: TArray<Double>;
  N, I, J, BestI, NK, NF: Integer;
  Lo, Hi, St: Double;
begin
  Result := 0;
  SetLength(Ks, 256);
  SetLength(Vs, 256);
  SetLength(Tmp, 256);
  N := 0;
  BestV := -1;
  BestK := 0;
  BestI := 0;

  { the sweep is the expensive half of this judge and it used to be ninety
    separate passes over the plane - sixty three for the coarse grid, each of
    them three smoothed samples, and twenty seven for the fine.  The slopes are
    known up front, so all of them are accumulated in one banded pass: the pixel
    is read once and scattered to every slope that wants it, and the workers
    cross one barrier per sweep instead of one per pass.  One slope's row sums
    are still added in column order and then band order, so a score moves in
    its last bits only. }
  SetLength(CoarseK, 128);
  NK := 0;
  K := CoarseLo;
  while (K <= CoarseHi + 1E-9) and (NK < 32) do
    begin
      CoarseK[NK] := K;
      Inc(NK);
      K := K + CoarseStep;
    end;
  SetLength(CoarseK, NK);
  CoarseV := SkewSweepScores(PH, CoarseK, SmoothH);
  for I := 0 to NK - 1 do
    begin
      V := (CoarseV[I * 3] + 2 * CoarseV[I * 3 + 1] + CoarseV[I * 3 + 2]) / 4;
      if (N < Length(Ks)) and (V > 0) then
        begin
          Ks[N] := CoarseK[I];
          Vs[N] := V;
          if V > BestV then
            begin
              BestV := V;
              BestI := N;
              BestK := CoarseK[I];
            end;
          Inc(N);
        end;
    end;
  if BestV <= 0 then
      Exit;
  { how high is the peak above the ordinary level of this curve }
  for I := 0 to N - 1 do
      Tmp[I] := Vs[I];
  for I := 0 to N - 2 do
      for J := I + 1 to N - 1 do
          if Tmp[J] < Tmp[I] then
              begin
                D := Tmp[I];
                Tmp[I] := Tmp[J];
                Tmp[J] := D;
              end;
  MedV := Tmp[N div 2];
  if MedV <= 0 then
      MedV := 1E-6;
  { fine pass around the coarse peak }
  N := 0;
  BestV := -1;
  BestI := 0;
  St := CoarseStep / 4;
  Lo := BestK - CoarseStep;
  Hi := BestK + CoarseStep;
  SetLength(FineK, 64);
  NF := 0;
  K := Lo;
  while (K <= Hi + 1E-9) and (NF < 16) do
    begin
      FineK[NF] := K;
      Inc(NF);
      K := K + St;
    end;
  SetLength(FineK, NF);
  FineV := SkewSweepScores(PF, FineK, SmoothH / 2);
  for I := 0 to NF - 1 do
    begin
      V := (FineV[I * 3] + 2 * FineV[I * 3 + 1] + FineV[I * 3 + 2]) / 4;
      if N < Length(Ks) then
        begin
          Ks[N] := FineK[I];
          Vs[N] := V;
          if V > BestV then
            begin
              BestV := V;
              BestI := N;
              BestK := FineK[I];
            end;
          Inc(N);
        end;
    end;
  if (BestI > 0) and (BestI < N - 1) then
    begin
      PrevV := Vs[BestI - 1];
      NextV := Vs[BestI + 1];
      Den := PrevV - 2 * BestV + NextV;
      if Abs(Den) > 1E-9 then
        begin
          D := 0.5 * (PrevV - NextV) / Den;
          if Abs(D) <= 1 then
              BestK := Ks[BestI] + D * St;
        end;
    end;
  Prom := BestV / MedV;
  if Prom < MinProm then
      Exit;
  { the projection slope carries the opposite sign to the shear a stenter
    applies, so flip it here once and for all }
  Result := -ArcTan(BestK) * 180 / Pi;
end;

{ the same search when only one plane is on offer }
function FabSkewAngle(const P: TPatchPlane): Single;
begin
  { HalfPlane was written for this and then never wired in: FabSkewAngleEx takes
    a coarse plane and a fine plane, and the one-plane call passed the same
    plane twice, so the thirty-slope sweep ran at full resolution all along.  On
    a 224 x 224 crop that sweep is a third of the whole measurement, and what it
    returns is a single global angle - an angle does not need every pixel.  With
    FabSkewHalf on, the coarse sweep reads a 2 x 2 box mean of the plane, a
    quarter of the samples for the same slope. }
  if FabSkewHalf and (P.W >= 128) and (P.H >= 128) then
      Result := FabSkewAngleEx(P, HalfPlane(P))
  else
      Result := FabSkewAngleEx(P, P);
end;
{ The narrow version of the same measurement: the coarse sweep exists only to
  locate the neighbourhood of the peak, and on a running line the previous band
  has already said where that is.  Same samples, same smoothing, same parabolic
  refine, one ninth of the passes.

  MEASURED, NOT ADOPTED.  On three consecutive bands of the same cloth the
  narrow search disagreed with the full sweep every time it held: on a flat
  cloth whose skew the full sweep calls unmeasurable it invented 0.41 and -0.20
  degrees, and on cloth fed at 1.5 degrees (full sweep: -1.017 on all three
  bands) it returned -1.214 and -0.762.  The reason is that the coarse pass is
  not just a locator: its wider smoothing decides WHICH local maximum wins, and
  a narrow window with the fine smoothing picks a different ripple of equal
  height.  It saved 7% of a band's measurement when it held, and cost more than
  that when it fell back.  The price of this judge is its own coarse sweep; it
  cannot be shaved without changing the answer. }
function FabSkewAngleNear(const P: TPatchPlane; const SeedDeg, WinDeg: Single;
  out Deg: Single): Boolean;
const
  FineStep = 0.003;      { radians of projection slope, the fine grid }
  SmoothH = 0.008;
  MinProm = 1.35;        { the same bar the full sweep uses }
var
  K, K0, Kw, BestK, BestV, V, PrevV, NextV, Den, D, MedV, Prom: Double;
  Ks, Vs, Tmp: array of Double;
  N, I, J, BestI: Integer;
begin
  Result := False;
  Deg := 0;
  if (P.W < 64) or (P.H < 64) then
      Exit;
  { the projection slope carries the opposite sign to the angle, the same flip
    FabSkewAngle applies to its own answer }
  K0 := -Tan(SeedDeg * Pi / 180);
  Kw := Tan(WinDeg * Pi / 180);
  if Kw < FineStep then
      Kw := FineStep;
  SetLength(Ks, 64);
  SetLength(Vs, 64);
  SetLength(Tmp, 64);
  N := 0;
  BestV := -1;
  BestK := K0;
  BestI := 0;
  K := K0 - Kw;
  while (K <= K0 + Kw + 1E-9) and (N < 64) do
    begin
      V := FabSkewSmooth(P, K, SmoothH / 2);
      if V > 0 then
        begin
          Ks[N] := K;
          Vs[N] := V;
          if V > BestV then
            begin
              BestV := V;
              BestI := N;
              BestK := K;
            end;
          Inc(N);
        end;
      K := K + FineStep;
    end;
  if (N < 5) or (BestV <= 0) then
      Exit;
  if (BestI = 0) or (BestI = N - 1) then
      Exit;
  PrevV := Vs[BestI - 1];
  NextV := Vs[BestI + 1];
  Den := PrevV - 2 * BestV + NextV;
  if Abs(Den) > 1E-9 then
    begin
      D := 0.5 * (PrevV - NextV) / Den;
      if Abs(D) <= 1 then
          BestK := Ks[BestI] + D * FineStep;
    end;
  for I := 0 to N - 1 do
      Tmp[I] := Vs[I];
  for I := 0 to N - 2 do
    for J := I + 1 to N - 1 do
        if Tmp[J] < Tmp[I] then
          begin
            D := Tmp[I];
            Tmp[I] := Tmp[J];
            Tmp[J] := D;
          end;
  MedV := Tmp[N div 2];
  if MedV <= 0 then
      MedV := 1E-6;
  Prom := BestV / MedV;
  if Prom < MinProm then
      Exit;
  Deg := -ArcTan(BestK) * 180 / Pi;
  Result := True;
end;
procedure FabricMeasure(const Img: TMRaster; out M: TFabMeasures);var W, H, I, X, Y, K, S1, S2, Ox, Oy, Sx1, Sy1, Sx2, Sy2: Integer;
  L, CR, CG, CB, C1, C2, HP, HPa, Den, E, ERef: TPatchPlane;
  E3, E15, Ratio, RRef: TPatchPlane;
  P, L0: TPatchPlane;
  Kbase, Mask, V, Core, Side, U0, F, Sharp: Single;
  Ux, Uy, Ex, Ey, Pax: Single;
  OxT, OyT: array[-3..3] of Integer;
  R0, G0, B0: Single;
  Rng, Rng2: Integer;
  PT0: UInt64;
  PT0U: Int64;
const
  { eight directions along the fibre, twenty two and a half degrees apart }
  LineDx: array[0..7] of Single = (1.000, 0.924, 0.707, 0.383, 0.000, -0.383, -0.707, -0.924);
  LineDy: array[0..7] of Single = (0.000, 0.383, 0.707, 0.924, 1.000, 0.924, 0.707, 0.383);
  procedure Tick(const Idx: Integer);
  var
    T: UInt64;
    U: Int64;
  begin
    if not FabProfileOn then
        Exit;
    if Assigned(FabStageUs) then
      begin
        U := FabStageUs();
        FabStageMs[Idx] := FabStageMs[Idx] + (U - PT0U) / 1000;
        PT0U := U;
      end
    else
      begin
        T := GetTimeTick;
        FabStageMs[Idx] := FabStageMs[Idx] + (T - PT0);
        PT0 := T;
      end;
  end;

begin
  for K := 0 to 9 do
      FabStageMs[K] := 0;
  PT0 := GetTimeTick;
  PT0U := 0;
  if Assigned(FabStageUs) then
      PT0U := FabStageUs();
  W := Img.Width;
  H := Img.Height;
  M.W := W;
  M.H := H;
  M.PeriodX := 0;
  M.PeriodY := 0;
  M.Ebase := 0;
  M.Enoise := 0;
  if (W < 64) or (H < 64) then
      Exit;

  { one pass over the raster, not four.  PatchLuma and the three channel
    extractors each walk the whole image through the pixel getters, and on an
    800 x 533 frame that walk is a fifth of the measure stage on its own. }
  L := PatchPlane(W, H);
  CR := PatchPlane(W, H);
  CG := PatchPlane(W, H);
  CB := PatchPlane(W, H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        R0 := Img.PixelRed[X, Y];
        G0 := Img.PixelGreen[X, Y];
        B0 := Img.PixelBlue[X, Y];
        L.V[Y * W + X] := 0.299 * R0 + 0.587 * G0 + 0.114 * B0;
        CR.V[Y * W + X] := R0;
        CG.V[Y * W + X] := G0;
        CB.V[Y * W + X] := B0;
      end;

  Tick(0);

  { The cloth is its own reference, and that reference is taken from a *ring*
    around each point instead of a disc that contains the point.  A defect can
    therefore never contaminate its own reference - which is what a box mean
    always lets it do: a stain of radius 26 under a mean of radius 60 reads as
    a third of its true depth, and gets missed.  A ring also swallows a lamp
    fall-off, a lens vignette, a fold or a shadow cast on the cloth, so nothing
    about the illumination has to be modelled.  This is why the same constants
    work on a light box and on a phone photograph. }
  { Two ways of cleaning the grain were tried on the bench and both fail for the
    same reason, worth writing down so nobody tries a third.  A 3 x 3 median on
    the luma before measuring: at this magnification a yarn is one pixel and a
    pitch is five, so a median of three ternaries takes the weave itself out and
    the false alarms go from 18 to 46.  A local contrast equaliser (the CLAHE
    route, CVTOOL.Clahe in Z.MemoryRaster) cannot help either: the misses on dark
    denim are a signal to noise limit, not a contrast limit, and dividing by the
    local spread amplifies the grain exactly as much as the defect.  Grain is
    handled where it belongs, in the gate: every family divides by the spread of
    its own response, which is measured on the cloth in front of it. }  Den := TexRingRef(L, 48);
  M.Shade := Den;
  M.Luma := L;
  M.Rel := TexSub(Div0(L, Den, 10), TexLike(L, 1));

  Tick(1);
  C1 := TexSub(CR, CG);
  C2 := TexSub(CB, CG);
  C1 := TexSmooth(TexSub(C1, TexRingRef(C1, 48)), 3);
  C2 := TexSmooth(TexSub(C2, TexRingRef(C2, 48)), 3);
  M.Chroma := Div0(TexAdd(TexAbs(C1), TexAbs(C2)), Den, 24);

  Tick(2);
  HP := TexHighPass(L, 2);
  M.PeriodX := FabPitch(HP, False, 3, 40);
  M.PeriodY := FabPitch(HP, True, 3, 40);
  { the weave energy is a *contrast*, so it is divided by the cloth's own
    brightness: a strip of cloth lying in a shadow has less absolute texture
    and must not be reported as a hole.  This is the difference between "the
    weave is gone" and "there was less light there". }
  HPa := TexLike(HP, 0);
  for I := 0 to W * H - 1 do
    begin
      V := Den.V[I];
      if V < 24 then
          V := 24;
      HPa.V[I] := Abs(HP.V[I]) / V;
    end;
  E := TexSmooth(HPa, 8);
  M.Energy := E;
  M.Ebase := Max(0.0005, TexMedian(E));
  Tick(3);

  { 1 the weave amplitude collapses and the place went darker: a hole.
    The reference is the weave energy of the ring around the point, so the hole
    cannot fill in its own reference.  A low percentile of the energy is *not*
    noise - on a woven surface the tenth percentile is still ordinary texture -
    and subtracting it was why holes used to score 0.28 on a hole. }
  M.Hole := PatchPlane(W, H);
  ERef := TexRingRef(E, 64);
  { What separates a hole from a shadow was eventually not darkness.  Energy
    alone is blind to the difference: a hole ends the weave, and so does a deep
    crease, so the old form multiplied the collapse by (1 + 2 * darkness) and on
    dark denim - where creases sit at relative luma -0.5 all day - every fold
    read as a hole and the blotch family threw away its own stains for being
    "in a hole".  What a hole does that a crease does not is end the weave
    *sharply*: a 3 px window over it is empty, while a 15 px window still holds
    cloth around it; a crease dims both windows by the same factor and their
    ratio does not move.  So the second factor is how far the 3/15 window ratio
    falls below the ring's own ratio.  Darkness is no longer a term here. }
  E3 := TexSmooth(HPa, 3);
  E15 := TexSmooth(HPa, 15);
  Ratio := PatchPlane(W, H);
  for I := 0 to W * H - 1 do
    begin
      V := E15.V[I];
      if V < 0.002 then
          V := 0.002;
      Ratio.V[I] := E3.V[I] / V;
    end;
  RRef := TexRingRef(Ratio, 64);
  for I := 0 to W * H - 1 do
    begin
      Kbase := ERef.V[I];
      if Kbase < 0.004 then
          Kbase := 0.004;
      Mask := 1 - E.V[I] / Kbase;
      if Mask < 0 then
          Mask := 0;
      if Mask > 1.2 then
          Mask := 1.2;
      Sharp := 1 - Ratio.V[I] / Max(0.002, RRef.V[I]);
      if Sharp < 0 then
          Sharp := 0;
      if Sharp > 1 then
          Sharp := 1;
      V := Mask * (0.45 + 1.35 * Sharp);
      if V > 1.2 then
          V := 1.2;
      M.Hole.V[I] := V;
    end;

  Tick(4);

  { 2 signed shading at the scale of a dent }
  M.Bump := TexSub(TexSmooth(L, 8), TexSmooth(L, 64));

  Tick(5);

  { 3 a thread: a one pixel chord along the fibre, minus the band on both sides.
    The old kernel was a narrow high pass ridge, and it could not see what the
    bench plants: a saturated four pixel band has no high frequency content in
    its middle, so the only response sat on its two edges, one bright and one
    dark, and the thread test - which asks whether the value stays high along a
    run - found an edge pair and rejected it every time.  A thread is not a high
    frequency feature; it is a *level* that stands out from the cloth for tens of
    pixels, and that level is exactly what Rel already is, brightness against the
    ring around it.  A one pixel chord lies inside a hairline and inside a six
    pixel band alike, so one width covers both, and the sides five to nine pixels
    out land on ordinary cloth. }
  P := M.Rel;
  M.Line := PatchPlane(W, H);
  L0 := PatchPlane(W, H);
  for I := 0 to W * H - 1 do
    begin
      M.Line.V[I] := 0;
      L0.V[I] := 0;
    end;
  { eight directions, a chord of seven pixels along the fibre, a band at one and
    two pitches on each side.  The chord used to be sixteen pixels and that was
    longer than the thing being measured: a thread a pixel and a half wide,
    running at fifteen degrees to the direction the kernel tried, walks off the
    chord after four pixels, so the average came back as cloth and the planted
    snag scored zero.  Four axes were still not enough: the demonstration frame
    plants its snag at twenty five degrees, halfway between the diagonal and the
    weft, and a kernel that can only look along four directions saw that thread
    as a row of separate bumps - the thread family reported nothing at all and
    the knot family counted its rim eighteen times.  Twenty two and a half
    degrees halves that blind spot, and any thread now lies within eleven
    degrees of some kernel. }
  for X := 0 to 7 do
    begin
      Ux := LineDx[X];
      Uy := LineDy[X];
      { across the fibre }
      Ex := -Uy;
      Ey := Ux;
      { the side samples sit at whole weave pitches across the thread, not at
        four to eight pixels.  A plain weave has a ridge every five pixels, so a
        band at four, six and eight lands on ridges and troughs in a pattern that
        changes with the phase of the frame - the operator then reports the weave
        itself, its own spread reached 0.065 and the gate rose above the strong-
        est response in the frame.  At one and two pitches the cloth beside the
        thread is the same phase as the cloth under it and cancels to nothing,
        which is the same lattice argument the rest of the library is built on.
        The pitch is asked to the lattice, not to the axis: a ridge every five
        pixels one way and seven the other is 5.8 apart along the diagonal, and
        taking the larger of the two put the band between phases on canvas. }
      Pax := 1 / Sqrt(Sqr(Ex / Max(3, M.PeriodX)) + Sqr(Ey / Max(3, M.PeriodY)));
      S1 := Max(3, Round(Pax));
      S2 := Max(S1 + 3, Round(2 * Pax));
      if S2 > Border - 4 then
          S2 := Border - 4;
      if S1 > S2 - 3 then
          S1 := S2 - 3;
      Sx1 := Round(S1 * Ex);
      Sy1 := Round(S1 * Ey);
      Sx2 := Round(S2 * Ex);
      Sy2 := Round(S2 * Ey);
      { the chord offsets are rounded once per direction, not per pixel: eight
        directions of seven samples is fifty six roundings per pixel otherwise }
      for K := -3 to 3 do
        begin
          OxT[K] := Round(K * Ux);
          OyT[K] := Round(K * Uy);
        end;
      for Y := Border to H - 1 - Border do
        for I := Border to W - 1 - Border do
          begin
            Core := 0;
            for K := -3 to 3 do
                Core := Core + P.V[(Y + OyT[K]) * W + I + OxT[K]];
            Core := Core / 7;
            Side := (P.V[(Y + Sy1) * W + I + Sx1] +
              P.V[(Y - Sy1) * W + I - Sx1] +
              P.V[(Y + Sy2) * W + I + Sx2] +
              P.V[(Y - Sy2) * W + I - Sx2]) / 4;
            V := Core - Side;
            if X = 0 then
                L0.V[Y * W + I] := V;
            if Abs(V) > Abs(M.Line.V[Y * W + I]) then
                M.Line.V[Y * W + I] := V;
          end;
    end;
  M.Line := TexSmooth(M.Line, 1);
  M.LineNoise := TexSmooth(L0, 1);

  { a nep is a bump about one yarn diameter across, and the question is not how
    bright it is in absolute terms - indigo denim is dark - but how much it
    stands above the weave it sits in.  So the response is the local high pass
    divided by its own twelve pixel mean: on plain cotton that mean is the
    weave, on canvas it is the same yarn bumps everywhere, and the ratio is
    near one on both.  A knot is several times that, and the gate is absolute
    because the ratio is dimensionless - the same 2.0 works on all five cloths. }
  Rng := Max(12, Round(1.8 * Max(M.PeriodX, M.PeriodY)));
  { The textbook answer is to subtract the lattice instead of filtering around it:
    fold the frame onto one cell of PX by PY, average every pixel that lands on
    the same phase, and that average *is* the cloth - a yarn crossing included -
    so subtracting it phase aligned should leave a knot alone and nothing else.
    It was built, and on this bench it fails for the same reason the comb filter
    failed, now measurable: a fold is rigid, while cloth is not.  Hand woven
    canvas varies a pixel either side of its pitch from one pick to the next, so
    the template smears by half a period over the frame; twill shifts a pixel per
    row, which no axis-aligned fold can represent.  Denim went from 0 false
    alarms to 16, canvas stayed at 17, only linen improved.  The one dimensional
    version of this idea works and is in Z.Industry.WeaveGeom, because a warp
    cross section averaged over a short strip is rigid where a whole frame is not.
    So the ratio below stays: it asks a local question and does not need the
    cloth to be a perfect lattice. }
  M.Speck := Div0(TexAbs(HP), TexSmooth(TexAbs(HP), Rng), 1.5);
  M.Speck := TexSmooth(M.Speck, 1);
  { A knot is one sided and a yarn crossing is relief, so the share of the local
    contrast that keeps one sign looked like the right veto.  Measured on canvas
    at 0.25 mm per pixel it is not: real neps score 0.005 to 0.037 and yarn
    crossings 0.002 to 0.019 - the two overlap, because at this sampling the
    high pass never sees the body of the knot, only its rim, and a rim is two
    sided whatever the blob behind it is.  The plane was removed rather than
    left switched off; the sampling limit it ran into is reported on the bench
    page instead of being papered over. }

  Tick(6);

  { 5 the weave pitch, strip by strip }
  if (M.PeriodY >= 4) and (M.PeriodY <= 30) then
      TexPeriodProfile(HP, BandWin, Max(3, Round(M.PeriodY * 0.6)),
        Round(M.PeriodY * 1.6) + 1, M.BandProf, BandStep)
  else
      SetLength(M.BandProf, 0);

  Tick(7);

  { 6 brightness across the width }
  M.DriftProf := TexDetrend1D(TexColumnMean(TexSmooth(M.Rel, 45)));

  { 7 orientation of the weave }
  TexStructure(L, 4, 12, M.Angle, M.Coherence);

  { 8 absolute skew: the slope at which the rows line up.  measured once here so
    the K sweep on the demo page does not pay for it seven times. }
  FabSkewSeedUsed := False;
  if FabSkewSeedOn then
    begin
      FabSkewSeedUsed := FabSkewAngleNear(M.Luma, FabSkewSeedDeg, 0.8, M.SkewDeg);
      if not FabSkewSeedUsed then
          M.SkewDeg := FabSkewAngle(M.Luma);
    end
  else
      M.SkewDeg := FabSkewAngle(M.Luma);
  Tick(8);
end;

{ --- decisions ---------------------------------------------------------- }

function RidgeRun(const M: TFabMeasures; const X, Y: Integer; const PeakV, Frac: Single;
  const MaxSteps: Integer; out X0, Y0, X1, Y1: Integer): Integer;
  { Follow the ridge through a start point in both directions and return the
    longest run found, with its end points.  Twelve directions are tried,
    because the direction a thread runs in has nothing to do with the direction
    the weave lattice runs in - reading the weave orientation out of the
    structure tensor and walking along that left the thread after two pixels.
    A thread runs for tens of pixels, a bump of noise stops after a few, and
    that is a difference no bounding box can see. }
const
  NDIR = 12;
var
  D, Best, Len1, Len2: Integer;
  Ang, Dx, Dy, Lim: Single;
  BX0, BY0, BX1, BY1: Integer;

  function WalkAt(const AX, AY: Single; out EX, EY: Integer): Integer;
  var
    K, PX, PY: Integer;
    FX, FY, V: Single;
  begin
    Result := 0;
    EX := X;
    EY := Y;
    FX := X;
    FY := Y;
    for K := 1 to MaxSteps do
      begin
        FX := FX + AX;
        FY := FY + AY;
        PX := Round(FX);
        PY := Round(FY);
        if (PX < Border) or (PY < Border) or
          (PX >= M.W - Border) or (PY >= M.H - Border) then
            Break;
        V := 0;
        if Abs(M.Line.V[PY * M.W + PX]) > Abs(V) then
            V := M.Line.V[PY * M.W + PX];
        if Abs(M.Line.V[PY * M.W + PX - 1]) > Abs(V) then
            V := M.Line.V[PY * M.W + PX - 1];
        if Abs(M.Line.V[PY * M.W + PX + 1]) > Abs(V) then
            V := M.Line.V[PY * M.W + PX + 1];
        if Abs(V) < Lim then
            Break;
        Result := K;
        EX := PX;
        EY := PY;
      end;
  end;

begin
  X0 := X;
  Y0 := Y;
  X1 := X;
  Y1 := Y;
  Result := 0;
  if (X < 1) or (Y < 1) or (X > M.W - 2) or (Y > M.H - 2) then
      Exit;
  Lim := Frac * Abs(PeakV);
  Best := 0;
  for D := 0 to NDIR - 1 do
    begin
      Ang := D * Pi / NDIR;
      Dx := Cos(Ang);
      Dy := Sin(Ang);
      Len1 := WalkAt(Dx, Dy, BX1, BY1);
      Len2 := WalkAt(-Dx, -Dy, BX0, BY0);
      if Len1 + Len2 > Best then
        begin
          Best := Len1 + Len2;
          X0 := BX0;
          Y0 := BY0;
          X1 := BX1;
          Y1 := BY1;
        end;
    end;
  Result := Best;
end;

{ --- decisions ---------------------------------------------------------- }

function ThreadFit(const M: TFabMeasures; const X, Y: Integer; const PeakV: Single;
  out RunLen, EX0, EY0, EX1, EY1: Integer): Single;
  { Is this ridge a *thread*?  A thread is a straight run of high ridge value with
    ordinary cloth on both flanks, so the test is a matched filter: average the
    ridge along a sixteen pixel chord in each of twelve directions, and subtract
    the mean of a four to ten pixel band on each side of that chord.

    The side was two single pixels five pixels out, and that is why a six pixel
    wide pulled thread never passed: at five pixels out the probe was still on
    the thread, so core minus side was zero and the thread scored below the gate
    while ten scratches of noise were offered instead.  On a plain weave the
    band lands on the next yarn ridge in either direction and the difference
    goes to zero, which is exactly what keeps the lattice out. }
const
  NDIR = 12;
  SPAN = 16;
  OFF0 = 4;
  OFF1 = 10;
var
  D, K, SX, SY, N, PX, PY, Steps: Integer;
  Ang, CX, CY, Core, Side, Resp, Best, Lim: Single;
  BX0, BY0, BX1, BY1: Integer;

  function Mag(const PX_, PY_: Integer): Single;
  begin
    if (PX_ < 0) or (PY_ < 0) or (PX_ >= M.W) or (PY_ >= M.H) then
        Result := 0
    else
        Result := Abs(M.Line.V[PY_ * M.W + PX_]);
  end;

begin
  Result := 0;
  RunLen := 0;
  EX0 := X;
  EY0 := Y;
  EX1 := X;
  EY1 := Y;
  Best := 0;
  Lim := 0;
  for D := 0 to NDIR - 1 do
    begin
      Ang := D * Pi / NDIR;
      CX := Cos(Ang);
      CY := Sin(Ang);
      Core := 0;
      { one pixel steps: the chord used to sample every four pixels, and a thread
        a pixel and a half wide at twenty five degrees only lands on two of the
        five samples, so its core came out at cloth level and the search walked
        away from it.  At one pixel every step of the staircase is caught. }
      for K := -6 to 6 do
          Core := Core + Mag(X + Round(K * CX), Y + Round(K * CY));
      Core := Core / 13;
      if Core <= Best then
          Continue;
      Side := 0;
      N := 0;
      for K := OFF0 to OFF1 do
        begin
          Side := Side + Mag(X + Round(K * -CY), Y + Round(K * CX));
          Side := Side + Mag(X + Round(-K * -CY), Y + Round(-K * CX));
          Inc(N, 2);
        end;
      if N > 0 then
          Side := Side / N;
      Resp := Core - Side;
      if Resp > Best then
        begin
          Best := Resp;
          Lim := 0.32 * Core;
          { walk the chord out to its ends so the box is the thread, not a blob }
          BX0 := X;
          BY0 := Y;
          BX1 := X;
          BY1 := Y;
          for K := -1 to 1 do
            if K <> 0 then
              begin
                Steps := 0;
                SX := X;
                SY := Y;
                repeat
                  Inc(Steps);
                  PX := X + Round(K * Steps * CX);
                  PY := Y + Round(K * Steps * CY);
                  if (PX < 1) or (PY < 1) or (PX >= M.W - 1) or (PY >= M.H - 1) then
                      Break;
                  if Abs(M.Line.V[PY * M.W + PX]) < Lim then
                      Break;
                  SX := PX;
                  SY := PY;
                until Steps > 240;
                if K < 0 then
                  begin
                    BX0 := SX;
                    BY0 := SY;
                  end
                else
                  begin
                    BX1 := SX;
                    BY1 := SY;
                  end;
              end;
          RunLen := Round(Sqrt(Sqr(BX1 - BX0) + Sqr(BY1 - BY0)));
          EX0 := BX0;
          EY0 := BY0;
          EX1 := BX1;
          EY1 := BY1;
        end;
    end;
  Result := Best;
end;

procedure FabricDecide(const M: TFabMeasures; out R: TFabReport;
  const K: Single);
type
  TFabRun = record
    X0, X1, Sg: Integer;
    Hue: Boolean;
    G, A, P, Sy: Single;
  end;
var
  W, H, I, X, Y, J, I2, Dx, Dy: Integer;
  Nr, Pass: Integer;
  Runs: array of TFabRun;
  CP, P1: TArray<Single>;
  G1, CSig, CGate, BestA: Single;
  Sig, Gate, PeakV, CmpV, NbrMax, Th: Single;
  Hh: TFabHit;
  Pk: TArray<TTexPeak>;
  RunLen, RunX0, RunY0, RunX1, RunY1: Integer;
  Prof, Det, SegTmp: TArray<Single>;
  Pr, MaxDev, RunStart, BestRun, BestRunX: Integer;
  Med, CS, SN: Double;
  N2: Integer;
  T0: UInt64;
  TPrev: UInt64;
  S: TPatchPlane;
  RIn, ROut: TPatchPlane;
  AIn, AOut: Single;
  BoxW, BoxH: Integer;
  PeakX, PeakY: Integer;
  PosLobe, NegLobe: Single;
  SigSeg, SegM, SegL, SegR, SegZ, SegBest: Single;
  SegA, SegB: Integer;
  PeakX2, PeakY2, PeakX3, PeakY3: Integer;
  Resp: Single;
  Near: Boolean;
  Ok: Boolean;
  Drop: array of Boolean;
  PitchBadRow: TArray<Boolean>;

  function MedSeg(const V: TArray<Single>; A, B: Integer): Single;
  var
    T: array of Single;
    I, J, N: Integer;
    Tm: Single;
  begin
    Result := 0;
    if A < 0 then
        A := 0;
    if B > High(V) then
        B := High(V);
    N := B - A + 1;
    if N <= 0 then
        Exit;
    SetLength(T, N);
    for I := 0 to N - 1 do
        T[I] := V[A + I];
    for I := 0 to N - 2 do
        for J := I + 1 to N - 1 do
            if T[J] < T[I] then
                begin
                  Tm := T[I];
                  T[I] := T[J];
                  T[J] := Tm;
                end;
    Result := T[N div 2];
  end;

  { the noise yardstick of a column profile: the median step from one column to
    the next.  a wide band is a slow ramp, so it barely appears in the steps and
    cannot inflate its own gate the way an RMS would. }
  function StepSig(const V: TArray<Single>): Single;
  var
    D: array of Single;
    I, J, N: Integer;
    Tm: Single;
  begin
    Result := 0;
    N := Length(V);
    if N < 8 then
        Exit;
    SetLength(D, N - 1);
    for I := 0 to N - 2 do
        D[I] := Abs(V[I + 1] - V[I]);
    for I := 0 to N - 2 do
        for J := I + 1 to N - 1 do
            if D[J] < D[I] then
                begin
                  Tm := D[I];
                  D[I] := D[J];
                  D[J] := Tm;
                end;
    Result := 1.4826 * 0.7071 * D[N div 2];
  end;

  { one run of a profile over the gate: its area over the gate, its peak, and how
    much the two shoulders disagree with each other relative to how far the run
    stands from them.  small = both sides the same colour = a band. }
  procedure SymOf(const P: TArray<Single>; X0, X1: Integer; G: Single;
    out A, Pk, Sy: Single);
  var
    I: Integer;
    L, R, B, Den: Single;
  begin
    A := 0;
    Pk := 0;
    for I := X0 to X1 do
      begin
        if Abs(P[I]) > G then
            A := A + (Abs(P[I]) - G);
        if Abs(P[I]) > Pk then
            Pk := Abs(P[I]);
      end;
    L := MedSeg(P, X0 - 36, X0 - 6);
    R := MedSeg(P, X1 + 6, X1 + 36);
    B := MedSeg(P, X0, X1);
    Den := Abs(B - (L + R) / 2);
    if Den < 1E-6 then
        Sy := 999
    else
        Sy := Abs(L - R) / Den;
  end;

  procedure Mark(const F: TFabFamily);
  begin
    R.FamMs[F] := GetTimeTick - TPrev;
    TPrev := GetTimeTick;
  end;

  { a rejection note, only while FabTrace is on: the bench turns it on to see
    which condition killed a candidate, the demo never does }
  procedure Tr(const A, B: string; const V: Single);
  begin
    if not FabTrace then
        Exit;
    SetLength(R.Trace, Length(R.Trace) + 1);
    R.Trace[High(R.Trace)] := A + ' ' + B + ' v=' + IntToStr(Round(V * 1000));
  end;

begin
  R.Ok := False;
  R.Why := '';
  R.Hits := nil;
  R.Points4 := 0;
  R.Ms := 0;
  W := M.W;
  H := M.H;
  R.PeriodX := M.PeriodX;
  R.PeriodY := M.PeriodY;
  for I := 0 to Ord(High(TFabFamily)) do
    begin
      R.Noise[TFabFamily(I)] := 0;
      R.Gate[TFabFamily(I)] := 0;
      R.Cand[TFabFamily(I)] := 0;
      R.ResMax[TFabFamily(I)] := 0;
      R.FamMs[TFabFamily(I)] := 0;
    end;
  if (W < 64) or (H < 64) then
    begin
      R.Why := 'frame too small';
      Exit;
    end;
  T0 := GetTimeTick;
  TPrev := T0;

  { ---- 1 blotch: colour or brightness off the cloth's own surface -------- }
  S := TexAdd(TexScale(M.Chroma, 3.2), TexAbs(M.Rel));
  { a stain is a *low frequency* spectral anomaly: on twill the weave itself
    carries enough contrast to fill any blob window at weave scale, which is
    why the stain was missed on denim while a twill patch fifty pixels away
    was reported instead.  Averaging over two yarn periods removes the lattice
    and leaves the stain. }
  S := TexSmooth(S, Max(8, Round(2.4 * Max(M.PeriodX, M.PeriodY))));
  { a stain is a disc of cloth a little darker or warmer than the ring around
    it.  A point-wise gate cannot separate that from a twill crest: on denim and
    linen the gate is set by real twill and slub structure, and the clean frames
    answered with twelve false alarms over five cloths.  A filter matched to the
    stain's own scale can: compare the mean over a disc of stain size with the
    mean over the annulus outside it, and any structure whose period is shorter
    than the disc - a twill of seven by eleven pixels, a slub line - averages to
    the same value on both sides and cancels.  Sixteen inside, forty eight
    outside, both as box means with area weighting: the ring between them is the
    reference, and the stain is the excess. }
  RIn := TexSmooth(S, 16);
  ROut := TexSmooth(S, 48);
  AIn := Pi * Sqr(16.0);
  AOut := Pi * Sqr(48.0);
  for I := 0 to W * H - 1 do
      S.V[I] := RIn.V[I] - (ROut.V[I] * AOut - RIn.V[I] * AIn) / (AOut - AIn);
  { the spread is measured on the signed residual, before the clamp: clamping
    puts half the frame at exactly zero, and a median absolute deviation over a
    field that is half zeros collapses to nothing - the gate then falls to the
    physical floor on every cloth and the family loses the per-cloth scale that
    keeps a slub in coarse canvas from being called a stain.  The signed
    residual is the honest noise; the zero is only a convenience for peaks. }
  { the gate itself was tried on the quiet cloth alone - block deviations,
    twenty four by twenty four, thirtieth percentile - on the theory that six
    defects in one frame raise each other's threshold.  It lifts stains from
    three to four and costs twelve clean-frame false alarms on denim and linen
    (three to fifteen), because the gate there is set by real twill and slub
    structure, not by the other plants.  The whole frame robust sigma stays. }
  Sig := TexRobustSigma(S);
  for I := 0 to W * H - 1 do
    if S.V[I] < 0 then
        S.V[I] := 0;
  R.Noise[ffBlotch] := Sig;
  Gate := Max(FloorBlotch, K * Sig);
  R.Gate[ffBlotch] := Gate;
  R.ResMax[ffBlotch] := PeakOf(S);
  ZeroBorder(S, Border);
  Pk := TexPeaks(S, Gate, Max(16, Round(2.0 * Max(M.PeriodX, M.PeriodY))), 12);
  R.Cand[ffBlotch] := Length(Pk);
  for I := 0 to High(Pk) do
    begin
      PeakX := Pk[I].X;
      PeakY := Pk[I].Y;
      PeakV := S.V[PeakY * W + PeakX];
      { every candidate is traced with its position, its response and the four
        numbers that can kill it, so a miss can be read instead of guessed at }
      Tr('blot', Format('cand %d,%d v=%.3f gate=%.3f hole=%.3f', [PeakX, PeakY,
        PeakV, Gate, M.Hole.V[PeakY * W + PeakX]]), PeakV);
      { a hole is not a stain: the weave is gone there }
      if M.Hole.V[PeakY * W + PeakX] > 0.45 then
          Continue;
      if PeakV < Gate then
          Continue;
      { the blob threshold is half of *this* peak, not the noise gate: the gate
        is a floor for the plane, and a blob grown down to a floor swallows the
        cloth around the stain and then fails the window test.  A stain's own
        footprint is its half maximum, so that is what the box measures. }
      Th := Max(FloorBlotch, 0.5 * PeakV);
      BlobAround(S, PeakX, PeakY, Th, 46,
        Hh.X0, Hh.Y0, Hh.X1, Hh.Y1, Hh.Area);
      BoxW := Hh.X1 - Hh.X0 + 1;
      BoxH := Hh.Y1 - Hh.Y0 + 1;
      Tr('blot', Format('box %d,%d %dx%d area=%d th=%.3f', [Hh.X0, Hh.Y0, BoxW,
        BoxH, Hh.Area, Th]), PeakV);
      if BoxW * BoxH < 120 then
          begin
            Tr('blot', 'drop small box', BoxW * BoxH);
            Continue;
          end;
      { a stain fifty pixels across cannot fit a forty six pixel window, and
        filling the window is not evidence that the defect is absent - it is
        evidence that the defect is bigger than the window.  Grow once more at
        the largest size a stain can have and judge by the frame instead: a
        patch covering half the cloth is a light gradient, not a stain. }
      if (BoxW >= 90) or (BoxH >= 90) then
        begin
          BlobAround(S, PeakX, PeakY, Th, 130,
            Hh.X0, Hh.Y0, Hh.X1, Hh.Y1, Hh.Area);
          BoxW := Hh.X1 - Hh.X0 + 1;
          BoxH := Hh.Y1 - Hh.Y0 + 1;
          Tr('blot', Format('regrown %d,%d %dx%d area=%d', [Hh.X0, Hh.Y0, BoxW,
            BoxH, Hh.Area]), PeakV);
        end;
      if (BoxW > 0.45 * W) or (BoxH > 0.45 * H) then
          begin
            Tr('blot', 'drop half frame', Max(BoxW, BoxH));
            Continue;
          end;      if TouchesBorder(Hh.X0, Hh.Y0, Hh.X1, Hh.Y1, W, H) then
          begin
            Tr('blot', 'drop border', Hh.X0);
            Continue;
          end;
      { the ring reference already guarantees that the surroundings are
        ordinary cloth, so a lamp gradient can no longer reach this point }
      if M.Chroma.V[PeakY * W + PeakX] > 0.010 then
          Hh.Sub := '异纤/锈渍/色斑'
      else if M.Rel.V[PeakY * W + PeakX] < 0 then
          Hh.Sub := '油污/污渍'
      else
          Hh.Sub := '浆斑/水渍';
      if M.Rel.V[PeakY * W + PeakX] < 0 then
          Hh.Polarity := 1
      else
          Hh.Polarity := -1;
      Hh.Family := ffBlotch;
      Hh.Cx := (Hh.X0 + Hh.X1) / 2;
      Hh.Cy := (Hh.Y0 + Hh.Y1) / 2;
      Hh.Score := PeakV / Gate;
      { one stain, several peaks: the plane is smoothed over two yarn periods,
        so a stain of fifty pixels carries three or four local maxima and each
        of them grows its own box.  A group that overlaps is one defect - keep
        the strongest and drop the rest, otherwise one stain is reported as
        three and the four point rule counts it three times. }
      J := -1;
      for I2 := 0 to High(R.Hits) do
        if R.Hits[I2].Family = ffBlotch then
          if (Abs(R.Hits[I2].Cx - Hh.Cx) < 0.6 * Max(BoxW,
            R.Hits[I2].X1 - R.Hits[I2].X0 + 1)) and (Abs(R.Hits[I2].Cy - Hh.Cy)
            < 0.6 * Max(BoxH, R.Hits[I2].Y1 - R.Hits[I2].Y0 + 1)) then
            J := I2;
      if J < 0 then
          AddHit(R, Hh)
      else if Hh.Score > R.Hits[J].Score then
          R.Hits[J] := Hh
      else
          Tr('blot', 'drop duplicate', Hh.Score);
    end;
  { the merge above folds a candidate into the first box it matches, and a box
    added before that box existed is left standing beside it - the same shape of
    bug the thread family had, and on the demonstration frame it reads as one
    stain wearing two boxes.  Consolidate pairwise at the end, until nothing
    overlaps: one stain is one defect however many peaks the plane carried. }
  J := 0;
  while J <= High(R.Hits) do
    begin
      if R.Hits[J].Family = ffBlotch then
        begin
          I2 := J + 1;
          while I2 <= High(R.Hits) do
            begin
              if (R.Hits[I2].Family = ffBlotch) and
                (Abs(R.Hits[I2].Cx - R.Hits[J].Cx) < 0.75 * Max(R.Hits[J].X1 -
                R.Hits[J].X0 + 1, R.Hits[I2].X1 - R.Hits[I2].X0 + 1)) and
                (Abs(R.Hits[I2].Cy - R.Hits[J].Cy) < 0.75 * Max(R.Hits[J].Y1 -
                R.Hits[J].Y0 + 1, R.Hits[I2].Y1 - R.Hits[I2].Y0 + 1)) then
                begin
                  R.Hits[J].X0 := Min(R.Hits[J].X0, R.Hits[I2].X0);
                  R.Hits[J].Y0 := Min(R.Hits[J].Y0, R.Hits[I2].Y0);
                  R.Hits[J].X1 := Max(R.Hits[J].X1, R.Hits[I2].X1);
                  R.Hits[J].Y1 := Max(R.Hits[J].Y1, R.Hits[I2].Y1);
                  if R.Hits[I2].Score > R.Hits[J].Score then
                      R.Hits[J].Score := R.Hits[I2].Score;
                  R.Hits[J].Cx := (R.Hits[J].X0 + R.Hits[J].X1) / 2;
                  R.Hits[J].Cy := (R.Hits[J].Y0 + R.Hits[J].Y1) / 2;
                  R.Hits[J].Area := (R.Hits[J].X1 - R.Hits[J].X0 + 1) *
                    (R.Hits[J].Y1 - R.Hits[J].Y0 + 1);
                  R.Hits[I2] := R.Hits[High(R.Hits)];
                  SetLength(R.Hits, Length(R.Hits) - 1);
                  Continue;
                end;
              Inc(I2);
            end;
        end;
      Inc(J);
    end;
  Mark(ffBlotch);

  { ---- 2 hole ----------------------------------------------------------- }
  S := TexSmooth(M.Hole, 3);
  Sig := TexRobustSigma(S);
  R.Noise[ffHole] := Sig;
  Gate := FloorHole;   { a ratio, not a noisy signal: the gate is the physics }
  R.Gate[ffHole] := Gate;
  R.ResMax[ffHole] := PeakOf(S);
  ZeroBorder(S, Border);
  Pk := TexPeaks(S, Gate, 16, 8);
  R.Cand[ffHole] := Length(Pk);
  for I := 0 to High(Pk) do
    begin
      PeakX := Pk[I].X;
      PeakY := Pk[I].Y;
      PeakV := S.V[PeakY * W + PeakX];
      BlobAround(S, PeakX, PeakY, Max(Gate, 0.5 * PeakV), 60,
        Hh.X0, Hh.Y0, Hh.X1, Hh.Y1, Hh.Area);
      BoxW := Hh.X1 - Hh.X0 + 1;
      BoxH := Hh.Y1 - Hh.Y0 + 1;
      if (BoxW < 4) or (BoxH < 4) then
          Continue;
      if (BoxW >= 118) or (BoxH >= 118) then
          Continue;
      if TouchesBorder(Hh.X0, Hh.Y0, Hh.X1, Hh.Y1, W, H) then
          Continue;
      Hh.Family := ffHole;
      Hh.Cx := (Hh.X0 + Hh.X1) / 2;
      Hh.Cy := (Hh.Y0 + Hh.Y1) / 2;
      Hh.Score := PeakV / Gate;
      Hh.Polarity := 1;
      Hh.Sub := '破洞/爆线';
      if BoxW > 2 * BoxH then
          Hh.Sub := '豁边/断纬';
      AddHit(R, Hh);
    end;
  Mark(ffHole);

  { ---- 3 line: a ridge the lattice cannot explain ------------------------- }
  S := M.Line;
  { the noise reference is what one direction sees, not what the best of eight
    sees.  Taking the maximum over eight directions is eight chances to catch a
    noise peak, and its own spread then measures how many directions were tried:
    on the demonstration frame it read 0.046 against 0.031 for a single
    direction, which pushed the gate above a real thread at 0.167. }
  if Length(M.LineNoise.V) = Length(S.V) then
      Sig := 1.4 * TexRobustSigma(M.LineNoise)
  else
      Sig := TexRobustSigma(S);
  R.Noise[ffLine] := Sig;
  Gate := Max(FloorLine, K * Sig);
  R.Gate[ffLine] := Gate;
  R.ResMax[ffLine] := PeakOf(TexAbs(S));
  ZeroBorder(S, Border);
  { A pulled thread is a ridge, and a ridge is signed: on white cotton the
    thread that the bench plants reads dark in the middle of the ridge and the
    rim beside it reads bright, so a search for positive maxima offered ten
    bright rims and never the thread between them.  Peaks are found on |ridge|
    and the sign is read back from the plane, which is what makes the detector
    the same on a dark thread over a light cloth and a light thread over denim. }
  Pk := TexPeaks(TexAbs(S), Gate, 12, 10);
  R.Cand[ffLine] := Length(Pk);
  for I := 0 to High(Pk) do
    begin
      PeakX := Pk[I].X;
      PeakY := Pk[I].Y;
      PeakV := S.V[PeakY * W + PeakX];
      { the rim of a hole is a steep closed edge and an edge is exactly what the
        thread test looks for; the tear is already counted once as a tear, and a
        tear that also scores four points for a thread is two defects for one. }
      Near := False;
      for J := 0 to High(R.Hits) do
        if (R.Hits[J].Family = ffHole) or (R.Hits[J].Family = ffBlotch) then
          if (PeakX >= R.Hits[J].X0 - 8) and (PeakX <= R.Hits[J].X1 + 8) and
            (PeakY >= R.Hits[J].Y0 - 8) and (PeakY <= R.Hits[J].Y1 + 8) then
            begin
              Near := True;
              Break;
            end;
      if Near then
        begin
          Tr('line', 'on a hole rim', 0);
          Continue;
        end;
      { A thread is not a blob, it is a straight run of ridge that stands alone:
        that is a matched filter, and it is what separates a pulled thread from
        the connected network of ridges that thresholding a correlated noise
        field always produces. }
      RunLen := 0;
      Resp := ThreadFit(M, PeakX, PeakY, PeakV, RunLen, RunX0, RunY0, RunX1, RunY1);
      if Resp < Gate then
          begin
            Tr('line', 'no thread', Resp);
            Continue;
          end;
      { a thread runs further than the cloth's own lattice does, and that is the
        only honest length: twenty-five pixels was a number that meant nothing
        and cut off a real snag at twenty-one, while on canvas the same twenty-
        five would have been two yarns.  Two and a half pitches is a thread. }
      if RunLen < Max(16, Round(2.5 * Max(M.PeriodX, M.PeriodY))) then
          begin
            Tr('line', 'short run', RunLen);
            Continue;
          end;
      BlobAround(S, PeakX, PeakY, Gate, 220,
        Hh.X0, Hh.Y0, Hh.X1, Hh.Y1, Hh.Area);
      BoxW := Hh.X1 - Hh.X0 + 1;
      BoxH := Hh.Y1 - Hh.Y0 + 1;
      Hh.X0 := Min(RunX0, RunX1) - RidgeHalfWidth;
      Hh.Y0 := Min(RunY0, RunY1) - RidgeHalfWidth;
      Hh.X1 := Max(RunX0, RunX1) + RidgeHalfWidth;
      Hh.Y1 := Max(RunY0, RunY1) + RidgeHalfWidth;
      Hh.Area := (Hh.X1 - Hh.X0 + 1) * (Hh.Y1 - Hh.Y0 + 1);
      BoxW := Hh.X1 - Hh.X0 + 1;
      BoxH := Hh.Y1 - Hh.Y0 + 1;
      Hh.Family := ffLine;
      Hh.Cx := (Hh.X0 + Hh.X1) / 2;
      Hh.Cy := (Hh.Y0 + Hh.Y1) / 2;
      Hh.Score := Abs(PeakV) / Gate;
      if PeakV < 0 then
          Hh.Polarity := -1
      else
          Hh.Polarity := 1;
      if BoxH > 3 * BoxW then
          Hh.Sub := '抽丝/经缩'
      else if BoxW > 3 * BoxH then
          Hh.Sub := '断经/筘路'
      else
          Hh.Sub := '勾丝/跳纱';
      { one thread is one defect.  A pulled thread a hundred pixels long offers a
        peak every twenty pixels, and the four point system counts a continuous
        defect once, so a new run that overlaps or abuts an existing one is
        folded into it rather than added: three boxes on one snag look like three
        faults and score twelve points instead of four. }
      Near := False;
      for J := 0 to High(R.Hits) do
        if R.Hits[J].Family = ffLine then
          if (Hh.X0 <= R.Hits[J].X1 + 60) and (Hh.X1 >= R.Hits[J].X0 - 60) and
            (Hh.Y0 <= R.Hits[J].Y1 + 60) and (Hh.Y1 >= R.Hits[J].Y0 - 60) then
            begin
              R.Hits[J].X0 := Min(R.Hits[J].X0, Hh.X0);
              R.Hits[J].Y0 := Min(R.Hits[J].Y0, Hh.Y0);
              R.Hits[J].X1 := Max(R.Hits[J].X1, Hh.X1);
              R.Hits[J].Y1 := Max(R.Hits[J].Y1, Hh.Y1);
              R.Hits[J].Cx := (R.Hits[J].X0 + R.Hits[J].X1) / 2;
              R.Hits[J].Cy := (R.Hits[J].Y0 + R.Hits[J].Y1) / 2;
              R.Hits[J].Area := (R.Hits[J].X1 - R.Hits[J].X0 + 1) *
                (R.Hits[J].Y1 - R.Hits[J].Y0 + 1);
              if Hh.Score > R.Hits[J].Score then
                  R.Hits[J].Score := Hh.Score;
              Near := True;
              Break;
            end;
      if Near then
          Continue;
      AddHit(R, Hh);
    end;
  { The merge above folds a new run into the *first* box it matches, and the
    demonstration frame shows why that is not enough: a thread found in four
    runs grew three boxes into one, and the fourth, added before that box
    existed, was left standing beside it though the two overlap.  So the family
    is consolidated once at the end, pairwise, until nothing touches: one run of
    fibre is one defect however many pieces the search broke it into. }
  J := 0;
  while J <= High(R.Hits) do
    begin
      if R.Hits[J].Family = ffLine then
        begin
          I2 := J + 1;
          while I2 <= High(R.Hits) do
            begin
              if (R.Hits[I2].Family = ffLine) and
                (R.Hits[I2].X0 <= R.Hits[J].X1 + 8) and
                (R.Hits[I2].X1 >= R.Hits[J].X0 - 8) and
                (R.Hits[I2].Y0 <= R.Hits[J].Y1 + 8) and
                (R.Hits[I2].Y1 >= R.Hits[J].Y0 - 8) then
                begin
                  R.Hits[J].X0 := Min(R.Hits[J].X0, R.Hits[I2].X0);
                  R.Hits[J].Y0 := Min(R.Hits[J].Y0, R.Hits[I2].Y0);
                  R.Hits[J].X1 := Max(R.Hits[J].X1, R.Hits[I2].X1);
                  R.Hits[J].Y1 := Max(R.Hits[J].Y1, R.Hits[I2].Y1);
                  if R.Hits[I2].Score > R.Hits[J].Score then
                      R.Hits[J].Score := R.Hits[I2].Score;
                  R.Hits[J].Cx := (R.Hits[J].X0 + R.Hits[J].X1) / 2;
                  R.Hits[J].Cy := (R.Hits[J].Y0 + R.Hits[J].Y1) / 2;
                  R.Hits[J].Area := (R.Hits[J].X1 - R.Hits[J].X0 + 1) *
                    (R.Hits[J].Y1 - R.Hits[J].Y0 + 1);
                  R.Hits[I2] := R.Hits[High(R.Hits)];
                  SetLength(R.Hits, Length(R.Hits) - 1);
                  Continue;
                end;
              Inc(I2);
            end;
        end;
      Inc(J);
    end;
  Mark(ffLine);

  { ---- 4 bump: shading that reverses sign across the defect --------------- }
  Sig := TexRobustSigma(M.Bump);
  R.Noise[ffBump] := Sig;
  Gate := Max(FloorBump, K * Sig);
  R.Gate[ffBump] := Gate;
  S := TexSmooth(TexAbs(M.Bump), 3);
  R.ResMax[ffBump] := PeakOf(S);
  ZeroBorder(S, Border);
  Pk := TexPeaks(S, Gate, 22, 16);
  { the page prints a candidate count for every family; this one was left
    unwritten and read as zero even on frames where it fired }
  R.Cand[ffBump] := Length(Pk);
  for I := 0 to High(Pk) do
    begin
      PeakX := Pk[I].X;
      PeakY := Pk[I].Y;
      { relief is a few per cent of brightness; a hole rim or a stain also
        swings both ways, and neither is a dent: require the place to be
        ordinary cloth in brightness and in weave }
      if M.Hole.V[PeakY * W + PeakX] > 0.50 then
          begin
            Tr('bump', 'in a hole', M.Hole.V[PeakY * W + PeakX]);
            Continue;
          end;
      if Abs(M.Rel.V[PeakY * W + PeakX]) > 0.30 then
          begin
            Tr('bump', 'stained', M.Rel.V[PeakY * W + PeakX]);
            Continue;
          end;
      PeakV := M.Bump.V[PeakY * W + PeakX];
      BlobAround(S, PeakX, PeakY, Max(Gate, 0.45 * Abs(PeakV)), 60,
        Hh.X0, Hh.Y0, Hh.X1, Hh.Y1, Hh.Area);
      { a dent under a side light is darker on one flank and brighter on the
        other: both lobes must be present, and far enough apart that this is a
        dent and not one yarn crossing its neighbour.  A stain, or a lamp
        patch, is single signed and is therefore not a bump.  The window has
        to reach the far lobe, so it is set by the defect's own size and not
        by the blob around this one flank. }
      PosLobe := 0;
      NegLobe := 0;
      PeakX2 := 0;
      PeakY2 := 0;
      PeakX3 := 0;
      PeakY3 := 0;
      BoxW := Max(24, Round(0.9 * Max(Hh.X1 - Hh.X0, Hh.Y1 - Hh.Y0)));
      for J := Max(Border, Hh.Y0 - BoxW) to Min(H - 1 - Border, Hh.Y1 + BoxW) do
        for X := Max(Border, Hh.X0 - BoxW) to Min(W - 1 - Border, Hh.X1 + BoxW) do
          begin
            Th := M.Bump.V[J * W + X];
            if Th > PosLobe then
              begin
                PosLobe := Th;
                PeakX2 := X;
                PeakY2 := J;
              end;
            if Th < NegLobe then
              begin
                NegLobe := Th;
                PeakX3 := X;
                PeakY3 := J;
              end;
          end;
      if (PosLobe < Gate) or (-NegLobe < Gate) then
          begin
            Tr('bump', 'one lobe', Min(PosLobe, -NegLobe));
            Continue;
          end;
      if Sqrt(Sqr(PeakX2 - PeakX3) + Sqr(PeakY2 - PeakY3)) < 8 then
          begin
            Tr('bump', 'lobes close', Gate);
            Continue;
          end;
      Hh.Family := ffBump;
      Hh.Cx := (Hh.X0 + Hh.X1) / 2;
      Hh.Cy := (Hh.Y0 + Hh.Y1) / 2;
      Hh.Score := Abs(PeakV) / Gate;
      if PeakV < 0 then
        begin
          Hh.Polarity := 1;
          Hh.Sub := '凹痕/轧痕';
        end
      else
        begin
          Hh.Polarity := -1;
          Hh.Sub := '凸痕/浆斑';
        end;
      AddHit(R, Hh);
    end;
  Mark(ffBump);

  { ---- 5 band: the weave pitch, strip by strip ---------------------------- }
  { A thin place is not a colour change and not a spot: it is the same yarn
    laid at a different pitch.  The defect is a run of strips whose pitch
    departs from the rest of the cloth by more than 2.5%. }
  SetLength(Prof, Length(M.BandProf));
  for I := 0 to High(M.BandProf) do
      Prof[I] := M.BandProf[I];
  if Length(Prof) >= 3 then
    begin
      Med := TexMedian1D(Prof);
      for I := 0 to High(Prof) do
        begin
          if Med > 0.5 then
              Prof[I] := Prof[I] / Med - 1
          else
              Prof[I] := 0;
        end;
      Det := TexDetrend1D(Prof);
      Sig := 0;
      for I := 0 to High(Det) do
          Sig := Sig + Sqr(Det[I]);
      if Length(Det) > 1 then
          Sig := Sqrt(Sig / (Length(Det) - 1));
      R.Noise[ffBand] := Sig;
      Gate := Max(FloorBand, K * Sig);
      R.Gate[ffBand] := Gate;
      { the receipt, not the verdict: every row covered by a window whose pitch is
        off by PitchBad or more is marked, so a point operator can tell that its
        own period reference does not hold there }
      SetLength(PitchBadRow, H);
      for J := 0 to H - 1 do
          PitchBadRow[J] := False;
      for I := 0 to High(Det) do
        if Abs(Det[I]) >= PitchBad then
          for J := Max(0, I * BandStep) to Min(H - 1, I * BandStep + BandWin - 1) do
              PitchBadRow[J] := True;
      R.ResMax[ffBand] := PeakOf1D(Det);
      { every run, not only the longest.  Reporting one band per frame meant a
        second band was structurally unreachable: on the bench a thin place and a
        thick place were planted in the same frame, the thin one always won the
        "longest run" contest, and the thick one was never found on any of the
        five cloths - a family that can only ever answer once cannot be judged on
        recall. }
      RunStart := -1;
      MaxDev := 0;
      BestRun := 0;
      for I := 0 to High(Det) + 1 do
        begin
          if (I <= High(Det)) and (Abs(Det[I]) > Gate) then
            begin
              if RunStart < 0 then
                begin
                  RunStart := I;
                  MaxDev := 0;
                end;
              if Round(Abs(Det[I]) * 1000) > MaxDev then
                  MaxDev := Round(Abs(Det[I]) * 1000);
            end
          else if RunStart >= 0 then
            begin
              Inc(BestRun);
              Hh.Family := ffBand;
              Hh.X0 := 4;
              Hh.X1 := W - 5;
              Hh.Y0 := Max(0, RunStart * BandStep - 4);
              Hh.Y1 := Min(H - 1, (I - 1) * BandStep + BandWin + 4);
              Hh.Cx := W / 2;
              Hh.Cy := (Hh.Y0 + Hh.Y1) / 2;
              Hh.Area := (Hh.X1 - Hh.X0) * (Hh.Y1 - Hh.Y0);
              Hh.Score := (MaxDev / 1000) / Gate;
              if Det[RunStart] > 0 then
                begin
                  Hh.Polarity := 1;
                  Hh.Sub := '稀路/横档';
                end
              else
                begin
                  Hh.Polarity := -1;
                  Hh.Sub := '密路/停车档';
                end;
              AddHit(R, Hh);
              RunStart := -1;
            end;
        end;
      { a second reading, for bands the strip gate cannot see: a strip gate
        compares every strip against the frame median, so a band tall enough
        (or a cloth irregular enough) inflates its own noise estimate and hides
        behind it.  The plateau reading asks a different question - is there a
        CONTIGUOUS SEGMENT whose mean pitch differs from the mean of the same
        number of strips on its left AND on its right, both by the same sign.
        A lamp slope fails that test (one flank up, one down); a real band
        passes it.  The gate is 9.5 robust sigmas, set by a census of 42 clean
        crops over 7 cloths whose worst clean frame read 8.78 (FabBand9). }
      SegTmp := Copy(Det, 0, Length(Det));
      for I := 0 to High(SegTmp) do
          SegTmp[I] := Abs(SegTmp[I]);
      SigSeg := 1.4826 * TexMedian1D(SegTmp);
      if (SigSeg > 1E-6) and (Length(Det) >= 16) then
        for I2 := 3 to 8 do
          begin
            SegA := -1;
            SegBest := 0;
            for I := 0 to High(Det) - I2 + 1 do
              begin
                SegB := I + I2 - 1;
                if (I - I2 < 0) or (SegB + I2 > High(Det)) then
                    Continue;
                SegM := 0;
                for J := I to SegB do
                    SegM := SegM + Det[J];
                SegM := SegM / I2;
                SegL := 0;
                for J := I - I2 to I - 1 do
                    SegL := SegL + Det[J];
                SegL := SegL / I2;
                SegR := 0;
                for J := SegB + 1 to SegB + I2 do
                    SegR := SegR + Det[J];
                SegR := SegR / I2;
                if (SegM - SegL) * (SegM - SegR) <= 0 then
                    Continue;
                if (Abs(SegM) < SegFloor) then
                    Continue;
                SegZ := Min(Abs(SegM - SegL), Abs(SegM - SegR)) * Sqrt(I2) / SigSeg;
                if SegZ > SegBest then
                  begin
                    SegBest := SegZ;
                    SegA := I;
                  end;
              end;
            if (SegA >= 0) and (SegBest >= SegGate) then
              begin
                SegB := SegA + I2 - 1;
                Hh.Family := ffBand;
                Hh.X0 := 4;
                Hh.X1 := W - 5;
                Hh.Y0 := Max(0, SegA * BandStep - 4);
                Hh.Y1 := Min(H - 1, SegB * BandStep + BandWin + 4);
                Hh.Cx := W / 2;
                Hh.Cy := (Hh.Y0 + Hh.Y1) / 2;
                Hh.Area := (Hh.X1 - Hh.X0) * (Hh.Y1 - Hh.Y0);
                Hh.Score := SegBest / SegGate;
                if Det[SegA] > 0 then
                  begin
                    Hh.Polarity := 1;
                    Hh.Sub := '稀路/横档';
                  end
                else
                  begin
                    Hh.Polarity := -1;
                    Hh.Sub := '密路/停车档';
                  end;
                AddHit(R, Hh);
                Inc(BestRun);
              end;
          end;
      R.Cand[ffBand] := BestRun;
    end;
  Mark(ffBand);

  { ---- 6 speck: contrast over the local weave amplitude ------------------- }
  S := M.Speck;
  Sig := TexRobustSigma(S);
  R.Noise[ffSpeck] := Sig;
  Gate := Max(FloorSpeck, K * Sig);
  R.Gate[ffSpeck] := Gate;
  R.ResMax[ffSpeck] := PeakOf(S);
  ZeroBorder(S, Border);
  Pk := TexPeaks(S, Gate, 8, 16);
  R.Cand[ffSpeck] := Length(Pk);
  for I := 0 to High(Pk) do
    begin
      PeakX := Pk[I].X;
      PeakY := Pk[I].Y;
      { a knot is a *point*; a slub is a short *segment*.  Both read as "more
        raised than the weave around it", which is all the high pass measures,
        and that is why seventeen clean-frame false alarms survive on hand woven
        cloth: an eight to fifteen pixel thick place is not a defect, but it is
        exactly as raised as a knot.  What separates them is only how wide the
        raised place is, so the candidate is grown to its half maximum and
        measured: a knot of two or three pixels comes out six to nine across at
        this sampling, a thick place comes out twelve or more.  This is the same
        two scale reading that separates a hole from a crease, applied to the
        other end of the size range. }
      CmpV := S.V[PeakY * W + PeakX];
      BlobAround(S, PeakX, PeakY, Max(0.5 * CmpV, 0.8 * Gate), 16,
        Hh.X0, Hh.Y0, Hh.X1, Hh.Y1, Hh.Area);
      BoxW := Hh.X1 - Hh.X0 + 1;
      BoxH := Hh.Y1 - Hh.Y0 + 1;
      Tr('speck', Format('box %d,%d %dx%d v=%.2f', [PeakX, PeakY, BoxW, BoxH,
        CmpV]), CmpV);
      { twelve was measured too tight: a two pixel knot reads five to nine
        across on plain cotton but ten to thirteen where the cloth is coarse, and
        twelve threw away three real knots to clear sixteen crossings.  Sixteen
        is where the two populations actually part: the crossings on canvas come
        out fifteen to thirty across, a knot never passes fourteen. }
      if Max(BoxW, BoxH) >= 16 then
        begin
          Tr('speck', 'drop wide', Max(BoxW, BoxH));
          Continue;
        end;
      { a bump on a pulled thread belongs to that thread, not to a nep }
      Near := False;
      { and a knot does not repeat, the weave does.  The pitch is already
        measured for the band family, so the same physical quantity does a
        second job here: if the response one pitch along either thread is within
        a third of this peak's, the point is a crossing of the lattice - every
        canvas crossing is a bright bump and at this magnification a crossing and
        a nep differ by exactly one property, that the crossing comes back eight
        or thirteen pixels later.  This is the nineteen clean-frame false alarms
        on canvas and linen, and no gate can separate them because the crossings
        are as strong as the knots. }
      if (M.PeriodX >= 3) or (M.PeriodY >= 3) then
        begin
          CmpV := S.V[PeakY * W + PeakX];
          NbrMax := 0;
          Dx := Round(M.PeriodX);
          Dy := Round(M.PeriodY);
          if (Dx >= 3) and (PeakX - Dx >= 0) then
              NbrMax := Max(NbrMax, S.V[PeakY * W + PeakX - Dx]);
          if (Dx >= 3) and (PeakX + Dx < W) then
              NbrMax := Max(NbrMax, S.V[PeakY * W + PeakX + Dx]);
          if (Dy >= 3) and (PeakY - Dy >= 0) then
              NbrMax := Max(NbrMax, S.V[(PeakY - Dy) * W + PeakX]);
          if (Dy >= 3) and (PeakY + Dy < H) then
              NbrMax := Max(NbrMax, S.V[(PeakY + Dy) * W + PeakX]);
          if CmpV < 1.35 * NbrMax then
            begin
              Tr('speck', Format('drop periodic %d,%d v=%.2f nb=%.2f', [PeakX,
                PeakY, CmpV, NbrMax]), CmpV);
              Continue;
            end;
        end;
      for J := 0 to High(R.Hits) do
        if R.Hits[J].Family = ffLine then
          if (PeakX >= R.Hits[J].X0 - 60) and (PeakX <= R.Hits[J].X1 + 60) and
            (PeakY >= R.Hits[J].Y0 - 60) and (PeakY <= R.Hits[J].Y1 + 60) then
            begin
              Near := True;
              Break;
            end;
      if Near then
          Continue;
      { a knot is one sided and a yarn crossing is relief, but at this sampling
        the high pass only sees the rim, and a rim is two sided either way: the
        sign test was measured and rejected, see the note in FabricMeasure. }
      Hh.Family := ffSpeck;
      Hh.X0 := PeakX - 3;
      Hh.Y0 := PeakY - 3;
      Hh.X1 := PeakX + 3;
      Hh.Y1 := PeakY + 3;
      Hh.Cx := PeakX;
      Hh.Cy := PeakY;
      Hh.Area := 36;
      Hh.Score := S.V[PeakY * W + PeakX] / Gate;
      if M.Luma.V[PeakY * W + PeakX] > M.Shade.V[PeakY * W + PeakX] then
          Hh.Polarity := -1
      else
          Hh.Polarity := 1;
      Hh.Sub := '棉结/竹节';
      AddHit(R, Hh);
    end;
  Mark(ffSpeck);

  { ---- 7 drift: colour across the width ----------------------------------- }
  { two profiles carry a shade band: brightness (lamp plane removed, so a lamp
    shadow cannot pose as a band) and hue.  the yardstick for "big" is the
    median column-to-column step, not the profile RMS: a hundred and twenty
    column band is a slow ramp and would otherwise inflate its own gate.  a band
    is also not one run: its interior is flat, so only the two shoulders clear
    the gate, which is why a run length rule never fired on a wide band.  runs
    are collected, tested for shoulder symmetry (both sides the same colour ->
    band, one side only -> fold or batch tint), and the two shoulders of one
    band are then merged into one box. }
  Prof := M.DriftProf;
  CP := TexDetrend1D(TexSmooth1D(TexColumnMean(M.Chroma), 15));
  Sig := StepSig(Prof);
  CSig := StepSig(CP);
  R.Noise[ffDrift] := Sig;
  Gate := Max(FloorDrift, KG * Sig);
  CGate := Max(FloorDriftC, KG * CSig);
  R.Gate[ffDrift] := Gate;
  R.ResMax[ffDrift] := PeakOf1D(Prof);
  Nr := 0;
  for Pass := 0 to 1 do
    begin
      if Pass = 0 then
        begin
          P1 := Prof;
          G1 := Gate;
        end
      else
        begin
          P1 := CP;
          G1 := CGate;
        end;
      X := 3;
      while X <= High(P1) - 3 do
        if Abs(P1[X]) > G1 then
          begin
            RunStart := X;
            while (X <= High(P1) - 3) and (Abs(P1[X]) > G1) do
                Inc(X);
            SetLength(Runs, Nr + 1);
            Runs[Nr].X0 := RunStart;
            Runs[Nr].X1 := X - 1;
            if P1[(RunStart + X - 1) div 2] < 0 then
                Runs[Nr].Sg := -1
            else
                Runs[Nr].Sg := 1;
            Runs[Nr].Hue := Pass = 1;
            SymOf(P1, RunStart, X - 1, G1, Runs[Nr].A, Runs[Nr].P, Runs[Nr].Sy);
            Inc(Nr);
          end
        else
            Inc(X);
    end;
  for I := 0 to Nr - 1 do
      R.Cand[ffDrift] := R.Cand[ffDrift] + 1;
  { a band needs both shoulders: same sign, one band width apart at most, each
    shoulder symmetric about itself, and the pair wide enough to be a band }
  BestA := 0;
  for I := 0 to Nr - 1 do
    for J := I + 1 to Nr - 1 do
      if (Runs[I].Sg = Runs[J].Sg) and (Runs[I].Sy <= SymMax) and
        (Runs[J].Sy <= SymMax) and (Runs[J].X0 - Runs[I].X1 >= -6) and
        (Runs[J].X0 - Runs[I].X1 <= MergeGap) and
        (Runs[J].X1 - Runs[I].X0 + 1 >= MinWidth) and
        (Runs[I].A + Runs[J].A >= AreaPair) and
        (Runs[I].A + Runs[J].A > BestA) then
        begin
          BestA := Runs[I].A + Runs[J].A;
          Hh.Family := ffDrift;
          Hh.X0 := Runs[I].X0;
          Hh.X1 := Runs[J].X1;
          Hh.Y0 := 2;
          Hh.Y1 := H - 3;
          Hh.Cx := (Runs[I].X0 + Runs[J].X1) / 2;
          Hh.Cy := H / 2;
          Hh.Area := (Hh.X1 - Hh.X0) * (H - 5);
          Hh.Score := Max(Runs[I].P, Runs[J].P) / Gate;
          Hh.Polarity := Runs[I].Sg;
          Hh.Sub := '色差/条花';
          AddHit(R, Hh);
        end;
  Mark(ffDrift);


  { ---- 8 skew: the absolute weft angle, not its variation ----------------- }
  { the old rule compared each column's weft angle with the frame's median and
    asked for a long run of deviation.  a cloth fed crooked tilts every column
    the same way, so that residual stays flat and the operator went quiet exactly
    when the cloth was worst: measured, a five degree shear dropped the noise
    from 5.51 to 0.48 on cotton.  what the trade calls skew is absolute, how far
    the weft sits from square, so it is now read as the slope at which the rows
    line up (FabSkewAngle, measured once per frame).  the floor is two degrees
    because the worst cloth, linen, reads 1.4 degrees on a square frame. }
  R.Noise[ffSkew] := Abs(M.SkewDeg);
  R.Gate[ffSkew] := FloorSkew;
  R.ResMax[ffSkew] := Abs(M.SkewDeg);
  R.Cand[ffSkew] := 1;
  if Abs(M.SkewDeg) >= FloorSkew then
    begin
      Hh.Family := ffSkew;
      Hh.X0 := 2;
      Hh.X1 := W - 3;
      Hh.Y0 := 2;
      Hh.Y1 := H - 3;
      Hh.Cx := W / 2;
      Hh.Cy := H / 2;
      Hh.Area := (W - 5) * (H - 5);
      Hh.Score := Abs(M.SkewDeg) / FloorSkew;
      if M.SkewDeg < 0 then
          Hh.Polarity := -1
      else
          Hh.Polarity := 1;
      Hh.Sub := '斜纬/弯纬';
      AddHit(R, Hh);
    end;
  Mark(ffSkew);


  { ---- 9 one defect, one name ------------------------------------------- }
  { the operators run one after another and none of them knows what the others
    said, so a shade band was reported once as a band and eleven more times as
    a hole, a bump or a speck inside its own rows.  a band rewrites the row
    pitch, which is precisely the yardstick every point operator normalises by:
    inside its rows a point answer under twice its gate is not a second defect.
    a strong one still stands - a tear in a loose place is still a tear. }
  N2 := 0;
  SetLength(Drop, Length(R.Hits));
  for I := 0 to High(Drop) do
      Drop[I] := False;
  for I := 0 to High(R.Hits) do
    if (R.Hits[I].Family in [ffHole, ffLine, ffBump, ffSpeck]) and
      (R.Hits[I].Score < ArbWeak) then
      begin
        if (Length(PitchBadRow) = H) and
          (R.Hits[I].Cy >= 0) and (R.Hits[I].Cy < H) and
          PitchBadRow[Round(R.Hits[I].Cy)] then
          begin
            Drop[I] := True;
            Tr('arb', 'weak point on a broken pitch row', R.Hits[I].Score);
            Continue;
          end;
        for X := 0 to High(R.Hits) do
        if (R.Hits[X].Family = ffBand) and (not Drop[X]) and
          (R.Hits[I].Cx >= R.Hits[X].X0 - 8) and
          (R.Hits[I].Cx <= R.Hits[X].X1 + 8) and
          (R.Hits[I].Cy >= R.Hits[X].Y0 - 8) and
          (R.Hits[I].Cy <= R.Hits[X].Y1 + 8) then
          begin
            Drop[I] := True;
            Tr('arb', 'weak point in a band', R.Hits[I].Score);
            Break;
          end;
      end;
  for I := 0 to High(R.Hits) do
    if not Drop[I] then
      begin
        if N2 <> I then
            R.Hits[N2] := R.Hits[I];
        Inc(N2);
      end;
  SetLength(R.Hits, N2);

  { one physical defect, one line in the report }
  if Length(R.Hits) > 1 then
    begin
      N2 := 0;
      for I := 0 to High(R.Hits) do
        begin
          Ok := True;
          for X := 0 to N2 - 1 do
            if (R.Hits[X].Family = R.Hits[I].Family) and
              (Sqrt(Sqr(R.Hits[X].Cx - R.Hits[I].Cx) +
              Sqr(R.Hits[X].Cy - R.Hits[I].Cy)) < 8) then
              begin
                if R.Hits[I].Score > R.Hits[X].Score then
                    R.Hits[X] := R.Hits[I];
                Ok := False;
                Break;
              end;
          if Ok then
            begin
              if N2 <> I then
                  R.Hits[N2] := R.Hits[I];
              Inc(N2);
            end;
        end;
      SetLength(R.Hits, N2);
    end;

  for I := 0 to High(R.Hits) do
      R.Points4 := R.Points4 + FabPoints(R.Hits[I], W);

  R.Ms := GetTimeTick - T0;
  R.Ok := True;
  R.Why := Format('%d hits, %d points', [Length(R.Hits), R.Points4]);
end;

procedure FabricAnalyze(const Img: TMRaster; out R: TFabReport; const K: Single);
var
  M: TFabMeasures;
begin
  FabricMeasure(Img, M);
  FabricDecide(M, R, K);
end;

function FabReportText(const R: TFabReport): string;
var
  I: Integer;
  S: TStringBuilder;
begin
  S := TStringBuilder.Create;
  try
    S.AppendLine(Format('frame ok=%s  pX %.1f px  pY %.1f px',
      [BoolToStr(R.Ok, True), R.PeriodX, R.PeriodY]));
    for I := 0 to High(R.Hits) do
        S.AppendLine(Format('%s  (%.0f,%.0f)  score %.2f  %s',
          [FabFamilyText(R.Hits[I].Family), R.Hits[I].Cx, R.Hits[I].Cy,
          R.Hits[I].Score, R.Hits[I].Sub]));
    S.AppendLine(Format('4 point total %d in %.0f ms', [R.Points4, R.Ms]));
    Result := S.ToString;
  finally
    S.Free;
  end;
end;

{ --- planting ----------------------------------------------------------- }

function Frac(const X: Single): Single;
begin
  Result := X - Floor(X);
end;

procedure FabPlantBlotch(var Img: TMRaster; const Cx, Cy, Rad: Integer;
  const Dark, ChromaAmt: Single; const Seed: Integer);
var
  X, Y, W, H: Integer;
  R, Edge, Mask, N1, N2: Single;
  PR, PG, PB, A: Single;
begin
  W := Img.Width;
  H := Img.Height;
  for Y := Max(0, Cy - Rad * 2) to Min(H - 1, Cy + Rad * 2) do
    for X := Max(0, Cx - Rad * 2) to Min(W - 1, Cx + Rad * 2) do
      begin
        R := Sqrt(Sqr(X - Cx) + Sqr(Y - Cy)) / Rad;
        if R > 1.6 then
            Continue;
        N1 := Cos(X * 0.11 + Seed * 0.7) * Cos(Y * 0.09 - Seed * 0.3);
        N2 := Cos(X * 0.05 - Seed * 0.2) * Cos(Y * 0.07 + Seed * 0.5);
        Edge := 1 / (1 + Exp(6 * (R - 0.85 - 0.18 * N1 - 0.12 * N2)));
        Mask := Edge * (0.75 + 0.25 * N1);
        if Mask <= 0.002 then
            Continue;
        PR := Img.PixelRed[X, Y];
        PG := Img.PixelGreen[X, Y];
        PB := Img.PixelBlue[X, Y];
        A := Dark * Mask;
        PR := PR * (1 - A) + ChromaAmt * 255 * Mask * 0.55;
        PG := PG * (1 - A) - ChromaAmt * 255 * Mask * 0.10;
        PB := PB * (1 - A) - ChromaAmt * 255 * Mask * 0.35;
        Img.PixelRed[X, Y] := ClampB(PR);
        Img.PixelGreen[X, Y] := ClampB(PG);
        Img.PixelBlue[X, Y] := ClampB(PB);
      end;
end;

procedure FabPlantHole(var Img: TMRaster; const Cx, Cy, Rad: Integer; const Seed: Integer);
var
  X, Y, W, H: Integer;
  R, Edge, Mask, N1, Back: Single;
  PR, PG, PB: Single;
begin
  W := Img.Width;
  H := Img.Height;
  Back := 42 + 20 * Frac(Seed * 0.37);
  for Y := Max(0, Cy - Rad * 2) to Min(H - 1, Cy + Rad * 2) do
    for X := Max(0, Cx - Rad * 2) to Min(W - 1, Cx + Rad * 2) do
      begin
        R := Sqrt(Sqr(X - Cx) + Sqr(Y - Cy)) / Rad;
        if R > 1.3 then
            Continue;
        N1 := Cos(X * 0.31 + Seed) * Cos(Y * 0.27 - Seed) +
          Cos(X * 0.13 - Seed * 2) * Cos(Y * 0.17 + Seed);
        Edge := 1 / (1 + Exp(9 * (R - 0.92 - 0.08 * N1)));
        Mask := Edge;
        if Mask <= 0.002 then
            Continue;
        PR := Img.PixelRed[X, Y];
        PG := Img.PixelGreen[X, Y];
        PB := Img.PixelBlue[X, Y];
        { what shows through is a backing, which is smooth: a hole does not
          carry the weave, and that is precisely what is detected }
        PR := PR * (1 - Mask) + (Back + 1.5 * N1) * Mask;
        PG := PG * (1 - Mask) + (Back + 1.2 * N1) * Mask;
        PB := PB * (1 - Mask) + (Back + 0.9 * N1) * Mask;
        Img.PixelRed[X, Y] := ClampB(PR);
        Img.PixelGreen[X, Y] := ClampB(PG);
        Img.PixelBlue[X, Y] := ClampB(PB);
      end;
end;

procedure FabPlantLine(var Img: TMRaster; const X1, Y1, X2, Y2: Integer;
  const Bright: Single);
var
  X, Y, W, H: Integer;
  Dx, Dy, L, Across, Along, Shade: Single;
begin
  W := Img.Width;
  H := Img.Height;
  L := Sqrt(Sqr(X2 - X1) + Sqr(Y2 - Y1));
  if L < 1 then
      Exit;
  Dx := (X2 - X1) / L;
  Dy := (Y2 - Y1) / L;
  { one pass over the box, one evaluation per pixel: walking the segment and
    stamping a kernel at every step would add the same pixel four or five times
    and burn the profile into saturated white and black }
  for Y := Max(0, Min(Y1, Y2) - 3) to Min(H - 1, Max(Y1, Y2) + 3) do
    for X := Max(0, Min(X1, X2) - 3) to Min(W - 1, Max(X1, X2) + 3) do
      begin
        Across := (X - X1) * (-Dy) + (Y - Y1) * Dx;
        Along := (X - X1) * Dx + (Y - Y1) * Dy;
        if (Along < -1) or (Along > L + 1) then
            Continue;
        if Abs(Across) > 2.5 then
            Continue;
        { a pulled thread is a *thin* ridge standing proud of the cloth, with
          its shadow on the far side: one bright line a pixel and a half wide,
          one dark line beside it.  Both are needed - a bright bar alone is a
          warp end, not a snag. }
        Shade := Bright * 255 * Exp(-Sqr(Across / 0.85)) -
          0.60 * Bright * 255 * Exp(-Sqr((Across + 1.5) / 0.75));
        if Abs(Shade) < 0.4 then
            Continue;
        Img.PixelRed[X, Y] := ClampB(Img.PixelRed[X, Y] + Shade);
        Img.PixelGreen[X, Y] := ClampB(Img.PixelGreen[X, Y] + Shade);
        Img.PixelBlue[X, Y] := ClampB(Img.PixelBlue[X, Y] + Shade * 0.95);
      end;
end;

procedure FabPlantBump(var Img: TMRaster; const Cx, Cy, Rad: Integer;
  const Depth: Single; const Sign: Integer);
var
  X, Y, W, H: Integer;
  R, Shade, Gx: Single;
begin
  W := Img.Width;
  H := Img.Height;
  for Y := Max(0, Cy - Rad) to Min(H - 1, Cy + Rad) do
    for X := Max(0, Cx - Rad) to Min(W - 1, Cx + Rad) do
      begin
        R := Sqrt(Sqr(X - Cx) + Sqr(Y - Cy)) / Rad;
        if R > 1 then
            Continue;
        Gx := (X - Cx) / Rad;
        Shade := 1 + Sign * Depth * Gx * Exp(-1.1 * R * R);
        Img.PixelRed[X, Y] := ClampB(Img.PixelRed[X, Y] * Shade);
        Img.PixelGreen[X, Y] := ClampB(Img.PixelGreen[X, Y] * Shade);
        Img.PixelBlue[X, Y] := ClampB(Img.PixelBlue[X, Y] * Shade);
      end;
end;

procedure FabPlantBand(var Img: TMRaster; const Y0, BandH: Integer; const Factor: Single);
var
  X, Y, W, H, SrcY, Reach: Integer;
  SrcF, FracY: Single;
  C0R, C0G, C0B, C1R, C1G, C1B: Byte;
  BR, BG, BB: array of Byte;
begin
  W := Img.Width;
  H := Img.Height;
  { the pick density inside the band changes by Factor: the same cloth is read
    at a different row pitch, which is exactly what a thin or thick place is.
    the source rows are copied out first.  read in place, bottom row upwards,
    every row took a copy of a row the same loop had already rewritten: a
    stretch above one measured as a one percent pitch change on plain cotton,
    a frame that claimed a thin place and did not hold one (FabMask2). }
  Reach := Ceil((BandH - 1) * Factor) + 2;
  if Y0 + Reach > H - 1 then
      Reach := H - 1 - Y0;
  if Reach < 1 then
      Exit;
  SetLength(BR, (Reach + 1) * W);
  SetLength(BG, (Reach + 1) * W);
  SetLength(BB, (Reach + 1) * W);
  for Y := 0 to Reach do
    for X := 0 to W - 1 do
      begin
        BR[Y * W + X] := Img.PixelRed[X, Y0 + Y];
        BG[Y * W + X] := Img.PixelGreen[X, Y0 + Y];
        BB[Y * W + X] := Img.PixelBlue[X, Y0 + Y];
      end;
  for Y := Y0 + BandH - 1 downto Y0 do
    begin
      SrcF := (Y - Y0) * Factor;
      SrcY := Floor(SrcF);
      FracY := SrcF - SrcY;
      if SrcY + 1 > Reach then
          Continue;
      for X := 0 to W - 1 do
        begin
          C0R := BR[SrcY * W + X];
          C0G := BG[SrcY * W + X];
          C0B := BB[SrcY * W + X];
          C1R := BR[(SrcY + 1) * W + X];
          C1G := BG[(SrcY + 1) * W + X];
          C1B := BB[(SrcY + 1) * W + X];
          Img.PixelRed[X, Y] := ClampB(C0R + (C1R - C0R) * FracY);
          Img.PixelGreen[X, Y] := ClampB(C0G + (C1G - C0G) * FracY);
          Img.PixelBlue[X, Y] := ClampB(C0B + (C1B - C0B) * FracY);
        end;
    end;
end;

procedure FabPlantSpeck(var Img: TMRaster; const Cx, Cy, Rad: Integer; const Bright: Single);
var
  X, Y, W, H: Integer;
  R, Mask, PR: Single;
begin
  W := Img.Width;
  H := Img.Height;
  for Y := Max(0, Cy - Rad * 2) to Min(H - 1, Cy + Rad * 2) do
    for X := Max(0, Cx - Rad * 2) to Min(W - 1, Cx + Rad * 2) do
      begin
        R := Sqrt(Sqr(X - Cx) + Sqr(Y - Cy)) / Max(1, Rad);
        if R > 2 then
            Continue;
        Mask := Exp(-Sqr(R) * 2.4);
        PR := Bright * 255 * Mask;
        Img.PixelRed[X, Y] := ClampB(Img.PixelRed[X, Y] + PR);
        Img.PixelGreen[X, Y] := ClampB(Img.PixelGreen[X, Y] + PR);
        Img.PixelBlue[X, Y] := ClampB(Img.PixelBlue[X, Y] + PR);
      end;
end;

end.

