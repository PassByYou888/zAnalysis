unit Z.Industry.Inspect;

{
  Visual inspection economics.

  The question this unit answers is not "how accurate is the model" but
  "at which cut-off does the line make the most money".  A vision station
  trades two mistakes against each other: a good part sent to scrap, and a
  real defect sent to the customer.  Everything below is arranged so that
  both mistakes carry a price and the cut-off falls out of the arithmetic.

  Pipeline modelled here (small on purpose, no image library involved):
    texture patch -> 3x3 binomial blur -> absolute difference against the
    golden template -> peak residual.  Sobel magnitude is kept as a second
    feature, because a stain and a scratch can share a residual peak but not
    a gradient profile.

  Scores are treated as normal: N(0,1) for good parts, N(d',1) for defects.
  That is the classic equal-variance signal detection model; it makes the
  receiver operating curve analytic instead of empirical, so a threshold can
  be priced without re-running the line.

  All comments in English; the demo is allowed to speak Chinese.

  Author: Z library, industry extension.
}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math;

const
  InAnnualDays = 250.0;

type
  { Row major gray image, values nominally 0..1.  Dynamic array inside a record
    keeps the type copy-free (reference counted) for const parameters. }
  TInImage = record
    Width: Integer;
    Height: Integer;
    Data: array of Double;
    Valid: Boolean;
    Message: string;
  end;

  { Features of one patch against the golden template. }
  TInPatchStats = record
    Residual: Double;   { peak |blur(patch) - blur(template)| }
    Gradient: Double;   { peak Sobel magnitude }
    Contrast: Double;   { standard deviation of the raw patch }
    Valid: Boolean;
    Message: string;
  end;

  TInRocPoint = record
    Threshold: Double;
    Detection: Double;    { P(score > t | defect) }
    FalseAlarm: Double;   { P(score > t | good) }
  end;

  TInRocArray = array of TInRocPoint;

  TInInspectEcon = record
    ManualLabor: Double;      { labor spent looking, per day }
    ManualMissCost: Double;   { defects the eye let through, per day }
    ManualTotal: Double;
    AoiMachine: Double;       { machine time, depreciation and maintenance }
    AoiReviewLabor: Double;   { people looking at the parts the station flagged }
    AoiScrap: Double;         { good parts scrapped on a false alarm }
    AoiMiss: Double;
    AoiTotal: Double;
    SavingDaily: Double;
    SavingYearly: Double;
    SavingPct: Double;
    GoodScrapped: Double;     { units per day }
    DefectsMissed: Double;    { units per day }
    Valid: Boolean;
    Verdict: string;
  end;

{ --- images ------------------------------------------------------------- }

function InImageMake(const W, H: Integer): TInImage;
procedure InImageSet(var Img: TInImage; const X, Y: Integer; const V: Double);
function InImageGet(const Img: TInImage; const X, Y: Integer): Double;
function InImageValid(const Img: TInImage): Boolean;

{ Deterministic pseudo texture: slow vertical stripes plus low amplitude noise.
  Same seed, same patch, every run. }
procedure InMakeTexture(var Img: TInImage; const Seed: Cardinal;
  const Period, Amplitude: Double);

{ A scratch is a thin dark line; a stain is a soft round blot.  Both are drawn
  in place so the caller keeps one buffer per case. }
procedure InAddScratch(var Img: TInImage; const X0, Y0, X1, Y1: Integer;
  const Depth: Double);
procedure InAddStain(var Img: TInImage; const CX, CY, Radius: Integer;
  const Delta: Double);

{ 3x3 binomial [1 2 1] separable blur, clamped at the border. }
function InBlur3(const Img: TInImage): TInImage;
{ Sobel magnitude, same size, clamped borders. }
function InSobel(const Img: TInImage): TInImage;

function InMeanStd(const Img: TInImage; out Mean, Std: Double): Boolean;

{ Peak absolute difference between the blurred patch and the blurred template.
  Blurring first is what makes a one pixel scratch survive resampling and
  a single hot pixel not trigger the station. }
function InResidualPeak(const Img, Template: TInImage): Double;
function InGradientPeak(const Img: TInImage): Double;
function InScorePatch(const Img, Template: TInImage;
  out Stats: TInPatchStats): Boolean;

{ --- signal detection --------------------------------------------------- }

{ Standard normal CDF through the Abramowitz-Stegun 7.1.25 erf,
  error below 3e-7 - enough for money, not enough to pretend it
  is exact. }
function InNormalCdf(const Z: Double): Double;

function InNormalPdf(const Z: Double): Double;

function InRocAt(const Threshold, DPrime: Double;
  out Detection, FalseAlarm: Double): Boolean;
function InAlarmRate(const Threshold, DPrime, DefectRate: Double): Double;
function InRocCurve(const DPrime: Double; const Points: Integer): TInRocArray;

{ Expected cost per unit inspected at a given cut-off:
  good parts flagged (scrapped) plus defects let through (claimed). }
function InThresholdCost(const Threshold, DPrime, DefectRate,
  CostFalseAlarm, CostMiss: Double): Double;

{ Closed form of the cost optimum.  With equal variances the log likelihood
  ratio is linear, so the minimum sits at
    t = d'/2 + ln(((1-p) * Cfa) / (p * Cmiss)) / d'
  The grid search exists to check this, not to replace it. }
function InOptimalThresholdClosed(const DPrime, DefectRate, CostFalseAlarm,
  CostMiss: Double): Double;
function InOptimalThreshold(const DPrime, DefectRate, CostFalseAlarm,
  CostMiss: Double; out BestCost: Double): Double;

{ --- the money ---------------------------------------------------------- }

{ Manual: every unit looked at by a person, with a stated human detection rate.
  Vision: machine time for every unit, people only review the flagged ones,
  good parts on a false alarm are scrapped, defects still missed are claimed. }
function InInspectEconomics(const UnitsPerDay, ManualSeconds, ReviewSeconds,
  LaborPerHour, DefectRate, ManualDetection, AoiDetection, AoiFalseAlarm,
  ScrapCost, MissCost, MachineCostPerDay: Double): TInInspectEcon;

implementation

function InFail(var Img: TInImage; const Msg: string): Boolean;
begin
  Img.Valid := False;
  Img.Message := Msg;
  Result := False;
end;

function InImageMake(const W, H: Integer): TInImage;
begin
  Result.Width := W;
  Result.Height := H;
  Result.Valid := (W > 1) and (H > 1);
  Result.Message := '';
  if not Result.Valid then
    begin
      Result.Message := Format('bad size %dx%d', [W, H]);
      Exit;
    end;
  SetLength(Result.Data, W * H);
end;

procedure InImageSet(var Img: TInImage; const X, Y: Integer; const V: Double);
begin
  if (X < 0) or (Y < 0) or (X >= Img.Width) or (Y >= Img.Height) then
    Exit;
  Img.Data[Y * Img.Width + X] := V;
end;

function InImageGet(const Img: TInImage; const X, Y: Integer): Double;
var
  CX, CY: Integer;
begin
  { Clamp instead of failing: the blur and Sobel kernels run off the border. }
  CX := X;
  CY := Y;
  if CX < 0 then CX := 0;
  if CY < 0 then CY := 0;
  if CX > Img.Width - 1 then CX := Img.Width - 1;
  if CY > Img.Height - 1 then CY := Img.Height - 1;
  Result := Img.Data[CY * Img.Width + CX];
end;

function InImageValid(const Img: TInImage): Boolean;
begin
  Result := Img.Valid and (Img.Width > 1) and (Img.Height > 1) and
    (Length(Img.Data) = Img.Width * Img.Height);
end;

{ Linear congruential generator, 32 bit, deterministic across platforms. }
function InNextNoise(var Seed: Cardinal): Double;
begin
  Seed := Seed * 1103515245 + 12345;
  Result := ((Seed shr 16) and $7FFF) / 32768.0 - 0.5;
end;

procedure InMakeTexture(var Img: TInImage; const Seed: Cardinal;
  const Period, Amplitude: Double);
var
  X, Y: Integer;
  S: Cardinal;
  Phase, V: Double;
begin
  if not InImageValid(Img) then
    Exit;
  S := Seed;
  for Y := 0 to Img.Height - 1 do
    for X := 0 to Img.Width - 1 do
      begin
        Phase := 2 * Pi * X / Period;
        V := 0.55 + Amplitude * Sin(Phase) + 0.015 * InNextNoise(S);
        Img.Data[Y * Img.Width + X] := V;
      end;
end;

procedure InAddScratch(var Img: TInImage; const X0, Y0, X1, Y1: Integer;
  const Depth: Double);
var
  DX, DY, Steps, I, X, Y, Thick, T: Integer;
  FX, FY: Double;
begin
  if not InImageValid(Img) then
    Exit;
  DX := X1 - X0;
  DY := Y1 - Y0;
  Steps := Max(Abs(DX), Abs(DY));
  if Steps < 1 then
    Steps := 1;
  for I := 0 to Steps do
    begin
      FX := X0 + DX * I / Steps;
      FY := Y0 + DY * I / Steps;
      { Two pixel width: a one pixel line disappears under a 3x3 blur. }
      for Thick := 0 to 1 do
        for T := 0 to 1 do
          begin
            X := Round(FX) + Thick;
            Y := Round(FY) + T;
            InImageSet(Img, X, Y, InImageGet(Img, X, Y) - Depth);
          end;
    end;
end;

procedure InAddStain(var Img: TInImage; const CX, CY, Radius: Integer;
  const Delta: Double);
var
  X, Y, DX, DY: Integer;
  R2, D2: Double;
begin
  if not InImageValid(Img) then
    Exit;
  R2 := Radius * Radius;
  for Y := CY - Radius to CY + Radius do
    for X := CX - Radius to CX + Radius do
      begin
        DX := X - CX;
        DY := Y - CY;
        D2 := DX * DX + DY * DY;
        if D2 <= R2 then
          InImageSet(Img, X, Y, InImageGet(Img, X, Y) - Delta *
            (1 - D2 / R2));
      end;
end;

function InBlur3(const Img: TInImage): TInImage;
const
  K: array[0..2] of Double = (1, 2, 1);
var
  X, Y, I, J: Integer;
  Sum, W: Double;
begin
  Result := InImageMake(Img.Width, Img.Height);
  if not InImageValid(Img) then
    begin
      InFail(Result, 'blur on invalid image');
      Exit;
    end;
  for Y := 0 to Img.Height - 1 do
    for X := 0 to Img.Width - 1 do
      begin
        Sum := 0;
        W := 0;
        for J := -1 to 1 do
          for I := -1 to 1 do
            begin
              Sum := Sum + K[I + 1] * K[J + 1] * InImageGet(Img, X + I, Y + J);
              W := W + K[I + 1] * K[J + 1];
            end;
        Result.Data[Y * Result.Width + X] := Sum / W;
      end;
end;

function InSobel(const Img: TInImage): TInImage;
var
  X, Y: Integer;
  SX, SY: Double;
begin
  Result := InImageMake(Img.Width, Img.Height);
  if not InImageValid(Img) then
    begin
      InFail(Result, 'sobel on invalid image');
      Exit;
    end;
  for Y := 0 to Img.Height - 1 do
    for X := 0 to Img.Width - 1 do
      begin
        SX := InImageGet(Img, X + 1, Y - 1) + 2 * InImageGet(Img, X + 1, Y)
          + InImageGet(Img, X + 1, Y + 1)
          - InImageGet(Img, X - 1, Y - 1) - 2 * InImageGet(Img, X - 1, Y)
          - InImageGet(Img, X - 1, Y + 1);
        SY := InImageGet(Img, X - 1, Y + 1) + 2 * InImageGet(Img, X, Y + 1)
          + InImageGet(Img, X + 1, Y + 1)
          - InImageGet(Img, X - 1, Y - 1) - 2 * InImageGet(Img, X, Y - 1)
          - InImageGet(Img, X + 1, Y - 1);
        Result.Data[Y * Result.Width + X] := Sqrt(SX * SX + SY * SY);
      end;
end;

function InMeanStd(const Img: TInImage; out Mean, Std: Double): Boolean;
var
  I, N: Integer;
  Sum, Sq: Double;
begin
  Mean := 0;
  Std := 0;
  Result := InImageValid(Img);
  if not Result then
    Exit;
  N := Img.Width * Img.Height;
  Sum := 0;
  Sq := 0;
  for I := 0 to N - 1 do
    begin
      Sum := Sum + Img.Data[I];
      Sq := Sq + Img.Data[I] * Img.Data[I];
    end;
  Mean := Sum / N;
  Std := Sqrt(Max(0, Sq / N - Mean * Mean));
end;

function InResidualPeak(const Img, Template: TInImage): Double;
var
  A, B: TInImage;
  X, Y: Integer;
  D, Peak: Double;
begin
  Result := -1;
  if (not InImageValid(Img)) or (not InImageValid(Template)) then
    Exit;
  if (Img.Width <> Template.Width) or (Img.Height <> Template.Height) then
    Exit;
  A := InBlur3(Img);
  B := InBlur3(Template);
  Peak := 0;
  for Y := 0 to Img.Height - 1 do
    for X := 0 to Img.Width - 1 do
      begin
        D := Abs(A.Data[Y * A.Width + X] - B.Data[Y * B.Width + X]);
        if D > Peak then
          Peak := D;
      end;
  Result := Peak;
end;

function InGradientPeak(const Img: TInImage): Double;
var
  S: TInImage;
  I, N: Integer;
begin
  Result := -1;
  if not InImageValid(Img) then
    Exit;
  S := InSobel(Img);
  Result := 0;
  N := S.Width * S.Height;
  for I := 0 to N - 1 do
    if S.Data[I] > Result then
      Result := S.Data[I];
end;

function InScorePatch(const Img, Template: TInImage;
  out Stats: TInPatchStats): Boolean;
var
  M, S: Double;
begin
  Stats.Residual := 0;
  Stats.Gradient := 0;
  Stats.Contrast := 0;
  Stats.Valid := False;
  Stats.Message := '';
  Result := InImageValid(Img) and InImageValid(Template) and
    (Img.Width = Template.Width) and (Img.Height = Template.Height);
  if not Result then
    begin
      Stats.Message := 'patch and template must be valid and the same size';
      Exit;
    end;
  Stats.Residual := InResidualPeak(Img, Template);
  Stats.Gradient := InGradientPeak(Img);
  InMeanStd(Img, M, S);
  Stats.Contrast := S;
  Stats.Valid := True;
  Result := True;
end;

{ --- signal detection --------------------------------------------------- }

function InNormalCdf(const Z: Double): Double;
const
  { Abramowitz-Stegun 7.1.25 polynomial evaluated by a plain chain; every
    bracketing level is written out because a folded version reads fine and
    computes the wrong number. }
  C1 = 0.0705230784; C2 = 0.0422820123; C3 = 0.0092705272;
  C4 = 0.0001520143; C5 = 0.0002765672; C6 = 0.0000430638;
var
  Sign, X, Denom, Power: Double;
begin
  Sign := 1;
  X := Z / Sqrt(2);
  if X < 0 then
    begin
      Sign := -1;
      X := -X;
    end;
  Denom := 1 + C1 * X + C2 * Sqr(X) + C3 * Sqr(X) * X + C4 * Sqr(Sqr(X))
    + C5 * Sqr(Sqr(X)) * X + C6 * Sqr(Sqr(X)) * Sqr(X);
  { ^16 by four squarings: no Power call, no precision surprises. }
  Power := Denom;
  Power := Sqr(Power);
  Power := Sqr(Power);
  Power := Sqr(Power);
  Power := Sqr(Power);
  if Power < 1E-12 then
    Power := 1E-12;
  Result := 0.5 * (1 + Sign * (1 - 1 / Power));
end;

function InNormalPdf(const Z: Double): Double;
begin
  Result := Exp(-Z * Z / 2) / Sqrt(2 * Pi);
end;

function InRocAt(const Threshold, DPrime: Double;
  out Detection, FalseAlarm: Double): Boolean;
begin
  Detection := 1 - InNormalCdf(Threshold - DPrime);
  FalseAlarm := 1 - InNormalCdf(Threshold);
  Result := True;
end;

function InAlarmRate(const Threshold, DPrime, DefectRate: Double): Double;
var
  Det, FA: Double;
begin
  InRocAt(Threshold, DPrime, Det, FA);
  Result := DefectRate * Det + (1 - DefectRate) * FA;
end;

function InRocCurve(const DPrime: Double; const Points: Integer): TInRocArray;
var
  I, N: Integer;
  T: Double;
begin
  N := Points;
  if N < 2 then
    N := 2;
  SetLength(Result, N);
  for I := 0 to N - 1 do
    begin
      { From d' + 4 (nothing passes) down to -4 (everything passes). }
      T := DPrime + 4 - 8 * I / (N - 1);
      Result[I].Threshold := T;
      InRocAt(T, DPrime, Result[I].Detection, Result[I].FalseAlarm);
    end;
end;

function InThresholdCost(const Threshold, DPrime, DefectRate,
  CostFalseAlarm, CostMiss: Double): Double;
var
  Det, FA: Double;
begin
  InRocAt(Threshold, DPrime, Det, FA);
  Result := (1 - DefectRate) * FA * CostFalseAlarm
    + DefectRate * (1 - Det) * CostMiss;
end;

function InOptimalThresholdClosed(const DPrime, DefectRate, CostFalseAlarm,
  CostMiss: Double): Double;
var
  Ratio: Double;
begin
  if DPrime <= 0 then
    begin
      { No separation: no price can make a cut-off informative. }
      Result := 0;
      Exit;
    end;
  Ratio := ((1 - DefectRate) * CostFalseAlarm) / (DefectRate * CostMiss);
  if Ratio <= 0 then
    begin
      Result := DPrime + 8;
      Exit;
    end;
  Result := DPrime / 2 + Ln(Ratio) / DPrime;
end;

function InOptimalThreshold(const DPrime, DefectRate, CostFalseAlarm,
  CostMiss: Double; out BestCost: Double): Double;
var
  I, Steps: Integer;
  Lo, Hi, T, C, BestT, G1, G2, G3: Double;
  F1: Double;
begin
  Steps := 2400;
  Lo := DPrime - 6;
  Hi := DPrime + 6;
  BestT := Lo;
  BestCost := InThresholdCost(Lo, DPrime, DefectRate, CostFalseAlarm, CostMiss);
  for I := 1 to Steps do
    begin
      T := Lo + (Hi - Lo) * I / Steps;
      C := InThresholdCost(T, DPrime, DefectRate, CostFalseAlarm, CostMiss);
      if C < BestCost then
        begin
          BestCost := C;
          BestT := T;
        end;
    end;
  { Golden section inside the winning cell, so the answer does not depend on
    the grid resolution. }
  G1 := BestT - (Hi - Lo) / Steps;
  G3 := BestT + (Hi - Lo) / Steps;
  G2 := G1 + 0.618 * (G3 - G1);
  while (G3 - G1) > 1E-7 do
    begin
      F1 := InThresholdCost(G2, DPrime, DefectRate, CostFalseAlarm, CostMiss);
      if F1 < InThresholdCost(G2 + 0.618 * (G3 - G2), DPrime, DefectRate,
        CostFalseAlarm, CostMiss) then
        G3 := G2 + 0.618 * (G3 - G2)
      else
        G1 := G2;
      G2 := G1 + 0.618 * (G3 - G1);
    end;
  BestT := (G1 + G3) / 2;
  BestCost := InThresholdCost(BestT, DPrime, DefectRate, CostFalseAlarm,
    CostMiss);
  Result := BestT;
end;

{ --- the money ---------------------------------------------------------- }

function InInspectEconomics(const UnitsPerDay, ManualSeconds, ReviewSeconds,
  LaborPerHour, DefectRate, ManualDetection, AoiDetection, AoiFalseAlarm,
  ScrapCost, MissCost, MachineCostPerDay: Double): TInInspectEcon;
var
  DefectsPerDay, GoodPerDay: Double;
  Guard: Double;
begin
  Result := Default(TInInspectEcon);
  if UnitsPerDay <= 0 then
    begin
      Result.Verdict := 'no volume, no bill';
      Exit;
    end;
  Guard := LaborPerHour;
  if Guard <= 0 then
    Guard := 1;

  DefectsPerDay := UnitsPerDay * DefectRate;
  GoodPerDay := UnitsPerDay - DefectsPerDay;

  { Manual line: labor for every unit, claims for what the eye misses. }
  Result.ManualLabor := UnitsPerDay * ManualSeconds / 3600 * Guard;
  Result.ManualMissCost := DefectsPerDay * (1 - ManualDetection) * MissCost;
  Result.ManualTotal := Result.ManualLabor + Result.ManualMissCost;

  { Vision line: machine time on all units, people on the flagged ones. }
  Result.AoiMachine := MachineCostPerDay;
  Result.GoodScrapped := GoodPerDay * AoiFalseAlarm;
  Result.DefectsMissed := DefectsPerDay * (1 - AoiDetection);
  Result.AoiReviewLabor := (GoodPerDay * AoiFalseAlarm
    + DefectsPerDay * AoiDetection) * ReviewSeconds / 3600 * Guard;
  Result.AoiScrap := Result.GoodScrapped * ScrapCost;
  Result.AoiMiss := Result.DefectsMissed * MissCost;
  Result.AoiTotal := Result.AoiMachine + Result.AoiReviewLabor + Result.AoiScrap
    + Result.AoiMiss;

  Result.SavingDaily := Result.ManualTotal - Result.AoiTotal;
  Result.SavingYearly := Result.SavingDaily * InAnnualDays;
  if Result.ManualTotal > 0 then
    Result.SavingPct := Result.SavingDaily / Result.ManualTotal
  else
    Result.SavingPct := 0;

  Result.Valid := True;
  if Result.SavingDaily > 0 then
    Result.Verdict := Format('%.0f%% of the manual bill', [Result.SavingPct * 100])
  else
    Result.Verdict := 'the station costs more than the people it replaces';
end;

end.
