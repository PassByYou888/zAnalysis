unit Z.Industry.Crack;

{
  Concrete crack width grading.

  A crack in a slab is one thing in the eye of an inspector and another thing
  in a specification: the acceptance rule does not look at the crack, it looks
  at the widest point of it.  Limit values of the GB 50204 kind are 0.20 mm for
  a member that may be left alone, 0.30 mm for one that has to be treated and
  0.40 mm beyond which the member is not accepted.

  This unit synthesises cracked patches with a known width profile, then reads
  the width back from the pixels.  Width is measured as ink weight: a column of
  the image is as wide as the amount of darkness in it, normalised so that a
  fully inked pixel counts as one pixel of width.  That keeps the reading sub
  pixel accurate, which matters because the three limits are only 0.10 mm
  apart and one pixel here is 0.05 mm.

  Everything here is deterministic: the same seed rebuilds the same crack.
}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Industry.Inspect;

type
  { three patches on one wall: sound, moderate, severe }
  TCrKind = (crFine, crModerate, crSevere);

  TCrGrade = (cgPass, cgTreat, cgStrengthen, cgReject);

  { what the synthesiser put there, before any measurement }
  TCrPlan = record
    LengthMm: Double;
    MaxWidthMm: Double;
    PeakAtMm: Double;
  end;

  TCrResult = record
    { pixels darker than the threshold }
    AreaPx: Double;
    { millimetres of crack, from the span of columns that carry ink }
    LengthMm: Double;
    { the number that the specification grades }
    MaxWidthMm: Double;
    MeanWidthMm: Double;
    { where along the crack the widest point sits }
    PeakAtMm: Double;
    { width sampled once per pixel column, millimetres }
    Profile: array of Double;
    ColumnMm: Double;
    Grade: TCrGrade;
  end;

  TCrCost = record
    Metres: Double;
    CostPass: Double;
    CostTreat: Double;
    CostStrengthen: Double;
    { treating every metre as if it were the worst kind }
    CostBlanket: Double;
    { treating each metre by its measured width }
    CostGraded: Double;
  end;

const
  CrW = 900;
  CrH = 600;
  { one pixel is fifty micrometres, so a 0.20 mm crack is four pixels wide }
  CrMmPerPx = 0.05;
  { sound concrete reads here; a crack is a hole in that surface }
  CrBase = 0.80;
  CrInk = 0.30;
  CrThreshold = 0.55;
  { components below this area are pitting, not a crack }
  CrMinArea = 60;

  { acceptance limits, millimetres }
  CrLimitTreat = 0.20;
  CrLimitStrengthen = 0.30;
  CrLimitReject = 0.40;

  { money, per metre of crack, by what has to be done to it }
  CrCostPerMPass = 180.0;
  CrCostPerMTreat = 420.0;
  CrCostPerMStrengthen = 900.0;

function CrKindName(const Kind: TCrKind): string;
function CrGradeName(const Grade: TCrGrade): string;
function CrGradeText(const Grade: TCrGrade): string;

function CrMakePatch(const Kind: TCrKind; const Seed: Cardinal;
  out Plan: TCrPlan): TInImage;
function CrMaskOf(const Img: TInImage; const Threshold: Double): TInImage;
{ how much of one pixel of width the ink at that pixel accounts for, 0..1 }
function CrInkWeight(const Value: Double): Double;
function CrResultOf(const Img: TInImage): TCrResult;
function CrGradeOf(const MaxWidthMm: Double): TCrGrade;
function CrCostOf(const Grade: TCrGrade): Double;
function CrAccount(const Metres, WidthMm: Double): TCrCost;

implementation

{ a deterministic generator, so the same seed rebuilds the same wall }
function RndNext(var S: Cardinal): Double;
begin
  S := S * 1103515245 + 12345;
  Result := ((S shr 16) and $7FFF) / 32768.0;
end;

function CrKindName(const Kind: TCrKind): string;
begin
  case Kind of
    crFine: Result := 'fine';
    crModerate: Result := 'moderate';
    crSevere: Result := 'severe';
  else
    Result := '?';
  end;
end;

function CrGradeName(const Grade: TCrGrade): string;
begin
  case Grade of
    cgPass: Result := 'pass';
    cgTreat: Result := 'treat';
    cgStrengthen: Result := 'strengthen';
    cgReject: Result := 'reject';
  else
    Result := '?';
  end;
end;

{ the same four grades, spelled the way the demo shows them }
function CrGradeText(const Grade: TCrGrade): string;
begin
  case Grade of
    cgPass: Result := '合格';
    cgTreat: Result := '封缝处理';
    cgStrengthen: Result := '加固';
    cgReject: Result := '不验收';
  else
    Result := '?';
  end;
end;

{ the planned widths: comfortably inside each grade, so a misread shows up }
function CrPlanOf(const Kind: TCrKind): TCrPlan;
begin
  Result.PeakAtMm := 24.0;
  case Kind of
    crFine:
      begin
        Result.LengthMm := 34.0;
        Result.MaxWidthMm := 0.18;
      end;
    crModerate:
      begin
        Result.LengthMm := 38.0;
        Result.MaxWidthMm := 0.27;
      end;
  else
    begin
      Result.LengthMm := 42.0;
      Result.MaxWidthMm := 0.52;
    end;
  end;
end;

{ a crack whose centre line drifts and whose width swells once near the middle:
  the swelling is the whole reason a photograph is not enough.  The edges are
  drawn with coverage, not as a hard step, so a four pixel crack keeps its
  fractional width. }
function CrMakePatch(const Kind: TCrKind; const Seed: Cardinal;
  out Plan: TCrPlan): TInImage;
var
  Grid: array of Double;
  S: Cardinal;
  X, Y, X0, X1: Integer;
  Phase1, Phase2, Amp1, Amp2, Cy, Half, Base, Peak, PeakX, Sigma, D: Double;
  Cov, Ink, Sound: Double;
  PlanLocal: TCrPlan;
begin
  PlanLocal := CrPlanOf(Kind);
  Plan := PlanLocal;

  SetLength(Grid, CrW * CrH);
  S := Seed;
  { sound concrete: a mid grey with a little aggregate grain }
  for Y := 0 to CrH - 1 do
    for X := 0 to CrW - 1 do
      Grid[Y * CrW + X] := CrBase + 0.03 * (RndNext(S) - 0.5)
        + 0.02 * Sin(X * 0.9 + Y * 1.3);

  X0 := 60;
  X1 := X0 + Round(PlanLocal.LengthMm / CrMmPerPx) - 1;

  Phase1 := RndNext(S) * 6.28;
  Phase2 := RndNext(S) * 6.28;
  Amp1 := 26.0;
  Amp2 := 9.0;
  Cy := CrH / 2;

  { the base width is a third of the peak, so the profile is not flat }
  Base := PlanLocal.MaxWidthMm * 0.33;
  Peak := PlanLocal.MaxWidthMm - Base;
  PeakX := X0 + PlanLocal.PeakAtMm / CrMmPerPx;
  Sigma := 9.0;

  for X := X0 to X1 do
    for Y := 0 to CrH - 1 do
      begin
        D := Abs(Y - (Cy + Amp1 * Sin(X / 38.0 + Phase1)
          + Amp2 * Sin(X / 11.0 + Phase2)));
        Half := (Base + Peak * Exp(-Sqr((X - PeakX) / Sigma))) / CrMmPerPx / 2;
        { coverage falls off over one pixel, so the band edge is fractional }
        Cov := Min(1.0, Max(0.0, Half + 0.5 - D));
        if Cov > 0 then
          begin
            Ink := CrInk + 0.05 * (RndNext(S) - 0.5);
            Sound := Grid[Y * CrW + X];
            Grid[Y * CrW + X] := Sound * (1 - Cov) + Ink * Cov;
          end;
      end;

  { one hairline branch, so the reader has something else to ignore }
  for X := X0 to X0 + 40 do
    for Y := 0 to CrH - 1 do
      begin
        D := Abs(Y - (Cy - 44 - (X - X0) * 0.9));
        Cov := Min(1.0, Max(0.0, 0.6 + 0.5 - D));
        if Cov > 0 then
          Grid[Y * CrW + X] := Grid[Y * CrW + X] * (1 - Cov) + CrInk * Cov;
      end;

  Result := InImageMake(CrW, CrH);
  if InImageValid(Result) then
    for X := 0 to CrW * CrH - 1 do
      Result.Data[X] := Grid[X];
end;

function CrMaskOf(const Img: TInImage; const Threshold: Double): TInImage;
var
  X, Y: Integer;
begin
  Result := InImageMake(Img.Width, Img.Height);
  if not (InImageValid(Img) and InImageValid(Result)) then
    Exit;
  for Y := 0 to Img.Height - 1 do
    for X := 0 to Img.Width - 1 do
      if Img.Data[Y * Img.Width + X] < Threshold then
        Result.Data[Y * Img.Width + X] := 1.0
      else
        Result.Data[Y * Img.Width + X] := 0.0;
end;

{ a fully inked pixel accounts for one pixel of width, a half inked one for
  half; this is what makes the reading sub pixel accurate }
function CrInkWeight(const Value: Double): Double;
begin
  Result := (CrBase - Value) / (CrBase - CrInk);
  if Result < 0 then
    Result := 0
  else if Result > 1 then
    Result := 1;
end;

function CrGradeOf(const MaxWidthMm: Double): TCrGrade;
begin
  if MaxWidthMm <= CrLimitTreat then
    Result := cgPass
  else if MaxWidthMm <= CrLimitStrengthen then
    Result := cgTreat
  else if MaxWidthMm <= CrLimitReject then
    Result := cgStrengthen
  else
    Result := cgReject;
end;

function CrCostOf(const Grade: TCrGrade): Double;
begin
  case Grade of
    cgPass: Result := CrCostPerMPass;
    cgTreat: Result := CrCostPerMTreat;
    cgStrengthen, cgReject: Result := CrCostPerMStrengthen;
  else
    Result := CrCostPerMTreat;
  end;
end;

function CrResultOf(const Img: TInImage): TCrResult;
var
  Mask: TInImage;
  X, Y, X0, X1, PeakIdx: Integer;
  Area, ColInk, SumWidth, MaxWidth: Double;
begin
  Result := Default(TCrResult);
  Result.ColumnMm := CrMmPerPx;
  Mask := CrMaskOf(Img, CrThreshold);
  if not InImageValid(Mask) then
    Exit;

  X0 := -1;
  X1 := -1;
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      if Mask.Data[Y * Mask.Width + X] > 0.5 then
        begin
          if (X0 < 0) or (X < X0) then
            X0 := X;
          if X > X1 then
            X1 := X;
        end;
  if X0 < 0 then
    Exit;

  Area := 0;
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      if Mask.Data[Y * Mask.Width + X] > 0.5 then
        Area := Area + 1;
  if Area < CrMinArea then
    Exit;

  { width per column: the ink in that column, counted only where the mask
    says there is a crack }
  SetLength(Result.Profile, (X1 - X0) + 1);
  SumWidth := 0;
  MaxWidth := 0;
  PeakIdx := 0;
  for X := X0 to X1 do
    begin
      ColInk := 0;
      for Y := 0 to Mask.Height - 1 do
        if Mask.Data[Y * Mask.Width + X] > 0.5 then
          ColInk := ColInk + CrInkWeight(Img.Data[Y * Mask.Width + X]);
      Result.Profile[X - X0] := ColInk * CrMmPerPx;
      SumWidth := SumWidth + Result.Profile[X - X0];
      if Result.Profile[X - X0] > MaxWidth then
        begin
          MaxWidth := Result.Profile[X - X0];
          PeakIdx := X - X0;
        end;
    end;

  Result.AreaPx := Area;
  Result.LengthMm := ((X1 - X0) + 1) * CrMmPerPx;
  Result.MaxWidthMm := MaxWidth;
  Result.MeanWidthMm := SumWidth / ((X1 - X0) + 1);
  Result.PeakAtMm := PeakIdx * CrMmPerPx;
  Result.Grade := CrGradeOf(Result.MaxWidthMm);
end;

function CrAccount(const Metres, WidthMm: Double): TCrCost;
var
  Grade: TCrGrade;
begin
  Result := Default(TCrCost);
  Result.Metres := Metres;
  Grade := CrGradeOf(WidthMm);
  Result.CostPass := Metres * CrCostPerMPass;
  Result.CostTreat := Metres * CrCostPerMTreat;
  Result.CostStrengthen := Metres * CrCostPerMStrengthen;
  { the crew that only has a photograph treats everything as the worst case }
  Result.CostBlanket := Metres * CrCostPerMStrengthen;
  Result.CostGraded := Metres * CrCostOf(Grade);
end;

initialization

end.
