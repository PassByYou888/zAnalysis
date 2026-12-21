unit _340_ColdScene;

{

  340 - a week of freezer temperature, read as a grid instead of a weekly mean.

  Seven days by eight three-hour slots, fifty-six readings.  The week averages
  -17.1 against a spec of -18, which a report calls "a slight deviation".
  Meanwhile 13 of the 56 slots sat above the line - 39 hours of broken chain,
  peaking at -4.2 C on Wednesday midnight and again over the weekend.

  Two readings of the same week: the arithmetic mean spreads those hours over
  seven days and hides them; the mean kinetic temperature weights by Arrhenius
  and does not.  Loss is priced by the hour above the line, not by the mean.

  Ported from S:\Industry_Demo\_340_ColdChain\_340_ColdScene.pas.

  Port notes:
    * every physical constant below is a typed constant.  FPC gives an untyped
      real constant the Single type, and `Dh` / `GasR` sit inside the Arrhenius
      exponent, so the port would compute a slightly different MKT than the
      source and the preview would drift by a pixel on the two bars;
    * `Exp` / `Ln` come from Math, and `uses Windows` is gone, so `Math.Abs` is
      not shadowed.

}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math, Classes;

type
  TDay = record
    Name: string;
    MeanC, MinC, MaxC: Double;
    Exceed: Integer;
  end;

  TColdScene = class
  private
    FData: array [0 .. 6, 0 .. 7] of Double;
    FDays: array [0 .. 6] of TDay;
    FMeanC, FMinC, FMaxC, FMktC, FPeakC: Double;
    FPeakDay, FPeakSlot, FExceedSlots, FWorstDay: Integer;
    FExceedHours, FLossPct, FLossYuan: Double;
    FLog: TStringList;
    FFail: Integer;
    procedure Build;
    procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
    procedure Near(const AName: string; const AValue, AExpect, ATol: Double;
      const ADetail: string);
    procedure RunChecks;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Temp(const ADay, ASlot: Integer): Double;
    function LevelOf(const AValue: Double): Integer;
    function DayInfo(const AIndex: Integer): TDay;
    function DayName(const AIndex: Integer): string;
    function SlotHour(const ASlot: Integer): Integer;
    function Report: string;
    property MeanC: Double read FMeanC;
    property MktC: Double read FMktC;
    property PeakC: Double read FPeakC;
    property PeakDay: Integer read FPeakDay;
    property PeakSlot: Integer read FPeakSlot;
    property ExceedSlots: Integer read FExceedSlots;
    property ExceedHours: Double read FExceedHours;
    property WorstDay: Integer read FWorstDay;
    property LossPct: Double read FLossPct;
    property LossYuan: Double read FLossYuan;
    property FailCount: Integer read FFail;
  end;

implementation

const
  { typed on purpose - see the unit header }
  LimitC: Double = -18.0;
  PeakRuinC: Double = -8.0;
  SlotHours = 3;
  Dh: Double = 83144.0;
  GasR: Double = 8.314;
  HourlyLossPct: Double = 0.8;
  PeakPenaltyPct: Double = 20.0;
  GoodsValue: Double = 42000.0;

var
  DayNames: array [0 .. 6] of string = ('周一', '周二', '周三', '周四', '周五', '周六', '周日');

constructor TColdScene.Create;
begin
  inherited Create;
  FLog := TStringList.Create;
end;

destructor TColdScene.Destroy;
begin
  FLog.Free;
  inherited Destroy;
end;

procedure TColdScene.Build;
const
  G: array [0 .. 6, 0 .. 7] of Double = (
    (-18.6, -18.4, -18.9, -18.7, -18.5, -18.8, -19.0, -18.7),
    (-18.5, -18.3, -18.7, -18.9, -18.6, -18.4, -18.8, -19.1),
    (-4.2, -5.6, -7.1, -11.8, -14.6, -17.6, -18.3, -18.6),
    (-18.7, -18.5, -18.2, -18.6, -18.9, -18.4, -18.8, -18.3),
    (-18.4, -18.6, -18.1, -18.5, -18.7, -19.2, -18.9, -18.3),
    (-17.9, -17.4, -12.4, -11.6, -13.2, -16.1, -17.6, -18.2),
    (-18.5, -18.7, -18.3, -18.6, -18.4, -18.8, -18.2, -18.9));
var
  I, J, N: Integer;
  Sum, DaySum, Tk, Arr: Double;
begin
  for I := 0 to 6 do
    for J := 0 to 7 do
      FData[I, J] := G[I, J];

  FMeanC := 0;
  FMinC := 999;
  FMaxC := -999;
  FPeakC := -999;
  FPeakDay := 0;
  FPeakSlot := 0;
  FExceedSlots := 0;
  N := 0;
  Arr := 0;
  for I := 0 to 6 do
    begin
      FDays[I].Name := DayNames[I];
      DaySum := 0;
      FDays[I].MinC := 999;
      FDays[I].MaxC := -999;
      FDays[I].Exceed := 0;
      for J := 0 to 7 do
        begin
          Sum := FData[I, J];
          DaySum := DaySum + Sum;
          if Sum < FDays[I].MinC then FDays[I].MinC := Sum;
          if Sum > FDays[I].MaxC then FDays[I].MaxC := Sum;
          if Sum > LimitC then
            begin
              Inc(FDays[I].Exceed);
              Inc(FExceedSlots);
            end;
          if Sum > FPeakC then
            begin
              FPeakC := Sum;
              FPeakDay := I;
              FPeakSlot := J;
            end;
          if Sum < FMinC then FMinC := Sum;
          if Sum > FMaxC then FMaxC := Sum;
          FMeanC := FMeanC + Sum;
          { Kelvin, because the Arrhenius term is defined on it - the whole
            point of MKT is that 0 C is not a natural zero }
          Tk := Sum + 273.15;
          Arr := Arr + Exp(-Dh / (GasR * Tk));
          Inc(N);
        end;
      FDays[I].MeanC := DaySum / 8;
    end;
  FMeanC := FMeanC / N;
  Arr := Arr / N;
  FMktC := (Dh / GasR) / (-Ln(Arr)) - 273.15;
  FExceedHours := FExceedSlots * SlotHours;
  FLossPct := FExceedHours * HourlyLossPct;
  { the peak is priced apart: below -8 the tissue structure is gone, and no
    number of cold hours afterwards brings it back }
  if FPeakC > PeakRuinC then FLossPct := FLossPct + PeakPenaltyPct;
  if FLossPct > 100 then FLossPct := 100;
  FLossYuan := GoodsValue * FLossPct / 100;

  FWorstDay := 0;
  for I := 1 to 6 do
    if FDays[I].Exceed > FDays[FWorstDay].Exceed then FWorstDay := I;
end;

procedure TColdScene.Check(const AName: string; const AOk: Boolean;
  const ADetail: string);
begin
  if AOk then
    FLog.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      FLog.Add('FAIL  ' + AName + '  ' + ADetail);
      Inc(FFail);
    end;
end;

procedure TColdScene.Near(const AName: string; const AValue, AExpect,
  ATol: Double; const ADetail: string);
begin
  Check(AName, Abs(AValue - AExpect) <= ATol,
    Format('%s = %.3f (expect %.3f)', [ADetail, AValue, AExpect]));
end;

procedure TColdScene.RunChecks;
var
  I, J, Above, Grid: Integer;
  Second: TColdScene;
begin
  Grid := 0;
  for I := 0 to 6 do
    for J := 0 to 7 do
      Inc(Grid);

  Check('grid-shape', (Length(FDays) = 7) and (Grid = 56), '7 天 × 8 格');
  Near('peak-value', FPeakC, -4.2, 0.001, '最高温');
  Check('peak-on-wednesday', FPeakDay = 2, '周三');
  Check('peak-at-midnight', FPeakSlot = 0, '0 点档');
  Check('exceed-slots', FExceedSlots = 13, IntToStr(FExceedSlots) + ' 格');
  Check('wednesday-slots', FDays[2].Exceed = 6, '周三 6 格');
  Check('saturday-slots', FDays[5].Exceed = 7, '周六 7 格');
  Check('quiet-days', (FDays[0].Exceed = 0) and (FDays[1].Exceed = 0)
    and (FDays[3].Exceed = 0) and (FDays[4].Exceed = 0)
    and (FDays[6].Exceed = 0), '周一二四五日 全在界内');
  Check('worst-day', FWorstDay = 5, '周六最差（7 格）');
  Near('exceed-hours', FExceedHours, 39, 0.001, '越线小时');
  Near('mean-c', FMeanC, -17.261, 0.01, '周均');
  Check('mean-above-limit', FMeanC > LimitC,
    Format('%.2f > %.0f', [FMeanC, LimitC]));
  Check('mkt-warmer-than-mean', FMktC > FMeanC,
    Format('%.2f vs %.2f', [FMktC, FMeanC]));
  Check('mkt-gap', (FMktC - FMeanC) > 0.2,
    Format('MKT 比周均暖 %.2f 度', [FMktC - FMeanC]));
  Near('loss-pct', FLossPct, 51.2, 0.05, '货损率');
  Check('loss-uses-hours-not-mean', FLossPct > 20, Format('%.1f%%', [FLossPct]));
  Near('loss-yuan', FLossYuan, 21504, 1, '货损金额');
  Check('level-mapping', (LevelOf(-4.2) = 2) and (LevelOf(-12.4) = 1)
    and (LevelOf(-18.6) = 0), '2 / 1 / 0 三档');
  Above := 0;
  for I := 0 to 6 do
    for J := 0 to 7 do
      if FData[I, J] > LimitC then Inc(Above);
  Check('slots-counted-once', Above = FExceedSlots, IntToStr(Above) + ' 格');
  Near('min-c', FMinC, -19.2, 0.001, '最低');
  Check('day-means-below-limit', (FDays[0].MeanC < LimitC) and (FDays[2].MeanC > LimitC),
    Format('周一 %.1f ／ 周三 %.1f', [FDays[0].MeanC, FDays[2].MeanC]));

  { a second instance has to land on the same numbers: the table is a constant,
    so a difference here means the accumulator, not the data }
  Second := TColdScene.Create;
  try
    Second.Build;
    Check('deterministic', (Abs(Second.LossYuan - FLossYuan) < 1e-6)
      and (Abs(Second.MktC - FMktC) < 1e-9), '两次同值');
  finally
    Second.Free;
  end;
  Check('slot-hours', (SlotHour(0) = 0) and (SlotHour(7) = 21), '0 点到 21 点');
end;

procedure TColdScene.Prepare;
begin
  Build;
  RunChecks;
end;

function TColdScene.Temp(const ADay, ASlot: Integer): Double;
begin
  if (ADay >= 0) and (ADay <= 6) and (ASlot >= 0) and (ASlot <= 7) then
    Result := FData[ADay, ASlot]
  else
    Result := 0;
end;

function TColdScene.LevelOf(const AValue: Double): Integer;
begin
  if AValue > PeakRuinC then
    Result := 2
  else if AValue > LimitC then
    Result := 1
  else
    Result := 0;
end;

function TColdScene.DayInfo(const AIndex: Integer): TDay;
begin
  if (AIndex >= 0) and (AIndex <= 6) then
    Result := FDays[AIndex]
  else
    begin
      Result.Name := '';
      Result.MeanC := 0;
      Result.MinC := 0;
      Result.MaxC := 0;
      Result.Exceed := 0;
    end;
end;

function TColdScene.DayName(const AIndex: Integer): string;
begin
  if (AIndex >= 0) and (AIndex <= 6) then Result := DayNames[AIndex] else Result := '';
end;

function TColdScene.SlotHour(const ASlot: Integer): Integer;
begin
  Result := ASlot * SlotHours;
end;

function TColdScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d', [FLog.Count, FLog.Count - FFail, FFail])
    + ' 演示 _340_ColdChain' + sLineBreak + FLog.Text;
end;

end.
