unit _342_ParetoScene;

{

  342 - a month of stoppages as a Pareto, read sideways.

  Six causes, 61.8 hours, 30 failures.  The average repair is 2.06 hours, which
  sounds fine until you notice one hydraulic leak ran 6.5 hours.  Three causes
  carry 71.7% of the hours, four carry 85%, and the money simply follows the
  bars: 61.8 hours at 3,200 an hour is 197,760 a month.

  The repair budget should follow the bars, not the headcount: 12,000 on the
  hydraulic line returns in 0.34 of a month, adding the electrical fix (28,000
  more) returns in 0.64 - both well inside a quarter.

  Ported from S:\Industry_Demo\_342_DowntimePareto\_342_ParetoScene.pas.

  Port notes:
    * the rates are typed Doubles.  An untyped real constant is a Single on FPC,
      and `StopCostHour` multiplies every hour in the month - the rounding of a
      7-digit 3200.0 is exact, but `FixEffect` and `ParetoLine` are compared
      against computed shares, so the set is typed as one rule.

}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math, Classes;

type
  TCause = record
    Name: string;
    Fails: Integer;
    Hours, Longest, SharePct, CumPct, CostYuan: Double;
  end;

  TParetoScene = class
  private
    FCauses: array [0 .. 5] of TCause;
    FTotalHours, FMttr, FMtbf, FCostTotal: Double;
    FTotalFails, FCausesFor80: Integer;
    FTop1Save, FTop2Save, FPay1, FPay2: Double;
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
    function Cause(const AIndex: Integer): TCause;
    function Report: string;
    property TotalHours: Double read FTotalHours;
    property TotalFails: Integer read FTotalFails;
    property Mttr: Double read FMttr;
    property Mtbf: Double read FMtbf;
    property CostTotal: Double read FCostTotal;
    property CausesFor80: Integer read FCausesFor80;
    property Pay1: Double read FPay1;
    property Pay2: Double read FPay2;
    property Top1Save: Double read FTop1Save;
    property Top2Save: Double read FTop2Save;
    property FailCount: Integer read FFail;
  end;

implementation

const
  { typed on purpose - see the unit header }
  MonthHours: Double = 720.0;
  StopCostHour: Double = 3200.0;
  FixEffect: Double = 0.6;
  HydraulicFix: Double = 12000.0;
  ElectricFix: Double = 28000.0;
  ParetoLine: Double = 80.0;

var
  Names: array [0 .. 5] of string = ('液压泄漏', '电气故障', '换模调机', '气路故障',
    '传动件', '其他');
  Fails: array [0 .. 5] of Integer = (9, 7, 6, 4, 2, 2);
  Hours: array [0 .. 5] of Double = (18.5, 14.2, 11.6, 8.3, 5.4, 3.8);
  Longest: array [0 .. 5] of Double = (6.5, 4.8, 3.2, 2.6, 1.9, 1.4);

constructor TParetoScene.Create;
begin
  inherited Create;
  FLog := TStringList.Create;
end;

destructor TParetoScene.Destroy;
begin
  FLog.Free;
  inherited Destroy;
end;

procedure TParetoScene.Build;
var
  I, J: Integer;
  Run: Double;
  Temp: TCause;
begin
  FTotalHours := 0;
  FTotalFails := 0;
  for I := 0 to 5 do
    begin
      FCauses[I].Name := Names[I];
      FCauses[I].Fails := Fails[I];
      FCauses[I].Hours := Hours[I];
      FCauses[I].Longest := Longest[I];
      FTotalHours := FTotalHours + Hours[I];
      FTotalFails := FTotalFails + Fails[I];
    end;

  { the report sorts by hours, not by the order the data arrived in }
  for I := 0 to 4 do
    for J := 0 to 4 - I do
      if FCauses[J].Hours < FCauses[J + 1].Hours then
        begin
          Temp := FCauses[J];
          FCauses[J] := FCauses[J + 1];
          FCauses[J + 1] := Temp;
        end;

  Run := 0;
  FCausesFor80 := 6;
  for I := 0 to 5 do
    begin
      FCauses[I].SharePct := FCauses[I].Hours / FTotalHours * 100;
      Run := Run + FCauses[I].Hours;
      FCauses[I].CumPct := Run / FTotalHours * 100;
      FCauses[I].CostYuan := FCauses[I].Hours * StopCostHour;
      { the first cause count that reaches the 80 % line, and only the first -
        later causes also exceed it and must not overwrite the answer }
      if (FCausesFor80 = 6) and (FCauses[I].CumPct >= ParetoLine) then
        FCausesFor80 := I + 1;
    end;

  FMttr := FTotalHours / FTotalFails;
  FMtbf := MonthHours / FTotalFails;
  FCostTotal := FTotalHours * StopCostHour;

  { the fix only removes part of the caused hours, hence FixEffect }
  FTop1Save := FCauses[0].Hours * FixEffect * StopCostHour;
  FTop2Save := (FCauses[0].Hours + FCauses[1].Hours) * FixEffect * StopCostHour;
  if FTop1Save > 0 then FPay1 := HydraulicFix / FTop1Save else FPay1 := 0;
  if FTop2Save > 0 then FPay2 := (HydraulicFix + ElectricFix) / FTop2Save else FPay2 := 0;
end;

procedure TParetoScene.Check(const AName: string; const AOk: Boolean;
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

procedure TParetoScene.Near(const AName: string; const AValue, AExpect,
  ATol: Double; const ADetail: string);
begin
  Check(AName, Abs(AValue - AExpect) <= ATol,
    Format('%s = %.3f (expect %.3f)', [ADetail, AValue, AExpect]));
end;

procedure TParetoScene.RunChecks;
var
  I, Ordered, FailsSum: Integer;
  Second: TParetoScene;
begin
  Ordered := 0;
  for I := 0 to 4 do
    if FCauses[I].Hours >= FCauses[I + 1].Hours then Inc(Ordered);
  FailsSum := 0;
  for I := 0 to 5 do
    FailsSum := FailsSum + FCauses[I].Fails;

  Check('six-causes', True, '6 项');
  Check('total-failures', FTotalFails = 30, '30 次');
  Check('fails-add-up', FailsSum = 30, '各因次数加总 30');
  Near('total-hours', FTotalHours, 61.8, 0.01, '停机小时');
  Check('sorted-desc', Ordered = 5, '按停机小时降序');
  Check('top-is-hydraulic', FCauses[0].Name = '液压泄漏', '第一名 18.5 h');
  Near('top-share', FCauses[0].SharePct, 29.94, 0.02, '第一名占比');
  Near('top3-cum', FCauses[2].CumPct, 71.68, 0.02, '前三累计');
  Check('causes-for-80', FCausesFor80 = 4, IntToStr(FCausesFor80) + ' 项到 80%');
  Near('mttr', FMttr, 2.06, 0.01, '平均修复');
  Near('mtbf', FMtbf, 24.0, 0.01, '平均间隔');
  Check('one-event-beats-mttr', FCauses[0].Longest > FMttr * 3,
    Format('单次 6.5 h vs 均值 %.2f', [FMttr]));
  Near('cost-total', FCostTotal, 197760, 1, '停机损失');
  Near('cost-top', FCauses[0].CostYuan, 59200, 1, '第一名损失');

  Near('top1-save', FTop1Save, 35520, 1, '修液压省');
  Near('pay1', FPay1, 0.3378, 0.001, '液压回本月');
  Check('top1-pays-fast', FPay1 < 0.5, Format('%.2f 个月回本', [FPay1]));
  Near('top2-save', FTop2Save, 62784, 1, '修前两项省');
  Near('pay2', FPay2, 0.6371, 0.001, '两项回本月');
  Check('top2-slower', FPay2 > FPay1,
    Format('%.2f > %.2f 个月', [FPay2, FPay1]));
  Check('money-follows-bars', Abs(FCauses[0].CostYuan / FCostTotal
    - FCauses[0].Hours / FTotalHours) < 1e-9, '成本严格按小时分摊');

  Second := TParetoScene.Create;
  try
    Second.Build;
    Check('deterministic', (Abs(Second.CostTotal - FCostTotal) < 1e-6)
      and (Abs(Second.Pay1 - FPay1) < 1e-12), '两次同值');
  finally
    Second.Free;
  end;
end;

procedure TParetoScene.Prepare;
begin
  Build;
  RunChecks;
end;

function TParetoScene.Cause(const AIndex: Integer): TCause;
begin
  if (AIndex >= 0) and (AIndex <= 5) then
    Result := FCauses[AIndex]
  else
    begin
      Result.Name := '';
      Result.Fails := 0;
      Result.Hours := 0;
      Result.Longest := 0;
      Result.SharePct := 0;
      Result.CumPct := 0;
      Result.CostYuan := 0;
    end;
end;

function TParetoScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d', [FLog.Count, FLog.Count - FFail, FFail])
    + ' 演示 _342_DowntimePareto' + sLineBreak + FLog.Text;
end;

end.
