unit Z.Industry.YieldFunnel;

{
  345 - five process steps, every one of them above 97.8%, and the board still
  only passes 94.7% of the time on the first run.

  Yields multiply. The chain is run twice: once as it is, once with the worst
  step (AOI first pass) pulled up to 99%. Costs are rework, scrap and the
  minutes the rework line eats.
}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math;

const
  YfStageCount = 5;
  YfInputBoards = 1000.0;
  YfMaterialYuan = 210.0;
  YfReworkYuanPerBoard = 32.0;
  YfReworkOkPct = 85.0;
  YfReworkMinPerBoard = 6.0;
  YfBoardPerDay = 1000.0;
  YfFixToPct = 99.0;

type
  TYfStage = record
    Name: string;
    YieldPct: Double;
    InBoards: Double;
    GoodBoards: Double;
    BadBoards: Double;
    SharePct: Double;
  end;

  TYfChain = record
    Stages: array[0..YfStageCount - 1] of TYfStage;
    OutputBoards: Double;
    FpyPct: Double;
    BadBoards: Double;
    ReworkOk: Double;
    ScrapBoards: Double;
    ReworkYuan: Double;
    ScrapYuan: Double;
    TotalYuan: Double;
    PerBoardYuan: Double;
    ReworkHours: Double;
    FinalYieldPct: Double;
  end;

  TYfResult = record
    Base: TYfChain;
    Fix: TYfChain;
    FixIdx: Integer;
    WorstIdx: Integer;
    SaveYuan: Double;
    SaveBoards: Double;
    SaveHours: Double;
    Valid: Boolean;
    Message: string;
  end;

function YfStageName(I: Integer): string;
function YfYield(I: Integer): Double;
function YfRun(const Yields: array of Double): TYfChain;
function YfAnalyze: TYfResult;

implementation

var
  YfNames: array[0..YfStageCount - 1] of string;
  YfYields: array[0..YfStageCount - 1] of Double;
  YfInited: Boolean = False;

procedure InitTables;
begin
  if YfInited then
    Exit;
  YfNames[0] := '锡膏印刷'; YfYields[0] := 0.996;
  YfNames[1] := '贴片';     YfYields[1] := 0.992;
  YfNames[2] := '回流焊';   YfYields[2] := 0.995;
  YfNames[3] := 'AOI 一次通过'; YfYields[3] := 0.978;
  YfNames[4] := '功能测试'; YfYields[4] := 0.985;
  YfInited := True;
end;

function YfStageName(I: Integer): string;
begin
  InitTables;
  if (I >= 0) and (I < YfStageCount) then
    Result := YfNames[I]
  else
    Result := '';
end;

function YfYield(I: Integer): Double;
begin
  InitTables;
  if (I >= 0) and (I < YfStageCount) then
    Result := YfYields[I]
  else
    Result := 0;
end;

function YfRun(const Yields: array of Double): TYfChain;
var
  I, N: Integer;
  Flow, BadSum: Double;
begin
  N := Length(Yields);
  if N > YfStageCount then
    N := YfStageCount;

  Flow := YfInputBoards;
  BadSum := 0;
  for I := 0 to N - 1 do
    begin
      Result.Stages[I].Name := YfStageName(I);
      Result.Stages[I].YieldPct := Yields[I] * 100.0;
      Result.Stages[I].InBoards := Flow;
      Result.Stages[I].GoodBoards := Flow * Yields[I];
      Result.Stages[I].BadBoards := Flow - Result.Stages[I].GoodBoards;
      Flow := Result.Stages[I].GoodBoards;
      BadSum := BadSum + Result.Stages[I].BadBoards;
    end;

  Result.OutputBoards := Flow;
  Result.BadBoards := BadSum;
  if YfInputBoards > 0 then
    Result.FpyPct := Flow / YfInputBoards * 100.0
  else
    Result.FpyPct := 0;

  Result.ReworkOk := BadSum * YfReworkOkPct / 100.0;
  Result.ScrapBoards := BadSum - Result.ReworkOk;
  Result.ReworkYuan := BadSum * YfReworkYuanPerBoard;
  Result.ScrapYuan := Result.ScrapBoards * YfMaterialYuan;
  Result.TotalYuan := Result.ReworkYuan + Result.ScrapYuan;
  if YfInputBoards > 0 then
    Result.PerBoardYuan := Result.TotalYuan / YfInputBoards
  else
    Result.PerBoardYuan := 0;
  Result.ReworkHours := BadSum * YfReworkMinPerBoard / 60.0;
  if YfInputBoards > 0 then
    Result.FinalYieldPct := (Flow + Result.ReworkOk) / YfInputBoards * 100.0
  else
    Result.FinalYieldPct := 0;

  for I := 0 to N - 1 do
    if BadSum > 0 then
      Result.Stages[I].SharePct := Result.Stages[I].BadBoards / BadSum * 100.0
    else
      Result.Stages[I].SharePct := 0;
end;

function YfAnalyze: TYfResult;
var
  I, Worst: Integer;
  Yields: array[0..YfStageCount - 1] of Double;
  WorstShare: Double;
begin
  InitTables;
  Result.Valid := False;

  for I := 0 to YfStageCount - 1 do
    Yields[I] := YfYields[I];
  Result.Base := YfRun(Yields);

  Worst := 0;
  WorstShare := -1;
  for I := 0 to YfStageCount - 1 do
    if Result.Base.Stages[I].SharePct > WorstShare then
      begin
        WorstShare := Result.Base.Stages[I].SharePct;
        Worst := I;
      end;
  Result.WorstIdx := Worst;
  Result.FixIdx := Worst;

  Yields[Worst] := YfFixToPct / 100.0;
  Result.Fix := YfRun(Yields);

  Result.SaveYuan := Result.Base.TotalYuan - Result.Fix.TotalYuan;
  Result.SaveBoards := Result.Base.BadBoards - Result.Fix.BadBoards;
  Result.SaveHours := Result.Base.ReworkHours - Result.Fix.ReworkHours;

  Result.Valid := (Result.Base.OutputBoards > 0) and (Result.Base.BadBoards > 0);
  if Result.Valid then
    Result.Message := 'ok'
  else
    Result.Message := 'empty chain';
end;

end.
