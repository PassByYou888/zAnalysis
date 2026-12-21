{ Z.Industry.FreshWaste - where the shrinkage in a fresh-food chain actually comes
  from, and which centimetre of it to cut first.

  The store problem: shrinkage is the biggest hidden cost in fresh food and
  nobody can break it open. A chain that answers "we lose about seven percent"
  cannot act, because seven percent is an average over five different faults
  with five different fixes. Break it into causes, attach a reachability factor
  to each, and the list you get is not the list you expected: the biggest line
  item is not the one to fix first.

  What this unit does:
    1. split the shrinkage into five causes with a share, an amount and how much
       of it a store can realistically recover
    2. rank twice - by amount and by recoverable amount - and show that the two
       rankings disagree
    3. attach a one-off cost to each fix, so the list also has a payback period
    4. close the loop: shrinkage after the fixes, the rate it lands on, and the
       yearly money

  The numbers are one declared sample month of a twelve store chain: 320 wan
  sales, 6.8 percent shrinkage. Every figure is printed on screen. }

unit Z.Industry.FreshWaste;

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Core;

type
  TFwCause = record
    Name: string;          { the fault, in the words a store manager uses }
    Note: string;          { what the fix actually is }
    SharePct: Double;      { share of the shrinkage }
    AmountWan: Double;     { money it costs per month, wan yuan }
    Control: Double;       { how much of it is reachable, 0..1 }
    RecoverWan: Double;    { amount * control }
    FixCostWan: Double;    { one-off cost of the fix }
    PaybackMonths: Double; { fix cost / monthly recovery }
    RankAmount: Integer;   { 1 = biggest line item }
    RankRecover: Integer;  { 1 = biggest recoverable amount }
  end;

  TFwResult = record
    Causes: array [0 .. 4] of TFwCause;
    ByAmount: array [0 .. 4] of Integer;
    ByRecover: array [0 .. 4] of Integer;
    SalesWan: Double;        { monthly sales of the chain }
    WasteWan: Double;        { monthly shrinkage now }
    RateNowPct: Double;
    WasteAfterWan: Double;
    RateAfterPct: Double;
    TargetPct: Double;       { what a well run chain manages }
    TargetWan: Double;       { the target as money }
    RecoverWan: Double;      { the sum of the recoverable amounts }
    SaveMonthWan: Double;
    SaveYearWan: Double;
    ReachTarget: Boolean;
    Valid: Boolean;
    Message: string;
  end;

const
  FwCauseCount = 5;
  FwSalesWan = 320.0;
  FwRateNowPct = 6.8;
  FwRateTargetPct = 3.2;
  FwMonthsPerYear = 12.0;

function FwAnalyze: TFwResult;
function FwPctText(const V: Double): string;

implementation

function FwPctText(const V: Double): string;
begin
  Result := FormatFloat('0.00', V) + '%';
end;

{ five causes, one month, one chain. The shares add to 100 and the amounts add
  to the shrinkage, so the board can be checked with a pocket calculator. The
  control factor is the part a store can actually claw back with the named fix;
  it is the only judgement in the table and it is stated, not hidden }
function FwAnalyze: TFwResult;
var
  I, J, T: Integer;
  Share, Control: Double;
  Names, Notes: array [0 .. 4] of string;
  FixCost: array [0 .. 4] of Double;
begin
  Result := Default(TFwResult);
  Result.Valid := False;
  Result.SalesWan := FwSalesWan;
  Result.RateNowPct := FwRateNowPct;
  Result.TargetPct := FwRateTargetPct;

  Names[0] := '订货过量';
  Notes[0] := '叶菜水果按经验订货，日末剩三成';
  Names[1] := '临期未折价';
  Notes[1] := '日清没做，到期直接报损';
  Names[2] := '陈列过久';
  Notes[2] := '补货不轮换，前排压到超陈列期';
  Names[3] := '冷链断链';
  Notes[3] := '温控超标，整批提前报废';
  Names[4] := '加工出成率';
  Notes[4] := '净菜果切损耗超标准配方';

  { one-off cost of each fix, in wan yuan: a price-label system, an ordering
    template, a training session, temperature loggers for twelve stores, knives
    and a standard recipe }
  FixCost[0] := 1.30;
  FixCost[1] := 0.15;
  FixCost[2] := 0.30;
  FixCost[3] := 7.20;
  FixCost[4] := 0.50;

  { the five shares, in order; the amount is derived from the total, never typed
    in twice, so a change of one number cannot leave the table inconsistent }
  Share := 34;
  for I := 0 to 4 do
    begin
      case I of
        0: begin Share := 34; Control := 0.45; end;
        1: begin Share := 27; Control := 0.75; end;
        2: begin Share := 16; Control := 0.50; end;
        3: begin Share := 13; Control := 0.40; end;
        4: begin Share := 10; Control := 0.45; end;
      end;
      Result.Causes[I] := Default(TFwCause);
      Result.Causes[I].Name := Names[I];
      Result.Causes[I].Note := Notes[I];
      Result.Causes[I].SharePct := Share;
      Result.Causes[I].AmountWan := Result.SalesWan * Result.RateNowPct / 100 * Share / 100;
      Result.Causes[I].Control := Control;
      Result.Causes[I].RecoverWan := Result.Causes[I].AmountWan * Control;
      Result.Causes[I].FixCostWan := FixCost[I];
      if Result.Causes[I].RecoverWan > 0 then
        Result.Causes[I].PaybackMonths := Result.Causes[I].FixCostWan
          / Result.Causes[I].RecoverWan
      else
        Result.Causes[I].PaybackMonths := 0;
    end;

  Result.WasteWan := Result.SalesWan * Result.RateNowPct / 100;
  Result.TargetWan := Result.SalesWan * Result.TargetPct / 100;

  { two rankings over the same five rows: the money ranking and the reachable
    money ranking. Keeping both is the point of the unit }
  for I := 0 to 4 do
    begin
      Result.ByAmount[I] := I;
      Result.ByRecover[I] := I;
    end;
  for I := 0 to 3 do
    for J := I + 1 to 4 do
      begin
        if Result.Causes[Result.ByAmount[J]].AmountWan
          > Result.Causes[Result.ByAmount[I]].AmountWan then
          begin
            T := Result.ByAmount[I];
            Result.ByAmount[I] := Result.ByAmount[J];
            Result.ByAmount[J] := T;
          end;
        if Result.Causes[Result.ByRecover[J]].RecoverWan
          > Result.Causes[Result.ByRecover[I]].RecoverWan then
          begin
            T := Result.ByRecover[I];
            Result.ByRecover[I] := Result.ByRecover[J];
            Result.ByRecover[J] := T;
          end;
        end;
  for I := 0 to 4 do
    begin
      Result.Causes[Result.ByAmount[I]].RankAmount := I + 1;
      Result.Causes[Result.ByRecover[I]].RankRecover := I + 1;
    end;

  Result.RecoverWan := 0;
  for I := 0 to 4 do
    Result.RecoverWan := Result.RecoverWan + Result.Causes[I].RecoverWan;

  Result.WasteAfterWan := Result.WasteWan - Result.RecoverWan;
  if Result.SalesWan > 0 then
    Result.RateAfterPct := Result.WasteAfterWan / Result.SalesWan * 100
  else
    Result.RateAfterPct := 0;

  Result.SaveMonthWan := Result.RecoverWan;
  Result.SaveYearWan := Result.RecoverWan * FwMonthsPerYear;
  Result.ReachTarget := Result.RateAfterPct <= Result.TargetPct;

  Result.Valid := True;
  Result.Message := 'ok';
end;

end.

