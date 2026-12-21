unit _315_PlantCashScene;

{

  Demo 315 - the plant's cash desk, arithmetic only.

  Same line as 314: three hundred thousand units, two thousand and one hundred
  hours on the calendar, four point two hours a changeover.  Three routes:

    * carry on as we are - fifty two point six万 a year, no money down;
    * run the batch the square root asks for - twenty point eight万 a year, but
      sixty万 of stock appears in the warehouse;
    * buy the changeover down to an hour - thirteen point seven万 a year, and
      sixty eight万 goes out of the door before the first good month.

  The cheapest route is not the one that pays back first, and the one that pays
  back first is not the one that costs least.  This desk is the crossing.

  Port note (lazarus 4.8 / fpc 3.2.2): header only.  The body needs nothing but
  SysUtils, Math and Classes, so it is the Delphi source unchanged.
}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Math, Classes;

type
  TPlantCashScene = class
  private
    FReport: TStringList;
    FFails: Integer;
    procedure Chk(const AName: string; const AOk: Boolean;
      const ADetail: string);
    procedure RunChecks;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function RunHours: Double;
    function EoqBatch: Double;
    function EoqSmed: Double;
    function AnnualNow: Double;
    function AnnualBatch: Double;
    function AnnualSmed: Double;
    function UpfrontNow: Double;
    function UpfrontBatch: Double;
    function UpfrontSmed: Double;
    function SaveBatch: Double;
    function SaveSmed: Double;
    function MonthlyBatch: Double;
    function MonthlySmed: Double;
    function PaybackBatch: Double;
    function PaybackSmed: Double;
    function CrossMonth: Double;
    function Cumulative(const ARoute, AMonth: Integer): Double;
    function RouteName(const ARoute: Integer): string;
    function RouteAnnual(const ARoute: Integer): Double;
    function RouteUpfront(const ARoute: Integer): Double;
    function MonthOfBest: Double;
    function FailCount: Integer;
    function Report: string;
  end;

implementation

const
  Demand = 300000.0;
  RatePerHour = 150.0;
  AvailableHours = 2100.0;
  CrewPerHour = 840.0;
  ScrapPerSetup = 1200.0;
  UnitCost = 85.0;
  HoldRate = 0.18;
  OvertimePerHour = 1344.0;
  SmedProject = 300000.0;
  BatchNow = 5000.0;
  SetupRaw = 4.2;
  SetupSmed = 1.0;

constructor TPlantCashScene.Create;
begin
  inherited Create;
  FReport := TStringList.Create;
end;

destructor TPlantCashScene.Destroy;
begin
  FReport.Free;
  inherited Destroy;
end;

procedure TPlantCashScene.Chk(const AName: string; const AOk: Boolean;
  const ADetail: string);
begin
  if AOk then
    FReport.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      FReport.Add('FAIL  ' + AName + '  ' + ADetail);
      Inc(FFails);
    end;
end;

procedure TPlantCashScene.Prepare;
begin
  RunChecks;
end;

function TPlantCashScene.RunHours: Double;
begin
  Result := Demand / RatePerHour;
end;

function TPlantCashScene.EoqBatch: Double;
begin
  Result := Sqrt(2 * Demand * (SetupRaw * CrewPerHour + ScrapPerSetup)
    / (UnitCost * HoldRate));
end;

function TPlantCashScene.EoqSmed: Double;
begin
  Result := Sqrt(2 * Demand * (SetupSmed * CrewPerHour + ScrapPerSetup)
    / (UnitCost * HoldRate));
end;

function TPlantCashScene.AnnualSmed: Double;
begin
  Result := Demand / EoqSmed * (SetupSmed * CrewPerHour + ScrapPerSetup)
    + EoqSmed / 2 * UnitCost * HoldRate;
end;

function TPlantCashScene.AnnualBatch: Double;
begin
  Result := Demand / EoqBatch * (SetupRaw * CrewPerHour + ScrapPerSetup)
    + EoqBatch / 2 * UnitCost * HoldRate;
end;

function TPlantCashScene.AnnualNow: Double;
var
  Setups, Hours, Ot: Double;
begin
  Setups := Demand / BatchNow;
  Hours := RunHours + Setups * SetupRaw;
  Ot := Max(0, Hours - AvailableHours);
  Result := Setups * (SetupRaw * CrewPerHour + ScrapPerSetup)
    + BatchNow / 2 * UnitCost * HoldRate + Ot * OvertimePerHour;
end;

{ Money that leaves before the first good month: stock, and the project. }
function TPlantCashScene.UpfrontNow: Double;
begin
  Result := 0;
end;

function TPlantCashScene.UpfrontBatch: Double;
begin
  Result := EoqBatch / 2 * UnitCost;
end;

function TPlantCashScene.UpfrontSmed: Double;
begin
  Result := SmedProject + EoqSmed / 2 * UnitCost;
end;

function TPlantCashScene.SaveBatch: Double;
begin
  Result := AnnualNow - AnnualBatch;
end;

function TPlantCashScene.SaveSmed: Double;
begin
  Result := AnnualNow - AnnualSmed;
end;

function TPlantCashScene.MonthlyBatch: Double;
begin
  Result := SaveBatch / 12;
end;

function TPlantCashScene.MonthlySmed: Double;
begin
  Result := SaveSmed / 12;
end;

function TPlantCashScene.PaybackBatch: Double;
begin
  if MonthlyBatch <= 0 then Exit(99);
  Result := UpfrontBatch / MonthlyBatch;
end;

function TPlantCashScene.PaybackSmed: Double;
begin
  if MonthlySmed <= 0 then Exit(99);
  Result := UpfrontSmed / MonthlySmed;
end;

{ The month the SMED route's cash position overtakes the batch route's. }
function TPlantCashScene.CrossMonth: Double;
var
  Gap, PerMonth: Double;
begin
  Gap := UpfrontSmed - UpfrontBatch;
  PerMonth := MonthlySmed - MonthlyBatch;
  if PerMonth <= 0 then Exit(99);
  Result := Gap / PerMonth;
end;

function TPlantCashScene.RouteName(const ARoute: Integer): string;
begin
  case ARoute of
    0: Result := '照旧';
    1: Result := '平方根批量';
  else
    Result := 'SMED 路线';
  end;
end;

function TPlantCashScene.RouteAnnual(const ARoute: Integer): Double;
begin
  case ARoute of
    0: Result := AnnualNow;
    1: Result := AnnualBatch;
  else
    Result := AnnualSmed;
  end;
end;

function TPlantCashScene.RouteUpfront(const ARoute: Integer): Double;
begin
  case ARoute of
    0: Result := UpfrontNow;
    1: Result := UpfrontBatch;
  else
    Result := UpfrontSmed;
  end;
end;

{ Cumulative cash against the do-nothing route, in CNY, at the end of a month. }
function TPlantCashScene.Cumulative(const ARoute, AMonth: Integer): Double;
begin
  case ARoute of
    0: Result := 0;
    1: Result := -UpfrontBatch + AMonth * MonthlyBatch;
  else
    Result := -UpfrontSmed + AMonth * MonthlySmed;
  end;
end;

function TPlantCashScene.MonthOfBest: Double;
begin
  Result := CrossMonth;
end;

procedure TPlantCashScene.RunChecks;
begin
  Chk('now-costs-fifty-two-wan',
    (AnnualNow > 520000) and (AnnualNow < 530000),
    Format('%.0f CNY a year', [AnnualNow]));

  Chk('square-root-cuts-the-overtime',
    AnnualBatch < AnnualNow * 0.5,
    Format('%.0f against %.0f', [AnnualBatch, AnnualNow]));

  Chk('smed-is-the-cheapest-route',
    AnnualSmed < AnnualBatch,
    Format('%.0f against %.0f', [AnnualSmed, AnnualBatch]));

  Chk('smed-puts-more-money-down',
    UpfrontSmed > UpfrontBatch,
    Format('%.0f against %.0f', [UpfrontSmed, UpfrontBatch]));

  Chk('batch-needs-stock-money',
    UpfrontBatch > 550000,
    Format('%.0f of stock', [UpfrontBatch]));

  Chk('smed-needs-the-project-too',
    Abs(UpfrontSmed - SmedProject - EoqSmed / 2 * UnitCost) < 1,
    'project plus stock, nothing else');

  Chk('both-pay-back-inside-two-years',
    (PaybackBatch < 24) and (PaybackSmed < 24),
    Format('%.1f and %.1f months', [PaybackBatch, PaybackSmed]));

  { The interesting one: the dearer route also comes back sooner, because it
    saves faster than it spent. }
  Chk('smed-pays-back-sooner',
    PaybackSmed < PaybackBatch,
    Format('%.1f against %.1f months', [PaybackSmed, PaybackBatch]));

  Chk('crossing-is-inside-the-second-year',
    (CrossMonth > 12) and (CrossMonth < 24),
    Format('month %.1f', [CrossMonth]));

  { The crossing happens while both routes are still below zero: the SMED line
    is the poorer one until month seventeen, then it never looks back. }
  Chk('crossing-comes-before-the-paybacks',
    (CrossMonth < PaybackBatch) and (CrossMonth < PaybackSmed),
    Format('crossing %.1f, paybacks %.1f and %.1f',
      [CrossMonth, PaybackBatch, PaybackSmed]));

  Chk('before-crossing-batch-has-more-cash',
    Cumulative(1, 12) > Cumulative(2, 12),
    Format('%.0f against %.0f', [Cumulative(1, 12), Cumulative(2, 12)]));

  Chk('after-crossing-smed-has-more-cash',
    Cumulative(2, 30) > Cumulative(1, 30),
    Format('%.0f against %.0f', [Cumulative(2, 30), Cumulative(1, 30)]));

  Chk('cash-curves-move-at-the-savings-rate',
    Abs((Cumulative(2, 20) - Cumulative(2, 8)) - 12 * MonthlySmed) < 1,
    'twelve months of saving, exactly');

  Chk('nothing-down-on-the-do-nothing-route',
    (Cumulative(0, 30) = 0) and (UpfrontNow = 0),
    'the baseline is the baseline');

  Chk('monthly-gap-is-real',
    MonthlySmed - MonthlyBatch > 5000,
    Format('%.0f CNY a month', [MonthlySmed - MonthlyBatch]));
end;

function TPlantCashScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TPlantCashScene.Report: string;
begin
  Result := FReport.Text;
  Result := Result + 'CHECKS=' + IntToStr(FReport.Count) + ' PASS='
    + IntToStr(FReport.Count - FFails) + ' FAIL=' + IntToStr(FFails)
    + sLineBreak + 'TOTAL_FAIL=' + IntToStr(FFails) + sLineBreak;
end;

end.
