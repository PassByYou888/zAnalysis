unit _314_ChangeoverDeskScene;

{

  Demo 314 - changeover desk, arithmetic only.

  One line, three hundred thousand units a year at a hundred and fifty an
  hour, two thousand one hundred hours on the calendar.  Changing over eats
  four point two hours and twelve hundred yuan of scrap each time, and with a
  batch of five thousand the line spends two hundred and fifty hours a year
  changing over - which is where the overtime comes from.

  Two levers:

    * the batch size - the square root rule, which trades setup against stock;
    * the changeover itself - a thirty thousand project that takes four point
      two hours down to one, and shrinks the square root with it.

  The desk shows all three routes on the same hour wall: what fits, what needs
  overtime, and what the year costs when you add it up.

  Port note (lazarus 4.8 / fpc 3.2.2): header only.  The body needs nothing but
  SysUtils, Math and Classes, so it is the Delphi source unchanged.
}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Math, Classes;

type
  TChangeoverDeskScene = class
  private
    FQIdx: Integer;
    FSmedOn: Boolean;
    FReport: TStringList;
    FFails: Integer;
    procedure Chk(const AName: string; const AOk: Boolean;
      const ADetail: string);
    procedure RunChecks;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    procedure SetBatch(const AIndex: Integer);
    procedure SetSmed(const AOn: Boolean);
    function BatchIndex: Integer;
    function SmedOn: Boolean;
    function ChosenQty: Double;
    function BatchAt(const AIndex: Integer): Double;
    function BatchCount: Integer;
    function SetupHours: Double;
    function SetupCostPerChange: Double;
    function ChangeoversAt(const AQty: Double): Double;
    function ChangeoverHoursAt(const AQty: Double): Double;
    function ChangeoverHoursWith(const AQty, ASetupH: Double): Double;
    function TotalHoursWith(const AQty, ASetupH: Double): Double;
    function OvertimeHoursWith(const AQty, ASetupH: Double): Double;
    function SetupCostWith(const AQty, ASetupH: Double): Double;
    function AnnualWith(const AQty, ASetupH: Double): Double;
    function SmedEoq: Double;
    function AnnualSmedPath: Double;
    function HoursNow: Double;
    function HoursSmedPath: Double;
    function RunHours: Double;
    function TotalHoursAt(const AQty: Double): Double;
    function OvertimeHoursAt(const AQty: Double): Double;
    function OvertimeCostAt(const AQty: Double): Double;
    function SetupCostAt(const AQty: Double): Double;
    function HoldCostAt(const AQty: Double): Double;
    function AnnualAt(const AQty: Double): Double;
    function AnnualNow: Double;
    function AnnualChosen: Double;
    function Eoq: Double;
    function EoqHours: Double;
    function Saving: Double;
    function SavingPct: Double;
    function SmedSaving: Double;
    function SmedPayback: Double;
    function CashInStock(const AQty: Double): Double;
    function UtilizationAt(const AQty: Double): Double;
    function SmedFraction: Double;
    function FailCount: Integer;
    function Report: string;
  end;

implementation

const
  Demand = 300000.0;
  RatePerHour = 150.0;
  AvailableHours = 2100.0;
  SetupHoursRaw = 4.2;
  SetupHoursSmed = 1.0;
  CrewPerHour = 840.0;
  ScrapPerSetup = 1200.0;
  UnitCost = 85.0;
  HoldRate = 0.18;
  OvertimePerHour = 1344.0;
  SmedProject = 300000.0;
  BatchNow = 5000.0;
  QtySteps: array[0..3] of Double = (5000, 9000, 13616, 20000);

constructor TChangeoverDeskScene.Create;
begin
  inherited Create;
  FReport := TStringList.Create;
  FQIdx := 0;
  FSmedOn := False;
end;

destructor TChangeoverDeskScene.Destroy;
begin
  FReport.Free;
  inherited Destroy;
end;

procedure TChangeoverDeskScene.Chk(const AName: string; const AOk: Boolean;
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

procedure TChangeoverDeskScene.Prepare;
begin
  RunChecks;
end;

procedure TChangeoverDeskScene.SetBatch(const AIndex: Integer);
begin
  if AIndex < 0 then FQIdx := 0
  else if AIndex > 3 then FQIdx := 3
  else FQIdx := AIndex;
end;

procedure TChangeoverDeskScene.SetSmed(const AOn: Boolean);
begin
  FSmedOn := AOn;
end;

function TChangeoverDeskScene.BatchIndex: Integer;
begin
  Result := FQIdx;
end;

function TChangeoverDeskScene.SmedOn: Boolean;
begin
  Result := FSmedOn;
end;

function TChangeoverDeskScene.ChosenQty: Double;
begin
  Result := QtySteps[FQIdx];
end;

function TChangeoverDeskScene.BatchAt(const AIndex: Integer): Double;
begin
  if (AIndex < 0) or (AIndex > 3) then Result := BatchNow
  else Result := QtySteps[AIndex];
end;

function TChangeoverDeskScene.BatchCount: Integer;
begin
  Result := 4;
end;

function TChangeoverDeskScene.SmedFraction: Double;
begin
  if FSmedOn then Result := SetupHoursSmed else Result := SetupHoursRaw;
end;

function TChangeoverDeskScene.SetupHours: Double;
begin
  Result := SmedFraction;
end;

function TChangeoverDeskScene.SetupCostPerChange: Double;
begin
  Result := SmedFraction * CrewPerHour + ScrapPerSetup;
end;

function TChangeoverDeskScene.ChangeoversAt(const AQty: Double): Double;
begin
  if AQty <= 0 then Result := 0 else Result := Demand / AQty;
end;

function TChangeoverDeskScene.ChangeoverHoursAt(const AQty: Double): Double;
begin
  Result := ChangeoversAt(AQty) * SmedFraction;
end;

function TChangeoverDeskScene.ChangeoverHoursWith(const AQty,
  ASetupH: Double): Double;
begin
  Result := ChangeoversAt(AQty) * ASetupH;
end;

function TChangeoverDeskScene.TotalHoursWith(const AQty,
  ASetupH: Double): Double;
begin
  Result := RunHours + ChangeoverHoursWith(AQty, ASetupH);
end;

function TChangeoverDeskScene.OvertimeHoursWith(const AQty,
  ASetupH: Double): Double;
begin
  Result := Max(0, TotalHoursWith(AQty, ASetupH) - AvailableHours);
end;

function TChangeoverDeskScene.SetupCostWith(const AQty,
  ASetupH: Double): Double;
begin
  Result := ChangeoversAt(AQty) * (ASetupH * CrewPerHour + ScrapPerSetup);
end;

function TChangeoverDeskScene.AnnualWith(const AQty,
  ASetupH: Double): Double;
begin
  Result := SetupCostWith(AQty, ASetupH) + HoldCostAt(AQty)
    + OvertimeHoursWith(AQty, ASetupH) * OvertimePerHour;
end;

function TChangeoverDeskScene.SmedEoq: Double;
begin
  Result := Sqrt(2 * Demand * (SetupHoursSmed * CrewPerHour + ScrapPerSetup)
    / (UnitCost * HoldRate));
end;

function TChangeoverDeskScene.AnnualSmedPath: Double;
begin
  Result := AnnualWith(SmedEoq, SetupHoursSmed);
end;

function TChangeoverDeskScene.HoursNow: Double;
begin
  Result := TotalHoursWith(BatchNow, SetupHoursRaw);
end;

function TChangeoverDeskScene.HoursSmedPath: Double;
begin
  Result := TotalHoursWith(SmedEoq, SetupHoursSmed);
end;

function TChangeoverDeskScene.RunHours: Double;
begin
  Result := Demand / RatePerHour;
end;

function TChangeoverDeskScene.TotalHoursAt(const AQty: Double): Double;
begin
  Result := RunHours + ChangeoverHoursAt(AQty);
end;

function TChangeoverDeskScene.OvertimeHoursAt(const AQty: Double): Double;
begin
  Result := Max(0, TotalHoursAt(AQty) - AvailableHours);
end;

function TChangeoverDeskScene.OvertimeCostAt(const AQty: Double): Double;
begin
  Result := OvertimeHoursAt(AQty) * OvertimePerHour;
end;

function TChangeoverDeskScene.SetupCostAt(const AQty: Double): Double;
begin
  Result := ChangeoversAt(AQty) * SetupCostPerChange;
end;

function TChangeoverDeskScene.HoldCostAt(const AQty: Double): Double;
begin
  Result := AQty / 2 * UnitCost * HoldRate;
end;

function TChangeoverDeskScene.AnnualAt(const AQty: Double): Double;
begin
  Result := SetupCostAt(AQty) + HoldCostAt(AQty) + OvertimeCostAt(AQty);
end;

function TChangeoverDeskScene.AnnualNow: Double;
begin
  Result := AnnualAt(BatchNow);
end;

function TChangeoverDeskScene.AnnualChosen: Double;
begin
  Result := AnnualAt(ChosenQty);
end;

function TChangeoverDeskScene.Eoq: Double;
begin
  Result := Sqrt(2 * Demand * SetupCostPerChange / (UnitCost * HoldRate));
end;

function TChangeoverDeskScene.EoqHours: Double;
begin
  Result := TotalHoursAt(Eoq);
end;

function TChangeoverDeskScene.Saving: Double;
begin
  Result := AnnualNow - AnnualChosen;
end;

function TChangeoverDeskScene.SavingPct: Double;
begin
  if AnnualNow <= 0 then Exit(0);
  Result := Saving / AnnualNow * 100;
end;

function TChangeoverDeskScene.SmedSaving: Double;
var
  Plain: Double;
begin
  { compare the two routes at their own best batch, both evaluated with their
    own changeover time - the toggle on the desk has nothing to do with it }
  Plain := Sqrt(2 * Demand * (SetupHoursRaw * CrewPerHour + ScrapPerSetup)
    / (UnitCost * HoldRate));
  Result := AnnualWith(Plain, SetupHoursRaw) - AnnualSmedPath;
end;

function TChangeoverDeskScene.SmedPayback: Double;
begin
  if SmedSaving <= 0 then Exit(99);
  Result := SmedProject / SmedSaving;
end;

function TChangeoverDeskScene.CashInStock(const AQty: Double): Double;
begin
  Result := AQty / 2 * UnitCost;
end;

function TChangeoverDeskScene.UtilizationAt(const AQty: Double): Double;
begin
  Result := TotalHoursAt(AQty) / AvailableHours;
end;

procedure TChangeoverDeskScene.RunChecks;
var
  I: Integer;
  BestQ, BestV, Q, V, Hours: Double;
begin
  Chk('hours-add-up', Abs(RunHours - 2000) < 0.5,
    Format('%.0f hours of running at %.0f an hour', [RunHours, RatePerHour]));

  Chk('current-utilisation-over-one', UtilizationAt(BatchNow) > 1.0,
    Format('%.1f per cent of the calendar', [UtilizationAt(BatchNow) * 100]));

  Chk('current-needs-overtime',
    Abs(OvertimeHoursAt(BatchNow) - 152) < 3,
    Format('%.0f hours of overtime a year', [OvertimeHoursAt(BatchNow)]));

  Chk('overtime-costs-what-it-costs',
    Abs(OvertimeCostAt(BatchNow) - 204288) < 800,
    Format('%.0f CNY a year', [OvertimeCostAt(BatchNow)]));

  Chk('current-year-adds-up',
    (AnnualNow > 500000) and (AnnualNow < 560000),
    Format('%.0f CNY a year', [AnnualNow]));

  Chk('changeover-hours-are-real',
    Abs(ChangeoverHoursAt(BatchNow) - 252) < 1,
    Format('%.0f hours changing over', [ChangeoverHoursAt(BatchNow)]));

  BestQ := 0;
  BestV := AnnualAt(1000);
  for I := 0 to 190 do
    begin
      Q := 1000 + 100 * I;
      V := AnnualAt(Q);
      if V < BestV then
        begin
          BestV := V;
          BestQ := Q;
        end;
    end;
  Chk('square-root-beats-the-scan', Abs(BestQ - Eoq) < 400,
    Format('scan %.0f, square root %.0f', [BestQ, Eoq]));

  Chk('square-root-lands-near-thirteen-six',
    (Eoq > 13000) and (Eoq < 14200),
    Format('%.0f units a batch', [Eoq]));

  Chk('big-batch-kills-the-overtime',
    OvertimeHoursAt(Eoq) < 1,
    Format('%.1f hours over the calendar', [OvertimeHoursAt(Eoq)]));

  Chk('big-batch-costs-less', AnnualAt(Eoq) < AnnualNow,
    Format('%.0f against %.0f', [AnnualAt(Eoq), AnnualNow]));

  Chk('stock-is-the-price-of-it',
    CashInStock(Eoq) > 500000,
    Format('%.0f CNY sitting in the warehouse', [CashInStock(Eoq)]));

  Hours := ChangeoverHoursAt(Eoq);
  Chk('setup-hours-fall-with-the-batch', Hours < 100,
    Format('%.0f hours changing over', [Hours]));

  Chk('smed-shrinks-the-square-root',
    Sqrt(2 * Demand * (SetupHoursSmed * CrewPerHour + ScrapPerSetup)
      / (UnitCost * HoldRate)) < Eoq * 0.75,
    'a one hour changeover moves the optimum down by a quarter');

  { The project is thirty thousand tens of thousands: on a line that only
    changes over sixty times a year it takes four years to come back, which is
    the honest number and the reason the SMED route is a decision, not a free
    lunch. }
  Chk('smed-pays-back-inside-five-years',
    SmedPayback < 5.0,
    Format('%.2f years on %.0f CNY', [SmedPayback, SmedProject]));

  Chk('smed-saving-is-positive', SmedSaving > 0,
    Format('%.0f CNY a year against the batch route', [SmedSaving]));
end;

function TChangeoverDeskScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TChangeoverDeskScene.Report: string;
begin
  Result := FReport.Text;
  Result := Result + 'CHECKS=' + IntToStr(FReport.Count) + ' PASS='
    + IntToStr(FReport.Count - FFails) + ' FAIL=' + IntToStr(FFails)
    + sLineBreak + 'TOTAL_FAIL=' + IntToStr(FFails) + sLineBreak;
end;

end.
