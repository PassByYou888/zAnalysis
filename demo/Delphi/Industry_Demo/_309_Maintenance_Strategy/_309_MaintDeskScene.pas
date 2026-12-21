unit _309_MaintDeskScene;

{

  Demo 309 - maintenance strategy desk.

  Story: five hundred air compressors, a wear-out life of Weibull shape 3.4 and
  characteristic life 60 months, a planned replacement bill of 1630 and a
  corrective one of 8220 (part plus eight hours of lost output). The supplier
  says replace every 18 months. The model says that is not the cheapest
  interval, and the gap is quantified.

  This unit owns the asset, the scenario and the three drawings; the window owns
  the controls.

    * survival and hazard against age, with the supplier interval and the
      cost-optimal interval marked on the same axis;
    * the cost per unit time against replacement interval - the U-shape that
      makes the choice arguable rather than asserted;
    * the three policies side by side: today's 18 months, the optimum, and
      running to failure, in money and in availability.

  Two levers are exposed because they are the two arguments heard in a review:
  the life shape (is this even a wear-out part?) and the price of a failure
  (what does one unplanned stop cost us?).

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Math, System.Classes, System.StrUtils,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Check,
  Z.Industry.Common, Z.Industry.Maintenance;

type
  TMaintDeskScene = class
  private
    FW: TWeibull;
    FProfile: Integer;
    FFailureMul: Double;
    FOptInterval, FOptRate, FRtfRate, FVendorRate: Double;
    FVendor, FOpt, FRtf: TMaintenancePlan;
    FYearVendor, FYearOpt, FYearRtf: Double;
    FSaving, FSavingPct: Double;
    FHazardMax: Double;
    FChecks: TDemoChecks;
    FTraceFile: string;
    procedure ST(const Stage: string);
    procedure Compute;
    procedure RunChecks;
  public
    constructor Create(const ATraceFile: string = '');
    destructor Destroy; override;
    procedure Prepare;
    { 0 wear-out, 1 mild wear-out, 2 random, 3 infant mortality. }
    procedure SetProfile(const AIndex: Integer);
    { Multiplies the money one failure costs; 1, 1.5, 2, 3. }
    procedure SetFailureMultiple(const AValue: Double);
    procedure DrawLife(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    procedure DrawRate(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    procedure DrawPolicy(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    function Report: string;

    function HasOptimum: Boolean;
    function ProfileIndex: Integer;
    function ProfileName: string;
    function FailureMultiple: Double;
    function Shape: Double;
    function Scale: Double;
    function Mttf: Double;
    function OptInterval: Double;
    function OptRate: Double;
    function RtfRate: Double;
    function VendorRate: Double;
    function VendorMonths: Double;
    function MaxMonths: Double;
    function ReliabilityAt(const Months: Double): Double;
    function FailureProbAt(const Months: Double): Double;
    function HazardShareAt(const Months: Double): Double;
    function RateAt(const Months: Double): Double;
    function Life90: Double;
    function PlannedMoney: Double;
    function FailureMoney: Double;
    function FleetUnits: Integer;
    function YearRtf: Double;
    function YearVendor: Double;
    function YearOpt: Double;
    function SavingMoney: Double;
    function SavingPct: Double;
    function OptAvailability: Double;
    function RtfAvailability: Double;
    function VendorAvailability: Double;
    function OptDownHours: Double;
    function RtfDownHours: Double;
    function VendorDownHours: Double;
    function OptMonthCost: Double;
    function RtfMonthCost: Double;
    function VendorMonthCost: Double;
  end;

implementation

const
  FleetSize = 500;
  LifeShape = 3.4;
  LifeScale = 60.0;        { characteristic life, months }
  PlannedCost = 1630.0;    { part + 2 h labour + 2.5 h planned downtime }
  FailureCost = 8220.0;    { part + 8 h labour + 8 h lost output + expedite }
  PlannedHours = 2.5;
  FailureHours = 8.0;
  HoursPerMonth = 730.0;
  VendorInterval = 18.0;
  MaxInterval = 96.0;
  HorizonMonths = 12.0;    { the money column is a year }

  ProfileNames: array[0..3] of string = ('磨损型 β=3.4', '平缓磨损 β=2.0',
    '随机失效 β=1.0', '早期失效 β=0.8');
  ProfileShape: array[0..3] of Double = (3.4, 2.0, 1.0, 0.8);
  ProfileScale: array[0..3] of Double = (60.0, 66.0, 48.0, 40.0);

constructor TMaintDeskScene.Create(const ATraceFile: string = '');
begin
  inherited Create;
  FTraceFile := ATraceFile;
  ST('ctor.begin');
  FChecks := TDemoChecks.Create;
  FProfile := 0;
  FFailureMul := 1.0;
  FW := MakeWeibull(LifeShape, LifeScale);
  FHazardMax := 1;
  ST('ctor.done');
end;

destructor TMaintDeskScene.Destroy;
begin
  FChecks.Free;
  inherited Destroy;
end;

procedure TMaintDeskScene.ST(const Stage: string);
begin
  if FTraceFile <> '' then
    TraceStage(FTraceFile, Stage);
end;

procedure TMaintDeskScene.Compute;
var
  I: Integer;
  F: Double;
begin
  F := FailureCost * FFailureMul;
  FW := MakeWeibull(ProfileShape[FProfile], ProfileScale[FProfile]);

  FOptInterval := MtOptimalInterval(FW, PlannedCost, F, MaxInterval, FOptRate);
  FRtfRate := MtFailureCostRate(FW, F);
  FVendorRate := MtAgeCostRate(FW, VendorInterval, PlannedCost, F);
  FVendor := MtPlan(FW, VendorInterval, PlannedCost, F, PlannedHours,
    FailureHours, HoursPerMonth);
  FOpt := MtPlan(FW, FOptInterval, PlannedCost, F, PlannedHours, FailureHours,
    HoursPerMonth);
  FRtf := MtPlan(FW, 0, PlannedCost, F, PlannedHours, FailureHours,
    HoursPerMonth);

  FYearVendor := FVendor.CostPerUnit * FleetSize * HorizonMonths;
  FYearOpt := FOpt.CostPerUnit * FleetSize * HorizonMonths;
  FYearRtf := FRtf.CostPerUnit * FleetSize * HorizonMonths;
  { The headline is against running to failure, which is what most of a fleet
    does when nobody owns the policy. }
  FSaving := FYearRtf - FYearOpt;
  FSavingPct := 0;
  if FYearRtf > IndEps then FSavingPct := FSaving / FYearRtf;

  FHazardMax := 1.0E-9;
  for I := 1 to Round(MaxInterval) do
    FHazardMax := Max(FHazardMax, WbHazard(FW, I));
  ST(Format('compute.profile=%d mul=%.1f opt=%.2f rate=%.2f rtf=%.2f avail=%.5f',
    [FProfile, FFailureMul, FOptInterval, FOptRate, FRtfRate,
     FOpt.Availability]));
end;

procedure TMaintDeskScene.SetProfile(const AIndex: Integer);
var
  Index: Integer;
begin
  Index := AIndex;
  if Index < 0 then Index := 0;
  if Index > 3 then Index := 3;
  if Index = FProfile then Exit;
  FProfile := Index;
  Compute;
  ST(Format('profile.set index=%d opt=%.2f', [FProfile, FOptInterval]));
end;

procedure TMaintDeskScene.SetFailureMultiple(const AValue: Double);
begin
  if AValue < 0.5 then Exit;
  if Abs(AValue - FFailureMul) < 1E-9 then Exit;
  FFailureMul := AValue;
  Compute;
  ST(Format('failure.set mul=%.2f opt=%.2f', [FFailureMul, FOptInterval]));
end;

procedure TMaintDeskScene.RunChecks;
var
  I: Integer;
  Monotone: Boolean;
  LifeBig, SmallD, GammaInt: Double;
  KeepProfile: Integer;
  KeepMul, BaseOpt, PushedOpt: Double;
begin
  FChecks.Check('weibull-start', Abs(WbReliability(FW, 0) - 1.0) < 1E-12,
    'R(0) = 1');
  Monotone := True;
  for I := 1 to 96 do
    if WbReliability(FW, I) > WbReliability(FW, I - 1) + 1E-12 then
        Monotone := False;
  FChecks.Check('weibull-monotone', Monotone, 'survival never rises with age');

  GammaInt := MtGamma(5.0);
  FChecks.CheckClose('gamma-integer', GammaInt, 24.0, 1E-8);
  FChecks.CheckClose('gamma-half', MtGamma(0.5), Sqrt(Pi), 1E-8);
  FChecks.Check('mttf-from-gamma',
    Abs(WbMttf(FW) - LifeScale * MtGamma(1 + 1 / LifeShape)) < 1E-9,
    Format('MTTF %.1f months', [WbMttf(FW)]));
  FChecks.Check('mttf-below-scale', WbMttf(FW) < LifeScale,
    'a wear-out life has a mean below its characteristic life');

  FChecks.Check('hazard-rises', WbHazard(FW, 40) > 3 * WbHazard(FW, 10),
    Format('h(10)=%.5f h(40)=%.5f', [WbHazard(FW, 10), WbHazard(FW, 40)]));

  SmallD := MtExpectedLife(FW, 3.0);
  LifeBig := MtExpectedLife(FW, 240.0);
  FChecks.Check('life-integral-small', SmallD > 2.9,
    Format('integral over 3 months = %.2f', [SmallD]));
  FChecks.Check('life-integral-large', Abs(LifeBig - WbMttf(FW)) < 0.03 *
    WbMttf(FW), Format('integral over 240 months = %.1f vs MTTF %.1f',
    [LifeBig, WbMttf(FW)]));

  FChecks.Check('optimum-interior',
    (FOptInterval > 4) and (FOptInterval < 0.8 * MaxInterval),
    Format('optimum at %.1f months', [FOptInterval]));
  FChecks.Check('optimum-beats-vendor', FOptRate < FVendorRate,
    Format('optimum %.1f vs supplier 18 m %.1f per month', [FOptRate,
      FVendorRate]));
  FChecks.Check('optimum-beats-failure', FOptRate < FRtfRate,
    Format('optimum %.1f vs run-to-failure %.1f per month', [FOptRate,
      FRtfRate]));
  FChecks.Check('optimum-not-at-vendor', Abs(FOptInterval - VendorInterval) > 3,
    'the two intervals are not the same recommendation');

  { The cost rate must be U-shaped around the optimum: both neighbours worse. }
  FChecks.Check('cost-curve-around-optimum',
    (MtAgeCostRate(FW, FOptInterval * 0.8, PlannedCost,
      FailureCost * FFailureMul) > FOptRate)
    and (MtAgeCostRate(FW, FOptInterval * 1.2, PlannedCost,
      FailureCost * FFailureMul) > FOptRate),
    'both neighbours of the optimum cost more');

  FChecks.Check('availability-plausible',
    (FOpt.Availability > 0.9) and (FOpt.Availability < 1.0),
    Format('%.5f at the optimum', [FOpt.Availability]));
  FChecks.Check('availability-better-than-failure',
    FOpt.Availability > FRtf.Availability,
    Format('%.5f vs %.5f', [FOpt.Availability, FRtf.Availability]));

  FChecks.Check('saving-positive', FSaving > 0,
    Format('%.0f per year on %d units', [FSaving, FleetSize]));
  FChecks.Check('saving-identity',
    Abs(FSaving - (FRtf.CostPerUnit - FOpt.CostPerUnit) * FleetSize *
    HorizonMonths) < 1E-6,
    'saving = (rate before - rate after) * fleet * months');
  FChecks.Check('verdict', FSavingPct > 0.10,
    Format('%.1f%% of the run-to-failure bill', [FSavingPct * 100]));

  { The two levers have to move the answer, otherwise they are decoration.
    Both probes run against a saved state and restore it afterwards. }
  KeepProfile := FProfile;
  KeepMul := FFailureMul;
  BaseOpt := FOptInterval;

  SetProfile(2);
  FChecks.Check('random-life-no-interval',
    (FOptInterval <= 0) and (Abs(FOptRate - FRtfRate) < 1E-9),
    'a constant hazard means no pre-emptive interval pays');

  { A constant hazard is flat: the red line must hold the same height for the
    whole axis, a little under the top edge. }
  SetProfile(2);
  FChecks.Check('random-hazard-flat',
    (Abs(HazardShareAt(6) - HazardShareAt(60)) < 1E-9)
    and (HazardShareAt(6) > 0.90) and (HazardShareAt(6) < 1.0),
    Format('share at 6 / 60 / 96 = %.4f / %.4f / %.4f',
      [HazardShareAt(6), HazardShareAt(60), HazardShareAt(96)]));

  SetProfile(0);
  SetFailureMultiple(3.0);
  PushedOpt := FOptInterval;
  { A dearer breakdown buys more prevention, not less: the interval must get
    shorter, and it should land nearer the supplier's 18 months. The first draft
    of this check asserted the opposite and the run showed it up. }
  FChecks.Check('pricey-failure-pulls-earlier',
    (PushedOpt > 0) and (PushedOpt < BaseOpt) and (PushedOpt >= 12),
    Format('optimum %.1f months at 3x failure cost, %.1f at 1x',
      [PushedOpt, BaseOpt]));

  SetFailureMultiple(KeepMul);
  SetProfile(KeepProfile);

  FChecks.Check('restore-state', (Abs(FOptInterval - BaseOpt) < 1E-9)
    and (Abs(FFailureMul - KeepMul) < 1E-9),
    Format('back to %.1f months and %.1f x', [FOptInterval, FFailureMul]));
  FChecks.Check('trace-file', FTraceFile <> '', 'stage trace enabled');
end;

{ ---------------------------------------------------------------- readings }

function TMaintDeskScene.HasOptimum: Boolean;
begin
  Result := FOptInterval > 0;
end;

function TMaintDeskScene.ProfileIndex: Integer;
begin
  Result := FProfile;
end;

function TMaintDeskScene.FailureMultiple: Double;
begin
  Result := FFailureMul;
end;

function TMaintDeskScene.Shape: Double;
begin
  Result := ProfileShape[FProfile];
end;

function TMaintDeskScene.Scale: Double;
begin
  Result := ProfileScale[FProfile];
end;

function TMaintDeskScene.Mttf: Double;
begin
  Result := WbMttf(FW);
end;

function TMaintDeskScene.OptInterval: Double;
begin
  Result := FOptInterval;
end;

function TMaintDeskScene.OptRate: Double;
begin
  Result := FOptRate;
end;

function TMaintDeskScene.RtfRate: Double;
begin
  Result := FRtfRate;
end;

function TMaintDeskScene.VendorRate: Double;
begin
  Result := FVendorRate;
end;

function TMaintDeskScene.VendorMonths: Double;
begin
  Result := VendorInterval;
end;

function TMaintDeskScene.MaxMonths: Double;
begin
  Result := MaxInterval;
end;

function TMaintDeskScene.ReliabilityAt(const Months: Double): Double;
begin
  Result := WbReliability(FW, Months);
end;

function TMaintDeskScene.FailureProbAt(const Months: Double): Double;
begin
  Result := WbCdf(FW, Months);
end;

function TMaintDeskScene.HazardShareAt(const Months: Double): Double;
begin
  { 6% headroom: a curve that saturates exactly at 1.0 would lie on the top
    edge of the plot and disappear into the frame. }
  Result := Min(WbHazard(FW, Months) / Max(FHazardMax * 1.06, 1E-9), 1.0);
end;

function TMaintDeskScene.RateAt(const Months: Double): Double;
begin
  Result := MtAgeCostRate(FW, Months, PlannedCost, FailureCost * FFailureMul);
end;

function TMaintDeskScene.Life90: Double;
begin
  Result := WbLifeAtReliability(FW, 0.9);
end;

function TMaintDeskScene.PlannedMoney: Double;
begin
  Result := PlannedCost;
end;

function TMaintDeskScene.FailureMoney: Double;
begin
  Result := FailureCost * FFailureMul;
end;

function TMaintDeskScene.ProfileName: string;
begin
  Result := ProfileNames[FProfile];
end;

function TMaintDeskScene.FleetUnits: Integer;
begin
  Result := FleetSize;
end;

function TMaintDeskScene.YearRtf: Double;
begin
  Result := FYearRtf;
end;

function TMaintDeskScene.YearVendor: Double;
begin
  Result := FYearVendor;
end;

function TMaintDeskScene.YearOpt: Double;
begin
  Result := FYearOpt;
end;

function TMaintDeskScene.SavingMoney: Double;
begin
  Result := FSaving;
end;

function TMaintDeskScene.SavingPct: Double;
begin
  Result := FSavingPct;
end;

function TMaintDeskScene.OptAvailability: Double;
begin
  Result := FOpt.Availability;
end;

function TMaintDeskScene.RtfAvailability: Double;
begin
  Result := FRtf.Availability;
end;

function TMaintDeskScene.VendorAvailability: Double;
begin
  Result := FVendor.Availability;
end;

function TMaintDeskScene.OptDownHours: Double;
begin
  if FOptInterval <= 0 then
      Result := FRtf.DowntimeHours / Max(WbMttf(FW), 1E-9) * HorizonMonths
  else
      Result := FOpt.DowntimeHours / FOptInterval * HorizonMonths;
end;

function TMaintDeskScene.RtfDownHours: Double;
begin
  Result := FRtf.DowntimeHours / Max(WbMttf(FW), 1E-9) * HorizonMonths;
end;

function TMaintDeskScene.VendorDownHours: Double;
begin
  Result := FVendor.DowntimeHours / VendorInterval * HorizonMonths;
end;

function TMaintDeskScene.OptMonthCost: Double;
begin
  Result := FOpt.CostPerUnit;
end;

function TMaintDeskScene.RtfMonthCost: Double;
begin
  Result := FRtf.CostPerUnit;
end;

function TMaintDeskScene.VendorMonthCost: Double;
begin
  Result := FVendor.CostPerUnit;
end;

{ ------------------------------------------------------------------ charts }

procedure TMaintDeskScene.DrawLife(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  PX, PY, PW, PH, I, X1, X2, Y1, Y2, MarkX, StepY: Integer;
  PrevR, PrevH: Double;
  Txt: string;
begin
  { Survival falls, hazard rises: both are read against age, so they share one
    axis and one normalisation (hazard against its own maximum). The shape
    numbers sit in the card header, so the top line belongs to the chart itself
    and the plot gets its height. }
  PX := X + 40;
  PY := Y + 8;
  PW := W - 52;
  if PW < 80 then PW := 80;
  PH := H - 8 - 78;
  if PH < 90 then PH := 90;

  Canvas.FillRect(PX, PY, PX + PW, PY + PH, VDemoPanelAlt);
  for I := 0 to 4 do
    begin
      Canvas.LineF(PX, PY + PH * I div 4, PX + PW, PY + PH * I div 4,
        VDemoGrid, False);
      Canvas.DrawText(IntToStr(100 - 25 * I) + '%', X + 4,
        PY + PH * I div 4 - 7, 8, VDemoMuted);
    end;
  Canvas.LineF(PX, PY + PH, PX + PW, PY + PH, VDemoAxis, False);

  { Start at the first month rather than at t=0: the closed form for the hazard
    is not meant to be evaluated exactly at zero, and doing so drew a false
    spike up the left edge of the plot. }
  PrevR := ReliabilityAt(1);
  PrevH := HazardShareAt(1);
  for I := 2 to Round(MaxInterval) do
    begin
      X1 := PX + Round(PW * (I - 1) / MaxInterval);
      X2 := PX + Round(PW * I / MaxInterval);
      Canvas.LineF(X1, PY + PH - Round(PH * PrevR), X2,
        PY + PH - Round(PH * ReliabilityAt(I)), VDemoBlue, False);
      Canvas.LineF(X1, PY + PH - Round(PH * PrevH), X2,
        PY + PH - Round(PH * HazardShareAt(I)), VDemoRed, False);
      PrevR := ReliabilityAt(I);
      PrevH := HazardShareAt(I);
    end;

  { The supplier interval and the optimum, marked on the same axis. }
  MarkX := PX + Round(PW * VendorInterval / MaxInterval);
  Canvas.LineF(MarkX, PY, MarkX, PY + PH, VDemoAmber, True);
  Canvas.DrawText(Format('厂家 %s 月', [DemoNum(VendorInterval, 0)]),
    MarkX + 3, PY + 2, 9, VDemoAmber);
  if HasOptimum then
    begin
      MarkX := PX + Round(PW * FOptInterval / MaxInterval);
      Canvas.LineF(MarkX, PY, MarkX, PY + PH, VDemoGreen, True);
      Canvas.DrawText('最优 ' + DemoNum(FOptInterval, 0) + ' 月', MarkX + 3,
        PY + 20, 9, VDemoGreen);
    end
  else
    Canvas.DrawText('该寿命形态没有更省的定期更换点', PX + 6, PY + 44, 9,
      VDemoGreen);

  for I := 0 to 4 do
    Canvas.DrawText(IntToStr(Round(MaxInterval * I / 4)),
      PX + PW * I div 4 - 8, PY + PH + 4, 8, VDemoMuted);

  StepY := PY + PH + 22;
  Canvas.DrawText('横轴=机龄（月）；蓝=可靠度 R(t)，红=失效率 h(t)（按自身峰值归一）',
    X + 2, StepY, 9, VDemoMuted);
  Txt := Format('%s 月时 R=%s%%，累计故障 %s%%，90%% 可靠寿命 %s 月',
    [DemoNum(VendorInterval, 0), DemoNum(ReliabilityAt(VendorInterval) * 100, 0),
     DemoNum(FailureProbAt(VendorInterval) * 100, 0), DemoNum(Life90, 0)]);
  if StepY + 18 <= H then
      Canvas.DrawText(Txt, X + 2, StepY + 18, 9, VDemoText);
  { The closing line has to follow the shape on screen: with a wear-out life the
    supplier interval sits on the flat part; with a constant hazard there is no
    knee to sit before. }
  if StepY + 36 <= H then
    begin
      if HasOptimum then
          Canvas.DrawText('结论：按日历 18 月换，是在寿命曲线的平坦段白扔好件',
            X + 2, StepY + 34, 9, VDemoMuted)
      else
          Canvas.DrawText('结论：指数寿命没有“变坏”的拐点，按日历换只是提前花钱',
            X + 2, StepY + 34, 9, VDemoMuted);
    end;
end;

procedure TMaintDeskScene.DrawRate(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  PX, PY, PW, PH, I, X1, X2, Y1, Y2, MarkX, Yf, StepY: Integer;
  MaxRate, R: Double;
begin
  { Cost per unit time against interval. The U is the argument: early
    replacement wastes good life, late replacement buys failures. }
  Canvas.DrawText('元/台·月；最低点就是最优间隔', X + 2, Y + 2, 10, VDemoMuted);

  PX := X + 44;
  PY := Y + 22;
  PW := W - 56;
  if PW < 80 then PW := 80;
  PH := H - 22 - 74;
  if PH < 80 then PH := 80;

  MaxRate := Max(RtfRate, RateAt(MaxInterval)) * 1.15;
  MaxRate := Ceil(MaxRate / 50.0) * 50.0;
  if MaxRate < 50 then MaxRate := 50;

  Canvas.FillRect(PX, PY, PX + PW, PY + PH, VDemoPanelAlt);
  for I := 0 to 4 do
    begin
      Canvas.LineF(PX, PY + PH * I div 4, PX + PW, PY + PH * I div 4,
        VDemoGrid, False);
      Canvas.DrawText(DemoNum(MaxRate * (4 - I) / 4, 0), X + 4,
        PY + PH * I div 4 - 7, 8, VDemoMuted);
    end;
  Canvas.LineF(PX, PY + PH, PX + PW, PY + PH, VDemoAxis, False);

  for I := 2 to Round(MaxInterval) do
    begin
      X1 := PX + Round(PW * (I - 1) / MaxInterval);
      X2 := PX + Round(PW * I / MaxInterval);
      R := Min(RateAt(I - 1) / MaxRate, 1.0);
      Y1 := PY + PH - Round(PH * R);
      R := Min(RateAt(I) / MaxRate, 1.0);
      Y2 := PY + PH - Round(PH * R);
      Canvas.LineF(X1, Y1, X2, Y2, VDemoBlue, False);
    end;

  { Run to failure as a flat line: the cost of doing nothing. }
  Yf := PY + PH - Round(PH * Min(RtfRate / MaxRate, 1.0));
  Canvas.LineF(PX, Yf, PX + PW, Yf, VDemoRed, True);
  Canvas.DrawText('事后维修 ' + DemoNum(RtfRate, 0), PX + 6, Yf - 16, 9,
    VDemoRed);

  MarkX := PX + Round(PW * VendorInterval / MaxInterval);
  Canvas.LineF(MarkX, PY, MarkX, PY + PH, VDemoAmber, True);
  Canvas.DrawText(Format('%s 月 %s', [DemoNum(VendorInterval, 0),
    DemoNum(VendorRate, 0)]), MarkX + 3, PY + 2, 9, VDemoAmber);

  if HasOptimum then
    begin
      MarkX := PX + Round(PW * FOptInterval / MaxInterval);
      Yf := PY + PH - Round(PH * Min(FOptRate / MaxRate, 1.0));
      Canvas.FillCircle(MakeVec2(MarkX, Yf), 4.0, VDemoGreen);
      Canvas.DrawText('最优 ' + DemoNum(FOptRate, 0), MarkX + 6, Yf - 14, 9,
        VDemoGreen);
    end;

  for I := 0 to 4 do
    Canvas.DrawText(IntToStr(Round(MaxInterval * I / 4)),
      PX + PW * I div 4 - 8, PY + PH + 4, 8, VDemoMuted);

  StepY := PY + PH + 22;
  if HasOptimum then
    Canvas.DrawText(Format('最优 %s 月：比厂家建议省 %s%%，比事后维修省 %s%%',
      [DemoNum(FOptInterval, 1),
       DemoNum((VendorRate - OptRate) / Max(VendorRate, 1E-9) * 100, 1),
       DemoNum((RtfRate - OptRate) / Max(RtfRate, 1E-9) * 100, 1)]),
      X + 2, StepY, 10, VDemoText)
  else
    Canvas.DrawText('曲线一路往右掉：定期更换只会多花钱，跑坏再换才是最低点',
      X + 2, StepY, 10, VDemoText);
  if StepY + 18 <= H then
      Canvas.DrawText('横轴=更换间隔（月）；计划 1630 元、故障 ' +
        DemoNum(FailureMoney, 0) + ' 元', X + 2, StepY + 18, 9, VDemoMuted);
end;

procedure TMaintDeskScene.DrawPolicy(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  PX, PW, I, RowH, BarW, BarH, Top, Gap, LinesTop, RowStep, VTop: Integer;
  Values: array[0..2] of Double;
  Labels: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  Rates, Avs, Downs: array[0..2] of Double;
  MaxV: Double;
  Rows: TArray<string>;
  Verdict: string;
  VerdictCol: TRColor;
  Yv: Double;
begin
  { The three policies are read top to bottom as a ladder: do nothing, follow
    the supplier, follow the model. Bars are a year of money for the fleet, so
    the whole column is one sum in three sizes. }
  Canvas.DrawText(Format('%d 台空压机，12 个月，含停机损失', [FleetSize]),
    X + 2, Y + 2, 10, VDemoMuted);

  Values[0] := FYearRtf / 10000;
  Values[1] := FYearVendor / 10000;
  Values[2] := FYearOpt / 10000;
  Labels[0] := '事后维修';
  Labels[1] := Format('厂家 %s 月', [DemoNum(VendorInterval, 0)]);
  if HasOptimum then
      Labels[2] := Format('最优 %s 月', [DemoNum(FOptInterval, 0)])
  else
      Labels[2] := '最优（同事后）';
  Cols[0] := VDemoRed;
  Cols[1] := VDemoAmber;
  Cols[2] := VDemoGreen;

  Rows := [
    Format('单台年费 %s → %s 元', [DemoNum(RtfMonthCost * 12, 0),
      DemoNum(OptMonthCost * 12, 0)]),
    Format('年省 %s 万 = 事后账单的 %s%%', [DemoNum(SavingMoney / 10000, 1),
      DemoNum(SavingPct * 100, 1)])];

  { The column is tall and the ladder must not huddle at the top: the three
    rungs take whatever height is left once the notes and the verdict are
    reserved, and each rung carries its own cost under the bar so the gaps
    are not empty air. }
  Top := Y + 24;
  RowStep := 16;
  VTop := H - 62;
  if VTop < Top + 3 * 78 + Length(Rows) * RowStep then
      VTop := Top + 3 * 78 + Length(Rows) * RowStep;
  if VTop > H - 10 then VTop := H - 10;
  Gap := (VTop - Top - Length(Rows) * RowStep - 8) div 3;
  if Gap > 104 then Gap := 104;
  if Gap < 78 then Gap := 78;
  RowH := Gap;

  PX := X + 2;
  PW := W - 10;
  if PW < 60 then PW := 60;
  MaxV := Max(Max(Values[0], Values[1]), Values[2]);
  if MaxV < 1 then MaxV := 1;
  BarH := 24;
  Rates[0] := RtfRate;
  Rates[1] := VendorRate;
  Rates[2] := OptRate;
  Avs[0] := RtfAvailability * 100;
  Avs[1] := VendorAvailability * 100;
  Avs[2] := OptAvailability * 100;
  Downs[0] := RtfDownHours;
  Downs[1] := VendorDownHours;
  Downs[2] := OptDownHours;
  for I := 0 to 2 do
    begin
      Canvas.DrawText(Labels[I], X + 2, Top + I * RowH, 9, VDemoMuted);
      BarW := Round((PW - 56) * Values[I] / MaxV);
      if BarW < 2 then BarW := 2;
      Canvas.FillRect(PX, Top + I * RowH + 14, PX + BarW, Top + I * RowH + 14 +
        BarH, Cols[I]);
      Canvas.DrawText(DemoNum(Values[I], 1) + ' 万', PX + BarW + 5,
        Top + I * RowH + 19, 9, VDemoText);
      Canvas.DrawText(Format('月费 %s 元/台 · 可用率 %s%%',
        [DemoNum(Rates[I], 0), DemoNum(Avs[I], 2)]),
        X + 2, Top + I * RowH + 44, 8, VDemoMuted);
      Canvas.DrawText(Format('一年停机 %s 小时/台', [DemoNum(Downs[I], 1)]),
        X + 2, Top + I * RowH + 58, 8, VDemoMuted);
    end;

  { Notes sit just above the verdict, so the spare height falls between the
    ladder and the notes rather than being stranded above the box. }
  LinesTop := VTop - Length(Rows) * RowStep - 10;
  if LinesTop < Top + 3 * RowH + 10 then
      LinesTop := Top + 3 * RowH + 10;
  for I := 0 to High(Rows) do
      if LinesTop + I * RowStep + 12 <= H then
          Canvas.DrawText(Rows[I], X + 2, LinesTop + I * RowStep, 9,
            IfThen(I = High(Rows), VDemoMuted, VDemoText));

  { A ladder without a bottom line leaves the reader to do the subtraction. }
  if HasOptimum then
    begin
      Verdict := Format('采纳：%s→%s 月，单台月费 %s→%s 元，一年少花 %s 万',
        [DemoNum(VendorInterval, 0), DemoNum(FOptInterval, 0),
         DemoNum(VendorRate, 0), DemoNum(OptRate, 0),
         DemoNum(SavingMoney / 10000, 1)]);
      VerdictCol := VDemoGreen;
    end
  else
    begin
      Verdict := '采纳：不设定期更换，跑坏再换；该形态下定期换只会多花钱';
      VerdictCol := VDemoAmber;
    end;
  if VTop + 46 <= H then
    begin
      Canvas.FillRect(X + 2, VTop, X + W - 8, VTop + 46, VDemoPanelAlt);
      Canvas.FillRect(X + 2, VTop, X + 6, VTop + 46, VerdictCol);
      Yv := VTop + 7;
      DrawVTextPx(Canvas, Verdict, X + 14, Yv, 12, W - 30, 2, VTop + 44,
        VDemoText);
    end;
end;

function TMaintDeskScene.Report: string;
begin
  ST('report.begin');
  Result := FChecks.Report;
  ST('report.done');
end;

procedure TMaintDeskScene.Prepare;
begin
  ST('prepare.begin');
  Compute;
  RunChecks;
  ST('prepare.checks.done');
end;

end.
