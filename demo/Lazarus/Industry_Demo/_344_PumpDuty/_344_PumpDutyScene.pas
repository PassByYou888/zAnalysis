unit _344_PumpDutyScene;

{

  Demo 344 - pump duty point against a fouling system.

  One pump: shut-off 42 m, curve 42 - 0.001 Q2.  The plant wants 80 m3/h.  The
  clean system is 4 + 0.0028 Q2, so the design point is 100 m3/h at 32 m - a
  pump picked for a demand nobody has.

  Then the pipes foul.  The free flow walks down (85.5 at +50 %, 75.9 at +100 %)
  and the throttling valve closes a bit more, but the meter does not move: a
  valve pins the pump at 80 / 35.6 m no matter how dirty the system is.  Only a
  drive lets the pump leave that point - and on a dirty system it barely can.

  Ported from S:\Industry_Demo\_344_PumpDuty\_344_PumpDutyScene.pas.

  Port note: every constant here is a *typed* Double.  An untyped real constant
  is a Single on FPC, and 0.001 as a Single is 0.001000000047 - which pushes the
  design point 1.8e-6 m off the intersection and the `design-on-both` check (1e-9
  tolerance) would fail for a reason that has nothing to do with the demo.

}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Math;

type
  TPumpPlan = record
    Name: string;
    Flow: Double;
    Head: Double;
    Kw: Double;
    YearKwh: Double;
    YearYuan: Double;
    Speed: Double;
    Valid: Boolean;
  end;

  TPumpDutyScene = class
  private
    FChecks: Integer;
    FFails: Integer;
    FTrace: TStringList;
    FFoul: Double;
    procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
    procedure RunChecks;
    function ValvePlan: TPumpPlan;
    function VfdPlan: TPumpPlan;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    procedure SetFoul(const APct: Double);

    function FoulPct: Double;
    function Res: Double;
    function PumpHead(const Q: Double): Double;
    function SystemHead(const Q: Double): Double;
    function SystemHeadRes(const Q, ARes: Double): Double;
    function DesignQ: Double;
    function DesignH: Double;
    function ShutOff: Double;
    function DemandQ: Double;
    function FreeQ: Double;
    function FreeH: Double;
    function FreeKw: Double;
    function StaticShare: Double;
    function DeficitPct: Double;
    function PlanValve: TPumpPlan;
    function PlanVfd: TPumpPlan;
    function SaveYuan: Double;
    function SavePct: Double;
    function PaybackVfd: Double;
    function PaybackBoth: Double;
    function PriceKwh: Double;
    function HoursYear: Double;
    function VfdCost: Double;
    function CleanCost: Double;
    function FailCount: Integer;
    function Report: string;
    function Summary: string;
  end;

implementation

const
  DemoFolder = '_344_PumpDuty';
  KShut: Double = 42.0;
  KCurve: Double = 0.001;
  KDesignQ: Double = 100.0;
  KResClean: Double = 0.0028;
  KDemand: Double = 80.0;
  KEff: Double = 0.72;
  { hydraulic power per (m3/h * m): rho g / 3600 / efficiency }
  KLossK: Double = 9.81 / 3600 / 0.72;
  KHours: Double = 6000.0;
  KPrice: Double = 0.65;
  KVfd: Double = 8000.0;
  KClean: Double = 3500.0;

constructor TPumpDutyScene.Create;
begin
  inherited Create;
  FChecks := 0;
  FFails := 0;
  FTrace := TStringList.Create;
  FFoul := 50;
end;

destructor TPumpDutyScene.Destroy;
begin
  FTrace.Free;
  inherited Destroy;
end;

procedure TPumpDutyScene.Prepare;
begin
  RunChecks;
end;

procedure TPumpDutyScene.SetFoul(const APct: Double);
begin
  FFoul := APct;
end;

function TPumpDutyScene.FoulPct: Double;
begin
  Result := FFoul;
end;

function TPumpDutyScene.Res: Double;
begin
  { fouling is modelled as a straight percentage on the pipe resistance }
  Result := KResClean * (1 + FFoul / 100);
end;

function TPumpDutyScene.PumpHead(const Q: Double): Double;
begin
  Result := KShut - KCurve * Q * Q;
end;

function TPumpDutyScene.SystemHeadRes(const Q, ARes: Double): Double;
begin
  { 4 m of static lift, the rest is the pipe: the flat part is what makes a
    variable speed drive worth buying at all }
  Result := 4 + ARes * Q * Q;
end;

function TPumpDutyScene.SystemHead(const Q: Double): Double;
begin
  Result := SystemHeadRes(Q, Res);
end;

function TPumpDutyScene.DesignQ: Double;
begin
  Result := KDesignQ;
end;

function TPumpDutyScene.DesignH: Double;
begin
  Result := PumpHead(KDesignQ);
end;

function TPumpDutyScene.ShutOff: Double;
begin
  Result := KShut;
end;

function TPumpDutyScene.DemandQ: Double;
begin
  Result := KDemand;
end;

function TPumpDutyScene.FreeQ: Double;
begin
  { intersection of pump curve and system curve when the valve is wide open }
  Result := Sqrt((KShut - 4) / (KCurve + Res));
end;

function TPumpDutyScene.FreeH: Double;
begin
  Result := PumpHead(FreeQ);
end;

function TPumpDutyScene.FreeKw: Double;
begin
  Result := FreeQ * FreeH * KLossK;
end;

function TPumpDutyScene.StaticShare: Double;
begin
  Result := 4 / DesignH * 100;
end;

function TPumpDutyScene.DeficitPct: Double;
begin
  if FreeQ >= KDemand then Result := 0
  else Result := (KDemand - FreeQ) / KDemand * 100;
end;

function TPumpDutyScene.ValvePlan: TPumpPlan;
begin
  { throttling holds the demand flow by burning head, and the flow is the same
    regardless of fouling - which is exactly why the meter never moves }
  Result.Name := '阀门节流';
  Result.Flow := Min(KDemand, FreeQ);
  Result.Head := PumpHead(Result.Flow);
  Result.Kw := Result.Flow * Result.Head * KLossK;
  Result.YearKwh := Result.Kw * KHours;
  Result.YearYuan := Result.YearKwh * KPrice;
  Result.Speed := 1;
  Result.Valid := FreeQ >= KDemand - 1e-9;
end;

function TPumpDutyScene.VfdPlan: TPumpPlan;
var
  N2: Double;
begin
  Result.Name := '变频调速';
  Result.Speed := 1;

  if FreeQ >= KDemand - 1e-9 then
    begin
      { the drive holds the demand flow by sitting on the system curve }
      Result.Flow := KDemand;
      Result.Head := SystemHead(KDemand);
      N2 := (Result.Head + KCurve * KDemand * KDemand) / KShut;
      if N2 > 1 then N2 := 1;
      Result.Speed := Sqrt(N2);
      Result.Valid := True;
    end
  else
    begin
      { even at full speed the pump cannot reach the demand - the valve is
        already wide open, so this is the throttled case, not a saving }
      Result.Flow := FreeQ;
      Result.Head := FreeH;
      Result.Valid := False;
    end;

  Result.Kw := Result.Flow * Result.Head * KLossK;
  Result.YearKwh := Result.Kw * KHours;
  Result.YearYuan := Result.YearKwh * KPrice;
end;

function TPumpDutyScene.PlanValve: TPumpPlan;
begin
  Result := ValvePlan;
end;

function TPumpDutyScene.PlanVfd: TPumpPlan;
begin
  Result := VfdPlan;
end;

function TPumpDutyScene.SaveYuan: Double;
begin
  Result := ValvePlan.YearYuan - VfdPlan.YearYuan;
end;

function TPumpDutyScene.SavePct: Double;
begin
  if ValvePlan.YearYuan < 1e-9 then Result := 0
  else Result := (ValvePlan.YearYuan - VfdPlan.YearYuan) / ValvePlan.YearYuan * 100;
end;

function TPumpDutyScene.PaybackVfd: Double;
begin
  if SaveYuan <= 1e-9 then Result := -1
  else Result := KVfd / SaveYuan;
end;

function TPumpDutyScene.PaybackBoth: Double;
begin
  if SaveYuan <= 1e-9 then Result := -1
  else Result := (KVfd + KClean) / SaveYuan;
end;

function TPumpDutyScene.PriceKwh: Double;
begin
  Result := KPrice;
end;

function TPumpDutyScene.HoursYear: Double;
begin
  Result := KHours;
end;

function TPumpDutyScene.VfdCost: Double;
begin
  Result := KVfd;
end;

function TPumpDutyScene.CleanCost: Double;
begin
  Result := KClean;
end;

procedure TPumpDutyScene.Check(const AName: string; const AOk: Boolean;
  const ADetail: string);
begin
  Inc(FChecks);
  if AOk then FTrace.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      Inc(FFails);
      FTrace.Add('FAIL  ' + AName + '  ' + ADetail);
    end;
end;

procedure TPumpDutyScene.RunChecks;
var
  Keep: Double;
  V0, V100: TPumpPlan;
  Q0, Q50, Q100: Double;
begin
  Keep := FFoul;

  Check('design-point', (Abs(DesignQ - 100) < 1e-9) and (Abs(DesignH - 32) < 1e-9),
    FormatFloat('0', DesignQ) + ' m3/h @ ' + FormatFloat('0', DesignH) + ' m');
  Check('static-share', Abs(StaticShare - 12.5) < 1e-9, '静扬程占 12.5%');
  Check('pump-shutoff', Abs(PumpHead(0) - 42) < 1e-9, '关死点 42 m');
  Check('design-on-both', Abs(PumpHead(100) - SystemHeadRes(100, 0.0028)) < 1e-9,
    '设计点两条线相交');
  Check('demand-under-design', KDemand < DesignQ, '需求 80 < 设计 100');

  FFoul := 0;
  Q0 := FreeQ;
  V0 := ValvePlan;
  Check('free-clean', Abs(Q0 - 100) < 0.01, FormatFloat('0.00', Q0) + ' m3/h');
  Check('valve-kw', Abs(V0.Kw - 10.78) < 0.01, FormatFloat('0.00', V0.Kw) + ' kW');
  Check('valve-year', Abs(V0.YearYuan - 42038) < 3, FormatFloat('0', V0.YearYuan) + ' 元/年');
  Check('vfd-kw-clean', Abs(VfdPlan.Kw - 6.637) < 0.01, FormatFloat('0.00', VfdPlan.Kw) + ' kW');
  Check('save-clean', Abs(SaveYuan - 16154) < 6, FormatFloat('0', SaveYuan) + ' 元/年');
  Check('payback-clean', Abs(PaybackVfd - 0.4952) < 0.01, FormatFloat('0.000', PaybackVfd) + ' 年');

  FFoul := 50;
  Q50 := FreeQ;
  Check('free-half', Abs(Q50 - 85.49) < 0.01, FormatFloat('0.01', Q50) + ' m3/h');
  Check('vfd-kw-half', Abs(VfdPlan.Kw - 9.350) < 0.01, FormatFloat('0.00', VfdPlan.Kw) + ' kW');
  Check('valve-flat', Abs(V0.Kw - ValvePlan.Kw) < 1e-9,
    '阀门功率不随结垢变 ' + FormatFloat('0.00', ValvePlan.Kw) + ' kW');
  Check('save-half-small', SaveYuan < 6000, FormatFloat('0', SaveYuan) + ' 元/年');
  Check('payback-half-slow', PaybackVfd > 1.3, FormatFloat('0.00', PaybackVfd) + ' 年');

  FFoul := 100;
  Q100 := FreeQ;
  V100 := ValvePlan;
  Check('free-full', Abs(Q100 - 75.88) < 0.01, FormatFloat('0.01', Q100) + ' m3/h');
  Check('deficit', Abs(DeficitPct - 5.15) < 0.01, FormatFloat('0.00', DeficitPct) + '%');
  Check('valve-deficit', not V100.Valid, '阀门也打不到 80');
  Check('speed-capped', Abs(VfdPlan.Speed - 1) < 1e-9, '转速顶到 100%');

  Check('flow-drops', (Q0 > Q50) and (Q50 > Q100), '结垢越多，流量越小');
  Check('save-shrinks', Abs(VfdPlan.Kw - V100.Kw) < 1e-6, '打不到 80 时变频＝阀全开');
  FFoul := 0;
  Check('both-cost', Abs(PaybackBoth - (KVfd + KClean) / SaveYuan) < 1e-6,
    '洗＋变频 ' + FormatFloat('0.00', PaybackBoth) + ' 年');

  FFoul := Keep;
  Check('deterministic', Abs(ValvePlan.Kw - V0.Kw) < 1e-9, '两次同值');
end;

function TPumpDutyScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TPumpDutyScene.Summary: string;
begin
  Result := Format('结垢 %.0f%% / 自由流量 %.1f m3/h / 阀 %.1f kW / 变频 %.2f kW / 省 %.0f 元',
    [FFoul, FreeQ, ValvePlan.Kw, VfdPlan.Kw, SaveYuan]);
end;

function TPumpDutyScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d 演示 %s', [FChecks, FChecks - FFails,
    FFails, DemoFolder]) + sLineBreak + FTrace.Text;
end;

end.
