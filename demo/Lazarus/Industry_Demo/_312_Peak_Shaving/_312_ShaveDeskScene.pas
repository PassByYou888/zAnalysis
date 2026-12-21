unit _312_ShaveDeskScene;

{

  Demo 312 - peak shaving desk, arithmetic only.

  A two megawatt plant, one day cut into ninety-six quarter hours.  The bill
  has two halves: energy priced by the hour, and a demand charge read off the
  single worst quarter hour and repeated twelve times.

  Two levers sit on the desk.

    * shift - a quarter of the expensive-period load walks to the night, which
      has four hundred and fifty kilowatts spare, and pays six per cent in
      losses on the way;
    * battery - charge in the valley, discharge into the peak, and collect the
      price spread and the demand charge together.

  Everything here is plain arithmetic on purpose: no shared demo units, no
  library.  The form draws these arrays and nothing else.

  Port note (lazarus 4.8 / fpc 3.2.2): header only.  The body is the Delphi
  source unchanged, because it uses nothing but SysUtils, Math and Classes.
}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Math, Classes;

type
  TLoad = array[0..95] of Double;

  TShaveDeskScene = class
  private
    FBase: TLoad;
    FShift: TLoad;
    FBatt: TLoad;
    FPrice: array[0..95] of Double;
    FShareIdx: Integer;
    FCapIdx: Integer;
    FCycleKwh: Double;
    FReport: TStringList;
    FFails: Integer;
    FBestCap, FBestNet, FZeroCap: Double;
    FSweepCap: array[0..24] of Double;
    FSweepNet: array[0..24] of Double;
    FCapCapex: Double;
    procedure Chk(const AName: string; const AOk: Boolean;
      const ADetail: string);
    procedure BuildPrice;
    procedure BuildBase;
    procedure BuildShift;
    function BuildBattery(const ASource: TLoad; const ACap, APower: Double;
      out ACycleKwh: Double): TLoad;
    function EnergyOf(const L: TLoad): Double;
    function DemandOf(const L: TLoad): Double;
    function AnnualOf(const L: TLoad): Double;
    function NetYearAt(const ACap: Double): Double;
    procedure Sweep;
    procedure RunChecks;
    function Fmt(const AValue: Double; const ADigits: Integer): string;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    procedure SetShare(const AIndex: Integer);
    procedure SetCapacity(const AIndex: Integer);
    function LoadAt(const AKind, ASlot: Integer): Double;
    function PriceAt(const ASlot: Integer): Double;
    function HourAt(const ASlot: Integer): Double;
    function DemandBase: Double;
    function DemandShift: Double;
    function DemandBatt: Double;
    function PeakBase: Integer;
    function PeakShift: Integer;
    function PeakBatt: Integer;
    function BillBase: Double;
    function BillShift: Double;
    function BillBatt: Double;
    function BillEnergyBase: Double;
    function BillDemandBase: Double;
    function BillEnergyShift: Double;
    function BillDemandShift: Double;
    function BillEnergyBatt: Double;
    function BillDemandBatt: Double;
    function AnnualSave: Double;
    function SavePct: Double;
    function Capex: Double;
    function PaybackYears: Double;
    function CycleKwhDay: Double;
    function ShiftedKwhDay: Double;
    function AddedKwhDay: Double;
    function RemovedKwhDay: Double;
    function BestCap: Double;
    function BestNet: Double;
    function ZeroCap: Double;
    function SweepCapAt(const AIndex: Integer): Double;
    function SweepNetAt(const AIndex: Integer): Double;
    function SweepCount: Integer;
    function SharePct: Double;
    function CapacityKwh: Double;
    function BatteryPower: Double;
    function CapacityIndex: Integer;
    function ShareIndex: Integer;
    function FailCount: Integer;
    function Report: string;
  end;

implementation

const
  DemandRate = 58.0;        { CNY per kW per month, twelve months }
  ShiftShareMax = 0.40;
  NightHeadroom = 450.0;    { kW the night base can absorb on top }
  ShiftLoss = 1.06;
  BatteryPowerKw = 500.0;
  BatteryRte = 0.88;
  CycleCostPerKwh = 0.05;
  CapexPerKwhYear = 150.0;  { amortised install plus fixed O&M, CNY per kWh }
  CapStep = 250.0;
  CapCount = 25;
  SlotHours = 0.25;

function SlotPrice(const AHour: Integer): Double;
begin
  if (AHour >= 10) and (AHour <= 14) then Exit(1.06);
  if (AHour >= 18) and (AHour <= 20) then Exit(1.06);
  if AHour <= 6 then Exit(0.32);
  if AHour >= 21 then Exit(0.55);
  Result := 0.62;
end;

constructor TShaveDeskScene.Create;
begin
  inherited Create;
  FReport := TStringList.Create;
  FShareIdx := 0;
  FCapIdx := 1;
end;

destructor TShaveDeskScene.Destroy;
begin
  FReport.Free;
  inherited Destroy;
end;

function TShaveDeskScene.Fmt(const AValue: Double;
  const ADigits: Integer): string;
begin
  Result := Format('%.' + IntToStr(ADigits) + 'f', [AValue]);
end;

procedure TShaveDeskScene.Chk(const AName: string; const AOk: Boolean;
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

procedure TShaveDeskScene.BuildPrice;
var
  I: Integer;
begin
  for I := 0 to 95 do
    FPrice[I] := SlotPrice(I div 4);
end;

procedure TShaveDeskScene.BuildBase;
const
  Shape: array[0..23] of Double = (
    830, 812, 800, 806, 822, 862, 980, 1352,
    1620, 1700, 1762, 1792, 1742, 1692, 1722, 1682,
    1612, 1522, 1442, 1392, 1292, 1152, 1002, 892);
var
  I, H: Integer;
  Shape_: Double;
begin
  for I := 0 to 95 do
    begin
      H := I div 4;
      Shape_ := Shape[H];
      { a quarter hour is never exactly the hour average: the demand charge
        is read off the worst one, so the shape has to have a little texture }
      FBase[I] := Shape_ * (1.0 + 0.035 * Sin(1.7 * I) + 0.012 * Cos(0.9 * I));
    end;
  { the morning start-up is the sharpest quarter of the day }
  FBase[43] := FBase[43] * 1.055;
  FBase[44] := FBase[44] * 1.030;
end;

procedure TShaveDeskScene.BuildShift;
var
  I, H, K: Integer;
  Pool, Room, Scale, P, Want: Double;
begin
  FShift := FBase;
  Pool := 0;
  for I := 0 to 95 do
    begin
      H := I div 4;
      if ((H >= 10) and (H <= 14)) or ((H >= 18) and (H <= 20)) then
        Pool := Pool + FBase[I] * SharePct / 100.0 * SlotHours;
    end;

  { the night has seven hours at four hundred and fifty kilowatts spare, and
    the move costs six per cent: what does not fit simply does not move }
  Room := NightHeadroom * SlotHours * 28;
  Scale := 1.0;
  if Pool * ShiftLoss > Room then Scale := Room / (Pool * ShiftLoss);
  Pool := Pool * Scale;

  for I := 0 to 95 do
    begin
      H := I div 4;
      if ((H >= 10) and (H <= 14)) or ((H >= 18) and (H <= 20)) then
        FShift[I] := FBase[I] - FBase[I] * SharePct / 100.0 * Scale;
    end;

  Pool := Pool * ShiftLoss;
  for K := 0 to 6 do
    for I := 0 to 3 do
      begin
        if Pool <= 0 then Break;
        Want := Min(NightHeadroom * SlotHours, Pool);
        FShift[K * 4 + I] := FShift[K * 4 + I] + Want / SlotHours;
        Pool := Pool - Want;
      end;
  if Pool > 0 then
    begin
      { the last sliver goes into the cheapest night quarter }
      P := Pool / SlotHours;
      FShift[3] := FShift[3] + P;
    end;
end;
function TShaveDeskScene.BuildBattery(const ASource: TLoad;
  const ACap, APower: Double; out ACycleKwh: Double): TLoad;
var
  I, K, Pass: Integer;
  Soc, PerSlot, P, D, NightMax: Double;
  Order: array[0..95] of Integer;
  Tmp: Integer;
begin
  Result := ASource;
  ACycleKwh := 0;
  if (ACap <= 0) or (APower <= 0) then Exit;

  { Charge is spread over the seven valley hours instead of being poured into
    the first quarter of them: a charger that lifts the night to the old peak
    has moved the peak, not removed it. }
  PerSlot := Min(APower, ACap / (7 * SlotHours) / BatteryRte);
  Soc := 0;
  for I := 0 to 27 do
    begin
      P := Min(PerSlot, (ACap - Soc) / BatteryRte / SlotHours);
      if P <= 0 then Break;
      Soc := Soc + P * SlotHours * BatteryRte;
      Result[I] := Result[I] + P;
    end;

  NightMax := Result[0];
  for I := 1 to 27 do
    if Result[I] > NightMax then NightMax := Result[I];

  { dearest hours first, down to the night level: below that a discharge buys
    no kilowatt of demand and still spends a kilowatt hour }
  for I := 0 to 95 do Order[I] := I;
  for I := 1 to 95 do
    begin
      Tmp := Order[I];
      K := I - 1;
      while (K >= 0) and (FPrice[Order[K]] < FPrice[Tmp]) do
        begin
          Order[K + 1] := Order[K];
          Dec(K);
        end;
      Order[K + 1] := Tmp;
    end;

  for Pass := 0 to 95 do
    begin
      if Soc <= 0 then Break;
      I := Order[Pass];
      if FPrice[I] < 0.9 then Break;
      D := Min(APower, Max(0, Result[I] - NightMax));
      D := Min(D, Soc * BatteryRte / SlotHours);
      if D <= 0 then Continue;
      Result[I] := Result[I] - D;
      Soc := Soc - D * SlotHours / BatteryRte;
      ACycleKwh := ACycleKwh + D * SlotHours;
    end;

  { what is left goes on the worst daytime quarter that still stands above the
    night: this is the part of the bill the price spread never sees }
  for Pass := 0 to 95 do
    begin
      if Soc <= 0 then Break;
      K := -1;
      for I := 0 to 95 do
        if FPrice[I] >= 0.55 then
          if (K < 0) or (Result[I] > Result[K]) then K := I;
      if K < 0 then Break;
      if Result[K] <= NightMax + 1 then Break;
      D := Min(APower, Result[K] - NightMax);
      D := Min(D, Soc * BatteryRte / SlotHours);
      if D <= 1 then Break;
      Result[K] := Result[K] - D;
      Soc := Soc - D * SlotHours / BatteryRte;
      ACycleKwh := ACycleKwh + D * SlotHours;
    end;
end;

function TShaveDeskScene.EnergyOf(const L: TLoad): Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to 95 do
    Result := Result + L[I] * SlotHours * FPrice[I];
end;

function TShaveDeskScene.DemandOf(const L: TLoad): Double;
var
  I: Integer;
begin
  Result := L[0];
  for I := 1 to 95 do
    if L[I] > Result then Result := L[I];
end;

function TShaveDeskScene.AnnualOf(const L: TLoad): Double;
begin
  Result := EnergyOf(L) * 365 + DemandOf(L) * DemandRate * 12;
end;

function TShaveDeskScene.NetYearAt(const ACap: Double): Double;
var
  L: TLoad;
  Cyc: Double;
begin
  L := BuildBattery(FShift, ACap, BatteryPowerKw, Cyc);
  Result := AnnualOf(FShift) - AnnualOf(L) - Cyc * 365 * CycleCostPerKwh
    - ACap * CapexPerKwhYear;
end;

procedure TShaveDeskScene.Sweep;
var
  I, Best: Integer;
  PrevNet: Double;
begin
  Best := 0;
  for I := 0 to CapCount - 1 do
    begin
      FSweepCap[I] := CapStep * I;
      FSweepNet[I] := NetYearAt(FSweepCap[I]);
      if FSweepNet[I] > FSweepNet[Best] then Best := I;
    end;
  FBestCap := FSweepCap[Best];
  FBestNet := FSweepNet[Best];

  { where the curve changes sign, interpolated to the kilowatt hour }
  FZeroCap := 0;
  PrevNet := FSweepNet[0];
  for I := 1 to CapCount - 1 do
    begin
      if (PrevNet >= 0) and (FSweepNet[I] < 0) then
        begin
          FZeroCap := FSweepCap[I - 1] + (FSweepCap[I] - FSweepCap[I - 1])
            * PrevNet / (PrevNet - FSweepNet[I]);
          Break;
        end;
      PrevNet := FSweepNet[I];
    end;
end;

procedure TShaveDeskScene.Prepare;
begin
  BuildPrice;
  BuildBase;
  BuildShift;
  FBatt := BuildBattery(FShift, CapacityKwh, BatteryPowerKw, FCycleKwh);
  Sweep;
  RunChecks;
end;

procedure TShaveDeskScene.SetShare(const AIndex: Integer);
begin
  FShareIdx := EnsureRange(AIndex, 0, 2);
  BuildShift;
  FBatt := BuildBattery(FShift, CapacityKwh, BatteryPowerKw, FCycleKwh);
  Sweep;
end;

procedure TShaveDeskScene.SetCapacity(const AIndex: Integer);
begin
  FCapIdx := EnsureRange(AIndex, 0, 3);
  FBatt := BuildBattery(FShift, CapacityKwh, BatteryPowerKw, FCycleKwh);
end;

function TShaveDeskScene.SharePct: Double;
begin
  case FShareIdx of
    0: Result := 0;
    1: Result := 25;
  else
    Result := 40;
  end;
end;

function TShaveDeskScene.CapacityKwh: Double;
begin
  case FCapIdx of
    0: Result := 0;
    1: Result := 2600;
    2: Result := 1300;
  else
    Result := 3900;
  end;
end;

function TShaveDeskScene.BatteryPower: Double;
begin
  if CapacityKwh <= 0 then Result := 0 else Result := BatteryPowerKw;
end;

function TShaveDeskScene.ShareIndex: Integer;
begin
  Result := FShareIdx;
end;

function TShaveDeskScene.CapacityIndex: Integer;
begin
  Result := FCapIdx;
end;

function TShaveDeskScene.LoadAt(const AKind, ASlot: Integer): Double;
begin
  case AKind of
    0: Result := FBase[ASlot];
    1: Result := FShift[ASlot];
  else
    Result := FBatt[ASlot];
  end;
end;

function TShaveDeskScene.PriceAt(const ASlot: Integer): Double;
begin
  Result := FPrice[ASlot];
end;

function TShaveDeskScene.HourAt(const ASlot: Integer): Double;
begin
  Result := ASlot * SlotHours;
end;

function TShaveDeskScene.DemandBase: Double;
begin
  Result := DemandOf(FBase);
end;

function TShaveDeskScene.DemandShift: Double;
begin
  Result := DemandOf(FShift);
end;

function TShaveDeskScene.DemandBatt: Double;
begin
  Result := DemandOf(FBatt);
end;

function TShaveDeskScene.PeakBase: Integer;
begin
  Result := 0;
  while (Result < 95) and (FBase[Result] < DemandOf(FBase)) do Inc(Result);
end;

function TShaveDeskScene.PeakShift: Integer;
begin
  Result := 0;
  while (Result < 95) and (FShift[Result] < DemandOf(FShift)) do Inc(Result);
end;

function TShaveDeskScene.PeakBatt: Integer;
begin
  Result := 0;
  while (Result < 95) and (FBatt[Result] < DemandOf(FBatt)) do Inc(Result);
end;

function TShaveDeskScene.BillEnergyBase: Double;
begin
  Result := EnergyOf(FBase) * 365;
end;

function TShaveDeskScene.BillDemandBase: Double;
begin
  Result := DemandOf(FBase) * DemandRate * 12;
end;

function TShaveDeskScene.BillEnergyShift: Double;
begin
  Result := EnergyOf(FShift) * 365;
end;

function TShaveDeskScene.BillDemandShift: Double;
begin
  Result := DemandOf(FShift) * DemandRate * 12;
end;

function TShaveDeskScene.BillEnergyBatt: Double;
begin
  Result := EnergyOf(FBatt) * 365;
end;

function TShaveDeskScene.BillDemandBatt: Double;
begin
  Result := DemandOf(FBatt) * DemandRate * 12;
end;

function TShaveDeskScene.BillBase: Double;
begin
  Result := BillEnergyBase + BillDemandBase;
end;

function TShaveDeskScene.BillShift: Double;
begin
  Result := BillEnergyShift + BillDemandShift;
end;

function TShaveDeskScene.BillBatt: Double;
begin
  Result := BillEnergyBatt + BillDemandBatt;
end;

function TShaveDeskScene.AnnualSave: Double;
begin
  Result := BillBase - BillBatt - FCycleKwh * 365 * CycleCostPerKwh - Capex;
end;

function TShaveDeskScene.SavePct: Double;
begin
  if BillBase <= 0 then Exit(0);
  Result := AnnualSave / BillBase * 100;
end;

function TShaveDeskScene.Capex: Double;
begin
  Result := CapacityKwh * CapexPerKwhYear;
end;

function TShaveDeskScene.PaybackYears: Double;
var
  Gross: Double;
begin
  { the pack is paid back out of what it adds on top of the shift, not out of
    the shift's own saving }
  Gross := BillShift - BillBatt - FCycleKwh * 365 * CycleCostPerKwh;
  if Gross <= 0 then Exit(99);
  Result := Capex / Gross;
end;

function TShaveDeskScene.CycleKwhDay: Double;
begin
  Result := FCycleKwh;
end;

function TShaveDeskScene.ShiftedKwhDay: Double;
begin
  Result := AddedKwhDay;
end;

function TShaveDeskScene.AddedKwhDay: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to 95 do
    if FShift[I] > FBase[I] then
      Result := Result + (FShift[I] - FBase[I]) * SlotHours;
end;

function TShaveDeskScene.RemovedKwhDay: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to 95 do
    if FShift[I] < FBase[I] then
      Result := Result + (FBase[I] - FShift[I]) * SlotHours;
end;

function TShaveDeskScene.BestCap: Double;
begin
  Result := FBestCap;
end;

function TShaveDeskScene.BestNet: Double;
begin
  Result := FBestNet;
end;

function TShaveDeskScene.ZeroCap: Double;
begin
  Result := FZeroCap;
end;

function TShaveDeskScene.SweepCapAt(const AIndex: Integer): Double;
begin
  Result := FSweepCap[AIndex];
end;

function TShaveDeskScene.SweepNetAt(const AIndex: Integer): Double;
begin
  Result := FSweepNet[AIndex];
end;

function TShaveDeskScene.SweepCount: Integer;
begin
  Result := CapCount;
end;

procedure TShaveDeskScene.RunChecks;
var
  I, Bad, Soc, SavedShare: Integer;
  L: TLoad;
  Cyc, MaxBatt, Moved: Double;
begin
  Bad := 0;
  for I := 0 to 95 do
    if FPrice[I] > 1.0 then Inc(Bad);
  Chk('tariff-has-eight-peak-hours', Bad = 32,
    Format('%d quarters priced above 1.0', [Bad]));

  { the shift checks run at the quarter share this desk recommends, whatever
    the window happens to be showing }
  SavedShare := FShareIdx;
  FShareIdx := 1;
  BuildShift;

  Chk('demand-charge-is-a-real-share',
    (BillDemandBase / BillBase > 0.08) and (BillDemandBase / BillBase < 0.30),
    Format('%.1f per cent of the base bill', [BillDemandBase / BillBase * 100]));

  Chk('shift-lowers-the-peak', DemandShift < DemandBase - 50,
    Fmt(DemandBase, 0) + ' down to ' + Fmt(DemandShift, 0) + ' kW');

  Moved := ShiftedKwhDay;
  Chk('shift-moves-load-into-the-night',
    (Moved > 1000) and (Moved < 4000),
    Fmt(Moved, 0) + ' kWh a day');

  { the move is not free: the night receives six per cent more kWh than the
    peak gave up, and that difference is the loss line }
  Chk('shift-pays-the-loss-on-the-way',
    (AddedKwhDay > RemovedKwhDay) and (AddedKwhDay < RemovedKwhDay * 1.10),
    Fmt(RemovedKwhDay, 0) + ' out, ' + Fmt(AddedKwhDay, 0) + ' in');

  Chk('shift-pays-for-itself', BillShift < BillBase,
    Fmt(BillBase - BillShift, 0) + ' CNY a year');


  Chk('battery-cuts-more-than-shift', DemandBatt < DemandShift,
    Fmt(DemandShift, 0) + ' down to ' + Fmt(DemandBatt, 0) + ' kW');

  FShareIdx := SavedShare;
  BuildShift;

  L := BuildBattery(FShift, CapacityKwh, BatteryPowerKw, Cyc);
  MaxBatt := 0;
  Soc := 0;
  Bad := 0;
  for I := 0 to 95 do
    begin
      if L[I] < FShift[I] - BatteryPowerKw - 1 then Inc(Soc);
      if L[I] < -0.001 then Inc(Bad);
      if (L[I] - FShift[I]) > BatteryPowerKw + 1 then MaxBatt := MaxBatt + 1;
    end;
  Chk('battery-respects-its-power', MaxBatt = 0,
    Format('%.0f quarters above %.0f kW', [MaxBatt, BatteryPowerKw]));
  Chk('battery-never-pushes-back', Soc + Bad = 0,
    'no quarter exports to the grid');
  Chk('battery-cycles-are-bounded',
    (Cyc <= CapacityKwh * BatteryRte + 1) and (Cyc > 0),
    Fmt(Cyc, 0) + ' kWh against a ' + Fmt(CapacityKwh, 0) + ' kWh pack');

  Chk('sweep-peaks-inside-the-range', (FBestCap > 0) and (FBestCap < 6000),
    'best at ' + Fmt(FBestCap, 0) + ' kWh, ' + Fmt(FBestNet, 0) + ' CNY a year');

  Chk('sweep-turns-negative', (FZeroCap > 0) and (FZeroCap < 6000),
    'no longer worth it past ' + Fmt(FZeroCap, 0) + ' kWh');

  Chk('bigger-pack-earns-less-at-the-margin',
    NetYearAt(FBestCap + 1000) < FBestNet,
    'extra 1000 kWh loses ' + Fmt(FBestNet - NetYearAt(FBestCap + 1000), 0));

  Chk('save-is-positive-today', AnnualSave > 0,
    Fmt(AnnualSave, 0) + ' CNY a year at the chosen setting');

  Chk('save-pct-is-modest', (SavePct > 1) and (SavePct < 30),
    Fmt(SavePct, 1) + ' per cent off the bill');

  Chk('payback-under-five-years', (PaybackYears > 0) and (PaybackYears < 5),
    Fmt(PaybackYears, 2) + ' years');

  { the annual figure is a daily one repeated, plus twelve demand months:
    if this drifts the whole bill panel is lying }
  Chk('annual-is-daily-times-365',
    Abs(AnnualOf(FBatt) - EnergyOf(FBatt) * 365
      - DemandOf(FBatt) * DemandRate * 12) < 0.01,
    Fmt(AnnualOf(FBatt), 0) + ' CNY a year');
end;

function TShaveDeskScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TShaveDeskScene.Report: string;
begin
  Result := FReport.Text;
  Result := Result + 'CHECKS=' + IntToStr(FReport.Count) + ' PASS='
    + IntToStr(FReport.Count - FFails) + ' FAIL=' + IntToStr(FFails)
    + sLineBreak + 'TOTAL_FAIL=' + IntToStr(FFails) + sLineBreak;
end;

end.
