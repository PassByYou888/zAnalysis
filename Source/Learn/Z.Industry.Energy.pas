unit Z.Industry.Energy;

{
  Peak shaving economics: time-of-use energy price plus a demand charge.

  A factory bill is two bills stapled together:

    * energy - every kWh pays the price of the hour it was consumed in.  The
      same kWh costs four times as much at 18:00 as at 03:00, which is why
      moving a heat treatment cycle or a chiller pre-cool is arithmetic rather
      than a project.
    * demand - the bill also charges for the single worst quarter hour of the
      month, repeated twelve times a year.  One spike sets the price for the
      whole year, so shaving the peak is worth far more per kW than the
      energy it saves - and the same battery discharge that earns the spread
      pays twice.

  Two levers, both priced here:

    * process shifting - move shiftable load out of the expensive periods into
      the cheap ones.  Limited by the headroom of the cheap period and by a
      conversion loss on every move.
    * storage - charge in the valley, discharge at the peak.  The spread must
      cover the round-trip loss, the cycle cost and the capital amortisation.
      Whoever compares storage on the spreadsheet alone forgets the demand
      charge; whoever compares it on the advert forgets the cycle cost.

  All comments in English; the demo is allowed to speak Chinese.
}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math;

type
  TEnLoads = array of Double;

  TEnPeriod = (epValley, epFlat, epPeak, epTip);

  TEnTariff = record
    Valley: Double;            { CNY per kWh }
    Flat: Double;
    Peak: Double;
    Tip: Double;
    DemandPerKwMonth: Double;  { CNY per kW of the monthly peak }
    Name: string;
  end;

  TEnBill = record
    EnergyKwh: Double;
    EnergyCost: Double;
    DemandPeakKw: Double;
    DemandCharge: Double;
    AveragePrice: Double;
    Total: Double;
  end;

  TEnShift = record
    Loads: TEnLoads;
    ShiftableKwh: Double;   { what the process could move at all }
    DeliveredKwh: Double;   { what arrived in the valley }
    LostKwh: Double;        { conversion penalty on the way }
    CapHit: Boolean;        { valley headroom, not the share, was binding }
  end;

  TEnStorage = record
    CapKwh: Double;
    PowerKw: Double;
    ChargeKwh: Double;      { grid side }
    DischargeKwh: Double;   { battery side, = Charge * Rte }
    Loads: TEnLoads;        { net load seen by the meter }
    Arbitrage: Double;      { price spread, net of the charging energy }
    ChargeCost: Double;
    CycleCost: Double;
    DemandSaved: Double;
    CapexYear: Double;
    Net: Double;
    Valid: Boolean;
    Message: string;
  end;

const
  EnSlotsPerDay = 96;
  EnSlotHours = 0.25;
  EnDaysPerYear = 365.0;

{ --- tariff ------------------------------------------------------------- }

{ A four-period industrial tariff: cheap night, an expensive late morning and
  a wider evening peak, flat in between. }
function EnDefaultTariff: TEnTariff;
function EnPeriodOfSlot(const Slot: Integer): TEnPeriod;
function EnPeriodName(const P: TEnPeriod): string;
function EnSlotPrice(const Slot: Integer; const T: TEnTariff): Double;
function EnSlotHour(const Slot: Integer): Double;
function EnPeriodSlots(const P: TEnPeriod): Integer;

{ --- the load curve ----------------------------------------------------- }

{ One industrial day in 96 quarter hours: night base, morning ramp, a late
  morning tip, a plateau after lunch, the evening peak, a late taper. }
function EnSampleLoad: TEnLoads;

{ Load that may move: a share of what runs during the expensive periods. }
function EnShiftableLoad(const Loads: TEnLoads; const Share: Double): TEnLoads;

function EnEnergyKwh(const Loads: TEnLoads): Double;
function EnPeakKw(const Loads: TEnLoads): Double;
function EnPeakSlot(const Loads: TEnLoads): Integer;
function EnBill(const Loads: TEnLoads; const T: TEnTariff): TEnBill;
function EnEnergyCost(const Loads: TEnLoads; const T: TEnTariff): Double;

{ --- lever one: move the process --------------------------------------- }

{ Move Share of the shiftable energy into the valley.  HeadroomKw caps how
  much extra load the valley can absorb; Loss is the conversion penalty of
  the move, 1.04 meaning four per cent of the energy is spent reheating. }
function EnShiftLoad(const Loads, Shiftable: TEnLoads; const Share: Double;
  const HeadroomKw: Double; const Loss: Double): TEnShift;

{ --- lever two: buy a battery ------------------------------------------ }

{ Daily greedy dispatch: charge in the valley while there is room, discharge
  into the heaviest expensive slots while there is charge.  The whole round
  trip efficiency is charged on the way in, so Discharge = Charge * Rte. }
function EnDispatch(const Loads: TEnLoads; const T: TEnTariff;
  const CapKwh, PowerKw, Rte, CycleCostPerKwh: Double): TEnStorage;

function EnStorageAnnual(const Base: TEnLoads; const Daily: TEnStorage;
  const T: TEnTariff; const CapexPerKwhYear: Double): TEnStorage;

{ Sweep capacity and return the capacity with the best net annual result. }
function EnBestCapacity(const Loads: TEnLoads; const T: TEnTariff;
  const PowerKw, Rte, CycleCostPerKwh, CapexPerKwhYear: Double;
  const Caps: array of Double): Double;

implementation

function EnDefaultTariff: TEnTariff;
begin
  Result.Valley := 0.32;
  Result.Flat := 0.68;
  Result.Peak := 1.05;
  Result.Tip := 1.28;
  Result.DemandPerKwMonth := 38.0;
  Result.Name := 'four-period industrial';
end;

function EnSlotHour(const Slot: Integer): Double;
begin
  Result := Slot * EnSlotHours;
end;

{ Boundaries land on the quarter-hour grid, so every slot has exactly one
  period:  00-08 valley, 08-10 flat, 10-12 tip, 12-17 flat, 17-22 peak,
  22-24 flat. }
function EnPeriodOfSlot(const Slot: Integer): TEnPeriod;
var
  H: Double;
begin
  if (Slot < 0) or (Slot >= EnSlotsPerDay) then
    Exit(epValley);
  H := EnSlotHour(Slot);
  if H < 8.0 then
    Result := epValley
  else if H < 10.0 then
    Result := epFlat
  else if H < 12.0 then
    Result := epTip
  else if H < 17.0 then
    Result := epFlat
  else if H < 22.0 then
    Result := epPeak
  else
    Result := epFlat;
end;

function EnPeriodName(const P: TEnPeriod): string;
begin
  case P of
    epValley: Result := 'valley';
    epFlat: Result := 'flat';
    epPeak: Result := 'peak';
    epTip: Result := 'tip';
  else
    Result := 'flat';
  end;
end;

function EnPeriodSlots(const P: TEnPeriod): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to EnSlotsPerDay - 1 do
    if EnPeriodOfSlot(I) = P then
      Inc(Result);
end;

function EnSlotPrice(const Slot: Integer; const T: TEnTariff): Double;
begin
  case EnPeriodOfSlot(Slot) of
    epValley: Result := T.Valley;
    epFlat: Result := T.Flat;
    epPeak: Result := T.Peak;
    epTip: Result := T.Tip;
  else
    Result := T.Flat;
  end;
end;

function EnSampleLoad: TEnLoads;
var
  I, M: Integer;
  V: Double;
begin
  SetLength(Result, EnSlotsPerDay);
  for I := 0 to EnSlotsPerDay - 1 do
  begin
    M := Round(EnSlotHour(I) * 60);
    if M < 360 then
      V := 500                                   { night base }
    else if M < 480 then
      V := 500 + 400 * (M - 360) / 120           { morning ramp }
    else if M < 600 then
      V := 1400                                  { flat morning }
    else if M < 720 then
      V := 1650                                  { late morning tip }
    else if M < 780 then
      V := 1100                                  { lunch dip }
    else if M < 1020 then
      V := 1550                                  { afternoon plateau }
    else if M < 1140 then
      V := 2050                                  { evening peak }
    else if M < 1320 then
      V := 1750                                  { late peak }
    else
      V := 950;                                  { taper }
    { a deterministic wobble, under one per cent, so the curve is not a ruler }
    Result[I] := V + 8 * Sin(I * 0.7) + 5 * Cos(I * 1.9);
  end;
end;

function EnShiftableLoad(const Loads: TEnLoads; const Share: Double): TEnLoads;
var
  I: Integer;
begin
  SetLength(Result, Length(Loads));
  for I := 0 to High(Loads) do
  begin
    case EnPeriodOfSlot(I) of
      epTip, epPeak: Result[I] := Loads[I] * Share;
    else
      Result[I] := 0;
    end;
  end;
end;

function EnEnergyKwh(const Loads: TEnLoads): Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(Loads) do
    Result := Result + Loads[I] * EnSlotHours;
end;

function EnPeakKw(const Loads: TEnLoads): Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(Loads) do
    if Loads[I] > Result then
      Result := Loads[I];
end;

function EnPeakSlot(const Loads: TEnLoads): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 1 to High(Loads) do
    if Loads[I] > Loads[Result] then
      Result := I;
end;

function EnEnergyCost(const Loads: TEnLoads; const T: TEnTariff): Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(Loads) do
    Result := Result + Loads[I] * EnSlotHours * EnSlotPrice(I, T);
end;

{ Annual bill on the same clock: the day repeats 365 times, the demand charge
  repeats twelve times a month.  Keeping both halves annual is what makes the
  three scenarios comparable with the capital line. }
function EnBill(const Loads: TEnLoads; const T: TEnTariff): TEnBill;
begin
  Result.EnergyKwh := EnEnergyKwh(Loads) * EnDaysPerYear;
  Result.EnergyCost := EnEnergyCost(Loads, T) * EnDaysPerYear;
  Result.DemandPeakKw := EnPeakKw(Loads);
  { the demand meter reads the worst quarter hour, and the charge repeats
    twelve times a year whether that quarter hour ever happens again }
  Result.DemandCharge := Result.DemandPeakKw * T.DemandPerKwMonth * 12;
  if Result.EnergyKwh > 0 then
    Result.AveragePrice := Result.EnergyCost / Result.EnergyKwh
  else
    Result.AveragePrice := 0;
  Result.Total := Result.EnergyCost + Result.DemandCharge;
end;

{ --- process shifting --------------------------------------------------- }

function EnShiftLoad(const Loads, Shiftable: TEnLoads; const Share: Double;
  const HeadroomKw: Double; const Loss: Double): TEnShift;
var
  I, N: Integer;
  Absorb, Want, PerSlot, Room: Double;
begin
  Result.Loads := Copy(Loads);
  Result.ShiftableKwh := EnEnergyKwh(Shiftable);
  Result.DeliveredKwh := 0;
  Result.LostKwh := 0;
  Result.CapHit := False;
  if (Result.ShiftableKwh <= 0) or (Share <= 0) or (Loss < 1) then
    Exit;

  { the valley can only absorb what its spare capacity allows, and the energy
    that leaves is that cap multiplied by the loss }
  N := EnPeriodSlots(epValley);
  Absorb := Max(0, HeadroomKw) * EnSlotHours * N;

  Want := Result.ShiftableKwh * Min(Share, 1.0);
  if Want > Absorb * Loss then
  begin
    Want := Absorb * Loss;
    Result.CapHit := True;
  end;

  PerSlot := Min(1.0, Want / Result.ShiftableKwh);
  for I := 0 to High(Loads) do
  begin
    Room := Shiftable[I] * PerSlot;
    if Room > Loads[I] then
      Room := Loads[I];
    if Room <= 0 then
      Continue;
    Result.Loads[I] := Result.Loads[I] - Room;
    Result.DeliveredKwh := Result.DeliveredKwh + Room * EnSlotHours;
  end;

  { what left the expensive side is before the loss, what arrives is after }
  if Loss > 1 then
  begin
    { what left the expensive side is Removed, what arrives is Removed / Loss,
      so the difference is the loss and the day's energy falls by exactly it }
    Result.LostKwh := Result.DeliveredKwh - Result.DeliveredKwh / Loss;
    Result.DeliveredKwh := Result.DeliveredKwh / Loss;
  end;
  if not Result.CapHit then
    Result.CapHit := Result.DeliveredKwh < Result.ShiftableKwh * Min(Share, 1.0)
      / Loss - 1e-6;

  if N > 0 then
  begin
    PerSlot := Result.DeliveredKwh / N;
    for I := 0 to High(Loads) do
      if EnPeriodOfSlot(I) = epValley then
        Result.Loads[I] := Result.Loads[I] + PerSlot / EnSlotHours;
  end;
end;

{ --- storage ------------------------------------------------------------ }

function EnDispatch(const Loads: TEnLoads; const T: TEnTariff;
  const CapKwh, PowerKw, Rte, CycleCostPerKwh: Double): TEnStorage;
var
  I, A, B, Best, Tmp, N: Integer;
  Idx: array of Integer;
  Soc, Take, Trial, E, Revenue, Peak0: Double;
begin
  Result.CapKwh := CapKwh;
  Result.PowerKw := PowerKw;
  Result.Valid := False;
  Result.Message := '';
  Result.Arbitrage := 0;
  Result.ChargeCost := 0;
  Result.CycleCost := 0;
  Result.DemandSaved := 0;
  Result.CapexYear := 0;
  Result.Net := 0;
  Result.ChargeKwh := 0;
  Result.DischargeKwh := 0;
  Result.Loads := Copy(Loads);

  if CapKwh <= 0 then
  begin
    Result.Valid := True;
    Result.Message := 'no battery';
    Exit;
  end;
  if PowerKw <= 0 then
  begin
    Result.Message := 'power must be positive';
    Exit;
  end;
  if (Rte <= 0) or (Rte > 1) then
  begin
    Result.Message := 'round-trip efficiency must be in (0, 1]';
    Exit;
  end;

  Soc := 0;
  Peak0 := EnPeakKw(Loads);

  { --- charge, valley only, cheapest first --- }
  N := EnPeriodSlots(epValley);
  SetLength(Idx, N);
  N := 0;
  for I := 0 to High(Loads) do
    if EnPeriodOfSlot(I) = epValley then
    begin
      Idx[N] := I;
      Inc(N);
    end;
  SetLength(Idx, N);
  { cheapest hour first; at equal price the emptiest one, because charging
    into the morning ramp is how a battery creates the very peak it was bought
    to remove }
  for A := 0 to High(Idx) - 1 do
  begin
    Best := A;
    for B := A + 1 to High(Idx) do
      if (EnSlotPrice(Idx[B], T) < EnSlotPrice(Idx[Best], T))
      or ((EnSlotPrice(Idx[B], T) = EnSlotPrice(Idx[Best], T))
        and (Loads[Idx[B]] < Loads[Idx[Best]])) then
        Best := B;
    if Best <> A then
    begin
      Tmp := Idx[A];
      Idx[A] := Idx[Best];
      Idx[Best] := Tmp;
    end;
  end;

  for I := 0 to High(Idx) do
  begin
    if Soc >= CapKwh then
      Break;
    { the meter is on the grid side: storing Take needs Take * Rte inside }
    Take := Min(PowerKw * EnSlotHours, (CapKwh - Soc) / Rte);
    { a battery that creates a new peak while charging has bought itself a
      bigger demand charge; the headroom under the existing peak is the real
      charging capacity of the site }
    if Result.Loads[Idx[I]] * EnSlotHours + Take > Peak0 * EnSlotHours then
      Take := Peak0 * EnSlotHours - Result.Loads[Idx[I]] * EnSlotHours;
    if Take <= 0 then
      Continue;
    Soc := Soc + Take * Rte;
    Result.ChargeKwh := Result.ChargeKwh + Take;
    Result.ChargeCost := Result.ChargeCost + Take * EnSlotPrice(Idx[I], T);
    E := Take / EnSlotHours;
    Result.Loads[Idx[I]] := Result.Loads[Idx[I]] + E;
  end;

  { --- discharge into the top of the curve ---
  A battery is bought to shave the peak and paid by the spread, so the slots
  are taken from the heaviest load down, with the valley excluded: discharging
  into the cheap night would be paying to lose money.  Every candidate keeps
  its own price, so the arbitrage figure is whatever the chosen slots were
  worth rather than an assumed average. }
  N := 0;
  SetLength(Idx, Length(Loads));
  for I := 0 to High(Loads) do
    if EnPeriodOfSlot(I) <> epValley then
    begin
      Idx[N] := I;
      Inc(N);
    end;
  SetLength(Idx, N);
  for A := 0 to High(Idx) - 1 do
  begin
    Best := A;
    for B := A + 1 to High(Idx) do
      if Loads[Idx[B]] > Loads[Idx[Best]] then
        Best := B;
    if Best <> A then
    begin
      Tmp := Idx[A];
      Idx[A] := Idx[Best];
      Idx[Best] := Tmp;
    end;
  end;

  Revenue := 0;
  for I := 0 to High(Idx) do
  begin
    if Soc <= 0 then
      Break;
    Trial := Min(PowerKw * EnSlotHours, Soc);
    if Trial > Loads[Idx[I]] * EnSlotHours then
      Trial := Loads[Idx[I]] * EnSlotHours;
    if Trial <= 0 then
      Continue;
    Soc := Soc - Trial;
    Result.DischargeKwh := Result.DischargeKwh + Trial;
    Revenue := Revenue + Trial * EnSlotPrice(Idx[I], T);
    Result.CycleCost := Result.CycleCost + Trial * CycleCostPerKwh;
    E := Trial / EnSlotHours;
    Result.Loads[Idx[I]] := Result.Loads[Idx[I]] - E;
  end;

  { the spread is the difference between electricity sold at the top and
    electricity bought at the bottom, not the revenue alone }
  Result.Arbitrage := Revenue - Result.ChargeCost;
  Result.Valid := True;
end;

function EnStorageAnnual(const Base: TEnLoads; const Daily: TEnStorage;
  const T: TEnTariff; const CapexPerKwhYear: Double): TEnStorage;
var
  PeakBefore, PeakAfter: Double;
begin
  Result := Daily;
  if not Daily.Valid then
    Exit;
  Result.ChargeKwh := Daily.ChargeKwh * EnDaysPerYear;
  Result.DischargeKwh := Daily.DischargeKwh * EnDaysPerYear;
  Result.Arbitrage := Daily.Arbitrage * EnDaysPerYear;
  Result.ChargeCost := Daily.ChargeCost * EnDaysPerYear;
  Result.CycleCost := Daily.CycleCost * EnDaysPerYear;

  { the same discharge that earns the spread also lowers the quarter hour the
    demand charge is read from; price it from the two peaks rather than
    assuming the battery removed the peak }
  PeakBefore := EnPeakKw(Base);
  PeakAfter := EnPeakKw(Daily.Loads);
  { charging can raise the peak too; that is a negative saving and the account
    has to say so rather than clamp it to zero }
  Result.DemandSaved := (PeakBefore - PeakAfter) * T.DemandPerKwMonth * 12;

  Result.CapexYear := Daily.CapKwh * CapexPerKwhYear;
  Result.Net := Result.Arbitrage + Result.DemandSaved - Result.CycleCost
    - Result.CapexYear;
end;

function EnBestCapacity(const Loads: TEnLoads; const T: TEnTariff;
  const PowerKw, Rte, CycleCostPerKwh, CapexPerKwhYear: Double;
  const Caps: array of Double): Double;
var
  I: Integer;
  Daily, Yearly: TEnStorage;
  Best, Net: Double;
begin
  Best := -1e18;
  Result := 0;
  for I := 0 to High(Caps) do
  begin
    Daily := EnDispatch(Loads, T, Caps[I], PowerKw, Rte, CycleCostPerKwh);
    if not Daily.Valid then
      Continue;
    Yearly := EnStorageAnnual(Loads, Daily, T, CapexPerKwhYear);
    Net := Yearly.Net;
    if Net > Best then
    begin
      Best := Net;
      Result := Caps[I];
    end;
  end;
  if Best < -1e17 then
    Result := 0;
end;

end.
