{ ****************************************************************************** }
{ * Z.Industry.Warehouse                                                      * }
{ *                                                                            * }
{ * Warehousing economics for a manual pick-from-stock area: aisle geometry,   * }
{ * rectilinear travel, S-shape routing, 2-opt routing, velocity slotting and  * }
{ * the labour cost those three levers actually move.                         * }
{ *                                                                            * }
{ * Why this unit exists: in a manual warehouse pick travel is 50-60 percent   * }
{ * of order labour, and the two things that change it are (a) where the SKU   * }
{ * sits and (b) the sequence the picker walks. Both are computable, both are   * }
{ * measurable, and both are routinely "optimised" by moving racks around      * }
{ * instead. This unit keeps the geometry and the money in one place so a      * }
{ * proposal cannot quote a travel saving that the layout does not support.    * }
{ *                                                                            * }
{ * Contracts that matter:                                                     * }
{ *   - Travel is rectilinear along aisles, not Euclidean. A picker cannot     * }
{ *     walk through a rack; using Euclidean distance understates the real     * }
{ *     route by 20-35 percent and makes every saving look smaller than it is. * }
{ *   - A route that changes aisle must reach a cross aisle first. The         * }
{ *     metric therefore takes the cheaper of the two cross aisles, which is   * }
{ *     what the S-shape heuristic assumes and what 2-opt must respect.        * }
{ *   - Slotting is a permutation of the existing positions, not a new layout: * }
{ *     the position pool is fixed, only the assignment changes. That keeps    * }
{ *     the "after" number honest (nobody demolished a rack).                  * }
{ *   - Every economic figure is derived from metres, seconds and a rate. No   * }
{ *     hard-coded percentage saving appears anywhere in this unit.            * }
{ ****************************************************************************** }

unit Z.Industry.Warehouse;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes, Z.Core, Z.Industry.Common;

type
  { Position inside the pick area: Aisle runs across (0 = leftmost), Bay runs
    along the aisle (0 = at the front cross aisle). }
  TWhPoint = record
    Aisle: Double;
    Bay: Double;
  end;

  TWhSlot = record
    Code: string;
    PicksPerDay: Double;
    Pos: TWhPoint;
    CubePerUnit: Double;
  end;
  TWhSlotArray = array of TWhSlot;
  TWhTour = array of Integer;

  TWhZone = (wzGold, wzSilver, wzBronze);
  TWhZoneArray = array of TWhZone;

  TWhResult = record
    Lines: Integer;
    Orders: Integer;
    TravelM: Double;
    WalkMin: Double;
    LinesPerHour: Double;
    TravelShare: Double;
    SavingM: Double;
    SavingMin: Double;
    SavingPct: Double;
    SavingFTE: Double;
    SavingMoney: Double;
    Verdict: TIndVerdict;
  end;

const
  { Physical constants of the modelled area. Stated here, printed by the demo,
    never hidden inside a formula. }
  WhAislePitchM = 2.60;   { aisle width plus one rack depth }
  WhBayM = 4.00;          { bay pitch along the aisle, six sections per aisle }
  WhAisleLengthM = 24.0;  { distance between the two cross aisles }
  WhDepotAisle = 0.0;
  WhWalkSpeed = 0.85;     { metres per second including acceleration }
  WhPickSeconds = 9.0;    { handling time per line, independent of travel }

function MakeWhPoint(const Aisle, Bay: Double): TWhPoint;
{ Rectilinear distance between two positions, using the cheaper cross aisle. }
function WhTravel(const A, B: TWhPoint): Double;
{ Distance from the depot to a position. }
function WhDepotTravel(const P: TWhPoint): Double;
{ Total walking distance of a closed tour (depot -> lines -> depot). }
function WhTourLength(const Slots: TWhSlotArray; const Lines: TWhTour): Double;
{ Classic S-shape (serpentine) route: aisle by aisle, alternating direction. }
procedure WhSShapedTour(const Slots: TWhSlotArray; const Lines: TWhTour;
  out Tour: TWhTour);
{ Nearest neighbour construction followed by 2-opt, using WhTravel. }
procedure WhOptimalTour(const Slots: TWhSlotArray; const Lines: TWhTour;
  out Tour: TWhTour; out Passes: Integer);
{ Assigns SKUs to positions by pick velocity, fastest to the position nearest
  the depot. The position pool is preserved, so this is a move, not a rebuild. }
procedure WhSlotByVelocity(var Slots: TWhSlotArray; out Zones: TWhZoneArray);
{ Zone of a position, by travel bands from the depot. }
function WhZoneOf(const P: TWhPoint): TWhZone;
{ Turns metres and seconds into the money a proposal quotes. }
function WhEconomics(const OrdersPerDay, LinesPerOrder, MetersBefore,
  MetersAfter: Double; const LaborCostPerHour, PickersPerShift: Double): TWhResult;
{ Travel as a share of total pick labour, given the same inputs. }
function WhTravelShare(const Meters, Lines: Double): Double;
{ Per-order travel when several orders are picked in one trip: the picker
  walks the union of the lines once, so the union tour is shared by the batch.
  This is the lever most manuals call "batch picking" and it is usually worth
  more than routing or slotting on their own. }
function WhBatchTravel(const Slots: TWhSlotArray; const UnionLines: TWhTour;
  const OrdersPerBatch: Integer): Double;
{ True when the tour visits every line exactly once. }
function WhTourValid(const Tour: TWhTour; const LineCount: Integer): Boolean;

implementation

function MakeWhPoint(const Aisle, Bay: Double): TWhPoint;
begin
  Result.Aisle := Aisle;
  Result.Bay := Bay;
end;

function WhTravel(const A, B: TWhPoint): Double;
var
  DX, ViaFront, ViaBack, Direct, BayA, BayB: Double;
begin
  DX := Abs(A.Aisle - B.Aisle) * WhAislePitchM;
  BayA := A.Bay * WhBayM;
  BayB := B.Bay * WhBayM;
  if DX < IndEps then
    begin
      { Same aisle: walking straight along it beats detouring to a cross aisle
        whenever the bays are closer than the round trip would be. }
      Direct := Abs(BayA - BayB);
      ViaFront := BayA + BayB;
      ViaBack := (2 * WhAisleLengthM - BayA - BayB);
      Result := Min(Direct, Min(ViaFront, ViaBack));
      Exit;
    end;
  ViaFront := BayA + DX + BayB;
  ViaBack := (WhAisleLengthM - BayA) + DX + (WhAisleLengthM - BayB);
  Result := Min(ViaFront, ViaBack);
end;

function WhDepotTravel(const P: TWhPoint): Double;
begin
  Result := WhTravel(MakeWhPoint(WhDepotAisle, 0), P);
end;

function WhTourLength(const Slots: TWhSlotArray; const Lines: TWhTour): Double;
var
  I, J, K: Integer;
  Depot: TWhPoint;
begin
  Result := 0;
  if Length(Lines) = 0 then Exit;
  Depot := MakeWhPoint(WhDepotAisle, 0);
  Result := WhTravel(Depot, Slots[Lines[0]].Pos);
  for I := 1 to High(Lines) do
    begin
      J := Lines[I - 1];
      K := Lines[I];
      Result := Result + WhTravel(Slots[J].Pos, Slots[K].Pos);
    end;
  Result := Result + WhTravel(Slots[Lines[High(Lines)]].Pos, Depot);
end;

function WhBatchTravel(const Slots: TWhSlotArray; const UnionLines: TWhTour;
  const OrdersPerBatch: Integer): Double;
begin
  Result := 0;
  if OrdersPerBatch < 1 then Exit;
  if Length(UnionLines) = 0 then Exit;
  Result := WhTourLength(Slots, UnionLines) / OrdersPerBatch;
end;

function WhTourValid(const Tour: TWhTour; const LineCount: Integer): Boolean;
var
  I, J: Integer;
begin
  Result := Length(Tour) = LineCount;
  if not Result then Exit;
  for I := 0 to High(Tour) do
    for J := I + 1 to High(Tour) do
      if Tour[I] = Tour[J] then Exit(False);
end;

{ S-shape: sort the lines by aisle, walk each visited aisle from one end to the
  other, alternating the direction so the picker never back-tracks inside an
  aisle. This is the route most sites actually run without a WMS. }
procedure WhSShapedTour(const Slots: TWhSlotArray; const Lines: TWhTour;
  out Tour: TWhTour);
var
  I, J, K, N, Item: Integer;
  Path: array of Integer;
  Upward: Boolean;
begin
  SetLength(Tour, 0);
  N := Length(Lines);
  if N = 0 then Exit;
  SetLength(Path, N);
  for I := 0 to N - 1 do Path[I] := Lines[I];
  { Insertion sort on (aisle, bay); N is a pick list, not a data table. }
  for I := 1 to N - 1 do
    begin
      J := I;
      while (J > 0) and ((Slots[Path[J]].Pos.Aisle < Slots[Path[J - 1]].Pos.Aisle)
        or ((Slots[Path[J]].Pos.Aisle = Slots[Path[J - 1]].Pos.Aisle)
        and (Slots[Path[J]].Pos.Bay < Slots[Path[J - 1]].Pos.Bay))) do
        begin
          Item := Path[J];
          Path[J] := Path[J - 1];
          Path[J - 1] := Item;
          Dec(J);
        end;
    end;
  { Reverse every other aisle so the picker walks a serpentine instead of
    returning to the front after each aisle. }
  Upward := True;
  I := 0;
  while I < N do
    begin
      J := I;
      while (J + 1 < N) and (Slots[Path[J + 1]].Pos.Aisle = Slots[Path[J]].Pos.Aisle) do
          Inc(J);
      if not Upward then
        begin
          K := J;
          while K > I do
            begin
              Item := Path[K];
              Path[K] := Path[I];
              Path[I] := Item;
              Inc(I);
              Dec(K);
            end;
        end;
      Upward := not Upward;
      I := J + 1;
    end;
  SetLength(Tour, N);
  for I := 0 to N - 1 do Tour[I] := Path[I];
end;

procedure WhOptimalTour(const Slots: TWhSlotArray; const Lines: TWhTour;
  out Tour: TWhTour; out Passes: Integer);
var
  I, J, K, L, Tmp, Pass, N: Integer;
  BestIdx: Integer;
  BestD, D, Delta, Current: Double;
  Used: array of Boolean;
  Depot: TWhPoint;
  Improved: Boolean;
begin
  N := Length(Lines);
  SetLength(Tour, 0);
  Passes := 0;
  if N = 0 then Exit;
  SetLength(Tour, N);
  SetLength(Used, N);
  for I := 0 to N - 1 do Used[I] := False;
  Depot := MakeWhPoint(WhDepotAisle, 0);

  { Nearest neighbour from the depot. }
  BestIdx := -1;
  BestD := 1.0E30;
  for I := 0 to N - 1 do
    begin
      D := WhTravel(Depot, Slots[Lines[I]].Pos);
      if D < BestD then
        begin
          BestD := D;
          BestIdx := I;
        end;
    end;
  if BestIdx < 0 then Exit;
  Tour[0] := Lines[BestIdx];
  Used[BestIdx] := True;
  for I := 1 to N - 1 do
    begin
      BestIdx := -1;
      BestD := 1.0E30;
      for J := 0 to N - 1 do
        if not Used[J] then
          begin
            D := WhTravel(Slots[Tour[I - 1]].Pos, Slots[Lines[J]].Pos);
            if D < BestD then
              begin
                BestD := D;
                BestIdx := J;
              end;
          end;
      if BestIdx < 0 then Break;
      Tour[I] := Lines[BestIdx];
      Used[BestIdx] := True;
    end;

  { 2-opt on the closed tour. The depot is the implicit endpoint, so the two
    edges touching it are never reversed on their own. }
  if N < 4 then Exit;
  Current := WhTourLength(Slots, Tour);
  for Pass := 1 to 40 do
    begin
      Improved := False;
      for I := 1 to N - 2 do
        for J := I + 1 to N - 1 do
          begin
            K := Tour[I - 1];
            L := Tour[J];
            Delta := WhTravel(Slots[K].Pos, Slots[L].Pos)
              + WhTravel(Slots[Tour[I]].Pos, Slots[Tour[(J + 1) mod N]].Pos)
              - WhTravel(Slots[K].Pos, Slots[Tour[I]].Pos)
              - WhTravel(Slots[L].Pos, Slots[Tour[(J + 1) mod N]].Pos);
            if Delta < -1.0E-9 then
              begin
                K := I;
                L := J;
                while K < L do
                  begin
                    Tmp := Tour[K];
                    Tour[K] := Tour[L];
                    Tour[L] := Tmp;
                    Inc(K);
                    Dec(L);
                  end;
                Current := Current + Delta;
                Improved := True;
              end;
          end;
      Passes := Pass;
      if not Improved then Break;
    end;
end;

function WhZoneOf(const P: TWhPoint): TWhZone;
var
  D: Double;
begin
  D := WhDepotTravel(P);
  { Bands are physical, not a percentile: gold is everything a picker reaches
    in one cross-aisle trip, bronze is the far end of the area. }
  if D <= 6.0 then Result := wzGold
  else if D <= 16.0 then Result := wzSilver
  else Result := wzBronze;
end;

procedure WhSlotByVelocity(var Slots: TWhSlotArray; out Zones: TWhZoneArray);
var
  I, J, N, TmpIdx: Integer;
  PosPool: array of TWhPoint;
  Dist: TIndFloatArray;
  Order: array of Integer;
  TmpSlot: TWhSlot;
begin
  N := Length(Slots);
  SetLength(Zones, N);
  if N = 0 then Exit;
  SetLength(PosPool, N);
  SetLength(Dist, N);
  SetLength(Order, N);
  for I := 0 to N - 1 do
    begin
      PosPool[I] := Slots[I].Pos;
      Dist[I] := WhDepotTravel(PosPool[I]);
      Order[I] := I;
    end;
  { Positions ordered by distance from the depot (insertion sort: the pool is
    a few dozen bays, and determinism matters more than speed here). }
  for I := 1 to N - 1 do
    begin
      J := I;
      while (J > 0) and (Dist[Order[J]] < Dist[Order[J - 1]]) do
        begin
          TmpIdx := Order[J];
          Order[J] := Order[J - 1];
          Order[J - 1] := TmpIdx;
          Dec(J);
        end;
    end;
  { SKUs ordered by pick velocity, fastest first. }
  for I := 0 to N - 2 do
    for J := I + 1 to N - 1 do
      if Slots[J].PicksPerDay > Slots[I].PicksPerDay then
        begin
          TmpSlot := Slots[I];
          Slots[I] := Slots[J];
          Slots[J] := TmpSlot;
        end;
  { Fastest tenant takes the nearest position. Position pool unchanged. }
  for I := 0 to N - 1 do
    begin
      Slots[I].Pos := PosPool[Order[I]];
      Zones[I] := WhZoneOf(Slots[I].Pos);
    end;
end;

function WhTravelShare(const Meters, Lines: Double): Double;
var
  WalkSec, PickSec, Total: Double;
begin
  Result := 0;
  if Lines < 1 then Exit;
  WalkSec := Meters / WhWalkSpeed;
  PickSec := Lines * WhPickSeconds;
  Total := WalkSec + PickSec;
  if Total < IndEps then Exit;
  Result := WalkSec / Total;
end;

function WhEconomics(const OrdersPerDay, LinesPerOrder, MetersBefore,
  MetersAfter: Double; const LaborCostPerHour, PickersPerShift: Double): TWhResult;
var
  LinesDay, WalkMinBefore, WalkMinAfter, PickMin, TotalAfter: Double;
begin
  Result := Default(TWhResult);
  Result.Orders := Round(OrdersPerDay);
  Result.Lines := Round(OrdersPerDay * LinesPerOrder);
  LinesDay := Result.Lines;
  if LinesDay < 1 then Exit;
  Result.TravelM := MetersAfter;
  WalkMinBefore := MetersBefore / WhWalkSpeed / 60.0;
  WalkMinAfter := MetersAfter / WhWalkSpeed / 60.0;
  PickMin := LinesDay * WhPickSeconds / 60.0;
  TotalAfter := WalkMinAfter + PickMin;
  Result.WalkMin := WalkMinAfter;
  Result.LinesPerHour := LinesDay / (TotalAfter / 60.0);
  Result.TravelShare := WalkMinAfter / Max(TotalAfter, IndEps);
  Result.SavingM := Max(0.0, MetersBefore - MetersAfter);
  Result.SavingMin := Max(0.0, WalkMinBefore - WalkMinAfter);
  Result.SavingPct := 0;
  if WalkMinBefore > IndEps then
      Result.SavingPct := Result.SavingMin / WalkMinBefore;
  Result.SavingFTE := 0;
  if PickersPerShift > IndEps then
      Result.SavingFTE := Result.SavingMin / (PickersPerShift * 60.0 * 7.5);
  { Annualised at 250 working days; the demo prints that assumption. }
  Result.SavingMoney := Result.SavingMin / 60.0 * LaborCostPerHour * 250.0;
  if Result.SavingPct >= 0.25 then
      Result.Verdict := ivPass
  else if Result.SavingPct >= 0.10 then
      Result.Verdict := ivWarn
  else
      Result.Verdict := ivFail;
end;

end.
