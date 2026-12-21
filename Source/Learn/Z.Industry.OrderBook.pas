unit Z.Industry.OrderBook;

{
  An order book and the three columns it settles into.

  The desk this belongs to shows a real table: fourteen orders, each with a
   promise, an actual date, a quantity and a price.  Everything else on the
  page is computed from those six fields, and nothing is typed in twice:

    * margin comes from price and cost per unit;
    * freight comes from the promise - a seven day promise rides the normal
     truck, a three day promise flies, and the rate is priced off the promise
     the order was taken at, not off what happened later;
    * penalty comes from the difference between promise and actual - this is
     the only column where the plant's own performance shows up;
    * contribution is margin less freight less penalty.

  The book also answers the question the table cannot: if every order had been
  promised the same number of days, what would the year have earned?  That is a
  re-promise: freight and penalty are recomputed at the new date, and the
  demand is scaled by the promise elasticity from Z.Industry.Promise, because
  a longer promise loses orders even while it costs less to keep.

  All comments in English; the demo is allowed to speak Chinese.
}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, StrUtils,
  Z.Industry.Promise;

type
  TObOrder = record
    Id: Integer;
    Customer: string;
    Units: Double;
    Price: Double;
    { the cash cost of one unit, the same figure the other desks use }
    UnitCost: Double;
    PromiseDays: Double;
    ActualDays: Double;
  end;

  TObOrders = array of TObOrder;

  TObLine = record
    Order: TObOrder;
    Margin: Double;
    LateDays: Double;
    OnTime: Boolean;
    FreightRate: Double;
    Freight: Double;
    Penalty: Double;
    Contribution: Double;
  end;

  TObLines = array of TObLine;

  TObTotals = record
    Orders: Integer;
    Units: Double;
    OnTime: Integer;
    OnTimeRate: Double;
    Margin: Double;
    Freight: Double;
    Penalty: Double;
    Contribution: Double;
    Feasible: Boolean;
    Message: string;
  end;

  { the book re-promised at one common date }
  TObPost = record
    Days: Double;
    DemandFactor: Double;
    Units: Double;
    Margin: Double;
    Freight: Double;
    Penalty: Double;
    Contribution: Double;
    Feasible: Boolean;
  end;

const
  ObBaseDays = 7.0;
  ObBaseFreight = 6.0;
  ObFreightExp = 1.0;
  { what one unit one day late costs: penalty, goodwill, expediting }
  ObPenaltyPerUnitDay = 8.0;
  ObElasticity = 0.35;

{ --- one order ---------------------------------------------------------- }

{ freight per unit at a promise: the normal truck at seven days, an air
  charter at three }
function ObFreightRate(const PromiseDays: Double): Double;

function ObMargin(const Order: TObOrder): Double;

function ObLateDays(const Order: TObOrder): Double;

{ everything the table shows for one order }
function ObEvaluate(const Order: TObOrder): TObLine;

{ --- the book ----------------------------------------------------------- }

function ObSettle(const Orders: TObOrders): TObLines;

function ObTotals(const Orders: TObOrders): TObTotals;

{ the same settlement restricted to the orders taken at one promise, which is
  the summary row the table's reader wants: 7 days, 5 days, 3 days }
function ObTotalsForPromise(const Orders: TObOrders;
  const PromiseDays: Double): TObTotals;

{ --- the re-promise ----------------------------------------------------- }

{ one order priced at a different promise: the units do not move, only the
  freight and the penalty do }
function ObRepriceLine(const Order: TObOrder;
  const Days: Double): TObLine;

{ the whole book at one common promise, demand scaled by the elasticity }
function ObPostAtPromise(const Orders: TObOrders;
  const Days: Double): TObPost;

{ the promise that maximises the book's contribution }
function ObBestPromise(const Orders: TObOrders;
  const MinDays, MaxDays, Step: Double): TObPost;

implementation

function ObFreightRate(const PromiseDays: Double): Double;
begin
  if PromiseDays <= 0 then
    Exit(ObBaseFreight);
  Result := ObBaseFreight * Power(ObBaseDays / PromiseDays, ObFreightExp);
end;

function ObMargin(const Order: TObOrder): Double;
begin
  if Order.Units <= 0 then
    Exit(0);
  Result := (Order.Price - Order.UnitCost) * Order.Units;
end;

function ObLateDays(const Order: TObOrder): Double;
begin
  Result := Max(0, Order.ActualDays - Order.PromiseDays);
end;

function ObPriceLine(const Order: TObOrder; const Days: Double): TObLine;
begin
  Result := Default(TObLine);
  Result.Order := Order;

  Result.Margin := ObMargin(Order);
  Result.LateDays := Max(0, Order.ActualDays - Days);
  Result.OnTime := Result.LateDays <= 0;

  Result.FreightRate := ObFreightRate(Days);
  Result.Freight := Order.Units * Result.FreightRate;
  Result.Penalty := Result.LateDays * Order.Units * ObPenaltyPerUnitDay;
  Result.Contribution := Result.Margin - Result.Freight - Result.Penalty;
end;

function ObEvaluate(const Order: TObOrder): TObLine;
begin
  Result := ObPriceLine(Order, Order.PromiseDays);
end;

function ObRepriceLine(const Order: TObOrder;
  const Days: Double): TObLine;
begin
  Result := ObPriceLine(Order, Days);
end;

function ObSettle(const Orders: TObOrders): TObLines;
var
  I: Integer;
begin
  SetLength(Result, Length(Orders));
  for I := 0 to High(Orders) do
    Result[I] := ObEvaluate(Orders[I]);
end;

function ObTotalsOf(const Lines: TObLines): TObTotals;
var
  I: Integer;
begin
  Result := Default(TObTotals);
  Result.Feasible := True;
  Result.Orders := Length(Lines);
  for I := 0 to High(Lines) do
    begin
      Result.Units := Result.Units + Lines[I].Order.Units;
      Result.Margin := Result.Margin + Lines[I].Margin;
      Result.Freight := Result.Freight + Lines[I].Freight;
      Result.Penalty := Result.Penalty + Lines[I].Penalty;
      Result.Contribution := Result.Contribution + Lines[I].Contribution;
      if Lines[I].OnTime then
        Inc(Result.OnTime);
    end;
  if Result.Orders > 0 then
    Result.OnTimeRate := Result.OnTime / Result.Orders
  else
    Result.OnTimeRate := 0;
end;

function ObTotals(const Orders: TObOrders): TObTotals;
begin
  Result := ObTotalsOf(ObSettle(Orders));
end;

function ObTotalsForPromise(const Orders: TObOrders;
  const PromiseDays: Double): TObTotals;
var
  Lines: TObLines;
  I, N: Integer;
begin
  SetLength(Lines, 0);
  N := 0;
  for I := 0 to High(Orders) do
    if Abs(Orders[I].PromiseDays - PromiseDays) < 1E-9 then
      begin
        SetLength(Lines, N + 1);
        Lines[N] := ObEvaluate(Orders[I]);
        Inc(N);
      end;
  Result := ObTotalsOf(Lines);
  if Result.Orders = 0 then
    begin
      Result.Feasible := False;
      Result.Message := 'no orders taken at ' + FormatFloat('0.#', PromiseDays) + ' days';
    end;
end;

function ObPostAtPromise(const Orders: TObOrders;
  const Days: Double): TObPost;
var
  I: Integer;
  Line: TObLine;
begin
  Result := Default(TObPost);
  Result.Days := Days;
  if (Days <= 0) or (Length(Orders) = 0) then
    begin
      Result.Feasible := False;
      Exit;
    end;

  Result.Feasible := True;
  for I := 0 to High(Orders) do
    begin
      Line := ObRepriceLine(Orders[I], Days);
      Result.Units := Result.Units + Line.Order.Units;
      Result.Margin := Result.Margin + Line.Margin;
      Result.Freight := Result.Freight + Line.Freight;
      Result.Penalty := Result.Penalty + Line.Penalty;
    end;

  { a longer promise keeps fewer orders: the factor is 1 at the base date }
  Result.DemandFactor := PrDemandAtPromise(1, ObBaseDays, Days, ObElasticity);
  Result.Units := Result.Units * Result.DemandFactor;
  Result.Margin := Result.Margin * Result.DemandFactor;
  Result.Freight := Result.Freight * Result.DemandFactor;
  Result.Penalty := Result.Penalty * Result.DemandFactor;
  Result.Contribution := Result.Margin - Result.Freight - Result.Penalty;
end;

function ObBestPromise(const Orders: TObOrders;
  const MinDays, MaxDays, Step: Double): TObPost;
var
  Days: Double;
  Candidate, Best: TObPost;
begin
  Best := ObPostAtPromise(Orders, ObBaseDays);
  Days := MinDays;
  while Days <= MaxDays do
    begin
      Candidate := ObPostAtPromise(Orders, Days);
      if Candidate.Feasible and (Candidate.Contribution > Best.Contribution) then
        Best := Candidate;
      Days := Days + Step;
    end;
  Result := Best;
end;

end.
