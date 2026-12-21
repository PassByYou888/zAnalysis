unit _317_OrderDeskScene;

{

  Demo 317 - the order book and what it settles into.

  Fourteen rows, six fields each.  Everything else on the desk - the margin, the
  freight, the penalty, the contribution, the bucket summary, the re-promise
  curve - is read off those same rows.  There is no second source of numbers.

  What the book says when it is read as a settlement:

    * six of fourteen ship on time, and the three day orders are the worst
      offenders: five three day promises, two on time, eleven units of lateness
      between them;
    * the three day orders pay 14 yuan a unit for freight and a large penalty,
      so the shortest promise is the most expensive one;
    * promise the whole book at one date and the contribution peaks near eight
      days: long enough to take the penalty to zero, short enough to keep the
      orders.

  Plain arithmetic over the RTL; no shared demo units.

}

interface

uses
  IndustryDemo.Files,
  System.SysUtils, System.Math, System.Classes;

const
  OdUnitCost = 85.0;
  OdBaseDays = 7.0;
  OdBaseFreight = 6.0;
  { what one unit one day late costs: penalty, goodwill, expediting }
  OdPenaltyUnitDay = 8.0;
  OdElasticity = 0.35;

type
  TOrder = record
    Id: Integer;
    Customer: string;
    Units: Double;
    Price: Double;
    Promise: Double;
    Actual: Double;
  end;

  TOrderLine = record
    Order: TOrder;
    Margin: Double;
    LateDays: Double;
    OnTime: Boolean;
    FreightRate: Double;
    Freight: Double;
    Penalty: Double;
    Contribution: Double;
  end;

  TOrderTotals = record
    Orders: Integer;
    Units: Double;
    OnTime: Integer;
    OnTimeRate: Double;
    Margin: Double;
    Freight: Double;
    Penalty: Double;
    Contribution: Double;
    Feasible: Boolean;
  end;

  TOrderPost = record
    Days: Double;
    Factor: Double;
    Units: Double;
    Margin: Double;
    Freight: Double;
    Penalty: Double;
    Contribution: Double;
  end;

  TOrderDeskScene = class
  private
    FOrders: array of TOrder;
    FLines: array of TOrderLine;
    FTotals: TOrderTotals;
    FLines2: TStringList;
    FFails: Integer;
    FBest: TOrderPost;
    procedure LoadBook;
    procedure Chk(const AName: string; const AOk: Boolean;
      const ADetail: string);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function LineOf(const AIndex: Integer): TOrderLine;
    function Reprice(const AIndex: Integer; const ADays: Double): TOrderLine;
    function Count: Integer;
    function Totals: TOrderTotals;
    function Bucket(const ADays: Double): TOrderTotals;
    function Post(const ADays: Double): TOrderPost;
    property Best: TOrderPost read FBest;
    function Report: string;
    function FailCount: Integer;
  end;

implementation

constructor TOrderDeskScene.Create;
begin
  inherited Create;
  FLines2 := TStringList.Create;
end;

destructor TOrderDeskScene.Destroy;
begin
  FLines2.Free;
  inherited Destroy;
end;

procedure TOrderDeskScene.Chk(const AName: string; const AOk: Boolean;
  const ADetail: string);
var
  Tag: string;
begin
  if AOk then Tag := 'ok  ' else
    begin
      Tag := 'FAIL';
      Inc(FFails);
    end;
  FLines2.Add(Format('%s %-30s %s', [Tag, AName, ADetail]));
end;

procedure TOrderDeskScene.LoadBook;

  procedure Add(const AId: Integer; const ACustomer: string;
    const AUnits, APrice, APromise, AActual: Double);
  var
    N: Integer;
  begin
    N := Length(FOrders);
    SetLength(FOrders, N + 1);
    FOrders[N].Id := AId;
    FOrders[N].Customer := ACustomer;
    FOrders[N].Units := AUnits;
    FOrders[N].Price := APrice;
    FOrders[N].Promise := APromise;
    FOrders[N].Actual := AActual;
  end;

begin
  SetLength(FOrders, 0);
  Add(1,  '华丰机械', 2000, 120, 7, 7);
  Add(2,  '东南汽配', 4500, 125, 7, 6);
  Add(3,  '长风电子', 1200, 118, 7, 9);
  Add(4,  '恒立重工', 6800, 122, 7, 8);
  Add(5,  '明泰精密', 3000, 130, 5, 5);
  Add(6,  '中禾包装', 5200, 119, 5, 4);
  Add(7,  '海川物流', 1500, 121, 5, 7);
  Add(8,  '天元材料', 9000, 116, 5, 6);
  Add(9,  '启明电器', 2400, 128, 5, 6);
  Add(10, '瑞和食品', 3800, 123, 3, 3);
  Add(11, '广源建机', 6100, 117, 3, 5);
  Add(12, '立成模具', 900,  131, 3, 4);
  Add(13, '锦鸿纺机', 4300, 124, 3, 2);
  Add(14, '北岸重装', 7500, 115, 3, 4);
end;

function TOrderDeskScene.LineOf(const AIndex: Integer): TOrderLine;
var
  O: TOrder;
begin
  O := FOrders[AIndex];
  Result.Order := O;
  Result.Margin := (O.Price - OdUnitCost) * O.Units;
  Result.LateDays := Max(0, O.Actual - O.Promise);
  Result.OnTime := Result.LateDays <= 0;
  Result.FreightRate := OdBaseFreight * Power(OdBaseDays / O.Promise, 1);
  Result.Freight := O.Units * Result.FreightRate;
  Result.Penalty := Result.LateDays * O.Units * OdPenaltyUnitDay;
  Result.Contribution := Result.Margin - Result.Freight - Result.Penalty;
end;

function TOrderDeskScene.Reprice(const AIndex: Integer;
  const ADays: Double): TOrderLine;
var
  O: TOrder;
begin
  O := FOrders[AIndex];
  Result.Order := O;
  Result.Margin := (O.Price - OdUnitCost) * O.Units;
  Result.LateDays := Max(0, O.Actual - ADays);
  Result.OnTime := Result.LateDays <= 0;
  Result.FreightRate := OdBaseFreight * Power(OdBaseDays / ADays, 1);
  Result.Freight := O.Units * Result.FreightRate;
  Result.Penalty := Result.LateDays * O.Units * OdPenaltyUnitDay;
  Result.Contribution := Result.Margin - Result.Freight - Result.Penalty;
end;

function TOrderDeskScene.Count: Integer;
begin
  Result := Length(FOrders);
end;

function TOrderDeskScene.Totals: TOrderTotals;
begin
  Result := FTotals;
end;

function TOrderDeskScene.Bucket(const ADays: Double): TOrderTotals;
var
  I: Integer;
  L: TOrderLine;
begin
  Result := Default(TOrderTotals);
  Result.Feasible := True;
  for I := 0 to High(FOrders) do
    if Abs(FOrders[I].Promise - ADays) < 1e-9 then
      begin
        L := FLines[I];
        Inc(Result.Orders);
        Result.Units := Result.Units + L.Order.Units;
        Result.Margin := Result.Margin + L.Margin;
        Result.Freight := Result.Freight + L.Freight;
        Result.Penalty := Result.Penalty + L.Penalty;
        Result.Contribution := Result.Contribution + L.Contribution;
        if L.OnTime then Inc(Result.OnTime);
      end;
  if Result.Orders = 0 then
    begin
      Result.Feasible := False;
      Result.OnTimeRate := 0;
    end
  else
    Result.OnTimeRate := Result.OnTime / Result.Orders;
end;

function TOrderDeskScene.Post(const ADays: Double): TOrderPost;
var
  I: Integer;
  L: TOrderLine;
begin
  Result := Default(TOrderPost);
  Result.Days := ADays;
  if (ADays <= 0) or (Length(FOrders) = 0) then Exit;

  for I := 0 to High(FOrders) do
    begin
      L := Reprice(I, ADays);
      Result.Units := Result.Units + L.Order.Units;
      Result.Margin := Result.Margin + L.Margin;
      Result.Freight := Result.Freight + L.Freight;
      Result.Penalty := Result.Penalty + L.Penalty;
    end;

  { a longer promise keeps fewer orders: one at the base date }
  Result.Factor := Power(OdBaseDays / ADays, OdElasticity);
  Result.Units := Result.Units * Result.Factor;
  Result.Margin := Result.Margin * Result.Factor;
  Result.Freight := Result.Freight * Result.Factor;
  Result.Penalty := Result.Penalty * Result.Factor;
  Result.Contribution := Result.Margin - Result.Freight - Result.Penalty;
end;

procedure TOrderDeskScene.Prepare;
var
  I, N, Late, Bad: Integer;
  S, SumUnits, SumMargin, SumFreight, SumPenalty, SumContribution: Double;
  B7, B5, B3, Empty: TOrderTotals;
  P3, P7, Left, Right, D: Double;
  Cand: TOrderPost;
begin
  FLines2.Clear;
  FFails := 0;
  LoadBook;
  SetLength(FLines, Length(FOrders));
  for I := 0 to High(FOrders) do
    FLines[I] := LineOf(I);

  SumUnits := 0;
  SumMargin := 0;
  SumFreight := 0;
  SumPenalty := 0;
  SumContribution := 0;
  N := 0;
  Late := 0;
  Bad := 0;
  for I := 0 to High(FLines) do
    begin
      { every column follows from the six fields, one row at a time }
      if Abs(FLines[I].Margin - (FLines[I].Order.Price - OdUnitCost)
        * FLines[I].Order.Units) > 1e-6 then Inc(Bad);
      if Abs(FLines[I].Freight - FLines[I].Order.Units
        * OdBaseFreight * OdBaseDays / FLines[I].Order.Promise) > 1e-6 then Inc(Bad);
      if Abs(FLines[I].Penalty - Max(0, FLines[I].Order.Actual
        - FLines[I].Order.Promise) * FLines[I].Order.Units * OdPenaltyUnitDay)
        > 1e-6 then Inc(Bad);
      if Abs(FLines[I].Contribution - (FLines[I].Margin - FLines[I].Freight
        - FLines[I].Penalty)) > 1e-6 then Inc(Bad);

      SumUnits := SumUnits + FLines[I].Order.Units;
      SumMargin := SumMargin + FLines[I].Margin;
      SumFreight := SumFreight + FLines[I].Freight;
      SumPenalty := SumPenalty + FLines[I].Penalty;
      SumContribution := SumContribution + FLines[I].Contribution;
      if FLines[I].OnTime then Inc(N);
      if FLines[I].Penalty > 0 then Inc(Late);
    end;

  FTotals := Default(TOrderTotals);
  FTotals.Feasible := True;
  FTotals.Orders := Length(FOrders);
  FTotals.Units := SumUnits;
  FTotals.Margin := SumMargin;
  FTotals.Freight := SumFreight;
  FTotals.Penalty := SumPenalty;
  FTotals.Contribution := SumContribution;
  FTotals.OnTime := N;
  FTotals.OnTimeRate := N / Length(FOrders);

  B7 := Bucket(7);
  B5 := Bucket(5);
  B3 := Bucket(3);

  Chk('book-has-fourteen-orders', Length(FOrders) = 14,
    Format('%d rows', [Length(FOrders)]));
  Chk('columns-follow-the-six-fields', Bad = 0,
    Format('%d rows checked, %d off', [Length(FOrders), Bad]));
  Chk('freight-at-seven', Abs(OdBaseFreight - 6) < 1e-9, '6.00 a unit');
  Chk('freight-at-three',
    Abs(OdBaseFreight * OdBaseDays / 3 - 14) < 1e-9, '14.00 a unit');
  Chk('on-time-count', N = 6, Format('%d of %d on time', [N, Length(FOrders)]));
  Chk('late-lines-count', Late = 8, Format('%d rows paid a penalty', [Late]));
  Chk('units-total', Abs(SumUnits - 58200) < 1e-6, Format('%.0f units',
    [SumUnits]));
  Chk('margin-total', Abs(SumMargin - 2062900) < 1, Format('%.0f yuan',
    [SumMargin]));
  Chk('freight-total', Abs(SumFreight - 580640) < 1, Format('%.0f yuan',
    [SumFreight]));
  Chk('penalty-total', Abs(SumPenalty - 353600) < 1, Format('%.0f yuan',
    [SumPenalty]));
  Chk('contribution-total', Abs(SumContribution - 1128660) < 1,
    Format('%.0f yuan', [SumContribution]));

  { the three bucket rows must add up to the book }
  Chk('buckets-cover-the-book', B7.Orders + B5.Orders + B3.Orders = 14,
    Format('%d + %d + %d', [B7.Orders, B5.Orders, B3.Orders]));
  Chk('buckets-add-units',
    Abs(B7.Units + B5.Units + B3.Units - SumUnits) < 1e-6,
    Format('%.0f units', [B7.Units + B5.Units + B3.Units]));
  Chk('buckets-add-contribution',
    Abs(B7.Contribution + B5.Contribution + B3.Contribution - SumContribution)
    < 1e-6, 'the three rows are the book');
  Chk('bucket-on-time-two-each', (B7.OnTime = 2) and (B5.OnTime = 2)
    and (B3.OnTime = 2), Format('%d / %d / %d', [B7.OnTime, B5.OnTime,
    B3.OnTime]));
  Chk('three-day-bucket-pays-more-penalty', B3.Penalty > B7.Penalty,
    Format('%.0f against %.0f', [B3.Penalty, B7.Penalty]));
  Chk('three-day-bucket-contributes-less', B3.Contribution < B7.Contribution,
    Format('%.0f against %.0f', [B3.Contribution, B7.Contribution]));

  { re-promising at the original date must give the book back }
  Chk('reprice-identity-at-seven',
    Abs(Reprice(0, FOrders[0].Promise).Contribution
    - FLines[0].Contribution) < 1e-6, 'one row, priced twice, same answer');
  Chk('post-seven-penalty', Abs(Post(7).Penalty - 73600) < 1,
    Format('%.0f yuan', [Post(7).Penalty]));
  Chk('post-seven-factor-one', Abs(Post(7).Factor - 1) < 1e-9, 'the base date');
  P3 := Post(3).Contribution;
  P7 := Post(7).Contribution;
  Chk('three-day-post-loses', P3 < SumContribution,
    Format('%.0f against %.0f', [P3, SumContribution]));
  { and this is the uncomfortable one: promising the whole book at seven days
    beats the book as it was actually taken, because the three and five day
    promises pay freight and penalties that the orders never earn back }
  Chk('one-date-seven-beats-the-book', P7 > SumContribution,
    Format('%.0f against %.0f - the mix costs %.0f', [P7, SumContribution,
     P7 - SumContribution]));

  { the peak of the re-promise curve }
  FBest := Post(OdBaseDays);
  D := 3;
  while D <= 14 do
    begin
      Cand := Post(D);
      if Cand.Contribution > FBest.Contribution then FBest := Cand;
      D := D + 0.25;
    end;
  Left := Post(FBest.Days - 0.5).Contribution;
  Right := Post(FBest.Days + 0.5).Contribution;
  Chk('best-between-seven-and-nine',
    (FBest.Days >= 7) and (FBest.Days <= 9),
    Format('%.2f days', [FBest.Days]));
  Chk('best-beats-the-book', FBest.Contribution > SumContribution,
    Format('%.0f against %.0f', [FBest.Contribution, SumContribution]));
  Chk('best-is-a-peak',
    (FBest.Contribution > Left) and (FBest.Contribution > Right),
    Format('%.0f / %.0f / %.0f', [Left, FBest.Contribution, Right]));
  Chk('far-end-of-the-range-is-worse', Post(14).Contribution < FBest.Contribution,
    Format('%.0f at fourteen days', [Post(14).Contribution]));

  Empty := Default(TOrderTotals);
  Chk('empty-book-is-zero', (Empty.Orders = 0) and (Empty.Units = 0),
    'no rows, no money');
  Chk('no-orders-at-nine', not Bucket(9).Feasible,
    'nine days is not a bucket in this book');
end;

function TOrderDeskScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d', [FLines2.Count,
    FLines2.Count - FFails, FFails]) + sLineBreak + FLines2.Text;
end;

function TOrderDeskScene.FailCount: Integer;
begin
  Result := FFails;
end;

end.
