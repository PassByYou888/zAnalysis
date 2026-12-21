unit _313_PricingDeskScene;

{

  Demo 313 - pricing desk, arithmetic only.

  One product: list price a thousand, six hundred and fifty of variable cost,
  eighteen thousand units a year, four point eight million of fixed cost.  The
  sales desk wants to give twenty per cent away and promises the volume will
  follow.

  Two questions the desk settles, and they are not the same question:

    * how much extra volume does a discount have to buy before the profit is
      merely unchanged - that is d / (m - d), and it grows faster than the
      discount does;
    * what does a market with a constant elasticity actually deliver - that is
      (1 - d) to the minus e, and at some point it stops keeping up.

  Under a constant elasticity the best discount has a closed form,
  d* = (e m - 1) / (e - 1); at a weak elasticity it is negative, which is the
  arithmetic way of saying that no discount pays at all.

  Port note (lazarus 4.8 / fpc 3.2.2): header only.  The body uses nothing but
  SysUtils, Math and Classes, so it is the Delphi source unchanged.
}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Math, Classes;

type
  TPricingDeskScene = class
  private
    FElasticIdx: Integer;
    FDiscIdx: Integer;
    FReport: TStringList;
    FFails: Integer;
    procedure Chk(const AName: string; const AOk: Boolean;
      const ADetail: string);
    procedure RunChecks;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    procedure SetElasticity(const AIndex: Integer);
    procedure SetDiscount(const AIndex: Integer);
    function Elasticity: Double;
    function ElasticityIndex: Integer;
    function DiscountIndex: Integer;
    function Discount: Double;
    function DiscountAt(const AIndex: Integer): Double;
    function DiscountCount: Integer;
    function PriceAt(const ADiscount: Double): Double;
    function VolumeAt(const ADiscount: Double): Double;
    function VolumeAtE(const ADiscount, AElasticity: Double): Double;
    function ProfitAt(const ADiscount: Double): Double;
    function ProfitAtE(const ADiscount, AElasticity: Double): Double;
    function ProfitBase: Double;
    function ProfitNow: Double;
    function ProfitBest: Double;
    function BestDiscount: Double;
    function BestDiscountAtE(const AElasticity: Double): Double;
    function ClosedFormDiscount(const AElasticity: Double): Double;
    function RequiredLift(const ADiscount: Double): Double;
    function ActualLift(const ADiscount: Double): Double;
    function GainNow: Double;
    function GainBest: Double;
    function MarginUnit: Double;
    function MarginPct: Double;
    function FailCount: Integer;
    function Report: string;
  end;

implementation

const
  ListPrice = 1000.0;
  VarCost = 650.0;
  BaseVolume = 18000.0;
  FixedCost = 4800000.0;
  DiscountCap = 0.35;
  DiscSteps: array[0..6] of Double = (0, 0.05, 0.09, 0.15, 0.20, 0.27, 0.35);

constructor TPricingDeskScene.Create;
begin
  inherited Create;
  FReport := TStringList.Create;
  FElasticIdx := 0;
  FDiscIdx := 4;
end;

destructor TPricingDeskScene.Destroy;
begin
  FReport.Free;
  inherited Destroy;
end;

procedure TPricingDeskScene.Chk(const AName: string; const AOk: Boolean;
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

procedure TPricingDeskScene.Prepare;
begin
  RunChecks;
end;

procedure TPricingDeskScene.SetElasticity(const AIndex: Integer);
begin
  if AIndex < 0 then FElasticIdx := 0
  else if AIndex > 1 then FElasticIdx := 1
  else FElasticIdx := AIndex;
end;

procedure TPricingDeskScene.SetDiscount(const AIndex: Integer);
begin
  if AIndex < 0 then FDiscIdx := 0
  else if AIndex > 6 then FDiscIdx := 6
  else FDiscIdx := AIndex;
end;

function TPricingDeskScene.Elasticity: Double;
begin
  if FElasticIdx = 0 then Result := 3.5 else Result := 2.2;
end;

function TPricingDeskScene.ElasticityIndex: Integer;
begin
  Result := FElasticIdx;
end;

function TPricingDeskScene.DiscountIndex: Integer;
begin
  Result := FDiscIdx;
end;

function TPricingDeskScene.Discount: Double;
begin
  Result := DiscSteps[FDiscIdx];
end;

function TPricingDeskScene.DiscountAt(const AIndex: Integer): Double;
begin
  if (AIndex < 0) or (AIndex > 6) then Result := 0 else Result := DiscSteps[AIndex];
end;

function TPricingDeskScene.DiscountCount: Integer;
begin
  Result := 7;
end;

function TPricingDeskScene.PriceAt(const ADiscount: Double): Double;
begin
  Result := ListPrice * (1 - ADiscount);
end;

function TPricingDeskScene.VolumeAtE(const ADiscount, AElasticity: Double): Double;
begin
  Result := BaseVolume * Power(1 - ADiscount, -AElasticity);
end;

function TPricingDeskScene.VolumeAt(const ADiscount: Double): Double;
begin
  Result := VolumeAtE(ADiscount, Elasticity);
end;

function TPricingDeskScene.ProfitAtE(const ADiscount,
  AElasticity: Double): Double;
begin
  Result := (PriceAt(ADiscount) - VarCost) * VolumeAtE(ADiscount, AElasticity)
    - FixedCost;
end;

function TPricingDeskScene.ProfitAt(const ADiscount: Double): Double;
begin
  Result := ProfitAtE(ADiscount, Elasticity);
end;

function TPricingDeskScene.ProfitBase: Double;
begin
  Result := (ListPrice - VarCost) * BaseVolume - FixedCost;
end;

function TPricingDeskScene.ProfitNow: Double;
begin
  Result := ProfitAt(Discount);
end;

function TPricingDeskScene.ProfitBest: Double;
begin
  Result := ProfitAtE(BestDiscount, Elasticity);
end;

{ A brute force answer, used to keep the closed form honest. }
function TPricingDeskScene.BestDiscountAtE(const AElasticity: Double): Double;
var
  I: Integer;
  D, V, BestV, BestD: Double;
begin
  BestD := 0;
  BestV := ProfitAtE(0, AElasticity);
  for I := 0 to 700 do
    begin
      D := DiscountCap * I / 700;
      V := ProfitAtE(D, AElasticity);
      if V > BestV then
        begin
          BestV := V;
          BestD := D;
        end;
    end;
  Result := BestD;
end;

function TPricingDeskScene.BestDiscount: Double;
begin
  Result := BestDiscountAtE(Elasticity);
end;

function TPricingDeskScene.ClosedFormDiscount(const AElasticity: Double): Double;
var
  M: Double;
begin
  M := (ListPrice - VarCost) / ListPrice;
  Result := (AElasticity * M - 1) / (AElasticity - 1);
end;

{ The lift that leaves the profit exactly where it was: d / (m - d). }
function TPricingDeskScene.RequiredLift(const ADiscount: Double): Double;
begin
  Result := ADiscount / (MarginPct - ADiscount);
end;

function TPricingDeskScene.ActualLift(const ADiscount: Double): Double;
begin
  Result := VolumeAt(ADiscount) / BaseVolume - 1;
end;

function TPricingDeskScene.GainNow: Double;
begin
  Result := ProfitNow - ProfitBase;
end;

function TPricingDeskScene.GainBest: Double;
begin
  Result := ProfitBest - ProfitBase;
end;

function TPricingDeskScene.MarginUnit: Double;
begin
  Result := ListPrice - VarCost;
end;

function TPricingDeskScene.MarginPct: Double;
begin
  Result := (ListPrice - VarCost) / ListPrice;
end;

procedure TPricingDeskScene.RunChecks;
var
  D, Closed, Scanned, Needed, Got: Double;
begin
  Chk('base-profit-identity',
    Abs(ProfitBase - (MarginUnit * BaseVolume - FixedCost)) < 0.5,
    Format('%.0f CNY a year', [ProfitBase]));

  Chk('volume-is-flat-without-discount',
    Abs(VolumeAt(0) - BaseVolume) < 0.5,
    Format('%.0f units at list', [VolumeAt(0)]));

  { a constant elasticity must not be invented at the edges: ten per cent off
    has to buy the same ten per cent more units whatever the base volume }
  { moving from ten to twenty per cent off must multiply the volume by
    (0.80 / 0.90) to the elastic, no matter what the base volume is }
  Chk('elasticity-is-constant',
    Abs((VolumeAtE(0.10, 3.5) / VolumeAtE(0.20, 3.5))
      - Power(0.80 / 0.90, 3.5)) < 1e-9,
    'ratio follows (1-d)^-e');

  Closed := ClosedFormDiscount(3.5);
  Scanned := BestDiscountAtE(3.5);
  Chk('closed-form-matches-the-scan', Abs(Closed - Scanned) < 0.005,
    Format('closed %.3f, scan %.3f', [Closed, Scanned]));

  Chk('closed-form-is-nine-per-cent',
    (Closed > 0.07) and (Closed < 0.11),
    Format('%.1f per cent off', [Closed * 100]));

  Chk('best-beats-list-price', ProfitAtE(Closed, 3.5) > ProfitBase,
    Format('%.0f against %.0f', [ProfitAtE(Closed, 3.5), ProfitBase]));

  Chk('neighbours-earn-less',
    (ProfitAtE(Closed - 0.05, 3.5) < ProfitAtE(Closed, 3.5))
      and (ProfitAtE(Closed + 0.05, 3.5) < ProfitAtE(Closed, 3.5)),
    'both sides of the optimum are worse');

  { the sales desk' twenty per cent }
  D := 0.20;
  Needed := RequiredLift(D);
  Got := ActualLift(D);
  Chk('twenty-per-cent-needs-a-double',
    (Needed > 1.2) and (Needed < 1.5),
    Format('%.0f per cent more volume', [Needed * 100]));

  Chk('twenty-per-cent-just-misses',
    Got < Needed,
    Format('gets %.0f per cent, needs %.0f',
      [Got * 100, Needed * 100]));

  Chk('twenty-per-cent-loses-money', ProfitAt(0.20) < ProfitBase,
    Format('%.0f against %.0f',
      [ProfitAt(0.20), ProfitBase]));

  Chk('weak-elasticity-never-discounts', ClosedFormDiscount(2.2) < 0,
    Format('closed form %.2f', [ClosedFormDiscount(2.2)]));

  Chk('weak-elasticity-says-list-price',
    BestDiscountAtE(2.2) = 0,
    Format('best discount %.0f per cent', [BestDiscountAtE(2.2) * 100]));

  Chk('deep-discount-is-a-loss', ProfitAt(DiscountCap) < ProfitBase / 2,
    Format('%.0f at %.0f per cent off',
      [ProfitAt(DiscountCap), DiscountCap * 100]));

  Chk('required-lift-outruns-the-discount',
    RequiredLift(0.10) > 0.10,
    Format('%.0f per cent off needs %.0f per cent more',
      [10.0, RequiredLift(0.10) * 100]));
end;

function TPricingDeskScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TPricingDeskScene.Report: string;
begin
  Result := FReport.Text;
  Result := Result + 'CHECKS=' + IntToStr(FReport.Count) + ' PASS='
    + IntToStr(FReport.Count - FFails) + ' FAIL=' + IntToStr(FFails)
    + sLineBreak + 'TOTAL_FAIL=' + IntToStr(FFails) + sLineBreak;
end;

end.
