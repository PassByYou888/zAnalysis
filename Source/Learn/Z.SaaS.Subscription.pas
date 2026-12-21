unit Z.SaaS.Subscription;

{
  Recurring revenue arithmetic for a subscription business.  The bridge is the
  point: MRR does not "grow 20%", it moves in five named directions and the
  five must close.

      Opening + New + Expansion - Contraction - Churn = Closing

  On top of that bridge sit the ratios investors actually quote: net dollar
  retention (expansion included), gross retention (expansion excluded), the
  quick ratio (growth bought per dollar of leakage), Rule of 40, and the magic
  number that ties sales spend to new ARR.  Each is defined here so two teams
  cannot report different NDR from the same ledger.

  Cohort retention is a survival curve; its area is the average life of a
  customer, which is the denominator every LTV claim silently assumes.
}

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Industry.Common;

type
  TIndMRRBridge = record
    Opening, New, Expansion, Contraction, Churn, Closing: Double;
    { Closing recomputed from the four movements, to expose a ledger that does
      not tie out. }
    ImpliedClosing: Double;
    NDR, GRR, QuickRatio: Double;
    Valid: Boolean;
    Message: string;
  end;

  TIndCohort = record
    Retention: TIndFloatArray;
    AverageLifeMonths: Double;
    Month1Retention, Month12Retention: Double;
    Valid: Boolean;
    Message: string;
  end;

{ Closing is supplied so the caller must reconcile to the actual ledger, not
  to a number derived from the same movements being tested. }
function MRRBridge(const Opening, New, Expansion, Contraction, Churn,
  Closing: Double; out Bridge: TIndMRRBridge): Boolean;

{ Growth rate plus profit margin; 40 or more is the rule.  Pass margin as a
  fraction (0.10 = 10%), and a negative margin is legitimate. }
function RuleOf40(const GrowthRate, ProfitMargin: Double): Double;

{ Net new ARR this period over sales and marketing spend last period. }
function MagicNumber(const NetNewARR, PriorSalesMarketingSpend: Double): Double;

{ Retention array starts at 1.0 for month zero (or the first paid month) and
  holds the share still present at each later month. }
function CohortRetention(const Retention: TIndFloatArray; out Cohort: TIndCohort): Boolean;

implementation

function MRRBridge(const Opening, New, Expansion, Contraction, Churn,
  Closing: Double; out Bridge: TIndMRRBridge): Boolean;
const
  Tol = 1E-6;
begin
  Bridge.Opening := Opening;
  Bridge.New := New;
  Bridge.Expansion := Expansion;
  Bridge.Contraction := Contraction;
  Bridge.Churn := Churn;
  Bridge.Closing := Closing;
  Bridge.ImpliedClosing := 0;
  Bridge.NDR := 0;
  Bridge.GRR := 0;
  Bridge.QuickRatio := 0;
  Bridge.Valid := False;
  Bridge.Message := '';
  Result := False;

  if Opening <= 0 then
    begin
      Bridge.Message := 'opening MRR must be positive';
      Exit;
    end;
  if (New < 0) or (Expansion < 0) or (Contraction < 0) or (Churn < 0) then
    begin
      Bridge.Message := 'movements are magnitudes and cannot be negative';
      Exit;
    end;

  Bridge.ImpliedClosing := Opening + New + Expansion - Contraction - Churn;
  if Abs(Bridge.ImpliedClosing - Closing) > Tol * Max(1.0, Abs(Closing)) then
    begin
      { A bridge that does not close usually means downgrades were booked as
        churn, or a reactivation was booked as new. }
      Bridge.Message := Format('bridge does not close: implied %.2f vs reported %.2f',
        [Bridge.ImpliedClosing, Closing]);
      Exit;
    end;

  Bridge.NDR := (Opening + Expansion - Contraction - Churn) / Opening;
  Bridge.GRR := (Opening - Contraction - Churn) / Opening;
  if (Contraction + Churn) > 1E-12 then
      Bridge.QuickRatio := (New + Expansion) / (Contraction + Churn)
  else
      Bridge.QuickRatio := 0;

  Bridge.Valid := True;
  Bridge.Message := Format('NDR %.1f%% GRR %.1f%% quick %.2f',
    [Bridge.NDR * 100, Bridge.GRR * 100, Bridge.QuickRatio]);
  Result := True;
end;

function RuleOf40(const GrowthRate, ProfitMargin: Double): Double;
begin
  Result := GrowthRate + ProfitMargin;
end;

function MagicNumber(const NetNewARR, PriorSalesMarketingSpend: Double): Double;
begin
  if PriorSalesMarketingSpend <= 0 then
      Exit(0);
  Result := NetNewARR / PriorSalesMarketingSpend;
end;

function CohortRetention(const Retention: TIndFloatArray; out Cohort: TIndCohort): Boolean;
var
  I: Integer;
  Sum: Double;
begin
  Cohort.Retention := nil;
  Cohort.AverageLifeMonths := 0;
  Cohort.Month1Retention := 0;
  Cohort.Month12Retention := 0;
  Cohort.Valid := False;
  Cohort.Message := '';
  Result := False;

  if Length(Retention) < 2 then
    begin
      Cohort.Message := 'a cohort curve needs at least two points';
      Exit;
    end;

  SetLength(Cohort.Retention, Length(Retention));
  for I := 0 to High(Retention) do
    begin
      if (Retention[I] < -1E-9) or (Retention[I] > 1.0 + 1E-9) then
        begin
          Cohort.Message := Format('retention at point %d is outside [0,1]', [I]);
          Exit;
        end;
      Cohort.Retention[I] := IndClamp(Retention[I], 0.0, 1.0);
      if I > 0 then
          if Cohort.Retention[I] > Cohort.Retention[I - 1] + 1E-9 then
            begin
              Cohort.Message := 'retention cannot rise; a cohort only shrinks';
              Exit;
            end;
    end;

  { Average life is the area under the survival curve, in months, when the
    points are one month apart.  Trapezoid, because the curve is a step
    function observed at month ends and the trapezoid is the conservative
    reading of that. }
  Sum := 0;
  for I := 1 to High(Retention) do
      Sum := Sum + 0.5 * (Cohort.Retention[I - 1] + Cohort.Retention[I]);
  Cohort.AverageLifeMonths := Sum;
  if High(Retention) >= 1 then
      Cohort.Month1Retention := Cohort.Retention[1];
  if High(Retention) >= 12 then
      Cohort.Month12Retention := Cohort.Retention[12];

  Cohort.Valid := True;
  Cohort.Message := Format('%d points, average life %.2f months',
    [Length(Cohort.Retention), Cohort.AverageLifeMonths]);
  Result := True;
end;

end.
