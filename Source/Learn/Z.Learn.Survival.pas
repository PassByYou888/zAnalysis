{
  Kaplan-Meier survival curves and a two-sample log-rank test.

  A record is (duration, event).  Event=False means censored: the user was
  still active when the observation window closed.  The demo uses monthly
  churn, so duration is an integer month.
}

unit Z.Learn.Survival;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes, Z.Core, Z.Learn;

type
  TSurvivalRecord = record
    Duration: Integer;
    Event: Boolean;
  end;
  TSurvivalData = array of TSurvivalRecord;

  TKaplanPoint = record
    Time: Integer;
    AtRisk: Integer;
    Events: Integer;
    Survival: Double;
  end;
  TKaplanCurve = array of TKaplanPoint;

procedure KaplanMeier(const Data: TSurvivalData; const MaxTime: Integer;
  out Curve: TKaplanCurve);
function LogRankTest(const A, B: TSurvivalData;
  out ChiSquare, PValue: Double): Boolean;
function SurvivalAt(const Curve: TKaplanCurve; const Month: Integer): Double;
function MedianSurvival(const Curve: TKaplanCurve; const MaxTime: Integer): Double;

implementation

procedure KaplanMeier(const Data: TSurvivalData; const MaxTime: Integer;
  out Curve: TKaplanCurve);
var
  T, I, AtRisk, Events, N: Integer;
  S: Double;
begin
  SetLength(Curve, 0);
  N := Length(Data);
  if N = 0 then Exit;
  S := 1;
  for T := 1 to MaxTime do
    begin
      AtRisk := 0;
      Events := 0;
      for I := 0 to N - 1 do
        if Data[I].Duration >= T then
          begin
            Inc(AtRisk);
            if (Data[I].Duration = T) and Data[I].Event then Inc(Events);
          end;
      if (AtRisk > 0) and (Events > 0) then
        S := S * (1 - Events / AtRisk);
      SetLength(Curve, Length(Curve) + 1);
      Curve[High(Curve)].Time := T;
      Curve[High(Curve)].AtRisk := AtRisk;
      Curve[High(Curve)].Events := Events;
      Curve[High(Curve)].Survival := S;
    end;
end;

function SurvivalAt(const Curve: TKaplanCurve; const Month: Integer): Double;
var
  I: Integer;
begin
  Result := 1;
  for I := 0 to High(Curve) do
    if Curve[I].Time <= Month then Result := Curve[I].Survival
    else Break;
end;

function MedianSurvival(const Curve: TKaplanCurve; const MaxTime: Integer): Double;
var
  I: Integer;
begin
  for I := 0 to High(Curve) do
    if Curve[I].Survival <= 0.5 then Exit(Curve[I].Time);
  Result := MaxTime + 1;
end;

function LogRankTest(const A, B: TSurvivalData;
  out ChiSquare, PValue: Double): Boolean;
var
  I, T, N1, N2, D1, D2, D, N, At1, At2: Integer;
  O1, E1, V, Term: Double;
  HasTime: Boolean;
begin
  ChiSquare := 0;
  PValue := 1;
  O1 := 0;
  E1 := 0;
  V := 0;
  for T := 1 to 60 do
    begin
      HasTime := False;
      At1 := 0;
      At2 := 0;
      D1 := 0;
      D2 := 0;
      for I := 0 to High(A) do
        if A[I].Duration >= T then
          begin
            Inc(At1);
            if (A[I].Duration = T) and A[I].Event then
              begin
                Inc(D1);
                HasTime := True;
              end;
          end;
      for I := 0 to High(B) do
        if B[I].Duration >= T then
          begin
            Inc(At2);
            if (B[I].Duration = T) and B[I].Event then
              begin
                Inc(D2);
                HasTime := True;
              end;
          end;
      if not HasTime then Continue;
      N1 := At1;
      N2 := At2;
      N := N1 + N2;
      D := D1 + D2;
      if (N < 2) or (D = 0) then Continue;
      O1 := O1 + D1;
      E1 := E1 + N1 * D / N;
      Term := N1 * N2 * D * (N - D) / (N * N * (N - 1));
      V := V + Term;
    end;
  if V <= 0 then Exit(False);
  ChiSquare := Sqr(O1 - E1) / V;
  PValue := ChiSquareCDistribution(1, ChiSquare);
  Result := True;
end;

end.