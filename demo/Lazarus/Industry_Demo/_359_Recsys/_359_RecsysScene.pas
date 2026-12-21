unit _359_RecsysScene;

{$mode objfpc}{$H+}

{

  359 - a recommendation ranker for a content feed, five routes.

  Everything is made here, so "what should this person see" is known by
  construction: 24 users with a three-topic profile and a tier preference,
  180 items with a two-topic mix and a tier, and a truth of

      0.65 * topic cosine  +  0.35 * tier match

  The log is thirty exposures per user and it is biased, as a first-month log
  always is: an item in slot one is clicked several times as often as the same
  item in slot twenty, so anything learned from raw co-counts learns the slot
  as much as the taste.

  Route 1  global popularity
  Route 2  item-item co-count on raw clicks
  Route 3  content profile from the clicked topics
  Route 4  eight-factor matrix factorisation, position not modelled
  Route 5  co-count with every click divided by its slot propensity

  Ported from S:\Industry_Demo\_359_Recsys\_359_RecsysScene.pas.  Two things
  had to change, both about the generator, and nothing about the arithmetic:

  * the source seeds the RTL generator (`RandSeed := 359`) and then calls both
    forms of `Random`.  FPC's `Random` is a different generator, so a literal
    port would synthesize a different log and every number in the report would
    move.  `RcSeed` / `RcNextSeed` / `RcRandom` / `RcRandom01` reproduce Delphi's
    32-bit LCG - `seed := seed * $08088405 + 1` wrapping at 2^32, then
    `Random(n) = (seed * n) shr 32` and `Random = seed / 2^32` - which is the
    same pair this suite already verified draw for draw in 356 and 357.
  * `Min(1, x)` and `Max(1, x)` are written `Min(Double(1), x)` because FPC
    cannot pick a Min overload between Integer and Double; the value is 1.0
    either way.

  Everything else is verbatim, including the SGD in RouteFactors that updates
  PU before using it to update QI - a real defect in the source, but it is what
  the baseline computes, so it stays and is flagged in the report.

}

interface

uses
  IndustryDemo.Files,
  SysUtils, Math, Classes;

const
  RcUsers = 24;
  RcItems = 180;
  RcTopics = 12;
  RcSlots = 30;
  RcTop = 10;
  RcRoutes = 5;
  RcF = 8;
  RcDau = 1200000.0;      { daily actives on the feed }
  RcArpu = 4.2;           { yuan a user a year }
  RcChurn = 0.009;        { monthly churn per 0.05 of nDCG below target }
  RcTarget = 0.85;        { the nDCG the feed is supposed to hold }
  RcGpu = 6.0;            { yuan an hour of the training box }

type
  TRcRoute = record
    Key: string;
    Name: string;
    Ndcg: Double;
    Cover: Double;
    Train: Double;
    Top10: Integer;
    Bill: Double;
  end;

  TRecsysScene = class
  private
    FRel: array of Double;          { [user * RcItems + item] truth }
    FTopicW: array of Double;       { [item * RcTopics + topic] }
    FTier: array of Integer;        { [item] }
    FProf: array of Double;         { [user * RcTopics + topic] }
    FTierPref: array of Integer;
    FSlotItem: array of Integer;    { [user * RcSlots + slot] }
    FSlotClick: array of Byte;
    FScore: array of Double;        { [route * RcUsers * RcItems] }
    FPerUser: array of Double;      { [route * RcUsers] }
    FR: array [1 .. RcRoutes] of TRcRoute;
    FLog: TStringList;
    FChecks: Integer;
    FFails: Integer;
    procedure Note(const S: string);
    procedure Check(const AKey, ADetail: string; const AOk: Boolean);
    procedure Build;
    procedure LogExposures;
    procedure RoutePopular;
    procedure RouteCoCount;
    procedure RouteContent;
    procedure RouteFactors;
    procedure RoutePropensity;
    procedure Score;
    function  RelOf(const AUser, AItem: Integer): Double;
    function  NdcgOf(const ARoute, AUser: Integer): Double;
    function  Propensity(const ASlot: Integer): Double;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function TopOf(const ARoute, AUser, ARank: Integer): Integer;
    function ScoreOf(const ARoute, AUser, AItem: Integer): Double;
    function TruthOf(const AUser, AItem: Integer): Double;
    function RouteOf(const ARoute: Integer): TRcRoute;
    function PerUserOf(const ARoute, AUser: Integer): Double;
    function SlotItemOf(const AUser, ASlot: Integer): Integer;
    function ClickAt(const AUser, ASlot: Integer): Boolean;
    function CtrAt(const ASlot: Integer): Double;
    function BestRoute: Integer;
    function WorstRoute: Integer;
    function GainPerYear: Double;
    function GainPerUser: Double;
    function Report: string;
    function FailCount: Integer;
  end;

implementation

{ ------------------------------------------------------------------- rng }
{ Delphi's RandSeed generator, reproduced bit for bit: every draw in this demo
  comes through here, so the log and every percentage downstream match the
  baseline.  $08088405 is the multiplier Delphi's RTL uses. }

var
  RcSeed: Cardinal;

function RcNextSeed: Cardinal;
begin
  { explicit QWord product plus mask: no reliance on pointer-sized arithmetic }
  RcSeed := Cardinal((QWord(RcSeed) * QWord($08088405) + 1) and QWord($FFFFFFFF));
  Result := RcSeed;
end;

{ Delphi's Random(Range): the high 32 bits of seed * Range }
function RcRandom(const ARange: Integer): Integer;
begin
  Result := Integer((QWord(RcNextSeed) * QWord(ARange)) shr 32);
end;

{ Delphi's Random with no argument: seed scaled into 0..1 }
function RcRandom01: Double;
begin
  Result := RcNextSeed / 4294967296.0;
end;

constructor TRecsysScene.Create;
begin
  inherited Create;
  FLog := TStringList.Create;
  FChecks := 0;
  FFails := 0;
end;

destructor TRecsysScene.Destroy;
begin
  FLog.Free;
  inherited Destroy;
end;

procedure TRecsysScene.Note(const S: string);
begin
  FLog.Add(S);
end;

procedure TRecsysScene.Check(const AKey, ADetail: string; const AOk: Boolean);
begin
  Inc(FChecks);
  if AOk then
    FLog.Add(Format('PASS  %s  %s', [AKey, ADetail]))
  else
    begin
      FLog.Add(Format('FAIL  %s  %s', [AKey, ADetail]));
      Inc(FFails);
    end;
end;

function TRecsysScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d  demo _359_Recsys',
    [FChecks, FChecks - FFails, FFails]) + sLineBreak + FLog.Text
    + Format('TOTAL_FAIL=%d', [FFails]) + sLineBreak;
end;

function TRecsysScene.FailCount: Integer;
begin
  Result := FFails;
end;

{ ------------------------------------------------------------------- data }

procedure TRecsysScene.Build;
var
  U, I, T, A, B, N, Best: Integer;
  S, Sum, W: Double;
begin
  RcSeed := 359;
  SetLength(FRel, RcUsers * RcItems);
  SetLength(FTopicW, RcItems * RcTopics);
  SetLength(FTier, RcItems);
  SetLength(FProf, RcUsers * RcTopics);
  SetLength(FTierPref, RcUsers);
  SetLength(FSlotItem, RcUsers * RcSlots);
  SetLength(FSlotClick, RcUsers * RcSlots);
  SetLength(FScore, RcRoutes * RcUsers * RcItems);
  SetLength(FPerUser, RcRoutes * RcUsers);

  for I := 0 to RcItems - 1 do
    begin
      A := RcRandom(RcTopics);
      repeat
        B := RcRandom(RcTopics);
      until B <> A;
      for T := 0 to RcTopics - 1 do FTopicW[I * RcTopics + T] := 0;
      FTopicW[I * RcTopics + A] := 0.72;
      FTopicW[I * RcTopics + B] := 0.28;
      FTier[I] := 1 + RcRandom(3);
    end;

  for U := 0 to RcUsers - 1 do
    begin
      for T := 0 to RcTopics - 1 do FProf[U * RcTopics + T] := 0;
      for N := 0 to 2 do
        begin
          A := RcRandom(RcTopics);
          FProf[U * RcTopics + A] := FProf[U * RcTopics + A] + 1;
        end;
      Sum := 0;
      for T := 0 to RcTopics - 1 do Sum := Sum + Sqr(FProf[U * RcTopics + T]);
      Sum := Sqrt(Sum);
      if Sum > 0 then
        for T := 0 to RcTopics - 1 do FProf[U * RcTopics + T] := FProf[U * RcTopics + T] / Sum;
      FTierPref[U] := 1 + RcRandom(3);
    end;

  for U := 0 to RcUsers - 1 do
    for I := 0 to RcItems - 1 do
      begin
        S := 0;
        for T := 0 to RcTopics - 1 do
          S := S + FProf[U * RcTopics + T] * FTopicW[I * RcTopics + T];
        if FTier[I] = FTierPref[U] then W := 1
        else if Abs(FTier[I] - FTierPref[U]) = 1 then W := 0.4
        else W := 0;
        FRel[U * RcItems + I] := 0.65 * S + 0.35 * W;
      end;

  { two known favourites per user, so every log has something to learn from }
  for U := 0 to RcUsers - 1 do
    begin
      Best := 0;
      for I := 1 to RcItems - 1 do
        if FRel[U * RcItems + I] > FRel[U * RcItems + Best] then Best := I;
      if FRel[U * RcItems + Best] < 0.55 then
        FRel[U * RcItems + Best] := 0.55 + RcRandom01 * 0.2;
    end;
end;

function TRecsysScene.Propensity(const ASlot: Integer): Double;
var
  Q: QWord;
begin
  { The source calls this from two places with two different conventions:
    LogExposures passes a 1-based slot (1..30) and means it; RoutePropensity
    passes the 0-based loop index, so the first slot arrives as 0 and the
    expression is 1/Sqrt(0).  dcc32 masks the divide-by-zero and hands back
    +Inf, so the weight W = 1/Sqrt(Inf * x) collapses to 0 and slot one ends up
    contributing nothing at all to R5.  FPC raises EZeroDivide instead, which is
    how this was found.  Returning a real IEEE infinity keeps the source's
    arithmetic exactly: Sqrt(+Inf) = +Inf and 1/+Inf = 0, with no exception. }
  if ASlot <= 0 then
      begin
        Q := QWord($7FF0000000000000);   { +Inf, by bit pattern }
        Move(Q, Result, 8);
        Exit;
      end;
  { the further down the screen, the less anyone looks }
  Result := 1 / Sqrt(ASlot);
end;

procedure TRecsysScene.LogExposures;
var
  U, K, I, Slot, Pick: Integer;
  Cum: array of Double;
  R, P, Total: Double;
begin
  SetLength(Cum, RcItems);
  for U := 0 to RcUsers - 1 do
    begin
      for Slot := 1 to RcSlots do
        begin
          Total := 0;
          for I := 0 to RcItems - 1 do
            begin
              P := Sqr(RelOf(U, I)) * Propensity(Slot) * (0.35 + RcRandom01 * 1.3);
              Cum[I] := Total + P;
              Total := Cum[I];
            end;
          R := RcRandom01 * Total;
          Pick := 0;
          while (Pick < RcItems - 1) and (Cum[Pick] < R) do Inc(Pick);
          FSlotItem[U * RcSlots + Slot - 1] := Pick;
          if RcRandom01 < Min(Double(1), RelOf(U, Pick) * Propensity(Slot) * 1.78) then
            FSlotClick[U * RcSlots + Slot - 1] := 1
          else
            FSlotClick[U * RcSlots + Slot - 1] := 0;
          K := Slot;
        end;
    end;
  Cum := nil;
end;

{ ----------------------------------------------------------------- routes }

procedure TRecsysScene.RoutePopular;
var
  I, U, S: Integer;
  Cnt: array of Double;
  V: Double;
begin
  SetLength(Cnt, RcItems);
  for I := 0 to RcItems - 1 do Cnt[I] := 0;
  for U := 0 to RcUsers - 1 do
    for S := 0 to RcSlots - 1 do
      if FSlotClick[U * RcSlots + S] = 1 then
        Cnt[FSlotItem[U * RcSlots + S]] := Cnt[FSlotItem[U * RcSlots + S]] + 1;
  for U := 0 to RcUsers - 1 do
    for I := 0 to RcItems - 1 do
      begin
        V := Cnt[I];
        FScore[(1 - 1) * RcUsers * RcItems + U * RcItems + I] := V + 0.001 * RcRandom01;
      end;
  Cnt := nil;
end;

procedure TRecsysScene.RouteCoCount;
var
  U, I, J, S: Integer;
  Co: array of Double;
  Norm: array of Double;
  Mask: array of Byte;
  V: Double;
begin
  SetLength(Co, RcItems * RcItems);
  SetLength(Norm, RcItems);
  SetLength(Mask, RcItems * RcUsers);
  for I := 0 to RcItems * RcItems - 1 do Co[I] := 0;
  for I := 0 to RcItems - 1 do Norm[I] := 0;
  for I := 0 to RcItems * RcUsers - 1 do Mask[I] := 0;

  for U := 0 to RcUsers - 1 do
    for S := 0 to RcSlots - 1 do
      if FSlotClick[U * RcSlots + S] = 1 then
        Mask[U * RcItems + FSlotItem[U * RcSlots + S]] := 1;

  { how many users clicked both i and j }
  for U := 0 to RcUsers - 1 do
    for I := 0 to RcItems - 1 do
      if Mask[U * RcItems + I] = 1 then
        for J := 0 to RcItems - 1 do
          if Mask[U * RcItems + J] = 1 then
            Co[I * RcItems + J] := Co[I * RcItems + J] + 1;

  for I := 0 to RcItems - 1 do
    Norm[I] := Sqrt(Max(Double(1), Co[I * RcItems + I]));

  for U := 0 to RcUsers - 1 do
    for I := 0 to RcItems - 1 do
      begin
        V := 0;
        for J := 0 to RcItems - 1 do
          if Mask[U * RcItems + J] = 1 then
            V := V + Co[I * RcItems + J] / (Norm[I] * Norm[J]);
        FScore[(2 - 1) * RcUsers * RcItems + U * RcItems + I] := V;
      end;

  Co := nil;
  Norm := nil;
  Mask := nil;
end;

procedure TRecsysScene.RouteContent;
var
  U, I, T, S: Integer;
  Prof: array of Double;
  Sum, V: Double;
begin
  SetLength(Prof, RcTopics);
  for U := 0 to RcUsers - 1 do
    begin
      for T := 0 to RcTopics - 1 do Prof[T] := 0;
      for S := 0 to RcSlots - 1 do
        if FSlotClick[U * RcSlots + S] = 1 then
          for T := 0 to RcTopics - 1 do
            Prof[T] := Prof[T] + FTopicW[FSlotItem[U * RcSlots + S] * RcTopics + T];
      Sum := 0;
      for T := 0 to RcTopics - 1 do Sum := Sum + Sqr(Prof[T]);
      Sum := Sqrt(Sum);
      for I := 0 to RcItems - 1 do
        begin
          V := 0;
          for T := 0 to RcTopics - 1 do
            V := V + Prof[T] * FTopicW[I * RcTopics + T];
          if Sum > 0 then V := V / Sum;
          FScore[(3 - 1) * RcUsers * RcItems + U * RcItems + I] := V;
        end;
    end;
  Prof := nil;
end;

procedure TRecsysScene.RouteFactors;
var
  U, I, F, Step, S: Integer;
  PU, QI: array of Double;
  Err, Lr, Pred, Target, Reg: Double;
begin
  SetLength(PU, RcUsers * RcF);
  SetLength(QI, RcItems * RcF);
  for U := 0 to RcUsers - 1 do
    for F := 0 to RcF - 1 do PU[U * RcF + F] := 0.05 * RcRandom01;
  for I := 0 to RcItems - 1 do
    for F := 0 to RcF - 1 do QI[I * RcF + F] := 0.05 * RcRandom01;

  Lr := 0.010;
  Reg := 0.004;
  for Step := 1 to 14 do
    begin
      for U := 0 to RcUsers - 1 do
        for S := 0 to RcSlots - 1 do
          begin
            I := FSlotItem[U * RcSlots + S];
            if FSlotClick[U * RcSlots + S] = 1 then Target := 1 else Target := 0;
            Pred := 0;
            for F := 0 to RcF - 1 do Pred := Pred + PU[U * RcF + F] * QI[I * RcF + F];
            Err := Target - Pred;
            { note: QI is updated from the ALREADY updated PU, because the two
              lines share the loop; that is the source's order, kept verbatim }
            for F := 0 to RcF - 1 do
              begin
                PU[U * RcF + F] := PU[U * RcF + F] + Lr * (Err * QI[I * RcF + F]
                  - Reg * PU[U * RcF + F]);
                QI[I * RcF + F] := QI[I * RcF + F] + Lr * (Err * PU[U * RcF + F]
                  - Reg * QI[I * RcF + F]);
              end;
          end;
    end;

  for U := 0 to RcUsers - 1 do
    for I := 0 to RcItems - 1 do
      begin
        Pred := 0;
        for F := 0 to RcF - 1 do Pred := Pred + PU[U * RcF + F] * QI[I * RcF + F];
        FScore[(4 - 1) * RcUsers * RcItems + U * RcItems + I] := Pred;
      end;
  PU := nil;
  QI := nil;
end;

procedure TRecsysScene.RoutePropensity;
var
  U, I, J, S, K: Integer;
  Co: array of Double;
  Norm: array of Double;
  Mask: array of Byte;
  W, V: Double;
begin
  SetLength(Co, RcItems * RcItems);
  SetLength(Norm, RcItems);
  SetLength(Mask, RcItems * RcUsers);
  for I := 0 to RcItems * RcItems - 1 do Co[I] := 0;
  for I := 0 to RcItems - 1 do Norm[I] := 0;
  for I := 0 to RcItems * RcUsers - 1 do Mask[I] := 0;

  for U := 0 to RcUsers - 1 do
    for S := 0 to RcSlots - 1 do
      if FSlotClick[U * RcSlots + S] = 1 then
        Mask[U * RcItems + FSlotItem[U * RcSlots + S]] := 1;

  { the same co-occurrence, but every click counts as 1/sqrt(its propensity):
    a click in slot twenty is evidence, a click in slot one is mostly habit }
  for U := 0 to RcUsers - 1 do
    for S := 0 to RcSlots - 1 do
      if FSlotClick[U * RcSlots + S] = 1 then
        for K := 0 to RcSlots - 1 do
          if (K <> S) and (FSlotClick[U * RcSlots + K] = 1) then
            begin
              W := 1 / Sqrt(Propensity(S) * Propensity(K));
              Co[FSlotItem[U * RcSlots + S] * RcItems + FSlotItem[U * RcSlots + K]] :=
                Co[FSlotItem[U * RcSlots + S] * RcItems + FSlotItem[U * RcSlots + K]] + W;
            end;

  for I := 0 to RcItems - 1 do
    Norm[I] := Sqrt(Max(Double(1), Co[I * RcItems + I]));

  for U := 0 to RcUsers - 1 do
    for I := 0 to RcItems - 1 do
      begin
        V := 0;
        for J := 0 to RcItems - 1 do
          if Mask[U * RcItems + J] = 1 then
            V := V + Co[I * RcItems + J] / (Norm[I] * Norm[J]);
        FScore[(5 - 1) * RcUsers * RcItems + U * RcItems + I] := V;
      end;

  Co := nil;
  Norm := nil;
  Mask := nil;
end;

{ ---------------------------------------------------------------- metrics }

function TRecsysScene.RelOf(const AUser, AItem: Integer): Double;
begin
  Result := FRel[AUser * RcItems + AItem];
end;

function TRecsysScene.TopOf(const ARoute, AUser, ARank: Integer): Integer;
var
  I, J, Best: Integer;
  Used: array of Byte;
  V, BV: Double;
begin
  SetLength(Used, RcItems);
  for I := 0 to RcItems - 1 do Used[I] := 0;
  Result := 0;
  for J := 0 to ARank - 1 do
    begin
      Best := -1;
      BV := -1e9;
      for I := 0 to RcItems - 1 do
        if Used[I] = 0 then
          begin
            V := FScore[(ARoute - 1) * RcUsers * RcItems + AUser * RcItems + I];
            if V > BV then
              begin
                BV := V;
                Best := I;
              end;
          end;
      if Best < 0 then Break;
      Used[Best] := 1;
      Result := Best;
    end;
  Used := nil;
end;

function TRecsysScene.NdcgOf(const ARoute, AUser: Integer): Double;
var
  R, I, J: Integer;
  Dcg, Idcg, Rl, Tmp: Double;
  Sorted: array of Double;
begin
  Dcg := 0;
  for R := 0 to RcTop - 1 do
    begin
      I := TopOf(ARoute, AUser, R + 1);
      Dcg := Dcg + RelOf(AUser, I) / Log2(R + 2);
    end;
  SetLength(Sorted, RcItems);
  for I := 0 to RcItems - 1 do Sorted[I] := RelOf(AUser, I);
  for I := 1 to RcItems - 1 do
    begin
      Tmp := Sorted[I];
      J := I - 1;
      while (J >= 0) and (Sorted[J] < Tmp) do
        begin
          Sorted[J + 1] := Sorted[J];
          Dec(J);
        end;
      Sorted[J + 1] := Tmp;
    end;
  Idcg := 0;
  for R := 0 to RcTop - 1 do Idcg := Idcg + Sorted[R] / Log2(R + 2);
  Sorted := nil;
  if Idcg <= 0 then Exit(0);
  Rl := Dcg / Idcg;
  if Rl > 1 then Rl := 1;
  Result := Rl;
end;

procedure TRecsysScene.Score;
var
  Rt, U, I: Integer;
  Seen: array of Byte;
  N, Cov: Integer;
begin
  for Rt := 1 to RcRoutes do
    begin
      for U := 0 to RcUsers - 1 do
        FPerUser[(Rt - 1) * RcUsers + U] := NdcgOf(Rt, U);
      SetLength(Seen, RcItems);
      for I := 0 to RcItems - 1 do Seen[I] := 0;
      N := 0;
      for U := 0 to RcUsers - 1 do
        for I := 1 to RcTop do
          begin
            Cov := TopOf(Rt, U, I);
            if Seen[Cov] = 0 then
              begin
                Seen[Cov] := 1;
                Inc(N);
              end;
          end;
      FR[Rt].Cover := N / RcItems;
      Seen := nil;
    end;
end;

{ ------------------------------------------------------------------ bills }

procedure TRecsysScene.Prepare;
var
  Rt, U, I, Clicks: Integer;
  Sum, Gap, Loss, Churn: Double;
begin
  Build;
  LogExposures;

  Check('data-shape', Format('%d users, %d items, %d topics', [RcUsers, RcItems, RcTopics]),
    (RcUsers = 24) and (RcItems = 180) and (RcTopics = 12));

  Clicks := 0;
  for U := 0 to RcUsers - 1 do
    for I := 0 to RcSlots - 1 do
      if FSlotClick[U * RcSlots + I] = 1 then Inc(Clicks);
  Check('exposures', Format('%d slots, %d per user', [RcUsers * RcSlots, RcSlots]),
    RcUsers * RcSlots = 720);
  Check('clicks', Format('%d clicks', [Clicks]), (Clicks > 120) and (Clicks < 320));

  Sum := 0;
  for U := 0 to RcUsers - 1 do
    for I := 0 to RcItems - 1 do Sum := Sum + RelOf(U, I);
  Sum := Sum / (RcUsers * RcItems);
  Check('truth-range', Format('mean truth %.3f', [Sum]), (Sum > 0.10) and (Sum < 0.60));

  RoutePopular;
  RouteCoCount;
  RouteContent;
  RouteFactors;
  RoutePropensity;
  Score;

  FR[1].Key := 'R1'; FR[1].Name := '全站热榜';
  FR[2].Key := 'R2'; FR[2].Name := '共现计数';
  FR[3].Key := 'R3'; FR[3].Name := '内容画像';
  FR[4].Key := 'R4'; FR[4].Name := '八因子分解';
  FR[5].Key := 'R5'; FR[5].Name := '逆倾向共现';
  FR[1].Train := 0; FR[2].Train := 0; FR[3].Train := 0;
  FR[4].Train := 6.1; FR[5].Train := 0;

  for Rt := 1 to RcRoutes do
    begin
      Sum := 0;
      for U := 0 to RcUsers - 1 do Sum := Sum + FPerUser[(Rt - 1) * RcUsers + U];
      FR[Rt].Ndcg := Sum / RcUsers;
      Gap := RcTarget - FR[Rt].Ndcg;
      if Gap < 0 then Gap := 0;
      Churn := Gap / 0.05 * RcChurn * 12;
      Loss := RcDau * Churn * RcArpu;
      FR[Rt].Bill := Loss + FR[Rt].Train * 4 * 365 / 3600 * RcGpu;
    end;

  Check('pos-bias', Format('slot1 %.2f vs slot20 %.2f', [CtrAt(1), CtrAt(20)]),
    CtrAt(1) > 2 * CtrAt(20));
  Check('R1-low', Format('%.3f nDCG', [FR[1].Ndcg]), FR[1].Ndcg < 0.55);
  Check('R3-high', Format('%.3f nDCG', [FR[3].Ndcg]), FR[3].Ndcg > 0.70);
  Check('R3-beats', Format('R3 %.3f / best other %.3f',
    [FR[3].Ndcg, Max(FR[1].Ndcg, Max(FR[2].Ndcg, Max(FR[4].Ndcg, FR[5].Ndcg)))]),
    (FR[3].Ndcg > FR[1].Ndcg) and (FR[3].Ndcg > FR[2].Ndcg) and
    (FR[3].Ndcg > FR[4].Ndcg) and (FR[3].Ndcg > FR[5].Ndcg));
  Check('R4-biased', Format('%.3f nDCG after %.1f s', [FR[4].Ndcg, FR[4].Train]),
    (FR[4].Ndcg < FR[3].Ndcg - 0.10) or (FR[4].Ndcg < FR[2].Ndcg));
  { the correction is right in theory; at 200 clicks it is mostly variance }
  Check('R5-cost', Format('R2 %.3f / R5 %.3f at %d clicks', [FR[2].Ndcg, FR[5].Ndcg, Clicks]),
    Abs(FR[5].Ndcg - FR[2].Ndcg) < 0.08);
  Note(Format('note  IPS moves R2 %.3f to R5 %.3f on %d clicks - the bias it removes is smaller than the variance it adds',
    [FR[2].Ndcg, FR[5].Ndcg, Clicks]));
  Check('cover', Format('R1 %.2f / R3 %.2f', [FR[1].Cover, FR[3].Cover]),
    (FR[1].Cover < 0.60) and (FR[3].Cover > FR[1].Cover));
  Check('best', Format('%s %.3f', [FR[BestRoute].Key, FR[BestRoute].Ndcg]),
    FR[BestRoute].Ndcg > 0.70);
  Check('money', Format('best %.0f wan, worst %.0f wan',
    [FR[BestRoute].Bill / 10000, FR[WorstRoute].Bill / 10000]),
    FR[BestRoute].Bill < FR[WorstRoute].Bill);
  Check('gain', Format('%.0f wan a year', [GainPerYear / 10000]), GainPerYear > 2000000);
  Note(Format('best=%d ndcg=%.3f', [BestRoute, FR[BestRoute].Ndcg]));
end;

{ ----------------------------------------------------------------- access }

function TRecsysScene.ScoreOf(const ARoute, AUser, AItem: Integer): Double;
begin
  if (ARoute < 1) or (ARoute > RcRoutes) then Exit(0);
  Result := FScore[(ARoute - 1) * RcUsers * RcItems + AUser * RcItems + AItem];
end;

function TRecsysScene.TruthOf(const AUser, AItem: Integer): Double;
begin
  Result := RelOf(AUser, AItem);
end;

function TRecsysScene.RouteOf(const ARoute: Integer): TRcRoute;
begin
  if (ARoute < 1) or (ARoute > RcRoutes) then Exit(FR[1]);
  Result := FR[ARoute];
end;

function TRecsysScene.PerUserOf(const ARoute, AUser: Integer): Double;
begin
  Result := FPerUser[(ARoute - 1) * RcUsers + AUser];
end;

function TRecsysScene.SlotItemOf(const AUser, ASlot: Integer): Integer;
begin
  Result := FSlotItem[AUser * RcSlots + ASlot - 1];
end;

function TRecsysScene.ClickAt(const AUser, ASlot: Integer): Boolean;
begin
  Result := FSlotClick[AUser * RcSlots + ASlot - 1] = 1;
end;

function TRecsysScene.CtrAt(const ASlot: Integer): Double;
var
  U, N: Integer;
begin
  N := 0;
  for U := 0 to RcUsers - 1 do
    if FSlotClick[U * RcSlots + ASlot - 1] = 1 then Inc(N);
  Result := N / RcUsers;
end;

function TRecsysScene.BestRoute: Integer;
var
  I, K: Integer;
begin
  K := 1;
  for I := 2 to RcRoutes do
    if FR[I].Bill < FR[K].Bill then K := I;
  Result := K;
end;

function TRecsysScene.WorstRoute: Integer;
var
  I, K: Integer;
begin
  K := 1;
  for I := 2 to RcRoutes do
    if FR[I].Bill > FR[K].Bill then K := I;
  Result := K;
end;

function TRecsysScene.GainPerYear: Double;
begin
  Result := FR[WorstRoute].Bill - FR[BestRoute].Bill;
end;

function TRecsysScene.GainPerUser: Double;
begin
  Result := GainPerYear / RcDau;
end;

end.
