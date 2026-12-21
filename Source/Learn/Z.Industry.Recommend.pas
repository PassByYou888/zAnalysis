unit Z.Industry.Recommend;

{

  359 - a recommendation ranker, five routes, one truth.

  Every content platform has to answer one question for every user: what should
  this person see next.  The shop floor equivalent is a ranking list that gets
  scored against a known answer, and that is exactly what this demo builds:

    * 24 users, 180 items, 12 topics;
    * every item has a topic mix (a main topic and a second one) and a tier
      (1..3) - the tier is deliberately never written on the item card, so only
      a model that learns from behaviour can find it;
    * every user has a topic profile (2-3 topics) and a tier preference;
    * the truth r(u, i) = 0.65 * topic cosine + 0.35 * tier match, so the demo
      knows what each user should be shown.

  The click log is not clean: each user only sees 30 items, they are shown in
  rank order, and the chance of a click falls with the position.  That is the
  position bias every real platform fights, and it is why the popularity
  baseline is so hard to beat with a naive model.

  Five routes, all scored with HR@10 and NDCG@10 against the truth r(u, i):

    R1  global popularity                     - no personalisation at all
    R2  item-item co-occurrence               - sparse, but real
    R3  content profile (topic cosine)        - cold-start friendly, tier blind
    R4  implicit matrix factorisation         - learns the unlabelled tier
    R5  IPS-weighted co-occurrence            - popularity with position bias removed

}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Z.Diagnostics,
  Z.Core, Z.MemoryRaster, Z.MemoryRaster.CVTOOL.Base;

const
  RcUsers = 24;
  RcItems = 180;
  RcTopics = 12;
  RcEvalUsers = 6;
  RcExposed = 30;
  RcTopK = 10;
  RcRoutes = 5;
  RcFactors = 10;

type
  TRcModel = record
    Factors: Integer;
    Epochs: Integer;
    Lr: Double;
    Reg: Double;
    TopicWeight: Double;
    TierWeight: Double;
  end;

  TRcData = record
    Topic1: array [0 .. RcItems - 1] of Integer;
    Topic2: array [0 .. RcItems - 1] of Integer;
    Tier: array [0 .. RcItems - 1] of Integer;
    UserTopic: array [0 .. RcUsers - 1, 0 .. RcTopics - 1] of Double;
    UserTier: array [0 .. RcUsers - 1] of Integer;
    Truth: array [0 .. RcUsers - 1, 0 .. RcItems - 1] of Double;
    Exposed: array [0 .. RcUsers - 1, 0 .. RcItems - 1] of Integer;
    Clicked: array [0 .. RcUsers - 1, 0 .. RcItems - 1] of Integer;
    Clicks: array [0 .. RcItems - 1] of Integer;
  end;

  TRcResult = record
    Route: Integer;
    HR: Double;
    NDCG: Double;
    Ms: Double;
    TrainMs: Double;
    UserHR: array [0 .. RcEvalUsers - 1] of Double;
    UserNDCG: array [0 .. RcEvalUsers - 1] of Double;
  end;

function RcModel: TRcModel;
function RcBuild(const M: TRcModel): TRcData;
function RcEvaluate(const D: TRcData; const Route: Integer; const M: TRcModel): TRcResult;
function RcScore(const D: TRcData; const Route, User: Integer; const M: TRcModel): TArray<Double>;
function RcTopItems(const Score: TArray<Double>; const D: TRcData;
  const User, K: Integer): TArray<Integer>;
function RcRouteName(const Route: Integer): string;
function RcRouteSteps(const Route: Integer): string;
function RcTopicName(const Index: Integer): string;
function RcTierName(const Index: Integer): string;
function RcPct(const Value: Double): string;
function RcMatrixRaster(const D: TRcData): TMRaster;
function RcTopRaster(const D: TRcData; const Route, User, K: Integer): TMRaster;

function RcTruthTop(const D: TRcData; const User, K: Integer): TArray<Integer>;

implementation

function RcModel: TRcModel;
begin
  Result.Factors := 4;
  Result.Epochs := 120;
  Result.Lr := 0.050;
  Result.Reg := 0.005;
  Result.TopicWeight := 0.65;
  Result.TierWeight := 0.35;
end;

{ Deterministic hash streams: no Random, so the same data every run. }
function RcHash(const A, B, Salt: Cardinal): Cardinal;
var
  H: Cardinal;
begin
  H := A * 73856093 xor B * 19349663 xor Salt * 83492791;
  H := (H xor (H shr 15)) * 2654435761;
  H := H xor (H shr 13);
  Result := H;
end;

function RcHash01(const A, B, Salt: Cardinal): Double;
begin
  Result := (RcHash(A, B, Salt) mod 100000) / 100000.0;
end;

{ ---- data --------------------------------------------------------------- }

function RcBuild(const M: TRcModel): TRcData;
var
  U, I, T, K: Integer;
  First, Second, Tier, Pos, Cnt: Integer;
  Idx: array [0 .. 2] of Integer;
  Sum, Sim, Prob, Match: Double;
  TmpRank: Integer;
  Ranked: TArray<Integer>;
  RankScore: TArray<Double>;
begin
  { item cards: a main topic, a second topic, and a tier that nobody labels }
  for I := 0 to RcItems - 1 do
    begin
      First := Integer(RcHash(I, 0, 11) mod RcTopics);
      Second := Integer(RcHash(I, 0, 22) mod RcTopics);
      if Second = First then
          Second := (Second + 1 + Integer(RcHash(I, 0, 33) mod (RcTopics - 1))) mod RcTopics;
      Result.Topic1[I] := First;
      Result.Topic2[I] := Second;
      Result.Tier[I] := 1 + Integer(RcHash(I, 0, 55) mod 3);
    end;

  { user profiles: two or three topics, a tier preference }
  for U := 0 to RcUsers - 1 do
    begin
      for T := 0 to RcTopics - 1 do
          Result.UserTopic[U, T] := 0;
      Idx[0] := Integer(RcHash(U, 1, 66) mod RcTopics);
      Result.UserTopic[U, Idx[0]] := 1.0;
      Idx[1] := Integer(RcHash(U, 2, 77) mod RcTopics);
      if Idx[1] = Idx[0] then
          Idx[1] := (Idx[1] + 1 + Integer(RcHash(U, 2, 88) mod (RcTopics - 1))) mod RcTopics;
      Result.UserTopic[U, Idx[1]] := 0.55;
      if RcHash(U, 3, 99) mod 100 < 40 then
        begin
          Idx[2] := Integer(RcHash(U, 4, 111) mod RcTopics);
          if (Idx[2] <> Idx[0]) and (Idx[2] <> Idx[1]) then
              Result.UserTopic[U, Idx[2]] := 0.30;
        end;
      Result.UserTier[U] := 1 + Integer(RcHash(U, 5, 122) mod 3);
    end;

  { the truth: topic cosine 0.65, tier agreement 0.35 }
  for U := 0 to RcUsers - 1 do
    begin
      Sum := 0;
      for T := 0 to RcTopics - 1 do
          Sum := Sum + Sqr(Result.UserTopic[U, T]);
      for I := 0 to RcItems - 1 do
        begin
          Sim := 0;
          Sim := Sim + Result.UserTopic[U, Result.Topic1[I]] * 0.70;
          Sim := Sim + Result.UserTopic[U, Result.Topic2[I]] * 0.30;
          if Sum > 0 then
              Sim := Sim / Sqrt(Sum) / Sqrt(0.70 * 0.70 + 0.30 * 0.30);
          if Sim > 1 then
              Sim := 1;
          Tier := Abs(Result.UserTier[U] - Result.Tier[I]);
          if Tier = 0 then
              Match := 1.0
          else if Tier = 1 then
              Match := 0.55
          else
              Match := 0.20;
          Result.Truth[U, I] := M.TopicWeight * Sim + M.TierWeight * Match;
        end;
    end;

  { the log: 30 slots per user, ordered by a stale blend, then position bias }
  for U := 0 to RcUsers - 1 do
    begin
      for I := 0 to RcItems - 1 do
        begin
          Result.Exposed[U, I] := 0;
          Result.Clicked[U, I] := 0;
        end;
      SetLength(Ranked, RcItems);
      SetLength(RankScore, RcItems);
      for I := 0 to RcItems - 1 do
        begin
          Ranked[I] := I;
          RankScore[I] := 0.70 * Result.Truth[U, I] + 0.30 * RcHash01(U, I, 133);
        end;
      for I := 1 to RcItems - 1 do
        begin
          K := I;
          while (K > 0) and (RankScore[Ranked[K]] > RankScore[Ranked[K - 1]]) do
            begin
              TmpRank := Ranked[K];
              Ranked[K] := Ranked[K - 1];
              Ranked[K - 1] := TmpRank;
              Dec(K);
            end;
        end;
      Pos := 0;
      for K := 0 to RcExposed - 1 do
        begin
          Inc(Pos);
          I := Ranked[K];
          Result.Exposed[U, I] := Pos;
          Prob := (0.20 + 0.80 * Result.Truth[U, I]) / (1 + 0.30 * (Pos - 1));
          if RcHash01(U, I, 144) < Prob then
              Result.Clicked[U, I] := 1;
        end;
    end;

  for I := 0 to RcItems - 1 do
    begin
      Cnt := 0;
      for U := 0 to RcUsers - 1 do
          Inc(Cnt, Result.Clicked[U, I]);
      Result.Clicks[I] := Cnt;
    end;
end;

{ ---- R1: global popularity ------------------------------------------------- }

function RcPopScore(const D: TRcData): TArray<Double>;
var
  I: Integer;
begin
  SetLength(Result, RcItems);
  for I := 0 to RcItems - 1 do
      Result[I] := D.Clicks[I] + RcHash01(0, I, 155) * 0.10;
end;

{ ---- R2 / R5: item-item co-occurrence -------------------------------------- }

function RcCoScore(const D: TRcData; const User: Integer;
  const UseIPS: Boolean): TArray<Double>;
var
  I, J, U2: Integer;
  Num, Den1, Den2, Sim, W, Score: Double;
  N: array [0 .. RcItems - 1] of Double;
  Co: array of Double;
begin
  SetLength(Co, RcItems * RcItems);
  for I := 0 to RcItems - 1 do
      N[I] := 0;

  { weights: plain click, or the inverse of the exposure probability }
  for U2 := 0 to RcUsers - 1 do
    for I := 0 to RcItems - 1 do
      if D.Clicked[U2, I] = 1 then
        begin
          if UseIPS and (D.Exposed[U2, I] > 0) then
              W := 1 + 0.90 * (D.Exposed[U2, I] - 1)
          else
              W := 1.0;
          N[I] := N[I] + W;
        end;

  for U2 := 0 to RcUsers - 1 do
    for I := 0 to RcItems - 1 do
      if D.Clicked[U2, I] = 1 then
        for J := 0 to RcItems - 1 do
          if (D.Clicked[U2, J] = 1) and (J <> I) then
            begin
              if UseIPS and (D.Exposed[U2, I] > 0) and (D.Exposed[U2, J] > 0) then
                  W := (1 + 0.90 * (D.Exposed[U2, I] - 1)) * (1 + 0.90 * (D.Exposed[U2, J] - 1))
              else
                  W := 1.0;
              Co[I * RcItems + J] := Co[I * RcItems + J] + W;
            end;

  SetLength(Result, RcItems);
  for I := 0 to RcItems - 1 do
    begin
      Score := 0;
      for J := 0 to RcItems - 1 do
        if (D.Clicked[User, J] = 1) and (J <> I) then
          begin
            Num := Co[I * RcItems + J];
            Den1 := N[I];
            Den2 := N[J];
            if (Den1 > 0) and (Den2 > 0) then
                Sim := Num / Sqrt(Den1 * Den2)
            else
                Sim := 0;
            Score := Score + Sim;
          end;
      Result[I] := Score + 0.01 * RcHash01(User, I, 166);
    end;
end;

{ ---- R3: content profile --------------------------------------------------- }

function RcContentScore(const D: TRcData; const User: Integer): TArray<Double>;
var
  I, T: Integer;
  Prof: array [0 .. RcTopics - 1] of Double;
  Sum, Sim, A, B: Double;
begin
  for T := 0 to RcTopics - 1 do
      Prof[T] := 0;
  for I := 0 to RcItems - 1 do
    if D.Clicked[User, I] = 1 then
      begin
        Prof[D.Topic1[I]] := Prof[D.Topic1[I]] + 0.70;
        Prof[D.Topic2[I]] := Prof[D.Topic2[I]] + 0.30;
      end;
  Sum := 0;
  for T := 0 to RcTopics - 1 do
      Sum := Sum + Sqr(Prof[T]);
  SetLength(Result, RcItems);
  for I := 0 to RcItems - 1 do
    begin
      A := Prof[D.Topic1[I]] * 0.70 + Prof[D.Topic2[I]] * 0.30;
      B := Sqrt(Sum) * Sqrt(0.70 * 0.70 + 0.30 * 0.30);
      if B > 0 then
          Sim := A / B
      else
          Sim := 0;
      Result[I] := Sim + 0.01 * RcHash01(User, I, 177);
    end;
end;

{ ---- R4: pairwise matrix factorisation (BPR) ------------------------------- }

{ Training is offline work: one pass over every user, then cheap scoring.  The
  demo measures it the way a platform would, training once and scoring all. }
procedure RcMFTrain(const D: TRcData; const M: TRcModel;
  out P, Q: TArray<Double>);
var
  U, I, J, F, E, Fn, Guard: Integer;
  X, Dv, DotP, DotN, OldP: Double;
begin
  Fn := M.Factors;
  SetLength(P, RcUsers * Fn);
  SetLength(Q, RcItems * Fn);

  { initialise from the hash: deterministic, and no Random in the image path }
  for U := 0 to RcUsers - 1 do
    for F := 0 to Fn - 1 do
        P[U * Fn + F] := (RcHash01(U, F, 188) - 0.5) * 0.10;
  for I := 0 to RcItems - 1 do
    for F := 0 to Fn - 1 do
        Q[I * Fn + F] := (RcHash01(I, F, 199) - 0.5) * 0.10;

  { pairwise ranking: every click beats one item the user never saw, so the
    model learns an order instead of a click rate }
  for E := 1 to M.Epochs do
    for U := 0 to RcUsers - 1 do
      for I := 0 to RcItems - 1 do
        if D.Clicked[U, I] = 1 then
          begin
            J := Integer(RcHash(E, U, I + 700) mod RcItems);
            Guard := 0;
            while (D.Exposed[U, J] > 0) and (Guard < RcItems) do
              begin
                J := (J + 1) mod RcItems;
                Inc(Guard);
              end;
            if D.Exposed[U, J] > 0 then
                Continue;

            DotP := 0;
            DotN := 0;
            for F := 0 to Fn - 1 do
              begin
                DotP := DotP + P[U * Fn + F] * Q[I * Fn + F];
                DotN := DotN + P[U * Fn + F] * Q[J * Fn + F];
              end;
            X := DotP - DotN;
            if X > 20 then
                X := 20
            else if X < -20 then
                X := -20;
            Dv := 1 / (1 + Exp(X));
            for F := 0 to Fn - 1 do
              begin
                OldP := P[U * Fn + F];
                P[U * Fn + F] := OldP + M.Lr * (Dv * (Q[I * Fn + F] - Q[J * Fn + F]) - M.Reg * OldP);
                Q[I * Fn + F] := Q[I * Fn + F] + M.Lr * (Dv * OldP - M.Reg * Q[I * Fn + F]);
                Q[J * Fn + F] := Q[J * Fn + F] + M.Lr * (-Dv * OldP - M.Reg * Q[J * Fn + F]);
              end;
          end;
end;

function RcMFScoreFast(const P, Q: TArray<Double>; const User, Fn: Integer): TArray<Double>;
var
  I, F: Integer;
  Dot: Double;
begin
  SetLength(Result, RcItems);
  for I := 0 to RcItems - 1 do
    begin
      Dot := 0;
      for F := 0 to Fn - 1 do
          Dot := Dot + P[User * Fn + F] * Q[I * Fn + F];
      Result[I] := Dot;
    end;
end;

function RcMFScore(const D: TRcData; const User: Integer;
  const M: TRcModel): TArray<Double>;
var
  P, Q: TArray<Double>;
begin
  RcMFTrain(D, M, P, Q);
  Result := RcMFScoreFast(P, Q, User, M.Factors);
end;
{ ---- scoring --------------------------------------------------------------- }

function RcScore(const D: TRcData; const Route, User: Integer;
  const M: TRcModel): TArray<Double>;
begin
  case Route of
    1: Result := RcPopScore(D);
    2: Result := RcCoScore(D, User, False);
    3: Result := RcContentScore(D, User);
    4: Result := RcMFScore(D, User, M);
  else
    Result := RcCoScore(D, User, True);
  end;
end;

function RcTopItems(const Score: TArray<Double>; const D: TRcData;
  const User, K: Integer): TArray<Integer>;
var
  I, N, J, Best: Integer;
  BestScore: Double;
  Used: array [0 .. RcItems - 1] of Boolean;
begin
  { candidates are the items this user never saw: ranking what he already saw
    would be scoring the answer sheet }
  SetLength(Result, 0);
  for I := 0 to RcItems - 1 do
      Used[I] := D.Exposed[User, I] = 0;
  for N := 1 to K do
    begin
      Best := -1;
      BestScore := -1e9;
      for I := 0 to RcItems - 1 do
        if Used[I] and (Score[I] > BestScore) then
          begin
            BestScore := Score[I];
            Best := I;
          end;
      if Best < 0 then
          Break;
      Used[Best] := False;
      J := Length(Result);
      SetLength(Result, J + 1);
      Result[J] := Best;
    end;
end;

function RcTruthTop(const D: TRcData; const User, K: Integer): TArray<Integer>;
var
  I: Integer;
  IdealScore: TArray<Double>;
begin
  SetLength(IdealScore, RcItems);
  for I := 0 to RcItems - 1 do
      if D.Exposed[User, I] = 0 then
          IdealScore[I] := D.Truth[User, I]
      else
          IdealScore[I] := -1;
  Result := RcTopItems(IdealScore, D, User, K);
end;

function RcEvaluate(const D: TRcData; const Route: Integer; const M: TRcModel): TRcResult;
var
  Watch: TZStopwatch;
  U, I, N, Pos, Hit: Integer;
  SumHR, SumNDCG, DCG, IDCG, Gain: Double;
  Score: TArray<Double>;
  Top, IdealTop: TArray<Integer>;
  IdealScore: TArray<Double>;
  P, Q: TArray<Double>;
begin
  Watch := TZStopwatch.StartNew;
  FillChar(Result, SizeOf(Result), 0);
  Result.Route := Route;
  if Route = 4 then
    begin
      RcMFTrain(D, M, P, Q);   { offline training, once for all users }
      Watch.Stop;
      Result.TrainMs := Watch.Elapsed.TotalMilliseconds;
      Watch := TZStopwatch.StartNew;
    end;
  SumHR := 0;
  SumNDCG := 0;
  for U := 0 to RcEvalUsers - 1 do
    begin
      if Route = 4 then
          Score := RcMFScoreFast(P, Q, U, M.Factors)
      else
          Score := RcScore(D, Route, U, M);
      Top := RcTopItems(Score, D, U, RcTopK);

      { the ideal list for this user on the same candidate set }
      SetLength(IdealScore, RcItems);
      for I := 0 to RcItems - 1 do
          if D.Exposed[U, I] = 0 then
              IdealScore[I] := D.Truth[U, I]
          else
              IdealScore[I] := -1;
      IdealTop := RcTopItems(IdealScore, D, U, RcTopK);

      Hit := 0;
      for N := 0 to High(Top) do
        for Pos := 0 to High(IdealTop) do
            if Top[N] = IdealTop[Pos] then
                Inc(Hit);
      Result.UserHR[U] := Hit / RcTopK;
      SumHR := SumHR + Result.UserHR[U];

      DCG := 0;
      for N := 0 to High(Top) do
        begin
          Gain := D.Truth[U, Top[N]];
          DCG := DCG + (Power(2, Gain) - 1) / Ln(2 + N);
        end;
      IDCG := 0;
      for N := 0 to High(IdealTop) do
        begin
          Gain := D.Truth[U, IdealTop[N]];
          IDCG := IDCG + (Power(2, Gain) - 1) / Ln(2 + N);
        end;
      if IDCG > 0 then
          Result.UserNDCG[U] := DCG / IDCG
      else
          Result.UserNDCG[U] := 0;
      SumNDCG := SumNDCG + Result.UserNDCG[U];
    end;
  Result.HR := SumHR / RcEvalUsers;
  Result.NDCG := SumNDCG / RcEvalUsers;
  Watch.Stop;
  Result.Ms := Watch.Elapsed.TotalMilliseconds / RcEvalUsers;
end;

{ ---- text --------------------------------------------------------------- }

function RcRouteName(const Route: Integer): string;
begin
  case Route of
    1: Result := 'R1 global popularity';
    2: Result := 'R2 item-item co-count';
    3: Result := 'R3 content profile';
    4: Result := 'R4 matrix factorisation';
  else
    Result := 'R5 IPS corrected';
  end;
end;

function RcRouteSteps(const Route: Integer): string;
begin
  case Route of
    1: Result := '点击计数|全局排序|不分人';
    2: Result := '共现矩阵|余弦相似|加权汇总';
    3: Result := '点击主题|画像向量|余弦打分';
    4: Result := '点击矩阵|隐因子|梯度下降|预测打分';
  else
    Result := '曝光位置|逆概率加权|重算共现';
  end;
end;

function RcTopicName(const Index: Integer): string;
const
  Names: array [0 .. RcTopics - 1] of string = (
    '数码', '汽车', '母婴', '美食', '健身', '理财',
    '旅行', '游戏', '穿搭', '影音', '家居', '职场');
begin
  if (Index >= 0) and (Index < RcTopics) then
      Result := Names[Index]
  else
      Result := '—';
end;

function RcTierName(const Index: Integer): string;
begin
  case Index of
    1: Result := '入门';
    2: Result := '主力';
    3: Result := '高端';
  else
    Result := '—';
  end;
end;

function RcPct(const Value: Double): string;
begin
  Result := Format('%.0f%%', [Value * 100]);
end;

{ ---- pictures ------------------------------------------------------------ }

{ the click log as a matrix: 24 rows (users) by 180 columns (items) }
function RcMatrixRaster(const D: TRcData): TMRaster;
var
  X, Y, U, I, V: Integer;
  CW, CH, X0, Y0: Integer;
begin
  CW := 4;
  CH := 18;
  Result := NewRaster;
  Result.SetSize(CW * RcItems, CH * RcUsers);
  for Y := 0 to Result.Height - 1 do
    for X := 0 to Result.Width - 1 do
        Result.Pixel[X, Y] := RColor(24, 26, 32);
  for U := 0 to RcUsers - 1 do
    for I := 0 to RcItems - 1 do
      begin
        if D.Clicked[U, I] = 1 then
            V := 232
        else if D.Exposed[U, I] > 0 then
            V := 96
        else
            V := 26;
        X0 := I * CW;
        Y0 := U * CH;
        for Y := Y0 to Y0 + CH - 2 do
          for X := X0 to X0 + CW - 2 do
            begin
              if D.Clicked[U, I] = 1 then
                  Result.Pixel[X, Y] := RColor(V, 196, 92)
              else
                  Result.Pixel[X, Y] := RColor(V, V, V);
            end;
      end;
end;

{ top-K for one user: the truth bar above, the route score bar below }
function RcTopRaster(const D: TRcData; const Route, User, K: Integer): TMRaster;
var
  Score: TArray<Double>;
  Top: TArray<Integer>;
  N, I, J, X, RowH, BarX0, BarW, Len1, Len2, Y0: Integer;
  MaxScore, MaxTruth, S, T: Double;
begin
  Result := NewRaster;
  Result.SetSize(640, 420);
  for J := 0 to Result.Height - 1 do
    for I := 0 to Result.Width - 1 do
        Result.Pixel[I, J] := RColor(20, 22, 28);

  Score := RcScore(D, Route, User, RcModel);
  Top := RcTopItems(Score, D, User, K);
  N := Length(Top);
  if N <= 0 then
      Exit;

  MaxScore := 0;
  MaxTruth := 1;
  for I := 0 to N - 1 do
    begin
      S := Score[Top[I]];
      if S > MaxScore then
          MaxScore := S;
      T := D.Truth[User, Top[I]];
      if T > MaxTruth then
          MaxTruth := T;
    end;
  if MaxScore <= 0 then
      MaxScore := 1;

  RowH := 40;
  BarX0 := 16;
  BarW := 560;
  for I := 0 to N - 1 do
    begin
      Y0 := 6 + I * RowH;
      { truth: a thin dark bar on top }
      Len1 := Round(BarW * D.Truth[User, Top[I]] / MaxTruth);
      for J := 0 to 6 do
        for X := BarX0 to BarX0 + Len1 - 1 do
            Result.Pixel[X, Y0 + J] := RColor(70, 74, 86);
      { route score: a thicker amber bar below }
      Len2 := Round(BarW * Score[Top[I]] / MaxScore);
      if Len2 > BarW then
          Len2 := BarW;
      for J := 8 to 20 do
        for X := BarX0 to BarX0 + Len2 - 1 do
            Result.Pixel[X, Y0 + J] := RColor(255, 196, 70);
    end;
end;

end.
