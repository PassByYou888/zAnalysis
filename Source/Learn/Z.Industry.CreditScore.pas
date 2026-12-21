{ ****************************************************************************** }
{ * Z.Industry.CreditScore                                                   * }
{ *                                                                            * }
{ * Credit scorecard construction and validation: supervised binning, weight   * }
{ * of evidence, information value, logistic regression, and the ranking       * }
{ * metrics (AUC / Gini / KS / PSI) a credit committee actually asks for.      * }
{ *                                                                            * }
{ * The order of operations is the part that matters, and it is the part most  * }
{ * tooling gets wrong:                                                        * }
{ *   1. bin a raw feature into <= N groups with a minimum population share;   * }
{ *   2. force the bad rate to be monotone by pooling adjacent violators,      * }
{ *      because a scorecard that says "risk goes up, then down, then up"      * }
{ *      cannot be defended to a regulator or to a branch manager;             * }
{ *   3. encode each bin by WOE so the logistic fit sees a linear risk scale;  * }
{ *   4. fit, then validate with rank metrics, and only treat PredictLogit as  * }
{ *      a probability after checking that the sample bad rate matches the      * }
{ *      portfolio bad rate.                                                    * }
{ *                                                                            * }
{ * Conventions fixed here:                                                    * }
{ *   - Label 1 means "bad" (default / fraud / churn), 0 means good.           * }
{ *   - WOE = ln( share of goods in bin / share of bads in bin ), so a positive * }
{ *     WOE is a low-risk bin, matching the Chinese scorecard convention where * }
{ *     a higher score means lower risk.                                        * }
{ *   - IV = sum over bins of (share_good - share_bad) * WOE, always >= 0.      * }
{ *   - Score = Offset + Factor * ln(odds_good), Factor = PDO / ln(2).          * }
{ *   - AUC uses average ranks, so tied scores are handled exactly.            * }
{ *                                                                            * }
{ * Deliberately absent: tree ensembles, SHAP, monotone constraints. A score-   * }
{ * card ships because it can be explained line by line; anything that cannot  * }
{ * be explained belongs in a champion/challenger experiment instead.          * }
{ ****************************************************************************** }

unit Z.Industry.CreditScore;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Industry.Common;

type
  TIndWOEBin = record
    { Lower inclusive, Upper exclusive. The first bin keeps -MaxDouble as its
      lower edge and the last keeps +MaxDouble as its upper edge, so every
      sample falls into exactly one bin. }
    Lower, Upper: Double;
    Count, Goods, Bads: Integer;
    BadRate, WoE, IVContribution: Double;
  end;

  TIndBinning = record
    Bins: array of TIndWOEBin;
    BinCount: Integer;
    TotalIV: Double;
    Monotonic: Boolean;
    Valid: Boolean;
    Message: string;
  end;

  TIndLogitModel = record
    { Coeffs[0] is the intercept; Coeffs[1..] follow the feature order. }
    Coeffs: TIndFloatArray;
    Iterations: Integer;
    Converged: Boolean;
    LogLikelihood: Double;
    Message: string;
  end;

  TIndScoreScale = record
    BaseScore: Double;
    BaseOddsGood: Double;
    PDO: Integer;
    Factor: Double;
    Offset: Double;
  end;

{ Supervised quantile binning with monotonicity enforcement.
  MinBinShare prevents a 1.5% population bin whose WOE would swing on next
  month's data; 0.05 is the usual floor in retail credit. }
function BinByQuantile(const Values: TIndFloatArray; const Labels: TIndIntArray;
  const MaxBins: Integer; const MinBinShare: Double;
  out Binning: TIndBinning): Boolean;

{ WOE of a raw value under an existing binning. Values outside the observed
  range fall into the nearest bin instead of scoring as WOE 0. }
function WOEValueOf(const Binning: TIndBinning; const Value: Double): Double;
function BinningValid(const Binning: TIndBinning): Boolean;

{ Logistic regression by Newton-Raphson / IRLS.
  X has one row per sample and no intercept column; Ridge keeps the normal
  equation solvable when two WOE columns are nearly collinear, which happens
  whenever employment length and income are used together. }
function FitLogistic(const X: TIndMatrix; const Y: TIndIntArray;
  const MaxIter: Integer; const Ridge: Double;
  out Model: TIndLogitModel): Boolean;

function PredictLogit(const Model: TIndLogitModel;
  const Row: TIndFloatArray): Double;

{ Ranking metrics. A higher score is assumed to mean higher risk of bad (1);
  flip the scores at the call site if the business convention is the opposite. }
function ScoreAUC(const Scores: TIndFloatArray; const Labels: TIndIntArray): Double;
function ScoreGini(const Scores: TIndFloatArray; const Labels: TIndIntArray): Double;
function ScoreKS(const Scores: TIndFloatArray; const Labels: TIndIntArray): Double;

{ PSI over two histograms of proportions (each should sum to 1).
  Epsilon keeps a brand-new bin from producing infinity.
  PSI < 0.1 stable, 0.1..0.25 review, > 0.25 rebuild. }
function PopulationStabilityIndex(const ExpectedShare, ActualShare: TIndFloatArray;
  const Epsilon: Double = 1E-4): Double;

function MakeScoreScale(const BaseScore, BaseOddsGood: Double;
  const PDO: Integer): TIndScoreScale;
function ProbabilityToScore(const Scale: TIndScoreScale; const ProbBad: Double): Double;
function ScoreToProbability(const Scale: TIndScoreScale; const Score: Double): Double;

{ Expected loss = PD * LGD * EAD: the number that turns a scorecard into a
  provision or a pricing decision. }
function ExpectedLoss(const PD, LGD, EAD: Double): Double;

implementation

function BinningValid(const Binning: TIndBinning): Boolean;
begin
  Result := Binning.Valid and (Binning.BinCount > 0);
end;

function WOEValueOf(const Binning: TIndBinning; const Value: Double): Double;
var
  I: Integer;
begin
  Result := 0;
  if not Binning.Valid then
      Exit;
  for I := 0 to Binning.BinCount - 1 do
    if (Value >= Binning.Bins[I].Lower) and
       ((Value < Binning.Bins[I].Upper) or (I = Binning.BinCount - 1)) then
        Exit(Binning.Bins[I].WoE);
  if Value < Binning.Bins[0].Lower then
      Result := Binning.Bins[0].WoE
  else
      Result := Binning.Bins[Binning.BinCount - 1].WoE;
end;

function BinByQuantile(const Values: TIndFloatArray; const Labels: TIndIntArray;
  const MaxBins: Integer; const MinBinShare: Double;
  out Binning: TIndBinning): Boolean;
var
  N, I, J, K, TargetBins, MinCount, Merged: Integer;
  Order: TIndIntArray;
  Cut: TIndFloatArray;
  GoodsTotal, BadsTotal: Integer;
  GoodShare, BadShare, PrevBadRate: Double;
  BadRateRises: Boolean;
  BestGap, Gap: Double;
  BestAt: Integer;

  procedure SortIndices;
  var
    A, B, T: Integer;
  begin
    for A := 1 to N - 1 do
      begin
        T := Order[A];
        B := A - 1;
        while (B >= 0) and (Values[Order[B]] > Values[T]) do
          begin
            Order[B + 1] := Order[B];
            Dec(B);
          end;
        Order[B + 1] := T;
      end;
  end;

  { Recomputes counts and WOE from the current cut list. Used by the build
    pass and by the merge loop, so the two can never disagree. }
  procedure RebuildBins;
  var
    B, Idx: Integer;
    Lower, Upper: Double;
  begin
    SetLength(Binning.Bins, TargetBins);
    for B := 0 to TargetBins - 1 do
      begin
        Lower := -MaxDouble;
        Upper := MaxDouble;
        if B > 0 then
            Lower := Cut[B - 1];
        if B < TargetBins - 1 then
            Upper := Cut[B];
        Binning.Bins[B].Lower := Lower;
        Binning.Bins[B].Upper := Upper;
        Binning.Bins[B].Count := 0;
        Binning.Bins[B].Goods := 0;
        Binning.Bins[B].Bads := 0;
      end;
    for Idx := 0 to N - 1 do
      begin
        J := 0;
        while (J < TargetBins - 1) and (Values[Order[Idx]] >= Cut[J]) do
            Inc(J);
        Inc(Binning.Bins[J].Count);
        if Labels[Order[Idx]] = 1 then
            Inc(Binning.Bins[J].Bads)
        else
            Inc(Binning.Bins[J].Goods);
      end;
    for B := 0 to TargetBins - 1 do
      begin
        Binning.Bins[B].BadRate := IndSafeDiv(Binning.Bins[B].Bads,
          Binning.Bins[B].Count);
        GoodShare := IndSafeDiv(Binning.Bins[B].Goods, GoodsTotal);
        BadShare := IndSafeDiv(Binning.Bins[B].Bads, BadsTotal);
        { Smoothed shares: a bin with zero bads is real (and common in a
          12 month window); without the epsilon its WOE would be infinite and
          the logistic fit would collapse. }
        Binning.Bins[B].WoE := Ln(IndSafeDiv(GoodShare + 1E-6, BadShare + 1E-6));
        Binning.Bins[B].IVContribution := (GoodShare - BadShare) * Binning.Bins[B].WoE;
      end;
  end;

begin
  FillChar(Binning, SizeOf(Binning), 0);
  Result := False;
  N := Min(Length(Values), Length(Labels));
  if N < 20 then
    begin
      Binning.Message := 'need at least 20 labelled samples';
      Exit;
    end;
  if MaxBins < 3 then
    begin
      Binning.Message := 'MaxBins must be >= 3';
      Exit;
    end;

  GoodsTotal := 0;
  BadsTotal := 0;
  for I := 0 to N - 1 do
    if Labels[I] = 1 then
        Inc(BadsTotal)
    else
        Inc(GoodsTotal);
  if (GoodsTotal = 0) or (BadsTotal = 0) then
    begin
      Binning.Message := 'both classes are required to compute WOE';
      Exit;
    end;

  SetLength(Order, N);
  for I := 0 to N - 1 do
      Order[I] := I;
  SortIndices;

  MinCount := Max(2, Ceil(N * IndClamp(MinBinShare, 0.0, 0.5)));
  TargetBins := MaxBins;
  while (TargetBins > 3) and (N div TargetBins < MinCount) do
      Dec(TargetBins);

  SetLength(Cut, TargetBins - 1);
  for K := 1 to TargetBins - 1 do
    begin
      { Quantile position rounded to the nearest order statistic; Delphi's
        Round returns Int64, so truncation is done explicitly to keep the
        index an Integer. }
      J := Trunc(N * K / TargetBins + 0.5);
      { Keep at least MinCount samples on both sides of every cut, so the
        minimum-share promise holds by construction and not by luck. }
      J := Max(MinCount * K, J);
      J := Min(N - MinCount * (TargetBins - K), J);
      J := IndClampInt(J, 0, N - 1);
      Cut[K - 1] := Values[Order[J]];
    end;

  { Duplicate cut values are normal whenever the feature has heavy ties - a
    delinquency count is zero for most applicants - and two identical edges
    enclose an empty bin.  An empty bin still gets a WOE of zero and a count
    of zero, so every consumer that iterates the bins prints a fiction and any
    consumer that looks up coverage sees a bin that never scores anyone.
    Dropping the duplicate edge is the only honest repair: the population did
    not support that many buckets. }
  J := 0;
  for K := 0 to High(Cut) do
    if (J = 0) or (Cut[K] > Cut[J - 1]) then
      begin
        Cut[J] := Cut[K];
        Inc(J);
      end;
  TargetBins := J + 1;
  SetLength(Cut, J);

  RebuildBins;

  { Belt and braces: if an edge still encloses an empty bin (all samples on one
    side of it), remove that edge as well.  The loop is bounded because every
    iteration either removes a bin or exits. }
  K := 0;
  while (K < TargetBins) and (TargetBins > 2) do
    begin
      if Binning.Bins[K].Count = 0 then
        begin
          if K < TargetBins - 1 then
            begin
              for J := K to High(Cut) - 1 do
                  Cut[J] := Cut[J + 1];
            end
          else if K - 1 >= 0 then
            begin
              for J := K - 1 to High(Cut) - 1 do
                  Cut[J] := Cut[J + 1];
            end;
          Dec(TargetBins);
          SetLength(Cut, TargetBins - 1);
          RebuildBins;
          K := 0;
        end
      else
          Inc(K);
    end;
  BadRateRises := Binning.Bins[TargetBins - 1].BadRate > Binning.Bins[0].BadRate;
  Merged := 0;
  repeat
    BestGap := 0;
    BestAt := -1;
    for K := 0 to TargetBins - 2 do
      begin
        { A violation is a dip when the curve should rise, and a bump when it
          should fall. The largest violation is merged first so that one merge
          fixes the worst local inversion. }
        if BadRateRises then
            Gap := Binning.Bins[K].BadRate - Binning.Bins[K + 1].BadRate
        else
            Gap := Binning.Bins[K + 1].BadRate - Binning.Bins[K].BadRate;
        if Gap > BestGap then
          begin
            BestGap := Gap;
            BestAt := K;
          end;
      end;
    if (BestAt < 0) or (TargetBins <= 2) then
        Break;
    { Removing Cut[BestAt] welds the two violating bins together. }
    for K := BestAt to TargetBins - 2 do
        if K + 1 <= High(Cut) then
            Cut[K] := Cut[K + 1];
    Dec(TargetBins);
    SetLength(Cut, TargetBins - 1);
    Inc(Merged);
    RebuildBins;
  until Merged > MaxBins;

  Binning.Monotonic := True;
  PrevBadRate := Binning.Bins[0].BadRate;
  for K := 1 to TargetBins - 1 do
    begin
      if BadRateRises then
        begin
          if Binning.Bins[K].BadRate < PrevBadRate - IndEps then
              Binning.Monotonic := False;
        end
      else if Binning.Bins[K].BadRate > PrevBadRate + IndEps then
          Binning.Monotonic := False;
      PrevBadRate := Binning.Bins[K].BadRate;
    end;

  Binning.BinCount := TargetBins;
  Binning.TotalIV := 0;
  for K := 0 to TargetBins - 1 do
      Binning.TotalIV := Binning.TotalIV + Binning.Bins[K].IVContribution;
  Binning.Valid := True;
  Binning.Message := Format('bins=%d merged=%d monotonic=%s iv=%.4f',
    [TargetBins, Merged, BoolToStr(Binning.Monotonic, True), Binning.TotalIV]);
  Result := True;
end;

function FitLogistic(const X: TIndMatrix; const Y: TIndIntArray;
  const MaxIter: Integer; const Ridge: Double;
  out Model: TIndLogitModel): Boolean;
var
  N, P, I, J, K, Iter, HalfSteps: Integer;
  Beta, Step, Design: TIndFloatArray;
  H: TIndMatrix;
  Eta, P1, Weight, LogLik, PrevLogLik, MaxStep: Double;
  Ok: Boolean;

  { ln(1 + exp(z)) without overflow; the naive form overflows above z ~ 700,
    and large coefficients reach that on a strongly separated feature. }
  function Log1PExp(const Z: Double): Double;
  begin
    if Z > 0 then
        Result := Z + Ln(1 + Exp(-Z))
    else
        Result := Ln(1 + Exp(Z));
  end;

  function CalcLogLikelihood: Double;
  var
    Idx, FeatureIdx: Integer;
    E: Double;
  begin
    Result := 0;
    for Idx := 0 to N - 1 do
      begin
        E := Beta[0];
        for FeatureIdx := 1 to P do
            E := E + Beta[FeatureIdx] * X[Idx][FeatureIdx - 1];
        { ll = y*ln(p) + (1-y)*ln(1-p), with ln(p) = -ln(1+e^-eta) and
          ln(1-p) = -eta - ln(1+e^-eta). Both terms stay finite. }
        Result := Result - Log1PExp(-E);
        if Y[Idx] = 0 then
            Result := Result - E;
      end;
  end;

begin
  FillChar(Model, SizeOf(Model), 0);
  Result := False;
  N := IndMatrixRows(X);
  P := IndMatrixCols(X);
  if (N < 10) or (P < 1) or (N < P + 2) then
    begin
      Model.Message := 'need at least P+2 samples and one feature';
      Exit;
    end;
  if Length(Y) < N then
    begin
      Model.Message := 'label vector shorter than the design matrix';
      Exit;
    end;

  SetLength(Beta, P + 1);
  SetLength(Design, P + 1);
  Design[0] := 1;
  for J := 0 to P do
      Beta[J] := 0;

  PrevLogLik := -MaxDouble;
  Model.Converged := False;
  Model.Iterations := 0;
  for Iter := 1 to MaxIter do
    begin
      { Newton step for a concave log-likelihood:
          H = X' W X + ridge*I, W = p*(1-p)
          g = X' (y - p),       step = H^-1 g, beta += step }
      SetLength(H, P + 1);
      SetLength(Step, P + 1);
      for I := 0 to P do
        begin
          SetLength(H[I], P + 1);
          for J := 0 to P do
              H[I][J] := 0;
          Step[I] := 0;
        end;

      for I := 0 to N - 1 do
        begin
          Eta := Beta[0];
          for J := 1 to P do
            begin
              Design[J] := X[I][J - 1];
              Eta := Eta + Beta[J] * Design[J];
            end;
          P1 := 1 / (1 + Exp(-Eta));
          { Weight floor keeps the Hessian positive definite when every sample
            in a bin is perfectly predicted, which a strong single-feature
            scorecard does reach. }
          Weight := Max(1E-6, P1 * (1 - P1));
          for J := 0 to P do
            begin
              Step[J] := Step[J] + (Y[I] - P1) * Design[J];
              for K := 0 to P do
                  H[J][K] := H[J][K] + Weight * Design[J] * Design[K];
            end;
        end;

      for J := 0 to P do
          H[J][J] := H[J][J] + Ridge;

      Ok := IndGaussSolve(H, Step, P + 1);
      if not Ok then
        begin
          Model.Message := 'normal equation is singular; increase Ridge';
          Exit;
        end;

      MaxStep := 0;
      for J := 0 to P do
        if Abs(Step[J]) > MaxStep then
            MaxStep := Abs(Step[J]);

      { Backtracking: if the full step lowers the likelihood, keep halving it.
        Bounded, so a numerically flat surface cannot loop forever. }
      HalfSteps := 0;
      repeat
        for J := 0 to P do
            Beta[J] := Beta[J] + Step[J];
        LogLik := CalcLogLikelihood;
        if LogLik < PrevLogLik - 1E-9 then
          begin
            for J := 0 to P do
              begin
                Beta[J] := Beta[J] - Step[J] / 2;
                Step[J] := Step[J] / 2;
              end;
            Inc(HalfSteps);
          end
        else
            Break;
      until HalfSteps >= 4;

      Model.Iterations := Iter;
      PrevLogLik := LogLik;
      if MaxStep < 1E-8 then
        begin
          Model.Converged := True;
          Break;
        end;
    end;

  Model.Coeffs := Copy(Beta, 0, P + 1);
  Model.LogLikelihood := PrevLogLik;
  if Model.Converged then
      Model.Message := Format('converged iter=%d loglik=%.3f',
        [Model.Iterations, PrevLogLik])
  else
      Model.Message := Format('not fully converged iter=%d loglik=%.3f',
        [Model.Iterations, PrevLogLik]);
  Result := True;
end;

function PredictLogit(const Model: TIndLogitModel;
  const Row: TIndFloatArray): Double;
var
  J: Integer;
  Eta: Double;
begin
  Result := 0.5;
  if Length(Model.Coeffs) = 0 then
      Exit;
  Eta := Model.Coeffs[0];
  for J := 1 to High(Model.Coeffs) do
      if J - 1 < Length(Row) then
          Eta := Eta + Model.Coeffs[J] * Row[J - 1];
  if Eta > 700 then
      Exit(1);
  if Eta < -700 then
      Exit(0);
  Result := 1 / (1 + Exp(-Eta));
end;

function ScoreAUC(const Scores: TIndFloatArray; const Labels: TIndIntArray): Double;
var
  N, I, BadCount, GoodCount: Integer;
  Ranks: TIndFloatArray;
  RankSumBad: Double;
begin
  Result := 0;
  N := Min(Length(Scores), Length(Labels));
  if N < 2 then
      Exit;
  BadCount := 0;
  for I := 0 to N - 1 do
    if Labels[I] = 1 then
        Inc(BadCount);
  GoodCount := N - BadCount;
  if (BadCount = 0) or (GoodCount = 0) then
      Exit;

  { AUC = (sum of bad ranks - n_bad*(n_bad+1)/2) / (n_bad*n_good).
    This is the Mann-Whitney U identity with average ranks, so ties are exact
    instead of depending on a tie-breaking rule. }
  SetLength(Ranks, N);
  for I := 0 to N - 1 do
      Ranks[I] := Scores[I];
  Ranks := IndRankAverage(Ranks);
  RankSumBad := 0;
  for I := 0 to N - 1 do
    if Labels[I] = 1 then
        RankSumBad := RankSumBad + Ranks[I];
  Result := IndClamp(
    (RankSumBad - BadCount * (BadCount + 1) / 2) / (BadCount * GoodCount), 0, 1);
end;

function ScoreGini(const Scores: TIndFloatArray; const Labels: TIndIntArray): Double;
begin
  Result := 2 * ScoreAUC(Scores, Labels) - 1;
end;

function ScoreKS(const Scores: TIndFloatArray; const Labels: TIndIntArray): Double;
var
  N, I, J, BadCount, GoodCount, CumBad, CumGood: Integer;
  SortedScores: TIndFloatArray;
  SortedLabels: TIndIntArray;
  Value: Double;
  FBad, FGood, Gap, MaxGap: Double;
  MovingLabel: Integer;
begin
  Result := 0;
  N := Min(Length(Scores), Length(Labels));
  if N < 2 then
      Exit;
  SetLength(SortedScores, N);
  SetLength(SortedLabels, N);
  { Insertion sort keeping (score,label) together; KS needs both cumulative
    curves in score order. }
  for I := 0 to N - 1 do
    begin
      Value := Scores[I];
      MovingLabel := Labels[I];
      J := I - 1;
      while (J >= 0) and (SortedScores[J] > Value) do
        begin
          SortedScores[J + 1] := SortedScores[J];
          SortedLabels[J + 1] := SortedLabels[J];
          Dec(J);
        end;
      SortedScores[J + 1] := Value;
      SortedLabels[J + 1] := MovingLabel;
    end;

  BadCount := 0;
  for I := 0 to N - 1 do
    if SortedLabels[I] = 1 then
        Inc(BadCount);
  GoodCount := N - BadCount;
  if (BadCount = 0) or (GoodCount = 0) then
      Exit;

  CumBad := 0;
  CumGood := 0;
  MaxGap := 0;
  I := 0;
  while I < N do
    begin
      { Consume the whole tie group before updating the curves, so a tied
        score never produces a fake vertical step. }
      Value := SortedScores[I];
      while (I < N) and (SortedScores[I] = Value) do
        begin
          if SortedLabels[I] = 1 then
              Inc(CumBad)
          else
              Inc(CumGood);
          Inc(I);
        end;
      FBad := CumBad / BadCount;
      FGood := CumGood / GoodCount;
      Gap := Abs(FGood - FBad);
      if Gap > MaxGap then
          MaxGap := Gap;
    end;
  Result := MaxGap;
end;

function PopulationStabilityIndex(const ExpectedShare, ActualShare: TIndFloatArray;
  const Epsilon: Double): Double;
var
  I, N: Integer;
  E, A: Double;
begin
  Result := 0;
  N := Min(Length(ExpectedShare), Length(ActualShare));
  for I := 0 to N - 1 do
    begin
      E := Max(ExpectedShare[I], Epsilon);
      A := Max(ActualShare[I], Epsilon);
      Result := Result + (A - E) * Ln(A / E);
    end;
end;

function MakeScoreScale(const BaseScore, BaseOddsGood: Double;
  const PDO: Integer): TIndScoreScale;
begin
  Result.BaseScore := BaseScore;
  Result.BaseOddsGood := Max(BaseOddsGood, 1E-6);
  Result.PDO := PDO;
  { Factor is the score step that doubles the odds. PDO = 20 is the retail
    default because a 20 point gap reads as one risk grade to a credit officer. }
  Result.Factor := PDO / Ln(2);
  Result.Offset := BaseScore - Result.Factor * Ln(Result.BaseOddsGood);
end;

function ProbabilityToScore(const Scale: TIndScoreScale; const ProbBad: Double): Double;
var
  P: Double;
begin
  P := IndClamp(ProbBad, 1E-9, 1 - 1E-9);
  Result := Scale.Offset + Scale.Factor * Ln((1 - P) / P);
end;

function ScoreToProbability(const Scale: TIndScoreScale; const Score: Double): Double;
var
  LogOdds: Double;
begin
  if Scale.Factor <= IndEps then
      Exit(0.5);
  LogOdds := (Score - Scale.Offset) / Scale.Factor;
  if LogOdds > 700 then
      Exit(0);
  if LogOdds < -700 then
      Exit(1);
  Result := 1 / (1 + Exp(LogOdds));
end;

function ExpectedLoss(const PD, LGD, EAD: Double): Double;
begin
  Result := IndClamp(PD, 0, 1) * IndClamp(LGD, 0, 1) * Max(EAD, 0);
end;

end.
