unit Z.Industry.RollMark;

{ Roller marks: which roller is dirty, read backwards from the defect list.

  A web (cloth, film, paper) runs over a train of rollers.  A roller whose
  surface carries a flaw - dried size, a nick, a wrap of lint - prints that flaw
  onto the web once per revolution, so the marks it leaves are equally spaced at

      lambda = pi * D

  along the machine direction, at the same phase every time (the flaw sits at a
  fixed angle on the circumference).  The inspector at the exit end sees only a
  list of defect positions; "which roller do I clean?" is then arithmetic that
  every mill does by hand with a calculator and a tape measure, badly, at the end
  of a shift.

  Why this is genuinely hard, in the order the traps appear:

  - The list is sparse and incomplete.  A vision system misses 10 to 40 percent
    of the defects that are there and invents a few percent that are not; a comb
    fitted to the survivors must not demand that every tooth be occupied.
  - Random defects are the majority on a bad day: slubs, knots, handling marks,
    splices.  They are uniform over the length and they will fit something.  A
    period search that scores "how many marks a comb touches" without charging
    for what random marks would touch by accident always wins with a short
    period.
  - Roller diameters cluster.  A finishing train has 120, 125, 250, 262, 480 mm;
    the periods differ by a few percent, and the phase jitter of a detected mark
    is of the same order as that difference.
  - The answer has to be a diameter in millimetres with an honest error bar, and
    it has to say "no roller" when the truth is random defects - sending a crew
    to strip a 480 mm roller on a false positive costs a shift.

  The method, the classical one done carefully:

    1  pairwise difference histogram.  For a comb, every pair of marks differs by
       an integer multiple of lambda, so the histogram of all |x_i - x_j| has
       teeth at lambda, 2 lambda, 3 lambda.  Translation invariant (no phase
       search) and cheap.  The teeth are smeared by the jitter of both marks, so
       the histogram is summed over a box of +-7 mm before anything reads it: at
       1 mm bins and 4 mm of jitter, a tooth that should hold 900 pairs lands in
       thirty bins of thirty and looks like nothing at all.  That was the first
       thing here that did not work.
    2  harmonic comb score  sum_k H(k lambda)/k,  normalised by the mean of the
       histogram, so 1.0 means "what chance puts there".  The 1/k weight prefers
       the fundamental over its harmonics, which matters because a comb at lambda
       also lights 2 lambda and 3 lambda.
    3  for every surviving peak, fold the marks on that period and count how many
       sit within a tolerance of ONE phase.  The picking statistic is the absolute
       excess  count - chance,  never the ratio: at m*lambda the count and the
       chance both fall by m, so the ratio is flat along the harmonic ladder and
       the search reports an 8x multiple of the true period as the roller.  That
       was the second thing that did not work, and it is the one that decides
       whether this library is usable.
    4  deflation: keep the best comb, drop what it explains, rebuild the histogram
       from the remainder, look again - so a second roller hiding in the first
       one's leftovers is still found.  Harmonics and near duplicates of an
       accepted period are removed before the pick, not after it.
    5  least squares refinement of lambda and phase over the explained marks,
       which is what turns 0.377 m into "120.0 mm, plus or minus 0.4".

  What it cannot do is stated, not hidden: a roller that left two marks, or whose
  marks all fell outside the inspected length, is not in the answer; two rollers
  whose diameters differ by less than the jitter allows over the available span
  are merged into one.  Both show up as a low excess and a large jitter, and
  RollReport.ResolutionMm says in millimetres how close two diameters can be
  before this span cannot split them. }

{$IFDEF FPC}
{$MODE DELPHI}
{$ENDIF}

interface

uses
  SysUtils, Math, Classes, Z.Learn.Periodic;

const
  { the shortest and longest period we look for, in metres.  Below 0.15 m the
    histogram holds only a few teeth; above 8 m a 500 m web holds fewer than
    sixty marks and the phase fit is noise }
  RollLambdaMin = 0.10;
  RollLambdaMax = 8.0;
  { the difference histogram's bin, in metres }
  RollBinM = 0.001;
  { the box the histogram is summed over before it is read.  It has to be wider
    than the mark jitter or the tooth is invisible }
  RollBoxM = 0.007;
  { a mark belongs to a comb if it lands within this many millimetres of the
    tooth: the detector's positional error plus the encoder's }
  RollTolMm = 12.0;
  { a comb needs this many marks before we name a roller }
  RollMinMarks = 8;
  { two candidates closer than this fraction of lambda are the same roller }
  RollMergeFrac = 0.02;
  { at most this many rollers are named }
  RollMaxRolls = 5;
  { multiples of an accepted period are suppressed: a comb at lambda also lights
    2 lambda and 3 lambda }
  RollHarmFrac = 0.03;
  { the comb score a candidate period must reach before it is even folded }
  RollScoreMin = 6.0;
  { the sweep's independent hypotheses: 7900 periods, but periods closer than the
    non maximum window are the same hypothesis, and each period is folded at
    lambda/(2 Tol) independent phases.  Counted that way the sweep asks about a
    hundred thousand questions, and the gate below is the count a comb needs for
    the chance of one such question landing there by luck to fall under two
    percent for the whole sweep }
  RollTrials = 100000;
  RollGateP = 0.02;
  { the sweep step over the period, in metres }
  RollStepM = 0.001;

var
  { a bench sets this to make AttributeRolls write every surviving candidate into
    RollReport.Log.  Harmless in the demo, off by default }
  RollDebug: Boolean = False;

type
  TRollHit = record
    Lambda: Double;        { m }
    DiameterMm: Double;    { lambda / pi, mm }
    PhaseM: Double;        { m, in [0, lambda) }
    Count: Integer;        { marks this comb owns }
    Expected: Double;      { span / lambda, the teeth that could exist }
    Occupied: Double;      { Count / Expected, how many teeth printed }
    Chance: Double;        { marks a uniform list would put within tolerance }
    Excess: Double;        { Count - Chance, the picking statistic }
    Z: Double;             { (Count - Chance) / sd, the significance }
    JitterMm: Double;      { rms distance from the tooth, mm }
    Score: Double;         { comb score when it was taken }
    Confident: Boolean;
  end;

  TRollReport = record
    Ok: Boolean;
    Why: string;
    Span: Double;
    Marks: Integer;
    Hist: TArray<Double>;    { boxed difference histogram, RollBinM bins from RollLambdaMin }
    Hits: array of TRollHit;
    Owner: TArray<Integer>;  { per input mark: 0 unexplained, n = index of Hits[n-1] }
    Unexplained: Integer;
    RandomPerM: Double;      { unexplained marks per metre }
    ExplainedFrac: Double;
    ResolutionMm: Double;    { closest two diameters this span can split }
    Log: TArray<string>;     { what each pass decided, in English, for the page }
  end;

{ Attribute a list of defect positions (metres along the web, any order) to
  equally spaced combs.  Span is the inspected length in metres. }
function AttributeRolls(const Pos: TArray<Double>; const Span: Double;
  const TolMm: Double = RollTolMm): TRollReport;

{ The difference histogram the search reads, boxed over RollBoxM, plus its mean.
  Exposed because the page that explains the method has to draw it. }
procedure RollHistogram(const Pos: TArray<Double>;
  out Hist: TArray<Double>; out Base: Double);

{ The comb score at one candidate period against a given histogram. }
function CombScoreOf(const Hist: TArray<Double>; const Base, Lambda: Double): Double;

{ A period and its half look the same when the roller printed only every other
  revolution, and the fold cannot tell them apart: at lambda the marks sit on one
  phase, at lambda/2 they sit on the even teeth and still on one phase.  The test
  that separates them is the double: if folding at twice the period still catches
  (nearly) the same marks on one phase, no mark ever landed on an odd tooth and
  the shorter period is an artefact of that.  A real 131 mm roller printing every
  revolution puts marks on both parities and survives; a 262 mm roller read as
  131 mm does not. }
procedure PromotePeriod(const P: TArray<Double>; var Lam, Ph: Double;
  const Tol: Double; var Cnt: Integer; var Jit: Double);

{ The period from the pairwise differences alone, starting from Lam0 (in
  metres), with TolM the mark tolerance in metres.  This is the drift-free
  estimator: the distance between two marks is k lambda whatever the absolute
  phase has done, so it does not care how many cycles the web holds.  Exposed
  because it is the one piece worth testing on its own. }
function RollPeriodFromPairs(const P: TArray<Double>;
  const Lam0, TolM: Double): Double;

{ Diameter in millimetres from a period in metres, and back. }
function RollDiameterMm(const Lambda: Double): Double;
function RollLambdaM(const DiameterMm: Double): Double;

{ Wrapped distance, in metres, from X to the nearest tooth of the comb. }
function ToothDist(const X, Lambda, Phase: Double): Double;

implementation

function RollDiameterMm(const Lambda: Double): Double;
begin
  Result := Lambda * 1000 / Pi;
end;

function RollLambdaM(const DiameterMm: Double): Double;
begin
  Result := DiameterMm * Pi / 1000;
end;

function ToothDist(const X, Lambda, Phase: Double): Double;
begin
  Result := X - Phase;
  Result := Result - Floor(Result / Lambda) * Lambda;
  if Result > Lambda / 2 then
    Result := Result - Lambda;
end;

procedure SortD(var A: TArray<Double>);
begin
  PeriodicSort(A);
end;

procedure RollHistogram(const Pos: TArray<Double>;
  out Hist: TArray<Double>; out Base: Double);
begin
  PeriodicHistogram(Pos, RollLambdaMin, RollLambdaMax, RollBinM, RollBoxM,
    Hist, Base);
end;

function HistAt(const Hist: TArray<Double>; const X: Double): Double;
begin
  Result := PeriodicHistAt(Hist, RollLambdaMin, RollBinM, X);
end;

function CombScoreOf(const Hist: TArray<Double>; const Base, Lambda: Double): Double;
begin
  Result := PeriodicCombScore(Hist, Base, Lambda, RollLambdaMin, RollBinM,
    RollLambdaMax, 8);
end;

procedure PhaseFit(const P: TArray<Double>; const Lambda, Tol: Double;
  out Phase: Double; out Count: Integer; out Jitter: Double);
begin
  PeriodicPhaseFit(P, Lambda, Tol, Phase, Count, Jitter);
end;

procedure RefineLambda(const P: TArray<Double>; var Lambda, Phase: Double;
  const Tol: Double);
begin
  PeriodicRefineLambda(P, Lambda, Phase, Tol, RollLambdaMin, RollLambdaMax);
end;

function RefineFromPairs(const P: TArray<Double>; const Lam0, Tol: Double): Double;
begin
  Result := PeriodicFromPairs(P, Lam0, Tol);
end;

function RollPeriodFromPairs(const P: TArray<Double>;
  const Lam0, TolM: Double): Double;
begin
  Result := RefineFromPairs(P, Lam0, TolM);
end;

var
  PromoteInfo: string = '';

function GapTenth(const P: TArray<Double>): Double;
begin
  Result := PeriodicGapTenth(P);
end;

procedure PromotePeriod(const P: TArray<Double>; var Lam, Ph: Double;
  const Tol: Double; var Cnt: Integer; var Jit: Double);
var
  Mult, Residue: Integer;
begin
  if PeriodicPromote(P, Lam, Ph, Tol, RollMinMarks, 8, RollLambdaMax,
    Mult, Residue) and RollDebug then
      PromoteInfo := PromoteInfo + Format(' -> x%d r%d', [Mult, Residue]);
end;
function AttributeRolls(const Pos: TArray<Double>; const Span: Double;
  const TolMm: Double): TRollReport;
var
  P, Left, Own: TArray<Double>;
  Hist, Score: TArray<Double>;
  I, J, N, NBin, Pass, Steps, Step, BestIdx, Cnt, HiI, Wi: Integer;
  Tol, Ph, Jit, Base, Lam, BestLam, Chance, Excess, BestExcess, BScore: Double;
  Pk, A, KL, BestKL, RollGate, FinalKL, FinalChance, BestChance, GapGate: Double;
  BestCnt: Integer;
  LogArr: TArray<string>;
  Dup: Integer;
  Skip: Boolean;
  Roll: Integer;
  Z: Double;

  procedure Note(const S: string);
  begin
    SetLength(LogArr, Length(LogArr) + 1);
    LogArr[Length(LogArr) - 1] := S;
  end;
begin
  Result := Default(TRollReport);
  Result.Span := Span;
  Result.Marks := Length(Pos);
  if Length(Pos) < 12 then
    begin
      Result.Why := 'fewer than twelve marks is not a defect list';
      Exit;
    end;
  if Span <= 0 then
    begin
      Result.Why := 'span must be known: a period is meaningless without it';
      Exit;
    end;

  SetLength(P, Length(Pos));
  for I := 0 to High(Pos) do
    P[I] := Pos[I];
  SortD(P);
  SetLength(Result.Owner, Length(P));
  Tol := TolMm / 1000;
  NBin := Round((RollLambdaMax - RollLambdaMin) / RollBinM) + 2;
  Steps := Round((RollLambdaMax - RollLambdaMin) / RollStepM);
  RollGate := Ln(RollTrials / RollGateP);
  Note(Format('read %d marks over %.0f m, tolerance %.0f mm, gate %.1f',
    [Length(P), Span, TolMm, RollGate]));

  SetLength(Left, Length(P));
  for I := 0 to High(P) do
    Left[I] := P[I];

  for Pass := 0 to RollMaxRolls - 1 do
    begin
      N := Length(Left);
      if N < RollMinMarks then
        Break;
      RollHistogram(Left, Hist, Base);
      if Pass = 0 then
        Result.Hist := Copy(Hist, 0, Length(Hist));
      if Base < 1E-6 then
        Break;

      { the score surface, once }
      SetLength(Score, Steps + 1);
      for I := 0 to Steps do
        Score[I] := CombScoreOf(Hist, Base, RollLambdaMin + I * RollStepM);

      { the shortest period this list can honestly support }
      GapGate := GapTenth(Left) * 0.7;
      BestIdx := -1;
      BestExcess := 0;
      BScore := 0;
      BestLam := 0;
      I := 0;
      while I <= Steps do
        begin
          if Score[I] < RollScoreMin then
            begin
              Inc(I);
              Continue;
            end;
          { local maximum inside 1.5 percent of the period }
          Wi := Max(1, Round(RollLambdaMin * 0 + 0.015 *
            (RollLambdaMin + I * RollStepM) / RollStepM));
          HiI := I;
          for J := I + 1 to Min(Steps, I + Wi) do
            if Score[J] > Score[HiI] then
              HiI := J;
          Lam := RollLambdaMin + HiI * RollStepM;
          Inc(I, Wi + 1);

          Skip := Lam < GapGate;
          for J := 0 to High(Result.Hits) do
            if Abs(Lam - Result.Hits[J].Lambda) <
              Result.Hits[J].Lambda * RollMergeFrac then
              Skip := True;
          if Skip then
            Continue;

          { fold at the grid period, then let least squares pull the period onto
            the marks before counting.  The count is brutally sensitive to that:
            a 0.13 percent error in lambda - one millimetre at 0.78 m - walks the
            phase through 0.76 of a cycle over six hundred metres and throws away
            a quarter of the marks, which is how a real 250 mm roller once lost to
            its own fifth harmonic }
          PhaseFit(Left, Lam, Tol, Ph, Cnt, Jit);
          if Cnt >= 3 then
            begin
              { the period from the differences, then alternating least squares:
                each pass brings more marks inside the tolerance and each intake
                sharpens the period.  One pass is not enough - the first filter
                only admits the marks near the start of the web, and their fit is
                the least precise one available }
              Lam := RefineFromPairs(Left, Lam, Tol);
              for Step := 1 to 6 do
                RefineLambda(Left, Lam, Ph, Tol * 1.5);
              PhaseFit(Left, Lam, Tol, Ph, Cnt, Jit);
            end;
          if Cnt < RollMinMarks then
            Continue;
          if RollDebug and (Abs(Lam - 0.3770) < 0.006) then
            Note(Format('    probe near 120 mm: lambda %.4f count %d jitter %.1f',
              [Lam, Cnt, Jit]));
          Chance := N * 2 * Tol / Lam;
          if Chance < 1 then
            Chance := 1;
          Excess := Cnt - Chance;
          { significance.  The count of a comb on a uniform list is Binomial(N, p)
            with p = 2 Tol / lambda, and the gate is the Kullback-Leibler distance
            N * D(a || p) against the log of the sweep's trials: how far the observed
            share a = Cnt/N sits from chance, measured in the same units as the
            number of questions asked.  A z score was the first attempt and it let
            fifteen marks out of a hundred and eighty random ones through - the
            binomial tail at four sigma is not rare when a hundred thousand windows
            are read }
          Pk := 2 * Tol / Lam;
          if Pk > 0.9 then
            Pk := 0.9;
          A := Cnt / N;
          if A > Pk then
            KL := A * Ln(A / Pk) + (1 - A) * Ln((1 - A) / (1 - Pk))
          else
            KL := 0;
          if (Cnt >= RollMinMarks) and (N * KL >= RollGate) and
            (Excess > BestExcess) then
            begin
              BestExcess := Excess;
              BestIdx := 1;
              BestLam := Lam;
              BScore := Score[HiI];
              BestKL := N * KL;
              BestCnt := Cnt;
              BestChance := Chance;
            end;
          if (Cnt >= RollMinMarks) and (N * KL >= RollGate) and
            (Pass = 0) and (RollDebug) then
            Note(Format('    cand D %.1f: %d mk, chance %.0f, excess %.0f, KL %.0f',
              [RollDiameterMm(Lam), Cnt, Chance, Excess, N * KL]));
        end;
      if BestIdx < 0 then
        begin
          Note(Format('pass %d: %d marks left, no period clears the gate',
            [Pass + 1, N]));
          Break;
        end;
      Note(Format('pass %d: %d marks left, best lambda %.4f m (D %.1f) %d marks, chance %.1f, KL %.1f',
        [Pass + 1, N, BestLam, RollDiameterMm(BestLam), BestCnt, BestChance, BestKL]));

      Lam := BestLam;
      PhaseFit(Left, Lam, Tol, Ph, Cnt, Jit);
      { if this period is only the half of the real one, double it now, before the
        refine: everything downstream - chance, excess, the marks it owns - has to
        be computed at the period that actually printed them.  The parity test
        needs this period's own phase, not the phase of the last candidate tried }
      PromotePeriod(Left, Lam, Ph, Tol, Cnt, Jit);
      if RollDebug then
        Note(PromoteInfo);
      { the same alternating fit the candidate loop just did: starting this block
        with a single least squares pass was enough to lose the roller it had
        already found, because one pass only sees the marks near the start }
      Lam := RefineFromPairs(Left, Lam, Tol);
      for Step := 1 to 6 do
        RefineLambda(Left, Lam, Ph, Tol * 1.5);
      PhaseFit(Left, Lam, Tol, Ph, Cnt, Jit);
      if Cnt < RollMinMarks then
        Break;

      { the candidate scan rejects a period that is already taken, but the refine
        chain runs afterwards and can walk this one back onto a roller already
        named - which then entered the report as a second roller 0.03 mm away.
        Check again here, where the final period is known }
      Dup := -1;
      for J := 0 to High(Result.Hits) do
        if Abs(Lam - Result.Hits[J].Lambda) < Result.Hits[J].Lambda * 0.003 then
            Dup := J;
      if Dup >= 0 then
        begin
          Note(Format('pass %d: %.2f mm is the roller already named at %.2f, stop',
            [Pass + 1, RollDiameterMm(Lam), Result.Hits[Dup].DiameterMm]));
          Break;
        end;

      SetLength(Result.Hits, Length(Result.Hits) + 1);
      Roll := High(Result.Hits);
      Chance := N * 2 * Tol / Lam;
      if Chance < 1 then
        Chance := 1;
      Result.Hits[Roll].Lambda := Lam;
      Result.Hits[Roll].DiameterMm := RollDiameterMm(Lam);
      Result.Hits[Roll].PhaseM := Ph;
      Result.Hits[Roll].Count := Cnt;
      Result.Hits[Roll].Expected := Span / Lam;
      Result.Hits[Roll].Occupied := Cnt / Max(1E-9, Span / Lam);
      Result.Hits[Roll].Chance := Chance;
      Result.Hits[Roll].Excess := Cnt - Chance;
      Z := (Cnt - Chance) / Sqrt(Max(1.0, Chance * (1 - 2 * Tol / Lam)));
      Result.Hits[Roll].Z := Z;
      Result.Hits[Roll].JitterMm := Jit;
      Result.Hits[Roll].Score := BScore;
      Pk := Min(0.9, 2 * Tol / Lam);
      A := Cnt / N;
      if A > Pk then
        FinalKL := N * (A * Ln(A / Pk) + (1 - A) * Ln((1 - A) / (1 - Pk)))
      else
        FinalKL := 0;
      FinalChance := Chance;
      Result.Hits[Roll].Confident := (Cnt >= RollMinMarks) and
        (FinalKL >= RollGate * 1.5) and (Jit <= TolMm * 0.6);
      Note(Format('  taken: D %.2f mm, %d marks, chance %.1f, KL %.1f, jitter %.1f mm, confident %d',
        [RollDiameterMm(Lam), Cnt, FinalChance, FinalKL, Jit,
         Ord(Result.Hits[Roll].Confident)]));

      { deflate: keep what this roller does not explain }
      SetLength(Own, N);
      Roll := 0;
      for I := 0 to N - 1 do
        if Abs(ToothDist(Left[I], Lam, Ph)) > Tol then
          begin
            Own[Roll] := Left[I];
            Inc(Roll);
          end;
      SetLength(Own, Roll);
      if Length(Own) = N then
        Break;
      Left := Own;
    end;

  { ownership over the original list: nearest tooth wins, inside tolerance }
  Result.Unexplained := 0;
  for I := 0 to High(P) do
    begin
      Result.Owner[I] := 0;
      BScore := Tol;
      for J := 0 to High(Result.Hits) do
        begin
          Excess := Abs(ToothDist(P[I], Result.Hits[J].Lambda,
            Result.Hits[J].PhaseM));
          if Excess <= BScore then
            begin
              BScore := Excess;
              Result.Owner[I] := J + 1;
            end;
        end;
      if Result.Owner[I] = 0 then
        Inc(Result.Unexplained);
    end;

  if Result.Marks > 0 then
    Result.ExplainedFrac := (Result.Marks - Result.Unexplained) / Result.Marks;
  if Span > 0 then
    Result.RandomPerM := Result.Unexplained / Span;

  { how close two diameters may be before this span merges them: the phase fit's
    standard error on lambda is about jitter / sqrt(sum k^2) over the teeth, and
    two rollers need four of those to be told apart.  Reported in millimetres of
    diameter, because that is what the crew reads }
  Result.ResolutionMm := 0;
  for J := 0 to High(Result.Hits) do
    begin
      Excess := Max(0.2, Result.Hits[J].JitterMm / 1000);
      Lam := Sqrt(Max(1, Power(Result.Hits[J].Expected, 3) / 3));
      Chance := Excess / Max(1E-9, Lam) * RollDiameterMm(1) * 4;
      if Chance > Result.ResolutionMm then
        Result.ResolutionMm := Chance;
    end;

  Result.Ok := Length(Result.Hits) > 0;
  Note(Format('result: %d rollers, %d of %d marks explained, %.2f random per metre, resolution %.1f mm',
    [Length(Result.Hits), Result.Marks - Result.Unexplained, Result.Marks,
     Result.RandomPerM, Result.ResolutionMm]));
  Result.Log := LogArr;
  if not Result.Ok then
    Result.Why := Format
      ('no comb beats chance on %d marks over %.0f m: the list reads as random',
      [Result.Marks, Span]);
end;

end.