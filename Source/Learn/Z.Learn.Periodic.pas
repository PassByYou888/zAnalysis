unit Z.Learn.Periodic;
{-------------------------------------------------------------------------------
  Z.Learn.Periodic  --  period finding from a sparse list of positions.

  The algorithms here were grown on a real industrial question - which dirty
  roller printed the marks on a web - but nothing in this unit knows about
  rollers.  It answers one question: given positions along one axis, is there a
  hidden period, how long is it, what is the phase, and how many points does it
  actually claim.

  Everything is closed form.  There is no optimiser and no clustering, by
  design: when a number is wrong the whole point is to be able to point at the
  line that made it wrong.

  What lives here, and why it is generic:

    PeriodicHistogram   all pairwise distances.  Phase cancels, so it works when
                        the offset of each individual period is unknown.
    PeriodicCombScore   sum of H(k*lambda)/k over the harmonics.  Short periods
                        borrow evidence from their harmonics.
    PeriodicPhaseFit    densest phase bin first, then a cosine-tapered circular
                        mean inside two tolerances, then a real count.
    PeriodicRefineLambda  alternating least squares on (period, phase).
    PeriodicFromPairs   period from the differences only; immune to the drift
                        that a long span puts on absolute positions.
    PeriodicPromote     the period vs its m-th part: same positions, so the
                        tooth index modulo m is the only evidence there is.
    PeriodicGapTenth    the tenth percentile of consecutive gaps, a lower bound
                        no true period can go under.

  A caller supplies the search window (MinLam, MaxLam), the bin width and the
  box width in metres, and the tolerance in metres.  Nothing else is assumed.
-------------------------------------------------------------------------------}

{ Same build contract as every other Z unit: delphi mode under both compilers
  and the library-wide switches.  This unit uses TArray<..> in ordinary type
  positions, which only parses without 'specialize' in delphi mode; without
  these two lines fpc rejected it outright. }
{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math;

const
  { default search window and resolution, metres.  Overridable per call. }
  PeriodicMinLam = 0.10;
  PeriodicMaxLam = 8.00;
  PeriodicBinM = 0.001;
  PeriodicBoxM = 0.007;

procedure PeriodicSort(var A: TArray<Double>);

{ pairwise difference histogram.  Hist is indexed in steps of BinM from MinLam;
  each cell is boxed over +-BoxM.  Base is the mean cell height of the raw
  histogram, i.e. what a random point cloud would give. }
procedure PeriodicHistogram(const Pos: TArray<Double>;
  const MinLam, MaxLam, BinM, BoxM: Double;
  out Hist: TArray<Double>; out Base: Double);

function PeriodicHistAt(const Hist: TArray<Double>;
  const MinLam, BinM, X: Double): Double;

{ sum of H(k*lambda)/k for k = 1..MaxHarm, normalised so that 1.0 is "no
  better than chance". }
function PeriodicCombScore(const Hist: TArray<Double>;
  const Base, Lambda, MinLam, BinM, MaxLam: Double;
  const MaxHarm: Integer): Double;

{ signed distance from X to the nearest tooth of (Lambda, Phase), in
  (-Lambda/2, +Lambda/2]. }
function PeriodicToothDist(const X, Lambda, Phase: Double): Double;

{ phase of the comb and a real count of the points within Tol of a tooth.
  Jitter is the rms tooth distance of those points, in millimetres. }
procedure PeriodicPhaseFit(const P: TArray<Double>; const Lambda, Tol: Double;
  out Phase: Double; out Count: Integer; out Jitter: Double);

{ one alternating least squares pass block (five internal iterations) on the
  points that already sit on the comb. }
procedure PeriodicRefineLambda(const P: TArray<Double>; var Lambda, Phase: Double;
  const Tol, MinLam, MaxLam: Double);

{ period from the pairwise differences, least squares through the origin on
  K*d vs K*K.  Three passes, gate at 1.5*Tol, pairs up to 4.5*lambda. }
function PeriodicFromPairs(const P: TArray<Double>;
  const Lam0, Tol: Double): Double;

function PeriodicGapTenth(const P: TArray<Double>): Double;

{ if every member of the comb sits on one residue class mod m, the true period
  is m*lambda.  Returns True when it promoted, and reports the multiplier and the
  residue class so the phase can be moved by Residue*LamBefore. }
function PeriodicPromote(const P: TArray<Double>; var Lam, Ph: Double;
  const Tol: Double; const MinMarks, MaxMul: Integer; const MaxLam: Double;
  out Mult, Residue: Integer): Boolean;

implementation

procedure PeriodicSort(var A: TArray<Double>);
var
  I, J: Integer;
  T: Double;
begin
  for I := 1 to High(A) do
    begin
      T := A[I];
      J := I - 1;
      while (J >= 0) and (A[J] > T) do
        begin
          A[J + 1] := A[J];
          Dec(J);
        end;
      A[J + 1] := T;
    end;
end;

procedure PeriodicHistogram(const Pos: TArray<Double>;
  const MinLam, MaxLam, BinM, BoxM: Double;
  out Hist: TArray<Double>; out Base: Double);
var
  NBin, I, J, B, R: Integer;
  Raw: TArray<Double>;
  D, S: Double;
  P: TArray<Double>;
begin
  Hist := nil;
  Base := 0;
  if (Length(Pos) = 0) or (BinM <= 0) or (MaxLam <= MinLam) then
      Exit;
  NBin := Round((MaxLam - MinLam) / BinM) + 2;
  SetLength(P, Length(Pos));
  for I := 0 to High(Pos) do
      P[I] := Pos[I];
  PeriodicSort(P);
  SetLength(Raw, NBin);
  for I := 0 to NBin - 1 do
      Raw[I] := 0;
  for I := 0 to High(P) - 1 do
    begin
      D := P[I];
      for J := I + 1 to High(P) do
        begin
          S := P[J] - D;
          if S > MaxLam then
              Break;
          if S < MinLam then
              Continue;
          B := Round((S - MinLam) / BinM);
          if (B >= 0) and (B < NBin) then
              Raw[B] := Raw[B] + 1;
        end;
    end;
  R := Round(BoxM / BinM);
  SetLength(Hist, NBin);
  for I := 0 to NBin - 1 do
    begin
      S := 0;
      for J := Max(0, I - R) to Min(NBin - 1, I + R) do
          S := S + Raw[J];
      Hist[I] := S;
    end;
  S := 0;
  for I := 0 to NBin - 1 do
      S := S + Raw[I];
  { the mean of the boxed histogram equals the mean of the raw one }
  Base := S / NBin;
end;

function PeriodicHistAt(const Hist: TArray<Double>;
  const MinLam, BinM, X: Double): Double;
var
  F: Double;
  I: Integer;
begin
  Result := 0;
  if (Length(Hist) = 0) or (BinM <= 0) then
      Exit;
  F := (X - MinLam) / BinM;
  if (F < 0) or (F >= Length(Hist) - 1) then
      Exit;
  I := Floor(F);
  F := F - I;
  Result := Hist[I] * (1 - F) + Hist[I + 1] * F;
end;

function PeriodicCombScore(const Hist: TArray<Double>;
  const Base, Lambda, MinLam, BinM, MaxLam: Double;
  const MaxHarm: Integer): Double;
var
  K, KMax, Hm: Integer;
  S: Double;
begin
  Result := 0;
  if (Lambda < MinLam) or (Lambda > MaxLam) or (Base < 1E-9) then
      Exit;
  Hm := MaxHarm;
  if Hm < 1 then
      Hm := 1;
  KMax := Min(Hm, Floor(MaxLam / Lambda));
  if KMax < 2 then
      KMax := 2;
  S := 0;
  for K := 1 to KMax do
      S := S + PeriodicHistAt(Hist, MinLam, BinM, K * Lambda) / K;
  { note: the bin width is passed explicitly by the caller through the histogram
    itself, so recompute it the same way it was built }
  Result := S / (Base * KMax);
end;

function PeriodicToothDist(const X, Lambda, Phase: Double): Double;
begin
  if Lambda <= 0 then
      Exit(0);
  Result := X - Phase;
  Result := Result - Floor(Result / Lambda) * Lambda;
  if Result > Lambda / 2 then
      Result := Result - Lambda;
end;

procedure PeriodicPhaseFit(const P: TArray<Double>; const Lambda, Tol: Double;
  out Phase: Double; out Count: Integer; out Jitter: Double);
var
  I, Pass, Bins, B, Best, Smooth: Integer;
  C, S, A, D, Lam, W, BestScore: Double;
  Acc: TArray<Integer>;
begin
  Phase := 0;
  Count := 0;
  Jitter := 0;
  if (Length(P) = 0) or (Lambda <= 0) then
      Exit;
  Lam := Lambda;
  { start from the densest phase bin, then refine with a windowed circular mean.

    Both halves are needed.  A plain circular mean over everything is the maximum
    likelihood phase of one cluster, and that is what fails when two periods are
    present: their clusters cancel and the phase lands between them.  A plain
    densest bin is what fails when the tolerance is a large fraction of the
    period, because the bin centre is then half a tolerance off.  Densest bin
    first, circular mean inside two tolerances second, and the bin width follows
    the tolerance instead of being fixed at seventy two parts of the period. }
  Bins := Max(16, Min(240, Round(Lam / (Tol * 0.5))));
  SetLength(Acc, Bins);
  for B := 0 to Bins - 1 do
      Acc[B] := 0;
  for I := 0 to High(P) do
    begin
      D := P[I] - Floor(P[I] / Lam) * Lam;
      if D >= Lam then
          D := Lam - 1E-12;
      Inc(Acc[Trunc(D / Lam * Bins)]);
    end;
  Best := 0;
  BestScore := -1;
  for B := 0 to Bins - 1 do
    begin
      Smooth := Acc[B] + Acc[(B + 1) mod Bins] + Acc[(B + Bins - 1) mod Bins];
      if Smooth > BestScore then
        begin
          BestScore := Smooth;
          Best := B;
        end;
    end;
  Phase := (Best + 0.5) / Bins * Lam;
  for Pass := 1 to 3 do
    begin
      C := 0;
      S := 0;
      for I := 0 to High(P) do
        begin
          D := P[I] - Floor(P[I] / Lam) * Lam;
          if D >= Lam then
              D := Lam - 1E-12;
          A := D - Phase;
          while A > Lam / 2 do
              A := A - Lam;
          while A < -Lam / 2 do
              A := A + Lam;
          if Abs(A) <= Tol * 2 then
            begin
              { cosine taper: marks at the edge of the window are half marks, so
                they cannot drag the phase the way a flat window lets them }
              W := 0.5 + 0.5 * Cos(Pi * A / (Tol * 2));
              C := C + W * Cos(2 * Pi * D / Lam);
              S := S + W * Sin(2 * Pi * D / Lam);
            end;
        end;
      if (Abs(C) + Abs(S)) < 1E-9 then
          Break;
      A := ArcTan2(S, C) / (2 * Pi);
      while A < 0 do
          A := A + 1;
      while A >= 1 do
          A := A - 1;
      Phase := A * Lam;
    end;
  Count := 0;
  S := 0;
  for I := 0 to High(P) do
    begin
      D := PeriodicToothDist(P[I], Lam, Phase);
      if Abs(D) <= Tol then
        begin
          Inc(Count);
          S := S + Sqr(D);
        end;
    end;
  if Count > 1 then
      Jitter := Sqrt(S / Count) * 1000;
end;

procedure PeriodicRefineLambda(const P: TArray<Double>; var Lambda, Phase: Double;
  const Tol, MinLam, MaxLam: Double);
var
  I, Iter, K, N: Integer;
  D, Sk, Skk, Sx, Skx, Det, A, B, Lam: Double;
begin
  Lam := Lambda;
  for Iter := 1 to 5 do
    begin
      Sk := 0;
      Skk := 0;
      Sx := 0;
      Skx := 0;
      N := 0;
      for I := 0 to High(P) do
        begin
          D := PeriodicToothDist(P[I], Lam, Phase);
          if Abs(D) > Tol then
              Continue;
          K := Round((P[I] - Phase - D) / Lam);
          Sk := Sk + K;
          Skk := Skk + Sqr(K);
          Sx := Sx + P[I];
          Skx := Skx + K * P[I];
          Inc(N);
        end;
      if N < 4 then
          Exit;
      Det := Skk * N - Sk * Sk;
      if Abs(Det) < 1E-9 then
          Exit;
      A := (Skx * N - Sk * Sx) / Det;
      B := (Skk * Sx - Sk * Skx) / Det;
      if (A < MinLam * 0.7) or (A > MaxLam * 1.3) then
          Exit;
      Lam := A;
      Phase := B;
      while Phase < 0 do
          Phase := Phase + Lam;
      while Phase >= Lam do
          Phase := Phase - Lam;
    end;
  Lambda := Lam;
end;

function PeriodicFromPairs(const P: TArray<Double>;
  const Lam0, Tol: Double): Double;
var
  I, J, K, Iter, Used: Integer;
  D, Sk, Skd, Lam, R, Gate: Double;
begin
  Lam := Lam0;
  Used := 0;
  for Iter := 1 to 3 do
    begin
      Gate := Max(0.03 * Lam, Tol * 1.5);
      Sk := 0;
      Skd := 0;
      Used := 0;
      for I := 0 to High(P) - 1 do
        for J := I + 1 to Min(High(P), I + 8) do
          begin
            D := P[J] - P[I];
            { the cut has to sit at a half multiple, not at four periods: breaking
              at 4 lambda dropped every fourth-order pair whose jitter was
              positive and kept every one that was negative, and a one sided cut
              like that pulled the period down by a tenth of a percent, which is
              half a millimetre of diameter }
            if D > 4.5 * Lam then
                Break;
            K := Round(D / Lam);
            if (K < 1) or (K > 4) then
                Continue;
            R := D - K * Lam;
            if Abs(R) > Gate then
                Continue;
            { a plain trimmed average, not a Gaussian weight.  A redescending
              weight looks better on paper and was measurably biased here: the
              weight depends on the residual, the residual depends on the period
              error, and the fixed point of that map sits about a tenth of a
              percent low - enough to walk the phase twelve cycles over a long
              span.  The gate is already an outlier rule. }
            Sk := Sk + K * K;
            Skd := Skd + K * D;
            Inc(Used);
          end;
      if (Used >= 6) and (Sk > 0.5) then
          Lam := Skd / Sk
      else
          Break;
    end;
  if Used >= 6 then
      Result := Lam
  else
      Result := Lam0;
end;

function PeriodicGapTenth(const P: TArray<Double>): Double;
var
  I, N: Integer;
  G: TArray<Double>;
begin
  Result := 0;
  N := Length(P) - 1;
  if N < 4 then
      Exit;
  SetLength(G, N);
  for I := 0 to N - 1 do
      G[I] := P[I + 1] - P[I];
  PeriodicSort(G);
  Result := G[Max(0, Round(N * 0.10))];
end;

function PeriodicPromote(const P: TArray<Double>; var Lam, Ph: Double;
  const Tol: Double; const MinMarks, MaxMul: Integer; const MaxLam: Double;
  out Mult, Residue: Integer): Boolean;
var
  I, K, NL, CntAll, BestN, BestM, BestR, M, Rr: Integer;
  Res: array[0..15] of Integer;
  Win, R: Double;
  Top: Integer;
begin
  Mult := 1;
  Residue := 0;
  Result := False;
  { The comb cannot tell a period from its m-th part: a mark every 823 mm and a
    mark every 823/3 mm that only ever occupies one third of the teeth leave the
    same positions, because every mark of the first sits on a tooth the second
    also has.  What separates them is the tooth index: if every member of this
    comb landed on the same residue class modulo m, no mark ever occupied the
    other m-1 classes and the period is m times longer.  The residue is not
    necessarily zero - the phase a fit reports is an arbitrary tooth - so the test
    is "one class holds nearly all members", not "class zero does". }
  NL := Length(P);
  { membership is the jitter, not the tolerance: a mark that is only inside the
    tolerance is as likely to belong to another period as to this one }
  Win := Min(Tol, 0.005);
  if Win < 0.001 then
      Win := 0.001;
  Top := MaxMul;
  if Top > 16 then
      Top := 16;
  if Top < 2 then
      Exit;
  BestM := 1;
  BestR := 0;
  for M := 2 to Top do
    begin
      FillChar(Res, SizeOf(Res), 0);
      CntAll := 0;
      for I := 0 to NL - 1 do
        begin
          K := Round((P[I] - Ph) / Lam);
          R := P[I] - (Ph + K * Lam);
          if Abs(R) <= Win then
            begin
              Inc(CntAll);
              Inc(Res[Abs(K) mod M]);
            end;
        end;
      BestN := 0;
      BestR := 0;
      for Rr := 0 to M - 1 do
          if Res[Rr] > BestN then
            begin
              BestN := Res[Rr];
              BestR := Rr;
            end;
      if (CntAll >= MinMarks) and (BestN * 100 >= CntAll * 85) then
        begin
          BestM := M;
          BestR := BestR;
        end;
    end;
  while (BestM > 1) and (Lam * BestM > MaxLam) do
    begin
      Dec(BestM);
      BestR := 0;
    end;
  if BestM <= 1 then
      Exit;
  { the surviving marks sit on one residue class of the coarse grid; the fine
    period is m times longer and its phase moves by that residue }
  Ph := Ph + BestR * Lam;
  Lam := Lam * BestM;
  Mult := BestM;
  Residue := BestR;
  Result := True;
end;

end.
