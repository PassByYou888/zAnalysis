{ ****************************************************************************** }
{ * The StoGO global optimization family (GD_STOGO / GD_STOGO_RAND)            * }
{ *                                                                            * }
{ * Port of NLopt 2.8.0 algs/stogo, Steinn Gudmundsson's "StoGO" global        * }
{ * search built around a trust-region BFGS local search:                       * }
{ *   stogo.cc   - the C front end used by optimize.c                          * }
{ *   global.cc  - Global::Search, NewtonTest, ReduceOrSubdivide               * }
{ *   local.cc   - the local trust-region BFGS search                          * }
{ *   tools.cc   - Trial, VBox and TBox (the box with its list of trials)      * }
{ *   linalg.cc  - RVector/RMatrix helpers                                     * }
{ *                                                                            * }
{ * The C++ containers are translated into the equivalents below:              * }
{ *   std::list<Trial> SolSet      -> TTrialList (a vector plus a count)        * }
{ *   std::priority_queue<TBox>    -> TBoxHeap, a binary heap with the same     * }
{ *                                   comparator (TBox::operator< compares      * }
{ *                                   minf with the sense reversed, so the top  * }
{ *                                   of the heap is the box with the *smallest*}
{ *                                   lower bound) and libstdc++'s sift rules   * }
{ *   list<Trial> TList in a box   -> TTrialList                               * }
{ * Trial and TBox hold dynamic arrays, so every copy is made explicit:        * }
{ * TBox is moved around by value, never by reference, exactly where C++ copies*}
{ * it (queue push, queue pop, `box = Domain`).                                * }
{ *                                                                            * }
{ * Configuration: the shipped stogo_config.h defines INI2 (the trust radius   * }
{ * starts at ClosestSide(x)*0.5) and leaves LB2 and the debug switches         * }
{ * undefined, so the local search uses the INI2 scheme and LowerBound uses the * }
{ * pairwise estimate over the trials of a box.                                * }
{ *                                                                            * }
{ * Deliberate quirks reproduced faithfully:                                   * }
{ *  - Global::Search returns no result code at all: optimize.c falls through   * }
{ *    to `return NLOPT_SUCCESS` after the STOGO case, so an exhausted budget    * }
{ *    is reported as SUCCESS as long as one minimizer was found (verified      * }
{ *    against the reference DLL, which reports exactly the maxeval count with   * }
{ *    code 1).                                                                 * }
{ *  - just like C, the initial point handed in by the caller is ignored; only   * }
{ *    the final minimizer is written back, and only when one exists.           * }
{ *  - inequality constraints are accepted by optimize.c and never looked at:   * }
{ *    stogo_minimize takes no constraint argument.                            * }
{ *  - the C code would exit(1) when a local search starts outside its own box  * }
{ *    or becomes unstable; those two paths cannot be reached with a consistent * }
{ *    box, so this port returns LS_OUT / LS_UNSTABLE instead of terminating    * }
{ *    the process and says so here.                                           * }
{ ****************************************************************************** }
unit Z.Learn.NLOPT.StoGO;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}
{$POINTERMATH ON}

interface

uses
  SysUtils, Math,
  Z.Core,
  Z.Learn.Type_LIB,
  Z.Learn.NLOPT.Types,
  Z.Learn.NLOPT;

{ Entry point registered for nlopt_GD_STOGO (8) and nlopt_GD_STOGO_RAND (9).
  The randomized variant is selected inside, from the option's algorithm
  number, exactly as optimize.c passes `algorithm == NLOPT_GD_STOGO ? 0 :
  (int) POP(2*n)` to stogo_minimize. }
function NLOpt_Stogo_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;

implementation

const
  { local.h }
  DELTA_COEF = 1.0 / 2.0;          { initial trust-region factor (INI2) }
  LOCAL_EPS = 1.0E-4;              { gradient stop criterion }
  MAX_OUTSIDE_STEPS = 1;           { steps allowed outside the box }
  MAX_ITER = 50;                   { iterations = MAX_ITER * n }
  { Results of the local search, in the order of local.h's anonymous enum. }
  LS_UNSTABLE = 0;
  LS_MAXITER = 1;
  LS_OLD = 2;
  LS_NEW = 3;
  LS_OUT = 4;
  LS_MAXEVALTIME = 5;

  STOGO_DBL_MAX = 1.7976931348623157E308;
  STOGO_DBL_MIN = 2.2250738585072014E-308;

  { Temporary diagnostics switch, to be reset to False before the unit is
    registered in the library. }
  DBG_STOGO = False;

type
  { One RVector, 0-based like the C++ class it replaces. }
  TVec = array of Double;

  { Trial from tools.h: a point and its objective value. }
  TTrial = record
    X: TVec;
    ObjVal: Double;
  end;

  { std::list<Trial>: only append, inspect the back and drop the back are
    needed, plus one "remove if objval > bound" sweep, so a vector with a
    count is enough.  Order is preserved, as list order is visible through
    SolSet.front() / SolSet.back(). }
  TTrialList = record
    Items: array of TTrial;
    Count: Integer;
  end;

  { TBox from tools.h: the box, the smallest objective found in it, and the
    trials that are still stationary inside it. }
  TStogoBox = record
    LB, UB: TVec;
    Minf: Double;
    Trials: TTrialList;
  end;

  { std::priority_queue<TBox> with TBox::operator< meaning "the other box has
    the smaller minf", so top() is the box with the smallest minf.  Ties are
    resolved the way the libstdc++ heap resolves them: push sifts a value up
    while its parent compares less, pop sifts the larger child down and prefers
    the right child when the two children compare equal. }
  TBoxHeap = record
    Items: array of TStogoBox;
    Count: Integer;
  end;

  TStogoState = record
    Opt: TNloptOpt;
    Dim: Integer;
    Domain: TStogoBox;
    SolSet: TTrialList;           { stationary points, a std::list in C++ }
    CandSet: TBoxHeap;            { boxes still to explore }
    Garbage: TBoxHeap;            { boxes whose trials must be re-split }
    FBound: Double;               { best lower bound on the minimum so far }
    MacEpsilon: Double;           { eps() from linalg.cc }
    EpsCl: Double;                { clustering radius of a stationary point }
    Mu: Double;                   { tolerance when a candidate is accepted }
    RShift: Double;               { offset of the regular sample points }
    DetPnts: Integer;             { number of regular sample points per box }
    RndPnts: Integer;             { number of random sample points per box }
    MaxGrad: Double;              { largest gradient norm seen so far }
  end;

{ --- vector helpers (linalg.cc, 0-based) --------------------------------- }

function Zeros(const n: Integer): TVec;
begin
  SetLength(Result, n);
  if n > 0 then
    FillChar(Result[0], n * SizeOf(Double), 0);
end;

function Norm2(const v: TVec): Double;
var
  i, n: Integer;
  sum: Double;
begin
  n := Length(v);
  sum := 0;
  for i := 0 to n - 1 do
    sum := sum + v[i] * v[i];
  Result := Sqrt(sum);
end;

function NormInf(const v: TVec): Double;
var
  i, n: Integer;
  tmp: Double;
begin
  n := Length(v);
  tmp := STOGO_DBL_MIN;
  for i := 0 to n - 1 do
    if Abs(v[i]) > tmp then
      tmp := Abs(v[i]);
  Result := tmp;
end;

function DotV(const a, b: TVec): Double;
var
  i, n: Integer;
  sum: Double;
begin
  n := Length(a);
  sum := 0;
  for i := 0 to n - 1 do
    sum := sum + a[i] * b[i];
  Result := sum;
end;

procedure ScalV(const alpha: Double; var v: TVec);
var
  i, n: Integer;
begin
  n := Length(v);
  for i := 0 to n - 1 do
    v[i] := alpha * v[i];
end;

{ y <- alpha*x + y, the axpy of linalg.cc. }
procedure AxpyV(const alpha: Double; const x: TVec; var y: TVec);
var
  i, n: Integer;
begin
  n := Length(x);
  for i := 0 to n - 1 do
    y[i] := alpha * x[i] + y[i];
end;

{ y = alpha*A*x + beta*y for a row-major n-by-n matrix; the C code accumulates
  A*x*alpha in that order, which is kept here. }
procedure GemvN(const alpha: Double; const A, x: TVec; const beta: Double;
  var y: TVec);
var
  i, j, n: Integer;
  sum: Double;
begin
  n := Length(x);
  for i := 0 to n - 1 do
    begin
      sum := 0;
      for j := 0 to n - 1 do
        sum := sum + A[i * n + j] * x[j] * alpha;
      y[i] := y[i] * beta + sum;
    end;
end;

{ y = alpha*A^T*x + beta*y. }
procedure GemvT(const alpha: Double; const A, x: TVec; const beta: Double;
  var y: TVec);
var
  i, j, n: Integer;
  sum: Double;
begin
  n := Length(x);
  for i := 0 to n - 1 do
    begin
      sum := 0;
      for j := 0 to n - 1 do
        sum := sum + A[j * n + i] * x[j] * alpha;
      y[i] := y[i] * beta + sum;
    end;
end;

{ A <- alpha*x*y' + A, the rank-one update of linalg.cc. }
procedure Ger(const alpha: Double; const x, y: TVec; var A: TVec);
var
  i, j, n: Integer;
begin
  n := Length(x);
  for i := 0 to n - 1 do
    for j := 0 to n - 1 do
      A[i * n + j] := alpha * x[i] * y[j] + A[i * n + j];
end;

{ eps() of linalg.cc: halve until 1 + x is no longer different from 1, and
  return the last value that was still distinguishable, i.e. 2^-52. }
function MachineEpsilon: Double;
var
  current, last_, one_plus: Double;
begin
  current := 1.0;
  repeat
    last_ := current;
    current := current / 2.0;
    one_plus := 1.0 + current;
  until one_plus <= 1.0;
  Result := last_;
end;

{ --- trials and trial lists ---------------------------------------------- }

procedure TrialListAdd(var L: TTrialList; const T: TTrial);
begin
  if L.Count >= Length(L.Items) then
    SetLength(L.Items, L.Count + 8);
  L.Items[L.Count].X := Copy(T.X);
  L.Items[L.Count].ObjVal := T.ObjVal;
  Inc(L.Count);
end;

{ RemoveTrial / pop_back: hand out the back trial and drop it. }
procedure TrialListPopBack(var L: TTrialList; var T: TTrial);
begin
  Dec(L.Count);
  T.X := Copy(L.Items[L.Count].X);
  T.ObjVal := L.Items[L.Count].ObjVal;
  if L.Count = 0 then
    SetLength(L.Items, 0);
end;

procedure TrialListClear(var L: TTrialList);
begin
  SetLength(L.Items, 0);
  L.Count := 0;
end;

{ Global::Search's SolSet.erase(remove_if(objval > fbound+mu)): the surviving
  trials keep their relative order. }
procedure TrialListRemoveGreater(var L: TTrialList; const bound: Double);
var
  i, kept: Integer;
begin
  kept := 0;
  for i := 0 to L.Count - 1 do
    if not (L.Items[i].ObjVal > bound) then
      begin
        if kept <> i then
          begin
            L.Items[kept].X := L.Items[i].X;
            L.Items[kept].ObjVal := L.Items[i].ObjVal;
          end;
        Inc(kept);
      end;
  L.Count := kept;
  if kept = 0 then
    SetLength(L.Items, 0)
  else
    SetLength(L.Items, kept);
end;

{ --- boxes (tools.cc) ----------------------------------------------------- }

function NewBox(const n: Integer): TStogoBox;
begin
  Result.LB := Zeros(n);
  Result.UB := Zeros(n);
  Result.Minf := STOGO_DBL_MAX;
  Result.Trials.Count := 0;
  SetLength(Result.Trials.Items, 0);
end;

function CopyBox(const b: TStogoBox): TStogoBox;
var
  i: Integer;
begin
  Result.LB := Copy(b.LB);
  Result.UB := Copy(b.UB);
  Result.Minf := b.Minf;
  Result.Trials.Count := b.Trials.Count;
  SetLength(Result.Trials.Items, b.Trials.Count);
  for i := 0 to b.Trials.Count - 1 do
    begin
      Result.Trials.Items[i].X := Copy(b.Trials.Items[i].X);
      Result.Trials.Items[i].ObjVal := b.Trials.Items[i].ObjVal;
    end;
end;

{ TBox::ClearBox: drop every trial and reset the lower bound to DBL_MAX. }
procedure BoxClear(var b: TStogoBox);
begin
  TrialListClear(b.Trials);
  b.Minf := STOGO_DBL_MAX;
end;

procedure BoxAddTrial(var b: TStogoBox; const T: TTrial);
begin
  TrialListAdd(b.Trials, T);
  if T.ObjVal < b.Minf then
    b.Minf := T.ObjVal;
end;

function BoxInsideBox(const b: TStogoBox; const x: TVec): Boolean;
var
  i, n: Integer;
begin
  n := Length(b.LB);
  for i := 0 to n - 1 do
    if (x[i] < b.LB[i]) or (x[i] > b.UB[i]) then
      Exit(False);
  Result := True;
end;

{ TBox::OutsideBox: 0 inside both, 1 inside the domain but outside the box,
  2 outside both. }
function BoxOutsideBox(const b, domain: TStogoBox; const x: TVec): Integer;
var
  i, n, ins_box, ins_dom: Integer;
begin
  n := Length(b.LB);
  ins_box := 1;
  ins_dom := 1;
  for i := 0 to n - 1 do
    begin
      if (x[i] < b.LB[i]) or (x[i] > b.UB[i]) then
        ins_box := 0;
      if (x[i] < domain.LB[i]) or (x[i] > domain.UB[i]) then
        begin
          ins_dom := 0;
          Break;
        end;
    end;
  if (ins_box = 1) and (ins_dom = 1) then
    Result := 0
  else if (ins_box = 0) and (ins_dom = 1) then
    Result := 1
  else
    Result := 2;
end;

function BoxShortestSide(const b: TStogoBox; var idx: Integer): Double;
var
  i, n: Integer;
  tmp: Double;
begin
  n := Length(b.LB);
  idx := 0;
  tmp := b.UB[0] - b.LB[0];
  for i := 1 to n - 1 do
    if (b.UB[i] - b.LB[i]) < tmp then
      begin
        tmp := b.UB[i] - b.LB[i];
        idx := i;
      end;
  Result := tmp;
end;

function BoxLongestSide(const b: TStogoBox; var idx: Integer): Double;
var
  i, n: Integer;
  tmp: Double;
begin
  n := Length(b.LB);
  idx := 0;
  tmp := b.UB[0] - b.LB[0];
  for i := 1 to n - 1 do
    if (b.UB[i] - b.LB[i]) > tmp then
      begin
        tmp := b.UB[i] - b.LB[i];
        idx := i;
      end;
  Result := tmp;
end;

function BoxClosestSide(const b: TStogoBox; const x: TVec): Double;
var
  i, n: Integer;
  dist, tmp: Double;
begin
  n := Length(b.LB);
  dist := STOGO_DBL_MAX;
  for i := 0 to n - 1 do
    begin
      tmp := x[i] - b.LB[i];
      if (b.UB[i] - x[i]) < tmp then
        tmp := b.UB[i] - x[i];
      if tmp < dist then
        dist := tmp;
    end;
  Result := dist;
end;

function BoxFarthestSide(const b: TStogoBox; const x: TVec): Double;
var
  i, n: Integer;
  dist, tmp: Double;
begin
  n := Length(b.LB);
  dist := STOGO_DBL_MIN;
  for i := 0 to n - 1 do
    begin
      tmp := x[i] - b.LB[i];
      if (b.UB[i] - x[i]) > tmp then
        tmp := b.UB[i] - x[i];
      if tmp > dist then
        dist := tmp;
    end;
  Result := dist;
end;

{ TBox::CloseToMin: TRUE when x is within eps_cl of a trial already known
  inside the box; then x and objval are replaced by that trial's data. }
function BoxCloseToMin(const b: TStogoBox; var x: TVec; var objval: Double;
  const eps_cl: Double): Boolean;
var
  k: Integer;
  y: TVec;
begin
  Result := False;
  for k := 0 to b.Trials.Count - 1 do
    begin
      y := Copy(x);
      AxpyV(-1.0, b.Trials.Items[k].X, y);
      if Norm2(y) <= eps_cl then
        begin
          x := Copy(b.Trials.Items[k].X);
          objval := b.Trials.Items[k].ObjVal;
          Exit(True);
        end;
    end;
end;

{ TBox::LowerBound with LB2 undefined: the pairwise estimate
  0.5*(f1+f2-maxgrad*norm2(x1-x2)) over every pair of trials in the box. }
function BoxLowerBound(const b: TStogoBox; const maxgrad: Double): Double;
var
  i, j: Integer;
  x1: TVec;
  f1, f2, est: Double;
begin
  Result := b.Minf;
  for i := 0 to b.Trials.Count - 1 do
    for j := i + 1 to b.Trials.Count - 1 do
      begin
        x1 := Copy(b.Trials.Items[i].X);
        f1 := b.Trials.Items[i].ObjVal;
        f2 := b.Trials.Items[j].ObjVal;
        AxpyV(-1.0, b.Trials.Items[j].X, x1);
        est := 0.5 * (f1 + f2 - maxgrad * Norm2(x1));
        if est < Result then
          Result := est;
      end;
end;

{ TBox::split: bisect when the box holds at most one trial, otherwise cut at
  the centre of the trials along the direction with the largest deviation, and
  then hand every trial to the half it falls into. }
procedure BoxSplit(const b: TStogoBox; var B1, B2: TStogoBox);
var
  i, k, ns, n: Integer;
  w, m, tmp, fm1, fm2: Double;
  center, xv, dispers: TVec;
  t: Integer;
begin
  n := Length(b.LB);
  B1.LB := Copy(b.LB);
  B1.UB := Copy(b.UB);
  B2.LB := Copy(b.LB);
  B2.UB := Copy(b.UB);
  w := BoxLongestSide(b, i);
  ns := b.Trials.Count;
  if ns <= 1 then
    begin
      { Bisection along the longest side. }
      w := b.UB[i] - b.LB[i];
      m := b.LB[i] + w / 2;
      B1.UB[i] := m;
      B2.LB[i] := m;
    end
  else
    begin
      { Centre of the stationary points and their relative deviations. }
      center := Zeros(n);
      dispers := Zeros(n);
      for t := 0 to b.Trials.Count - 1 do
        AxpyV(1.0, b.Trials.Items[t].X, center);
      ScalV(1.0 / ns, center);
      for t := 0 to b.Trials.Count - 1 do
        begin
          xv := Copy(b.Trials.Items[t].X);
          for k := 0 to n - 1 do
            dispers[k] := dispers[k] + Sqr(center[k] - xv[k]);
        end;
      ScalV(1.0 / ns, dispers);
      tmp := dispers[0];
      i := 0;
      for k := 1 to n - 1 do
        if dispers[k] > tmp then
          begin
            tmp := dispers[k];
            i := k;
          end;
      B1.UB[i] := center[i];
      B2.LB[i] := center[i];
    end;
  { Distribute the trials and recompute both minima from scratch. }
  fm1 := STOGO_DBL_MAX;
  fm2 := STOGO_DBL_MAX;
  for t := 0 to b.Trials.Count - 1 do
    if BoxInsideBox(B1, b.Trials.Items[t].X) then
      begin
        if b.Trials.Items[t].ObjVal < fm1 then
          fm1 := b.Trials.Items[t].ObjVal;
        TrialListAdd(B1.Trials, b.Trials.Items[t]);
      end
    else
      begin
        TrialListAdd(B2.Trials, b.Trials.Items[t]);
        if b.Trials.Items[t].ObjVal < fm2 then
          fm2 := b.Trials.Items[t].ObjVal;
      end;
  B1.Minf := fm1;
  B2.Minf := fm2;
end;

{ --- the priority queue over boxes --------------------------------------- }

{ TBox::operator< : a box compares less when its minf is larger. }
function BoxLess(const a, b: TStogoBox): Boolean;
begin
  Result := a.Minf > b.Minf;
end;

procedure HeapSwap(var a, b: TStogoBox);
var
  t: TStogoBox;
begin
  t := a;
  a := b;
  b := t;
end;

procedure HeapPush(var H: TBoxHeap; const b: TStogoBox);
var
  i, parent: Integer;
begin
  if H.Count >= Length(H.Items) then
    SetLength(H.Items, H.Count + 8);
  H.Items[H.Count] := CopyBox(b);
  i := H.Count;
  Inc(H.Count);
  while i > 0 do
    begin
      parent := (i - 1) div 2;
      if not BoxLess(H.Items[parent], H.Items[i]) then
        Break;
      HeapSwap(H.Items[i], H.Items[parent]);
      i := parent;
    end;
end;

{ pop(): the top goes to the caller, the last element is sifted down from the
  root, preferring the right child when the two children compare equal. }
procedure HeapPop(var H: TBoxHeap; var b: TStogoBox);
var
  i, child, n: Integer;
begin
  b := H.Items[0];
  Dec(H.Count);
  n := H.Count;
  if n = 0 then
    begin
      SetLength(H.Items, 0);
      Exit;
    end;
  H.Items[0] := H.Items[n];
  SetLength(H.Items, n);
  i := 0;
  while True do
    begin
      child := 2 * i + 1;
      if child >= n then
        Break;
      if (child + 1 < n) and (not BoxLess(H.Items[child + 1], H.Items[child])) then
        Inc(child);
      if BoxLess(H.Items[child], H.Items[i]) then
        begin
          HeapSwap(H.Items[i], H.Items[child]);
          i := child;
        end
      else
        Break;
    end;
end;

function HeapCount(const H: TBoxHeap): Integer;
begin
  Result := H.Count;
end;

procedure HeapClear(var H: TBoxHeap);
begin
  SetLength(H.Items, 0);
  H.Count := 0;
end;

{ --- the local search (local.cc) ----------------------------------------- }

{ Returns one of the LS_* codes.  T is the trial to converge, box the box the
  search is confined to, domain the search domain; mgr carries the largest
  gradient norm seen so far, as in the C version's `double *mgr`. }
function LocalSearch(var T: TTrial; var box: TStogoBox; const domain: TStogoBox;
  const eps_cl, mac_eps: Double; var mgr: Double; const opt: TNloptOpt): Integer;
var
  n, i, k, k_max, info, outside, good_enough, iTmp: Integer;
  x, g, g_new, h_sd, h_dl, h_n, x_new, svec, y, z, w: TVec;
  B, H: TVec;
  tmp, f, f_new, maxgrad, delta, alpha, beta, gamma: Double;
  d2, s2, nom, den, ro, nrm_sd, nrm_hn, snrm_hn, nrm_dl: Double;
begin
  n := Length(box.LB);
  x := Copy(T.X);

  { local.cc exits when the starting point is not inside the box; that cannot
    happen for a sample point produced by FillRegular/FillRandom, so the port
    reports LS_OUT instead of terminating the process (see the unit header). }
  if BoxOutsideBox(box, domain, x) <> 0 then
    Exit(LS_OUT);

  if BoxCloseToMin(box, x, tmp, eps_cl) then
    begin
      T.ObjVal := tmp;
      Exit(LS_OLD);
    end;

  k_max := MAX_ITER * n;
  g := Zeros(n);
  g_new := Zeros(n);
  B := Zeros(n * n);
  H := Zeros(n * n);
  for i := 0 to n - 1 do
    begin
      B[i * n + i] := 1;
      H[i * n + i] := 1;
    end;

  { Axis == -1 is the only mode stogo.cc uses, so the "AV" branches of local.cc
    are not ported. }
  f := opt.Eval(@x[0], @g[0]);
  if opt.Stop_Eval_Time then
    Exit(LS_MAXEVALTIME);

  { INI2 }
  delta := BoxClosestSide(box, x) * DELTA_COEF;
  if delta < mac_eps then
    delta := (1.0 / 7.0) * BoxShortestSide(box, iTmp);

  k := 0;
  good_enough := 0;
  info := LS_NEW;
  outside := 0;
  maxgrad := mgr;
  if DBG_STOGO and (Length(x) >= 2) then
    WriteLn(Format('[ls] start x=[%.10g %.10g] f=%.12g delta=%.10g',
      [x[0], x[1], f, delta]));
  while good_enough = 0 do
    begin
      Inc(k);
      if k > k_max then
        begin
          info := LS_MAXITER;
          Break;
        end;
      if NormInf(g) > maxgrad then
        maxgrad := NormInf(g);

      { Steepest descent direction. }
      h_sd := Copy(g);
      ScalV(-1.0, h_sd);
      nrm_sd := Norm2(h_sd);
      if nrm_sd < LOCAL_EPS then
        begin
          good_enough := 1;
          Break;
        end;

      { Newton step. }
      h_n := Zeros(n);
      GemvN(-1.0, H, g, 0.0, h_n);
      nrm_hn := Norm2(h_n);
      if nrm_hn < delta then
        h_dl := Copy(h_n)
      else
        begin
          z := Zeros(n);
          GemvN(1.0, B, g, 0.0, z);
          tmp := DotV(g, z);
          if tmp = 0 then
            begin
              info := LS_UNSTABLE;
              Break;
            end;
          alpha := (nrm_sd * nrm_sd) / tmp;
          ScalV(alpha, h_sd);
          nrm_sd := Abs(alpha) * nrm_sd;
          if nrm_sd >= delta then
            begin
              gamma := delta / nrm_sd;
              h_dl := Copy(h_sd);
              ScalV(gamma, h_dl);
            end
          else
            begin
              d2 := delta * delta;
              svec := Copy(h_sd);
              s2 := nrm_sd * nrm_sd;
              nom := d2 - s2;
              snrm_hn := nrm_hn * nrm_hn;
              tmp := DotV(h_n, svec);
              den := tmp - s2 + Sqrt((tmp - d2) * (tmp - d2) +
                (snrm_hn - d2) * (d2 - s2));
              if den = 0 then
                begin
                  info := LS_UNSTABLE;
                  Break;
                end;
              beta := nom / den;
              h_dl := Copy(h_n);
              ScalV(beta, h_dl);
              AxpyV(1 - beta, h_sd, h_dl);
            end;
        end;
      nrm_dl := Norm2(h_dl);

      x_new := Copy(x);
      AxpyV(1.0, h_dl, x_new);

      iTmp := BoxOutsideBox(box, domain, x_new);
      if iTmp = 1 then
        begin
          Inc(outside);
          if outside > MAX_OUTSIDE_STEPS then
            Break;
        end
      else if iTmp = 2 then
        begin
          info := LS_OUT;
          Break;
        end
      else
        outside := 0;

      f_new := opt.Eval(@x_new[0], @g_new[0]);
      if opt.Stop_Eval_Time then
        Exit(LS_MAXEVALTIME);

      z := Zeros(n);
      GemvN(0.5, B, h_dl, 0.0, z);
      ro := (f_new - f) / (DotV(g, h_dl) + DotV(h_dl, z));
      if DBG_STOGO and (Length(x) >= 2) then
        WriteLn(Format('[ls] k=%2d ro=%9.3g delta=%9.3g f=%.12g x=[%.10g %.10g]',
          [k, ro, delta, f_new, x_new[0], x_new[1]]));
      if ro > 0.75 then
        delta := delta * 2;
      if ro < 0.25 then
        delta := delta / 3;
      if ro > 0 then
        begin
          y := Copy(g_new);
          AxpyV(-1.0, g, y);
          alpha := DotV(y, h_dl);
          if alpha <= Sqrt(mac_eps) * nrm_dl * Norm2(y) then
            begin
              { Curvature condition violated: the update is skipped, exactly as
                in C (which only prints a debug line). }
            end
          else
            begin
              z := Zeros(n);
              GemvN(1.0, B, h_dl, 0.0, z);
              beta := -1 / DotV(h_dl, z);
              Ger(1 / alpha, y, y, B);
              Ger(beta, z, z, B);

              z := Zeros(n);
              GemvN(1.0, H, y, 0.0, z);
              w := Zeros(n);
              GemvT(1.0, H, y, 0.0, w);
              beta := DotV(y, z);
              beta := (1 + beta / alpha) / alpha;
              Ger(beta, h_dl, h_dl, H);
              Ger(-1 / alpha, z, h_dl, H);
              Ger(-1 / alpha, h_dl, w, H);
            end;

          if nrm_dl < Norm2(x) * LOCAL_EPS then
            good_enough := 1;

          if BoxCloseToMin(box, x_new, f_new, eps_cl) then
            begin
              info := LS_OLD;
              good_enough := 1;
            end;

          x := Copy(x_new);
          g := Copy(g_new);
          f := f_new;
        end;
    end;

  if BoxOutsideBox(box, domain, x) <> 0 then
    begin
      info := LS_OUT;
      f := STOGO_DBL_MAX;
    end;

  { local.cc prints and exit(1)s on an unstable search; the port returns the
    code so that a caller can see it (see the unit header). }
  mgr := maxgrad;
  T.X := Copy(x);
  T.ObjVal := f;
  if outside > 0 then
    Result := LS_OUT
  else
    Result := info;
  if DBG_STOGO and (Length(x) >= 2) then
    WriteLn(Format('[ls] end info=%d f=%.12g x=[%.10g %.10g] k=%d',
      [Result, f, x[0], x[1], k]));
end;

{ --- the global search (global.cc) --------------------------------------- }

{ Global::FillRegular: 2n points at distance rshift*width from the centre, then
  the centre itself last, so that it is the first one popped. }
procedure FillRegular(const S: TStogoState; var SampleBox: TStogoBox;
  const box: TStogoBox);
var
  i, flag, dir, n: Integer;
  w: Double;
  m, x: TVec;
  tmpTrial: TTrial;
begin
  if S.DetPnts <= 0 then
    Exit;
  n := S.Dim;
  m := Zeros(n);
  for i := 0 to n - 1 do
    m[i] := Abs(box.UB[i] - box.LB[i]) / 2 + box.LB[i];
  tmpTrial.ObjVal := STOGO_DBL_MAX;
  tmpTrial.X := Copy(m);
  i := 1;
  flag := 1;
  dir := 0;
  x := Copy(m);
  while i < S.DetPnts do
    begin
      w := box.UB[dir] - box.LB[dir];
      x[dir] := m[dir] + flag * S.RShift * w;
      tmpTrial.X := Copy(x);
      BoxAddTrial(SampleBox, tmpTrial);
      flag := -flag;
      if (flag = 1) and (dir < n) then
        begin
          x[dir] := m[dir];
          Inc(dir);
        end;
      Inc(i);
    end;
  tmpTrial.X := Copy(m);
  BoxAddTrial(SampleBox, tmpTrial);
end;

{ Global::FillRandom: rnd_pnts points drawn uniformly from the box. }
procedure FillRandom(const S: TStogoState; var SampleBox: TStogoBox;
  const box: TStogoBox);
var
  i, dir: Integer;
  tmpTrial: TTrial;
begin
  tmpTrial.ObjVal := STOGO_DBL_MAX;
  SetLength(tmpTrial.X, S.Dim);
  for i := 1 to S.RndPnts do
    begin
      for dir := 0 to S.Dim - 1 do
        tmpTrial.X[dir] := NLOPT_URand(box.LB[dir], box.UB[dir]);
      BoxAddTrial(SampleBox, tmpTrial);
    end;
end;

{ Global::NewtonTest }
function NewtonTest(var S: TStogoState; var box: TStogoBox;
  var noutside: Integer): Double;
var
  nout: Integer;
  tmpTrial: TTrial;
  SampleBox: TStogoBox;
  info: Integer;
begin
  nout := 0;
  SampleBox := NewBox(S.Dim);
  FillRandom(S, SampleBox, box);
  FillRegular(S, SampleBox, box);
  while SampleBox.Trials.Count > 0 do
    begin
      TrialListPopBack(SampleBox.Trials, tmpTrial);
      info := LocalSearch(tmpTrial, box, S.Domain, S.EpsCl, S.MacEpsilon,
        S.MaxGrad, S.Opt);
      if info = LS_OUT then
        Inc(nout)
      else if info = LS_NEW then
        begin
          BoxAddTrial(box, tmpTrial);
          if (tmpTrial.ObjVal <= S.FBound + S.Mu) and
             (tmpTrial.ObjVal <= box.Minf + S.Mu) then
            begin
              TrialListAdd(S.SolSet, tmpTrial);
              if tmpTrial.ObjVal < S.Opt.Minf_Max then
                Break;
            end;
        end;
      if S.Opt.Stop_Eval_Time or (info = LS_MAXEVALTIME) then
        Break;
    end;
  noutside := nout;
  Result := S.MaxGrad;
end;

{ Global::ReduceOrSubdivide }
procedure ReduceOrSubdivide(var S: TStogoState; var box: TStogoBox);
var
  nout, ns: Integer;
  maxgrad: Double;
  B1, B2: TStogoBox;
begin
  maxgrad := NewtonTest(S, box, nout);
  ns := box.Trials.Count;
  if ns = 0 then
    HeapPush(S.Garbage, box)
  else if (ns = 1) and (nout = 0) then
    HeapPush(S.Garbage, box)
  else if (ns > 1) and (BoxLowerBound(box, maxgrad) > S.FBound) then
    HeapPush(S.Garbage, box)
  else
    begin
      B1 := NewBox(S.Dim);
      B2 := NewBox(S.Dim);
      BoxClear(B1);
      BoxClear(B2);
      BoxSplit(box, B1, B2);
      HeapPush(S.CandSet, B1);
      HeapPush(S.CandSet, B2);
    end;
  if box.Minf < S.FBound then
    S.FBound := box.Minf;
end;

{ Global::Search }
procedure StogoSearch(var S: TStogoState);
var
  box, B1, B2: TStogoBox;
  done: Boolean;
begin
  S.MacEpsilon := MachineEpsilon;
  if S.DetPnts > 2 * S.Dim + 1 then
    S.DetPnts := 2 * S.Dim + 1;
  HeapClear(S.Garbage);
  HeapClear(S.CandSet);
  box := CopyBox(S.Domain);
  HeapPush(S.CandSet, box);
  done := False;
  while not done do
    begin
      while HeapCount(S.CandSet) > 0 do
        begin
          HeapPop(S.CandSet, box);
          ReduceOrSubdivide(S, box);
          if (S.SolSet.Count > 0) and (S.SolSet.Items[0].ObjVal < S.Opt.Minf_Max) then
            begin
              done := True;
              Break;
            end;
          if S.Opt.Stop_Eval_Time then
            begin
              done := True;
              Break;
            end;
        end;
      TrialListRemoveGreater(S.SolSet, S.FBound + S.Mu);
      if not S.Opt.Stop_Eval_Time then
        while HeapCount(S.Garbage) > 0 do
          begin
            HeapPop(S.Garbage, box);
            B1 := NewBox(S.Dim);
            B2 := NewBox(S.Dim);
            BoxClear(B1);
            BoxClear(B2);
            BoxSplit(box, B1, B2);
            HeapPush(S.CandSet, B1);
            HeapPush(S.CandSet, B2);
          end;
    end;
end;

{ --- the front end (stogo.cc) -------------------------------------------- }

function NLOpt_Stogo_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;
var
  n, i, nrandom: Integer;
  S: TStogoState;
begin
  n := Length(x);
  if opt.Get_Algorithm = nlopt_GD_STOGO then
    nrandom := 0
  else
    begin
      { POP(2*n): the per-option population wins over the default.  The global
        nlopt_stochastic_population is always zero in this port. }
      if opt.Population > 0 then
        nrandom := opt.Population
      else
        nrandom := 2 * n;
    end;

  S.Opt := opt;
  S.Dim := n;
  S.EpsCl := 0.1;
  S.RShift := 0.3;
  S.Mu := 1.0E-4;
  S.DetPnts := 2 * n + 1 - nrandom;
  S.RndPnts := nrandom;
  S.FBound := STOGO_DBL_MAX;
  S.MaxGrad := 0.0;
  S.MacEpsilon := 0.0;
  S.SolSet.Count := 0;
  SetLength(S.SolSet.Items, 0);
  S.CandSet.Count := 0;
  SetLength(S.CandSet.Items, 0);
  S.Garbage.Count := 0;
  SetLength(S.Garbage.Items, 0);

  S.Domain := NewBox(n);
  for i := 0 to n - 1 do
    begin
      S.Domain.LB[i] := opt.Lower_Bounds_Ptr[i];
      S.Domain.UB[i] := opt.Upper_Bounds_Ptr[i];
    end;

  StogoSearch(S);

  if S.SolSet.Count = 0 then
    Exit(NLOPT_FAILURE);

  minf := S.SolSet.Items[0].ObjVal;
  for i := 0 to n - 1 do
    x[i] := S.SolSet.Items[0].X[i];
  { optimize.c breaks out of the switch after stogo_minimize succeeded and
    returns NLOPT_SUCCESS, whatever the stopping reason was. }
  Result := NLOPT_SUCCESS;
end;

initialization
  Register_NLOPT_Algorithm(nlopt_GD_STOGO, @NLOpt_Stogo_Minimize);
  Register_NLOPT_Algorithm(nlopt_GD_STOGO_RAND, @NLOpt_Stogo_Minimize);
end.
