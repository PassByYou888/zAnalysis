{ ****************************************************************************** }
{ * The AGS global optimization algorithm (GN_AGS, number 43)                 * }
{ *                                                                            * }
{ * Port of NLopt 2.8.0 src/algs/ags, Vladislav Sovrasov's AGS: global search  * }
{ * by the "index method" in the Holder metric over an evolvent curve that     * }
{ * maps [0,1] onto the search box, with inequality constraints handled by the * }
{ * index of the first violated constraint.                                    * }
{ *   ags.cc              - the C front end called by optimize.c               * }
{ *   solver.cc           - NLPSolver: intervals, their characteristic R, the  * }
{ *                         queue of intervals to split next                  * }
{ *   evolvent.cc         - mapd/node, the map [0,1] -> box                    * }
{ *   local_optimizer.cc  - Hooke-Jeeves refinement (unreachable, see below)   * }
{ *                                                                            * }
{ * Containers: the C code keeps intervals in a std::set ordered by pl.x and    * }
{ * splits them from a std::priority_queue ordered by R, both holding raw      * }
{ * Interval*. Here all intervals live in one record vector and are referred to * }
{ * by index, so the indices captured in FNextIntervals stay valid when new     * }
{ * intervals are inserted; FOrder is the ascending-by-pl.x index list that     * }
{ * plays the role of the set, and FQueue is the max-heap of indices on R.     * }
{ *                                                                            * }
{ * Not ported, and why:                                                       * }
{ *  - the Hooke-Jeeves refinement: ags.cc sets params.refineSolution from the * }
{ *    file-scope `int ags_refine_loc = 0`, which no NLopt API can change, so   * }
{ *    the branch is dead.  Its C body also indexes trialsCounters[i] with the * }
{ *    counter of an outer loop (undefined behaviour when it does run).        * }
{ *  - `ags_verbose` and the printf-based diagnostics: also fixed to 0.        * }
{ *                                                                            * }
{ * Faithfully reproduced quirks:                                              * }
{ *  - the budget test at the end looks at GetCalculationsStatistics()[0], so  * }
{ *    with m > 0 it is the first *constraint* counter, not the objective one, * }
{ *    that decides MAXEVAL_REACHED.                                           * }
{ *  - the external stop callback is only asked while mNeedStop is still       * }
{ *    false, because C evaluates `mNeedStop || mMinDelta < eps || stop()`;     * }
{ *    a solver already stopping therefore reports SUCCESS, not MAXTIME.       * }
{ *  - with m = 0 the "Trial"s the C code leaves uninitialized are only read   * }
{ *    after MakeTrials filled idx and g, so the port starts them at the same  * }
{ *    effective values instead of relying on them earlier.                    * }
{ *  - mapd is undefined behaviour when the evolvent coordinate leaves [0,1].  * }
{ *    The port clamps the digit index into [0, nexp-1] there and says so; the * }
{ *    solver's own x-resolution check is kept as it is.                       * }
{ *                                                                            * }
{ * Deviations, stated rather than hidden:                                     * }
{ *  - an empty search domain makes the C solver assert (throw) and terminate  * }
{ *    the process, because ags.cc calls SetProblem outside its try block.     * }
{ *    The port returns NLOPT_INVALID_ARGS for it.                             * }
{ ****************************************************************************** }
unit Z.Learn.NLOPT.AGS;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}
{$POINTERMATH ON}

interface

uses
  SysUtils, Math, Variants,
  Z.Core,
  Z.Learn.Type_LIB,
  Z.Learn.NLOPT.Types,
  Z.Learn.NLOPT;

function NLOpt_AGS_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;

implementation

const
  SOLVER_MAX_DIM = 10;          { ags::solverMaxDim }
  SOLVER_MAX_CONSTRAINTS = 10;  { ags::solverMaxConstraints }

  { the file-scope settings of ags.cc and their defaults }
  AGS_EPS = 0;                  { ags_eps }
  AGS_R = 3;                    { ags_r }
  AGS_EPS_RES = 0.001;          { eps_res }
  AGS_EVOLVENT_DENSITY = 12;    { evolvent_density }
  AGS_REFINE_LOCAL = False;     { ags_refine_loc }

  DBG_AGS = False;
  ZERO_H_LEVEL = 1e-12;
  C_DBL_MAX = 1.7976931348623157E308;
  C_INT_MAX = 2147483647;

type
  { ags::Trial: a point on the evolvent (X), its image in the box (Y), the
    constraint values and the objective (G), and Idx = the index of the first
    violated constraint, or M when the point is feasible. }
  TAGS_Trial = record
    X: Double;
    Y: array[0 .. SOLVER_MAX_DIM - 1] of Double;
    G: array[0 .. SOLVER_MAX_CONSTRAINTS] of Double;
    Idx: Integer;
  end;

  { ags::Interval }
  TAGS_Interval = record
    PL, PR: TAGS_Trial;
    R: Double;
    Delta: Double;
  end;

  TAGS_Solver = record
    Opt: TNloptOpt;
    Dim: Integer;
    M: Integer;
    Eps, R, EpsR, StopVal: Double;
    ItersLimit: Integer;
    EvolventDensity: Integer;
    RefineSolution: Boolean;

    HE: array[0 .. SOLVER_MAX_CONSTRAINTS] of Double;
    ZE: array[0 .. SOLVER_MAX_CONSTRAINTS] of Double;
    CalcCounters: array[0 .. SOLVER_MAX_CONSTRAINTS] of Integer;

    NextPoints: array of TAGS_Trial;
    NextIntervals: array of Integer;
    OptimumEstimation: TAGS_Trial;

    Intervals: array of TAGS_Interval;
    IntervalCount: Integer;
    Order: array of Integer;

    Queue: array of Integer;
    QueueCount: Integer;

    IterationsCounter: Integer;
    NeedRefillQueue: Boolean;
    NeedStop: Boolean;
    MinDelta: Double;
    MaxIdx: Integer;

    LS: array[0 .. SOLVER_MAX_DIM - 1] of Double;  { half widths, centre }
    LR: array[0 .. SOLVER_MAX_DIM - 1] of Double;  { scale factors }
    ResultCode: TNloptResult;
  end;

{ --- evolvent.cc ---------------------------------------------------------- }

{ node(): iu = u[s], iv = v[s], l = l[s] for the node index s. }
procedure Evolvent_Node(const isIn, n1, nexp: Integer; var l, iq: Integer;
  var iu, iv: array of Integer);
var
  isx, n, i, j, k1, k2, iff: Integer;
begin
  isx := isIn;
  n := n1 + 1;
  if isx = 0 then
    begin
      l := n1;
      for i := 0 to n - 1 do
        begin
          iu[i] := -1;
          iv[i] := -1;
        end;
    end
  else if isx = nexp - 1 then
    begin
      l := n1;
      iu[0] := 1;
      iv[0] := 1;
      for i := 1 to n - 1 do
        begin
          iu[i] := -1;
          iv[i] := -1;
        end;
      iv[n1] := 1;
    end
  else
    begin
      iff := nexp;
      k1 := -1;
      for i := 0 to n - 1 do
        begin
          iff := iff div 2;
          if isx >= iff then
            begin
              if (isx = iff) and (isx <> 1) then
                begin
                  l := i;
                  iq := -1;
                end;
              isx := isx - iff;
              k2 := 1;
            end
          else
            begin
              k2 := -1;
              if (isx = iff - 1) and (isx <> 0) then
                begin
                  l := i;
                  iq := 1;
                end;
            end;
          j := -k1 * k2;
          iv[i] := j;
          iu[i] := j;
          k1 := k2;
        end;
      iv[l] := iv[l] * iq;
      iv[n1] := -iv[n1];
    end;
end;

{ mapd() with key = 1, the only key GetImage uses.  The C comments about
  centre/line/node mapping refer to keys 2 and 3. }
procedure Evolvent_MapD(const x: Double; const m, n: Integer;
  var y: array of Double);
var
  n1, nexp, l, iq, it, isx, i, j, k, tmp: Integer; s: string;
  iu, iv, iw: array[0 .. SOLVER_MAX_DIM] of Integer;
  d, r, p: Double;
begin
  n1 := n - 1;
  nexp := 1;
  i := 0;
  while i < n do
    begin
      nexp := nexp * 2;
      Inc(i);
    end;
  d := x;
  r := 0.5;
  it := 0;
  for i := 0 to n - 1 do
    begin
      iw[i] := 1;
      y[i] := 0.0;
    end;
  { n1, nexp, dr, mne of the C code: dr = nexp and mne = nexp**m are only
    needed by keys 2 and 3. }
  l := 0;
  k := 0;
  for j := 0 to m - 1 do
    begin
      iq := 0;
      if x = 1.0 then
        begin
          isx := nexp - 1;
          d := 0.0;
        end
      else
        begin
          d := d * nexp;
          isx := Trunc(d);
          d := d - isx;
        end;
      { C indexes the node tables out of range here when the coordinate leaves
        [0,1]; that is undefined behaviour, so the port clamps instead. }
      if isx < 0 then
        isx := 0
      else if isx > nexp - 1 then
        isx := nexp - 1;
      Evolvent_Node(isx, n1, nexp, l, iq, iu, iv);
      tmp := iu[0];
      iu[0] := iu[it];
      iu[it] := tmp;
      tmp := iv[0];
      iv[0] := iv[it];
      iv[it] := tmp;
      if l = 0 then
        l := it
      else if l = it then
        l := 0;
      if (iq > 0) or ((iq = 0) and (isx = 0)) then
        k := l
      else if iq < 0 then
        begin
          if it = n1 then
            k := 0
          else
            k := n1;
        end;
      r := r * 0.5;
      it := l;
      for i := 0 to n - 1 do
        begin
          iu[i] := iu[i] * iw[i];
          iw[i] := -iv[i] * iw[i];
          p := r * iu[i];
          p := p + y[i];
          y[i] := p;
        end;
    end;
  { k is only consumed by keys 2 and 3, which are not used. }
  if DBG_AGS then
    begin
      s := '';
      for i := 0 to n - 1 do
        s := s + Format('%.8g ', [y[i]]);
      WriteLn(Format('[ev] x=%.8g y=[%s]', [x, Trim(s)]));
    end;
end;

procedure Evolvent_GetImage(var S: TAGS_Solver; const x: Double;
  var y: array of Double);
var
  i: Integer;
begin
  if S.Dim <> 1 then
    Evolvent_MapD(x, S.EvolventDensity, S.Dim, y)
  else
    y[0] := x - 0.5;
  for i := 0 to S.Dim - 1 do
    y[i] := S.LR[i] * y[i] + S.LS[i];
end;

{ --- interval store and queue --------------------------------------------- }

function NewAGSInterval(const pl, pr: TAGS_Trial): TAGS_Interval;
begin
  Result.PL := pl;
  Result.PR := pr;
  Result.R := 0.0;
  Result.Delta := 0.0;
end;

{ Insert into FIntervals and into FOrder, keeping FOrder ascending by pl.x; the
  returned value is the position in FOrder.  A duplicate pl.x is rejected by
  the C std::set (and turned into the "Error during interval insertion"
  exception); nothing here can produce one, so a duplicate is inserted just
  before the equal element. }
function StoreInsert(var S: TAGS_Solver; const iv: TAGS_Interval;
  out rec, pos: Integer): Integer;
var
  i: Integer;
begin
  if S.IntervalCount >= Length(S.Intervals) then
    SetLength(S.Intervals, S.IntervalCount + 16);
  rec := S.IntervalCount;
  S.Intervals[rec] := iv;
  Inc(S.IntervalCount);
  SetLength(S.Order, S.IntervalCount);

  pos := 0;
  while (pos < S.IntervalCount - 1) and (S.Intervals[S.Order[pos]].PL.X < iv.PL.X) do
    Inc(pos);
  for i := S.IntervalCount - 1 downto pos + 1 do
    S.Order[i] := S.Order[i - 1];
  S.Order[pos] := rec;
  Result := rec;
end;

function OrderIndexOf(const S: TAGS_Solver; const rec: Integer): Integer;
var
  i: Integer;
begin
  for i := 0 to S.IntervalCount - 1 do
    if S.Order[i] = rec then
      Exit(i);
  Result := -1;
end;

procedure QueuePush(var S: TAGS_Solver; const rec: Integer);
var
  i, parent, t: Integer;
  needUp: Boolean;
begin
  if S.QueueCount >= Length(S.Queue) then
    SetLength(S.Queue, S.QueueCount + 16);
  S.Queue[S.QueueCount] := rec;
  i := S.QueueCount;
  Inc(S.QueueCount);
  while i > 0 do
    begin
      parent := (i - 1) div 2;
      { CompareByR: i1 < i2 on R, so the max-heap rises when the parent's R is
        smaller than the child's R. }
      needUp := S.Intervals[S.Queue[parent]].R < S.Intervals[S.Queue[i]].R;
      if not needUp then
        Break;
      t := S.Queue[i];
      S.Queue[i] := S.Queue[parent];
      S.Queue[parent] := t;
      i := parent;
    end;
end;

function QueuePop(var S: TAGS_Solver): Integer;
var
  i, child, n, t: Integer;
begin
  Result := S.Queue[0];
  Dec(S.QueueCount);
  n := S.QueueCount;
  if n = 0 then
    begin
      SetLength(S.Queue, 0);
      Exit;
    end;
  S.Queue[0] := S.Queue[n];
  SetLength(S.Queue, n);
  i := 0;
  while True do
    begin
      child := 2 * i + 1;
      if child >= n then
        Break;
      { the same libstdc++ rule as in the other global solvers: prefer the
        right child on a tie }
      if (child + 1 < n) and
         (S.Intervals[S.Queue[child]].R <= S.Intervals[S.Queue[child + 1]].R) then
        Inc(child);
      if S.Intervals[S.Queue[i]].R < S.Intervals[S.Queue[child]].R then
        begin
          t := S.Queue[i];
          S.Queue[i] := S.Queue[child];
          S.Queue[child] := t;
          i := child;
        end
      else
        Break;
    end;
end;

{ --- problem access ------------------------------------------------------- }

{ ProblemInternal::Calculate.  fNumber = M is the objective; anything below it
  is a scalar constraint.  The objective is evaluated through Eval so that the
  option's evaluation counter moves exactly as the lambda in ags.cc does, while
  the constraints go through Eval_Constraint, which leaves it alone, as
  nlopt_eval_constraint does. }
function Calc(var S: TAGS_Solver; const fNumber: Integer;
  const y: array of Double): Double;
var
  val: Double;
begin
  if fNumber >= S.M then
    Exit(S.Opt.Eval(@y[0], nil));
  val := 0;
  S.Opt.Eval_Constraint(S.Opt.Ineq_Item[fNumber], @y[0], nil, @val);
  Result := val;
end;

{ --- solver.cc ------------------------------------------------------------ }

procedure UpdateH(var S: TAGS_Solver; const newValue: Double; const index: Integer);
begin
  if DBG_AGS then
    WriteLn(Format('[h] idx=%d old=%.6g new=%.6g', [index, S.HE[index], newValue]));
  if (newValue > S.HE[index]) or ((S.HE[index] = 1.0) and (newValue > ZERO_H_LEVEL)) then
    begin
      S.HE[index] := newValue;
      S.NeedRefillQueue := True;
    end;
end;

{ UpdateAllH(): `pos` is the iterator position in FOrder. }
procedure UpdateAllH(var S: TAGS_Solver; const pos: Integer);
var
  ivL, ivR: TAGS_Interval;
  idx, j: Integer;
begin
  ivL := S.Intervals[S.Order[pos]];
  if DBG_AGS then
    WriteLn(Format('[uah] pos=%d/%d pl=(%.8g,%d) pr=(%.8g,%d) d=%.6g',
      [pos, S.IntervalCount, ivL.PL.X, ivL.PL.Idx, ivL.PR.X, ivL.PR.Idx, ivL.Delta]));
  if ivL.PL.Idx < 0 then
    Exit;
  if ivL.PL.Idx = ivL.PR.Idx then
    UpdateH(S, Abs(ivL.PR.G[ivL.PR.Idx] - ivL.PL.G[ivL.PL.Idx]) / ivL.Delta, ivL.PL.Idx)
  else
    begin
      idx := ivL.PL.Idx;
      { right lookup: first later interval whose pl.idx is not smaller }
      j := pos + 1;
      while (j < S.IntervalCount) and (S.Intervals[S.Order[j]].PL.Idx < idx) do
        Inc(j);
      if (j < S.IntervalCount) and (S.Intervals[S.Order[j]].PL.Idx >= idx) then
        UpdateH(S,
          Abs(S.Intervals[S.Order[j]].PL.G[idx] - ivL.PL.G[idx]) /
          Power(S.Intervals[S.Order[j]].PL.X - ivL.PL.X, 1.0 / S.Dim), idx);
      { left lookup: the C code never uses the first element of the set here }
      j := pos - 1;
      while (j > 0) and (S.Intervals[S.Order[j]].PL.Idx < idx) do
        Dec(j);
      if (j > 0) and (S.Intervals[S.Order[j]].PL.Idx >= idx) then
        begin
          ivR := S.Intervals[S.Order[j]];
          UpdateH(S, Abs(ivR.PL.G[idx] - ivL.PL.G[idx]) /
            Power(ivL.PL.X - ivR.PL.X, 1.0 / S.Dim), idx);
        end;
    end;
end;

function CalculateR(const S: TAGS_Solver; const iv: TAGS_Interval): Double;
var
  v: Integer;
  dg: Double;
begin
  if iv.PL.Idx = iv.PR.Idx then
    begin
      v := iv.PR.Idx;
      if v < 0 then
        { the C code would index g[-1] here; with numPoints = 1 it cannot happen
          because an interval with two bound endpoints is never created }
        v := 0;
      dg := iv.PR.G[v] - iv.PL.G[v];
      { delta + ((pr.g - pl.g)/(r*H))**2 / delta - 2*(pr.g + pl.g - 2*Z)/ (r*H) }
      Result := iv.Delta + Sqr(dg / (S.R * S.HE[v])) / iv.Delta -
        2.0 * (iv.PR.G[v] + iv.PL.G[v] - 2 * S.ZE[v]) / (S.R * S.HE[v]);
    end
  else if iv.PL.Idx < iv.PR.Idx then
    begin
      v := iv.PR.Idx;
      Result := 2 * iv.Delta - 4 * (iv.PR.G[v] - S.ZE[v]) / (S.R * S.HE[v]);
    end
  else
    begin
      v := iv.PL.Idx;
      Result := 2 * iv.Delta - 4 * (iv.PL.G[v] - S.ZE[v]) / (S.R * S.HE[v]);
    end;
end;

function GetNextPointCoordinate(const S: TAGS_Solver;
  const iv: TAGS_Interval): Double;
var
  v: Integer;
  dg, sgn: Double;
begin
  if iv.PR.Idx = iv.PL.Idx then
    begin
      v := iv.PR.Idx;
      if v < 0 then
        v := 0;
      dg := iv.PR.G[v] - iv.PL.G[v];
      if dg > 0 then
        sgn := 1.0
      else
        sgn := -1.0;
      Result := 0.5 * (iv.PR.X + iv.PL.X) -
        0.5 * sgn * Power(Abs(dg) / S.HE[v], S.Dim) / S.R;
    end
  else
    Result := 0.5 * (iv.PR.X + iv.PL.X);
end;

procedure RefillQueue(var S: TAGS_Solver);
var
  i: Integer;
begin
  S.QueueCount := 0;
  SetLength(S.Queue, 0);
  for i := 0 to S.IntervalCount - 1 do
    begin
      S.Intervals[S.Order[i]].R := CalculateR(S, S.Intervals[S.Order[i]]);
      QueuePush(S, S.Order[i]);
    end;
  S.NeedRefillQueue := False;
end;

procedure InitDataStructures(var S: TAGS_Solver);
var
  i: Integer;
begin
  for i := 0 to S.Dim - 1 do
    begin
      S.LR[i] := S.Opt.Upper_Bounds_Ptr[i] - S.Opt.Lower_Bounds_Ptr[i];
      S.LS[i] := 0.5 * (S.Opt.Lower_Bounds_Ptr[i] + S.Opt.Upper_Bounds_Ptr[i]);
    end;
  SetLength(S.NextPoints, 1);
  S.OptimumEstimation.Idx := -1;
  for i := 0 to S.M do
    begin
      S.ZE[i] := C_DBL_MAX;
      S.HE[i] := 1.0;
      S.CalcCounters[i] := 0;
    end;
  SetLength(S.NextIntervals, 1);
  S.IntervalCount := 0;
  SetLength(S.Intervals, 0);
  SetLength(S.Order, 0);
  S.QueueCount := 0;
  SetLength(S.Queue, 0);
  S.IterationsCounter := 0;
  S.MinDelta := C_DBL_MAX;
  S.MaxIdx := -1;
  S.NeedRefillQueue := False;
  S.NeedStop := False;
  S.ResultCode := NLOPT_SUCCESS;
end;

procedure MakeTrials(var S: TAGS_Solver);
var
  i, idx, j: Integer;
  val: Double;
begin
  for i := 0 to Length(S.NextPoints) - 1 do
    begin
      idx := 0;
      while idx < S.M do
        begin
          S.NextPoints[i].Idx := idx;
          val := Calc(S, idx, S.NextPoints[i].Y);
          Inc(S.CalcCounters[idx]);
          S.NextPoints[i].G[idx] := val;
          if val > 0 then
            Break;
          Inc(idx);
        end;
      if idx > S.MaxIdx then
        begin
          S.MaxIdx := idx;
          for j := 0 to S.MaxIdx - 1 do
            S.ZE[j] := -S.EpsR * S.HE[j];
          S.NeedRefillQueue := True;
        end;
      if idx = S.M then
        begin
          Inc(S.CalcCounters[idx]);
          S.NextPoints[i].Idx := idx;
          S.NextPoints[i].G[idx] := Calc(S, idx, S.NextPoints[i].Y);
        end;
      if (S.NextPoints[i].Idx = S.MaxIdx) and
         (S.NextPoints[i].G[S.MaxIdx] < S.ZE[S.MaxIdx]) then
        begin
          S.ZE[S.MaxIdx] := S.NextPoints[i].G[S.MaxIdx];
          S.NeedRefillQueue := True;
        end;
    end;
end;

procedure EstimateOptimum(var S: TAGS_Solver);
var
  i, idx: Integer;
  better: Boolean;
begin
  for i := 0 to Length(S.NextPoints) - 1 do
    begin
      idx := S.NextPoints[i].Idx;
      if S.OptimumEstimation.Idx < idx then
        better := True
      else if (S.OptimumEstimation.Idx = idx) and (idx >= 0) then
        better := S.OptimumEstimation.G[idx] > S.NextPoints[i].G[idx]
      else
        better := False;
      if better then
        begin
          S.OptimumEstimation := S.NextPoints[i];
          S.NeedRefillQueue := True;
          if (S.OptimumEstimation.Idx = S.M) and
             (S.OptimumEstimation.G[S.OptimumEstimation.Idx] < S.StopVal) then
            S.NeedStop := True;
        end;
    end;
end;

procedure FirstIteration(var S: TAGS_Solver);
var
  leftBound, rightBound: TAGS_Trial;
  i, rec, pos: Integer;
  iv: TAGS_Interval;
begin
  leftBound.X := 0;
  leftBound.Idx := -1;
  rightBound.X := 1.0;
  rightBound.Idx := -1;

  { numPoints = 1: a single first point at 1/2 }
  S.NextPoints[0].X := 1.0 / (1 + 1);
  S.NextPoints[0].Idx := 0;
  Evolvent_GetImage(S, S.NextPoints[0].X, S.NextPoints[0].Y);

  MakeTrials(S);
  EstimateOptimum(S);

  for i := 0 to 1 do
    begin
      if i = 0 then
        iv := NewAGSInterval(leftBound, S.NextPoints[0])
      else
        iv := NewAGSInterval(S.NextPoints[0], rightBound);
      iv.Delta := Power(iv.PR.X - iv.PL.X, 1.0 / S.Dim);
      if iv.Delta < S.MinDelta then
        S.MinDelta := iv.Delta;
      rec := StoreInsert(S, iv, rec, pos);
      UpdateAllH(S, pos);
    end;
  RefillQueue(S);
  { CalculateNextPoints is inlined here by the C code as well }
  rec := QueuePop(S);
  S.NextIntervals[0] := rec;
  S.NextPoints[0].X := GetNextPointCoordinate(S, S.Intervals[rec]);
  if (S.NextPoints[0].X >= S.Intervals[rec].PR.X) or
     (S.NextPoints[0].X <= S.Intervals[rec].PL.X) then
    S.NeedStop := True;
  Evolvent_GetImage(S, S.NextPoints[0].X, S.NextPoints[0].Y);
  MakeTrials(S);
  Inc(S.IterationsCounter, 2);
end;

procedure InsertIntervals(var S: TAGS_Solver);
var
  i, rec, pos, nrec: Integer;
  oldPr: TAGS_Trial;
begin
  for i := 0 to Length(S.NextPoints) - 1 do
    begin
      rec := S.NextIntervals[i];
      oldPr := S.Intervals[rec].PR;
      S.Intervals[rec].PR := S.NextPoints[i];
      S.Intervals[rec].Delta := Power(S.Intervals[rec].PR.X - S.Intervals[rec].PL.X,
        1.0 / S.Dim);
      nrec := StoreInsert(S, NewAGSInterval(S.NextPoints[i], oldPr), nrec, pos);
      S.Intervals[nrec].Delta := Power(S.Intervals[nrec].PR.X - S.Intervals[nrec].PL.X,
        1.0 / S.Dim);
      if S.Intervals[nrec].Delta < S.MinDelta then
        S.MinDelta := S.Intervals[nrec].Delta;
      if S.Intervals[rec].Delta < S.MinDelta then
        S.MinDelta := S.Intervals[rec].Delta;
      UpdateAllH(S, pos);
      if pos > 0 then
        UpdateAllH(S, pos - 1);
      if not S.NeedRefillQueue then
        begin
          S.Intervals[nrec].R := CalculateR(S, S.Intervals[nrec]);
          S.Intervals[rec].R := CalculateR(S, S.Intervals[rec]);
          QueuePush(S, nrec);
          QueuePush(S, rec);
        end;
    end;
end;

procedure CalculateNextPoints(var S: TAGS_Solver);
var
  i, rec: Integer;
begin
  for i := 0 to Length(S.NextPoints) - 1 do
    begin
      rec := QueuePop(S);
      S.NextIntervals[i] := rec;
      S.NextPoints[i].X := GetNextPointCoordinate(S, S.Intervals[rec]);
      if DBG_AGS then
        WriteLn(Format('[it] n=%d q=%d ivs=%d R=%.4g d=%.6g pl=(%.8g,%d) pr=(%.8g,%d) x=%.8g h0=%.4g mind=%.6g',
          [S.IterationsCounter, S.QueueCount, S.IntervalCount,
           S.Intervals[rec].R, S.Intervals[rec].Delta,
           S.Intervals[rec].PL.X, S.Intervals[rec].PL.Idx,
           S.Intervals[rec].PR.X, S.Intervals[rec].PR.Idx,
           S.NextPoints[i].X, S.HE[0], S.MinDelta]));
      if (S.NextPoints[i].X >= S.Intervals[rec].PR.X) or
         (S.NextPoints[i].X <= S.Intervals[rec].PL.X) then
        S.NeedStop := True;
      Evolvent_GetImage(S, S.NextPoints[i].X, S.NextPoints[i].Y);
    end;
end;

function Solve(var S: TAGS_Solver): TAGS_Trial;
begin
  S.NeedStop := False;
  InitDataStructures(S);
  FirstIteration(S);
  repeat
    InsertIntervals(S);
    EstimateOptimum(S);
    if S.NeedRefillQueue or (S.QueueCount < Length(S.NextPoints)) then
      RefillQueue(S);
    CalculateNextPoints(S);
    MakeTrials(S);
    { the C statement is a short-circuited chain, so the external stop callback
      is only consulted while nothing else has asked to stop }
    if not S.NeedStop then
      begin
        if S.MinDelta < S.Eps then
          S.NeedStop := True
        else if S.Opt.Stop_Time then
          begin
            S.ResultCode := NLOPT_MAXTIME_REACHED;
            S.NeedStop := True;
          end
        else if S.Opt.Stop_Forced then
          begin
            S.ResultCode := NLOPT_FORCED_STOP;
            S.NeedStop := True;
          end;
      end;
    Inc(S.IterationsCounter);
  until (S.IterationsCounter >= S.ItersLimit) or S.NeedStop;
  Result := S.OptimumEstimation;
end;

{ --- ags.cc --------------------------------------------------------------- }

function NLOpt_AGS_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;
var
  n, m, i: Integer;
  S: TAGS_Solver;
  trial: TAGS_Trial;
  maxSize: Double;
begin
  n := Length(x);
  { ags.cc takes nlopt_count_constraints(), i.e. the total number of scalar
    components, not the largest single constraint }
  m := opt.Ineq_Dim;
  if n > SOLVER_MAX_DIM then
    Exit(NLOPT_INVALID_ARGS);
  if m > SOLVER_MAX_CONSTRAINTS then
    Exit(NLOPT_INVALID_ARGS);
  { m != count_constraints is the same test as the C one, and ags.cc then
    requires every inequality constraint to have a single component }
  for i := 0 to opt.Ineq_Count - 1 do
    if opt.Ineq_Item[i]^.m <> 1 then
      Exit(NLOPT_INVALID_ARGS);

  maxSize := 0;
  for i := 0 to n - 1 do
    if opt.Upper_Bounds_Ptr[i] - opt.Lower_Bounds_Ptr[i] > maxSize then
      maxSize := opt.Upper_Bounds_Ptr[i] - opt.Lower_Bounds_Ptr[i];
  if maxSize <= 0 then
    { the C code asserts here (outside its try block) and would terminate }
    Exit(NLOPT_INVALID_ARGS);

  S.Opt := opt;
  S.Dim := n;
  S.M := m;
  S.Eps := AGS_EPS;
  S.R := AGS_R;
  S.EpsR := AGS_EPS_RES;
  S.EvolventDensity := AGS_EVOLVENT_DENSITY;
  S.RefineSolution := AGS_REFINE_LOCAL;
  S.StopVal := opt.Minf_Max;
  if opt.Max_Eval > 0 then
    S.ItersLimit := opt.Max_Eval
  else
    S.ItersLimit := C_INT_MAX;
  for i := 0 to SOLVER_MAX_DIM - 1 do
    begin
      S.LR[i] := 0.0;
      S.LS[i] := 0.0;
    end;
  SetLength(S.NextPoints, 0);
  SetLength(S.NextIntervals, 0);
  S.IntervalCount := 0;
  SetLength(S.Intervals, 0);
  SetLength(S.Order, 0);
  S.QueueCount := 0;
  SetLength(S.Queue, 0);
  S.ResultCode := NLOPT_SUCCESS;

  trial := Solve(S);

  if trial.Idx = m then
    begin
      for i := 0 to n - 1 do
        x[i] := trial.Y[i];
      minf := trial.G[m];
    end
  else
    Exit(NLOPT_FAILURE);

  { the C code tests the first counter, which is the first constraint's counter
    whenever m > 0 }
  if S.CalcCounters[0] >= S.ItersLimit then
    Exit(NLOPT_MAXEVAL_REACHED);

  Result := S.ResultCode;
end;

initialization
  Register_NLOPT_Algorithm(nlopt_GN_AGS, @NLOpt_AGS_Minimize);
end.
