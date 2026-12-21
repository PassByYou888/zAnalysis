{ ****************************************************************************** }
{ * Nelder-Mead simplex minimization (NLOPT_LN_NELDERMEAD)                     * }
{ *                                                                            * }
{ * Faithful pure-Pascal port of NLopt's nldrmd.c: the classical simplex       * }
{ * algorithm with Richardson-Kuester style bound handling, used both as a     * }
{ * stand-alone local optimizer and as the inner engine of SBPLX.              * }
{ *                                                                            * }
{ * The original keeps the simplex in a red-black tree ordered by function     * }
{ * value. This port maintains an explicitly sorted index array instead: for   * }
{ * the small n of Nelder-Mead problems the complexity is equivalent and the  * }
{ * search behaviour (best / worst / second-worst point) stays identical.      * }
{ *                                                                            * }
{ * The inner engine accepts an explicit evaluation callback so that SBPLX can * }
{ * run it on a subspace while the full-dimensional point is maintained by the * }
{ * caller.                                                                    * }
{ ****************************************************************************** }
unit Z.Learn.NLOPT.NelderMead;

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

type
  { Evaluation callback used by the inner engine.
      x    - point of dimension `n` passed to the engine
      data - opaque pointer supplied together with the callback }
  TNloptEvalFunc = function(const x: PLFloat; const data: Pointer): Double;

{ Evaluation callback that simply forwards to opt.Eval(), counting the
  objective and handling the maximization sign. }
function NLOpt_Default_Eval(const x: PLFloat; const data: Pointer): Double;

{ Public entry point registered as nlopt_LN_NELDERMEAD. }
function NLOpt_NelderMead_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;

{ Internal engine shared with SBPLX.
    xstep  - initial simplex step per dimension
    psi    - when > 0, terminate on a relative simplex-diameter reduction
             instead of the regular xtol criterion (subplex usage)
    lb/ub  - explicit per-dimension bounds for the (possibly reduced)
             coordinates; nil means "use the bounds of opt itself". SBPLX
             passes the remapped bound vectors of its current subspace, the
             plain Nelder-Mead entry point passes nil.
    fdiff  - receives the final difference between worst and best value   }
function NLOpt_NelderMead_Minimize_Sub(const opt: TNloptOpt; const n: Integer;
  var x: TLVec; var minf: Double; const xstep: PLFloat;
  const psi: Double; const lb, ub: PLFloat; const eval: TNloptEvalFunc;
  const eval_data: Pointer; out fdiff: Double): TNloptResult;

implementation

const
  { Heuristic reflection/expansion/contraction coefficients. }
  NM_ALPHA = 1.0;
  NM_BETA = 0.5;
  NM_GAMMA = 2.0;
  NM_DELTA = 0.5;

type
  TIntVec = array of Integer;

function Close_Enough(const a, b: Double): Boolean;
begin
  Result := Abs(a - b) <= 1.0E-13 * (Abs(a) + Abs(b));
end;

procedure Sort_Simplex(const pts: PLFloat; const n: Integer;
  var order: TIntVec);
var
  i, j, key: Integer;
  stride: Integer;
begin
  stride := n + 1;
  for i := 0 to n do
    order[i] := i;
  { Insertion sort by function value. The tie-breaker is the point index, so
    the order is deterministic and independent of memory layout. }
  for i := 1 to n do
    begin
      key := order[i];
      j := i - 1;
      while (j >= 0) and
        ((pts[order[j] * stride] > pts[key * stride]) or
        ((pts[order[j] * stride] = pts[key * stride]) and (order[j] > key))) do
        begin
          order[j + 1] := order[j];
          Dec(j);
        end;
      order[j + 1] := key;
    end;
end;

function Reflect_Pt(const n: Integer; const xnew: PLFloat; const c: PLFloat;
  const scale: Double; const xold: PLFloat; const lb, ub: PLFloat): Boolean;
var
  i: Integer;
  newx: Double;
  equalc, equalold: Boolean;
begin
  equalc := True;
  equalold := True;
  for i := 0 to n - 1 do
    begin
      newx := c[i] + scale * (c[i] - xold[i]);
      if newx < lb[i] then
        newx := lb[i];
      if newx > ub[i] then
        newx := ub[i];
      equalc := equalc and Close_Enough(newx, c[i]);
      equalold := equalold and Close_Enough(newx, xold[i]);
      xnew[i] := newx;
    end;
  Result := not (equalc or equalold);
end;

{ CHECK_EVAL equivalent: counts nothing (the evaluator does the counting),
  tracks the best point, and reports the first stopping condition that fired.
  Result 0 means "continue". }
function Check_Eval(const opt: TNloptOpt; const xeval: PLFloat;
  const fval: Double; const n: Integer; var xbest: TLVec;
  var minf: Double): TNloptResult;
begin
  Result := 0;
  if opt.Stop_Forced then
    Exit(NLOPT_FORCED_STOP);
  if fval <= minf then
    begin
      minf := fval;
      if n > 0 then
        Move(xeval^, xbest[0], n * SizeOf(Double));
      if minf < opt.Minf_Max then
        Exit(NLOPT_STOPVAL_REACHED);
    end;
  if opt.Stop_Evals then
    Exit(NLOPT_MAXEVAL_REACHED);
  if opt.Stop_Time then
    Exit(NLOPT_MAXTIME_REACHED);
end;

function NLOpt_Default_Eval(const x: PLFloat; const data: Pointer): Double;
begin
  Result := TNloptOpt(data).Eval(x, nil);
end;

function NLOpt_NelderMead_Minimize_Sub(const opt: TNloptOpt; const n: Integer;
  var x: TLVec; var minf: Double; const xstep: PLFloat;
  const psi: Double; const lb, ub: PLFloat; const eval: TNloptEvalFunc;
  const eval_data: Pointer; out fdiff: Double): TNloptResult;
var
  pts: TLVec;          { (n+1) points, each stride n+1: [0]=f, [1..n]=x }
  c, xcur: TLVec;      { centroid and current probe }
  order: TIntVec;
  plb, pub: PLFloat;
  stride, i, j, low_i, high_i, second_i: Integer;
  ninv, fl, fh, fr, fc, diam, init_diam: Double;
  xstep_i: Double;
  ret: TNloptResult;
  check: TNloptResult;
  restarting: Boolean;
  xh_ptr, xl_ptr, pt_ptr: PLFloat;
  mid: Double;
  scale_: Double;
begin
  stride := n + 1;
  SetLength(pts, stride * stride);
  SetLength(c, n);
  SetLength(xcur, n);
  SetLength(order, n + 1);
  { Subspace invocations supply remapped bounds; the top level call relies
    on the bounds stored inside the optimizer object. }
  if lb <> nil then
    plb := lb
  else
    plb := opt.Lower_Bounds_Ptr;
  if ub <> nil then
    pub := ub
  else
    pub := opt.Upper_Bounds_Ptr;
  ninv := 1.0 / n;
  ret := NLOPT_SUCCESS;
  fdiff := Infinity;
  init_diam := 0;
  diam := 0;

  { Initialize the simplex from the starting point and the step vector.
    The starting value *minf is supplied by the caller. }
  Move(x[0], pts[1], n * SizeOf(Double));
  pts[0] := minf;
  if minf < opt.Minf_Max then
    Exit(NLOPT_STOPVAL_REACHED);

  for i := 0 to n - 1 do
    begin
      pt_ptr := @pts[(i + 1) * stride];
      Move(x[0], pt_ptr[1], n * SizeOf(Double));
      pt_ptr[1 + i] := pt_ptr[1 + i] + xstep[i];
      xstep_i := Abs(xstep[i]);
      if pt_ptr[1 + i] > pub[i] then
        begin
          if pub[i] - x[i] > xstep_i * 0.1 then
            pt_ptr[1 + i] := pub[i]
          else
            pt_ptr[1 + i] := x[i] - xstep_i;
        end;
      if pt_ptr[1 + i] < plb[i] then
        begin
          if x[i] - plb[i] > xstep_i * 0.1 then
            pt_ptr[1 + i] := plb[i]
          else
            begin
              pt_ptr[1 + i] := x[i] + xstep_i;
              if pt_ptr[1 + i] > pub[i] then
                begin
                  if pub[i] - x[i] > x[i] - plb[i] then
                    mid := pub[i]
                  else
                    mid := plb[i];
                  pt_ptr[1 + i] := 0.5 * (mid + x[i]);
                end;
            end;
        end;
      if Close_Enough(pt_ptr[1 + i], x[i]) then
        begin
          opt.Set_ErrMsg(Format('starting step size led to simplex that was too small in dimension %d: %g is too close to x[%d]=%g',
            [i, pt_ptr[1 + i], i, x[i]]));
          Exit(NLOPT_FAILURE);
        end;
      pt_ptr[0] := eval(pt_ptr + 1, eval_data);
      check := Check_Eval(opt, pt_ptr + 1, pt_ptr[0], n, x, minf);
      if check <> 0 then
        Exit(check);
    end;

  while True do
    begin
      restarting := True;
      Sort_Simplex(@pts[0], n, order);
      while restarting do
        begin
          restarting := False;
          low_i := order[0];
          high_i := order[n];
          second_i := order[n - 1];
          fl := pts[low_i * stride];
          fh := pts[high_i * stride];
          fdiff := fh - fl;
          xl_ptr := @pts[low_i * stride + 1];
          xh_ptr := @pts[high_i * stride + 1];

          if init_diam = 0 then
            for i := 0 to n - 1 do
              init_diam := init_diam + Abs(xl_ptr[i] - xh_ptr[i]);

          if (psi <= 0) and opt.Stop_Ftol(fl, fh) then
            Exit(NLOPT_FTOL_REACHED);

          { Centroid of all points except the worst one. }
          FillChar(c[0], n * SizeOf(Double), 0);
          for i := 0 to n do
            if i <> high_i then
              begin
                pt_ptr := @pts[i * stride + 1];
                for j := 0 to n - 1 do
                  c[j] := c[j] + pt_ptr[j];
              end;
          for i := 0 to n - 1 do
            c[i] := c[i] * ninv;

          { x convergence probe: c plus the largest radius per coordinate. }
          FillChar(xcur[0], n * SizeOf(Double), 0);
          for i := 0 to n do
            begin
              pt_ptr := @pts[i * stride + 1];
              for j := 0 to n - 1 do
                begin
                  mid := Abs(pt_ptr[j] - c[j]);
                  if mid > xcur[j] then
                    xcur[j] := mid;
                end;
            end;
          for i := 0 to n - 1 do
            xcur[i] := xcur[i] + c[i];
          if psi > 0 then
            begin
              diam := 0;
              for i := 0 to n - 1 do
                diam := diam + Abs(xl_ptr[i] - xh_ptr[i]);
              if diam < psi * init_diam then
                Exit(NLOPT_XTOL_REACHED);
            end
          else if opt.Stop_X(@c[0], @xcur[0]) then
            Exit(NLOPT_XTOL_REACHED);

          { Reflection. }
          if not Reflect_Pt(n, @xcur[0], @c[0], NM_ALPHA, xh_ptr, plb, pub) then
            Exit(NLOPT_XTOL_REACHED);
          fr := eval(@xcur[0], eval_data);
          check := Check_Eval(opt, @xcur[0], fr, n, x, minf);
          if check <> 0 then
            Exit(check);

          if fr < fl then
            begin
              { New best point: try expansion. }
              if not Reflect_Pt(n, xh_ptr, @c[0], NM_GAMMA, xh_ptr, plb, pub) then
                Exit(NLOPT_XTOL_REACHED);
              fh := eval(xh_ptr, eval_data);
              check := Check_Eval(opt, xh_ptr, fh, n, x, minf);
              if check <> 0 then
                Exit(check);
              if fh >= fr then
                begin
                  fh := fr;
                  Move(xcur[0], xh_ptr^, n * SizeOf(Double));
                end;
            end
          else if fr < pts[second_i * stride] then
            begin
              { Better than the second-worst: accept the reflected point. }
              Move(xcur[0], xh_ptr^, n * SizeOf(Double));
              fh := fr;
            end
          else
            begin
              { Contraction, inside or outside depending on fr vs fh. }
              if fh <= fr then
                scale_ := -NM_BETA
              else
                scale_ := NM_BETA;
              if not Reflect_Pt(n, @xcur[0], @c[0], scale_, xh_ptr, plb, pub) then
                Exit(NLOPT_XTOL_REACHED);
              fc := eval(@xcur[0], eval_data);
              check := Check_Eval(opt, @xcur[0], fc, n, x, minf);
              if check <> 0 then
                Exit(check);
              if (fc < fr) and (fc < fh) then
                begin
                  Move(xcur[0], xh_ptr^, n * SizeOf(Double));
                  fh := fc;
                end
              else
                begin
                  { Failed contraction: shrink every point towards the best
                    one, then rebuild the order and restart the loop. }
                  for i := 0 to n do
                    begin
                      pt_ptr := @pts[i * stride + 1];
                      if pt_ptr <> xl_ptr then
                        begin
                          if not Reflect_Pt(n, pt_ptr, xl_ptr, -NM_DELTA, pt_ptr, plb, pub) then
                            Exit(NLOPT_XTOL_REACHED);
                          pts[i * stride] := eval(pt_ptr, eval_data);
                          check := Check_Eval(opt, pt_ptr, pts[i * stride], n, x, minf);
                          if check <> 0 then
                            Exit(check);
                        end;
                    end;
                  restarting := True;
                end;
            end;

          if not restarting then
            begin
              pts[high_i * stride] := fh;
              Sort_Simplex(@pts[0], n, order);
            end;
        end;
    end;
end;

function NLOpt_NelderMead_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;
var
  n: Integer;
  xstep: TLVec;
  fdiff: Double;
begin
  n := opt.N;
  if Length(x) <> n then
    Exit(NLOPT_INVALID_ARGS);
  minf := opt.Eval(@x[0], nil);
  if opt.Stop_Forced then
    Exit(NLOPT_FORCED_STOP);
  if minf < opt.Minf_Max then
    Exit(NLOPT_STOPVAL_REACHED);
  if opt.Stop_Evals then
    Exit(NLOPT_MAXEVAL_REACHED);
  if opt.Stop_Time then
    Exit(NLOPT_MAXTIME_REACHED);

  xstep := opt.Get_Initial_Step_Vec(@x[0]);
  if Length(xstep) <> n then
    Exit(NLOPT_OUT_OF_MEMORY);
  Result := NLOpt_NelderMead_Minimize_Sub(opt, n, x, minf, @xstep[0], 0,
    nil, nil, @NLOpt_Default_Eval, opt, fdiff);
end;

initialization
  Register_NLOPT_Algorithm(nlopt_LN_NELDERMEAD, @NLOpt_NelderMead_Minimize);

end.
