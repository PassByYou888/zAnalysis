{ ****************************************************************************** }
{ * NLopt LD_MMA and the shared CCSA/MMA trust-region engine                  * }
{ *                                                                            * }
{ * Port of src/algs/mma/mma.c (Svanberg's MMA, NLOPT_LD_MMA) together with    * }
{ * the outer/inner loop that src/algs/mma/ccsa_quadratic.c reuses verbatim.   * }
{ * Only the separable model differs between the two families:                 * }
{ *   MMA   - rational (1/x) approximation, quadratic equation per dimension   * }
{ *   CCSA  - linear model plus quadratic penalty, linear equation per dim     * }
{ * so the loop lives here once and Z.Learn.NLOPT.CCSAQ registers its          * }
{ * algorithm against it.                                                      * }
{ *                                                                            * }
{ * The dual subproblem is solved by a nested NLopt optimizer, exactly like    * }
{ * the C code, which means LD_MMA recursion terminates only because an        * }
{ * unconstrained dual has dimension zero and TNloptOpt.Optimize handles that  * }
{ * case directly.                                                             * }
{ ****************************************************************************** }
unit Z.Learn.NLOPT.MMA;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{ The C sources index raw double pointers; keep typed pointer arithmetic on. }
{$POINTERMATH ON}

interface

uses
  SysUtils, Math, Classes,
  Z.Core,
  Z.Learn.Type_LIB,
  Z.Learn.NLOPT.Types,
  Z.Learn.NLOPT;

type
  { Approximation family driven by the shared outer loop. }
  TNloptMmaModel = (
    nlopt_mma_separable,   // LD_MMA: rational approximation (mma.c)
    nlopt_ccsa_linear      // LD_CCSAQ: linear model + quadratic penalty
  );

{ Shared engine: identical outer/inner iteration structure for both families.
  `x` carries the starting point in and the best point out; `minf` receives
  the internal (sign-adjusted) objective value. Exported so the CCSAQ unit can
  register LD_CCSAQ without duplicating ~300 lines of loop logic. }
function NLOpt_MMA_Minimize_Sub(const opt: TNloptOpt;
  const model: TNloptMmaModel; var x: TLVec;
  var minf: Double): TNloptResult;

implementation

const
  { Magic minimum value for rho. Svanberg's 2002 paper calls for a "fixed,
    strictly positive small number"; both C files use 1e-5. }
  MMA_RHOMIN = 1e-5;
  CCSA_RHOMIN = 1e-5;

type
  { All state the dual objective needs, mirroring NLopt's `dual_data`.
    The owned arrays are managed vectors; X/LB/UB point into the parent
    optimizer and are only read. }
  TMmaDualData = class
  public
    Model: TNloptMmaModel;
    Count: Integer;                 // dual evaluations, diagnostics only
    N: Integer;                     // dimension of x
    M: Integer;                     // dimension of the dual (scalar constraints)
    X: PLFloat;                     // current outer iterate (borrowed)
    LB, UB: PLFloat;                // bounds (borrowed)
    Sigma: TLVec;                   // trust-region radius, length n
    DfDx, XCur: TLVec;              // length n
    Dfcdx: TLVec;                   // m-by-n, row-major constraint gradients
    FcVal, RhoC, GcVal: TLVec;      // length m
    FVal, Rho: Double;              // model constant and penalty weights
    GVal, WVal: Double;             // approximant value / curvature weight
    Pre: TNloptPrecond;             // CCSAQ objective preconditioner, may be nil
    PreData: Pointer;
    Scratch: TLVec;                 // 2*n workspace for the CCSAQ precond path
  end;

{ Borrow a vector as a raw pointer; empty vectors yield nil. }
function Vec_Ptr(const v: TLVec): PLFloat;
begin
  if Length(v) > 0 then
    Result := @v[0]
  else
    Result := nil;
end;

{ C's copysign() is not available in this RTL; the value it is used for is a
  plain "give the sign of the second argument" operation. }
function Copy_Sign(const magnitude, sign_of: Double): Double;
begin
  if sign_of < 0 then
    Result := -Abs(magnitude)
  else
    Result := Abs(magnitude);
end;

{ ------------------------------------------------------------------------- }
{ MMA dual: separable rational approximation.                                }
{ ------------------------------------------------------------------------- }

function Mma_Dual_Func(const m: Integer; const x: PLFloat;
  const gradient: PLFloat; const func_data: Pointer): Double;
var
  dd: TMmaDualData;
  i, j: Integer;
  val, u, v, dx, sigma2, dx2, c, denominv: Double;
begin
  dd := TMmaDualData(func_data);
  Inc(dd.Count);

  { Model value at the dual point. A constraint that evaluates to NaN is
    treated as inactive, a hidden feature documented in mma.c. }
  val := dd.FVal;
  dd.GVal := dd.FVal;
  dd.WVal := 0;
  for i := 0 to dd.M - 1 do
    begin
      if NLOPT_Is_NaN(dd.FcVal[i]) then
        dd.GcVal[i] := 0
      else
        dd.GcVal[i] := dd.FcVal[i];
      val := val + x[i] * dd.GcVal[i];
    end;

  for j := 0 to dd.N - 1 do
    begin
      { A dimension pinned by equal bounds contributes nothing. }
      if dd.Sigma[j] = 0 then
        begin
          dd.XCur[j] := dd.X[j];
          Continue;
        end;

      { Minimize over x analytically. The optimal step solves
          u dx^2 + 2 v sigma^2 dx + u sigma^2 = 0
        and the numerically stable root is
          (u/v) / (-1 - sqrt(1 - (u / (v sigma))^2)). }
      u := dd.DfDx[j];
      v := Abs(dd.DfDx[j]) * dd.Sigma[j] + 0.5 * dd.Rho;
      for i := 0 to dd.M - 1 do
        if not NLOPT_Is_NaN(dd.FcVal[i]) then
          begin
            u := u + dd.Dfcdx[i * dd.N + j] * x[i];
            v := v + (Abs(dd.Dfcdx[i * dd.N + j]) * dd.Sigma[j] +
              0.5 * dd.RhoC[i]) * x[i];
          end;
      sigma2 := Sqr(dd.Sigma[j]);
      u := u * sigma2;
      dx := (u / v) / (-1 - Sqrt(Abs(1 - Sqr(u / (v * dd.Sigma[j])))));

      dd.XCur[j] := dd.X[j] + dx;
      if dd.XCur[j] > dd.UB[j] then
        dd.XCur[j] := dd.UB[j]
      else if dd.XCur[j] < dd.LB[j] then
        dd.XCur[j] := dd.LB[j];
      { Never move outside 90% of the trust region. }
      if dd.XCur[j] > dd.X[j] + 0.9 * dd.Sigma[j] then
        dd.XCur[j] := dd.X[j] + 0.9 * dd.Sigma[j]
      else if dd.XCur[j] < dd.X[j] - 0.9 * dd.Sigma[j] then
        dd.XCur[j] := dd.X[j] - 0.9 * dd.Sigma[j];
      dx := dd.XCur[j] - dd.X[j];

      dx2 := dx * dx;
      denominv := 1.0 / (sigma2 - dx2);
      val := val + (u * dx + v * dx2) * denominv;

      c := sigma2 * dx;
      dd.GVal := dd.GVal + (dd.DfDx[j] * c +
        (Abs(dd.DfDx[j]) * dd.Sigma[j] + 0.5 * dd.Rho) * dx2) * denominv;
      dd.WVal := dd.WVal + 0.5 * dx2 * denominv;
      for i := 0 to dd.M - 1 do
        if not NLOPT_Is_NaN(dd.FcVal[i]) then
          dd.GcVal[i] := dd.GcVal[i] + (dd.Dfcdx[i * dd.N + j] * c +
            (Abs(dd.Dfcdx[i * dd.N + j]) * dd.Sigma[j] +
            0.5 * dd.RhoC[i]) * dx2) * denominv;
    end;

  { Because x is optimal for the given dual point, only d/dy survives, and
    it is negated because the dual problem maximizes. }
  if gradient <> nil then
    for i := 0 to dd.M - 1 do
      gradient[i] := -dd.GcVal[i];
  Result := -val;
end;

{ ------------------------------------------------------------------------- }
{ CCSA dual: linear model plus quadratic penalty.                            }
{ ------------------------------------------------------------------------- }

function CCsa_Dual_Func(const m: Integer; const x: PLFloat;
  const gradient: PLFloat; const func_data: Pointer): Double;
var
  dd: TMmaDualData;
  i, j: Integer;
  val, u, v, dx, sigma2, dx2, dx2sig: Double;
begin
  dd := TMmaDualData(func_data);
  Inc(dd.Count);

  val := dd.FVal;
  dd.GVal := dd.FVal;
  dd.WVal := 0;
  for i := 0 to dd.M - 1 do
    begin
      { CCSA does not special-case NaN constraints; the value is used as is. }
      dd.GcVal[i] := dd.FcVal[i];
      val := val + x[i] * dd.GcVal[i];
    end;

  for j := 0 to dd.N - 1 do
    begin
      if dd.Sigma[j] = 0 then
        begin
          dd.XCur[j] := dd.X[j];
          Continue;
        end;

      { Linear equation this time: u dx + v sigma^2 = 0. }
      u := dd.Rho;
      v := dd.DfDx[j];
      for i := 0 to dd.M - 1 do
        begin
          u := u + dd.RhoC[i] * x[i];
          v := v + dd.Dfcdx[i * dd.N + j] * x[i];
        end;
      sigma2 := Sqr(dd.Sigma[j]);
      dx := -sigma2 * v / u;

      { Outside the trust region the convex model is minimized at the bound. }
      if Abs(dx) > dd.Sigma[j] then
        dx := Copy_Sign(dd.Sigma[j], dx);
      dd.XCur[j] := dd.X[j] + dx;
      if dd.XCur[j] > dd.UB[j] then
        dd.XCur[j] := dd.UB[j]
      else if dd.XCur[j] < dd.LB[j] then
        dd.XCur[j] := dd.LB[j];
      dx := dd.XCur[j] - dd.X[j];

      dx2 := dx * dx;
      val := val + v * dx + 0.5 * u * dx2 / sigma2;

      dx2sig := 0.5 * dx2 / sigma2;
      dd.GVal := dd.GVal + dd.DfDx[j] * dx + dd.Rho * dx2sig;
      dd.WVal := dd.WVal + dx2sig;
      for i := 0 to dd.M - 1 do
        dd.GcVal[i] := dd.GcVal[i] + dd.Dfcdx[i * dd.N + j] * dx +
          dd.RhoC[i] * dx2sig;
    end;

  if gradient <> nil then
    for i := 0 to dd.M - 1 do
      gradient[i] := -dd.GcVal[i];
  Result := -val;
end;

{ ------------------------------------------------------------------------- }
{ CCSAQ preconditioned subproblem: a convex, non-separable model solved       }
{ recursively by the same algorithm as the dual optimizer.                    }
{ ------------------------------------------------------------------------- }

{ g(x - x0) for the objective (`f` and `dfdx`) or for one constraint row.
  The optional preconditioner adds 0.5*dx'*H*dx to the model. }
function CCsa_GFunc(const n: Integer; const f: Double; const dfdx: PLFloat;
  const rho: Double; const sigma: PLFloat; const x0: PLFloat;
  const pre: TNloptPrecond; const pre_data: Pointer;
  const scratch: PLFloat; const x: PLFloat; const grad: PLFloat): Double;
var
  dx, Hdx: PLFloat;
  j: Integer;
  sigma2inv, val: Double;
begin
  dx := scratch;
  Hdx := scratch + n;
  val := f;
  for j := 0 to n - 1 do
    begin
      sigma2inv := 1.0 / Sqr(sigma[j]);
      dx[j] := x[j] - x0[j];
      val := val + dfdx[j] * dx[j] + (0.5 * rho) * Sqr(dx[j]) * sigma2inv;
      if grad <> nil then
        grad[j] := dfdx[j] + rho * dx[j] * sigma2inv;
    end;

  if Assigned(pre) then
    begin
      pre(n, x0, dx, Hdx, pre_data);
      for j := 0 to n - 1 do
        begin
          val := val + 0.5 * dx[j] * Hdx[j];
          if grad <> nil then
            grad[j] := grad[j] + Hdx[j];
        end;
    end;
  Result := val;
end;

function CCsa_G0(const n: Integer; const x: PLFloat; const grad: PLFloat;
  const func_data: Pointer): Double;
var
  dd: TMmaDualData;
begin
  dd := TMmaDualData(func_data);
  Inc(dd.Count);
  Result := CCsa_GFunc(n, dd.FVal, Vec_Ptr(dd.DfDx), dd.Rho,
    Vec_Ptr(dd.Sigma), dd.X, dd.Pre, dd.PreData,
    Vec_Ptr(dd.Scratch), x, grad);
end;

procedure CCsa_Gi(const m: Integer; const result_: PLFloat;
  const n: Integer; const x: PLFloat; const gradient: PLFloat;
  const func_data: Pointer);
var
  dd: TMmaDualData;
  i: Integer;
  row, grow: PLFloat;
begin
  dd := TMmaDualData(func_data);
  for i := 0 to m - 1 do
    begin
      row := Vec_Ptr(dd.Dfcdx) + i * n;
      { NOTE: upstream NLopt 2.8.0 hands the whole gradient buffer to every
        row, so all constraint gradients overwrite row 0. Each row is written
        where it belongs here; that is a deliberate fix, not a porting error. }
      if gradient = nil then
        grow := nil
      else
        grow := gradient + i * n;
      result_[i] := CCsa_GFunc(n, dd.FcVal[i], row, dd.RhoC[i],
        Vec_Ptr(dd.Sigma), dd.X, nil, nil, Vec_Ptr(dd.Scratch), x, grow);
    end;
end;

{ Evaluate every scalar inequality component at `x`. Values go to `result_`
  and gradients to `grad` (m-by-n row-major) when the latter is not nil.
  Constraint evaluations are never counted against maxeval, like NLopt. }
procedure Eval_All_Ineq(const opt: TNloptOpt; const x: PLFloat;
  const result_, grad: PLFloat);
var
  ifc: Integer;
  c: PNloptConstraint;
  offset: Integer;
begin
  offset := 0;
  for ifc := 0 to opt.Ineq_Count - 1 do
    begin
      c := opt.Ineq_Item[ifc];
      if grad = nil then
        opt.Eval_Constraint(c, x, nil, result_ + offset)
      else
        opt.Eval_Constraint(c, x, grad + offset * opt.N, result_ + offset);
      Inc(offset, c^.m);
    end;
end;

{ ------------------------------------------------------------------------- }
{ Shared outer/inner loop                                                     }
{ ------------------------------------------------------------------------- }

function NLOpt_MMA_Minimize_Sub(const opt: TNloptOpt;
  const model: TNloptMmaModel; var x: TLVec;
  var minf: Double): TNloptResult;
var
  n, m, mfc: Integer;
  i, j, ifc, k, inner_nevals: Integer;
  ret, reti: TNloptResult;
  dd: TMmaDualData;
  dual_opt, pre_opt, local: TNloptOpt;
  sigma, dfdx, dfdx_cur, xcur, xprev, xprevprev: TLVec;
  fcval, fcval_cur, rhoc, gcval, dual_lb, dual_ub, y, tol_zero: TLVec;
  dfcdx, dfcdx_cur, pre_lb, pre_ub, scratch, sigma_user: TLVec;
  c: PNloptConstraint;
  rho, rho_init, rhomin, sigma_min, fcur, fprev, min_dual: Double;
  pre_min, infeasibility, infeasibility_cur, dx2, gam: Double;
  dual_ftol_rel, dual_ftol_abs, dual_xtol_rel, dual_xtol_abs: Double;
  inner_maxeval, verbosity, dual_maxeval, dual_alg_ord: Integer;
  dual_alg: TNloptAlgorithm;
  dual_func: TNloptFunc;
  feasible, feasible_cur, inner_done, new_infeasible_constraint: Boolean;
  no_precond: Boolean;
  lb, ub: PLFloat;
  model_name: string;
begin
  Result := NLOPT_SUCCESS;
  n := opt.N;
  mfc := opt.Ineq_Count;
  m := opt.Ineq_Dim;

  { LD_MMA and LD_CCSAQ handle inequality constraints only. The dispatcher
    already rejects equality constraints; this guard keeps a hand-built or
    cloned object from running with an unsupported combination. }
  if opt.Eq_Dim > 0 then
    begin
      opt.Set_ErrMsg(Format('%s does not support equality constraints',
        [NLOPT_Algorithm_To_String(opt.Get_Algorithm)]));
      Exit(NLOPT_INVALID_ARGS);
    end;
  if Length(x) <> n then
    begin
      opt.Set_ErrMsg('x length does not match dimension');
      Exit(NLOPT_INVALID_ARGS);
    end;

  if model = nlopt_mma_separable then
    begin
      model_name := 'MMA';
      rhomin := MMA_RHOMIN;
      sigma_min := 0.01;
    end
  else
    begin
      model_name := 'CCSA';
      rhomin := CCSA_RHOMIN;
      { Svanberg's 0.01*(ub-lb) lower bound on sigma is unnecessarily large;
        the CCSA source deliberately shrinks it to 1e-8. }
      sigma_min := 1e-8;
    end;

  inner_maxeval := Round(opt.Get_Param('inner_maxeval', 0));
  verbosity := Round(opt.Get_Param('verbosity', 0));
  if verbosity < 0 then
    verbosity := 0;
  rho_init := opt.Get_Param('rho_init', 1.0);
  { NLopt 2.8.0 tests rho_init with a disjunction that lets -Inf through.
    The algorithm needs a positive, finite penalty weight, so anything else
    is rejected with an explicit message instead of producing NaNs later. }
  if not ((rho_init > 0) and NLOPT_Is_Finite(rho_init)) then
    begin
      opt.Set_ErrMsg(Format('rho_init must be positive and finite, got %g',
        [rho_init]));
      Exit(NLOPT_INVALID_ARGS);
    end;

  lb := opt.Lower_Bounds_Ptr;
  ub := opt.Upper_Bounds_Ptr;
  if opt.Has_Initial_Step then
    sigma_user := opt.Get_Initial_Step_Vec(@x[0])
  else
    SetLength(sigma_user, 0);

  SetLength(sigma, n);
  SetLength(dfdx, n);
  SetLength(dfdx_cur, n);
  SetLength(xcur, n);
  SetLength(xprev, n);
  SetLength(xprevprev, n);
  SetLength(fcval, m);
  SetLength(fcval_cur, m);
  SetLength(rhoc, m);
  SetLength(gcval, m);
  SetLength(dual_lb, m);
  SetLength(dual_ub, m);
  SetLength(y, m);
  SetLength(dfcdx, m * n);
  SetLength(dfcdx_cur, m * n);

  dd := TMmaDualData.Create;
  dual_opt := nil;
  pre_opt := nil;
  try
    dd.Model := model;
    dd.N := n;
    dd.M := m;
    dd.X := @x[0];
    dd.LB := lb;
    dd.UB := ub;
    dd.Sigma := sigma;
    dd.DfDx := dfdx;
    dd.XCur := xcur;
    dd.Dfcdx := dfcdx;
    dd.FcVal := fcval;
    dd.RhoC := rhoc;
    dd.GcVal := gcval;

    { Trust-region radii: explicit initial step, else half the bound range,
      else 1.0 for unbounded dimensions. }
    for j := 0 to n - 1 do
      if (Length(sigma_user) = n) and (sigma_user[j] > 0) then
        sigma[j] := sigma_user[j]
      else if NLOPT_Is_Inf(ub[j]) or NLOPT_Is_Inf(lb[j]) then
        sigma[j] := 1.0
      else
        sigma[j] := 0.5 * (ub[j] - lb[j]);

    rho := rho_init;
    for i := 0 to m - 1 do
      begin
        rhoc[i] := rho_init;
        dual_lb[i] := 0.0;
        y[i] := 0.0;
        dual_ub[i] := Infinity;
      end;

    dd.FVal := opt.Eval(@x[0], @dfdx[0]);
    fcur := dd.FVal;
    minf := fcur;
    for j := 0 to n - 1 do
      xcur[j] := x[j];
    if opt.Stop_Forced then
      begin
        Result := NLOPT_FORCED_STOP;
        Exit;
      end;

    { Constraint values and slopes at the starting point. }
    feasible := True;
    infeasibility := 0;
    i := 0;
    for ifc := 0 to mfc - 1 do
      begin
        c := opt.Ineq_Item[ifc];
        if m = 0 then
          opt.Eval_Constraint(c, @x[0], nil, @fcval[i])
        else
          opt.Eval_Constraint(c, @x[0], @dfcdx[i * n], @fcval[i]);
        Inc(i, c^.m);
        if opt.Stop_Forced then
          begin
            Result := NLOPT_FORCED_STOP;
            Exit;
          end;
      end;
    for i := 0 to m - 1 do
      begin
        if model = nlopt_mma_separable then
          { An inactive (NaN) constraint never makes the point infeasible. }
          feasible := feasible and ((fcval[i] <= 0) or NLOPT_Is_NaN(fcval[i]))
        else
          feasible := feasible and (fcval[i] <= 0);
        if fcval[i] > infeasibility then
          infeasibility := fcval[i];
      end;

    { For an infeasible start, cap the dual variables so the dual problem
      keeps pushing toward feasibility instead of stalling. }
    if not feasible then
      for i := 0 to m - 1 do
        dual_ub[i] := 1e40;

    { The dual optimizer is an ordinary NLopt optimizer over the scalar
      constraint count. Its default algorithm is LD_MMA itself; recursion
      bottoms out at the zero-dimensional unconstrained dual. }
    local := opt.Get_Local_Optimizer;
    if local <> nil then
      dual_alg := local.Get_Algorithm
    else
      dual_alg := nlopt_LD_MMA;
    dual_alg_ord := Round(opt.Get_Param('dual_algorithm', Ord(dual_alg)));
    if (dual_alg_ord < Ord(nlopt_GN_DIRECT)) or
       (dual_alg_ord >= Ord(nlopt_NUM_ALGORITHMS)) then
      begin
        opt.Set_ErrMsg(Format('dual_algorithm %d is not a valid algorithm',
          [dual_alg_ord]));
        Result := NLOPT_INVALID_ARGS;
        Exit;
      end;
    dual_alg := TNloptAlgorithm(dual_alg_ord);

    if local <> nil then
      begin
        dual_ftol_rel := opt.Get_Param('dual_ftol_rel', local.Ftol_Rel);
        dual_ftol_abs := opt.Get_Param('dual_ftol_abs', local.Ftol_Abs);
        dual_maxeval := Round(opt.Get_Param('dual_maxeval', local.Max_Eval));
      end
    else
      begin
        dual_ftol_rel := opt.Get_Param('dual_ftol_rel', 1e-14);
        dual_ftol_abs := opt.Get_Param('dual_ftol_abs', 0.0);
        dual_maxeval := Round(opt.Get_Param('dual_maxeval', 100000));
      end;
    dual_xtol_rel := opt.Get_Param('dual_xtol_rel', 0.0);
    dual_xtol_abs := opt.Get_Param('dual_xtol_abs', 0.0);

    if model = nlopt_mma_separable then
      dual_func := @Mma_Dual_Func
    else
      dual_func := @CCsa_Dual_Func;

    dual_opt := TNloptOpt.Create(dual_alg, m);
    ret := dual_opt.Set_Min_Objective(dual_func, dd);
    if ret < 0 then
      begin Result := ret; Exit; end;
    ret := dual_opt.Set_Lower_Bounds(Vec_Ptr(dual_lb));
    if ret < 0 then
      begin Result := ret; Exit; end;
    ret := dual_opt.Set_Upper_Bounds(Vec_Ptr(dual_ub));
    if ret < 0 then
      begin Result := ret; Exit; end;
    ret := dual_opt.Set_Stopval(NegInfinity);
    if ret < 0 then
      begin Result := ret; Exit; end;
    ret := dual_opt.Remove_Inequality_Constraints;
    if ret < 0 then
      begin Result := ret; Exit; end;
    ret := dual_opt.Remove_Equality_Constraints;
    if ret < 0 then
      begin Result := ret; Exit; end;
    dual_opt.Set_Ftol_Rel(dual_ftol_rel);
    dual_opt.Set_Ftol_Abs(dual_ftol_abs);
    dual_opt.Set_Xtol_Rel(dual_xtol_rel);
    dual_opt.Set_Xtol_Abs1(dual_xtol_abs);
    dual_opt.Set_Maxeval(dual_maxeval);

    { CCSA may carry a preconditioner; then the subproblem is convex but not
      separable and is solved recursively by the same algorithm as the dual
      optimizer. Our API stores preconditioners only for the objective, so the
      per-constraint arrays of the C code cannot be populated. }
    no_precond := True;
    if model = nlopt_ccsa_linear then
      no_precond := not Assigned(opt.Objective_Precond);

    if not no_precond then
      begin
        SetLength(scratch, 2 * n);
        SetLength(pre_lb, n);
        SetLength(pre_ub, n);
        dd.Pre := opt.Objective_Precond;
        dd.PreData := opt.Objective_Data;
        dd.Scratch := scratch;

        pre_opt := TNloptOpt.Create(dual_alg, n);
        ret := pre_opt.Set_Min_Objective(@CCsa_G0, dd);
        if ret < 0 then
          begin Result := ret; Exit; end;
        if m > 0 then
          begin
            SetLength(tol_zero, m);
            for i := 0 to m - 1 do
              tol_zero[i] := 0.0;
            ret := pre_opt.Add_Inequality_MConstraint(m, @CCsa_Gi, dd, tol_zero);
            if ret < 0 then
              begin Result := ret; Exit; end;
          end;
        pre_opt.Set_Ftol_Rel(dual_opt.Ftol_Rel);
        pre_opt.Set_Ftol_Abs(dual_opt.Ftol_Abs);
        pre_opt.Set_Maxeval(dual_opt.Max_Eval);
      end;

    k := 0;
    while True do
      begin
        { --- outer iteration --- }
        inner_nevals := 0;
        fprev := fcur;
        if opt.Stop_Forced then
          ret := NLOPT_FORCED_STOP
        else if opt.Stop_Evals then
          ret := NLOPT_MAXEVAL_REACHED
        else if opt.Stop_Time then
          ret := NLOPT_MAXTIME_REACHED
        else if feasible and (minf < opt.Minf_Max) then
          ret := NLOPT_MINF_MAX_REACHED;
        if ret <> NLOPT_SUCCESS then
          Break;

        Inc(k);
        if k > 1 then
          Move(xprev[0], xprevprev[0], n * SizeOf(Double));
        Move(xcur[0], xprev[0], n * SizeOf(Double));

        while True do
          begin
            { --- inner iteration: solve the approximate subproblem --- }
            dd.Rho := rho;
            dd.Count := 0;

            if no_precond then
              begin
                reti := dual_opt.Optimize_Limited(y, min_dual, 0,
                  opt.Remaining_Time);
                if (reti < 0) or (reti = NLOPT_MAXTIME_REACHED) then
                  begin
                    Result := reti;
                    Exit;
                  end;
                { Refresh xcur/gval/gcval at the final dual point: the nested
                  optimizer may stop right after its tolerance is met. }
                if model = nlopt_mma_separable then
                  Mma_Dual_Func(m, Vec_Ptr(y), nil, dd)
                else
                  CCsa_Dual_Func(m, Vec_Ptr(y), nil, dd);
              end
            else
              begin
                { Preconditioned CCSA: convex but non-separable model over the
                  intersection of the bounds and the trust region. }
                for j := 0 to n - 1 do
                  begin
                    pre_lb[j] := Max(lb[j], x[j] - sigma[j]);
                    pre_ub[j] := Min(ub[j], x[j] + sigma[j]);
                    xcur[j] := x[j];
                  end;
                ret := pre_opt.Set_Lower_Bounds(@pre_lb[0]);
                if ret < 0 then
                  begin Result := ret; Exit; end;
                ret := pre_opt.Set_Upper_Bounds(@pre_ub[0]);
                if ret < 0 then
                  begin Result := ret; Exit; end;
                reti := pre_opt.Optimize_Limited(xcur, pre_min, 0,
                  opt.Remaining_Time);
                if (reti < 0) or (reti = NLOPT_MAXTIME_REACHED) then
                  begin
                    Result := reti;
                    Exit;
                  end;
                dd.GVal := CCsa_G0(n, Vec_Ptr(xcur), nil, dd);
                CCsa_Gi(m, Vec_Ptr(dd.GcVal), n, Vec_Ptr(xcur), nil, dd);
              end;

            if verbosity > 0 then
              begin
                { Keep the reference wording: the two C sources differ here
                  ("iterations" vs "iters"), and the traces are diffed verbatim. }
                if model = nlopt_mma_separable then
                  WriteLn(Format('%s dual converged in %d iterations to g=%g:',
                    [model_name, dd.Count, dd.GVal]))
                else
                  WriteLn(Format('%s dual converged in %d iters to g=%g:',
                    [model_name, dd.Count, dd.GVal]));
                for i := 0 to Min(verbosity, m) - 1 do
                  WriteLn(Format('    %s y[%d]=%g, gc[%d]=%g',
                    [model_name, i, y[i], i, dd.GcVal[i]]));
              end;

            fcur := opt.Eval(Vec_Ptr(xcur), Vec_Ptr(dfdx_cur));
            Inc(inner_nevals);
            if opt.Stop_Forced then
              begin
                Result := NLOPT_FORCED_STOP;
                Exit;
              end;

            feasible_cur := True;
            infeasibility_cur := 0;
            new_infeasible_constraint := False;
            inner_done := dd.GVal >= fcur;

            { Constraint values and slopes at the trial point. }
            i := 0;
            for ifc := 0 to mfc - 1 do
              begin
                c := opt.Ineq_Item[ifc];
                opt.Eval_Constraint(c, Vec_Ptr(xcur), @dfcdx_cur[i * n],
                  @fcval_cur[i]);
                Inc(i, c^.m);
                if opt.Stop_Forced then
                  begin
                    Result := NLOPT_FORCED_STOP;
                    Exit;
                  end;
              end;

            i := 0;
            for ifc := 0 to mfc - 1 do
              begin
                c := opt.Ineq_Item[ifc];
                for j := 0 to c^.m - 1 do
                  begin
                    if model = nlopt_mma_separable then
                      begin
                        { MMA treats a NaN constraint as inactive both in the
                          model and in the feasibility test. }
                        if not NLOPT_Is_NaN(fcval_cur[i]) then
                          begin
                            feasible_cur := feasible_cur and
                              (fcval_cur[i] <= c^.tol[j]);
                            if not NLOPT_Is_NaN(fcval[i]) then
                              inner_done := inner_done and
                                (dd.GcVal[i] >= fcval_cur[i])
                            else if fcval_cur[i] > 0 then
                              new_infeasible_constraint := True;
                            if fcval_cur[i] > infeasibility_cur then
                              infeasibility_cur := fcval_cur[i];
                          end;
                      end
                    else
                      begin
                        { CCSA has no NaN exemption: the comparison decides. }
                        feasible_cur := feasible_cur and
                          (fcval_cur[i] <= c^.tol[j]);
                        inner_done := inner_done and
                          (dd.GcVal[i] >= fcval_cur[i]);
                        if fcval_cur[i] > infeasibility_cur then
                          infeasibility_cur := fcval_cur[i];
                      end;
                    Inc(i);
                  end;
              end;

            if (inner_maxeval > 0) and (inner_nevals = inner_maxeval) then
              inner_done := True;

            { Accept the trial point when it improves and the model has
              converged, or when it brings us closer to feasibility. }
            if ((fcur < minf) and (inner_done or feasible_cur or
                 (not feasible))) or
               ((not feasible) and (infeasibility_cur < infeasibility)) then
              begin
                if (verbosity > 0) and (not feasible_cur) then
                  WriteLn(Format('%s - using infeasible point?', [model_name]));
                dd.FVal := fcur;
                minf := fcur;
                infeasibility := infeasibility_cur;
                for i := 0 to m - 1 do
                  fcval[i] := fcval_cur[i];
                Move(xcur[0], x[0], n * SizeOf(Double));
                Move(dfdx_cur[0], dfdx[0], n * SizeOf(Double));
                if m > 0 then
                  Move(dfcdx_cur[0], dfcdx[0], m * n * SizeOf(Double));

                { A feasible point resets the dual upper bounds to infinity.
                  The comment in the C source explains why this must happen
                  only once: later trials may violate feasibility by rounding
                  errors and must not reopen the caps. }
                if infeasibility_cur = 0 then
                  begin
                    if not feasible then
                      begin
                        for i := 0 to m - 1 do
                          dual_ub[i] := Infinity;
                        ret := dual_opt.Set_Upper_Bounds(Vec_Ptr(dual_ub));
                        if ret < 0 then
                          begin Result := ret; Exit; end;
                      end;
                    feasible := True;
                  end
                else if new_infeasible_constraint then
                  feasible := False;
              end;

            if opt.Stop_Forced then
              ret := NLOPT_FORCED_STOP
            else if opt.Stop_Evals then
              ret := NLOPT_MAXEVAL_REACHED
            else if opt.Stop_Time then
              ret := NLOPT_MAXTIME_REACHED
            else if feasible and (minf < opt.Minf_Max) then
              ret := NLOPT_MINF_MAX_REACHED;
            if ret <> NLOPT_SUCCESS then
              Break;

            if inner_done then
              Break;

            { Model and reality disagree: raise the penalty weights. wval is
              the curvature accumulated by the model and scales the step. }
            if fcur > dd.GVal then
              rho := Min(10 * rho, 1.1 * (rho + (fcur - dd.GVal) / dd.WVal));
            for i := 0 to m - 1 do
              if model = nlopt_mma_separable then
                begin
                  if (not NLOPT_Is_NaN(fcval_cur[i])) and
                     (fcval_cur[i] > dd.GcVal[i]) then
                    rhoc[i] := Min(10 * rhoc[i],
                      1.1 * (rhoc[i] + (fcval_cur[i] - dd.GcVal[i]) / dd.WVal));
                end
              else if fcval_cur[i] > dd.GcVal[i] then
                rhoc[i] := Min(10 * rhoc[i],
                  1.1 * (rhoc[i] + (fcval_cur[i] - dd.GcVal[i]) / dd.WVal));

            if verbosity > 0 then
              begin
                WriteLn(Format('%s inner iteration: rho -> %g',
                  [model_name, rho]));
                for i := 0 to Min(verbosity, m) - 1 do
                  WriteLn(Format('                 %s rhoc[%d] -> %g',
                    [model_name, i, rhoc[i]]));
              end;
          end;

        if ret <> NLOPT_SUCCESS then
          Break;

        if opt.Stop_Ftol(fcur, fprev) then
          ret := NLOPT_FTOL_REACHED;
        if opt.Stop_X(Vec_Ptr(xcur), Vec_Ptr(xprev)) then
          ret := NLOPT_XTOL_REACHED;
        if ret <> NLOPT_SUCCESS then
          Break;

        { Relax the penalty weights and adapt the trust region for round k+1.
          The trust region grows or shrinks depending on the sign of the
          product of the last two accepted steps. }
        rho := Max(0.1 * rho, rhomin);
        for i := 0 to m - 1 do
          rhoc[i] := Max(0.1 * rhoc[i], rhomin);
        if verbosity > 0 then
          begin
            WriteLn(Format('%s outer iteration: rho -> %g',
              [model_name, rho]));
            for i := 0 to Min(verbosity, m) - 1 do
              WriteLn(Format('                 %s rhoc[%d] -> %g',
                [model_name, i, rhoc[i]]));
          end;
        if k > 1 then
          begin
            for j := 0 to n - 1 do
              begin
                dx2 := (xcur[j] - xprev[j]) * (xprev[j] - xprevprev[j]);
                if dx2 < 0 then
                  gam := 0.7
                else if dx2 > 0 then
                  gam := 1.2
                else
                  gam := 1.0;
                sigma[j] := sigma[j] * gam;
                if (not NLOPT_Is_Inf(ub[j])) and (not NLOPT_Is_Inf(lb[j])) then
                  begin
                    sigma[j] := Min(sigma[j], 10 * (ub[j] - lb[j]));
                    sigma[j] := Max(sigma[j], sigma_min * (ub[j] - lb[j]));
                  end;
              end;
            if verbosity > 0 then
              for j := 0 to Min(verbosity, n) - 1 do
                WriteLn(Format('                 %s sigma[%d] -> %g',
                  [model_name, j, sigma[j]]));
          end;
      end;
    Result := ret;
  finally
    if pre_opt <> nil then
      DisposeObject(pre_opt);
    if dual_opt <> nil then
      DisposeObject(dual_opt);
    dd.Free;
  end;
end;

{ ------------------------------------------------------------------------- }
{ LD_MMA entry point                                                          }
{ ------------------------------------------------------------------------- }

function NLOpt_MMA_Optimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;
begin
  Result := NLOpt_MMA_Minimize_Sub(opt, nlopt_mma_separable, x, minf);
end;

initialization
  Register_NLOPT_Algorithm(nlopt_LD_MMA, @NLOpt_MMA_Optimize);

end.
