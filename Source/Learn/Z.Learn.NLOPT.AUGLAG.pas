{ ****************************************************************************** }
{ * AUGLAG: augmented Lagrangian method                                        * }
{ *                                                                            * }
{ * Port of NLopt's auglag.c, covering the six registered algorithm numbers     * }
{ *     NLOPT_AUGLAG, NLOPT_AUGLAG_EQ,                                         * }
{ *     NLOPT_LN_AUGLAG, NLOPT_LD_AUGLAG,                                      * }
{ *     NLOPT_LN_AUGLAG_EQ, NLOPT_LD_AUGLAG_EQ.                                * }
{ *                                                                            * }
{ * The method minimizes the augmented Lagrangian                                  * }
{ *     L(x) = f(x) + 1/2 rho * sum_i (h_i(x) + lambda_i/rho)^2                 * }
{ *               + 1/2 rho * sum over (fc_i(x) > 0) of (fc_i(x)+mu_i/rho)^2     * }
{ * with a user-supplied (or defaulted) local optimizer, updates the             * }
{ * multipliers every outer iteration and multiplies rho by ten whenever the     * }
{ * infeasibility measure ICM fails to shrink by at least tau = 0.5.            * }
{ *                                                                            * }
{ * Which constraints are handled where:                                        * }
{ *   - Equality constraints are ALWAYS part of the penalty term.               * }
{ *   - Inequality constraints are part of the penalty term unless the          * }
{ *     algorithm number ends in _EQ (sub_has_fc), in which case they are        * }
{ *     forwarded to the inner optimizer as ordinary constraints.               * }
{ *                                                                            * }
{ * Deliberate deviations from the C implementation, all behaviour preserving:  * }
{ *   1. NLopt mutates the caller's local optimizer object (objective, bounds,  * }
{ *      stopval and constraint list). We work on a deep copy so that a second  * }
{ *      run, or the caller's own reuse of that object, is not corrupted.       * }
{ *   2. The default inner optimizer (LN_COBYLA / LD_MMA) is created locally    * }
{ *      instead of being stored in the parent, matching 1.                     * }
{ *   3. auglag.c prints diagnostics only when the global auglag_verbose is     * }
{ *      set, and NLopt 2.8.0 never wires that global to any option, so the     * }
{ *      C original is silent. Here the same text is emitted when the           * }
{ *      'verbosity' parameter is positive; with the default of zero the        * }
{ *      output is identical to the C original.                                 * }
{ *   4. Constraint tolerances are read through Tol_At(), which tolerates a      * }
{ *      short tol[] vector instead of reading out of bounds.                    * }
{ *                                                                            * }
{ * Evaluation accounting mirrors the C code exactly: the augmented Lagrangian   * }
{ * callback counts one evaluation per call, and the outer loop counts one more  * }
{ * for the final objective evaluation at each accepted candidate. The inner     * }
{ * optimizer's own counter is deliberately NOT merged into the parent, because  * }
{ * every inner evaluation already went through the callback above.              * }
{ ****************************************************************************** }
unit Z.Learn.NLOPT.AUGLAG;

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

{ Entry point registered for all six AUGLAG algorithm numbers. }
function NLOpt_AUGLAG_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;

implementation

type
  { State shared between the outer loop and the augmented Lagrangian callback
    that is installed on the inner optimizer. }
  TAuglag_Data = class
  public
    Parent: TNloptOpt;          { objective and constraint owner }
    Sub: TNloptOpt;             { inner optimizer, also used to relay forced stops }
    N: Integer;
    Rho: Double;                { current penalty parameter }
    PP: Integer;                { scalar dimension of the equality set }
    MM: Integer;                { scalar dimension of the penalised inequality set }
    MaxCDim: Integer;           { largest component count among penalised constraints }
    Has_Ineq_Penalty: Boolean;  { inequalities belong to the penalty term }
    Lambda: TLVec;              { PP multipliers for the equality set }
    Mu: TLVec;                  { MM multipliers for the penalised inequalities }
    Restmp: TLVec;              { MaxCDim scratch for one constraint evaluation }
    Gradtmp: TLVec;             { N * MaxCDim scratch for its gradient }
  end;

const
  { Magic parameters from Birgin & Martinez, as in auglag.c. }
  AUGLAG_TAU = 0.5;
  AUGLAG_GAMMA = 10.0;
  LAM_MIN = -1E20;
  LAM_MAX = 1E20;
  MU_MAX = 1E20;

{ The C code uses the macros MIN/MAX, i.e. "return the second argument when the
  comparison fails". Reproducing that literally keeps NaN propagation identical
  to the original instead of silently absorbing NaN into the other operand. }
function C_Min(const a, b: Double): Double;
begin
  if a < b then
    Result := a
  else
    Result := b;
end;

function C_Max(const a, b: Double): Double;
begin
  if a > b then
    Result := a
  else
    Result := b;
end;

{ Feasibility tolerance of component k. A well-formed constraint always carries
  one entry per component; the fallback keeps a hand-built record from reading
  past the end of the array. }
function Tol_At(const c: PNloptConstraint; const k: Integer): Double;
begin
  if (c <> nil) and (k >= 0) and (k <= High(c^.tol)) then
    Result := c^.tol[k]
  else
    Result := 0;
end;

{ The augmented Lagrangian objective installed on the inner optimizer.
  Mirrors the C function auglag() statement by statement. }
function Auglag_Objective(const n: Integer; const x: PLFloat;
  const grad: PLFloat; const func_data: Pointer): Double;
var
  d: TAuglag_Data;
  i, j, k, ii: Integer;
  c: PNloptConstraint;
  restmp, gradtmp: PLFloat;
  rho, hi, fci: Double;
begin
  d := TAuglag_Data(func_data);

  { The model is written against borrowed scratch buffers; with no penalised
    constraint at all they are never touched and stay nil. }
  restmp := nil;
  if d.MaxCDim > 0 then
    restmp := @d.Restmp[0];
  gradtmp := nil;
  if (grad <> nil) and (d.MaxCDim > 0) and (n > 0) then
    gradtmp := @d.Gradtmp[0];

  { rho is snapshotted, exactly like the C local variable: a rho update in the
    outer loop must not affect the evaluation that is already running. }
  rho := d.Rho;

  { The parent objective already applies the internal sign flip for
    maximisation problems, so the augmented Lagrangian stays a minimisation. }
  Result := d.Parent.Eval(x, grad);
  if d.Parent.Stop_Forced then
    begin
      d.Sub.Set_Force_Stop(True);
      Exit;
    end;

  { Equality part. }
  ii := 0;
  for i := 0 to d.Parent.Eq_Count - 1 do
    begin
      c := d.Parent.Eq_Item[i];
      d.Parent.Eval_Constraint(c, x, gradtmp, restmp);
      if d.Parent.Stop_Forced then
        begin
          d.Sub.Set_Force_Stop(True);
          Exit;
        end;
      for k := 0 to c^.m - 1 do
        begin
          hi := restmp[k] + d.Lambda[ii] / rho;
          Inc(ii);
          Result := Result + 0.5 * rho * hi * hi;
          if grad <> nil then
            for j := 0 to n - 1 do
              grad[j] := grad[j] + (rho * hi) * gradtmp[k * n + j];
        end;
    end;

  { Inequality part, only for the algorithms that keep them in the penalty. }
  if d.Has_Ineq_Penalty then
    begin
      ii := 0;
      for i := 0 to d.Parent.Ineq_Count - 1 do
        begin
          c := d.Parent.Ineq_Item[i];
          d.Parent.Eval_Constraint(c, x, gradtmp, restmp);
          if d.Parent.Stop_Forced then
            begin
              d.Sub.Set_Force_Stop(True);
              Exit;
            end;
          for k := 0 to c^.m - 1 do
            begin
              fci := restmp[k] + d.Mu[ii] / rho;
              Inc(ii);
              { Inactive (or satisfied) components contribute nothing. }
              if fci > 0 then
                begin
                  Result := Result + 0.5 * rho * fci * fci;
                  if grad <> nil then
                    for j := 0 to n - 1 do
                      grad[j] := grad[j] + (rho * fci) * gradtmp[k * n + j];
                end;
            end;
        end;
    end;
end;

{ Starting scan: objective value, total violation, feasibility and the squared
  violation con2 that seeds rho. ret is set to FORCED_STOP when the parent has
  been stopped from a callback. }
procedure Auglag_Initial_Scan(const d: TAuglag_Data; const xcur: PLFloat;
  var fcur, penalty, con2: Double; var feasible: Boolean;
  var ret: TNloptResult);
var
  i, k: Integer;
  c: PNloptConstraint;
  restmp: PLFloat;
  hi, fci: Double;
begin
  restmp := @d.Restmp[0];
  ret := NLOPT_SUCCESS;
  fcur := d.Parent.Eval(xcur, nil);
  if d.Parent.Stop_Forced then
    begin
      ret := NLOPT_FORCED_STOP;
      Exit;
    end;

  penalty := 0;
  con2 := 0;
  feasible := True;

  for i := 0 to d.Parent.Eq_Count - 1 do
    begin
      c := d.Parent.Eq_Item[i];
      d.Parent.Eval_Constraint(c, xcur, nil, restmp);
      if d.Parent.Stop_Forced then
        begin
          ret := NLOPT_FORCED_STOP;
          Exit;
        end;
      for k := 0 to c^.m - 1 do
        begin
          hi := restmp[k];
          penalty := penalty + Abs(hi);
          if Abs(hi) > Tol_At(c, k) then
            feasible := False;
          con2 := con2 + hi * hi;
        end;
    end;

  if d.Has_Ineq_Penalty then
    for i := 0 to d.Parent.Ineq_Count - 1 do
      begin
        c := d.Parent.Ineq_Item[i];
        d.Parent.Eval_Constraint(c, xcur, nil, restmp);
        if d.Parent.Stop_Forced then
          begin
            ret := NLOPT_FORCED_STOP;
            Exit;
          end;
        for k := 0 to c^.m - 1 do
          begin
            fci := restmp[k];
            if fci > 0 then
              begin
                penalty := penalty + fci;
                con2 := con2 + fci * fci;
              end;
            if fci > Tol_At(c, k) then
              feasible := False;
          end;
      end;
end;

{ Outer-iteration scan: refreshes the multipliers, the total violation, the
  feasibility flag and the infeasibility measure ICM. ret is set to
  FORCED_STOP when the parent has been stopped from a callback. }
procedure Auglag_Update_Multipliers(const d: TAuglag_Data; const xcur: PLFloat;
  var penalty, ICM: Double; var feasible: Boolean; var ret: TNloptResult);
var
  i, k, ii: Integer;
  c: PNloptConstraint;
  restmp: PLFloat;
  hi, fci, newlam, newmu, act: Double;
begin
  restmp := @d.Restmp[0];
  ret := NLOPT_SUCCESS;
  penalty := 0;
  ICM := 0;
  feasible := True;

  ii := 0;
  for i := 0 to d.Parent.Eq_Count - 1 do
    begin
      c := d.Parent.Eq_Item[i];
      d.Parent.Eval_Constraint(c, xcur, nil, restmp);
      if d.Parent.Stop_Forced then
        begin
          ret := NLOPT_FORCED_STOP;
          Exit;
        end;
      for k := 0 to c^.m - 1 do
        begin
          hi := restmp[k];
          newlam := d.Lambda[ii] + d.Rho * hi;
          penalty := penalty + Abs(hi);
          if Abs(hi) > Tol_At(c, k) then
            feasible := False;
          ICM := C_Max(ICM, Abs(hi));
          d.Lambda[ii] := C_Min(C_Max(LAM_MIN, newlam), LAM_MAX);
          Inc(ii);
        end;
    end;

  if d.Has_Ineq_Penalty then
    begin
      ii := 0;
      for i := 0 to d.Parent.Ineq_Count - 1 do
        begin
          c := d.Parent.Ineq_Item[i];
          d.Parent.Eval_Constraint(c, xcur, nil, restmp);
          if d.Parent.Stop_Forced then
            begin
              ret := NLOPT_FORCED_STOP;
              Exit;
            end;
          for k := 0 to c^.m - 1 do
            begin
              fci := restmp[k];
              newmu := d.Mu[ii] + d.Rho * fci;
              if fci > 0 then
                penalty := penalty + fci;
              if fci > Tol_At(c, k) then
                feasible := False;
              { Only the part of the violation that the multiplier cannot
                absorb enters the infeasibility measure. }
              act := C_Max(fci, -d.Mu[ii] / d.Rho);
              ICM := C_Max(ICM, Abs(act));
              d.Mu[ii] := C_Min(C_Max(0.0, newmu), MU_MAX);
              Inc(ii);
            end;
          end;
    end;
end;

function NLOpt_AUGLAG_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;
var
  n, i, eq_count, ineq_count, pp, mm, max_cdim, verbose, auglag_iters: Integer;
  d: TAuglag_Data;
  sub, local: TNloptOpt;
  alg, sub_alg: TNloptAlgorithm;
  sub_has_fc: Boolean;
  sub_created: Boolean;
  c: PNloptConstraint;
  dx: TLVec;
  xcur: TLVec;
  ret, lret: TNloptResult;
  fcur, penalty, con2, ICM, prev_ICM, minf_penalty: Double;
  feasible, minf_feasible: Boolean;
begin
  n := opt.N;
  alg := opt.Get_Algorithm;

  if Length(x) <> n then
    Exit(NLOPT_INVALID_ARGS);
  if n = 0 then
    begin
      { Optimize() intercepts zero-dimensional problems, so this is only a
        safety net for a direct call of the entry point. }
      minf := opt.Eval(nil, nil);
      Exit(NLOPT_SUCCESS);
    end;

  { _EQ variants hand the inequality constraints to the inner optimizer, the
    others keep them in the penalty term. }
  sub_has_fc := (alg = nlopt_AUGLAG_EQ) or (alg = nlopt_LN_AUGLAG_EQ) or
    (alg = nlopt_LD_AUGLAG_EQ);

  eq_count := opt.Eq_Count;
  if sub_has_fc then
    ineq_count := 0
  else
    ineq_count := opt.Ineq_Count;

  pp := 0;
  mm := 0;
  max_cdim := 0;
  for i := 0 to eq_count - 1 do
    begin
      c := opt.Eq_Item[i];
      Inc(pp, c^.m);
      if c^.m > max_cdim then
        max_cdim := c^.m;
    end;
  for i := 0 to ineq_count - 1 do
    begin
      c := opt.Ineq_Item[i];
      Inc(mm, c^.m);
      if c^.m > max_cdim then
        max_cdim := c^.m;
    end;

  { ---- inner optimizer selection (optimize.c, NLOPT_AUGLAG block) ---- }
  sub_created := False;
  sub := nil;
  local := opt.Get_Local_Optimizer;
  if local = nil then
    begin
      if (alg = nlopt_AUGLAG) or (alg = nlopt_AUGLAG_EQ) then
        begin
          opt.Set_ErrMsg('local optimizer must be specified for AUGLAG');
          Exit(NLOPT_INVALID_ARGS);
        end;
      if (alg = nlopt_LN_AUGLAG) or (alg = nlopt_LN_AUGLAG_EQ) then
        sub_alg := nlopt_LN_COBYLA
      else
        sub_alg := nlopt_LD_MMA;
      { Check availability before creating anything: an unimplemented default
        would otherwise burn the whole budget on silently failing inner runs. }
      if not Is_NLOPT_Algorithm_Available(sub_alg) then
        begin
          opt.Set_ErrMsg(Format('no local optimizer: default %s is not available',
            [NLOPT_Algorithm_To_String(sub_alg)]));
          Exit(NLOPT_FAILURE);
        end;
      sub := TNloptOpt.Create(sub_alg, n);
      sub_created := True;
      { The default inherits the parent's tolerances; nlopt_local_search_maxeval
        is -1, which TNloptOpt represents as 0 (no limit). }
      sub.Set_Ftol_Rel(opt.Ftol_Rel);
      sub.Set_Ftol_Abs(opt.Ftol_Abs);
      sub.Set_Xtol_Rel(opt.Xtol_Rel);
      if opt.Xtol_Abs_Ptr <> nil then
        sub.Set_Xtol_Abs(opt.Xtol_Abs_Ptr);
    end
  else
    begin
      if not Is_NLOPT_Algorithm_Available(local.Get_Algorithm) then
        begin
          opt.Set_ErrMsg(Format('no local optimizer: %s is not available',
            [NLOPT_Algorithm_To_String(local.Get_Algorithm)]));
          Exit(NLOPT_FAILURE);
        end;
      { Work on a copy: auglag.c rewrites the caller's object in place. }
      sub := local.Clone;
      sub_created := True;
    end;

  d := TAuglag_Data.Create;
  try
    d.Parent := opt;
    d.Sub := sub;
    d.N := n;
    d.PP := pp;
    d.MM := mm;
    d.MaxCDim := max_cdim;
    d.Has_Ineq_Penalty := not sub_has_fc;
    SetLength(d.Lambda, pp);
    SetLength(d.Mu, mm);
    SetLength(d.Restmp, max_cdim);
    SetLength(d.Gradtmp, n * max_cdim);
    for i := 0 to pp - 1 do
      d.Lambda[i] := 0;
    for i := 0 to mm - 1 do
      d.Mu[i] := 0;
    for i := 0 to n * max_cdim - 1 do
      d.Gradtmp[i] := 0;

    { ---- install the augmented Lagrangian on the inner optimizer ---- }
    ret := sub.Set_Min_Objective(@Auglag_Objective, d);
    if ret < 0 then
      begin
        opt.Set_ErrMsg('failed to install the augmented Lagrangian objective');
        Exit(ret);
      end;
    ret := sub.Set_Lower_Bounds(opt.Lower_Bounds_Ptr);
    if ret < 0 then
      begin
        opt.Set_ErrMsg('failed to copy the lower bounds to the inner optimizer');
        Exit(ret);
      end;
    ret := sub.Set_Upper_Bounds(opt.Upper_Bounds_Ptr);
    if ret < 0 then
      begin
        opt.Set_ErrMsg('failed to copy the upper bounds to the inner optimizer');
        Exit(ret);
      end;
    { Without any penalised constraint the inner problem is the user's own
      problem, so the parent stopval may terminate it directly. }
    if (ineq_count = 0) and (eq_count = 0) then
      ret := sub.Set_Stopval(opt.Minf_Max)
    else
      ret := sub.Set_Stopval(NegInfinity);
    if ret < 0 then
      begin
        opt.Set_ErrMsg('failed to set the inner stopval');
        Exit(ret);
      end;
    ret := sub.Remove_Inequality_Constraints;
    if ret < 0 then
      begin
        opt.Set_ErrMsg('failed to clear the inner inequality constraints');
        Exit(ret);
      end;
    ret := sub.Remove_Equality_Constraints;
    if ret < 0 then
      begin
        opt.Set_ErrMsg('failed to clear the inner equality constraints');
        Exit(ret);
      end;
    if sub_has_fc then
      for i := 0 to opt.Ineq_Count - 1 do
        begin
          c := opt.Ineq_Item[i];
          if Assigned(c^.f) then
            ret := sub.Add_Inequality_Constraint(c^.f, c^.f_data, Tol_At(c, 0))
          else
            ret := sub.Add_Inequality_MConstraint(c^.m, c^.mf, c^.f_data, c^.tol);
          if ret < 0 then
            begin
              { The inner optimizer refused the constraint, e.g. because its own    }
              { algorithm cannot handle inequalities; report which one failed.    }
              opt.Set_ErrMsg(Format('failed to forward inequality constraint %d ' +
                'to the inner optimizer: %s', [i, sub.Get_ErrMsg]));
              Exit(ret);
            end;
        end;
    if opt.Has_Initial_Step then
      begin
        dx := opt.Get_Initial_Step_Vec(opt.Lower_Bounds_Ptr);
        sub.Set_Initial_Step_Vec(dx);
      end;

    verbose := Trunc(opt.Get_Param('verbosity', 0));
    if verbose < 0 then
      verbose := 0;

    SetLength(xcur, n);
    Move(x[0], xcur[0], n * SizeOf(Double));

    minf := Infinity;
    minf_penalty := Infinity;
    minf_feasible := False;
    ICM := Infinity;
    d.Rho := 1;

    { ---- starting rho suggested by Birgin & Martinez ---- }
    if (eq_count > 0) or (ineq_count > 0) then
      begin
        Auglag_Initial_Scan(d, @xcur[0], fcur, penalty, con2, feasible, ret);
        if ret < 0 then
          Exit(ret);
        minf := fcur;
        minf_penalty := penalty;
        minf_feasible := feasible;
        if con2 > 0 then
          d.Rho := C_Max(1E-6, C_Min(10, 2 * Abs(minf) / con2))
        else
          d.Rho := 10;
      end;

    if verbose > 0 then
      begin
        Write(Format('auglag: initial rho=%g%s', [d.Rho, sLineBreak]));
        Write('auglag initial lambda=');
        for i := 0 to pp - 1 do
          Write(Format(' %g', [d.Lambda[i]]));
        Write(Format('%sauglag initial mu = ', [sLineBreak]));
        for i := 0 to mm - 1 do
          Write(Format(' %g', [d.Mu[i]]));
        Write(sLineBreak);
      end;

    auglag_iters := 0;
    ret := NLOPT_SUCCESS;

    while True do
      begin
        prev_ICM := ICM;

        { The inner run may only use the part of the parent budget that is
          still available; a non-positive limit means "unlimited". }
        lret := sub.Optimize_Limited(xcur, fcur,
          opt.Max_Eval - opt.Get_Num_Evals, opt.Remaining_Time);
        ret := lret;
        if verbose > 0 then
          WriteLn(Format('auglag: subopt return code %d', [lret]));
        if lret < 0 then
          begin
            { Surface the reason the inner run failed; otherwise a nested error    }
            { shows up here as a bare FAILURE with no explanation.                  }
            if sub.Get_ErrMsg <> '' then
              opt.Set_ErrMsg(sub.Get_ErrMsg);
            Break;
          end;

        { The inner evaluations were already counted by the callback, so only
          this extra objective evaluation is added here. }
        fcur := opt.Eval(@xcur[0], nil);
        if opt.Stop_Forced then
          begin
            ret := NLOPT_FORCED_STOP;
            Break;
          end;
        if verbose > 0 then
          WriteLn(Format('auglag: fcur = %g', [fcur]));

        Auglag_Update_Multipliers(d, @xcur[0], penalty, ICM, feasible, ret);
        if ret < 0 then
          Break;
        if ICM > AUGLAG_TAU * prev_ICM then
          d.Rho := d.Rho * AUGLAG_GAMMA;

        Inc(auglag_iters);
        if verbose > 0 then
          begin
            if feasible then
              Write(Format('auglag %d: ICM=%g (feasible), rho=%g%s',
                [auglag_iters, ICM, d.Rho, sLineBreak]))
            else
              Write(Format('auglag %d: ICM=%g (not feasible), rho=%g%s',
                [auglag_iters, ICM, d.Rho, sLineBreak]));
            Write('auglag lambda=');
            for i := 0 to pp - 1 do
              Write(Format(' %g', [d.Lambda[i]]));
            Write(Format('%sauglag %d: mu = ',
              [sLineBreak, auglag_iters]));
            for i := 0 to mm - 1 do
              Write(Format(' %g', [d.Mu[i]]));
            Write(sLineBreak);
          end;

        { Accept a new incumbent when it beats the previous one either by
          feasibility or by the amount of violation. }
        if (feasible and ((not minf_feasible) or (penalty < minf_penalty) or
          (fcur < minf))) or ((not minf_feasible) and (penalty < minf_penalty))
        then
          begin
            ret := NLOPT_SUCCESS;
            if feasible then
              begin
                if fcur < opt.Minf_Max then
                  ret := NLOPT_STOPVAL_REACHED
                else if opt.Stop_Ftol(fcur, minf) then
                  ret := NLOPT_FTOL_REACHED
                else if opt.Stop_X(@xcur[0], @x[0]) then
                  ret := NLOPT_XTOL_REACHED;
              end;
            minf := fcur;
            minf_penalty := penalty;
            minf_feasible := feasible;
            Move(xcur[0], x[0], n * SizeOf(Double));
            if ret <> NLOPT_SUCCESS then
              Break;
          end;

        if opt.Stop_Forced then
          begin
            ret := NLOPT_FORCED_STOP;
            Break;
          end;
        if opt.Stop_Evals then
          begin
            ret := NLOPT_MAXEVAL_REACHED;
            Break;
          end;
        if opt.Stop_Time then
          begin
            ret := NLOPT_MAXTIME_REACHED;
            Break;
          end;
        { A vanishing constraint violation is the augmented Lagrangian's own
          convergence criterion. }
        if ICM = 0 then
          begin
            ret := NLOPT_FTOL_REACHED;
            Break;
          end;
      end;

    Result := ret;
  finally
    if sub_created and (sub <> nil) then
      DisposeObject(sub);
    DisposeObject(d);
  end;
end;

initialization
  Register_NLOPT_Algorithm(nlopt_AUGLAG, @NLOpt_AUGLAG_Minimize);
  Register_NLOPT_Algorithm(nlopt_AUGLAG_EQ, @NLOpt_AUGLAG_Minimize);
  Register_NLOPT_Algorithm(nlopt_LN_AUGLAG, @NLOpt_AUGLAG_Minimize);
  Register_NLOPT_Algorithm(nlopt_LD_AUGLAG, @NLOpt_AUGLAG_Minimize);
  Register_NLOPT_Algorithm(nlopt_LN_AUGLAG_EQ, @NLOpt_AUGLAG_Minimize);
  Register_NLOPT_Algorithm(nlopt_LD_AUGLAG_EQ, @NLOpt_AUGLAG_Minimize);

end.
