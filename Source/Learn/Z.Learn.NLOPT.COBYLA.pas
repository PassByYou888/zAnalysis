{ ****************************************************************************** }
{ * COBYLA: constrained optimization by linear approximations (NLOPT_LN_COBYLA) * }
{ *                                                                            * }
{ * Faithful Pascal port of NLopt's cobyla.c (Powell's COBYLA2), including the  * }
{ * NLopt wrapper that adds bound constraints and rescaling, and the trstlp     * }
{ * trust-region subproblem solver.                                            * }
{ *                                                                            * }
{ * Inequality constraints are passed to COBYLA as "-c(x) >= 0", equality      * }
{ * constraints turn into two inequalities, and every finite bound becomes an  * }
{ * extra linear constraint. All optimiser space is 1-based, mirroring the     * }
{ * original Fortran/C indexing, so each index maps directly onto the C code.  * }
{ ****************************************************************************** }
unit Z.Learn.NLOPT.COBYLA;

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

{ Entry point registered as nlopt_LN_COBYLA. }
function NLOpt_COBYLA_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;

implementation

type
  TIntVec = array of Integer;

  { Everything the objective/constraint wrapper needs. All vectors are
    1-based except Scale, which mirrors the 0-based C array. }
  TFuncWrapState = record
    Owner: TNloptOpt;
    XTmp: TLVec;        // scaled-then-unscaled trial point, 1..n
    CVal: TLVec;        // scratch for one (possibly vector) constraint
    LB, UB: TLVec;      // rescaled bounds, 1..n
    Con_Tol: TLVec;     // per-constraint tolerance, 1..m
    Scale: TLVec;       // 0..n-1
    M_Orig, P: Integer;
  end;

const
  { Deterministic linear congruential generator used for the "simplex"
    steps, exactly as in NLopt (fixed seed derived from n and m). }
  LCG_A = 1103515245;
  LCG_C = 12345;

function Lcg_URand(var seed: Cardinal; const a, b: Double): Double;
begin
  { 32-bit wrap-around arithmetic without relying on overflow flags. }
  seed := Cardinal((Int64(seed) * LCG_A + LCG_C) and $FFFFFFFF);
  Result := a + seed * (b - a) / 4294967295.0;
end;

{ Evaluates the objective and all constraints for COBYLA.
  Returns 0 normally, 1 when the user requested a forced stop. }
function Func_Wrap(const ni, mi: Integer; var x: TLVec; var f: Double;
  var con: TLVec; var s: TFuncWrapState): Integer;
var
  n, i, j, k: Integer;
  c: PNloptConstraint;
begin
  n := ni;
  { NLopt guarantees that the user objective is never called outside the
    bounds, so clamp in the scaled space and then unscale. }
  for j := 1 to n do
    begin
      if x[j] < s.LB[j] then
        s.XTmp[j] := s.LB[j]
      else if x[j] > s.UB[j] then
        s.XTmp[j] := s.UB[j]
      else
        s.XTmp[j] := x[j];
      s.XTmp[j] := s.XTmp[j] * s.Scale[j - 1];
    end;

  f := s.Owner.Eval(@s.XTmp[1], nil);
  if s.Owner.Stop_Forced then
    Exit(1);

  i := 1;
  for j := 0 to s.M_Orig - 1 do
    begin
      c := s.Owner.Ineq_Item[j];
      s.Owner.Eval_Constraint(c, @s.XTmp[1], nil, @s.CVal[1]);
      if s.Owner.Stop_Forced then
        Exit(1);
      { COBYLA wants constraints in the form c(x) >= 0, NLopt stores them as
        c(x) <= 0, hence the sign flip. }
      for k := 0 to c^.m - 1 do
        con[i + k] := -s.CVal[k + 1];
      i := i + c^.m;
    end;

  for j := 0 to s.P - 1 do
    begin
      c := s.Owner.Eq_Item[j];
      s.Owner.Eval_Constraint(c, @s.XTmp[1], nil, @s.CVal[1]);
      if s.Owner.Stop_Forced then
        Exit(1);
      { An equality h(x) = 0 becomes h >= 0 and -h >= 0. }
      for k := 0 to c^.m - 1 do
        begin
          con[i + k] := s.CVal[k + 1];
          con[i + c^.m + k] := -s.CVal[k + 1];
        end;
      i := i + 2 * c^.m;
    end;

  { Explicit linear bound constraints; x is still in the scaled space. }
  for j := 1 to n do
    begin
      if not NLOPT_Is_Inf(s.LB[j]) then
        begin
          con[i] := x[j] - s.LB[j];
          Inc(i);
        end;
      if not NLOPT_Is_Inf(s.UB[j]) then
        begin
          con[i] := s.UB[j] - x[j];
          Inc(i);
        end;
    end;

  Result := 0;
end;

{ trstlp: computes the step dx inside the trust region of radius rho that
  first removes the largest constraint violation and then, with the remaining
  freedom, reduces the linearised objective. All vectors are 1-based. }
function Trstlp(const n, m: Integer; var a: TLVec; var b: TLVec;
  var rho: Double; var dx: TLVec; var ifull: Integer; var iact: TIntVec;
  var z__, zdota, vmultc, sdirn, dxnew, vmultd: TLVec): TNloptResult;
label
  60, 70, 100, 130, 170, 210, 260, 270, 320, 340, 390, 480, 490, 500;
var
  alpha, tempa, beta, optnew, stpful, sum, tot, acca, accb: Double;
  ratio, vsave, zdotv, zdotw, dd, sd, sp, ss, resold: Double;
  zdvabs, zdwabs, sumabs, resmax, optold, spabs, temp, step: Double;
  icount, i, j, k, isave, kk, kl, kp, kw, nact, icon, mcon, nactx: Integer;
begin
  ifull := 1;
  mcon := m;
  nact := 0;
  icon := 0;
  resold := 0;
  resmax := 0;

  { Initialize Z to the identity and DX to zero. }
  for i := 1 to n do
    begin
      for j := 1 to n do
        z__[i + j * n] := 0;
      z__[i + i * n] := 1;
      dx[i] := 0;
    end;

  if m >= 1 then
    begin
      for k := 1 to m do
        if b[k] > resmax then
          begin
            resmax := b[k];
            icon := k;
          end;
      for k := 1 to m do
        begin
          iact[k] := k;
          vmultc[k] := resmax - b[k];
        end;
    end;

  if resmax = 0 then
    goto 480;
  for i := 1 to n do
    sdirn[i] := 0;

  { Stage one: reduce the largest constraint violation. }
60:
  optold := 0;
  icount := 0;
70:
  if mcon = m then
    optnew := resmax
  else
    begin
      optnew := 0;
      for i := 1 to n do
        optnew := optnew - dx[i] * a[i + mcon * n];
    end;
  if (icount = 0) or (optnew < optold) then
    begin
      optold := optnew;
      nactx := nact;
      icount := 3;
    end
  else if nact > nactx then
    begin
      nactx := nact;
      icount := 3;
    end
  else
    begin
      Dec(icount);
      if icount = 0 then
        goto 490;
    end;

  if icon <= nact then
    goto 260;

  { Add constraint number IACT(ICON) to the active set. }
  kk := iact[icon];
  for i := 1 to n do
    dxnew[i] := a[i + kk * n];
  tot := 0;
  k := n;
100:
  if k > nact then
    begin
      sp := 0;
      spabs := 0;
      for i := 1 to n do
        begin
          temp := z__[i + k * n] * dxnew[i];
          sp := sp + temp;
          spabs := spabs + Abs(temp);
        end;
      acca := spabs + Abs(sp) * 0.1;
      accb := spabs + Abs(sp) * 0.2;
      if (spabs >= acca) or (acca >= accb) then
        sp := 0;
      if tot = 0 then
        tot := sp
      else
        begin
          kp := k + 1;
          temp := Sqrt(sp * sp + tot * tot);
          alpha := sp / temp;
          beta := tot / temp;
          tot := temp;
          for i := 1 to n do
            begin
              temp := alpha * z__[i + k * n] + beta * z__[i + kp * n];
              z__[i + kp * n] := alpha * z__[i + kp * n] - beta * z__[i + k * n];
              z__[i + k * n] := temp;
            end;
        end;
      Dec(k);
      goto 100;
    end;

  if tot <> 0 then
    begin
      Inc(nact);
      zdota[nact] := tot;
      vmultc[icon] := vmultc[nact];
      vmultc[nact] := 0;
      goto 210;
    end;

  { A deletion is needed because the new gradient is linearly dependent on
    the active ones. Determine the multipliers and the constraint to drop. }
  ratio := -1;
  k := nact;
130:
  zdotv := 0;
  zdvabs := 0;
  for i := 1 to n do
    begin
      temp := z__[i + k * n] * dxnew[i];
      zdotv := zdotv + temp;
      zdvabs := zdvabs + Abs(temp);
    end;
  acca := zdvabs + Abs(zdotv) * 0.1;
  accb := zdvabs + Abs(zdotv) * 0.2;
  if (zdvabs < acca) and (acca < accb) then
    begin
      temp := zdotv / zdota[k];
      if (temp > 0) and (iact[k] <= m) then
        begin
          tempa := vmultc[k] / temp;
          if (ratio < 0) or (tempa < ratio) then
            ratio := tempa;
        end;
      if k >= 2 then
        begin
          kw := iact[k];
          for i := 1 to n do
            dxnew[i] := dxnew[i] - temp * a[i + kw * n];
        end;
      vmultd[k] := temp;
    end
  else
    vmultd[k] := 0;
  Dec(k);
  if k > 0 then
    goto 130;
  if ratio < 0 then
    goto 490;

  for k := 1 to nact do
    vmultc[k] := Max(0.0, vmultc[k] - ratio * vmultd[k]);

  { Move the constraint to be replaced to the end of the active list. }
  if icon < nact then
    begin
      isave := iact[icon];
      vsave := vmultc[icon];
      k := icon;
170:
      kp := k + 1;
      kw := iact[kp];
      sp := 0;
      for i := 1 to n do
        sp := sp + z__[i + k * n] * a[i + kw * n];
      temp := Sqrt(sp * sp + zdota[kp] * zdota[kp]);
      alpha := zdota[kp] / temp;
      beta := sp / temp;
      zdota[kp] := alpha * zdota[k];
      zdota[k] := temp;
      for i := 1 to n do
        begin
          temp := alpha * z__[i + kp * n] + beta * z__[i + k * n];
          z__[i + kp * n] := alpha * z__[i + k * n] - beta * z__[i + kp * n];
          z__[i + k * n] := temp;
        end;
      iact[k] := kw;
      vmultc[k] := vmultc[kp];
      k := kp;
      if k < nact then
        goto 170;
      iact[k] := isave;
      vmultc[k] := vsave;
    end;
  temp := 0;
  for i := 1 to n do
    temp := temp + z__[i + nact * n] * a[i + kk * n];
  if temp = 0 then
    goto 490;
  zdota[nact] := temp;
  vmultc[icon] := 0;
  vmultc[nact] := ratio;

210:
  iact[icon] := iact[nact];
  iact[nact] := kk;
  { In stage two the objective row must stay the last active constraint. }
  if (mcon > m) and (kk <> mcon) then
    begin
      k := nact - 1;
      sp := 0;
      for i := 1 to n do
        sp := sp + z__[i + k * n] * a[i + kk * n];
      temp := Sqrt(sp * sp + zdota[nact] * zdota[nact]);
      alpha := zdota[nact] / temp;
      beta := sp / temp;
      zdota[nact] := alpha * zdota[k];
      zdota[k] := temp;
      for i := 1 to n do
        begin
          temp := alpha * z__[i + nact * n] + beta * z__[i + k * n];
          z__[i + nact * n] := alpha * z__[i + k * n] - beta * z__[i + nact * n];
          z__[i + k * n] := temp;
        end;
      iact[nact] := iact[k];
      iact[k] := kk;
      temp := vmultc[k];
      vmultc[k] := vmultc[nact];
      vmultc[nact] := temp;
    end;

  if mcon > m then
    goto 320;
  kk := iact[nact];
  temp := 0;
  for i := 1 to n do
    temp := temp + sdirn[i] * a[i + kk * n];
  temp := temp - 1;
  temp := temp / zdota[nact];
  for i := 1 to n do
    sdirn[i] := sdirn[i] - temp * z__[i + nact * n];
  goto 340;

260:
  { Delete the constraint with index IACT(ICON). }
  if icon < nact then
    begin
      isave := iact[icon];
      vsave := vmultc[icon];
      k := icon;
270:
      kp := k + 1;
      kk := iact[kp];
      sp := 0;
      for i := 1 to n do
        sp := sp + z__[i + k * n] * a[i + kk * n];
      temp := Sqrt(sp * sp + zdota[kp] * zdota[kp]);
      alpha := zdota[kp] / temp;
      beta := sp / temp;
      zdota[kp] := alpha * zdota[k];
      zdota[k] := temp;
      for i := 1 to n do
        begin
          temp := alpha * z__[i + kp * n] + beta * z__[i + k * n];
          z__[i + kp * n] := alpha * z__[i + k * n] - beta * z__[i + kp * n];
          z__[i + k * n] := temp;
        end;
      iact[k] := kk;
      vmultc[k] := vmultc[kp];
      k := kp;
      if k < nact then
        goto 270;
      iact[k] := isave;
      vmultc[k] := vsave;
    end;
  Dec(nact);

  if mcon > m then
    goto 320;
  temp := 0;
  for i := 1 to n do
    temp := temp + sdirn[i] * z__[i + (nact + 1) * n];
  for i := 1 to n do
    sdirn[i] := sdirn[i] - temp * z__[i + (nact + 1) * n];
  goto 340;

320:
  { Next search direction of stage two. }
  temp := 1.0 / zdota[nact];
  for i := 1 to n do
    sdirn[i] := temp * z__[i + nact * n];

340:
  { Step to the trust-region boundary, or the step that zeroes RESMAX. }
  dd := rho * rho;
  sd := 0;
  ss := 0;
  for i := 1 to n do
    begin
      if Abs(dx[i]) >= rho * 1E-6 then
        dd := dd - dx[i] * dx[i];
      sd := sd + dx[i] * sdirn[i];
      ss := ss + sdirn[i] * sdirn[i];
    end;
  if dd <= 0 then
    goto 490;
  temp := Sqrt(ss * dd);
  if Abs(sd) >= temp * 1E-6 then
    temp := Sqrt(ss * dd + sd * sd);
  stpful := dd / (temp + sd);
  step := stpful;
  if mcon = m then
    begin
      acca := step + resmax * 0.1;
      accb := step + resmax * 0.2;
      if (step >= acca) or (acca >= accb) then
        goto 480;
      step := Min(step, resmax);
    end;
  if NLOPT_Is_Inf(step) then
    Exit(NLOPT_ROUNDOFF_LIMITED);

  for i := 1 to n do
    dxnew[i] := dx[i] + step * sdirn[i];
  if mcon = m then
    begin
      resold := resmax;
      resmax := 0;
      for k := 1 to nact do
        begin
          kk := iact[k];
          temp := b[kk];
          for i := 1 to n do
            temp := temp - a[i + kk * n] * dxnew[i];
          resmax := Max(resmax, temp);
        end;
    end;

  { Multipliers that would occur at DXNEW, with a rounding-error guard. }
  k := nact;
390:
  zdotw := 0;
  zdwabs := 0;
  for i := 1 to n do
    begin
      temp := z__[i + k * n] * dxnew[i];
      zdotw := zdotw + temp;
      zdwabs := zdwabs + Abs(temp);
    end;
  acca := zdwabs + Abs(zdotw) * 0.1;
  accb := zdwabs + Abs(zdotw) * 0.2;
  if (zdwabs >= acca) or (acca >= accb) then
    zdotw := 0;
  vmultd[k] := zdotw / zdota[k];
  if k >= 2 then
    begin
      kk := iact[k];
      for i := 1 to n do
        dxnew[i] := dxnew[i] - vmultd[k] * a[i + kk * n];
      Dec(k);
      goto 390;
    end;
  if mcon > m then
    vmultd[nact] := Max(0.0, vmultd[nact]);

  for i := 1 to n do
    dxnew[i] := dx[i] + step * sdirn[i];
  if mcon > nact then
    begin
      kl := nact + 1;
      for k := kl to mcon do
        begin
          kk := iact[k];
          sum := resmax - b[kk];
          sumabs := resmax + Abs(b[kk]);
          for i := 1 to n do
            begin
              temp := a[i + kk * n] * dxnew[i];
              sum := sum + temp;
              sumabs := sumabs + Abs(temp);
            end;
          acca := sumabs + Abs(sum) * 0.1;
          accb := sumabs + Abs(sum) * 0.2;
          if (sumabs >= acca) or (acca >= accb) then
            sum := 0;
          vmultd[k] := sum;
        end;
    end;

  { Fraction of the step that keeps all multipliers nonnegative. }
  ratio := 1;
  icon := 0;
  for k := 1 to mcon do
    if vmultd[k] < 0 then
      begin
        temp := vmultc[k] / (vmultc[k] - vmultd[k]);
        if temp < ratio then
          begin
            ratio := temp;
            icon := k;
          end;
      end;

  temp := 1 - ratio;
  for i := 1 to n do
    dx[i] := temp * dx[i] + ratio * dxnew[i];
  for k := 1 to mcon do
    vmultc[k] := Max(0.0, temp * vmultc[k] + ratio * vmultd[k]);
  if mcon = m then
    resmax := resold + ratio * (resmax - resold);

  if icon > 0 then
    goto 70;
  if step = stpful then
    goto 500;

480:
  { Switch to stage two: the objective becomes the last constraint. }
  mcon := m + 1;
  icon := mcon;
  iact[mcon] := mcon;
  vmultc[mcon] := 0;
  goto 60;

490:
  if mcon = m then
    goto 480;
  ifull := 0;

500:
  Result := NLOPT_SUCCESS;
end;

{ cobylb: the main COBYLA iteration. Keeps the best vertex of the simplex in
  the last column of SIM / DATMAT. }
function Cobylb(const n, m, mpp: Integer; var x: TLVec; var minf: Double;
  const rhobeg, rhoend: Double; const opt: TNloptOpt;
  const lb, ub: TLVec; var con, sim, simi, datmat, a, vsig, veta, sigbar,
  dx, wtemp: TLVec; var iact: TIntVec; var state: TFuncWrapState;
  var z__, zdota, vmultc, sdirn, dxnew, vmultd: TLVec): TNloptResult;
label
  40, 130, 140, 370, 440, 550, 600, 620;
var
  alpha, beta, gamma_, delta, rho, parmu: Double;
  temp, rhocur, xi: Double;
  cmin, cmax, cvmaxm, dxsign, prerem, edgmax, pareta, prerec: Double;
  phimin, parsig, phi, sum, ratio, vmold, vmnew, error, resmax: Double;
  cvmaxp, resnew, trured, wsig, f, weta, tempa, denom, barmu: Double;
  fbest: Double;
  i, j, k, l, mp, np, ibrnch, nbest, ifull, jdrop, iflag: Integer;
  seed: Cardinal;
  feasible: Boolean;
  rc: TNloptResult;
begin
  np := n + 1;
  mp := m + 1;
  alpha := 0.25;
  beta := 2.1;
  gamma_ := 0.5;
  delta := 1.1;
  rho := rhobeg;
  parmu := 0;
  minf := Infinity;
  seed := Cardinal(n + m);

  { Initial simplex: the last column holds the current best point, the
    preceding columns hold the displacements of the other vertices. }
  for i := 1 to n do
    begin
      sim[i + np * n] := x[i];
      for j := 1 to n do
        begin
          sim[i + j * n] := 0;
          simi[i + j * n] := 0;
        end;
      rhocur := rho;
      { Keep the initial step inside the bounds. }
      if x[i] + rhocur > ub[i] then
        begin
          if x[i] - rhocur >= lb[i] then
            rhocur := -rhocur
          else if ub[i] - x[i] > x[i] - lb[i] then
            rhocur := 0.5 * (ub[i] - x[i])
          else
            rhocur := 0.5 * (x[i] - lb[i]);
        end;
      sim[i + i * n] := rhocur;
      simi[i + i * n] := 1.0 / rhocur;
    end;
  jdrop := np;
  ibrnch := 0;
  ifull := 0;
  iflag := 1;
  rc := NLOPT_SUCCESS;

40:
  { Stopping checks precede each function evaluation. }
  if opt.Stop_Forced then
    rc := NLOPT_FORCED_STOP
  else if opt.Get_Num_Evals > 0 then
    begin
      if opt.Stop_Evals then
        rc := NLOPT_MAXEVAL_REACHED
      else if opt.Stop_Time then
        rc := NLOPT_MAXTIME_REACHED;
    end;
  if rc <> NLOPT_SUCCESS then
    goto 600;

  if Func_Wrap(n, m, x, f, con, state) <> 0 then
    begin
      rc := NLOPT_FORCED_STOP;
      goto 600;
    end;

  resmax := 0;
  feasible := True;
  if m > 0 then
    for k := 1 to m do
      begin
        resmax := Max(resmax, -con[k]);
        if -con[k] > state.Con_Tol[k] then
          feasible := False;
      end;

  { Stopval applies only to a feasible point. }
  if (f < opt.Minf_Max) and feasible then
    begin
      rc := NLOPT_STOPVAL_REACHED;
      goto 620;
    end;

  con[mp] := f;
  con[mpp] := resmax;
  if ibrnch = 1 then
    goto 440;

  { Store the new values in the column of DATMAT owned by this vertex. }
  for k := 1 to mpp do
    datmat[k + jdrop * mpp] := con[k];
  if opt.Get_Num_Evals > np then
    goto 130;

  { Still building the initial simplex: if the new vertex beats the current
    best one, exchange them. }
  if jdrop <= n then
    begin
      if datmat[mp + np * mpp] <= f then
        x[jdrop] := sim[jdrop + np * n]
      else
        begin
          rhocur := x[jdrop] - sim[jdrop + np * n];
          sim[jdrop + np * n] := x[jdrop];
          for k := 1 to mpp do
            begin
              datmat[k + jdrop * mpp] := datmat[k + np * mpp];
              datmat[k + np * mpp] := con[k];
            end;
          for k := 1 to jdrop do
            begin
              sim[jdrop + k * n] := -rhocur;
              temp := 0;
              for i := k to jdrop do
                temp := temp - simi[i + k * n];
              simi[jdrop + k * n] := temp;
            end;
        end;
    end;
  if opt.Get_Num_Evals <= n then
    begin
      jdrop := opt.Get_Num_Evals;
      x[jdrop] := x[jdrop] + sim[jdrop + jdrop * n];
      goto 40;
    end;

130:
  ibrnch := 1;

140:
  { Identify the best vertex of the current simplex (merit function). }
  phimin := datmat[mp + np * mpp] + parmu * datmat[mpp + np * mpp];
  nbest := np;
  for j := 1 to n do
    begin
      temp := datmat[mp + j * mpp] + parmu * datmat[mpp + j * mpp];
      if temp < phimin then
        begin
          nbest := j;
          phimin := temp;
        end
      else if (temp = phimin) and (parmu = 0) then
        begin
          if datmat[mpp + j * mpp] < datmat[mpp + nbest * mpp] then
            nbest := j;
        end;
    end;

  { Switch the best vertex into pole position. }
  if nbest <= n then
    begin
      for i := 1 to mpp do
        begin
          temp := datmat[i + np * mpp];
          datmat[i + np * mpp] := datmat[i + nbest * mpp];
          datmat[i + nbest * mpp] := temp;
        end;
      for i := 1 to n do
        begin
          temp := sim[i + nbest * n];
          sim[i + nbest * n] := 0;
          sim[i + np * n] := sim[i + np * n] + temp;
          tempa := 0;
          for k := 1 to n do
            begin
              sim[i + k * n] := sim[i + k * n] - temp;
              tempa := tempa - simi[k + i * n];
            end;
          simi[nbest + i * n] := tempa;
        end;
    end;

  { Bail out if SIMI is a poor inverse of the leading block of SIM. }
  error := 0;
  for i := 1 to n do
    for j := 1 to n do
      begin
        temp := 0;
        if i = j then
          temp := temp - 1;
        for k := 1 to n do
          if sim[k + j * n] <> 0 then
            temp := temp + simi[i + k * n] * sim[k + j * n];
        error := Max(error, Abs(temp));
      end;
  if error > 0.1 then
    begin
      opt.Set_ErrMsg(Format('COBYLA: rounding errors are becoming damaging (%g)',
        [error]));
      rc := NLOPT_ROUNDOFF_LIMITED;
      goto 600;
    end;

  { Linear approximations: column MP of A holds minus the objective gradient. }
  for k := 1 to mp do
    begin
      con[k] := -datmat[k + np * mpp];
      for j := 1 to n do
        wtemp[j] := datmat[k + j * mpp] + con[k];
      for i := 1 to n do
        begin
          temp := 0;
          for j := 1 to n do
            temp := temp + wtemp[j] * simi[j + i * n];
          if k = mp then
            temp := -temp;
          a[i + k * n] := temp;
        end;
    end;

  { Sigma / eta acceptability test of the simplex. }
  iflag := 1;
  parsig := alpha * rho;
  pareta := beta * rho;
  for j := 1 to n do
    begin
      wsig := 0;
      weta := 0;
      for i := 1 to n do
        begin
          wsig := wsig + Sqr(simi[j + i * n]);
          weta := weta + Sqr(sim[i + j * n]);
        end;
      vsig[j] := 1.0 / Sqrt(wsig);
      veta[j] := Sqrt(weta);
      if (vsig[j] < parsig) or (veta[j] > pareta) then
        iflag := 0;
    end;

  if (ibrnch = 1) or (iflag = 1) then
    goto 370;

  { Choose the vertex to drop in order to improve acceptability. }
  jdrop := 0;
  temp := pareta;
  for j := 1 to n do
    if veta[j] > temp then
      begin
        jdrop := j;
        temp := veta[j];
      end;
  if jdrop = 0 then
    for j := 1 to n do
      if vsig[j] < temp then
        begin
          jdrop := j;
          temp := vsig[j];
        end;

  { Step to the new vertex, with sign chosen by the merit function. }
  temp := gamma_ * rho * vsig[jdrop];
  for i := 1 to n do
    dx[i] := temp * simi[jdrop + i * n];
  cvmaxp := 0;
  cvmaxm := 0;
  sum := 0;
  for k := 1 to mp do
    begin
      sum := 0;
      for i := 1 to n do
        sum := sum + a[i + k * n] * dx[i];
      if k < mp then
        begin
          temp := datmat[k + np * mpp];
          cvmaxp := Max(cvmaxp, -sum - temp);
          cvmaxm := Max(cvmaxm, sum - temp);
        end;
    end;
  dxsign := 1;
  if parmu * (cvmaxp - cvmaxm) > sum + sum then
    dxsign := -1;

  { Update SIM and SIMI, then move to the next vertex. }
  temp := 0;
  for i := 1 to n do
    begin
      { Simplex steps are pseudo-randomised to avoid accidental dependency
        between the vertices, as in NLopt. }
      dx[i] := dxsign * dx[i] * Lcg_URand(seed, 0.01, 1);
      xi := sim[i + np * n];
      repeat
        if xi + dx[i] > ub[i] then
          dx[i] := -dx[i];
        if xi + dx[i] < lb[i] then
          begin
            if xi - dx[i] <= ub[i] then
              begin
                dx[i] := -dx[i];
                Break;
              end
            else
              begin
                dx[i] := dx[i] * 0.5;
                Continue;
              end;
          end;
        Break;
      until False;
      sim[i + jdrop * n] := dx[i];
      temp := temp + simi[jdrop + i * n] * dx[i];
    end;
  for i := 1 to n do
    simi[jdrop + i * n] := simi[jdrop + i * n] / temp;
  for j := 1 to n do
    begin
      if j <> jdrop then
        begin
          temp := 0;
          for i := 1 to n do
            temp := temp + simi[j + i * n] * dx[i];
          for i := 1 to n do
            simi[j + i * n] := simi[j + i * n] - temp * simi[jdrop + i * n];
        end;
      x[j] := sim[j + np * n] + dx[j];
    end;
  goto 40;

370:
  { Trust-region step from the current pole point. }
  rc := Trstlp(n, m, a, con, rho, dx, ifull, iact, z__, zdota, vmultc,
    sdirn, dxnew, vmultd);
  if rc <> NLOPT_SUCCESS then
    goto 600;
  { Bound constraints are linear, so DX should already respect them, but be
    paranoid about rounding. }
  for i := 1 to n do
    begin
      xi := sim[i + np * n];
      if xi + dx[i] > ub[i] then
        dx[i] := ub[i] - xi;
      if xi + dx[i] < lb[i] then
        dx[i] := xi - lb[i];
    end;
  if ifull = 0 then
    begin
      temp := 0;
      for i := 1 to n do
        temp := temp + Sqr(dx[i]);
      if temp < rho * 0.25 * rho then
        begin
          ibrnch := 1;
          goto 550;
        end;
    end;

  { Predict the change of F and of the maximum constraint violation. }
  resnew := 0;
  con[mp] := 0;
  for k := 1 to mp do
    begin
      sum := con[k];
      for i := 1 to n do
        sum := sum - a[i + k * n] * dx[i];
      if k < mp then
        resnew := Max(resnew, sum);
    end;

  { Raise PARMU if the predicted reduction of the violation justifies it. }
  barmu := 0;
  prerec := datmat[mpp + np * mpp] - resnew;
  if prerec > 0 then
    barmu := sum / prerec;
  if parmu < barmu * 1.5 then
    begin
      parmu := barmu * 2;
      phi := datmat[mp + np * mpp] + parmu * datmat[mpp + np * mpp];
      for j := 1 to n do
        begin
          temp := datmat[mp + j * mpp] + parmu * datmat[mpp + j * mpp];
          if temp < phi then
            goto 140;
          if (temp = phi) and (parmu = 0) then
            begin
              if datmat[mpp + j * mpp] < datmat[mpp + np * mpp] then
                goto 140;
            end;
        end;
    end;
  prerem := parmu * prerec - sum;

  for i := 1 to n do
    x[i] := sim[i + np * n] + dx[i];
  ibrnch := 1;
  goto 40;

440:
  vmold := datmat[mp + np * mpp] + parmu * datmat[mpp + np * mpp];
  vmnew := f + parmu * resmax;
  trured := vmold - vmnew;
  if (parmu = 0) and (f = datmat[mp + np * mpp]) then
    begin
      prerem := prerec;
      trured := datmat[mpp + np * mpp] - resmax;
    end;

  { Decide which vertex the new point replaces; mandatory if TRURED > 0. }
  ratio := 0;
  if trured <= 0 then
    ratio := 1;
  jdrop := 0;
  for j := 1 to n do
    begin
      temp := 0;
      for i := 1 to n do
        temp := temp + simi[j + i * n] * dx[i];
      temp := Abs(temp);
      if temp > ratio then
        begin
          jdrop := j;
          ratio := temp;
        end;
      sigbar[j] := temp * vsig[j];
    end;

  { Calculate ELL. }
  edgmax := delta * rho;
  l := 0;
  for j := 1 to n do
    if (sigbar[j] >= parsig) or (sigbar[j] >= vsig[j]) then
      begin
        temp := veta[j];
        if trured > 0 then
          begin
            temp := 0;
            for i := 1 to n do
              temp := temp + Sqr(dx[i] - sim[i + j * n]);
            temp := Sqrt(temp);
          end;
        if temp > edgmax then
          begin
            l := j;
            edgmax := temp;
          end;
      end;
  if l > 0 then
    jdrop := l;
  if jdrop = 0 then
    goto 550;

  { Revise the simplex. }
  temp := 0;
  for i := 1 to n do
    begin
      sim[i + jdrop * n] := dx[i];
      temp := temp + simi[jdrop + i * n] * dx[i];
    end;
  for i := 1 to n do
    simi[jdrop + i * n] := simi[jdrop + i * n] / temp;
  for j := 1 to n do
    if j <> jdrop then
      begin
        temp := 0;
        for i := 1 to n do
          temp := temp + simi[j + i * n] * dx[i];
        for i := 1 to n do
          simi[j + i * n] := simi[j + i * n] - temp * simi[jdrop + i * n];
      end;
  for k := 1 to mpp do
    datmat[k + jdrop * mpp] := con[k];

  if (trured > 0) and (trured >= prerem * 0.1) then
    begin
      { SAS-inspired rho increase when the linear model is accurate. }
      if (trured >= prerem * 0.9) and (trured <= prerem * 1.1) and (iflag <> 0) then
        rho := rho * 2;
      goto 140;
    end;

550:
  if iflag = 0 then
    begin
      ibrnch := 0;
      goto 140;
    end;

  { Function-value convergence test, placed where Powell tests the x tolerance. }
  if ifull = 1 then
    fbest := f
  else
    fbest := datmat[mp + np * mpp];
  if (fbest < minf) and opt.Stop_Ftol(fbest, minf) then
    begin
      rc := NLOPT_FTOL_REACHED;
      goto 600;
    end;
  minf := fbest;

  { Reduce rho unless it already reached rhoend, and reset parmu. }
  if rho > rhoend then
    begin
      rho := rho * 0.5;
      if rho <= rhoend * 1.5 then
        rho := rhoend;
      if parmu > 0 then
        begin
          denom := 0;
          cmin := 0;
          cmax := 0;
          for k := 1 to mp do
            begin
              cmin := datmat[k + np * mpp];
              cmax := cmin;
              for i := 1 to n do
                begin
                  cmin := Min(cmin, datmat[k + i * mpp]);
                  cmax := Max(cmax, datmat[k + i * mpp]);
                end;
              if (k <= m) and (cmin < cmax * 0.5) then
                begin
                  temp := Max(cmax, 0.0) - cmin;
                  if denom <= 0 then
                    denom := temp
                  else
                    denom := Min(denom, temp);
                end;
            end;
          if denom = 0 then
            parmu := 0
          else if cmax - cmin < parmu * denom then
            parmu := (cmax - cmin) / denom;
        end;
      goto 140;
    end
  else
    begin
      if rhoend > 0 then
        rc := NLOPT_XTOL_REACHED
      else
        rc := NLOPT_ROUNDOFF_LIMITED;
    end;

  { Return the best vertex unless the pole point itself is the best. }
  if ifull = 1 then
    goto 620;

600:
  for i := 1 to n do
    x[i] := sim[i + np * n];
  f := datmat[mp + np * mpp];
  resmax := datmat[mpp + np * mpp];

620:
  minf := f;
  Result := rc;
end;

function NLOpt_COBYLA_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;
var
  n, m, p, m_orig, i, j, k, mpp, np, mp: Integer;
  scale, dx0: TLVec;
  xs: TLVec;
  lb1, ub1: TLVec;
  con, sim, simi, datmat, a, vsig, veta, sigbar, dxv, wtemp: TLVec;
  z__, zdota, vmultc, sdirn, dxnew, vmultd: TLVec;
  iact: TIntVec;
  state: TFuncWrapState;
  rhobeg, rhoend, t: Double;
  rc: TNloptResult;
  c: PNloptConstraint;
begin
  n := opt.N;
  if Length(x) <> n then
    Exit(NLOPT_INVALID_ARGS);
  if n = 0 then
    begin
      minf := 0;
      Exit(NLOPT_SUCCESS);
    end;

  p := opt.Eq_Count;
  m_orig := opt.Ineq_Count;

  { Rescaling: make every initial step equal to dx[0] as NLopt does. }
  dx0 := opt.Get_Initial_Step_Vec(@x[0]);
  if Length(dx0) <> n then
    Exit(NLOPT_OUT_OF_MEMORY);
  SetLength(scale, n);
  for i := 0 to n - 1 do
    scale[i] := 1;
  if n > 1 then
    begin
      i := 1;
      while (i < n) and (dx0[i] = dx0[i - 1]) do
        Inc(i);
      if i < n then
        for i := 1 to n - 1 do
          scale[i] := dx0[i] / dx0[0];
    end;
  for i := 0 to n - 1 do
    if (scale[i] = 0) or (not NLOPT_Is_Finite(scale[i])) then
      begin
        opt.Set_ErrMsg(Format('COBYLA: invalid scaling %g in dimension %d',
          [scale[i], i]));
        Exit(NLOPT_INVALID_ARGS);
      end;

  SetLength(lb1, n + 1);
  SetLength(ub1, n + 1);
  for j := 1 to n do
    begin
      lb1[j] := opt.Lower_Bounds_Ptr[j - 1] / scale[j - 1];
      ub1[j] := opt.Upper_Bounds_Ptr[j - 1] / scale[j - 1];
      if lb1[j] > ub1[j] then
        begin
          t := lb1[j];
          lb1[j] := ub1[j];
          ub1[j] := t;
        end;
    end;

  { Total number of scalar constraints seen by COBYLA. }
  m := 0;
  for i := 0 to m_orig - 1 do
    m := m + opt.Ineq_Item[i]^.m;
  for i := 0 to p - 1 do
    m := m + 2 * opt.Eq_Item[i]^.m;
  for j := 0 to n - 1 do
    begin
      if not NLOPT_Is_Inf(opt.Lower_Bounds_Ptr[j]) then
        Inc(m);
      if not NLOPT_Is_Inf(opt.Upper_Bounds_Ptr[j]) then
        Inc(m);
    end;

  { rhobeg / rhoend follow NLopt's stopping-criteria translation. }
  rhobeg := Abs(dx0[0] / scale[0]);
  rhoend := opt.Xtol_Rel * rhobeg;
  if opt.Xtol_Abs_Ptr <> nil then
    for j := 0 to n - 1 do
      if rhoend < opt.Xtol_Abs_Ptr[j] / Abs(scale[j]) then
        rhoend := opt.Xtol_Abs_Ptr[j] / Abs(scale[j]);

  { Scaled starting point and the wrapper state. }
  SetLength(xs, n + 1);
  for j := 1 to n do
    xs[j] := x[j - 1] / scale[j - 1];

  state.Owner := opt;
  state.M_Orig := m_orig;
  state.P := p;
  state.Scale := scale;
  SetLength(state.LB, n + 1);
  SetLength(state.UB, n + 1);
  for j := 1 to n do
    begin
      state.LB[j] := lb1[j];
      state.UB[j] := ub1[j];
    end;
  SetLength(state.XTmp, n + 1);
  SetLength(state.Con_Tol, m + 1);
  for j := 1 to m do
    state.Con_Tol[j] := 0;
  j := 1;
  for i := 0 to m_orig - 1 do
    begin
      c := opt.Ineq_Item[i];
      for k := 0 to c^.m - 1 do
        begin
          state.Con_Tol[j] := c^.tol[k];
          Inc(j);
        end;
    end;
  for i := 0 to p - 1 do
    begin
      c := opt.Eq_Item[i];
      for k := 0 to c^.m - 1 do
        begin
          state.Con_Tol[j] := c^.tol[k];
          Inc(j);
        end;
      for k := 0 to c^.m - 1 do
        begin
          state.Con_Tol[j] := c^.tol[k];
          Inc(j);
        end;
    end;
  { Scratch big enough for the largest constraint block. }
  k := 1;
  for i := 0 to m_orig - 1 do
    if opt.Ineq_Item[i]^.m > k then
      k := opt.Ineq_Item[i]^.m;
  for i := 0 to p - 1 do
    if opt.Eq_Item[i]^.m > k then
      k := opt.Eq_Item[i]^.m;
  SetLength(state.CVal, k + 1);

  mpp := m + 2;
  np := n + 1;
  mp := m + 1;

  { Workspace. Sizes follow the 1-based index arithmetic of cobylb.c. }
  SetLength(con, mpp + 1);
  SetLength(sim, n * (n + 2) + 1);
  SetLength(simi, n * n + n + 1);
  SetLength(datmat, (n + 2) * mpp + 1);
  SetLength(a, (m + 2) * n + 1);
  SetLength(vsig, n + 1);
  SetLength(veta, n + 1);
  SetLength(sigbar, n + 1);
  SetLength(dxv, n + 1);
  SetLength(wtemp, n + 1);
  SetLength(iact, m + 2);
  SetLength(z__, n * (n + 1) + 1);
  SetLength(zdota, n + 1);
  SetLength(vmultc, mp + 1);
  SetLength(sdirn, n + 1);
  SetLength(dxnew, n + 1);
  SetLength(vmultd, mp + 1);

  rc := Cobylb(n, m, mpp, xs, minf, rhobeg, rhoend, opt, lb1, ub1,
    con, sim, simi, datmat, a, vsig, veta, sigbar, dxv, wtemp, iact,
    state, z__, zdota, vmultc, sdirn, dxnew, vmultd);

  for j := 1 to n do
    x[j - 1] := xs[j] * scale[j - 1];
  { Rounding may have pushed the result slightly outside the user bounds. }
  for j := 0 to n - 1 do
    begin
      if x[j] < opt.Lower_Bounds_Ptr[j] then
        x[j] := opt.Lower_Bounds_Ptr[j];
      if x[j] > opt.Upper_Bounds_Ptr[j] then
        x[j] := opt.Upper_Bounds_Ptr[j];
    end;

  Result := rc;
end;

initialization
  Register_NLOPT_Algorithm(nlopt_LN_COBYLA, @NLOpt_COBYLA_Minimize);

end.
