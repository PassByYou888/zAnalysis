{*******************************************************************************
 * Z.Learn.NLOPT.NEWUOA - NLOPT_LN_NEWUOA and NLOPT_LN_NEWUOA_BOUND          *
 *                                                                            *
 * Faithful port of src\algs\newuoa\newuoa.c (NLopt 2.8.0), which itself is   *
 * M. J. D. Powell's NEWUOA (2004) converted from Fortran.  The port keeps    *
 * the original subroutine structure, the 1-based indexing, the single        *
 * work array W and its offset partition, and the exact termination tests.    *
 *                                                                            *
 * Routines:                                                                  *
 *   Trsapp   - trust region step by truncated conjugate gradients (trsapp.f) *
 *   Bigden   - D and the next W in the 2-D subspace (bigden.f)               *
 *   Lag/Biglag- alternative iteration when Bigden is not applicable (biglag.f)*
 *   Update   - revision of the interpolation set (update.f)                  *
 *   Newuob   - the main calculation (newuob.f)                               *
 *   NLOpt_NEWUOA_Minimize - entry that partitions W and calls Newuob         *
 *                                                                            *
 * Bound variant: with_bounds = True passes the real bounds, and Trsapp then   *
 * solves its trust-region subproblem with an LD_MMA sub-optimization of the   *
 * quadratic model plus the |x|^2 <= delta^2 constraint, exactly as the C      *
 * code does (newuoa.c lines 158-211).  LD_MMA therefore has to be linked in.  *
 *******************************************************************************}

unit Z.Learn.NLOPT.NEWUOA;

{ Pointer math is enabled below: the port keeps the 1-based C indexing. }

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{ Z.Define.inc ends by turning pointer math off, and this unit indexes raw
  pointers (PLFloat / PDouble arguments), so the feature is switched back
  on after the include. }
{$POINTERMATH ON}

interface

uses
  SysUtils, Math, Z.Core, Z.Learn.Type_LIB,
  Z.Learn.NLOPT.Types, Z.Learn.NLOPT;

{ Minimizes opt's objective with NEWUOA starting from x, writing the best value
  found to minf.  with_bounds selects NLOPT_LN_NEWUOA_BOUND semantics. }
function NLOpt_NEWUOA_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double; const with_bounds: Boolean): TNloptResult;

implementation

uses
  Z.Learn.NLOPT.MMA;

type
  TLDoubleArray = array of Double;
  PLDoubleArray = ^TLDoubleArray;

{ Column-major element access for the Fortran-style matrices of the port.
  A matrix declared with leading dimension ld and 1-based indices is stored
  at a[(j-1)*ld + (i-1)], which is the same layout as the C code's
  a[i + j*ld - (ld+1)] after its pointer adjustment. }
function Mat(const a: PLFloat; const ld, i, j: Integer): Double; inline;
begin
  Result := a[(j - 1) * ld + (i - 1)];
end;

procedure Set_Mat(const a: PLFloat; const ld, i, j: Integer;
  const v: Double); inline;
begin
  a[(j - 1) * ld + (i - 1)] := v;
end;

{ ------------------------------------------------------------------------- }
{ The quadratic model of the current interpolation set, evaluated at xopt+x.
  Mirrors static quad_model() of newuoa.c.                                  }
{ ------------------------------------------------------------------------- }

type
  TQuadModelData = record
    Npt: Integer;
    Xpt: PLFloat;      { npt x n, leading dimension npt }
    Pq, Hq, Gq: PLFloat;
    Xopt: PLFloat;
    Hd: PLFloat;       { n }
    Iter: Integer;
  end;
  PQuadModelData = ^TQuadModelData;

function Quad_Model(const n: Integer; const x: PLFloat; const gradient: PLFloat;
  const func_data: Pointer): Double;
var
  d: PQuadModelData;
  xpt, pq, hq, gq, xopt, hd: PLFloat;
  npt, k, i, j: Integer;
  temp, val: Double;
begin
  d := PQuadModelData(func_data);
  xpt := d^.Xpt;
  pq := d^.Pq;
  hq := d^.Hq;
  gq := d^.Gq;
  xopt := d^.Xopt;
  hd := d^.Hd;
  npt := d^.Npt;

  for i := 0 to n - 1 do
    hd[i] := 0;

  { Implicit Hessian terms. }
  for k := 0 to npt - 1 do
    begin
      temp := 0;
      for j := 0 to n - 1 do
        temp := temp + xpt[k + j * npt] * (xopt[j] + x[j]);
      temp := temp * pq[k];
      for i := 0 to n - 1 do
        hd[i] := hd[i] + temp * xpt[k + i * npt];
    end;

  { Explicit Hessian terms, lower triangle stored row by row. }
  k := 0;
  for j := 0 to n - 1 do
    begin
      for i := 0 to j - 1 do
        begin
          hd[j] := hd[j] + hq[k] * (xopt[i] + x[i]);
          hd[i] := hd[i] + hq[k] * (xopt[j] + x[j]);
          Inc(k);
        end;
      hd[j] := hd[j] + hq[k] * (xopt[j] + x[j]);
      Inc(k);
    end;

  val := 0;
  for i := 0 to n - 1 do
    begin
      val := val + (gq[i] + 0.5 * hd[i]) * (xopt[i] + x[i]);
      if gradient <> nil then
        gradient[i] := gq[i] + hd[i];
    end;
  Inc(d^.Iter);
  Result := val;
end;

{ |x|^2 - rho^2, the constraint that keeps the MMA subproblem inside the
  trust region.  Mirrors static rho_constraint() of newuoa.c. }
function Rho_Constraint(const n: Integer; const x: PLFloat;
  const gradient: PLFloat; const func_data: Pointer): Double;
var
  rho: Double;
  i: Integer;
begin
  rho := PDouble(func_data)^;
  Result := -rho * rho;
  for i := 0 to n - 1 do
    Result := Result + x[i] * x[i];
  if gradient <> nil then
    for i := 0 to n - 1 do
      gradient[i] := 2 * x[i];
end;

function Trsapp_Bounded(const n, npt: Integer; const xopt: PLFloat;
  const xpt: PLFloat; const gq, hq, pq: PLFloat; const delta: Double;
  const step, d__, g, hd, hs: PLFloat; var crvmin: Double;
  const xbase, lb, ub: PLFloat; const opt: TNloptOpt): TNloptResult; forward;

{ ------------------------------------------------------------------------- }
{ Bounded variant of Trsapp: the trust region subproblem is handed to LD_MMA
  on the quadratic model with the |x|^2 <= delta^2 constraint.  newuoa.c
  lines 158-211.                                                            }
{ ------------------------------------------------------------------------- }
function Trsapp_Bounded(const n, npt: Integer; const xopt: PLFloat;
  const xpt: PLFloat; const gq, hq, pq: PLFloat; const delta: Double;
  const step, d__, g, hd, hs: PLFloat; var crvmin: Double;
  const xbase, lb, ub: PLFloat; const opt: TNloptOpt): TNloptResult;
var
  slb, sub, xtol, xv: TLVec;
  qmd: TQuadModelData;
  rho: Double;
  minf, crv, gg: Double;
  j: Integer;
  ret: TNloptResult;
begin
  SetLength(slb, n);
  SetLength(sub, n);
  SetLength(xtol, n);
  for j := 0 to n - 1 do
    begin
      slb[j] := -delta;
      sub[j] := delta;
      if slb[j] < lb[j] - xbase[j] - xopt[j] then
        slb[j] := lb[j] - xbase[j] - xopt[j];
      if sub[j] > ub[j] - xbase[j] - xopt[j] then
        sub[j] := ub[j] - xbase[j] - xopt[j];
      if slb[j] > 0 then
        slb[j] := 0;
      if sub[j] < 0 then
        sub[j] := 0;
      xtol[j] := 1e-7 * delta;
    end;
  for j := 0 to n - 1 do
    step[j] := 0;

  qmd.Npt := npt;
  qmd.Xpt := xpt;
  qmd.Pq := pq;
  qmd.Hq := hq;
  qmd.Gq := gq;
  qmd.Xopt := xopt;
  qmd.Hd := hd;
  qmd.Iter := 0;
  rho := delta;

  SetLength(xv, n);
  minf := 1E300;
  ret := NLOPT_FAILURE;
  with TNloptOpt.Create(NLOPT_LD_MMA, n) do
    try
      if Set_Min_Objective(@Quad_Model, @qmd) = NLOPT_SUCCESS then
        if Add_Inequality_Constraint(@Rho_Constraint, @rho, 0.0) = NLOPT_SUCCESS then
          if Set_Lower_Bounds_Vec(slb) = NLOPT_SUCCESS then
            if Set_Upper_Bounds_Vec(sub) = NLOPT_SUCCESS then
              if Set_Xtol_Abs(@xtol[0]) = NLOPT_SUCCESS then
                begin
                  Set_Maxeval(1000);
                  ret := Optimize(xv, minf);
                end;
    finally
      Free;
    end;
  for j := 0 to n - 1 do
    step[j] := xv[j];

  if Rho_Constraint(n, step, nil, @rho) > -1e-6 * delta * delta then
    crv := 0
  else
    begin
      for j := 0 to n - 1 do
        d__[j] := step[j] - xopt[j];
      Quad_Model(n, d__, g, @qmd);
      crv := 0;
      gg := 0;
      for j := 0 to n - 1 do
        begin
          crv := crv + step[j] * (g[j] - gq[j]);
          gg := gg + step[j] * step[j];
        end;
      if gg <= 1e-16 * crv then
        crv := 1E16
      else
        crv := crv / gg;
    end;
  crvmin := crv;
  Result := ret;
end;

{ ------------------------------------------------------------------------- }
{ Trsapp: the trust region step.  trsapp.f of newuoa.c lines 99-489.        }
{ ------------------------------------------------------------------------- }

function Trsapp(const n, npt: Integer; const xopt: PLFloat; const xpt: PLFloat;
  const gq, hq, pq: PLFloat; const delta: Double; const step, d__,
  g, hd, hs: PLFloat; var crvmin: Double; const xbase, lb, ub: PLFloat;
  const opt: TNloptOpt): TNloptResult;
label
  L20, L40, L50, L90, L120, L160, L170;
var
  i__, j, k, ih, iterc, itermax, itersw, isave, iu: Integer;
  dd, cf, dg, gg, ds, sg, ss, dhd, dhs, cth, sgk, shs, sth, qadd, half, qbeg,
  qred, qmin, temp, qsav, qnew, zero, ggbeg, alpha, angle, reduc, ggsav,
  delsq, tempa, tempb, bstep, ratio, twopi, angtest: Double;
begin
  { The bounded variant delegates the subproblem to an MMA run on the model. }
  if (lb <> nil) and (ub <> nil) then
    begin
      Result := Trsapp_Bounded(n, npt, xopt, xpt, gq, hq, pq, delta, step,
        d__, g, hd, hs, crvmin, xbase, lb, ub, opt);
      Exit;
    end;

  half := 0.5;
  zero := 0;
  twopi := ArcTan(1.0) * 8;
  delsq := delta * delta;
  iterc := 0;
  itermax := n;
  itersw := itermax;
  for i__ := 1 to n do
    d__[i__ - 1] := xopt[i__ - 1];
  goto L170;

  { Prepare for the first line search. }
L20:
  qred := zero;
  dd := zero;
  for i__ := 1 to n do
    begin
      step[i__ - 1] := zero;
      hs[i__ - 1] := zero;
      g[i__ - 1] := gq[i__ - 1] + hd[i__ - 1];
      d__[i__ - 1] := -g[i__ - 1];
      dd := dd + Sqr(d__[i__ - 1]);
    end;
  crvmin := zero;
  if dd = zero then
    goto L160;
  ds := zero;
  ss := zero;
  gg := dd;
  ggbeg := gg;

  { Step to the trust region boundary and the product HD. }
L40:
  Inc(iterc);
  temp := delsq - ss;
  bstep := temp / (ds + Sqrt(ds * ds + dd * temp));
  goto L170;

L50:
  dhd := zero;
  for j := 1 to n do
    dhd := dhd + d__[j - 1] * hd[j - 1];

  { Update CRVMIN and set the step length ALPHA. }
  alpha := bstep;
  if dhd > zero then
    begin
      temp := dhd / dd;
      if iterc = 1 then
        crvmin := temp;
      if temp < crvmin then
        crvmin := temp;
      if gg / dhd < alpha then
        alpha := gg / dhd;
    end;
  qadd := alpha * (gg - half * alpha * dhd);
  qred := qred + qadd;

  { Update STEP and HS. }
  ggsav := gg;
  gg := zero;
  for i__ := 1 to n do
    begin
      step[i__ - 1] := step[i__ - 1] + alpha * d__[i__ - 1];
      hs[i__ - 1] := hs[i__ - 1] + alpha * hd[i__ - 1];
      gg := gg + Sqr(g[i__ - 1] + hs[i__ - 1]);
    end;

  { Another conjugate direction iteration if required. }
  if alpha < bstep then
    begin
      if qadd <= qred * 0.01 then
        goto L160;
      if gg <= ggbeg * 1e-4 then
        goto L160;
      if iterc = itermax then
        goto L160;
      temp := gg / ggsav;
      dd := zero;
      ds := zero;
      ss := zero;
      for i__ := 1 to n do
        begin
          d__[i__ - 1] := temp * d__[i__ - 1] - g[i__ - 1] - hs[i__ - 1];
          dd := dd + Sqr(d__[i__ - 1]);
          ds := ds + d__[i__ - 1] * step[i__ - 1];
          ss := ss + Sqr(step[i__ - 1]);
        end;
      if ds <= zero then
        goto L160;
      if ss < delsq then
        goto L40;
    end;
  crvmin := zero;
  itersw := iterc;

  { Test whether an alternative iteration is required. }
L90:
  if gg <= ggbeg * 1e-4 then
    goto L160;
  sg := zero;
  shs := zero;
  for i__ := 1 to n do
    begin
      sg := sg + step[i__ - 1] * g[i__ - 1];
      shs := shs + step[i__ - 1] * hs[i__ - 1];
    end;
  sgk := sg + shs;
  angtest := sgk / Sqrt(gg * delsq);
  if angtest <= -0.99 then
    goto L160;

  { Begin the alternative iteration: D, HD and some scalar products. }
  Inc(iterc);
  temp := Sqrt(delsq * gg - sgk * sgk);
  tempa := delsq / temp;
  tempb := sgk / temp;
  for i__ := 1 to n do
    d__[i__ - 1] := tempa * (g[i__ - 1] + hs[i__ - 1]) - tempb * step[i__ - 1];
  goto L170;

L120:
  dg := zero;
  dhd := zero;
  dhs := zero;
  for i__ := 1 to n do
    begin
      dg := dg + d__[i__ - 1] * g[i__ - 1];
      dhd := dhd + hd[i__ - 1] * d__[i__ - 1];
      dhs := dhs + hd[i__ - 1] * step[i__ - 1];
    end;

  { The angle that minimizes Q. }
  cf := half * (shs - dhd);
  qbeg := sg + cf;
  qsav := qbeg;
  qmin := qbeg;
  isave := 0;
  iu := 49;
  temp := twopi / (iu + 1);
  for i__ := 1 to iu do
    begin
      angle := i__ * temp;
      cth := Cos(angle);
      sth := Sin(angle);
      qnew := (sg + cf * cth) * cth + (dg + dhs * cth) * sth;
      if qnew < qmin then
        begin
          qmin := qnew;
          isave := i__;
          tempa := qsav;
        end
      else if i__ = isave + 1 then
        tempb := qnew;
      qsav := qnew;
    end;
  if isave = 0 then
    tempa := qnew;
  if isave = iu then
    tempb := qbeg;
  angle := zero;
  if tempa <> tempb then
    begin
      tempa := tempa - qmin;
      tempb := tempb - qmin;
      angle := half * (tempa - tempb) / (tempa + tempb);
    end;
  angle := temp * (isave + angle);

  { The new STEP and HS, then the convergence test. }
  cth := Cos(angle);
  sth := Sin(angle);
  reduc := qbeg - (sg + cf * cth) * cth - (dg + dhs * cth) * sth;
  gg := zero;
  for i__ := 1 to n do
    begin
      step[i__ - 1] := cth * step[i__ - 1] + sth * d__[i__ - 1];
      hs[i__ - 1] := cth * hs[i__ - 1] + sth * hd[i__ - 1];
      gg := gg + Sqr(g[i__ - 1] + hs[i__ - 1]);
    end;
  qred := qred + reduc;
  ratio := reduc / qred;
  if (iterc < itermax) and (ratio > 0.01) then
    goto L90;

L160:
  Exit(NLOPT_SUCCESS);

  { HD = D multiplied by the second derivative matrix of Q.  ITERC
    distinguishes the three callers. }
L170:
  for i__ := 1 to n do
    hd[i__ - 1] := zero;
  for k := 1 to npt do
    begin
      temp := zero;
      for j := 1 to n do
        temp := temp + Mat(xpt, npt, k, j) * d__[j - 1];
      temp := temp * pq[k - 1];
      for i__ := 1 to n do
        hd[i__ - 1] := hd[i__ - 1] + temp * Mat(xpt, npt, k, i__);
    end;
  ih := 0;
  for j := 1 to n do
    begin
      for i__ := 1 to j do
        begin
          Inc(ih);
          if i__ < j then
            hd[j - 1] := hd[j - 1] + hq[ih - 1] * d__[i__ - 1];
          hd[i__ - 1] := hd[i__ - 1] + hq[ih - 1] * d__[j - 1];
        end;
    end;
  if iterc = 0 then
    goto L20;
  if iterc <= itersw then
    goto L50;
  goto L120;
end;

{ ------------------------------------------------------------------------- }
{ Bigden: D and the next W in the 2-D subspace, chosen so that the denominator
  of the updating formula has a large modulus.  bigden.f, newuoa.c 495-1019. }
{ ------------------------------------------------------------------------- }
function Bigden(const n, npt: Integer; const xopt, xpt, bmat, zmat: PLFloat;
  const idz, ndim_, kopt, knew: Integer; const d__, w, vlag, s, wvec,
  prod: PLFloat; var beta: Double; const xbase, lb, ub: PLFloat): TNloptResult;
label
  L70, L340;
var
  i__, j, k, jc, ip, iu, nw, ksav, nptm, iterc, isave: Integer;
  dd, ds, ss, one, tau, sum, two, diff, half, temp, step_, zero, alpha,
  angle, tempa, tempb, tempc, ssden, dtest, quart, xoptd, twopi, xopts,
  denold, denmax, densav, dstemp, sumold, sstemp, xoptsq: Double;
  den, denex, par: array[0 .. 8] of Double;
begin
  half := 0.5;
  one := 1.0;
  quart := 0.25;
  two := 2.0;
  zero := 0.0;
  twopi := ArcTan(one) * 8;
  nptm := npt - n - 1;

  { Store the first NPT elements of the KNEW-th column of H in W(N+1..N+NPT). }
  for k := 1 to npt do
    w[n + k - 1] := zero;
  for j := 1 to nptm do
    begin
      temp := Mat(zmat, npt, knew, j);
      if j < idz then
        temp := -temp;
      for k := 1 to npt do
        w[n + k - 1] := w[n + k - 1] + temp * Mat(zmat, npt, k, j);
    end;
  alpha := w[n + knew - 1];

  { The initial D comes from the last call of Biglag; S is usually the
    direction from XOPT to XKNEW. }
  dd := zero;
  ds := zero;
  ss := zero;
  xoptsq := zero;
  for i__ := 1 to n do
    begin
      dd := dd + Sqr(d__[i__ - 1]);
      s[i__ - 1] := Mat(xpt, npt, knew, i__) - xopt[i__ - 1];
      ds := ds + d__[i__ - 1] * s[i__ - 1];
      ss := ss + Sqr(s[i__ - 1]);
      xoptsq := xoptsq + Sqr(xopt[i__ - 1]);
    end;
  if ds * ds > dd * 0.99 * ss then
    begin
      ksav := knew;
      dtest := ds * ds / ss;
      for k := 1 to npt do
        if k <> kopt then
          begin
            dstemp := zero;
            sstemp := zero;
            for i__ := 1 to n do
              begin
                diff := Mat(xpt, npt, k, i__) - xopt[i__ - 1];
                dstemp := dstemp + d__[i__ - 1] * diff;
                sstemp := sstemp + diff * diff;
              end;
            if sstemp = 0 then
              Exit(NLOPT_ROUNDOFF_LIMITED);
            if dstemp * dstemp / sstemp < dtest then
              begin
                ksav := k;
                dtest := dstemp * dstemp / sstemp;
                ds := dstemp;
                ss := sstemp;
              end;
          end;
      for i__ := 1 to n do
        s[i__ - 1] := Mat(xpt, npt, ksav, i__) - xopt[i__ - 1];
    end;
  ssden := dd * ss - ds * ds;
  iterc := 0;
  densav := zero;

  { Begin the iteration by overwriting S with a vector of the required length
    and direction. }
L70:
  Inc(iterc);
  if ssden < 0 then
    Exit(NLOPT_ROUNDOFF_LIMITED);
  temp := one / Sqrt(ssden);
  xoptd := zero;
  xopts := zero;
  for i__ := 1 to n do
    begin
      s[i__ - 1] := temp * (dd * s[i__ - 1] - ds * d__[i__ - 1]);
      xoptd := xoptd + xopt[i__ - 1] * d__[i__ - 1];
      if NLOPT_Is_Inf(s[i__ - 1]) then
        Exit(NLOPT_ROUNDOFF_LIMITED);
      xopts := xopts + xopt[i__ - 1] * s[i__ - 1];
    end;

  { Coefficients of the first two terms of BETA. }
  tempa := half * xoptd * xoptd;
  tempb := half * xopts * xopts;
  den[0] := dd * (xoptsq + half * dd) + tempa + tempb;
  den[1] := two * xoptd * dd;
  den[2] := two * xopts * dd;
  den[3] := tempa - tempb;
  den[4] := xoptd * xopts;
  for i__ := 6 to 9 do
    den[i__ - 1] := zero;

  { Coefficients of Wcheck in WVEC. }
  for k := 1 to npt do
    begin
      tempa := zero;
      tempb := zero;
      tempc := zero;
      for i__ := 1 to n do
        begin
          tempa := tempa + Mat(xpt, npt, k, i__) * d__[i__ - 1];
          tempb := tempb + Mat(xpt, npt, k, i__) * s[i__ - 1];
          tempc := tempc + Mat(xpt, npt, k, i__) * xopt[i__ - 1];
        end;
      Set_Mat(wvec, ndim_, k, 1, quart * (tempa * tempa + tempb * tempb));
      Set_Mat(wvec, ndim_, k, 2, tempa * tempc);
      Set_Mat(wvec, ndim_, k, 3, tempb * tempc);
      Set_Mat(wvec, ndim_, k, 4, quart * (tempa * tempa - tempb * tempb));
      Set_Mat(wvec, ndim_, k, 5, half * tempa * tempb);
    end;
  for i__ := 1 to n do
    begin
      ip := i__ + npt;
      Set_Mat(wvec, ndim_, ip, 1, zero);
      Set_Mat(wvec, ndim_, ip, 2, d__[i__ - 1]);
      Set_Mat(wvec, ndim_, ip, 3, s[i__ - 1]);
      Set_Mat(wvec, ndim_, ip, 4, zero);
      Set_Mat(wvec, ndim_, ip, 5, zero);
    end;

  { Coefficients of THETA*Wcheck in PROD. }
  for jc := 1 to 5 do
    begin
      nw := npt;
      if (jc = 2) or (jc = 3) then
        nw := ndim_;
      for k := 1 to npt do
        Set_Mat(prod, ndim_, k, jc, zero);
      for j := 1 to nptm do
        begin
          sum := zero;
          for k := 1 to npt do
            sum := sum + Mat(zmat, npt, k, j) * Mat(wvec, ndim_, k, jc);
          if j < idz then
            sum := -sum;
          for k := 1 to npt do
            Set_Mat(prod, ndim_, k, jc, Mat(prod, ndim_, k, jc) + sum * Mat(zmat, npt, k, j));
        end;
      if nw = ndim_ then
        for k := 1 to npt do
          begin
            sum := zero;
            for j := 1 to n do
              sum := sum + Mat(bmat, ndim_, k, j) * Mat(wvec, ndim_, npt + j, jc);
            Set_Mat(prod, ndim_, k, jc, Mat(prod, ndim_, k, jc) + sum);
          end;
      for j := 1 to n do
        begin
          sum := zero;
          for i__ := 1 to nw do
            sum := sum + Mat(bmat, ndim_, i__, j) * Mat(wvec, ndim_, i__, jc);
          Set_Mat(prod, ndim_, npt + j, jc, sum);
        end;
    end;

  { Include in DEN the part of BETA that depends on THETA. }
  for k := 1 to ndim_ do
    begin
      sum := zero;
      for i__ := 1 to 5 do
        begin
          par[i__ - 1] := half * Mat(prod, ndim_, k, i__) * Mat(wvec, ndim_, k, i__);
          sum := sum + par[i__ - 1];
        end;
      den[0] := den[0] - par[0] - sum;
      tempa := Mat(prod, ndim_, k, 1) * Mat(wvec, ndim_, k, 2) + Mat(prod, ndim_, k, 2) * Mat(wvec, ndim_, k, 1);
      tempb := Mat(prod, ndim_, k, 2) * Mat(wvec, ndim_, k, 4) + Mat(prod, ndim_, k, 4) * Mat(wvec, ndim_, k, 2);
      tempc := Mat(prod, ndim_, k, 3) * Mat(wvec, ndim_, k, 5) + Mat(prod, ndim_, k, 5) * Mat(wvec, ndim_, k, 3);
      den[1] := den[1] - tempa - half * (tempb + tempc);
      den[5] := den[5] - half * (tempb - tempc);
      tempa := Mat(prod, ndim_, k, 1) * Mat(wvec, ndim_, k, 3) + Mat(prod, ndim_, k, 3) * Mat(wvec, ndim_, k, 1);
      tempb := Mat(prod, ndim_, k, 2) * Mat(wvec, ndim_, k, 5) + Mat(prod, ndim_, k, 5) * Mat(wvec, ndim_, k, 2);
      tempc := Mat(prod, ndim_, k, 3) * Mat(wvec, ndim_, k, 4) + Mat(prod, ndim_, k, 4) * Mat(wvec, ndim_, k, 3);
      den[2] := den[2] - tempa - half * (tempb - tempc);
      den[6] := den[6] - half * (tempb + tempc);
      tempa := Mat(prod, ndim_, k, 1) * Mat(wvec, ndim_, k, 4) + Mat(prod, ndim_, k, 4) * Mat(wvec, ndim_, k, 1);
      den[3] := den[3] - tempa - par[1] + par[2];
      tempa := Mat(prod, ndim_, k, 1) * Mat(wvec, ndim_, k, 5) + Mat(prod, ndim_, k, 5) * Mat(wvec, ndim_, k, 1);
      tempb := Mat(prod, ndim_, k, 2) * Mat(wvec, ndim_, k, 3) + Mat(prod, ndim_, k, 3) * Mat(wvec, ndim_, k, 2);
      den[4] := den[4] - tempa - half * tempb;
      den[7] := den[7] - par[3] + par[4];
      tempa := Mat(prod, ndim_, k, 4) * Mat(wvec, ndim_, k, 5) + Mat(prod, ndim_, k, 5) * Mat(wvec, ndim_, k, 4);
      den[8] := den[8] - half * tempa;
    end;

  { Extend DEN so that it holds all the coefficients of DENOM. }
  sum := zero;
  for i__ := 1 to 5 do
    begin
      par[i__ - 1] := half * Sqr(Mat(prod, ndim_, knew, i__));
      sum := sum + par[i__ - 1];
    end;
  denex[0] := alpha * den[0] + par[0] + sum;
  tempa := two * Mat(prod, ndim_, knew, 1) * Mat(prod, ndim_, knew, 2);
  tempb := Mat(prod, ndim_, knew, 2) * Mat(prod, ndim_, knew, 4);
  tempc := Mat(prod, ndim_, knew, 3) * Mat(prod, ndim_, knew, 5);
  denex[1] := alpha * den[1] + tempa + tempb + tempc;
  denex[5] := alpha * den[5] + tempb - tempc;
  tempa := two * Mat(prod, ndim_, knew, 1) * Mat(prod, ndim_, knew, 3);
  tempb := Mat(prod, ndim_, knew, 2) * Mat(prod, ndim_, knew, 5);
  tempc := Mat(prod, ndim_, knew, 3) * Mat(prod, ndim_, knew, 4);
  denex[2] := alpha * den[2] + tempa + tempb - tempc;
  denex[6] := alpha * den[6] + tempb + tempc;
  tempa := two * Mat(prod, ndim_, knew, 1) * Mat(prod, ndim_, knew, 4);
  denex[3] := alpha * den[3] + tempa + par[1] - par[2];
  tempa := two * Mat(prod, ndim_, knew, 1) * Mat(prod, ndim_, knew, 5);
  denex[4] := alpha * den[4] + tempa + Mat(prod, ndim_, knew, 2) * Mat(prod, ndim_, knew, 3);
  denex[7] := alpha * den[7] + par[3] - par[4];
  denex[8] := alpha * den[8] + Mat(prod, ndim_, knew, 4) * Mat(prod, ndim_, knew, 5);

  { The angle that maximizes the modulus of DENOM. }
  sum := denex[0] + denex[1] + denex[3] + denex[5] + denex[7];
  denold := sum;
  denmax := sum;
  isave := 0;
  iu := 49;
  temp := twopi / (iu + 1);
  par[0] := one;
  for i__ := 1 to iu do
    begin
      angle := i__ * temp;
      par[1] := Cos(angle);
      par[2] := Sin(angle);
      j := 4;
      while j <= 8 do
        begin
          par[j - 1] := par[1] * par[j - 3] - par[2] * par[j - 2];
          par[j] := par[1] * par[j - 2] + par[2] * par[j - 3];
          Inc(j, 2);
        end;
      sumold := sum;
      sum := zero;
      for j := 1 to 9 do
        sum := sum + denex[j - 1] * par[j - 1];
      if Abs(sum) > Abs(denmax) then
        begin
          denmax := sum;
          isave := i__;
          tempa := sumold;
        end
      else if i__ = isave + 1 then
        tempb := sum;
    end;
  if isave = 0 then
    tempa := sum;
  if isave = iu then
    tempb := denold;
  step_ := zero;
  if tempa <> tempb then
    begin
      tempa := tempa - denmax;
      tempb := tempb - denmax;
      step_ := half * (tempa - tempb) / (tempa + tempb);
    end;
  angle := temp * (isave + step_);

  { The new parameters of the denominator, the new VLAG vector and the new D,
    then the convergence test. }
  par[1] := Cos(angle);
  par[2] := Sin(angle);
  j := 4;
  while j <= 8 do
    begin
      par[j - 1] := par[1] * par[j - 3] - par[2] * par[j - 2];
      par[j] := par[1] * par[j - 2] + par[2] * par[j - 3];
      Inc(j, 2);
    end;
  beta := zero;
  denmax := zero;
  for j := 1 to 9 do
    begin
      beta := beta + den[j - 1] * par[j - 1];
      denmax := denmax + denex[j - 1] * par[j - 1];
    end;
  for k := 1 to ndim_ do
    begin
      vlag[k - 1] := zero;
      for j := 1 to 5 do
        vlag[k - 1] := vlag[k - 1] + Mat(prod, ndim_, k, j) * par[j - 1];
    end;
  tau := vlag[knew - 1];
  dd := zero;
  tempa := zero;
  tempb := zero;
  for i__ := 1 to n do
    begin
      d__[i__ - 1] := par[1] * d__[i__ - 1] + par[2] * s[i__ - 1];
      w[i__ - 1] := xopt[i__ - 1] + d__[i__ - 1];
      dd := dd + Sqr(d__[i__ - 1]);
      tempa := tempa + d__[i__ - 1] * w[i__ - 1];
      tempb := tempb + w[i__ - 1] * w[i__ - 1];
    end;
  if iterc >= n then
    goto L340;
  if iterc > 1 then
    begin
      if denold > densav then
        densav := denold;
    end;
  if Abs(denmax) <= Abs(densav) * 1.1 then
    goto L340;
  densav := denmax;

  { S = half the gradient of the denominator with respect to D, then branch
    for the next iteration. }
  for i__ := 1 to n do
    begin
      temp := tempa * xopt[i__ - 1] + tempb * d__[i__ - 1] - vlag[npt + i__ - 1];
      s[i__ - 1] := tau * Mat(bmat, ndim_, knew, i__) + alpha * temp;
    end;
  for k := 1 to npt do
    begin
      sum := zero;
      for j := 1 to n do
        sum := sum + Mat(xpt, npt, k, j) * w[j - 1];
      if NLOPT_Is_Inf(tau * w[n + k - 1]) or NLOPT_Is_Inf(alpha * vlag[k - 1]) then
        Exit(NLOPT_ROUNDOFF_LIMITED);
      temp := (tau * w[n + k - 1] - alpha * vlag[k - 1]) * sum;
      for i__ := 1 to n do
        s[i__ - 1] := s[i__ - 1] + temp * Mat(xpt, npt, k, i__);
    end;
  ss := zero;
  ds := zero;
  for i__ := 1 to n do
    begin
      ss := ss + Sqr(s[i__ - 1]);
      ds := ds + d__[i__ - 1] * s[i__ - 1];
    end;
  ssden := dd * ss - ds * ds;
  if ssden >= dd * 1e-8 * ss then
    goto L70;

  { Set W before returning.  The C code truncates D to the bounds here. }
L340:
  if (lb <> nil) and (ub <> nil) then
    for k := 1 to n do
      begin
        if d__[k - 1] > ub[k - 1] - xbase[k - 1] - xopt[k - 1] then
          d__[k - 1] := ub[k - 1] - xbase[k - 1] - xopt[k - 1]
        else if d__[k - 1] < lb[k - 1] - xbase[k - 1] - xopt[k - 1] then
          d__[k - 1] := lb[k - 1] - xbase[k - 1] - xopt[k - 1];
      end;
  for k := 1 to ndim_ do
    begin
      w[k - 1] := zero;
      for j := 1 to 5 do
        w[k - 1] := w[k - 1] + Mat(wvec, ndim_, k, j) * par[j - 1];
    end;
  vlag[kopt - 1] := vlag[kopt - 1] + one;
  Result := NLOPT_SUCCESS;
end;

{ ------------------------------------------------------------------------- }
{ The KNEW-th Lagrange function and its maximisation over the trust region.  }
{ lag() / biglag.f, newuoa.c 1031-1389.                                      }
{ ------------------------------------------------------------------------- }

type
  TLagData = record
    Npt, Ndim, Knew: Integer;
    Hcol, Xpt, Bmat, Xopt: PLFloat;
    FlipSign: Boolean;
    Iter: Integer;
  end;
  PLagData = ^TLagData;

function Lag(const n: Integer; const dx: PLFloat; const grad: PLFloat;
  const func_data: Pointer): Double;
var
  d: PLagData;
  i, j: Integer;
  dot, val: Double;
begin
  d := PLagData(func_data);
  val := 0;
  for j := 0 to n - 1 do
    begin
      val := val + Mat(d^.Bmat, d^.Ndim, d^.Knew, j + 1) * (d^.Xopt[j] + dx[j]);
      if grad <> nil then
        grad[j] := Mat(d^.Bmat, d^.Ndim, d^.Knew, j + 1);
    end;
  for i := 0 to d^.Npt - 1 do
    begin
      dot := 0;
      for j := 0 to n - 1 do
        dot := dot + Mat(d^.Xpt, d^.Npt, i + 1, j + 1) * (d^.Xopt[j] + dx[j]);
      val := val + 0.5 * d^.Hcol[i] * (dot * dot);
      dot := dot * d^.Hcol[i];
      if grad <> nil then
        for j := 0 to n - 1 do
          grad[j] := grad[j] + dot * Mat(d^.Xpt, d^.Npt, i + 1, j + 1);
    end;
  if d^.FlipSign then
    begin
      val := -val;
      if grad <> nil then
        for j := 0 to n - 1 do
          grad[j] := -grad[j];
    end;
  Inc(d^.Iter);
  Result := val;
end;

function Biglag(const n, npt: Integer; const xopt, xpt, bmat, zmat: PLFloat;
  const idz, ndim_, knew: Integer; const delta: Double;
  const d__, gc, gd, s, w, hcol: PLFloat; var alpha: Double;
  const xbase, lb, ub: PLFloat): TNloptResult;
label
  L80, L160;
var
  i__, j, k, iu, nptm, iterc, isave: Integer;
  dd, gg, sp, ss, cf1, cf2, cf3, cf4, cf5, dhd, cth, one, tau, sth, sum,
  half, temp, step_, zero, angle, scale, denom, delsq, tempa, tempb, twopi,
  taubeg, tauold, taumax: Double;
  dlb, dub, xtol, xv: TLVec;
  ld: TLagData;
  minf: Double;
  ret: TNloptResult;
  rho: Double;
begin
  half := 0.5;
  one := 1.0;
  zero := 0.0;
  twopi := ArcTan(one) * 8;
  delsq := delta * delta;
  nptm := npt - n - 1;

  { HCOL = the leading elements of the KNEW-th column of H. }
  iterc := 0;
  for k := 1 to npt do
    hcol[k - 1] := zero;
  for j := 1 to nptm do
    begin
      temp := Mat(zmat, npt, knew, j);
      if j < idz then
        temp := -temp;
      for k := 1 to npt do
        begin
          hcol[k - 1] := hcol[k - 1] + temp * Mat(zmat, npt, k, j);
          if NLOPT_Is_Inf(hcol[k - 1]) then
            Exit(NLOPT_ROUNDOFF_LIMITED);
        end;
    end;
  alpha := hcol[knew - 1];

  { The unscaled initial direction D, the gradient of LFUNC at XOPT, and D
    multiplied by the second derivative matrix of LFUNC. }
  dd := zero;
  for i__ := 1 to n do
    begin
      d__[i__ - 1] := Mat(xpt, npt, knew, i__) - xopt[i__ - 1];
      gc[i__ - 1] := Mat(bmat, ndim_, knew, i__);
      gd[i__ - 1] := zero;
      dd := dd + Sqr(d__[i__ - 1]);
    end;
  for k := 1 to npt do
    begin
      temp := zero;
      sum := zero;
      for j := 1 to n do
        begin
          temp := temp + Mat(xpt, npt, k, j) * xopt[j - 1];
          sum := sum + Mat(xpt, npt, k, j) * d__[j - 1];
        end;
      temp := hcol[k - 1] * temp;
      sum := hcol[k - 1] * sum;
      for i__ := 1 to n do
        begin
          gc[i__ - 1] := gc[i__ - 1] + temp * Mat(xpt, npt, k, i__);
          gd[i__ - 1] := gd[i__ - 1] + sum * Mat(xpt, npt, k, i__);
        end;
    end;

  { Scale D and GD, with a sign change if required; S is the other vector of
    the initial two-dimensional subspace. }
  gg := zero;
  sp := zero;
  dhd := zero;
  for i__ := 1 to n do
    begin
      gg := gg + Sqr(gc[i__ - 1]);
      sp := sp + d__[i__ - 1] * gc[i__ - 1];
      dhd := dhd + d__[i__ - 1] * gd[i__ - 1];
    end;
  scale := delta / Sqrt(dd);
  if sp * dhd < zero then
    scale := -scale;
  temp := zero;
  if sp * sp > dd * 0.99 * gg then
    temp := one;
  tau := scale * (Abs(sp) + half * scale * Abs(dhd));
  if gg * delsq < tau * 0.01 * tau then
    temp := one;
  for i__ := 1 to n do
    begin
      d__[i__ - 1] := scale * d__[i__ - 1];
      gd[i__ - 1] := scale * gd[i__ - 1];
      s[i__ - 1] := gc[i__ - 1] + temp * gd[i__ - 1];
    end;

  { Bounded variant: maximize |LFUNC| over the trust region with LD_MMA. }
  if (lb <> nil) and (ub <> nil) then
    begin
      SetLength(dlb, n);
      SetLength(dub, n);
      SetLength(xtol, n);
      SetLength(xv, n);
      ld.Npt := npt;
      ld.Ndim := ndim_;
      ld.Knew := knew;
      ld.Hcol := hcol;
      ld.Xpt := xpt;
      ld.Bmat := bmat;
      ld.Xopt := xopt;
      ld.FlipSign := False;
      ld.Iter := 0;
      for j := 1 to n do
        d__[j - 1] := d__[j - 1] * 0.99999;
      for j := 0 to n - 1 do
        begin
          dlb[j] := -delta;
          dub[j] := delta;
          if dlb[j] < lb[j] - xbase[j] - xopt[j] then
            dlb[j] := lb[j] - xbase[j] - xopt[j];
          if dub[j] > ub[j] - xbase[j] - xopt[j] then
            dub[j] := ub[j] - xbase[j] - xopt[j];
          if dlb[j] > 0 then
            dlb[j] := 0;
          if dub[j] < 0 then
            dub[j] := 0;
          if d__[j] < dlb[j] then
            d__[j] := dlb[j]
          else if d__[j] > dub[j] then
            d__[j] := dub[j];
          xtol[j] := 1e-5 * delta;
        end;
      ld.FlipSign := Lag(n, d__, nil, @ld) > 0;
      for j := 0 to n - 1 do
        xv[j] := d__[j];
      rho := delta;
      minf := 1E300;
      ret := NLOPT_FAILURE;
      with TNloptOpt.Create(NLOPT_LD_MMA, n) do
        try
          if Set_Min_Objective(@Lag, @ld) = NLOPT_SUCCESS then
            if Add_Inequality_Constraint(@Rho_Constraint, @rho, 0.0) = NLOPT_SUCCESS then
              if Set_Lower_Bounds_Vec(dlb) = NLOPT_SUCCESS then
                if Set_Upper_Bounds_Vec(dub) = NLOPT_SUCCESS then
                  if Set_Xtol_Abs(@xtol[0]) = NLOPT_SUCCESS then
                    begin
                      Set_Maxeval(1000);
                      ret := Optimize(xv, minf);
                    end;
        finally
          Free;
        end;
      for j := 0 to n - 1 do
        d__[j] := xv[j];
      Exit(ret);
    end;

  { Overwrite S with a vector of the required length and direction. }
L80:
  Inc(iterc);
  dd := zero;
  sp := zero;
  ss := zero;
  for i__ := 1 to n do
    begin
      dd := dd + Sqr(d__[i__ - 1]);
      sp := sp + d__[i__ - 1] * s[i__ - 1];
      ss := ss + Sqr(s[i__ - 1]);
    end;
  temp := dd * ss - sp * sp;
  if temp <= dd * 1e-8 * ss then
    goto L160;
  denom := Sqrt(temp);
  for i__ := 1 to n do
    begin
      s[i__ - 1] := (dd * s[i__ - 1] - sp * d__[i__ - 1]) / denom;
      w[i__ - 1] := zero;
    end;

  { Coefficients of the objective function on the circle, starting with the
    multiplication of S by the second derivative matrix. }
  for k := 1 to npt do
    begin
      sum := zero;
      for j := 1 to n do
        sum := sum + Mat(xpt, npt, k, j) * s[j - 1];
      sum := hcol[k - 1] * sum;
      for i__ := 1 to n do
        w[i__ - 1] := w[i__ - 1] + sum * Mat(xpt, npt, k, i__);
    end;
  cf1 := zero;
  cf2 := zero;
  cf3 := zero;
  cf4 := zero;
  cf5 := zero;
  for i__ := 1 to n do
    begin
      cf1 := cf1 + s[i__ - 1] * w[i__ - 1];
      cf2 := cf2 + d__[i__ - 1] * gc[i__ - 1];
      cf3 := cf3 + s[i__ - 1] * gc[i__ - 1];
      cf4 := cf4 + d__[i__ - 1] * gd[i__ - 1];
      cf5 := cf5 + s[i__ - 1] * gd[i__ - 1];
    end;
  cf1 := half * cf1;
  cf4 := half * cf4 - cf1;

  { The angle that maximizes the modulus of TAU. }
  taubeg := cf1 + cf2 + cf4;
  taumax := taubeg;
  tauold := taubeg;
  isave := 0;
  iu := 49;
  temp := twopi / (iu + 1);
  for i__ := 1 to iu do
    begin
      angle := i__ * temp;
      cth := Cos(angle);
      sth := Sin(angle);
      tau := cf1 + (cf2 + cf4 * cth) * cth + (cf3 + cf5 * cth) * sth;
      if Abs(tau) > Abs(taumax) then
        begin
          taumax := tau;
          isave := i__;
          tempa := tauold;
        end
      else if i__ = isave + 1 then
        tempb := tau;
      tauold := tau;
    end;
  if isave = 0 then
    tempa := tau;
  if isave = iu then
    tempb := taubeg;
  step_ := zero;
  if tempa <> tempb then
    begin
      tempa := tempa - taumax;
      tempb := tempb - taumax;
      step_ := half * (tempa - tempb) / (tempa + tempb);
    end;
  angle := temp * (isave + step_);

  { The new D and GD, then the convergence test. }
  cth := Cos(angle);
  sth := Sin(angle);
  tau := cf1 + (cf2 + cf4 * cth) * cth + (cf3 + cf5 * cth) * sth;
  for i__ := 1 to n do
    begin
      d__[i__ - 1] := cth * d__[i__ - 1] + sth * s[i__ - 1];
      gd[i__ - 1] := cth * gd[i__ - 1] + sth * w[i__ - 1];
      s[i__ - 1] := gc[i__ - 1] + gd[i__ - 1];
    end;
  if Abs(tau) <= Abs(taubeg) * 1.1 then
    goto L160;
  if iterc < n then
    goto L80;

L160:
  Result := NLOPT_SUCCESS;
end;

{ ------------------------------------------------------------------------- }
{ Update: BMAT and ZMAT are revised to shift the KNEW-th interpolation point. }
{ update.f, newuoa.c 1396-1577.  IDZ is modified, hence "var".               }
{ ------------------------------------------------------------------------- }
procedure Update(const n, npt: Integer; const bmat, zmat: PLFloat;
  var idz: Integer; const ndim_, knew: Integer; const vlag: PLFloat;
  const beta: Double; const w: PLFloat);
var
  i__, j, ja, jb, jl, jp, nptm, iflag: Integer;
  one, tau, temp, zero, scala, scalb_, alpha, denom, tempa, tempb, tausq: Double;
begin
  one := 1.0;
  zero := 0.0;
  nptm := npt - n - 1;

  { Rotations that put zeros in the KNEW-th row of ZMAT. }
  jl := 1;
  for j := 2 to nptm do
    begin
      if j = idz then
        jl := idz
      else if Mat(zmat, npt, knew, j) <> zero then
        begin
          temp := Sqrt(Sqr(Mat(zmat, npt, knew, jl)) + Sqr(Mat(zmat, npt, knew, j)));
          tempa := Mat(zmat, npt, knew, jl) / temp;
          tempb := Mat(zmat, npt, knew, j) / temp;
          for i__ := 1 to npt do
            begin
              temp := tempa * Mat(zmat, npt, i__, jl) + tempb * Mat(zmat, npt, i__, j);
              Set_Mat(zmat, npt, i__, j, tempa * Mat(zmat, npt, i__, j) - tempb * Mat(zmat, npt, i__, jl));
              Set_Mat(zmat, npt, i__, jl, temp);
            end;
          Set_Mat(zmat, npt, knew, j, zero);
        end;
    end;

  { The first NPT components of the KNEW-th column of HLAG, and the parameters
    of the updating formula. }
  tempa := Mat(zmat, npt, knew, 1);
  if idz >= 2 then
    tempa := -tempa;
  if jl > 1 then
    tempb := Mat(zmat, npt, knew, jl);
  for i__ := 1 to npt do
    begin
      w[i__ - 1] := tempa * Mat(zmat, npt, i__, 1);
      if jl > 1 then
        w[i__ - 1] := w[i__ - 1] + tempb * Mat(zmat, npt, i__, jl);
    end;
  alpha := w[knew - 1];
  tau := vlag[knew - 1];
  tausq := tau * tau;
  denom := alpha * beta + tausq;
  vlag[knew - 1] := vlag[knew - 1] - one;

  { Complete the updating of ZMAT when there is only one nonzero element in
    the KNEW-th row of the new ZMAT. }
  iflag := 0;
  if jl = 1 then
    begin
      temp := Sqrt(Abs(denom));
      tempb := tempa / temp;
      tempa := tau / temp;
      for i__ := 1 to npt do
        Set_Mat(zmat, npt, i__, 1, tempa * Mat(zmat, npt, i__, 1) - tempb * vlag[i__ - 1]);
      if (idz = 1) and (temp < zero) then
        idz := 2;
      if (idz >= 2) and (temp >= zero) then
        iflag := 1;
    end
  else
    begin
      { The alternative case. }
      ja := 1;
      if beta >= zero then
        ja := jl;
      jb := jl + 1 - ja;
      temp := Mat(zmat, npt, knew, jb) / denom;
      tempa := temp * beta;
      tempb := temp * tau;
      temp := Mat(zmat, npt, knew, ja);
      scala := one / Sqrt(Abs(beta) * temp * temp + tausq);
      scalb_ := scala * Sqrt(Abs(denom));
      for i__ := 1 to npt do
        begin
          Set_Mat(zmat, npt, i__, ja, scala * (tau * Mat(zmat, npt, i__, ja) - temp * vlag[i__ - 1]));
          Set_Mat(zmat, npt, i__, jb, scalb_ * (Mat(zmat, npt, i__, jb) - tempa * w[i__ - 1] - tempb * vlag[i__ - 1]));
        end;
      if denom <= zero then
        begin
          if beta < zero then
            Inc(idz);
          if beta >= zero then
            iflag := 1;
        end;
    end;

  { IDZ is reduced here, and usually the first column of ZMAT is exchanged. }
  if iflag = 1 then
    begin
      Dec(idz);
      for i__ := 1 to npt do
        begin
          temp := Mat(zmat, npt, i__, 1);
          Set_Mat(zmat, npt, i__, 1, Mat(zmat, npt, i__, idz));
          Set_Mat(zmat, npt, i__, idz, temp);
        end;
    end;

  { Finally, update the matrix BMAT. }
  for j := 1 to n do
    begin
      jp := npt + j;
      w[jp - 1] := Mat(bmat, ndim_, knew, j);
      tempa := (alpha * vlag[jp - 1] - tau * w[jp - 1]) / denom;
      tempb := (-beta * w[jp - 1] - tau * vlag[jp - 1]) / denom;
      for i__ := 1 to jp do
        begin
          Set_Mat(bmat, ndim_, i__, j, Mat(bmat, ndim_, i__, j) + tempa * vlag[i__ - 1] + tempb * w[i__ - 1]);
          if i__ > npt then
            Set_Mat(bmat, ndim_, jp, i__ - npt, Mat(bmat, ndim_, i__, j));
        end;
    end;
end;

{ ------------------------------------------------------------------------- }
{ Newuob: the main calculation of NEWUOA (newuob.f, newuoa.c 1583-2485).     }
{ The work arrays are the slices of W partitioned by the entry routine.      }
{ ------------------------------------------------------------------------- }
function Newuob(const opt: TNloptOpt; const n, npt: Integer; const x: PLFloat;
  const rhobeg, rhoend: Double; var minf: Double; xbase, xopt, xnew, xpt,
  fval, gq, hq, pq, bmat, zmat, d__, vlag, w: PLFloat;
  var ndim_: Integer; const lb, ub: PLFloat): TNloptResult;
label
  L50, L70, L90, L100, L120, L290, L310, L410, L460, L490, L530;
var
  i__, j, k, ih, nh, nf, ip, jp, np, nfm, nfmm, knew, kopt, nptm, ksave, nfsav,
  itemp, ktemp, itest, idz, ipt, jpt: Integer;
  f, dx, one, dsq, rho, sum, fbeg, diff, half, beta, gisq, temp, suma, sumb,
  fopt, bsum, gqsq, zero, xipt, xjpt, sumz, diffa, diffb, diffc, hdiag, alpha,
  delta, recip, reciq, fsave, dnorm, ratio, dstep, tenth, vquad, tempq, rhosq,
  detrat, crvmin, distsq, xoptsq: Double;
  rc, rc2: TNloptResult;
begin
  half := 0.5;
  one := 1.0;
  tenth := 0.1;
  zero := 0.0;
  np := n + 1;
  nh := n * np div 2;
  nptm := npt - np;

  { The initial elements of XPT, BMAT, HQ, PQ and ZMAT are zero. }
  for j := 1 to n do
    begin
      xbase[j - 1] := x[j - 1];
      for k := 1 to npt do
        Set_Mat(xpt, npt, k, j, zero);
      for i__ := 1 to ndim_ do
        Set_Mat(bmat, ndim_, i__, j, zero);
    end;
  for ih := 1 to nh do
    hq[ih - 1] := zero;
  for k := 1 to npt do
    begin
      pq[k - 1] := zero;
      for j := 1 to nptm do
        Set_Mat(zmat, npt, k, j, zero);
    end;

  { The initial interpolation points are set at the displacements given in
    XPT; NF becomes one more than the number of function values so far. }
  rhosq := rhobeg * rhobeg;
  recip := one / rhosq;
  reciq := Sqrt(half) / rhosq;
  nf := 0;
  f := zero;
  fbeg := zero;
  fopt := 0;
  fsave := 0;
  kopt := 1;
  knew := 0;
  ksave := 0;
  nfsav := 0;
  idz := 1;
  ipt := 0;
  jpt := 0;
  xipt := zero;
  xjpt := zero;
  rho := zero;
  delta := zero;
  ratio := zero;
  dnorm := zero;
  crvmin := zero;
  xoptsq := zero;
  dstep := zero;
  diffa := zero;
  diffb := zero;
  diffc := zero;
  itest := 0;
  rc := NLOPT_SUCCESS;

L50:
  nfm := nf;
  nfmm := nf - n;
  Inc(nf);
  if nfm <= n * 2 then
    begin
      if (nfm >= 1) and (nfm <= n) then
        Set_Mat(xpt, npt, nf, nfm, rhobeg)
      else if nfm > n then
        Set_Mat(xpt, npt, nf, nfmm, -rhobeg);
    end
  else
    begin
      itemp := (nfmm - 1) div n;
      jpt := nfm - itemp * n - n;
      ipt := jpt + itemp;
      if ipt > n then
        begin
          itemp := jpt;
          jpt := ipt - n;
          ipt := itemp;
        end;
      xipt := rhobeg;
      if fval[ipt + np - 1] < fval[ipt - 1] then
        xipt := -xipt;
      xjpt := rhobeg;
      if fval[jpt + np - 1] < fval[jpt - 1] then
        xjpt := -xjpt;
      Set_Mat(xpt, npt, nf, ipt, xipt);
      Set_Mat(xpt, npt, nf, jpt, xjpt);
    end;

  { The next value of F is calculated; label L70 follows that calculation. }
  for j := 1 to n do
    x[j - 1] := Mat(xpt, npt, nf, j) + xbase[j - 1];
  if (lb <> nil) and (ub <> nil) then
    for j := 1 to n do
      begin
        if x[j - 1] < lb[j - 1] then
          x[j - 1] := lb[j - 1]
        else if x[j - 1] > ub[j - 1] then
          x[j - 1] := ub[j - 1];
      end;
  goto L310;

L70:
  fval[nf - 1] := f;
  if nf = 1 then
    begin
      fbeg := f;
      fopt := f;
      kopt := 1;
    end
  else if f < fopt then
    begin
      fopt := f;
      kopt := nf;
    end;

  { The nonzero initial elements of BMAT and of the model when NF <= 2*N+1. }
  if nfm <= n * 2 then
    begin
      if (nfm >= 1) and (nfm <= n) then
        begin
          gq[nfm - 1] := (f - fbeg) / rhobeg;
          if npt < nf + n then
            begin
              Set_Mat(bmat, ndim_, 1, nfm, -one / rhobeg);
              Set_Mat(bmat, ndim_, nf, nfm, one / rhobeg);
              Set_Mat(bmat, ndim_, npt + nfm, nfm, -half * rhosq);
            end;
        end
      else if nfm > n then
        begin
          Set_Mat(bmat, ndim_, nf - n, nfmm, half / rhobeg);
          Set_Mat(bmat, ndim_, nf, nfmm, -half / rhobeg);
          Set_Mat(zmat, npt, 1, nfmm, -reciq - reciq);
          Set_Mat(zmat, npt, nf - n, nfmm, reciq);
          Set_Mat(zmat, npt, nf, nfmm, reciq);
          ih := nfmm * (nfmm + 1) div 2;
          temp := (fbeg - f) / rhobeg;
          hq[ih - 1] := (gq[nfmm - 1] - temp) / rhobeg;
          gq[nfmm - 1] := half * (gq[nfmm - 1] + temp);
        end;

      { Off-diagonal second derivatives of the Lagrange functions and of the
        initial model. }
    end
  else
    begin
      ih := ipt * (ipt - 1) div 2 + jpt;
      if xipt < zero then
        ipt := ipt + n;
      if xjpt < zero then
        jpt := jpt + n;
      Set_Mat(zmat, npt, 1, nfmm, recip);
      Set_Mat(zmat, npt, nf, nfmm, recip);
      Set_Mat(zmat, npt, ipt + 1, nfmm, -recip);
      Set_Mat(zmat, npt, jpt + 1, nfmm, -recip);
      hq[ih - 1] := (fbeg - fval[ipt - 1] - fval[jpt - 1] + f) / (xipt * xjpt);
    end;
  if nf < npt then
    goto L50;

  { The initial model is complete: start the iterative procedure. }
  rho := rhobeg;
  delta := rho;
  idz := 1;
  diffa := zero;
  diffb := zero;
  itest := 0;
  xoptsq := zero;
  for i__ := 1 to n do
    begin
      xopt[i__ - 1] := Mat(xpt, npt, kopt, i__);
      xoptsq := xoptsq + Sqr(xopt[i__ - 1]);
    end;

L90:
  nfsav := nf;

  { The next trust region step and a test of its length; KNEW is set to -1
    if the next F is calculated to improve the model. }
L100:
  knew := 0;
  rc2 := Trsapp(n, npt, xopt, xpt, gq, hq, pq, delta, d__, @w[0], @w[np - 1],
    @w[np + n - 1], @w[np + n * 2 - 1], crvmin, xbase, lb, ub, opt);
  if rc2 < 0 then
    begin
      rc := rc2;
      goto L530;
    end;
  dsq := zero;
  for i__ := 1 to n do
    dsq := dsq + Sqr(d__[i__ - 1]);
  dnorm := delta;
  if Sqrt(dsq) < dnorm then
    dnorm := Sqrt(dsq);
  if dnorm < half * rho then
    begin
      knew := -1;
      delta := tenth * delta;
      ratio := -1.0;
      if delta <= rho * 1.5 then
        delta := rho;
      if nf <= nfsav + 2 then
        goto L460;
      temp := crvmin * 0.125 * rho * rho;
      if diffa > diffb then
        tempq := diffa
      else
        tempq := diffb;
      if diffc > tempq then
        tempq := diffc;
      if temp <= tempq then
        goto L460;
      goto L490;
    end;

  { XBASE is shifted if XOPT may be too far from it.  First the changes to
    BMAT that do not depend on ZMAT. }
L120:
  if dsq <= xoptsq * 0.001 then
    begin
      tempq := xoptsq * 0.25;
      for k := 1 to npt do
        begin
          sum := zero;
          for i__ := 1 to n do
            sum := sum + Mat(xpt, npt, k, i__) * xopt[i__ - 1];
          temp := pq[k - 1] * sum;
          sum := sum - half * xoptsq;
          w[npt + k - 1] := sum;
          for i__ := 1 to n do
            begin
              gq[i__ - 1] := gq[i__ - 1] + temp * Mat(xpt, npt, k, i__);
              Set_Mat(xpt, npt, k, i__, Mat(xpt, npt, k, i__) - half * xopt[i__ - 1]);
              vlag[i__ - 1] := Mat(bmat, ndim_, k, i__);
              w[i__ - 1] := sum * Mat(xpt, npt, k, i__) + tempq * xopt[i__ - 1];
              ip := npt + i__;
              for j := 1 to i__ do
                Set_Mat(bmat, ndim_, ip, j, Mat(bmat, ndim_, ip, j) + vlag[i__ - 1] * w[j - 1] + w[i__ - 1] * vlag[j - 1]);
            end;
        end;

      { Then the revisions of BMAT that depend on ZMAT. }
      for k := 1 to nptm do
        begin
          sumz := zero;
          for i__ := 1 to npt do
            begin
              sumz := sumz + Mat(zmat, npt, i__, k);
              w[i__ - 1] := w[npt + i__ - 1] * Mat(zmat, npt, i__, k);
            end;
          for j := 1 to n do
            begin
              sum := tempq * sumz * xopt[j - 1];
              for i__ := 1 to npt do
                sum := sum + w[i__ - 1] * Mat(xpt, npt, i__, j);
              vlag[j - 1] := sum;
              if k < idz then
                sum := -sum;
              for i__ := 1 to npt do
                Set_Mat(bmat, ndim_, i__, j, Mat(bmat, ndim_, i__, j) + sum * Mat(zmat, npt, i__, k));
            end;
          for i__ := 1 to n do
            begin
              ip := i__ + npt;
              temp := vlag[i__ - 1];
              if k < idz then
                temp := -temp;
              for j := 1 to i__ do
                Set_Mat(bmat, ndim_, ip, j, Mat(bmat, ndim_, ip, j) + temp * vlag[j - 1]);
            end;
        end;

      { Complete the shift of XBASE, including the model parameters. }
      ih := 0;
      for j := 1 to n do
        begin
          w[j - 1] := zero;
          for k := 1 to npt do
            begin
              w[j - 1] := w[j - 1] + pq[k - 1] * Mat(xpt, npt, k, j);
              Set_Mat(xpt, npt, k, j, Mat(xpt, npt, k, j) - half * xopt[j - 1]);
            end;
          for i__ := 1 to j do
            begin
              Inc(ih);
              if i__ < j then
                gq[j - 1] := gq[j - 1] + hq[ih - 1] * xopt[i__ - 1];
              gq[i__ - 1] := gq[i__ - 1] + hq[ih - 1] * xopt[j - 1];
              hq[ih - 1] := hq[ih - 1] + w[i__ - 1] * xopt[j - 1] + xopt[i__ - 1] * w[j - 1];
              Set_Mat(bmat, ndim_, npt + i__, j, Mat(bmat, ndim_, npt + j, i__));
            end;
        end;
      for j := 1 to n do
        begin
          xbase[j - 1] := xbase[j - 1] + xopt[j - 1];
          xopt[j - 1] := zero;
        end;
      xoptsq := zero;
    end;

  { The model step is picked if KNEW is positive; a different D may be chosen
    later if the choice by Biglag causes cancellation in DENOM. }
  if knew > 0 then
    begin
      rc2 := Biglag(n, npt, xopt, xpt, bmat, zmat, idz, ndim_, knew, dstep,
        d__, @vlag[0], @vlag[npt], @w[0], @w[np - 1], @w[np + n - 1], alpha,
        xbase, lb, ub);
      if rc2 < 0 then
        begin
          rc := rc2;
          goto L530;
        end;
    end;

  { VLAG and BETA for the current choice of D; W(1..NPT) holds W_check. }
  for k := 1 to npt do
    begin
      suma := zero;
      sumb := zero;
      sum := zero;
      for j := 1 to n do
        begin
          suma := suma + Mat(xpt, npt, k, j) * d__[j - 1];
          sumb := sumb + Mat(xpt, npt, k, j) * xopt[j - 1];
          sum := sum + Mat(bmat, ndim_, k, j) * d__[j - 1];
        end;
      w[k - 1] := suma * (half * suma + sumb);
      vlag[k - 1] := sum;
    end;
  beta := zero;
  for k := 1 to nptm do
    begin
      sum := zero;
      for i__ := 1 to npt do
        sum := sum + Mat(zmat, npt, i__, k) * w[i__ - 1];
      if k < idz then
        begin
          beta := beta + sum * sum;
          sum := -sum;
        end
      else
        beta := beta - sum * sum;
      for i__ := 1 to npt do
        vlag[i__ - 1] := vlag[i__ - 1] + sum * Mat(zmat, npt, i__, k);
    end;
  bsum := zero;
  dx := zero;
  for j := 1 to n do
    begin
      sum := zero;
      for i__ := 1 to npt do
        sum := sum + w[i__ - 1] * Mat(bmat, ndim_, i__, j);
      bsum := bsum + sum * d__[j - 1];
      jp := npt + j;
      for k := 1 to n do
        sum := sum + Mat(bmat, ndim_, jp, k) * d__[k - 1];
      vlag[jp - 1] := sum;
      bsum := bsum + sum * d__[j - 1];
      dx := dx + d__[j - 1] * xopt[j - 1];
    end;
  beta := dx * dx + dsq * (xoptsq + dx + dx + half * dsq) + beta - bsum;
  vlag[kopt - 1] := vlag[kopt - 1] + one;

  { If the cancellation in DENOM is unacceptable, Bigden calculates an
    alternative model step, XNEW being used as working space. }
  if knew > 0 then
    begin
      if vlag[knew - 1] = zero then
        begin
          rc := NLOPT_ROUNDOFF_LIMITED;
          goto L530;
        end;
      temp := one + alpha * beta / Sqr(vlag[knew - 1]);
      if Abs(temp) <= 0.8 then
        begin
          rc2 := Bigden(n, npt, xopt, xpt, bmat, zmat, idz, ndim_, kopt, knew,
            d__, w, vlag, xnew, @w[ndim_], @w[ndim_ * 6], beta, xbase, lb, ub);
          if rc2 < 0 then
            begin
              rc := rc2;
              goto L530;
            end;
        end;
    end;

  { The next value of the objective function. }
L290:
  for i__ := 1 to n do
    begin
      xnew[i__ - 1] := xopt[i__ - 1] + d__[i__ - 1];
      x[i__ - 1] := xbase[i__ - 1] + xnew[i__ - 1];
    end;
  if (lb <> nil) and (ub <> nil) then
    for j := 1 to n do
      begin
        if x[j - 1] < lb[j - 1] then
          x[j - 1] := lb[j - 1]
        else if x[j - 1] > ub[j - 1] then
          x[j - 1] := ub[j - 1];
      end;
  Inc(nf);

L310:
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
    goto L530;

  f := opt.Eval(@x[0], nil);
  if f < opt.Minf_Max then
    begin
      rc := NLOPT_STOPVAL_REACHED;
      goto L530;
    end;

  if nf <= npt then
    goto L70;
  if knew = -1 then
    goto L530;

  { The change in F predicted by the model, and the error DIFF of the
    prediction. }
  vquad := zero;
  ih := 0;
  for j := 1 to n do
    begin
      vquad := vquad + d__[j - 1] * gq[j - 1];
      for i__ := 1 to j do
        begin
          Inc(ih);
          temp := d__[i__ - 1] * xnew[j - 1] + d__[j - 1] * xopt[i__ - 1];
          if i__ = j then
            temp := half * temp;
          vquad := vquad + temp * hq[ih - 1];
        end;
    end;
  for k := 1 to npt do
    vquad := vquad + pq[k - 1] * w[k - 1];
  diff := f - fopt - vquad;
  diffc := diffb;
  diffb := diffa;
  diffa := Abs(diff);
  if dnorm > rho then
    nfsav := nf;

  { FOPT and XOPT are updated if the new F is the least value so far. }
  fsave := fopt;
  if f < fopt then
    begin
      fopt := f;
      xoptsq := zero;
      for i__ := 1 to n do
        begin
          xopt[i__ - 1] := xnew[i__ - 1];
          xoptsq := xoptsq + Sqr(xopt[i__ - 1]);
        end;
      if opt.Stop_Ftol(fopt, fsave) then
        begin
          rc := NLOPT_FTOL_REACHED;
          goto L530;
        end;
    end;
  ksave := knew;
  if knew > 0 then
    goto L410;

  { The next DELTA after a trust region step. }
  if vquad >= zero then
    goto L530;
  ratio := (f - fsave) / vquad;
  if ratio <= tenth then
    delta := half * dnorm
  else if ratio <= 0.7 then
    begin
      temp := half * delta;
      if dnorm > temp then
        temp := dnorm;
      delta := temp;
    end
  else
    begin
      temp := half * delta;
      if dnorm + dnorm > temp then
        temp := dnorm + dnorm;
      delta := temp;
    end;
  if delta <= rho * 1.5 then
    delta := rho;

  { KNEW = the index of the next interpolation point to be deleted. }
  temp := tenth * delta;
  if rho > temp then
    temp := rho;
  rhosq := temp * temp;
  ktemp := 0;
  detrat := zero;
  if f >= fsave then
    begin
      ktemp := kopt;
      detrat := one;
    end;
  for k := 1 to npt do
    begin
      hdiag := zero;
      for j := 1 to nptm do
        begin
          temp := one;
          if j < idz then
            temp := -one;
          hdiag := hdiag + temp * Sqr(Mat(zmat, npt, k, j));
        end;
      temp := Abs(beta * hdiag + Sqr(vlag[k - 1]));
      distsq := zero;
      for j := 1 to n do
        distsq := distsq + Sqr(Mat(xpt, npt, k, j) - xopt[j - 1]);
      if distsq > rhosq then
        begin
          temp := temp * (distsq / rhosq) * Sqr(distsq / rhosq);
        end;
      if (temp > detrat) and (k <> ktemp) then
        begin
          detrat := temp;
          knew := k;
        end;
    end;
  if knew = 0 then
    goto L460;

  { BMAT, ZMAT and IDZ are updated so that the KNEW-th interpolation point
    can be moved; the explicit second derivative term comes first. }
L410:
  Update(n, npt, bmat, zmat, idz, ndim_, knew, vlag, beta, w);
  fval[knew - 1] := f;
  ih := 0;
  for i__ := 1 to n do
    begin
      temp := pq[knew - 1] * Mat(xpt, npt, knew, i__);
      for j := 1 to i__ do
        begin
          Inc(ih);
          hq[ih - 1] := hq[ih - 1] + temp * Mat(xpt, npt, knew, j);
        end;
    end;
  pq[knew - 1] := zero;

  { The other second derivative parameters, then the gradient of the model,
    and the new interpolation point. }
  for j := 1 to nptm do
    begin
      temp := diff * Mat(zmat, npt, knew, j);
      if j < idz then
        temp := -temp;
      for k := 1 to npt do
        pq[k - 1] := pq[k - 1] + temp * Mat(zmat, npt, k, j);
    end;
  gqsq := zero;
  for i__ := 1 to n do
    begin
      gq[i__ - 1] := gq[i__ - 1] + diff * Mat(bmat, ndim_, knew, i__);
      gqsq := gqsq + Sqr(gq[i__ - 1]);
      Set_Mat(xpt, npt, knew, i__, xnew[i__ - 1]);
    end;

  { If a trust region step makes a small change to F, the gradient of the
    least Frobenius norm interpolant at XBASE is calculated into W, VLAG
    holding the right hand sides. }
  if (ksave = 0) and (delta = rho) then
    begin
      if Abs(ratio) > 0.01 then
        itest := 0
      else
        begin
          for k := 1 to npt do
            vlag[k - 1] := fval[k - 1] - fval[kopt - 1];
          gisq := zero;
          for i__ := 1 to n do
            begin
              sum := zero;
              for k := 1 to npt do
                sum := sum + Mat(bmat, ndim_, k, i__) * vlag[k - 1];
              gisq := gisq + sum * sum;
              w[i__ - 1] := sum;
            end;

          { Test whether to replace the model by the least Frobenius norm
            interpolant. }
          Inc(itest);
          if gqsq < gisq * 100 then
            itest := 0;
          if itest >= 3 then
            begin
              for i__ := 1 to n do
                gq[i__ - 1] := w[i__ - 1];
              for ih := 1 to nh do
                hq[ih - 1] := zero;
              for j := 1 to nptm do
                begin
                  w[j - 1] := zero;
                  for k := 1 to npt do
                    w[j - 1] := w[j - 1] + vlag[k - 1] * Mat(zmat, npt, k, j);
                  if j < idz then
                    w[j - 1] := -w[j - 1];
                end;
              for k := 1 to npt do
                begin
                  pq[k - 1] := zero;
                  for j := 1 to nptm do
                    pq[k - 1] := pq[k - 1] + Mat(zmat, npt, k, j) * w[j - 1];
                end;
              itest := 0;
            end;
        end;
    end;
  if f < fsave then
    kopt := knew;

  { A sufficient decrease in F branches back for another trust region step;
    KSAVE > 0 when the new F came from a model step. }
  if f <= fsave + tenth * vquad then
    goto L100;
  if ksave > 0 then
    goto L100;

  { Otherwise, check whether the interpolation points are close enough to the
    best point so far. }
  knew := 0;
L460:
  distsq := delta * 4 * delta;
  for k := 1 to npt do
    begin
      sum := zero;
      for j := 1 to n do
        sum := sum + Sqr(Mat(xpt, npt, k, j) - xopt[j - 1]);
      if sum > distsq then
        begin
          knew := k;
          distsq := sum;
        end;
    end;

  { If KNEW is positive, DSTEP is set and the code branches back to generate
    a model step. }
  if knew > 0 then
    begin
      temp := tenth * Sqrt(distsq);
      if half * delta < temp then
        temp := half * delta;
      dstep := temp;
      if rho > dstep then
        dstep := rho;
      dsq := dstep * dstep;
      goto L120;
    end;
  if ratio > zero then
    goto L100;
  if delta > rho then
    goto L100;
  if dnorm > rho then
    goto L100;

  { The calculations with the current value of RHO are complete; pick the next
    values of RHO and DELTA. }
L490:
  if rho > rhoend then
    begin
      delta := half * rho;
      ratio := rho / rhoend;
      if ratio <= 16 then
        rho := rhoend
      else if ratio <= 250 then
        rho := Sqrt(ratio) * rhoend
      else
        rho := tenth * rho;
      if rho > delta then
        delta := rho;
      goto L90;
    end;

  { Return, after another Newton-Raphson step if it is too short to have been
    tried before. }
  if knew = -1 then
    goto L290;
  rc := NLOPT_XTOL_REACHED;

L530:
  if fopt <= f then
    begin
      for i__ := 1 to n do
        x[i__ - 1] := xbase[i__ - 1] + xopt[i__ - 1];
      f := fopt;
    end;
  minf := f;
  Result := rc;
end;

{ ------------------------------------------------------------------------- }
{ Entry point: partition of the work array and the call of Newuob (newuoa.f / }
{ newuoa.c 2490-2580).  The bounded variant passes the real bounds, which     }
{ switches Trsapp, Biglag and Bigden to their LD_MMA based paths.            }
{ ------------------------------------------------------------------------- }
function NLOpt_NEWUOA_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double; const with_bounds: Boolean): TNloptResult;
var
  n, npt, np, nptm, ndim_, j, wlen, ixbase, ixopt, ixnew, ixpt, ifv, igq,
  ihq, ipq, ibmat, izmat, idd, ivl, iw: Integer;
  wbuf, step_vec, lbv, ubv: TLVec;
  lbp, ubp, xtolp: PLFloat;
  rhobeg, rhoend, mn: Double;
  bounded: Boolean;
begin
  n := opt.N;
  if Length(x) <> n then
    Exit(NLOPT_INVALID_ARGS);
  if n < 2 then
    begin
      opt.Set_ErrMsg(Format('NEWUOA: dimension %d must be >= 2', [n]));
      Exit(NLOPT_INVALID_ARGS);
    end;
  npt := n * 2 + 1;
  np := n + 1;
  nptm := npt - np;
  ndim_ := npt + n;

  { optimize.c: the trust region radius starts at the smallest |dx| step. }
  SetLength(step_vec, n);
  opt.Get_Initial_Step(@x[0], @step_vec[0]);
  rhobeg := Infinity;
  for j := 0 to n - 1 do
    if Abs(step_vec[j]) < rhobeg then
      rhobeg := Abs(step_vec[j]);
  if NLOPT_Is_Inf(rhobeg) or (rhobeg <= 0) then
    rhobeg := 1.0;

  { newuob.f: RHOEND comes from the NLopt stopping tolerances. }
  rhoend := opt.Get_Xtol_Rel * rhobeg;
  xtolp := opt.Xtol_Abs_Ptr;
  if xtolp <> nil then
    for j := 0 to n - 1 do
      if rhoend < xtolp[j] then
        rhoend := xtolp[j];

  { Bounds are passed only when at least one of them is active, because the
    C code tests (lb && ub) to select the bounded subproblems. }
  lbp := nil;
  ubp := nil;
  if with_bounds then
    begin
      SetLength(lbv, n);
      SetLength(ubv, n);
      bounded := False;
      for j := 0 to n - 1 do
        begin
          lbv[j] := opt.Lower_Bounds_Ptr[j];
          ubv[j] := opt.Upper_Bounds_Ptr[j];
          if (lbv[j] <> NegInfinity) or (ubv[j] <> Infinity) then
            bounded := True;
        end;
      if bounded then
        begin
          lbp := @lbv[0];
          ubp := @ubv[0];
        end;
    end;

  wlen := (npt + 13) * (npt + n) + 3 * (n * (n + 3)) div 2;
  SetLength(wbuf, wlen);
  ixbase := 0;
  ixopt := ixbase + n;
  ixnew := ixopt + n;
  ixpt := ixnew + n;
  ifv := ixpt + n * npt;
  igq := ifv + npt;
  ihq := igq + n;
  ipq := ihq + n * np div 2;
  ibmat := ipq + npt;
  izmat := ibmat + ndim_ * n;
  idd := izmat + npt * nptm;
  ivl := idd + n;
  iw := ivl + ndim_;

  mn := minf;
  Result := Newuob(opt, n, npt, @x[0], rhobeg, rhoend, mn,
    @wbuf[ixbase], @wbuf[ixopt], @wbuf[ixnew], @wbuf[ixpt], @wbuf[ifv],
    @wbuf[igq], @wbuf[ihq], @wbuf[ipq], @wbuf[ibmat], @wbuf[izmat],
    @wbuf[idd], @wbuf[ivl], @wbuf[iw], ndim_, lbp, ubp);
  minf := mn;
end;

function NLOpt_Newuoa_Unbounded(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;
begin
  Result := NLOpt_NEWUOA_Minimize(opt, x, minf, False);
end;

function NLOpt_Newuoa_Bounded(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;
begin
  Result := NLOpt_NEWUOA_Minimize(opt, x, minf, True);
end;

initialization
  Register_NLOPT_Algorithm(nlopt_LN_NEWUOA, @NLOpt_Newuoa_Unbounded);
  Register_NLOPT_Algorithm(nlopt_LN_NEWUOA_BOUND, @NLOpt_Newuoa_Bounded);

end.
