{*******************************************************************************
 * Z.Learn.NLOPT.BOBYQA - NLOPT_LN_BOBYQA                                    *
 *                                                                            *
 * Faithful port of src\algs\bobyqa\bobyqa.c (NLopt 2.8.0), which is M. J. D. *
 * Powell's BOBYQA (2009) converted from Fortran, plus the rescaling that the *
 * NLopt wrapper applies so that every initial step dx[i] becomes dx[0].      *
 *                                                                            *
 * Routines:                                                                  *
 *   Update  - revision of BMAT and ZMAT when an interpolation point moves    *
 *   Rescue  - replacement of interpolation points that are too far away      *
 *   Altmov  - alternative trial point when the updating denominator is small *
 *   Trsbox  - trust region step by truncated conjugate gradients             *
 *   Prelim  - construction of the initial quadratic model                    *
 *   Bobyqb  - the main calculation                                           *
 *   NLOpt_BOBYQA_Minimize - entry that rescales, partitions W and calls Bobyqb*
 *                                                                            *
 * The unit keeps the original subroutine structure, the 1-based indexing and *
 * the work array partition, so that the operation order of the C code, and   *
 * therefore the rounding, is preserved.                                      *
 *******************************************************************************}

unit Z.Learn.NLOPT.BOBYQA;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{ Pointer math is enabled AFTER Z.Define.inc: that include ends by turning
  pointer math off, so an earlier switch would be silently cancelled and every
  a[i] in this C port would fail with E2016. }
{$POINTERMATH ON}

interface

uses
  SysUtils, Math, Z.Core, Z.Learn.Type_LIB,
  Z.Learn.NLOPT.Types, Z.Learn.NLOPT;

{ Minimizes opt's objective with BOBYQA starting from x, writing the best value
  found to minf.  Bounds are required by the algorithm; unbounded dimensions are
  given a wide but finite interval by the entry routine. }
function NLOpt_BOBYQA_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;

implementation


{ Column-major access of the C arrays: a[i + j*ld] with 1-based i, j. }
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
{ The rescaled objective: BOBYQA works in the rescaled variables xs = x/s,    }
{ so the user function is called after multiplying back by S (rescale_fun).   }
{ ------------------------------------------------------------------------- }
function Bobyqa_Eval(const opt: TNloptOpt; const s: PLFloat; const n: Integer;
  const xs, work: PLFloat): Double;
var
  i: Integer;
begin
  for i := 0 to n - 1 do
    work[i] := xs[i] * s[i];
  Result := opt.Eval(@work[0], nil);
end;
{ ------------------------------------------------------------------------- }
{ Update: BMAT and ZMAT are revised for the new position of the KNEW-th       }
{ interpolation point (update.f, bobyqa.c 18-140).  ZMAT is factorized as     }
{ ZMAT*ZMAT^T here, so no sign array is needed.                               }
{ ------------------------------------------------------------------------- }
procedure Update(const n, npt: Integer; const bmat, zmat: PLFloat;
  const ndim_: Integer; const vlag: PLFloat; const beta, denom: Double;
  const knew: Integer; const w: PLFloat);
var
  i__, j, k, jp, nptm: Integer;
  one, tau, temp, zero, alpha, tempa, tempb, ztest: Double;
begin
  one := 1.0;
  zero := 0.0;
  nptm := npt - n - 1;
  ztest := zero;
  for k := 1 to npt do
    for j := 1 to nptm do
      if Abs(Mat(zmat, npt, k, j)) > ztest then
        ztest := Abs(Mat(zmat, npt, k, j));
  ztest := ztest * 1e-20;

  { Rotations that put zeros in the KNEW-th row of ZMAT. }
  for j := 2 to nptm do
    begin
      if Abs(Mat(zmat, npt, knew, j)) > ztest then
        begin
          temp := Sqrt(Sqr(Mat(zmat, npt, knew, 1)) + Sqr(Mat(zmat, npt, knew, j)));
          tempa := Mat(zmat, npt, knew, 1) / temp;
          tempb := Mat(zmat, npt, knew, j) / temp;
          for i__ := 1 to npt do
            begin
              temp := tempa * Mat(zmat, npt, i__, 1) + tempb * Mat(zmat, npt, i__, j);
              Set_Mat(zmat, npt, i__, j, tempa * Mat(zmat, npt, i__, j) - tempb * Mat(zmat, npt, i__, 1));
              Set_Mat(zmat, npt, i__, 1, temp);
            end;
        end;
      Set_Mat(zmat, npt, knew, j, zero);
    end;

  { The first NPT components of the KNEW-th column of HLAG in W. }
  for i__ := 1 to npt do
    w[i__ - 1] := Mat(zmat, npt, knew, 1) * Mat(zmat, npt, i__, 1);
  alpha := w[knew - 1];
  tau := vlag[knew - 1];
  vlag[knew - 1] := vlag[knew - 1] - one;

  { Complete the updating of ZMAT. }
  temp := Sqrt(denom);
  tempb := Mat(zmat, npt, knew, 1) / temp;
  tempa := tau / temp;
  for i__ := 1 to npt do
    Set_Mat(zmat, npt, i__, 1, tempa * Mat(zmat, npt, i__, 1) - tempb * vlag[i__ - 1]);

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
{ Rescue: replaces interpolation points that are too far from the trust      }
{ region centre, restoring the linear independence of the interpolation      }
{ conditions (rescue.f, bobyqa.c 142-741).                                   }
{                                                                           }
{ PTSAUX holds PTSAUX(1,j) in ptsaux[2*j-2] and PTSAUX(2,j) in ptsaux[2*j-1] }
{ (the C code reaches them as ptsaux[(j<<1)+1] and ptsaux[(j<<1)+2] after    }
{ shifting the pointer by three).                                            }
{ ------------------------------------------------------------------------- }
function Rescue(const opt: TNloptOpt; const s, work: PLFloat; const n, npt: Integer;
  const xl, xu: PLFloat; xbase, xpt, fval, xopt, gopt, hq, pq, bmat, zmat,
  sl, su, vlag, ptsaux, ptsid, w: PLFloat; const ndim_: Integer;
  const delta: Double; var kopt: Integer): TNloptResult;
label
  L80, L120, L260, L350;
var
  f: Double;
  i__, j, k, ih, jp, ip, iq, np, iw, ihp, ihq, jpn, kpt, kold, nrem, knew,
  nptm: Integer;
  xp, xq, den, one, sum, diff, half, beta, winc, temp, bsum, zero, hdiag,
  fbase, sfrac, denom, vquad, sumpq, dsqmin, distsq, vlmxsq: Double;
begin
  half := 0.5;
  one := 1.0;
  zero := 0.0;
  np := n + 1;
  sfrac := half / np;
  nptm := npt - np;

  { Shift the interpolation points so that XOPT is the origin, and zero ZMAT. }
  sumpq := zero;
  winc := zero;
  for k := 1 to npt do
    begin
      distsq := zero;
      for j := 1 to n do
        begin
          Set_Mat(xpt, npt, k, j, Mat(xpt, npt, k, j) - xopt[j - 1]);
          distsq := distsq + Sqr(Mat(xpt, npt, k, j));
        end;
      sumpq := sumpq + pq[k - 1];
      w[ndim_ + k - 1] := distsq;
      if distsq > winc then
        winc := distsq;
      for j := 1 to nptm do
        Set_Mat(zmat, npt, k, j, zero);
    end;

  { HQ is updated so that HQ and PQ define the model's second derivatives after
    XBASE has been shifted to the trust region centre. }
  ih := 0;
  for j := 1 to n do
    begin
      w[j - 1] := half * sumpq * xopt[j - 1];
      for k := 1 to npt do
        w[j - 1] := w[j - 1] + pq[k - 1] * Mat(xpt, npt, k, j);
      for i__ := 1 to j do
        begin
          Inc(ih);
          hq[ih - 1] := hq[ih - 1] + w[i__ - 1] * xopt[j - 1] + w[j - 1] * xopt[i__ - 1];
        end;
    end;

  { Shift XBASE, SL, SU and XOPT, zero BMAT and set PTSAUX. }
  for j := 1 to n do
    begin
      xbase[j - 1] := xbase[j - 1] + xopt[j - 1];
      sl[j - 1] := sl[j - 1] - xopt[j - 1];
      su[j - 1] := su[j - 1] - xopt[j - 1];
      xopt[j - 1] := zero;
      if delta < su[j - 1] then
        ptsaux[2 * j - 2] := delta
      else
        ptsaux[2 * j - 2] := su[j - 1];
      if -delta > sl[j - 1] then
        ptsaux[2 * j - 1] := -delta
      else
        ptsaux[2 * j - 1] := sl[j - 1];
      if ptsaux[2 * j - 2] + ptsaux[2 * j - 1] < zero then
        begin
          temp := ptsaux[2 * j - 2];
          ptsaux[2 * j - 2] := ptsaux[2 * j - 1];
          ptsaux[2 * j - 1] := temp;
        end;
      if Abs(ptsaux[2 * j - 1]) < half * Abs(ptsaux[2 * j - 2]) then
        ptsaux[2 * j - 1] := half * ptsaux[2 * j - 2];
      for i__ := 1 to ndim_ do
        Set_Mat(bmat, ndim_, i__, j, zero);
    end;
  fbase := fval[kopt - 1];

  { Identifiers of the artificial points along coordinate directions. }
  ptsid[0] := sfrac;
  for j := 1 to n do
    begin
      jp := j + 1;
      jpn := jp + n;
      ptsid[jp - 1] := j + sfrac;
      if jpn <= npt then
        begin
          ptsid[jpn - 1] := j / np + sfrac;
          temp := one / (ptsaux[2 * j - 2] - ptsaux[2 * j - 1]);
          Set_Mat(bmat, ndim_, jp, j, -temp + one / ptsaux[2 * j - 2]);
          Set_Mat(bmat, ndim_, jpn, j, temp + one / ptsaux[2 * j - 1]);
          Set_Mat(bmat, ndim_, 1, j, -Mat(bmat, ndim_, jp, j) - Mat(bmat, ndim_, jpn, j));
          Set_Mat(zmat, npt, 1, j, Sqrt(2.0) / Abs(ptsaux[2 * j - 2] * ptsaux[2 * j - 1]));
          Set_Mat(zmat, npt, jp, j, Mat(zmat, npt, 1, j) * ptsaux[2 * j - 1] * temp);
          Set_Mat(zmat, npt, jpn, j, -Mat(zmat, npt, 1, j) * ptsaux[2 * j - 2] * temp);
        end
      else
        begin
          Set_Mat(bmat, ndim_, 1, j, -one / ptsaux[2 * j - 2]);
          Set_Mat(bmat, ndim_, jp, j, one / ptsaux[2 * j - 2]);
          Set_Mat(bmat, ndim_, j + npt, j, -half * Sqr(ptsaux[2 * j - 2]));
        end;
    end;

  { Remaining identifiers and their nonzero elements of ZMAT. }
  if npt >= n + np then
    for k := np * 2 to npt do
      begin
        iw := Trunc((k - np - half) / n);
        ip := k - np - iw * n;
        iq := ip + iw;
        if iq > n then
          iq := iq - n;
        ptsid[k - 1] := ip + iq / np + sfrac;
        temp := one / (ptsaux[2 * ip - 2] * ptsaux[2 * iq - 2]);
        Set_Mat(zmat, npt, 1, k - np, temp);
        Set_Mat(zmat, npt, ip + 1, k - np, -temp);
        Set_Mat(zmat, npt, iq + 1, k - np, -temp);
        Set_Mat(zmat, npt, k, k - np, temp);
      end;
  nrem := npt;
  kold := 1;
  knew := kopt;

  { Exchange PTSID(KOLD) with PTSID(KNEW). }
L80:
  for j := 1 to n do
    begin
      temp := Mat(bmat, ndim_, kold, j);
      Set_Mat(bmat, ndim_, kold, j, Mat(bmat, ndim_, knew, j));
      Set_Mat(bmat, ndim_, knew, j, temp);
    end;
  for j := 1 to nptm do
    begin
      temp := Mat(zmat, npt, kold, j);
      Set_Mat(zmat, npt, kold, j, Mat(zmat, npt, knew, j));
      Set_Mat(zmat, npt, knew, j, temp);
    end;
  ptsid[kold - 1] := ptsid[knew - 1];
  ptsid[knew - 1] := zero;
  w[ndim_ + knew - 1] := zero;
  Dec(nrem);
  if knew <> kopt then
    begin
      temp := vlag[kold - 1];
      vlag[kold - 1] := vlag[knew - 1];
      vlag[knew - 1] := temp;

      { The status of KNEW changes from provisional to original; label L350 is
        reached when all the original points are reinstated. }
      Update(n, npt, bmat, zmat, ndim_, vlag, beta, denom, knew, w);
      if nrem = 0 then
        goto L350;
      for k := 1 to npt do
        w[ndim_ + k - 1] := Abs(w[ndim_ + k - 1]);
    end;

  { Pick the index KNEW of an original point that has not yet replaced a
    provisional one. }
L120:
  dsqmin := zero;
  for k := 1 to npt do
    if w[ndim_ + k - 1] > zero then
      if (dsqmin = zero) or (w[ndim_ + k - 1] < dsqmin) then
        begin
          knew := k;
          dsqmin := w[ndim_ + k - 1];
        end;
  if dsqmin = zero then
    goto L260;

  { The W-vector of the chosen original interpolation point. }
  for j := 1 to n do
    w[npt + j - 1] := Mat(xpt, npt, knew, j);
  for k := 1 to npt do
    begin
      sum := zero;
      if k = kopt then
        begin
        end
      else if ptsid[k - 1] = zero then
        begin
          for j := 1 to n do
            sum := sum + w[npt + j - 1] * Mat(xpt, npt, k, j);
        end
      else
        begin
          ip := Trunc(ptsid[k - 1]);
          if ip > 0 then
            sum := w[npt + ip - 1] * ptsaux[2 * ip - 2];
          iq := Trunc(np * ptsid[k - 1] - ip * np);
          if iq > 0 then
            begin
              iw := 1;
              if ip = 0 then
                iw := 2;
              sum := sum + w[npt + iq - 1] * ptsaux[2 * iq - 3 + iw];
            end;
        end;
      w[k - 1] := half * sum * sum;
    end;

  { VLAG and BETA for the updating of H if XPT(KNEW,.) is reinstated. }
  for k := 1 to npt do
    begin
      sum := zero;
      for j := 1 to n do
        sum := sum + Mat(bmat, ndim_, k, j) * w[npt + j - 1];
      vlag[k - 1] := sum;
    end;
  beta := zero;
  for j := 1 to nptm do
    begin
      sum := zero;
      for k := 1 to npt do
        sum := sum + Mat(zmat, npt, k, j) * w[k - 1];
      beta := beta - sum * sum;
      for k := 1 to npt do
        vlag[k - 1] := vlag[k - 1] + sum * Mat(zmat, npt, k, j);
    end;
  bsum := zero;
  distsq := zero;
  for j := 1 to n do
    begin
      sum := zero;
      for k := 1 to npt do
        sum := sum + Mat(bmat, ndim_, k, j) * w[k - 1];
      jp := j + npt;
      bsum := bsum + sum * w[jp - 1];
      for ip := npt + 1 to ndim_ do
        sum := sum + Mat(bmat, ndim_, ip, j) * w[ip - 1];
      bsum := bsum + sum * w[jp - 1];
      vlag[jp - 1] := sum;
      distsq := distsq + Sqr(Mat(xpt, npt, knew, j));
    end;
  beta := half * distsq * distsq + beta - bsum;
  vlag[kopt - 1] := vlag[kopt - 1] + one;

  { KOLD is the provisional point that is deleted to make way for KNEW. }
  denom := zero;
  vlmxsq := zero;
  for k := 1 to npt do
    begin
      if ptsid[k - 1] <> zero then
        begin
          hdiag := zero;
          for j := 1 to nptm do
            hdiag := hdiag + Sqr(Mat(zmat, npt, k, j));
          den := beta * hdiag + Sqr(vlag[k - 1]);
          if den > denom then
            begin
              kold := k;
              denom := den;
            end;
        end;
      if Sqr(vlag[k - 1]) > vlmxsq then
        vlmxsq := Sqr(vlag[k - 1]);
    end;
  if denom <= vlmxsq * 0.01 then
    begin
      w[ndim_ + knew - 1] := -w[ndim_ + knew - 1] - winc;
      goto L120;
    end;
  goto L80;

  { All the final positions have been chosen; the model is brought up to date
    point by point. }
L260:
  for kpt := 1 to npt do
    begin
      if ptsid[kpt - 1] = zero then
        Continue;

      if opt.Stop_Forced then
        Exit(NLOPT_FORCED_STOP)
      else if opt.Stop_Evals then
        Exit(NLOPT_MAXEVAL_REACHED)
      else if opt.Stop_Time then
        Exit(NLOPT_MAXTIME_REACHED);

      ih := 0;
      for j := 1 to n do
        begin
          w[j - 1] := Mat(xpt, npt, kpt, j);
          Set_Mat(xpt, npt, kpt, j, zero);
          temp := pq[kpt - 1] * w[j - 1];
          for i__ := 1 to j do
            begin
              Inc(ih);
              hq[ih - 1] := hq[ih - 1] + temp * w[i__ - 1];
            end;
        end;
      pq[kpt - 1] := zero;
      ip := Trunc(ptsid[kpt - 1]);
      iq := Trunc(np * ptsid[kpt - 1] - ip * np);
      if ip > 0 then
        begin
          xp := ptsaux[2 * ip - 2];
          Set_Mat(xpt, npt, kpt, ip, xp);
        end;
      if iq > 0 then
        begin
          xq := ptsaux[2 * iq - 2];
          if ip = 0 then
            xq := ptsaux[2 * iq - 1];
          Set_Mat(xpt, npt, kpt, iq, xq);
        end;

      { VQUAD = the current model value at the new point. }
      vquad := fbase;
      if ip > 0 then
        begin
          ihp := (ip + ip * ip) div 2;
          vquad := vquad + xp * (gopt[ip - 1] + half * xp * hq[ihp - 1]);
        end;
      if iq > 0 then
        begin
          ihq := (iq + iq * iq) div 2;
          vquad := vquad + xq * (gopt[iq - 1] + half * xq * hq[ihq - 1]);
          if ip > 0 then
            begin
              iw := ihp;
              if ihq > iw then
                iw := ihq;
              iw := iw - Abs(ip - iq);
              vquad := vquad + xp * xq * hq[iw - 1];
            end;
        end;
      for k := 1 to npt do
        begin
          temp := zero;
          if ip > 0 then
            temp := temp + xp * Mat(xpt, npt, k, ip);
          if iq > 0 then
            temp := temp + xq * Mat(xpt, npt, k, iq);
          vquad := vquad + half * pq[k - 1] * temp * temp;
        end;

      { F at the new interpolation point, clipped to the bounds. }
      for i__ := 1 to n do
        begin
          if xl[i__ - 1] > xbase[i__ - 1] + Mat(xpt, npt, kpt, i__) then
            w[i__ - 1] := xl[i__ - 1]
          else if xu[i__ - 1] < xbase[i__ - 1] + Mat(xpt, npt, kpt, i__) then
            w[i__ - 1] := xu[i__ - 1]
          else
            w[i__ - 1] := xbase[i__ - 1] + Mat(xpt, npt, kpt, i__);
          if Mat(xpt, npt, kpt, i__) = sl[i__ - 1] then
            w[i__ - 1] := xl[i__ - 1];
          if Mat(xpt, npt, kpt, i__) = su[i__ - 1] then
            w[i__ - 1] := xu[i__ - 1];
        end;

      f := Bobyqa_Eval(opt, s, n, @w[0], work);
      fval[kpt - 1] := f;
      if f < fval[kopt - 1] then
        kopt := kpt;
      if opt.Stop_Forced then
        Exit(NLOPT_FORCED_STOP)
      else if f < opt.Minf_Max then
        Exit(NLOPT_STOPVAL_REACHED)
      else if opt.Stop_Evals then
        Exit(NLOPT_MAXEVAL_REACHED)
      else if opt.Stop_Time then
        Exit(NLOPT_MAXTIME_REACHED);

      diff := f - vquad;

      { Update the quadratic model. }
      for i__ := 1 to n do
        gopt[i__ - 1] := gopt[i__ - 1] + diff * Mat(bmat, ndim_, kpt, i__);
      for k := 1 to npt do
        begin
          sum := zero;
          for j := 1 to nptm do
            sum := sum + Mat(zmat, npt, k, j) * Mat(zmat, npt, kpt, j);
          temp := diff * sum;
          if ptsid[k - 1] = zero then
            pq[k - 1] := pq[k - 1] + temp
          else
            begin
              ip := Trunc(ptsid[k - 1]);
              iq := Trunc(np * ptsid[k - 1] - ip * np);
              ihq := (iq * iq + iq) div 2;
              if ip = 0 then
                hq[ihq - 1] := hq[ihq - 1] + temp * Sqr(ptsaux[2 * iq - 1])
              else
                begin
                  ihp := (ip * ip + ip) div 2;
                  hq[ihp - 1] := hq[ihp - 1] + temp * Sqr(ptsaux[2 * ip - 2]);
                  if iq > 0 then
                    begin
                      hq[ihq - 1] := hq[ihq - 1] + temp * Sqr(ptsaux[2 * iq - 2]);
                      iw := ihp;
                      if ihq > iw then
                        iw := ihq;
                      iw := iw - Abs(iq - ip);
                      hq[iw - 1] := hq[iw - 1] + temp * ptsaux[2 * ip - 2] * ptsaux[2 * iq - 2];
                    end;
                end;
            end;
        end;
      ptsid[kpt - 1] := zero;
    end;

L350:
  Result := NLOPT_SUCCESS;
end;

{ ------------------------------------------------------------------------- }
{ Altmov: XNEW and the alternative XALT for the KNEW-th interpolation point   }
{ (altmov.f, bobyqa.c 743-1159).  W is used for 2N components: the constrained}
{ Cauchy step and then the downhill XALT.                                     }
{ ------------------------------------------------------------------------- }
procedure Altmov(const n, npt: Integer; const xpt, xopt, bmat, zmat: PLFloat;
  const ndim_: Integer; const sl, su: PLFloat; const kopt, knew: Integer;
  const adelt: Double; const xnew, xalt, glag, hcol, w: PLFloat;
  var alpha, cauchy: Double);
label
  L100, L120, L200;
var
  i__, j, k, ilbd, isbd, iubd, ksav, iflag, ibdsav: Integer;
  ha, gw, one, diff, half, slbd, vlag, subd, temp, step, zero, curv, scale,
  csave, tempa, tempb, tempd, const__, sumin, ggfree, dderiv, bigstp, predsq,
  presav, distsq, stpsav, wfixsq, wsqsav: Double;
begin
  half := 0.5;
  one := 1.0;
  zero := 0.0;
  const__ := one + Sqrt(2.0);
  ksav := 0;
  step := 0;
  csave := 0;
  stpsav := 0;
  ibdsav := 0;

  { The leading elements of the KNEW-th column of H. }
  for k := 1 to npt do
    hcol[k - 1] := zero;
  for j := 1 to npt - n - 1 do
    begin
      temp := Mat(zmat, npt, knew, j);
      for k := 1 to npt do
        hcol[k - 1] := hcol[k - 1] + temp * Mat(zmat, npt, k, j);
    end;
  alpha := hcol[knew - 1];
  ha := half * alpha;

  { The gradient of the KNEW-th Lagrange function at XOPT. }
  for i__ := 1 to n do
    glag[i__ - 1] := Mat(bmat, ndim_, knew, i__);
  for k := 1 to npt do
    begin
      temp := zero;
      for j := 1 to n do
        temp := temp + Mat(xpt, npt, k, j) * xopt[j - 1];
      temp := hcol[k - 1] * temp;
      for i__ := 1 to n do
        glag[i__ - 1] := glag[i__ - 1] + temp * Mat(xpt, npt, k, i__);
    end;

  { A large denominator along the straight lines through XOPT and another
    interpolation point. }
  presav := zero;
  for k := 1 to npt do
    begin
      if k = kopt then
        Continue;
      dderiv := zero;
      distsq := zero;
      for i__ := 1 to n do
        begin
          temp := Mat(xpt, npt, k, i__) - xopt[i__ - 1];
          dderiv := dderiv + glag[i__ - 1] * temp;
          distsq := distsq + temp * temp;
        end;
      subd := adelt / Sqrt(distsq);
      slbd := -subd;
      ilbd := 0;
      iubd := 0;
      sumin := one;
      if subd < sumin then
        sumin := subd;

      { SLBD and SUBD are revised because of the bounds in SL and SU. }
      for i__ := 1 to n do
        begin
          temp := Mat(xpt, npt, k, i__) - xopt[i__ - 1];
          if temp > zero then
            begin
              if slbd * temp < sl[i__ - 1] - xopt[i__ - 1] then
                begin
                  slbd := (sl[i__ - 1] - xopt[i__ - 1]) / temp;
                  ilbd := -i__;
                end;
              if subd * temp > su[i__ - 1] - xopt[i__ - 1] then
                begin
                  tempd := (su[i__ - 1] - xopt[i__ - 1]) / temp;
                  if sumin > tempd then
                    subd := sumin
                  else
                    subd := tempd;
                  iubd := i__;
                end;
            end
          else if temp < zero then
            begin
              if slbd * temp > su[i__ - 1] - xopt[i__ - 1] then
                begin
                  slbd := (su[i__ - 1] - xopt[i__ - 1]) / temp;
                  ilbd := i__;
                end;
              if subd * temp < sl[i__ - 1] - xopt[i__ - 1] then
                begin
                  tempd := (sl[i__ - 1] - xopt[i__ - 1]) / temp;
                  if sumin > tempd then
                    subd := sumin
                  else
                    subd := tempd;
                  iubd := -i__;
                end;
            end;
        end;

      { A large modulus of the Lagrange function when the other point on the
        line through XOPT is KNEW. }
      if k = knew then
        begin
          diff := dderiv - one;
          step := slbd;
          vlag := slbd * (dderiv - slbd * diff);
          isbd := ilbd;
          temp := subd * (dderiv - subd * diff);
          if Abs(temp) > Abs(vlag) then
            begin
              step := subd;
              vlag := temp;
              isbd := iubd;
            end;
          tempd := half * dderiv;
          tempa := tempd - diff * slbd;
          tempb := tempd - diff * subd;
          if tempa * tempb < zero then
            begin
              temp := tempd * tempd / diff;
              if Abs(temp) > Abs(vlag) then
                begin
                  step := tempd / diff;
                  vlag := temp;
                  isbd := 0;
                end;
            end;
        end
      else
        begin
          { Each of the other lines through XOPT and another point. }
          step := slbd;
          vlag := slbd * (one - slbd);
          isbd := ilbd;
          temp := subd * (one - subd);
          if Abs(temp) > Abs(vlag) then
            begin
              step := subd;
              vlag := temp;
              isbd := iubd;
            end;
          if subd > half then
            if Abs(vlag) < 0.25 then
              begin
                step := half;
                vlag := 0.25;
                isbd := 0;
              end;
          vlag := vlag * dderiv;
        end;

      { PREDSQ for the current line search. }
      temp := step * (one - step) * distsq;
      predsq := vlag * vlag * (vlag * vlag + ha * temp * temp);
      if predsq > presav then
        begin
          presav := predsq;
          ksav := k;
          stpsav := step;
          ibdsav := isbd;
        end;
    end;

  { XNEW satisfies the bound constraints exactly. }
  for i__ := 1 to n do
    begin
      temp := xopt[i__ - 1] + stpsav * (Mat(xpt, npt, ksav, i__) - xopt[i__ - 1]);
      if temp > su[i__ - 1] then
        temp := su[i__ - 1];
      if temp < sl[i__ - 1] then
        temp := sl[i__ - 1];
      xnew[i__ - 1] := temp;
    end;
  if ibdsav < 0 then
    xnew[-ibdsav - 1] := sl[-ibdsav - 1];
  if ibdsav > 0 then
    xnew[ibdsav - 1] := su[ibdsav - 1];

  { The iterative method that assembles the constrained Cauchy step in W. }
  bigstp := adelt + adelt;
  iflag := 0;
L100:
  wfixsq := zero;
  ggfree := zero;
  for i__ := 1 to n do
    begin
      w[i__ - 1] := zero;
      if xopt[i__ - 1] - sl[i__ - 1] < glag[i__ - 1] then
        tempa := xopt[i__ - 1] - sl[i__ - 1]
      else
        tempa := glag[i__ - 1];
      if xopt[i__ - 1] - su[i__ - 1] > glag[i__ - 1] then
        tempb := xopt[i__ - 1] - su[i__ - 1]
      else
        tempb := glag[i__ - 1];
      if (tempa > zero) or (tempb < zero) then
        begin
          w[i__ - 1] := bigstp;
          ggfree := ggfree + Sqr(glag[i__ - 1]);
        end;
    end;
  if ggfree = zero then
    begin
      cauchy := zero;
      goto L200;
    end;

  { Investigate whether more components of W can be fixed. }
L120:
  temp := adelt * adelt - wfixsq;
  if temp > zero then
    begin
      wsqsav := wfixsq;
      step := Sqrt(temp / ggfree);
      ggfree := zero;
      for i__ := 1 to n do
        if w[i__ - 1] = bigstp then
          begin
            temp := xopt[i__ - 1] - step * glag[i__ - 1];
            if temp <= sl[i__ - 1] then
              begin
                w[i__ - 1] := sl[i__ - 1] - xopt[i__ - 1];
                wfixsq := wfixsq + Sqr(w[i__ - 1]);
              end
            else if temp >= su[i__ - 1] then
              begin
                w[i__ - 1] := su[i__ - 1] - xopt[i__ - 1];
                wfixsq := wfixsq + Sqr(w[i__ - 1]);
              end
            else
              ggfree := ggfree + Sqr(glag[i__ - 1]);
          end;
      if (wfixsq > wsqsav) and (ggfree > zero) then
        goto L120;
    end;

  { The remaining free components of W and all components of XALT, except that
    W may be scaled later. }
  gw := zero;
  for i__ := 1 to n do
    begin
      if w[i__ - 1] = bigstp then
        begin
          w[i__ - 1] := -step * glag[i__ - 1];
          temp := xopt[i__ - 1] + w[i__ - 1];
          if temp > su[i__ - 1] then
            temp := su[i__ - 1];
          if temp < sl[i__ - 1] then
            temp := sl[i__ - 1];
          xalt[i__ - 1] := temp;
        end
      else if w[i__ - 1] = zero then
        xalt[i__ - 1] := xopt[i__ - 1]
      else if glag[i__ - 1] > zero then
        xalt[i__ - 1] := sl[i__ - 1]
      else
        xalt[i__ - 1] := su[i__ - 1];
      gw := gw + glag[i__ - 1] * w[i__ - 1];
    end;

  { CURV = the curvature of the KNEW-th Lagrange function along W. }
  curv := zero;
  for k := 1 to npt do
    begin
      temp := zero;
      for j := 1 to n do
        temp := temp + Mat(xpt, npt, k, j) * w[j - 1];
      curv := curv + hcol[k - 1] * temp * temp;
    end;
  if iflag = 1 then
    curv := -curv;
  if (curv > -gw) and (curv < -const__ * gw) then
    begin
      scale := -gw / curv;
      for i__ := 1 to n do
        begin
          temp := xopt[i__ - 1] + scale * w[i__ - 1];
          if temp > su[i__ - 1] then
            temp := su[i__ - 1];
          if temp < sl[i__ - 1] then
            temp := sl[i__ - 1];
          xalt[i__ - 1] := temp;
        end;
      cauchy := Sqr(half * gw * scale);
    end
  else
    cauchy := Sqr(gw + half * curv);

  { With IFLAG = 0 the same construction is repeated after reversing the sign
    of GLAG, and the XALT with the larger CAUCHY is kept. }
  if iflag = 0 then
    begin
      for i__ := 1 to n do
        begin
          glag[i__ - 1] := -glag[i__ - 1];
          w[n + i__ - 1] := xalt[i__ - 1];
        end;
      csave := cauchy;
      iflag := 1;
      goto L100;
    end;
  if csave > cauchy then
    begin
      for i__ := 1 to n do
        xalt[i__ - 1] := w[n + i__ - 1];
      cauchy := csave;
    end;

L200:
end;

{ ------------------------------------------------------------------------- }
{ Trsbox: the trust region step of BOBYQA, a truncated conjugate gradient      }
{ with the simple bounds (trsbox.f, bobyqa.c 1161-1708).  The block at L210   }
{ multiplies S by the second derivative matrix of the model and returns to    }
{ one of the three call sites.                                                }
{ ------------------------------------------------------------------------- }
procedure Trsbox(const n, npt: Integer; const xpt, xopt, gopt, hq, pq: PLFloat;
  const sl, su: PLFloat; const delta: Double; const xnew, d__, gnew, xbdi, s,
  hs, hred: PLFloat; var dsq, crvmin: Double);
label
  L20, L30, L50, L90, L100, L120, L150, L190, L210;
var
  i__, j, k, ih, iu, iact, nact, isav, iterc, itcsav, itermax: Integer;
  ds, dhd, dhs, cth, one, shs, sth, ssq, half, beta, sdec, blen, angt, qred,
  temp, zero, xsav, xsum, angbd, dredg, sredg, resid, delsq, ggsav, tempa,
  tempb, redmax, dredsq, redsav, onemin, gredsq, rednew, rdprev, rdnext,
  stplen, stepsq: Double;
begin
  half := 0.5;
  one := 1.0;
  onemin := -1.0;
  zero := 0.0;
  iact := 0;
  xsav := 0;
  angbd := 0;
  dredg := 0;
  sredg := 0;
  ggsav := 0;
  dredsq := 0;
  gredsq := 0;
  rdnext := 0;
  itermax := 0;
  itcsav := 0;

  { The sign of GOPT(I) gives the sign of the change to X(I) that reduces Q.
    XBDI marks the variables that are fixed at a bound initially. }
  iterc := 0;
  nact := 0;
  for i__ := 1 to n do
    begin
      xbdi[i__ - 1] := zero;
      if xopt[i__ - 1] <= sl[i__ - 1] then
        begin
          if gopt[i__ - 1] >= zero then
            xbdi[i__ - 1] := onemin;
        end
      else if xopt[i__ - 1] >= su[i__ - 1] then
        begin
          if gopt[i__ - 1] <= zero then
            xbdi[i__ - 1] := one;
        end;
      if xbdi[i__ - 1] <> zero then
        Inc(nact);
      d__[i__ - 1] := zero;
      gnew[i__ - 1] := gopt[i__ - 1];
    end;
  delsq := delta * delta;
  qred := zero;
  crvmin := onemin;

  { The next search direction of the conjugate gradient method. }
L20:
  beta := zero;
L30:
  stepsq := zero;
  for i__ := 1 to n do
    begin
      if xbdi[i__ - 1] <> zero then
        s[i__ - 1] := zero
      else if beta = zero then
        s[i__ - 1] := -gnew[i__ - 1]
      else
        s[i__ - 1] := beta * s[i__ - 1] - gnew[i__ - 1];
      stepsq := stepsq + Sqr(s[i__ - 1]);
    end;
  if stepsq = zero then
    goto L190;
  if beta = zero then
    begin
      gredsq := stepsq;
      itermax := iterc + n - nact;
    end;
  if gredsq * delsq <= qred * 1e-4 * qred then
    goto L190;
  goto L210;

  { The length of the step to the trust region boundary and the steplength
    that ignores the simple bounds. }
L50:
  resid := delsq;
  ds := zero;
  shs := zero;
  for i__ := 1 to n do
    if xbdi[i__ - 1] = zero then
      begin
        resid := resid - Sqr(d__[i__ - 1]);
        ds := ds + s[i__ - 1] * d__[i__ - 1];
        shs := shs + s[i__ - 1] * hs[i__ - 1];
      end;
  if resid <= zero then
    goto L90;
  temp := Sqrt(stepsq * resid + ds * ds);
  if ds < zero then
    blen := (temp - ds) / stepsq
  else
    blen := resid / (temp + ds);
  stplen := blen;
  if shs > zero then
    begin
      temp := gredsq / shs;
      if temp < blen then
        stplen := temp
      else
        stplen := blen;
    end;

  { STPLEN is reduced if necessary to preserve the simple bounds. }
  iact := 0;
  for i__ := 1 to n do
    if s[i__ - 1] <> zero then
      begin
        xsum := xopt[i__ - 1] + d__[i__ - 1];
        if s[i__ - 1] > zero then
          temp := (su[i__ - 1] - xsum) / s[i__ - 1]
        else
          temp := (sl[i__ - 1] - xsum) / s[i__ - 1];
        if temp < stplen then
          begin
            stplen := temp;
            iact := i__;
          end;
      end;

  { CRVMIN, GNEW and D are updated; SDEC is the decrease in Q. }
  sdec := zero;
  if stplen > zero then
    begin
      Inc(iterc);
      temp := shs / stepsq;
      if (iact = 0) and (temp > zero) then
        begin
          if temp < crvmin then
            crvmin := temp;
          if crvmin = onemin then
            crvmin := temp;
        end;
      ggsav := gredsq;
      gredsq := zero;
      for i__ := 1 to n do
        begin
          gnew[i__ - 1] := gnew[i__ - 1] + stplen * hs[i__ - 1];
          if xbdi[i__ - 1] = zero then
            gredsq := gredsq + Sqr(gnew[i__ - 1]);
          d__[i__ - 1] := d__[i__ - 1] + stplen * s[i__ - 1];
        end;
      temp := stplen * (ggsav - half * stplen * shs);
      if temp > zero then
        sdec := temp
      else
        sdec := zero;
      qred := qred + sdec;
    end;

  { The conjugate gradient method is restarted if it has hit a new bound. }
  if iact > 0 then
    begin
      Inc(nact);
      xbdi[iact - 1] := one;
      if s[iact - 1] < zero then
        xbdi[iact - 1] := onemin;
      delsq := delsq - Sqr(d__[iact - 1]);
      if delsq <= zero then
        goto L90;
      goto L20;
    end;

  { If STPLEN < BLEN, apply another conjugate gradient iteration or return. }
  if stplen < blen then
    begin
      if iterc = itermax then
        goto L190;
      if sdec <= qred * 0.01 then
        goto L190;
      beta := gredsq / ggsav;
      goto L30;
    end;

L90:
  crvmin := zero;

  { Preparation for the alternative iteration: the reduced D is multiplied by
    the second derivative matrix of Q, S holding the reduced D. }
L100:
  if nact >= n - 1 then
    goto L190;
  dredsq := zero;
  dredg := zero;
  gredsq := zero;
  for i__ := 1 to n do
    begin
      if xbdi[i__ - 1] = zero then
        begin
          dredsq := dredsq + Sqr(d__[i__ - 1]);
          dredg := dredg + d__[i__ - 1] * gnew[i__ - 1];
          gredsq := gredsq + Sqr(gnew[i__ - 1]);
          s[i__ - 1] := d__[i__ - 1];
        end
      else
        s[i__ - 1] := zero;
    end;
  itcsav := iterc;
  goto L210;

  { The search direction S is a combination of the reduced D and the reduced G
    that is orthogonal to the reduced D. }
L120:
  Inc(iterc);
  temp := gredsq * dredsq - dredg * dredg;
  if temp <= qred * 1e-4 * qred then
    goto L190;
  temp := Sqrt(temp);
  for i__ := 1 to n do
    begin
      if xbdi[i__ - 1] = zero then
        s[i__ - 1] := (dredg * d__[i__ - 1] - dredsq * gnew[i__ - 1]) / temp
      else
        s[i__ - 1] := zero;
    end;
  sredg := -temp;

  { ANGBD is an upper bound on the tangent of half the angle of the alternative
    iteration, from the simple bounds on the variables. }
  angbd := one;
  iact := 0;
  for i__ := 1 to n do
    begin
      if xbdi[i__ - 1] = zero then
        begin
          tempa := xopt[i__ - 1] + d__[i__ - 1] - sl[i__ - 1];
          tempb := su[i__ - 1] - xopt[i__ - 1] - d__[i__ - 1];
          if tempa <= zero then
            begin
              Inc(nact);
              xbdi[i__ - 1] := onemin;
              goto L100;
            end
          else if tempb <= zero then
            begin
              Inc(nact);
              xbdi[i__ - 1] := one;
              goto L100;
            end;
          ssq := Sqr(d__[i__ - 1]) + Sqr(s[i__ - 1]);
          temp := ssq - Sqr(xopt[i__ - 1] - sl[i__ - 1]);
          if temp > zero then
            begin
              temp := Sqrt(temp) - s[i__ - 1];
              if angbd * temp > tempa then
                begin
                  angbd := tempa / temp;
                  iact := i__;
                  xsav := onemin;
                end;
            end;
          temp := ssq - Sqr(su[i__ - 1] - xopt[i__ - 1]);
          if temp > zero then
            begin
              temp := Sqrt(temp) + s[i__ - 1];
              if angbd * temp > tempb then
                begin
                  angbd := tempb / temp;
                  iact := i__;
                  xsav := one;
                end;
            end;
        end;
    end;
  goto L210;

  { HHD and some curvatures for the alternative iteration. }
L150:
  shs := zero;
  dhs := zero;
  dhd := zero;
  for i__ := 1 to n do
    if xbdi[i__ - 1] = zero then
      begin
        shs := shs + s[i__ - 1] * hs[i__ - 1];
        dhs := dhs + d__[i__ - 1] * hs[i__ - 1];
        dhd := dhd + d__[i__ - 1] * hred[i__ - 1];
      end;

  { The greatest reduction in Q over equally spaced values of ANGT. }
  redmax := zero;
  isav := 0;
  redsav := zero;
  iu := Trunc(angbd * 17.0 + 3.1);
  for i__ := 1 to iu do
    begin
      angt := angbd * i__ / iu;
      sth := (angt + angt) / (one + angt * angt);
      temp := shs + angt * (angt * dhd - dhs - dhs);
      rednew := sth * (angt * dredg - sredg - half * sth * temp);
      if rednew > redmax then
        begin
          redmax := rednew;
          isav := i__;
          rdprev := redsav;
        end
      else if i__ = isav + 1 then
        rdnext := rednew;
      redsav := rednew;
    end;

  { Return if the reduction is zero; otherwise set the sine and cosine of the
    angle of the alternative iteration and calculate SDEC. }
  if isav = 0 then
    goto L190;
  if isav < iu then
    begin
      temp := (rdnext - rdprev) / (redmax + redmax - rdprev - rdnext);
      angt := angbd * (isav + half * temp) / iu;
    end;
  cth := (one - angt * angt) / (one + angt * angt);
  sth := (angt + angt) / (one + angt * angt);
  temp := shs + angt * (angt * dhd - dhs - dhs);
  sdec := sth * (angt * dredg - sredg - half * sth * temp);
  if sdec <= zero then
    goto L190;

  { GNEW, D and HRED are updated; a free variable that reached a bound is
    fixed at it. }
  dredg := zero;
  gredsq := zero;
  for i__ := 1 to n do
    begin
      gnew[i__ - 1] := gnew[i__ - 1] + (cth - one) * hred[i__ - 1] + sth * hs[i__ - 1];
      if xbdi[i__ - 1] = zero then
        begin
          d__[i__ - 1] := cth * d__[i__ - 1] + sth * s[i__ - 1];
          dredg := dredg + d__[i__ - 1] * gnew[i__ - 1];
          gredsq := gredsq + Sqr(gnew[i__ - 1]);
        end;
      hred[i__ - 1] := cth * hred[i__ - 1] + sth * hs[i__ - 1];
    end;
  qred := qred + sdec;
  if (iact > 0) and (isav = iu) then
    begin
      Inc(nact);
      xbdi[iact - 1] := xsav;
      goto L100;
    end;

  { If SDEC is small enough, return after setting XNEW = XOPT + D. }
  if sdec > qred * 0.01 then
    goto L120;

L190:
  dsq := zero;
  for i__ := 1 to n do
    begin
      temp := xopt[i__ - 1] + d__[i__ - 1];
      if temp > su[i__ - 1] then
        temp := su[i__ - 1];
      if temp < sl[i__ - 1] then
        temp := sl[i__ - 1];
      xnew[i__ - 1] := temp;
      if xbdi[i__ - 1] = onemin then
        xnew[i__ - 1] := sl[i__ - 1];
      if xbdi[i__ - 1] = one then
        xnew[i__ - 1] := su[i__ - 1];
      d__[i__ - 1] := xnew[i__ - 1] - xopt[i__ - 1];
      dsq := dsq + Sqr(d__[i__ - 1]);
    end;
  Exit;

  { Multiplication of the current S by the second derivative matrix of the
    model, the product being put in HS. }
L210:
  ih := 0;
  for j := 1 to n do
    begin
      hs[j - 1] := zero;
      for i__ := 1 to j do
        begin
          Inc(ih);
          if i__ < j then
            hs[j - 1] := hs[j - 1] + hq[ih - 1] * s[i__ - 1];
          hs[i__ - 1] := hs[i__ - 1] + hq[ih - 1] * s[j - 1];
        end;
    end;
  for k := 1 to npt do
    if pq[k - 1] <> zero then
      begin
        temp := zero;
        for j := 1 to n do
          temp := temp + Mat(xpt, npt, k, j) * s[j - 1];
        temp := temp * pq[k - 1];
        for i__ := 1 to n do
          hs[i__ - 1] := hs[i__ - 1] + temp * Mat(xpt, npt, k, i__);
      end;
  if crvmin <> zero then
    goto L50;
  if iterc > itcsav then
    goto L150;
  for i__ := 1 to n do
    hred[i__ - 1] := hs[i__ - 1];
  goto L120;
end;


{ ------------------------------------------------------------------------- }
{ Prelim: the initial interpolation set, the initial quadratic model and the  }
{ first function values (prelim.f, bobyqa.c 1710-1950).                      }
{ ------------------------------------------------------------------------- }
function Prelim(const opt: TNloptOpt; const n, npt: Integer; const xs: PLFloat;
  const xl, xu: PLFloat; var rhobeg: Double; const s: PLFloat;
  const xbase, xpt, fval, gopt, hq, pq, bmat, zmat: PLFloat;
  const ndim_: Integer; const sl, su: PLFloat; var kopt: Integer;
  const work: PLFloat): TNloptResult;
label
  L50;
var
  f, one, two, fbeg, diff, half, temp, zero, recip, stepa, stepb, rhosq: Double;
  i__, j, k, ih, np, nfm, nfx, ipt, jpt, itemp, nf: Integer;
begin
  half := 0.5;
  one := 1.0;
  two := 2.0;
  zero := 0.0;
  rhosq := rhobeg * rhobeg;
  recip := one / rhosq;
  np := n + 1;
  fbeg := 0;
  stepa := 0;
  stepb := 0;
  ipt := 0;
  jpt := 0;

  { XBASE is the initial vector; the initial XPT, BMAT, HQ, PQ and ZMAT are
    zero. }
  for j := 1 to n do
    begin
      xbase[j - 1] := xs[j - 1];
      for k := 1 to npt do
        Set_Mat(xpt, npt, k, j, zero);
      for i__ := 1 to ndim_ do
        Set_Mat(bmat, ndim_, i__, j, zero);
    end;
  for ih := 1 to n * np div 2 do
    hq[ih - 1] := zero;
  for k := 1 to npt do
    begin
      pq[k - 1] := zero;
      for j := 1 to npt - np do
        Set_Mat(zmat, npt, k, j, zero);
    end;

  { The initialization procedure: NF is one more than the number of function
    values so far, and the displacement of the next interpolation point from
    XBASE is set in XPT(NF+1,.). }
  nf := 0;
L50:
  nfm := nf;
  nfx := nf - n;
  Inc(nf);
  if nfm <= n * 2 then
    begin
      if (nfm >= 1) and (nfm <= n) then
        begin
          stepa := rhobeg;
          if su[nfm - 1] = zero then
            stepa := -stepa;
          Set_Mat(xpt, npt, nf, nfm, stepa);
        end
      else if nfm > n then
        begin
          stepa := Mat(xpt, npt, nf - n, nfx);
          stepb := -rhobeg;
          if sl[nfx - 1] = zero then
            begin
              temp := two * rhobeg;
              if su[nfx - 1] < temp then
                stepb := su[nfx - 1]
              else
                stepb := temp;
            end;
          if su[nfx - 1] = zero then
            begin
              temp := -two * rhobeg;
              if sl[nfx - 1] > temp then
                stepb := sl[nfx - 1]
              else
                stepb := temp;
            end;
          Set_Mat(xpt, npt, nf, nfx, stepb);
        end;
    end
  else
    begin
      itemp := (nfm - np) div n;
      jpt := nfm - itemp * n - n;
      ipt := jpt + itemp;
      if ipt > n then
        begin
          itemp := jpt;
          jpt := ipt - n;
          ipt := itemp;
        end;
      Set_Mat(xpt, npt, nf, ipt, Mat(xpt, npt, ipt + 1, ipt));
      Set_Mat(xpt, npt, nf, jpt, Mat(xpt, npt, jpt + 1, jpt));
    end;

  { The next value of F, the least function value so far and its index. }
  for j := 1 to n do
    begin
      temp := xbase[j - 1] + Mat(xpt, npt, nf, j);
      if temp > xl[j - 1] then
        xs[j - 1] := temp
      else
        xs[j - 1] := xl[j - 1];
      if xs[j - 1] > xu[j - 1] then
        xs[j - 1] := xu[j - 1];
      if Mat(xpt, npt, nf, j) = sl[j - 1] then
        xs[j - 1] := xl[j - 1];
      if Mat(xpt, npt, nf, j) = su[j - 1] then
        xs[j - 1] := xu[j - 1];
    end;
  f := Bobyqa_Eval(opt, s, n, xs, work);
  fval[nf - 1] := f;
  if nf = 1 then
    begin
      fbeg := f;
      kopt := 1;
    end
  else if f < fval[kopt - 1] then
    kopt := nf;

  { The nonzero initial elements of BMAT and of the quadratic model when NF is
    at most 2*N+1. }
  if nf <= n * 2 + 1 then
    begin
      if (nf >= 2) and (nf <= n + 1) then
        begin
          gopt[nfm - 1] := (f - fbeg) / stepa;
          if npt < nf + n then
            begin
              Set_Mat(bmat, ndim_, 1, nfm, -one / stepa);
              Set_Mat(bmat, ndim_, nf, nfm, one / stepa);
              Set_Mat(bmat, ndim_, npt + nfm, nfm, -half * rhosq);
            end;
        end
      else if nf >= n + 2 then
        begin
          ih := nfx * (nfx + 1) div 2;
          temp := (f - fbeg) / stepb;
          diff := stepb - stepa;
          hq[ih - 1] := two * (temp - gopt[nfx - 1]) / diff;
          gopt[nfx - 1] := (gopt[nfx - 1] * stepb - temp * stepa) / diff;
          if stepa * stepb < zero then
            begin
              if f < fval[nf - n - 1] then
                begin
                  fval[nf - 1] := fval[nf - n - 1];
                  fval[nf - n - 1] := f;
                  if kopt = nf then
                    kopt := nf - n;
                  Set_Mat(xpt, npt, nf - n, nfx, stepb);
                  Set_Mat(xpt, npt, nf, nfx, stepa);
                end;
            end;
          temp := stepa * stepb;
          Set_Mat(bmat, ndim_, 1, nfx, -(stepa + stepb) / temp);
          Set_Mat(bmat, ndim_, nf, nfx, -half / Mat(xpt, npt, nf - n, nfx));
          Set_Mat(bmat, ndim_, nf - n, nfx, -Mat(bmat, ndim_, 1, nfx)
            - Mat(bmat, ndim_, nf, nfx));
          Set_Mat(zmat, npt, 1, nfx, Sqrt(two) / temp);
          Set_Mat(zmat, npt, nf, nfx, Sqrt(half) / rhosq);
          Set_Mat(zmat, npt, nf - n, nfx, -Mat(zmat, npt, 1, nfx)
            - Mat(zmat, npt, nf, nfx));
        end;
    end
  else
    begin
      { The off-diagonal second derivatives of the Lagrange functions and the
        initial quadratic model. }
      ih := ipt * (ipt - 1) div 2 + jpt;
      Set_Mat(zmat, npt, 1, nfx, recip);
      Set_Mat(zmat, npt, nf, nfx, recip);
      Set_Mat(zmat, npt, ipt + 1, nfx, -recip);
      Set_Mat(zmat, npt, jpt + 1, nfx, -recip);
      temp := Mat(xpt, npt, nf, ipt) * Mat(xpt, npt, nf, jpt);
      hq[ih - 1] := (fbeg - fval[ipt] - fval[jpt] + f) / temp;
    end;

  if opt.Stop_Forced then
    Exit(NLOPT_FORCED_STOP)
  else if f < opt.Minf_Max then
    Exit(NLOPT_STOPVAL_REACHED)
  else if opt.Stop_Evals then
    Exit(NLOPT_MAXEVAL_REACHED)
  else if opt.Stop_Time then
    Exit(NLOPT_MAXTIME_REACHED);
  if nf < npt then
    goto L50;
  Result := NLOPT_SUCCESS;
end;

{ ------------------------------------------------------------------------- }
{ Bobyqb: the main BOBYQA iteration (bobyqb.f, bobyqa.c 1952-3053).  All the   }
{ arrays are flat, 0-based images of the 1-based Fortran ones, and W is kept  }
{ flat exactly as in the C code so that the offsets of TRSBOX, ALTMOV and     }
{ RESCUE can be reproduced.                                                   }
{ ------------------------------------------------------------------------- }
function Bobyqb(const opt: TNloptOpt; const n, npt: Integer;
  const xs, xl, xu: PLFloat; var rhobeg, rhoend: Double;
  const s, work: PLFloat; var minf: Double;
  const xbase, xpt, fval, xopt, gopt, hq, pq, bmat, zmat: PLFloat;
  const ndim_: Integer; const sl, su, xnew, xalt, d__, vlag, w: PLFloat): TNloptResult;
label
  L20, L60, L90, L190, L210, L230, L360, L650, L680, L720;
var
  f: Double;
  i__, j, k, ih, jj, nh, ip, jp, np_, knew, kopt, nptm, ksav, kbase, nresc,
  nfsav, itest, ntrits: Integer;
  dx, den, dsq, rho, sum, diff, beta, gisq, temp, suma, sumb, bsum, fopt, curv,
  gqsq, dist, sumw, sumz, diffa, diffb, diffc, hdiag, alpha, delta, adelt,
  denom, fsave, bdtol, delsq, ratio, dnorm, vquad, pqold, sumpq, scaden,
  errbig, cauchy, fracsq, biglsq, densav, bdtest, crvmin, frhosq, distsq,
  xoptsq, one, ten, tenth, two, zero, half: Double;
  rc, rc2: TNloptResult;
  wgn, wxb, wsp, whs, whr: PLFloat;
begin
  half := 0.5;
  one := 1.0;
  ten := 10.0;
  tenth := 0.1;
  two := 2.0;
  zero := 0.0;
  np_ := n + 1;
  nptm := npt - np_;
  nh := n * np_ div 2;
  knew := 0;
  kopt := 0;
  ratio := 0;
  denom := 0;
  diffc := zero;
  adelt := zero;
  rc := NLOPT_SUCCESS;

  { The W partitions used by the calls below (0-based offsets). }
  wgn := @w[0];
  wxb := @w[n];
  wsp := @w[n * 2];
  whs := @w[n * 3];
  whr := @w[n * 4];

  { PRELIM sets XBASE, XPT, FVAL, GOPT, HQ, PQ, BMAT and ZMAT for the first
    iteration, together with KOPT. }
  rc2 := Prelim(opt, n, npt, xs, xl, xu, rhobeg, s, xbase, xpt, fval, gopt, hq,
    pq, bmat, zmat, ndim_, sl, su, kopt, work);
  xoptsq := zero;
  for i__ := 1 to n do
    begin
      xopt[i__ - 1] := Mat(xpt, npt, kopt, i__);
      xoptsq := xoptsq + Sqr(xopt[i__ - 1]);
    end;
  fsave := fval[0];
  if rc2 <> NLOPT_SUCCESS then
    begin
      rc := rc2;
      goto L720;
    end;
  kbase := 1;

  { The settings that are required for the iterative procedure. }
  rho := rhobeg;
  delta := rho;
  nresc := opt.Get_Num_Evals;
  ntrits := 0;
  diffa := zero;
  diffb := zero;
  itest := 0;
  nfsav := opt.Get_Num_Evals;

  { GOPT is updated if necessary before the first iteration and after each
    call of RESCUE that makes a call of the objective function. }
L20:
  if kopt <> kbase then
    begin
      ih := 0;
      for j := 1 to n do
        for i__ := 1 to j do
          begin
            Inc(ih);
            if i__ < j then
              gopt[j - 1] := gopt[j - 1] + hq[ih - 1] * xopt[i__ - 1];
            gopt[i__ - 1] := gopt[i__ - 1] + hq[ih - 1] * xopt[j - 1];
          end;
      if opt.Get_Num_Evals > npt then
        for k := 1 to npt do
          begin
            temp := zero;
            for j := 1 to n do
              temp := temp + Mat(xpt, npt, k, j) * xopt[j - 1];
            temp := pq[k - 1] * temp;
            for i__ := 1 to n do
              gopt[i__ - 1] := gopt[i__ - 1] + temp * Mat(xpt, npt, k, i__);
          end;
    end;

  { The next point in the trust region. }
L60:
  Trsbox(n, npt, xpt, xopt, gopt, hq, pq, sl, su, delta, xnew, d__, wgn, wxb,
    wsp, whs, whr, dsq, crvmin);
  if delta < Sqrt(dsq) then
    dnorm := delta
  else
    dnorm := Sqrt(dsq);
  if dnorm < half * rho then
    begin
      ntrits := -1;
      distsq := Sqr(ten * rho);
      if opt.Get_Num_Evals <= nfsav + 2 then
        goto L650;

      { The choice between L650 and L680 depends on whether the work with the
        current RHO seems complete. }
      errbig := diffa;
      if diffb > errbig then
        errbig := diffb;
      if diffc > errbig then
        errbig := diffc;
      frhosq := rho * 0.125 * rho;
      if (crvmin > zero) and (errbig > frhosq * crvmin) then
        goto L650;
      bdtol := errbig / rho;
      for j := 1 to n do
        begin
          bdtest := bdtol;
          if xnew[j - 1] = sl[j - 1] then
            bdtest := w[j - 1];
          if xnew[j - 1] = su[j - 1] then
            bdtest := -w[j - 1];
          if bdtest < bdtol then
            begin
              curv := hq[(j + j * j) div 2 - 1];
              for k := 1 to npt do
                curv := curv + pq[k - 1] * Sqr(Mat(xpt, npt, k, j));
              bdtest := bdtest + half * curv * rho;
              if bdtest < bdtol then
                goto L650;
            end;
        end;
      goto L680;
    end;
  Inc(ntrits);

  { Severe cancellation is likely if XOPT is too far from XBASE: XBASE is
    shifted so that XOPT becomes zero. }
L90:
  if dsq <= xoptsq * 0.001 then
    begin
      fracsq := xoptsq * 0.25;
      sumpq := zero;
      for k := 1 to npt do
        begin
          sumpq := sumpq + pq[k - 1];
          sum := -half * xoptsq;
          for i__ := 1 to n do
            sum := sum + Mat(xpt, npt, k, i__) * xopt[i__ - 1];
          w[npt + k - 1] := sum;
          temp := fracsq - half * sum;
          for i__ := 1 to n do
            begin
              w[i__ - 1] := Mat(bmat, ndim_, k, i__);
              vlag[i__ - 1] := sum * Mat(xpt, npt, k, i__) + temp * xopt[i__ - 1];
              ip := npt + i__;
              for j := 1 to i__ do
                Set_Mat(bmat, ndim_, ip, j, Mat(bmat, ndim_, ip, j)
                  + w[i__ - 1] * vlag[j - 1] + vlag[i__ - 1] * w[j - 1]);
            end;
        end;

      { The revisions of BMAT that depend on ZMAT. }
      for jj := 1 to nptm do
        begin
          sumz := zero;
          sumw := zero;
          for k := 1 to npt do
            begin
              sumz := sumz + Mat(zmat, npt, k, jj);
              vlag[k - 1] := w[npt + k - 1] * Mat(zmat, npt, k, jj);
              sumw := sumw + vlag[k - 1];
            end;
          for j := 1 to n do
            begin
              sum := (fracsq * sumz - half * sumw) * xopt[j - 1];
              for k := 1 to npt do
                sum := sum + vlag[k - 1] * Mat(xpt, npt, k, j);
              w[j - 1] := sum;
              for k := 1 to npt do
                Set_Mat(bmat, ndim_, k, j, Mat(bmat, ndim_, k, j)
                  + sum * Mat(zmat, npt, k, jj));
            end;
          for i__ := 1 to n do
            begin
              ip := i__ + npt;
              temp := w[i__ - 1];
              for j := 1 to i__ do
                Set_Mat(bmat, ndim_, ip, j, Mat(bmat, ndim_, ip, j) + temp * w[j - 1]);
            end;
        end;

      { The shift is completed, including the changes to the second derivative
        parameters of the quadratic model. }
      ih := 0;
      for j := 1 to n do
        begin
          w[j - 1] := -half * sumpq * xopt[j - 1];
          for k := 1 to npt do
            begin
              w[j - 1] := w[j - 1] + pq[k - 1] * Mat(xpt, npt, k, j);
              Set_Mat(xpt, npt, k, j, Mat(xpt, npt, k, j) - xopt[j - 1]);
            end;
          for i__ := 1 to j do
            begin
              Inc(ih);
              hq[ih - 1] := hq[ih - 1] + w[i__ - 1] * xopt[j - 1]
                + xopt[i__ - 1] * w[j - 1];
              Set_Mat(bmat, ndim_, npt + i__, j, Mat(bmat, ndim_, npt + j, i__));
            end;
        end;
      for i__ := 1 to n do
        begin
          xbase[i__ - 1] := xbase[i__ - 1] + xopt[i__ - 1];
          xnew[i__ - 1] := xnew[i__ - 1] - xopt[i__ - 1];
          sl[i__ - 1] := sl[i__ - 1] - xopt[i__ - 1];
          su[i__ - 1] := su[i__ - 1] - xopt[i__ - 1];
          xopt[i__ - 1] := zero;
        end;
      xoptsq := zero;
    end;
  if ntrits = 0 then
    goto L210;
  goto L230;

  { XBASE is also moved to XOPT by a call of RESCUE; this is more expensive
    because BMAT and ZMAT are regenerated from scratch. }
L190:
  nfsav := opt.Get_Num_Evals;
  kbase := kopt;
  rc2 := Rescue(opt, s, work, n, npt, xl, xu, xbase, xpt, fval, xopt, gopt, hq,
    pq, bmat, zmat, sl, su, vlag, @w[n * 2], @w[ndim_ + n], @w[0], ndim_,
    delta, kopt);

  { XOPT is updated now in case the branch to L720 is taken. }
  xoptsq := zero;
  if kopt <> kbase then
    for i__ := 1 to n do
      begin
        xopt[i__ - 1] := Mat(xpt, npt, kopt, i__);
        xoptsq := xoptsq + Sqr(xopt[i__ - 1]);
      end;
  if rc2 <> NLOPT_SUCCESS then
    begin
      rc := rc2;
      goto L720;
    end;
  nresc := opt.Get_Num_Evals;
  if nfsav < opt.Get_Num_Evals then
    begin
      nfsav := opt.Get_Num_Evals;
      goto L20;
    end;
  if ntrits > 0 then
    goto L60;

  { Two alternative vectors of variables, relative to XBASE, that are suitable
    as new positions of the KNEW-th interpolation point. }
L210:
  Altmov(n, npt, xpt, xopt, bmat, zmat, ndim_, sl, su, kopt, knew, adelt, xnew,
    xalt, @w[0], @w[n], @w[ndim_], alpha, cauchy);
  for i__ := 1 to n do
    d__[i__ - 1] := xnew[i__ - 1] - xopt[i__ - 1];

  { VLAG and BETA for the current choice of D; the scalar product of D with
    XPT(K,.) is held in W(NPT+K). }
L230:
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
      w[npt + k - 1] := suma;
    end;
  beta := zero;
  for jj := 1 to nptm do
    begin
      sum := zero;
      for k := 1 to npt do
        sum := sum + Mat(zmat, npt, k, jj) * w[k - 1];
      beta := beta - sum * sum;
      for k := 1 to npt do
        vlag[k - 1] := vlag[k - 1] + sum * Mat(zmat, npt, k, jj);
    end;
  dsq := zero;
  bsum := zero;
  dx := zero;
  for j := 1 to n do
    begin
      dsq := dsq + Sqr(d__[j - 1]);
      sum := zero;
      for k := 1 to npt do
        sum := sum + w[k - 1] * Mat(bmat, ndim_, k, j);
      bsum := bsum + sum * d__[j - 1];
      jp := npt + j;
      for i__ := 1 to n do
        sum := sum + Mat(bmat, ndim_, jp, i__) * d__[i__ - 1];
      vlag[jp - 1] := sum;
      bsum := bsum + sum * d__[j - 1];
      dx := dx + d__[j - 1] * xopt[j - 1];
    end;
  beta := dx * dx + dsq * (xoptsq + dx + dx + half * dsq) + beta - bsum;
  vlag[kopt - 1] := vlag[kopt - 1] + one;

  { If NTRITS is zero, the denominator may be increased by replacing the step
    D of ALTMOV by a Cauchy step. }
  if ntrits = 0 then
    begin
      denom := Sqr(vlag[knew - 1]) + alpha * beta;
      if (denom < cauchy) and (cauchy > zero) then
        begin
          for i__ := 1 to n do
            begin
              xnew[i__ - 1] := xalt[i__ - 1];
              d__[i__ - 1] := xnew[i__ - 1] - xopt[i__ - 1];
            end;
          cauchy := zero;
          goto L230;
        end;
      if denom <= half * Sqr(vlag[knew - 1]) then
        begin
          if opt.Get_Num_Evals > nresc then
            goto L190;
          rc := NLOPT_ROUNDOFF_LIMITED;
          goto L720;
        end;
    end
  else
    begin
      { NTRITS is positive: KNEW is the index of the next interpolation point
        to be deleted. }
      delsq := delta * delta;
      scaden := zero;
      biglsq := zero;
      knew := 0;
      for k := 1 to npt do
        begin
          if k = kopt then
            Continue;
          hdiag := zero;
          for jj := 1 to nptm do
            hdiag := hdiag + Sqr(Mat(zmat, npt, k, jj));
          den := beta * hdiag + Sqr(vlag[k - 1]);
          distsq := zero;
          for j := 1 to n do
            distsq := distsq + Sqr(Mat(xpt, npt, k, j) - xopt[j - 1]);
          temp := distsq / delsq;
          temp := temp * temp;
          if temp < one then
            temp := one;
          if temp * den > scaden then
            begin
              scaden := temp * den;
              knew := k;
              denom := den;
            end;
          temp := temp * Sqr(vlag[k - 1]);
          if temp > biglsq then
            biglsq := temp;
        end;
      if scaden <= half * biglsq then
        begin
          if opt.Get_Num_Evals > nresc then
            goto L190;
          rc := NLOPT_ROUNDOFF_LIMITED;
          goto L720;
        end;
    end;

  { The variables for the next calculation of the objective function are put
    in XNEW, with any adjustments for the bounds. }
L360:
  for i__ := 1 to n do
    begin
      temp := xbase[i__ - 1] + xnew[i__ - 1];
      if temp > xl[i__ - 1] then
        xs[i__ - 1] := temp
      else
        xs[i__ - 1] := xl[i__ - 1];
      if xs[i__ - 1] > xu[i__ - 1] then
        xs[i__ - 1] := xu[i__ - 1];
      if xnew[i__ - 1] = sl[i__ - 1] then
        xs[i__ - 1] := xl[i__ - 1];
      if xnew[i__ - 1] = su[i__ - 1] then
        xs[i__ - 1] := xu[i__ - 1];
    end;

  if opt.Stop_Forced then
    rc := NLOPT_FORCED_STOP
  else if opt.Stop_Evals then
    rc := NLOPT_MAXEVAL_REACHED
  else if opt.Stop_Time then
    rc := NLOPT_MAXTIME_REACHED;
  if rc <> NLOPT_SUCCESS then
    goto L720;

  f := Bobyqa_Eval(opt, s, n, xs, work);
  if ntrits = -1 then
    begin
      fsave := f;
      rc := NLOPT_XTOL_REACHED;
      if fsave < fval[kopt - 1] then
        begin
          minf := f;
          Exit(rc);
        end;
      goto L720;
    end;
  if f < opt.Minf_Max then
    begin
      minf := f;
      Exit(NLOPT_STOPVAL_REACHED);
    end;

  { The quadratic model predicts the change in F due to D, and DIFF is the
    error of this prediction. }
  fopt := fval[kopt - 1];
  vquad := zero;
  ih := 0;
  for j := 1 to n do
    begin
      vquad := vquad + d__[j - 1] * gopt[j - 1];
      for i__ := 1 to j do
        begin
          Inc(ih);
          temp := d__[i__ - 1] * d__[j - 1];
          if i__ = j then
            temp := half * temp;
          vquad := vquad + hq[ih - 1] * temp;
        end;
    end;
  for k := 1 to npt do
    vquad := vquad + half * pq[k - 1] * Sqr(w[npt + k - 1]);
  diff := f - fopt - vquad;
  diffc := diffb;
  diffb := diffa;
  diffa := Abs(diff);
  if dnorm > rho then
    nfsav := opt.Get_Num_Evals;

  { The next value of DELTA after a trust region step. }
  if ntrits > 0 then
    begin
      if vquad >= zero then
        begin
          rc := NLOPT_ROUNDOFF_LIMITED;
          goto L720;
        end;
      ratio := (f - fopt) / vquad;
      if ratio <= tenth then
        begin
          temp := half * delta;
          if dnorm < temp then
            delta := dnorm
          else
            delta := temp;
        end
      else if ratio <= 0.7 then
        begin
          temp := half * delta;
          if dnorm > temp then
            delta := dnorm
          else
            delta := temp;
        end
      else
        begin
          temp := half * delta;
          if dnorm + dnorm > temp then
            delta := dnorm + dnorm
          else
            delta := temp;
        end;
      if delta <= rho * 1.5 then
        delta := rho;

      { KNEW and DENOM are recalculated if the new F is less than FOPT. }
      if f < fopt then
        begin
          ksav := knew;
          densav := denom;
          delsq := delta * delta;
          scaden := zero;
          biglsq := zero;
          knew := 0;
          for k := 1 to npt do
            begin
              hdiag := zero;
              for jj := 1 to nptm do
                hdiag := hdiag + Sqr(Mat(zmat, npt, k, jj));
              den := beta * hdiag + Sqr(vlag[k - 1]);
              distsq := zero;
              for j := 1 to n do
                distsq := distsq + Sqr(Mat(xpt, npt, k, j) - xnew[j - 1]);
              temp := distsq / delsq;
              temp := temp * temp;
              if temp < one then
                temp := one;
              if temp * den > scaden then
                begin
                  scaden := temp * den;
                  knew := k;
                  denom := den;
                end;
              temp := temp * Sqr(vlag[k - 1]);
              if temp > biglsq then
                biglsq := temp;
            end;
          if scaden <= half * biglsq then
            begin
              knew := ksav;
              denom := densav;
            end;
        end;
    end;

  { BMAT and ZMAT are updated so that the KNEW-th interpolation point can be
    moved; the second derivative terms of the model are updated too. }
  Update(n, npt, bmat, zmat, ndim_, vlag, beta, denom, knew, w);
  ih := 0;
  pqold := pq[knew - 1];
  pq[knew - 1] := zero;
  for i__ := 1 to n do
    begin
      temp := pqold * Mat(xpt, npt, knew, i__);
      for j := 1 to i__ do
        begin
          Inc(ih);
          hq[ih - 1] := hq[ih - 1] + temp * Mat(xpt, npt, knew, j);
        end;
    end;
  for jj := 1 to nptm do
    begin
      temp := diff * Mat(zmat, npt, knew, jj);
      for k := 1 to npt do
        pq[k - 1] := pq[k - 1] + temp * Mat(zmat, npt, k, jj);
    end;

  { The new interpolation point is included, and GOPT at the old XOPT is
    changed for the updating of the quadratic model. }
  fval[knew - 1] := f;
  for i__ := 1 to n do
    begin
      Set_Mat(xpt, npt, knew, i__, xnew[i__ - 1]);
      w[i__ - 1] := Mat(bmat, ndim_, knew, i__);
    end;
  for k := 1 to npt do
    begin
      suma := zero;
      for jj := 1 to nptm do
        suma := suma + Mat(zmat, npt, knew, jj) * Mat(zmat, npt, k, jj);
      if NLOPT_Is_Inf(suma) then
        begin
          rc := NLOPT_ROUNDOFF_LIMITED;
          goto L720;
        end;
      sumb := zero;
      for j := 1 to n do
        sumb := sumb + Mat(xpt, npt, k, j) * xopt[j - 1];
      temp := suma * sumb;
      for i__ := 1 to n do
        w[i__ - 1] := w[i__ - 1] + temp * Mat(xpt, npt, k, i__);
    end;
  for i__ := 1 to n do
    gopt[i__ - 1] := gopt[i__ - 1] + diff * w[i__ - 1];

  { XOPT, GOPT and KOPT are updated if the new calculated F is less than
    FOPT. }
  if f < fopt then
    begin
      kopt := knew;
      xoptsq := zero;
      ih := 0;
      for j := 1 to n do
        begin
          xopt[j - 1] := xnew[j - 1];
          xoptsq := xoptsq + Sqr(xopt[j - 1]);
          for i__ := 1 to j do
            begin
              Inc(ih);
              if i__ < j then
                gopt[j - 1] := gopt[j - 1] + hq[ih - 1] * d__[i__ - 1];
              gopt[i__ - 1] := gopt[i__ - 1] + hq[ih - 1] * d__[j - 1];
            end;
        end;
      for k := 1 to npt do
        begin
          temp := zero;
          for j := 1 to n do
            temp := temp + Mat(xpt, npt, k, j) * d__[j - 1];
          temp := pq[k - 1] * temp;
          for i__ := 1 to n do
            gopt[i__ - 1] := gopt[i__ - 1] + temp * Mat(xpt, npt, k, i__);
        end;
      if opt.Stop_Ftol(f, fopt) then
        begin
          rc := NLOPT_FTOL_REACHED;
          goto L720;
        end;
    end;

  { The parameters of the least Frobenius norm interpolant to the current
    data; its gradient at XOPT is put into VLAG(NPT+I). }
  if ntrits > 0 then
    begin
      for k := 1 to npt do
        begin
          vlag[k - 1] := fval[k - 1] - fval[kopt - 1];
          w[k - 1] := zero;
        end;
      for j := 1 to nptm do
        begin
          sum := zero;
          for k := 1 to npt do
            sum := sum + Mat(zmat, npt, k, j) * vlag[k - 1];
          for k := 1 to npt do
            w[k - 1] := w[k - 1] + sum * Mat(zmat, npt, k, j);
        end;
      for k := 1 to npt do
        begin
          sum := zero;
          for j := 1 to n do
            sum := sum + Mat(xpt, npt, k, j) * xopt[j - 1];
          w[npt + k - 1] := w[k - 1];
          w[k - 1] := sum * w[k - 1];
        end;
      gqsq := zero;
      gisq := zero;
      for i__ := 1 to n do
        begin
          sum := zero;
          for k := 1 to npt do
            sum := sum + Mat(bmat, ndim_, k, i__) * vlag[k - 1]
              + Mat(xpt, npt, k, i__) * w[k - 1];
          if xopt[i__ - 1] = sl[i__ - 1] then
            begin
              if gopt[i__ - 1] < zero then
                temp := gopt[i__ - 1]
              else
                temp := zero;
              gqsq := gqsq + Sqr(temp);
              if sum < zero then
                temp := sum
              else
                temp := zero;
              gisq := gisq + Sqr(temp);
            end
          else if xopt[i__ - 1] = su[i__ - 1] then
            begin
              if gopt[i__ - 1] > zero then
                temp := gopt[i__ - 1]
              else
                temp := zero;
              gqsq := gqsq + Sqr(temp);
              if sum > zero then
                temp := sum
              else
                temp := zero;
              gisq := gisq + Sqr(temp);
            end
          else
            begin
              gqsq := gqsq + Sqr(gopt[i__ - 1]);
              gisq := gisq + sum * sum;
            end;
          vlag[npt + i__ - 1] := sum;
        end;

      { The new quadratic model is replaced by the least Frobenius norm
        interpolant if the test is satisfied. }
      Inc(itest);
      if gqsq < ten * gisq then
        itest := 0;
      if itest >= 3 then
        begin
          if nh > npt then
            ip := nh
          else
            ip := npt;
          for i__ := 1 to ip do
            begin
              if i__ <= n then
                gopt[i__ - 1] := vlag[npt + i__ - 1];
              if i__ <= npt then
                pq[i__ - 1] := w[npt + i__ - 1];
              if i__ <= nh then
                hq[i__ - 1] := zero;
              itest := 0;
            end;
        end;
    end;

  { If a trust region step has provided a sufficient decrease in F, branch for
    another trust region calculation. }
  if ntrits = 0 then
    goto L60;
  if f <= fopt + tenth * vquad then
    goto L60;

  { Whether the interpolation points are close enough to the best point so
    far. }
  distsq := Sqr(two * delta);
  if Sqr(ten * rho) > distsq then
    distsq := Sqr(ten * rho);
L650:
  knew := 0;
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

  { If KNEW is positive, ALTMOV finds alternative new positions for the
    KNEW-th interpolation point within distance ADELT of XOPT. }
  if knew > 0 then
    begin
      dist := Sqrt(distsq);
      if ntrits = -1 then
        begin
          temp := tenth * delta;
          if half * dist < temp then
            delta := half * dist
          else
            delta := temp;
          if delta <= rho * 1.5 then
            delta := rho;
        end;
      ntrits := 0;
      temp := tenth * dist;
      if delta < temp then
        adelt := delta
      else
        adelt := temp;
      if rho > adelt then
        adelt := rho;
      dsq := adelt * adelt;
      goto L90;
    end;
  if ntrits = -1 then
    goto L680;
  if ratio > zero then
    goto L60;
  if delta > rho then
    goto L60;
  if dnorm > rho then
    goto L60;

  { The calculations with the current value of RHO are complete: the next
    values of RHO and DELTA. }
L680:
  if rho > rhoend then
    begin
      delta := half * rho;
      ratio := rho / rhoend;
      if ratio <= 16.0 then
        rho := rhoend
      else if ratio <= 250.0 then
        rho := Sqrt(ratio) * rhoend
      else
        rho := tenth * rho;
      if rho > delta then
        delta := rho;
      ntrits := 0;
      nfsav := opt.Get_Num_Evals;
      goto L60;
    end;

  { Return, after another Newton-Raphson step if it is too short to have been
    tried before. }
  if ntrits = -1 then
    goto L360;

L720:
  for i__ := 1 to n do
    begin
      temp := xbase[i__ - 1] + xopt[i__ - 1];
      if temp > xl[i__ - 1] then
        xs[i__ - 1] := temp
      else
        xs[i__ - 1] := xl[i__ - 1];
      if xs[i__ - 1] > xu[i__ - 1] then
        xs[i__ - 1] := xu[i__ - 1];
      if xopt[i__ - 1] = sl[i__ - 1] then
        xs[i__ - 1] := xl[i__ - 1];
      if xopt[i__ - 1] = su[i__ - 1] then
        xs[i__ - 1] := xu[i__ - 1];
    end;
  f := fval[kopt - 1];
  minf := f;
  Result := rc;
end;

{ ------------------------------------------------------------------------- }
{ NLOpt_BOBYQA_Minimize: rescales the problem so that all the initial steps   }
{ are equal, partitions the work array and calls Bobyqb (bobyqa.c 3071-3277).  }
{ ------------------------------------------------------------------------- }
function NLOpt_BOBYQA_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;
var
  n, npt, np_, ndim_, j, k, ihq, ipq, ibmat, izmat, isl, isu, ixn, ixa, idd,
  ivl, iw, ixb, ixp, ifv, ixo, igo, wlen: Integer;
  s, xs, sxl, sxu, wbuf, dxv, workv: TLVec;
  rhobeg, rhoend, temp: Double;
  mn: Double;
  lbp, ubp, xtolp: PLFloat;
begin
  n := opt.N;
  if Length(x) <> n then
    Exit(NLOPT_INVALID_ARGS);
  np_ := n + 1;
  npt := 2 * n + 1;
  if (npt < n + 2) or (npt > (n + 2) * np_ div 2) then
    begin
      opt.Set_ErrMsg('BOBYQA: invalid number of sampling points');
      Exit(NLOPT_INVALID_ARGS);
    end;

  { The initial step of every dimension, which drives the rescaling. }
  SetLength(dxv, n);
  opt.Get_Initial_Step(@x[0], @dxv[0]);

  { compute_rescaling: all the steps are made equal to dx[0]. }
  SetLength(s, n);
  for j := 0 to n - 1 do
    s[j] := 1.0;
  if n > 1 then
    begin
      k := 1;
      while (k < n) and (dxv[k] = dxv[k - 1]) do
        Inc(k);
      if k < n then
        for j := 1 to n - 1 do
          s[j] := dxv[j] / dxv[0];
    end;
  for j := 0 to n - 1 do
    if (s[j] = 0) or NLOPT_Is_NaN(s[j]) or NLOPT_Is_Inf(s[j]) then
      begin
        opt.Set_ErrMsg(Format('BOBYQA: invalid scaling %g of dimension %d: ' +
          'possible over/underflow?', [s[j], j]));
        Exit(NLOPT_INVALID_ARGS);
      end;

  { The variables, the bounds and the objective are all rescaled by S. }
  SetLength(xs, n);
  SetLength(sxl, n);
  SetLength(sxu, n);
  SetLength(workv, n);
  lbp := opt.Lower_Bounds_Ptr;
  ubp := opt.Upper_Bounds_Ptr;
  for j := 0 to n - 1 do
    begin
      xs[j] := x[j] / s[j];
      sxl[j] := lbp[j] / s[j];
      sxu[j] := ubp[j] / s[j];
      if sxl[j] > sxu[j] then
        begin
          temp := sxl[j];
          sxl[j] := sxu[j];
          sxu[j] := temp;
        end;
    end;

  rhobeg := Abs(dxv[0] / s[0]);
  rhoend := opt.Get_Xtol_Rel * rhobeg;
  xtolp := opt.Xtol_Abs_Ptr;
  if xtolp <> nil then
    for j := 0 to n - 1 do
      if rhoend < xtolp[j] / Abs(s[j]) then
        rhoend := xtolp[j] / Abs(s[j]);

  { The work array of BOBYQB, partitioned exactly as in the C code. }
  ndim_ := npt + n;
  wlen := (npt + 5) * (npt + n) + 3 * (n * (n + 5)) div 2;
  SetLength(wbuf, wlen);
  ixb := 0;
  ixp := ixb + n;
  ifv := ixp + n * npt;
  ixo := ifv + npt;
  igo := ixo + n;
  ihq := igo + n;
  ipq := ihq + n * np_ div 2;
  ibmat := ipq + npt;
  izmat := ibmat + ndim_ * n;
  isl := izmat + npt * (npt - np_);
  isu := isl + n;
  ixn := isu + n;
  ixa := ixn + n;
  idd := ixa + n;
  ivl := idd + n;
  iw := ivl + ndim_;

  { Space between the bounds, and the initial SL, SU and X. }
  for j := 1 to n do
    begin
      temp := sxu[j - 1] - sxl[j - 1];
      if temp < rhobeg + rhobeg then
        begin
          opt.Set_ErrMsg(Format('BOBYQA: insufficient space between the ' +
            'bounds: %g - %g < %g', [sxu[j - 1], sxl[j - 1], rhobeg + rhobeg]));
          Exit(NLOPT_INVALID_ARGS);
        end;
      wbuf[isl + j - 1] := sxl[j - 1] - xs[j - 1];
      wbuf[isu + j - 1] := sxu[j - 1] - xs[j - 1];
      if wbuf[isl + j - 1] >= -rhobeg then
        begin
          if wbuf[isl + j - 1] >= 0 then
            begin
              xs[j - 1] := sxl[j - 1];
              wbuf[isl + j - 1] := 0;
              wbuf[isu + j - 1] := temp;
            end
          else
            begin
              xs[j - 1] := sxl[j - 1] + rhobeg;
              wbuf[isl + j - 1] := -rhobeg;
              if sxu[j - 1] - xs[j - 1] > rhobeg then
                wbuf[isu + j - 1] := sxu[j - 1] - xs[j - 1]
              else
                wbuf[isu + j - 1] := rhobeg;
            end;
        end
      else if wbuf[isu + j - 1] <= rhobeg then
        begin
          if wbuf[isu + j - 1] <= 0 then
            begin
              xs[j - 1] := sxu[j - 1];
              wbuf[isl + j - 1] := -temp;
              wbuf[isu + j - 1] := 0;
            end
          else
            begin
              xs[j - 1] := sxu[j - 1] - rhobeg;
              if sxl[j - 1] - xs[j - 1] < -rhobeg then
                wbuf[isl + j - 1] := sxl[j - 1] - xs[j - 1]
              else
                wbuf[isl + j - 1] := -rhobeg;
              wbuf[isu + j - 1] := rhobeg;
            end;
        end;
    end;

  mn := minf;
  Result := Bobyqb(opt, n, npt, @xs[0], @sxl[0], @sxu[0], rhobeg, rhoend,
    @s[0], @workv[0], mn, @wbuf[ixb], @wbuf[ixp], @wbuf[ifv], @wbuf[ixo],
    @wbuf[igo], @wbuf[ihq], @wbuf[ipq], @wbuf[ibmat], @wbuf[izmat], ndim_,
    @wbuf[isl], @wbuf[isu], @wbuf[ixn], @wbuf[ixa], @wbuf[idd], @wbuf[ivl],
    @wbuf[iw]);
  minf := mn;

  { Back to the variables of the user. }
  for j := 0 to n - 1 do
    x[j] := xs[j] * s[j];
end;

initialization
  Register_NLOPT_Algorithm(nlopt_LN_BOBYQA, @NLOpt_BOBYQA_Minimize);

end.
