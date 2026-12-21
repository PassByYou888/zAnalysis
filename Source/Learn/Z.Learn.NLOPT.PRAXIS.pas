{
  Z.Learn.NLOPT.PRAXIS.pas - NLOPT_LN_PRAXIS, Brent's principal axis method.

  Faithful port of src/algs/praxis/praxis.c (NLopt 2.8.0), which is itself a
  cleaned up f2c translation of Brent's PRAXIS. The algorithm minimises a
  function of n variables without derivatives by:

    - searching along an orthonormal set of directions V(*,1..n);
    - taking a random step when a "resolution valley" is suspected;
    - replacing one direction by the normalised overall step, so that the
      directions gradually become conjugate;
    - extrapolating along the parabolic space curve spanned by q0, q1, x;
    - recomputing the directions from the singular value decomposition of V
      (minfit), which yields the principal axes of the approximating quadratic
      form without squaring the condition number.

  All the odd details of the C code are reproduced on purpose, because the
  reference DLL is used as the oracle in test_praxis:
    - the heuristic constants scbd = 1, illc = false, ktm = 1, ldfac = 0.01;
    - the "one more evaluation than the budget" tail caused by quad_ ignoring
      the result of min_ (the stop code surfaces on the next direction search);
    - pow_ii(10, kt) with kt = -1 evaluating to 1, exactly as the C helper;
    - d[] entries of zero become +Inf at 1/sqrt(d) and are then re-ranked, which
      is why the sort must stay stable in the same way.

  Implementation notes:
    - V is stored column major in a flat array, V[(j-1)*n + (i-1)] = V(i,j),
      matching the C indexing v[i + j*n - (n+1)] with 1-based loop counters.
    - Every objective evaluation goes through TNloptOpt.Eval, so the sign flip
      for maximisation, the evaluation counter and the stop rules behave as in
      the rest of the library.
    - The C code increments its private counter global.nf and the shared
      stop->nevals_p separately; only the latter is a budget, the former is used
      as "nl" (number of one dimensional searches) in quad_. Both are kept.
}

unit Z.Learn.NLOPT.PRAXIS;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{ C style indexing of raw double buffers is used throughout this unit. }
{$POINTERMATH ON}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.Learn.Type_LIB,
  Z.Learn.NLOPT.Types, Z.Learn.NLOPT;

function NLOpt_PRAXIS_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;

implementation

const
  { DBL_EPSILON, passed as machep by api/optimize.c for NLOPT_LN_PRAXIS. }
  DBL_EPSILON = 2.2204460492503131E-16;
  { Heuristic constants from the comment block of praxis.c. }
  PRAXIS_SCBD = 1.0;
  PRAXIS_KTM = 1;
  PRAXIS_LDFAC = 0.01;

type
  { Equivalents of the two Fortran common blocks of praxis.c. Referenced
    arrays are passed separately, exactly like the C code. }
  TPraxisGlobal = record
    Fx: Double;      // current objective value
    Ldt: Double;     // scaled trust radius ("length of the direction trust")
    Dmin: Double;    // smallest second difference seen so far
    Nf: Integer;     // private evaluation counter
    Nl: Integer;     // number of completed one-dimensional searches
  end;

  TPraxisQ = record
    V: TLVec;        // n*n, column major search directions
    Q0, Q1: TLVec;   // n, the two previous points of the quadratic curve
    TFlin: TLVec;    // n, scratch for flin
    QA, QB, QC: Double;
    QD0, QD1, QF1: Double;
    FBest: Double;
    XBest: TLVec;    // n, best point seen by flin
    Opt: TNloptOpt;
  end;

{ 1-based element access into a column-major n-by-n matrix. }
function Elm(const a: PLFloat; const n, row, col: Integer): Double; inline;
begin
  Result := a[(col - 1) * n + (row - 1)];
end;

procedure Set_Elm(const a: PLFloat; const n, row, col: Integer;
  const v: Double); inline;
begin
  a[(col - 1) * n + (row - 1)] := v;
end;

{ pow_ii(10, kt): integer power with the C helper's semantics, so a negative
  exponent yields 1 because the loop body never runs. }
function Pow_II(const x_, n: Integer): Integer;
var
  p, base, e: Integer;
begin
  p := 1;
  base := x_;
  e := n;
  while e > 0 do
    begin
      if (e and 1) <> 0 then
        begin
          Dec(e);
          p := p * base;
        end
      else
        begin
          e := e shr 1;
          base := base * base;
        end;
    end;
  Result := p;
end;

{ ------------------------------------------------------------------------- }
{ minfit_: singular value decomposition of V (Golub-Reinsch, m = n, p = 0).  }
{ ------------------------------------------------------------------------- }

procedure MinFit(const n, m_: Integer; const machep, tol_v: Double;
  const ab, q_, ework: PLFloat);
label
  L4, L6, L10, L16, L23, L101, L102, L110, L111, L112, L113, L114,
  L115, L120, L121, L122, L123, L124, L125, L127, L128, L129, L130, L131,
  L133, L140, L150, L200;
var
  e: PLFloat;
  c__, f, g, h__, s, x, y, z__, eps, temp: Double;
  i__, j, k, l, l2, ii, kk, kt, ll2, lp1, iter: Integer;
begin
  e := ework;
  if n = 1 then
    goto L200;
  eps := machep;
  g := 0;
  x := 0;
  for i__ := 1 to n do
    begin
      e[i__ - 1] := g;
      s := 0;
      l := i__ + 1;
      for j := i__ to n do
        s := s + Sqr(Elm(ab, n, j, i__));
      g := 0;
      if s < tol_v then
        goto L4;
      f := Elm(ab, n, i__, i__);
      g := Sqrt(s);
      if f >= 0 then
        g := -g;
      h__ := f * g - s;
      Set_Elm(ab, n, i__, i__, f - g);
      if l > n then
        goto L4;
      for j := l to n do
        begin
          f := 0;
          for k := i__ to n do
            f := f + Elm(ab, n, k, i__) * Elm(ab, n, k, j);
          f := f / h__;
          for k := i__ to n do
            Set_Elm(ab, n, k, j, Elm(ab, n, k, j) + f * Elm(ab, n, k, i__));
        end;
    L4:
      q_[i__ - 1] := g;
      s := 0;
      if i__ = n then
        goto L6;
      for j := l to n do
        s := s + Sqr(Elm(ab, n, i__, j));
    L6:
      g := 0;
      if s < tol_v then
        goto L10;
      if i__ = n then
        goto L16;
      f := Elm(ab, n, i__, i__ + 1);
    L16:
      g := Sqrt(s);
      if f >= 0 then
        g := -g;
      h__ := f * g - s;
      if i__ = n then
        goto L10;
      Set_Elm(ab, n, i__, i__ + 1, f - g);
      for j := l to n do
        e[j - 1] := Elm(ab, n, i__, j) / h__;
      for j := l to n do
        begin
          s := 0;
          for k := l to n do
            s := s + Elm(ab, n, j, k) * Elm(ab, n, i__, k);
          for k := l to n do
            Set_Elm(ab, n, j, k, Elm(ab, n, j, k) + s * e[k - 1]);
        end;
    L10:
      y := Abs(q_[i__ - 1]) + Abs(e[i__ - 1]);
      if y > x then
        x := y;
    end;

  { Accumulation of the right-hand transformations. }
  Set_Elm(ab, n, n, n, 1.0);
  g := e[n - 1];
  l := n;
  for ii := 2 to n do
    begin
      i__ := n - ii + 1;
      if g = 0 then
        goto L23;
      h__ := Elm(ab, n, i__, i__ + 1) * g;
      for j := l to n do
        Set_Elm(ab, n, j, i__, Elm(ab, n, i__, j) / h__);
      for j := l to n do
        begin
          s := 0;
          for k := l to n do
            s := s + Elm(ab, n, i__, k) * Elm(ab, n, k, j);
          for k := l to n do
            Set_Elm(ab, n, k, j, Elm(ab, n, k, j) + s * Elm(ab, n, k, i__));
        end;
    L23:
      for j := l to n do
        begin
          Set_Elm(ab, n, i__, j, 0.0);
          Set_Elm(ab, n, j, i__, 0.0);
        end;
      Set_Elm(ab, n, i__, i__, 1.0);
      g := e[i__ - 1];
      l := i__;
    end;

  { Diagonalisation of the bidiagonal form. }
  eps := eps * x;
  for kk := 1 to n do
    begin
      k := n - kk + 1;
      kt := 0;
    L101:
      Inc(kt);
      if kt > 30 then
        e[k - 1] := 0;     { give up on this singular value, as the C code }
    L102:
      for ll2 := 1 to k do
        begin
          l2 := k - ll2 + 1;
          l := l2;
          if Abs(e[l - 1]) <= eps then
            goto L120;
          if l = 1 then
            Continue;
          if Abs(q_[l - 1]) <= eps then
            goto L110;
        end;

    { Cancellation of e[l] if l > 1. }
    L110:
      c__ := 0;
      s := 1;
      for i__ := l to k do
        begin
          f := s * e[i__ - 1];
          e[i__ - 1] := c__ * e[i__ - 1];
          if Abs(f) <= eps then
            goto L120;
          g := q_[i__ - 1];
          if Abs(f) < Abs(g) then
            goto L113;
          if f <> 0 then
            goto L112
          else
            goto L111;
        L111:
          h__ := 0;
          goto L114;
        L112:
          h__ := Abs(f) * Sqrt(Sqr(g / f) + 1);
          goto L114;
        L113:
          h__ := Abs(g) * Sqrt(Sqr(f / g) + 1);
        L114:
          q_[i__ - 1] := h__;
          if h__ <> 0 then
            goto L115;
          g := 1;
          h__ := 1;
        L115:
          c__ := g / h__;
          s := -f / h__;
        end;

    { Test for convergence. }
    L120:
      z__ := q_[k - 1];
      if l = k then
        goto L140;
      { Shift from the bottom 2-by-2 minor. }
      x := q_[l - 1];
      y := q_[k - 2];
      g := e[k - 2];
      h__ := e[k - 1];
      f := ((y - z__) * (y + z__) + (g - h__) * (g + h__)) / (h__ * 2 * y);
      g := Sqrt(Sqr(f) + 1);
      temp := f - g;
      if f >= 0 then
        temp := f + g;
      f := ((x - z__) * (x + z__) + h__ * (y / temp - h__)) / x;

      { Next QR transformation. }
      c__ := 1;
      s := 1;
      lp1 := l + 1;
      if lp1 > k then
        goto L133;
      for i__ := lp1 to k do
        begin
          g := e[i__ - 1];
          y := q_[i__ - 1];
          h__ := s * g;
          g := g * c__;
          if Abs(f) < Abs(h__) then
            goto L123;
          if f <> 0 then
            goto L122
          else
            goto L121;
        L121:
          z__ := 0;
          goto L124;
        L122:
          z__ := Abs(f) * Sqrt(Sqr(h__ / f) + 1);
          goto L124;
        L123:
          z__ := Abs(h__) * Sqrt(Sqr(f / h__) + 1);
        L124:
          e[i__ - 2] := z__;
          if z__ <> 0 then
            goto L125;
          f := 1;
          z__ := 1;
        L125:
          c__ := f / z__;
          s := h__ / z__;
          f := x * c__ + g * s;
          g := -x * s + g * c__;
          h__ := y * s;
          y := y * c__;
          for j := 1 to n do
            begin
              x := Elm(ab, n, j, i__ - 1);
              z__ := Elm(ab, n, j, i__);
              Set_Elm(ab, n, j, i__ - 1, x * c__ + z__ * s);
              Set_Elm(ab, n, j, i__, -x * s + z__ * c__);
            end;
          if Abs(f) < Abs(h__) then
            goto L129;
          if f <> 0 then
            goto L128
          else
            goto L127;
        L127:
          z__ := 0;
          goto L130;
        L128:
          z__ := Abs(f) * Sqrt(Sqr(h__ / f) + 1);
          goto L130;
        L129:
          z__ := Abs(h__) * Sqrt(Sqr(f / h__) + 1);
        L130:
          q_[i__ - 1] := z__;
          if z__ <> 0 then
            goto L131;
          f := 1;
          z__ := 1;
        L131:
          c__ := f / z__;
          s := h__ / z__;
          f := c__ * g + s * y;
          x := -s * g + c__ * y;
        end;
    L133:
      e[l - 1] := 0;
      e[k - 1] := f;
      q_[k - 1] := x;
      goto L101;

    { Convergence: q(k) is made non-negative. }
    L140:
      if z__ >= 0 then
        goto L150;
      q_[k - 1] := -z__;
      for j := 1 to n do
        Set_Elm(ab, n, j, k, -Elm(ab, n, j, k));
    L150:
      ;
    end;
  Exit;

  { n = 1 special case. }
  L200:
  q_[0] := Elm(ab, n, 1, 1);
  Set_Elm(ab, n, 1, 1, 1.0);
end;

{ ------------------------------------------------------------------------- }
{ flin_: value of f along the line x + l*V(*,j), or along the quadratic curve }
{ through q0, x, q1 when j = 0.                                             }
{ ------------------------------------------------------------------------- }

function Flin(const n, j: Integer; const l: Double; const x: PLFloat;
  var nfcnt: Integer; var q: TPraxisQ; out ret: TNloptResult): Double;
var
  i__: Integer;
  fv: Double;
begin
  if j = 0 then
    begin
      { Parabolic space curve through q0, x, q1. }
      q.QA := l * (l - q.QD1) / (q.QD0 * (q.QD0 + q.QD1));
      q.QB := (l + q.QD0) * (q.QD1 - l) / (q.QD0 * q.QD1);
      q.QC := l * (l + q.QD0) / (q.QD1 * (q.QD0 + q.QD1));
      for i__ := 1 to n do
        q.TFlin[i__ - 1] := q.QA * q.Q0[i__ - 1] + q.QB * x[i__ - 1]
          + q.QC * q.Q1[i__ - 1];
    end
  else
    for i__ := 1 to n do
      q.TFlin[i__ - 1] := x[i__ - 1] + l * q.V[(j - 1) * n + (i__ - 1)];

  Inc(nfcnt);
  ret := NLOPT_SUCCESS;
  fv := q.Opt.Eval(@q.TFlin[0], nil);
  if fv < q.FBest then
    begin
      q.FBest := fv;
      for i__ := 1 to n do
        q.XBest[i__ - 1] := q.TFlin[i__ - 1];
    end;

  { Stop rules of flin_; the caller propagates them. }
  if q.Opt.Stop_Forced then
    ret := NLOPT_FORCED_STOP
  else if q.Opt.Stop_Evals then
    ret := NLOPT_MAXEVAL_REACHED
  else if q.Opt.Stop_Time then
    ret := NLOPT_MAXTIME_REACHED
  else if fv <= q.Opt.Minf_Max then
    ret := NLOPT_MINF_MAX_REACHED;
  Result := fv;
end;

{ ------------------------------------------------------------------------- }
{ min_: one dimensional (or planar) minimisation of f from x.               }
{ ------------------------------------------------------------------------- }

function Min_(const n, j, nits: Integer; var d2: Double; var x1: Double;
  var f1: Double; const fk: Boolean; var x: TLVec; const t_old, machep: Double;
  var h__: Double; var gr: TPraxisGlobal; var q: TPraxisQ): TNloptResult;
var
  i__, k: Integer;
  s, d1, f0, f2, m2, m4, t2, x2, fm, xm, sf1, sx1, temp, small: Double;
  dz: Boolean;
  ret: TNloptResult;
begin
  small := Sqr(machep);
  m2 := Sqrt(machep);
  m4 := Sqrt(m2);
  sf1 := f1;
  sx1 := x1;
  k := 0;
  xm := 0;
  fm := gr.Fx;
  f0 := gr.Fx;
  dz := d2 < machep;
  ret := NLOPT_SUCCESS;

  { Find the step size. }
  s := 0;
  for i__ := 1 to n do
    s := s + Sqr(x[i__ - 1]);
  s := Sqrt(s);
  temp := d2;
  if dz then
    temp := gr.Dmin;
  t2 := m4 * Sqrt(Abs(gr.Fx / temp + s * gr.Ldt)) + m2 * gr.Ldt;
  s := m4 * s + t_old;
  if dz and (t2 > s) then
    t2 := s;
  if t2 <= small then
    t2 := small;
  if h__ * 0.01 < t2 then
    t2 := h__ * 0.01;

  if fk and (f1 <= fm) then
    begin
      xm := x1;
      fm := f1;
    end;

  if not (fk and (Abs(x1) >= t2)) then
    begin
      if x1 < 0 then
        temp := -1.0
      else
        temp := 1.0;
      x1 := temp * t2;
      f1 := Flin(n, j, x1, @x[0], gr.Nf, q, ret);
      if ret <> NLOPT_SUCCESS then
        Exit(ret);
    end;

  if f1 <= fm then
    begin
      xm := x1;
      fm := f1;
    end;

  if dz then
    begin
      { Evaluate flin at another point and estimate the second derivative. }
      x2 := -x1;
      if f0 >= f1 then
        x2 := x1 * 2;
      f2 := Flin(n, j, x2, @x[0], gr.Nf, q, ret);
      if ret <> NLOPT_SUCCESS then
        Exit(ret);
      if f2 <= fm then
        begin
          xm := x2;
          fm := f2;
        end;
      d2 := (x2 * (f1 - f0) - x1 * (f2 - f0)) / (x1 * x2 * (x1 - x2));
    end;

  { Estimate the first derivative at zero. }
  d1 := (f1 - f0) / x1 - x1 * d2;
  dz := True;

  { Predict the minimum. }
  if d2 > small then
    x2 := -0.5 * d1 / d2
  else
    begin
      x2 := h__;
      if d1 >= 0 then
        x2 := -x2;
    end;
  if Abs(x2) > h__ then
    begin
      if x2 <= 0 then
        x2 := -h__
      else
        x2 := h__;
    end;

  { Evaluate f at the predicted minimum and try to improve it. }
  while True do
    begin
      f2 := Flin(n, j, x2, @x[0], gr.Nf, q, ret);
      if ret <> NLOPT_SUCCESS then
        Exit(ret);
      if (k >= nits) or (f2 <= f0) then
        Break;
      Inc(k);
      if (f0 < f1) and (x1 * x2 > 0) then
        begin
          { Re-estimate d2 from the new point and predict again. }
          x2 := -x1;
          if f0 >= f1 then
            x2 := x1 * 2;
          f2 := Flin(n, j, x2, @x[0], gr.Nf, q, ret);
          if ret <> NLOPT_SUCCESS then
            Exit(ret);
          if f2 <= fm then
            begin
              xm := x2;
              fm := f2;
            end;
          d2 := (x2 * (f1 - f0) - x1 * (f2 - f0)) / (x1 * x2 * (x1 - x2));
          d1 := (f1 - f0) / x1 - x1 * d2;
          if d2 > small then
            x2 := -0.5 * d1 / d2
          else
            begin
              x2 := h__;
              if d1 >= 0 then
                x2 := -x2;
            end;
          if Abs(x2) > h__ then
            begin
              if x2 <= 0 then
                x2 := -h__
              else
                x2 := h__;
            end;
        end
      else
        x2 := x2 * 0.5;
    end;

  Inc(gr.Nl);
  if f2 <= fm then
    fm := f2
  else
    x2 := xm;

  { Get a new estimate of the second derivative. }
  if Abs(x2 * (x2 - x1)) <= small then
    begin
      if k > 0 then
        d2 := 0;
    end
  else
    d2 := (x2 * (f1 - f0) - x1 * (fm - f0)) / (x1 * x2 * (x1 - x2));

  if d2 <= small then
    d2 := small;
  x1 := x2;
  gr.Fx := fm;
  if sf1 < gr.Fx then
    begin
      gr.Fx := sf1;
      x1 := sx1;
    end;

  if j = 0 then
    Exit(NLOPT_SUCCESS);
  for i__ := 1 to n do
    x[i__ - 1] := x[i__ - 1] + x1 * q.V[(j - 1) * n + (i__ - 1)];
  Result := NLOPT_SUCCESS;
end;

{ ------------------------------------------------------------------------- }
{ sort_: sort d descending and permute the columns of V accordingly.         }
{ ------------------------------------------------------------------------- }

procedure Sort_(const m, n: Integer; const d__: PLFloat; const v: PLFloat);
var
  i__, j, k: Integer;
  s: Double;
  ip1, nm1: Integer;
begin
  if n = 1 then
    Exit;
  nm1 := n - 1;
  for i__ := 1 to nm1 do
    begin
      k := i__;
      s := d__[i__ - 1];
      ip1 := i__ + 1;
      for j := ip1 to n do
        if d__[j - 1] > s then
          begin
            k := j;
            s := d__[j - 1];
          end;
      if k > i__ then
        begin
          d__[k - 1] := d__[i__ - 1];
          d__[i__ - 1] := s;
          for j := 1 to n do
            begin
              s := Elm(v, n, j, i__);
              Set_Elm(v, n, j, i__, Elm(v, n, j, k));
              Set_Elm(v, n, j, k, s);
            end;
        end;
    end;
end;

{ ------------------------------------------------------------------------- }
{ quad_: look for the minimum of f along the curve defined by q0, q1, x.     }
{ ------------------------------------------------------------------------- }

procedure Quad_(const n: Integer; var x: TLVec; const t_old, machep: Double;
  var h__: Double; var gr: TPraxisGlobal; var q: TPraxisQ);
var
  i__: Integer;
  l, s, value: Double;
  ret: TNloptResult;
begin
  s := gr.Fx;
  gr.Fx := q.QF1;
  q.QF1 := s;
  q.QD1 := 0;
  for i__ := 1 to n do
    begin
      s := x[i__ - 1];
      l := q.Q1[i__ - 1];
      x[i__ - 1] := l;
      q.Q1[i__ - 1] := s;
      q.QD1 := q.QD1 + Sqr(s - l);
    end;
  q.QD1 := Sqrt(q.QD1);
  l := q.QD1;
  s := 0;
  if (q.QD0 <= 0) or (q.QD1 <= 0) or (gr.Nl < n * 3 * n) then
    begin
      gr.Fx := q.QF1;
      q.QA := 0;
      q.QB := q.QA;
      q.QC := 1;
    end
  else
    begin
      value := q.QF1;
      { The C code ignores the result code here on purpose: a stop inside this
        extrapolation surfaces on the next direction search. }
      Min_(n, 0, 2, s, l, value, True, x, t_old, machep, h__, gr, q);
      q.QA := l * (l - q.QD1) / (q.QD0 * (q.QD0 + q.QD1));
      q.QB := (l + q.QD0) * (q.QD1 - l) / (q.QD0 * q.QD1);
      q.QC := l * (l + q.QD0) / (q.QD1 * (q.QD0 + q.QD1));
    end;
  q.QD0 := q.QD1;
  for i__ := 1 to n do
    begin
      s := q.Q0[i__ - 1];
      q.Q0[i__ - 1] := x[i__ - 1];
      x[i__ - 1] := q.QA * s + q.QB * x[i__ - 1] + q.QC * q.Q1[i__ - 1];
    end;
end;

{ ------------------------------------------------------------------------- }
{ Driver                                                                     }
{ ------------------------------------------------------------------------- }

function NLOpt_PRAXIS_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;
var
  n, i__, j, k, k2, ii, kl, km1, klmk, kt, iter: Integer;
  done_: Boolean;
  scbd, illc: Boolean;
  d__, y, z__, e_minfit, prev_xbest: TLVec;
  prev_fbest, h__, s, t_old, f1, m2, m4, t2_old, df, dn, sf, sl, dni, lds,
  ldfac, large, small, value, vlarge, vsmall, machep, t0: Double;
  gr: TPraxisGlobal;
  q: TPraxisQ;
  step_vec: TLVec;
  ret: TNloptResult;
  dbg: Boolean;

  { Common exit path of the C code's `done:` label. }
  procedure Finish;
  var
    idx: Integer;
  begin
    if ret <> NLOPT_OUT_OF_MEMORY then
      begin
        minf := q.FBest;
        { A local index is required: the outer loop counter is read-only here. }
        for idx := 0 to n - 1 do
          x[idx] := q.XBest[idx];
      end;
  end;

begin
  n := opt.N;
  if Length(x) <> n then
    Exit(NLOPT_INVALID_ARGS);
  if n < 1 then
    Exit(NLOPT_INVALID_ARGS);

  machep := DBL_EPSILON;
  t0 := opt.Get_Param('t0_tol', 0.0);

  small := machep * machep;
  vsmall := small * small;
  large := 1.0 / small;
  vlarge := 1.0 / vsmall;
  m2 := Sqrt(machep);
  m4 := Sqrt(m2);

  scbd := False;                 { the C code sets scbd = 1.0, i.e. disabled }
  illc := False;
  kt := 0;
  ldfac := PRAXIS_LDFAC;

  q.Opt := opt;
  SetLength(q.V, n * n);
  SetLength(q.Q0, n);
  SetLength(q.Q1, n);
  SetLength(q.TFlin, n);
  SetLength(q.XBest, n);
  SetLength(d__, n);
  SetLength(y, n);
  SetLength(z__, n);
  SetLength(e_minfit, n);
  SetLength(prev_xbest, n);

  { Initial step: the user supplied dx if any, otherwise NLopt's default. }
  SetLength(step_vec, n);
  opt.Get_Initial_Step(@x[0], @step_vec[0]);
  { optimize.c initial_step(): the scalar step is the smallest |dx[i]|, and
    the sign is dropped. Using dx[0] directly gives a negative h0 for a start
    like (-1.2, 1.0) and collapses the trust radius to ~1e-30. }
  h__ := Infinity;
  for i__ := 0 to n - 1 do
    if Abs(step_vec[i__]) < h__ then
      h__ := Abs(step_vec[i__]);
  if NLOPT_Is_Inf(h__) then
    h__ := 1.0;

  gr.Nl := 0;
  gr.Nf := 1;
  gr.Fx := opt.Eval(@x[0], nil);
  q.FBest := gr.Fx;
  prev_fbest := gr.Fx;
  for i__ := 0 to n - 1 do
    begin
      q.XBest[i__] := x[i__];
      prev_xbest[i__] := x[i__];
    end;
  q.QF1 := gr.Fx;
  dbg := opt.Get_Param('praxis_debug', 0) > 0;

  if t0 > 0 then
    t_old := small + t0
  else
    begin
      t_old := 0;
      { NLopt takes the largest xtol_abs component. The pointer is nil when no
        per-dimension xtol_abs was ever set, so the nil case means "all zero". }
      if Assigned(opt.Xtol_Abs_Ptr) then
        for i__ := 0 to n - 1 do
          if opt.Xtol_Abs_Ptr[i__] > t_old then
            t_old := opt.Xtol_Abs_Ptr[i__];
      t_old := t_old + small;
    end;
  t2_old := t_old;
  gr.Dmin := small;
  if h__ < t_old * 100 then
    h__ := t_old * 100;
  gr.Ldt := h__;

  { The first set of search directions is the identity matrix. }
  for i__ := 1 to n do
    for j := 1 to n do
      Set_Elm(@q.V[0], n, i__, j, 0.0);
  for i__ := 1 to n do
    Set_Elm(@q.V[0], n, i__, i__, 1.0);
  d__[0] := 0;
  q.QD0 := 0;
  for i__ := 0 to n - 1 do
    begin
      q.Q0[i__] := x[i__];
      q.Q1[i__] := x[i__];
    end;

  { -------- main loop -------- }
  ret := NLOPT_SUCCESS;
  done_ := False;
  iter := 0;
  while True do
    begin
      Inc(iter);
      sf := d__[0];
      d__[0] := 0;
      s := 0;
      if dbg then
        WriteLn(Format('  it=%d ldt=%.6g kt=%d fx=%.9g', [iter, gr.Ldt, kt, gr.Fx]));

      { Minimise along the first direction V(*,1). }
      value := gr.Fx;
      ret := Min_(n, 1, 2, d__[0], s, value, False, x, t_old, machep, h__, gr, q);
      if ret <> NLOPT_SUCCESS then
        Break;
      if s <= 0 then
        for i__ := 1 to n do
          q.V[(1 - 1) * n + (i__ - 1)] := -q.V[(1 - 1) * n + (i__ - 1)];
      if dbg then
        WriteLn(Format('  dir1 s=%.6g fx=%.9g d0=%.6g ldt=%.6g',
          [s, gr.Fx, d__[0], gr.Ldt]));

      if not ((sf > d__[0] * 0.9) and (sf * 0.9 < d__[0])) then
        for i__ := 2 to n do
          d__[i__ - 1] := 0;

      { -------- inner loop -------- }
      for k := 2 to n do
        begin
          for i__ := 1 to n do
            y[i__ - 1] := x[i__ - 1];
          sf := gr.Fx;
          if kt > 0 then
            illc := True;

          repeat
            kl := k;
            df := 0;

            { A random step to avoid resolution valleys. }
            if illc then
              begin
                for i__ := 1 to n do
                  begin
                    s := (gr.Ldt * 0.1 + t2_old * Pow_II(10, kt))
                      * NLOPT_URand(-0.5, 0.5);
                    z__[i__ - 1] := s;
                    for j := 1 to n do
                      x[j - 1] := x[j - 1] + s * q.V[(i__ - 1) * n + (j - 1)];
                  end;
                gr.Fx := opt.Eval(@x[0], nil);
                Inc(gr.Nf);
              end;

            { Minimise along the non-conjugate directions V(*,k..n). }
            for k2 := k to n do
              begin
                sl := gr.Fx;
                s := 0;
                value := gr.Fx;
                ret := Min_(n, k2, 2, d__[k2 - 1], s, value, False, x, t_old,
                  machep, h__, gr, q);
                if ret <> NLOPT_SUCCESS then
                  Break;
                if illc then
                  s := d__[k2 - 1] * Sqr(s + z__[k2 - 1])
                else
                  s := sl - gr.Fx;
                { C keeps the later direction on a tie: it only skips the
                  update when df is strictly greater. }
                if not (df > s) then
                  begin
                    df := s;
                    kl := k2;
                  end;
              end;
            if ret <> NLOPT_SUCCESS then
              Break;

            if (not illc) and (df < Abs(machep * 100 * gr.Fx)) then
              begin
                { Not much improvement on the first try: take a random step
                  and retry the same k. }
                illc := True;
                Continue;
              end;

            { Minimise along the conjugate directions V(*,1..k-1). }
            km1 := k - 1;
            for k2 := 1 to km1 do
              begin
                s := 0;
                value := gr.Fx;
                ret := Min_(n, k2, 2, d__[k2 - 1], s, value, False, x, t_old,
                  machep, h__, gr, q);
                if ret <> NLOPT_SUCCESS then
                  Break;
              end;
            if ret <> NLOPT_SUCCESS then
              Break;

            f1 := gr.Fx;
            gr.Fx := sf;
            lds := 0;
            for i__ := 1 to n do
              begin
                sl := x[i__ - 1];
                x[i__ - 1] := y[i__ - 1];
                sl := sl - y[i__ - 1];
                y[i__ - 1] := sl;
                lds := lds + Sqr(sl);
              end;
            lds := Sqrt(lds);
            if lds > small then
              begin
                { Discard direction V(*,kl). }
                klmk := kl - k;
                if klmk >= 1 then
                  for ii := 1 to klmk do
                    begin
                      i__ := kl - ii;
                      for j := 1 to n do
                        Set_Elm(@q.V[0], n, j, i__ + 1, Elm(@q.V[0], n, j, i__));
                      d__[i__ - 1] := d__[i__ - 2];
                    end;
                d__[k - 1] := 0;
                for i__ := 1 to n do
                  q.V[(k - 1) * n + (i__ - 1)] := y[i__ - 1] / lds;

                { Minimise along the new conjugate direction V(*,k). }
                value := f1;
                ret := Min_(n, k, 4, d__[k - 1], lds, value, True, x, t_old,
                  machep, h__, gr, q);
                if ret <> NLOPT_SUCCESS then
                  Break;
                if lds <= 0 then
                  begin
                    lds := -lds;
                    for i__ := 1 to n do
                      q.V[(k - 1) * n + (i__ - 1)] := -q.V[(k - 1) * n + (i__ - 1)];
                  end;
              end;
            Break;   { this k is done }
          until False;
          if ret <> NLOPT_SUCCESS then
            Break;

          gr.Ldt := ldfac * gr.Ldt;
          if gr.Ldt < lds then
            gr.Ldt := lds;
          t2_old := 0;
          for i__ := 1 to n do
            t2_old := t2_old + Sqr(x[i__ - 1]);
          t2_old := m2 * Sqrt(t2_old) + t_old;

          { Does the length of the step since the start of the inner loop
            exceed half the tolerance? }
          if (gr.Ldt > t2_old * 0.5)
            and (not opt.Stop_F(q.FBest, prev_fbest))
            and (not opt.Stop_X(@q.XBest[0], @prev_xbest[0])) then
            kt := -1;
          Inc(kt);
          if kt > PRAXIS_KTM then
            begin
              if opt.Stop_F(q.FBest, prev_fbest) then
                ret := NLOPT_FTOL_REACHED
              else if opt.Stop_X(@q.XBest[0], @prev_xbest[0]) then
                ret := NLOPT_XTOL_REACHED;
              { The C code does "goto done" here, which leaves the whole
                routine; a plain Break would only leave the k loop and the
                outer loop would keep running. }
              done_ := True;
              Break;
            end;
          if dbg then
            WriteLn(Format('  k=%d kt=%d fbest=%.9g lds=%.3g ldt=%.3g t2=%.3g d2=%.3g d1=%.3g',
              [k, kt, q.FBest, lds, gr.Ldt, t2_old, d__[k - 1], d__[0]]));
          prev_fbest := q.FBest;
          for i__ := 0 to n - 1 do
            prev_xbest[i__] := q.XBest[i__];
        end;
      if done_ or (ret <> NLOPT_SUCCESS) then
        Break;

      { Try quadratic extrapolation in case we are in a curved valley. }
      Quad_(n, x, t_old, machep, h__, gr, q);
      dn := 0;
      for i__ := 1 to n do
        begin
          d__[i__ - 1] := 1.0 / Sqrt(d__[i__ - 1]);
          if dn < d__[i__ - 1] then
            dn := d__[i__ - 1];
        end;
      for j := 1 to n do
        begin
          s := d__[j - 1] / dn;
          for i__ := 1 to n do
            Set_Elm(@q.V[0], n, i__, j, s * Elm(@q.V[0], n, i__, j));
        end;

      { Scale the axes to try to reduce the condition number (disabled with
        scbd = 1, kept for completeness). }
      if scbd then
        begin
          s := vlarge;
          for i__ := 1 to n do
            begin
              sl := 0;
              for j := 1 to n do
                sl := sl + Sqr(Elm(@q.V[0], n, i__, j));
              z__[i__ - 1] := Sqrt(sl);
              if z__[i__ - 1] < m4 then
                z__[i__ - 1] := m4;
              if s > z__[i__ - 1] then
                s := z__[i__ - 1];
            end;
          for i__ := 1 to n do
            begin
              sl := s / z__[i__ - 1];
              z__[i__ - 1] := 1.0 / sl;
              if z__[i__ - 1] > PRAXIS_SCBD then
                begin
                  sl := 1.0 / PRAXIS_SCBD;
                  z__[i__ - 1] := PRAXIS_SCBD;
                end;
              for j := 1 to n do
                Set_Elm(@q.V[0], n, i__, j, sl * Elm(@q.V[0], n, i__, j));
            end;
        end;

      { Calculate a new set of orthogonal directions before repeating the main
        loop. First transpose V for minfit. }
      for i__ := 2 to n do
        for j := 1 to (i__ - 1) do
          begin
            s := Elm(@q.V[0], n, i__, j);
            Set_Elm(@q.V[0], n, i__, j, Elm(@q.V[0], n, j, i__));
            Set_Elm(@q.V[0], n, j, i__, s);
          end;

      MinFit(n, n, machep, vsmall, @q.V[0], @d__[0], @e_minfit[0]);


      { Unscale the axes. }
      if scbd then
        begin
          for i__ := 1 to n do
            begin
              s := z__[i__ - 1];
              for j := 1 to n do
                Set_Elm(@q.V[0], n, i__, j, s * Elm(@q.V[0], n, i__, j));
            end;
          for i__ := 1 to n do
            begin
              s := 0;
              for j := 1 to n do
                s := s + Sqr(Elm(@q.V[0], n, j, i__));
              s := Sqrt(s);
              d__[i__ - 1] := s * d__[i__ - 1];
              s := 1.0 / s;
              for j := 1 to n do
                Set_Elm(@q.V[0], n, j, i__, s * Elm(@q.V[0], n, j, i__));
            end;
        end;

      for i__ := 1 to n do
        begin
          dni := dn * d__[i__ - 1];
          if dni > large then
            d__[i__ - 1] := vsmall
          else if dni < small then
            d__[i__ - 1] := vlarge
          else
            d__[i__ - 1] := 1.0 / Sqr(dni);
        end;

      { Sort the eigenvalues and eigenvectors. }
      Sort_(n, n, @d__[0], @q.V[0]);
      gr.Dmin := d__[n - 1];
      if gr.Dmin < small then
        gr.Dmin := small;
      illc := m2 * d__[0] > gr.Dmin;
    end;

  Finish;
  Result := ret;
end;

initialization
  Register_NLOPT_Algorithm(nlopt_LN_PRAXIS, @NLOpt_PRAXIS_Minimize);

end.
