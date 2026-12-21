{ ****************************************************************************** }
{ * NLopt LD_SLSQP                                                             * }
{ *                                                                            * }
{ * Port of src/algs/slsqp/slsqp.c: Dieter Kraft's Sequential Least Squares    * }
{ * Programming. The unit is a faithful translation of the Fortran code that   * }
{ * NLopt carries (f2c output, hand cleaned), including its dense linear       * }
{ * algebra core: h12_ (Householder), nnls_ (non-negative LS), ldp_ (LDP),     * }
{ * lsi_ (LS with inequalities), hfti_ (rank-deficient LS), lsei_ (LS with     * }
{ * equalities and inequalities), lsq_ (the QP subproblem) and ldl_ (rank-one  * }
{ * update of an LDL' factorisation).                                          * }
{ *                                                                            * }
{ * Translation notes                                                          * }
{ *   The C code keeps two indexing conventions, exactly as the f2c output did: * }
{ * argument vectors were shifted with "--v" and are therefore 1-based, while  * }
{ * matrices were shifted with "m -= 1 + dim1" and are therefore 0-based. This * }
{ * port keeps both conventions literally: 1-based arrays are allocated with a * }
{ * spare element at index 0, so every subscript in the C source appears here  * }
{ * unchanged. That is deliberate - re-indexing by hand is where a translation * }
{ * of this size goes wrong.                                                    * }
{ *   Kraft's linmin_ is not ported: NLopt wraps it in "#if 0" because the     * }
{ * exact line search needs Fortran SAVE semantics and ignores the gradients    * }
{ * that are available. NLopt 2.8.0 fails with mode = 9 when an exact line     * }
{ * search is requested, and this port reproduces that behaviour instead of    * }
{ * inventing a line search the reference implementation does not have.        * }
{ *   Reverse communication is preserved: slsqpb_ hands control back through   * }
{ * `mode` and every piece of state it carries between calls lives in a        * }
{ * Tslsqp_State record, so the driver below can restart it exactly like the C  * }
{ * loop in nlopt_slsqp does.                                                   * }
{ ****************************************************************************** }
unit Z.Learn.NLOPT.SLSQP;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{$POINTERMATH ON}

interface

uses
  SysUtils, Math, Classes,
  Z.Core,
  Z.Learn.Type_LIB,
  Z.Learn.NLOPT.Types,
  Z.Learn.NLOPT;

implementation

const
  { f2c named these c__0, c__1, c__2; they are plain integers in this port. }
  c0 = 0;
  c1 = 1;
  c2 = 2;

type
  { Integer work array (jw), 1-based like its C counterpart. }
  TIntVec = array of Integer;

{ ------------------------------------------------------------------------- }
{ BLAS level 1, with explicit base index and stride                          }
{ ------------------------------------------------------------------------- }

{ Copy n elements of `src` starting at src_base with stride s_inc into `dst`
  starting at d_base with stride d_inc. A stride of zero broadcasts the first
  element, which the Fortran code uses to set a whole vector to one value. }
procedure DCopy(const n: Integer; const src: TLVec; const s_base, s_inc: Integer;
  var dst: TLVec; const d_base, d_inc: Integer);
var
  i: Integer;
  v: Double;
begin
  if n <= 0 then
    Exit;
  if (s_inc = 1) and (d_inc = 1) then
    begin
      for i := 0 to n - 1 do
        dst[d_base + i] := src[s_base + i];
      Exit;
    end;
  if (s_inc = 0) and (d_inc = 1) then
    begin
      v := src[s_base];
      for i := 0 to n - 1 do
        dst[d_base + i] := v;
    end
  else
    for i := 0 to n - 1 do
      dst[d_base + i * d_inc] := src[s_base + i * s_inc];
end;

{ dst += da * src }
procedure DAxpy(const n: Integer; const da: Double;
  const src: TLVec; const s_base, s_inc: Integer;
  var dst: TLVec; const d_base, d_inc: Integer);
var
  i: Integer;
begin
  if (n <= 0) or (da = 0) then
    Exit;
  if (s_inc = 1) and (d_inc = 1) then
    begin
      for i := 0 to n - 1 do
        dst[d_base + i] := dst[d_base + i] + da * src[s_base + i];
      Exit;
    end;
  for i := 0 to n - 1 do
    dst[d_base + i * d_inc] := dst[d_base + i * d_inc] + da * src[s_base + i * s_inc];
end;

function DDot(const n: Integer;
  const src: TLVec; const s_base, s_inc: Integer;
  const dst: TLVec; const d_base, d_inc: Integer): Double;
var
  i: Integer;
begin
  Result := 0;
  if n <= 0 then
    Exit;
  { Accumulated in index order, like the C loop, so the summation order - and
    therefore the rounding - is identical to nlopt.dll. }
  for i := 0 to n - 1 do
    Result := Result + src[s_base + i * s_inc] * dst[d_base + i * d_inc];
end;

{ L2 norm, scaled the way dnrm2___ does it to avoid overflow. }
function DNrm2(const n: Integer; const v: TLVec; const base, inc: Integer): Double;
var
  i: Integer;
  xmax, scale, sum, xabs, xs: Double;
begin
  xmax := 0;
  for i := 0 to n - 1 do
    begin
      xabs := Abs(v[base + inc * i]);
      if xmax < xabs then
        xmax := xabs;
    end;
  if xmax = 0 then
    Exit(0);
  scale := 1.0 / xmax;
  sum := 0;
  for i := 0 to n - 1 do
    begin
      xs := scale * v[base + inc * i];
      sum := sum + xs * xs;
    end;
  Result := xmax * Sqrt(sum);
end;

procedure DScal(const n: Integer; const da: Double;
  var v: TLVec; const base, inc: Integer);
var
  i: Integer;
begin
  for i := 0 to n - 1 do
    v[base + i * inc] := v[base + i * inc] * da;
end;

{ Apply a Givens rotation to the pair (dx, dy). }
procedure DSrot(const n: Integer;
  var dx: TLVec; const x_base, x_inc: Integer;
  var dy: TLVec; const y_base, y_inc: Integer;
  const c, s: Double);
var
  i: Integer;
  x, y: Double;
begin
  for i := 0 to n - 1 do
    begin
      x := dx[x_base + x_inc * i];
      y := dy[y_base + y_inc * i];
      dx[x_base + x_inc * i] := c * x + s * y;
      dy[y_base + y_inc * i] := c * y - s * x;
    end;
end;

{ Construct the Givens rotation that zeroes b against a. Both arguments are
  scalars the C code passes by pointer, so they are var parameters here. }
procedure DSrotg(var da, db, c, s: Double);
var
  absa, absb, roe, scale, iscale, r, tmpa, tmpb: Double;
begin
  absa := Abs(da);
  absb := Abs(db);
  if absa > absb then
    begin
      roe := da;
      scale := absa;
    end
  else
    begin
      roe := db;
      scale := absb;
    end;

  if scale <> 0 then
    begin
      iscale := 1 / scale;
      tmpa := da * iscale;
      tmpb := db * iscale;
      if roe < 0 then
        r := -scale * Sqrt(tmpa * tmpa + tmpb * tmpb)
      else
        r := scale * Sqrt(tmpa * tmpa + tmpb * tmpb);
      c := da / r;
      s := db / r;
      da := r;
      if (c <> 0) and (Abs(c) <= s) then
        db := 1 / c
      else
        db := s;
    end
  else
    begin
      c := 1;
      s := 0;
      da := 0;
      db := 0;
    end;
end;

{ ------------------------------------------------------------------------- }
{ h12_: construct or apply a Householder transformation (Lawson & Hanson)     }
{ ------------------------------------------------------------------------- }
{ The u array is passed as an offset plus a stride: the C code hands over
  `&a[j*a_dim1 + 1]` with iue = 1, which this port reproduces as u_base = the
  0-based offset and u_inc = iue. The vectors of `c` are strided by icv and
  their elements by ice. }
procedure H12(const mode, lpivot, l1, m: Integer;
  var u: TLVec; const u_base, u_inc: Integer;
  var up: Double;
  var c: TLVec; const c_base, ice, icv, ncv: Integer);
var
  cl, clinv, sm, b: Double;
  i, j, i2, i3, i4, incr: Integer;
  { Index of element i (1-based) of the u array. }
  uidx, cidx: Integer;
begin
  if (0 >= lpivot) or (lpivot >= l1) or (l1 > m) then
    Exit;

  cl := Abs(u[u_base + (lpivot - 1) * u_inc]);
  if mode <> 2 then
    begin
      { Construct the transformation. }
      for j := l1 to m do
        begin
          sm := Abs(u[u_base + (j - 1) * u_inc]);
          if sm > cl then
            cl := sm;
        end;
      if cl <= 0 then
        Exit;
      clinv := 1 / cl;
      sm := (u[u_base + (lpivot - 1) * u_inc] * clinv) *
        (u[u_base + (lpivot - 1) * u_inc] * clinv);
      for j := l1 to m do
        begin
          uidx := u_base + (j - 1) * u_inc;
          sm := sm + (u[uidx] * clinv) * (u[uidx] * clinv);
        end;
      cl := cl * Sqrt(sm);
      if u[u_base + (lpivot - 1) * u_inc] > 0 then
        cl := -cl;
      up := u[u_base + (lpivot - 1) * u_inc] - cl;
      u[u_base + (lpivot - 1) * u_inc] := cl;
    end
  else
    begin
      { Apply the transformation: mode = 2 reuses what mode = 1 built. }
      if cl <= 0 then
        Exit;
    end;

  if ncv <= 0 then
    Exit;
  b := up * u[u_base + (lpivot - 1) * u_inc];
  if b >= 0 then
    Exit;
  b := 1 / b;

  i2 := c_base + (lpivot - 1) * ice;
  incr := ice * (l1 - lpivot);
  for j := 1 to ncv do
    begin
      cidx := i2 + (j - 1) * icv;
      i3 := cidx + incr;
      i4 := i3;
      sm := c[cidx] * up;
      for i := l1 to m do
        begin
          sm := sm + c[i3] * u[u_base + (i - 1) * u_inc];
          i3 := i3 + ice;
        end;
      if sm = 0 then
        Continue;
      sm := sm * b;
      c[cidx] := c[cidx] + sm * up;
      for i := l1 to m do
        begin
          c[i4] := c[i4] + sm * u[u_base + (i - 1) * u_inc];
          i4 := i4 + ice;
        end;
    end;
end;

{ ------------------------------------------------------------------------- }
{ nnls_: non-negative least squares (Lawson & Hanson, chapter 23)            }
{ ------------------------------------------------------------------------- }
{ Solves A*X = B subject to X >= 0. A is mda by n and is overwritten by Q*A;
  B is overwritten by Q*B; W returns the dual solution, Z and INDX are work
  arrays, RNORM the residual norm, MODE the success flag (1 ok, 2 bad
  dimensions, 3 iteration limit). Every vector argument is 1-based in the C
  source, so the base parameters below are the index of element one. }
procedure NNLS(var a: TLVec; const a_base, mda, m, n: Integer;
  var b: TLVec; const b_base: Integer;
  var x: TLVec; const x_base: Integer;
  var rnorm: Double;
  var wq: TLVec; const w_base: Integer;
  var zq: TLVec; const z_base: Integer;
  var indx: TIntVec; const i_base: Integer;
  var mode: Integer);
label
  110, 130, 150, 160, 180, 220, 250, 280, 290;
var
  cc, s, t, up, wmax, alpha, asave, unorm, d1, factor: Double;
  i, j, k, l, ii, jj, ip, iz, jz, iz1, iz2, npp1, iter, itmax, izmax, nsetp: Integer;
begin
  factor := 0.01;
  mode := 2;
{$IFDEF SLSQP_TRACE}
  WriteLn('      nnls enter: a_base=', a_base, ' b_base=', b_base, ' x_base=',
    x_base, ' w_base=', w_base, ' z_base=', z_base, ' i_base=', i_base);
  WriteLn('      nnls enter b = ', b[b_base]:0:6, ' ', b[b_base + 1]:0:6, ' ',
    b[b_base + 2]:0:6, ' ', b[b_base + 3]:0:6);
{$ENDIF}
  if (m <= 0) or (n <= 0) then
    goto 290;
  mode := 1;
  iter := 0;
  itmax := n * 3;

  { STEP ONE (INITIALIZE) }
  for i := 1 to n do
    indx[i_base + i - 1] := i;
  iz1 := 1;
  iz2 := n;
  nsetp := 0;
  npp1 := 1;
  x[x_base] := 0;
  DCopy(n, x, x_base, 0, x, x_base, 1);

  { STEP TWO (COMPUTE DUAL VARIABLES) - ENTRY LOOP A }
  110:
  if (iz1 > iz2) or (nsetp >= m) then
    goto 280;
  for iz := iz1 to iz2 do
    begin
      j := indx[i_base + iz - 1];
      wq[w_base + j - 1] := DDot(m - nsetp,
        a, a_base + (npp1 - 1) + (j - 1) * mda, 1,
        b, b_base + npp1 - 1, 1);
    end;

  { STEP THREE (TEST DUAL VARIABLES) }
  130:
  wmax := 0;
  for iz := iz1 to iz2 do
    begin
      j := indx[i_base + iz - 1];
      if wq[w_base + j - 1] > wmax then
        begin
          wmax := wq[w_base + j - 1];
          izmax := iz;
        end;
    end;
  { EXIT LOOP A }
  if wmax <= 0 then
    goto 280;
  iz := izmax;
  j := indx[i_base + iz - 1];

  { STEP FOUR (TEST INDX J FOR LINEAR DEPENDENCY) }
  asave := a[a_base + (npp1 - 1) + (j - 1) * mda];
  up := 0;
  H12(c1, npp1, npp1 + 1, m, a, a_base + (j - 1) * mda, c1, up,
    zq, z_base, c1, c1, c0);
  unorm := DNrm2(nsetp, a, a_base + (j - 1) * mda, 1);
  t := factor * Abs(a[a_base + (npp1 - 1) + (j - 1) * mda]);
  d1 := unorm + t;
  if d1 - unorm > 0 then
    begin
      DCopy(m, b, b_base, 1, zq, z_base, 1);
      H12(c2, npp1, npp1 + 1, m, a, a_base + (j - 1) * mda, c1, up,
        zq, z_base, c1, c1, c1);
      if zq[z_base + npp1 - 1] / a[a_base + (npp1 - 1) + (j - 1) * mda] > 0 then
        goto 160;
    end;
  150:
  a[a_base + (npp1 - 1) + (j - 1) * mda] := asave;
  wq[w_base + j - 1] := 0;
  goto 130;

  { STEP FIVE (ADD COLUMN) }
  160:
  DCopy(m, zq, z_base, 1, b, b_base, 1);
  indx[i_base + iz - 1] := indx[i_base + iz1 - 1];
  indx[i_base + iz1 - 1] := j;
  Inc(iz1);
  nsetp := npp1;
  Inc(npp1);
  for jz := iz1 to iz2 do
    begin
      jj := indx[i_base + jz - 1];
      H12(c2, nsetp, npp1, m, a, a_base + (j - 1) * mda, c1, up,
        a, a_base + (jj - 1) * mda, c1, mda, c1);
    end;
  k := Min(npp1, mda);
  wq[w_base + j - 1] := 0;
  DCopy(m - nsetp, wq, w_base + j - 1, 0, a, a_base + (k - 1) + (j - 1) * mda, 1);

  { STEP SIX (SOLVE LEAST SQUARES SUB-PROBLEM) - ENTRY LOOP B }
  180:
  for ip := nsetp downto 1 do
    begin
      if ip <> nsetp then
        begin
          { In the C source this is -z__[ip + 1], i.e. element ip + 1 of a
            1-based array, which is the same slot as ip in this port. }
          d1 := -zq[z_base + ip];
          DAxpy(ip, d1, a, a_base + (jj - 1) * mda, 1, zq, z_base, 1);
        end;
      jj := indx[i_base + ip - 1];
      zq[z_base + ip - 1] := zq[z_base + ip - 1] / a[a_base + (ip - 1) + (jj - 1) * mda];
    end;
  Inc(iter);
  if iter > itmax then
    begin
      { STEP SEVEN TO TEN exceeded: iteration count limit. }
      mode := 3;
      goto 280;
    end;

  { STEP SEVEN TO TEN (STEP LENGTH ALGORITHM) }
  220:
  alpha := 1;
  jj := 0;
  for ip := 1 to nsetp do
    begin
      if zq[z_base + ip - 1] > 0 then
        Continue;
      l := indx[i_base + ip - 1];
      t := -x[x_base + l - 1] / (zq[z_base + ip - 1] - x[x_base + l - 1]);
      if alpha < t then
        Continue;
      alpha := t;
      jj := ip;
    end;
  for ip := 1 to nsetp do
    begin
      l := indx[i_base + ip - 1];
      x[x_base + l - 1] := (1 - alpha) * x[x_base + l - 1] + alpha * zq[z_base + ip - 1];
    end;
  { EXIT LOOP B }
  if jj = 0 then
    goto 110;

  { STEP ELEVEN (DELETE COLUMN) }
  i := indx[i_base + jj - 1];
  250:
  x[x_base + i - 1] := 0;
  Inc(jj);
  for j := jj to nsetp do
    begin
      ii := indx[i_base + j - 1];
      indx[i_base + j - 2] := ii;
      DSrotg(a[a_base + (j - 2) + (ii - 1) * mda],
        a[a_base + (j - 1) + (ii - 1) * mda], cc, s);
      t := a[a_base + (j - 2) + (ii - 1) * mda];
      { Rows j-1 and j of A, rotated across all n columns: the C source passes
        A(j-1,1) and A(j,1) with a stride of mda. }
      DSrot(n, a, a_base + (j - 2), mda, a, a_base + (j - 1), mda, cc, s);
      a[a_base + (j - 2) + (ii - 1) * mda] := t;
      a[a_base + (j - 1) + (ii - 1) * mda] := 0;
      DSrot(1, b, b_base + j - 2, 1, b, b_base + j - 1, 1, cc, s);
    end;
  npp1 := nsetp;
  Dec(nsetp);
  Dec(iz1);
  indx[i_base + iz1 - 1] := i;
  if nsetp <= 0 then
    begin
      mode := 3;
      goto 280;
    end;
  for jj := 1 to nsetp do
    begin
      i := indx[i_base + jj - 1];
      if x[x_base + i - 1] <= 0 then
        goto 250;
    end;
  DCopy(m, b, b_base, 1, zq, z_base, 1);
  goto 180;

  { STEP TWELVE (SOLUTION) }
  280:
  k := Min(npp1, m);
  rnorm := DNrm2(m - nsetp, b, b_base + (k - 1), 1);
{$IFDEF SLSQP_TRACE}
  WriteLn('      nnls 280: m=', m, ' n=', n, ' nsetp=', nsetp, ' npp1=', npp1,
    ' k=', k, ' rnorm=', rnorm:0:12);
  WriteLn('      nnls reads b[', b_base + k - 1, '] .. b[',
    b_base + k - 1 + (m - nsetp) - 1, '] = ', b[b_base + k - 1]:0:6, ' ',
    b[b_base + k]:0:6, ' ', b[b_base + k + 1]:0:6, ' ',
    b[b_base + k + 2]:0:6);
{$ENDIF}
  if npp1 > m then
    begin
      wq[w_base] := 0;
      DCopy(n, wq, w_base, 0, wq, w_base, 1);
    end;
  290:
end;

{ ------------------------------------------------------------------------- }
{ ldp_: minimise 1/2 x'x subject to G*x >= h                                 }
{ ------------------------------------------------------------------------- }
{ The dual problem is solved with nnls_ on the augmented matrix that holds G
  and h. W returns the Lagrange multipliers of the primal problem. }
procedure LDP(var g: TLVec; const g_base, mg, m, n: Integer;
  var h__: TLVec; const h_base: Integer;
  var x: TLVec; const x_base: Integer;
  var xnorm: Double;
  var wq: TLVec; const w_base: Integer;
  var indx: TIntVec; const i_base: Integer;
  var mode: Integer);
label
  50;
var
  one: Double;
  i, j, n1, if__, iw, iy, iz, iwdual: Integer;
  fac, rnorm: Double;
begin
  one := 1;
  mode := 2;
  if n <= 0 then
    goto 50;
  { STATE DUAL PROBLEM }
  mode := 1;
  x[x_base] := 0;
  DCopy(n, x, x_base, 0, x, x_base, 1);
  xnorm := 0;
  if m = 0 then
    goto 50;
  iw := 0;
  for j := 1 to m do
    begin
      for i := 1 to n do
        begin
          Inc(iw);
          wq[w_base + iw - 1] := g[g_base + (j - 1) + (i - 1) * mg];
        end;
      Inc(iw);
      wq[w_base + iw - 1] := h__[h_base + j - 1];
    end;
  if__ := iw + 1;
  for i := 1 to n do
    begin
      Inc(iw);
      wq[w_base + iw - 1] := 0;
    end;
  wq[w_base + iw] := one;
  n1 := n + 1;
  iz := iw + 2;
  iy := iz + n1;
  iwdual := iy + m;

  { SOLVE DUAL PROBLEM }
  rnorm := 0;
{$IFDEF SLSQP_TRACE}
  Write('    ldp m=', m, ' n=', n, ' n1=', n1, ' if__=', if__, ' b=(');
  for i := 0 to n1 - 1 do
    begin
      if i > 0 then
        Write(',');
      Write(wq[w_base + if__ - 1 + i]:0:6);
    end;
  WriteLn(')');
  Write('    ldp A=');
  for j := 1 to m do
    begin
      Write('(');
      for i := 1 to n do
        Write(g[g_base + (j - 1) + (i - 1) * mg]:0:6, ' ');
      Write(h__[h_base + j - 1]:0:6);
      Write(')');
    end;
  WriteLn;
{$ENDIF}
  NNLS(wq, w_base, n1, n1, m,
    wq, w_base + if__ - 1,
    wq, w_base + iy - 1, rnorm,
    wq, w_base + iwdual - 1,
    wq, w_base + iz - 1, indx, i_base, mode);
{$IFDEF SLSQP_TRACE}
  WriteLn('    ldp nnls mode=', mode, ' rnorm=', rnorm:0:12);
{$ENDIF}
  if mode <> 1 then
    goto 50;
  mode := 4;
  if rnorm <= 0 then
    goto 50;

  { COMPUTE SOLUTION OF PRIMAL PROBLEM }
  fac := one - DDot(m, h__, h_base, 1, wq, w_base + iy - 1, 1);
  if (one + fac) - one <= 0 then
    goto 50;
  mode := 1;
  fac := one / fac;
  for j := 1 to n do
    x[x_base + j - 1] := fac * DDot(m, g, g_base + (j - 1) * mg, 1,
      wq, w_base + iy - 1, 1);
  xnorm := DNrm2(n, x, x_base, 1);

  { COMPUTE LAGRANGE MULTIPLIERS FOR PRIMAL PROBLEM }
  wq[w_base] := 0;
  DCopy(m, wq, w_base, 0, wq, w_base, 1);
  DAxpy(m, fac, wq, w_base + iy - 1, 1, wq, w_base, 1);
  50:
end;

{ ------------------------------------------------------------------------- }
{ lsi_: inequality constrained linear least squares                          }
{ ------------------------------------------------------------------------- }
{ Minimises ||E*x - f|| subject to G*x >= h by reducing the inequalities to a
  least distance problem (ldp_) after QR-factorising E. }
procedure LSI(var e: TLVec; const e_base, le: Integer;
  var f: TLVec; const f_base: Integer;
  var g: TLVec; const g_base, lg: Integer;
  var h__: TLVec; const h_base: Integer;
  const me, mg, n: Integer;
  var x: TLVec; const x_base: Integer;
  var xnorm: Double;
  var wq: TLVec; const w_base: Integer;
  var jw: TIntVec; const j_base: Integer;
  var mode: Integer);
label
  50;
var
  epmach, one, t: Double;
  i, j: Integer;
begin
  epmach := 2.22e-16;
  one := 1;

  { QR-FACTORS OF E AND APPLICATION TO F }
  t := 0;
  for i := 1 to n do
    begin
      j := Min(i + 1, n);
      H12(c1, i, i + 1, me, e, e_base + (i - 1) * le, c1, t,
        e, e_base + (j - 1) * le, c1, le, n - i);
      H12(c2, i, i + 1, me, e, e_base + (i - 1) * le, c1, t,
        f, f_base, c1, c1, c1);
    end;

  { TRANSFORM G AND H TO GET LEAST DISTANCE PROBLEM }
  mode := 5;
  for i := 1 to mg do
    begin
      for j := 1 to n do
        begin
          if Abs(e[e_base + (j - 1) + (j - 1) * le]) < epmach then
            goto 50;
          g[g_base + (i - 1) + (j - 1) * lg] := (g[g_base + (i - 1) + (j - 1) * lg] -
            DDot(j - 1, g, g_base + (i - 1), lg, e, e_base + (j - 1) * le, 1)) /
            e[e_base + (j - 1) + (j - 1) * le];
        end;
      h__[h_base + i - 1] := h__[h_base + i - 1] -
        DDot(n, g, g_base + (i - 1), lg, f, f_base, 1);
    end;

  { SOLVE LEAST DISTANCE PROBLEM }
  LDP(g, g_base, lg, mg, n, h__, h_base, x, x_base, xnorm, wq, w_base, jw, j_base, mode);
  if mode <> 1 then
    goto 50;

  { SOLUTION OF ORIGINAL PROBLEM }
  DAxpy(n, one, f, f_base, 1, x, x_base, 1);
  for i := n downto 1 do
    begin
      j := Min(i + 1, n);
      x[x_base + i - 1] := (x[x_base + i - 1] -
        DDot(n - i, e, e_base + (i - 1) + (j - 1) * le, le, x, x_base + j - 1, 1)) /
        e[e_base + (i - 1) + (i - 1) * le];
    end;
  j := Min(n + 1, me);
  t := DNrm2(me - n, f, f_base + (j - 1), 1);
  xnorm := Sqrt(xnorm * xnorm + t * t);
  50:
end;

{ ------------------------------------------------------------------------- }
{ hfti_: Householder least squares with pseudorank determination             }
{ ------------------------------------------------------------------------- }
{ A is mda by m... precisely: the m-by-n matrix A, the m-by-nb matrix B, and
  work vectors H, G (length n) and the integer permutation IP (length n).
  TAU is the absolute tolerance that decides the pseudorank KRANK; RNORM
  receives the residual norms of the NB right hand sides. }
procedure HFTI(var a: TLVec; const a_base, mda, m, n: Integer;
  var b: TLVec; const b_base, mdb, nb: Integer;
  const tau: Double;
  var krank: Integer;
  var rnorm: TLVec; const r_base: Integer;
  var h__: TLVec; const h_base: Integer;
  var g: TLVec; const g_base: Integer;
  var ip: TIntVec; const i_base: Integer);
label
  20, 50, 70, 100, 110, 160, 180, 240, 250, 270;
var
  factor, d1, tmp, hmax: Double;
  i, j, k, l, jb, kp1, lmax, ldiag: Integer;
begin
  factor := 0.001;
  k := 0;
  hmax := 0;
  ldiag := Min(m, n);
  if ldiag <= 0 then
    goto 270;

  { COMPUTE LMAX }
  for j := 1 to ldiag do
    begin
      if j = 1 then
        goto 20;
      lmax := j;
      for l := j to n do
        begin
          d1 := a[a_base + (j - 1) + (l - 1) * mda];
          h__[h_base + l - 1] := h__[h_base + l - 1] - d1 * d1;
          if h__[h_base + l - 1] > h__[h_base + lmax - 1] then
            lmax := l;
        end;
      if (hmax + factor * h__[h_base + lmax - 1]) - hmax > 0 then
        goto 50;
      20:
      lmax := j;
      for l := j to n do
        begin
          h__[h_base + l - 1] := 0;
          for i := j to m do
            begin
              d1 := a[a_base + (i - 1) + (l - 1) * mda];
              h__[h_base + l - 1] := h__[h_base + l - 1] + d1 * d1;
            end;
          if h__[h_base + l - 1] > h__[h_base + lmax - 1] then
            lmax := l;
        end;
      hmax := h__[h_base + lmax - 1];

      { COLUMN INTERCHANGES IF NEEDED }
      50:
      ip[i_base + j - 1] := lmax;
      if ip[i_base + j - 1] = j then
        goto 70;
      for i := 1 to m do
        begin
          tmp := a[a_base + (i - 1) + (j - 1) * mda];
          a[a_base + (i - 1) + (j - 1) * mda] := a[a_base + (i - 1) + (lmax - 1) * mda];
          a[a_base + (i - 1) + (lmax - 1) * mda] := tmp;
        end;
      h__[h_base + lmax - 1] := h__[h_base + j - 1];

      { J-TH TRANSFORMATION AND APPLICATION TO A AND B }
      70:
      i := Min(j + 1, n);
      H12(c1, j, j + 1, m, a, a_base + (j - 1) * mda, c1, h__[h_base + j - 1],
        a, a_base + (i - 1) * mda, c1, mda, n - j);
      H12(c2, j, j + 1, m, a, a_base + (j - 1) * mda, c1, h__[h_base + j - 1],
        b, b_base, c1, mdb, nb);
    end;

  { DETERMINE PSEUDORANK }
  for j := 1 to ldiag do
    if Abs(a[a_base + (j - 1) + (j - 1) * mda]) <= tau then
      goto 100;
  k := ldiag;
  goto 110;
  100:
  k := j - 1;
  110:
  kp1 := k + 1;

  { NORM OF RESIDUALS }
  for jb := 1 to nb do
    rnorm[r_base + jb - 1] := DNrm2(m - k, b, b_base + (kp1 - 1) + (jb - 1) * mdb, 1);
  if k > 0 then
    goto 160;
  for jb := 1 to nb do
    for i := 1 to n do
      b[b_base + (i - 1) + (jb - 1) * mdb] := 0;
  goto 270;

  160:
  if k = n then
    goto 180;
  { HOUSEHOLDER DECOMPOSITION OF FIRST K ROWS }
  for i := k downto 1 do
    H12(c1, i, kp1, n, a, a_base + (i - 1), mda, g[g_base + i - 1],
      a, a_base, mda, c1, i - 1);

  180:
  for jb := 1 to nb do
    begin
      { SOLVE K*K TRIANGULAR SYSTEM }
      for i := k downto 1 do
        begin
          j := Min(i + 1, n);
          b[b_base + (i - 1) + (jb - 1) * mdb] := (b[b_base + (i - 1) + (jb - 1) * mdb] -
            DDot(k - i, a, a_base + (i - 1) + (j - 1) * mda, mda,
              b, b_base + (j - 1) + (jb - 1) * mdb, 1)) /
            a[a_base + (i - 1) + (i - 1) * mda];
        end;

      { COMPLETE SOLUTION VECTOR }
      if k = n then
        goto 240;
      for j := kp1 to n do
        b[b_base + (j - 1) + (jb - 1) * mdb] := 0;
      for i := 1 to k do
        H12(c2, i, kp1, n, a, a_base + (i - 1), mda, g[g_base + i - 1],
          b, b_base + (jb - 1) * mdb, c1, mdb, c1);

      { REORDER SOLUTION ACCORDING TO PREVIOUS COLUMN INTERCHANGES }
      240:
      for j := ldiag downto 1 do
        begin
          if ip[i_base + j - 1] = j then
            Continue;
          l := ip[i_base + j - 1];
          tmp := b[b_base + (l - 1) + (jb - 1) * mdb];
          b[b_base + (l - 1) + (jb - 1) * mdb] := b[b_base + (j - 1) + (jb - 1) * mdb];
          b[b_base + (j - 1) + (jb - 1) * mdb] := tmp;
        end;
    end;
  270:
  krank := k;
end;

{ ------------------------------------------------------------------------- }
{ lsei_: equality and inequality constrained linear least squares            }
{ ------------------------------------------------------------------------- }
{ Minimises ||E*x - f|| subject to C*x = d and G*x >= h. The equalities are
  triangularised first, then the remaining problem is handed to lsi_ or, when
  there are no inequalities, to hfti_. W doubles as the multiplier vector. }
procedure LSEI(var c__: TLVec; const c_base, lc: Integer;
  var d__: TLVec; const d_base: Integer;
  var e: TLVec; const e_base, le: Integer;
  var f: TLVec; const f_base: Integer;
  var g: TLVec; const g_base, lg: Integer;
  var h__: TLVec; const h_base: Integer;
  const mc, me, mg, n: Integer;
  var x: TLVec; const x_base: Integer;
  var xnrm: Double;
  var wq: TLVec; const w_base: Integer;
  var jw: TIntVec; const j_base: Integer;
  var mode: Integer);
label
  10, 25, 30, 40, 45, 50, 75;
var
  epmach, t, d1: Double;
  i, j, k, l, ie, if__, ig, iw, mc1, krank: Integer;
  rr: TLVec;
begin
  epmach := 2.22e-16;
  mode := 2;
  if mc > n then
    goto 75;
  l := n - mc;
  mc1 := mc + 1;
  iw := (l + 1) * (mg + 2) + (mg shl 1) + mc;
  ie := iw + mc + 1;
  if__ := ie + me * l;
  ig := if__ + me;

  { TRIANGULARIZE C AND APPLY FACTORS TO E AND G }
  for i := 1 to mc do
    begin
      j := Min(i + 1, lc);
      H12(c1, i, i + 1, n, c__, c_base + (i - 1), lc, wq[w_base + iw + i - 1],
        c__, c_base + (j - 1), lc, c1, mc - i);
      H12(c2, i, i + 1, n, c__, c_base + (i - 1), lc, wq[w_base + iw + i - 1],
        e, e_base, le, c1, me);
      H12(c2, i, i + 1, n, c__, c_base + (i - 1), lc, wq[w_base + iw + i - 1],
        g, g_base, lg, c1, mg);
    end;

  { SOLVE C*X=D AND MODIFY F }
  mode := 6;
  for i := 1 to mc do
    begin
      if Abs(c__[c_base + (i - 1) + (i - 1) * lc]) < epmach then
        goto 75;
      x[x_base + i - 1] := (d__[d_base + i - 1] -
        DDot(i - 1, c__, c_base + (i - 1), lc, x, x_base, 1)) /
        c__[c_base + (i - 1) + (i - 1) * lc];
    end;
  mode := 1;
  wq[w_base + mc1 - 1] := 0;
  { The C source uses *mg here, not *mg - *mc: a documented bugfix (SGJ 2010)
    for the case mc = n. }
  DCopy(mg, wq, w_base + mc1 - 1, 0, wq, w_base + mc1 - 1, 1);
  if mc = n then
    goto 50;
  for i := 1 to me do
    wq[w_base + if__ + i - 2] := f[f_base + i - 1] -
      DDot(mc, e, e_base + (i - 1), le, x, x_base, 1);

  { STORE TRANSFORMED E & G }
  for i := 1 to me do
    DCopy(l, e, e_base + (i - 1) + (mc1 - 1) * le, le,
      wq, w_base + ie + i - 2, me);
  for i := 1 to mg do
    DCopy(l, g, g_base + (i - 1) + (mc1 - 1) * lg, lg,
      wq, w_base + ig + i - 2, mg);
  if mg > 0 then
    goto 40;

  { SOLVE LS WITHOUT INEQUALITY CONSTRAINTS }
  mode := 7;
  k := Max(le, n);
  t := Sqrt(epmach);
  { hfti_ writes its residual norm through an array pointer with nb = 1; the
    local one element vector keeps that convention. }
  SetLength(rr, 2);
  rr[1] := 0;
  HFTI(wq, w_base + ie - 1, me, me, l, wq, w_base + if__ - 1, k, c1, t,
    krank, rr, 1, wq, w_base, wq, w_base + l, jw, j_base);
  xnrm := rr[1];
  DCopy(l, wq, w_base + if__ - 1, 1, x, x_base + mc1 - 1, 1);
  if krank <> l then
    goto 75;
  mode := 1;
  goto 50;

  { MODIFY H AND SOLVE INEQUALITY CONSTRAINED LS PROBLEM }
  40:
  for i := 1 to mg do
    h__[h_base + i - 1] := h__[h_base + i - 1] -
      DDot(mc, g, g_base + (i - 1), lg, x, x_base, 1);
  LSI(wq, w_base + ie - 1, me, wq, w_base + if__ - 1, wq, w_base + ig - 1, mg,
    h__, h_base, me, mg, l, x, x_base + mc1 - 1, xnrm,
    wq, w_base + mc1 - 1, jw, j_base, mode);
  if mc = 0 then
    goto 75;
  t := DNrm2(mc, x, x_base, 1);
  xnrm := Sqrt(xnrm * xnrm + t * t);
  if mode <> 1 then
    goto 75;

  { SOLUTION OF ORIGINAL PROBLEM AND LAGRANGE MULTIPLIERS }
  50:
  for i := 1 to me do
    f[f_base + i - 1] := DDot(n, e, e_base + (i - 1), le, x, x_base, 1) -
      f[f_base + i - 1];
  for i := 1 to mc do
    d__[d_base + i - 1] := DDot(me, e, e_base + (i - 1) * le, 1, f, f_base, 1) -
      DDot(mg, g, g_base + (i - 1) * lg, 1, wq, w_base + mc1 - 1, 1);
  for i := mc downto 1 do
    H12(c2, i, i + 1, n, c__, c_base + (i - 1), lc, wq[w_base + iw + i - 1],
      x, x_base, c1, c1, c1);
  for i := mc downto 1 do
    begin
      j := Min(i + 1, lc);
      wq[w_base + i - 1] := (d__[d_base + i - 1] -
        DDot(mc - i, c__, c_base + (j - 1) + (i - 1) * lc, 1, wq, w_base + j - 1, 1)) /
        c__[c_base + (i - 1) + (i - 1) * lc];
    end;
  75:
{$IFDEF SLSQP_TRACE}
  WriteLn('      lsei exit mode=', mode, ' mc=', mc, ' me=', me, ' mg=', mg,
    ' n=', n);
{$ENDIF}
end;

{ ------------------------------------------------------------------------- }
{ lsq_: the quadratic programming subproblem of SLSQP                       }
{ ------------------------------------------------------------------------- }
{ Minimises ||E*x - f|| where E comes from the LDL' factorisation in L and the
  diagonal in G, subject to A*x - b = 0 for the first MEQ rows and >= 0 for the
  rest, plus the bounds xl <= x <= xu. Y returns the multipliers of all
  constraints and of the two bounds. }
procedure LSQ(const m, meq, n, nl, la: Integer;
  var l: TLVec; const l_base: Integer;
  var g: TLVec; const g_base: Integer;
  var a: TLVec; const a_base: Integer;
  var b: TLVec; const b_base: Integer;
  var xl: TLVec; const xl_base: Integer;
  var xu: TLVec; const xu_base: Integer;
  var x: TLVec; const x_base: Integer;
  var y: TLVec; const y_base: Integer;
  var wq: TLVec; const w_base: Integer;
  var jw: TIntVec; const j_base: Integer;
  var mode: Integer);
var
  diag, d1, xnorm: Double;
  i, i1, i2, i3, i4, m1, n1, n2, n3, ic, id, ie, if__, ig, ih, il,
  im, ip_, iu, iw, mineq, m1arg: Integer;
begin
  n1 := n + 1;
  mineq := m - meq;
  m1 := mineq + n + n;

  { Determine whether to solve the problem with inconsistent linearisation
    (n2 = 1) or without it (n2 = 0). }
  n2 := n1 * n div 2 + 1;
  if n2 = nl then
    n2 := 0
  else
    n2 := 1;
  n3 := n - n2;

  { RECOVER MATRIX E AND VECTOR F FROM L AND G }
  i2 := 1;
  i3 := 1;
  i4 := 1;
  ie := 1;
  if__ := n * n + 1;
  for i := 1 to n3 do
    begin
      i1 := n1 - i;
      diag := Sqrt(l[l_base + i2 - 1]);
      wq[w_base + i3 - 1] := 0;
      DCopy(i1, wq, w_base + i3 - 1, 0, wq, w_base + i3 - 1, 1);
      DCopy(i1 - n2, l, l_base + i2 - 1, 1, wq, w_base + i3 - 1, n);
      DScal(i1 - n2, diag, wq, w_base + i3 - 1, n);
      wq[w_base + i3 - 1] := diag;
      wq[w_base + if__ - 1 + i - 1] := (g[g_base + i - 1] -
        DDot(i - 1, wq, w_base + i4 - 1, 1, wq, w_base + if__ - 1, 1)) / diag;
      i2 := i2 + i1 - n2;
      i3 := i3 + n1;
      i4 := i4 + n;
    end;
  if n2 = 1 then
    begin
      wq[w_base + i3 - 1] := l[l_base + nl - 1];
      wq[w_base + i4 - 1] := 0;
      DCopy(n3, wq, w_base + i4 - 1, 0, wq, w_base + i4 - 1, 1);
      wq[w_base + if__ - 1 + n - 1] := 0;
    end;
  d1 := -1;
  DScal(n, d1, wq, w_base + if__ - 1, 1);
  ic := if__ + n;
  id := ic + meq * n;
  if meq > 0 then
    begin
      { RECOVER MATRIX C FROM UPPER PART OF A }
      for i := 1 to meq do
        DCopy(n, a, a_base + (i - 1), la, wq, w_base + ic + i - 2, meq);
      { RECOVER VECTOR D FROM UPPER PART OF B }
      DCopy(meq, b, b_base, 1, wq, w_base + id - 1, 1);
      d1 := -1;
      DScal(meq, d1, wq, w_base + id - 1, 1);
    end;
  ig := id + meq;
  if mineq > 0 then
    begin
      { RECOVER MATRIX G FROM LOWER PART OF A }
      for i := 1 to mineq do
        DCopy(n, a, a_base + (meq + i - 1), la, wq, w_base + ig + i - 2, m1);
    end;

  { AUGMENT MATRIX G BY +I AND -I }
  ip_ := ig + mineq;
  for i := 1 to n do
    begin
      wq[w_base + ip_ + i - 2] := 0;
      DCopy(n, wq, w_base + ip_ + i - 2, 0, wq, w_base + ip_ + i - 2, m1);
    end;
  i1 := m1 + 1;
  { Skip the bound constraint when the corresponding bound is infinite (SGJ
    2010); the old code wrote a dense +1 row through the whole block. }
  for i := 1 to n do
    if not NLOPT_Is_Inf(xl[xl_base + i - 1]) then
      wq[w_base + (ip_ - i1) + i * i1 - 1] := 1;
  im := ip_ + n;
  for i := 1 to n do
    begin
      wq[w_base + im + i - 2] := 0;
      DCopy(n, wq, w_base + im + i - 2, 0, wq, w_base + im + i - 2, m1);
    end;
  for i := 1 to n do
    if not NLOPT_Is_Inf(xu[xu_base + i - 1]) then
      wq[w_base + (im - i1) + i * i1 - 1] := -1;
  ih := ig + m1 * n;
  if mineq > 0 then
    begin
      { RECOVER H FROM LOWER PART OF B }
      DCopy(mineq, b, b_base + meq, 1, wq, w_base + ih - 1, 1);
      d1 := -1;
      DScal(mineq, d1, wq, w_base + ih - 1, 1);
    end;

  { AUGMENT VECTOR H BY XL AND XU }
  il := ih + mineq;
  iu := il + n;
  for i := 1 to n do
    begin
      if NLOPT_Is_Inf(xl[xl_base + i - 1]) then
        wq[w_base + il + i - 2] := 0
      else
        wq[w_base + il + i - 2] := xl[xl_base + i - 1];
      if NLOPT_Is_Inf(xu[xu_base + i - 1]) then
        wq[w_base + iu + i - 2] := 0
      else
        wq[w_base + iu + i - 2] := -xu[xu_base + i - 1];
    end;
  iw := iu + n;
  m1arg := Max(1, meq);
  xnorm := 0;
  LSEI(wq, w_base + ic - 1, m1arg,
    wq, w_base + id - 1,
    wq, w_base + ie - 1, n,
    wq, w_base + if__ - 1,
    wq, w_base + ig - 1, m1,
    wq, w_base + ih - 1,
    meq, n, m1, n,
    x, x_base, xnorm, wq, w_base + iw - 1, jw, j_base, mode);
{$IFDEF SLSQP_TRACE}
  WriteLn('    lsq: lsei mode=', mode, ' n=', n, ' meq=', meq, ' m1=', m1,
    ' x=[', x[x_base]:0:9, ']');
{$ENDIF}
  if mode = 1 then
    begin
      { Restore the Lagrange multipliers. }
      DCopy(m, wq, w_base + iw - 1, 1, y, y_base, 1);
      DCopy(n3, wq, w_base + iw + m - 1, 1, y, y_base + m, 1);
      DCopy(n3, wq, w_base + iw + m + n - 1, 1, y, y_base + m + n3, 1);
      { Roundoff can leave the solution slightly outside the bounds; NLopt
        guarantees that bounds are obeyed, so clamp here. }
      for i := 1 to n do
        begin
          if x[x_base + i - 1] < xl[xl_base + i - 1] then
            x[x_base + i - 1] := xl[xl_base + i - 1]
          else if x[x_base + i - 1] > xu[xu_base + i - 1] then
            x[x_base + i - 1] := xu[xu_base + i - 1];
        end;
    end;
end;

{ ------------------------------------------------------------------------- }
{ ldl_: rank-one update of an LDL' factorisation                           }
{ ------------------------------------------------------------------------- }
{ Updates the factorisation AX = L*D*L' stored columnwise with D on the
  diagonal, so that it describes A + sigma*z*z'. }
procedure LDL(const n: Integer;
  var a: TLVec; const a_base: Integer;
  var z: TLVec; const z_base: Integer;
  const sigma: Double;
  var wq: TLVec; const w_base: Integer);
label
  220, 240, 260, 280;
var
  epmach, t, u, v, tp, beta, gamma, alpha, delta, one: Double;
  i, j, ij: Integer;
begin
  epmach := 2.22e-16;
  one := 1;
  if sigma = 0 then
    goto 280;
  ij := 1;
  t := one / sigma;
  if sigma > 0 then
    goto 220;

  { PREPARE NEGATIVE UPDATE }
  for i := 1 to n do
    wq[w_base + i - 1] := z[z_base + i - 1];
  for i := 1 to n do
    begin
      v := wq[w_base + i - 1];
      t := t + v * v / a[a_base + ij - 1];
      for j := i + 1 to n do
        begin
          Inc(ij);
          wq[w_base + j - 1] := wq[w_base + j - 1] - v * a[a_base + ij - 1];
        end;
      Inc(ij);
    end;
  if t >= 0 then
    t := epmach / sigma;
  for i := 1 to n do
    begin
      j := n + 1 - i;
      ij := ij - i;
      u := wq[w_base + j - 1];
      wq[w_base + j - 1] := t;
      t := t - u * u / a[a_base + ij - 1];
    end;

  { HERE UPDATING BEGINS }
  220:
  for i := 1 to n do
    begin
      v := z[z_base + i - 1];
      delta := v / a[a_base + ij - 1];
      if sigma < 0 then
        tp := wq[w_base + i - 1]
      else
        tp := t + delta * v;
      alpha := tp / t;
      a[a_base + ij - 1] := alpha * a[a_base + ij - 1];
      if i = n then
        goto 280;
      beta := delta / tp;
      if alpha > 4 then
        goto 240;
      for j := i + 1 to n do
        begin
          Inc(ij);
          z[z_base + j - 1] := z[z_base + j - 1] - v * a[a_base + ij - 1];
          a[a_base + ij - 1] := a[a_base + ij - 1] + beta * z[z_base + j - 1];
        end;
      goto 260;
      240:
      gamma := t / tp;
      for j := i + 1 to n do
        begin
          Inc(ij);
          u := a[a_base + ij - 1];
          a[a_base + ij - 1] := gamma * u + beta * z[z_base + j - 1];
          z[z_base + j - 1] := z[z_base + j - 1] - v * u;
        end;
      260:
      Inc(ij);
      t := tp;
    end;
  280:
end;

{ ------------------------------------------------------------------------- }
{ slsqpb_: one reverse-communication step of the SQP iteration               }
{ ------------------------------------------------------------------------- }
{ The C code keeps its cross-call state in a slsqpb_state struct that is
  restored on entry and saved on exit; here the state record is passed in and
  used directly, which is the same thing with fewer copies. }
type
  Tslsqp_State = record
    t, f0, h1, h2, h3, h4, t0, gs, alpha, tol: Double;
    n1, n2, n3, line, iexact, incons, ireset, itermx: Integer;
  end;

procedure SLSqpb(const m, meq, la, n: Integer;
  var x: TLVec; const x_base: Integer;
  var xl, xu: TLVec; const xl_base, xu_base: Integer;
  var f: Double;
  var c__: TLVec; const c_base: Integer;
  var g: TLVec; const g_base: Integer;
  var a: TLVec; const a_base: Integer;
  var acc: Double;
  var iter: Integer;
  var mode: Integer;
  var r__: TLVec; const r_base: Integer;
  var l: TLVec; const l_base: Integer;
  var x0: TLVec; const x0_base: Integer;
  var mu: TLVec; const mu_base: Integer;
  var s: TLVec; const s_base: Integer;
  var u: TLVec; const u_base: Integer;
  var v: TLVec; const v_base: Integer;
  var wq: TLVec; const w_base: Integer;
  var iwv: TIntVec; const iw_base: Integer;
  var st: Tslsqp_State);
label
  100, 110, 130, 150, 190, 200, 210, 220, 240, 255, 260, 330;
var
  one, alfmin, hun, ten, two: Double;
  i, j, k: Integer;
begin
  one := 1;
  alfmin := 0.1;
  hun := 100;
  ten := 10;
  two := 2;

  if mode = -1 then
    goto 260
  else if mode = 0 then
    goto 100
  else
    goto 220;

  100:
  st.itermx := iter;
  if acc >= 0 then
    st.iexact := 0
  else
    st.iexact := 1;
  acc := Abs(acc);
  st.tol := ten * acc;
  iter := 0;
  st.ireset := 0;
  st.n1 := n + 1;
  st.n2 := st.n1 * n div 2;
  st.n3 := st.n2 + 1;
  s[s_base] := 0;
  mu[mu_base] := 0;
  DCopy(n, s, s_base, 0, s, s_base, 1);
  DCopy(m, mu, mu_base, 0, mu, mu_base, 1);

  { RESET BFGS MATRIX }
  110:
  Inc(st.ireset);
  if st.ireset > 5 then
    goto 255;
  l[l_base] := 0;
  DCopy(st.n2, l, l_base, 0, l, l_base, 1);
  j := 1;
  for i := 1 to n do
    begin
      l[l_base + j - 1] := one;
      j := j + st.n1 - i;
    end;

  { MAIN ITERATION : SEARCH DIRECTION, STEPLENGTH, LDL'-UPDATE }
  130:
  Inc(iter);
  mode := 9;
  if (iter > st.itermx) and (st.itermx > 0) then
    goto 330;

  { SEARCH DIRECTION AS SOLUTION OF QP - SUBPROBLEM }
  DCopy(n, xl, xl_base, 1, u, u_base, 1);
  DCopy(n, xu, xu_base, 1, v, v_base, 1);
  DAxpy(n, -one, x, x_base, 1, u, u_base, 1);
  DAxpy(n, -one, x, x_base, 1, v, v_base, 1);
  st.h4 := one;
  LSQ(m, meq, n, st.n3, la,
    l, l_base, g, g_base, a, a_base, c__, c_base,
    u, u_base, v, v_base, s, s_base, r__, r_base,
    wq, w_base, iwv, iw_base, mode);

  { AUGMENTED PROBLEM FOR INCONSISTENT LINEARIZATION }
  if mode = 6 then
    if n = meq then
      mode := 4;
  if mode = 4 then
    begin
      for j := 1 to m do
        begin
          if j <= meq then
            a[a_base + (j - 1) + (st.n1 - 1) * la] := -c__[c_base + j - 1]
          else
            a[a_base + (j - 1) + (st.n1 - 1) * la] := Max(-c__[c_base + j - 1], 0);
        end;
      s[s_base] := 0;
      DCopy(n, s, s_base, 0, s, s_base, 1);
      st.h3 := 0;
      g[g_base + st.n1 - 1] := 0;
      l[l_base + st.n3 - 1] := hun;
      s[s_base + st.n1 - 1] := one;
      u[u_base + st.n1 - 1] := 0;
      v[v_base + st.n1 - 1] := one;
      st.incons := 0;
      150:
      LSQ(m, meq, st.n1, st.n3, la,
        l, l_base, g, g_base, a, a_base, c__, c_base,
        u, u_base, v, v_base, s, s_base, r__, r_base,
        wq, w_base, iwv, iw_base, mode);
      st.h4 := one - s[s_base + st.n1 - 1];
      if mode = 4 then
        begin
          l[l_base + st.n3 - 1] := ten * l[l_base + st.n3 - 1];
          Inc(st.incons);
          if st.incons > 5 then
            goto 330;
          goto 150;
        end
      else if mode <> 1 then
        goto 330;
    end
  else if mode <> 1 then
    goto 330;

  { UPDATE MULTIPLIERS FOR L1-TEST }
  for i := 1 to n do
    v[v_base + i - 1] := g[g_base + i - 1] -
      DDot(m, a, a_base + (i - 1) * la, 1, r__, r_base, 1);

  st.f0 := f;
  DCopy(n, x, x_base, 1, x0, x0_base, 1);
  st.gs := DDot(n, g, g_base, 1, s, s_base, 1);
  st.h1 := Abs(st.gs);
  st.h2 := 0;
  for j := 1 to m do
    begin
      if j <= meq then
        st.h3 := c__[c_base + j - 1]
      else
        st.h3 := 0;
      st.h2 := st.h2 + Max(-c__[c_base + j - 1], st.h3);
      st.h3 := Abs(r__[r_base + j - 1]);
      mu[mu_base + j - 1] := Max(st.h3, (mu[mu_base + j - 1] + st.h3) / two);
      st.h1 := st.h1 + st.h3 * Abs(c__[c_base + j - 1]);
    end;

  { CHECK CONVERGENCE }
  mode := 0;
  if (st.h1 < acc) and (st.h2 < acc) then
    goto 330;
  st.h1 := 0;
  for j := 1 to m do
    begin
      if j <= meq then
        st.h3 := c__[c_base + j - 1]
      else
        st.h3 := 0;
      st.h1 := st.h1 + mu[mu_base + j - 1] * Max(-c__[c_base + j - 1], st.h3);
    end;
  st.t0 := f + st.h1;
  st.h3 := st.gs - st.h1 * st.h4;
  mode := 8;
  if st.h3 >= 0 then
    goto 110;

  { LINE SEARCH WITH AN L1-TESTFUNCTION }
  st.line := 0;
  st.alpha := one;
  if st.iexact = 1 then
    goto 210;

  { INEXACT LINESEARCH }
  190:
  Inc(st.line);
  st.h3 := st.alpha * st.h3;
  DScal(n, st.alpha, s, s_base, 1);
  DCopy(n, x0, x0_base, 1, x, x_base, 1);
  DAxpy(n, one, s, s_base, 1, x, x_base, 1);

  { Roundoff must not push the step past the bounds. }
  for i := 1 to n do
    begin
      if x[x_base + i - 1] < xl[xl_base + i - 1] then
        x[x_base + i - 1] := xl[xl_base + i - 1]
      else if x[x_base + i - 1] > xu[xu_base + i - 1] then
        x[x_base + i - 1] := xu[xu_base + i - 1];
    end;

  { On the common single-step inexact search, mode = -2 tells the driver that
    the gradient at this point is already available, which saves a mode = -1
    call. }
  if st.line = 1 then
    mode := -2
  else
    mode := 1;
  goto 330;

  200:
  if NLOPT_Is_Finite(st.h1) then
    begin
      if (st.h1 <= st.h3 / ten) or (st.line > 10) then
        goto 240;
      st.alpha := Max(st.h3 / (two * (st.h3 - st.h1)), alfmin);
    end
  else
    st.alpha := Max(st.alpha * 0.5, alfmin);
  goto 190;

  { EXACT LINESEARCH: not available, see the unit header. }
  210:
  mode := 9;
  Exit;

  { CALL FUNCTIONS AT CURRENT X }
  220:
  st.t := f;
  for j := 1 to m do
    begin
      if j <= meq then
        st.h1 := c__[c_base + j - 1]
      else
        st.h1 := 0;
      st.t := st.t + mu[mu_base + j - 1] * Max(-c__[c_base + j - 1], st.h1);
    end;
  st.h1 := st.t - st.t0;
  if st.iexact = 0 then
    goto 200
  else
    goto 210;

  { CHECK CONVERGENCE }
  240:
  st.h3 := 0;
  for j := 1 to m do
    begin
      if j <= meq then
        st.h1 := c__[c_base + j - 1]
      else
        st.h1 := 0;
      st.h3 := st.h3 + Max(-c__[c_base + j - 1], st.h1);
    end;
  if ((Abs(f - st.f0) < acc) or (DNrm2(n, s, s_base, 1) < acc)) and (st.h3 < acc) then
    mode := 0
  else
    mode := -1;
  goto 330;

  { CHECK relaxed CONVERGENCE in case of positive directional derivative }
  255:
  if ((Abs(f - st.f0) < st.tol) or (DNrm2(n, s, s_base, 1) < st.tol)) and (st.h3 < st.tol) then
    mode := 0
  else
    mode := 8;
  goto 330;

  { CALL JACOBIAN AT CURRENT X
    UPDATE CHOLESKY-FACTORS OF HESSIAN MATRIX BY MODIFIED BFGS FORMULA }
  260:
  for i := 1 to n do
    u[u_base + i - 1] := g[g_base + i - 1] -
      DDot(m, a, a_base + (i - 1) * la, 1, r__, r_base, 1) - v[v_base + i - 1];

  { L'*S }
  k := 0;
  for i := 1 to n do
    begin
      st.h1 := 0;
      Inc(k);
      for j := i + 1 to n do
        begin
          Inc(k);
          st.h1 := st.h1 + l[l_base + k - 1] * s[s_base + j - 1];
        end;
      v[v_base + i - 1] := s[s_base + i - 1] + st.h1;
    end;

  { D*L'*S }
  k := 1;
  for i := 1 to n do
    begin
      v[v_base + i - 1] := l[l_base + k - 1] * v[v_base + i - 1];
      k := k + st.n1 - i;
    end;

  { L*D*L'*S }
  for i := n downto 1 do
    begin
      st.h1 := 0;
      k := i;
      for j := 1 to i - 1 do
        begin
          st.h1 := st.h1 + l[l_base + k - 1] * v[v_base + j - 1];
          k := k + n - j;
        end;
      v[v_base + i - 1] := v[v_base + i - 1] + st.h1;
    end;

  st.h1 := DDot(n, s, s_base, 1, u, u_base, 1);
  st.h2 := DDot(n, s, s_base, 1, v, v_base, 1);
  st.h3 := st.h2 * 0.2;
  if st.h1 < st.h3 then
    begin
      st.h4 := (st.h2 - st.h3) / (st.h2 - st.h1);
      st.h1 := st.h3;
      DScal(n, st.h4, u, u_base, 1);
      DAxpy(n, one - st.h4, v, v_base, 1, u, u_base, 1);
    end;
  LDL(n, l, l_base, u, u_base, one / st.h1, wq, w_base);
  LDL(n, l, l_base, v, v_base, -one / st.h2, wq, w_base);

  { END OF MAIN ITERATION }
  goto 130;

  330:
end;

{ ------------------------------------------------------------------------- }
{ The driver: same reverse-communication loop as nlopt_slsqp                  }
{ ------------------------------------------------------------------------- }
{ Callbacks differ from the C version in one respect: NLopt hands the whole
  constraint (m components, m*n gradients) to the user in one call, and so does
  opt.Eval_Constraint, so each constraint is evaluated once per point. }
type
  TNloptSlsqpContext = class
  public
    Opt: TNloptOpt;
    N, Mpi, Mpi1, Pi, La: Integer;
    Max_CDim: Integer;
    C: TLVec;           { constraint values, 1-based, 1..mpi }
    CGrad: TLVec;       { la by (n+1), column major, 0-based }
    CGradTmp: TLVec;    { max_cdim by n, scratch }
    Grad: TLVec;        { objective gradient, 1-based, 1..n }
    XCur, XPrev, X0: TLVec;
    R, L, Mu, S, U, V, W: TLVec;
    JW: TIntVec;
    FCur, FPrev: Double;
    Feasible, Feasible_Cur: Boolean;
    Infeasibility, Infeasibility_Cur: Double;
  end;

{ ftol test with a scaled tolerance; the C driver multiplies the stopping
  tolerances by ten for its relaxed check and restores them afterwards. }
function Stop_Ftol_Scaled(const opt: TNloptOpt; const f, oldf: Double;
  const scale: Double): Boolean;
begin
  if NLOPT_Is_Inf(oldf) then
    Exit(False);
  Result := (Abs(f - oldf) < opt.Ftol_Abs * scale) or
    (Abs(f - oldf) < opt.Ftol_Rel * scale * (Abs(f) + Abs(oldf)) * 0.5) or
    ((opt.Ftol_Rel * scale > 0) and (f = oldf));
end;

{ xtol test with a scaled tolerance, mirroring TNloptOpt.Stop_X. }
function Stop_X_Scaled(const opt: TNloptOpt; const x, oldx: PLFloat;
  const scale: Double): Boolean;
var
  i, n: Integer;
  w: PLFloat;
  dn, vn: Double;
begin
  n := opt.N;
  w := opt.X_Weights_Ptr;
  dn := 0;
  vn := 0;
  for i := 0 to n - 1 do
    begin
      if w <> nil then
        begin
          dn := dn + w[i] * Abs(x[i] - oldx[i]);
          vn := vn + w[i] * Abs(x[i]);
        end
      else
        begin
          dn := dn + Abs(x[i] - oldx[i]);
          vn := vn + Abs(x[i]);
        end;
    end;
  if dn < opt.Xtol_Rel * scale * vn then
    Exit(True);
  if opt.Xtol_Abs_Ptr = nil then
    Exit(False);
  for i := 0 to n - 1 do
    if Abs(x[i] - oldx[i]) >= opt.Xtol_Abs_Ptr[i] * scale then
      Exit(False);
  Result := True;
end;

function NLOpt_SLSQP_Optimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;
var
  ctx: TNloptSlsqpContext;
  n, mpi, pi, mpi1, n1, mineq, len_w, len_jw, lsize: Integer;
  mode, prev_mode, iter, i, ii, k, j, ifc: Integer;
  acc: Double;
  finished, eval_now, need_eval, want_grad, caps_grad: Boolean;
  st: Tslsqp_State;
  c: PNloptConstraint;
  cptr: PLFloat;
  xl, xu: TLVec;
  tol: TLVec;
  ret: TNloptResult;
begin
  n := opt.N;
  if Length(x) <> n then
    begin
      opt.Set_ErrMsg('x length does not match dimension');
      Exit(NLOPT_INVALID_ARGS);
    end;
  if n < 1 then
    begin
      opt.Set_ErrMsg('SLSQP requires at least one dimension');
      Exit(NLOPT_INVALID_ARGS);
    end;

  mpi := opt.Ineq_Dim + opt.Eq_Dim;
  pi := opt.Eq_Dim;
  mpi1 := mpi;
  if mpi1 <= 0 then
    mpi1 := 1;
  if pi > n then
    begin
      opt.Set_ErrMsg('number of equality constraints is larger than n');
      Exit(NLOPT_INVALID_ARGS);
    end;

  n1 := n + 1;
  mineq := mpi - pi + n1 + n1;
  len_w := (3 * n1 + mpi) * (n1 + 1) + (n1 - pi + 1) * (mineq + 2) + (mineq shl 1) +
    (n1 + mineq) * (n1 - pi) + (pi shl 1) + n1 * n div 2 + (mpi shl 1) + 3 * n +
    (n1 shl 2) + 1;
  if mineq > (n1 - pi) then
    len_jw := mineq
  else
    len_jw := n1 - pi;
  lsize := n1 * n div 2;

  ctx := TNloptSlsqpContext.Create;
  try
    ctx.Opt := opt;
    ctx.N := n;
    ctx.Mpi := mpi;
    ctx.Mpi1 := mpi1;
    ctx.Pi := pi;
    ctx.La := mpi1;
    ctx.Max_CDim := Max(opt.Max_Constraint_Dim, 1);

    { a holds the constraint gradients and, for the augmented subproblem, one
      extra column at index n+1 - hence la by (n+1) elements. }
    SetLength(ctx.CGrad, mpi1 * (n + 1));
    SetLength(ctx.C, mpi + 1);
    SetLength(ctx.CGradTmp, ctx.Max_CDim * n + 1);
    SetLength(ctx.Grad, n + 1);
    SetLength(ctx.XCur, n);
    SetLength(ctx.XPrev, n);
    SetLength(ctx.X0, n + 1);
    SetLength(ctx.R, 2 * n + mpi1 + 1);
    SetLength(ctx.L, lsize + 1);
    SetLength(ctx.Mu, mpi1 + 1);
    SetLength(ctx.S, n1 + 1);
    SetLength(ctx.U, n1 + 1);
    SetLength(ctx.V, n1 + 1);
    SetLength(ctx.W, len_w + 1);
    SetLength(ctx.JW, len_jw + 1);

    for i := 0 to n - 1 do
      begin
        ctx.XCur[i] := x[i];
        ctx.XPrev[i] := x[i];
      end;
    ctx.FCur := Infinity;
    ctx.FPrev := Infinity;
    ctx.Feasible := False;
    ctx.Feasible_Cur := False;
    ctx.Infeasibility := Infinity;
    ctx.Infeasibility_Cur := Infinity;

    { Bound vectors for the SQP core; it only reads them. }
    SetLength(xl, n);
    SetLength(xu, n);
    for i := 0 to n - 1 do
      begin
        xl[i] := opt.Lower_Bounds_Ptr[i];
        xu[i] := opt.Upper_Bounds_Ptr[i];
      end;

    FillChar(st, SizeOf(st), 0);
    mode := 0;
    prev_mode := 0;
    iter := 0;
    acc := 0;
    want_grad := True;
    ret := NLOPT_SUCCESS;
    minf := Infinity;
    finished := False;
    eval_now := True;   { the C driver evaluates before the first SLSQP call }

    while (ret = NLOPT_SUCCESS) and (not finished) do
      begin
        need_eval := False;
        if eval_now then
          need_eval := True
        else
          begin
            { One reverse-communication step. Every work array lives in ctx so
              that its contents survive across calls, which slsqpb_ requires. }
            SLSqpb(mpi, pi, mpi1, n,
              ctx.XCur, 0,
              xl, xu, 0, 0,
              ctx.FCur,
              ctx.C, 0,
              ctx.Grad, 1,
              ctx.CGrad, 0,
              acc, iter, mode,
              ctx.R, 1,
              ctx.L, 1,
              ctx.X0, 1,
              ctx.Mu, 1,
              ctx.S, 1,
              ctx.U, 1,
              ctx.V, 1,
              ctx.W, 1,
              ctx.JW, 1,
              st);
{$IFDEF SLSQP_TRACE}
            begin
              Write('  slsqpb iter=', iter, ' mode=', mode, ' f=', ctx.FCur:0:12,
                ' x=(');
              for i := 0 to n - 1 do
                begin
                  if i > 0 then
                    Write(',');
                  Write(ctx.XCur[i]:0:12);
                end;
              WriteLn(')');
            end;
{$ENDIF}
            case mode of
              -1:
                begin
                  { A mode = -1 right after a mode = -2 point means the same
                    point was just evaluated with gradients, so it is skipped. }
                  need_eval := not ((prev_mode = -2) and (not want_grad));
                  if need_eval then
                    want_grad := True;
                end;
              -2:
                begin
                  want_grad := True;
                  need_eval := True;
                end;
              1:
                need_eval := True;
              0:
                finished := True;
              8:
                begin
                  ret := NLOPT_ROUNDOFF_LIMITED;
                  if ctx.Feasible_Cur then
                    begin
                      if Stop_Ftol_Scaled(opt, ctx.FCur, st.f0, 10) then
                        ret := NLOPT_FTOL_REACHED
                      else if Stop_X_Scaled(opt, @ctx.XCur[0], @ctx.X0[1], 10) then
                        ret := NLOPT_XTOL_REACHED;
                    end;
                  finished := True;
                end;
              5, 6, 7:
                begin
                  ret := NLOPT_ROUNDOFF_LIMITED;
                  finished := True;
                end;
              4, 3, 9:
                begin
                  opt.Set_ErrMsg('bug: more than iter SQP iterations');
                  ret := NLOPT_FAILURE;
                  finished := True;
                end;
              2:
                begin
                  opt.Set_ErrMsg('bug: workspace is too small');
                  ret := NLOPT_INVALID_ARGS;
                  finished := True;
                end;
            else
              begin
                opt.Set_ErrMsg('bug: workspace is too small');
                ret := NLOPT_INVALID_ARGS;
                finished := True;
              end;
            end;
            if finished then
              Break;
          end;

        if need_eval then
          begin
            caps_grad := want_grad;
            ctx.Feasible_Cur := True;
            ctx.Infeasibility_Cur := 0;
            if want_grad then
              ctx.FCur := opt.Eval(@ctx.XCur[0], @ctx.Grad[1])
            else
              ctx.FCur := opt.Eval(@ctx.XCur[0], nil);
            if opt.Stop_Forced then
              begin
                ctx.FCur := Infinity;
                ret := NLOPT_FORCED_STOP;
                Break;
              end;
            if NLOPT_Is_Finite(ctx.FCur) then
              begin
                want_grad := False;
                ii := 1;
                { Equality constraints first, then inequalities negated so that
                  the SQP convention "c >= 0 means satisfied" holds. }
                for ifc := 0 to opt.Eq_Count - 1 do
                  begin
                    c := opt.Eq_Item[ifc];
                    cptr := @ctx.C[ii - 1];
                    if caps_grad then
                      opt.Eval_Constraint(c, @ctx.XCur[0], @ctx.CGradTmp[0], cptr)
                    else
                      opt.Eval_Constraint(c, @ctx.XCur[0], nil, cptr);
                    if opt.Stop_Forced then
                      begin
                        ret := NLOPT_FORCED_STOP;
                        Break;
                      end;
                    tol := c^.tol;
                    for k := 0 to c^.m - 1 do
                      begin
                        if Abs(ctx.C[ii - 1 + k]) > ctx.Infeasibility_Cur then
                          ctx.Infeasibility_Cur := Abs(ctx.C[ii - 1 + k]);
                        if c^.tol = nil then
                          ctx.Feasible_Cur := False
                        else if Abs(ctx.C[ii - 1 + k]) > tol[k] then
                          ctx.Feasible_Cur := False;
                        if caps_grad then
                          for j := 0 to n - 1 do
                            ctx.CGrad[j * mpi1 + ii - 1 + k] := ctx.CGradTmp[k * n + j];
                      end;
                    Inc(ii, c^.m);
                  end;
                if ret <> NLOPT_SUCCESS then
                  Break;
                for ifc := 0 to opt.Ineq_Count - 1 do
                  begin
                    c := opt.Ineq_Item[ifc];
                    cptr := @ctx.C[ii - 1];
                    if caps_grad then
                      opt.Eval_Constraint(c, @ctx.XCur[0], @ctx.CGradTmp[0], cptr)
                    else
                      opt.Eval_Constraint(c, @ctx.XCur[0], nil, cptr);
                    if opt.Stop_Forced then
                      begin
                        ret := NLOPT_FORCED_STOP;
                        Break;
                      end;
                    tol := c^.tol;
                    for k := 0 to c^.m - 1 do
                      begin
                        if ctx.C[ii - 1 + k] > ctx.Infeasibility_Cur then
                          ctx.Infeasibility_Cur := ctx.C[ii - 1 + k];
                        if c^.tol = nil then
                          ctx.Feasible_Cur := False
                        else if ctx.C[ii - 1 + k] > tol[k] then
                          ctx.Feasible_Cur := False;
                        if caps_grad then
                          for j := 0 to n - 1 do
                            ctx.CGrad[j * mpi1 + ii - 1 + k] := -ctx.CGradTmp[k * n + j];
                        ctx.C[ii - 1 + k] := -ctx.C[ii - 1 + k];
                      end;
                    Inc(ii, c^.m);
                  end;
                if ret <> NLOPT_SUCCESS then
                  Break;
              end;
          end;

        prev_mode := mode;

        { Update the best point so far. }
        if NLOPT_Is_Finite(ctx.FCur) and
          (((ctx.FCur < minf) and (ctx.Feasible_Cur or (not ctx.Feasible))) or
           ((not ctx.Feasible) and (ctx.Infeasibility_Cur < ctx.Infeasibility))) then
          begin
            minf := ctx.FCur;
            ctx.Feasible := ctx.Feasible_Cur;
            ctx.Infeasibility := ctx.Infeasibility_Cur;
            for i := 0 to n - 1 do
              x[i] := ctx.XCur[i];
          end;

        { mode = -1 marks the end of a line search and is the only place where
          the original code tests convergence. }
        if mode = -1 then
          begin
            if (not NLOPT_Is_Inf(ctx.FPrev)) and ctx.Feasible then
              begin
                if opt.Stop_Ftol(ctx.FCur, ctx.FPrev) then
                  ret := NLOPT_FTOL_REACHED
                else if opt.Stop_X(@ctx.XCur[0], @ctx.XPrev[0]) then
                  ret := NLOPT_XTOL_REACHED;
              end;
            ctx.FPrev := ctx.FCur;
            for i := 0 to n - 1 do
              ctx.XPrev[i] := ctx.XCur[i];
          end;

        { Additional termination tests, in the same order as NLopt. }
        if ret = NLOPT_SUCCESS then
          begin
            if opt.Stop_Evals then
              ret := NLOPT_MAXEVAL_REACHED
            else if opt.Stop_Time then
              ret := NLOPT_MAXTIME_REACHED
            else if ctx.Feasible and (minf < opt.Minf_Max) then
              ret := NLOPT_MINF_MAX_REACHED;
          end;
        eval_now := False;
      end;

    { No feasible point was found: NLopt hands back the last point evaluated. }
    if NLOPT_Is_Inf(minf) then
      begin
        if NLOPT_Is_Inf(ctx.FCur) then
          begin
            minf := ctx.FPrev;
            for i := 0 to n - 1 do
              x[i] := ctx.XPrev[i];
          end
        else
          begin
            minf := ctx.FCur;
            for i := 0 to n - 1 do
              x[i] := ctx.XCur[i];
          end;
      end;
    Result := ret;
  finally
    DisposeObject(ctx);
  end;
end;

initialization
  Register_NLOPT_Algorithm(nlopt_LD_SLSQP, @NLOpt_SLSQP_Optimize);

end.
