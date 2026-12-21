{*******************************************************************************
 * Z.Learn.NLOPT.Luksan_Subs - the numerical support of the Luksan algorithms  *
 *                                                                            *
 * Faithful port of the matrix/vector and line-search routines that PLIS,     *
 * PLIP and PNET share: mssubs.c (the matrix-vector package) and pssubs.c      *
 * (the ps1l01 line search, the quadratic/cubic interpolations, the BFGS       *
 * update routines and PYFUT1, the convergence test) of NLopt 2.8.0.           *
 *                                                                            *
 * All arrays are 0-based here; the original Fortran offsets `k = j*n + 1`     *
 * become `Col(a, n, j) = @a[j*n]`, so the data layout is unchanged.          *
 *                                                                            *
 * The routines keep the original names (without the `__` suffix that the      *
 * f2c translation appends), so that every call in the algorithm units can be  *
 * matched one to one with the C source.                                      *
 *******************************************************************************}

unit Z.Learn.NLOPT.Luksan_Subs;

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

type
  { The `int` arrays of the C code: the bound-type vector IX. }
  PLInt = ^Integer;

{ ------------------------------------------------------------------------- }
{ mssubs.c: the matrix-vector package.                                       }
{ ------------------------------------------------------------------------- }

function Luksan_Mxvmax(const n: Integer; const x: PLFloat): Double;
procedure Luksan_Mxvine(const n: Integer; const ix: PLInt);
procedure Luksan_Mxdcmv(const n, m: Integer; const a: PLFloat; const alf: Double;
  const x: PLFloat; const u: PLFloat; const bet: Double; const y: PLFloat;
  const v: PLFloat);
procedure Luksan_Mxvsav(const n: Integer; const x, y: PLFloat);
procedure Luksan_Mxvlin(const n: Integer; const a: Double; const x: PLFloat;
  const b: Double; const y, z: PLFloat);
procedure Luksan_Mxdcmu(const n, m: Integer; const a: PLFloat;
  const alf: Double; const x, y: PLFloat);
procedure Luksan_Mxvdir(const n: Integer; const a: Double; const x, y, z: PLFloat);
procedure Luksan_Mxdcmd(const n, m: Integer; const a: PLFloat; const x: PLFloat;
  const alf: Double; const y, z: PLFloat);
procedure Luksan_Mxdrcb(const n, m: Integer; const a, b: PLFloat;
  const u, v, x: PLFloat; const ix: PLInt; const job: Integer);
procedure Luksan_Mxdrcf(const n, m: Integer; const a, b: PLFloat;
  const u, v, x: PLFloat; const ix: PLInt; const job: Integer);
procedure Luksan_Mxdrmm(const n, m: Integer; const a: PLFloat; const x, y: PLFloat);
procedure Luksan_Mxdrsu(const n, m: Integer; const a, b, u: PLFloat);
procedure Luksan_Mxucop(const n: Integer; const x, y: PLFloat;
  const ix: PLInt; const job: Integer);
procedure Luksan_Mxudir(const n: Integer; const a: Double; const x, y, z: PLFloat;
  const ix: PLInt; const job: Integer);
function Luksan_Mxvdot(const n: Integer; const x, y: PLFloat): Double;
function Luksan_Mxudot(const n: Integer; const x, y: PLFloat;
  const ix: PLInt; const job: Integer): Double;
procedure Luksan_Mxuneg(const n: Integer; const x, y: PLFloat;
  const ix: PLInt; const job: Integer);
procedure Luksan_Mxuzer(const n: Integer; const x: PLFloat; const ix: PLInt;
  const job: Integer);
procedure Luksan_Mxvcop(const n: Integer; const x, y: PLFloat);
procedure Luksan_Mxvdif(const n: Integer; const x, y, z: PLFloat);
procedure Luksan_Mxvneg(const n: Integer; const x, y: PLFloat);
procedure Luksan_Mxvscl(const n: Integer; const a: Double; const x, y: PLFloat);
procedure Luksan_Mxvset(const n: Integer; const a: Double; const x: PLFloat);

{ ------------------------------------------------------------------------- }
{ pssubs.c: line search, interpolations and the bound handling.              }
{ ------------------------------------------------------------------------- }

{ The persistent part of PS1L01. The C code keeps it in a state struct so     }
{ that the routine can return in the middle of the line search, let the       }
{ caller evaluate the function and resume with ISYS=1 on the next call.       }
type
  TPs1l01State = record
    fl, fu, pl, rl, pu, ru: Double;
    mes1, mes2, mes3, mode, mtyp: Integer;
  end;

  PPs1l01State = ^TPs1l01State;

  { The statistics block that the C code keeps in stat_common. }
  TLuksanStat = record
    nres, ndec, nin, nit, nfg, nfh: Integer;
  end;

procedure Luksan_Pcbs04(const nf: Integer; const x: PLFloat; const ix: PLInt;
  const xl, xu: PLFloat; const eps9: Double; const kbf: Integer);

procedure Luksan_Pnint1(const rl, ru, fl, fu, pl, pu: Double; var r__: Double;
  const mode, mtyp: Integer; var merr: Integer);

procedure Luksan_Ps1l01(var r__, rp, f, fo, fp, p, po, pp: Double;
  const minf, maxf, rmin, rmax, tols, tolp: Double;
  var par1, par2: Double;
  var kd, ld: Integer; const nit, kit: Integer;
  var nred: Integer; const mred: Integer; var maxst: Integer;
  const iest, inits: Integer; var iters: Integer;
  const kters, mes: Integer; var isys: Integer; const state: PPs1l01State);

procedure Luksan_Pulsp3(const n: Integer; var m: Integer; const mf: Integer; const xm: PLFloat;
  const gr, xo, go: PLFloat; const r__, po: Double; var sig: Double;
  var iterh: Integer; const met3: Integer);

procedure Luksan_Pulvp3(const n, m: Integer; const xm: PLFloat;
  const xr, gr, s, so, xo, go: PLFloat; const r__, po: Double;
  var sig: Double; var iterh: Integer;
  const met2, met3, met5: Integer);

procedure Luksan_Pyadc0(const nf: Integer; var n: Integer; const x: PLFloat;
  const ix: PLInt; const xl, xu: PLFloat; var inew: Integer);

procedure Luksan_Pyfut1(const n: Integer; const f: Double; var fo: Double;
  const umax, gmax: Double; const xstop: Boolean; const opt: TNloptOpt;
  const tolg: Double; const kd: Integer; var nit, kit: Integer;
  const mit: Integer; var nfg: Integer; const mfg: Integer;
  var ntesx, ntesf: Integer; const mtesx, mtesf, ites, ires1, ires2: Integer;
  var irest, iters, iterm: Integer);

procedure Luksan_Pyrmc0(const nf: Integer; var n: Integer; const ix: PLInt;
  const g: PLFloat; const eps8, umax, gmax: Double; const rmax: Double;
  var iold, irest: Integer);

procedure Luksan_Pytrcd(const nf: Integer; const x: PLFloat; const ix: PLInt;
  const xo, g, go: PLFloat; var r__, f, fo, p, po, dmax__: Double;
  const kbf, kd: Integer; var ld, iters: Integer);

procedure Luksan_Pytrcg(const nf: Integer; var n: Integer; const ix: PLInt;
  const g: PLFloat; var umax, gmax: Double; const kbf: Integer;
  var iold: Integer);

procedure Luksan_Pytrcs(const nf: Integer; const x: PLFloat; const ix: PLInt;
  const xo, xl, xu, g, go, s: PLFloat; var ro, fp, fo: Double;
  const f: Double; var po, p: Double; var rmax: Double; const eta9: Double;
  const kbf: Integer);

implementation

{ The first element of column J of a columnwise stored N-by-M matrix. }
function Col(const a: PLFloat; const n, j: Integer): PLFloat; inline;
begin
  Result := @a[j * n];
end;

function Luksan_Mxvmax(const n: Integer; const x: PLFloat): Double;
var
  i: Integer;
  v: Double;
begin
  v := 0;
  for i := 0 to n - 1 do
    if Abs(x[i]) > v then
      v := Abs(x[i]);
  Result := v;
end;

procedure Luksan_Mxvine(const n: Integer; const ix: PLInt);
var
  i: Integer;
begin
  for i := 0 to n - 1 do
    ix[i] := Abs(ix[i]);
end;

{ A := A + ALF*X*TRANS(U) + BET*Y*TRANS(V), A stored columnwise. }
procedure Luksan_Mxdcmv(const n, m: Integer; const a: PLFloat; const alf: Double;
  const x: PLFloat; const u: PLFloat; const bet: Double; const y: PLFloat;
  const v: PLFloat);
var
  i, j, k: Integer;
  tempa, tempb: Double;
begin
  k := 0;
  for j := 1 to m do
    begin
      tempa := alf * u[j - 1];
      tempb := bet * v[j - 1];
      for i := 1 to n do
        a[k + i - 1] := a[k + i - 1] + tempa * x[i - 1] + tempb * y[i - 1];
      k := k + n;
    end;
end;

{ Y := X - Y with X and Y exchanged on exit (the two vectors are swapped). }
procedure Luksan_Mxvsav(const n: Integer; const x, y: PLFloat);
var
  i: Integer;
  temp: Double;
begin
  for i := 1 to n do
    begin
      temp := y[i - 1];
      y[i - 1] := x[i - 1] - y[i - 1];
      x[i - 1] := temp;
    end;
end;

procedure Luksan_Mxvlin(const n: Integer; const a: Double; const x: PLFloat;
  const b: Double; const y, z: PLFloat);
var
  i: Integer;
begin
  for i := 1 to n do
    z[i - 1] := a * x[i - 1] + b * y[i - 1];
end;

procedure Luksan_Mxdcmu(const n, m: Integer; const a: PLFloat;
  const alf: Double; const x, y: PLFloat);
var
  i, j, k: Integer;
  temp: Double;
begin
  k := 0;
  for j := 1 to m do
    begin
      temp := alf * y[j - 1];
      for i := 1 to n do
        a[k + i - 1] := a[k + i - 1] + temp * x[i - 1];
      k := k + n;
    end;
end;

procedure Luksan_Mxvdir(const n: Integer; const a: Double; const x, y, z: PLFloat);
var
  i: Integer;
begin
  for i := 1 to n do
    z[i - 1] := y[i - 1] + a * x[i - 1];
end;

procedure Luksan_Mxdcmd(const n, m: Integer; const a: PLFloat; const x: PLFloat;
  const alf: Double; const y, z: PLFloat);
var
  j: Integer;
begin
  Luksan_Mxvscl(n, alf, y, z);
  for j := 1 to m do
    Luksan_Mxvdir(n, x[j - 1], Col(a, n, j - 1), z, z);
end;

{ Backward part of the Strang formula for premultiplication of X by an
  implicit BFGS update. }
procedure Luksan_Mxdrcb(const n, m: Integer; const a, b: PLFloat;
  const u, v, x: PLFloat; const ix: PLInt; const job: Integer);
var
  i: Integer;
begin
  for i := 1 to m do
    begin
      v[i - 1] := u[i - 1] * Luksan_Mxudot(n, x, Col(a, n, i - 1), ix, job);
      Luksan_Mxudir(n, -v[i - 1], Col(b, n, i - 1), x, x, ix, job);
    end;
end;

{ Forward part of the Strang formula. }
procedure Luksan_Mxdrcf(const n, m: Integer; const a, b: PLFloat;
  const u, v, x: PLFloat; const ix: PLInt; const job: Integer);
var
  i: Integer;
  temp: Double;
begin
  for i := m downto 1 do
    begin
      temp := u[i - 1] * Luksan_Mxudot(n, x, Col(b, n, i - 1), ix, job);
      Luksan_Mxudir(n, v[i - 1] - temp, Col(a, n, i - 1), x, x, ix, job);
    end;
end;

{ Y := A*X for a rowwise stored M-by-N matrix A. }
procedure Luksan_Mxdrmm(const n, m: Integer; const a: PLFloat; const x, y: PLFloat);
var
  i, j, k: Integer;
  temp: Double;
begin
  k := 0;
  for j := 1 to m do
    begin
      temp := 0;
      for i := 1 to n do
        temp := temp + a[k + i - 1] * x[i - 1];
      y[j - 1] := temp;
      k := k + n;
    end;
end;

{ Shift of the columns of A and B and of the elements of U. }
procedure Luksan_Mxdrsu(const n, m: Integer; const a, b, u: PLFloat);
var
  i: Integer;
begin
  for i := m - 1 downto 1 do
    begin
      Luksan_Mxvcop(n, Col(a, n, i - 1), Col(a, n, i));
      Luksan_Mxvcop(n, Col(b, n, i - 1), Col(b, n, i));
      u[i] := u[i - 1];
    end;
end;

procedure Luksan_Mxucop(const n: Integer; const x, y: PLFloat;
  const ix: PLInt; const job: Integer);
var
  i: Integer;
begin
  if job = 0 then
    for i := 1 to n do
      y[i - 1] := x[i - 1]
  else if job > 0 then
    for i := 1 to n do
      begin
        if ix[i - 1] >= 0 then
          y[i - 1] := x[i - 1]
        else
          y[i - 1] := 0;
      end
  else
    for i := 1 to n do
      begin
        if ix[i - 1] <> -5 then
          y[i - 1] := x[i - 1]
        else
          y[i - 1] := 0;
      end;
end;

procedure Luksan_Mxudir(const n: Integer; const a: Double; const x, y, z: PLFloat;
  const ix: PLInt; const job: Integer);
var
  i: Integer;
begin
  if job = 0 then
    for i := 1 to n do
      z[i - 1] := y[i - 1] + a * x[i - 1]
  else if job > 0 then
    begin
      { The inactive components keep their previous value: the C code has no
        ELSE branch here, the index is simply skipped. }
      for i := 1 to n do
        if ix[i - 1] >= 0 then
          z[i - 1] := y[i - 1] + a * x[i - 1];
    end
  else
    for i := 1 to n do
      if ix[i - 1] <> -5 then
        z[i - 1] := y[i - 1] + a * x[i - 1];
end;

function Luksan_Mxvdot(const n: Integer; const x, y: PLFloat): Double;
var
  i: Integer;
  temp: Double;
begin
  temp := 0;
  for i := 1 to n do
    temp := temp + x[i - 1] * y[i - 1];
  Result := temp;
end;

function Luksan_Mxudot(const n: Integer; const x, y: PLFloat;
  const ix: PLInt; const job: Integer): Double;
var
  i: Integer;
  temp: Double;
begin
  temp := 0;
  if job = 0 then
    for i := 1 to n do
      temp := temp + x[i - 1] * y[i - 1]
  else if job > 0 then
    begin
      for i := 1 to n do
        if ix[i - 1] >= 0 then
          temp := temp + x[i - 1] * y[i - 1];
    end
  else
    begin
      for i := 1 to n do
        if ix[i - 1] <> -5 then
          temp := temp + x[i - 1] * y[i - 1];
    end;
  Result := temp;
end;

procedure Luksan_Mxuneg(const n: Integer; const x, y: PLFloat;
  const ix: PLInt; const job: Integer);
var
  i: Integer;
begin
  if job = 0 then
    for i := 1 to n do
      y[i - 1] := -x[i - 1]
  else if job > 0 then
    for i := 1 to n do
      begin
        if ix[i - 1] >= 0 then
          y[i - 1] := -x[i - 1]
        else
          y[i - 1] := 0;
      end
  else
    for i := 1 to n do
      begin
        if ix[i - 1] <> -5 then
          y[i - 1] := -x[i - 1]
        else
          y[i - 1] := 0;
      end;
end;

procedure Luksan_Mxuzer(const n: Integer; const x: PLFloat; const ix: PLInt;
  const job: Integer);
var
  i: Integer;
begin
  if job = 0 then
    Exit;
  for i := 1 to n do
    if ix[i - 1] < 0 then
      x[i - 1] := 0;
end;

procedure Luksan_Mxvcop(const n: Integer; const x, y: PLFloat);
var
  i: Integer;
begin
  for i := 1 to n do
    y[i - 1] := x[i - 1];
end;

procedure Luksan_Mxvdif(const n: Integer; const x, y, z: PLFloat);
var
  i: Integer;
begin
  for i := 1 to n do
    z[i - 1] := x[i - 1] - y[i - 1];
end;

procedure Luksan_Mxvneg(const n: Integer; const x, y: PLFloat);
var
  i: Integer;
begin
  for i := 1 to n do
    y[i - 1] := -x[i - 1];
end;

procedure Luksan_Mxvscl(const n: Integer; const a: Double; const x, y: PLFloat);
var
  i: Integer;
begin
  for i := 1 to n do
    y[i - 1] := a * x[i - 1];
end;

procedure Luksan_Mxvset(const n: Integer; const a: Double; const x: PLFloat);
var
  i: Integer;
begin
  for i := 1 to n do
    x[i - 1] := a;
end;

{ ------------------------------------------------------------------------- }
{ pssubs.c                                                                   }
{ ------------------------------------------------------------------------- }

{ Elimination of box constraint violations. }
procedure Luksan_Pcbs04(const nf: Integer; const x: PLFloat; const ix: PLInt;
  const xl, xu: PLFloat; const eps9: Double; const kbf: Integer);
var
  i, ixi: Integer;
  temp: Double;
begin
  if kbf <= 0 then
    Exit;
  for i := 1 to nf do
    begin
      temp := 1;
      ixi := Abs(ix[i - 1]);
      if ((ixi = 1) or (ixi = 3) or (ixi = 4))
        and (x[i - 1] <= xl[i - 1] + eps9 * Max(Abs(xl[i - 1]), temp)) then
        x[i - 1] := xl[i - 1];
      if ((ixi = 2) or (ixi = 3) or (ixi = 4))
        and (x[i - 1] >= xu[i - 1] - eps9 * Max(Abs(xu[i - 1]), temp)) then
        x[i - 1] := xu[i - 1];
    end;
end;

{ Extrapolation or interpolation for line search with directional
  derivatives. The C version jumps out of the NTYP loop through the label L1;
  here the loop is left with BREAK (the remaining trials are then skipped, as
  in C). }
procedure Luksan_Pnint1(const rl, ru, fl, fu, pl, pu: Double; var r__: Double;
  const mode, mtyp: Integer; var merr: Integer);
var
  a, b, c, d, den, dis, t: Double;
  ntyp: Integer;
  fail: Boolean;
begin
  a := 0;
  b := 0;
  den := 0;
  merr := 0;
  if mode <= 0 then
    Exit;
  if pl >= 0 then
    begin
      merr := 2;
      Exit;
    end
  else if ru <= rl then
    begin
      merr := 3;
      Exit;
    end;
  for ntyp := mtyp downto 1 do
    begin
      fail := False;
      if ntyp = 1 then
        begin
          { BISECTION }
          if mode = 1 then
            r__ := ru * 4
          else
            r__ := (rl + ru) * 0.5;
          Exit;
        end
      else if ntyp = mtyp then
        begin
          a := (fu - fl) / (pl * (ru - rl));
          b := pu / pl;
        end;
      if ntyp = 2 then
        den := (1 - a) * 2
      else if ntyp = 3 then
        den := 1 - b
      else if ntyp = 4 then
        begin
          c := b - a * 2 + 1;
          d := b - a * 3 + 2;
          dis := d * d - c * 3;
          if dis < 0 then
            fail := True
          else
            den := d + Sqrt(dis);
        end
      else if ntyp = 5 then
        begin
          dis := a * a - b;
          if dis < 0 then
            fail := True
          else
            begin
              den := a + Sqrt(dis);
              if den <= 0 then
                fail := True
              else
                begin
                  t := 1 / den;
                  den := 1 - b * (t * (t * t));
                end;
            end;
        end;
      if fail then
        Continue;
      if (mode = 1) and (den > 0) and (den < 1) then
        begin
          { EXTRAPOLATION ACCEPTED }
          r__ := rl + (ru - rl) / den;
          r__ := Max(r__, ru * 1.1);
          r__ := Min(r__, ru * 1e3);
          Exit;
        end
      else if (mode = 2) and (den > 1) then
        begin
          { INTERPOLATION ACCEPTED }
          r__ := rl + (ru - rl) / den;
          if rl = 0 then
            r__ := Max(r__, rl + (ru - rl) * 0.01)
          else
            r__ := Max(r__, rl + (ru - rl) * 0.1);
          r__ := Min(r__, rl + (ru - rl) * 0.9);
          Exit;
        end;
    end;
end;

{ Standard line search with directional derivatives.

  The routine evaluates the objective function itself in the calling code: it
  returns with ISYS=1 and KD=1, LD=-1 after having chosen the new stepsize R,
  and it resumes with ISYS=1 on the next call, when F and P are known. }
procedure Luksan_Ps1l01(var r__, rp, f, fo, fp, p, po, pp: Double;
  const minf, maxf, rmin, rmax, tols, tolp: Double;
  var par1, par2: Double;
  var kd, ld: Integer; const nit, kit: Integer;
  var nred: Integer; const mred: Integer; var maxst: Integer;
  const iest, inits: Integer; var iters: Integer;
  const kters, mes: Integer; var isys: Integer; const state: PPs1l01State);
var
  fl, fu, pl, rl, pu, ru: Double;
  mes1, mes2, mes3, mode, mtyp: Integer;
  merr, init1: Integer;
  rtemp: Double;
  l1, l2, l3, l5, l7, m1, m2, m3: Boolean;

  { Store the local state, set ISYS and return to the caller. }
  procedure Flush(const new_isys: Integer);
  begin
    state^.fl := fl;
    state^.fu := fu;
    state^.pl := pl;
    state^.rl := rl;
    state^.pu := pu;
    state^.ru := ru;
    state^.mes1 := mes1;
    state^.mes2 := mes2;
    state^.mes3 := mes3;
    state^.mode := mode;
    state^.mtyp := mtyp;
    isys := new_isys;
  end;

begin
  { RESTORE_STATE }
  fl := state^.fl;
  fu := state^.fu;
  pl := state^.pl;
  rl := state^.rl;
  pu := state^.pu;
  ru := state^.ru;
  mes1 := state^.mes1;
  mes2 := state^.mes2;
  mes3 := state^.mes3;
  mode := state^.mode;
  mtyp := state^.mtyp;

  if isys <> 1 then
    begin
      { INITIATION }
      mes1 := 2;
      mes2 := 2;
      mes3 := 2;
      iters := 0;
      if po >= 0 then
        begin
          r__ := 0;
          iters := -2;
          Flush(0);
          Exit;
        end;
      if rmax <= 0 then
        begin
          iters := 0;
          Flush(0);
          Exit;
        end;

      { INITIAL STEPSIZE SELECTION }
      if inits > 0 then
        rtemp := minf - f
      else if iest = 0 then
        rtemp := f - fp
      else
        rtemp := Max(f - fp, minf - f);
      init1 := Abs(inits);
      rp := 0;
      fp := fo;
      pp := po;
      if init1 = 0 then
        begin end { the stepsize is specified by the caller }
      else if (init1 = 1) or ((inits >= 1) and (iest = 0)) then
        r__ := 1
      else if init1 = 2 then
        r__ := Min(1, rtemp * 4 / po)
      else if init1 = 3 then
        r__ := Min(1, rtemp * 2 / po)
      else if init1 = 4 then
        r__ := rtemp * 2 / po;
      r__ := Max(r__, rmin);
      r__ := Min(r__, rmax);
      mode := 0;
      ru := 0;
      fu := fo;
      pu := po;
    end
  else
    begin
      { RESUME, THE FUNCTION VALUE AND THE DIRECTIONAL DERIVATIVE ARE KNOWN }
      if mode = 0 then
        begin
          par1 := p / po;
          par2 := f - fo;
        end;
      if iters <> 0 then
        begin
          Flush(0);
          Exit;
        end;
      if f <= minf then
        begin
          iters := 7;
          Flush(0);
          Exit;
        end;
      l1 := (r__ <= rmin) and (nit <> kit);
      l2 := r__ >= rmax;
      l3 := f - fo <= tols * r__ * po;
      l5 := (p >= tolp * po) or ((mes2 = 2) and (mode = 2));
      l7 := (mes2 <= 2) or (mode <> 0);
      m1 := False;
      m2 := False;
      m3 := l3;
      if mes3 >= 1 then
        begin
          m1 := (Abs(p) <= Abs(po) * 0.01) and (fo - f >= Abs(fo) * 9.9999999999999994e-12);
          l3 := l3 or m1;
        end;
      if mes3 >= 2 then
        begin
          m2 := (Abs(p) <= Abs(po) * 0.5)
            and (Abs(fo - f) <= Abs(fo) * 2.0000000000000001e-13);
          l3 := l3 or m2;
        end;
      maxst := 0;
      if l2 then
        maxst := 1;

      { TEST ON TERMINATION }
      if l1 and not l3 then
        begin
          iters := 0;
          Flush(0);
          Exit;
        end
      else if l2 and l3 and not l5 then
        begin
          iters := 7;
          Flush(0);
          Exit;
        end
      else if m3 and (mes1 = 3) then
        begin
          iters := 5;
          Flush(0);
          Exit;
        end
      else if l3 and l5 and l7 then
        begin
          iters := 4;
          Flush(0);
          Exit;
        end
      else if (kters < 0) or ((kters = 6) and l7) then
        begin
          iters := 6;
          Flush(0);
          Exit;
        end
      else if Abs(nred) >= mred then
        begin
          iters := -1;
          Flush(0);
          Exit;
        end
      else
        begin
          rp := r__;
          fp := f;
          pp := p;
          mode := Max(mode, 1);
          mtyp := Abs(mes);
          if f >= maxf then
            mtyp := 1;
        end;
      if mode = 1 then
        begin
          { INTERVAL CHANGE AFTER EXTRAPOLATION }
          rl := ru;
          fl := fu;
          pl := pu;
          ru := r__;
          fu := f;
          pu := p;
          if not l3 then
            begin
              nred := 0;
              mode := 2;
            end
          else if mes1 = 1 then
            mtyp := 1;
        end
      else
        begin
          { INTERVAL CHANGE AFTER INTERPOLATION }
          if not l3 then
            begin
              ru := r__;
              fu := f;
              pu := p;
            end
          else
            begin
              rl := r__;
              fl := f;
              pl := p;
            end;
        end;
    end;

  { L2: NEW STEPSIZE SELECTION (EXTRAPOLATION OR INTERPOLATION) }
  Luksan_Pnint1(rl, ru, fl, fu, pl, pu, r__, mode, mtyp, merr);
  if merr > 0 then
    begin
      iters := -merr;
      Flush(0);
      Exit;
    end
  else if mode = 1 then
    begin
      Dec(nred);
      r__ := Min(r__, rmax);
    end
  else if mode = 2 then
    Inc(nred);

  { THE NEW FUNCTION VALUE AND DIRECTIONAL DERIVATIVE ARE REQUESTED }
  kd := 1;
  ld := -1;
  Flush(1);
end;

{ Limited storage variable metric update in the product form. }
procedure Luksan_Pulsp3(const n: Integer; var m: Integer; const mf: Integer; const xm: PLFloat;
  const gr, xo, go: PLFloat; const r__, po: Double; var sig: Double;
  var iterh: Integer; const met3: Integer);
var
  a, b, aa, bb, ah, den, par, pom: Double;
begin
  if m >= mf then
    Exit;
  b := Luksan_Mxvdot(n, xo, go);
  if b <= 0 then
    begin
      iterh := 2;
      iterh := 0;
      Exit;
    end;
  Luksan_Mxdrmm(n, m, xm, go, gr);
  ah := Luksan_Mxvdot(n, go, go);
  aa := Luksan_Mxvdot(m, gr, gr);
  a := aa + ah * sig;

  { DETERMINATION OF THE PARAMETER SIG (SHIFT) }
  par := 1;
  pom := b / ah;
  if a > 0 then
    begin
      den := Luksan_Mxvdot(n, xo, xo);
      if met3 <= 4 then
        sig := Sqrt(Max(0, 1 - aa / a)) / (Sqrt(Max(0, 1 - b * b / (den * ah))) + 1) * pom
      else
        sig := Sqrt(Max(0, sig * ah / a)) / (Sqrt(Max(0, 1 - b * b / (den * ah))) + 1) * pom;
      sig := Max(sig, pom * 0.2);
      sig := Min(sig, pom * 0.8);
    end
  else
    sig := pom * 0.25;

  { COMPUTATION OF SHIFTED XO AND SHIFTED B }
  bb := b - ah * sig;
  Luksan_Mxvdir(n, -sig, go, xo, xo);

  { BFGS-BASED SHIFTED BFGS UPDATE }
  pom := 1;
  Luksan_Mxdcmu(n, m, xm, -1 / bb, xo, gr);
  Luksan_Mxvscl(n, Sqrt(par / bb), xo, Col(xm, n, m));
  Inc(m);
  iterh := 0;
end;

{ Rank-two limited-storage variable-metric method in the product form.
  (Also used for the rank-one variant selected by MET5=1.) }
procedure Luksan_Pulvp3(const n, m: Integer; const xm: PLFloat;
  const xr, gr, s, so, xo, go: PLFloat; const r__, po: Double;
  var sig: Double; var iterh: Integer;
  const met2, met3, met5: Integer);
var
  a, b, aa, bb, cc, ah, den, par, pom, zet: Double;
  temp: Double;
begin
  zet := sig;

  { COMPUTATION OF B }
  b := Luksan_Mxvdot(n, xo, go);
  if b <= 0 then
    begin
      iterh := 2;
      iterh := 0;
      Exit;
    end;

  { COMPUTATION OF GR=TRANS(XM)*GO, XR=TRANS(XM)*H**(-1)*XO AND
    S=H**(-1)*XO, SO=(H-SIGMA*I)*H**(-1)*XO. }
  Luksan_Mxdrmm(n, m, xm, go, gr);
  Luksan_Mxvscl(n, r__, s, s);
  Luksan_Mxdrmm(n, m, xm, s, xr);
  Luksan_Mxvdir(n, -sig, s, xo, so);
  ah := Luksan_Mxvdot(n, go, go);
  aa := Luksan_Mxvdot(m, gr, gr);
  bb := Luksan_Mxvdot(m, gr, xr);
  cc := Luksan_Mxvdot(m, xr, xr);
  a := aa + ah * sig;

  { DETERMINATION OF THE PARAMETER SIG (SHIFT) }
  pom := b / ah;
  if a > 0 then
    begin
      den := Luksan_Mxvdot(n, xo, xo);
      if met3 <= 4 then
        sig := Sqrt(Max(0, 1 - aa / a)) / (Sqrt(Max(0, 1 - b * b / (den * ah))) + 1) * pom
      else
        sig := Sqrt(Max(0, sig * ah / a)) / (Sqrt(Max(0, 1 - b * b / (den * ah))) + 1) * pom;
      sig := Max(sig, pom * 0.2);
      sig := Min(sig, pom * 0.8);
    end
  else
    sig := pom * 0.25;

  { COMPUTATION OF SHIFTED XO AND SHIFTED B }
  b := b - ah * sig;
  Luksan_Mxvdir(n, -sig, go, xo, xo);

  { COMPUTATION OF THE PARAMETER RHO (CORRECTION) }
  if met2 <= 1 then
    par := 1
  else if met2 = 2 then
    par := sig * ah / b
  else if met2 = 3 then
    par := Sqrt(1 - aa / a)
  else if met2 = 4 then
    par := Sqrt(Sqrt(1 - aa / a) * (sig * ah / b))
  else
    par := zet / (zet + sig);

  { COMPUTATION OF THE PARAMETER THETA (BFGS) }
  temp := Sqrt(par * b / cc);
  if bb < 0 then
    pom := -temp
  else
    pom := temp;

  { COMPUTATION OF Q AND P }
  if met5 = 1 then
    begin
      { RANK ONE UPDATE OF XM }
      Luksan_Mxvdir(m, pom, xr, gr, xr);
      Luksan_Mxvlin(n, par, xo, pom, so, s);
      Luksan_Mxdcmu(n, m, xm, -1 / (par * b + pom * bb), s, xr);
    end
  else
    begin
      { RANK TWO UPDATE OF XM }
      Luksan_Mxvdir(n, par / pom - bb / b, xo, so, s);
      Luksan_Mxdcmv(n, m, xm, -1 / b, xo, gr, -1 / cc, s, xr);
    end;
  iterh := 0;
end;

{ New simple bounds are added to the active set. }
procedure Luksan_Pyadc0(const nf: Integer; var n: Integer; const x: PLFloat;
  const ix: PLInt; const xl, xu: PLFloat; var inew: Integer);
var
  i, ii, ixi: Integer;
begin
  n := nf;
  inew := 0;
  for i := 1 to nf do
    begin
      ii := ix[i - 1];
      ixi := Abs(ii);
      if ixi >= 5 then
        ix[i - 1] := -ixi
      else if ((ixi = 1) or (ixi = 3) or (ixi = 4)) and (x[i - 1] <= xl[i - 1]) then
        begin
          x[i - 1] := xl[i - 1];
          if ixi = 4 then
            ix[i - 1] := -3
          else
            ix[i - 1] := -ixi;
          Dec(n);
          if ii > 0 then
            Inc(inew);
        end
      else if ((ixi = 2) or (ixi = 3) or (ixi = 4)) and (x[i - 1] >= xu[i - 1]) then
        begin
          x[i - 1] := xu[i - 1];
          if ixi = 3 then
            ix[i - 1] := -4
          else
            ix[i - 1] := -ixi;
          Dec(n);
          if ii > 0 then
            Inc(inew);
        end;
    end;
end;

{ Termination criteria and test on restart. The relative-change test on the
  variables (DMAX <= TOLX) is passed in through XSTOP, because it needs the
  NLopt stopping structure.
  Note: the C code performs the `nit <= 0` initialisation of FO before the
  forced-stop test, so FO is updated even when the run is interrupted here. }
procedure Luksan_Pyfut1(const n: Integer; const f: Double; var fo: Double;
  const umax, gmax: Double; const xstop: Boolean; const opt: TNloptOpt;
  const tolg: Double; const kd: Integer; var nit, kit: Integer;
  const mit: Integer; var nfg: Integer; const mfg: Integer;
  var ntesx, ntesf: Integer; const mtesx, mtesf, ites, ires1, ires2: Integer;
  var irest, iters, iterm: Integer);
var
  skip: Boolean;
begin
  if iterm < 0 then
    Exit;
  skip := False;
  if ites > 0 then
    begin
      if iters = 0 then
        skip := True;
    end
  else
    skip := True;
  if not skip then
    begin
      if nit <= 0 then
        fo := f + Min(Sqrt(Abs(f)), Abs(f) / 10);
      if opt.Stop_Forced then
        begin
          iterm := -999;
          Exit;
        end;
      if f <= opt.Minf_Max then
        begin
          iterm := 3;
          Exit;
        end;
      if kd > 0 then
        if (gmax <= tolg) and (umax <= tolg) then
          begin
            iterm := 4;
            Exit;
          end;
      if nit <= 0 then
        begin
          ntesx := 0;
          ntesf := 0;
        end;
      if xstop then
        begin
          iterm := 1;
          Inc(ntesx);
          if ntesx >= mtesx then
            Exit;
        end
      else
        ntesx := 0;
      if opt.Stop_Ftol(f, fo) then
        begin
          iterm := 2;
          Inc(ntesf);
          if ntesf >= mtesf then
            Exit;
        end
      else
        ntesf := 0;
    end;
  { L1 }
  if nit >= mit then
    begin
      iterm := 11;
      Exit;
    end;
  if opt.Stop_Evals then
    begin
      iterm := 12;
      Exit;
    end;
  if nfg >= mfg then
    begin
      iterm := 13;
      Exit;
    end;
  iterm := 0;
  if (n > 0) and (nit - kit >= ires1 * n + ires2) then
    irest := Max(irest, 1);
  Inc(nit);
end;

{ An old simple bound is removed from the active set. }
procedure Luksan_Pyrmc0(const nf: Integer; var n: Integer; const ix: PLInt;
  const g: PLFloat; const eps8, umax, gmax: Double; const rmax: Double;
  var iold, irest: Integer);
var
  i, ixi: Integer;
  stop: Boolean;
begin
  if (n <> 0) and (rmax <= 0) then
    Exit;
  if umax <= eps8 * gmax then
    Exit;
  iold := 0;
  stop := False;
  for i := 1 to nf do
    begin
      ixi := ix[i - 1];
      if ixi >= 0 then
        { the bound is not active }
      else if ixi <= -5 then
        { the variable is fixed }
      else if ((ixi = -1) or (ixi = -3)) and (-g[i - 1] <= 0) then
        { the multiplier has the wrong sign }
      else if ((ixi = -2) or (ixi = -4)) and (g[i - 1] <= 0) then
        { the multiplier has the wrong sign }
      else
        begin
          Inc(iold);
          ix[i - 1] := Min(Abs(ix[i - 1]), 3);
          if rmax = 0 then
            begin
              stop := True;
              Break;
            end;
        end;
    end;
  if stop then
    begin
      { L2 }
      if iold > 1 then
        irest := Max(irest, 1);
      Exit;
    end;
  if iold > 1 then
    irest := Max(irest, 1);
end;

{ Vectors of variables difference and gradients difference are computed and
  scaled and reduced. The test value DMAX is determined. }
procedure Luksan_Pytrcd(const nf: Integer; const x: PLFloat; const ix: PLInt;
  const xo, g, go: PLFloat; var r__, f, fo, p, po, dmax__: Double;
  const kbf, kd: Integer; var ld, iters: Integer);
var
  i: Integer;
begin
  if iters > 0 then
    begin
      Luksan_Mxvdif(nf, x, xo, xo);
      Luksan_Mxvdif(nf, g, go, go);
      po := r__ * po;
      p := r__ * p;
    end
  else
    begin
      f := fo;
      p := po;
      Luksan_Mxvsav(nf, x, xo);
      Luksan_Mxvsav(nf, g, go);
      ld := kd;
    end;
  dmax__ := 0;
  for i := 1 to nf do
    begin
      if kbf > 0 then
        if ix[i - 1] < 0 then
          begin
            xo[i - 1] := 0;
            go[i - 1] := 0;
            Continue;
          end;
      dmax__ := Max(dmax__, Abs(xo[i - 1]) / Max(Abs(x[i - 1]), 1));
    end;
end;

{ Gradient of the objective function is scaled and reduced. The test values
  GMAX and UMAX are computed. }
procedure Luksan_Pytrcg(const nf: Integer; var n: Integer; const ix: PLInt;
  const g: PLFloat; var umax, gmax: Double; const kbf: Integer;
  var iold: Integer);
var
  i: Integer;
  temp: Double;
begin
  if kbf > 0 then
    begin
      gmax := 0;
      umax := 0;
      iold := 0;
      for i := 1 to nf do
        begin
          temp := g[i - 1];
          if ix[i - 1] >= 0 then
            gmax := Max(gmax, Abs(temp))
          else if ix[i - 1] <= -5 then
            { the variable is fixed }
          else if ((ix[i - 1] = -1) or (ix[i - 1] = -3)) and (umax + temp >= 0) then
            { the multiplier has the wrong sign }
          else if ((ix[i - 1] = -2) or (ix[i - 1] = -4)) and (umax - temp >= 0) then
            { the multiplier has the wrong sign }
          else
            begin
              iold := i;
              umax := Abs(temp);
            end;
        end;
    end
  else
    begin
      umax := 0;
      gmax := Luksan_Mxvmax(nf, g);
    end;
  n := nf;
end;

{ Scaled and reduced direction vector is back transformed. Vectors X, G and
  values F, P are saved. }
procedure Luksan_Pytrcs(const nf: Integer; const x: PLFloat; const ix: PLInt;
  const xo, xl, xu, g, go, s: PLFloat; var ro, fp, fo: Double;
  const f: Double; var po, p: Double; var rmax: Double; const eta9: Double;
  const kbf: Integer);
var
  i: Integer;
begin
  fp := fo;
  ro := 0;
  fo := f;
  po := p;
  Luksan_Mxvcop(nf, x, xo);
  Luksan_Mxvcop(nf, g, go);
  if kbf <= 0 then
    Exit;
  for i := 1 to nf do
    begin
      if ix[i - 1] < 0 then
        s[i - 1] := 0
      else
        begin
          if (ix[i - 1] = 1) or (ix[i - 1] >= 3) then
            if s[i - 1] < -1 / eta9 then
              rmax := Min(rmax, (xl[i - 1] - x[i - 1]) / s[i - 1]);
          if (ix[i - 1] = 2) or (ix[i - 1] >= 3) then
            if s[i - 1] > 1 / eta9 then
              rmax := Min(rmax, (xu[i - 1] - x[i - 1]) / s[i - 1]);
        end;
    end;
end;

end.

