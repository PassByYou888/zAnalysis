{*******************************************************************************
 * Z.Learn.NLOPT.Luksan_PNET - NLOPT_LD_TNEWTON and its three variants         *
 *                                                                            *
 * Faithful port of src\algs\luksan\pnet.c (NLopt 2.8.0): the box constrained  *
 * limited-memory variable metric method based on the Strang recurrences, with *
 * the direction obtained from a conjugate gradient inner loop instead of the  *
 * two-column BFGS recursion used by plis.c.                                  *
 *                                                                            *
 * The four NLopt numbers differ only in the two switches that optimize.c      *
 * derives from the algorithm identifier:                                     *
 *                                                                            *
 *   LD_TNEWTON                    mos1 = 1, mos2 = 1                          *
 *   LD_TNEWTON_RESTART            mos1 = 2, mos2 = 1                          *
 *   LD_TNEWTON_PRECOND            mos1 = 1, mos2 = 2                          *
 *   LD_TNEWTON_PRECOND_RESTART    mos1 = 2, mos2 = 2                          *
 *                                                                            *
 * mos1 > 1 restarts with a steepest descent direction instead of the Newton    *
 * direction, mos2 > 1 applies the limited-memory BFGS preconditioner through  *
 * the Strang formula (MXDRCB/MXDRCF on the stored pairs).                     *
 *                                                                            *
 * Differences from plis.c that are reproduced here on purpose:                *
 *  - the gradient is negated with MXVNEG (no projection), not MXUNEG;         *
 *  - the restart of the direction determination uses a conjugate gradient     *
 *    loop with an inexact-solution exit (NRED > NF+3), not the two-column      *
 *    recursion with MXDRSU;                                                   *
 *  - the inner loop restores F from FO after each trial evaluation of the     *
 *    quadratic model, because only the gradient of that trial point is used;  *
 *  - L11075 does not call MXVINE, so the negative bound marks written by      *
 *    PYRMC0 survive into the next PYADC0 (plis.c does call MXVINE there);     *
 *  - the default TOLG is 1e-8, not 1e-6 (an explicit change in pnet.c);       *
 *  - MFG is left unlimited (INT_MAX): pnet.c never passes stop->maxeval        *
 *    to the NFG test, so the evaluation budget is enforced only through the   *
 *    stop structure inside PYFUT1.                                            *
 *******************************************************************************}

unit Z.Learn.NLOPT.Luksan_PNET;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{ Z.Define.inc ends by turning pointer math off, and this unit indexes raw
  pointers (PLFloat / PDouble arguments), so the feature is switched back
  on after the include. }
{$POINTERMATH ON}

interface

uses
  SysUtils, Math, Z.Core, Z.Learn.Type_LIB,
  Z.Learn.NLOPT.Types, Z.Learn.NLOPT, Z.Learn.NLOPT.Luksan_Subs;

{ Minimizes opt's objective with PNET (mos1/mos2 as in the table above) from x,
  writing the best value found to minf. }
function Luksan_Pnet_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double; const mos1, mos2: Integer): TNloptResult;

function NLOpt_TNEWTON_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;
function NLOpt_TNEWTON_Restart_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;
function NLOpt_TNEWTON_Precond_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;
function NLOpt_TNEWTON_Precond_Restart_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;

implementation

{ The value of MEMAVAIL in luksan.h. }
const
  Luksan_Mem_Avail = 1310720;

function Max2(const a, b: Double): Double; inline;
begin
  if a > b then
    Result := a
  else
    Result := b;
end;

function Min2(const a, b: Double): Double; inline;
begin
  if a < b then
    Result := a
  else
    Result := b;
end;

{ The C code divides by quantities that can vanish in principle (NIT before the
  first iteration, the squared norm of the conjugate gradient residual) and lets
  IEEE arithmetic produce an infinity or a NaN.  Z.Core masks the floating point
  exceptions at unit initialisation, so a plain division reproduces that
  behaviour bit for bit and no guard is written here: substituting a reciprocal
  would change eta0/q into eta0*(1/q), which differs by one unit in the last
  place and was measured to shift the whole trajectory by about 1e-13 on the
  Rosenbrock cases. }

{ ------------------------------------------------------------------------- }
{ The algorithm itself (pnet_ in C).                                          }
{ The C code jumps backwards to five labels; the same control flow is         }
{ reproduced here with one outer cycle (the termination test), one inner      }
{ cycle (the direction determination, re-entered on a restart) and one cycle  }
{ for the conjugate gradient itself plus one for the line search.             }
{ ------------------------------------------------------------------------- }
procedure Luksan_Pnet_(const nf: Integer; const nb: Integer; const x: PLFloat;
  const ix: PLInt; const xl, xu, gf, gn, s, xo, go, xs, gs, xm, gm,
  u1, u2: PLFloat; var xmax: Double; var tolx, tolf, tolb, tolg: Double;
  const opt: TNloptOpt; var minf_est: Double; var gmax: Double; var f: Double;
  var mit, mfv, mfg: Integer; var iest: Integer;
  const mos1, mos2: Integer; const mf: Integer;
  var iterm: Integer; var stat: TLuksanStat);
var
  a, b, p, r__, fo, fp, po, pp, ro, rp: Double;
  kd, ld, kbf, mes, kit, n, mx, ites, inew, mmx: Integer;
  alf, par, rho, eps: Double;
  alf1, alf2, eta0, eta9, par1, par2, rho1, rho2, eps8, eps9: Double;
  mred, iold, nred: Integer;
  maxf, dmax__, gnorm, snorm, told: Double;
  rmin, rmax, umax, tolp, tols: Double;
  isys: Integer;
  ires1, ires2: Integer;
  iterd, mtesf, ntesf: Integer;
  iters, irest, inits, kters, maxst: Integer;
  mtesx, ntesx: Integer;
  state: TPs1l01State;
  finished, xstop, steepest: Boolean;
  i: Integer;
begin
  { INITIATION }
  kbf := 0;
  if nb > 0 then
    kbf := 2;
  stat.nres := 0;
  stat.ndec := 0;
  stat.nin := 0;
  stat.nit := 0;
  stat.nfg := 0;
  stat.nfh := 0;
  isys := 0;
  ites := 1;
  mtesx := 2;
  mtesf := 2;
  inits := 2;
  iterm := 0;
  iterd := 0;
  iters := 2;
  kters := 3;
  irest := 0;
  ires1 := 999;
  ires2 := 0;
  mred := 10;
  mes := 4;
  eps := 0.8;
  eta0 := 1e-15;
  eta9 := 1e120;
  eps8 := 1.0;
  eps9 := 1e-8;
  alf1 := 1e-10;
  alf2 := 1e10;
  rmax := eta9;
  dmax__ := eta9;
  maxf := 1e20;
  if iest <= 0 then
    minf_est := NegInfinity;
  if iest > 0 then
    iest := 1;
  if xmax <= 0 then
    xmax := 1e16;
  if tolx <= 0 then
    tolx := 1e-16;
  if tolf <= 0 then
    tolf := 1e-14;
  if tolg <= 0 then
    tolg := 1e-8;
  { TOLB is not used by this algorithm: the stopval test lives in PYFUT1, which
    reads the bound straight from the option object. }
  told := 1e-4;
  tols := 1e-4;
  tolp := 0.9;
  if mit <= 0 then
    mit := High(Integer);
  if mfv <= 0 then
    mfv := High(Integer);
  if mfg <= 0 then
    mfg := High(Integer);
  kd := 1;
  ld := -1;
  kit := -(ires1 * nf + ires2);
  fo := minf_est;
  { The C code reads MX before assigning it on the first pass through the
    preconditioner branch; the Fortran original starts at zero and a zero count
    is the only reading that makes the branch coherent ("no stored pair yet,
    hence B = 0"). }
  mx := 0;
  { N is an output of PYADC0 (it starts with *n = *nf), so the initial value is
    irrelevant; it is set here only to keep the variable defined. }
  n := nf;
  ntesx := 0;
  ntesf := 0;
  umax := 0;
  gmax := 0;
  p := 0;
  r__ := 0;
  rp := 0;
  pp := 0;
  par1 := 0;
  par2 := 0;
  maxst := 0;
  iold := 0;
  inew := 0;
  xstop := False;
  steepest := False;
  state.fl := 0;
  state.fu := 0;
  state.pl := 0;
  state.rl := 0;
  state.pu := 0;
  state.ru := 0;
  state.mes1 := 2;
  state.mes2 := 2;
  state.mes3 := 2;
  state.mode := 0;
  state.mtyp := 4;

  { INITIAL OPERATIONS WITH SIMPLE BOUNDS }
  if kbf > 0 then
    begin
      for i := 1 to nf do
        begin
          if ((ix[i - 1] = 3) or (ix[i - 1] = 4)) and (xu[i - 1] <= xl[i - 1]) then
            begin
              xu[i - 1] := xl[i - 1];
              ix[i - 1] := 5;
            end
          else if (ix[i - 1] = 5) or (ix[i - 1] = 6) then
            begin
              xl[i - 1] := x[i - 1];
              xu[i - 1] := x[i - 1];
              ix[i - 1] := 5;
            end;
        end;
      Luksan_Pcbs04(nf, x, ix, xl, xu, eps9, kbf);
      Luksan_Pyadc0(nf, n, x, ix, xl, xu, inew);
    end;

  f := opt.Eval(x, gf);
  if opt.Stop_Time then
    begin
      iterm := 100;
      Exit;
    end;
  ld := kd;

  finished := False;
  while not finished do
    begin
      { L11020: TEST ON TERMINATION }
      { PYTRCG writes N back as NF, so passing the working dimension variable
        here is exactly what the C code does with *nf. }
      Luksan_Pytrcg(nf, n, ix, gf, umax, gmax, kbf, iold);
      Luksan_Mxvcop(nf, gf, gn);
      Luksan_Pyfut1(nf, f, fo, umax, gmax, xstop, opt, tolg, kd, stat.nit,
        kit, mit, stat.nfg, mfg, ntesx, ntesf, mtesx, mtesf, ites, ires1,
        ires2, irest, iters, iterm);
      if iterm <> 0 then
        Break;
      if opt.Stop_Time then
        begin
          iterm := 100;
          Break;
        end;
      if kbf > 0 then
        begin
          Luksan_Pyrmc0(nf, n, ix, gn, eps8, umax, gmax, rmax, iold, irest);
          if umax > eps8 * gmax then
            irest := Max(irest, 1);
        end;
      Luksan_Mxvcop(nf, x, xo);

      { L11040: DIRECTION DETERMINATION }
      repeat
        steepest := False;
        if irest <> 0 then
          begin
            if kit < stat.nit then
              begin
                mx := 0;
                Inc(stat.nres);
                kit := stat.nit;
              end
            else
              begin
                iterm := -10;
                if iters < 0 then
                  iterm := iters - 5;
                finished := True;
                Break;
              end;
            if mos1 > 1 then
              steepest := True;
          end;

        if steepest then
          begin
            { RESTART WITH THE STEEPEST DESCENT DIRECTION.  Note that the plain
              MXVNEG is used here, without the bound projection. }
            Luksan_Mxvneg(nf, gn, s);
            gnorm := Sqrt(Luksan_Mxudot(nf, gn, gn, ix, kbf));
            snorm := gnorm;
          end
        else
          begin
            rho1 := Luksan_Mxudot(nf, gn, gn, ix, kbf);
            gnorm := Sqrt(rho1);
            par := Min2(eps, Sqrt(gnorm));
            if par > 0.01 then
              par := Min2(par, 1 / stat.nit);
            par := par * par;

            { CG INITIATION }
            rho := rho1;
            snorm := 0;
            Luksan_Mxvset(nf, 0, s);
            Luksan_Mxvneg(nf, gn, gs);
            Luksan_Mxvcop(nf, gs, xs);
            if mos2 > 1 then
              begin
                if mx = 0 then
                  b := 0
                else
                  b := Luksan_Mxudot(nf, xm, gm, ix, kbf);
                if b > 0 then
                  begin
                    u1[0] := 1 / b;
                    Luksan_Mxdrcb(nf, mx, xm, gm, u1, u2, xs, ix, kbf);
                    a := Luksan_Mxudot(nf, gm, gm, ix, kbf);
                    if a > 0 then
                      Luksan_Mxvscl(nf, b / a, xs, xs);
                    Luksan_Mxdrcf(nf, mx, xm, gm, u1, u2, xs, ix, kbf);
                    { The C code keeps the value of A for the update inside the
                      conjugate gradient loop below. }
                  end
                else
                  a := 0;
              end
            else
              begin
                a := 0;
                b := 0;
              end;
            rho := Luksan_Mxudot(nf, gs, xs, ix, kbf);
            mmx := nf + 3;
            nred := 0;

            { L12520: THE CONJUGATE GRADIENT LOOP }
            while True do
              begin
                Inc(nred);
                if nred > mmx then
                  Break;
                fo := f;
                pp := Sqrt(eta0 / Luksan_Mxudot(nf, xs, xs, ix, kbf));
                ld := 0;
                Luksan_Mxudir(nf, pp, xs, xo, x, ix, kbf);
                f := opt.Eval(x, gf);
                ld := kd;
                Luksan_Mxvdif(nf, gf, gn, go);
                { Only the gradient of the trial point is used; the objective
                  value of that point is discarded. }
                f := fo;
                Luksan_Mxvscl(nf, 1 / pp, go, go);
                alf := Luksan_Mxudot(nf, xs, go, ix, kbf);
                if alf <= 1 / eta9 then
                  begin
                    { CG FAILS: the matrix is not positive definite. }
                    if nred = 1 then
                      begin
                        Luksan_Mxvneg(nf, gn, s);
                        snorm := gnorm;
                      end;
                    iterd := 0;
                    Break;
                  end;
                iterd := 2;

                { CG STEP }
                alf := rho / alf;
                Luksan_Mxudir(nf, alf, xs, s, s, ix, kbf);
                Luksan_Mxudir(nf, -alf, go, gs, gs, ix, kbf);
                rho2 := Luksan_Mxudot(nf, gs, gs, ix, kbf);
                snorm := Sqrt(Luksan_Mxudot(nf, s, s, ix, kbf));
                if rho2 <= par * rho1 then
                  Break;
                if nred >= mmx then
                  Break;
                if mos2 > 1 then
                  begin
                    if b > 0 then
                      begin
                        Luksan_Mxvcop(nf, gs, go);
                        Luksan_Mxdrcb(nf, mx, xm, gm, u1, u2, go, ix, kbf);
                        if a > 0 then
                          Luksan_Mxvscl(nf, b / a, go, go);
                        Luksan_Mxdrcf(nf, mx, xm, gm, u1, u2, go, ix, kbf);
                        rho2 := Luksan_Mxudot(nf, gs, go, ix, kbf);
                        alf := rho2 / rho;
                        Luksan_Mxudir(nf, alf, xs, go, xs, ix, kbf);
                      end
                    else
                      begin
                        alf := rho2 / rho;
                        Luksan_Mxudir(nf, alf, xs, gs, xs, ix, kbf);
                      end;
                  end
                else
                  begin
                    alf := rho2 / rho;
                    Luksan_Mxudir(nf, alf, xs, gs, xs, ix, kbf);
                  end;
                rho := rho2;
              end;
          end;

        { L12550 and L12560: END OF THE DIRECTION DETERMINATION }
        Luksan_Mxvcop(nf, xo, x);
        Luksan_Mxvcop(nf, gn, gf);
        if kd > 0 then
          p := Luksan_Mxudot(nf, gn, s, ix, kbf);
        if iterd < 0 then
          iterm := iterd
        else
          begin
            { TEST ON DESCENT DIRECTION }
            if snorm <= 0 then
              irest := Max(irest, 1)
            else if p + told * gnorm * snorm <= 0 then
              irest := 0
            else
              irest := Max(irest, 1);
            if irest = 0 then
              begin
                { PREPARATION OF LINE SEARCH }
                nred := 0;
                rmin := alf1 * gnorm / snorm;
                rmax := Min2(alf2 * gnorm / snorm, xmax / snorm);
              end;
          end;
        ld := kd;
        if iterm <> 0 then
          begin
            finished := True;
            Break;
          end;
        if opt.Stop_Time then
          begin
            iterm := 100;
            finished := True;
            Break;
          end;
        if irest <> 0 then
          Continue;

        Luksan_Pytrcs(nf, x, ix, xo, xl, xu, gf, go, s, ro, fp, fo, f, po, p,
          rmax, eta9, kbf);
        if rmax = 0 then
          Break;

        { L11060: STEPSIZE SELECTION }
        repeat
          Luksan_Ps1l01(r__, rp, f, fo, fp, p, po, pp, minf_est, maxf, rmin,
            rmax, tols, tolp, par1, par2, kd, ld, stat.nit, kit, nred, mred,
            maxst, iest, inits, iters, kters, mes, isys, @state);
          if isys = 0 then
            Break;
          Luksan_Mxudir(nf, r__, s, xo, x, ix, kbf);
          Luksan_Pcbs04(nf, x, ix, xl, xu, eps9, kbf);
          f := opt.Eval(x, gf);
          ld := kd;
          p := Luksan_Mxudot(nf, gf, s, ix, kbf);
        until False;

        { L11064 }
        if iters <= 0 then
          begin
            r__ := 0;
            f := fo;
            p := po;
            Luksan_Mxvcop(nf, xo, x);
            Luksan_Mxvcop(nf, go, gf);
            irest := Max(irest, 1);
            ld := kd;
            Continue;
          end;
        Luksan_Pytrcd(nf, x, ix, xo, gf, go, r__, f, fo, p, po, dmax__, kbf,
          kd, ld, iters);
        xstop := opt.Stop_DX(x, xo);
        if mos2 > 1 then
          begin
            Inc(mx);
            if mx > mf then
              mx := mf;
            Luksan_Mxdrsu(nf, mx, xm, gm, u1);
            Luksan_Mxvcop(nf, xo, xm);
            Luksan_Mxvcop(nf, go, gm);
          end;
        Break;
      until False;

      { L11075 }
      if finished then
        Break;
      if kbf > 0 then
        begin
          Luksan_Pyadc0(nf, n, x, ix, xl, xu, inew);
          if inew > 0 then
            irest := Max(irest, 1);
        end;
    end;
end;

{ ------------------------------------------------------------------------- }
{ The NLopt wrapper (luksan_pnet in C).                                       }
{ ------------------------------------------------------------------------- }
function Luksan_Pnet_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double; const mos1, mos2: Integer): TNloptResult;
var
  n, i, mf, mfv, mfg, mit, iest, iterm: Integer;
  ix: array of Integer;
  work: TLVec;
  ixl, ixu, igf, ign, is_, ixo, igo, ixs, igs, ixm, igm, iu1, iu2: Integer;
  lsz, ksz, wlen: Integer;
  gmax, minf_est, xmax, tolg, tolb: Double;
  tolx, tolf: Double;
  stat: TLuksanStat;
  lbu, ubu: Boolean;
  done: Boolean;
begin
  n := opt.N;
  if n < 1 then
    Exit(NLOPT_INVALID_ARGS);
  SetLength(ix, n);

  { The C code modifies stop->xtol_rel and stop->ftol_rel in place when they
    are non-positive (1e-16 and 1e-14); the same is done here on the option
    object so that STOP_DX and STOP_FTOL see the same values. }
  if opt.Get_Xtol_Rel <= 0 then
    opt.Set_Xtol_Rel(1e-16);
  if opt.Get_Ftol_Rel <= 0 then
    opt.Set_Ftol_Rel(1e-14);

  { Subspace dimension: the vector storage parameter, or a default derived from
    the available memory. }
  mf := opt.Vector_Storage;
  if mf <= 0 then
    begin
      mf := Max(Luksan_Mem_Avail div n, 10);
      if (opt.Max_Eval > 0) and (opt.Max_Eval <= mf) then
        mf := Max(opt.Max_Eval, 1);
    end;

  lsz := Max(n, n * mf);
  ksz := Max(n, mf);
  wlen := n * 9 + lsz * 2 + ksz * 2;

  done := False;
  repeat
    try
      SetLength(work, wlen);
      for i := 0 to High(work) do
        work[i] := 0;
      done := True;
    except
      on EOutOfMemory do
        begin
          if mf > 0 then
            begin
              mf := 0;   { allocate the minimum, as the C code retries }
              lsz := Max(n, n * mf);
              ksz := Max(n, mf);
              wlen := n * 9 + lsz * 2 + ksz * 2;
            end
          else
            Exit(NLOPT_OUT_OF_MEMORY);
        end;
    end;
  until done;

  ixl := 0;
  ixu := ixl + n;
  igf := ixu + n;
  ign := igf + n;
  is_ := ign + n;
  ixo := is_ + n;
  igo := ixo + n;
  ixs := igo + n;
  igs := ixs + n;
  ixm := igs + n;
  igm := ixm + lsz;
  iu1 := igm + lsz;
  iu2 := iu1 + ksz;

  { Bound types, as the C wrapper derives them from LB and UB. }
  for i := 0 to n - 1 do
    begin
      lbu := opt.Lower_Bounds_Ptr[i] <= -0.99 * Infinity;
      ubu := opt.Upper_Bounds_Ptr[i] >= 0.99 * Infinity;
      if lbu then
        begin
          if ubu then
            ix[i] := 0
          else
            ix[i] := 2;
        end
      else if ubu then
        ix[i] := 1
      else if opt.Lower_Bounds_Ptr[i] = opt.Upper_Bounds_Ptr[i] then
        ix[i] := 5
      else
        ix[i] := 3;
      work[ixl + i] := opt.Lower_Bounds_Ptr[i];
      work[ixu + i] := opt.Upper_Bounds_Ptr[i];
    end;

  { The C wrapper zeroes one flat slice that starts at XO and is MAX2(n,n*MF)
    elements long, which also reaches into GO, XS, GS and the beginning of XM;
    the whole work array is zeroed here instead.  Nothing else in that array is
    read before being written, so the two initialisations are equivalent. }
  xmax := 0;
  tolg := 0;
  iest := 0;
  mit := 0;
  mfv := opt.Max_Eval;
  { pnet.c passes a zero MFG, which makes the gradient-evaluation test in
    PYFUT1 limit-free; the evaluation budget is enforced by the stop structure. }
  mfg := 0;
  tolx := opt.Get_Xtol_Rel;
  tolf := opt.Get_Ftol_Rel;
  tolb := opt.Minf_Max;

  Luksan_Pnet_(n, 1, @x[0], @ix[0], @work[ixl], @work[ixu], @work[igf],
    @work[ign], @work[is_], @work[ixo], @work[igo], @work[ixs], @work[igs],
    @work[ixm], @work[igm], @work[iu1], @work[iu2],
    xmax, tolx, tolf, tolb, tolg, opt, minf_est, gmax, minf, mit, mfv, mfg,
    iest, mos1, mos2, mf, iterm, stat);

  case iterm of
    1: Result := NLOPT_XTOL_REACHED;
    2: Result := NLOPT_FTOL_REACHED;
    3: Result := NLOPT_STOPVAL_REACHED;
    4: Result := NLOPT_SUCCESS;
    6: Result := NLOPT_SUCCESS;
    12, 13: Result := NLOPT_MAXEVAL_REACHED;
    100: Result := NLOPT_MAXTIME_REACHED;
    -999: Result := NLOPT_FORCED_STOP;
  else
    Result := NLOPT_FAILURE;
  end;
end;

function NLOpt_TNEWTON_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;
begin
  Result := Luksan_Pnet_Minimize(opt, x, minf, 1, 1);
end;

function NLOpt_TNEWTON_Restart_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;
begin
  Result := Luksan_Pnet_Minimize(opt, x, minf, 2, 1);
end;

function NLOpt_TNEWTON_Precond_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;
begin
  Result := Luksan_Pnet_Minimize(opt, x, minf, 1, 2);
end;

function NLOpt_TNEWTON_Precond_Restart_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;
begin
  Result := Luksan_Pnet_Minimize(opt, x, minf, 2, 2);
end;

initialization
  Register_NLOPT_Algorithm(nlopt_LD_TNEWTON, @NLOpt_TNEWTON_Minimize);
  Register_NLOPT_Algorithm(nlopt_LD_TNEWTON_RESTART,
    @NLOpt_TNEWTON_Restart_Minimize);
  Register_NLOPT_Algorithm(nlopt_LD_TNEWTON_PRECOND,
    @NLOpt_TNEWTON_Precond_Minimize);
  Register_NLOPT_Algorithm(nlopt_LD_TNEWTON_PRECOND_RESTART,
    @NLOpt_TNEWTON_Precond_Restart_Minimize);

end.
