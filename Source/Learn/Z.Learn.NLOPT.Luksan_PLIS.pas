{*******************************************************************************
 * Z.Learn.NLOPT.Luksan_PLIS - NLOPT_LD_LBFGS                                  *
 *                                                                            *
 * Faithful port of src\algs\luksan\plis.c (NLopt 2.8.0): the limited-memory   *
 * variable metric method based on the Strang recurrences, with simple bounds  *
 * handled through the active set.                                            *
 *                                                                            *
 * The unit contains the algorithm proper (Luksan_Plis_) and the NLopt         *
 * wrapper (NLOpt_LBFGS_Minimize) that maps the bounds to the bound-type       *
 * vector IX, allocates the work arrays and the limited-memory matrices and    *
 * translates the termination indicator ITERM into a TNloptResult, exactly as  *
 * the C wrapper does.                                                        *
 *                                                                            *
 * Note: NLOPT_LD_LBFGS_NOCEDAL has no branch in optimize.c either, so only    *
 * LD_LBFGS is registered here; LD_LBFGS_NOCEDAL stays unavailable, which      *
 * matches the reference library.                                             *
 *******************************************************************************}

unit Z.Learn.NLOPT.Luksan_PLIS;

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

{ Minimizes opt's objective with PLIS starting from x, writing the best value
  found to minf. }
function NLOpt_LBFGS_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;

implementation

{ The value of MEMAVAIL in luksan.h: the default number of matrix elements that
  the limited-memory method may allocate. }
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

{ ------------------------------------------------------------------------- }
{ The algorithm itself (plis_ in C).                                          }
{ The C code jumps backwards to three labels; the same control flow is        }
{ reproduced here with one outer cycle (the test on termination), one inner   }
{ cycle (the direction determination) and one cycle for the line search.      }
{ ------------------------------------------------------------------------- }
procedure Luksan_Plis_(const nf: Integer; const nb: Integer; const x: PLFloat;
  const ix: PLInt; const xl, xu, gf, s, xo, go, uo, vo: PLFloat;
  var xmax: Double; var tolx, tolf, tolb, tolg: Double; const opt: TNloptOpt;
  var minf_est: Double; var gmax: Double; var f: Double;
  var mit, mfv: Integer; var iest: Integer; var mf: Integer;
  var iterm: Integer; var stat: TLuksanStat);
var
  a, b, p, r__, fo, fp, po, pp, ro, rp: Double;
  kd, ld, kbf, mfg, mes, kit, n: Integer;
  alf1, alf2, eta9, par1, par2: Double;
  eps8, eps9: Double;
  mred, iold, nred: Integer;
  maxf, dmax__, gnorm, snorm: Double;
  xstop, finished, skip12620: Boolean;
  inew: Integer;
  told: Double;
  ites: Integer;
  rmin, rmax, umax, tolp, tols: Double;
  isys: Integer;
  ires1, ires2: Integer;
  iterd, mtesf, ntesf: Integer;
  iters, irest, inits, kters, maxst: Integer;
  mtesx, ntesx: Integer;
  state: TPs1l01State;
  k, i: Integer;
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
  eta9 := 1e120;
  eps8 := 1;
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
  told := 1e-4;
  tols := 1e-4;
  tolp := 0.8;
  if mit <= 0 then
    mit := High(Integer);
  if mfv <= 0 then
    mfv := High(Integer);
  mfg := mfv;
  kd := 1;
  ld := -1;
  kit := -(ires1 * nf + ires2);
  fo := minf_est;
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
  xstop := False;
  inew := 0;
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
  if iterm <> 0 then
    Exit;

  f := opt.Eval(x, gf);
  if opt.Stop_Time then
    begin
      iterm := 100;
      Exit;
    end;

  finished := False;
  while not finished do
    begin
      { L11120: TEST ON TERMINATION }
      Luksan_Pytrcg(nf, n, ix, gf, umax, gmax, kbf, iold);
      Luksan_Pyfut1(nf, f, fo, umax, gmax, xstop, opt, tolg, kd, stat.nit,
        kit, mit, stat.nfg, mfg, ntesx, ntesf, mtesx, mtesf, ites, ires1,
        ires2, irest, iters, iterm);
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
      if (kbf > 0) and (rmax > 0) then
        Luksan_Pyrmc0(nf, n, ix, gf, eps8, umax, gmax, rmax, iold, irest);

      { L11130 - L12620: DIRECTION DETERMINATION }
      repeat
        gnorm := Sqrt(Luksan_Mxudot(nf, gf, gf, ix, kbf));
        if irest <> 0 then
          skip12620 := True
        else
          begin
            k := stat.nit - kit;
            if k > mf then
              k := mf;
            if k <= 0 then
              begin
                irest := Max(irest, 1);
                skip12620 := True;
              end
            else
              begin
                { DETERMINATION OF THE PARAMETER B }
                b := Luksan_Mxudot(nf, xo, go, ix, kbf);
                if b <= 0 then
                  begin
                    if irest < 1 then
                      irest := 1;
                    skip12620 := True;
                  end
                else
                  begin
                    skip12620 := False;
                    uo[0] := 1 / b;
                    Luksan_Mxuneg(nf, gf, s, ix, kbf);
                    Luksan_Mxdrcb(nf, k, xo, go, uo, vo, s, ix, kbf);
                    a := Luksan_Mxudot(nf, go, go, ix, kbf);
                    if a > 0 then
                      Luksan_Mxvscl(nf, b / a, s, s);
                    Luksan_Mxdrcf(nf, k, xo, go, uo, vo, s, ix, kbf);
                    snorm := Sqrt(Luksan_Mxudot(nf, s, s, ix, kbf));
                    k := Min(k + 1, mf);
                    Luksan_Mxdrsu(nf, k, xo, go, uo);
                  end;
              end;
          end;

        { L12620 }
        if irest <> 0 then
          begin
            { STEEPEST DESCENT DIRECTION }
            Luksan_Mxuneg(nf, gf, s, ix, kbf);
            snorm := gnorm;
            if kit < stat.nit then
              begin
                Inc(stat.nres);
                kit := stat.nit;
              end
            else
              begin
                iterm := -10;
                if iters < 0 then
                  iterm := iters - 5;
              end;
          end;

        { TEST ON DESCENT DIRECTION AND PREPARATION OF LINE SEARCH }
        if kd > 0 then
          p := Luksan_Mxudot(nf, gf, s, ix, kbf);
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

        { L11170: STEPSIZE SELECTION }
        repeat
          Luksan_Ps1l01(r__, rp, f, fo, fp, p, po, pp, minf_est, maxf, rmin,
            rmax, tols, tolp, par1, par2, kd, ld, stat.nit, kit, nred, mred,
            maxst, iest, inits, iters, kters, mes, isys, @state);
          if isys = 0 then
            Break;
          Luksan_Mxudir(nf, r__, s, xo, x, ix, kbf);
          Luksan_Pcbs04(nf, x, ix, xl, xu, eps9, kbf);
          f := opt.Eval(x, gf);
          p := Luksan_Mxudot(nf, gf, s, ix, kbf);
        until False;

        { L11174 }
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
        Break;
      until False;

      { L11175 }
      if finished then
        Break;
      if kbf > 0 then
        begin
          Luksan_Mxvine(nf, ix);
          Luksan_Pyadc0(nf, n, x, ix, xl, xu, inew);
        end;
    end;
end;

{ ------------------------------------------------------------------------- }
{ The NLopt wrapper (luksan_plis in C).                                       }
{ ------------------------------------------------------------------------- }
function NLOpt_LBFGS_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;
var
  n, i, mf, mfv, mit, iest, iterm: Integer;
  ix: array of Integer;
  work: TLVec;
  ixl, ixu, igf, is_, ixo, igo, iuo, ivo, lsz, ksz: Integer;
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

  { Subspace dimension: the value of the vector storage parameter, or a
    default derived from the available memory. }
  mf := opt.Vector_Storage;
  if mf <= 0 then
    begin
      mf := Max(Luksan_Mem_Avail div n, 10);
      if (opt.Max_Eval > 0) and (opt.Max_Eval <= mf) then
        mf := Max(opt.Max_Eval, 1);
    end;

  lsz := Max(n, n * mf);
  ksz := Max(n, mf);

  done := False;
  repeat
    try
      SetLength(work, n * 4 + lsz * 2 + ksz * 2);
      for i := 0 to High(work) do
        work[i] := 0;
      done := True;
    except
      on EOutOfMemory do
        begin
          if mf > 0 then
            begin
              mf := 0;
              lsz := Max(n, n * mf);
              ksz := Max(n, mf);
            end
          else
            Exit(NLOPT_OUT_OF_MEMORY);
        end;
    end;
  until done;

  ixl := 0;
  ixu := ixl + n;
  igf := ixu + n;
  is_ := igf + n;
  ixo := is_ + n;
  igo := ixo + lsz;
  iuo := igo + lsz;
  ivo := iuo + ksz;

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

  xmax := 0;
  tolg := 0;
  iest := 0;
  mit := 0;
  mfv := opt.Max_Eval;
  tolx := opt.Get_Xtol_Rel;
  tolf := opt.Get_Ftol_Rel;
  tolb := opt.Minf_Max;

  Luksan_Plis_(n, 1, @x[0], @ix[0], @work[ixl], @work[ixu], @work[igf],
    @work[is_], @work[ixo], @work[igo], @work[iuo], @work[ivo],
    xmax, tolx, tolf, tolb, tolg, opt, minf_est, gmax, minf, mit, mfv, iest,
    mf, iterm, stat);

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

initialization
  Register_NLOPT_Algorithm(nlopt_LD_LBFGS, @NLOpt_LBFGS_Minimize);

end.
