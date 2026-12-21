{*******************************************************************************
 * Z.Learn.NLOPT.Luksan_PLIP - NLOPT_LD_VAR1 and NLOPT_LD_VAR2                 *
 *                                                                            *
 * Faithful port of src\algs\luksan\plip.c (NLopt 2.8.0): the shifted          *
 * limited-memory variable metric method in the product form.  The rank-one   *
 * variant (MET=1) is NLOPT_LD_VAR1, the rank-two variant (MET=2) is           *
 * NLOPT_LD_VAR2; everything else in the two runs is identical, which is why  *
 * one unit registers both algorithm numbers.                                 *
 *                                                                            *
 * The unit contains the algorithm proper (Luksan_Plip_) and the NLopt         *
 * wrapper (Luksan_Plip_Minimize) that maps the bounds to the bound-type       *
 * vector IX, allocates the work arrays and the product-form matrix and        *
 * translates the termination indicator ITERM into a TNloptResult.            *
 *******************************************************************************}

unit Z.Learn.NLOPT.Luksan_PLIP;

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

{ Both entry points share the wrapper; only the method number differs. }
function NLOpt_VAR1_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;
function NLOpt_VAR2_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;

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

{ ------------------------------------------------------------------------- }
{ The algorithm itself (plip_ in C).                                          }
{ ------------------------------------------------------------------------- }
procedure Luksan_Plip_(const nf: Integer; const nb: Integer; const x: PLFloat;
  const ix: PLInt; const xl, xu, gf, s, xo, go, so, xm, xr, gr: PLFloat;
  var xmax, tolx, tolf, tolb, tolg: Double; const opt: TNloptOpt;
  var minf_est, gmax, f: Double; var mit, mfv: Integer; var iest: Integer;
  var met: Integer; var mf: Integer; var iterm: Integer;
  var stat: TLuksanStat);
var
  p, r__, fo, fp, po, pp, ro, rp: Double;
  n, kd, ld, nn, kbf, mec, mfg, mes, kit: Integer;
  par, alf1, alf2, eta9, par1, par2: Double;
  met3: Integer;
  eps8, eps9, maxf, dmax__, gnorm, snorm: Double;
  mred, nred, iold: Integer;
  xstop, finished: Boolean;
  inew: Integer;
  told: Double;
  ites: Integer;
  rmin, rmax, umax, tolp, tols: Double;
  isys: Integer;
  ires1, ires2: Integer;
  iterd, iterh, mtesf, ntesf: Integer;
  iters, irest, inits, kters, maxst: Integer;
  mtesx, ntesx: Integer;
  state: TPs1l01State;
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
  iterh := 0;
  kters := 3;
  irest := 0;
  ires1 := 999;
  ires2 := 0;
  mred := 10;
  met3 := 4;
  mec := 4;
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
  tolp := 0.9;
  if met <= 0 then
    met := 2;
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

  { The C code leaves NN undefined until the first restart; the Fortran
    original starts with an empty set of stored pairs, so it is set to zero
    here to make the behaviour deterministic. }
  nn := 0;
  par := 1;
  ntesx := 0;
  ntesf := 0;
  umax := 0;
  gmax := 0;
  p := 0;
  r__ := 0;
  rp := 0;
  pp := 0;
  ro := 0;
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

      repeat
        { L11130: RESTART }
        if irest > 0 then
          begin
            nn := 0;
            par := 1;
            if ld > 1 then
              ld := 1;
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

        { DIRECTION DETERMINATION }
        gnorm := Sqrt(Luksan_Mxudot(nf, gf, gf, ix, kbf));

        { NEWTON LIKE STEP }
        Luksan_Mxuneg(nf, gf, s, ix, kbf);
        Luksan_Mxdrmm(nf, nn, xm, s, gr);
        Luksan_Mxdcmd(nf, nn, xm, gr, par, s, s);
        Luksan_Mxuzer(nf, s, ix, kbf);
        iterd := 1;
        snorm := Sqrt(Luksan_Mxudot(nf, s, s, ix, kbf));

        { TEST ON DESCENT DIRECTION AND PREPARATION OF LINE SEARCH }
        if kd > 0 then
          p := Luksan_Mxudot(nf, gf, s, ix, kbf);
        if iterd < 0 then
          iterm := iterd
        else
          begin
            if snorm <= 0 then
              irest := Max(irest, 1)
            else if p + told * gnorm * snorm <= 0 then
              irest := 0
            else
              irest := Max(irest, 1);
            if irest = 0 then
              begin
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
        Luksan_Mxuneg(nf, go, s, ix, kbf);
        Luksan_Pytrcd(nf, x, ix, xo, gf, go, r__, f, fo, p, po, dmax__, kbf,
          kd, ld, iters);
        xstop := opt.Stop_DX(x, xo);
        Luksan_Mxucop(nf, gf, so, ix, kbf);
        if nn < mf then
          Luksan_Pulsp3(nf, nn, mf, xm, gr, xo, go, r__, po, par, iterh, met3)
        else
          Luksan_Pulvp3(nf, nn, xm, xr, gr, s, so, xo, go, r__, po, par, iterh,
            mec, met3, met);
        Break;
      until False;

      if finished then
        Break;

      { L11175 }
      if iterh <> 0 then
        irest := Max(irest, 1);
      if kbf > 0 then
        Luksan_Pyadc0(nf, n, x, ix, xl, xu, inew);
    end;
end;

{ ------------------------------------------------------------------------- }
{ The NLopt wrapper (luksan_plip in C).                                       }
{ ------------------------------------------------------------------------- }
function Luksan_Plip_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double; const method: Integer): TNloptResult;
var
  n, i, mf, mfv, mit, iest, iterm, met: Integer;
  ix: array of Integer;
  work: TLVec;
  ixl, ixu, igf, is_, ixo, igo, iso, ixm_, ixr, igr: Integer;
  lsz, ksz: Integer;
  gmax, minf_est, xmax, tolg, tolb, tolx, tolf: Double;
  stat: TLuksanStat;
  lbu, ubu, done: Boolean;
begin
  n := opt.N;
  if n < 1 then
    Exit(NLOPT_INVALID_ARGS);
  SetLength(ix, n);

  { The C code modifies stop->xtol_rel and stop->ftol_rel in place when they
    are non-positive (1e-16 and 1e-14); the same is done on the option object
    so that STOP_DX and STOP_FTOL see the same values. }
  if opt.Get_Xtol_Rel <= 0 then
    opt.Set_Xtol_Rel(1e-16);
  if opt.Get_Ftol_Rel <= 0 then
    opt.Set_Ftol_Rel(1e-14);

  mf := opt.Vector_Storage;
  if mf <= 0 then
    begin
      mf := Max(Luksan_Mem_Avail div n, 10);
      if (opt.Max_Eval > 0) and (opt.Max_Eval <= mf) then
        mf := Max(opt.Max_Eval, 1);
    end;

  lsz := Max(n * mf, n);
  ksz := Max(n, mf);

  done := False;
  repeat
    try
      SetLength(work, n * 7 + lsz + ksz * 2);
      for i := 0 to High(work) do
        work[i] := 0;
      done := True;
    except
      on EOutOfMemory do
        begin
          if mf > 0 then
            begin
              mf := 0;
              lsz := Max(n * mf, n);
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
  igo := ixo + n;
  iso := igo + n;
  ixm_ := iso + n;
  ixr := ixm_ + lsz;
  igr := ixr + ksz;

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
  met := method;

  Luksan_Plip_(n, 1, @x[0], @ix[0], @work[ixl], @work[ixu], @work[igf],
    @work[is_], @work[ixo], @work[igo], @work[iso], @work[ixm_], @work[ixr],
    @work[igr], xmax, tolx, tolf, tolb, tolg, opt, minf_est, gmax, minf,
    mit, mfv, iest, met, mf, iterm, stat);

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

function NLOpt_VAR1_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;
begin
  Result := Luksan_Plip_Minimize(opt, x, minf, 1);
end;

function NLOpt_VAR2_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;
begin
  Result := Luksan_Plip_Minimize(opt, x, minf, 2);
end;

initialization
  Register_NLOPT_Algorithm(nlopt_LD_VAR1, @NLOpt_VAR1_Minimize);
  Register_NLOPT_Algorithm(nlopt_LD_VAR2, @NLOpt_VAR2_Minimize);

end.
