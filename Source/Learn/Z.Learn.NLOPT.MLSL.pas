{ ****************************************************************************** }
{ * MLSL: multi-level single linkage (NLOPT_GN_MLSL / NLOPT_GD_MLSL, the       * }
{ * LDS variants and the generic G_MLSL variants)                             * }
{ *                                                                            * }
{ * Port of NLopt's mlsl.c: samples are clustered with a distance threshold   * }
{ * R; only "potential minimizers" (far enough from better points and from     * }
{ * already found local minima) are used as starts for a local optimization,   * }
{ * and the best local minimum found is returned.                             * }
{ *                                                                            * }
{ * The C implementation stores the sample points and the local minima in     * }
{ * red-black trees ordered by objective value. Here they are kept in plain    * }
{ * arrays sorted ascending by objective, with the same "strictly smaller f"   * }
{ * neighbour semantics used by find_lt / find_gt in the original code.        * }
{ *                                                                            * }
{ * Sampling: GN_MLSL/GD_MLSL draw uniform pseudo-random points (lds = 0 in    * }
{ * mlsl.c); GN_MLSL_LDS/GD_MLSL_LDS/G_MLSL_LDS walk a Sobol sequence          * }
{ * (lds = 1), and G_MLSL uses random sampling like the plain variants.  The    * }
{ * lds flag is computed exactly as in optimize.c.                             * }
{ *                                                                            * }
{ * The G_MLSL variants are the "generic" ones: they require the caller to     * }
{ * supply a local optimizer (INVALID_ARGS otherwise) because the choice       * }
{ * between a derivative and a derivative-free local search cannot be made     * }
{ * from the algorithm number alone.                                          * }
{ ****************************************************************************** }
unit Z.Learn.NLOPT.MLSL;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}
{$POINTERMATH ON}

interface

uses
  SysUtils, Math,
  Z.Core,
  Z.Learn.Type_LIB,
  Z.Learn.NLOPT.Types,
  Z.Learn.NLOPT.Sobol,
  Z.Learn.NLOPT;

{ Entry point registered as nlopt_GN_MLSL, nlopt_GD_MLSL, nlopt_GN_MLSL_LDS,
  nlopt_GD_MLSL_LDS, nlopt_G_MLSL and nlopt_G_MLSL_LDS. }
function NLOpt_MLSL_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;

implementation

type
  TIntVec = array of Integer;

const
  K2PI = 6.2831853071795864769252867665590057683943388;
  MLSL_SIGMA = 2.0;    { sigma parameter from the MLSL papers }
  MLSL_GAMMA = 0.3;    { fraction of the population tried as local starts }
  DEFAULT_NSAMPLES = 4;

  { Sample points plus the local minima found so far. }
type
  TMlsl_Data = class
  public
    Opt: TNloptOpt;
    N: Integer;
    LB, UB: PLFloat;
    R_Prefactor, Dlm, Dbound, Gamma: Double;
    PtCount: Integer;
    PtX: TLVec;
    PtF: TLVec;
    PtDone: TIntVec;
    PtCptD: TLVec;
    PtClmD: TLVec;
    LmCount: Integer;
    LmX: TLVec;
    LmF: TLVec;
    { Low-discrepancy generator for the LDS variants, or nil when the samples
      come from NLOPT_URand (mlsl.c keeps a NULL nlopt_sobol in that case). }
    Sobol: TNloptSobol;
    function X_At(const i: Integer): PLFloat;
    function Lm_X_At(const i: Integer): PLFloat;
    function Insert_Pt(const f: Double; const x: PLFloat): Integer;
    procedure Insert_Lm(const f: Double; const x: PLFloat);
  end;

function TMlsl_Data.X_At(const i: Integer): PLFloat;
begin
  Result := @PtX[i * N];
end;

function TMlsl_Data.Lm_X_At(const i: Integer): PLFloat;
begin
  Result := @LmX[i * N];
end;

{ Inserts a sample in objective order and returns its index. }
function TMlsl_Data.Insert_Pt(const f: Double; const x: PLFloat): Integer;
var
  i, pos: Integer;
begin
  pos := PtCount;
  for i := 0 to PtCount - 1 do
    if PtF[i] >= f then
      begin
        pos := i;
        Break;
      end;
  SetLength(PtX, (PtCount + 1) * N);
  SetLength(PtF, PtCount + 1);
  SetLength(PtDone, PtCount + 1);
  SetLength(PtCptD, PtCount + 1);
  SetLength(PtClmD, PtCount + 1);
  for i := PtCount - 1 downto pos do
    begin
      Move(PtX[i * N], PtX[(i + 1) * N], N * SizeOf(Double));
      PtF[i + 1] := PtF[i];
      PtDone[i + 1] := PtDone[i];
      PtCptD[i + 1] := PtCptD[i];
      PtClmD[i + 1] := PtClmD[i];
    end;
  Move(x[0], PtX[pos * N], N * SizeOf(Double));
  PtF[pos] := f;
  PtDone[pos] := 0;
  PtCptD[pos] := Infinity;
  PtClmD[pos] := Infinity;
  Inc(PtCount);
  Result := pos;
end;

procedure TMlsl_Data.Insert_Lm(const f: Double; const x: PLFloat);
var
  i, pos: Integer;
begin
  pos := LmCount;
  for i := 0 to LmCount - 1 do
    if LmF[i] >= f then
      begin
        pos := i;
        Break;
      end;
  SetLength(LmX, (LmCount + 1) * N);
  SetLength(LmF, LmCount + 1);
  for i := LmCount - 1 downto pos do
    begin
      Move(LmX[i * N], LmX[(i + 1) * N], N * SizeOf(Double));
      LmF[i + 1] := LmF[i];
    end;
  Move(x[0], LmX[pos * N], N * SizeOf(Double));
  LmF[pos] := f;
  Inc(LmCount);
end;

function Distance2(const n: Integer; const a, b: PLFloat): Double;
var
  i: Integer;
  dx: Double;
begin
  Result := 0;
  for i := 0 to n - 1 do
    begin
      dx := a[i] - b[i];
      Result := Result + dx * dx;
    end;
end;

{ Gamma(1 + n/2)^(1/n) through Stirling's approximation, as in mlsl.c. }
function Gam(const n: Integer): Double;
var
  z: Double;
begin
  z := n / 2;
  Result := Sqrt(Power(K2PI * z, 1.0 / n) * z) * Exp(-0.5);
end;

{ Distance to the closest sample with a strictly smaller objective. }
procedure Find_Closest_Pt(const d: TMlsl_Data; const pos: Integer);
var
  i: Integer;
  dist: Double;
  f: Double;
begin
  f := d.PtF[pos];
  d.PtCptD[pos] := Infinity;
  for i := 0 to pos - 1 do
    begin
      if d.PtF[i] < f then
        begin
          dist := Distance2(d.N, d.X_At(pos), d.X_At(i));
          if dist < d.PtCptD[pos] then
            d.PtCptD[pos] := dist;
        end;
    end;
end;

{ Distance to the closest recorded local minimum with a strictly smaller f. }
procedure Find_Closest_Lm(const d: TMlsl_Data; const pos: Integer);
var
  i: Integer;
  dist: Double;
  f: Double;
begin
  f := d.PtF[pos];
  d.PtClmD[pos] := Infinity;
  for i := 0 to d.LmCount - 1 do
    begin
      if d.LmF[i] < f then
        begin
          dist := Distance2(d.N, d.X_At(pos), d.Lm_X_At(i));
          if dist < d.PtClmD[pos] then
            d.PtClmD[pos] := dist;
        end;
    end;
end;

{ A newly inserted sample shortens the distance to better points. }
procedure Pts_Update_Newpt(const d: TMlsl_Data; const pos: Integer);
var
  i: Integer;
  dist: Double;
  f: Double;
begin
  f := d.PtF[pos];
  for i := pos + 1 to d.PtCount - 1 do
    begin
      if (d.PtF[i] > f) and (d.PtDone[i] = 0) then
        begin
          dist := Distance2(d.N, d.X_At(pos), d.X_At(i));
          if dist < d.PtCptD[i] then
            d.PtCptD[i] := dist;
        end;
    end;
end;

{ A newly recorded local minimum shortens the distance to better points. }
procedure Pts_Update_Newlm(const d: TMlsl_Data; const f: Double;
  const x: PLFloat);
var
  i: Integer;
  dist: Double;
begin
  for i := 0 to d.PtCount - 1 do
    begin
      if (d.PtF[i] > f) and (d.PtDone[i] = 0) then
        begin
          dist := Distance2(d.N, x, d.X_At(i));
          if dist < d.PtClmD[i] then
            d.PtClmD[i] := dist;
        end;
    end;
end;

function Is_Potential_Minimizer(const d: TMlsl_Data; const pos: Integer;
  const dpt_min, dlm_min, dbound_min: Double): Boolean;
var
  j: Integer;
  x: PLFloat;
begin
  if d.PtDone[pos] <> 0 then
    Exit(False);
  if d.PtCptD[pos] <= dpt_min * dpt_min then
    Exit(False);
  if d.PtClmD[pos] <= dlm_min * dlm_min then
    Exit(False);
  x := d.X_At(pos);
  for j := 0 to d.N - 1 do
    if ((x[j] - d.LB[j] <= dbound_min) or (d.UB[j] - x[j] <= dbound_min))
      and (d.UB[j] - d.LB[j] > dbound_min) then
      Exit(False);
  Result := True;
end;

{ Best value so far over both sample points and local minima, with its point. }
procedure Get_Minf(const d: TMlsl_Data; var minf: Double; var x: TLVec);
begin
  if d.PtCount > 0 then
    begin
      minf := d.PtF[0];
      Move(d.PtX[0], x[0], d.N * SizeOf(Double));
    end;
  if (d.LmCount > 0) and (d.LmF[0] < minf) then
    begin
      minf := d.LmF[0];
      Move(d.LmX[0], x[0], d.N * SizeOf(Double));
    end;
end;

{ Applies one stopping criterion to the local optimizer before it is run;
  returns the MLSL result code to propagate or NLOPT_SUCCESS. }
function Check_Pre_Local(const opt: TNloptOpt): TNloptResult;
begin
  if opt.Stop_Forced then
    Exit(NLOPT_FORCED_STOP);
  if opt.Stop_Evals then
    Exit(NLOPT_MAXEVAL_REACHED);
  if (opt.Max_Time > 0) and (opt.Remaining_Time <= 0) then
    Exit(NLOPT_MAXTIME_REACHED);
  Result := NLOPT_SUCCESS;
end;

function NLOpt_MLSL_Minimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;
var
  n, nsamples, i, j: Integer;
  d: TMlsl_Data;
  local, child: TNloptOpt;
  local_alg: TNloptAlgorithm;
  lmx, sc: TLVec;
  lmf: Double;
  lret: TNloptResult;
  ret: TNloptResult;
  R: Double;
  visited, idx, pos: Integer;
  f: Double;
  has_xtol_abs, need_local_tolerance: Boolean;
  alg: TNloptAlgorithm;
  is_generic, lds, deriv_local: Boolean;
begin
  n := opt.N;
  if Length(x) <> n then
    Exit(NLOPT_INVALID_ARGS);
  if n = 0 then
    begin
      minf := 0;
      Exit(NLOPT_SUCCESS);
    end;

  { Sampling mode and default-local-optimizer choice, derived from the
    algorithm number exactly as optimize.c does it:
      lds        = algorithm >= GN_MLSL_LDS and algorithm <> G_MLSL
      derivative = GD_MLSL or GD_MLSL_LDS (only used to pick a default) }
  alg := opt.Get_Algorithm;
  is_generic := (alg = nlopt_G_MLSL) or (alg = nlopt_G_MLSL_LDS);
  lds := (alg = nlopt_GN_MLSL_LDS) or (alg = nlopt_GD_MLSL_LDS) or
    (alg = nlopt_G_MLSL_LDS);
  deriv_local := (alg = nlopt_GD_MLSL) or (alg = nlopt_GD_MLSL_LDS);

  { The local optimizer inherits the parent's tolerances, but when the
    parent has none at all the local stage must still be able to converge;
    this mirrors optimise.c. }
  has_xtol_abs := False;
  if opt.Xtol_Abs_Ptr <> nil then
    begin
      has_xtol_abs := True;
      for j := 0 to n - 1 do
        if opt.Xtol_Abs_Ptr[j] <= 0 then
          has_xtol_abs := False;
    end;
  need_local_tolerance := (opt.Ftol_Rel <= 0) and (opt.Ftol_Abs <= 0) and
    (opt.Xtol_Rel <= 0) and (not has_xtol_abs);

  nsamples := opt.Population;
  if nsamples = 0 then
    nsamples := DEFAULT_NSAMPLES;
  if nsamples < 1 then
    begin
      opt.Set_ErrMsg(Format('population %d is too small', [nsamples]));
      Exit(NLOPT_INVALID_ARGS);
    end;

  { A local optimizer is mandatory for the generic G_MLSL variants, which have
    no default (optimize.c rejects them with INVALID_ARGS).  The derivative
    variants default to a derivative-based local search and the plain ones to
    COBYLA.  The availability check must happen before the object is created,
    otherwise Ensure_Local_Optimizer would hand back an optimizer whose
    algorithm has no implementation and every local stage would fail silently
    while the sample budget is burnt. }
  child := opt.Get_Local_Optimizer;
  if child = nil then
    begin
      if is_generic then
        begin
          opt.Set_ErrMsg('local optimizer must be specified for G_MLSL');
          Exit(NLOPT_INVALID_ARGS);
        end;
      if deriv_local then
        local_alg := nlopt_LD_MMA
      else
        local_alg := nlopt_LN_COBYLA;
      if not Is_NLOPT_Algorithm_Available(local_alg) then
        begin
          opt.Set_ErrMsg(Format('no local optimizer: default %s is not available',
            [NLOPT_Algorithm_To_String(local_alg)]));
          Exit(NLOPT_FAILURE);
        end;
      child := opt.Ensure_Local_Optimizer(local_alg);
      if child = nil then
        begin
          opt.Set_ErrMsg('failed to create the local optimizer');
          Exit(NLOPT_FAILURE);
        end;
    end;

  { A user-supplied local optimizer is accepted as-is, but it must be runnable:
    a clone of an unimplemented algorithm would fail on every local stage. }
  if not Is_NLOPT_Algorithm_Available(child.Get_Algorithm) then
    begin
      opt.Set_ErrMsg(Format('no local optimizer: %s is not available',
        [NLOPT_Algorithm_To_String(child.Get_Algorithm)]));
      Exit(NLOPT_FAILURE);
    end;

  d := TMlsl_Data.Create;
  try
    d.Opt := opt;
    d.N := n;
    d.LB := opt.Lower_Bounds_Ptr;
    d.UB := opt.Upper_Bounds_Ptr;
    d.Gamma := MLSL_GAMMA;
    d.Dlm := 1.0;
    d.Dbound := 1E-6;
    d.PtCount := 0;
    d.LmCount := 0;
    d.R_Prefactor := Sqrt(2.0 / K2PI) * Power(Gam(n) * MLSL_SIGMA, 1.0 / n);
    for i := 0 to n - 1 do
      d.R_Prefactor := d.R_Prefactor * Power(d.UB[i] - d.LB[i], 1.0 / n);

    { The LDS variants sample from a Sobol sequence.  mlsl.c silently keeps a
      NULL generator when nlopt_sobol_create fails (dimension 0 or above 1111)
      and then samples pseudo-randomly, so an inert generator is dropped here
      as well instead of aborting the run. }
    d.Sobol := nil;
    if lds then
      begin
        d.Sobol := TNloptSobol.Create(n);
        if not d.Sobol.Valid then
          begin
            DisposeObject(d.Sobol);
            d.Sobol := nil;
          end;
      end;
    if d.Sobol <> nil then
      begin
        { mlsl.c: nlopt_sobol_skip(d.s, 10*n + N, scratch). }
        SetLength(sc, n);
        d.Sobol.Skip(10 * n + nsamples, sc);
      end;

    minf := Infinity;

    { First sample: the user's starting point. }
    f := opt.Eval(@x[0], nil);
    pos := d.Insert_Pt(f, @x[0]);
    Find_Closest_Pt(d, pos);
    Find_Closest_Lm(d, pos);
    ret := NLOPT_SUCCESS;
    if opt.Stop_Forced then
      ret := NLOPT_FORCED_STOP
    else if opt.Stop_Evals then
      ret := NLOPT_MAXEVAL_REACHED
    else if opt.Stop_Time then
      ret := NLOPT_MAXTIME_REACHED
    else if f < opt.Minf_Max then
      ret := NLOPT_STOPVAL_REACHED;

    while ret = NLOPT_SUCCESS do
      begin
        Get_Minf(d, minf, x);

        { Sampling phase. }
        i := 0;
        while (i < nsamples) and (ret = NLOPT_SUCCESS) do
          begin
            SetLength(lmx, n);
            if d.Sobol <> nil then
              d.Sobol.Next(d.LB, d.UB, lmx)
            else
              for j := 0 to n - 1 do
                lmx[j] := NLOPT_URand(d.LB[j], d.UB[j]);
            f := opt.Eval(@lmx[0], nil);
            pos := d.Insert_Pt(f, @lmx[0]);
            if opt.Stop_Forced then
              ret := NLOPT_FORCED_STOP
            else if opt.Stop_Evals then
              ret := NLOPT_MAXEVAL_REACHED
            else if opt.Stop_Time then
              ret := NLOPT_MAXTIME_REACHED
            else if f < opt.Minf_Max then
              ret := NLOPT_STOPVAL_REACHED
            else
              begin
                Find_Closest_Pt(d, pos);
                Find_Closest_Lm(d, pos);
                Pts_Update_Newpt(d, pos);
              end;
            Inc(i);
          end;

        if ret = NLOPT_SUCCESS then
          begin
            { Distance threshold R of this generation. }
            R := d.R_Prefactor *
              Power(Ln(1.0 * d.PtCount) / d.PtCount, 1.0 / n);

            { Local phase: at most ceil(gamma*N) samples are examined. }
            visited := Trunc(Ceil(d.Gamma * d.PtCount) + 0.5);
            idx := 0;
            while (idx < d.PtCount) and (visited > 0) and (ret = NLOPT_SUCCESS) do
              begin
                if Is_Potential_Minimizer(d, idx, R, d.Dlm * R, d.Dbound * R) then
                  begin
                    ret := Check_Pre_Local(opt);
                    if ret = NLOPT_SUCCESS then
                      begin
                        local := opt.Get_Local_Optimizer;
                        child := opt.Clone_As(local.Get_Algorithm);
                        try
                          { The local stage gets the parent's stopval and the
                            remaining part of the parent's budget. }
                          child.Set_Stopval(opt.Get_Stopval);
                          if opt.Max_Eval > 0 then
                            begin
                              if opt.Max_Eval - opt.Get_Num_Evals <= 0 then
                                ret := NLOPT_MAXEVAL_REACHED
                              else
                                child.Set_Maxeval(opt.Max_Eval - opt.Get_Num_Evals);
                            end;
                          if (ret = NLOPT_SUCCESS) and (opt.Max_Time > 0) then
                            child.Set_Maxtime(opt.Remaining_Time);
                          { Without any tolerance the local search would only
                            stop at its evaluation limit; MLSL needs it to
                            converge. Mirrors optimise.c. }
                          if (ret = NLOPT_SUCCESS) and need_local_tolerance then
                            begin
                              child.Set_Ftol_Rel(1E-15);
                              child.Set_Xtol_Rel(1E-7);
                            end;

                          if ret = NLOPT_SUCCESS then
                            begin
                              SetLength(lmx, n);
                              Move(d.X_At(idx)[0], lmx[0], n * SizeOf(Double));
                              lmf := d.PtF[idx];
                              lret := child.Optimize_Ptr(@lmx[0], lmf);
                              opt.Add_Num_Evals(child.Get_Num_Evals);
                            end
                          else
                            lret := ret;
                        finally
                          DisposeObject(child);
                        end;

                        d.PtDone[idx] := 1;
                        if lret < 0 then
                          ret := lret
                        else if ret = NLOPT_SUCCESS then
                          begin
                            d.Insert_Lm(lmf, @lmx[0]);
                            if opt.Stop_Forced then
                              ret := NLOPT_FORCED_STOP
                            else if lmf < opt.Minf_Max then
                              ret := NLOPT_STOPVAL_REACHED
                            else if opt.Stop_Evals then
                              ret := NLOPT_MAXEVAL_REACHED
                            else if opt.Stop_Time then
                              ret := NLOPT_MAXTIME_REACHED
                            else
                              Pts_Update_Newlm(d, lmf, @lmx[0]);
                          end;
                      end;
                  end;
                Inc(idx);
                Dec(visited);
              end;
          end;
      end;

    Get_Minf(d, minf, x);
    Result := ret;
  finally
    if d.Sobol <> nil then
      begin
        DisposeObject(d.Sobol);
        d.Sobol := nil;
      end;
    DisposeObject(d);
  end;
end;

initialization
  Register_NLOPT_Algorithm(nlopt_GN_MLSL, @NLOpt_MLSL_Minimize);
  Register_NLOPT_Algorithm(nlopt_GD_MLSL, @NLOpt_MLSL_Minimize);
  Register_NLOPT_Algorithm(nlopt_GN_MLSL_LDS, @NLOpt_MLSL_Minimize);
  Register_NLOPT_Algorithm(nlopt_GD_MLSL_LDS, @NLOpt_MLSL_Minimize);
  Register_NLOPT_Algorithm(nlopt_G_MLSL, @NLOpt_MLSL_Minimize);
  Register_NLOPT_Algorithm(nlopt_G_MLSL_LDS, @NLOpt_MLSL_Minimize);

end.
