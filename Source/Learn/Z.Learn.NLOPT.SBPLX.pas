{ ****************************************************************************** }
{ * SBPLX: subplex variant of Nelder-Mead (NLOPT_LN_SBPLX)                     * }
{ *                                                                            * }
{ * Pure-Pascal port of NLopt's sbplx.c. The algorithm partitions the          * }
{ * variables into small subspaces ordered by the recent progress of each      * }
{ * coordinate, runs a Nelder-Mead simplex on every subspace, and rescales    * }
{ * the simplex step sizes between outer iterations.                           * }
{ *                                                                            * }
{ * The subspace objective is implemented by a small mapping object that       * }
{ * expands the reduced vector into the full-dimensional point before calling  * }
{ * the user objective.                                                        * }
{ ****************************************************************************** }
unit Z.Learn.NLOPT.SBPLX;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}
{$POINTERMATH ON}

interface

uses
  SysUtils, Math,
  Z.Core,
  Z.Learn.Type_LIB,
  Z.Learn.NLOPT.Types,
  Z.Learn.NLOPT,
  Z.Learn.NLOPT.NelderMead;

function NLOpt_SBPLX_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;

implementation

const
  SUBPLEX_PSI = 0.25;
  SUBPLEX_OMEGA = 0.1;
  SUBPLEX_NSMIN = 2;
  SUBPLEX_NSMAX = 5;

type
  TIntVec = array of Integer;

  { Holds the mapping of one subspace onto the full point. }
  TSubspace_Data = class
  public
    Owner_Opt: TNloptOpt;
    Map_: TIntVec;
    Full_X: TLVec;
  end;

function Subspace_Eval(const xs: PLFloat; const data: Pointer): Double;
var
  d: TSubspace_Data;
  i: Integer;
begin
  d := TSubspace_Data(data);
  for i := 0 to High(d.Map_) do
    d.Full_X[d.Map_[i]] := xs[i];
  Result := d.Owner_Opt.Eval(@d.Full_X[0], nil);
end;

function CopySign_(const mag, sgn: Double): Double;
begin
  if sgn < 0 then
    Result := -Abs(mag)
  else
    Result := Abs(mag);
end;

procedure Sort_By_Abs_Dx(const dx: PLFloat; const n: Integer; var p: TIntVec);
var
  i, j, key: Integer;
begin
  for i := 0 to n - 1 do
    p[i] := i;
  { Insertion sort: descending |dx|, stable for equal magnitudes. }
  for i := 1 to n - 1 do
    begin
      key := p[i];
      j := i - 1;
      while (j >= 0) and (Abs(dx[p[j]]) < Abs(dx[key])) do
        begin
          p[j + 1] := p[j];
          Dec(j);
        end;
      p[j + 1] := key;
    end;
end;

function NLOpt_SBPLX_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;
var
  n, i, j, k, nk, ns, i_sub, nsubs: Integer;
  xstep, xprev, dx: TLVec;
  xs, xsstep, lbs, ubs: TLVec;
  p: TIntVec;
  lb, ub: PLFloat;
  sd: TSubspace_Data;
  normi, normdx, norm, ns_goodness, goodness: Double;
  fdiff, fdiff_max: Double;
  ret: TNloptResult;
  scale_, stepnorm, dxnorm: Double;
  xtol_abs: PLFloat;
  xstep_ok, stop_now: Boolean;
  xstep0: TLVec;
  curve: Double;
begin
  n := opt.N;
  if Length(x) <> n then
    Exit(NLOPT_INVALID_ARGS);

  minf := opt.Eval(@x[0], nil);

  if opt.Stop_Forced then
    Exit(NLOPT_FORCED_STOP);
  if minf < opt.Minf_Max then
    Exit(NLOPT_STOPVAL_REACHED);
  if opt.Stop_Evals then
    Exit(NLOPT_MAXEVAL_REACHED);
  if opt.Stop_Time then
    Exit(NLOPT_MAXTIME_REACHED);

  xstep0 := opt.Get_Initial_Step_Vec(@x[0]);

  if Length(xstep0) <> n then
    Exit(NLOPT_OUT_OF_MEMORY);

  SetLength(xstep, n);
  SetLength(xprev, n);
  SetLength(dx, n);
  SetLength(xs, SUBPLEX_NSMAX);
  SetLength(xsstep, SUBPLEX_NSMAX);
  SetLength(lbs, SUBPLEX_NSMAX);
  SetLength(ubs, SUBPLEX_NSMAX);
  SetLength(p, n);
  for i := 0 to n - 1 do
    begin
      xstep[i] := xstep0[i];
      dx[i] := 0;
    end;

  lb := opt.Lower_Bounds_Ptr;
  ub := opt.Upper_Bounds_Ptr;
  xtol_abs := opt.Xtol_Abs_Ptr;

  sd := TSubspace_Data.Create;
  try
    sd.Owner_Opt := opt;
    SetLength(sd.Full_X, n);
    for i := 0 to n - 1 do
      sd.Full_X[i] := x[i];

    ret := NLOPT_SUCCESS;
    while True do
      begin
        normi := 0;
        normdx := 0;
        nsubs := 0;
        fdiff_max := 0;
        stop_now := False;

        Move(x[0], xprev[0], n * SizeOf(Double));

        { Order the coordinates by decreasing magnitude of their last step. }
        Sort_By_Abs_Dx(@dx[0], n, p);

        for i := 0 to n - 1 do
          normdx := normdx + Abs(dx[i]);

        i_sub := 0;
        while i_sub + SUBPLEX_NSMIN < n do
          begin
            { Choose the subspace size that maximizes Rowan's figure of merit:
              a sudden drop of average |dx| marks a natural split. }
            if i_sub + SUBPLEX_NSMAX > n then
              nk := n
            else
              nk := i_sub + SUBPLEX_NSMAX;
            norm := normi;
            for k := i_sub to i_sub + SUBPLEX_NSMIN - 2 do
              norm := norm + Abs(dx[p[k]]);
            ns := SUBPLEX_NSMIN;
            ns_goodness := NegInfinity;
            for k := i_sub + SUBPLEX_NSMIN - 1 to nk - 1 do
              begin
                norm := norm + Abs(dx[p[k]]);
                if n - (k + 1) < SUBPLEX_NSMIN then
                  Continue;
                if k + 1 < n then
                  goodness := norm / (k + 1) - (normdx - norm) / (n - (k + 1))
                else
                  goodness := normdx / n;
                if goodness > ns_goodness then
                  begin
                    ns_goodness := goodness;
                    ns := (k + 1) - i_sub;
                  end;
              end;
            for k := i_sub to i_sub + ns - 1 do
              normi := normi + Abs(dx[p[k]]);

            { Gather the subspace data and run Nelder-Mead on it. }
            sd.Map_ := Copy(p, i_sub, ns);
            for k := i_sub to i_sub + ns - 1 do
              begin
                xs[k - i_sub] := x[p[k]];
                xsstep[k - i_sub] := xstep[p[k]];
                lbs[k - i_sub] := lb[p[k]];
                ubs[k - i_sub] := ub[p[k]];
              end;
            Inc(nsubs);
            ret := NLOpt_NelderMead_Minimize_Sub(opt, ns, xs, minf, @xsstep[0],
              SUBPLEX_PSI, @lbs[0], @ubs[0], @Subspace_Eval, sd, fdiff);
            if fdiff > fdiff_max then
              fdiff_max := fdiff;
            { Publish the best subspace point into the full vector. }
            for k := i_sub to i_sub + ns - 1 do
              x[p[k]] := xs[k - i_sub];
            Move(x[0], sd.Full_X[0], n * SizeOf(Double));
            if ret = NLOPT_FAILURE then
              begin
                { NLopt maps a structural simplex failure to the same
                  "this subspace converged" result, then stops. }
                ret := NLOPT_XTOL_REACHED;
                stop_now := True;
                Break;
              end;
            if ret <> NLOPT_XTOL_REACHED then
              begin
                stop_now := True;
                Break;
              end;

            i_sub := i_sub + ns;
          end;
        if stop_now then
          Break;

        { The remainder is one final subspace. }
        ns := n - i_sub;
        if ns > 0 then
          begin
            sd.Map_ := Copy(p, i_sub, ns);
            for k := i_sub to n - 1 do
              begin
                xs[k - i_sub] := x[p[k]];
                xsstep[k - i_sub] := xstep[p[k]];
                lbs[k - i_sub] := lb[p[k]];
                ubs[k - i_sub] := ub[p[k]];
              end;
            Inc(nsubs);
            ret := NLOpt_NelderMead_Minimize_Sub(opt, ns, xs, minf, @xsstep[0],
              SUBPLEX_PSI, @lbs[0], @ubs[0], @Subspace_Eval, sd, fdiff);
            if fdiff > fdiff_max then
              fdiff_max := fdiff;
            for k := i_sub to n - 1 do
              x[p[k]] := xs[k - i_sub];
            Move(x[0], sd.Full_X[0], n * SizeOf(Double));
            if ret = NLOPT_FAILURE then
              begin
                ret := NLOPT_XTOL_REACHED;
                Break;
              end;
            if ret <> NLOPT_XTOL_REACHED then
              Break;
          end;

        { Termination tests. }
        if opt.Stop_Ftol(minf, minf + fdiff_max) then
          begin
            ret := NLOPT_FTOL_REACHED;
            Break;
          end;
        if opt.Stop_X(@x[0], @xprev[0]) then
          begin
            xstep_ok := True;
            for j := 0 to n - 1 do
              begin
                if xtol_abs <> nil then
                  curve := xtol_abs[j]
                else
                  curve := 0;
                if (Abs(xstep[j]) * SUBPLEX_PSI > curve) and
                  (Abs(xstep[j]) * SUBPLEX_PSI > opt.Xtol_Rel * Abs(x[j])) then
                  begin
                    xstep_ok := False;
                    Break;
                  end;
              end;
            if xstep_ok then
              begin
                ret := NLOPT_XTOL_REACHED;
                Break;
              end;
          end;

        { Update the per-coordinate progress vector and step sizes. }
        for i := 0 to n - 1 do
          dx[i] := x[i] - xprev[i];

        if nsubs = 1 then
          scale_ := SUBPLEX_PSI
        else
          begin
            stepnorm := 0;
            dxnorm := 0;
            for i := 0 to n - 1 do
              begin
                stepnorm := stepnorm + Abs(xstep[i]);
                dxnorm := dxnorm + Abs(dx[i]);
              end;
            if stepnorm = 0 then
              scale_ := SUBPLEX_PSI
            else
              scale_ := dxnorm / stepnorm;
            if scale_ < SUBPLEX_OMEGA then
              scale_ := SUBPLEX_OMEGA;
            if scale_ > 1 / SUBPLEX_OMEGA then
              scale_ := 1 / SUBPLEX_OMEGA;
          end;

        for i := 0 to n - 1 do
          if dx[i] = 0 then
            xstep[i] := -(xstep[i] * scale_)
          else
            xstep[i] := CopySign_(xstep[i] * scale_, dx[i]);
      end;
  finally
    DisposeObject(sd);
  end;

  { NLopt maps an internal Nelder-Mead structural failure to XTOL_REACHED. }
  if ret = NLOPT_FAILURE then
    ret := NLOPT_XTOL_REACHED;

  Result := ret;
end;

initialization
  Register_NLOPT_Algorithm(nlopt_LN_SBPLX, @NLOpt_SBPLX_Minimize);

end.
