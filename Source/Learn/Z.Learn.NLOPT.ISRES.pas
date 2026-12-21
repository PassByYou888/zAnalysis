{ ****************************************************************************** }
{ * ISRES: improved stochastic ranking evolution strategy (NLOPT_GN_ISRES)    * }
{ *                                                                            * }
{ * Port of NLopt's isres.c (S. G. Johnson's implementation of Runarsson &     * }
{ * Yao's method): (mu, lambda) evolution strategy with self-adaptive step    * }
{ * sizes, differential variation of the survivors, and stochastic ranking    * }
{ * that lets infeasible individuals survive with probability PF.             * }
{ ****************************************************************************** }
unit Z.Learn.NLOPT.ISRES;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}
{$POINTERMATH ON}

interface

uses
  SysUtils, Math,
  Z.Core,
  Z.Learn.Type_LIB,
  Z.Learn.NLOPT.Types,
  Z.Learn.NLOPT;

{ Entry point registered as nlopt_GN_ISRES. }
function NLOpt_ISRES_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;

implementation

type
  TIntVec = array of Integer;

procedure Sort_By_Key(var irank: TIntVec; const Count: Integer;
  const keys: TLVec);
var
  i, j, key: Integer;
begin
  { Insertion sort on the permutation, comparing through the key array. }
  for i := 1 to Count - 1 do
    begin
      key := irank[i];
      j := i - 1;
      while (j >= 0) and (keys[irank[j]] > keys[key]) do
        begin
          irank[j + 1] := irank[j];
          Dec(j);
        end;
      irank[j + 1] := key;
    end;
end;

function NLOpt_ISRES_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;
const
  ALPHA = 0.2;      { smoothing factor from the paper }
  GAMMA = 0.85;     { step-reduction factor from the paper }
  PHI = 1.0;        { expected rate of convergence }
  PF = 0.45;        { fitness probability }
  SURVIVOR = 1.0 / 7.0;
var
  n, m, p, mp_, pop, survivors, k, i, j, c, ri, rk: Integer;
  sigmas, xs, fval, penalty, x0, results: TLVec;
  irank: TIntVec;
  taup, tau, sigmamax, sigi, xi, gval, hval, gpenalty: Double;
  cand_pen: Double;
  tmpi: Integer;
  taup_rand: Double;
  all_feasible: Boolean;
  feasible: Boolean;
  swapped: Boolean;
  u: Double;
  minf_penalty, minf_gpenalty: Double;
  lb, ub: PLFloat;
  ret: TNloptResult;
  f: Double;
  conn: PNloptConstraint;
  maxdim, dim_: Integer;
begin
  n := opt.N;
  if Length(x) <> n then
    Exit(NLOPT_INVALID_ARGS);
  if n = 0 then
    begin
      minf := 0;
      Exit(NLOPT_SUCCESS);
    end;

  m := opt.Ineq_Count;
  p := opt.Eq_Count;
  mp_ := m + p;

  pop := opt.Population;
  if pop = 0 then
    pop := 20 * (n + 1);
  if pop < 1 then
    begin
      opt.Set_ErrMsg(Format('population %d is too small', [pop]));
      Exit(NLOPT_INVALID_ARGS);
    end;
  survivors := Ceil(pop * SURVIVOR);

  lb := opt.Lower_Bounds_Ptr;
  ub := opt.Upper_Bounds_Ptr;
  for j := 0 to n - 1 do
    if (not NLOPT_Is_Finite(lb[j])) or (not NLOPT_Is_Finite(ub[j])) then
      begin
        opt.Set_ErrMsg('ISRES requires a finite search region');
        Exit(NLOPT_INVALID_ARGS);
      end;

  taup := PHI / Sqrt(2.0 * n);
  tau := PHI / Sqrt(2.0 * Sqrt(1.0 * n));

  { Scratch large enough for the widest constraint block. }
  maxdim := 1;
  for c := 0 to m - 1 do
    begin
      dim_ := opt.Ineq_Item[c]^.m;
      if dim_ > maxdim then
        maxdim := dim_;
    end;
  for c := 0 to p - 1 do
    begin
      dim_ := opt.Eq_Item[c]^.m;
      if dim_ > maxdim then
        maxdim := dim_;
    end;
  SetLength(results, maxdim);

  SetLength(sigmas, pop * n);
  SetLength(xs, pop * n);
  SetLength(fval, pop);
  SetLength(penalty, pop);
  SetLength(x0, n + 1);
  SetLength(irank, pop);

  minf := Infinity;
  minf_penalty := Infinity;
  minf_gpenalty := Infinity;

  for k := 0 to pop - 1 do
    for j := 0 to n - 1 do
      begin
        sigmas[k * n + j] := (ub[j] - lb[j]) / Sqrt(1.0 * n);
        xs[k * n + j] := NLOPT_URand(lb[j], ub[j]);
      end;
  { The user's starting point seeds the first individual. }
  Move(x[0], xs[0], n * SizeOf(Double));

  ret := NLOPT_SUCCESS;

  while True do
    begin
      all_feasible := True;

      for k := 0 to pop - 1 do
        begin
          feasible := True;
          f := opt.Eval(@xs[k * n], nil);
          if opt.Stop_Forced then
            Exit(NLOPT_FORCED_STOP);
          fval[k] := f;
          penalty[k] := 0;

          for c := 0 to m - 1 do
            begin
              conn := opt.Ineq_Item[c];
              opt.Eval_Constraint(conn, @xs[k * n], nil, @results[0]);
              if opt.Stop_Forced then
                Exit(NLOPT_FORCED_STOP);
              for i := 0 to conn^.m - 1 do
                begin
                  gval := results[i];
                  if gval > conn^.tol[i] then
                    feasible := False;
                  if gval < 0 then
                    gval := 0;
                  penalty[k] := penalty[k] + gval * gval;
                end;
            end;

          gpenalty := penalty[k];

          for c := m to mp_ - 1 do
            begin
              conn := opt.Eq_Item[c - m];
              opt.Eval_Constraint(conn, @xs[k * n], nil, @results[0]);
              if opt.Stop_Forced then
                Exit(NLOPT_FORCED_STOP);
              for i := 0 to conn^.m - 1 do
                begin
                  hval := results[i];
                  if Abs(hval) > conn^.tol[i] then
                    feasible := False;
                  penalty[k] := penalty[k] + hval * hval;
                end;
            end;

          if penalty[k] > 0 then
            all_feasible := False;

          { Best-so-far bookkeeping: prefer feasible and low penalty.
            "cand_pen" is the C idiom (feasible ? 0 : penalty[k]). }
          if feasible then
            cand_pen := 0
          else
            cand_pen := penalty[k];
          if ((penalty[k] <= minf_penalty) or feasible)
            and ((fval[k] <= minf) or (minf_gpenalty > 0))
            and ((cand_pen <> minf_penalty) or (fval[k] <> minf)) then
            begin
              if (fval[k] < opt.Minf_Max) and feasible then
                ret := NLOPT_STOPVAL_REACHED
              else if not NLOPT_Is_Inf(minf) then
                begin
                  if opt.Stop_F(fval[k], minf) and
                    opt.Stop_F(cand_pen, minf_penalty) then
                    ret := NLOPT_FTOL_REACHED
                  else if opt.Stop_X(@xs[k * n], @x[0]) then
                    ret := NLOPT_XTOL_REACHED;
                end;
              Move(xs[k * n], x[0], n * SizeOf(Double));
              minf := fval[k];
              if feasible then
                minf_penalty := 0
              else
                minf_penalty := penalty[k];
              if feasible then
                minf_gpenalty := 0
              else
                minf_gpenalty := gpenalty;
              if ret <> NLOPT_SUCCESS then
                Exit(ret);
            end;

          if opt.Stop_Forced then
            ret := NLOPT_FORCED_STOP
          else if opt.Stop_Evals then
            ret := NLOPT_MAXEVAL_REACHED
          else if opt.Stop_Time then
            ret := NLOPT_MAXTIME_REACHED;
          if ret <> NLOPT_SUCCESS then
            Exit(ret);
        end;

      { Ranking: objective order when everything is feasible, otherwise
        Runarsson & Yao's stochastic ranking. }
      for k := 0 to pop - 1 do
        irank[k] := k;
      if all_feasible then
        Sort_By_Key(irank, pop, fval)
      else
        begin
          for i := 0 to pop - 1 do
            begin
              swapped := False;
              for j := 0 to pop - 2 do
                begin
                  u := NLOPT_URand(0.0, 1.0);
                  if (u < PF) or ((penalty[irank[j]] = 0) and (penalty[irank[j + 1]] = 0)) then
                    begin
                      if fval[irank[j]] > fval[irank[j + 1]] then
                        begin
                          tmpi := irank[j];
                          irank[j] := irank[j + 1];
                          irank[j + 1] := tmpi;
                          swapped := True;
                        end;
                    end
                  else if penalty[irank[j]] > penalty[irank[j + 1]] then
                    begin
                      tmpi := irank[j];
                      irank[j] := irank[j + 1];
                      irank[j + 1] := tmpi;
                      swapped := True;
                    end;
                end;
              if not swapped then
                Break;
            end;
        end;

      { Standard mutation for the non-survivors. }
      for k := survivors to pop - 1 do
        begin
          taup_rand := taup * NLOPT_NRand(0, 1);
          rk := irank[k];
          i := k mod survivors;
          ri := irank[i];
          for j := 0 to n - 1 do
            begin
              sigmamax := (ub[j] - lb[j]) / Sqrt(1.0 * n);
              sigmas[rk * n + j] := sigmas[ri * n + j]
                * Exp(taup_rand + tau * NLOPT_NRand(0, 1));
              if sigmas[rk * n + j] > sigmamax then
                sigmas[rk * n + j] := sigmamax;
              repeat
                xs[rk * n + j] := xs[ri * n + j]
                  + sigmas[rk * n + j] * NLOPT_NRand(0, 1);
              until (xs[rk * n + j] >= lb[j]) and (xs[rk * n + j] <= ub[j]);
              sigmas[rk * n + j] := sigmas[ri * n + j] + ALPHA *
                (sigmas[rk * n + j] - sigmas[ri * n + j]);
            end;
        end;

      { Differential variation of the survivors. }
      Move(xs[0], x0[0], n * SizeOf(Double));
      for k := 0 to survivors - 1 do
        begin
          taup_rand := taup * NLOPT_NRand(0, 1);
          rk := irank[k];
          for j := 0 to n - 1 do
            begin
              xi := xs[rk * n + j];
              if k + 1 < survivors then
                xs[rk * n + j] := xs[rk * n + j] + GAMMA * (x0[j] - xs[(k + 1) * n + j]);
              if (k + 1 = survivors) or (xs[rk * n + j] < lb[j]) or (xs[rk * n + j] > ub[j]) then
                begin
                  sigmamax := (ub[j] - lb[j]) / Sqrt(1.0 * n);
                  sigi := sigmas[rk * n + j];
                  sigmas[rk * n + j] := sigmas[rk * n + j]
                    * Exp(taup_rand + tau * NLOPT_NRand(0, 1));
                  if sigmas[rk * n + j] > sigmamax then
                    sigmas[rk * n + j] := sigmamax;
                  repeat
                    xs[rk * n + j] := xi + sigmas[rk * n + j] * NLOPT_NRand(0, 1);
                  until (xs[rk * n + j] >= lb[j]) and (xs[rk * n + j] <= ub[j]);
                  sigmas[rk * n + j] := sigi + ALPHA * (sigmas[rk * n + j] - sigi);
                end;
            end;
        end;
    end;
end;

initialization
  Register_NLOPT_Algorithm(nlopt_GN_ISRES, @NLOpt_ISRES_Minimize);

end.
