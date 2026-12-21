{ ****************************************************************************** }
{ * Evolutionary strategy with Cauchy mutation (NLOPT_GN_ESCH)               * }
{ *                                                                            * }
{ * Port of NLopt's esch.c (Carlos Henrique da Silva Santos): a (mu + lambda)  * }
{ * evolution strategy with uniform crossover and Cauchy-distributed mutation. * }
{ * Parents and offspring are merged, ranked by fitness, and the best MU are   * }
{ * kept for the next generation.                                              * }
{ ****************************************************************************** }
unit Z.Learn.NLOPT.ESCH;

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

{ Entry point registered as nlopt_GN_ESCH. }
function NLOpt_ESCH_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;

implementation

const
  PI_ = 3.14159265358979323846;
  { The Cauchy sampler is truncated to [-band/2, band/2] and folded, using the
    same constants as esch.c (mi = 0, t = 1, band = 10). }
  CAUCHY_T = 1.0;
  CAUCHY_BAND = 10.0;
  DEFAULT_PARENTS = 40;
  DEFAULT_OFFSPRING = 60;

type
  TIndividual = record
    Params: TLVec;
    Fitness: Double;
  end;
  TIndividualArray = array of TIndividual;

{ Cauchy-distributed value mapped onto [Min_, Max_], as randcauchy() does. }
function Rand_Cauchy(const Min_, Max_: Double): Double;
var
  u, mit, limit_inf, limit_sup: Double;
begin
  limit_inf := -(CAUCHY_BAND * 0.5);
  limit_sup := CAUCHY_BAND * 0.5;
  repeat
    u := NLOPT_URand(0.0, 1.0);
    mit := CAUCHY_T * Tan((u - 0.5) * PI_) + 0.0;
  until (mit >= limit_inf) and (mit <= limit_sup);
  if mit < 0 then
    mit := -mit
  else
    mit := mit + CAUCHY_BAND * 0.5;
  Result := Min_ + (Max_ - Min_) * (mit / CAUCHY_BAND);
end;

procedure Sort_Individuals(var a: TIndividualArray; const Count: Integer);
var
  i, j: Integer;
  key: TIndividual;
begin
  { Insertion sort by fitness; populations are tiny and determinism matters
    more than asymptotics here. }
  for i := 1 to Count - 1 do
    begin
      key := a[i];
      j := i - 1;
      while (j >= 0) and (a[j].Fitness > key.Fitness) do
        begin
          a[j + 1] := a[j];
          Dec(j);
        end;
      a[j + 1] := key;
    end;
end;

function NLOpt_ESCH_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;
var
  n, np_, no_, i, item, id: Integer;
  parents, offsprings, total: TIndividualArray;
  parent1, parent2, crosspoint, totalmutation, contmutation: Integer;
  idoffmutation, paramoffmutation: Integer;
  ret: TNloptResult;
  fit: Double;
  lb, ub: PLFloat;
begin
  n := opt.N;
  if Length(x) <> n then
    Exit(NLOPT_INVALID_ARGS);

  np_ := opt.Population;
  no_ := 0;
  if np_ <> 0 then
    no_ := Trunc(np_ * 1.5);
  if np_ = 0 then
    np_ := DEFAULT_PARENTS;
  if no_ = 0 then
    no_ := DEFAULT_OFFSPRING;
  if (np_ < 1) or (no_ < 1) then
    begin
      opt.Set_ErrMsg(Format('populations %d, %d are too small', [np_, no_]));
      Exit(NLOPT_INVALID_ARGS);
    end;

  lb := opt.Lower_Bounds_Ptr;
  ub := opt.Upper_Bounds_Ptr;
  minf := Infinity;
  ret := NLOPT_SUCCESS;

  SetLength(parents, np_);
  SetLength(offsprings, no_);
  SetLength(total, np_ + no_);
  for i := 0 to np_ - 1 do
    SetLength(parents[i].Params, n);
  for i := 0 to no_ - 1 do
    SetLength(offsprings[i].Params, n);

  { Initial population: Cauchy samples across the whole box, except the first
    parent which is the user's starting guess. }
  for id := 0 to np_ - 1 do
    for item := 0 to n - 1 do
      parents[id].Params[item] := Rand_Cauchy(lb[item], ub[item]);
  Move(x[0], parents[0].Params[0], n * SizeOf(Double));

  for id := 0 to no_ - 1 do
    for item := 0 to n - 1 do
      offsprings[id].Params[item] := Rand_Cauchy(lb[item], ub[item]);

  { Evaluate the parents. }
  for id := 0 to np_ - 1 do
    begin
      fit := opt.Eval(@parents[id].Params[0], nil);
      parents[id].Fitness := fit;
      if minf > fit then
        begin
          minf := fit;
          Move(parents[id].Params[0], x[0], n * SizeOf(Double));
        end;
      if opt.Stop_Forced then
        Exit(NLOPT_FORCED_STOP)
      else if minf < opt.Minf_Max then
        Exit(NLOPT_STOPVAL_REACHED)
      else if opt.Stop_Evals then
        Exit(NLOPT_MAXEVAL_REACHED)
      else if opt.Stop_Time then
        Exit(NLOPT_MAXTIME_REACHED);
    end;

  { Generations. }
  while True do
    begin
      for id := 0 to no_ - 1 do
        begin
          parent1 := NLOPT_IRand(np_);
          parent2 := NLOPT_IRand(np_);
          crosspoint := NLOPT_IRand(n);
          for item := 0 to crosspoint - 1 do
            offsprings[id].Params[item] := parents[parent1].Params[item];
          for item := crosspoint to n - 1 do
            offsprings[id].Params[item] := parents[parent2].Params[item];
        end;

      totalmutation := (no_ * n) div 10;
      if totalmutation < 1 then
        totalmutation := 1;
      for contmutation := 0 to totalmutation - 1 do
        begin
          idoffmutation := NLOPT_IRand(no_);
          paramoffmutation := NLOPT_IRand(n);
          offsprings[idoffmutation].Params[paramoffmutation] :=
            Rand_Cauchy(lb[paramoffmutation], ub[paramoffmutation]);
        end;

      for id := 0 to no_ - 1 do
        begin
          fit := opt.Eval(@offsprings[id].Params[0], nil);
          offsprings[id].Fitness := fit;
          if minf > fit then
            begin
              minf := fit;
              Move(offsprings[id].Params[0], x[0], n * SizeOf(Double));
            end;
          if opt.Stop_Forced then
            Exit(NLOPT_FORCED_STOP)
          else if minf < opt.Minf_Max then
            Exit(NLOPT_STOPVAL_REACHED)
          else if opt.Stop_Evals then
            Exit(NLOPT_MAXEVAL_REACHED)
          else if opt.Stop_Time then
            Exit(NLOPT_MAXTIME_REACHED);
        end;

      { Selection: merge both populations, rank, keep the best NP as parents. }
      for i := 0 to np_ - 1 do
        total[i] := parents[i];
      for i := 0 to no_ - 1 do
        total[np_ + i] := offsprings[i];
      Sort_Individuals(total, np_ + no_);
      for i := 0 to np_ - 1 do
        parents[i] := total[i];
      for i := 0 to no_ - 1 do
        offsprings[i] := total[np_ + i];
    end;
end;

initialization
  Register_NLOPT_Algorithm(nlopt_GN_ESCH, @NLOpt_ESCH_Minimize);

end.
