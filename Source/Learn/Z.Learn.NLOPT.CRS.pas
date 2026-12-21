{ ****************************************************************************** }
{ * CRS2 with local mutation (NLOPT_GN_CRS2_LM)                               * }
{ *                                                                            * }
{ * Port of NLopt's crs.c: controlled random search maintains a population of  * }
{ * random points, repeatedly builds a trial point by reflecting a random      * }
{ * population vertex through the centroid of the remaining ones, and applies  * }
{ * "local mutation" steps around the incumbent when the trial is rejected.   * }
{ * The population ordering is kept in a sorted index array instead of the C   * }
{ * red-black tree; semantics (best = smallest objective) are identical.       * }
{ ****************************************************************************** }
unit Z.Learn.NLOPT.CRS;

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

{ Entry point registered as nlopt_GN_CRS2_LM. }
function NLOpt_CRS_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;

implementation

const
  { Number of local mutation steps tried before a fresh random trial. }
  NUM_MUTATION = 1;

type
  TIntVec = array of Integer;

  TCrS_Data = class
  public
    Opt: TNloptOpt;
    N: Integer;        // dimension
    NP: Integer;       // population size
    LB, UB: PLFloat;   // bounds, 0-based
    PS: TLVec;         // NP tuples of (1 + N) values: [f, x...]
    P: TLVec;          // scratch trial tuple
    Ord_: TIntVec;     // population indices sorted by objective
    XBest: TLVec;      // previous best point, for the xtol test
    function Tuple(const i: Integer): PLFloat;
  end;

function TCrS_Data.Tuple(const i: Integer): PLFloat;
begin
  Result := @PS[i * (N + 1)];
end;

{ Re-sort the population index list after the entry at Position moved to a
  strictly smaller objective value. }
procedure Resort_Up(const d: TCrS_Data; const Position: Integer);
var
  idx, j: Integer;
  f: Double;
begin
  idx := d.Ord_[Position];
  f := d.Tuple(idx)^;
  j := Position;
  while (j > 0) and (d.Tuple(d.Ord_[j - 1])^ > f) do
    begin
      d.Ord_[j] := d.Ord_[j - 1];
      Dec(j);
    end;
  d.Ord_[j] := idx;
end;

procedure Full_Sort(const d: TCrS_Data);
var
  i, j, idx: Integer;
begin
  for i := 0 to d.NP - 1 do
    d.Ord_[i] := i;
  { Insertion sort: population sizes are small and this keeps the code
    dependency-free and deterministic. }
  for i := 1 to d.NP - 1 do
    begin
      idx := d.Ord_[i];
      j := i - 1;
      while (j >= 0) and (d.Tuple(d.Ord_[j])^ > d.Tuple(idx)^) do
        begin
          d.Ord_[j + 1] := d.Ord_[j];
          Dec(j);
        end;
      d.Ord_[j + 1] := idx;
    end;
end;

{ Build a CRS trial point in d.P[1..N]:
    x = 2*G - x_n, with x_0 the best vertex and x_1..x_n distinct random
  vertices, G the centroid of x_0..x_(n-1). The sampling of the n vertices
  follows Vitter's method A, exactly as in crs.c. }
{ NOTE: braces must never appear inside a brace comment. Delphi does not
  nest comments, so a sub-expression such as x_(n-1) written with braces
  would terminate the comment early and turn the remainder into code.
  Subscripts are therefore written with parentheses. }
procedure Random_Trial(const d: TCrS_Data);
var
  n, n1, i, k, i0, jn: Integer;
  Rest_Left, Pick_Left, Free_Left: Integer;
  q, v: Double;
  xi: PLFloat;
begin
  n := d.N;
  n1 := n + 1;
  i0 := d.Ord_[0];
  Move(d.Tuple(i0)[1], d.P[1], n * SizeOf(Double));

  jn := NLOPT_IRand(n);

  { Nleft / nleft of the C code: Rest_Left counts positions still available,
    Pick_Left counts vertices still to select, Free_Left is their difference. }
  Rest_Left := d.NP - 1;
  Pick_Left := n;
  Free_Left := Rest_Left - Pick_Left;
  i := 0;
  if i = i0 then
    Inc(i);
  while Pick_Left > 1 do
    begin
      q := Free_Left / Rest_Left;
      v := NLOPT_URand(0.0, 1.0);
      while q > v do
        begin
          Inc(i);
          if i = i0 then
            Inc(i);
          Dec(Free_Left);
          Dec(Rest_Left);
          q := q * Free_Left / Rest_Left;
        end;
      xi := d.Tuple(i);
      if jn = 0 then
        for k := 1 to n do
          d.P[k] := d.P[k] - xi[k] * (0.5 * n)
      else
        for k := 1 to n do
          d.P[k] := d.P[k] + xi[k];
      Dec(jn);
      Inc(i);
      if i = i0 then
        Inc(i);
      Dec(Rest_Left);
      Dec(Pick_Left);
    end;
  i := i + NLOPT_IRand(Rest_Left);
  if i = i0 then
    Inc(i);
  xi := d.Tuple(i);
  if jn = 0 then
    for k := 1 to n do
      d.P[k] := d.P[k] - xi[k] * (0.5 * n)
  else
    for k := 1 to n do
      d.P[k] := d.P[k] + xi[k];

  for k := 1 to n do
    begin
      d.P[k] := d.P[k] * (2.0 / n);
      if d.P[k] > d.UB[k - 1] then
        d.P[k] := d.UB[k - 1]
      else if d.P[k] < d.LB[k - 1] then
        d.P[k] := d.LB[k - 1];
    end;
end;

{ Evaluates one trial point and installs it into the population if it beats
  the current worst member. }
function CRS_Trial(const d: TCrS_Data): TNloptResult;
var
  best, worst: Integer;
  mutation, i, n, worst_pos: Integer;
  w: Double;
  xi_best: PLFloat;
  f: Double;
begin
  n := d.N;
  best := d.Ord_[0];
  worst := d.Ord_[d.NP - 1];
  worst_pos := d.NP - 1;
  mutation := NUM_MUTATION;
  Random_Trial(d);

  while True do
    begin
      f := d.Opt.Eval(@d.P[1], nil);
      if d.Opt.Stop_Forced then
        Exit(NLOPT_FORCED_STOP);
      if f < d.Tuple(worst)^ then
        Break;
      if d.Opt.Stop_Evals then
        Exit(NLOPT_MAXEVAL_REACHED);
      if d.Opt.Stop_Time then
        Exit(NLOPT_MAXTIME_REACHED);
      if mutation > 0 then
        begin
          { Local mutation around the current best point. }
          xi_best := d.Tuple(best);
          for i := 1 to n do
            begin
              w := NLOPT_URand(0.0, 1.0);
              d.P[i] := xi_best[i] * (1 + w) - w * d.P[i];
              if d.P[i] > d.UB[i - 1] then
                d.P[i] := d.UB[i - 1]
              else if d.P[i] < d.LB[i - 1] then
                d.P[i] := d.LB[i - 1];
            end;
          Dec(mutation);
        end
      else
        begin
          Random_Trial(d);
          mutation := NUM_MUTATION;
        end;
    end;

  d.P[0] := f;
  Move(d.P[0], d.Tuple(worst)^, (n + 1) * SizeOf(Double));
  Resort_Up(d, worst_pos);
  Result := NLOPT_SUCCESS;
end;

function NLOpt_CRS_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;
var
  n, i, j, np: Integer;
  d: TCrS_Data;
  best: Integer;
  f: Double;
  ret: TNloptResult;
begin
  n := opt.N;
  if Length(x) <> n then
    Exit(NLOPT_INVALID_ARGS);
  if n = 0 then
    begin
      minf := 0;
      Exit(NLOPT_SUCCESS);
    end;

  np := opt.Population;
  if np = 0 then
    np := 10 * (n + 1);
  if np < n + 1 then
    begin
      opt.Set_ErrMsg(Format('population %d should be >= dimension + 1 = %d',
        [np, n + 1]));
      Exit(NLOPT_INVALID_ARGS);
    end;

  d := TCrS_Data.Create;
  try
    d.Opt := opt;
    d.N := n;
    d.NP := np;
    d.LB := opt.Lower_Bounds_Ptr;
    d.UB := opt.Upper_Bounds_Ptr;
    SetLength(d.PS, (np + 1) * (n + 1));
    SetLength(d.P, n + 1);
    SetLength(d.Ord_, np);
    SetLength(d.XBest, n);

    { First population member: the user's starting point. }
    d.PS[0] := opt.Eval(@x[0], nil);
    Move(x[0], d.PS[1], n * SizeOf(Double));
    ret := NLOPT_SUCCESS;
    if d.PS[0] < opt.Minf_Max then
      ret := NLOPT_STOPVAL_REACHED
    else if opt.Stop_Evals then
      ret := NLOPT_MAXEVAL_REACHED
    else if opt.Stop_Time then
      ret := NLOPT_MAXTIME_REACHED;

    { Remaining members are drawn uniformly from the (finite) box. }
    if ret = NLOPT_SUCCESS then
      for i := 1 to np - 1 do
        begin
          for j := 1 to n do
            d.PS[i * (n + 1) + j] := NLOPT_URand(d.LB[j - 1], d.UB[j - 1]);
          f := opt.Eval(@d.PS[i * (n + 1) + 1], nil);
          d.PS[i * (n + 1)] := f;
          if f < opt.Minf_Max then
            begin
              ret := NLOPT_STOPVAL_REACHED;
              Break;
            end;
          if opt.Stop_Evals then
            begin
              ret := NLOPT_MAXEVAL_REACHED;
              Break;
            end;
          if opt.Stop_Time then
            begin
              ret := NLOPT_MAXTIME_REACHED;
              Break;
            end;
        end;

    Full_Sort(d);
    best := d.Ord_[0];
    minf := d.Tuple(best)^;
    Move(d.Tuple(best)[1], x[0], n * SizeOf(Double));
    Move(x[0], d.XBest[0], n * SizeOf(Double));

    { Global search loop; a positive code from the population setup is
      returned together with the best point found so far, as in crs.c. }
    while ret = NLOPT_SUCCESS do
      begin
        ret := CRS_Trial(d);
        if ret = NLOPT_SUCCESS then
          begin
            best := d.Ord_[0];
            if d.Tuple(best)^ < minf then
              begin
                if d.Tuple(best)^ < opt.Minf_Max then
                  ret := NLOPT_STOPVAL_REACHED
                else if opt.Stop_F(d.Tuple(best)^, minf) then
                  ret := NLOPT_FTOL_REACHED
                else if opt.Stop_X(@d.Tuple(best)[1], @d.XBest[0]) then
                  ret := NLOPT_XTOL_REACHED;
                minf := d.Tuple(best)^;
                Move(d.Tuple(best)[1], x[0], n * SizeOf(Double));
                Move(x[0], d.XBest[0], n * SizeOf(Double));
              end;
            if ret <> NLOPT_SUCCESS then
              begin
                if opt.Stop_Evals then
                  ret := NLOPT_MAXEVAL_REACHED
                else if opt.Stop_Time then
                  ret := NLOPT_MAXTIME_REACHED;
              end;
          end;
      end;
    Result := ret;
  finally
    DisposeObject(d);
  end;
end;

initialization
  Register_NLOPT_Algorithm(nlopt_GN_CRS2_LM, @NLOpt_CRS_Minimize);

end.
