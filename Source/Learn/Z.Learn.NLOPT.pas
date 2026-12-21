{ ****************************************************************************** }
{ * NLopt-compatible optimizer object and algorithm dispatcher                 * }
{ *                                                                            * }
{ * This unit provides the object-oriented layer of NLopt in Pascal:           * }
{ *   - create an optimizer for an algorithm and a dimension                  * }
{ *   - register objective, bounds, constraints and stopping criteria         * }
{ *   - run the optimizer and obtain the NLopt result code                    * }
{ *                                                                            * }
{ * The algorithm implementations live in separate Z.Learn.NLOPT.* units and  * }
{ * call Register_NLOPT_Algorithm() from their initialization section, so the * }
{ * dispatcher stays decoupled from the individual ports.                     * }
{ ****************************************************************************** }
unit Z.Learn.NLOPT;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{ Z.Define.inc turns typed-pointer arithmetic off globally. The NLopt ports
  index raw double buffers exactly like the C sources, so re-enable the
  directive for this unit only. }
{$POINTERMATH ON}

interface

uses
  SysUtils, Math,
  Z.Core,
  Z.Learn.Type_LIB,
  Z.Learn.NLOPT.Types;

type
  TNloptOpt = class;

  { Signature of an algorithm entry point. The callback minimizes the
    sign-adjusted internal objective already exposed by TNloptOpt.Eval();
    the facade flips the result back for maximization problems. }
  TNloptAlgorithmProc = function(const opt: TNloptOpt;
    var x: TLVec; var minf: Double): TNloptResult;

  TNloptOpt = class(TCore_InterfacedObject_Intermediate)
  private
    FAlgorithm: TNloptAlgorithm;
    FN: Integer;
    FLower, FUpper: TLVec;
    FObjective: TNloptFunc;
    FObjectiveData: Pointer;
    FObjectivePrecond: TNloptPrecond;
    FMaximize: Boolean;
    FIneq, FEq: TNloptConstraintArray;
    FStopVal, FFtolRel, FFtolAbs, FXtolRel: Double;
    FXtolAbs, FXWeights: TLVec;
    FMaxEval: Integer;
    FNumEvals: Integer;
    FMaxTime: Double;
    FForceStop: Boolean;
    FErrMsg: string;
    FLocalOpt: TNloptOpt;
    FPopulation, FVectorStorage: Integer;
    FInitialStep: TLVec;
    FParams: TNloptParamArray;
    FStartTime: Double;

    function Get_N: Integer;
    function Get_Lower_Bounds_Ptr: PLFloat;
    function Get_Upper_Bounds_Ptr: PLFloat;
    function Get_Xtol_Abs_Ptr: PLFloat;
    function Get_X_Weights_Ptr: PLFloat;
    function Get_Sign: Double;
    function Get_Minf_Max: Double;
    function Get_Ineq_Count: Integer;
    function Get_Eq_Count: Integer;
    function Get_Ineq(const index: Integer): PNloptConstraint;
    function Get_Eq(const index: Integer): PNloptConstraint;
    function Set_Error(const code: TNloptResult; const msg: string): TNloptResult;

    { Validate the box and run the algorithm entry point on the current
      dimension. Shared by the plain and the fixed-dimension paths. }
    function Dispatch(const proc: TNloptAlgorithmProc;
      var x: TLVec; var opt_f: Double): TNloptResult;

    { Fixed-dimension elimination (elimdim of optimize.c): coordinates with
      lb == ub are dropped, the callbacks are wrapped so that the user
      function still sees all n coordinates, and the algorithm runs on the
      reduced problem. }
    function Run_Elimdim(const proc: TNloptAlgorithmProc;
      var x: TLVec; var opt_f: Double): TNloptResult;

    procedure Copy_Settings_From(const src: TNloptOpt);
  public
    constructor Create(const alg: TNloptAlgorithm; const n: Integer);
    destructor Destroy; override;

    { Deep copy, equivalent to nlopt_copy(). }
    function Clone: TNloptOpt;

    { Deep copy that runs a different algorithm. Multi-level methods (MLSL,
      AUGLAG) need an inner optimizer with the same objective and bounds but a
      local algorithm, which plain Clone cannot express. }
    function Clone_As(const alg: TNloptAlgorithm): TNloptOpt;

    { Merge the evaluation count of a nested optimizer into this one. The
      nested run consumes the same objective, so the parent's maxeval criterion
      and reported numevals must include it. }
    procedure Add_Num_Evals(const count: Integer);

    { Seconds still available before the maxtime deadline; 0 means unlimited. }
    function Remaining_Time: Double;

    { Run the optimizer in place; x holds the starting point on entry and the
      best point found on exit. Returns an NLopt result code. }
    function Optimize(var x: TLVec; var opt_f: Double): TNloptResult; overload;
    function Optimize_Ptr(const x: PLFloat; var opt_f: Double): TNloptResult;

    { Nested-run entry point, equivalent to nlopt_optimize_limited(): the
      extra maxeval/maxtime can only tighten the child's own limits. Inner
      optimizers driven by MMA (dual subproblem) and AUGLAG must never outlive
      the budget of the parent run. }
    function Optimize_Limited(var x: TLVec; var opt_f: Double;
      const maxeval: Integer; const maxtime: Double): TNloptResult;

    { Objective registration. }
    function Set_Min_Objective(const f: TNloptFunc;
      const f_data: Pointer): TNloptResult;
    function Set_Max_Objective(const f: TNloptFunc;
      const f_data: Pointer): TNloptResult;
    function Set_Precond_Min_Objective(const f: TNloptFunc;
      const pre: TNloptPrecond; const f_data: Pointer): TNloptResult;
    function Set_Precond_Max_Objective(const f: TNloptFunc;
      const pre: TNloptPrecond; const f_data: Pointer): TNloptResult;

    { Bounds. Every component defaults to -Inf..+Inf. }
    function Set_Lower_Bounds(const lb: PLFloat): TNloptResult;
    function Set_Lower_Bounds_Vec(const lb: TLVec): TNloptResult;
    function Set_Lower_Bounds1(const lb: Double): TNloptResult;
    function Set_Lower_Bound(const i: Integer; const lb: Double): TNloptResult;
    function Get_Lower_Bounds(const lb: PLFloat): TNloptResult;
    function Set_Upper_Bounds(const ub: PLFloat): TNloptResult;
    function Set_Upper_Bounds_Vec(const ub: TLVec): TNloptResult;
    function Set_Upper_Bounds1(const ub: Double): TNloptResult;
    function Set_Upper_Bound(const i: Integer; const ub: Double): TNloptResult;
    function Get_Upper_Bounds(const ub: PLFloat): TNloptResult;

    { Constraints. Algorithms that cannot use them reject the registration
      immediately, exactly like NLopt does. }
    function Remove_Inequality_Constraints: TNloptResult;
    function Add_Inequality_Constraint(const fc: TNloptFunc;
      const fc_data: Pointer; const tol: Double): TNloptResult;
    function Add_Inequality_MConstraint(const m: Integer;
      const fc: TNloptMFunc; const fc_data: Pointer;
      const tol: TLVec): TNloptResult;
    function Remove_Equality_Constraints: TNloptResult;
    function Add_Equality_Constraint(const h: TNloptFunc;
      const h_data: Pointer; const tol: Double): TNloptResult;
    function Add_Equality_MConstraint(const m: Integer;
      const h: TNloptMFunc; const h_data: Pointer;
      const tol: TLVec): TNloptResult;

    { Stopping criteria. }
    function Set_Stopval(const v: Double): TNloptResult;
    function Get_Stopval: Double;
    function Set_Ftol_Rel(const tol: Double): TNloptResult;
    function Get_Ftol_Rel: Double;
    function Set_Ftol_Abs(const tol: Double): TNloptResult;
    function Get_Ftol_Abs: Double;
    function Set_Xtol_Rel(const tol: Double): TNloptResult;
    function Get_Xtol_Rel: Double;
    function Set_Xtol_Abs1(const tol: Double): TNloptResult;
    function Set_Xtol_Abs(const tol: PLFloat): TNloptResult;
    function Get_Xtol_Abs(const tol: PLFloat): TNloptResult;
    function Set_X_Weights1(const w: Double): TNloptResult;
    function Set_X_Weights(const w: PLFloat): TNloptResult;
    function Get_X_Weights(const w: PLFloat): TNloptResult;
    function Set_Maxeval(const v: Integer): TNloptResult;
    function Get_Maxeval: Integer;
    function Get_Num_Evals: Integer;
    function Set_Maxtime(const v: Double): TNloptResult;
    function Get_Maxtime: Double;
    function Force_Stop: TNloptResult;
    function Set_Force_Stop(const v: Boolean): TNloptResult;
    function Get_Force_Stop: Boolean;

    { Algorithm-specific parameters. }
    function Get_Algorithm: TNloptAlgorithm;
    function Get_Dimension: Integer;
    function Get_ErrMsg: string;
    { Overwrite the diagnostic message, used by algorithms that need to
      report why they stopped with NLOPT_FAILURE. }
    procedure Set_ErrMsg(const msg: string);

    function Set_Param(const name_: string; const val: Double): TNloptResult;
    function Get_Param(const name_: string; const defaultval: Double): Double;
    function Has_Param(const name_: string): Boolean;
    function Num_Params: Integer;
    function Nth_Param(const index: Integer): string;

    function Set_Local_Optimizer(const local: TNloptOpt): TNloptResult;
    function Get_Local_Optimizer: TNloptOpt;
    function Ensure_Local_Optimizer(const default_alg: TNloptAlgorithm): TNloptOpt;
    function Set_Population(const pop: Integer): TNloptResult;
    function Get_Population: Integer;
    function Set_Vector_Storage(const dim: Integer): TNloptResult;
    function Get_Vector_Storage: Integer;

    function Set_Default_Initial_Step(const x: PLFloat): TNloptResult;
    function Set_Initial_Step(const dx: PLFloat): TNloptResult;
    function Set_Initial_Step_Vec(const dx: TLVec): TNloptResult;
    function Set_Initial_Step1(const dx: Double): TNloptResult;
    function Get_Initial_Step(const x: PLFloat; const dx: PLFloat): TNloptResult;
    function Get_Initial_Step_Vec(const x: PLFloat): TLVec;
    function Has_Initial_Step: Boolean;

    { ---- accessors used by the Z.Learn.NLOPT.* algorithm units ---- }
    { Evaluate the objective once, flip the sign for maximization and count
      the evaluation. gradient may be nil when derivatives are not required. }
    function Eval(const x: PLFloat; const grad: PLFloat): Double;
    { Same as Eval but maps out-of-bounds or non-finite results to +Inf,
      which is what NLopt's internal f_bound/f_noderiv wrappers do. }
    function Eval_Bounded(const x: PLFloat; const grad: PLFloat): Double;
    { Evaluate scalar component `k` of a constraint and write into result[0]. }
    procedure Eval_Constraint(const c: PNloptConstraint;
      const x: PLFloat; const grad: PLFloat; const result_: PLFloat);

    function Stop_Ftol(const f, oldf: Double): Boolean;
    function Stop_F(const f, oldf: Double): Boolean;
    function Stop_X(const x, oldx: PLFloat): Boolean;
    function Stop_DX(const x, dx: PLFloat): Boolean;
    function Stop_Xs(const xs, oldxs, scale_min, scale_max: PLFloat): Boolean;
    function Stop_Evals: Boolean;
    function Stop_Time: Boolean;
    function Stop_Eval_Time: Boolean;
    function Stop_Forced: Boolean;

    property N: Integer read Get_N;
    property Lower_Bounds_Ptr: PLFloat read Get_Lower_Bounds_Ptr;
    property Upper_Bounds_Ptr: PLFloat read Get_Upper_Bounds_Ptr;
    property Xtol_Abs_Ptr: PLFloat read Get_Xtol_Abs_Ptr;
    property X_Weights_Ptr: PLFloat read Get_X_Weights_Ptr;
    property Objective: TNloptFunc read FObjective;
    property Objective_Data: Pointer read FObjectiveData;
    { CCSAQ forwards this preconditioner into its quadratic subproblem model. }
    property Objective_Precond: TNloptPrecond read FObjectivePrecond;
    property Max_Objective: Boolean read FMaximize;
    property Internal_Sign: Double read Get_Sign;
    { Stopval expressed in the internal minimization sign convention. }
    property Minf_Max: Double read Get_Minf_Max;
    property Ineq_Count: Integer read Get_Ineq_Count;
    property Eq_Count: Integer read Get_Eq_Count;
    property Ineq_Item[const index: Integer]: PNloptConstraint read Get_Ineq;
    property Eq_Item[const index: Integer]: PNloptConstraint read Get_Eq;

    { Scalar dimensions, i.e. the sum of every constraint's component count.
      MMA sizes its dual problem with Ineq_Dim; AUGLAG sizes its scratch
      buffers with Max_Constraint_Dim. }
    function Ineq_Dim: Integer;
    function Eq_Dim: Integer;
    function Max_Constraint_Dim: Integer;
    property Population: Integer read FPopulation;
    property Vector_Storage: Integer read FVectorStorage;
    property Max_Eval: Integer read FMaxEval;
    property Max_Time: Double read FMaxTime;
    property Ftol_Rel: Double read FFtolRel;
    property Ftol_Abs: Double read FFtolAbs;
    property Xtol_Rel: Double read FXtolRel;
  end;

{ Registration used by each algorithm unit. }
procedure Register_NLOPT_Algorithm(const alg: TNloptAlgorithm;
  const proc: TNloptAlgorithmProc);
function Find_NLOPT_Algorithm(const alg: TNloptAlgorithm): TNloptAlgorithmProc;
function Is_NLOPT_Algorithm_Available(const alg: TNloptAlgorithm): Boolean;

{ Which constraint kinds an algorithm accepts, mirroring the tables in
  NLopt's api/options.c. Exported because multi-level algorithms (AUGLAG in
  particular) must know whether the inner optimizer can take the inequality
  constraints directly or has to see them through a penalty term. }
function NLOPT_Algorithm_Supports_Inequality(const alg: TNloptAlgorithm): Boolean;
function NLOPT_Algorithm_Supports_Equality(const alg: TNloptAlgorithm): Boolean;

implementation

type
  TAlgorithmSlot = record
    Proc: TNloptAlgorithmProc;
  end;

var
  Algorithm_Slots: array[TNloptAlgorithm] of TAlgorithmSlot;

procedure Register_NLOPT_Algorithm(const alg: TNloptAlgorithm;
  const proc: TNloptAlgorithmProc);
begin
  Algorithm_Slots[alg].Proc := proc;
end;

function Find_NLOPT_Algorithm(const alg: TNloptAlgorithm): TNloptAlgorithmProc;
begin
  if (Ord(alg) < 0) or (Ord(alg) >= Ord(nlopt_NUM_ALGORITHMS)) then
    Result := nil
  else
    Result := Algorithm_Slots[alg].Proc;
end;

function Is_NLOPT_Algorithm_Available(const alg: TNloptAlgorithm): Boolean;
begin
  Result := Assigned(Find_NLOPT_Algorithm(alg));
end;

{ ------------------------------------------------------------------------- }
{ Small vector helpers, matching the arithmetic of NLopt's stop.c.          }
{ ------------------------------------------------------------------------- }

function Sc_Value(const x, s_min, s_max: Double): Double;
begin
  Result := s_min + x * (s_max - s_min);
end;

function Vector_Norm(const n: Integer; const vec, w, scale_min,
  scale_max: PLFloat): Double;
var
  i: Integer;
begin
  Result := 0;
  if (scale_min <> nil) and (scale_max <> nil) then
    begin
      if w <> nil then
        for i := 0 to n - 1 do
          Result := Result + w[i] * Abs(Sc_Value(vec[i], scale_min[i], scale_max[i]))
      else
        for i := 0 to n - 1 do
          Result := Result + Abs(Sc_Value(vec[i], scale_min[i], scale_max[i]));
    end
  else
    begin
      if w <> nil then
        for i := 0 to n - 1 do
          Result := Result + w[i] * Abs(vec[i])
      else
        for i := 0 to n - 1 do
          Result := Result + Abs(vec[i]);
    end;
end;

function Diff_Norm(const n: Integer; const x, oldx, w, scale_min,
  scale_max: PLFloat): Double;
var
  i: Integer;
begin
  Result := 0;
  if (scale_min <> nil) and (scale_max <> nil) then
    begin
      if w <> nil then
        for i := 0 to n - 1 do
          Result := Result + w[i] * Abs(Sc_Value(x[i], scale_min[i], scale_max[i]) -
            Sc_Value(oldx[i], scale_min[i], scale_max[i]))
      else
        for i := 0 to n - 1 do
          Result := Result + Abs(Sc_Value(x[i], scale_min[i], scale_max[i]) -
            Sc_Value(oldx[i], scale_min[i], scale_max[i]));
    end
  else
    begin
      if w <> nil then
        for i := 0 to n - 1 do
          Result := Result + w[i] * Abs(x[i] - oldx[i])
      else
        for i := 0 to n - 1 do
          Result := Result + Abs(x[i] - oldx[i]);
    end;
end;

{ ------------------------------------------------------------------------- }
{ TNloptOpt                                                                  }
{ ------------------------------------------------------------------------- }

constructor TNloptOpt.Create(const alg: TNloptAlgorithm; const n: Integer);
var
  i: Integer;
begin
  inherited Create;
  if n < 0 then
    raise Exception.Create('TNloptOpt.Create: negative dimension');
  FAlgorithm := alg;
  FN := n;
  SetLength(FLower, n);
  SetLength(FUpper, n);
  for i := 0 to n - 1 do
    begin
      FLower[i] := -Infinity;
      FUpper[i] := Infinity;
    end;
  FObjective := nil;
  FObjectiveData := nil;
  FObjectivePrecond := nil;
  FMaximize := False;
  FStopVal := NegInfinity;
  FFtolRel := 0;
  FFtolAbs := 0;
  FXtolRel := 0;
  FMaxEval := 0;
  FNumEvals := 0;
  FMaxTime := 0;
  FForceStop := False;
  FLocalOpt := nil;
  FPopulation := 0;
  FVectorStorage := 0;
  FErrMsg := '';
  FStartTime := 0;
end;

destructor TNloptOpt.Destroy;
begin
  if FLocalOpt <> nil then
    DisposeObject(FLocalOpt);
  SetLength(FIneq, 0);
  SetLength(FEq, 0);
  inherited Destroy;
end;

procedure TNloptOpt.Copy_Settings_From(const src: TNloptOpt);
var
  i: Integer;
begin
  { A local optimizer copy must not inherit the parent objective or
    constraints; NLopt resets those in nlopt_set_local_optimizer().

    The algorithm number is deliberately NOT copied: it is the identity of the
    object, not a setting, and the constructor already assigned it. Copying it
    here silently turned Clone_As(x) into Clone() and made MLSL call itself as
    its own local optimizer (an infinite recursion that produced plausible but
    wrong results and consumed the evaluation budget). }
  FMaximize := src.FMaximize;
  FStopVal := src.FStopVal;
  FFtolRel := src.FFtolRel;
  FFtolAbs := src.FFtolAbs;
  FXtolRel := src.FXtolRel;
  SetLength(FXtolAbs, Length(src.FXtolAbs));
  for i := 0 to High(src.FXtolAbs) do
    FXtolAbs[i] := src.FXtolAbs[i];
  SetLength(FXWeights, Length(src.FXWeights));
  for i := 0 to High(src.FXWeights) do
    FXWeights[i] := src.FXWeights[i];
  FMaxEval := src.FMaxEval;
  FMaxTime := src.FMaxTime;
  FPopulation := src.FPopulation;
  FVectorStorage := src.FVectorStorage;
  SetLength(FInitialStep, Length(src.FInitialStep));
  for i := 0 to High(src.FInitialStep) do
    FInitialStep[i] := src.FInitialStep[i];
  SetLength(FParams, Length(src.FParams));
  for i := 0 to High(src.FParams) do
    FParams[i] := src.FParams[i];
end;

function TNloptOpt.Clone: TNloptOpt;
var
  i: Integer;
begin
  Result := TNloptOpt.Create(FAlgorithm, FN);
  Result.FObjective := FObjective;
  Result.FObjectiveData := FObjectiveData;
  Result.FObjectivePrecond := FObjectivePrecond;
  Result.Copy_Settings_From(Self);
  for i := 0 to FN - 1 do
    begin
      Result.FLower[i] := FLower[i];
      Result.FUpper[i] := FUpper[i];
    end;
  Result.FIneq := Copy(FIneq, 0, Length(FIneq));
  Result.FEq := Copy(FEq, 0, Length(FEq));
  if FLocalOpt <> nil then
    Result.FLocalOpt := FLocalOpt.Clone;
end;

function TNloptOpt.Clone_As(const alg: TNloptAlgorithm): TNloptOpt;
var
  i: Integer;
begin
  { Same data as Clone, but the copy runs `alg`. Constraints and bounds are
    carried over untouched; whether `alg` can use them is decided when the
    child is optimized, exactly as in NLopt. }
  Result := TNloptOpt.Create(alg, FN);
  Result.FObjective := FObjective;
  Result.FObjectiveData := FObjectiveData;
  Result.FObjectivePrecond := FObjectivePrecond;
  Result.Copy_Settings_From(Self);
  for i := 0 to FN - 1 do
    begin
      Result.FLower[i] := FLower[i];
      Result.FUpper[i] := FUpper[i];
    end;
  Result.FIneq := Copy(FIneq, 0, Length(FIneq));
  Result.FEq := Copy(FEq, 0, Length(FEq));
  if FLocalOpt <> nil then
    Result.FLocalOpt := FLocalOpt.Clone;
end;

procedure TNloptOpt.Add_Num_Evals(const count: Integer);
begin
  if count > 0 then
    Inc(FNumEvals, count);
end;

function TNloptOpt.Remaining_Time: Double;
begin
  if FMaxTime > 0 then
    Result := FMaxTime - (NLOPT_Seconds - FStartTime)
  else
    Result := 0;
end;

function TNloptOpt.Get_N: Integer;
begin
  Result := FN;
end;

function TNloptOpt.Get_Lower_Bounds_Ptr: PLFloat;
begin
  if FN > 0 then
    Result := @FLower[0]
  else
    Result := nil;
end;

function TNloptOpt.Get_Upper_Bounds_Ptr: PLFloat;
begin
  if FN > 0 then
    Result := @FUpper[0]
  else
    Result := nil;
end;

function TNloptOpt.Get_Xtol_Abs_Ptr: PLFloat;
begin
  if (FN > 0) and (Length(FXtolAbs) = FN) then
    Result := @FXtolAbs[0]
  else
    Result := nil;
end;

function TNloptOpt.Get_X_Weights_Ptr: PLFloat;
begin
  if (FN > 0) and (Length(FXWeights) = FN) then
    Result := @FXWeights[0]
  else
    Result := nil;
end;

function TNloptOpt.Get_Sign: Double;
begin
  if FMaximize then
    Result := -1.0
  else
    Result := 1.0;
end;

function TNloptOpt.Get_Minf_Max: Double;
begin
  Result := Get_Sign * FStopVal;
end;

function TNloptOpt.Get_Ineq_Count: Integer;
begin
  Result := Length(FIneq);
end;

function TNloptOpt.Get_Eq_Count: Integer;
begin
  Result := Length(FEq);
end;

function TNloptOpt.Ineq_Dim: Integer;
var
  i: Integer;
begin
  Result := 0;
  for i := 0 to High(FIneq) do
    Inc(Result, FIneq[i].m);
end;

function TNloptOpt.Eq_Dim: Integer;
var
  i: Integer;
begin
  Result := 0;
  for i := 0 to High(FEq) do
    Inc(Result, FEq[i].m);
end;

function TNloptOpt.Max_Constraint_Dim: Integer;
var
  i: Integer;
begin
  Result := 0;
  for i := 0 to High(FIneq) do
    if FIneq[i].m > Result then
      Result := FIneq[i].m;
  for i := 0 to High(FEq) do
    if FEq[i].m > Result then
      Result := FEq[i].m;
end;

function TNloptOpt.Get_Ineq(const index: Integer): PNloptConstraint;
begin
  if (index >= 0) and (index < Length(FIneq)) then
    Result := @FIneq[index]
  else
    Result := nil;
end;

function TNloptOpt.Get_Eq(const index: Integer): PNloptConstraint;
begin
  if (index >= 0) and (index < Length(FEq)) then
    Result := @FEq[index]
  else
    Result := nil;
end;

function TNloptOpt.Set_Error(const code: TNloptResult;
  const msg: string): TNloptResult;
begin
  FErrMsg := msg;
  Result := code;
end;

function TNloptOpt.Set_Min_Objective(const f: TNloptFunc;
  const f_data: Pointer): TNloptResult;
begin
  FErrMsg := '';
  FObjective := f;
  FObjectiveData := f_data;
  FMaximize := False;
  { Match NLopt: switching back to minimization restores the default
    "-Infinity means no stopval" convention. }
  if NLOPT_Is_Inf(FStopVal) and (FStopVal > 0) then
    FStopVal := NegInfinity;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Set_Max_Objective(const f: TNloptFunc;
  const f_data: Pointer): TNloptResult;
begin
  FErrMsg := '';
  FObjective := f;
  FObjectiveData := f_data;
  FMaximize := True;
  { For maximization the default stopval becomes +Infinity so that the
    internal sign flip yields -Infinity and no premature STOPVAL termination. }
  if NLOPT_Is_Inf(FStopVal) and (FStopVal < 0) then
    FStopVal := Infinity;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Set_Precond_Min_Objective(const f: TNloptFunc;
  const pre: TNloptPrecond; const f_data: Pointer): TNloptResult;
begin
  Result := Set_Min_Objective(f, f_data);
  FObjectivePrecond := pre;
end;

function TNloptOpt.Set_Precond_Max_Objective(const f: TNloptFunc;
  const pre: TNloptPrecond; const f_data: Pointer): TNloptResult;
begin
  Result := Set_Max_Objective(f, f_data);
  FObjectivePrecond := pre;
end;

function TNloptOpt.Set_Lower_Bounds(const lb: PLFloat): TNloptResult;
var
  i: Integer;
begin
  FErrMsg := '';
  if lb = nil then
    Exit(NLOPT_SUCCESS);
  for i := 0 to FN - 1 do
    FLower[i] := lb[i];
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Set_Lower_Bounds_Vec(const lb: TLVec): TNloptResult;
begin
  if Length(lb) <> FN then
  begin
    FErrMsg := 'lower bounds length mismatch';
    Exit(NLOPT_INVALID_ARGS);
  end;
  Result := Set_Lower_Bounds(@lb[0]);
end;

function TNloptOpt.Set_Lower_Bounds1(const lb: Double): TNloptResult;
var
  i: Integer;
begin
  FErrMsg := '';
  for i := 0 to FN - 1 do
    FLower[i] := lb;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Set_Lower_Bound(const i: Integer;
  const lb: Double): TNloptResult;
begin
  FErrMsg := '';
  if (i < 0) or (i >= FN) then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'lower bound index out of range'));
  FLower[i] := lb;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Get_Lower_Bounds(const lb: PLFloat): TNloptResult;
var
  i: Integer;
begin
  if lb = nil then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'nil lower bounds buffer'));
  for i := 0 to FN - 1 do
    lb[i] := FLower[i];
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Set_Upper_Bounds(const ub: PLFloat): TNloptResult;
var
  i: Integer;
begin
  FErrMsg := '';
  if ub = nil then
    Exit(NLOPT_SUCCESS);
  for i := 0 to FN - 1 do
    FUpper[i] := ub[i];
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Set_Upper_Bounds_Vec(const ub: TLVec): TNloptResult;
begin
  if Length(ub) <> FN then
  begin
    FErrMsg := 'upper bounds length mismatch';
    Exit(NLOPT_INVALID_ARGS);
  end;
  Result := Set_Upper_Bounds(@ub[0]);
end;

function TNloptOpt.Set_Upper_Bounds1(const ub: Double): TNloptResult;
var
  i: Integer;
begin
  FErrMsg := '';
  for i := 0 to FN - 1 do
    FUpper[i] := ub;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Set_Upper_Bound(const i: Integer;
  const ub: Double): TNloptResult;
begin
  FErrMsg := '';
  if (i < 0) or (i >= FN) then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'upper bound index out of range'));
  FUpper[i] := ub;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Get_Upper_Bounds(const ub: PLFloat): TNloptResult;
var
  i: Integer;
begin
  if ub = nil then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'nil upper bounds buffer'));
  for i := 0 to FN - 1 do
    ub[i] := FUpper[i];
  Result := NLOPT_SUCCESS;
end;

function NLOPT_Algorithm_Supports_Inequality(const alg: TNloptAlgorithm): Boolean;
begin
  { Exactly the algorithms that accept nonlinear inequality constraints. }
  Result := alg in [nlopt_LD_MMA, nlopt_LD_CCSAQ, nlopt_LD_SLSQP,
    nlopt_LN_COBYLA, nlopt_LN_AUGLAG, nlopt_LD_AUGLAG, nlopt_LN_AUGLAG_EQ,
    nlopt_LD_AUGLAG_EQ, nlopt_AUGLAG, nlopt_AUGLAG_EQ, nlopt_GN_ISRES,
    nlopt_GN_ORIG_DIRECT, nlopt_GN_ORIG_DIRECT_L, nlopt_GN_AGS];
end;

function NLOPT_Algorithm_Supports_Equality(const alg: TNloptAlgorithm): Boolean;
begin
  { Exactly the algorithms that accept nonlinear equality constraints. }
  Result := alg in [nlopt_LN_AUGLAG, nlopt_LD_AUGLAG, nlopt_LN_AUGLAG_EQ,
    nlopt_LD_AUGLAG_EQ, nlopt_AUGLAG, nlopt_AUGLAG_EQ, nlopt_LD_SLSQP,
    nlopt_GN_ISRES, nlopt_LN_COBYLA];
end;

function TNloptOpt.Remove_Inequality_Constraints: TNloptResult;
begin
  FErrMsg := '';
  SetLength(FIneq, 0);
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Add_Inequality_Constraint(const fc: TNloptFunc;
  const fc_data: Pointer; const tol: Double): TNloptResult;
var
  idx: Integer;
begin
  FErrMsg := '';
  if not NLOPT_Algorithm_Supports_Inequality(FAlgorithm) then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'invalid algorithm for constraints'));
  idx := Length(FIneq);
  SetLength(FIneq, idx + 1);
  FIneq[idx].m := 1;
  FIneq[idx].f := fc;
  FIneq[idx].mf := nil;
  FIneq[idx].f_data := fc_data;
  SetLength(FIneq[idx].tol, 1);
  FIneq[idx].tol[0] := tol;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Add_Inequality_MConstraint(const m: Integer;
  const fc: TNloptMFunc; const fc_data: Pointer;
  const tol: TLVec): TNloptResult;
var
  idx, i: Integer;
begin
  FErrMsg := '';
  if m <= 0 then
    Exit(NLOPT_SUCCESS);
  if not NLOPT_Algorithm_Supports_Inequality(FAlgorithm) then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'invalid algorithm for constraints'));
  if Length(tol) < m then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'constraint tolerance vector too short'));
  idx := Length(FIneq);
  SetLength(FIneq, idx + 1);
  FIneq[idx].m := m;
  FIneq[idx].f := nil;
  FIneq[idx].mf := fc;
  FIneq[idx].f_data := fc_data;
  SetLength(FIneq[idx].tol, m);
  for i := 0 to m - 1 do
    FIneq[idx].tol[i] := tol[i];
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Remove_Equality_Constraints: TNloptResult;
begin
  FErrMsg := '';
  SetLength(FEq, 0);
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Add_Equality_Constraint(const h: TNloptFunc;
  const h_data: Pointer; const tol: Double): TNloptResult;
var
  idx: Integer;
begin
  FErrMsg := '';
  if not NLOPT_Algorithm_Supports_Equality(FAlgorithm) then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'invalid algorithm for equality constraints'));
  idx := Length(FEq);
  SetLength(FEq, idx + 1);
  FEq[idx].m := 1;
  FEq[idx].f := h;
  FEq[idx].mf := nil;
  FEq[idx].f_data := h_data;
  SetLength(FEq[idx].tol, 1);
  FEq[idx].tol[0] := tol;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Add_Equality_MConstraint(const m: Integer;
  const h: TNloptMFunc; const h_data: Pointer;
  const tol: TLVec): TNloptResult;
var
  idx, i: Integer;
begin
  FErrMsg := '';
  if m <= 0 then
    Exit(NLOPT_SUCCESS);
  if not NLOPT_Algorithm_Supports_Equality(FAlgorithm) then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'invalid algorithm for equality constraints'));
  if Length(tol) < m then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'constraint tolerance vector too short'));
  idx := Length(FEq);
  SetLength(FEq, idx + 1);
  FEq[idx].m := m;
  FEq[idx].f := nil;
  FEq[idx].mf := h;
  FEq[idx].f_data := h_data;
  SetLength(FEq[idx].tol, m);
  for i := 0 to m - 1 do
    FEq[idx].tol[i] := tol[i];
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Set_Stopval(const v: Double): TNloptResult;
begin
  FStopVal := v;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Get_Stopval: Double;
begin
  Result := FStopVal;
end;

function TNloptOpt.Set_Ftol_Rel(const tol: Double): TNloptResult;
begin
  if tol < 0 then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'negative ftol_rel'));
  FFtolRel := tol;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Get_Ftol_Rel: Double;
begin
  Result := FFtolRel;
end;

function TNloptOpt.Set_Ftol_Abs(const tol: Double): TNloptResult;
begin
  if tol < 0 then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'negative ftol_abs'));
  FFtolAbs := tol;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Get_Ftol_Abs: Double;
begin
  Result := FFtolAbs;
end;

function TNloptOpt.Set_Xtol_Rel(const tol: Double): TNloptResult;
begin
  if tol < 0 then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'negative xtol_rel'));
  FXtolRel := tol;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Get_Xtol_Rel: Double;
begin
  Result := FXtolRel;
end;

function TNloptOpt.Set_Xtol_Abs1(const tol: Double): TNloptResult;
var
  i: Integer;
begin
  if tol < 0 then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'negative xtol_abs'));
  SetLength(FXtolAbs, FN);
  for i := 0 to FN - 1 do
    FXtolAbs[i] := tol;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Set_Xtol_Abs(const tol: PLFloat): TNloptResult;
var
  i: Integer;
begin
  if tol = nil then
    begin
      SetLength(FXtolAbs, 0);
      Exit(NLOPT_SUCCESS);
    end;
  SetLength(FXtolAbs, FN);
  for i := 0 to FN - 1 do
    FXtolAbs[i] := tol[i];
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Get_Xtol_Abs(const tol: PLFloat): TNloptResult;
var
  i: Integer;
begin
  if FN = 0 then
    Exit(NLOPT_SUCCESS);
  if tol = nil then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'nil xtol_abs buffer'));
  for i := 0 to FN - 1 do
    if Length(FXtolAbs) = FN then
      tol[i] := FXtolAbs[i]
    else
      tol[i] := 0;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Set_X_Weights1(const w: Double): TNloptResult;
var
  i: Integer;
begin
  if w < 0 then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'invalid negative weight'));
  SetLength(FXWeights, FN);
  for i := 0 to FN - 1 do
    FXWeights[i] := w;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Set_X_Weights(const w: PLFloat): TNloptResult;
var
  i: Integer;
begin
  if w = nil then
    begin
      SetLength(FXWeights, 0);
      Exit(NLOPT_SUCCESS);
    end;
  for i := 0 to FN - 1 do
    if w[i] < 0 then
      Exit(Set_Error(NLOPT_INVALID_ARGS, 'invalid negative weight'));
  SetLength(FXWeights, FN);
  for i := 0 to FN - 1 do
    FXWeights[i] := w[i];
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Get_X_Weights(const w: PLFloat): TNloptResult;
var
  i: Integer;
begin
  if FN = 0 then
    Exit(NLOPT_SUCCESS);
  if w = nil then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'nil x weights buffer'));
  for i := 0 to FN - 1 do
    if Length(FXWeights) = FN then
      w[i] := FXWeights[i]
    else
      w[i] := 1;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Set_Maxeval(const v: Integer): TNloptResult;
begin
  FMaxEval := v;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Get_Maxeval: Integer;
begin
  Result := FMaxEval;
end;

function TNloptOpt.Get_Num_Evals: Integer;
begin
  Result := FNumEvals;
end;

function TNloptOpt.Set_Maxtime(const v: Double): TNloptResult;
begin
  if v < 0 then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'negative maxtime'));
  FMaxTime := v;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Get_Maxtime: Double;
begin
  Result := FMaxTime;
end;

function TNloptOpt.Force_Stop: TNloptResult;
begin
  FForceStop := True;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Set_Force_Stop(const v: Boolean): TNloptResult;
begin
  FForceStop := v;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Get_Force_Stop: Boolean;
begin
  Result := FForceStop;
end;

function TNloptOpt.Get_Algorithm: TNloptAlgorithm;
begin
  Result := FAlgorithm;
end;

function TNloptOpt.Get_Dimension: Integer;
begin
  Result := FN;
end;

function TNloptOpt.Get_ErrMsg: string;
begin
  Result := FErrMsg;
end;

procedure TNloptOpt.Set_ErrMsg(const msg: string);
begin
  FErrMsg := msg;
end;

function TNloptOpt.Set_Param(const name_: string; const val: Double): TNloptResult;
var
  i: Integer;
begin
  FErrMsg := '';
  for i := 0 to High(FParams) do
    if FParams[i].Name_ = name_ then
      begin
        FParams[i].Value_ := val;
        Exit(NLOPT_SUCCESS);
      end;
  SetLength(FParams, Length(FParams) + 1);
  FParams[High(FParams)].Name_ := name_;
  FParams[High(FParams)].Value_ := val;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Get_Param(const name_: string; const defaultval: Double): Double;
var
  i: Integer;
begin
  for i := 0 to High(FParams) do
    if FParams[i].Name_ = name_ then
      Exit(FParams[i].Value_);
  Result := defaultval;
end;

function TNloptOpt.Has_Param(const name_: string): Boolean;
var
  i: Integer;
begin
  for i := 0 to High(FParams) do
    if FParams[i].Name_ = name_ then
      Exit(True);
  Result := False;
end;

function TNloptOpt.Num_Params: Integer;
begin
  Result := Length(FParams);
end;

function TNloptOpt.Nth_Param(const index: Integer): string;
begin
  if (index >= 0) and (index < Length(FParams)) then
    Result := FParams[index].Name_
  else
    Result := '';
end;

function TNloptOpt.Set_Local_Optimizer(const local: TNloptOpt): TNloptResult;
begin
  FErrMsg := '';
  if (local <> nil) and (local.FN <> FN) then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'dimension mismatch in local optimizer'));
  if FLocalOpt <> nil then
    begin
      DisposeObject(FLocalOpt);
      FLocalOpt := nil;
    end;
  if local <> nil then
    begin
      FLocalOpt := local.Clone;
      { The local optimizer inherits bounds and stopping tolerances, but not
        the parent objective or constraints, exactly like NLopt. }
      FLocalOpt.FLower := Copy(FLower, 0, Length(FLower));
      FLocalOpt.FUpper := Copy(FUpper, 0, Length(FUpper));
      FLocalOpt.FObjective := nil;
      FLocalOpt.FObjectiveData := nil;
      SetLength(FLocalOpt.FIneq, 0);
      SetLength(FLocalOpt.FEq, 0);
    end;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Get_Local_Optimizer: TNloptOpt;
begin
  Result := FLocalOpt;
end;

function TNloptOpt.Ensure_Local_Optimizer(const default_alg: TNloptAlgorithm): TNloptOpt;
begin
  if FLocalOpt = nil then
    begin
      FLocalOpt := TNloptOpt.Create(default_alg, FN);
      FLocalOpt.FLower := Copy(FLower, 0, Length(FLower));
      FLocalOpt.FUpper := Copy(FUpper, 0, Length(FUpper));
      FLocalOpt.FFtolRel := FFtolRel;
      FLocalOpt.FFtolAbs := FFtolAbs;
      FLocalOpt.FXtolRel := FXtolRel;
      FLocalOpt.FXtolAbs := Copy(FXtolAbs, 0, Length(FXtolAbs));
    end;
  Result := FLocalOpt;
end;

function TNloptOpt.Set_Population(const pop: Integer): TNloptResult;
begin
  FPopulation := pop;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Get_Population: Integer;
begin
  Result := FPopulation;
end;

function TNloptOpt.Set_Vector_Storage(const dim: Integer): TNloptResult;
begin
  FVectorStorage := dim;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Get_Vector_Storage: Integer;
begin
  Result := FVectorStorage;
end;

function TNloptOpt.Set_Default_Initial_Step(const x: PLFloat): TNloptResult;
var
  i: Integer;
  step_: Double;
begin
  if x = nil then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'nil initial point'));
  SetLength(FInitialStep, FN);
  for i := 0 to FN - 1 do
    begin
      step_ := Infinity;
      if (not NLOPT_Is_Inf(FUpper[i])) and (not NLOPT_Is_Inf(FLower[i])) and
        ((FUpper[i] - FLower[i]) * 0.25 < step_) and (FUpper[i] > FLower[i]) then
        step_ := (FUpper[i] - FLower[i]) * 0.25;
      if (not NLOPT_Is_Inf(FUpper[i])) and (FUpper[i] - x[i] < step_) and
        (FUpper[i] > x[i]) then
        step_ := (FUpper[i] - x[i]) * 0.75;
      if (not NLOPT_Is_Inf(FLower[i])) and (x[i] - FLower[i] < step_) and
        (x[i] > FLower[i]) then
        step_ := (x[i] - FLower[i]) * 0.75;
      if NLOPT_Is_Inf(step_) then
        begin
          if (not NLOPT_Is_Inf(FUpper[i])) and (Abs(FUpper[i] - x[i]) < Abs(step_)) then
            step_ := (FUpper[i] - x[i]) * 1.1;
          if (not NLOPT_Is_Inf(FLower[i])) and (Abs(x[i] - FLower[i]) < Abs(step_)) then
            step_ := (x[i] - FLower[i]) * 1.1;
        end;
      if NLOPT_Is_Inf(step_) or NLOPT_Is_Tiny(step_) then
        step_ := x[i];
      if NLOPT_Is_Inf(step_) or (step_ = 0.0) then
        step_ := 1;
      FInitialStep[i] := step_;
    end;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Set_Initial_Step(const dx: PLFloat): TNloptResult;
var
  i: Integer;
begin
  FErrMsg := '';
  if dx = nil then
    begin
      SetLength(FInitialStep, 0);
      Exit(NLOPT_SUCCESS);
    end;
  for i := 0 to FN - 1 do
    if dx[i] = 0 then
      Exit(Set_Error(NLOPT_INVALID_ARGS, 'zero step size'));
  SetLength(FInitialStep, FN);
  for i := 0 to FN - 1 do
    FInitialStep[i] := dx[i];
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Set_Initial_Step_Vec(const dx: TLVec): TNloptResult;
begin
  if Length(dx) <> FN then
  begin
    FErrMsg := 'initial step length mismatch';
    Exit(NLOPT_INVALID_ARGS);
  end;
  Result := Set_Initial_Step(@dx[0]);
end;

function TNloptOpt.Set_Initial_Step1(const dx: Double): TNloptResult;
var
  i: Integer;
begin
  if dx = 0 then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'zero step size'));
  SetLength(FInitialStep, FN);
  for i := 0 to FN - 1 do
    FInitialStep[i] := dx;
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Get_Initial_Step(const x: PLFloat;
  const dx: PLFloat): TNloptResult;
var
  tmp: TLVec;
  i: Integer;
begin
  if FN = 0 then
    Exit(NLOPT_SUCCESS);
  if dx = nil then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'nil initial step buffer'));
  if Length(FInitialStep) = FN then
    begin
      for i := 0 to FN - 1 do
        dx[i] := FInitialStep[i];
      Exit(NLOPT_SUCCESS);
    end;
  { Like nlopt_get_initial_step(): compute a temporary default step based on
    x, but do not persist it. }
  tmp := Get_Initial_Step_Vec(x);
  for i := 0 to FN - 1 do
    dx[i] := tmp[i];
  Result := NLOPT_SUCCESS;
end;

function TNloptOpt.Get_Initial_Step_Vec(const x: PLFloat): TLVec;
var
  i: Integer;
begin
  if Length(FInitialStep) = FN then
    begin
      Result := Copy(FInitialStep, 0, FN);
      Exit;
    end;
  Set_Default_Initial_Step(x);
  Result := Copy(FInitialStep, 0, FN);
  SetLength(FInitialStep, 0);
end;

function TNloptOpt.Has_Initial_Step: Boolean;
begin
  Result := Length(FInitialStep) = FN;
end;

function TNloptOpt.Eval(const x: PLFloat; const grad: PLFloat): Double;
var
  i: Integer;
begin
  Inc(FNumEvals);
  if not Assigned(FObjective) then
    Exit(Infinity);
  Result := FObjective(FN, x, grad, FObjectiveData);
  if FMaximize then
    begin
      Result := -Result;
      if grad <> nil then
        for i := 0 to FN - 1 do
          grad[i] := -grad[i];
    end;
end;

function TNloptOpt.Eval_Bounded(const x: PLFloat; const grad: PLFloat): Double;
var
  i: Integer;
begin
  for i := 0 to FN - 1 do
    if (x[i] < FLower[i]) or (x[i] > FUpper[i]) then
      Exit(Infinity);
  Result := Eval(x, grad);
  if NLOPT_Is_NaN(Result) or NLOPT_Is_Inf(Result) then
    Result := Infinity;
end;

procedure TNloptOpt.Eval_Constraint(const c: PNloptConstraint;
  const x: PLFloat; const grad: PLFloat; const result_: PLFloat);
begin
  if Assigned(c^.f) then
    result_[0] := c^.f(FN, x, grad, c^.f_data)
  else if Assigned(c^.mf) then
    c^.mf(c^.m, result_, FN, x, grad, c^.f_data)
  else
    result_[0] := 0;
end;

function TNloptOpt.Stop_Ftol(const f, oldf: Double): Boolean;
begin
  if NLOPT_Is_Inf(oldf) then
    Exit(False);
  Result := (Abs(f - oldf) < FFtolAbs) or
    (Abs(f - oldf) < FFtolRel * (Abs(f) + Abs(oldf)) * 0.5) or
    ((FFtolRel > 0) and (f = oldf));
end;

function TNloptOpt.Stop_F(const f, oldf: Double): Boolean;
begin
  Result := (f <= Get_Minf_Max) or Stop_Ftol(f, oldf);
end;

function TNloptOpt.Stop_X(const x, oldx: PLFloat): Boolean;
var
  i: Integer;
begin
  if (Diff_Norm(FN, x, oldx, X_Weights_Ptr, nil, nil) <
    FXtolRel * Vector_Norm(FN, x, X_Weights_Ptr, nil, nil)) then
    Exit(True);
  if (Length(FXtolAbs) <> FN) or (FN = 0) then
    Exit(False);
  for i := 0 to FN - 1 do
    if Abs(x[i] - oldx[i]) >= FXtolAbs[i] then
      Exit(False);
  Result := True;
end;

function TNloptOpt.Stop_DX(const x, dx: PLFloat): Boolean;
var
  i: Integer;
begin
  if Vector_Norm(FN, dx, X_Weights_Ptr, nil, nil) <
    FXtolRel * Vector_Norm(FN, x, X_Weights_Ptr, nil, nil) then
    Exit(True);
  if (Length(FXtolAbs) <> FN) or (FN = 0) then
    Exit(False);
  for i := 0 to FN - 1 do
    if Abs(dx[i]) >= FXtolAbs[i] then
      Exit(False);
  Result := True;
end;

function TNloptOpt.Stop_Xs(const xs, oldxs, scale_min,
  scale_max: PLFloat): Boolean;
var
  i: Integer;
  newx, oldx: Double;
begin
  if Diff_Norm(FN, xs, oldxs, X_Weights_Ptr, scale_min, scale_max) <
    FXtolRel * Vector_Norm(FN, xs, X_Weights_Ptr, scale_min, scale_max) then
    Exit(True);
  if (Length(FXtolAbs) <> FN) or (FN = 0) then
    Exit(False);
  for i := 0 to FN - 1 do
    begin
      newx := Sc_Value(xs[i], scale_min[i], scale_max[i]);
      oldx := Sc_Value(oldxs[i], scale_min[i], scale_max[i]);
      if Abs(newx - oldx) >= FXtolAbs[i] then
        Exit(False);
    end;
  Result := True;
end;

function TNloptOpt.Stop_Evals: Boolean;
begin
  Result := (FMaxEval > 0) and (FNumEvals >= FMaxEval);
end;

function TNloptOpt.Stop_Time: Boolean;
begin
  Result := (FMaxTime > 0) and (NLOPT_Seconds - FStartTime >= FMaxTime);
end;

function TNloptOpt.Stop_Eval_Time: Boolean;
begin
  Result := Stop_Evals or Stop_Time;
end;

function TNloptOpt.Stop_Forced: Boolean;
begin
  Result := FForceStop;
end;

{ ------------------------------------------------------------------------- }
{ Optimize                                                                   }
{ ------------------------------------------------------------------------- }

type
  { Wrapper data of optimize.c's elimdim_func / elimdim_mfunc: the user
    callbacks are invoked with the full coordinate vector, the fixed
    coordinates being filled in from their bounds. }
  TElimdim_Wrap = class
  public
    Func: TNloptFunc;
    MFunc: TNloptMFunc;
    FData: Pointer;
    NFull: Integer;
    Fixed: array of Boolean;
    LB: TLVec;
    XBuf: TLVec;
    GBuf: TLVec;
  end;

function Elimdim_Obj(const n: Integer; const x0, grad0: PLFloat;
  const data: Pointer): Double;
var
  w: TElimdim_Wrap;
  i, j: Integer;
  g: PLFloat;
begin
  w := TElimdim_Wrap(data);
  j := 0;
  for i := 0 to w.NFull - 1 do
    if w.Fixed[i] then
      w.XBuf[i] := w.LB[i]
    else
      begin
        w.XBuf[i] := x0[j];
        Inc(j);
      end;
  if grad0 = nil then
    g := nil
  else
    g := @w.GBuf[0];
  Result := w.Func(w.NFull, @w.XBuf[0], g, w.FData);
  if grad0 <> nil then
    begin
      j := 0;
      for i := 0 to w.NFull - 1 do
        if not w.Fixed[i] then
          begin
            grad0[j] := w.GBuf[i];
            Inc(j);
          end;
    end;
end;

procedure Elimdim_MObj(const m: Integer; const result_: PLFloat;
  const n: Integer; const x0, grad0: PLFloat; const data: Pointer);
var
  w: TElimdim_Wrap;
  i, j: Integer;
begin
  w := TElimdim_Wrap(data);
  j := 0;
  for i := 0 to w.NFull - 1 do
    if w.Fixed[i] then
      w.XBuf[i] := w.LB[i]
    else
      begin
        w.XBuf[i] := x0[j];
        Inc(j);
      end;
  { C passes a nil gradient for multi-valued constraints. }
  w.MFunc(m, result_, w.NFull, @w.XBuf[0], nil, w.FData);
end;

function NLOPT_Eliminates_Fixed_Dimensions(const alg: TNloptAlgorithm): Boolean;
begin
  { elimdim_wrapcheck() of optimize.c: only these algorithms are run on a
    reduced dimension count. }
  case alg of
    nlopt_GN_DIRECT, nlopt_GN_DIRECT_L, nlopt_GN_DIRECT_L_RAND,
    nlopt_GN_DIRECT_NOSCAL, nlopt_GN_DIRECT_L_NOSCAL,
    nlopt_GN_DIRECT_L_RAND_NOSCAL, nlopt_GN_ORIG_DIRECT,
    nlopt_GN_ORIG_DIRECT_L, nlopt_GN_CRS2_LM, nlopt_LN_PRAXIS,
    nlopt_LN_COBYLA, nlopt_LN_NEWUOA, nlopt_LN_NEWUOA_BOUND, nlopt_LN_BOBYQA,
    nlopt_LN_NELDERMEAD, nlopt_LN_SBPLX, nlopt_GN_ISRES, nlopt_GN_ESCH,
    nlopt_GN_AGS, nlopt_GD_STOGO, nlopt_GD_STOGO_RAND:
      Result := True;
  else
    Result := False;
  end;
end;

function TNloptOpt.Dispatch(const proc: TNloptAlgorithmProc;
  var x: TLVec; var opt_f: Double): TNloptResult;
var
  i: Integer;
begin
  for i := 0 to FN - 1 do
    if (FLower[i] > FUpper[i]) or (x[i] < FLower[i]) or (x[i] > FUpper[i]) then
      Exit(Set_Error(NLOPT_INVALID_ARGS,
        Format('bounds %d fail %g <= %g <= %g',
          [i, FLower[i], x[i], FUpper[i]])));

  { Global samplers need a finite box; NLopt rejects unbounded domains here. }
  if NLOPT_Requires_Finite_Domain(FAlgorithm) then
    for i := 0 to FN - 1 do
      if (not NLOPT_Is_Finite(FLower[i])) or (not NLOPT_Is_Finite(FUpper[i])) then
        Exit(Set_Error(NLOPT_INVALID_ARGS,
          'finite domain required for global algorithm'));

  Result := proc(Self, x, opt_f);
end;

function TNloptOpt.Run_Elimdim(const proc: TNloptAlgorithmProc;
  var x: TLVec; var opt_f: Double): TNloptResult;
var
  n_full, n0, i, j, k: Integer;
  saved_lb, saved_ub, saved_xtol, saved_dx: TLVec;
  saved_obj: TNloptFunc;
  saved_data: Pointer;
  saved_ineq, saved_eq: TNloptConstraintArray;
  ow: TElimdim_Wrap;
  wraps: array of TElimdim_Wrap;
  x0: TLVec;
  was_f, was_mf: Boolean;
begin
  n_full := FN;
  saved_lb := Copy(FLower);
  saved_ub := Copy(FUpper);
  saved_xtol := Copy(FXtolAbs);
  saved_dx := Copy(FInitialStep);
  saved_obj := FObjective;
  saved_data := FObjectiveData;
  saved_ineq := Copy(FIneq);
  saved_eq := Copy(FEq);

  n0 := 0;
  for i := 0 to n_full - 1 do
    if saved_lb[i] <> saved_ub[i] then
      Inc(n0);
  SetLength(x0, n0);
  j := 0;
  for i := 0 to n_full - 1 do
    if saved_lb[i] <> saved_ub[i] then
      begin
        x0[j] := x[i];
        Inc(j);
      end;

  ow := TElimdim_Wrap.Create;
  ow.NFull := n_full;
  SetLength(ow.Fixed, n_full);
  ow.LB := Copy(saved_lb);
  SetLength(ow.XBuf, n_full);
  SetLength(ow.GBuf, n_full);
  for i := 0 to n_full - 1 do
    ow.Fixed[i] := saved_lb[i] = saved_ub[i];
  ow.Func := saved_obj;
  ow.FData := saved_data;
  SetLength(wraps, 0);

  { Reduce the object in place: bounds, absolute tolerances and the initial
    step are shrunk, exactly like elimdim_create() does.  The x weights are
    left alone, matching the C code. }
  SetLength(FLower, n0);
  SetLength(FUpper, n0);
  j := 0;
  for i := 0 to n_full - 1 do
    if not ow.Fixed[i] then
      begin
        FLower[j] := saved_lb[i];
        FUpper[j] := saved_ub[i];
        Inc(j);
      end;
  if Length(saved_xtol) = n_full then
    begin
      SetLength(FXtolAbs, n0);
      j := 0;
      for i := 0 to n_full - 1 do
        if not ow.Fixed[i] then
          begin
            FXtolAbs[j] := saved_xtol[i];
            Inc(j);
          end;
    end;
  if Length(saved_dx) = n_full then
    begin
      SetLength(FInitialStep, n0);
      j := 0;
      for i := 0 to n_full - 1 do
        if not ow.Fixed[i] then
          begin
            FInitialStep[j] := saved_dx[i];
            Inc(j);
          end;
    end;
  FN := n0;
  FObjective := @Elimdim_Obj;
  FObjectiveData := ow;

  for k := 0 to High(FIneq) do
    begin
      was_f := Assigned(FIneq[k].f);
      was_mf := Assigned(FIneq[k].mf);
      SetLength(wraps, Length(wraps) + 1);
      wraps[High(wraps)] := TElimdim_Wrap.Create;
      wraps[High(wraps)].NFull := n_full;
      wraps[High(wraps)].Fixed := ow.Fixed;
      wraps[High(wraps)].LB := ow.LB;
      SetLength(wraps[High(wraps)].XBuf, n_full);
      SetLength(wraps[High(wraps)].GBuf, n_full);
      wraps[High(wraps)].Func := FIneq[k].f;
      wraps[High(wraps)].MFunc := FIneq[k].mf;
      wraps[High(wraps)].FData := FIneq[k].f_data;
      if was_f then
        FIneq[k].f := @Elimdim_Obj;
      if was_mf then
        FIneq[k].mf := @Elimdim_MObj;
      FIneq[k].f_data := wraps[High(wraps)];
    end;
  for k := 0 to High(FEq) do
    begin
      was_f := Assigned(FEq[k].f);
      was_mf := Assigned(FEq[k].mf);
      SetLength(wraps, Length(wraps) + 1);
      wraps[High(wraps)] := TElimdim_Wrap.Create;
      wraps[High(wraps)].NFull := n_full;
      wraps[High(wraps)].Fixed := ow.Fixed;
      wraps[High(wraps)].LB := ow.LB;
      SetLength(wraps[High(wraps)].XBuf, n_full);
      SetLength(wraps[High(wraps)].GBuf, n_full);
      wraps[High(wraps)].Func := FEq[k].f;
      wraps[High(wraps)].MFunc := FEq[k].mf;
      wraps[High(wraps)].FData := FEq[k].f_data;
      if was_f then
        FEq[k].f := @Elimdim_Obj;
      if was_mf then
        FEq[k].mf := @Elimdim_MObj;
      FEq[k].f_data := wraps[High(wraps)];
    end;

  try
    if n0 = 0 then
      begin
        { Every coordinate is fixed: one evaluation, as in C's reduced
          zero-dimensional shortcut.  The port counts this evaluation, the
          same convention it uses for a problem that is n = 0 to begin with. }
        for i := 0 to n_full - 1 do
          ow.XBuf[i] := saved_lb[i];
        opt_f := Get_Sign * saved_obj(n_full, @ow.XBuf[0], nil, saved_data);
        FNumEvals := 1;
        Result := NLOPT_SUCCESS;
      end
    else
      Result := Dispatch(proc, x0, opt_f);
  finally
    FN := n_full;
    FLower := saved_lb;
    FUpper := saved_ub;
    FXtolAbs := saved_xtol;
    FInitialStep := saved_dx;
    FObjective := saved_obj;
    FObjectiveData := saved_data;
    FIneq := saved_ineq;
    FEq := saved_eq;
    for k := 0 to High(wraps) do
      wraps[k].Free;
    ow.Free;
  end;

  { Write the reduced optimum back, filling the fixed coordinates from their
    bounds like elimdim_expand() does. }
  j := 0;
  for i := 0 to n_full - 1 do
    if saved_lb[i] = saved_ub[i] then
      x[i] := saved_lb[i]
    else
      begin
        x[i] := x0[j];
        Inc(j);
      end;
end;

function TNloptOpt.Optimize(var x: TLVec; var opt_f: Double): TNloptResult;
var
  proc: TNloptAlgorithmProc;
  i, n_fixed: Integer;
begin
  FErrMsg := '';
  if Length(x) <> FN then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'x length does not match dimension'));
  if not Assigned(FObjective) then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'objective function is not set'));

  if FN = 0 then
    begin
      { Trivial zero-dimensional problem: NLopt evaluates the objective once. }
      FNumEvals := 1;
      FStartTime := NLOPT_Seconds;
      opt_f := Get_Sign * FObjective(0, nil, nil, FObjectiveData);
      Exit(NLOPT_SUCCESS);
    end;

  { NLopt initialises the reported optimum to +infinity right after the
    zero-dimensional shortcut, before any further validation, so a run that is
    rejected (bad bounds, missing algorithm) still hands back +inf instead of
    leaving the caller's variable untouched. }
  opt_f := Infinity;

  proc := Find_NLOPT_Algorithm(FAlgorithm);
  if not Assigned(proc) then
    Exit(Set_Error(NLOPT_INVALID_ARGS,
      'algorithm not available: ' + NLOPT_Algorithm_Name(FAlgorithm)));

  NLOPT_SRand_Time_Default;
  FNumEvals := 0;
  FForceStop := False;
  FStartTime := NLOPT_Seconds;

  { Dimensions pinned by lb == ub are removed before dispatch for the
    algorithms that support it, exactly as nlopt_optimize() does. This also
    means the start point is only validated on the free coordinates: a pinned
    coordinate is snapped to its bound, not rejected. }
  n_fixed := 0;
  for i := 0 to FN - 1 do
    if FLower[i] = FUpper[i] then
      Inc(n_fixed);

  if (n_fixed > 0) and NLOPT_Eliminates_Fixed_Dimensions(FAlgorithm) then
    Result := Run_Elimdim(proc, x, opt_f)
  else
    Result := Dispatch(proc, x, opt_f);

  { Algorithms work on the sign-flipped internal objective used for
    maximization; convert the value back to the user's convention. }
  if FMaximize then
    opt_f := -opt_f;
end;

function TNloptOpt.Optimize_Ptr(const x: PLFloat;
  var opt_f: Double): TNloptResult;
var
  v: TLVec;
  i: Integer;
begin
  if (x = nil) and (FN > 0) then
    Exit(Set_Error(NLOPT_INVALID_ARGS, 'nil x buffer'));
  SetLength(v, FN);
  for i := 0 to FN - 1 do
    v[i] := x[i];
  Result := Optimize(v, opt_f);
  for i := 0 to FN - 1 do
    x[i] := v[i];
end;

function TNloptOpt.Optimize_Limited(var x: TLVec; var opt_f: Double;
  const maxeval: Integer; const maxtime: Double): TNloptResult;
var
  save_maxeval: Integer;
  save_maxtime: Double;
begin
  { Mirrors nlopt_optimize_limited(): a limit supplied by the caller is only
    applied when it is more stringent than the child's own setting. Zero or
    negative values mean "no limit", exactly as in NLopt. }
  save_maxeval := FMaxEval;
  save_maxtime := FMaxTime;
  if (save_maxeval <= 0) or ((maxeval > 0) and (maxeval < save_maxeval)) then
    FMaxEval := maxeval;
  if (save_maxtime <= 0) or ((maxtime > 0) and (maxtime < save_maxtime)) then
    FMaxTime := maxtime;
  try
    Result := Optimize(x, opt_f);
  finally
    FMaxEval := save_maxeval;
    FMaxTime := save_maxtime;
  end;
end;

end.


