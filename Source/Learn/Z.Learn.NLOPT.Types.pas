{ ****************************************************************************** }
{ * NLopt-compatible types, constants and utilities                            * }
{ *                                                                            * }
{ * This unit is the common foundation of the Z.Learn.NLOPT.* family. It       * }
{ * mirrors the public data model of NLopt (nlopt.h): the algorithm            * }
{ * enumeration, the result codes, the objective/constraint callback           * }
{ * signatures, and the numerical helpers that the algorithms rely on.         * }
{ *                                                                            * }
{ * Unlike a DLL binding, the implementation here is pure Pascal, but the      * }
{ * names, ordering and semantics of the constants follow NLopt exactly so     * }
{ * that existing NLopt knowledge transfers 1:1.                               * }
{ ****************************************************************************** }
unit Z.Learn.NLOPT.Types;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{ Allow C-style indexing of PLFloat buffers inside this unit only. }
{$POINTERMATH ON}

interface

uses
  SysUtils, Math,
  Z.Core,
  Z.Learn.Type_LIB;

const
  { Result codes, identical to nlopt_result in nlopt.h. }
  NLOPT_FAILURE = -1;
  NLOPT_INVALID_ARGS = -2;
  NLOPT_OUT_OF_MEMORY = -3;
  NLOPT_ROUNDOFF_LIMITED = -4;
  NLOPT_FORCED_STOP = -5;
  NLOPT_NUM_FAILURES = -6;
  NLOPT_SUCCESS = 1;
  NLOPT_STOPVAL_REACHED = 2;
  NLOPT_FTOL_REACHED = 3;
  NLOPT_XTOL_REACHED = 4;
  NLOPT_MAXEVAL_REACHED = 5;
  NLOPT_MAXTIME_REACHED = 6;
  NLOPT_NUM_RESULTS = 7;

  { Historical NLopt alias. }
  NLOPT_MINF_MAX_REACHED = NLOPT_STOPVAL_REACHED;

  { Version of the NLopt API that this implementation follows. }
  NLOPT_VERSION_MAJOR = 2;
  NLOPT_VERSION_MINOR = 8;
  NLOPT_VERSION_BUGFIX = 0;

type
  { nlopt_result is an int in C; keep it as a 32-bit signed integer so that
    all C constants above are directly assignable. }
  TNloptResult = Integer;

  { Ordered exactly like nlopt_algorithm, so Ord() equals the C value. }
  TNloptAlgorithm = (
    nlopt_GN_DIRECT = 0,
    nlopt_GN_DIRECT_L,
    nlopt_GN_DIRECT_L_RAND,
    nlopt_GN_DIRECT_NOSCAL,
    nlopt_GN_DIRECT_L_NOSCAL,
    nlopt_GN_DIRECT_L_RAND_NOSCAL,
    nlopt_GN_ORIG_DIRECT,
    nlopt_GN_ORIG_DIRECT_L,
    nlopt_GD_STOGO,
    nlopt_GD_STOGO_RAND,
    nlopt_LD_LBFGS_NOCEDAL,
    nlopt_LD_LBFGS,
    nlopt_LN_PRAXIS,
    nlopt_LD_VAR1,
    nlopt_LD_VAR2,
    nlopt_LD_TNEWTON,
    nlopt_LD_TNEWTON_RESTART,
    nlopt_LD_TNEWTON_PRECOND,
    nlopt_LD_TNEWTON_PRECOND_RESTART,
    nlopt_GN_CRS2_LM,
    nlopt_GN_MLSL,
    nlopt_GD_MLSL,
    nlopt_GN_MLSL_LDS,
    nlopt_GD_MLSL_LDS,
    nlopt_LD_MMA,
    nlopt_LN_COBYLA,
    nlopt_LN_NEWUOA,
    nlopt_LN_NEWUOA_BOUND,
    nlopt_LN_NELDERMEAD,
    nlopt_LN_SBPLX,
    nlopt_LN_AUGLAG,
    nlopt_LD_AUGLAG,
    nlopt_LN_AUGLAG_EQ,
    nlopt_LD_AUGLAG_EQ,
    nlopt_LN_BOBYQA,
    nlopt_GN_ISRES,
    nlopt_AUGLAG,
    nlopt_AUGLAG_EQ,
    nlopt_G_MLSL,
    nlopt_G_MLSL_LDS,
    nlopt_LD_SLSQP,
    nlopt_LD_CCSAQ,
    nlopt_GN_ESCH,
    nlopt_GN_AGS,
    nlopt_NUM_ALGORITHMS);

  { Objective callback (nlopt_func).
      n        - dimension of x
      x        - point to evaluate, n contiguous doubles
      gradient - nil if the caller does not need derivatives; otherwise the
                 callback must fill n doubles
      func_data- opaque pointer supplied when the callback was registered
    Returns the objective value. }
  TNloptFunc = function(const n: Integer; const x: PLFloat;
    const gradient: PLFloat; const func_data: Pointer): Double;

  { Multi-valued constraint callback (nlopt_mfunc).
      m        - number of scalar constraint components
      result   - receives m values; constraint is satisfied when each <= 0
      gradient - nil or m*n doubles in row-major order (component-major) }
  TNloptMFunc = procedure(const m: Integer; const result_: PLFloat;
    const n: Integer; const x: PLFloat; const gradient: PLFloat;
    const func_data: Pointer);

  { Preconditioner callback (nlopt_precond); accepted for API compatibility.
    Current algorithms do not use it, but the field is preserved. }
  TNloptPrecond = procedure(const n: Integer; const x, v, vpre: PLFloat;
    const data: Pointer);

  { One nonlinear constraint, mirroring nlopt_constraint.
    Inequality constraints require f(x) <= 0, equality constraints f(x) = 0.
    tol[] holds the feasibility tolerance of every scalar component. }
  TNloptConstraint = record
    m: Integer;               // number of scalar components (>= 1)
    f: TNloptFunc;            // scalar callback when m = 1, otherwise nil
    mf: TNloptMFunc;          // vector callback, may be used for any m
    f_data: Pointer;          // opaque user data
    tol: TLVec;               // length m, all entries must be >= 0
  end;

  TNloptConstraintArray = array of TNloptConstraint;
  PNloptConstraint = ^TNloptConstraint;

  { Name/value algorithm-specific parameter, like nlopt_opt_param. }
  TNloptParam = record
    Name_: string;
    Value_: Double;
  end;

  TNloptParamArray = array of TNloptParam;

{ ------------------------------------------------------------------------- }
{ Utility functions                                                         }
{ ------------------------------------------------------------------------- }

{ Returns the descriptive name used by nlopt_algorithm_name(). }
function NLOPT_Algorithm_Name(const a: TNloptAlgorithm): string;

{ Enum <-> short string conversion, as nlopt_algorithm_to_string(). }
function NLOPT_Algorithm_To_String(const a: TNloptAlgorithm): string;
function NLOPT_Algorithm_From_String(const s: string;
  out a: TNloptAlgorithm): Boolean;

{ Result code to short string, as nlopt_result_to_string(). }
function NLOPT_Result_To_String(const r: TNloptResult): string;

{ Numerical predicates with the exact NLopt meaning. }
function NLOPT_Is_Inf(const x: Double): Boolean;
function NLOPT_Is_NaN(const x: Double): Boolean;
function NLOPT_Is_Finite(const x: Double): Boolean;
function NLOPT_Is_Tiny(const x: Double): Boolean;

{ True for the global algorithms that NLopt refuses to run on an unbounded
  domain because they sample the box directly (see optimize.c). }
function NLOPT_Requires_Finite_Domain(const alg: TNloptAlgorithm): Boolean;

{ Monotonic wall-clock seconds, used for the maxtime criterion. }
function NLOPT_Seconds: Double;

{ Mersenne-Twister based helpers, equivalent to nlopt_srand/nlopt_urand/
  nlopt_iurand/nlopt_nrand. The Z core generator is thread-local, therefore
  concurrent optimizations do not corrupt each other's streams. }
procedure NLOPT_SRand(const seed: LongWord);
procedure NLOPT_SRand_Time;
procedure NLOPT_SRand_Time_Default;
function NLOPT_URand(const a, b: Double): Double;
function NLOPT_IRand(const n: Integer): Integer;
function NLOPT_NRand(const mean_, stddev: Double): Double;

implementation

const
  ALGORITHM_NAMES: array[TNloptAlgorithm] of string = (
    'DIRECT (global, no-derivative)',
    'DIRECT-L (global, no-derivative)',
    'Randomized DIRECT-L (global, no-derivative)',
    'Unscaled DIRECT (global, no-derivative)',
    'Unscaled DIRECT-L (global, no-derivative)',
    'Unscaled Randomized DIRECT-L (global, no-derivative)',
    'Original DIRECT version (global, no-derivative)',
    'Original DIRECT-L version (global, no-derivative)',
    'StoGO (global, derivative-based)',
    'StoGO with randomized search (global, derivative-based)',
    'original L-BFGS code by Nocedal et al. (not available)',
    'Limited-memory BFGS (L-BFGS) (local, derivative-based)',
    'Principal-axis, praxis (local, no-derivative)',
    'Limited-memory variable-metric, rank 1 (local, derivative-based)',
    'Limited-memory variable-metric, rank 2 (local, derivative-based)',
    'Truncated Newton (local, derivative-based)',
    'Truncated Newton with restarting (local, derivative-based)',
    'Preconditioned truncated Newton (local, derivative-based)',
    'Preconditioned truncated Newton with restarting (local, derivative-based)',
    'Controlled random search (CRS2) with local mutation (global, no-derivative)',
    'Multi-level single-linkage (MLSL), random (global, no-derivative)',
    'Multi-level single-linkage (MLSL), random (global, derivative)',
    'Multi-level single-linkage (MLSL), quasi-random (global, no-derivative)',
    'Multi-level single-linkage (MLSL), quasi-random (global, derivative)',
    'Method of Moving Asymptotes (MMA) (local, derivative)',
    'COBYLA (Constrained Optimization BY Linear Approximations) (local, no-derivative)',
    'NEWUOA unconstrained optimization via quadratic models (local, no-derivative)',
    'Bound-constrained optimization via NEWUOA-based quadratic models (local, no-derivative)',
    'Nelder-Mead simplex algorithm (local, no-derivative)',
    'Sbplx variant of Nelder-Mead (re-implementation of Rowan Subplex) (local, no-derivative)',
    'Augmented Lagrangian method (local, no-derivative)',
    'Augmented Lagrangian method (local, derivative)',
    'Augmented Lagrangian method for equality constraints (local, no-derivative)',
    'Augmented Lagrangian method for equality constraints (local, derivative)',
    'BOBYQA bound-constrained optimization via quadratic models (local, no-derivative)',
    'ISRES evolutionary constrained optimization (global, no-derivative)',
    'Augmented Lagrangian method (needs sub-algorithm)',
    'Augmented Lagrangian method for equality constraints (needs sub-algorithm)',
    'Multi-level single-linkage (MLSL), random (global, needs sub-algorithm)',
    'Multi-level single-linkage (MLSL), quasi-random (global, needs sub-algorithm)',
    'Sequential Quadratic Programming (SQP) (local, derivative)',
    'CCSA (Conservative Convex Separable Approximations) with simple quadratic approximations (local, derivative)',
    'ESCH evolutionary strategy',
    'AGS (global, no-derivative)',
    'NUM_ALGORITHMS');

  ALGORITHM_KEYS: array[TNloptAlgorithm] of string = (
    'GN_DIRECT', 'GN_DIRECT_L', 'GN_DIRECT_L_RAND',
    'GN_DIRECT_NOSCAL', 'GN_DIRECT_L_NOSCAL', 'GN_DIRECT_L_RAND_NOSCAL',
    'GN_ORIG_DIRECT', 'GN_ORIG_DIRECT_L', 'GD_STOGO', 'GD_STOGO_RAND',
    'LD_LBFGS_NOCEDAL', 'LD_LBFGS', 'LN_PRAXIS', 'LD_VAR1', 'LD_VAR2',
    'LD_TNEWTON', 'LD_TNEWTON_RESTART', 'LD_TNEWTON_PRECOND',
    'LD_TNEWTON_PRECOND_RESTART', 'GN_CRS2_LM', 'GN_MLSL', 'GD_MLSL',
    'GN_MLSL_LDS', 'GD_MLSL_LDS', 'LD_MMA', 'LN_COBYLA', 'LN_NEWUOA',
    'LN_NEWUOA_BOUND', 'LN_NELDERMEAD', 'LN_SBPLX', 'LN_AUGLAG',
    'LD_AUGLAG', 'LN_AUGLAG_EQ', 'LD_AUGLAG_EQ', 'LN_BOBYQA', 'GN_ISRES',
    'AUGLAG', 'AUGLAG_EQ', 'G_MLSL', 'G_MLSL_LDS', 'LD_SLSQP',
    'LD_CCSAQ', 'GN_ESCH', 'GN_AGS', 'NUM_ALGORITHMS');

function NLOPT_Algorithm_Name(const a: TNloptAlgorithm): string;
begin
  if Ord(a) < 0 then
    Result := 'UNKNOWN'
  else if Ord(a) >= Ord(nlopt_NUM_ALGORITHMS) then
    Result := 'UNKNOWN'
  else
    Result := ALGORITHM_NAMES[a];
end;

function NLOPT_Algorithm_To_String(const a: TNloptAlgorithm): string;
begin
  if (Ord(a) < 0) or (Ord(a) >= Ord(nlopt_NUM_ALGORITHMS)) then
    Result := ''
  else
    Result := ALGORITHM_KEYS[a];
end;

function NLOPT_Algorithm_From_String(const s: string;
  out a: TNloptAlgorithm): Boolean;
var
  i: TNloptAlgorithm;
begin
  for i := Low(TNloptAlgorithm) to High(TNloptAlgorithm) do
    if ALGORITHM_KEYS[i] = s then
      begin
        a := i;
        Exit(True);
      end;
  a := nlopt_GN_DIRECT;
  Result := False;
end;

function NLOPT_Result_To_String(const r: TNloptResult): string;
begin
  case r of
    NLOPT_FAILURE: Result := 'FAILURE';
    NLOPT_INVALID_ARGS: Result := 'INVALID_ARGS';
    NLOPT_OUT_OF_MEMORY: Result := 'OUT_OF_MEMORY';
    NLOPT_ROUNDOFF_LIMITED: Result := 'ROUNDOFF_LIMITED';
    NLOPT_FORCED_STOP: Result := 'FORCED_STOP';
    NLOPT_SUCCESS: Result := 'SUCCESS';
    NLOPT_STOPVAL_REACHED: Result := 'STOPVAL_REACHED';
    NLOPT_FTOL_REACHED: Result := 'FTOL_REACHED';
    NLOPT_XTOL_REACHED: Result := 'XTOL_REACHED';
    NLOPT_MAXEVAL_REACHED: Result := 'MAXEVAL_REACHED';
    NLOPT_MAXTIME_REACHED: Result := 'MAXTIME_REACHED';
  else
    Result := 'UNKNOWN_RESULT';
  end;
end;

function NLOPT_Is_Inf(const x: Double): Boolean;
begin
  { Math.IsInfinite covers both signs on FPC and Delphi. }
  Result := IsInfinite(x);
end;

function NLOPT_Is_NaN(const x: Double): Boolean;
begin
  Result := IsNan(x);
end;

function NLOPT_Is_Finite(const x: Double): Boolean;
begin
  Result := (not IsInfinite(x)) and (not IsNan(x));
end;

function NLOPT_Is_Tiny(const x: Double): Boolean;
begin
  { True for zero and for IEEE-754 subnormals, matching NLopt's istiny(). }
  if x = 0 then
    Result := True
  else
    Result := NLOPT_Is_Finite(x) and (Abs(x) < 2.2250738585072014E-308);
end;

function NLOPT_Requires_Finite_Domain(const alg: TNloptAlgorithm): Boolean;
begin
  case alg of
    nlopt_GN_DIRECT, nlopt_GN_DIRECT_L, nlopt_GN_DIRECT_L_RAND,
    nlopt_GN_DIRECT_NOSCAL, nlopt_GN_DIRECT_L_NOSCAL,
    nlopt_GN_DIRECT_L_RAND_NOSCAL, nlopt_GN_ORIG_DIRECT,
    nlopt_GN_ORIG_DIRECT_L, nlopt_GD_STOGO, nlopt_GD_STOGO_RAND,
    nlopt_GN_CRS2_LM, nlopt_GN_MLSL, nlopt_GD_MLSL, nlopt_GN_MLSL_LDS,
    nlopt_GD_MLSL_LDS, nlopt_G_MLSL, nlopt_G_MLSL_LDS, nlopt_GN_ISRES,
    nlopt_GN_ESCH, nlopt_GN_AGS:
      Result := True;
  else
    Result := False;
  end;
end;

function NLOPT_Seconds: Double;
begin
  { GetTimeTick is a monotonic 64-bit millisecond counter from Z.Core. }
  Result := GetTimeTick() / 1000.0;
end;

var
  NLOPT_SRand_Called: Boolean = False;
  NLOPT_SRand_Counter: Integer = 0;

procedure NLOPT_SRand(const seed: LongWord);
begin
  NLOPT_SRand_Called := True;
  TMT19937.SetSeed(Integer(seed));
end;

procedure NLOPT_SRand_Time;
begin
  NLOPT_SRand(LongWord(GetTimeTick() xor (Int64(NLOPT_SRand_Counter) * 314159)));
  Inc(NLOPT_SRand_Counter);
end;

procedure NLOPT_SRand_Time_Default;
begin
  if not NLOPT_SRand_Called then
    NLOPT_SRand_Time;
end;

function NLOPT_URand(const a, b: Double): Double;
begin
  { TMT19937.RandD returns a value in [0,1). }
  Result := a + (b - a) * TMT19937.RandD;
end;

function NLOPT_IRand(const n: Integer): Integer;
begin
  if n <= 0 then
    Exit(0);
  Result := Trunc(n * TMT19937.RandD);
  if Result >= n then
    Result := n - 1;
end;

function NLOPT_NRand(const mean_, stddev: Double): Double;
var
  u1, u2, r: Double;
begin
  { Marsaglia polar method: both outputs are valid normal deviates, we use
    the first one and keep the routine simple and allocation-free. }
  repeat
    u1 := 2.0 * TMT19937.RandD - 1.0;
    u2 := 2.0 * TMT19937.RandD - 1.0;
    r := u1 * u1 + u2 * u2;
  until (r > 0.0) and (r < 1.0);
  Result := mean_ + stddev * u1 * Sqrt(-2.0 * Ln(r) / r);
end;

end.

