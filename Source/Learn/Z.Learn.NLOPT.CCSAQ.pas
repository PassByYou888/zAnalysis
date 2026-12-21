{ ****************************************************************************** }
{ * NLopt LD_CCSAQ                                                             * }
{ *                                                                            * }
{ * Port of src/algs/mma/ccsa_quadratic.c: Svanberg's CCSA algorithm with a    * }
{ * linear model plus quadratic penalty. The outer/inner loop is shared with   * }
{ * LD_MMA and lives in Z.Learn.NLOPT.MMA; this unit only selects the model    * }
{ * family and registers the algorithm.                                        * }
{ *                                                                            * }
{ * The optional preconditioner path (a convex but non-separable subproblem    * }
{ * solved recursively) is implemented inside the shared engine and is taken   * }
{ * when the parent objective carries a preconditioner.                        * }
{ ****************************************************************************** }
unit Z.Learn.NLOPT.CCSAQ;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{$POINTERMATH ON}

interface

uses
  SysUtils, Math, Classes,
  Z.Core,
  Z.Learn.Type_LIB,
  Z.Learn.NLOPT.Types,
  Z.Learn.NLOPT,
  Z.Learn.NLOPT.MMA;

implementation

function NLOpt_CCSAQ_Optimize(const opt: TNloptOpt; var x: TLVec;
  var minf: Double): TNloptResult;
begin
  Result := NLOpt_MMA_Minimize_Sub(opt, nlopt_ccsa_linear, x, minf);
end;

initialization
  Register_NLOPT_Algorithm(nlopt_LD_CCSAQ, @NLOpt_CCSAQ_Optimize);

end.
