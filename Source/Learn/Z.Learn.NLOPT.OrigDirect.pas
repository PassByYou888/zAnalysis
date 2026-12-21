{ ****************************************************************************** }
{ * The original DIRECT algorithm (NLOPT_GN_ORIG_DIRECT family)                * }
{ *                                                                            * }
{ * Port of NLopt 2.8.0 algs/direct/, the f2c translation of Joerg Gablonsky's  * }
{ * DIRECT 2.04 (DIRect.c, DIRsubrout.c, DIRserial.c, direct_wrap.c).           * }
{ *                                                                            * }
{ * This is a *second*, independent implementation of DIRECT, not a variant of  * }
{ * cdirect.c: NLopt routes GN_DIRECT 0-5 to cdirect() and GN_ORIG_DIRECT 6-7   * }
{ * to direct_optimize() in algs/direct/.  The two share the idea (sample the   * }
{ * centre of every rectangle, split the "potentially optimal" ones) but not a  * }
{ * single line of code, so this port follows the f2c routines one by one.      * }
{ *                                                                            * }
{ * The C code keeps 1-based Fortran addressing after an f2c pointer fix-up.    * }
{ * This port keeps the same 1-based indexing instead of translating it, which  * }
{ * is why the array expressions below look unusual:                          * }
{ *                                                                            * }
{ *   c(pos, i)      -> FC[(pos-1)*N + (i-1)]      (0-based, MaxFunc rows)      * }
{ *   length(pos, i) -> FLen[(pos-1)*N + (i-1)]                                 * }
{ *   f(pos, 1)      -> FVal[pos]   f(pos, 2) -> FFlag[pos]   (1-based)         * }
{ *   anchor(j)      -> FAnchor[j+1]   for j = -1 .. MaxDeep+1                  * }
{ *   s(j, 1)        -> FS1[j]       s(j, 2)  -> FS2[j]        (1-based)         * }
{ *   list2(j, 1)    -> FL2Next[j]   list2(j, 2) -> FL2Pos[j]   (1-based)        * }
{ *   w(j)           -> FW[j]        arrayi(j) -> FArrayI[j]    (1-based)        * }
{ *                                                                            * }
{ * Everything the C code does through pointer arithmetic (f -= 3, ++anchor,    * }
{ * --point, s -= offset, ...) is therefore an ordinary 1-based index here.     * }
{ * The one place where the fix-up is not a pure shift is dirpreprc_: the C     * }
{ * routine is called as dirpreprc(u, l, n, l, u) -- its two scratch arguments  * }
{ * alias the bound arrays, so the bounds end up holding the scale and the      * }
{ * offset of the unit-cube mapping.  That aliasing is reproduced explicitly.   * }
{ *                                                                            * }
{ * Deliberate quirks of the C code that are reproduced rather than fixed:     * }
{ *  - dirchoose_ zeroes the same slot s(k) inside a loop over j (a no-op).      * }
{ *  - dirreplaceinf_ computes a side length from the deepest level and then    * }
{ *    overwrites it in the per-coordinate loop (dead store).                   * }
{ *  - dirreplaceinf_ computes a rescaled x that is never read again.           * }
{ *  - the reported budget is the number of *planned* evaluations (numfunc),    * }
{ *    not the number of calls actually made, so a forced stop in mid-sample    * }
{ *    reports a slightly larger count than it performed.                      * }
{ *  - a hidden (infeasible) point is flagged 2 and given the value fmax;        * }
{ *    equality constraints are ignored, since f_direct() in optimize.c only    * }
{ *    folds the inequality constraints into the "undefined" flag.             * }
{ ****************************************************************************** }
unit Z.Learn.NLOPT.OrigDirect;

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

{ Entry point registered for nlopt_GN_ORIG_DIRECT (6) and
  nlopt_GN_ORIG_DIRECT_L (7).  The variant is taken from the option's algorithm
  number, as direct_optimize() does through its `algorithm` argument. }
function NLOpt_OrigDirect_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;

implementation

const
  { Return codes of algs/direct/direct.h, kept verbatim because the caller maps
    them one by one. }
  DIRECT_INVALID_BOUNDS = -1;
  DIRECT_MAXFEVAL_TOOBIG = -2;
  DIRECT_INIT_FAILED = -3;
  DIRECT_SAMPLEPOINTS_FAILED = -4;
  DIRECT_SAMPLE_FAILED = -5;
  DIRECT_DOUBLEINSERT_FULL = -6;
  DIRECT_MAXFEVAL_EXCEEDED = 1;
  DIRECT_MAXITER_EXCEEDED = 2;
  DIRECT_GLOBAL_FOUND = 3;
  DIRECT_VOLTOL = 4;
  DIRECT_SIGMATOL = 5;
  DIRECT_MAXTIME_EXCEEDED = 6;
  DIRECT_OUT_OF_MEMORY = -100;
  DIRECT_INVALID_ARGS = -101;
  DIRECT_FORCED_STOP = -102;

  { direct_direct_ fixes the capacity of the "potentially optimal" list. }
  DIRECT_MAXDIV = 5000;
  { Capacity used when the caller sets no evaluation limit: MAXFUNC becomes
    101000, so the implied budget is MAXFUNC - 1000 = 100000, as in C. }
  DIRECT_DEFAULT_MAXFUNC = 101000;
  { Jones' epsilon factor for a value inherited from a nearby feasible point.
    The C constant is written `1e-6f`, a *float*, so the double it converts to
    is slightly below 1e-6; that exact value is used here. }
  FEASIBLE_PENALTY = 9.999999974752427e-07;
  { Diagnostics switch.  When True the driver prints its rectangle table and
    every decision taken per iteration (chain walks, splits, hidden values) to
    stdout; the blocks that do so sit behind `if DBG_ORIGDIRECT`.  It was used
    to localise the seven defects listed in the project README and stays False
    in the shipped unit: the port writes nothing to stdout. }
  DBG_ORIGDIRECT = False;

type
  TOrig_Run = class
  private
    FOpt: TNloptOpt;
    FN, FMaxFunc, FMaxDeep, FMaxDiv: Integer;
    { rectangle data; 0-based storage, 1-based addressing as in the C code }
    FC: array of Double;        { centre coordinates, MaxFunc rows of N }
    FLen: array of Integer;     { side-length indices, same layout }
    FVal: array of Double;      { f(pos, 1): objective value or a surrogate }
    FFlag: array of Double;     { f(pos, 2): 0 feasible, 1 inherited, 2 hidden, -1 bad }
    FPoint: array of Integer;   { point(pos): next point of the same list }
    FAnchor: array of Integer;  { anchor(j); j = -1 holds the NaN list }
    FS1, FS2: array of Integer; { s(j, 1): point, s(j, 2): its level }
    FLevels, FThirds: array of Double;
    FW: array of Double;        { per-side trial value while dividing }
    FL, FU: array of Double;    { bounds; after Preprc: scale and offset }
    FOldL, FOldU: array of Double;
    FL2Next, FL2Pos: array of Integer;
    FArrayI: array of Integer;
    FX: array of Double;        { 1-based working point of the inner routines }
    FXUser: TLVec;              { 0-based user-space point handed to the callback }
    FWork: TLVec;               { constraint scratch, Max_Constraint_Dim entries }
    FMinf: Double;
    FMinpos: Integer;
    FFmax: Double;
    FFeasFlag: Integer;         { ifeasiblef: 0 once a feasible point was seen }
    FIInfeas: Integer;          { iinfeasible: the largest `kret` seen }
    FUndefined: Integer;
    FFree: Integer;             { ifree: first free position of the point list }
    FDelta: Double;             { delta: offset of the current child centres }
    FLastMaxi: Integer;         { maxi of the last Get_I, needed for numfunc }

    procedure Alloc_Arrays(const maxf: Integer);
    procedure InitList;
    procedure Preprc(var oops: Integer);
    function GetLevel(const pos, jones: Integer): Integer;
    function GetMaxDeep(const pos: Integer): Integer;
    procedure Get_I(const pos: Integer; var maxi: Integer);
    function InBox(const a, b: PLFloat): Integer;
    function Infcn(out fv: Double): Integer;
    procedure Choose(const actdeep: Integer; const epsrel, epsabs: Double;
      var maxpos: Integer; var cheat: Integer; var kmax: Double;
      const jones: Integer);
    procedure DoubleInsert(var maxpos: Integer; var ierror: Integer);
    procedure ResortList(const replace, jones: Integer);
    procedure ReplaceInf(const free, jones: Integer);
    procedure Insert(var start: Integer; const ins: Integer);
    procedure InsertList(var newp: Integer; const maxi: Integer;
      const samp, jones: Integer);
    procedure InsertList2(var start: Integer; const j, k, maxi: Integer);
    procedure SearchMin(var start, pos, k: Integer);
    procedure SamplePoints(const sample: Integer; var start: Integer;
      var free: Integer; const maxi: Integer; var oops: Integer);
    procedure SampleF(const newp, maxi: Integer; var free: Integer;
      var oops: Integer);
    procedure Divide(const newp, currentlength, sample, maxi: Integer);
    procedure Init(var actdeep: Integer; var ierror: Integer;
      const jones: Integer);
    procedure Write_Back(var x: TLVec);
  public
    constructor Create(const opt: TNloptOpt);
    { Copy the caller's box, as direct_optimize() does into its own l/u copy. }
    procedure Set_Bounds(const lb, ub: PLFloat);
    { Diagnostic dump of the rectangle list; used while the port is compared
      against the reference DLL. }
    procedure Dump_State(const where_: string; const upto, actdeep: Integer);
    { Reproduces direct_direct_: returns a DIRECT_* code, and on the codes that
      reach the common exit also the optimum, the reported evaluation count and
      the iterate in user coordinates. }
    function Run(const eps, epsabs: Double; const maxfeval: Integer;
      const volper, sigmaper, fglobal, fglper: Double; const alg_jones: Integer;
      var x: TLVec; out minf: Double; out numfunc_out: Integer): Integer;
  end;

{ ------------------------------------------------------------------------- }
{ Helpers                                                                   }
{ ------------------------------------------------------------------------- }

function DMax(const a, b: Double): Double;
begin
  if a > b then Result := a else Result := b;
end;

function DMin(const a, b: Double): Double;
begin
  if a < b then Result := a else Result := b;
end;

function IMax(const a, b: Integer): Integer;
begin
  if a > b then Result := a else Result := b;
end;

constructor TOrig_Run.Create(const opt: TNloptOpt);
begin
  FOpt := opt;
  FN := opt.N;
end;

procedure TOrig_Run.Dump_State(const where_: string; const upto,
  actdeep: Integer);
var
  i, j, level: Integer;
  s: string;
begin
  WriteLn('[dump] ', where_, ' anchor[0..', actdeep, ']:');
  s := '';
  for j := 0 to actdeep do
    s := s + Format(' %d', [FAnchor[j + 1]]);
  WriteLn('[dump]   anchors:', s, '  nan-anchor=', FAnchor[0]);
  for i := 1 to upto do
    begin
      s := '';
      for j := 1 to FN do
        s := s + Format(' %.6f', [FC[(i - 1) * FN + j - 1]]);
      level := GetLevel(i, 0);
      WriteLn(Format('[dump]   p%2d len=[%d %d] c=[%s]', [i,
        FLen[(i - 1) * FN], FLen[(i - 1) * FN + 1], Trim(s)]));
      WriteLn(Format('[dump]        val=%.8g flag=%.0f next=%d lvl=%d',
        [FVal[i], FFlag[i], FPoint[i], level]));
    end;
end;

procedure TOrig_Run.Set_Bounds(const lb, ub: PLFloat);
var
  i: Integer;
begin
  { Alloc_Arrays has not run yet, so size the two arrays here. }
  SetLength(FL, FN + 2);
  SetLength(FU, FN + 2);
  SetLength(FOldL, FN + 2);
  SetLength(FOldU, FN + 2);
  for i := 1 to FN do
    begin
      FL[i] := lb[i - 1];
      FU[i] := ub[i - 1];
    end;
end;

procedure TOrig_Run.Alloc_Arrays(const maxf: Integer);
begin
  { MAXFUNC = maxf <= 0 ? 101000 : maxf + 1000 + maxf/2, and MAXDEEP =
    MAXFUNC/5 because direct_optimize() always passes max_iter = -1. }
  if maxf <= 0 then
    FMaxFunc := DIRECT_DEFAULT_MAXFUNC
  else
    FMaxFunc := maxf + 1000 + maxf div 2;
  FMaxDeep := FMaxFunc div 5;
  FMaxDiv := DIRECT_MAXDIV;

  SetLength(FC, FMaxFunc * FN);
  SetLength(FLen, FMaxFunc * FN);
  SetLength(FVal, FMaxFunc + 3);
  SetLength(FFlag, FMaxFunc + 3);
  SetLength(FPoint, FMaxFunc + 3);
  SetLength(FAnchor, FMaxDeep + 4);        { anchor[-1] .. anchor[MaxDeep+1] }
  SetLength(FS1, FMaxDiv + 3);
  SetLength(FS2, FMaxDiv + 3);
  SetLength(FLevels, FMaxDeep + 3);
  SetLength(FThirds, FMaxDeep + 3);
  SetLength(FW, FN + 2);
  SetLength(FL, FN + 2);
  SetLength(FU, FN + 2);
  SetLength(FOldL, FN + 2);
  SetLength(FOldU, FN + 2);
  SetLength(FL2Next, FN + 2);
  SetLength(FL2Pos, FN + 2);
  SetLength(FArrayI, FN + 2);
  SetLength(FX, FN + 2);
  SetLength(FXUser, FN);
  SetLength(FWork, IMax(FOpt.Max_Constraint_Dim, 1));
end;

{ ------------------------------------------------------------------------- }
{ dirgetlevel_ / dirgetmaxdeep_ / dirget_i__                                }
{ ------------------------------------------------------------------------- }

{ Level of a rectangle.  With jones = 0 it is the Jones count kN + p (p sides of
  the shorter length), with jones = 1 the power of 1/3 of the longest side. }
function TOrig_Run.GetLevel(const pos, jones: Integer): Integer;
var
  i, k, p, help, li, base: Integer;
begin
  base := (pos - 1) * FN;
  help := FLen[base];
  if jones = 0 then
    begin
      k := help;
      p := 1;
      for i := 2 to FN do
        begin
          li := FLen[base + i - 1];
          if li < k then
            k := li;
          if li = help then
            Inc(p);
        end;
      if k = help then
        Result := k * FN + FN - p
      else
        Result := k * FN + p;
    end
  else
    begin
      for i := 2 to FN do
        begin
          li := FLen[base + i - 1];
          if li < help then
            help := li;
        end;
      Result := help;
    end;
end;

function TOrig_Run.GetMaxDeep(const pos: Integer): Integer;
var
  i, help, base: Integer;
begin
  base := (pos - 1) * FN;
  help := FLen[base];
  for i := 2 to FN do
    if FLen[base + i - 1] < help then
      help := FLen[base + i - 1];
  Result := help;
end;

{ The sides whose length equals the minimum: the directions DIRECT halves. }
procedure TOrig_Run.Get_I(const pos: Integer; var maxi: Integer);
var
  i, j, help, base: Integer;
begin
  base := (pos - 1) * FN;
  help := FLen[base];
  for i := 2 to FN do
    if FLen[base + i - 1] < help then
      help := FLen[base + i - 1];
  j := 1;
  for i := 1 to FN do
    if FLen[base + i - 1] = help then
      begin
        FArrayI[j] := i;
        Inc(j);
      end;
  maxi := j - 1;
end;

{ isinbox_: 1 when a <= x <= b coordinatewise. x is FXUser. }
function TOrig_Run.InBox(const a, b: PLFloat): Integer;
var
  i: Integer;
begin
  for i := 0 to FN - 1 do
    if (a[i] > FXUser[i]) or (b[i] < FXUser[i]) then
      Exit(0);
  Result := 1;
end;

{ dirinfcn_ plus the objective wrapper f_direct(): unscale the point, call the
  user objective, rescale the point, and report whether the point is hidden
  (outside the region where the inequality constraints hold). }
function TOrig_Run.Infcn(out fv: Double): Integer;
var
  i, ci, cidx, j: Integer;
  f: Double;
begin
  for i := 1 to FN do
    FXUser[i - 1] := (FX[i] + FU[i]) * FL[i];

  f := FOpt.Eval(@FXUser[0], nil);
  FUndefined := 0;
  if NLOPT_Is_NaN(f) or NLOPT_Is_Inf(f) then
    FUndefined := 1;

  { f_direct honours a forced stop before it touches the constraints. }
  if not FOpt.Stop_Forced then
    begin
      ci := FOpt.Ineq_Count;
      cidx := 0;
      while (cidx < ci) and (FUndefined = 0) do
        begin
          FOpt.Eval_Constraint(FOpt.Ineq_Item[cidx], @FXUser[0], nil,
            @FWork[0]);
          if FOpt.Stop_Forced then
            begin
              fv := f;
              for i := 1 to FN do
                FX[i] := FX[i] / FL[i] - FU[i];
              Exit(FUndefined);
            end;
          for j := 0 to FOpt.Ineq_Item[cidx]^.m - 1 do
            if FWork[j] > 0 then
              FUndefined := 1;
          Inc(cidx);
        end;
    end;

  fv := f;
  for i := 1 to FN do
    FX[i] := FX[i] / FL[i] - FU[i];
  Result := FUndefined;
end;

{ ------------------------------------------------------------------------- }
{ dirchoose_                                                                }
{ ------------------------------------------------------------------------- }

{ Collect the anchors of the levels 0..actdeep into s, drop the rectangles that
  cannot lie on the lower hull, and append the NaN anchor.  maxpos receives the
  number of candidates. }
procedure TOrig_Run.Choose(const actdeep: Integer; const epsrel, epsabs: Double;
  var maxpos: Integer; var cheat: Integer; var kmax: Double;
  const jones: Integer);
var
  k, j, i, i_, j_, novalue, novaluedeep: Integer;
  helplower, helpgreater, help2, bound: Double;
  drop: Boolean;
  s: string;
begin
  k := 1;
  if FFeasFlag >= 1 then
    begin
      { With no feasible point yet, only the first anchor is used. }
      for j := 0 to actdeep do
        if FAnchor[j + 1] > 0 then
          begin
            FS1[k] := FAnchor[j + 1];
            FS2[k] := GetLevel(FS1[k], jones);
            Break;
          end;
      maxpos := 1;
      Exit;
    end
  else
    begin
      for j := 0 to actdeep do
        if FAnchor[j + 1] > 0 then
          begin
            FS1[k] := FAnchor[j + 1];
            FS2[k] := GetLevel(FS1[k], jones);
            Inc(k);
          end;
    end;

  novalue := 0;
  novaluedeep := 0;
  if FAnchor[0] > 0 then
    begin
      novalue := FAnchor[0];
      novaluedeep := GetLevel(novalue, jones);
    end;
  maxpos := k - 1;
  if DBG_ORIGDIRECT then
    begin
      s := '';
      for k := 1 to maxpos do
        s := s + Format(' [p%d val=%.6g lvl=%d]', [FS1[k], FVal[FS1[k]], FS2[k]]);
      WriteLn('[dbg] candidates:', s);
    end;

  { The C loop `for (j = k-1; j <= maxdeep; ++j) s[k] = 0;` writes the same slot
    with zero and nothing reads it afterwards: it is a no-op, omitted here. }

  { The C driver passes `levels` into dirchoose_'s `thirds` formal parameter,
    so every measure used here is levels[], not the volume table. }
  for j := maxpos downto 1 do
    begin
      j_ := FS1[j];
      if j_ <= 0 then
        Continue;
      helplower := Infinity;
      helpgreater := 0;
      drop := False;
      { slope against the candidates before j }
      for i := 1 to j - 1 do
        begin
          i_ := FS1[i];
          if (i_ > 0) and (i <> j) then
            if FFlag[i_] <= 1.0 then
              begin
                help2 := FLevels[FS2[i]] - FLevels[FS2[j]];
                help2 := (FVal[i_] - FVal[j_]) / help2;
                if help2 <= 0 then
                  begin
                    drop := True;
                    Break;
                  end;
                if help2 < helplower then
                  helplower := help2;
              end;
        end;
      { slope against the candidates after j }
      if not drop then
        for i := j + 1 to maxpos do
          begin
            i_ := FS1[i];
            if (i_ > 0) and (i <> j) then
              if FFlag[i_] <= 1.0 then
                begin
                  help2 := FLevels[FS2[i]] - FLevels[FS2[j]];
                  help2 := (FVal[i_] - FVal[j_]) / help2;
                  if help2 <= 0 then
                    begin
                      drop := True;
                      Break;
                    end;
                  if help2 > helpgreater then
                    helpgreater := help2;
                end;
          end;

      if drop then
        FS1[j] := 0
      else if helpgreater <= helplower then
        begin
          if (cheat = 1) and (helplower > kmax) then
            helplower := kmax;
          bound := DMin(FMinf - epsrel * Abs(FMinf), FMinf - epsabs);
          if FVal[j_] - helplower * FLevels[FS2[j]] > bound then
            FS1[j] := 0;
        end
      else
        FS1[j] := 0;
    end;

  if novalue > 0 then
    begin
      Inc(maxpos);
      FS1[maxpos] := novalue;
      FS2[maxpos] := novaluedeep;
    end;
end;

{ ------------------------------------------------------------------------- }
{ dirdoubleinsert_                                                          }
{ ------------------------------------------------------------------------- }

{ Original DIRECT splits every rectangle of the same level whose centre value
  ties with the anchor's: walk the list and append the tied ones to s. }
procedure TOrig_Run.DoubleInsert(var maxpos: Integer; var ierror: Integer);
var
  i, oldmaxpos, pos, help, iflag, actdeep: Integer;
begin
  oldmaxpos := maxpos;
  for i := 1 to oldmaxpos do
    if FS1[i] > 0 then
      begin
        actdeep := FS2[i];
        help := FAnchor[actdeep + 1];
        pos := FPoint[help];
        iflag := 0;
        while (pos > 0) and (iflag = 0) do
          if FVal[pos] - FVal[help] <= 1e-13 then
            begin
              if maxpos < FMaxDiv then
                begin
                  Inc(maxpos);
                  FS1[maxpos] := pos;
                  FS2[maxpos] := actdeep;
                  pos := FPoint[pos];
                end
              else
                begin
                  ierror := DIRECT_DOUBLEINSERT_FULL;
                  Exit;
                end;
            end
          else
            iflag := 1;
      end;
end;

{ ------------------------------------------------------------------------- }
{ dirresortlist_ / dirreplaceinf_                                           }
{ ------------------------------------------------------------------------- }

procedure TOrig_Run.ResortList(const replace, jones: Integer);
var
  l_, start, pos, i: Integer;
begin
  l_ := GetLevel(replace, jones);
  start := FAnchor[l_ + 1];
  if replace = start then
    Exit;
  { take the point out of the list it sits in }
  pos := start;
  for i := 1 to FMaxFunc do
    begin
      if FPoint[pos] = replace then
        begin
          FPoint[pos] := FPoint[replace];
          Break;
        end
      else
        pos := FPoint[pos];
      if pos = 0 then
        Break;
    end;
  if FVal[start] > FVal[replace] then
    begin
      FAnchor[l_ + 1] := replace;
      FPoint[replace] := start;
    end
  else
    begin
      pos := start;
      for i := 1 to FMaxFunc do
        begin
          if FPoint[pos] = 0 then
            begin
              FPoint[replace] := FPoint[pos];
              FPoint[pos] := replace;
              Break;
            end
          else if FVal[FPoint[pos]] > FVal[replace] then
            begin
              FPoint[replace] := FPoint[pos];
              FPoint[pos] := replace;
              Break;
            end
          else
            pos := FPoint[pos];
        end;
    end;
end;

{ Give hidden points the best value of a feasible neighbour inside their own
  rectangle (plus a small penalty), or, when there is none, a value above the
  largest value seen so far. }
procedure TOrig_Run.ReplaceInf(const free, jones: Integer);
var
  i, j, k, l_, help: Integer;
  sidelength: Double;
  a, b: array[0..31] of Double;
begin
  if FN > 32 then
    Exit;                                  { direct.h hard-codes 32 }
  for i := 1 to free - 1 do
    if FFlag[i] > 0 then
      begin
        help := GetMaxDeep(i);
        { dead store in the C code, kept for the record }
        sidelength := FThirds[help] * 2;
        for j := 1 to FN do
          begin
            sidelength := FThirds[FLen[(i - 1) * FN + j - 1]];
            a[j - 1] := FC[(i - 1) * FN + j - 1] - sidelength;
            b[j - 1] := FC[(i - 1) * FN + j - 1] + sidelength;
          end;
        { a split may have invalidated the old neighbour, so reset first }
        FVal[i] := Infinity;
        FFlag[i] := 2;
        for k := 1 to free - 1 do
          if FFlag[k] = 0 then
            begin
              for l_ := 1 to FN do
                FXUser[l_ - 1] := FC[(k - 1) * FN + l_ - 1];
              if InBox(@a[0], @b[0]) = 1 then
                begin
                  if DBG_ORIGDIRECT then
                    WriteLn(Format('[ri] hidden p%d takes p%d val=%.10g box=[%.6f %.6f]x[%.6f %.6f]',
                      [i, k, FVal[k], a[0], b[0],
                       a[FN - 1], b[FN - 1]]));
                  FVal[i] := DMin(FVal[i], FVal[k]);
                  FFlag[i] := 1;
                end;
            end;
        if FFlag[i] = 1 then
          begin
            FVal[i] := FVal[i] + Abs(FVal[i]) * FEASIBLE_PENALTY;
            ResortList(i, jones);
          end
        else if FFmax <> FVal[i] then
          FVal[i] := DMax(FFmax + 1, FVal[i]);
      end;
end;

{ ------------------------------------------------------------------------- }
{ dirinsert_ / dirinsertlist_ / dirinsertlist_2__ / dirsearchmin_           }
{ ------------------------------------------------------------------------- }

{ Sorted insertion into the list anchored at `start`; the C routine advances
  `start` down the list, hence the var parameter. }
procedure TOrig_Run.Insert(var start: Integer; const ins: Integer);
var
  i, help: Integer;
begin
  for i := 1 to FMaxFunc do
    begin
      if FPoint[start] = 0 then
        begin
          FPoint[start] := ins;
          FPoint[ins] := 0;
          Exit;
        end
      else if FVal[ins] < FVal[FPoint[start]] then
        begin
          help := FPoint[start];
          FPoint[start] := ins;
          FPoint[ins] := help;
          Exit;
        end;
      start := FPoint[start];
    end;
end;

{ Insert the two children (pos1, pos2) and then the sample point itself. }
procedure TOrig_Run.InsertList(var newp: Integer; const maxi: Integer;
  const samp, jones: Integer);
var
  j, pos, pos1, pos2, deep: Integer;
begin
  for j := 1 to maxi do
    begin
      pos1 := newp;
      pos2 := FPoint[pos1];
      newp := FPoint[pos2];
      deep := GetLevel(pos1, jones);
      if FAnchor[deep + 1] = 0 then
        begin
          if FVal[pos2] < FVal[pos1] then
            begin
              FAnchor[deep + 1] := pos2;
              FPoint[pos2] := pos1;
              FPoint[pos1] := 0;
            end
          else
            begin
              FAnchor[deep + 1] := pos1;
              FPoint[pos2] := 0;
            end;
        end
      else
        begin
          pos := FAnchor[deep + 1];
          if FVal[pos2] < FVal[pos1] then
            begin
              if FVal[pos2] < FVal[pos] then
                begin
                  FAnchor[deep + 1] := pos2;
                  if FVal[pos1] < FVal[pos] then
                    begin
                      FPoint[pos2] := pos1;
                      FPoint[pos1] := pos;
                    end
                  else
                    begin
                      FPoint[pos2] := pos;
                      Insert(pos, pos1);
                    end;
                end
              else
                begin
                  Insert(pos, pos2);
                  Insert(pos, pos1);
                end;
            end
          else
            begin
              if FVal[pos1] < FVal[pos] then
                begin
                  FAnchor[deep + 1] := pos1;
                  if FVal[pos] < FVal[pos2] then
                    begin
                      FPoint[pos1] := pos;
                      Insert(pos, pos2);
                    end
                  else
                    begin
                      FPoint[pos1] := pos2;
                      FPoint[pos2] := pos;
                    end;
                end
              else
                begin
                  Insert(pos, pos1);
                  Insert(pos, pos2);
                end;
            end;
        end;
    end;
  deep := GetLevel(samp, jones);
  pos := FAnchor[deep + 1];
  if FVal[samp] < FVal[pos] then
    begin
      FAnchor[deep + 1] := samp;
      FPoint[samp] := pos;
    end
  else
    Insert(pos, samp);
end;

{ Sort the sides by their trial value into a linked list of side indices. }
procedure TOrig_Run.InsertList2(var start: Integer; const j, k, maxi: Integer);
var
  i, pos: Integer;
begin
  pos := start;
  if start = 0 then
    begin
      FL2Next[j] := 0;
      start := j;
      FL2Pos[j] := k;
      Exit;
    end;
  if FW[start] > FW[j] then
    begin
      FL2Next[j] := start;
      start := j;
    end
  else
    for i := 1 to maxi do
      begin
        if FL2Next[pos] = 0 then
          begin
            FL2Next[j] := 0;
            FL2Next[pos] := j;
            Break;
          end
        else if FW[j] < FW[FL2Next[pos]] then
          begin
            FL2Next[j] := FL2Next[pos];
            FL2Next[pos] := j;
            Break;
          end;
        pos := FL2Next[pos];
      end;
  FL2Pos[j] := k;
end;

procedure TOrig_Run.SearchMin(var start, pos, k: Integer);
begin
  k := start;
  pos := FL2Pos[start];
  start := FL2Next[start];
end;

{ ------------------------------------------------------------------------- }
{ dirsamplepoints_ / dirsamplef_ / dirdivide_                               }
{ ------------------------------------------------------------------------- }

{ Create the 2*maxi child centres of `sample` by copying its data and moving
  one coordinate by delta.  `free` walks the free list; `start` receives its
  entry value, as in the C code. }
procedure TOrig_Run.SamplePoints(const sample: Integer; var start: Integer;
  var free: Integer; const maxi: Integer; var oops: Integer);
var
  j, k, pos: Integer;
begin
  oops := 0;
  pos := free;
  start := free;
  for k := 1 to maxi + maxi do
    begin
      for j := 1 to FN do
        begin
          FLen[(free - 1) * FN + j - 1] := FLen[(sample - 1) * FN + j - 1];
          FC[(free - 1) * FN + j - 1] := FC[(sample - 1) * FN + j - 1];
        end;
      pos := free;
      free := FPoint[free];
      if free = 0 then
        begin
          oops := 1;
          Exit;
        end;
    end;
  FPoint[pos] := 0;
  pos := start;
  for j := 1 to maxi do
    begin
      FC[(pos - 1) * FN + FArrayI[j] - 1] :=
        FC[(sample - 1) * FN + FArrayI[j] - 1] + FDelta;
      pos := FPoint[pos];
      FC[(pos - 1) * FN + FArrayI[j] - 1] :=
        FC[(sample - 1) * FN + FArrayI[j] - 1] - FDelta;
      pos := FPoint[pos];
    end;
  if DBG_ORIGDIRECT then
    begin
      WriteLn(Format('[sp] sample=%d start=%d maxi=%d delta=%.10g free=%d',
        [sample, start, maxi, FDelta, free]));
      pos := start;
      for j := 1 to maxi + maxi do
        begin
          if pos = 0 then Break;
          WriteLn(Format('[sp]   new p%d c=[%.6f %.6f]',
            [pos, FC[(pos - 1) * FN], FC[(pos - 1) * FN + 1]]));
          pos := FPoint[pos];
        end;
    end;
end;

{ Evaluate the child centres and update the incumbent. }
procedure TOrig_Run.SampleF(const newp, maxi: Integer; var free: Integer;
  var oops: Integer);
var
  i, j, pos, helppoint, kret: Integer;
  fv: Double;
begin
  oops := 0;
  pos := newp;
  helppoint := pos;
  for j := 1 to maxi + maxi do
    begin
      for i := 1 to FN do
        FX[i] := FC[(pos - 1) * FN + i - 1];
      if FOpt.Stop_Forced then
        begin
          FVal[pos] := FFmax;
          kret := -1;
        end
      else
        begin
          kret := Infcn(fv);
          FVal[pos] := fv;
          if DBG_ORIGDIRECT then
            WriteLn(Format('[sf] p%d kret=%d fv=%.10g stored=%.10g',
              [pos, kret, fv, FVal[pos]]));
        end;
      FIInfeas := IMax(FIInfeas, kret);
      if kret = 0 then
        begin
          FFlag[pos] := 0;
          FFeasFlag := 0;
          FFmax := DMax(FVal[pos], FFmax);
        end;
      if kret >= 1 then
        begin
          FFlag[pos] := 2;
          FVal[pos] := FFmax;
        end;
      if kret = -1 then
        FFlag[pos] := -1;
      pos := FPoint[pos];
    end;
  pos := helppoint;
  for j := 1 to maxi + maxi do
    begin
      if (FVal[pos] < FMinf) and (FFlag[pos] = 0) then
        begin
          FMinf := FVal[pos];
          FMinpos := pos;
        end;
      pos := FPoint[pos];
    end;
end;

{ Divide `sample` along the sides with the smallest lengths, longest first;
  the order of the sides is given by the smaller of the two trial values. }
procedure TOrig_Run.Divide(const newp, currentlength, sample, maxi: Integer);
var
  i, j, k, pos, pos2, start: Integer;
begin
  start := 0;
  pos := newp;
  for i := 1 to maxi do
    begin
      j := FArrayI[i];
      FW[j] := FVal[pos];
      k := pos;
      pos := FPoint[pos];
      FW[j] := DMin(FVal[pos], FW[j]);
      pos := FPoint[pos];
      InsertList2(start, j, k, maxi);
    end;
  for j := 1 to maxi do
    begin
      SearchMin(start, pos, k);
      pos2 := start;
      FLen[(sample - 1) * FN + k - 1] := currentlength + 1;
      for i := 1 to maxi - j + 1 do
        begin
          FLen[(pos - 1) * FN + k - 1] := currentlength + 1;
          pos := FPoint[pos];
          FLen[(pos - 1) * FN + k - 1] := currentlength + 1;
          if pos2 > 0 then
            begin
              pos := FL2Pos[pos2];
              pos2 := FL2Next[pos2];
            end;
        end;
    end;
end;

{ ------------------------------------------------------------------------- }
{ dirinitlist_ / dirpreprc_ / dirinit_                                      }
{ ------------------------------------------------------------------------- }

procedure TOrig_Run.InitList;
var
  i: Integer;
begin
  for i := -1 to FMaxDeep do
    FAnchor[i + 1] := 0;
  for i := 1 to FMaxFunc do
    begin
      FVal[i] := 0;
      FFlag[i] := 0;
      FPoint[i] := i + 1;
    end;
  FPoint[FMaxFunc] := 0;
  FFree := 1;
end;

{ Compose the affine map of the user box onto the unit cube.  The C routine
  receives the bound arrays twice (as u, l and as its scratch xs2, xs1), so on
  return l holds the scale u-l and u holds the offset l/(u-l). }
procedure TOrig_Run.Preprc(var oops: Integer);
var
  i: Integer;
  help: Double;
begin
  oops := 0;
  for i := 1 to FN do
    if FU[i] <= FL[i] then
      begin
        oops := 1;
        Exit;
      end;
  for i := 1 to FN do
    begin
      help := FU[i] - FL[i];
      FU[i] := FL[i] / help;
      FL[i] := help;
    end;
end;

{ Initialise the level tables, evaluate the centre of the unit cube, and run
  the first sampling, division and insertion. }
procedure TOrig_Run.Init(var actdeep: Integer; var ierror: Integer;
  const jones: Integer);
var
  i, j, newp, oops, maxi, start: Integer;
  kret: Integer;
  help2: Double;
  fv: Double;
begin
  FMinf := Infinity;

  if jones = 0 then
    begin
      for j := 0 to FN - 1 do
        FW[j + 1] := Sqrt(FN - j + j / 9.0) * 0.5;
      help2 := 1;
      for i := 1 to FMaxDeep div FN do
        begin
          for j := 0 to FN - 1 do
            FLevels[(i - 1) * FN + j] := FW[j + 1] / help2;
          help2 := help2 * 3;
        end;
    end
  else
    begin
      help2 := 3;
      for i := 1 to FMaxDeep do
        begin
          FLevels[i] := 1 / help2;
          help2 := help2 * 3;
        end;
      FLevels[0] := 1;
    end;

  help2 := 3;
  for i := 1 to FMaxDeep do
    begin
      FThirds[i] := 1 / help2;
      help2 := help2 * 3;
    end;
  FThirds[0] := 1;

  for i := 1 to FN do
    begin
      FC[i - 1] := 0.5;
      FX[i] := 0.5;
      FLen[i - 1] := 0;
    end;

  kret := Infcn(fv);
  if FOpt.Stop_Forced then
    begin
      ierror := DIRECT_FORCED_STOP;
      Exit;
    end;
  FVal[1] := fv;
  FFlag[1] := kret;
  FIInfeas := kret;
  FFmax := FVal[1];
  if FFlag[1] > 0 then
    begin
      FVal[1] := Infinity;
      FFmax := FVal[1];
      FFeasFlag := 1;
    end
  else
    FFeasFlag := 0;
  FMinf := FVal[1];
  FMinpos := 1;
  actdeep := 2;
  FPoint[1] := 0;
  FFree := 2;
  FDelta := FThirds[1];
  if FOpt.Stop_Time then
    begin
      ierror := DIRECT_MAXTIME_EXCEEDED;
      Exit;
    end;

  Get_I(1, maxi);
  newp := FFree;
  SamplePoints(1, start, FFree, maxi, oops);
  if oops > 0 then
    begin
      ierror := DIRECT_SAMPLEPOINTS_FAILED;
      Exit;
    end;
  SampleF(newp, maxi, FFree, oops);
  if FOpt.Stop_Forced then
    begin
      ierror := DIRECT_FORCED_STOP;
      Exit;
    end;
  if FOpt.Stop_Time then
    begin
      ierror := DIRECT_MAXTIME_EXCEEDED;
      Exit;
    end;
  if oops > 0 then
    begin
      ierror := DIRECT_SAMPLE_FAILED;
      Exit;
    end;
  Divide(newp, 0, 1, maxi);
  InsertList(newp, maxi, 1, jones);

  { the driver needs `maxi` for its evaluation accounting }
  FLastMaxi := maxi;
end;

{ ------------------------------------------------------------------------- }
{ the driver                                                                }
{ ------------------------------------------------------------------------- }

{ Write the incumbent in user coordinates and restore the original bounds. }
procedure TOrig_Run.Write_Back(var x: TLVec);
var
  i: Integer;
begin
  for i := 1 to FN do
    begin
      FXUser[i - 1] := FC[(FMinpos - 1) * FN + i - 1] * FL[i] + FL[i] * FU[i];
      FU[i] := FOldU[i - 1];
      FL[i] := FOldL[i - 1];
    end;
  for i := 1 to FN do
    x[i - 1] := FXUser[i - 1];
end;

function TOrig_Run.Run(const eps, epsabs: Double; const maxfeval: Integer;
  const volper, sigmaper, fglobal, fglper: Double; const alg_jones: Integer;
  var x: TLVec; out minf: Double; out numfunc_out: Integer): Integer;
var
  i, j, t, maxi, maxt, maxf, oldmaxf, increase, iepschange, actdeep,
    actmaxdeep, actdeep_div, oldpos, maxpos, cheat, oops, ifree, ifreeold,
    start, help, pos1, jones, jones_save, numfunc, ierror: Integer;
  epsfix, kmax, delta, divfactor, eps_used: Double;
  stopped, no_write: Boolean;
  str: string;
begin
  minf := Infinity;
  numfunc_out := 0;
  no_write := False;
  jones := alg_jones;
  FLastMaxi := 0;
  Alloc_Arrays(maxfeval);

  maxf := maxfeval;
  if maxf <= 0 then
    maxf := FMaxFunc - 1000;
  maxt := FMaxDeep;

  eps_used := eps;
  iepschange := 0;
  epsfix := 1e100;
  if eps_used < 0 then
    begin
      iepschange := 1;
      epsfix := -eps_used;
      eps_used := -eps_used;
    end;

  { dirheader_: the bounds are validated by the caller already, and the budget
    check cannot fail for the capacities computed above. }
  if maxf + 20 > FMaxFunc then
    begin
      Result := DIRECT_MAXFEVAL_TOOBIG;
      Exit;
    end;

  if fglobal = 0 then
    divfactor := 1
  else
    divfactor := Abs(fglobal);

  oldmaxf := maxf;
  increase := 0;

  { keep the user bounds for the final write-back; dirpreprc_ overwrites the
    bound arrays with the scale and offset of the unit-cube map }
  for i := 1 to FN do
    begin
      FOldU[i - 1] := FU[i];
      FOldL[i - 1] := FL[i];
    end;

  InitList;
  Preprc(oops);
  if oops > 0 then
    begin
      Result := DIRECT_INIT_FAILED;
      Exit;
    end;

  ierror := 0;
  Init(actdeep, ierror, jones);
  if ierror < 0 then
    begin
      if ierror = DIRECT_FORCED_STOP then
        begin
          Write_Back(x);
          minf := FMinf;
          numfunc_out := FLastMaxi + 1 + FLastMaxi;
        end;
      Result := ierror;
      Exit;
    end;
  if ierror = DIRECT_MAXTIME_EXCEEDED then
    begin
      Write_Back(x);
      minf := FMinf;
      numfunc_out := FLastMaxi + 1 + FLastMaxi;
      Result := ierror;
      Exit;
    end;

  if DBG_ORIGDIRECT then
    Dump_State('after init', FLastMaxi + 1 + FLastMaxi, 4);

  maxi := FLastMaxi;
  numfunc := maxi + 1 + maxi;
  actmaxdeep := 1;
  oldpos := 0;
  ifree := FFree;
  ifreeold := 0;
  t := 2;
  stopped := False;
  ierror := 0;

  while t <= maxt do
    begin
      if DBG_ORIGDIRECT then
        WriteLn(Format('[dbg] t=%d maxf=%d numfunc=%d minf=%.10g minpos=%d actmaxdeep=%d',
          [t, maxf, numfunc, FMinf, FMinpos, actmaxdeep]));
      if DBG_ORIGDIRECT then
        begin
          for j := -1 to 6 do
            if FAnchor[j + 1] > 0 then
              begin
                str := Format('  lvl%d:', [j]);
                pos1 := FAnchor[j + 1];
                while pos1 > 0 do
                  begin
                    str := str + Format(' p%d(v=%.6g f=%g L=%d len=[%d %d])->', [pos1,
                      FVal[pos1], FFlag[pos1], GetLevel(pos1, jones),
                      FLen[(pos1 - 1) * FN], FLen[(pos1 - 1) * FN + 1]]);
                    pos1 := FPoint[pos1];
                  end;
                WriteLn('[chn]', str);
              end;
        end;
      actdeep := actmaxdeep;
      { dirchoose_ receives &MAXDEEP as its bound, not the current maximum
        level: it always walks every anchor slot. }
      Choose(FMaxDeep, eps_used, epsabs, maxpos, cheat, kmax, jones);
      if DBG_ORIGDIRECT then
        WriteLn(Format('[dbg] choose maxpos=%d jones=%d', [maxpos, jones]));
      if jones = 0 then
        begin
          DoubleInsert(maxpos, ierror);
          if ierror < 0 then
            begin
              { the C code jumps to `cleanup` here, so the caller's iterate is
                left untouched }
              no_write := True;
              stopped := True;
              Break;
            end;
        end;
      oldpos := FMinpos;
      for j := 1 to maxpos do
        begin
          actdeep := FS2[j];
          if FS1[j] > 0 then
            begin
              help := FS1[j];
              actdeep_div := GetMaxDeep(help);
              delta := FThirds[actdeep_div + 1];
              actdeep := FS2[j];
              if actdeep + 1 >= FMaxDeep then
                begin
                  ierror := DIRECT_DOUBLEINSERT_FULL;
                  stopped := True;
                  Break;
                end;
              actmaxdeep := IMax(actdeep, actmaxdeep);
              if FAnchor[actdeep + 1] <> help then
                begin
                  pos1 := FAnchor[actdeep + 1];
                  while FPoint[pos1] <> help do
                    pos1 := FPoint[pos1];
                  FPoint[pos1] := FPoint[help];
                end
              else
                FAnchor[actdeep + 1] := FPoint[help];
              if actdeep < 0 then
                actdeep := Trunc(FVal[help]);
              Get_I(help, maxi);
              FDelta := delta;
              SamplePoints(help, start, ifree, maxi, oops);
              if oops > 0 then
                begin
                  ierror := DIRECT_SAMPLEPOINTS_FAILED;
                  stopped := True;
                  Break;
                end;
              SampleF(start, maxi, ifree, oops);
              if FOpt.Stop_Forced then
                begin
                  ierror := DIRECT_FORCED_STOP;
                  stopped := True;
                  Break;
                end;
              if FOpt.Stop_Time then
                begin
                  ierror := DIRECT_MAXTIME_EXCEEDED;
                  stopped := True;
                  Break;
                end;
              if oops > 0 then
                begin
                  ierror := DIRECT_SAMPLE_FAILED;
                  stopped := True;
                  Break;
                end;
              Divide(start, actdeep_div, help, maxi);
              InsertList(start, maxi, help, jones);
              numfunc := numfunc + maxi + maxi;
            end;
        end;
      if stopped then
        Break;

      { termination tests in the C order: volume, measure, known global
        optimum, hidden-point repair, epsilon update, budget }
      jones_save := jones;
      jones := 0;
      actdeep_div := GetLevel(FMinpos, jones);
      jones := jones_save;
      delta := FThirds[actdeep_div] * 100;
      if delta <= volper then
        begin
          ierror := DIRECT_VOLTOL;
          Break;
        end;

      actdeep_div := GetLevel(FMinpos, jones);
      delta := FLevels[actdeep_div];
      if delta <= sigmaper then
        begin
          ierror := DIRECT_SIGMATOL;
          Break;
        end;

      if (FMinf - fglobal) * 100 / divfactor <= fglper then
        begin
          ierror := DIRECT_GLOBAL_FOUND;
          Break;
        end;

      if FIInfeas > 0 then
        ReplaceInf(ifree, jones);
      ifreeold := ifree;

      if iepschange = 1 then
        eps_used := DMax(Abs(FMinf) * 1e-4, epsfix);

      if increase = 1 then
        begin
          maxf := numfunc + oldmaxf;
          if FFeasFlag = 0 then
            increase := 0;
        end;
      if numfunc > maxf then
        begin
          if FFeasFlag = 0 then
            begin
              ierror := DIRECT_MAXFEVAL_EXCEEDED;
              Break;
            end
          else
            begin
              increase := 1;
              maxf := numfunc + oldmaxf;
            end;
        end;

      Inc(t);
    end;

  if ierror = 0 then
    ierror := DIRECT_MAXITER_EXCEEDED;
  if not no_write then
    begin
      Write_Back(x);
      minf := FMinf;
    end;
  numfunc_out := numfunc;
  Result := ierror;
end;

{ ------------------------------------------------------------------------- }
{ NLopt entry point                                                         }
{ ------------------------------------------------------------------------- }

function NLOpt_OrigDirect_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;
var
  n, i, code, numfunc, jones: Integer;
  lb, ub: PLFloat;
  volper, sigmaper, fglobal, fglper, eps_, epsabs, mp: Double;
  run: TOrig_Run;
begin
  n := opt.N;
  if n < 1 then
    begin opt.Set_ErrMsg('invalid argument for DIRECT'); Exit(NLOPT_INVALID_ARGS); end;

  { direct_optimize() receives DIRECT_ORIGINAL (0) or DIRECT_GABLONSKY (1) in
    its algmethod argument; that value is passed on as `jones`. }
  if opt.Get_Algorithm = nlopt_GN_ORIG_DIRECT_L then
    jones := 1
  else
    jones := 0;

  lb := opt.Lower_Bounds_Ptr;
  ub := opt.Upper_Bounds_Ptr;

  { direct_optimize() converts the three relative tolerances to percentages and
    then discards non-positive ones.  The volume tolerance reached it already
    raised to the n-th power (pow(stop.xtol_rel, n)). }
  volper := Power(opt.Xtol_Rel, n) * 100;
  if volper <= 0 then
    volper := -1;
  sigmaper := opt.Get_Param('sigma_reltol', -1.0) * 100;
  if sigmaper <= 0 then
    sigmaper := -1;
  fglobal := opt.Minf_Max;
  fglper := opt.Get_Param('fglobal_reltol', 0.0) * 100;
  if fglobal = NegInfinity then
    fglper := 0.0;
  eps_ := opt.Get_Param('magic_eps', 0.0);
  epsabs := opt.Get_Param('magic_eps_abs', 0.0);

  run := TOrig_Run.Create(opt);
  try
    run.Set_Bounds(lb, ub);
    code := run.Run(eps_, epsabs, opt.Get_Maxeval, volper, sigmaper,
      fglobal, fglper, jones, x, mp, numfunc);
  except
    on EOutOfMemory do
      begin
        FreeAndNil(run);
        Exit(NLOPT_OUT_OF_MEMORY);
      end;
  end;
  FreeAndNil(run);

  minf := mp;
  case code of
    DIRECT_INVALID_BOUNDS:
      begin opt.Set_ErrMsg('invalid bounds for DIRECT'); Exit(NLOPT_INVALID_ARGS); end;
    DIRECT_MAXFEVAL_TOOBIG:
      begin opt.Set_ErrMsg('maxeval too big for DIRECT'); Exit(NLOPT_INVALID_ARGS); end;
    DIRECT_INVALID_ARGS:
      Exit(NLOPT_INVALID_ARGS);
    DIRECT_INIT_FAILED:
      begin opt.Set_ErrMsg('init failed for DIRECT'); Exit(NLOPT_FAILURE); end;
    DIRECT_SAMPLEPOINTS_FAILED:
      begin opt.Set_ErrMsg('sample-points failed for DIRECT'); Exit(NLOPT_FAILURE); end;
    DIRECT_SAMPLE_FAILED:
      begin opt.Set_ErrMsg('sample failed for DIRECT'); Exit(NLOPT_FAILURE); end;
    DIRECT_MAXFEVAL_EXCEEDED, DIRECT_MAXITER_EXCEEDED:
      Exit(NLOPT_MAXEVAL_REACHED);
    DIRECT_MAXTIME_EXCEEDED:
      Exit(NLOPT_MAXTIME_REACHED);
    DIRECT_GLOBAL_FOUND:
      Exit(NLOPT_MINF_MAX_REACHED);
    DIRECT_VOLTOL, DIRECT_SIGMATOL:
      Exit(NLOPT_XTOL_REACHED);
    DIRECT_OUT_OF_MEMORY:
      Exit(NLOPT_OUT_OF_MEMORY);
    DIRECT_FORCED_STOP:
      Exit(NLOPT_FORCED_STOP);
  else
    Exit(NLOPT_FAILURE);
  end;
  Result := NLOPT_FAILURE;
end;

initialization
  Register_NLOPT_Algorithm(nlopt_GN_ORIG_DIRECT, @NLOpt_OrigDirect_Minimize);
  Register_NLOPT_Algorithm(nlopt_GN_ORIG_DIRECT_L, @NLOpt_OrigDirect_Minimize);

end.
