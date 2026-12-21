{ ****************************************************************************** }
{ * DIRECT global derivative-free algorithms (NLOPT_GN_DIRECT family)          * }
{ *                                                                            * }
{ * Port of NLopt 2.8.0 algs/cdirect/cdirect.c.  DIRECT partitions the search  * }
{ * box into hyper-rectangles, evaluates the centre of each one, and splits    * }
{ * the rectangles that lie on the lower convex hull of (diameter, centre      * }
{ * value) points -- the "potentially optimal" rectangles of Jones et al.      * }
{ *                                                                            * }
{ * The C code stores the rectangles in a red-black tree ordered by            * }
{ * (diameter, f, age); this port stores them in a sorted array of rectangle    * }
{ * pointers with binary search, exactly like the CRS port does.  The ordering * }
{ * is total (the age counter makes every key unique), so every tree walk of   * }
{ * the C code has a one-to-one counterpart here: min/max/succ/pred become     * }
{ * boundary indices, find_gt becomes a lower-bound search.                    * }
{ *                                                                            * }
{ * Rectangles are plain malloc'ed arrays of 2n+3 doubles, as in C:            * }
{ *   [0] = diameter measure d, [1] = f(centre), [2] = age (tie-breaker),      * }
{ *   [3 .. n+2] = centre c, [n+3 .. 2n+2] = widths w.                         * }
{ ****************************************************************************** }
unit Z.Learn.NLOPT.DIRECT;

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

{ Runtime interface placeholder. }
{ Entry point registered for the scaled variants nlopt_GN_DIRECT,
  nlopt_GN_DIRECT_L and nlopt_GN_DIRECT_L_RAND (numbers 0..2).  The box is
  mapped to the unit cube and the absolute tolerances are rescaled, mirroring
  how cdirect() wraps cdirect_unscaled() in C. }
function NLOpt_DIRECT_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;

{ Entry point registered for the unscaled variants nlopt_GN_DIRECT_NOSCAL,
  nlopt_GN_DIRECT_L_NOSCAL and nlopt_GN_DIRECT_L_RAND_NOSCAL (3..5).
  Optimisation happens in the caller's coordinates. }
function NLOpt_DIRECT_Unscaled_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;

implementation

const
  THIRD = 0.3333333333333333333333;
  { Tolerance used to equate side lengths when counting "longest" sides. }
  EQUAL_SIDE_TOL = 5e-2;
  { Initial capacity of the convex-hull array (cdirect.c starts at 128). }
  INITIAL_HULL_LEN = 128;

type
  { A hyper-rectangle: 2n+3 doubles, layout documented in the header. }
  TDirectRect = PLFloat;

  { Ordered collection of rectangle pointers, sorted lexicographically by
    (diameter, f, age).  Age is unique, hence the order is total. }
  TDirectPool = class
  public
    Items: array of TDirectRect;
    Count: Integer;
    function Compare(const a, b: TDirectRect): Integer;
    { Index of the rectangle with the same key, -1 when absent. }
    function Find(const k: TDirectRect): Integer;
    { Index of the first rectangle whose key is greater than k, Count if none. }
    function Find_Gt(const k: TDirectRect): Integer;
    procedure Insert_Sorted(const k: TDirectRect);
    procedure Remove_At(const index: Integer);
    { Release every rectangle plus the array itself. }
    procedure Free_All;
  end;

  { Resolved parameters of one DIRECT run, the counterpart of cdirect.c's
    `params` struct. }
  TDirect_Data = class
  public
    Opt: TNloptOpt;
    N: Integer;                 { dimension }
    L: Integer;                 { 2*N+3, rectangle length }
    MagicEps: Double;           { Jones' epsilon, 1e-4 is the recommended value }
    WhichDiam: Integer;         { 0 = Jones, 1 = Gablonsky }
    WhichDiv: Integer;          { 0 = Jones, 1 = Gablonsky, 2 = random longest side }
    WhichOpt: Integer;          { 0 = Jones, 1 = DIRECT-L, 2 = randomized DIRECT-L }
    { Bounds of the working coordinates: the unit cube for the scaled
      variants, the caller's box for the unscaled ones.  Used by Small(). }
    WorkLB, WorkUB: PLFloat;
    { Bounds of the caller's box, only used to map working coordinates back to
      the user's coordinates when Scaled is set. }
    UserLB, UserUB: PLFloat;
    Scaled: Boolean;
    XBuf: TLVec;                { mapping scratch buffer, length N }
    { Absolute tolerance in the working coordinates, nil when unset. }
    XtolAbs: PLFloat;
    XtolRel: Double;
    Pool: TDirectPool;
    Age: Integer;
    Minf: Double;
    XMin: PLFloat;              { incumbent, in working coordinates }
    Work: TLVec;                { 2*N trial values, the C `work` array }
    IWork: array of Integer;    { N side indices, the C `iwork` array }
    Hull: array of TDirectRect;
  end;

{ ------------------------------------------------------------------------- }
{ Ordered pool                                                              }
{ ------------------------------------------------------------------------- }

function TDirectPool.Compare(const a, b: TDirectRect): Integer;
begin
  if a[0] < b[0] then Exit(-1);
  if a[0] > b[0] then Exit(+1);
  if a[1] < b[1] then Exit(-1);
  if a[1] > b[1] then Exit(+1);
  if a[2] < b[2] then Exit(-1);
  if a[2] > b[2] then Exit(+1);
  { Tie-breaker of the C comparison function, used only if two rectangles
    share all three key components (which the age counter prevents).  Delphi
    13 dropped the PtrInt alias, so the pointer is compared through NativeUInt;
    only the sign is returned because the raw difference does not fit in the
    Integer compare result and the caller uses nothing but the sign. }
  if NativeUInt(a) < NativeUInt(b) then Exit(-1);
  if NativeUInt(a) > NativeUInt(b) then Exit(+1);
  Result := 0;
end;

function TDirectPool.Find(const k: TDirectRect): Integer;
var
  lo, hi, mid, c: Integer;
begin
  lo := 0;
  hi := Count - 1;
  while lo <= hi do
    begin
      mid := (lo + hi) div 2;
      c := Compare(Items[mid], k);
      if c = 0 then Exit(mid);
      if c < 0 then lo := mid + 1 else hi := mid - 1;
    end;
  Result := -1;
end;

function TDirectPool.Find_Gt(const k: TDirectRect): Integer;
var
  lo, hi, mid: Integer;
begin
  { First index whose key is strictly greater than k. }
  lo := 0;
  hi := Count;
  while lo < hi do
    begin
      mid := (lo + hi) div 2;
      if Compare(Items[mid], k) <= 0 then lo := mid + 1 else hi := mid;
    end;
  Result := lo;
end;

procedure TDirectPool.Insert_Sorted(const k: TDirectRect);
var
  pos, i: Integer;
begin
  pos := Find_Gt(k);
  if Count = Length(Items) then
    SetLength(Items, Count + Count div 2 + 16);
  for i := Count downto pos + 1 do
    Items[i] := Items[i - 1];
  Items[pos] := k;
  Inc(Count);
end;

procedure TDirectPool.Remove_At(const index: Integer);
var
  i: Integer;
begin
  for i := index to Count - 2 do
    Items[i] := Items[i + 1];
  Dec(Count);
  Items[Count] := nil;
end;

procedure TDirectPool.Free_All;
var
  i: Integer;
begin
  for i := 0 to Count - 1 do
    FreeMem(Items[i]);
  Count := 0;
  SetLength(Items, 0);
end;

{ ------------------------------------------------------------------------- }
{ Small helpers                                                             }
{ ------------------------------------------------------------------------- }

function DMin(const a, b: Double): Double; inline;
begin
  if a < b then Result := a else Result := b;
end;

function DMax(const a, b: Double): Double; inline;
begin
  if a > b then Result := a else Result := b;
end;

{ Evaluate the "diameter" of a rectangle with widths w[0..N-1].

  The result is rounded to single precision on purpose: in the Jones and
  Gablonsky DIRECT variants all rectangles share a handful of diameters, and
  the rounding keeps them exactly equal so that the performance hack in
  Convex_Hull (grouping rectangles by equal x) still applies. }
function Rect_Diameter(const d: TDirect_Data; const w: PLFloat): Double;
var
  i: Integer;
  sum, maxw: Double;
  s: Single;
begin
  if d.WhichDiam = 0 then
    begin
      { Jones measure: distance from the centre to a vertex. }
      sum := 0;
      for i := 0 to d.N - 1 do
        sum := sum + w[i] * w[i];
      s := Sqrt(sum) * 0.5;
      Result := s;
    end
  else
    begin
      { Gablonsky measure: half of the longest side. }
      maxw := 0;
      for i := 0 to d.N - 1 do
        if w[i] > maxw then
          maxw := w[i];
      s := maxw * 0.5;
      Result := s;
    end;
end;

function Toler(const d: TDirect_Data; const i: Integer): Double;
begin
  if d.XtolAbs <> nil then
    Result := d.XtolAbs[i]
  else
    Result := 0;
end;

{ Evaluate the objective at x and update the incumbent.  x is a working-space
  point; the mapping to the user's box happens here when Scaled is set. }
function Function_Eval(const d: TDirect_Data; const x: PLFloat): Double;
var
  px: PLFloat;
  i: Integer;
begin
  px := x;
  if d.Scaled then
    begin
      for i := 0 to d.N - 1 do
        d.XBuf[i] := d.UserLB[i] + x[i] * (d.UserUB[i] - d.UserLB[i]);
      px := @d.XBuf[0];
    end;
  Result := d.Opt.Eval(px, nil);
  if Result < d.Minf then
    begin
      d.Minf := Result;
      { The incumbent is kept in working coordinates, like the C code does: it
        copies the rectangle centre, not the mapped user-space point. }
      if d.N > 0 then
        Move(x^, d.XMin^, d.N * SizeOf(Double));
    end;
end;

{ The C FUNCTION_EVAL macro: evaluate, then test the stopping criteria in the
  same order (forced, stopval, maxeval, maxtime).  Callers free their
  rectangle on a non-success return, as the macro does via freeonerr. }
function Eval_And_Check(const d: TDirect_Data; const x: PLFloat;
  out fv: Double): TNloptResult;
begin
  fv := Function_Eval(d, x);
  if d.Opt.Stop_Forced then
    Result := NLOPT_FORCED_STOP
  else if d.Minf < d.Opt.Minf_Max then
    Result := NLOPT_MINF_MAX_REACHED
  else if d.Opt.Stop_Evals then
    Result := NLOPT_MAXEVAL_REACHED
  else if d.Opt.Stop_Time then
    Result := NLOPT_MAXTIME_REACHED
  else
    Result := NLOPT_SUCCESS;
end;

{ Order the candidate sides of a trisection by the best trial value found
  along each of them.  The C code uses qsort_r with the key
  min(fv[2i], fv[2i+1]); a stable insertion sort is used here (side counts
  are tiny). }
procedure Sort_Fv(const n: Integer; const fv: PLFloat; const isort: PLongInt);
var
  i, j, idx: Integer;
  fa: Double;
begin
  for i := 0 to n - 1 do
    isort[i] := i;
  for i := 1 to n - 1 do
    begin
      idx := isort[i];
      fa := DMin(fv[2 * idx], fv[2 * idx + 1]);
      j := i - 1;
      while (j >= 0) and (DMin(fv[2 * isort[j]], fv[2 * isort[j] + 1]) > fa) do
        begin
          isort[j + 1] := isort[j];
          Dec(j);
        end;
      isort[j + 1] := idx;
    end;
end;

{ ------------------------------------------------------------------------- }
{ Convex hull                                                               }
{ ------------------------------------------------------------------------- }

{ Lower convex hull of the (x,y) = (diameter, f) points of the pool, found
  with Andrew's monotone chain algorithm.  Redundant and duplicate points on
  the hull are allowed; duplicates are included when allow_dups is set.
  Returns the number of hull points, stored in d.Hull. }
function Convex_Hull(const d: TDirect_Data; const allow_dups: Boolean): Integer;
var
  nhull, nmin, nmax, idx, im, it2: Integer;
  xmin, xmax, yminmin, ymaxmin, minslope: Double;
  kshift: array [0 .. 1] of Double;
  ku, kt1, kt2: PLFloat;
begin
  nhull := 0;
  nmin := 0;
  nmax := d.Pool.Count - 1;
  if nmax < 0 then Exit(0);

  xmin := d.Pool.Items[nmin][0];
  yminmin := d.Pool.Items[nmin][1];
  xmax := d.Pool.Items[nmax][0];

  if allow_dups then
    begin
      { Include every duplicate point at (xmin, yminmin). }
      idx := nmin;
      repeat
        d.Hull[nhull] := d.Pool.Items[idx];
        Inc(nhull);
        Inc(idx);
      until (idx > nmax) or (d.Pool.Items[idx][0] <> xmin)
        or (d.Pool.Items[idx][1] <> yminmin);
    end
  else
    begin
      d.Hull[nhull] := d.Pool.Items[nmin];
      Inc(nhull);
    end;

  if xmin = xmax then Exit(nhull);

  { First node of the xmax group.  The C code reaches it with
    find_gt((xmax*(1-1e-13), -inf)), which is the lower bound below. }
  kshift[0] := xmax * (1 - 1e-13);
  kshift[1] := NegInfinity;
  nmax := d.Pool.Find_Gt(@kshift[0]);

  ymaxmin := d.Pool.Items[nmax][1];
  minslope := (ymaxmin - yminmin) / (xmax - xmin);

  { First node past the xmin group. }
  kshift[0] := xmin * (1 + 1e-13);
  kshift[1] := NegInfinity;
  idx := d.Pool.Find_Gt(@kshift[0]);

  while idx <> nmax do
    begin
      ku := d.Pool.Items[idx];
      { Points above the chord xmin->xmax can never be on the hull. }
      if ku[1] > yminmin + (ku[0] - xmin) * minslope then
        begin
          Inc(idx);
          Continue;
        end;

      { Performance hack: most DIRECT points lie on vertical lines at a few
        x values.  When the current x repeats the previous hull x, only the
        lowest point of that group can matter. }
      if (nhull > 0) and (ku[0] = d.Hull[nhull - 1][0]) then
        begin
          if ku[1] > d.Hull[nhull - 1][1] then
            begin
              { Skip the rest of this x group.  In C this is
                pred(find_gt(x*(1+1e-13), -inf)) followed by the loop's
                succ(), which nets out to find_gt itself. }
              kshift[0] := ku[0] * (1 + 1e-13);
              kshift[1] := NegInfinity;
              idx := d.Pool.Find_Gt(@kshift[0]);
              Continue;
            end
          else
            begin
              { Equal y values: keep it only when duplicates are wanted. }
              if allow_dups then
                begin
                  d.Hull[nhull] := ku;
                  Inc(nhull);
                end;
              Inc(idx);
              Continue;
            end;
        end;

      { Drop hull points until we make a left turn to ku. }
      while nhull > 1 do
        begin
          kt1 := d.Hull[nhull - 1];

          { Equal points are allowed in the hull, so look backwards for a
            point t2 different from t1. }
          it2 := nhull - 2;
          repeat
            kt2 := d.Hull[it2];
            Dec(it2);
          until not ((it2 >= 0) and (kt2[0] = kt1[0]) and (kt2[1] = kt1[1]));
          if it2 < 0 then Break;

          { Cross product (t1-t2) x (ku-t2) >= 0 means a left turn. }
          if (kt1[0] - kt2[0]) * (ku[1] - kt2[1])
            - (kt1[1] - kt2[1]) * (ku[0] - kt2[0]) >= 0 then
            Break;
          Dec(nhull);
        end;
      d.Hull[nhull] := ku;
      Inc(nhull);
      Inc(idx);
    end;

  if allow_dups then
    begin
      repeat
        d.Hull[nhull] := d.Pool.Items[nmax];
        Inc(nhull);
        Inc(nmax);
      until (nmax >= d.Pool.Count) or (d.Pool.Items[nmax][0] <> xmax)
        or (d.Pool.Items[nmax][1] <> ymaxmin);
    end
  else
    begin
      d.Hull[nhull] := d.Pool.Items[nmax];
      Inc(nhull);
    end;

  Result := nhull;
end;

{ ------------------------------------------------------------------------- }
{ Rectangle subdivision                                                     }
{ ------------------------------------------------------------------------- }

{ True when the rectangle with widths w is small in every coordinate. }
function Small(const d: TDirect_Data; const w: PLFloat): Boolean;
var
  i: Integer;
begin
  for i := 0 to d.N - 1 do
    if (w[i] > Toler(d, i)) and (w[i] > (d.WorkUB[i] - d.WorkLB[i]) * d.XtolRel) then
      Exit(False);
  Result := True;
end;

{ Trisect rdiv along its longest side(s) and insert the resulting children.
  rdiv itself becomes the middle third of every divided side. }
function Divide_Rect(const d: TDirect_Data; const rdiv: PLFloat): TNloptResult;
var
  i, k, side, imax, nlongest, node, n, L: Integer;
  wmax, csave: Double;
  c, w, fv, rnew: PLFloat;
  isort: PLongInt;
  res: TNloptResult;
begin
  n := d.N;
  L := d.L;
  c := rdiv + 3;
  w := c + n;
  wmax := w[0];
  imax := 0;
  for i := 1 to n - 1 do
    if w[i] > wmax then
      begin
        wmax := w[i];
        imax := i;
      end;
  nlongest := 0;
  for i := 0 to n - 1 do
    if wmax - w[i] <= wmax * EQUAL_SIDE_TOL then
      Inc(nlongest);

  if (d.WhichDiv = 1) or ((d.WhichDiv = 0) and (nlongest = n)) then
    begin
      { Trisect all longest sides, ordered by the average trial value along
        that direction. }
      fv := @d.Work[0];
      isort := @d.IWork[0];
      for i := 0 to n - 1 do
        begin
          if wmax - w[i] <= wmax * EQUAL_SIDE_TOL then
            begin
              csave := c[i];
              c[i] := csave - w[i] * THIRD;
              res := Eval_And_Check(d, c, fv[2 * i]);
              if res <> NLOPT_SUCCESS then Exit(res);
              c[i] := csave + w[i] * THIRD;
              res := Eval_And_Check(d, c, fv[2 * i + 1]);
              if res <> NLOPT_SUCCESS then Exit(res);
              c[i] := csave;
            end
          else
            begin
              fv[2 * i] := Infinity;
              fv[2 * i + 1] := Infinity;
            end;
        end;
      Sort_Fv(n, fv, isort);
      node := d.Pool.Find(rdiv);
      if node < 0 then Exit(NLOPT_FAILURE);
      for i := 0 to nlongest - 1 do
        begin
          side := isort[i];
          { The children inserted by the previous iteration shift every index
            after them, so the position of rdiv has to be looked up again. }
          node := d.Pool.Find(rdiv);
          if node < 0 then Exit(NLOPT_FAILURE);
          w[side] := w[side] * THIRD;
          rdiv[0] := Rect_Diameter(d, w);
          rdiv[2] := d.Age;
          Inc(d.Age);
          d.Pool.Remove_At(node);
          d.Pool.Insert_Sorted(rdiv);
          for k := 0 to 1 do
            begin
              GetMem(rnew, L * SizeOf(Double));
              Move(rdiv^, rnew^, L * SizeOf(Double));
              rnew[3 + side] := rnew[3 + side] + w[side] * (2 * k - 1);
              rnew[1] := fv[2 * side + k];
              rnew[2] := d.Age;
              Inc(d.Age);
              d.Pool.Insert_Sorted(rnew);
            end;
        end;
    end
  else
    begin
      if (nlongest > 1) and (d.WhichDiv = 2) then
        begin
          { Pick a random longest side. }
          side := NLOPT_IRand(nlongest);
          for k := 0 to n - 1 do
            if wmax - w[k] <= wmax * EQUAL_SIDE_TOL then
              begin
                if side = 0 then
                  begin
                    side := k;
                    Break;
                  end;
                Dec(side);
              end;
        end
      else
        side := imax;
      node := d.Pool.Find(rdiv);
      if node < 0 then Exit(NLOPT_FAILURE);
      w[side] := w[side] * THIRD;
      rdiv[0] := Rect_Diameter(d, w);
      rdiv[2] := d.Age;
      Inc(d.Age);
      d.Pool.Remove_At(node);
      d.Pool.Insert_Sorted(rdiv);
      node := d.Pool.Find(rdiv);
      if node < 0 then Exit(NLOPT_FAILURE);
      for k := 0 to 1 do
        begin
          GetMem(rnew, L * SizeOf(Double));
          Move(rdiv^, rnew^, L * SizeOf(Double));
          rnew[3 + side] := rnew[3 + side] + w[side] * (2 * k - 1);
          { Unlike the all-sides branch, the trial values of the children are
            not available yet, so their centres are evaluated here.  The
            rectangle is freed when an evaluation trips a stopping test. }
          res := Eval_And_Check(d, rnew + 3, rnew[1]);
          if res <> NLOPT_SUCCESS then
            begin
              FreeMem(rnew);
              Exit(res);
            end;
          rnew[2] := d.Age;
          Inc(d.Age);
          d.Pool.Insert_Sorted(rnew);
        end;
    end;

  Result := NLOPT_SUCCESS;
end;

{ ------------------------------------------------------------------------- }
{ Main iteration                                                            }
{ ------------------------------------------------------------------------- }

{ Walk the convex hull from the largest diameter down, subdividing every
  potentially optimal rectangle.  Returns XTOL_REACHED when all subdivided
  rectangles were small, SUCCESS when work was done, or the stopping code of
  the evaluation that tripped a criterion. }
function Divide_Good_Rects(const d: TDirect_Data): TNloptResult;
var
  nhull, i, im, ip, maxn, predn: Integer;
  K1, K2, K, magic_eps, wmax: Double;
  xtol_reached, divided_some: Boolean;
  res: TNloptResult;
begin
  if Length(d.Hull) < d.Pool.Count then
    SetLength(d.Hull, d.Pool.Count + d.Pool.Count div 2 + 8);
  nhull := Convex_Hull(d, d.WhichOpt <> 1);

  divided_some := False;
  xtol_reached := True;
  magic_eps := d.MagicEps;

  { The outer loop implements the C `goto divisions`: when nothing was
    subdivided and magic_eps was set, the same hull is retried with
    magic_eps := 0 before falling back to the largest-rectangle heuristic. }
  while True do
    begin
      i := 0;
      while i < nhull do
        begin
          K1 := NegInfinity;
          K2 := NegInfinity;

          { Nearest unequal points before (im) and after (ip) give the slope. }
          im := i - 1;
          while (im >= 0) and (d.Hull[im][0] = d.Hull[i][0]) do
            Dec(im);
          ip := i + 1;
          while (ip < nhull) and (d.Hull[ip][0] = d.Hull[i][0]) do
            Inc(ip);

          if im >= 0 then
            K1 := (d.Hull[i][1] - d.Hull[im][1]) / (d.Hull[i][0] - d.Hull[im][0]);
          if ip < nhull then
            K2 := (d.Hull[i][1] - d.Hull[ip][1]) / (d.Hull[i][0] - d.Hull[ip][0]);
          K := DMax(K1, K2);
          if (d.Hull[i][1] - K * d.Hull[i][0]
            <= d.Minf - magic_eps * Abs(d.Minf)) or (ip = nhull) then
            begin
              { Potentially optimal rectangle, so subdivide it. }
              res := Divide_Rect(d, d.Hull[i]);
              divided_some := True;
              if res <> NLOPT_SUCCESS then Exit(res);
              xtol_reached := xtol_reached and Small(d, d.Hull[i] + 3 + d.N);
            end;

          { DIRECT-L divides only one rectangle out of all points with equal
            diameter and function value; the randomized variant may pick
            another of the equal points. }
          if d.WhichOpt = 1 then
            i := ip - 1
          else if d.WhichOpt = 2 then
            i := i + NLOPT_IRand(ip - i);
          Inc(i);
        end;
      if divided_some then Break;

      if magic_eps <> 0 then
        begin
          magic_eps := 0;
          Continue;
        end;

      { Nothing is potentially optimal even without the epsilon margin: fall
        back to the largest rectangle with the smallest f (the C comment
        calls this heuristic undocumented but effective). }
      maxn := d.Pool.Count - 1;
      predn := maxn;
      wmax := d.Pool.Items[maxn][0];
      repeat
        maxn := predn;
        predn := maxn - 1;
      until (predn < 0) or (d.Pool.Items[predn][0] <> wmax);
      Exit(Divide_Rect(d, d.Pool.Items[maxn]));
    end;

  if xtol_reached then
    Result := NLOPT_XTOL_REACHED
  else
    Result := NLOPT_SUCCESS;
end;

{ ------------------------------------------------------------------------- }
{ Entry points                                                              }
{ ------------------------------------------------------------------------- }

{ Core routine, equivalent to cdirect.c's cdirect_unscaled().  x is both the
  starting point and the output, in working coordinates. }
function Cdirect_Unscaled(const opt: TNloptOpt; var x: TLVec; var minf: Double;
  const work_lb, work_ub, user_lb, user_ub, xtol_abs: PLFloat;
  const scaled: Boolean; const magic_eps: Double;
  const which_alg: Integer): TNloptResult;
var
  d: TDirect_Data;
  n, i: Integer;
  rnew: PLFloat;
  minf0, outminf: Double;
begin
  Result := NLOPT_OUT_OF_MEMORY;
  outminf := Infinity;
  d := TDirect_Data.Create;
  d.Pool := TDirectPool.Create;
  try
    try
      d.Opt := opt;
      n := opt.N;
      d.N := n;
      d.L := 2 * n + 3;
      d.MagicEps := magic_eps;
      d.WhichDiam := which_alg mod 3;
      d.WhichDiv := (which_alg div 3) mod 3;
      d.WhichOpt := (which_alg div 9) mod 3;
      d.WorkLB := work_lb;
      d.WorkUB := work_ub;
      d.UserLB := user_lb;
      d.UserUB := user_ub;
      d.Scaled := scaled;
      d.XtolAbs := xtol_abs;
      d.XtolRel := opt.Xtol_Rel;
      d.Minf := Infinity;
      d.Age := 0;
      if n > 0 then
        begin
          SetLength(d.XBuf, n);
          SetLength(d.Work, 2 * n);
          SetLength(d.IWork, n);
          d.XMin := @x[0];
        end
      else
        begin
          d.XBuf := nil;
          d.Work := nil;
          d.IWork := nil;
          d.XMin := nil;
        end;
      d.Hull := nil;
      SetLength(d.Hull, INITIAL_HULL_LEN);

      if n <= 0 then
        begin
          { cdirect.c reaches w[0] of a three-double rectangle with n = 0, i.e.
            it reads and writes past the allocation.  A zero-dimensional
            problem has exactly one point, so evaluate it once and stop. }
          Function_Eval(d, nil);
          Result := NLOPT_SUCCESS;
        end
      else
        begin
          GetMem(rnew, d.L * SizeOf(Double));
          for i := 0 to n - 1 do
            begin
              rnew[3 + i] := 0.5 * (work_lb[i] + work_ub[i]);
              rnew[3 + n + i] := work_ub[i] - work_lb[i];
            end;
          rnew[0] := Rect_Diameter(d, rnew + 3 + n);
          rnew[1] := Function_Eval(d, rnew + 3);
          rnew[2] := d.Age;
          Inc(d.Age);
          d.Pool.Insert_Sorted(rnew);

          Result := Divide_Rect(d, rnew);
          if Result = NLOPT_SUCCESS then
            while True do
              begin
                minf0 := d.Minf;
                Result := Divide_Good_Rects(d);
                if Result <> NLOPT_SUCCESS then Break;
                if (d.Minf < minf0) and opt.Stop_F(d.Minf, minf0) then
                  begin
                    Result := NLOPT_FTOL_REACHED;
                    Break;
                  end;
              end;
        end;
      outminf := d.Minf;
    except
      on EOutOfMemory do
        begin
          Result := NLOPT_OUT_OF_MEMORY;
          outminf := d.Minf;
        end;
    end;
  finally
    d.Pool.Free_All;
    d.Pool.Free;
    d.Free;
  end;
  minf := outminf;
end;

{ which_alg encoding of optimize.c: bits for the diameter measure, the
  division rule and the optimality rule.  Note the C expression only tests
  NLOPT_GN_DIRECT_L_RAND literally, so NLOPT_GN_DIRECT_L_RAND_NOSCAL ends up
  with which_div = 1, i.e. it behaves like NLOPT_GN_DIRECT_L_NOSCAL.  That is
  a quirk of NLopt 2.8.0 and is reproduced here on purpose. }
function Which_Alg_For(const opt: TNloptOpt): Integer;
var
  alg: TNloptAlgorithm;
  ni, nj, nk: Integer;
begin
  alg := opt.Get_Algorithm;
  ni := Ord(alg <> nlopt_GN_DIRECT);
  if alg = nlopt_GN_DIRECT_L_RAND then
    begin
      nj := 2;
      nk := 1;
    end
  else
    begin
      nj := ni;
      nk := ni;
    end;
  Result := ni + 3 * nj + 9 * nk;
end;

function NLOpt_DIRECT_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;
var
  n, i: Integer;
  lb, ub: PLFloat;
  u, lb0, ub1, xtol_scaled: TLVec;
  xtol_p: PLFloat;
  magic_eps: Double;
begin
  n := opt.N;
  lb := opt.Lower_Bounds_Ptr;
  ub := opt.Upper_Bounds_Ptr;
  magic_eps := opt.Get_Param('magic_eps', 0.0);

  if n <= 0 then
    begin
      SetLength(u, 0);
      Result := Cdirect_Unscaled(opt, u, minf, nil, nil, nil, nil, nil, True,
        magic_eps, Which_Alg_For(opt));
      Exit;
    end;

  SetLength(u, n);
  SetLength(lb0, n);
  SetLength(ub1, n);
  for i := 0 to n - 1 do
    begin
      u[i] := (x[i] - lb[i]) / (ub[i] - lb[i]);
      lb0[i] := 0;
      ub1[i] := 1;
    end;
  xtol_p := nil;
  if opt.Xtol_Abs_Ptr <> nil then
    begin
      SetLength(xtol_scaled, n);
      for i := 0 to n - 1 do
        xtol_scaled[i] := opt.Xtol_Abs_Ptr[i] / (ub[i] - lb[i]);
      xtol_p := @xtol_scaled[0];
    end;

  Result := Cdirect_Unscaled(opt, u, minf, @lb0[0], @ub1[0], lb, ub, xtol_p,
    True, magic_eps, Which_Alg_For(opt));

  for i := 0 to n - 1 do
    x[i] := lb[i] + u[i] * (ub[i] - lb[i]);
end;

function NLOpt_DIRECT_Unscaled_Minimize(const opt: TNloptOpt;
  var x: TLVec; var minf: Double): TNloptResult;
var
  lb, ub: PLFloat;
  magic_eps: Double;
begin
  lb := opt.Lower_Bounds_Ptr;
  ub := opt.Upper_Bounds_Ptr;
  magic_eps := opt.Get_Param('magic_eps', 0.0);
  Result := Cdirect_Unscaled(opt, x, minf, lb, ub, lb, ub, opt.Xtol_Abs_Ptr,
    False, magic_eps, Which_Alg_For(opt));
end;

initialization
  Register_NLOPT_Algorithm(nlopt_GN_DIRECT, @NLOpt_DIRECT_Minimize);
  Register_NLOPT_Algorithm(nlopt_GN_DIRECT_L, @NLOpt_DIRECT_Minimize);
  Register_NLOPT_Algorithm(nlopt_GN_DIRECT_L_RAND, @NLOpt_DIRECT_Minimize);
  Register_NLOPT_Algorithm(nlopt_GN_DIRECT_NOSCAL, @NLOpt_DIRECT_Unscaled_Minimize);
  Register_NLOPT_Algorithm(nlopt_GN_DIRECT_L_NOSCAL, @NLOpt_DIRECT_Unscaled_Minimize);
  Register_NLOPT_Algorithm(nlopt_GN_DIRECT_L_RAND_NOSCAL,
    @NLOpt_DIRECT_Unscaled_Minimize);

end.
