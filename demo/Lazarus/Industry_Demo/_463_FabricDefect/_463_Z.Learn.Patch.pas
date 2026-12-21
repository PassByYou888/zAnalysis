unit _463_Z.Learn.Patch;

{------------------------------------------------------------------------------
  _463_Z.Learn.Patch  --  small, honest tools for reading a coloured patch off a
  photograph of a metal surface.

  The problem this grew out of: a gear tooth flank is painted with red lead
  (Prussian red / 红丹粉), the gear is run in, and where the teeth actually
  touched the paint is rubbed off or transferred into a dull red print.  An
  experienced fitter looks at that print and says "bearing is high and to the
  toe, pull the shim".  There is no gauge, no number, and two fitters disagree.

  To turn that photo into numbers you need four things, and none of them is
  specific to gears:

    1  a chromatic score that survives exposure and white balance.  Red lead is
       the only thing in the frame with a large red-minus-green gap, so
       R - max(G, B), divided by the local brightness, is close to a material
       property rather than a lighting property;
    2  local normalisation, because a phone flash, a shop lamp and a window put
       a gradient of two to one across a 40 mm tooth;
    3  a threshold that is chosen from the data, not typed in.  Otsu inside a
       band of plausible scores;
    4  moments, so the answer is a centre and two axes in millimetres, not a
       mask that somebody still has to eyeball.

  Everything here is in pixels.  Millimetres are the caller's business: the
  caller knows the scale, this unit does not.

  Conventions: planes are row major, V[Y * W + X]; masks are Boolean, same
  layout; angles are degrees, measured from +X towards +Y.
------------------------------------------------------------------------------}

{$IFDEF FPC}
{$MODE DELPHI}
{$ENDIF}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.MemoryRaster, _463_Z.Learn.Par;

type
  TPatchPlane = record
    W, H: Integer;
    V: TArray<Single>;
  end;

  TPatchMask = record
    W, H: Integer;
    On_: TArray<Boolean>;
  end;

  TPatchMoments = record
    Area: Integer;
    Cx, Cy: Double;          { first moments, pixels }
    Sxx, Syy, Sxy: Double;   { central second moments, pixels squared }
    Major, Minor: Double;    { semi axes of the equivalent ellipse, pixels }
    AngleDeg: Double;        { major axis direction }
    Fill: Double;            { area over the area of the bounding box }
    BoxW, BoxH: Integer;
  end;

function PatchPlane(const W, H: Integer): TPatchPlane;
function PatchMask(const W, H: Integer): TPatchMask;

{ luminance, 0..255 }
function PatchLuma(const R: TMRaster): TPatchPlane;

{ R - max(G, B), divided by a soft function of brightness, so a shadow does not
  look like paint and a highlight does not look like bare metal }
function PatchChromaRed(const R: TMRaster): TPatchPlane;

{ divide by the local mean over a box of the given radius.  Removes the
  illumination gradient that a single lamp puts across a small part }
function PatchBoxMean(const P: TPatchPlane; const Radius: Integer): TPatchPlane;
function PatchBoxMeanIntegral(const P: TPatchPlane; const Radius: Integer): TPatchPlane;
  { the older integral image version, kept so the bench can price both and
    compare the two planes }
function PatchBoxMeanFast(const P: TPatchPlane; const Radius: Integer): TPatchPlane;
  { the same box mean by sliding sums instead of an integral image: same window
    and same borders, several times faster on a wide frame, and the two agree
    to the last few bits (checked in the 464 bench) }
function PatchDivide(const Num, Den: TPatchPlane): TPatchPlane;
function PatchLocalNorm(const P: TPatchPlane; const Radius: Integer): TPatchPlane;

function PatchPercentile(const P: TPatchPlane; const Q: Double): Single;
procedure PatchBlur(var P: TPatchPlane; const Radius: Integer);
function PatchOtsu(const P: TPatchPlane; const Lo, Hi: Single): Single;
function PatchThreshold(const P: TPatchPlane; const T: Single): TPatchMask;
function PatchCount(const M: TPatchMask): Integer;
procedure PatchOpen(var M: TPatchMask; const Radius: Integer);
procedure PatchClose(var M: TPatchMask; const Radius: Integer);
procedure PatchKeepBig(var M: TPatchMask; const MinArea: Integer);
function PatchMoments(const M: TPatchMask): TPatchMoments;

{ share of each cell of a Cols x Rows grid that is on, inside a rectangle.
  Share is row major: cell (0,0) is top left.  Returns False when the rectangle
  is empty. }
function PatchGridShare(const M: TPatchMask; const X1, Y1, X2, Y2: Integer;
  const Cols, Rows: Integer; out Share: TArray<Double>): Boolean;

{ how far the on-pixels reach along one axis: the span that holds 5 to 95
  percent of them, in pixels }
function PatchSpan95(const M: TPatchMask; const Horizontal: Boolean): Double;

{ sort a value list in place, ascending.  Written out by hand because
  TArray.Sort is a Delphi only class helper on dynamic arrays and this unit has
  to build with FPC as well. }
procedure PatchSortSingles(var A: TArray<Single>);

implementation

{ the banded box means reach into the planes through plain pointers }
{$POINTERMATH ON}

{ portable ascending sort: heapsort - O(n log n) worst case, no recursion and no
  auxiliary stack, so neither a hostile input nor a one megapixel plane can make
  it overflow anything.  TArray.Sort is a Delphi only class helper on dynamic
  arrays and this unit has to build with FPC as well, hence the hand written
  version.  Callers only ask for ascending order. }
procedure PatchSortSingles(var A: TArray<Single>);
var
  N, Root, Last: Integer;
  V: Single;

  { restore the heap property at R inside [0..ALast], the heap is a max heap }
  procedure SiftDown(const R, ALast: Integer);
  var
    C, Cur: Integer;
    T: Single;
  begin
    Cur := R;
    T := A[Cur];
    while True do
      begin
        C := 2 * Cur + 1;
        if C > ALast then
            Break;
        if (C + 1 <= ALast) and (A[C + 1] > A[C]) then
            Inc(C);
        if A[C] <= T then
            Break;
        A[Cur] := A[C];
        Cur := C;
      end;
    A[Cur] := T;
  end;

begin
  N := Length(A);
  if N < 2 then
      Exit;
  for Root := (N div 2) - 1 downto 0 do
      SiftDown(Root, N - 1);
  for Last := N - 1 downto 1 do
    begin
      V := A[0];
      A[0] := A[Last];
      A[Last] := V;
      SiftDown(0, Last - 1);
    end;
end;

function PatchPlane(const W, H: Integer): TPatchPlane;
begin
  Result.W := Max(0, W);
  Result.H := Max(0, H);
  SetLength(Result.V, Result.W * Result.H);
end;

function PatchMask(const W, H: Integer): TPatchMask;
begin
  Result.W := Max(0, W);
  Result.H := Max(0, H);
  SetLength(Result.On_, Result.W * Result.H);
end;

function PatchLuma(const R: TMRaster): TPatchPlane;
var
  X, Y: Integer;
begin
  Result := PatchPlane(R.Width, R.Height);
  for Y := 0 to R.Height - 1 do
    for X := 0 to R.Width - 1 do
        Result.V[Y * Result.W + X] :=
          0.299 * R.PixelRed[X, Y] + 0.587 * R.PixelGreen[X, Y] +
          0.114 * R.PixelBlue[X, Y];
end;

function PatchChromaRed(const R: TMRaster): TPatchPlane;
var
  X, Y, I: Integer;
  Rd, Gr, Bl, Other, Bright, Q: Single;
begin
  Result := PatchPlane(R.Width, R.Height);
  if (Result.W = 0) or (Result.H = 0) then
      Exit;
  for Y := 0 to Result.H - 1 do
    for X := 0 to Result.W - 1 do
      begin
        Rd := R.PixelRed[X, Y];
        Gr := R.PixelGreen[X, Y];
        Bl := R.PixelBlue[X, Y];
        Other := Max(Gr, Bl);
        Bright := (Rd + Gr + Bl) / 3;
        { the soft denominator: at a very dark pixel the chromatic gap is mostly
          sensor noise, so it is discounted; at a bright one it is trusted }
        Q := (Rd - Other) / (24 + Bright * 0.35);
        I := Y * Result.W + X;
        Result.V[I] := Q * 100;
      end;
end;

{ separable box mean through an integral image: O(W*H) whatever the radius }
type
  PBandInt = ^TBandInt;
  TBandInt = record
    Src, Dst: PSingle;
    Sum: PDouble;
    W, H, R: Integer;
  end;

{ phase one: the row prefix.  Rows are independent, and the result is written
  without the running vertical sum so phase two can add it down each column. }
procedure BoxIntRowPrefix(const Ctx: Pointer; const B, Lo, Hi: Integer);
var
  S: PBandInt;
  X, Y, Stride: Integer;
  Acc: Double;
begin
  S := Ctx;
  Stride := S.W + 1;
  for Y := Lo to Hi - 1 do
    begin
      Acc := 0;
      S.Sum[(Y + 1) * Stride] := 0;
      for X := 0 to S.W - 1 do
        begin
          Acc := Acc + S.Src[Y * S.W + X];
          S.Sum[(Y + 1) * Stride + X + 1] := Acc;
        end;
    end;
end;

{ phase two: carry each column down.  Columns are independent; additions happen
  in the same order as the serial loop, so the table is bit for bit the same. }
procedure BoxIntColAdd(const Ctx: Pointer; const B, Lo, Hi: Integer);
var
  S: PBandInt;
  X, Y, Stride: Integer;
begin
  S := Ctx;
  Stride := S.W + 1;
  for X := Lo to Hi - 1 do
    for Y := 1 to S.H do
        S.Sum[Y * Stride + X] := S.Sum[(Y - 1) * Stride + X] + S.Sum[Y * Stride + X];
end;

procedure BoxIntWindow(const Ctx: Pointer; const B, Lo, Hi: Integer);
var
  S: PBandInt;
  X, Y, X1, Y1, X2, Y2, Stride: Integer;
  Acc, N: Double;
begin
  S := Ctx;
  Stride := S.W + 1;
  for Y := Lo to Hi - 1 do
    begin
      Y1 := Max(0, Y - S.R);
      Y2 := Min(S.H, Y + S.R + 1);
      for X := 0 to S.W - 1 do
        begin
          X1 := Max(0, X - S.R);
          X2 := Min(S.W, X + S.R + 1);
          Acc := S.Sum[Y2 * Stride + X2] - S.Sum[Y1 * Stride + X2] -
            S.Sum[Y2 * Stride + X1] + S.Sum[Y1 * Stride + X1];
          N := (X2 - X1) * (Y2 - Y1);
          S.Dst[Y * S.W + X] := Acc / N;
        end;
    end;
end;

function PatchBoxMeanIntegral(const P: TPatchPlane; const Radius: Integer): TPatchPlane;
var
  X, Y, W, H, R, X1, Y1, X2, Y2, N: Integer;
  Acc: Double;
  Sum: TArray<Double>;
  Band: TBandInt;
begin
  W := P.W;
  H := P.H;
  Result := PatchPlane(W, H);
  if (W = 0) or (H = 0) then
      Exit;
  SetLength(Sum, Int64(W + 1) * (H + 1));
  for X := 0 to W do
      Sum[X] := 0;
  R := Max(1, Radius);
  if ParRunning and (W * H > 4096) then
    begin
      Band.Src := @P.V[0];
      Band.Dst := @Result.V[0];
      Band.Sum := @Sum[0];
      Band.W := W;
      Band.H := H;
      Band.R := R;
      ParRows(H, @Band, BoxIntRowPrefix);
      ParRows(W + 1, @Band, BoxIntColAdd);
      ParRows(H, @Band, BoxIntWindow);
      Exit;
    end;
  for Y := 0 to H - 1 do
    begin
      Acc := 0;
      Sum[(Y + 1) * (W + 1)] := 0;
      for X := 0 to W - 1 do
        begin
          Acc := Acc + P.V[Y * W + X];
          Sum[(Y + 1) * (W + 1) + X + 1] := Sum[Y * (W + 1) + X + 1] + Acc;
        end;
    end;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        X1 := Max(0, X - R);
        Y1 := Max(0, Y - R);
        X2 := Min(W, X + R + 1);
        Y2 := Min(H, Y + R + 1);
        Acc := Sum[Y2 * (W + 1) + X2] - Sum[Y1 * (W + 1) + X2] -
          Sum[Y2 * (W + 1) + X1] + Sum[Y1 * (W + 1) + X1];
        N := (X2 - X1) * (Y2 - Y1);
        Result.V[Y * W + X] := Acc / N;
      end;
end;

function PatchBoxMean(const P: TPatchPlane; const Radius: Integer): TPatchPlane;
begin
  { two implementations, pick by size, because the crossover was measured:

      8192x1024 = 8.4 Mpx   integral 198-203 ms   sliding 130-146 ms  1.4-1.6x
      25 frames of 0.1-1.0 Mpx (the 463 scale bench)  integral wins by 6%

    The sliding version adds a W*H single buffer and two sequential passes; on a
    small plane that allocation is a larger share than the integral's table, and
    on a big one the table is 67 MB of Double that the cache never sees again.
    Below two megapixels the integral is the cheaper of the two. }
  if Int64(P.W) * P.H >= 2000000 then
      Result := PatchBoxMeanFast(P, Radius)
  else
      Result := PatchBoxMeanIntegral(P, Radius);
end;

type
  PBandBox = ^TBandBox;
  TBandBox = record
    Src, HS, Dst, Rx, Ry: PSingle;
    W, H, R: Integer;
  end;

{ the horizontal window sums: one row in, one row out, rows independent }
procedure BoxFastHRows(const Ctx: Pointer; const B, Lo, Hi: Integer);
var
  S: PBandBox;
  X, Y: Integer;
  V: Single;
begin
  S := Ctx;
  for Y := Lo to Hi - 1 do
    begin
      V := 0;
      for X := 0 to Min(S.W - 1, S.R) do
          V := V + S.Src[Y * S.W + X];
      S.HS[Y * S.W] := V;
      for X := 1 to S.W - 1 do
        begin
          if X + S.R <= S.W - 1 then
              V := V + S.Src[Y * S.W + X + S.R];
          if X - S.R - 1 >= 0 then
              V := V - S.Src[Y * S.W + X - S.R - 1];
          S.HS[Y * S.W + X] := V;
        end;
    end;
end;

{ the vertical carry: one column at a time, columns independent, so each band
  keeps its own single running value }
procedure BoxFastVCols(const Ctx: Pointer; const B, Lo, Hi: Integer);
var
  S: PBandBox;
  X, Y: Integer;
  V: Single;
begin
  S := Ctx;
  for X := Lo to Hi - 1 do
    begin
      V := 0;
      for Y := 0 to Min(S.H - 1, S.R) do
          V := V + S.HS[Y * S.W + X];
      S.Dst[X] := V * S.Rx[X] * S.Ry[0];
      for Y := 1 to S.H - 1 do
        begin
          if Y + S.R <= S.H - 1 then
              V := V + S.HS[(Y + S.R) * S.W + X];
          if Y - S.R - 1 >= 0 then
              V := V - S.HS[(Y - S.R - 1) * S.W + X];
          S.Dst[Y * S.W + X] := V * S.Rx[X] * S.Ry[Y];
        end;
    end;
end;

function PatchBoxMeanFast(const P: TPatchPlane; const Radius: Integer): TPatchPlane;
var
  W, H, R, X, Y, X0, X1: Integer;
  HS: TArray<Single>;
  Col, Rx, Ry: TArray<Single>;
  S: Single;
  Band: TBandBox;
begin
  { the same box mean as PatchBoxMean, without the integral image.

    The integral is O(1) per pixel in theory and 172 ms per 8.4 Mpx in practice:
    a Double table of (W+1)*(H+1) is 67 MB, every pixel reads four of those
    doubles at random and divides once, and none of it vectorises.  A sliding
    sum does the same arithmetic with one add and one subtract per pixel over
    two sequential passes, and the division becomes a multiply by two
    reciprocals that are constant per column and per row.

    Same window, same borders, same answer; only the order of the additions
    differs, so the last bits move.  The bench compares both planes. }
  W := P.W;
  H := P.H;
  Result := PatchPlane(W, H);
  if (W = 0) or (H = 0) then
      Exit;
  R := Max(1, Radius);
  SetLength(Rx, W);
  SetLength(Ry, H);
  for X := 0 to W - 1 do
    begin
      X0 := Max(0, X - R);
      X1 := Min(W - 1, X + R);
      Rx[X] := 1.0 / (X1 - X0 + 1);
    end;
  for Y := 0 to H - 1 do
    begin
      X0 := Max(0, Y - R);
      X1 := Min(H - 1, Y + R);
      Ry[Y] := 1.0 / (X1 - X0 + 1);
    end;

  { horizontal window sums, one row at a time }
  SetLength(HS, W * H);
  if ParRunning and (W * H > 4096) then
    begin
      Band.Src := @P.V[0];
      Band.HS := @HS[0];
      Band.Dst := @Result.V[0];
      Band.Rx := @Rx[0];
      Band.Ry := @Ry[0];
      Band.W := W;
      Band.H := H;
      Band.R := R;
      ParRows(H, @Band, BoxFastHRows);
      ParRows(W, @Band, BoxFastVCols);
      Exit;
    end;

  for Y := 0 to H - 1 do
    begin
      S := 0;
      for X := 0 to Min(W - 1, R) do
          S := S + P.V[Y * W + X];
      HS[Y * W] := S;
      for X := 1 to W - 1 do
        begin
          if X + R <= W - 1 then
              S := S + P.V[Y * W + X + R];
          if X - R - 1 >= 0 then
              S := S - P.V[Y * W + X - R - 1];
          HS[Y * W + X] := S;
        end;
    end;

  { vertical window sums, carried down the image one row at a time so the
    access stays sequential in HS }
  SetLength(Col, W);
  for X := 0 to W - 1 do
    begin
      S := 0;
      for Y := 0 to Min(H - 1, R) do
          S := S + HS[Y * W + X];
      Col[X] := S;
      Result.V[X] := S * Rx[X] * Ry[0];
    end;
  for Y := 1 to H - 1 do
    for X := 0 to W - 1 do
      begin
        if Y + R <= H - 1 then
            Col[X] := Col[X] + HS[(Y + R) * W + X];
        if Y - R - 1 >= 0 then
            Col[X] := Col[X] - HS[(Y - R - 1) * W + X];
        Result.V[Y * W + X] := Col[X] * Rx[X] * Ry[Y];
      end;
end;

{ a ratio plane: the numerator over a local mean of a reference plane.
  This is what lets a chromaticity measure survive a lamp gradient - the
  denominator carries the illumination, the numerator carries the paint. }
function PatchDivide(const Num, Den: TPatchPlane): TPatchPlane;
var
  I: Integer;
  D: Single;
begin
  if (Num.W <> Den.W) or (Num.H <> Den.H) then
    begin
      Result := PatchPlane(Num.W, Num.H);
      for I := 0 to High(Result.V) do
          Result.V[I] := 0;
      Exit;
    end;
  Result := PatchPlane(Num.W, Num.H);
  for I := 0 to High(Num.V) do
    begin
      D := Den.V[I];
      if D < 1 then
          D := 1;
      Result.V[I] := Num.V[I] / D;
    end;
end;

function PatchLocalNorm(const P: TPatchPlane; const Radius: Integer): TPatchPlane;
var
  Mean: TPatchPlane;
  I: Integer;
  M: Single;
begin
  Mean := PatchBoxMean(P, Radius);
  Result := PatchPlane(P.W, P.H);
  for I := 0 to High(P.V) do
    begin
      M := Mean.V[I];
      if M < 0.5 then
          M := 0.5;
      Result.V[I] := P.V[I] / M;
    end;
end;

function PatchPercentile(const P: TPatchPlane; const Q: Double): Single;
var
  Tmp: TArray<Single>;
  I, K: Integer;
begin
  Result := 0;
  if Length(P.V) = 0 then
      Exit;
  Tmp := Copy(P.V);
  PatchSortSingles(Tmp);
  K := Round(EnsureRange(Q, 0, 1) * (Length(Tmp) - 1));
  I := EnsureRange(K, 0, High(Tmp));
  Result := Tmp[I];
end;

procedure PatchBlur(var P: TPatchPlane; const Radius: Integer);
begin
  if Radius <= 0 then
      Exit;
  P := PatchBoxMean(P, Radius);
end;

function PatchOtsu(const P: TPatchPlane; const Lo, Hi: Single): Single;
const
  Bins = 64;
var
  Hist: array[0..Bins - 1] of Double;
  I, B, BestBin: Integer;
  Span, Scale, Sum, SumB, WtB, WtF, MuB, MuF, VarB, BestVar: Double;
begin
  Result := Lo;
  if (Length(P.V) = 0) or (Hi <= Lo) then
      Exit;
  FillChar(Hist, SizeOf(Hist), 0);
  Span := Hi - Lo;
  Scale := Bins / Span;
  for I := 0 to High(P.V) do
    begin
      B := Trunc((P.V[I] - Lo) * Scale);
      if B < 0 then
          B := 0;
      if B > Bins - 1 then
          B := Bins - 1;
      Hist[B] := Hist[B] + 1;
    end;
  Sum := 0;
  for B := 0 to Bins - 1 do
      Sum := Sum + Hist[B] * (Lo + (B + 0.5) / Scale);
  SumB := 0;
  WtB := 0;
  BestVar := -1;
  BestBin := 0;
  for B := 0 to Bins - 2 do
    begin
      WtB := WtB + Hist[B];
      SumB := SumB + Hist[B] * (Lo + (B + 0.5) / Scale);
      WtF := Length(P.V) - WtB;
      if (WtB < 1) or (WtF < 1) then
          Continue;
      MuB := SumB / WtB;
      MuF := (Sum - SumB) / WtF;
      VarB := WtB * WtF * Sqr(MuB - MuF);
      if VarB > BestVar then
        begin
          BestVar := VarB;
          BestBin := B;
        end;
    end;
  Result := Lo + (BestBin + 1) / Scale;
end;

function PatchThreshold(const P: TPatchPlane; const T: Single): TPatchMask;
var
  I: Integer;
begin
  Result := PatchMask(P.W, P.H);
  for I := 0 to High(P.V) do
      Result.On_[I] := P.V[I] >= T;
end;

function PatchCount(const M: TPatchMask): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(M.On_) do
      if M.On_[I] then
          Inc(Result);
end;

procedure ErodeDilate(var M: TPatchMask; const Radius: Integer; const Grow: Boolean);
var
  Src: TArray<Boolean>;
  X, Y, Dx, Dy, X1, Y1: Integer;
  Hit: Boolean;
begin
  if Radius <= 0 then
      Exit;
  Src := Copy(M.On_);
  for Y := 0 to M.H - 1 do
    for X := 0 to M.W - 1 do
      begin
        if Grow then
          begin
            Hit := False;
            for Dy := -Radius to Radius do
              for Dx := -Radius to Radius do
                begin
                  X1 := X + Dx;
                  Y1 := Y + Dy;
                  if (X1 < 0) or (Y1 < 0) or (X1 >= M.W) or (Y1 >= M.H) then
                      Continue;
                  if Src[Y1 * M.W + X1] then
                    begin
                      Hit := True;
                      Break;
                    end;
                  if Hit then
                      Break;
                end;
            M.On_[Y * M.W + X] := Hit;
          end
        else
          begin
            Hit := True;
            for Dy := -Radius to Radius do
              for Dx := -Radius to Radius do
                begin
                  X1 := X + Dx;
                  Y1 := Y + Dy;
                  if (X1 < 0) or (Y1 < 0) or (X1 >= M.W) or (Y1 >= M.H) then
                      Continue;
                  if not Src[Y1 * M.W + X1] then
                    begin
                      Hit := False;
                      Break;
                    end;
                  if not Hit then
                      Break;
                end;
            M.On_[Y * M.W + X] := Hit;
          end;
      end;
end;

procedure PatchOpen(var M: TPatchMask; const Radius: Integer);
begin
  ErodeDilate(M, Radius, False);
  ErodeDilate(M, Radius, True);
end;

procedure PatchClose(var M: TPatchMask; const Radius: Integer);
begin
  ErodeDilate(M, Radius, True);
  ErodeDilate(M, Radius, False);
end;

{ keep only the largest connected component, dropping everything under MinArea }
procedure PatchKeepBig(var M: TPatchMask; const MinArea: Integer);
var
  Label_: TArray<Integer>;
  Stack: TArray<Integer>;
  I, X, Y, Sp, Cur, Cur0, BestLab, BestArea, Area: Integer;
  N: Integer;
begin
  N := M.W * M.H;
  if N = 0 then
      Exit;
  SetLength(Label_, N);
  SetLength(Stack, N);
  BestLab := 0;
  BestArea := 0;
  Cur := 0;
  for I := 0 to N - 1 do
      if M.On_[I] and (Label_[I] = 0) then
        begin
          Inc(Cur);
          Sp := 0;
          Stack[Sp] := I;
          Inc(Sp);
          Label_[I] := Cur;
          Area := 0;
          while Sp > 0 do
            begin
              Dec(Sp);
              Cur0 := Stack[Sp];
              Inc(Area);
              X := Cur0 mod M.W;
              Y := Cur0 div M.W;
              if (X > 0) and M.On_[Cur0 - 1] and (Label_[Cur0 - 1] = 0) then
                begin
                  Label_[Cur0 - 1] := Cur;
                  Stack[Sp] := Cur0 - 1;
                  Inc(Sp);
                end;
              if (X < M.W - 1) and M.On_[Cur0 + 1] and (Label_[Cur0 + 1] = 0) then
                begin
                  Label_[Cur0 + 1] := Cur;
                  Stack[Sp] := Cur0 + 1;
                  Inc(Sp);
                end;
              if (Y > 0) and M.On_[Cur0 - M.W] and (Label_[Cur0 - M.W] = 0) then
                begin
                  Label_[Cur0 - M.W] := Cur;
                  Stack[Sp] := Cur0 - M.W;
                  Inc(Sp);
                end;
              if (Y < M.H - 1) and M.On_[Cur0 + M.W] and (Label_[Cur0 + M.W] = 0) then
                begin
                  Label_[Cur0 + M.W] := Cur;
                  Stack[Sp] := Cur0 + M.W;
                  Inc(Sp);
                end;
            end;
          if Area > BestArea then
            begin
              BestArea := Area;
              BestLab := Cur;
            end;
        end;
  if BestArea < MinArea then
    begin
      FillChar(M.On_[0], Length(M.On_) * SizeOf(Boolean), 0);
      Exit;
    end;
  for I := 0 to N - 1 do
      if Label_[I] <> BestLab then
          M.On_[I] := False;
end;

function PatchMoments(const M: TPatchMask): TPatchMoments;
var
  X, Y, N: Integer;
  Sx, Sy, Sxx, Syy, Sxy, A, D, T1, T2, Lam1, Lam2: Double;
  MinX, MinY, MaxX, MaxY: Integer;
begin
  Result := Default(TPatchMoments);
  N := PatchCount(M);
  Result.Area := N;
  if N = 0 then
      Exit;
  MinX := M.W;
  MinY := M.H;
  MaxX := -1;
  MaxY := -1;
  Sx := 0;
  Sy := 0;
  for Y := 0 to M.H - 1 do
    for X := 0 to M.W - 1 do
      if M.On_[Y * M.W + X] then
        begin
          Sx := Sx + X;
          Sy := Sy + Y;
          if X < MinX then
              MinX := X;
          if Y < MinY then
              MinY := Y;
          if X > MaxX then
              MaxX := X;
          if Y > MaxY then
              MaxY := Y;
        end;
  Result.Cx := Sx / N;
  Result.Cy := Sy / N;
  Sxx := 0;
  Syy := 0;
  Sxy := 0;
  for Y := 0 to M.H - 1 do
    for X := 0 to M.W - 1 do
      if M.On_[Y * M.W + X] then
        begin
          D := X - Result.Cx;
          A := Y - Result.Cy;
          Sxx := Sxx + D * D;
          Syy := Syy + A * A;
          Sxy := Sxy + D * A;
        end;
  Sxx := Sxx / N;
  Syy := Syy / N;
  Sxy := Sxy / N;
  Result.Sxx := Sxx;
  Result.Syy := Syy;
  Result.Sxy := Sxy;
  { eigenvalues of the covariance: the equivalent ellipse }
  T1 := (Sxx + Syy) / 2;
  T2 := Sqrt(Sqr((Sxx - Syy) / 2) + Sqr(Sxy));
  Lam1 := T1 + T2;
  Lam2 := T1 - T2;
  if Lam2 < 0 then
      Lam2 := 0;
  { a uniformly filled ellipse has lambda = a^2 / 4 }
  Result.Major := 2 * Sqrt(Max(0, Lam1));
  Result.Minor := 2 * Sqrt(Max(0, Lam2));
  Result.AngleDeg := 0.5 * ArcTan2(2 * Sxy, (Sxx - Syy)) * 180 / Pi;
  Result.BoxW := MaxX - MinX + 1;
  Result.BoxH := MaxY - MinY + 1;
  if (Result.BoxW > 0) and (Result.BoxH > 0) then
      Result.Fill := N / (Result.BoxW * Result.BoxH);
end;

function PatchGridShare(const M: TPatchMask; const X1, Y1, X2, Y2: Integer;
  const Cols, Rows: Integer; out Share: TArray<Double>): Boolean;
var
  C, R, X, Y, Xa, Ya, Xb, Yb, Cells_, On_: Integer;
  Ix1, Iy1, Ix2, Iy2: Integer;
begin
  Result := False;
  SetLength(Share, Max(0, Cols * Rows));
  if (Cols < 1) or (Rows < 1) or (M.W = 0) then
      Exit;
  Ix1 := EnsureRange(X1, 0, M.W);
  Ix2 := EnsureRange(X2, 0, M.W);
  Iy1 := EnsureRange(Y1, 0, M.H);
  Iy2 := EnsureRange(Y2, 0, M.H);
  if (Ix2 <= Ix1) or (Iy2 <= Iy1) then
      Exit;
  for R := 0 to Rows - 1 do
    for C := 0 to Cols - 1 do
      begin
        Xa := Ix1 + (Ix2 - Ix1) * C div Cols;
        Xb := Ix1 + (Ix2 - Ix1) * (C + 1) div Cols;
        Ya := Iy1 + (Iy2 - Iy1) * R div Rows;
        Yb := Iy1 + (Iy2 - Iy1) * (R + 1) div Rows;
        On_ := 0;
        Cells_ := Max(1, (Xb - Xa) * (Yb - Ya));
        for Y := Ya to Yb - 1 do
          for X := Xa to Xb - 1 do
              if M.On_[Y * M.W + X] then
                  Inc(On_);
        Share[R * Cols + C] := On_ / Cells_;
      end;
  Result := True;
end;

function PatchSpan95(const M: TPatchMask; const Horizontal: Boolean): Double;
var
  Proj: TArray<Integer>;
  I, N, Acc, Total, Lo, Hi: Integer;
  Lim: Integer;
begin
  Result := 0;
  N := PatchCount(M);
  if N = 0 then
      Exit;
  if Horizontal then
      SetLength(Proj, M.W)
  else
      SetLength(Proj, M.H);
  for I := 0 to High(Proj) do
      Proj[I] := 0;
  if Horizontal then
    begin
      for I := 0 to High(M.On_) do
          if M.On_[I] then
              Inc(Proj[I mod M.W]);
    end
  else
    begin
      for I := 0 to High(M.On_) do
          if M.On_[I] then
              Inc(Proj[I div M.W]);
    end;
  Lim := Round(N * 0.05);
  Acc := 0;
  Lo := 0;
  for I := 0 to High(Proj) do
    begin
      Acc := Acc + Proj[I];
      if Acc > Lim then
        begin
          Lo := I;
          Break;
        end;
    end;
  Total := N;
  Acc := 0;
  Hi := High(Proj);
  for I := High(Proj) downto 0 do
    begin
      Acc := Acc + Proj[I];
      if Acc > Total - Lim then
        begin
          Hi := I;
          Break;
        end;
    end;
  Result := Hi - Lo + 1;
end;

end.
