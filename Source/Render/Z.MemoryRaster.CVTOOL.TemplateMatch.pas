{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : template matching (ported from upstream).            * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/templmatch.cpp                          * }
{ * (matchTemplateMaskImpl / crossCorr).                                         * }
{ *                                                                              * }
{ * Reproduced semantics                                                         * }
{ *   - Result size is (W-w+1) x (H-h+1); position (x,y) is the top-left of the  * }
{ *     window under the template.                                               * }
{ *   - All six public methods: SQDIFF, SQDIFF_NORMED, CCORR, CCORR_NORMED,      * }
{ *     CCOEFF, CCOEFF_NORMED.                                                   * }
{ *   - CCOEFF numerator is   sum(T*I) - mean(T)*sum(I)                          * }
{ *   - SQDIFF numerator is   sum(I^2) - 2*sum(T*I) + sum(T^2)                   * }
{ *   - NORMED denominator:   sqrt(sum(I^2) - sum(I)^2/N) * sqrt(sum(T^2))       * }
{ *     for CCORR_NORMED / SQDIFF_NORMED, and                                    * }
{ *                           sqrt(sum(I^2) - sum(I)^2/N) * sqrt((T-mT)^2)       * }
{ *     for CCOEFF_NORMED.                                                       * }
{ *   - The final guard is copied verbatim (templmatch.cpp lines 1012-1023):     * }
{ *     |num| < t -> num/t ; |num| < 1.125*t -> sign(num) ; otherwise 0 (or 1    * }
{ *     for SQDIFF_NORMED). This is not decoration: it is what turns             * }
{ *     degenerate flat windows into the values upstream reports.                * }
{ *   - A zero variance template under CCOEFF_NORMED fills the whole result      * }
{ *     with 1.0 (templmatch.cpp lines 936-940).                                 * }
{ *                                                                              * }
{ * Complexity (changed 2026-11)                                                 * }
{ *   - The correlation term is now computed by a radix-2 FFT, which is          * }
{ *     O(PW*PH*log(PW*PH)) per method instead of O(W*H*w*h). A 150x150         * }
{ *     template on a 720x540 plate used to need 5.0e9 multiply-adds per call   * }
{ *     (around 50 s in Release/Win32) and now needs roughly 0.1 s.             * }
{ *   - The window sums (sum I, sum I^2) stay exact Int64 and are maintained     * }
{ *     with a sliding column accumulator, so they cost O(W) per row.           * }
{ *   - All score assembly still goes through the same guard block, so the      * }
{ *     numbers did not change, only the way sum(T*I) is obtained.              * }
{ *   - MatchTemplatePlaneReference keeps the original triple loop verbatim     * }
{ *     and is public on purpose: it is the oracle the FFT path is verified     * }
{ *     against (see the probe in X:\Render\cvtool_test).                       * }
{ *   - When the padded FFT would exceed CVTOOLTemplateMatchMaxFFTPoints        * }
{ *     points (memory guard, default 4194304 = 32 MB per complex plane pair),  * }
{ *     the entry point falls back to the reference loop and sets               * }
{ *     CVTOOLTemplateMatchLastUsedFFT to False, so callers can tell.           * }
{ *   - Alpha is ignored: matching runs on a single grey plane, like upstream's  * }
{ *     single channel matchTemplate.                                            * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.TemplateMatch;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster, Z.MemoryRaster.CVTOOL.Base;

type
  TCVTOOLTemplateMatchMethod = (tmSQDIFF, tmSQDIFFNormed, tmCCORR, tmCCORRNormed,
    tmCCOEFF, tmCCOEFFNormed);

  TCVTOOLMatch = record
    X: Integer;
    Y: Integer;
    Score: Single;
  end;

  TCVTOOLMatchList = array of TCVTOOLMatch;

function CVTOOLTMMIsNormed(const Method: TCVTOOLTemplateMatchMethod): Boolean;
function CVTOOLTMMIsSQDIFF(const Method: TCVTOOLTemplateMatchMethod): Boolean;
function CVTOOLTMMIsCCOEFF(const Method: TCVTOOLTemplateMatchMethod): Boolean;

{ Opt-in diagnostics: when True every call dumps the template statistics and
  the normalisation inputs of the first result position to stdout. Kept in the
  unit on purpose -- a silent numeric mismatch is far more expensive than a
  verbose switch. }
var
  CVTOOLTemplateMatchDebug: Boolean = False;

{ Upper bound on the padded FFT area. Beyond it the entry point uses the
  reference loop instead of allocating hundreds of megabytes; the flag below
  reports which path actually ran. }
var
  CVTOOLTemplateMatchMaxFFTPoints: Integer = 4194304;
  CVTOOLTemplateMatchLastUsedFFT: Boolean = False;

{ FFT accelerated entry point: O(PW*PH*log(PW*PH)) per method. Both planes
  must be non empty and Templ must not be larger than Main; a larger template
  raises EArgumentException (upstream asserts as well). }
function MatchTemplatePlane(const Main, Templ: TRasterPlane8;
  const Method: TCVTOOLTemplateMatchMethod): TCVTOOLFloatMap;

{ Exactly the same result, computed by the original O(W*H*w*h) triple loop in
  exact Int64 arithmetic. Slow by design; kept as the verification oracle. }
function MatchTemplatePlaneReference(const Main, Templ: TRasterPlane8;
  const Method: TCVTOOLTemplateMatchMethod): TCVTOOLFloatMap;

function MatchTemplateRaster(const Main, Templ: TMRaster;
  const Method: TCVTOOLTemplateMatchMethod;
  const GrayMode: TCVTOOLGrayMode = gmAverage): TCVTOOLFloatMap;

{ Best score position. SQDIFF and SQDIFF_NORMED want the minimum, every other
  method wants the maximum. Returns False when the result map is empty.
  Ties keep the first position in raster order, so the result is deterministic. }
function CVTOOLBestMatch(const Surface: TCVTOOLFloatMap;
  const Method: TCVTOOLTemplateMatchMethod;
  out Match: TCVTOOLMatch): Boolean;

{ Every position whose score passes the threshold, after a suppression pass that
  keeps only local extrema inside a (2*Radius+1)^2 neighbourhood. Useful for
  "find all instances" workflows; upstream has no direct equivalent (it ships
  minMaxLoc only), the semantics are documented here instead. }
function CVTOOLFindMatches(const Surface: TCVTOOLFloatMap;
  const Method: TCVTOOLTemplateMatchMethod;
  const Threshold: Single; const Radius: Integer = 1;
  const MaxCount: Integer = 32): TCVTOOLMatchList;

{ Draws the rectangle of a match. Coordinates are inclusive. }
procedure DrawMatchRect(const Dst: TMRaster; const X, Y, W, H: Integer;
  const Color_: TRColor);

implementation

type
  { Allows indexed access through the row pointer returned by
    TCVTOOLFloatMap.ScanLine without a per pixel property call. The index range
    must be the widest legal one: Delphi compiles with range checks ON by
    default, and an 'array[0..0]' declaration raised ERangeError on the second
    pixel even though only the base pointer matters. }
  TCVTOOLSingleRow = array [0 .. MaxInt div SizeOf(Single) - 1] of Single;
  PCVTOOLSingleRow = ^TCVTOOLSingleRow;
  { Same trick for the FFT buffers.  Indexing a typed pointer with the bracket
    form needs the POINTERMATH compiler switch in Delphi, and turning that on
    unit wide would change the meaning of every existing pointer expression in
    this file; a pointer to a widest possible array type indexes the same
    memory without any switch. }
  TCVTOOLDoubleRow = array [0 .. MaxInt div SizeOf(Double) - 1] of Double;
  PCVTOOLDoubleRow = ^TCVTOOLDoubleRow;
  TCVTOOLDoublePlane = array of Double;

  { Template statistics are independent of the window, so both entry points
    compute them once and share the same record. }
  TCVTOOLTemplStats = record
    N: Integer;
    Sum: Int64;
    Sum2: Int64;
    MeanT: Double;
    VarT: Double;
    TemplNorm: Double;
    TemplSum2: Double;
    { CCOEFF_NORMED with a constant template: upstream fills the map with 1. }
    ZeroVarNormedCCOEFF: Boolean;
  end;

const
  { DBL_EPSILON is not available in every compilation mode, so the exact value
    of 2^-52 is written out. }
  CVTOOL_DBL_EPSILON = 2.220446049250313e-16;
  FLT_EPS = 1.1920929e-7;

function CVTOOLTMMIsNormed(const Method: TCVTOOLTemplateMatchMethod): Boolean;
begin
  Result := Method in [tmSQDIFFNormed, tmCCORRNormed, tmCCOEFFNormed];
end;

function CVTOOLTMMIsSQDIFF(const Method: TCVTOOLTemplateMatchMethod): Boolean;
begin
  Result := Method in [tmSQDIFF, tmSQDIFFNormed];
end;

function CVTOOLTMMIsCCOEFF(const Method: TCVTOOLTemplateMatchMethod): Boolean;
begin
  Result := Method in [tmCCOEFF, tmCCOEFFNormed];
end;

function ComputeTemplStats(const Templ: TRasterPlane8;
  const Method: TCVTOOLTemplateMatchMethod): TCVTOOLTemplStats;
var
  i, j: Integer;
  Line: PByte;
begin
  Result.N := Templ.Width * Templ.Height;
  Result.Sum := 0;
  Result.Sum2 := 0;
  { Template statistics are independent of the window, so they are computed once
    in exact integer arithmetic. }
  for j := 0 to Templ.Height - 1 do
    begin
      Line := Templ.ScanLine[j];
      for i := 0 to Templ.Width - 1 do
        begin
          Result.Sum := Result.Sum + PByteBuffer(Line)[i];
          Result.Sum2 := Result.Sum2 + Int64(PByteBuffer(Line)[i]) * PByteBuffer(Line)[i];
        end;
    end;

  Result.MeanT := Result.Sum / Result.N;
  { Force floating point with '* 1.0' instead of a Double() type cast. Under
    FPC 3.2.2 in DELPHI mode 'Double(Int64Variable)' evaluates to 0 without a
    single warning (probe_expr.pas demonstrates it), which silently zeroed this
    variance and every normalised score derived from it. }
  Result.VarT := Result.Sum2 - (Result.Sum * 1.0) * Result.Sum / Result.N;
  { A tiny negative variance can only come from floating point cancellation of
    exact integers, so clamping it is safe. }
  if Result.VarT < 0 then
      Result.VarT := 0;

  Result.TemplNorm := 0;
  Result.ZeroVarNormedCCOEFF := False;
  if CVTOOLTMMIsCCOEFF(Method) then
    begin
      if Result.VarT < CVTOOL_DBL_EPSILON then
        begin
          if Method = tmCCOEFFNormed then
            begin
              { upstream: a constant template has no correlation with anything,
                every position is reported as 1. }
              Result.ZeroVarNormedCCOEFF := True;
              Exit;
            end
          else
              Result.TemplNorm := 0;   { CCOEFF uses no denominator }
        end
      else
          Result.TemplNorm := Sqrt(Result.VarT);
    end
  else
    begin
      { numType != 1: upstream moves the mean into the "sum of squares", which
        makes templNorm the plain sqrt(sum(T^2)). }
      Result.TemplNorm := Sqrt(Result.Sum2 * 1.0);
    end;
  Result.TemplSum2 := Result.Sum2;
end;

{ Single place where the numerator and the upstream guard block are applied.
  Both the FFT path and the reference loop call this, so a change to the
  semantics cannot drift between them. }
function WindowScore(const Method: TCVTOOLTemplateMatchMethod;
  const CCorr: Int64; const WndSum, WndSum2: Double;
  const Stats: TCVTOOLTemplStats;
  out NumBefore, Diff2, TDen: Double): Double;
var
  Num: Double;
begin
  if CVTOOLTMMIsCCOEFF(Method) then
      Num := CCorr - Stats.MeanT * WndSum
  else if CVTOOLTMMIsSQDIFF(Method) then
      Num := WndSum2 - 2 * CCorr + Stats.TemplSum2
  else
      Num := CCorr;

  if CVTOOLTMMIsSQDIFF(Method) and (Num < 0) then
      Num := 0;   { upstream: num = MAX(num, 0.) for SQDIFF }
  NumBefore := Num;

  Diff2 := 0;
  TDen := 0;
  if CVTOOLTMMIsNormed(Method) then
    begin
      { wndMean2 is only non zero for CCOEFF, where it is sum(I)^2/N. }
      if CVTOOLTMMIsCCOEFF(Method) then
          Diff2 := Max(WndSum2 - (WndSum * WndSum) / Stats.N, 0)
      else
          Diff2 := Max(WndSum2, 0);

      if Diff2 <= Min(0.5, 10 * FLT_EPS * WndSum2) then
          TDen := 0
      else
          TDen := Sqrt(Diff2) * Stats.TemplNorm;

      if Abs(Num) < TDen then
          Num := Num / TDen
      else if Abs(Num) < TDen * 1.125 then
        begin
          if Num > 0 then
              Num := 1
          else
              Num := -1;
        end
      else if Method = tmSQDIFFNormed then
          Num := 1
      else
          Num := 0;
    end;
  Result := Num;
end;

{ ---------------------------------------------------------------- FFT core }

function NextPow2(const V: Integer): Integer;
begin
  Result := 1;
  while Result < V do
      Result := Result shl 1;
end;

{ Builds the master twiddle table for a transform of size N: entry i is
  cos(2*Pi*i/N) and the signed sin. A stage of length Len needs the factors of
  index K*N/Len, so one table serves every stage of one size, which is what
  makes the per call trigonometric cost negligible instead of N*log(N) calls. }
procedure BuildTwiddles(const N: Integer; const Inverse: Boolean;
  out TWRe, TWIm: TCVTOOLDoublePlane);
var
  I: Integer;
  Angle: Double;
begin
  { A transform of size one needs no twiddles, but the caller still forms
    @TWRe[0] / @TWIm[0] for the FFT1DContiguous arguments. Delphi 64 bit
    range-checks that index and raises ERangeError on a zero length dynamic
    array, so the table always owns at least one element. }
  SetLength(TWRe, Max(1, N shr 1));
  SetLength(TWIm, Max(1, N shr 1));
  for I := 0 to (N shr 1) - 1 do
    begin
      Angle := 2 * Pi * I / N;
      TWRe[I] := Cos(Angle);
      if Inverse then
          TWIm[I] := Sin(Angle)
      else
          TWIm[I] := -Sin(Angle);
    end;
end;

{ In place radix-2 decimation in time FFT on N complex points starting at
  Base, contiguous in both arrays. TWRe/TWIm are the master tables produced by
  BuildTwiddles for this N. }
procedure FFT1DContiguous(const Re, Im: PCVTOOLDoubleRow; const Base, N: Integer;
  const TWRe, TWIm: PCVTOOLDoubleRow; const Inverse: Boolean);
var
  I, J, K, Len, Half, P, Q, Bit, Step: Integer;
  TR, TI: Double;
  XR, XI, YR, YI, WRe, WIm: Double;
begin
  if N <= 1 then
      Exit;

  { Bit reversal permutation. Standard incremental counter, no reverse() call. }
  J := 0;
  for I := 1 to N - 1 do
    begin
      Bit := N shr 1;
      while (J and Bit) <> 0 do
        begin
          J := J xor Bit;
          Bit := Bit shr 1;
        end;
      J := J xor Bit;
      if I < J then
        begin
          TR := Re^[Base + I];
          TI := Im^[Base + I];
          Re^[Base + I] := Re^[Base + J];
          Im^[Base + I] := Im^[Base + J];
          Re^[Base + J] := TR;
          Im^[Base + J] := TI;
        end;
    end;

  Len := 2;
  while Len <= N do
    begin
      Half := Len shr 1;
      Step := N div Len;
      P := 0;
      while P < N do
        begin
          for K := 0 to Half - 1 do
            begin
              Q := Base + P + K;
              WRe := TWRe^[K * Step];
              WIm := TWIm^[K * Step];
              XR := Re^[Q];
              XI := Im^[Q];
              YR := Re^[Q + Half];
              YI := Im^[Q + Half];
              TR := YR * WRe - YI * WIm;
              TI := YR * WIm + YI * WRe;
              Re^[Q] := XR + TR;
              Im^[Q] := XI + TI;
              Re^[Q + Half] := XR - TR;
              Im^[Q + Half] := XI - TI;
            end;
          P := P + Len;
        end;
      Len := Len shl 1;
    end;
end;

{ 2D transform of a PW x PH complex plane stored row major. Rows are transformed
  in place; columns are gathered into a contiguous scratch buffer first, because
  a strided pass over 8 KB apart addresses turns every butterfly into two
  cache misses and dominated the whole cost in the first version of this patch. }
procedure FFT2D(const Re, Im: PCVTOOLDoubleRow; const PW, PH: Integer;
  const Inverse: Boolean);
var
  X, Y: Integer;
  ColRe, ColIm, TWReW, TWImW, TWReH, TWImH: TCVTOOLDoublePlane;
begin
  { Two sizes are involved, one for the rows and one for the columns; both
    tables are built once here rather than once per line. }
  BuildTwiddles(PW, Inverse, TWReW, TWImW);
  BuildTwiddles(PH, Inverse, TWReH, TWImH);

  for Y := 0 to PH - 1 do
      FFT1DContiguous(Re, Im, Y * PW, PW,
        PCVTOOLDoubleRow(@TWReW[0]), PCVTOOLDoubleRow(@TWImW[0]), Inverse);

  SetLength(ColRe, PH);
  SetLength(ColIm, PH);
  for X := 0 to PW - 1 do
    begin
      for Y := 0 to PH - 1 do
        begin
          ColRe[Y] := Re^[Y * PW + X];
          ColIm[Y] := Im^[Y * PW + X];
        end;
      FFT1DContiguous(PCVTOOLDoubleRow(@ColRe[0]), PCVTOOLDoubleRow(@ColIm[0]), 0, PH,
        PCVTOOLDoubleRow(@TWReH[0]), PCVTOOLDoubleRow(@TWImH[0]), Inverse);
      for Y := 0 to PH - 1 do
        begin
          Re^[Y * PW + X] := ColRe[Y];
          Im^[Y * PW + X] := ColIm[Y];
        end;
    end;
end;

{ ------------------------------------------------------- reference (oracle) }

function MatchTemplatePlaneReference(const Main, Templ: TRasterPlane8;
  const Method: TCVTOOLTemplateMatchMethod): TCVTOOLFloatMap;
var
  W, H, TW, TH, RW, RH, x, y, i, j: Integer;
  Stats: TCVTOOLTemplStats;
  WndSum, WndSum2, CCorr: Int64;
  Num, NumBefore, Diff2, TDen: Double;
  MainLine, TemplLine: PByte;
  OutLine: PSingle;
begin
  Result := TCVTOOLFloatMap.Create;
  if (Main = nil) or (Templ = nil) or Main.IsEmpty or Templ.IsEmpty then
      Exit;

  W := Main.Width;
  H := Main.Height;
  TW := Templ.Width;
  TH := Templ.Height;
  if (TW > W) or (TH > H) then
      raise EArgumentException.Create('MatchTemplate: template is larger than the image');

  Stats := ComputeTemplStats(Templ, Method);
  RW := W - TW + 1;
  RH := H - TH + 1;

  if Stats.ZeroVarNormedCCOEFF then
    begin
      Result.SetSize(RW, RH, 1);
      Exit;
    end;

  if CVTOOLTemplateMatchDebug then
      Writeln(Format('  [tm/ref] method=%d tw=%d th=%d n=%d sumT=%d sumT2=%d meanT=%.6f varT=%.6f templNorm=%.6f',
        [Ord(Method), TW, TH, Stats.N, Stats.Sum, Stats.Sum2, Stats.MeanT,
        Stats.VarT, Stats.TemplNorm]));

  Result.SetSize(RW, RH, 0);

  for y := 0 to RH - 1 do
    begin
      OutLine := Result.ScanLine[y];
      for x := 0 to RW - 1 do
        begin
          WndSum := 0;
          WndSum2 := 0;
          CCorr := 0;
          for j := 0 to TH - 1 do
            begin
              MainLine := Main.ScanLine[y + j];
              TemplLine := Templ.ScanLine[j];
              for i := 0 to TW - 1 do
                begin
                  WndSum := WndSum + PByteBuffer(MainLine)[x + i];
                  WndSum2 := WndSum2 + Int64(PByteBuffer(MainLine)[x + i]) * PByteBuffer(MainLine)[x + i];
                  CCorr := CCorr + Int64(PByteBuffer(MainLine)[x + i]) * PByteBuffer(TemplLine)[i];
                end;
            end;
          Num := WindowScore(Method, CCorr, WndSum, WndSum2, Stats,
            NumBefore, Diff2, TDen);
          PCVTOOLSingleRow(OutLine)^[x] := Num;
          if CVTOOLTemplateMatchDebug and (x = 0) and (y = 0) then
              Writeln(Format('  [tm/ref] at 0,0 wndSum=%d wndSum2=%d ccorr=%d numBefore=%.6f diff2=%.6f tden=%.6f out=%.6f',
                [WndSum, WndSum2, CCorr, NumBefore, Diff2, TDen, Num]));
        end;
    end;
end;

{ ----------------------------------------------------------------- FFT path }

function MatchTemplatePlane(const Main, Templ: TRasterPlane8;
  const Method: TCVTOOLTemplateMatchMethod): TCVTOOLFloatMap;
var
  W, H, TW, TH, RW, RH, PW, PH, P, x, y, i, j: Integer;
  Stats: TCVTOOLTemplStats;
  MRe, MIm, TRe, TIm, WRe, WIm: TCVTOOLDoublePlane;
  ColSum, ColSum2, RowSum, RowSum2: array of Int64;
  Line: PByte;
  CCorr: Int64;
  WndSum, WndSum2, WSum, WSum2, Num, NumBefore, Diff2, TDen, Inv: Double;
  OutLine: PSingle;
begin
  Result := TCVTOOLFloatMap.Create;
  if (Main = nil) or (Templ = nil) or Main.IsEmpty or Templ.IsEmpty then
      Exit;

  W := Main.Width;
  H := Main.Height;
  TW := Templ.Width;
  TH := Templ.Height;
  if (TW > W) or (TH > H) then
      raise EArgumentException.Create('MatchTemplate: template is larger than the image');

  Stats := ComputeTemplStats(Templ, Method);
  RW := W - TW + 1;
  RH := H - TH + 1;

  if Stats.ZeroVarNormedCCOEFF then
    begin
      Result.SetSize(RW, RH, 1);
      CVTOOLTemplateMatchLastUsedFFT := False;
      Exit;
    end;

  { The linear correlation needs a padding of (W+TW-1) x (H+TH-1) so the
    circular wrap of the transform can never fold a real product back into
    the valid window. }
  PW := NextPow2(W + TW - 1);
  PH := NextPow2(H + TH - 1);
  P := PW * PH;

  if P > CVTOOLTemplateMatchMaxFFTPoints then
    begin
      { Memory guard: six complex planes of P doubles would be 48 bytes per
        point. Falling back is slow but never wrong, and the caller can see
        which path ran. }
      DisposeObject(Result);
      CVTOOLTemplateMatchLastUsedFFT := False;
      Result := MatchTemplatePlaneReference(Main, Templ, Method);
      Exit;
    end;

  CVTOOLTemplateMatchLastUsedFFT := True;

  SetLength(MRe, P);
  SetLength(MIm, P);
  SetLength(TRe, P);
  SetLength(TIm, P);
  SetLength(WRe, P);
  SetLength(WIm, P);
  FillChar(MRe[0], P * SizeOf(Double), 0);
  FillChar(MIm[0], P * SizeOf(Double), 0);
  FillChar(TRe[0], P * SizeOf(Double), 0);
  FillChar(TIm[0], P * SizeOf(Double), 0);

  for y := 0 to H - 1 do
    begin
      Line := Main.ScanLine[y];
      for x := 0 to W - 1 do
          MRe[y * PW + x] := PByteBuffer(Line)[x];
    end;
  for y := 0 to TH - 1 do
    begin
      Line := Templ.ScanLine[y];
      for x := 0 to TW - 1 do
          TRe[y * PW + x] := PByteBuffer(Line)[x];
    end;

  FFT2D(PCVTOOLDoubleRow(@MRe[0]), PCVTOOLDoubleRow(@MIm[0]), PW, PH, False);
  FFT2D(PCVTOOLDoubleRow(@TRe[0]), PCVTOOLDoubleRow(@TIm[0]), PW, PH, False);

  { Pointwise product with the conjugate of the template spectrum. Writing into
    fresh arrays keeps the two forward spectra intact, so a later call with
    another method only pays for one more inverse transform rather than a full
    round trip -- and the arrays stay simple to reason about. }
  for i := 0 to P - 1 do
    begin
      WRe[i] := MRe[i] * TRe[i] + MIm[i] * TIm[i];
      WIm[i] := MIm[i] * TRe[i] - MRe[i] * TIm[i];
    end;

  FFT2D(PCVTOOLDoubleRow(@WRe[0]), PCVTOOLDoubleRow(@WIm[0]), PW, PH, True);

  Inv := 1.0 / P;

  { Column accumulators over the TH rows of the window. Initialised for y=0 and
    then slid down one row per output row, so sum(I) and sum(I^2) cost O(W)
    instead of O(W*TH). Both stay exact Int64: 255^2 * 65536 < 2^63. }
  SetLength(ColSum, W);
  SetLength(ColSum2, W);
  SetLength(RowSum, RW);
  SetLength(RowSum2, RW);
  for x := 0 to W - 1 do
    begin
      ColSum[x] := 0;
      ColSum2[x] := 0;
    end;
  for y := 0 to TH - 1 do
    begin
      Line := Main.ScanLine[y];
      for x := 0 to W - 1 do
        begin
          ColSum[x] := ColSum[x] + PByteBuffer(Line)[x];
          ColSum2[x] := ColSum2[x] + Int64(PByteBuffer(Line)[x]) * PByteBuffer(Line)[x];
        end;
    end;

  Result.SetSize(RW, RH, 0);

  for y := 0 to RH - 1 do
    begin
      if y > 0 then
        begin
          { Drop the row that just left the window and add the one that entered. }
          Line := Main.ScanLine[y - 1];
          for x := 0 to W - 1 do
            begin
              ColSum[x] := ColSum[x] - PByteBuffer(Line)[x];
              ColSum2[x] := ColSum2[x] - Int64(PByteBuffer(Line)[x]) * PByteBuffer(Line)[x];
            end;
          Line := Main.ScanLine[y + TH - 1];
          for x := 0 to W - 1 do
            begin
              ColSum[x] := ColSum[x] + PByteBuffer(Line)[x];
              ColSum2[x] := ColSum2[x] + Int64(PByteBuffer(Line)[x]) * PByteBuffer(Line)[x];
            end;
        end;

      { Horizontal slide of the column sums. }
      WSum := 0;
      WSum2 := 0;
      for x := 0 to TW - 1 do
        begin
          WSum := WSum + ColSum[x];
          WSum2 := WSum2 + ColSum2[x];
        end;
      RowSum[0] := Round(WSum);
      RowSum2[0] := Round(WSum2);
      for x := 1 to RW - 1 do
        begin
          WSum := WSum + ColSum[x + TW - 1] - ColSum[x - 1];
          WSum2 := WSum2 + ColSum2[x + TW - 1] - ColSum2[x - 1];
          RowSum[x] := Round(WSum);
          RowSum2[x] := Round(WSum2);
        end;

      OutLine := Result.ScanLine[y];
      for x := 0 to RW - 1 do
        begin
          { Index (x,y) of the inverse transform is exactly the correlation of
            the window whose top-left is (x,y): c[x,y] = sum M[x+i,y+j]*T[i,j]. }
          CCorr := Round(WRe[y * PW + x] * Inv);
          WndSum := RowSum[x];
          WndSum2 := RowSum2[x];
          Num := WindowScore(Method, CCorr, WndSum, WndSum2, Stats,
            NumBefore, Diff2, TDen);
          PCVTOOLSingleRow(OutLine)^[x] := Num;
          if CVTOOLTemplateMatchDebug and (x = 0) and (y = 0) then
              Writeln(Format('  [tm/fft] pw=%d ph=%d method=%d at 0,0 wndSum=%.0f wndSum2=%.0f ccorr=%d numBefore=%.6f diff2=%.6f tden=%.6f out=%.6f',
                [PW, PH, Ord(Method), WndSum, WndSum2, CCorr, NumBefore,
                Diff2, TDen, Num]));
        end;
    end;
end;

function MatchTemplateRaster(const Main, Templ: TMRaster;
  const Method: TCVTOOLTemplateMatchMethod;
  const GrayMode: TCVTOOLGrayMode): TCVTOOLFloatMap;
var
  MainPlane, TemplPlane: TRasterPlane8;
begin
  MainPlane := TRasterPlane8.Create;
  TemplPlane := TRasterPlane8.Create;
  try
    MainPlane.BuildFromRaster(Main, GrayMode);
    TemplPlane.BuildFromRaster(Templ, GrayMode);
    Result := MatchTemplatePlane(MainPlane, TemplPlane, Method);
  finally
    DisposeObject(TemplPlane);
    DisposeObject(MainPlane);
  end;
end;

function CVTOOLBestMatch(const Surface: TCVTOOLFloatMap;
  const Method: TCVTOOLTemplateMatchMethod;
  out Match: TCVTOOLMatch): Boolean;
var
  x, y: Integer;
  Best: Single;
  Candidate: Single;
  Found: Boolean;
begin
  Match.X := -1;
  Match.Y := -1;
  Match.Score := 0;
  Result := False;
  if (Surface = nil) or Surface.IsEmpty then
      Exit;

  Found := False;
  Best := 0;
  for y := 0 to Surface.Height - 1 do
    for x := 0 to Surface.Width - 1 do
      begin
        Candidate := Surface.Value[x, y];
        if not Found then
          begin
            Best := Candidate;
            Match.X := x;
            Match.Y := y;
            Match.Score := Candidate;
            Found := True;
          end
        else if CVTOOLTMMIsSQDIFF(Method) then
          begin
            if Candidate < Best then
              begin
                Best := Candidate;
                Match.X := x;
                Match.Y := y;
                Match.Score := Candidate;
              end;
          end
        else
          begin
            if Candidate > Best then
              begin
                Best := Candidate;
                Match.X := x;
                Match.Y := y;
                Match.Score := Candidate;
              end;
          end;
      end;
  Result := Found;
end;

function CVTOOLFindMatches(const Surface: TCVTOOLFloatMap;
  const Method: TCVTOOLTemplateMatchMethod;
  const Threshold: Single; const Radius: Integer;
  const MaxCount: Integer): TCVTOOLMatchList;
var
  x, y, kx, ky, Count: Integer;
  Candidate, Neighbour: Single;
  IsExtremum: Boolean;
begin
  SetLength(Result, 0);
  if (Surface = nil) or Surface.IsEmpty or (MaxCount <= 0) then
      Exit;

  Count := 0;
  for y := 0 to Surface.Height - 1 do
    for x := 0 to Surface.Width - 1 do
      begin
        Candidate := Surface.Value[x, y];
        if CVTOOLTMMIsSQDIFF(Method) then
          begin
            if Candidate > Threshold then
                Continue;
          end
        else
          begin
            if Candidate < Threshold then
                Continue;
          end;

        { Local extremum test; ties prefer the first position in raster order. }
        IsExtremum := True;
        for ky := Max(0, y - Radius) to Min(Surface.Height - 1, y + Radius) do
          begin
            if not IsExtremum then
                Break;
            for kx := Max(0, x - Radius) to Min(Surface.Width - 1, x + Radius) do
              begin
                if (kx = x) and (ky = y) then
                    Continue;
                Neighbour := Surface.Value[kx, ky];
                if CVTOOLTMMIsSQDIFF(Method) then
                  begin
                    if Neighbour < Candidate then
                      begin
                        IsExtremum := False;
                        Break;
                      end
                    else if (Neighbour = Candidate) and
                      ((ky < y) or ((ky = y) and (kx < x))) then
                      begin
                        IsExtremum := False;
                        Break;
                      end;
                  end
                else
                  begin
                    if Neighbour > Candidate then
                      begin
                        IsExtremum := False;
                        Break;
                      end
                    else if (Neighbour = Candidate) and
                      ((ky < y) or ((ky = y) and (kx < x))) then
                      begin
                        IsExtremum := False;
                        Break;
                      end;
                  end;
              end;
          end;
        if not IsExtremum then
            Continue;

        if Count >= MaxCount then
            Exit;   { first MaxCount matches in raster order }
        SetLength(Result, Count + 1);
        Result[Count].X := x;
        Result[Count].Y := y;
        Result[Count].Score := Candidate;
        Inc(Count);
      end;
end;

procedure DrawMatchRect(const Dst: TMRaster; const X, Y, W, H: Integer;
  const Color_: TRColor);
begin
  if (Dst = nil) or (Dst.Width <= 0) or (Dst.Height <= 0) then
      Exit;
  Dst.Line(X, Y, X + W - 1, Y, Color_, True);
  Dst.Line(X + W - 1, Y, X + W - 1, Y + H - 1, Color_, True);
  Dst.Line(X + W - 1, Y + H - 1, X, Y + H - 1, Color_, True);
  Dst.Line(X, Y + H - 1, X, Y, Color_, True);
end;

end.
