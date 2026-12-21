unit Z.Industry.Halftone;

{

  Halftone dot gain (TVI), offset printing, demo 356.

  The pain point
  --------------
  A press does not print areas, it prints dots.  A 50 % tint comes off the press
  at 62 % because ink spreads into the paper, the plate swells and the blanket
  squeezes the dot.  That gain decides whether the grey in a catalogue
  photograph turns muddy.  It is measured today with a hand densitometer on a
  control strip every few hundred sheets: a spot check on a process that drifts
  with ink, water, roller pressure and speed.

  What this unit does
  ------------------
  It builds a control strip whose true dot areas are known by construction, so
  every route can be scored against truth on the spot, and it measures the area
  of every patch by five routes that disagree for different reasons:

    R1  global Otsu threshold, dark pixel share
    R2  shading corrected Otsu, dark pixel share
    R3  two means on the grey histogram (k means with k = 2), dark share
    R4  connected dots, median equivalent diameter, N x area
    R5  Murray-Davies photometry from mean reflectance, no threshold at all

  R1, R2 and R3 answer "how much of this patch is ink" by three different doors;
  R2 exists because a sheet under one lamp is not evenly lit, and a global door
  then lies by a couple of points at the edges.  R4 answers "how big is a dot"
  and multiplies, so it breaks exactly where dots merge.  R5 answers "how much
  light comes back", which is what a densitometer reports: no threshold, but it
  needs paper white and a solid patch as references, and it reads high wherever
  the dot edge is soft, because a soft edge scatters light.

  Why five routes are worth the trouble
  -------------------------------------
  A gauge that only says "62" is a number without a reason.  Five columns tell
  the operator which knob moved: pixels up with dot size flat is ink and water;
  pixels and dot size both up is squeeze; photometry off while pixels agree is
  the paper or the densitometer, not the press.

}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types, Z.Diagnostics,
  Z.Core, Z.MemoryRaster, Z.MemoryRaster.CVTOOL.Base;

const
  HtPatchCount = 6;
  HtPatchW = 200;
  HtPatchH = 520;
  HtPatchGap = 8;
  HtMargin = 20;
  HtImageW = HtMargin * 2 + HtPatchCount * HtPatchW + (HtPatchCount - 1) * HtPatchGap;
  HtImageH = 560;
  HtPatchTop = 20;
  HtRouteCount = 5;

type
  { One screen, one ink, one paper.  The strip is built from these numbers and
    the routes are scored against them, so a route that drifts is visible. }
  THtModel = record
    Pitch: Double;        { screen cell in pixels: 60 lpm at 600 dpi = 10 px }
    PaperLevel: Double;   { paper white reflectance, 0..255 }
    InkLevel: Double;     { solid ink reflectance, 0..255 }
    PaperNoise: Double;   { +/- noise amplitude on the paper }
    ShadeDepth: Double;   { illumination falloff across the sheet, 0..0.15 }
    EdgeSoftness: Double; { dot edge width in pixels, the anti alias of the press }
    BlurPasses: Integer;  { extra 3x3 box passes, simulating ink spread }
    ShadeRadius: Integer; { window of the shading map, in pixels }
    Tolerance: Double;    { accepted absolute error per patch, 0..1 area }
  end;

  THtResult = record
    Valid: Boolean;
    Route: Integer;
    Area: array [0 .. HtPatchCount - 1] of Double; { measured area, 0..1 }
    Err: array [0 .. HtPatchCount - 1] of Double;  { area - truth }
    MAE: Double;   { mean absolute error over the six patches, 0..1 }
    Worst: Double; { worst single patch, 0..1 }
    Ms: Double;
    Mask: TRasterPlane8;
  end;

function HtModel: THtModel;
function HtTruth: TArray<Double>;
function HtMakeStrip(const M: THtModel): TMRaster;
function HtAnalyze(const Plane: TRasterPlane8; const Route: Integer;
  const M: THtModel): THtResult;
procedure HtRelease(var R: THtResult);
function HtRouteName(const Route: Integer): string;
function HtRouteSteps(const Route: Integer): TArray<string>;
function HtPatchRect(const Index: Integer; out L, T, R, B: Integer): Boolean;
function HtPatchIndexAt(const X, Y: Integer): Integer;
function HtTruthText(const Index: Integer): string;
function HtPatchLabel(const Index: Integer): string;
function HtAreaText(const A: Double): string;

{ Overlay for the page images: masked pixels are painted, paper is left as shot. }
function HtPlaneRaster(const Plane: TRasterPlane8): TMRaster;
function HtFlatPreview(const Plane: TRasterPlane8; const EdgeW: Integer): TMRaster;

{ A square crop from the middle of one patch.  Page 1 uses these so the block
  row shows the real screen at its real dot shape instead of a colour swatch. }
function HtCropPatch(const Src: TMRaster; const Index, Size: Integer): TMRaster;

function HtOverlayRaster(const Src: TMRaster; const Mask: TRasterPlane8): TMRaster;

implementation

const
  PatchArea = HtPatchW * HtPatchH;

{ fpc rejects an ordinal to real typecast such as HtDbl(i) ('Illegal type
  conversion'); an assignment widens implicitly, so this helper keeps every
  call site readable and compiles on both Delphi and fpc. }
function HtDbl(const V: Int64): Double; inline;
begin
  Result := V;
end;

function HtModel: THtModel;
begin
  Result.Pitch := 10;
  Result.PaperLevel := 244;
  Result.InkLevel := 32;
  Result.PaperNoise := 4;
  Result.ShadeDepth := 0.10;
  Result.EdgeSoftness := 1.0;
  Result.BlurPasses := 1;
  Result.ShadeRadius := 40;
  Result.Tolerance := 0.035; { three and a half area points: a press gauge wants two }
end;

{ The strip is a solid patch and five tints whose printed area is stated here.
  The gains are the ones a sheet fed press shows at 60 lpm on coated stock:
  +12 points at 50 %, larger at the highlights where the dot edge dominates. }
function HtTruth: TArray<Double>;
begin
  SetLength(Result, HtPatchCount);
  Result[0] := 1.00; { solid }
  Result[1] := 0.96; { tint 90 % + 6 }
  Result[2] := 0.85; { tint 75 % + 10 }
  Result[3] := 0.62; { tint 50 % + 12 }
  Result[4] := 0.32; { tint 25 % + 7 }
  Result[5] := 0.14; { tint 10 % + 4 }
end;

function HtTruthText(const Index: Integer): string;
var
  T: TArray<Double>;
begin
  T := HtTruth;
  if (Index < 0) or (Index > High(T)) then
      Exit('--');
  Result := HtAreaText(T[Index]);
end;

function HtPatchLabel(const Index: Integer): string;
begin
  case Index of
    0: Result := '实地';
    1: Result := '90%';
    2: Result := '75%';
    3: Result := '50%';
    4: Result := '25%';
    5: Result := '10%';
  else
    Result := '--';
  end;
end;
function HtAreaText(const A: Double): string;
begin
  Result := Format('%.1f%%', [A * 100]);
end;

function HtPatchRect(const Index: Integer; out L, T, R, B: Integer): Boolean;
begin
  Result := (Index >= 0) and (Index < HtPatchCount);
  if not Result then
    begin
      L := 0; T := 0; R := -1; B := -1;
      Exit;
    end;
  L := HtMargin + Index * (HtPatchW + HtPatchGap);
  T := HtPatchTop;
  R := L + HtPatchW - 1;
  B := T + HtPatchH - 1;
end;

function HtPatchIndexAt(const X, Y: Integer): Integer;
var
  I, L, T, R, B: Integer;
begin
  Result := -1;
  for I := 0 to HtPatchCount - 1 do
    if HtPatchRect(I, L, T, R, B) then
      if (X >= L) and (X <= R) and (Y >= T) and (Y <= B) then
          Exit(I);
end;

{ Deterministic noise: the strip has to come out byte identical on every run,
  otherwise a screenshot test would flap and a drift claim would be worthless. }
function HtNoise(const X, Y: Integer; const Amplitude: Double): Double;
var
  H: Cardinal;
begin
  H := Cardinal(X) * 73856093 xor Cardinal(Y) * 19349663;
  H := H xor (H shr 13);
  H := H * 1274126177;
  H := H xor (H shr 16);
  Result := (HtDbl(H mod 1000) / 500.0 - 1.0) * Amplitude;
end;

{ Coverage of one pixel by a dot of radius R centred at (CX, CY), softened over
  EdgeSoftness pixels.  1 is fully inked, 0 is bare paper. }
function HtCoverage(const X, Y: Integer; const CX, CY, R: Double;
  const EdgeSoftness: Double): Double;
var
  D, S: Double;
begin
  D := Sqrt(Sqr(X + 0.5 - CX) + Sqr(Y + 0.5 - CY));
  if EdgeSoftness <= 0.001 then
    begin
      if D <= R then
          Result := 1
      else
          Result := 0;
      Exit;
    end;
  S := (R - D) / EdgeSoftness + 0.5;
  if S <= 0 then
      Result := 0
  else if S >= 1 then
      Result := 1
  else
      Result := S;
end;

function HtMakeStrip(const M: THtModel): TMRaster;
var
  Img: TMRaster;
  Truth: TArray<Double>;
  Buf: TArray<Double>;
  W, H, X, Y, I, Pass, K, Sum, Cnt, GridStep: Integer;
  CX, CY, R, Ink, Cov, Shade, V, Paper, Half: Double;
begin
  W := HtImageW;
  H := HtImageH;
  Truth := HtTruth;
  GridStep := Round(M.Pitch);
  Half := M.Pitch * 0.5;

  { Level buffer first, raster last: the strip is grey, so one array carries the
    whole build and the raster is written once at the end. }
  SetLength(Buf, W * H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        { Paper white under one lamp, brighter at the left: this is what makes a
          global door lie and a shading correction necessary. }
        Shade := 1.0 - M.ShadeDepth * (HtDbl(X) / HtDbl(W - 1));
        Buf[Y * W + X] := M.PaperLevel * Shade + HtNoise(X, Y, M.PaperNoise);
      end;

  for I := 0 to HtPatchCount - 1 do
    begin
      Paper := M.PaperLevel;
      if I = 0 then
          R := M.Pitch * 0.80 { solid: dots overlap far past touching }
      else
          R := Sqrt(Truth[I] * Sqr(M.Pitch) / Pi);
      for Y := 0 to HtPatchH - 1 do
        for X := 0 to HtPatchW - 1 do
          begin
            CX := (X div GridStep) * GridStep + Half;
            CY := (Y div GridStep) * GridStep + Half;
            Cov := HtCoverage(X, Y, CX, CY, R, M.EdgeSoftness);
            Shade := 1.0 - M.ShadeDepth
              * (HtDbl(HtMargin + I * (HtPatchW + HtPatchGap) + X) / HtDbl(W - 1));
            Ink := M.InkLevel * Shade;
            V := Paper * Shade * (1 - Cov) + Ink * Cov
              + HtNoise(HtMargin + I * (HtPatchW + HtPatchGap) + X, HtPatchTop + Y,
                M.PaperNoise);
            Buf[(HtPatchTop + Y) * W + HtMargin + I * (HtPatchW + HtPatchGap) + X] := V;
          end;
    end;

  { Ink spread: a box blur keeps the mean, so it moves the edges but not the
    area - which is why pixel counting survives it and a dot model does not. }
  for Pass := 1 to M.BlurPasses do
    begin
      for Y := 1 to H - 2 do
        for X := 1 to W - 2 do
          begin
            Sum := 0;
            Cnt := 0;
            for K := -1 to 1 do
              begin
                Sum := Sum + Round(Buf[(Y + K) * W + X - 1]);
                Sum := Sum + Round(Buf[(Y + K) * W + X]);
                Sum := Sum + Round(Buf[(Y + K) * W + X + 1]);
                Inc(Cnt, 3);
              end;
            Buf[Y * W + X] := Sum / Cnt;
          end;
    end;

  Img := NewRaster;
  Img.SetSize(W, H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        V := Buf[Y * W + X];
        if V < 0 then V := 0;
        if V > 255 then V := 255;
        Img.Pixel[X, Y] := RColor(Round(V), Round(V), Round(V));
      end;
  Result := Img;
end;

{ ---- doors -------------------------------------------------------------- }

function HtOtsu(const Plane: TRasterPlane8): Integer;
var
  Hist: array [0 .. 255] of Integer;
  X, Y, T, Total, W0, W1, SumAll, Sum0, Sum1: Integer;
  Mu0, Mu1, Between, Best: Double;
begin
  FillChar(Hist, SizeOf(Hist), 0);
  for Y := 0 to Plane.Height - 1 do
    for X := 0 to Plane.Width - 1 do
        Inc(Hist[Plane.Pixel[X, Y]]);
  Total := Plane.Width * Plane.Height;
  SumAll := 0;
  for T := 0 to 255 do
      Inc(SumAll, T * Hist[T]);
  W0 := 0; Sum0 := 0; Best := -1; Result := 128;
  for T := 0 to 255 do
    begin
      Inc(W0, Hist[T]);
      Inc(Sum0, T * Hist[T]);
      W1 := Total - W0;
      if (W0 = 0) or (W1 = 0) then
          Continue;
      Sum1 := SumAll - Sum0;
      Mu0 := HtDbl(Sum0) / W0;
      Mu1 := HtDbl(Sum1) / W1;
      Between := HtDbl(W0) * HtDbl(W1) * Sqr(Mu0 - Mu1);
      if Between > Best then
        begin
          Best := Between;
          Result := T;
        end;
    end;
end;

{ Two means on the grey histogram: the ink cluster and the paper cluster.  A
  different criterion from Otsu, answering the same question, which is exactly
  why it belongs in the same table. }
function HtKMeansDoor(const Plane: TRasterPlane8): Integer;
var
  Hist: array [0 .. 255] of Integer;
  X, Y, T, Pass: Integer;
  M0, M1, Sum0, Sum1: Double;
  C0, C1: Integer;
begin
  FillChar(Hist, SizeOf(Hist), 0);
  for Y := 0 to Plane.Height - 1 do
    for X := 0 to Plane.Width - 1 do
        Inc(Hist[Plane.Pixel[X, Y]]);
  T := 0;
  while (T < 255) and (Hist[T] = 0) do
      Inc(T);
  M0 := T;
  T := 255;
  while (T > 0) and (Hist[T] = 0) do
      Dec(T);
  M1 := T;
  for Pass := 1 to 8 do
    begin
      Sum0 := 0; Sum1 := 0; C0 := 0; C1 := 0;
      for T := 0 to 255 do
        if Hist[T] > 0 then
          if Abs(T - M0) <= Abs(T - M1) then
            begin
              Sum0 := Sum0 + T * Hist[T];
              Inc(C0, Hist[T]);
            end
          else
            begin
              Sum1 := Sum1 + T * Hist[T];
              Inc(C1, Hist[T]);
            end;
      if (C0 > 0) and (C1 > 0) then
        begin
          M0 := Sum0 / C0;
          M1 := Sum1 / C1;
        end;
    end;
  Result := Round((M0 + M1) / 2);
end;

{ Flat field from the paper margins.  A press sheet carries a white edge, and a
  scanner carries a white reference; either way, the illumination of a row is
  read off the blank paper at both ends of that row and interpolated across it.
  Dividing by that line takes the lamp falloff out and leaves a flat sheet, so a
  global door stops lying at the edges.  It works at any tint because it never
  looks at the tinted area to find the light. }
function HtFlatField(const Plane: TRasterPlane8; const EdgeW: Integer): TRasterPlane8;
var
  W, H, X, Y, N, LeftEdge, RightEdge: Integer;
  SumL, SumR: Int64;
  ML, MR, Bg, V: Double;
begin
  W := Plane.Width;
  H := Plane.Height;
  LeftEdge := Max(1, EdgeW);
  RightEdge := Max(1, EdgeW);
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    begin
      SumL := 0; SumR := 0; N := 0;
      for X := 0 to LeftEdge - 1 do
        begin
          Inc(SumL, Plane.Pixel[X, Y]);
          Inc(SumR, Plane.Pixel[W - RightEdge + X, Y]);
          Inc(N);
        end;
      ML := HtDbl(SumL) / N;
      MR := HtDbl(SumR) / N;
      { a blank edge must be paper: if one end is inked, borrow the other end }
      if ML < 150 then ML := MR;
      if MR < 150 then MR := ML;
      if (ML < 1) and (MR < 1) then
        begin
          ML := 220;
          MR := 220;
        end;
      for X := 0 to W - 1 do
        begin
          Bg := ML + (MR - ML) * HtDbl(X) / HtDbl(W - 1);
          if Bg < 1 then
              Bg := 1;
          V := 255.0 * Plane.Pixel[X, Y] / Bg;
          if V > 255 then
              V := 255;
          Result.Pixel[X, Y] := Round(V);
        end;
    end;
end;
function HtMaskFrom(const Plane: TRasterPlane8; const Door: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Plane.Width, Plane.Height, 0);
  for Y := 0 to Plane.Height - 1 do
    for X := 0 to Plane.Width - 1 do
      if Plane.Pixel[X, Y] <= Door then
          Result.Pixel[X, Y] := 255;
end;
{ Otsu on one patch only: a strip reader does not use one door for the whole
  sheet, it reads each patch with its own scale.  Same criterion, different
  aperture - which is why this route can differ from R1 by a fraction of a point
  and still be the same idea. }
function HtOtsuRect(const Plane: TRasterPlane8; const L, T, R, B: Integer): Integer;
var
  Hist: array [0 .. 255] of Integer;
  X, Y, Th, Total, W0, W1, SumAll, Sum0, Sum1: Integer;
  Mu0, Mu1, Between, Best: Double;
begin
  FillChar(Hist, SizeOf(Hist), 0);
  for Y := T to B do
    for X := L to R do
        Inc(Hist[Plane.Pixel[X, Y]]);
  Total := (R - L + 1) * (B - T + 1);
  SumAll := 0;
  for Th := 0 to 255 do
      Inc(SumAll, Th * Hist[Th]);
  W0 := 0; Sum0 := 0; Best := -1; Result := 128;
  for Th := 0 to 255 do
    begin
      Inc(W0, Hist[Th]);
      Inc(Sum0, Th * Hist[Th]);
      W1 := Total - W0;
      if (W0 = 0) or (W1 = 0) then
          Continue;
      Sum1 := SumAll - Sum0;
      Mu0 := HtDbl(Sum0) / W0;
      Mu1 := HtDbl(Sum1) / W1;
      Between := HtDbl(W0) * HtDbl(W1) * Sqr(Mu0 - Mu1);
      if Between > Best then
        begin
          Best := Between;
          Result := Th;
        end;
    end;
end;

function HtMaskPerPatch(const Plane: TRasterPlane8): TRasterPlane8;
var
  I, L, T, R, B, X, Y, Door: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Plane.Width, Plane.Height, 0);
  for I := 0 to HtPatchCount - 1 do
    begin
      if not HtPatchRect(I, L, T, R, B) then
          Continue;
      Door := HtOtsuRect(Plane, L, T, R, B);
      for Y := T to B do
        for X := L to R do
          if Plane.Pixel[X, Y] <= Door then
              Result.Pixel[X, Y] := 255;
    end;
end;

{ ---- connected dots ------------------------------------------------------ }

type
  THtLabels = record
    Index_: TArray<Integer>; { label per pixel, 0 for paper }
    Count_: Integer;
    Pixels: TArray<Integer>; { pixels per label }
    SizeX, SizeY: Integer;
  end;

{ Four connected labelling with an explicit stack: the strip holds 1200 dots,
  and a recursive flood fill on a merged patch would overflow the stack. }
procedure HtLabel(const Mask: TRasterPlane8; out L: THtLabels);
var
  W, H, X, Y, Cur, Idx, Next, Top: Integer;
  Stack: TArray<Integer>;
begin
  W := Mask.Width; H := Mask.Height;
  L.SizeX := W; L.SizeY := H;
  SetLength(L.Index_, W * H);
  FillChar(L.Index_[0], W * H * SizeOf(Integer), 0);
  SetLength(L.Pixels, 2);
  L.Pixels[0] := 0;
  L.Count_ := 0;
  SetLength(Stack, W * H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        Idx := Y * W + X;
        if (Mask.Pixel[X, Y] = 0) or (L.Index_[Idx] <> 0) then
            Continue;
        Inc(L.Count_);
        if L.Count_ >= Length(L.Pixels) then
            SetLength(L.Pixels, Length(L.Pixels) * 2 + 2);
        L.Pixels[L.Count_] := 0;
        Top := 0;
        Stack[0] := Idx;
        L.Index_[Idx] := L.Count_;
        while Top >= 0 do
          begin
            Cur := Stack[Top];
            Dec(Top);
            Inc(L.Pixels[L.Count_]);
            Next := Cur + 1;
            if (Next < W * H) and (Next mod W <> 0)
              and (Mask.Pixel[Next mod W, Next div W] <> 0)
              and (L.Index_[Next] = 0) then
              begin
                L.Index_[Next] := L.Count_;
                Inc(Top); Stack[Top] := Next;
              end;
            Next := Cur - 1;
            if (Next >= 0) and (Cur mod W <> 0)
              and (Mask.Pixel[Next mod W, Next div W] <> 0)
              and (L.Index_[Next] = 0) then
              begin
                L.Index_[Next] := L.Count_;
                Inc(Top); Stack[Top] := Next;
              end;
            Next := Cur + W;
            if (Next < W * H)
              and (Mask.Pixel[Next mod W, Next div W] <> 0)
              and (L.Index_[Next] = 0) then
              begin
                L.Index_[Next] := L.Count_;
                Inc(Top); Stack[Top] := Next;
              end;
            Next := Cur - W;
            if (Next >= 0)
              and (Mask.Pixel[Next mod W, Next div W] <> 0)
              and (L.Index_[Next] = 0) then
              begin
                L.Index_[Next] := L.Count_;
                Inc(Top); Stack[Top] := Next;
              end;
          end;
      end;
end;

function HtPatchMean(const Plane: TRasterPlane8; const Index: Integer): Double;
var
  L, T, R, B, X, Y: Integer;
  Sum: Int64;
begin
  Result := 0;
  if not HtPatchRect(Index, L, T, R, B) then
      Exit;
  Sum := 0;
  for Y := T to B do
    for X := L to R do
        Inc(Sum, Plane.Pixel[X, Y]);
  Result := HtDbl(Sum) / HtDbl((R - L + 1) * (B - T + 1));
end;

function HtPaperMean(const Plane: TRasterPlane8): Double;
var
  X, Y, N: Integer;
  Sum: Int64;
begin
  Sum := 0; N := 0;
  for Y := HtPatchTop to HtPatchTop + HtPatchH - 1 do
    for X := 0 to HtMargin - 2 do
      begin
        Inc(Sum, Plane.Pixel[X, Y]);
        Inc(N);
      end;
  if N = 0 then
      Exit(240);
  Result := HtDbl(Sum) / N;
end;

function HtAnalyze(const Plane: TRasterPlane8; const Route: Integer;
  const M: THtModel): THtResult;
var
  Truth: TArray<Double>;
  Watch: TZStopwatch;
  I, L, T, R, B, X, Y, Door, Pixels, Total: Integer;
  Mask, Corr: TRasterPlane8;
  Lab: THtLabels;
  PatchOf: TArray<Integer>;
  DotCount: TArray<Integer>;
  Diam: TArray<TArray<Double>>;
  MedD, Paper, Solid, Mean, A: Double;
  Paper0, Solid0: Double;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Route := Route;
  Result.Mask := nil;
  if (Plane = nil) or (Route < 1) or (Route > HtRouteCount) then
      Exit;
  Truth := HtTruth;
  Watch := TZStopwatch.StartNew;
  Mask := nil;
  Corr := nil;

  case Route of
    1:
      begin
        Door := HtOtsu(Plane);
        Mask := HtMaskFrom(Plane, Door);
      end;
    2:
      begin
        Corr := HtFlatField(Plane, HtMargin - 2);
        Door := HtOtsu(Corr);
        Mask := HtMaskFrom(Corr, Door);
      end;
    3:
      begin
        Mask := HtMaskPerPatch(Plane);
      end;
    4:
      begin
        Door := HtOtsu(Plane);
        Mask := HtMaskFrom(Plane, Door);
      end;
    5:
      ; { photometry only, no mask }
  end;
  Result.Mask := Mask;

  if (Route = 1) or (Route = 2) or (Route = 3) then
    begin
      for I := 0 to HtPatchCount - 1 do
        begin
          if not HtPatchRect(I, L, T, R, B) then
              Continue;
          Pixels := 0;
          Total := 0;
          for Y := T to B do
            for X := L to R do
              begin
                if Mask.Pixel[X, Y] <> 0 then
                    Inc(Pixels);
                Inc(Total);
              end;
          if Total > 0 then
              Result.Area[I] := HtDbl(Pixels) / Total;
        end;
    end
  else if Route = 4 then
    begin
      { N x median dot area: a model of one dot.  Where dots have merged (96 %
        tint and the solid) the label count collapses and the few remaining dots
        are oversized, so the model reports low - an honest limit of measuring
        one dot at a time, and the reason this route belongs to the highlight
        half of the strip. }
      HtLabel(Mask, Lab);
      SetLength(PatchOf, Lab.Count_ + 1);
      SetLength(DotCount, HtPatchCount);
      SetLength(Diam, HtPatchCount);
      for I := 0 to Lab.Count_ do
          PatchOf[I] := -1;
      for I := 0 to HtPatchCount - 1 do
        begin
          DotCount[I] := 0;
          Diam[I] := nil;
        end;
      for Y := 0 to Plane.Height - 1 do
        for X := 0 to Plane.Width - 1 do
          begin
            I := Lab.Index_[Y * Plane.Width + X];
            if I = 0 then
                Continue;
            if PatchOf[I] < 0 then
              begin
                L := HtPatchIndexAt(X, Y);
                PatchOf[I] := L;
                if (L >= 0) and (Lab.Pixels[I] >= 4) then
                  begin
                    Inc(DotCount[L]);
                    SetLength(Diam[L], Length(Diam[L]) + 1);
                    Diam[L][High(Diam[L])] := Sqrt(4.0 * Lab.Pixels[I] / Pi);
                  end;
              end;
          end;
      for I := 0 to HtPatchCount - 1 do
        begin
          MedD := 0;
          if Length(Diam[I]) > 0 then
            begin
              for L := 0 to High(Diam[I]) do
                for T := L + 1 to High(Diam[I]) do
                  if Diam[I][T] < Diam[I][L] then
                    begin
                      A := Diam[I][L];
                      Diam[I][L] := Diam[I][T];
                      Diam[I][T] := A;
                    end;
              MedD := Diam[I][Length(Diam[I]) div 2];
            end;
          Result.Area[I] := DotCount[I] * Pi * Sqr(MedD / 2.0) / PatchArea;
        end;
    end
  else if Route = 5 then
    begin
      { Murray-Davies: a = (R paper - R patch) / (R paper - R solid).  No threshold
        anywhere, only three means, which is what a densitometer does with light.
        It reads high on a soft dot edge, because scattered light never reaches
        the sensor as ink. }
      Paper := HtPaperMean(Plane);
      Solid := HtPatchMean(Plane, 0);
      Paper0 := Paper;
      Solid0 := Solid;
      for I := 0 to HtPatchCount - 1 do
        begin
          Mean := HtPatchMean(Plane, I);
          A := 0;
          if Abs(Paper0 - Solid0) > 0.5 then
              A := (Paper0 - Mean) / (Paper0 - Solid0);
          if A < 0 then A := 0;
          if A > 1.05 then A := 1.05;
          Result.Area[I] := A;
        end;
    end;

  if Corr <> nil then
      Corr.Free;
  Corr := nil;

  Result.Ms := Watch.Elapsed.TotalMilliseconds;
  Result.Valid := True;
  Result.MAE := 0;
  Result.Worst := 0;
  for I := 0 to HtPatchCount - 1 do
    begin
      Result.Err[I] := Result.Area[I] - Truth[I];
      Result.MAE := Result.MAE + Abs(Result.Err[I]);
      if Abs(Result.Err[I]) > Result.Worst then
          Result.Worst := Abs(Result.Err[I]);
    end;
  Result.MAE := Result.MAE / HtPatchCount;
end;

procedure HtRelease(var R: THtResult);
begin
  if R.Mask <> nil then
      R.Mask.Free;
  R.Mask := nil;
end;

function HtRouteName(const Route: Integer): string;
begin
  case Route of
    1: Result := 'R1 Otsu area';
    2: Result := 'R2 flat field';
    3: Result := 'R3 per patch door';
    4: Result := 'R4 dot model';
    5: Result := 'R5 Murray-Davies';
  else
    Result := 'R?';
  end;
end;

function HtRouteSteps(const Route: Integer): TArray<string>;
begin
  case Route of
    1: begin SetLength(Result, 3); Result[0] := 'grey'; Result[1] := 'Otsu door'; Result[2] := 'pixel share'; end;
    2: begin SetLength(Result, 4); Result[0] := 'grey'; Result[1] := 'shade map'; Result[2] := 'Otsu door'; Result[3] := 'pixel share'; end;
    3: begin SetLength(Result, 3); Result[0] := 'grey'; Result[1] := 'per patch door'; Result[2] := 'pixel share'; end;
    4: begin SetLength(Result, 4); Result[0] := 'mask'; Result[1] := 'label dots'; Result[2] := 'median diameter'; Result[3] := 'N x area'; end;
    5: begin SetLength(Result, 3); Result[0] := 'grey means'; Result[1] := 'paper + solid'; Result[2] := 'Murray-Davies'; end;
  else
    SetLength(Result, 1); Result[0] := '?';
  end;
end;

function HtPlaneRaster(const Plane: TRasterPlane8): TMRaster;
var
  X, Y: Integer;
begin
  Result := NewRaster;
  Result.SetSize(Plane.Width, Plane.Height);
  for Y := 0 to Plane.Height - 1 do
    for X := 0 to Plane.Width - 1 do
        Result.Pixel[X, Y] := RColor(Plane.Pixel[X, Y], Plane.Pixel[X, Y], Plane.Pixel[X, Y]);
end;

{ The flat field drawn as a picture, so the page can show the step instead of
  only its effect on the door. }
function HtFlatPreview(const Plane: TRasterPlane8; const EdgeW: Integer): TMRaster;
var
  Corr: TRasterPlane8;
begin
  Corr := HtFlatField(Plane, EdgeW);
  try
    Result := HtPlaneRaster(Corr);
  finally
    Corr.Free;
  end;
end;

function HtCropPatch(const Src: TMRaster; const Index, Size: Integer): TMRaster;
var
  L, T, R, B, X, Y, CX, CY, Half: Integer;
begin
  Result := nil;
  if (Src = nil) or not HtPatchRect(Index, L, T, R, B) then
      Exit;
  Half := Size div 2;
  CX := (L + R) div 2;
  CY := (T + B) div 2;
  Result := NewRaster;
  Result.SetSize(Size, Size);
  for Y := 0 to Size - 1 do
    for X := 0 to Size - 1 do
        Result.Pixel[X, Y] := Src.Pixel[
          Min(Src.Width - 1, Max(0, CX - Half + X)),
          Min(Src.Height - 1, Max(0, CY - Half + Y))];
end;

function HtOverlayRaster(const Src: TMRaster; const Mask: TRasterPlane8): TMRaster;
var
  X, Y: Integer;
begin
  { The strip is grey, so the overlay only has to say "this pixel went through
    the door": masked pixels are painted blue, paper is left as shot. }
  Result := NewRaster;
  Result.SetSize(Src.Width, Src.Height);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      if (Mask <> nil) and (Mask.Pixel[X, Y] <> 0) then
          Result.Pixel[X, Y] := RColor(38, 92, 170)
      else
          Result.Pixel[X, Y] := Src.Pixel[X, Y];
end;

end.
