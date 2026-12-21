unit Z.Industry.Coating;

{

  358 - coating weight consistency across the coating width of a lithium
  electrode.

  A slot-die coater lays a wet film on aluminium foil; the dry thickness has to
  stay inside a few percent of nominal across the full coating width, because
  the cell capacity follows it.  The shop checks three points per roll with a
  micrometer, so a drift that sits between the three points is invisible until
  the cells come out of formation with a capacity spread.

  The image is synthetic on purpose: the coating is lit by one lamp that is
  brighter in the middle than at the two edges (vignetting 22 %), and the six
  measurement windows across the width carry thicknesses that are known by
  construction (46 / 49 / 52 / 55 / 58 / 61 um, nominal 52 um).  The film
  darkens the foil according to Beer-Lambert, but the metrologist's shop
  calibration is a straight line fitted around nominal - that mismatch is the
  point of the comparison, not an accident.

    R1  one global calibration, illumination assumed flat
    R2  per-column bare-foil normalisation, straight-line calibration
    R3  per-column bare-foil normalisation, Beer-Lambert inversion
    R4  same normalisation but a median over rows and columns
    R5  illumination interpolated from the two bare margins only

  R1 fails at the two edges, R5 fails in the middle, R2/R4 keep a curvature
  error at the tails, and R3 is exact in the model - but only R3 needs the
  extinction coefficient to be known, which is why the shop floors keep R1.

}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Z.Diagnostics,
  Z.Core, Z.MemoryRaster, Z.MemoryRaster.CVTOOL.Base;

const
  CoZoneCount = 6;
  CoZoneW = 200;
  CoLeftMargin = 40;
  CoImageW = 1280;
  CoImageH = 560;
  CoFoilH = 36;
  CoCoatingTop = 36;
  CoCoatingBot = 523;
  CoRouteCount = 5;

type
  TCoModel = record
    NominalUM: Double;
    FoilGray: Double;
    BaseGray: Double;
    Slope: Double;
    SlopeAlt: Double;
    SpeckPct: Integer;
    SpeckGain: Integer;
    Alpha: Double;
    Vignette: Double;
    Noise: Integer;
    StripeAmp: Double;
    StripePeriod: Integer;
  end;

  TCoResult = record
    Valid: Boolean;
    Route: Integer;
    ThickUM: array [0 .. CoZoneCount - 1] of Double;
    ErrPct: array [0 .. CoZoneCount - 1] of Double;
    MAE: Double;
    Worst: Integer;
    Ms: Double;
    Mask: TRasterPlane8;
  end;

function CoModel: TCoModel;
function CoTruthUM: TArray<Double>;
function CoTruthPct: TArray<Double>;
function CoMakeStrip(const M: TCoModel): TMRaster;
function CoAnalyze(const Plane: TRasterPlane8; const Route: Integer;
  const M: TCoModel): TCoResult;
procedure CoRelease(var R: TCoResult);
function CoRouteName(const Route: Integer): string;
function CoRouteSteps(const Route: Integer): string;
function CoZoneRect(const Index: Integer; out X1, X2: Integer): Boolean;
function CoZoneLabel(const Index: Integer): string;
function CoTruthText(const Index: Integer): string;
function CoThickText(const Value: Double): string;
function CoPctText(const Value: Double): string;
function CoPlaneRaster(const Plane: TRasterPlane8): TMRaster;

implementation

function CoModel: TCoModel;
begin
  Result.NominalUM := 52;
  Result.FoilGray := 245;
  Result.BaseGray := 161;
  { dI/dt at nominal: alpha * Ic = 0.008 * 161, a straight line fitted around 52 um }
  Result.Slope := 1.29;
  Result.SlopeAlt := 2.60;
  Result.SpeckPct := 15;
  Result.SpeckGain := 38;
  { ln(245 / 161) / 52 um }
  Result.Alpha := 0.008;
  Result.Vignette := 0.22;
  Result.Noise := 6;
  Result.StripeAmp := 3.0;
  Result.StripePeriod := 37;
end;

function CoTruthUM: TArray<Double>;
begin
  SetLength(Result, CoZoneCount);
  Result[0] := 46;
  Result[1] := 49;
  Result[2] := 52;
  Result[3] := 55;
  Result[4] := 58;
  Result[5] := 61;
end;

function CoTruthPct: TArray<Double>;
var
  I: Integer;
  Nominal: Double;
  UM: TArray<Double>;
begin
  Nominal := CoModel.NominalUM;
  UM := CoTruthUM;
  SetLength(Result, CoZoneCount);
  for I := 0 to CoZoneCount - 1 do
      Result[I] := (UM[I] - Nominal) / Nominal * 100;
end;

{ Deterministic hash noise: same picture every run, no Random. }
function CoNoise(const X, Y, Amp: Integer): Integer;
var
  H: Cardinal;
begin
  H := Cardinal(X) * 73856093 xor Cardinal(Y) * 19349663;
  H := (H xor (H shr 13)) * 1274126177;
  Result := Integer(H mod Cardinal(Amp * 2 + 1)) - Amp;
end;

function CoZoneRect(const Index: Integer; out X1, X2: Integer): Boolean;
begin
  Result := (Index >= 0) and (Index < CoZoneCount);
  if not Result then
      Exit;
  X1 := CoLeftMargin + Index * CoZoneW;
  X2 := X1 + CoZoneW - 1;
end;

function CoZoneLabel(const Index: Integer): string;
begin
  Result := 'C' + IntToStr(Index + 1);
end;

function CoMakeStrip(const M: TCoModel): TMRaster;
var
  X, Y, Z, V, St: Integer;
  L, Ic: Double;
  Bare: Boolean;
  T: TArray<Double>;
begin
  T := CoTruthUM;
  Result := NewRaster;
  Result.SetSize(CoImageW, CoImageH);
  for Y := 0 to CoImageH - 1 do
    for X := 0 to CoImageW - 1 do
      begin
        { one lamp, brightest in the middle of the width }
        L := 1 - M.Vignette * Sqr(2 * X / (CoImageW - 1) - 1);
        Z := (X - CoLeftMargin) div CoZoneW;
        Bare := (X < CoLeftMargin) or (Z >= CoZoneCount)
          or (Y < CoFoilH) or (Y > CoCoatingBot);
        if Bare then
            Ic := M.FoilGray
        else
            Ic := M.FoilGray * Exp(-M.Alpha * T[Z]);
        St := 0;
        if not Bare then
          begin
            St := Round(M.StripeAmp * Sin(2 * Pi * Y / M.StripePeriod));
            { pin holes and bright grit: 1.5 % of the coated area, bright,
              deterministic, the same in every run }
            if (Cardinal(CoNoise(X, Y, 500) + 500) mod 1000) < Cardinal(M.SpeckPct) then
                St := St + M.SpeckGain;
          end;
        V := Round(L * Ic) + St + CoNoise(X, Y, M.Noise);
        if V < 0 then
            V := 0;
        if V > 255 then
            V := 255;
        Result.Pixel[X, Y] := RColor(V, V, V);
      end;
end;

{ ---- helpers ------------------------------------------------------------ }

{ mean foil level of one column, top band and bottom band together }
function CoFoilLevel(const Plane: TRasterPlane8; const X: Integer): Double;
var
  Y, N, S: Integer;
begin
  S := 0;
  N := 0;
  for Y := 4 to CoFoilH - 4 do
    begin
      Inc(S, Plane.Pixel[X, Y]);
      Inc(N);
    end;
  for Y := CoCoatingBot + 4 to Plane.Height - 4 do
    begin
      Inc(S, Plane.Pixel[X, Y]);
      Inc(N);
    end;
  if N <= 0 then
      Result := 1
  else
      Result := S / N;
end;

function CoColumnMean(const Plane: TRasterPlane8; const X: Integer): Double;
var
  Y, N, S: Integer;
begin
  S := 0;
  N := 0;
  for Y := CoCoatingTop + 4 to CoCoatingBot - 4 do
    begin
      Inc(S, Plane.Pixel[X, Y]);
      Inc(N);
    end;
  if N <= 0 then
      Result := 0
  else
      Result := S / N;
end;

{ median by selection: the sample is small enough to sort in place }
function CoMedian(var Values: TArray<Double>; const Count: Integer): Double;
var
  I, J: Integer;
  T: Double;
begin
  if Count <= 0 then
      Exit(0);
  for I := 1 to Count - 1 do
    begin
      T := Values[I];
      J := I - 1;
      while (J >= 0) and (Values[J] > T) do
        begin
          Values[J + 1] := Values[J];
          Dec(J);
        end;
      Values[J + 1] := T;
    end;
  if Odd(Count) then
      Result := Values[Count div 2]
  else
      Result := (Values[Count div 2 - 1] + Values[Count div 2]) / 2;
end;

function CoColumnMedian(const Plane: TRasterPlane8; const X: Integer): Double;
var
  Y, N: Integer;
  Buf: TArray<Double>;
begin
  SetLength(Buf, CoCoatingBot - CoCoatingTop + 1);
  N := 0;
  for Y := CoCoatingTop + 4 to CoCoatingBot - 4 do
    begin
      Buf[N] := Plane.Pixel[X, Y];
      Inc(N);
    end;
  Result := CoMedian(Buf, N);
end;

{ ---- R2 / R4: bare-foil normalised straight line ------------------------ }

function CoRouteLinear(const Plane: TRasterPlane8; const M: TCoModel;
  const UseMedian: Boolean; const Slope: Double): TArray<Double>;
var
  Z, X1, X2, X: Integer;
  SumIc, Lm, Lrel, Ic, T: Double;
begin
  SetLength(Result, CoZoneCount);
  for Z := 0 to CoZoneCount - 1 do
    begin
      if not CoZoneRect(Z, X1, X2) then
          Continue;
      SumIc := 0;
      for X := X1 to X2 do
        begin
          Lm := CoFoilLevel(Plane, X);
          Lrel := Lm / M.FoilGray;
          if Lrel < 0.2 then
              Lrel := 0.2;
          if UseMedian then
              Ic := CoColumnMedian(Plane, X) / Lrel
          else
              Ic := CoColumnMean(Plane, X) / Lrel;
          SumIc := SumIc + Ic;
        end;
      Ic := SumIc / (X2 - X1 + 1);
      T := M.NominalUM + (M.BaseGray - Ic) / Slope;
      Result[Z] := T;
    end;
end;

{ ---- R3 / R5: bare-foil normalised Beer-Lambert ------------------------- }

function CoRouteLog(const Plane: TRasterPlane8; const M: TCoModel): TArray<Double>;
var
  Z, X1, X2, X: Integer;
  SumLn, Lm, Lrel, T: Double;
begin
  SetLength(Result, CoZoneCount);

  for Z := 0 to CoZoneCount - 1 do
    begin
      if not CoZoneRect(Z, X1, X2) then
          Continue;
      SumLn := 0;
      for X := X1 to X2 do
        begin
          { illumination comes from the bare foil in the same column }
          Lrel := CoFoilLevel(Plane, X) / M.FoilGray;
          if Lrel < 0.2 then
              Lrel := 0.2;
          { the darkness is multiplicative, so average its logarithm: that is
            the only way a bright speck cannot outweigh the film itself }
          SumLn := SumLn + Ln(CoColumnMean(Plane, X) / Lrel);
        end;
      SumLn := SumLn / (X2 - X1 + 1);
      Lm := Exp(SumLn);
      if Lm < 1 then
          Lm := 1;
      T := -Ln(Lm / M.FoilGray) / M.Alpha;
      Result[Z] := T;
    end;
end;

{ ---- entry -------------------------------------------------------------- }

function CoAnalyze(const Plane: TRasterPlane8; const Route: Integer;
  const M: TCoModel): TCoResult;
var
  Watch: TZStopwatch;
  Z, X1, X2, X, Y, N, S: Integer;
  Arr, Truth: TArray<Double>;
  SumErr, Mean: Double;
begin
  Watch := TZStopwatch.StartNew;
  FillChar(Result, SizeOf(Result), 0);
  Result.Route := Route;
  Result.Mask := nil;
  Truth := CoTruthUM;
  SetLength(Arr, CoZoneCount);

  if Route = 1 then
    begin
      { R1 ignores the bare foil completely: flat field, one calibration }
      for Z := 0 to CoZoneCount - 1 do
        begin
          if not CoZoneRect(Z, X1, X2) then
              Continue;
          S := 0;
          N := 0;
          for X := X1 to X2 do
            for Y := CoCoatingTop + 4 to CoCoatingBot - 4 do
              begin
                Inc(S, Plane.Pixel[X, Y]);
                Inc(N);
              end;
          if N <= 0 then
              Mean := 0
          else
              Mean := S / N;
          Arr[Z] := M.NominalUM + (M.BaseGray - Mean) / M.Slope;
        end;
    end
  else if Route = 2 then
      Arr := CoRouteLinear(Plane, M, False, M.Slope)
  else if Route = 3 then
      Arr := CoRouteLog(Plane, M)
  else if Route = 4 then
      Arr := CoRouteLinear(Plane, M, True, M.Slope)
  else
      { the same strip, the same light, but a calibration carried over from
        another slurry: the straight line is twice as steep as this film }
      Arr := CoRouteLinear(Plane, M, False, M.SlopeAlt);

  Result.Valid := True;
  SumErr := 0;
  Result.Worst := 0;
  for Z := 0 to CoZoneCount - 1 do
    begin
      Result.ThickUM[Z] := Arr[Z];
      Result.ErrPct[Z] := (Arr[Z] - Truth[Z]) / Truth[Z] * 100;
      SumErr := SumErr + Abs(Result.ErrPct[Z]);
      if Abs(Result.ErrPct[Z]) > Abs(Result.ErrPct[Result.Worst]) then
          Result.Worst := Z;
    end;
  Result.MAE := SumErr / CoZoneCount;
  Watch.Stop;
  Result.Ms := Watch.Elapsed.TotalMilliseconds;
end;

procedure CoRelease(var R: TCoResult);
begin
  if R.Mask <> nil then
      R.Mask.Free;
  R.Mask := nil;
end;

function CoRouteName(const Route: Integer): string;
begin
  case Route of
    1: Result := 'R1 flat field';
    2: Result := 'R2 foil normalised';
    3: Result := 'R3 beer lambert';
    4: Result := 'R4 median robust';
  else
    Result := 'R5 stale calibration';
  end;
end;

function CoRouteSteps(const Route: Integer): string;
begin
  case Route of
    1: Result := '灰度均值|固定标定|直接反算';
    2: Result := '裸箔归一|分段均值|直线反算';
    3: Result := '裸箔归一|对数域|指数反算';
    4: Result := '裸箔归一|行列中位|直线反算';
  else
    Result := '两端取光|线性插值|指数反算';
  end;
end;

function CoTruthText(const Index: Integer): string;
var
  T: TArray<Double>;
begin
  T := CoTruthUM;
  if (Index < 0) or (Index >= CoZoneCount) then
      Exit('--');
  Result := Format('%.0f um', [T[Index]]);
end;

function CoThickText(const Value: Double): string;
begin
  Result := Format('%.1f um', [Value]);
end;

function CoPctText(const Value: Double): string;
begin
  if Value < 0 then
      Result := Format('%.1f%%', [Value])
  else
      Result := '+' + Format('%.1f%%', [Value]);
end;

function CoPlaneRaster(const Plane: TRasterPlane8): TMRaster;
var
  X, Y, V: Integer;
begin
  Result := NewRaster;
  Result.SetSize(Plane.Width, Plane.Height);
  for Y := 0 to Plane.Height - 1 do
    for X := 0 to Plane.Width - 1 do
      begin
        V := Plane.Pixel[X, Y];
        Result.Pixel[X, Y] := RColor(V, V, V);
      end;
end;

end.
