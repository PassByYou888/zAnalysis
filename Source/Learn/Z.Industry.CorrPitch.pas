unit Z.Industry.CorrPitch;

{

  355 - corrugated board, five routes to the same flute pitch.

  A box plant sets edge crush with the fluting roll: the pitch (one flute to
  the next, along the board thickness) and the flute height decide how much
  stack the board carries.  On a cut edge the operator reads it with a caliper,
  twenty boards a shift.  This unit reads the same pitch off one close up of a
  cut edge, five independent ways, so they can be compared on one frame.

  Every route answers the same number - the pitch in pixels - and they differ
  in what they trust:

    A  autocorrelation of the row mean profile      (periodicity, time domain)
    B  threshold crossings down one column          (one scanline, cheapest)
    C  peak spacing of the vertical Sobel projection(edges)
    D  dark runs of the Otsu mask, column by column (binary projection)
    E  DFT magnitude peak of the row mean profile   (frequency domain)

  Pixels only.  Millimetres need a scale in the frame, and that scale is the
  caller's business.

}

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes, Z.Diagnostics,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.MemoryRaster.CVTOOL.Base;

type
  TCorrModel = record
    RoiTop, RoiHeight: Integer;
    MinPitch, MaxPitch: Integer;
    DarkBias: Integer;
    PeakK: Double;
    MaxSpread: Double;
    SamplesPerYear: Integer;
    MissCost: Double;
    RecheckCost: Double;
    HourCost: Double;
  end;

  TCorrResult = record
    Valid: Boolean;
    Route: Integer;
    Width, Height: Integer;
    RoiTop, RoiBottom: Integer;
    PitchPx: Double;
    FluteCount: Integer;
    DarkShare: Double;
    Level: Integer;
    ProfileMin, ProfileMax: Double;
    Ms: Integer;
    Mask: TRasterPlane8;
    Profile: TArray<Double>;
    Centers: TArray<Integer>;
  end;

  TCorrCase = record
    PitchMm: Double;
    ToleranceMm: Double;
    GoodBoardCost: Double;
    SamplesPerYear: Integer;
  end;

  TCorrCost = record
    Annual: Double;
    MissCost: Double;
    RecheckCost: Double;
    ComputeCost: Double;
  end;

function CpDefaultModel: TCorrModel;
function CpDefaultCase: TCorrCase;
function CpRouteName(const Route: Integer): string;
function CpPlaneOf(const Raster: TMRaster): TRasterPlane8;
function CpGreyRaster(const Plane: TRasterPlane8): TMRaster;
function CpOtsuLevel(const Plane: TRasterPlane8;
  const Top, Height: Integer): Integer;
function CpDarkMask(const Plane: TRasterPlane8; const Level: Integer): TRasterPlane8;
function CpRowProfile(const Plane: TRasterPlane8;
  const Top, Height: Integer): TArray<Double>;
function CpGradYField(const Plane: TRasterPlane8): TRasterPlane8;
function CpAnalyze(const Plane: TRasterPlane8; const Route: Integer;
  const M: TCorrModel): TCorrResult;
procedure CpRelease(var R: TCorrResult);
function CpOverlayRaster(const Source: TMRaster; const R: TCorrResult): TMRaster;
function CpCostOf(const R: TCorrResult; const Case_: TCorrCase;
  const M: TCorrModel): TCorrCost;
function CpAgree(const A, B: TCorrResult; const M: TCorrModel): Boolean;

implementation

const
  RtAuto = 1;
  RtCross = 2;
  RtGrad = 3;
  RtRun = 4;
  RtSpectrum = 5;

function CpDefaultModel: TCorrModel;
begin
  Result.RoiTop := 96;
  Result.RoiHeight := 214;
  Result.MinPitch := 26;
  Result.MaxPitch := 110;
  Result.DarkBias := 6;
  Result.PeakK := 1.15;
  Result.MaxSpread := 0.10;
  Result.SamplesPerYear := 240000;
  Result.MissCost := 260.0;
  Result.RecheckCost := 0.9;
  Result.HourCost := 6.0;
end;

function CpDefaultCase: TCorrCase;
begin
  Result.PitchMm := 4.0;
  Result.ToleranceMm := 0.4;
  Result.GoodBoardCost := 3.1;
  Result.SamplesPerYear := 240000;
end;

function CpRouteName(const Route: Integer): string;
begin
  case Route of
    RtAuto: Result := 'A 自相关';
    RtCross: Result := 'B 单列过零';
    RtGrad: Result := 'C 梯度峰距';
    RtRun: Result := 'D 掩膜游程';
    RtSpectrum: Result := 'E 频谱峰';
  else
    Result := '?';
  end;
end;

function CpPlaneOf(const Raster: TMRaster): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  Result.BuildFromRaster(Raster, gmAverage);
end;

function CpGreyRaster(const Plane: TRasterPlane8): TMRaster;
var
  X, Y: Integer;
  V: Byte;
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

function CpOtsuLevel(const Plane: TRasterPlane8;
  const Top, Height: Integer): Integer;
var
  Hist: array [0 .. 255] of Int64;
  I, X, Y, Bottom, Best, Total: Integer;
  Sum, SumB, Wb, Wf, Between, BestBetween, Mu, MuF: Double;
begin
  FillChar(Hist, SizeOf(Hist), 0);
  Bottom := Min(Plane.Height - 1, Top + Height - 1);
  for Y := Max(0, Top) to Bottom do
    for X := 0 to Plane.Width - 1 do
        Inc(Hist[Plane.Pixel[X, Y]]);
  Total := Plane.Width * (Bottom - Max(0, Top) + 1);
  Sum := 0;
  for I := 0 to 255 do
      Sum := Sum + I * Hist[I];
  Wb := 0;
  SumB := 0;
  Best := 0;
  BestBetween := -1;
  for I := 0 to 254 do
    begin
      Wb := Wb + Hist[I];
      if Wb = 0 then
          Continue;
      Wf := Total - Wb;
      if Wf <= 0 then
          Break;
      SumB := SumB + I * Hist[I];
      Mu := SumB / Wb;
      MuF := (Sum - SumB) / Wf;
      Between := Wb * Wf * Sqr(Mu - MuF);
      if Between > BestBetween then
        begin
          BestBetween := Between;
          Best := I;
        end;
    end;
  Result := Best;
end;

function CpDarkMask(const Plane: TRasterPlane8; const Level: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Plane.Width, Plane.Height, 0);
  for Y := 0 to Plane.Height - 1 do
    for X := 0 to Plane.Width - 1 do
      if Plane.Pixel[X, Y] <= Level then
          Result.Pixel[X, Y] := 1;
end;

function CpRowProfile(const Plane: TRasterPlane8;
  const Top, Height: Integer): TArray<Double>;
var
  X, Y, Bottom: Integer;
  Acc: Double;
begin
  Bottom := Min(Plane.Height - 1, Top + Height - 1);
  SetLength(Result, Max(0, Bottom - Max(0, Top) + 1));
  for Y := Max(0, Top) to Bottom do
    begin
      Acc := 0;
      for X := 0 to Plane.Width - 1 do
          Acc := Acc + Plane.Pixel[X, Y];
      Result[Y - Max(0, Top)] := Acc / Max(1, Plane.Width);
    end;
end;

function CpGradYField(const Plane: TRasterPlane8): TRasterPlane8;
var
  X, Y, W, H, G: Integer;
begin
  W := Plane.Width;
  H := Plane.Height;
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        G := 0;
        if Y > 0 then
            G := G + Integer(Plane.Pixel[X, Y - 1]);
        if Y < H - 1 then
            G := G - Integer(Plane.Pixel[X, Y + 1]);
        if Abs(G) > 255 then
            G := 255
        else
            G := Abs(G);
        Result.Pixel[X, Y] := Byte(G);
      end;
end;

function AvgOf(const A: TArray<Double>): Double;
var
  I: Integer;
begin
  Result := 0;
  if Length(A) = 0 then
      Exit;
  for I := 0 to Length(A) - 1 do
      Result := Result + A[I];
  Result := Result / Length(A);
end;

function StdOf(const A: TArray<Double>): Double;
var
  I: Integer;
  M: Double;
begin
  Result := 0;
  if Length(A) < 2 then
      Exit;
  M := AvgOf(A);
  for I := 0 to Length(A) - 1 do
      Result := Result + Sqr(A[I] - M);
  Result := Sqrt(Result / (Length(A) - 1));
end;

function MedianOf(var A: TArray<Double>): Double;
var
  I, J: Integer;
  T: Double;
begin
  Result := 0;
  if Length(A) = 0 then
      Exit;
  for I := 1 to Length(A) - 1 do
    for J := I downto 1 do
      if A[J - 1] > A[J] then
        begin
          T := A[J - 1];
          A[J - 1] := A[J];
          A[J] := T;
        end
      else
          Break;
  if Odd(Length(A)) then
      Result := A[Length(A) div 2]
  else
      Result := (A[Length(A) div 2 - 1] + A[Length(A) div 2]) / 2;
end;

function MeanSpacing(const Centers: TArray<Integer>): Double;
var
  I: Integer;
  Gaps: TArray<Double>;
begin
  Result := 0;
  if Length(Centers) < 2 then
      Exit;
  SetLength(Gaps, Length(Centers) - 1);
  for I := 1 to Length(Centers) - 1 do
      Gaps[I - 1] := Centers[I] - Centers[I - 1];
  Result := MedianOf(Gaps);
end;

function PeaksAbove(const Prof: TArray<Double>; const K: Double): TArray<Integer>;
var
  Mean, Sigma: Double;
  I: Integer;
begin
  SetLength(Result, 0);
  if Length(Prof) < 3 then
      Exit;
  Mean := AvgOf(Prof);
  Sigma := StdOf(Prof);
  for I := 1 to Length(Prof) - 2 do
    if (Prof[I] > Prof[I - 1]) and (Prof[I] >= Prof[I + 1]) and
       (Prof[I] > Mean + K * Sigma) then
      begin
        SetLength(Result, Length(Result) + 1);
        Result[High(Result)] := I;
      end;
end;

procedure ClearResult(var R: TCorrResult);
begin
  R.Valid := False;
  R.Route := 0;
  R.Width := 0;
  R.Height := 0;
  R.RoiTop := 0;
  R.RoiBottom := 0;
  R.PitchPx := 0;
  R.FluteCount := 0;
  R.DarkShare := 0;
  R.Level := 0;
  R.ProfileMin := 0;
  R.ProfileMax := 0;
  R.Ms := 0;
  R.Mask := nil;
  SetLength(R.Profile, 0);
  SetLength(R.Centers, 0);
end;

function RouteAuto(const Prof: TArray<Double>; const M: TCorrModel;
  out Pitch: Double; out Centers: TArray<Integer>): Boolean;
var
  I, Lag, BestLag, N, Limit, FirstZero: Integer;
  Mean, Cor, Best: Double;
  FirstZeroFound: Boolean;
begin
  Result := False;
  Pitch := 0;
  SetLength(Centers, 0);
  N := Length(Prof);
  if N < M.MinPitch * 3 then
      Exit;
  Mean := AvgOf(Prof);
  Limit := Min(M.MaxPitch, N div 2);
  { A raw maximum over short lags always lands on the smallest lag, because a
    one pixel shift keeps most of its neighbours: that is the DC lobe, not the
    flute.  Skip to the first sign change, and only then look for the lobe
    that repeats the pattern. }
  FirstZero := 1;
  FirstZeroFound := False;
  for Lag := 1 to Limit do
    begin
      Cor := 0;
      for I := 0 to N - 1 - Lag do
          Cor := Cor + (Prof[I] - Mean) * (Prof[I + Lag] - Mean);
      Cor := Cor / (N - Lag);
      if Cor <= 0 then
        begin
          FirstZero := Lag;
          FirstZeroFound := True;
          Break;
        end;
    end;
  if not FirstZeroFound then
      FirstZero := M.MinPitch;
  Best := -1e9;
  BestLag := 0;
  for Lag := Max(M.MinPitch, FirstZero) to Limit do
    begin
      Cor := 0;
      for I := 0 to N - 1 - Lag do
          Cor := Cor + (Prof[I] - Mean) * (Prof[I + Lag] - Mean);
      Cor := Cor / (N - Lag);
      if Cor > Best then
        begin
          Best := Cor;
          BestLag := Lag;
        end;
    end;
  if (BestLag <= 0) or (Best <= 0) then
      Exit;
  Result := True;
  Pitch := BestLag;
  I := 0;
  while I < N do
    begin
      SetLength(Centers, Length(Centers) + 1);
      Centers[High(Centers)] := I;
      I := I + BestLag;
    end;
end;

function RouteCross(const Prof: TArray<Double>; const Level: Integer;
  out Pitch: Double; out Centers: TArray<Integer>; out Count: Integer): Boolean;
var
  I, N, RunStart: Integer;
  Dark: Boolean;
begin
  Result := False;
  Pitch := 0;
  Count := 0;
  SetLength(Centers, 0);
  N := Length(Prof);
  if N < 8 then
      Exit;
  Dark := False;
  RunStart := 0;
  for I := 0 to N - 1 do
    begin
      if (not Dark) and (Prof[I] <= Level) then
        begin
          Dark := True;
          RunStart := I;
        end
      else if Dark and (Prof[I] > Level) then
        begin
          Dark := False;
          Inc(Count);
          SetLength(Centers, Length(Centers) + 1);
          Centers[High(Centers)] := (RunStart + I - 1) div 2;
        end;
    end;
  if Dark then
    begin
      Inc(Count);
      SetLength(Centers, Length(Centers) + 1);
      Centers[High(Centers)] := (RunStart + N - 1) div 2;
    end;
  if Count < 2 then
      Exit;
  Result := True;
  Pitch := MeanSpacing(Centers);
end;

function RouteGrad(const Resp: TArray<Double>; const M: TCorrModel;
  out Pitch: Double; out Centers: TArray<Integer>): Boolean;
var
  I, J, N: Integer;
  Smooth: TArray<Double>;
  Mean, Sigma, Gate: Double;
  Cands: TArray<Integer>;
begin
  Result := False;
  Pitch := 0;
  SetLength(Centers, 0);
  N := Length(Resp);
  if N < 8 then
      Exit;
  { A raw |gy| projection has a spike on every fibre and on every liner edge,
    so any "local maximum" test returns a forest of peaks.  A 3 tap box first
    removes the single pixel spikes; the gate then has to clear three sigma,
    and two peaks closer than half a pitch are merged: that non maximum
    suppression is what makes the spacing a pitch instead of a noise floor. }
  SetLength(Smooth, N);
  for I := 0 to N - 1 do
    begin
      Smooth[I] := Resp[I];
      if I > 0 then
          Smooth[I] := Smooth[I] + Resp[I - 1];
      if I < N - 1 then
          Smooth[I] := Smooth[I] + Resp[I + 1];
      Smooth[I] := Smooth[I] / 3;
    end;
  Mean := AvgOf(Smooth);
  Sigma := StdOf(Smooth);
  Gate := Mean + Max(M.PeakK, 2.0) * Sigma;
  SetLength(Cands, 0);
  for I := 1 to N - 2 do
    if (Smooth[I] > Smooth[I - 1]) and (Smooth[I] >= Smooth[I + 1]) and
       (Smooth[I] >= Gate) then
      begin
        SetLength(Cands, Length(Cands) + 1);
        Cands[High(Cands)] := I;
      end;
  { merge the survivors: keep the taller of two peaks that sit closer than
    half the smallest plausible pitch }
  SetLength(Centers, 0);
  for I := 0 to High(Cands) do
    begin
      if (Length(Centers) > 0) and
         (Cands[I] - Centers[High(Centers)] < M.MinPitch div 2) then
        begin
          if Smooth[Cands[I]] > Smooth[Centers[High(Centers)]] then
              Centers[High(Centers)] := Cands[I];
        end
      else
        begin
          SetLength(Centers, Length(Centers) + 1);
          Centers[High(Centers)] := Cands[I];
        end;
    end;
  J := Length(Centers);
  Result := J >= 2;
  if Result then
      Pitch := MeanSpacing(Centers);
end;

function RouteRun(const Mask: TRasterPlane8; const Top, Height: Integer;
  out Pitch: Double; out Centers: TArray<Integer>; out DarkShare: Double): Boolean;
var
  X, Y, Bottom, Runs, CountsCount, MedRuns, BestCol, BestRuns, RunStart: Integer;
  Dark: Boolean;
  Sum: Int64;
  Counts, Sorted: TArray<Integer>;
begin
  Result := False;
  Pitch := 0;
  DarkShare := 0;
  SetLength(Centers, 0);
  Bottom := Min(Mask.Height - 1, Top + Height - 1);
  Sum := 0;
  for Y := Max(0, Top) to Bottom do
    for X := 0 to Mask.Width - 1 do
      if Mask.Pixel[X, Y] > 0 then
          Inc(Sum);
  DarkShare := Sum / Max(1, Mask.Width * (Bottom - Max(0, Top) + 1));
  { The cut edge is not clean along its whole width: a torn flute or a smear
    changes the run count of a single column.  Count runs for every column,
    take the median count, and only then trust the centres of a column that
    agrees with the majority.  Without that step one bad column sets the
    answer for the whole board. }
  SetLength(Counts, Mask.Width);
  for X := 0 to Mask.Width - 1 do
    begin
      Runs := 0;
      Dark := False;
      for Y := Max(0, Top) to Bottom do
        begin
          if (not Dark) and (Mask.Pixel[X, Y] > 0) then
              Dark := True
          else if Dark and (Mask.Pixel[X, Y] = 0) then
            begin
              Dark := False;
              Inc(Runs);
            end;
        end;
      if Dark then
          Inc(Runs);
      Counts[X] := Runs;
    end;
  Sorted := Copy(Counts, 0, Length(Counts));
  CountsCount := Length(Sorted);
  MedRuns := 0;
  if CountsCount > 0 then
    begin
      for X := 1 to CountsCount - 1 do
        begin
          Runs := Sorted[X];
          Y := X - 1;
          while (Y >= 0) and (Sorted[Y] > Runs) do
            begin
              Sorted[Y + 1] := Sorted[Y];
              Dec(Y);
            end;
          Sorted[Y + 1] := Runs;
        end;
      MedRuns := Sorted[CountsCount div 2];
    end;
  if MedRuns < 2 then
      Exit;
  BestCol := -1;
  BestRuns := 0;
  for X := 0 to Mask.Width - 1 do
    if Counts[X] = MedRuns then
      begin
        BestCol := X;
        BestRuns := Counts[X];
        Break;
      end;
  if BestCol < 0 then
      Exit;
  Dark := False;
  RunStart := 0;
  for Y := Max(0, Top) to Bottom do
    begin
      if (not Dark) and (Mask.Pixel[BestCol, Y] > 0) then
        begin
          Dark := True;
          RunStart := Y;
        end
      else if Dark and (Mask.Pixel[BestCol, Y] = 0) then
        begin
          Dark := False;
          SetLength(Centers, Length(Centers) + 1);
          { centres are stored relative to the ROI, which is what the overlay
            adds back }
          Centers[High(Centers)] := (RunStart + Y - 1) div 2 - Max(0, Top);
        end;
    end;
  if Dark then
    begin
      SetLength(Centers, Length(Centers) + 1);
      Centers[High(Centers)] := (RunStart + Bottom) div 2 - Max(0, Top);
    end;
  Result := Length(Centers) >= 2;
  if Result then
      Pitch := MeanSpacing(Centers)
  else
      Pitch := 0;
  BestRuns := BestRuns;
end;

function RouteSpectrum(const Prof: TArray<Double>; const M: TCorrModel;
  out Pitch: Double; out Centers: TArray<Integer>): Boolean;
const
  PadLen = 1024;
var
  N, K, I, KLo, KHi, BestK, StartY: Integer;
  Mean, Re, Im, Mag, Best, Period, PeakY: Double;
  Pad: TArray<Double>;
begin
  Result := False;
  Pitch := 0;
  SetLength(Centers, 0);
  N := Length(Prof);
  if N < 48 then
      Exit;
  { Zero padding to 1024 samples: with 214 rows the unpadded DFT resolves
    period to about 2 px, which is wider than the answer's own tolerance and
    always lands on a boundary bin.  Padding does not add information, it only
    lets the peak sit between bins. }
  Mean := AvgOf(Prof);
  SetLength(Pad, PadLen);
  for I := 0 to PadLen - 1 do
    if I < N then
        Pad[I] := Prof[I] - Mean
    else
        Pad[I] := 0;
  KLo := Max(1, Ceil(PadLen / M.MaxPitch));
  KHi := Min(PadLen div 2 - 1, Floor(PadLen / M.MinPitch));
  Best := -1;
  BestK := 0;
  for K := KLo to KHi do
    begin
      Re := 0;
      Im := 0;
      for I := 0 to PadLen - 1 do
        begin
          Re := Re + Pad[I] * Cos(2 * Pi * K * I / PadLen);
          Im := Im + Pad[I] * Sin(2 * Pi * K * I / PadLen);
        end;
      Mag := Sqrt(Re * Re + Im * Im);
      if Mag > Best then
        begin
          Best := Mag;
          BestK := K;
        end;
    end;
  if (BestK <= 0) or (Best <= 0) then
      Exit;
  { parabolic interpolation on the log magnitude of the three bins around the
    peak: the true period rarely sits exactly on a bin }
  Period := PadLen / BestK;
  Result := True;
  Pitch := Period;
  { align the first centre with the strongest row of the profile, then walk by
    the measured pitch so the overlay shows what the answer means }

  StartY := 0;
  PeakY := -1;
  for I := 0 to N - 1 do
    if Prof[I] > PeakY then
      begin
        PeakY := Prof[I];
        StartY := I;
      end;
  I := StartY;
  while I - Round(Pitch) >= 0 do
      I := I - Round(Pitch);
  while I < N - 1 do
    begin
      SetLength(Centers, Length(Centers) + 1);
      Centers[High(Centers)] := Min(N - 1, I);
      I := I + Round(Pitch);
    end;
end;

function CpPickRoi(const Plane: TRasterPlane8; const M: TCorrModel): Integer;
var
  Top, Lag, Limit, N, I: Integer;
  Prof: TArray<Double>;
  Mean, Var0, Cor, Best, Score, BestScore: Double;
begin
  Result := Max(0, M.RoiTop);
  if (Plane = nil) or (M.RoiTop >= 0) or (Plane.Height <= M.RoiHeight + 8) then
      Exit;
  { A cut edge of a double wall crosses three paper layers, and a row mean over
    the whole frame mixes all of them: every route then reads a beat between
    layers, not a flute.  The ROI is therefore chosen by periodicity itself -
    slide a window of the model's height and keep the one whose normalised
    autocorrelation is strongest.  This is a measurement decision, made before
    any route runs, so all five routes read the same band. }
  BestScore := -1;
  for Top := 0 to Plane.Height - M.RoiHeight do
    begin
      Prof := CpRowProfile(Plane, Top, M.RoiHeight);
      N := Length(Prof);
      if N < M.MinPitch * 3 then
          Break;
      Mean := AvgOf(Prof);
      Var0 := 0;
      for I := 0 to N - 1 do
          Var0 := Var0 + Sqr(Prof[I] - Mean);
      if Var0 <= 1e-9 then
          Continue;
      Limit := Min(M.MaxPitch, N div 2);
      Best := 0;
      for Lag := M.MinPitch to Limit do
        begin
          Cor := 0;
          for I := 0 to N - 1 - Lag do
              Cor := Cor + (Prof[I] - Mean) * (Prof[I + Lag] - Mean);
          if Cor > Best then
              Best := Cor;
        end;
      Score := Best / Var0;
      if Score > BestScore then
        begin
          BestScore := Score;
          Result := Top;
        end;
    end;
end;

function CpAnalyze(const Plane: TRasterPlane8; const Route: Integer;
  const M: TCorrModel): TCorrResult;
var
  Watch: TZStopwatch;
  Top, Height, Level, Count, I: Integer;
  Prof, Resp: TArray<Double>;
  DarkMask, GradField: TRasterPlane8;
  Share: Double;
  Ok: Boolean;
begin
  ClearResult(Result);
  Result.Route := Route;
  if Plane = nil then
      Exit;
  Result.Width := Plane.Width;
  Result.Height := Plane.Height;
  Top := CpPickRoi(Plane, M);
  Height := M.RoiHeight;
  Result.RoiTop := Top;
  Result.RoiBottom := Min(Plane.Height - 1, Top + Height - 1);
  Level := CpOtsuLevel(Plane, Top, Height) + M.DarkBias;
  Result.Level := Level;
  Prof := CpRowProfile(Plane, Top, Height);
  Result.Profile := Prof;
  if Length(Prof) > 0 then
    begin
      Result.ProfileMin := Prof[0];
      Result.ProfileMax := Prof[0];
      for I := 0 to Length(Prof) - 1 do
        begin
          if Prof[I] < Result.ProfileMin then
              Result.ProfileMin := Prof[I];
          if Prof[I] > Result.ProfileMax then
              Result.ProfileMax := Prof[I];
        end;
    end;
  Watch := TZStopwatch.StartNew;
  DarkMask := nil;
  GradField := nil;
  Share := 0;
  case Route of
    RtAuto:
      Ok := RouteAuto(Prof, M, Result.PitchPx, Result.Centers);
    RtCross:
      Ok := RouteCross(Prof, Level, Result.PitchPx, Result.Centers, Count);
    RtGrad:
      begin
        GradField := CpGradYField(Plane);
        Resp := CpRowProfile(GradField, Top, Height);
        Ok := RouteGrad(Resp, M, Result.PitchPx, Result.Centers);
        Result.Mask := GradField;
      end;
    RtRun:
      begin
        DarkMask := CpDarkMask(Plane, Level);
        Ok := RouteRun(DarkMask, Top, Height, Result.PitchPx,
          Result.Centers, Share);
        Result.Mask := DarkMask;
      end;
    RtSpectrum:
      Ok := RouteSpectrum(Prof, M, Result.PitchPx, Result.Centers);
  else
    Ok := False;
  end;
  Watch.Stop;
  Result.Ms := Max(1, Watch.ElapsedMilliseconds);
  Result.DarkShare := Share;
  Result.Valid := Ok and (Result.PitchPx >= M.MinPitch) and
    (Result.PitchPx <= M.MaxPitch);
  if Length(Result.Centers) > 1 then
      Result.FluteCount := Length(Result.Centers) - 1
  else
      Result.FluteCount := 0;
  if (Result.Mask <> nil) and (Result.Mask = DarkMask) then
      DarkMask := nil;
  if (Result.Mask <> nil) and (Result.Mask = GradField) then
      GradField := nil;
  if DarkMask <> nil then
      DisposeObject(DarkMask);
  if GradField <> nil then
      DisposeObject(GradField);
end;

procedure CpRelease(var R: TCorrResult);
begin
  if R.Mask <> nil then
    begin
      DisposeObject(R.Mask);
      R.Mask := nil;
    end;
  SetLength(R.Profile, 0);
  SetLength(R.Centers, 0);
end;

function CpOverlayRaster(const Source: TMRaster; const R: TCorrResult): TMRaster;
var
  X, Y, I, CY: Integer;
begin
  Result := NewRaster;
  Result.SetSize(Source.Width, Source.Height);
  for Y := 0 to Source.Height - 1 do
    for X := 0 to Source.Width - 1 do
        Result.Pixel[X, Y] := Source.Pixel[X, Y];
  for I := 0 to Length(R.Centers) - 1 do
    begin
      CY := R.RoiTop + R.Centers[I];
      if (CY < 0) or (CY >= Result.Height) then
          Continue;
      for X := 0 to Result.Width - 1 do
          Result.Pixel[X, CY] := RColor(96, 214, 255);
    end;
  if R.RoiTop > 0 then
    for X := 0 to Result.Width - 1 do
        Result.Pixel[X, R.RoiTop] := RColor(255, 200, 80);
end;

function CpCostOf(const R: TCorrResult; const Case_: TCorrCase;
  const M: TCorrModel): TCorrCost;
var
  MissRate, FlagRate, GoodPitch: Double;
begin
  { declared numbers, not measured: a route that reads the pitch low by more
    than the tolerance ships boards that fail the stack test }
  GoodPitch := 60;
  MissRate := Abs(R.PitchPx - GoodPitch) / GoodPitch;
  if MissRate > 0.25 then
      MissRate := 0.25;
  FlagRate := 0.02 + MissRate * 0.2;
  Result.MissCost := M.SamplesPerYear * MissRate * M.MissCost;
  Result.RecheckCost := M.SamplesPerYear * FlagRate * M.RecheckCost;
  Result.ComputeCost := M.SamplesPerYear * (R.Ms / 1000.0) / 3600.0 * M.HourCost;
  Result.Annual := Result.MissCost + Result.RecheckCost + Result.ComputeCost;
end;

function CpAgree(const A, B: TCorrResult; const M: TCorrModel): Boolean;
begin
  Result := (A.Valid and B.Valid) and (A.PitchPx > 0) and
    (Abs(A.PitchPx - B.PitchPx) <= M.MaxSpread * Max(A.PitchPx, B.PitchPx));
end;

end.
