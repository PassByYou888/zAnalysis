unit Z.Industry.RopeLay;

{
  Z.Industry.RopeLay - the lay angle of a steel wire rope, measured from a
  photograph.

  The problem: a rope inspection is mostly about the lay.  If the wires are
  laid at the wrong angle for the rope diameter, the rope is either too stiff
  to bend over a sheave or it opens up under load and the wires fret against
  each other; both show up months later as broken wires, and both are
  invisible on a photograph to a human eye without a reference.

  Method:
    1. grey plane.  Colour carries nothing here: the wires are all the same
       steel, the only signal is the shading across each wire;
    2. Sobel gradient.  The wires are elongated ridges, so the gradient points
       across the wire, which is ninety degrees away from the lay;
    3. orientation histogram over 0..180 degrees in three degree bins, where
       each pixel votes with its gradient magnitude.  Magnitude weighting is
       the reason this works on a photograph with uneven light: a dark corner
       contributes little, not a spurious peak;
    4. the peak bin, refined by the weighted centroid of the bin and its two
       neighbours, is the gradient direction; the lay direction is that plus
       ninety degrees, folded into 0..180;
    5. the same vote is repeated on a four by three grid.  The rope bends
       across the frame, so the local angles drift; the median of the blocks is
       the answer and the spread is the evidence that it is one rope;
    6. the lay length follows from the geometry of a helix: a wire that
       advances one lay length per turn sits at tan(lay) = pi*diameter/lay, so
       lay = pi*diameter/tan(lay).

  What the unit refuses to pretend:
    * the sample is a section of rope seen from outside, not a cross section.
      What is measured is the visible wire direction on one side of the rope,
      which is the lay angle of the outer layer.  An inner layer is invisible;
    * the diameter in millimetres is an input, not a measurement: the unit
      never guesses a scale from the picture;
    * the angle is the visible one.  Where a strand curves away from the
      camera the local angle reads a few degrees off, which is why the median
      of twelve blocks, not one number, is reported;
    * no defect classification.  A broken wire is a local event that this
      histogram deliberately averages away.

  Determinism: bins are integers, ties break on the lower bin index.
}

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base;

const
  RpBinCount = 60;
  RpBinDeg = 180.0 / RpBinCount;
  { a four by three grid of blocks for the local angle test }
  RpBlockCols = 4;
  RpBlockRows = 3;
  RpRegionCount = RpBlockCols * RpBlockRows;

type
  TRpResult = record
    Valid: Boolean;
    Width, Height: Integer;
    EdgeThreshold: Integer;
    EdgeShare: Double;
    { gradient direction at the peak, degrees 0..180 }
    PeakGradDeg: Double;
    { lay direction folded to 0..90 degrees away from the horizontal axis }
    WireDeg: Double;
    PeakWeight: Double;
    { peak bin weight / total weight, in percent }
    PeakShare: Double;
    MedianWeight: Double;
    { the twelve local wire directions, row major; -1 means the block had
      no pixel above the threshold and took no part in the median }
    RegionDeg: array [0 .. RpRegionCount - 1] of Double;
    { median of the twelve, and the largest distance from it }
    RegionMedianDeg: Double;
    RegionSpreadDeg: Double;
    { lay length from the helix relation, mm, and as a multiple of the
      declared strand diameter }
    LayMm: Double;
    LayRatio: Double;
    { raw orientation histogram, for the page that draws it }
    Hist: array [0 .. RpBinCount - 1] of Double;
  end;

  { The declared inputs.  Nothing here is measured from the picture. }
  TRpModel = record
    StrandMm: Double;
    PxPerMm: Double;
    EdgeThreshold: Integer;
    NominalLayLow: Double;   { accepted lay / diameter range }
    NominalLayHigh: Double;
  end;

function RpDefaultModel: TRpModel;

function RpPlaneOf(const Src: TMRaster): TRasterPlane8;

{ Gradient magnitude as a grey raster, for the page that shows the edges. }
function RpEdgeRaster(const Plane: TRasterPlane8;
  const Threshold: Integer): TMRaster;

{ The whole measurement. }
function RpFold90(const Deg: Double): Double;

function RpMedianOf(const V: array of Double; const N: Integer): Double;

function RpAnalyze(const Plane: TRasterPlane8; const M: TRpModel): TRpResult;

{ Source with the measured lay direction drawn across it: three parallel
  lines, which is what a technician would draw with a ruler. }
function RpLayRaster(const Src: TMRaster; const R: TRpResult;
  const Accent: TRColor): TMRaster;

{ Wire direction the lay would need for a given lay length. }
function RpWireDegFor(const LayMm, StrandMm: Double): Double;

{ ---- inspection economics ----------------------------------------------- }

type
  TRpCaseModel = record
    RopesPerYear: Double;
    MinutesPerRope: Double;
    YuanPerHour: Double;
    OutOfToleranceShare: Double;
    MissShare: Double;
    CostPerFailure: Double;
    CameraYuanPerRope: Double;
  end;

  TRpMoney = record
    LaborSaved: Double;
    MissedLossBefore: Double;
    MissedLossAfter: Double;
    CameraCost: Double;
    GainPerYear: Double;
    GainPerRope: Double;
  end;

function RpDefaultCase: TRpCaseModel;
function RpMoneyOf(const M: TRpCaseModel): TRpMoney;
function RpGainAt(const M: TRpCaseModel; const OutOfTolerance: Double): Double;

implementation

{ fpc rejects an ordinal to real typecast such as Double(i) ('Illegal type
  conversion'); an assignment widens implicitly, so this helper keeps the
  Sobel call sites readable and compiles on both Delphi and fpc. }
function RpDbl(const V: Int64): Double; inline;
begin
  Result := V;
end;

function RpDefaultModel: TRpModel;
begin
  { a forty millimetre six strand rope, seen from outside; the gate is about
    the median gradient of the sample, so roughly half of the pixels vote }
  Result.StrandMm := 40.0;
  Result.PxPerMm := 16.0;
  Result.EdgeThreshold := 380;
  Result.NominalLayLow := 5.0;
  Result.NominalLayHigh := 8.5;
end;

function RpPlaneOf(const Src: TMRaster): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  Result.BuildFromRaster(Src, gmAverage);
end;

function RpDefaultCase: TRpCaseModel;
begin
  Result.RopesPerYear := 60000.0;
  Result.MinutesPerRope := 3.0;
  Result.YuanPerHour := 45.0;
  Result.OutOfToleranceShare := 0.02;
  Result.MissShare := 0.25;
  Result.CostPerFailure := 600.0;
  Result.CameraYuanPerRope := 0.05;
end;

{ Sobel magnitudes into two single arrays; the caller owns them. }
procedure RpGradient(const Plane: TRasterPlane8; out Gx, Gy: TArray<Single>;
  out MagMax: Double);
var
  W, H, X, Y, I: Integer;
  G: PByte;
  A, B: Double;
begin
  W := Plane.Width;
  H := Plane.Height;
  SetLength(Gx, W * H);
  SetLength(Gy, W * H);
  G := Plane.Bits;
  MagMax := 0;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        I := Y * W + X;
        if (X = 0) or (Y = 0) or (X = W - 1) or (Y = H - 1) then
          begin
            Gx[I] := 0;
            Gy[I] := 0;
            Continue;
          end;
        A := RpDbl(G[I - W + 1]) + 2 * RpDbl(G[I + 1]) + RpDbl(G[I + W + 1])
          - RpDbl(G[I - W - 1]) - 2 * RpDbl(G[I - 1]) - RpDbl(G[I + W - 1]);
        B := RpDbl(G[I + W - 1]) + 2 * RpDbl(G[I + W]) + RpDbl(G[I + W + 1])
          - RpDbl(G[I - W - 1]) - 2 * RpDbl(G[I - W]) - RpDbl(G[I - W + 1]);
        Gx[I] := A;
        Gy[I] := B;
        if Abs(A) + Abs(B) > MagMax then
            MagMax := Abs(A) + Abs(B);
      end;
  if MagMax < 1 then
      MagMax := 1;
end;

function RpEdgeRaster(const Plane: TRasterPlane8; const Threshold: Integer): TMRaster;
var
  W, H, X, Y, I: Integer;
  Gx, Gy: TArray<Single>;
  MagMax, V: Double;
  X1, Y1: Integer;
begin
  W := Plane.Width;
  H := Plane.Height;
  RpGradient(Plane, Gx, Gy, MagMax);
  Result := NewRaster;
  Result.SetSize(W, H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        I := Y * W + X;
        V := Sqrt(Sqr(Gx[I]) + Sqr(Gy[I]));
        { the gate is in gradient units, the picture is in bytes, so the
          survivor is scaled by the largest magnitude of this plane }
        if V < Threshold then
            X1 := 0
        else
          begin
            X1 := Round(Min(255, V / MagMax * 255));
            if X1 < 40 then
                X1 := 40;
          end;
        Y1 := X1;
        Result.Pixel[X, Y] := RColor(Byte(X1), Byte(Y1), Byte(X1));
      end;
end;

function RpWireDegFor(const LayMm, StrandMm: Double): Double;
begin
  if (LayMm <= 0) or (StrandMm <= 0) then
      Result := 0
  else
      Result := RadToDeg(ArcTan(Pi * StrandMm / LayMm));
end;

function RpFold90(const Deg: Double): Double;
var
  D: Double;
begin
  D := Deg;
  while D >= 180 do
      D := D - 180;
  while D < 0 do
      D := D + 180;
  if D > 90 then
      D := 180 - D;
  Result := D;
end;

function RpMedianOf(const V: array of Double; const N: Integer): Double;
var
  I, J: Integer;
  T: Double;
  Buf: array of Double;
begin
  Result := 0;
  if N <= 0 then
      Exit;
  SetLength(Buf, N);
  for I := 0 to N - 1 do
      Buf[I] := V[I];
  for I := 1 to N - 1 do
    begin
      T := Buf[I];
      J := I - 1;
      while (J >= 0) and (Buf[J] > T) do
        begin
          Buf[J + 1] := Buf[J];
          Dec(J);
        end;
      Buf[J + 1] := T;
    end;
  if Odd(N) then
      Result := Buf[N div 2]
  else
      Result := (Buf[N div 2 - 1] + Buf[N div 2]) / 2;
end;

function RpAnalyze(const Plane: TRasterPlane8; const M: TRpModel): TRpResult;
var
  W, H, X, Y, I, K, Bin, BestBin, EdgeCount: Integer;
  R, C, X1, X2, Y1, Y2, Idx, BestB, BB: Integer;
  Gx, Gy: TArray<Single>;
  MagMax, V, Angle, A, Peak, SumPeak, SumOther, Median: Double;
  SortBuf: TArray<Double>;
  Hist, BlockHist: array [0 .. RpBinCount - 1] of Double;
  Total: Double;
  BinW: Double;
  Wire: Double;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Valid := False;
  if (Plane = nil) or Plane.IsEmpty then
      Exit;
  W := Plane.Width;
  H := Plane.Height;
  Result.Width := W;
  Result.Height := H;
  Result.EdgeThreshold := M.EdgeThreshold;

  RpGradient(Plane, Gx, Gy, MagMax);
  BinW := 180.0 / RpBinCount;
  for I := 0 to RpBinCount - 1 do
      Hist[I] := 0;
  Total := 0;
  EdgeCount := 0;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        I := Y * W + X;
        V := Sqrt(Sqr(Gx[I]) + Sqr(Gy[I]));
        if V < M.EdgeThreshold then
            Continue;
        Inc(EdgeCount);
        Angle := RadToDeg(ArcTan2(Gy[I], Gx[I]));
        if Angle < 0 then
            Angle := Angle + 180;
        if Angle >= 180 then
            Angle := Angle - 180;
        Bin := Trunc(Angle / BinW);
        if Bin >= RpBinCount then
            Bin := RpBinCount - 1;
        Hist[Bin] := Hist[Bin] + V;
        Total := Total + V;
      end;

  Result.EdgeShare := EdgeCount / (W * H);
  if Total <= 0 then
      Exit;

  BestBin := 0;
  for I := 1 to RpBinCount - 1 do
      if Hist[I] > Hist[BestBin] then
          BestBin := I;

  SumPeak := 0;
  SumOther := 0;
  Peak := 0;
  for K := -1 to 1 do
    begin
      Bin := BestBin + K;
      if Bin < 0 then
          Bin := Bin + RpBinCount;
      if Bin >= RpBinCount then
          Bin := Bin - RpBinCount;
      Peak := Peak + Hist[Bin] * (BestBin + K);
      SumPeak := SumPeak + Hist[Bin];
    end;
  Result.PeakGradDeg := (Peak / SumPeak + 0.5) * BinW;
  if Result.PeakGradDeg < 0 then
      Result.PeakGradDeg := Result.PeakGradDeg + 180;
  if Result.PeakGradDeg >= 180 then
      Result.PeakGradDeg := Result.PeakGradDeg - 180;
  Result.PeakWeight := Hist[BestBin];
  Result.PeakShare := Hist[BestBin] / Total * 100;

  { median bin weight, so the page can say how flat the rest is }
  begin
    K := 0;
    SumOther := 0;
    for I := 0 to RpBinCount - 1 do
      begin
        SumOther := SumOther + Hist[I];
        Inc(K);
      end;
    Result.MedianWeight := SumOther / K;
  end;
  for I := 0 to RpBinCount - 1 do
      Result.Hist[I] := Hist[I];

  { wire direction: gradient plus ninety, folded to 0..90 }
  Wire := Result.PeakGradDeg + 90;
  if Wire >= 180 then
      Wire := Wire - 180;
  if Wire > 90 then
      Wire := 180 - Wire;
  Result.WireDeg := Wire;

  { local angles: the same vote on a four by three grid.  A rope laid across
    the frame bends, so each block answers on its own; -1 marks a block with
    nothing above the threshold, and those are left out of the median. }
  K := 0;
  for R := 0 to RpBlockRows - 1 do
    for C := 0 to RpBlockCols - 1 do
      begin
        for I := 0 to RpBinCount - 1 do
            BlockHist[I] := 0;
        X1 := C * W div RpBlockCols;
        X2 := (C + 1) * W div RpBlockCols;
        Y1 := R * H div RpBlockRows;
        Y2 := (R + 1) * H div RpBlockRows;
        for Y := Y1 to Y2 - 1 do
          for X := X1 to X2 - 1 do
            begin
              Idx := Y * W + X;
              V := Sqrt(Sqr(Gx[Idx]) + Sqr(Gy[Idx]));
              if V < M.EdgeThreshold then
                  Continue;
              A := RadToDeg(ArcTan2(Gy[Idx], Gx[Idx]));
              if A < 0 then
                  A := A + 180;
              if A >= 180 then
                  A := A - 180;
              BB := Trunc(A / BinW);
              if BB >= RpBinCount then
                  BB := RpBinCount - 1;
              BlockHist[BB] := BlockHist[BB] + V;
            end;
        BestB := 0;
        for I := 1 to RpBinCount - 1 do
            if BlockHist[I] > BlockHist[BestB] then
                BestB := I;
        if BlockHist[BestB] <= 0 then
            Result.RegionDeg[K] := -1
        else
            Result.RegionDeg[K] := RpFold90((BestB + 0.5) * BinW + 90);
        Inc(K);
      end;

  { median and spread over the blocks that answered }
  K := 0;
  for I := 0 to RpRegionCount - 1 do
    if Result.RegionDeg[I] >= 0 then
        Inc(K);
  SetLength(SortBuf, K);
  K := 0;
  for I := 0 to RpRegionCount - 1 do
    if Result.RegionDeg[I] >= 0 then
      begin
        SortBuf[K] := Result.RegionDeg[I];
        Inc(K);
      end;
  Median := RpMedianOf(SortBuf, Length(SortBuf));
  Result.RegionMedianDeg := Median;
  Result.RegionSpreadDeg := 0;
  for I := 0 to RpRegionCount - 1 do
    if (Result.RegionDeg[I] >= 0) and
       (Abs(Result.RegionDeg[I] - Median) > Result.RegionSpreadDeg) then
        Result.RegionSpreadDeg := Abs(Result.RegionDeg[I] - Median);

  { the robust answer is the block median, not the global peak }
  Wire := Median;

  Result.LayMm := Pi * M.StrandMm / Max(0.05, Tan(DegToRad(Wire)));
  if M.StrandMm > 0 then
      Result.LayRatio := Result.LayMm / M.StrandMm
  else
      Result.LayRatio := 0;

  Result.Valid := (Result.EdgeShare >= 0.10) and (Result.EdgeShare <= 0.98) and
    (Wire >= 3) and (Wire <= 60);
end;

function RpLayRaster(const Src: TMRaster; const R: TRpResult;
  const Accent: TRColor): TMRaster;
var
  W, H, X, Y, I, I2, G, Off: Integer;
  SinA, CosA, T: Double;
begin
  W := Src.Width;
  H := Src.Height;
  Result := NewRaster;
  Result.SetSize(W, H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
        Result.Pixel[X, Y] := RColor(Src.PixelRed[X, Y], Src.PixelGreen[X, Y],
          Src.PixelBlue[X, Y]);
  SinA := Sin(DegToRad(R.WireDeg));
  CosA := Cos(DegToRad(R.WireDeg));
  for G := -2 to 2 do
    begin
      Off := G * (H div 10);
      for I2 := 0 to W + H - 1 do
        begin
          { one line along the wire direction, offset across it }
          T := I2 - H;
          X := Round(T * CosA + Off * SinA + (W div 2));
          Y := Round(T * SinA - Off * CosA + (H div 2));
          for I := 0 to 1 do
            begin
              if (X + I >= 0) and (Y + I >= 0) and (X + I < W) and (Y + I < H) then
                  Result.Pixel[X + I, Y + I] := Accent;
              if (X + 2 >= 0) and (Y >= 0) and (X + 2 < W) and (Y < H) then
                  Result.Pixel[X + 2, Y] := Accent;
            end;
        end;
    end;
end;

function RpMoneyOf(const M: TRpCaseModel): TRpMoney;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.LaborSaved := M.RopesPerYear * (M.MinutesPerRope / 60.0) * M.YuanPerHour;
  Result.MissedLossBefore := M.RopesPerYear * M.OutOfToleranceShare * M.MissShare
    * M.CostPerFailure;
  Result.MissedLossAfter := M.RopesPerYear * M.OutOfToleranceShare * 0.10
    * M.CostPerFailure;
  Result.CameraCost := M.RopesPerYear * M.CameraYuanPerRope;
  Result.GainPerYear := Result.LaborSaved + Result.MissedLossBefore
    - Result.MissedLossAfter - Result.CameraCost;
  if M.RopesPerYear > 0 then
      Result.GainPerRope := Result.GainPerYear / M.RopesPerYear;
end;

function RpGainAt(const M: TRpCaseModel; const OutOfTolerance: Double): Double;
var
  T: TRpCaseModel;
  R: TRpMoney;
begin
  T := M;
  T.OutOfToleranceShare := OutOfTolerance;
  R := RpMoneyOf(T);
  Result := R.GainPerYear;
end;

end.
