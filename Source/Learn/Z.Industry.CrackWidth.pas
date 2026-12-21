{

  Z.Industry.CrackWidth - one pain point, three routes, on one frame.

  A plaster wall with a vertical crack.  The site has to decide whether the
  crack is structural (0.3 mm and up: patch, engineer) or shrinkage
  (cosmetic).  Today it is judged by eye and by a ruler held against the wall.

  Route A - dark threshold.  Grey, one Otsu door, the longest component by
  height, then the median run width per row.  Cheap and local, but the door is
  global: a blurred edge passes it too, so the width reads wide.

  Route B - profile half depth.  The crack direction comes from a gradient
  orientation histogram; at every station a line is sampled across the crack
  and the width is the distance between the two half depth crossings.  No
  pixel is ever thresholded, so illumination and texture matter less, but it
  needs a direction and it is the slowest.

  Route C - edge pairing.  The centre of the stretch comes from the dark
  component; on either side of it the strongest signed horizontal gradient is
  taken as the flank, and the width is the distance between the two flanks.
  Nothing is filtered, so it is the fastest of the three, but a steep step in
  the plaster shadow is a flank just as good as the crack itself, and the width
  reads wide.

  All three report the same quantity in the same unit: the crack width in
  pixels, and millimetres through a declared scale.

}

unit Z.Industry.CrackWidth;

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes, Z.Diagnostics,
  Z.Core, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.ConnectedComponents;

type
  TCwResult = record
    Valid: Boolean;
    Route: Integer;
    Width, Height: Integer;
    Level: Integer;
    { the length of the stretch that was measured, in rows }
    RunLen: Integer;
    WidthPx: Double;
    Ms: Double;
    { route B only }
    DirDeg: Double;
    Stations: Integer;
    { per station widths (route B) or per row widths (A and C) }
    Widths: TArray<Double>;
    { the grey profile of one station, for the page chart }
    Curve: TArray<Double>;
    Mask: TRasterPlane8;
  end;

  TCwModel = record
    PxPerMm: Double;
    { how far from the crack centre a profile is sampled, in pixels }
    HalfSpan: Integer;
    { one station every this many rows }
    StationStep: Integer;
  { half length of the horizontal line used by the closing / black hat }
    LineHalf: Integer;
    { a stretch shorter than this in rows does not count as a crack }
    MinRun: Integer;
    { the width, in mm, above which the crack is structural - declared }
    WarnMm: Double;
  end;

  TCwCaseModel = record
    WallsPerYear: Double;
    YuanPerMiss: Double;
    YuanPerComputeHour: Double;
    MissRateA, MissRateB, MissRateC: Double;
  end;

  TCwCost = record
    Route: Integer;
    MsPerWall: Double;
    MissRate: Double;
    ComputePerWall: Double;
    MissLoss: Double;
    ComputeCost: Double;
    Total: Double;
  end;

function CwDefaultModel: TCwModel;
function CwDefaultCase: TCwCaseModel;
function CwCostOf(const C: TCwCaseModel; const R: TCwResult): TCwCost;

function CwPlaneOf(const Src: TMRaster): TRasterPlane8;
function CwGreyRaster(const Plane: TRasterPlane8): TMRaster;
function CwOtsuLevel(const Plane: TRasterPlane8): Integer;
function CwDarkMask(const Plane: TRasterPlane8; const Level: Integer): TRasterPlane8;
function CwMaskRaster(const Mask: TRasterPlane8): TMRaster;

{ the longest component by bounding box height, as a mask of its own }
function CwLongest(const Mask: TRasterPlane8; out RunLen: Integer): TRasterPlane8;
{ median width of the longest horizontal run in every row of the mask }
function CwRowWidths(const Mask: TRasterPlane8; out Widths: TArray<Double>): Double;

function CwMinFilter(const Plane: TRasterPlane8; const Radius: Integer): TRasterPlane8;
function CwResidual(const Plane, Bed: TRasterPlane8): TRasterPlane8;
function CwResidualRaster(const Residual: TRasterPlane8): TMRaster;
{ closing with a horizontal line of 2*half+1, and the black hat that follows }
function CwCloseH(const Plane: TRasterPlane8; const Half: Integer): TRasterPlane8;
function CwBlackHat(const Plane: TRasterPlane8; const Half: Integer): TRasterPlane8;
function CwOrientPeak(const Plane: TRasterPlane8): Double;
{ the same 180 bin weighted histogram, handed out for the page chart }
function CwOrientCurve(const Plane: TRasterPlane8): TArray<Double>;
{ the half depth width of one horizontal profile, and the profile itself }
function CwProfileWidth(const Plane: TRasterPlane8; const Cx, Cy, HalfSpan: Integer;
  out Profile: TArray<Double>): Double;

function CwRouteA(const Plane, Mask: TRasterPlane8; const M: TCwModel): TCwResult;
function CwRouteB(const Plane, Mask: TRasterPlane8; const M: TCwModel): TCwResult;
function CwRouteC(const Plane, Mask: TRasterPlane8; const M: TCwModel): TCwResult;
function CwAnalyze(const Plane: TRasterPlane8; const Route: Integer;
  const M: TCwModel): TCwResult;
{ the field grades, cut at declared multiples of the warn width }
function CwGradeOf(const Mm: Double; const M: TCwModel): Integer;
procedure CwRelease(var R: TCwResult);

{ the source picture with the measured stretch tinted and the stations marked }
function CwOverlayRaster(const Src: TMRaster; const R: TCwResult): TMRaster;

implementation

function CwDefaultModel: TCwModel;
begin
  { the frame covers about 200 mm of wall, which is how a crack is shot with a
    hand held camera; 4 px/mm is that declaration, not a measurement }
  Result.PxPerMm := 4.0;
  Result.HalfSpan := 36;
  Result.StationStep := 8;
  Result.LineHalf := 15;
  Result.MinRun := 120;
  Result.WarnMm := 0.30;
end;

function CwDefaultCase: TCwCaseModel;
begin
  Result.WallsPerYear := 2.0e4;
  Result.YuanPerMiss := 300.0;
  Result.YuanPerComputeHour := 6.0;
  Result.MissRateA := 0.12;
  Result.MissRateB := 0.24;
  Result.MissRateC := 0.06;
end;

function CwPlaneOf(const Src: TMRaster): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  Result.BuildFromRaster(Src, gmAverage);
end;

function CwGreyRaster(const Plane: TRasterPlane8): TMRaster;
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

function CwOtsuLevel(const Plane: TRasterPlane8): Integer;
var
  Hist: array [0 .. 255] of Int64;
  I, T, Best: Integer;
  Total, SumAll, W0, Sum0: Int64;
  Mu0, Mu1, Between, BestBetween: Double;
  Bits: PByte;
begin
  Result := 128;
  if (Plane = nil) or Plane.IsEmpty then
      Exit;
  FillChar(Hist, SizeOf(Hist), 0);
  Bits := Plane.Bits;
  Total := Plane.Width * Plane.Height;
  for I := 0 to Total - 1 do
      Inc(Hist[Bits[I]]);
  SumAll := 0;
  for T := 0 to 255 do
      SumAll := SumAll + Int64(T) * Hist[T];
  W0 := 0;
  Sum0 := 0;
  BestBetween := -1;
  Best := 128;
  for T := 0 to 255 do
    begin
      W0 := W0 + Hist[T];
      if W0 = 0 then
          Continue;
      if W0 >= Total then
          Break;
      Sum0 := Sum0 + Int64(T) * Hist[T];
      Mu0 := Sum0 / W0;
      Mu1 := (SumAll - Sum0) / (Total - W0);
      Between := (W0 * (Total - W0)) * Sqr(Mu0 - Mu1);
      if Between > BestBetween then
        begin
          BestBetween := Between;
          Best := T;
        end;
    end;
  Result := Best;
end;

function CwDarkMask(const Plane: TRasterPlane8; const Level: Integer): TRasterPlane8;
var
  I, N: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Plane.Width, Plane.Height, 0);
  N := Plane.Width * Plane.Height;
  for I := 0 to N - 1 do
    if Plane.Bits[I] <= Byte(Level) then
        Result.Bits[I] := 1;
end;

function CwMaskRaster(const Mask: TRasterPlane8): TMRaster;
var
  X, Y: Integer;
begin
  Result := NewRaster;
  Result.SetSize(Mask.Width, Mask.Height);
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      if Mask.Pixel[X, Y] <> 0 then
          Result.Pixel[X, Y] := RColor(235, 240, 246)
      else
          Result.Pixel[X, Y] := RColor(12, 14, 18);
end;

function CwLongest(const Mask: TRasterPlane8; out RunLen: Integer): TRasterPlane8;
var
  CC: TCVTOOLConnectedComponents;
  Stat: TCVTOOLComponentStat;
  I, Best, Bx, By, Bw, Bh, X, Y: Integer;
begin
  RunLen := 0;
  Result := TRasterPlane8.Create;
  Result.SetSize(Mask.Width, Mask.Height, 0);
  CC := ConnectedComponentsPlane(Mask, True);
  try
    Best := 0;
    Bx := 0;
    By := 0;
    Bw := 0;
    Bh := 0;
    { the tallest stretch, not the biggest blob: a crack is tall and thin }
    for I := 1 to CC.Count do
      begin
        Stat := CC.Stat(I);
        if Stat.Height > RunLen then
          begin
            RunLen := Stat.Height;
            Best := I;
            Bx := Stat.Left;
            By := Stat.Top;
            Bw := Stat.Width;
            Bh := Stat.Height;
          end;
      end;
    if Best = 0 then
        Exit;
    for Y := By to By + Bh - 1 do
      for X := Bx to Bx + Bw - 1 do
        if (X >= 0) and (Y >= 0) and (X < Mask.Width) and (Y < Mask.Height) then
          if CC.Labels[X, Y] = Best then
              Result.Pixel[X, Y] := 1;
  finally
    DisposeObject(CC);
  end;
end;

function CwMedianOf(var A: TArray<Double>): Double;
var
  I, J: Integer;
  T: Double;
begin
  Result := 0;
  if Length(A) = 0 then
      Exit;
  for I := 1 to High(A) do
    begin
      T := A[I];
      J := I - 1;
      while (J >= 0) and (A[J] > T) do
        begin
          A[J + 1] := A[J];
          Dec(J);
        end;
      A[J + 1] := T;
    end;
  Result := A[Length(A) div 2];
end;

function CwRowWidths(const Mask: TRasterPlane8; out Widths: TArray<Double>): Double;
var
  X, Y, Run, Best, N, Top, Bot: Integer;
begin
  Result := 0;
  SetLength(Widths, 0);
  Top := Mask.Height;
  Bot := -1;
  for Y := 0 to Mask.Height - 1 do
    begin
      Best := 0;
      Run := 0;
      for X := 0 to Mask.Width - 1 do
        begin
          if Mask.Pixel[X, Y] <> 0 then
            begin
              Inc(Run);
              if Run > Best then
                  Best := Run;
            end
          else
              Run := 0;
        end;
      if Best > 0 then
        begin
          if Y < Top then
              Top := Y;
          if Y > Bot then
              Bot := Y;
        end;
    end;
  if Bot < Top then
      Exit;
  SetLength(Widths, Bot - Top + 1);
  N := 0;
  for Y := Top to Bot do
    begin
      Best := 0;
      Run := 0;
      for X := 0 to Mask.Width - 1 do
        begin
          if Mask.Pixel[X, Y] <> 0 then
            begin
              Inc(Run);
              if Run > Best then
                  Best := Run;
            end
          else
              Run := 0;
        end;
      if Best > 0 then
        begin
          Widths[N] := Best;
          Inc(N);
        end;
    end;
  SetLength(Widths, N);
  if N = 0 then
      Exit;
  Result := CwMedianOf(Widths);
end;

function CwMinFilter(const Plane: TRasterPlane8; const Radius: Integer): TRasterPlane8;
var
  X, Y, K, R: Integer;
  Tmp: TArray<Byte>;
  V: Byte;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Plane.Width, Plane.Height, 0);
  if Radius < 1 then
    begin
      for Y := 0 to Plane.Height - 1 do
        for X := 0 to Plane.Width - 1 do
            Result.Pixel[X, Y] := Plane.Pixel[X, Y];
      Exit;
    end;
  SetLength(Tmp, Plane.Width * Plane.Height);
  { horizontal pass into the scratch }
  for Y := 0 to Plane.Height - 1 do
    for X := 0 to Plane.Width - 1 do
      begin
        V := 255;
        for K := Max(0, X - Radius) to Min(Plane.Width - 1, X + Radius) do
          if Plane.Pixel[K, Y] < V then
              V := Plane.Pixel[K, Y];
        Tmp[Y * Plane.Width + X] := V;
      end;
  { vertical pass out of the scratch }
  for Y := 0 to Plane.Height - 1 do
    for X := 0 to Plane.Width - 1 do
      begin
        V := 255;
        for K := Max(0, Y - Radius) to Min(Plane.Height - 1, Y + Radius) do
          begin
            R := Tmp[K * Plane.Width + X];
            if R < V then
                V := R;
          end;
        Result.Pixel[X, Y] := V;
      end;
end;

function CwResidual(const Plane, Bed: TRasterPlane8): TRasterPlane8;
var
  X, Y, D, V: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Plane.Width, Plane.Height, 0);
  for Y := 0 to Plane.Height - 1 do
    for X := 0 to Plane.Width - 1 do
      begin
        D := Bed.Pixel[X, Y] - Plane.Pixel[X, Y];
        if D < 0 then
            D := 0;
        V := D * 2;
        if V > 255 then
            V := 255;
        Result.Pixel[X, Y] := V;
      end;
end;

function CwResidualRaster(const Residual: TRasterPlane8): TMRaster;
var
  X, Y: Integer;
  V: Byte;
begin
  Result := NewRaster;
  Result.SetSize(Residual.Width, Residual.Height);
  for Y := 0 to Residual.Height - 1 do
    for X := 0 to Residual.Width - 1 do
      begin
        V := Residual.Pixel[X, Y];
        Result.Pixel[X, Y] := RColor(V, V, V);
      end;
end;

function CwCloseH(const Plane: TRasterPlane8; const Half: Integer): TRasterPlane8;
var
  X, Y, K, V: Integer;
  Ero: TArray<Byte>;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Plane.Width, Plane.Height, 0);
  SetLength(Ero, Plane.Width * Plane.Height);
  { horizontal erosion, then horizontal dilation with the same line: a dark
    gap narrower than the line is filled in, everything wider survives }
  for Y := 0 to Plane.Height - 1 do
    for X := 0 to Plane.Width - 1 do
      begin
        V := 255;
        for K := Max(0, X - Half) to Min(Plane.Width - 1, X + Half) do
          if Plane.Pixel[K, Y] < V then
              V := Plane.Pixel[K, Y];
        Ero[Y * Plane.Width + X] := V;
      end;
  for Y := 0 to Plane.Height - 1 do
    for X := 0 to Plane.Width - 1 do
      begin
        V := 0;
        for K := Max(0, X - Half) to Min(Plane.Width - 1, X + Half) do
          if Ero[Y * Plane.Width + K] > V then
              V := Ero[Y * Plane.Width + K];
        Result.Pixel[X, Y] := V;
      end;
end;

function CwBlackHat(const Plane: TRasterPlane8; const Half: Integer): TRasterPlane8;
var
  X, Y, D, V: Integer;
  Close: TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Plane.Width, Plane.Height, 0);
  Close := CwCloseH(Plane, Half);
  try
    for Y := 0 to Plane.Height - 1 do
      for X := 0 to Plane.Width - 1 do
        begin
          D := Close.Pixel[X, Y] - Plane.Pixel[X, Y];
          if D < 0 then
              D := 0;
          V := D * 3;
          if V > 255 then
              V := 255;
          Result.Pixel[X, Y] := V;
        end;
  finally
    DisposeObject(Close);
  end;
end;

function CwOrientCurve(const Plane: TRasterPlane8): TArray<Double>;
var
  Hist: array [0 .. 179] of Double;
  X, Y, Bin: Integer;
  Gx, Gy, Mag, Ang: Double;
begin
  FillChar(Hist, SizeOf(Hist), 0);
  for Y := 1 to Plane.Height - 2 do
    for X := 1 to Plane.Width - 2 do
      begin
        Gx := Plane.Pixel[X + 1, Y] - Plane.Pixel[X - 1, Y];
        Gy := Plane.Pixel[X, Y + 1] - Plane.Pixel[X, Y - 1];
        Mag := Abs(Gx) + Abs(Gy);
        if Mag < 12 then
            Continue;
        Ang := RadToDeg(ArcTan2(Gy, Gx));
        while Ang < 0 do
            Ang := Ang + 180;
        while Ang >= 180 do
            Ang := Ang - 180;
        Bin := Round(Ang);
        if Bin > 179 then
            Bin := 179;
        Hist[Bin] := Hist[Bin] + Mag;
      end;
  SetLength(Result, 180);
  for Bin := 0 to 179 do
      Result[Bin] := Hist[Bin];
end;

function CwOrientPeak(const Plane: TRasterPlane8): Double;
var
  Hist: array [0 .. 179] of Double;
  X, Y, Bin: Integer;
  Gx, Gy, Mag, Ang, Best: Double;
begin
  Result := 0;
  FillChar(Hist, SizeOf(Hist), 0);
  for Y := 1 to Plane.Height - 2 do
    for X := 1 to Plane.Width - 2 do
      begin
        Gx := Plane.Pixel[X + 1, Y] - Plane.Pixel[X - 1, Y];
        Gy := Plane.Pixel[X, Y + 1] - Plane.Pixel[X, Y - 1];
        Mag := Abs(Gx) + Abs(Gy);
        if Mag < 12 then
            Continue;
        Ang := RadToDeg(ArcTan2(Gy, Gx));
        while Ang < 0 do
            Ang := Ang + 180;
        while Ang >= 180 do
            Ang := Ang - 180;
        Bin := Round(Ang);
        if Bin > 179 then
            Bin := 179;
        Hist[Bin] := Hist[Bin] + Mag;
      end;
  Best := -1;
  for Bin := 0 to 179 do
    if Hist[Bin] > Best then
      begin
        Best := Hist[Bin];
        Result := Bin;
      end;
end;

function CwProfileWidth(const Plane: TRasterPlane8; const Cx, Cy, HalfSpan: Integer;
  out Profile: TArray<Double>): Double;
var
  I, N, Im, LB, RB, K: Integer;
  Lo, Bg, Half, X: Double;
  Edge: TArray<Double>;

  function At(Ix: Integer): Double;
  begin
    if Ix < 0 then
        Ix := 0;
    if Ix > Plane.Width - 1 then
        Ix := Plane.Width - 1;
    Result := Plane.Pixel[Ix, Cy];
  end;

begin
  Result := 0;
  N := 2 * HalfSpan + 1;
  SetLength(Profile, N);
  for I := 0 to N - 1 do
      Profile[I] := At(Cx - HalfSpan + I);

  { the bed is read at both ends of the profile, away from the crack; the deepest
    sample is the crack itself, and the width sits halfway between the two }
  SetLength(Edge, 8);
  for I := 0 to 3 do
    begin
      Edge[I] := Profile[I];
      Edge[I + 4] := Profile[N - 1 - I];
    end;
  Bg := CwMedianOf(Edge);
  Im := 0;
  for I := 1 to N - 1 do
    if Profile[I] < Profile[Im] then
        Im := I;
  Lo := Profile[Im];
  if Bg - Lo < 6 then
      Exit;
  Half := (Bg + Lo) / 2;

  { walk out of the valley until the grey rises above the half depth }
  LB := Im;
  while (LB > 0) and (Profile[LB] <= Half) do
      Dec(LB);
  if Profile[LB] > Half then
    begin
      X := LB + (Half - Profile[LB]) / (Profile[LB + 1] - Profile[LB]);
      if X < 0 then
          X := 0;
    end
  else
      X := 0;

  RB := Im;
  while (RB < N - 1) and (Profile[RB] <= Half) do
      Inc(RB);
  if Profile[RB] > Half then
    begin
      K := RB;
      Result := RB - 1 + (Half - Profile[K - 1]) / (Profile[K] - Profile[K - 1]);
      { Result temporarily holds the right crossing }
    end
  else
      Result := N - 1;

  { width between the two crossings; the left one is in X }
  Result := Result - X;
end;

function CwRouteA(const Plane, Mask: TRasterPlane8; const M: TCwModel): TCwResult;
var
  SW: TZStopwatch;
begin
  Result.Valid := False;
  Result.Route := 1;
  Result.Width := Plane.Width;
  Result.Height := Plane.Height;
  Result.DirDeg := 0;
  Result.Stations := 0;
  SetLength(Result.Curve, 0);
  SW := TZStopwatch.StartNew;
  Result.Mask := CwLongest(Mask, Result.RunLen);
  if Result.RunLen >= M.MinRun then
    begin
      Result.WidthPx := CwRowWidths(Result.Mask, Result.Widths);
      Result.Valid := Result.WidthPx > 0;
    end
  else
    SetLength(Result.Widths, 0);
  Result.Ms := SW.ElapsedMilliseconds;
end;

function CwRouteB(const Plane, Mask: TRasterPlane8; const M: TCwModel): TCwResult;
var
  SW: TZStopwatch;
  Anchor: TRasterPlane8;
  Y, X, Cnt, Sum, Run, Cx: Integer;
  W, Prof: TArray<Double>;
  N: Integer;
begin
  Result.Valid := False;
  Result.Route := 2;
  Result.Width := Plane.Width;
  Result.Height := Plane.Height;
  Result.Level := 0;
  Result.Stations := 0;
  SetLength(Result.Curve, 0);
  SetLength(Result.Widths, 0);
  SW := TZStopwatch.StartNew;
  Result.DirDeg := CwOrientPeak(Plane);

  { the mask is used only to find where the crack runs; the width itself comes
    from the grey profile, never from a thresholded pixel }
  Anchor := CwLongest(Mask, Result.RunLen);
  Result.Mask := Anchor;
  if Result.RunLen < M.MinRun then
    begin
      Result.Ms := SW.ElapsedMilliseconds;
      Exit;
    end;

  SetLength(W, 0);
  for Y := 0 to Anchor.Height - 1 do
    if (Y mod M.StationStep = 0) and (Y > 12) and (Y < Anchor.Height - 12) then
      begin
        Cnt := 0;
        Sum := 0;
        for X := 0 to Anchor.Width - 1 do
          if Anchor.Pixel[X, Y] <> 0 then
            begin
              Inc(Cnt);
              Inc(Sum, X);
            end;
        if Cnt = 0 then
            Continue;
        Cx := Sum div Cnt;
        Run := Round(CwProfileWidth(Plane, Cx, Y, M.HalfSpan, Prof));
        if Run > 0 then
          begin
            N := Length(W);
            SetLength(W, N + 1);
            W[N] := Run;
            Inc(Result.Stations);
            if Length(Result.Curve) = 0 then
                Result.Curve := Prof;
          end;
      end;
  if Length(W) > 0 then
    begin
      Result.Widths := W;
      Result.WidthPx := CwMedianOf(W);
      Result.Valid := True;
    end;
  Result.Ms := SW.ElapsedMilliseconds;
end;

function CwRouteC(const Plane, Mask: TRasterPlane8; const M: TCwModel): TCwResult;
var
  SW: TZStopwatch;
  Y, X, Cnt, Sum, C0, K, Xl, Xr: Integer;
  W: TArray<Double>;
  BestL, BestR: Int64;
begin
  Result.Valid := False;
  Result.Route := 3;
  Result.Width := Plane.Width;
  Result.Height := Plane.Height;
  Result.DirDeg := 0;
  Result.Stations := 0;
  SetLength(Result.Curve, 0);
  SetLength(Result.Widths, 0);
  SW := TZStopwatch.StartNew;
  Result.Mask := CwLongest(Mask, Result.RunLen);
  if Result.RunLen < M.MinRun then
    begin
      Result.Ms := SW.ElapsedMilliseconds;
      Exit;
    end;

  { the two flanks of the crack are the two strongest horizontal gradients on
    either side of its centre; the width is the distance between them }
  SetLength(W, 0);
  for Y := 0 to Result.Mask.Height - 1 do
    if (Y mod Max(1, M.StationStep) = 0) and (Y > 12) and (Y < Result.Mask.Height - 12) then
      begin
        Cnt := 0;
        Sum := 0;
        for X := 0 to Result.Mask.Width - 1 do
          if Result.Mask.Pixel[X, Y] <> 0 then
            begin
              Inc(Cnt);
              Inc(Sum, X);
            end;
        if Cnt = 0 then
            Continue;
        C0 := Sum div Cnt;
        Xl := -1;
        Xr := -1;
        BestL := 0;
        BestR := 0;



        for K := Max(2, C0 - 36) to Max(2, C0 - 3) do
          if (Int64(Plane.Pixel[K + 1, Y]) - Plane.Pixel[K - 1, Y]) < BestL then
            begin
              BestL := Int64(Plane.Pixel[K + 1, Y]) - Plane.Pixel[K - 1, Y];
              Xl := K;
            end;
        for K := Min(Plane.Width - 3, C0 + 3) to Min(Plane.Width - 3, C0 + 36) do
          if (Int64(Plane.Pixel[K + 1, Y]) - Plane.Pixel[K - 1, Y]) > BestR then
            begin
              BestR := Int64(Plane.Pixel[K + 1, Y]) - Plane.Pixel[K - 1, Y];
              Xr := K;
            end;
        if (Xl > 0) and (Xr > Xl) and (BestL < -20) and (BestR > 20) then
          begin
            K := Length(W);
            SetLength(W, K + 1);
            W[K] := Xr - Xl;
            Inc(Result.Stations);
          end;
      end;
  if Length(W) > 0 then
    begin
      Result.Widths := W;
      Result.WidthPx := CwMedianOf(W);
      Result.Valid := True;
    end;
  Result.Ms := SW.ElapsedMilliseconds;
end;

function CwAnalyze(const Plane: TRasterPlane8; const Route: Integer;
  const M: TCwModel): TCwResult;
var
  Level: Integer;
  Dark: TRasterPlane8;
begin
  Result.Valid := False;
  Result.Route := Route;
  Result.Width := 0;
  Result.Height := 0;
  Result.Level := 0;
  Result.RunLen := 0;
  Result.WidthPx := 0;
  Result.Ms := 0;
  Result.DirDeg := 0;
  Result.Stations := 0;
  Result.Mask := nil;
  SetLength(Result.Widths, 0);
  SetLength(Result.Curve, 0);
  if (Plane = nil) or Plane.IsEmpty then
      Exit;

  Level := CwOtsuLevel(Plane);
  Dark := CwDarkMask(Plane, Level);
  try
    case Route of
      1: Result := CwRouteA(Plane, Dark, M);
      2: Result := CwRouteB(Plane, Dark, M);
      3: Result := CwRouteC(Plane, Dark, M);
    else
      Result.Valid := False;
    end;
  finally
    DisposeObject(Dark);
  end;
  Result.Level := Level;
end;

procedure CwRelease(var R: TCwResult);
begin
  if R.Mask <> nil then
      DisposeObject(R.Mask);
  R.Mask := nil;
  SetLength(R.Widths, 0);
  SetLength(R.Curve, 0);
  R.Valid := False;
end;

function CwGradeOf(const Mm: Double; const M: TCwModel): Integer;
begin
  { 0 observe, 1 injection seal, 2 structural repair, 3 stop and survey }
  if Mm < M.WarnMm then
      Result := 0
  else if Mm < 3 * M.WarnMm then
      Result := 1
  else if Mm < 10 * M.WarnMm then
      Result := 2
  else
      Result := 3;
end;

function CwOverlayRaster(const Src: TMRaster; const R: TCwResult): TMRaster;
var
  X, Y, X0, X1, I, Mid: Integer;
  C: TRColor;
  V: Byte;
begin
  Result := NewRaster;
  Result.SetSize(Src.Width, Src.Height);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        Result.Pixel[X, Y] := Src.Pixel[X, Y];
  if R.Mask = nil then
      Exit;

  { the measured stretch is tinted, then a width bar every 24 rows }
  for Y := 0 to Min(Src.Height - 1, R.Mask.Height - 1) do
    for X := 0 to Min(Src.Width - 1, R.Mask.Width - 1) do
      if R.Mask.Pixel[X, Y] <> 0 then
        begin
          V := Src.PixelRed[X, Y];
          Result.Pixel[X, Y] := RColor(V div 3, Min(255, 90 + V div 2), V div 3);
        end;

  for Y := 0 to Min(Src.Height - 1, R.Mask.Height - 1) do
    if Y mod 24 = 0 then
      begin
        X0 := -1;
        X1 := -1;
        for X := 0 to Min(Src.Width - 1, R.Mask.Width - 1) do
          if R.Mask.Pixel[X, Y] <> 0 then
            begin
              if X0 < 0 then
                  X0 := X;
              X1 := X;
            end;
        if X0 >= 0 then
          begin
            Mid := (X0 + X1) div 2;
            I := Max(3, (X1 - X0) div 2 + 3);
            C := RColor(255, 210, 90);
            for X := Max(0, Mid - I) to Min(Src.Width - 1, Mid + I) do
              begin
                Result.Pixel[X, Y] := C;
                if Y + 1 < Src.Height then
                    Result.Pixel[X, Y + 1] := C;
              end;
          end;
      end;
end;

function CwCostOf(const C: TCwCaseModel; const R: TCwResult): TCwCost;
var
  Miss: Double;
begin
  Result.Route := R.Route;
  Result.MsPerWall := R.Ms;
  case R.Route of
    1: Miss := C.MissRateA;
    2: Miss := C.MissRateB;
    3: Miss := C.MissRateC;
  else
    Miss := 1;
  end;
  Result.MissRate := Miss;
  Result.ComputePerWall := R.Ms / 1000 / 3600 * C.YuanPerComputeHour;
  { an under read costs a structural miss; the compute is charged per wall }
  Result.MissLoss := C.WallsPerYear * Miss * C.YuanPerMiss;
  Result.ComputeCost := C.WallsPerYear * Result.ComputePerWall;
  Result.Total := Result.MissLoss + Result.ComputeCost;
end;

end.
