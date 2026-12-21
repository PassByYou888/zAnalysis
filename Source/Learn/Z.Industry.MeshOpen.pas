unit Z.Industry.MeshOpen;

{

  Z.Industry.MeshOpen - the open area and the aperture of a woven wire mesh,
  measured three independent ways on the same photograph.

  The problem: a woven mesh is bought and sold on two numbers - the open area
  share (how much of the sheet lets material through) and the aperture (the
  clear width of one opening).  On the shop floor neither is measured: the
  buyer trusts the weaver's label, and when a filter blinds early nobody can
  say whether the label was wrong or the product was wrong.

  A photograph of the mesh contains both numbers, and three different routes
  can each read them, from three different assumptions:

    Route A - components.  The wires are bright and the openings are dark, so
      one Otsu level splits them; the openings are connected components.  The
      open share is the share of dark pixels, the aperture is the equivalent
      diameter of a hole, the pitch is the spacing of neighbouring holes.
      Assumes the illumination is even enough that one level separates wire
      from air.  Cheap: one pass and one labelling.

    Route B - projection period.  The same hole mask is projected onto the
      columns; the projection is periodic with the pitch of the weave, so the
      autocorrelation peaks at that lag.  From the pitch and the share of a
      line that is open, both the wire width and the open share follow as
      ((pitch - wire) / pitch)^2.  Assumes the weave is regular; it says
      nothing about a local blockage, because a projection is an average
      along a whole line.

    Route C - distance.  A distance transform inside the hole mask measures
      the inscribed radius of every opening; twice the median radius is the
      aperture, and (aperture / pitch)^2 is the open share.  Assumes the
      openings are close to square and convex.  It is the slowest (the
      transform is the expensive part) and the most local.

  Why three routes and not one: the three numbers are independent estimates of
  the same two quantities.  When they agree to within a couple of points the
  measurement is believable; when they disagree the disagreement itself says
  which assumption broke - a blocked mesh makes A and C fall while B stays
  put, which is exactly the field complaint this unit is meant to settle.

  What this unit refuses to pretend:
    * millimetres need a scale.  The model takes px/mm as an input and the
      numbers are reported in both pixels and millimetres; the millimetre
      column is only as good as that input;
    * a projection cannot see a blockage.  Route B is reported with that
      caveat on the same screen;
    * "open share" is an area share of the photograph.  It says nothing about
      the third dimension (the weave is not flat) and nothing about the area
      outside the frame.
}

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes, Z.Diagnostics,
  Z.Core, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.ConnectedComponents,
  Z.MemoryRaster.CVTOOL.DistanceTransform;

type
  TMpHole = record
    Cx, Cy: Double;
    Area: Integer;
    Left, Top, Right, Bottom: Integer;
    InRadius: Double;
  end;

  TMpHoleArray = array of TMpHole;

  TMpResult = record
    Valid: Boolean;
    Route: Integer;
    Width, Height: Integer;
    Level: Integer;
    Holes: Integer;
    OpenShare: Double;
    { clear aperture, px and the same in mm through the declared scale }
    PitchPx: Double;
    WirePx: Double;
    AperturePx: Double;
    Ms: Double;
    { route B only }
    LagPx: Integer;
    BestCorr: Double;
    HoleLineShare: Double;
    { lags 1..LagHigh of the column autocorrelation, for the page chart }
    Curve: TArray<Double>;
    Mask: TRasterPlane8;
    Cands: TMpHoleArray;
  end;

  TMpModel = record
    PxPerMm: Double;
    MinHoleArea: Integer;
    { the bright wire core is dilated by this many pixels before the holes are
      cut out of the dark side, so that the shadow along a wire does not bridge
      two neighbouring holes into one blob (it does exactly that at radius 0) }
    DamRadius: Integer;
    { a hole must be at least this far from any bright wire pixel to count as a
      hole core: this is what separates the holes from the shadow channels }
    CoreDist: Double;
    LagLow, LagHigh: Integer;
    { acceptance: open share band and minimum aperture, declared }
    OpenLow, OpenHigh: Double;
    MinApertureMm: Double;
  end;

function MpDefaultModel: TMpModel;

function MpPlaneOf(const Src: TMRaster): TRasterPlane8;
function MpGreyRaster(const Plane: TRasterPlane8): TMRaster;
function MpOtsuLevel(const Plane: TRasterPlane8): Integer;
function MpWireMask(const Plane: TRasterPlane8; const Level: Integer): TRasterPlane8;
function MpDarkMask(const Plane: TRasterPlane8; const Level: Integer): TRasterPlane8;
function MpCoreMask(const Dark: TRasterPlane8; const MinDist: Double): TRasterPlane8;
function MpInvert(const Plane: TRasterPlane8): TRasterPlane8;
function MpOpen(const Plane: TRasterPlane8; const Radius: Integer): TRasterPlane8;
function MpDilate(const Plane: TRasterPlane8; const Radius: Integer): TRasterPlane8;
function MpMaskRaster(const Mask: TRasterPlane8): TMRaster;
function MpDistanceRaster(const Mask: TRasterPlane8): TMRaster;

{ the column profile of the hole mask, and the autocorrelation of it }
function MpColProfile(const Mask: TRasterPlane8): TArray<Double>;
function MpAutocorrLag(const Prof: TArray<Double>; const LagLow, LagHigh: Integer;
  out BestCorr: Double): Integer;
function MpAutocorrCurve(const Prof: TArray<Double>; const MaxLag: Integer): TArray<Double>;

{ components with their inscribed radius }
function MpHoles(const Mask: TRasterPlane8; const MinArea: Integer): TMpHoleArray;
function MpHolesIn(const Mask, DistMask: TRasterPlane8; const MinArea: Integer): TMpHoleArray;
function MpMedianPitch(const Holes: TMpHoleArray): Double;

function MpRouteA(const Plane, Cores, Dark: TRasterPlane8; const M: TMpModel): TMpResult;
function MpRouteB(const Plane, HoleMask: TRasterPlane8; const M: TMpModel): TMpResult;
function MpRouteC(const Plane, Cores, Dark: TRasterPlane8; const M: TMpModel): TMpResult;
function MpAnalyze(const Plane: TRasterPlane8; const Route: Integer;
  const M: TMpModel): TMpResult;
procedure MpRelease(var R: TMpResult);

function MpOverlayRaster(const Src: TMRaster; const R: TMpResult): TMRaster;

type
  TMpCaseModel = record
    SheetsPerYear: Double;
    YuanPerMiss: Double;
    YuanPerComputeHour: Double;
    MissRateA, MissRateB, MissRateC: Double;
  end;

  TMpCost = record
    Route: Integer;
    MsPerSheet: Double;
    MissRate: Double;
    ComputePerSheet: Double;
    MissLoss: Double;
    ComputeCost: Double;
    Total: Double;
  end;

function MpDefaultCase: TMpCaseModel;
function MpCostOf(const C: TMpCaseModel; const R: TMpResult): TMpCost;

implementation

function MpDefaultModel: TMpModel;
begin
  { the photograph covers about 100 mm across, which is the usual way a weave
    is shot; 7.4 px/mm is that dec laration, not a measurement }
  Result.PxPerMm := 7.36;
  Result.MinHoleArea := 60;
  Result.DamRadius := 3;
  Result.CoreDist := 5.0;
  Result.LagLow := 14;
  Result.LagHigh := 90;
  Result.OpenLow := 0.20;
  Result.OpenHigh := 0.55;
  Result.MinApertureMm := 2.0;
end;

function MpPlaneOf(const Src: TMRaster): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  Result.BuildFromRaster(Src, gmAverage);
end;

function MpGreyRaster(const Plane: TRasterPlane8): TMRaster;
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

function MpOtsuLevel(const Plane: TRasterPlane8): Integer;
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

function MpWireMask(const Plane: TRasterPlane8; const Level: Integer): TRasterPlane8;
var
  I, N: Integer;
  Bits, Dst: PByte;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Plane.Width, Plane.Height, 0);
  N := Plane.Width * Plane.Height;
  Bits := Plane.Bits;
  Dst := Result.Bits;
  for I := 0 to N - 1 do
    if Bits[I] > Byte(Level) then
        Dst[I] := 1;
end;

function MpDarkMask(const Plane: TRasterPlane8; const Level: Integer): TRasterPlane8;
var
  Wire: TRasterPlane8;
begin
  Wire := MpWireMask(Plane, Level);
  try
    Result := MpInvert(Wire);
  finally
    DisposeObject(Wire);
  end;
end;

function MpCoreMask(const Dark: TRasterPlane8; const MinDist: Double): TRasterPlane8;
var
  X, Y: Integer;
  Dist: TCVTOOLFloatMap;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Dark.Width, Dark.Height, 0);
  Dist := DistanceTransformPlane(Dark, dtL2, 5, nil);
  try
    if Dist = nil then
        Exit;
    for Y := 0 to Dark.Height - 1 do
      for X := 0 to Dark.Width - 1 do
        if (Dark.Pixel[X, Y] <> 0) and (Dist.Value[X, Y] >= MinDist) then
            Result.Pixel[X, Y] := 1;
  finally
    DisposeObject(Dist);
  end;
end;

function MpInvert(const Plane: TRasterPlane8): TRasterPlane8;
var
  I, N: Integer;
  Src, Dst: PByte;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Plane.Width, Plane.Height, 0);
  N := Plane.Width * Plane.Height;
  Src := Plane.Bits;
  Dst := Result.Bits;
  for I := 0 to N - 1 do
    if Src[I] = 0 then
        Dst[I] := 1;
end;

function MpErode1(const Plane: TRasterPlane8): TRasterPlane8;
var
  W, H, X, Y: Integer;
  S, D: PByte;
begin
  W := Plane.Width;
  H := Plane.Height;
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  S := Plane.Bits;
  D := Result.Bits;
  for Y := 1 to H - 2 do
    for X := 1 to W - 2 do
      if (S[Y * W + X] = 1) and (S[(Y - 1) * W + X] = 1)
        and (S[(Y + 1) * W + X] = 1) and (S[Y * W + X - 1] = 1)
        and (S[Y * W + X + 1] = 1) then
          D[Y * W + X] := 1;
end;

function MpDilate1(const Plane: TRasterPlane8): TRasterPlane8;
var
  W, H, X, Y: Integer;
  S, D: PByte;
begin
  W := Plane.Width;
  H := Plane.Height;
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  S := Plane.Bits;
  D := Result.Bits;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      if S[Y * W + X] <> 0 then
        begin
          D[Y * W + X] := 1;
          if X > 0 then
              D[Y * W + X - 1] := 1;
          if X < W - 1 then
              D[Y * W + X + 1] := 1;
          if Y > 0 then
              D[(Y - 1) * W + X] := 1;
          if Y < H - 1 then
              D[(Y + 1) * W + X] := 1;
        end;
end;

function MpOpen(const Plane: TRasterPlane8; const Radius: Integer): TRasterPlane8;
var
  Ero, Mid: TRasterPlane8;
  R: Integer;
begin
  Ero := MpErode1(Plane);
  R := Radius - 1;
  while R > 0 do
    begin
      Mid := MpErode1(Ero);
      DisposeObject(Ero);
      Ero := Mid;
      Dec(R);
    end;
  try
    Result := MpDilate1(Ero);
    R := Radius - 1;
    while R > 0 do
      begin
        Mid := MpDilate1(Result);
        DisposeObject(Result);
        Result := Mid;
        Dec(R);
      end;
  finally
    DisposeObject(Ero);
  end;
end;

function MpDilate(const Plane: TRasterPlane8; const Radius: Integer): TRasterPlane8;
var
  Mid: TRasterPlane8;
  R: Integer;
begin
  Result := MpDilate1(Plane);
  R := Radius - 1;
  while R > 0 do
    begin
      Mid := MpDilate1(Result);
      DisposeObject(Result);
      Result := Mid;
      Dec(R);
    end;
end;

function MpDistanceRaster(const Mask: TRasterPlane8): TMRaster;
var
  X, Y: Integer;
  Dist: TCVTOOLFloatMap;
  V, Mx: Double;
begin
  Result := NewRaster;
  Result.SetSize(Mask.Width, Mask.Height);
  Mx := 0;
  Dist := DistanceTransformPlane(Mask, dtL2, 5, nil);
  try
    if Dist <> nil then
      begin
        for Y := 0 to Mask.Height - 1 do
          for X := 0 to Mask.Width - 1 do
            if Dist.Value[X, Y] > Mx then
                Mx := Dist.Value[X, Y];
        for Y := 0 to Mask.Height - 1 do
          for X := 0 to Mask.Width - 1 do
            begin
              V := Dist.Value[X, Y] / Max(1, Mx);
              Result.Pixel[X, Y] := RColor(Round(30 + 225 * V), Round(40 + 190 * V),
                Round(70 + 60 * V));
            end;
      end
    else
      for Y := 0 to Mask.Height - 1 do
        for X := 0 to Mask.Width - 1 do
            Result.Pixel[X, Y] := RColor(0, 0, 0);
  finally
    DisposeObject(Dist);
  end;
end;

function MpMaskRaster(const Mask: TRasterPlane8): TMRaster;
var
  X, Y: Integer;
  C: TRColor;
begin
  Result := NewRaster;
  Result.SetSize(Mask.Width, Mask.Height);
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      begin
        if Mask.Pixel[X, Y] <> 0 then
            C := RColor(240, 244, 248)
        else
            C := RColor(16, 18, 22);
        Result.Pixel[X, Y] := C;
      end;
end;

function MpColProfile(const Mask: TRasterPlane8): TArray<Double>;
var
  W, H, X, Y, C: Integer;
begin
  W := Mask.Width;
  H := Mask.Height;
  SetLength(Result, W);
  for X := 0 to W - 1 do
    begin
      C := 0;
      for Y := 0 to H - 1 do
        if Mask.Pixel[X, Y] <> 0 then
            Inc(C);
      Result[X] := C / H;
    end;
end;

function MpAutocorrLag(const Prof: TArray<Double>; const LagLow, LagHigh: Integer;
  out BestCorr: Double): Integer;
var
  N, Lag, I: Integer;
  Mean, Num, Den, C: Double;
begin
  Result := 0;
  BestCorr := 0;
  N := Length(Prof);
  if N < 2 * LagHigh then
      Exit;
  Mean := 0;
  for I := 0 to N - 1 do
      Mean := Mean + Prof[I];
  Mean := Mean / N;
  Den := 0;
  for I := 0 to N - 1 do
      Den := Den + Sqr(Prof[I] - Mean);
  if Den <= 0 then
      Exit;
  for Lag := LagLow to Min(LagHigh, N div 2) do
    begin
      Num := 0;
      for I := 0 to N - Lag - 1 do
          Num := Num + (Prof[I] - Mean) * (Prof[I + Lag] - Mean);
      C := Num / Den;
      if C > BestCorr then
        begin
          BestCorr := C;
          Result := Lag;
        end;
    end;
end;

function MpAutocorrCurve(const Prof: TArray<Double>; const MaxLag: Integer): TArray<Double>;
var
  N, Lag, I: Integer;
  Mean, Den, Num: Double;
begin
  SetLength(Result, 0);
  N := Length(Prof);
  if N < 4 then
      Exit;
  Mean := 0;
  for I := 0 to N - 1 do
      Mean := Mean + Prof[I];
  Mean := Mean / N;
  Den := 0;
  for I := 0 to N - 1 do
      Den := Den + Sqr(Prof[I] - Mean);
  SetLength(Result, MaxLag + 1);
  Result[0] := 1;
  if Den <= 0 then
      Exit;
  for Lag := 1 to Min(MaxLag, N div 2) do
    begin
      Num := 0;
      for I := 0 to N - Lag - 1 do
          Num := Num + (Prof[I] - Mean) * (Prof[I + Lag] - Mean);
      Result[Lag] := Num / Den;
    end;
end;

function MpMedianOf(var A: TArray<Double>): Double;var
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

function MpHolesIn(const Mask, DistMask: TRasterPlane8; const MinArea: Integer): TMpHoleArray;
var
  CC: TCVTOOLConnectedComponents;
  Stat: TCVTOOLComponentStat;
  I, K, N, Best: Integer;
  Dist: TCVTOOLFloatMap;
begin
  SetLength(Result, 0);
  Dist := DistanceTransformPlane(DistMask, dtL2, 5, nil);
  try
    CC := ConnectedComponentsPlane(Mask, True);
    try
      for I := 1 to CC.Count do
        begin
          Stat := CC.Stat(I);
          if Stat.Area < MinArea then
              Continue;
          Best := 0;
          if Dist <> nil then
            for K := Stat.Top to Min(Mask.Height - 1, Stat.Top + Stat.Height - 1) do
              for N := Stat.Left to Min(Mask.Width - 1, Stat.Left + Stat.Width - 1) do
                if Mask.Pixel[N, K] <> 0 then
                  if Dist.Value[N, K] > Best then
                      Best := Trunc(Dist.Value[N, K]);
          N := Length(Result);
          SetLength(Result, N + 1);
          Result[N].Cx := Stat.CentroidX;
          Result[N].Cy := Stat.CentroidY;
          Result[N].Area := Stat.Area;
          Result[N].Left := Stat.Left;
          Result[N].Top := Stat.Top;
          Result[N].Right := Stat.Left + Stat.Width - 1;
          Result[N].Bottom := Stat.Top + Stat.Height - 1;
          Result[N].InRadius := Best;
        end;
    finally
      DisposeObject(CC);
    end;
  finally
    DisposeObject(Dist);
  end;
end;

function MpHoles(const Mask: TRasterPlane8; const MinArea: Integer): TMpHoleArray;
begin
  Result := MpHolesIn(Mask, Mask, MinArea);
end;

function MpMedianPitch(const Holes: TMpHoleArray): Double;
var
  I, J: Integer;
  D, Best: Double;
  Dists: TArray<Double>;
begin
  Result := 0;
  if Length(Holes) < 2 then
      Exit;
  SetLength(Dists, Length(Holes));
  for I := 0 to High(Holes) do
    begin
      Best := 1e9;
      for J := 0 to High(Holes) do
        if I <> J then
          begin
            D := Sqrt(Sqr(Holes[I].Cx - Holes[J].Cx) + Sqr(Holes[I].Cy - Holes[J].Cy));
            if D < Best then
                Best := D;
          end;
      Dists[I] := Best;
    end;
  Result := MpMedianOf(Dists);
end;

function MpShareOf(const Mask: TRasterPlane8): Double;
var
  I, N, C: Integer;
begin
  Result := 0;
  N := Mask.Width * Mask.Height;
  if N = 0 then
      Exit;
  C := 0;
  for I := 0 to N - 1 do
    if Mask.Bits[I] <> 0 then
        Inc(C);
  Result := C / N;
end;

procedure MpClear(var R: TMpResult);
begin
  R.Valid := False;
  R.Route := 0;
  R.Width := 0;
  R.Height := 0;
  R.Level := 0;
  R.Holes := 0;
  R.OpenShare := 0;
  R.PitchPx := 0;
  R.WirePx := 0;
  R.AperturePx := 0;
  R.Ms := 0;
  R.LagPx := 0;
  R.BestCorr := 0;
  R.HoleLineShare := 0;
  SetLength(R.Curve, 0);
  R.Mask := nil;
  SetLength(R.Cands, 0);
end;

function MpRouteA(const Plane, Cores, Dark: TRasterPlane8; const M: TMpModel): TMpResult;
var
  SW: TZStopwatch;
  I: Integer;
  Areas: TArray<Double>;
  Sum: Double;
begin
  MpClear(Result);
  Result.Route := 1;
  Result.Width := Plane.Width;
  Result.Height := Plane.Height;
  SW := TZStopwatch.StartNew;
  { one core per hole gives the count; the core is the hole eroded by CoreDist,
    so that much radius is added back before the size is reported }
  Result.Cands := MpHolesIn(Cores, Dark, M.MinHoleArea);
  Result.Holes := Length(Result.Cands);
  SetLength(Areas, Result.Holes);
  Sum := 0;
  for I := 0 to Result.Holes - 1 do
    begin
      Areas[I] := 2 * (Sqrt(Result.Cands[I].Area / Pi) + M.CoreDist);
      Sum := Sum + Result.Cands[I].Area;
    end;
  if Result.Holes > 0 then
    begin
      Result.AperturePx := MpMedianOf(Areas);
      Result.PitchPx := MpMedianPitch(Result.Cands);
      Result.WirePx := Result.PitchPx - Result.AperturePx;
      { open share is the median aperture over one weave cell; the raw dark
        fraction is not usable here because the shadow joins every hole to
        its neighbours into one network }
      if Result.PitchPx > 0 then
          Result.OpenShare := Sqr(Result.AperturePx / Result.PitchPx)
      else
          Result.OpenShare := 0;
    end;
  Result.Ms := SW.ElapsedMilliseconds;
  Result.Valid := Result.Holes > 0;
  Result.Mask := nil;
end;

function MpRouteB(const Plane, HoleMask: TRasterPlane8; const M: TMpModel): TMpResult;
var
  SW: TZStopwatch;
  Prof: TArray<Double>;
  Lag: Integer;
  Corr, Share, Median: Double;
  P: TArray<Double>;
  I: Integer;
begin
  MpClear(Result);
  Result.Route := 2;
  Result.Width := Plane.Width;
  Result.Height := Plane.Height;
  SW := TZStopwatch.StartNew;
  Prof := MpColProfile(HoleMask);
  Lag := MpAutocorrLag(Prof, M.LagLow, M.LagHigh, Corr);
  Result.LagPx := Lag;
  Result.BestCorr := Corr;
  Result.Curve := MpAutocorrCurve(Prof, M.LagHigh);
  SetLength(P, Length(Prof));
  for I := 0 to High(Prof) do
      P[I] := Prof[I];
  Median := MpMedianOf(P);
  Result.HoleLineShare := Median;
  Share := Median;
  Result.PitchPx := Lag;
  Result.WirePx := Lag * (1 - Share);
  Result.AperturePx := Lag - Result.WirePx;
  Result.OpenShare := Sqr(Result.AperturePx / Max(1, Lag));
  Result.Ms := SW.ElapsedMilliseconds;
  Result.Valid := Lag > 0;
  Result.Mask := nil;
end;

function MpRouteC(const Plane, Cores, Dark: TRasterPlane8; const M: TMpModel): TMpResult;
var
  SW: TZStopwatch;
  Radii: TArray<Double>;
  I: Integer;
begin
  MpClear(Result);
  Result.Route := 3;
  Result.Width := Plane.Width;
  Result.Height := Plane.Height;
  SW := TZStopwatch.StartNew;
  { the cores say where the holes are; the transform of the dark side says how
    wide each hole really is, measured to the nearest bright wire pixel }
  Result.Cands := MpHolesIn(Cores, Dark, M.MinHoleArea);
  Result.Holes := Length(Result.Cands);
  SetLength(Radii, Result.Holes);
  for I := 0 to Result.Holes - 1 do
      Radii[I] := Result.Cands[I].InRadius;
  if Result.Holes > 0 then
    begin
      Result.AperturePx := 2 * MpMedianOf(Radii);
      Result.PitchPx := MpMedianPitch(Result.Cands);
    end;
  Result.OpenShare := Sqr(Result.AperturePx / Max(1, Result.PitchPx));
  Result.WirePx := Result.PitchPx - Result.AperturePx;
  Result.Ms := SW.ElapsedMilliseconds;
  Result.Valid := True;
end;

function MpAnalyze(const Plane: TRasterPlane8; const Route: Integer;
  const M: TMpModel): TMpResult;
var
  Level: Integer;
  Wire, Dark, Cores: TRasterPlane8;
begin
  MpClear(Result);
  if (Plane = nil) or Plane.IsEmpty then
      Exit;
  Level := MpOtsuLevel(Plane);
  Wire := MpWireMask(Plane, Level);
  try
    { dark side first: the holes plus the shadow that runs along every wire }
    Dark := MpInvert(Wire);
  finally
    DisposeObject(Wire);
  end;
  try
    { a hole core is dark and at least CoreDist away from the nearest bright
      pixel; the shadow channels never qualify, so one core per hole }
    Cores := MpCoreMask(Dark, M.CoreDist);
    try
      case Route of
        1: Result := MpRouteA(Plane, Cores, Dark, M);
        2: Result := MpRouteB(Plane, Dark, M);
        3: Result := MpRouteC(Plane, Cores, Dark, M);
      else
        MpClear(Result);
      end;
      Result.Level := Level;
      Result.Mask := Cores;
      Cores := nil;
    finally
      if Cores <> nil then
          DisposeObject(Cores);
    end;
  finally
    DisposeObject(Dark);
  end;
end;

procedure MpRelease(var R: TMpResult);
begin
  if R.Mask <> nil then
      DisposeObject(R.Mask);
  R.Mask := nil;
  SetLength(R.Cands, 0);
  R.Valid := False;
end;

function MpOverlayRaster(const Src: TMRaster; const R: TMpResult): TMRaster;
var
  X, Y, I: Integer;
  C: TRColor;
  Rad: Integer;
begin
  Result := NewRaster;
  Result.SetSize(Src.Width, Src.Height);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        Result.Pixel[X, Y] := Src.Pixel[X, Y];
  for I := 0 to Length(R.Cands) - 1 do
    begin
      C := RColor(80, 220, 130);
      Rad := Max(2, Round(R.Cands[I].InRadius));
      for X := Max(0, Round(R.Cands[I].Cx) - Rad) to
        Min(Src.Width - 1, Round(R.Cands[I].Cx) + Rad) do
        begin
          Result.Pixel[X, Max(0, Round(R.Cands[I].Cy) - Rad)] := C;
          Result.Pixel[X, Min(Src.Height - 1, Round(R.Cands[I].Cy) + Rad)] := C;
        end;
      for Y := Max(0, Round(R.Cands[I].Cy) - Rad) to
        Min(Src.Height - 1, Round(R.Cands[I].Cy) + Rad) do
        begin
          Result.Pixel[Max(0, Round(R.Cands[I].Cx) - Rad), Y] := C;
          Result.Pixel[Min(Src.Width - 1, Round(R.Cands[I].Cx) + Rad), Y] := C;
        end;
    end;
end;

function MpDefaultCase: TMpCaseModel;
begin
  Result.SheetsPerYear := 5.0e5;
  Result.YuanPerMiss := 8.0;
  Result.YuanPerComputeHour := 6.0;
  Result.MissRateA := 0.12;
  Result.MissRateB := 0.18;
  Result.MissRateC := 0.06;
end;

function MpCostOf(const C: TMpCaseModel; const R: TMpResult): TMpCost;
var
  Miss: Double;
begin
  Result.Route := R.Route;
  Result.MsPerSheet := R.Ms;
  case R.Route of
    1: Miss := C.MissRateA;
    2: Miss := C.MissRateB;
    3: Miss := C.MissRateC;
  else
    Miss := 1;
  end;
  Result.MissRate := Miss;
  Result.ComputePerSheet := R.Ms / 1000 / 3600 * C.YuanPerComputeHour;
  Result.MissLoss := C.SheetsPerYear * Miss * C.YuanPerMiss;
  Result.ComputeCost := C.SheetsPerYear * Result.ComputePerSheet;
  Result.Total := Result.MissLoss + Result.ComputeCost;
end;

end.
