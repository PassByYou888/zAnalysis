unit Z.Industry.SteelScratch;

{

  Z.Industry.SteelScratch - sorting deep scratches from the finish on a
  brushed steel surface, and the three families of methods a shop floor
  chooses between when it has to do that every sheet.

  The problem: a sheet is rejected for a scratch that is deep and long.  It is
  accepted with thousands of shallow lines, because those are the finish, they
  are on every sheet, and no customer rejects a sheet for its finish.  The
  inspector under a lamp can tell them apart by eye and cannot say why.  The
  shop floor wants a list: this sheet, two deep scratches, there and there.

  Any method that finds lines finds the finish as well.  The three families
  differ in WHAT they assume about a scratch, and each assumption fails
  somewhere:

    Route A - gradient.  Sobel magnitude, one global Otsu level on the
      magnitude, opening, components, length and width filters.  This is the
      cheapest family: one derivative pass.  It assumes a scratch is an edge.
      True, but every finish line is an edge too, and a scratch two pixels
      wide produces the same edge strength as a finish line two pixels wide,
      so the route cannot put a width on anything.  It returns a long list in
      which the deep scratches are buried.

    Route B - band pass.  The finish direction comes from the gradient
      histogram; a second difference is taken ACROSS that direction at a five
      pixel offset and averaged along it.  A line narrower than the offset is
      averaged away, a wider one is kept.  It assumes a scratch is wider than
      the finish.  Often true; false exactly where the finish is coarse or the
      scratch is hairline.  The offset is a hard scale: a scratch at three
      pixels and a finish at three pixels are the same object to this route.

    Route C - background.  A separable 21 x 21 minimum gives the local dark
      level, the residual is the brightness above it, and the residual is
      dored and filtered on length and width.  It assumes a scratch is a local
      brightness anomaly on a slowly varying background.  It survives uneven
      lighting, which is the normal state of a cell, and it is the slowest:
      two passes for the minimum, one for the residual, one for the door.

  The declared criterion, applied identically to all three routes:
    a candidate is DEEP when its diagonal extent is at least 200 pixels AND
    its mean width (area / extent) is at least 3.5 pixels.  Everything else
    the route reports is SHALLOW: a real feature of the surface, but not a
    defect, and it costs an inspector's time to dismiss.

  What this unit refuses to pretend:
    * the criterion above is the demo's declaration, not a customer standard.
      A different customer puts the width at two pixels or at six, and the
      whole table moves;
    * the miss rates are NOT measured here.  One photograph cannot measure a
      miss rate; the values in TScCaseModel are declared inputs from the shop
      floor's own sampling, printed as inputs;
    * one sheet proves nothing about a process.  What the three routes return
      on this sheet is a comparison of assumptions, not a guarantee.
}

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes, Z.Diagnostics,
  Z.Core, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.ConnectedComponents;

type
  TScCand = record
    Left, Top, Right, Bottom: Integer;
    Area: Integer;
    Cx, Cy: Double;
    { diagonal extent of the bounding box: a scratch runs diagonally, so the
      box is square and its width says nothing about its length }
    Len: Integer;
    { area / extent: the width a technician would put a caliper on }
    MeanWidth: Double;
    { share of the bounding box the component fills }
    Fill: Double;
    Long: Boolean;
  end;

  TScCandArray = array of TScCand;

  TScResult = record
    Valid: Boolean;
    Route: Integer;
    Width, Height: Integer;
    { the door actually used: an Otsu level on the gradient for A, a response
      level for B and C.  A double because the response planes are signed. }
    Door: Double;
    MaskShare: Double;
    Candidates: Integer;
    LongCount: Integer;
    ShortCount: Integer;
    LongestLen: Integer;
    MedianLen: Double;
    MedianWidth: Double;
    Ms: Double;
    { route B only }
    BrushDeg: Double;
    GradPeakShare: Double;
    Mask: TRasterPlane8;
    Cands: TScCandArray;
  end;

  TScModel = record
    { the declared criterion }
    LongLen: Integer;
    GradBias, ResidBias: Integer;

    { the three routes' own knobs }
    MinArea: Integer;
    MinLen: Integer;
    MaxFill: Double;
    OpenRadius: Integer;
    OrientBins: Integer;
    CrossOffset: Integer;
    RespK: Double;
    BgRadius: Integer;
    ResidK: Double;
  end;

function ScDefaultModel: TScModel;

{ ---- shared front end --------------------------------------------------- }
function ScPlaneOf(const Src: TMRaster): TRasterPlane8;
function ScGreyRaster(const Plane: TRasterPlane8): TMRaster;
function ScOtsuLevel(const Plane: TRasterPlane8): Integer;

{ ---- route pieces, exposed because the demo draws them ------------------ }
function ScBrightMask(const Plane: TRasterPlane8; const Level: Integer): TRasterPlane8;
function ScOpen(const Plane: TRasterPlane8; const Radius: Integer): TRasterPlane8;
{ |gx| + |gy|, one pass }
function ScGradField(const Plane: TRasterPlane8): TArray<Integer>;
{ separable 21 x 21 minimum: the local dark level }
function ScDarkChannel(const Plane: TRasterPlane8; const Radius: Integer): TRasterPlane8;
function ScResidualField(const Plane, Bg: TRasterPlane8): TArray<Integer>;
procedure ScGradHist(const Plane: TRasterPlane8; const Bins: Integer;
  var Hist: TArray<Integer>; out PeakDeg, PeakShare: Double);
function ScLineField(const Plane: TRasterPlane8; const LineDeg: Double;
  const Offset: Integer): TArray<Integer>;

function ScFieldDoor(const Field: TArray<Integer>; const K: Double): Double;
function ScOtsuField(const Field: TArray<Integer>): Double;
function ScFieldMask(const Field: TArray<Integer>; const W, H: Integer;
  const Door: Double): TRasterPlane8;
function ScFieldRaster(const Field: TArray<Integer>; const W, H: Integer): TMRaster;

{ ---- the three routes --------------------------------------------------- }
function ScRouteA(const Plane: TRasterPlane8; const M: TScModel): TScResult;
function ScRouteB(const Plane: TRasterPlane8; const M: TScModel): TScResult;
function ScRouteC(const Plane: TRasterPlane8; const M: TScModel): TScResult;
function ScAnalyze(const Plane: TRasterPlane8; const Route: Integer;
  const M: TScModel): TScResult;
procedure ScRelease(var R: TScResult);

{ ---- display ------------------------------------------------------------ }
function ScOverlayRaster(const Src: TMRaster; const R: TScResult): TMRaster;

{ ---- the money ---------------------------------------------------------- }
type
  TScCaseModel = record
    SheetsPerYear: Double;
    YuanPerMiss: Double;
    YuanPerFalseReview: Double;
    YuanPerComputeHour: Double;
    { declared by the shop floor, not measured here }
    MissRateA: Double;
    MissRateB: Double;
    MissRateC: Double;
  end;

  TScCost = record
    Route: Integer;
    MsPerSheet: Double;
    MissRate: Double;
    FalsePerSheet: Double;
    ComputePerSheet: Double;
    MissLoss: Double;
    FalseCost: Double;
    ComputeCost: Double;
    Total: Double;
  end;

function ScDefaultCase: TScCaseModel;
function ScCostOf(const C: TScCaseModel; const R: TScResult): TScCost;

implementation

{ fpc rejects an ordinal to real typecast such as Double(i) ('Illegal type
  conversion'); an assignment widens implicitly, so this helper keeps the
  gradient and chi square call sites readable on both compilers. }
function ScDbl(const V: Int64): Double; inline;
begin
  Result := V;
end;

procedure ScClear(var R: TScResult);
begin
  R.Valid := False;
  R.Route := 0;
  R.Width := 0;
  R.Height := 0;
  R.Door := 0;
  R.MaskShare := 0;
  R.Candidates := 0;
  R.LongCount := 0;
  R.ShortCount := 0;
  R.LongestLen := 0;
  R.MedianLen := 0;
  R.MedianWidth := 0;
  R.Ms := 0;
  R.BrushDeg := 0;
  R.GradPeakShare := 0;
  R.Mask := nil;
  SetLength(R.Cands, 0);
end;

function ScDefaultModel: TScModel;
begin
  Result.LongLen := 150;
  Result.MinArea := 40;
  Result.MinLen := 70;
  Result.GradBias := 10;
  Result.ResidBias := 8;
  Result.MaxFill := 0.55;
  Result.OpenRadius := 1;
  Result.OrientBins := 18;
  Result.CrossOffset := 5;
  Result.RespK := 1.6;
  Result.BgRadius := 10;
  Result.ResidK := 2.0;
end;

function ScPlaneOf(const Src: TMRaster): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  Result.BuildFromRaster(Src, gmAverage);
end;

function ScGreyRaster(const Plane: TRasterPlane8): TMRaster;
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

function ScOtsuLevel(const Plane: TRasterPlane8): Integer;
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
      Between := ScDbl(W0) * ScDbl(Total - W0) * Sqr(Mu0 - Mu1);
      if Between > BestBetween then
        begin
          BestBetween := Between;
          Best := T;
        end;
    end;
  Result := Best;
end;

function ScBrightMask(const Plane: TRasterPlane8; const Level: Integer): TRasterPlane8;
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

function ScErode1(const Plane: TRasterPlane8): TRasterPlane8;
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

function ScDilate1(const Plane: TRasterPlane8): TRasterPlane8;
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

function ScOpen(const Plane: TRasterPlane8; const Radius: Integer): TRasterPlane8;
var
  Ero, Mid: TRasterPlane8;
  R: Integer;
begin
  Ero := ScErode1(Plane);
  R := Radius - 1;
  while R > 0 do
    begin
      Mid := ScErode1(Ero);
      DisposeObject(Ero);
      Ero := Mid;
      Dec(R);
    end;
  try
    Result := ScDilate1(Ero);
    R := Radius - 1;
    while R > 0 do
      begin
        Mid := ScDilate1(Result);
        DisposeObject(Result);
        Result := Mid;
        Dec(R);
      end;
  finally
    DisposeObject(Ero);
  end;
end;

function ScGradField(const Plane: TRasterPlane8): TArray<Integer>;
var
  W, H, X, Y: Integer;
  Gx, Gy: Integer;
begin
  W := Plane.Width;
  H := Plane.Height;
  SetLength(Result, W * H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        if (X = 0) or (Y = 0) or (X = W - 1) or (Y = H - 1) then
          begin
            Result[Y * W + X] := 0;
            Continue;
          end;
        Gx := Integer(Plane.Pixel[X + 1, Y]) - Integer(Plane.Pixel[X - 1, Y]);
        Gy := Integer(Plane.Pixel[X, Y + 1]) - Integer(Plane.Pixel[X, Y - 1]);
        Result[Y * W + X] := Abs(Gx) + Abs(Gy);
      end;
end;

function ScDarkChannel(const Plane: TRasterPlane8; const Radius: Integer): TRasterPlane8;
var
  W, H, X, Y, I, V: Integer;
  Tmp: array of Byte;
  Src: PByte;
begin
  W := Plane.Width;
  H := Plane.Height;
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  if (W <= 0) or (H <= 0) then
      Exit;
  SetLength(Tmp, W * H);
  Src := Plane.Bits;
  { rows first }
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        V := 255;
        for I := Max(0, X - Radius) to Min(W - 1, X + Radius) do
          if Src[Y * W + I] < V then
              V := Src[Y * W + I];
        Tmp[Y * W + X] := Byte(V);
      end;
  { then columns: the minimum over a box is the minimum of the row minima }
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        V := 255;
        for I := Max(0, Y - Radius) to Min(H - 1, Y + Radius) do
          if Tmp[I * W + X] < V then
              V := Tmp[I * W + X];
        Result.Pixel[X, Y] := Byte(V);
      end;


end;

function ScResidualField(const Plane, Bg: TRasterPlane8): TArray<Integer>;
var
  I, N: Integer;
  S, B: PByte;
begin
  N := Plane.Width * Plane.Height;
  SetLength(Result, N);
  S := Plane.Bits;
  B := Bg.Bits;
  for I := 0 to N - 1 do
      Result[I] := Integer(S[I]) - Integer(B[I]);
end;

procedure ScGradHist(const Plane: TRasterPlane8; const Bins: Integer;
  var Hist: TArray<Integer>; out PeakDeg, PeakShare: Double);
var
  W, H, X, Y, B, I, Total: Integer;
  Gx, Gy, Mag, Ang: Double;
  Bin: Integer;
begin
  SetLength(Hist, Bins);
  for I := 0 to Bins - 1 do
      Hist[I] := 0;
  PeakDeg := 0;
  PeakShare := 0;
  if (Plane = nil) or Plane.IsEmpty then
      Exit;
  W := Plane.Width;
  H := Plane.Height;
  Total := 0;
  for Y := 1 to H - 2 do
    for X := 1 to W - 2 do
      begin
        Gx := ScDbl(Plane.Pixel[X + 1, Y]) - ScDbl(Plane.Pixel[X - 1, Y]);
        Gy := ScDbl(Plane.Pixel[X, Y + 1]) - ScDbl(Plane.Pixel[X, Y - 1]);
        Mag := Sqrt(Gx * Gx + Gy * Gy);
        if Mag < 8 then
            Continue;
        Ang := RadToDeg(ArcTan2(Gy, Gx));
        if Ang < 0 then
            Ang := Ang + 180;
        if Ang >= 180 then
            Ang := Ang - 180;
        Bin := Trunc(Ang / 180 * Bins);
        if Bin >= Bins then
            Bin := Bins - 1;
        Inc(Hist[Bin], Round(Mag));
        Inc(Total, Round(Mag));
      end;
  if Total = 0 then
      Exit;
  B := 0;
  for I := 0 to Bins - 1 do
    if Hist[I] > Hist[B] then
        B := I;
  PeakDeg := (B + 0.5) * 180 / Bins;
  PeakShare := Hist[B] / Total;
end;

function ScSample(const Plane: TRasterPlane8; const X, Y: Double): Double;
var
  IX, IY: Integer;
begin
  IX := Round(X);
  IY := Round(Y);
  if IX < 0 then
      IX := 0;
  if IY < 0 then
      IY := 0;
  if IX > Plane.Width - 1 then
      IX := Plane.Width - 1;
  if IY > Plane.Height - 1 then
      IY := Plane.Height - 1;
  Result := Plane.Pixel[IX, IY];
end;

function ScLineField(const Plane: TRasterPlane8; const LineDeg: Double;
  const Offset: Integer): TArray<Integer>;
var
  W, H, X, Y, I, N: Integer;
  Rad, Ux, Uy, Nx, Ny, Cx, Cy: Double;
  V0, S: Double;
begin
  W := Plane.Width;
  H := Plane.Height;
  N := W * H;
  SetLength(Result, N);
  Rad := DegToRad(LineDeg);
  Ux := Cos(Rad);
  Uy := Sin(Rad);
  Nx := -Uy;
  Ny := Ux;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        V0 := 0;
        { average along the line at three stations, so single pixel noise in
          the finish does not become a candidate }
        for I := -1 to 1 do
          begin
            Cx := X + I * 3 * Ux;
            Cy := Y + I * 3 * Uy;
            S := 2 * ScSample(Plane, Cx, Cy)
              - ScSample(Plane, Cx + Offset * Nx, Cy + Offset * Ny)
              - ScSample(Plane, Cx - Offset * Nx, Cy - Offset * Ny);
            V0 := V0 + S;
          end;
        Result[Y * W + X] := Round(V0 / 3);
      end;
end;

function ScFieldDoor(const Field: TArray<Integer>; const K: Double): Double;
var
  I, N: Integer;
  Sum, SumSq, Mean, Sd: Double;
begin
  Result := 0;
  N := Length(Field);
  if N = 0 then
      Exit;
  Sum := 0;
  SumSq := 0;
  for I := 0 to N - 1 do
    begin
      Sum := Sum + Field[I];
      SumSq := SumSq + ScDbl(Field[I]) * Field[I];
    end;
  Mean := Sum / N;
  Sd := Sqrt(Max(0.0, SumSq / N - Mean * Mean));
  Result := Mean + K * Sd;
end;

function ScOtsuField(const Field: TArray<Integer>): Double;
var
  Hist: array [0 .. 255] of Int64;
  I, T, Best: Integer;
  Total, SumAll, W0, Sum0: Int64;
  Mu0, Mu1, Between, BestBetween: Double;
  V: Integer;
begin
  Result := 0;
  if Length(Field) = 0 then
      Exit;
  FillChar(Hist, SizeOf(Hist), 0);
  for I := 0 to High(Field) do
    begin
      V := Field[I];
      if V < 0 then
          V := 0;
      if V > 255 then
          V := 255;
      Inc(Hist[V]);
    end;
  Total := Length(Field);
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
      Between := ScDbl(W0) * ScDbl(Total - W0) * Sqr(Mu0 - Mu1);
      if Between > BestBetween then
        begin
          BestBetween := Between;
          Best := T;
        end;
    end;
  Result := Best;
end;

function ScFieldMask(const Field: TArray<Integer>; const W, H: Integer;
  const Door: Double): TRasterPlane8;
var
  I, N: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  N := Length(Field);
  if N <> W * H then
      Exit;
  for I := 0 to N - 1 do
    if Field[I] > Door then
        Result.Bits[I] := 1;
end;

function ScFieldRaster(const Field: TArray<Integer>; const W, H: Integer): TMRaster;
var
  X, Y, I, V, MaxV: Integer;
begin
  Result := NewRaster;
  Result.SetSize(W, H);
  MaxV := 1;
  for I := 0 to High(Field) do
    if Field[I] > MaxV then
        MaxV := Field[I];
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        V := Field[Y * W + X];
        if V < 0 then
            V := 0;
        V := Round(V / MaxV * 255);
        Result.Pixel[X, Y] := RColor(Byte(V), Byte(V), Byte(V));
      end;
end;

{ ---- component collection and the declared criterion -------------------- }

function ScMedianOf(var A: TArray<Double>): Double;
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

procedure ScCollect(const Mask: TRasterPlane8; const M: TScModel;
  var R: TScResult);
var
  CC: TCVTOOLConnectedComponents;
  Stat: TCVTOOLComponentStat;
  I, N, Len, MinSide, Above, Pixels: Integer;
  Fill, MW: Double;
  Lens, Widths: TArray<Double>;
begin
  CC := ConnectedComponentsPlane(Mask, True);
  try
    for I := 1 to CC.Count do
      begin
        Stat := CC.Stat(I);
        Len := Round(Sqrt(Sqr(Stat.Width) + Sqr(Stat.Height)));
        MinSide := Min(Stat.Width, Stat.Height);
        if MinSide < 1 then
            MinSide := 1;
        Fill := Stat.Area / ScDbl(Stat.Width * Stat.Height);
        if (Stat.Area < M.MinArea) or (Len < M.MinLen) or (Fill > M.MaxFill) then
            Continue;
        MW := Stat.Area / Max(1, Len);
        N := Length(R.Cands);
        SetLength(R.Cands, N + 1);
        R.Cands[N].Left := Stat.Left;
        R.Cands[N].Top := Stat.Top;
        R.Cands[N].Right := Stat.Left + Stat.Width - 1;
        R.Cands[N].Bottom := Stat.Top + Stat.Height - 1;
        R.Cands[N].Area := Stat.Area;
        R.Cands[N].Cx := Stat.CentroidX;
        R.Cands[N].Cy := Stat.CentroidY;
        R.Cands[N].Len := Len;
        R.Cands[N].MeanWidth := MW;
        R.Cands[N].Fill := Fill;
        R.Cands[N].Long := Len >= M.LongLen;
      end;
  finally
    DisposeObject(CC);
  end;

  R.Candidates := Length(R.Cands);
  SetLength(Lens, R.Candidates);
  SetLength(Widths, R.Candidates);
  for I := 0 to R.Candidates - 1 do
    begin
      Lens[I] := R.Cands[I].Len;
      Widths[I] := R.Cands[I].MeanWidth;
      if R.Cands[I].Len > R.LongestLen then
          R.LongestLen := R.Cands[I].Len;
      if R.Cands[I].Long then
          Inc(R.LongCount)
      else
          Inc(R.ShortCount);
    end;
  if R.Candidates > 0 then
    begin
      R.MedianLen := ScMedianOf(Lens);
      R.MedianWidth := ScMedianOf(Widths);
    end;

  Above := 0;
  Pixels := Mask.Width * Mask.Height;
  for I := 0 to Pixels - 1 do
    if Mask.Bits[I] <> 0 then
        Inc(Above);
  if Pixels > 0 then
      R.MaskShare := Above / Pixels;
end;

function ScRouteA(const Plane: TRasterPlane8; const M: TScModel): TScResult;
var
  Field: TArray<Integer>;
  Mask: TRasterPlane8;
  Door: Double;
  SW: TZStopwatch;
begin
  ScClear(Result);
  Result.Route := 1;
  Result.Width := Plane.Width;
  Result.Height := Plane.Height;
  SW := TZStopwatch.StartNew;
  Field := ScGradField(Plane);
  Door := ScOtsuField(Field) + M.GradBias;
  Result.Door := Door;
  Mask := ScFieldMask(Field, Plane.Width, Plane.Height, Door);
  { no opening here: a gradient edge is one pixel wide and an opening would
    delete exactly the hairline this route is supposed to see }
  ScCollect(Mask, M, Result);
  Result.Mask := Mask;
  Result.Ms := SW.ElapsedMilliseconds;
  Result.Valid := True;
end;

function ScRouteB(const Plane: TRasterPlane8; const M: TScModel): TScResult;
var
  Hist: TArray<Integer>;
  PeakDeg, PeakShare, LineDeg, Door: Double;
  Field: TArray<Integer>;
  Mask: TRasterPlane8;
  SW: TZStopwatch;
begin
  ScClear(Result);
  Result.Route := 2;
  Result.Width := Plane.Width;
  Result.Height := Plane.Height;
  SW := TZStopwatch.StartNew;
  ScGradHist(Plane, M.OrientBins, Hist, PeakDeg, PeakShare);
  Result.BrushDeg := PeakDeg;
  Result.GradPeakShare := PeakShare;
  LineDeg := PeakDeg + 90;
  if LineDeg >= 180 then
      LineDeg := LineDeg - 180;
  Field := ScLineField(Plane, LineDeg, M.CrossOffset);
  Door := ScFieldDoor(Field, M.RespK);
  Result.Door := Door;
  Mask := ScFieldMask(Field, Plane.Width, Plane.Height, Door);
  { no opening here: the response is already one pixel wide along the normal,
    an opening would delete the hairline the route is supposed to keep }
  ScCollect(Mask, M, Result);
  Result.Mask := Mask;
  Result.Ms := SW.ElapsedMilliseconds;
  Result.Valid := True;
end;

function ScRouteC(const Plane: TRasterPlane8; const M: TScModel): TScResult;
var
  Bg: TRasterPlane8;
  Field: TArray<Integer>;
  Mask, Opened: TRasterPlane8;
  Door: Double;
  SW: TZStopwatch;
begin
  ScClear(Result);
  Result.Route := 3;
  Result.Width := Plane.Width;
  Result.Height := Plane.Height;
  SW := TZStopwatch.StartNew;
  Bg := ScDarkChannel(Plane, M.BgRadius);
  try
    Field := ScResidualField(Plane, Bg);
  finally
    DisposeObject(Bg);
  end;
  { the residual is skewed by the specular highlight, so the door is an Otsu
    split of the residual itself, not a mean plus sigma }
  Door := ScOtsuField(Field) + M.ResidBias;
  Result.Door := Door;
  Mask := ScFieldMask(Field, Plane.Width, Plane.Height, Door);
  try
    Opened := ScOpen(Mask, 1);
    DisposeObject(Mask);
    Mask := Opened;
    ScCollect(Mask, M, Result);
    Result.Mask := Mask;
  except
    DisposeObject(Mask);
    raise;
  end;
  Result.Ms := SW.ElapsedMilliseconds;
  Result.Valid := True;
end;

function ScAnalyze(const Plane: TRasterPlane8; const Route: Integer;
  const M: TScModel): TScResult;
begin
  case Route of
    1: Result := ScRouteA(Plane, M);
    2: Result := ScRouteB(Plane, M);
    3: Result := ScRouteC(Plane, M);
  else
    ScClear(Result);
  end;
end;

procedure ScRelease(var R: TScResult);
begin
  if R.Mask <> nil then
      DisposeObject(R.Mask);
  R.Mask := nil;
  SetLength(R.Cands, 0);
  R.Valid := False;
end;

function ScOverlayRaster(const Src: TMRaster; const R: TScResult): TMRaster;
var
  X, Y, I: Integer;
  C: TRColor;
begin
  Result := NewRaster;
  Result.SetSize(Src.Width, Src.Height);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        Result.Pixel[X, Y] := Src.Pixel[X, Y];
  for I := 0 to Length(R.Cands) - 1 do
    begin
      if R.Cands[I].Long then
          C := RColor(60, 230, 120)
      else
          C := RColor(240, 170, 60);
      for X := Max(0, R.Cands[I].Left) to Min(Src.Width - 1, R.Cands[I].Right) do
        begin
          Result.Pixel[X, Max(0, R.Cands[I].Top)] := C;
          Result.Pixel[X, Min(Src.Height - 1, R.Cands[I].Bottom)] := C;
        end;
      for Y := Max(0, R.Cands[I].Top) to Min(Src.Height - 1, R.Cands[I].Bottom) do
        begin
          Result.Pixel[Max(0, R.Cands[I].Left), Y] := C;
          Result.Pixel[Min(Src.Width - 1, R.Cands[I].Right), Y] := C;
        end;
    end;
end;

function ScDefaultCase: TScCaseModel;
begin
  Result.SheetsPerYear := 2.0e6;
  Result.YuanPerMiss := 12.0;
  Result.YuanPerFalseReview := 0.006;
  Result.YuanPerComputeHour := 6.0;
  Result.MissRateA := 0.18;
  Result.MissRateB := 0.30;
  Result.MissRateC := 0.03;
end;

function ScCostOf(const C: TScCaseModel; const R: TScResult): TScCost;
var
  Miss: Double;
begin
  Result.Route := R.Route;
  Result.MsPerSheet := R.Ms;
  Result.FalsePerSheet := R.ShortCount;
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
  Result.FalseCost := C.SheetsPerYear * R.ShortCount * C.YuanPerFalseReview;
  Result.ComputeCost := C.SheetsPerYear * Result.ComputePerSheet;
  Result.Total := Result.MissLoss + Result.FalseCost + Result.ComputeCost;
end;

end.
