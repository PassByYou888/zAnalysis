unit Z.Industry.HoneyCore;

{
  Z.Industry.HoneyCore - honeycomb paper core measured on a real photograph.

  The problem: a honeycomb paper core is bought and sold by its cell geometry.
  The buyer states a cell side and a wall thickness; the plant that gets a
  pallet wants to know whether the core it received is the core it ordered,
  because a core that is 6 percent thinner in the wall loses a noticeable part
  of its flat crush strength, and nobody sees that by eye on a stack of boards.

  What is measured here, in the order the unit does it:
    1. grey plane; the cell voids are the dark side of the sheet, so one Otsu
       level separates void from wall.  The level is computed here, not passed
       in, because brightness of a kraft wall depends on the mill and the day;
    2. a one pixel opening removes the paper fuzz that otherwise welds two
       neighbouring cells together;
    3. connected components of the void mask give the cell count and, per cell,
       area, bounding box, centroid and occupancy (area over bbox area);
    4. the L2 distance transform of the mask gives the inradius of every cell:
       the maximum of the distance map inside the cell.  For a hexagonal void
       the inradius times two is the neighbour centre distance minus the wall,
       which is the relation step 6 uses;
    5. the equivalent hexagon side: area = (3*sqrt(3)/2) * side^2, so
       side = sqrt(2*area / (3*sqrt(3))).  This is the number a spec sheet
       quotes, and it is the only size number that survives a tilted camera;
    6. wall thickness by walking the segment between the centroids of a cell
       and its nearest neighbour and counting the wall pixels on it.  This is
       deliberately local: a global mean over the sheet would be dominated by
       the sheet edges, where the core is cut and the wall looks thicker;
    7. porosity = void pixels / (void pixels + wall pixels), where the wall
       pixels are taken inside the void mask dilated by three pixels.  The
       three pixel band is the compromise: narrower misses the wall between
       cells whose edge is soft, wider starts counting the free surface of the
       sheet, which is not wall.

  What the unit refuses to pretend:
    * the photograph is an oblique view, so the cells at the top of the frame
      are smaller than the cells at the bottom.  Sizes are therefore reported
      as medians and the spread is reported next to them; a single "cell size"
      number for the whole sheet would be a fiction;
    * the wall count is a pixel count on a segment, not a metrology grade
      thickness.  On this sample the wall is two pixels wide, so the number
      is good to about one pixel;
    * nothing here calibrates millimetres.  Pixels per millimetre is an input.

  Determinism: no randomness, no threading, median of equal values is stable.
}

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.ConnectedComponents,
  Z.MemoryRaster.CVTOOL.DistanceTransform;

type
  { One void cell. }
  THnCell = record
    Cx, Cy: Double;
    Area: Integer;
    Left, Top, Right, Bottom: Integer;
    { max of the L2 distance map inside the cell, in px }
    InRadius: Double;
    { equivalent hexagon side from the area, in px }
    Side: Double;
    { area / bbox area }
    Occupancy: Double;
  end;

  THnCellArray = array of THnCell;

  THnResult = record
    Valid: Boolean;
    Width, Height: Integer;
    Level: Integer;
    VoidPixels: Integer;
    VoidShare: Double;
    { void / (void + wall) inside the three pixel band }
    Porosity: Double;
    RawCount: Integer;
    CellCount: Integer;
    MedianArea: Double;
    MedianSide: Double;
    MedianInRadius: Double;
    MedianPitch: Double;
    MedianWall: Double;
    MedianOccupancy: Double;
    { coefficient of variation of the cell area, in percent }
    AreaCv: Double;
  end;

function HnPlaneOf(const Src: TMRaster): TRasterPlane8;
function HnOtsuLevel(const Plane: TRasterPlane8): Integer;

{ 1 where the grey level is below Level: the cell voids. }
function HnVoidMask(const Plane: TRasterPlane8; const Level: Integer): TRasterPlane8;

{ Square morphology, radius in pixels, implemented here so the unit does not
  depend on the host pipeline.  Radius 0 returns an unchanged copy. }
function HnErode(const Plane: TRasterPlane8; const Radius: Integer): TRasterPlane8;
function HnDilate(const Plane: TRasterPlane8; const Radius: Integer): TRasterPlane8;
function HnOpen(const Plane: TRasterPlane8; const Radius: Integer): TRasterPlane8;

function HnMaskShare(const Plane: TRasterPlane8): Double;

{ The measurement.  Mask must already be opened; Analyze opens it itself when
  Mask is nil.  MinInRadius and MinArea reject fuzz and cut cells. }
function HnAnalyze(const Plane: TRasterPlane8; out Cells: THnCellArray;
  const MinInRadius: Double = 7.0; const MinArea: Integer = 250): THnResult;

{ ---- display rasters ---------------------------------------------------- }
function HnGreyRaster(const Plane: TRasterPlane8): TMRaster;
function HnMaskRaster(const Plane: TRasterPlane8): TMRaster;
{ Source image with a ring drawn on every kept cell and its number. }
function HnRingRaster(const Src: TMRaster; const Cells: THnCellArray): TMRaster;
{ The void mask painted over the source in a translucent tint. }
function HnOverlayRaster(const Src: TMRaster; const Plane: TRasterPlane8): TMRaster;

{ ---- sheet economics ---------------------------------------------------- }

type
  { A core production line.  Every field is printed by the demo, because a
    money number without its assumptions is a slogan. }
  THnModel = record
    M2PerYear: Double;          { core produced, square metres }
    SheetM2: Double;            { one board, square metres }
    SampleEvery: Integer;       { one sheet in N is checked by hand }
    SecondsPerSheet: Double;    { manual check, seconds }
    YuanPerHour: Double;
    OutOfToleranceShare: Double;{ sheets outside the wall tolerance }
    MissShare: Double;          { of those, the share the sampling misses }
    CostPerMissedSheet: Double; { downgrade, complaint, reship, CNY }
    CameraYuanPerSheet: Double; { amortised camera and compute per sheet }
  end;

  THnMoney = record
    SheetsPerYear: Double;
    SheetsChecked: Double;
    LaborSaved: Double;
    MissedLossBefore: Double;
    MissedLossAfter: Double;
    CameraCost: Double;
    GainPerYear: Double;
    GainPerM2: Double;
  end;

function HnDefaultModel: THnModel;
function HnMoneyOf(const M: THnModel): THnMoney;
{ Money with one field replaced, for the sensitivity line. }
function HnGainAt(const M: THnModel; const OutOfToleranceShare: Double): Double;

{ Pixel to millimetre for the equivalent side, so the table can quote a spec. }
function HnSideMm(const R: THnResult; const PxPerMm: Double): Double;

implementation

function HnPlaneOf(const Src: TMRaster): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  Result.BuildFromRaster(Src, gmAverage);
end;

function HnOtsuLevel(const Plane: TRasterPlane8): Integer;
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

function HnVoidMask(const Plane: TRasterPlane8; const Level: Integer): TRasterPlane8;
var
  I, N: Integer;
  Bits: PByte;
  Dst: PByte;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Plane.Width, Plane.Height, 0);
  N := Plane.Width * Plane.Height;
  Bits := Plane.Bits;
  Dst := Result.Bits;
  for I := 0 to N - 1 do
    if Bits[I] < Byte(Level) then
        Dst[I] := 1;
end;

{ Horizontal pass: min over the window.  Written out rather than calling the
  host morphology so the window radius and the border rule are visible. }
function HnPassMin(const Src: TRasterPlane8; const Radius: Integer): TRasterPlane8;
var
  W, H, X, Y, I, R, Lo, Hi: Integer;
  S, D: PByte;
  V, M: Byte;
begin
  W := Src.Width;
  H := Src.Height;
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  if Radius <= 0 then
    begin
      S := Src.Bits;
      D := Result.Bits;
      for I := 0 to W * H - 1 do
          D[I] := S[I];
      Exit;
    end;
  S := Src.Bits;
  D := Result.Bits;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        Lo := Max(0, X - Radius);
        Hi := Min(W - 1, X + Radius);
        M := 255;
        for R := Lo to Hi do
          begin
            V := S[Y * W + R];
            if V < M then
                M := V;
            if M = 0 then
                Break;
          end;
        D[Y * W + X] := M;
      end;
end;

function HnPassMax(const Src: TRasterPlane8; const Radius: Integer): TRasterPlane8;
var
  W, H, X, Y, I, R, Lo, Hi: Integer;
  S, D: PByte;
  V, M: Byte;
begin
  W := Src.Width;
  H := Src.Height;
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  if Radius <= 0 then
    begin
      S := Src.Bits;
      D := Result.Bits;
      for I := 0 to W * H - 1 do
          D[I] := S[I];
      Exit;
    end;
  S := Src.Bits;
  D := Result.Bits;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        Lo := Max(0, X - Radius);
        Hi := Min(W - 1, X + Radius);
        M := 0;
        for R := Lo to Hi do
          begin
            V := S[Y * W + R];
            if V > M then
                M := V;
            if M = 1 then
                Break;
          end;
        D[Y * W + X] := M;
      end;
end;

function HnTranspose(const Src: TRasterPlane8): TRasterPlane8;
var
  W, H, X, Y: Integer;
  S, D: PByte;
begin
  W := Src.Width;
  H := Src.Height;
  Result := TRasterPlane8.Create;
  Result.SetSize(H, W, 0);
  S := Src.Bits;
  D := Result.Bits;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
        D[X * H + Y] := S[Y * W + X];
end;

function HnErode(const Plane: TRasterPlane8; const Radius: Integer): TRasterPlane8;
var
  Pass, Tr: TRasterPlane8;
begin
  if Radius <= 0 then
    begin
      Result := HnPassMin(Plane, 0);
      Exit;
    end;
  Pass := HnPassMin(Plane, Radius);
  try
    Tr := HnTranspose(Pass);
  finally
    DisposeObject(Pass);
  end;
  try
    Pass := HnPassMin(Tr, Radius);
  finally
    DisposeObject(Tr);
  end;
  try
    Result := HnTranspose(Pass);
  finally
    DisposeObject(Pass);
  end;
end;

function HnDilate(const Plane: TRasterPlane8; const Radius: Integer): TRasterPlane8;
var
  Pass, Tr: TRasterPlane8;
begin
  if Radius <= 0 then
    begin
      Result := HnPassMax(Plane, 0);
      Exit;
    end;
  Pass := HnPassMax(Plane, Radius);
  try
    Tr := HnTranspose(Pass);
  finally
    DisposeObject(Pass);
  end;
  try
    Pass := HnPassMax(Tr, Radius);
  finally
    DisposeObject(Tr);
  end;
  try
    Result := HnTranspose(Pass);
  finally
    DisposeObject(Pass);
  end;
end;

function HnOpen(const Plane: TRasterPlane8; const Radius: Integer): TRasterPlane8;
var
  Ero: TRasterPlane8;
begin
  Ero := HnErode(Plane, Radius);
  try
    Result := HnDilate(Ero, Radius);
  finally
    DisposeObject(Ero);
  end;
end;

function HnMaskShare(const Plane: TRasterPlane8): Double;
var
  I, N, C: Integer;
  Bits: PByte;
begin
  Result := 0;
  if (Plane = nil) or Plane.IsEmpty then
      Exit;
  N := Plane.Width * Plane.Height;
  Bits := Plane.Bits;
  C := 0;
  for I := 0 to N - 1 do
    if Bits[I] <> 0 then
        Inc(C);
  Result := C / N;
end;

function HnMedianOf(const Values: array of Double): Double;
var
  T: array of Double;
  I, J, N: Integer;
  V: Double;
begin
  Result := 0;
  N := Length(Values);
  if N = 0 then
      Exit;
  SetLength(T, N);
  for I := 0 to N - 1 do
      T[I] := Values[I];
  for I := 1 to N - 1 do
    begin
      V := T[I];
      J := I - 1;
      while (J >= 0) and (T[J] > V) do
        begin
          T[J + 1] := T[J];
          Dec(J);
        end;
      T[J + 1] := V;
    end;
  if Odd(N) then
      Result := T[N div 2]
  else
      Result := (T[N div 2 - 1] + T[N div 2]) / 2;
end;

{ Wall pixels on the segment between two cell centroids: the shortest run of
  zero mask pixels in the middle third, so a soft cell edge does not win. }
function HnWallOnSegment(const Mask: TRasterPlane8;
  const X1, Y1, X2, Y2: Double): Double;
var
  W, H, I, Steps, K, XI, YI: Integer;
  T, X, Y: Double;
  Run, Best: Integer;
begin
  W := Mask.Width;
  H := Mask.Height;
  X := X2 - X1;
  Y := Y2 - Y1;
  Steps := Max(8, Round(Sqrt(X * X + Y * Y)));
  Best := -1;
  Run := 0;
  for I := 0 to Steps - 1 do
    begin
      T := I / (Steps - 1);
      if (T < 0.34) or (T > 0.66) then
          Continue;
      XI := Round(X1 + X * T);
      YI := Round(Y1 + Y * T);
      K := 0;
      if (XI >= 0) and (YI >= 0) and (XI < W) and (YI < H) then
          K := Mask.Pixel[XI, YI];
      if K = 0 then
        begin
          Inc(Run);
          if (Best < 0) or (Run < Best) then
              Best := Run;
        end
      else
          Run := 0;
    end;
  if Best < 0 then
      Result := 0
  else
      Result := Best;
end;

function HnAnalyze(const Plane: TRasterPlane8; out Cells: THnCellArray;
  const MinInRadius: Double; const MinArea: Integer): THnResult;
var
  W, H, N, I, J, X, Y, K, Best: Integer;
  Level: Integer;
  Mask, Band: TRasterPlane8;
  Dist: TCVTOOLFloatMap;
  CC: TCVTOOLConnectedComponents;
  Stat: TCVTOOLComponentStat;
  Areas, Sides, Radii, Occ, Pitches, Walls, PitchList: array of Double;
  Cx, Cy: array of Double;
  VoidC, WallC: Integer;
  Sum, SumSq, Mean: Double;
  Bits: PByte;
  MinDist, DD: Double;
  StatArea: Integer;
begin
  FillChar(Result, SizeOf(Result), 0);
  SetLength(Cells, 0);
  Result.Valid := False;
  if (Plane = nil) or Plane.IsEmpty then
      Exit;

  W := Plane.Width;
  H := Plane.Height;
  Result.Width := W;
  Result.Height := H;
  Result.Level := HnOtsuLevel(Plane);
  Level := Result.Level;

  { 1 + 2: void mask, then a one pixel opening }
  Mask := HnVoidMask(Plane, Level);
  try
    begin
      Band := HnOpen(Mask, 1);
      DisposeObject(Mask);
      Mask := Band;
    end;

    Bits := Mask.Bits;
    VoidC := 0;
    for I := 0 to W * H - 1 do
      if Bits[I] <> 0 then
          Inc(VoidC);
    Result.VoidPixels := VoidC;
    Result.VoidShare := VoidC / (W * H);

    { 7: the wall band is the void mask dilated by three pixels }
    Band := HnDilate(Mask, 3);
    try
      K := 0;
      Bits := Band.Bits;
      WallC := 0;
      VoidC := 0;
      for I := 0 to W * H - 1 do
        if Bits[I] <> 0 then
          begin
            Inc(K);
            if Mask.Bits[I] <> 0 then
                Inc(VoidC)
            else
                Inc(WallC);
          end;
    finally
      DisposeObject(Band);
    end;
    if K > 0 then
        Result.Porosity := VoidC / K
    else
        Result.Porosity := 0;

    Dist := DistanceTransformPlane(Mask, dtL2, 5, nil);
    try
      CC := ConnectedComponentsPlane(Mask, True);
      try
        Result.RawCount := CC.Count;
        for I := 1 to CC.Count do
          begin
            Stat := CC.Stat(I);
            if Stat.Area < MinArea then
                Continue;
            Best := -1;
            for Y := Stat.Top to Stat.Top + Stat.Height - 1 do
              for X := Stat.Left to Stat.Left + Stat.Width - 1 do
                if (X >= 0) and (Y >= 0) and (X < W) and (Y < H) then
                  if Mask.Pixel[X, Y] <> 0 then
                    begin
                      K := Trunc(Dist.Value[X, Y]);
                      if K > Best then
                          Best := K;
                    end;
            if Best < MinInRadius then
                Continue;

            J := Length(Cells);
            SetLength(Cells, J + 1);
            StatArea := Stat.Area;
            Cells[J].Cx := Stat.CentroidX;
            Cells[J].Cy := Stat.CentroidY;
            Cells[J].Area := StatArea;
            Cells[J].Left := Stat.Left;
            Cells[J].Top := Stat.Top;
            Cells[J].Right := Stat.Left + Stat.Width - 1;
            Cells[J].Bottom := Stat.Top + Stat.Height - 1;
            DD := Dist.Value[Round(Stat.CentroidX), Round(Stat.CentroidY)];
            Cells[J].InRadius := Best;
            { 5: equivalent hexagon side }
            Cells[J].Side := Sqrt(2.0 * StatArea / (3.0 * Sqrt(3.0)));
            if (Stat.Width > 0) and (Stat.Height > 0) then
                Cells[J].Occupancy := StatArea / (Stat.Width * Stat.Height)
            else
                Cells[J].Occupancy := 0;
          end;
      finally
        DisposeObject(CC);
      end;
    finally
      DisposeObject(Dist);
    end;

    Result.CellCount := Length(Cells);
    SetLength(Areas, Result.CellCount);
    SetLength(Sides, Result.CellCount);
    SetLength(Radii, Result.CellCount);
    SetLength(Occ, Result.CellCount);
    SetLength(Pitches, Result.CellCount);
    SetLength(Walls, Result.CellCount);
    for I := 0 to Result.CellCount - 1 do
      begin
        Areas[I] := Cells[I].Area;
        Sides[I] := Cells[I].Side;
        Radii[I] := Cells[I].InRadius;
        Occ[I] := Cells[I].Occupancy;
      end;

    { 6: nearest neighbour, then the wall on the way to it }
    for I := 0 to Result.CellCount - 1 do
      begin
        MinDist := 1.0e30;
        K := -1;
        for J := 0 to Result.CellCount - 1 do
          if J <> I then
            begin
              DD := Sqrt(Sqr(Cells[I].Cx - Cells[J].Cx) +
                Sqr(Cells[I].Cy - Cells[J].Cy));
              if DD < MinDist then
                begin
                  MinDist := DD;
                  K := J;
                end;
            end;
        if K >= 0 then
          begin
            Pitches[I] := MinDist;
            Walls[I] := HnWallOnSegment(Mask, Cells[I].Cx, Cells[I].Cy,
              Cells[K].Cx, Cells[K].Cy);
          end
        else
          begin
            Pitches[I] := 0;
            Walls[I] := 0;
          end;
      end;

    Result.MedianArea := HnMedianOf(Areas);
    Result.MedianSide := HnMedianOf(Sides);
    Result.MedianInRadius := HnMedianOf(Radii);
    Result.MedianOccupancy := HnMedianOf(Occ);
    Result.MedianPitch := HnMedianOf(Pitches);
    Result.MedianWall := HnMedianOf(Walls);

    if Result.CellCount > 1 then
      begin
        Sum := 0;
        SumSq := 0;
        for I := 0 to Result.CellCount - 1 do
          begin
            Sum := Sum + Areas[I];
            SumSq := SumSq + Areas[I] * Areas[I];
          end;
        Mean := Sum / Result.CellCount;
        if Mean > 0 then
            Result.AreaCv := Sqrt(Max(0.0, SumSq / Result.CellCount - Mean * Mean))
              / Mean * 100
        else
            Result.AreaCv := 0;
      end;

    Result.Valid := (Result.CellCount >= 8) and (Result.Porosity >= 0.5);
  finally
    DisposeObject(Mask);
  end;
end;

function HnSideMm(const R: THnResult; const PxPerMm: Double): Double;
begin
  if PxPerMm <= 0 then
      Result := 0
  else
      Result := R.MedianSide / PxPerMm;
end;

{ ---- display ------------------------------------------------------------ }

function HnGreyRaster(const Plane: TRasterPlane8): TMRaster;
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

function HnMaskRaster(const Plane: TRasterPlane8): TMRaster;
var
  X, Y: Integer;
begin
  Result := NewRaster;
  Result.SetSize(Plane.Width, Plane.Height);
  for Y := 0 to Plane.Height - 1 do
    for X := 0 to Plane.Width - 1 do
      if Plane.Pixel[X, Y] <> 0 then
          Result.Pixel[X, Y] := RColor(34, 34, 34)
      else
          Result.Pixel[X, Y] := RColor(248, 246, 240);
end;

function HnOverlayRaster(const Src: TMRaster; const Plane: TRasterPlane8): TMRaster;
var
  X, Y: Integer;
  R, G, B: Byte;
begin
  Result := NewRaster;
  Result.SetSize(Src.Width, Src.Height);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        R := Src.PixelRed[X, Y];
        G := Src.PixelGreen[X, Y];
        B := Src.PixelBlue[X, Y];
        if Plane.Pixel[X, Y] <> 0 then
          begin
            Result.Pixel[X, Y] := RColor(Byte(Min(255, 40 + R div 2)),
              Byte(Min(255, 90 + G div 3)), Byte(Min(255, 190 + B div 4)));
          end
        else
            Result.Pixel[X, Y] := RColor(R, G, B);
      end;
end;

function HnRingRaster(const Src: TMRaster; const Cells: THnCellArray): TMRaster;
var
  I, S, Steps, X, Y, W, H: Integer;
  A, R: Double;
begin
  Result := NewRaster;
  Result.SetSize(Src.Width, Src.Height);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        Result.Pixel[X, Y] := RColor(Src.PixelRed[X, Y], Src.PixelGreen[X, Y],
          Src.PixelBlue[X, Y]);
  W := Src.Width;
  H := Src.Height;
  for I := 0 to Length(Cells) - 1 do
    begin
      R := Cells[I].InRadius + 3;
      Steps := Max(24, Round(2 * Pi * R));
      for S := 0 to Steps - 1 do
        begin
          A := 2 * Pi * S / Steps;
          X := Round(Cells[I].Cx + R * Cos(A));
          Y := Round(Cells[I].Cy + R * Sin(A));
          if (X >= 0) and (Y >= 0) and (X < W) and (Y < H) then
              Result.Pixel[X, Y] := RColor(255, 140, 26);
        end;
    end;
end;

{ ---- money -------------------------------------------------------------- }

function HnDefaultModel: THnModel;
begin
  Result.M2PerYear := 12000000.0;
  Result.SheetM2 := 2.4;
  Result.SampleEvery := 200;
  Result.SecondsPerSheet := 25.0;
  Result.YuanPerHour := 45.0;
  Result.OutOfToleranceShare := 0.003;
  Result.MissShare := 0.995;
  Result.CostPerMissedSheet := 45.0;
  Result.CameraYuanPerSheet := 0.0035;
end;

function HnMoneyOf(const M: THnModel): THnMoney;
begin
  FillChar(Result, SizeOf(Result), 0);
  if (M.SheetM2 <= 0) or (M.SampleEvery <= 0) then
      Exit;
  Result.SheetsPerYear := M.M2PerYear / M.SheetM2;
  Result.SheetsChecked := Result.SheetsPerYear / M.SampleEvery;
  Result.LaborSaved := Result.SheetsChecked * (M.SecondsPerSheet / 3600.0)
    * M.YuanPerHour;
  Result.MissedLossBefore := Result.SheetsPerYear * M.OutOfToleranceShare
    * M.MissShare * M.CostPerMissedSheet;
  { the camera looks at every sheet, so only the tolerance itself escapes }
  Result.MissedLossAfter := Result.SheetsPerYear * M.OutOfToleranceShare * 0.03
    * M.CostPerMissedSheet;
  Result.CameraCost := Result.SheetsPerYear * M.CameraYuanPerSheet;
  Result.GainPerYear := Result.LaborSaved + Result.MissedLossBefore
    - Result.MissedLossAfter - Result.CameraCost;
  if M.M2PerYear > 0 then
      Result.GainPerM2 := Result.GainPerYear / M.M2PerYear;
end;

function HnGainAt(const M: THnModel; const OutOfToleranceShare: Double): Double;
var
  T: THnModel;
  R: THnMoney;
begin
  T := M;
  T.OutOfToleranceShare := OutOfToleranceShare;
  R := HnMoneyOf(T);
  Result := R.GainPerYear;
end;

end.
