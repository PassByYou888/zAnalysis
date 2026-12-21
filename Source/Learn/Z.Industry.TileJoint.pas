unit Z.Industry.TileJoint;

{
  Z.Industry.TileJoint - the joint ratio of a tiled wall, measured from a
  photograph taken at an angle.

  The problem: a tiled wall is accepted or rejected on the width of the joints
  between the tiles.  A joint that is too narrow starves the grout and the tile
  debonds in a season; a joint that is too wide looks like a bad job and is
  rejected by the supervisor.  On a site nobody measures every joint: the
  surveyor puts a ruler on three places per hundred square metres and calls it
  consistent.

  Why this unit measures a ratio and not a width:
    * the photograph is taken from a standing height, so the far rows of tiles
      are smaller than the near rows.  A width in pixels therefore means
      nothing on its own - the same joint measures twelve pixels at the bottom
      and six at the top of the same picture;
    * the joint and the tile shrink by the same factor at the same place, so
      their ratio does not.  joint share = dark pixels / row length is
      perspective free, and that is the number the acceptance rule is about;
    * the perspective itself is still reported: the tile width is fitted
      against the row position, which gives the shrink rate of the shot.  If
      the fit is flat, the camera was square on; if it is steep, the shot was
      taken from close up.  Either way the ratio stands.

  Method:
    1. grey plane; tiles are bright, joints and the shadowed tile edges are
       dark, so one Otsu level separates them;
    2. a one pixel opening drops the specks of grout haze;
    3. per sampled row: the share of dark pixels in that row.  Per sampled
       column, the same, so the two joint families are both measured;
    4. tiles: connected components of the bright side.  Components that touch
       the frame border are half tiles and are excluded from the size fit but
       counted, because a site photo always cuts some tiles;
    5. per tile: bounding box.  Width against the row of the tile centroid is
       a straight line under perspective, so a least squares fit gives the
       shrink rate in pixels per hundred rows.

  What the unit refuses to pretend:
    * the dark band is the joint plus the shadow that the tile edge casts into
      it.  On a real wall the shadow is one or two pixels of the band, so the
      share is an upper bound of the true joint share.  It is reported as a
      band share, not as a joint width in millimetres;
    * the acceptance band is an input.  Which joint width is acceptable
      depends on the tile size and the grout, and both are the caller's;
    * a photograph of a wall is a sample of a wall.  The unit says nothing
      about the area outside the frame.
}

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.ConnectedComponents;

type
  TTjTile = record
    Cx, Cy: Double;
    Area: Integer;
    Left, Top, Right, Bottom: Integer;
    { touches the frame border: a cut tile }
    OnEdge: Boolean;
  end;

  TTjTileArray = array of TTjTile;

  TTjResult = record
    Valid: Boolean;
    Width, Height: Integer;
    Level: Integer;
    DarkShare: Double;
    { dark pixels per row length, median over the sampled rows, as a fraction }
    RowShareMedian: Double;
    RowShareMin: Double;
    RowShareMax: Double;
    RowShareCv: Double;
    { the same for columns: the second joint family }
    ColShareMedian: Double;
    { band shares of the three horizontal thirds, to show the perspective is
      cancelled }
    TopShare, MidShare, BottomShare: Double;
    TileRawCount, TileCount, EdgeTiles: Integer;
    MedianTileW: Double;
    MedianTileH: Double;
    { fitted tile width against row: pixels per hundred rows }
    WidthSlopePer100: Double;
    { (fit at the bottom) / (fit at the top): perspective gain }
    PerspGain: Double;
    { sampled rows whose band share is outside the acceptance band }
    OutOfBandRows: Integer;
    RowsSampled: Integer;
  end;

  { The declared inputs. }
  TTjModel = record
    ShareLow: Double;    { acceptance band for the band share, as a fraction }
    ShareHigh: Double;
    MinTileArea: Integer;
    RowStep: Integer;
  end;

function TjDefaultModel: TTjModel;

function TjPlaneOf(const Src: TMRaster): TRasterPlane8;
function TjOtsuLevel(const Plane: TRasterPlane8): Integer;
function TjDarkMask(const Plane: TRasterPlane8; const Level: Integer): TRasterPlane8;
function TjOpen(const Plane: TRasterPlane8; const Radius: Integer): TRasterPlane8;

function TjRowShare(const Mask: TRasterPlane8; const Row: Integer): Double;

{ Sampled row shares, one value per RowStep rows. }
function TjRowProfile(const Mask: TRasterPlane8; const Step: Integer): TArray<Double>;
function TjColProfile(const Mask: TRasterPlane8; const Step: Integer): TArray<Double>;

function TjAnalyze(const Plane: TRasterPlane8; out Tiles: TTjTileArray;
  const M: TTjModel): TTjResult;

{ ---- display ------------------------------------------------------------ }
function TjGreyRaster(const Plane: TRasterPlane8): TMRaster;
function TjMaskRaster(const Plane: TRasterPlane8): TMRaster;
{ Source with the dark band tinted. }
function TjOverlayRaster(const Src: TMRaster; const Mask: TRasterPlane8): TMRaster;
{ Source with the bounding box of every kept tile drawn. }
function TjTileRaster(const Src: TMRaster; const Tiles: TTjTileArray): TMRaster;

{ ---- acceptance economics ------------------------------------------------ }

type
  TTjCaseModel = record
    M2PerYear: Double;
    InspectShare: Double;
    MinutesPer100M2: Double;
    YuanPerHour: Double;
    DefectShare: Double;
    ManualCatchShare: Double;
    CameraCatchShare: Double;
    ReworkYuanPerM2: Double;
    CameraYuanPerM2: Double;
  end;

  TTjMoney = record
    InspectArea: Double;
    LaborSaved: Double;
    ReworkBefore: Double;
    ReworkAfter: Double;
    CameraCost: Double;
    GainPerYear: Double;
    GainPerM2: Double;
  end;

function TjDefaultCase: TTjCaseModel;
function TjMoneyOf(const M: TTjCaseModel): TTjMoney;
function TjGainAt(const M: TTjCaseModel; const DefectShare: Double): Double;

implementation

function TjDefaultModel: TTjModel;
begin
  Result.ShareLow := 0.03;
  Result.ShareHigh := 0.09;
  Result.MinTileArea := 1500;
  Result.RowStep := 8;
end;

function TjPlaneOf(const Src: TMRaster): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  Result.BuildFromRaster(Src, gmAverage);
end;

function TjOtsuLevel(const Plane: TRasterPlane8): Integer;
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

function TjDarkMask(const Plane: TRasterPlane8; const Level: Integer): TRasterPlane8;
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
    if Bits[I] < Byte(Level) then
        Dst[I] := 1;
end;

{ Erode and dilate with a 3x3 cross (four neighbours), borders cleared. }
function TjErode1(const Plane: TRasterPlane8): TRasterPlane8;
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

function TjDilate1(const Plane: TRasterPlane8): TRasterPlane8;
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

function TjOpen(const Plane: TRasterPlane8; const Radius: Integer): TRasterPlane8;
var
  Ero, Mid: TRasterPlane8;
  R: Integer;
begin
  Ero := TjErode1(Plane);
  R := Radius - 1;
  while R > 0 do
    begin
      Mid := TjErode1(Ero);
      DisposeObject(Ero);
      Ero := Mid;
      Dec(R);
    end;
  try
    Result := TjDilate1(Ero);
    R := Radius - 1;
    while R > 0 do
      begin
        Mid := TjDilate1(Result);
        DisposeObject(Result);
        Result := Mid;
        Dec(R);
      end;
  finally
    DisposeObject(Ero);
  end;
end;

function TjRowShare(const Mask: TRasterPlane8; const Row: Integer): Double;
var
  X, W, C: Integer;
begin
  Result := 0;
  if (Mask = nil) or Mask.IsEmpty then
      Exit;
  W := Mask.Width;
  if (Row < 0) or (Row >= Mask.Height) or (W <= 0) then
      Exit;
  C := 0;
  for X := 0 to W - 1 do
    if Mask.Pixel[X, Row] <> 0 then
        Inc(C);
  Result := C / W;
end;

function TjRowProfile(const Mask: TRasterPlane8; const Step: Integer): TArray<Double>;
var
  Y, N, K: Integer;
begin
  K := Max(1, Step);
  SetLength(Result, (Mask.Height div K) + 1);
  N := 0;
  for Y := 0 to Mask.Height - 1 do
    if (Y mod K) = 0 then
      begin
        Result[N] := TjRowShare(Mask, Y);
        Inc(N);
      end;
  SetLength(Result, N);
end;

function TjColProfile(const Mask: TRasterPlane8; const Step: Integer): TArray<Double>;
var
  X, Y, N, K, C, H: Integer;
begin
  K := Max(1, Step);
  H := Mask.Height;
  SetLength(Result, (Mask.Width div K) + 1);
  N := 0;
  for X := 0 to Mask.Width - 1 do
    if (X mod K) = 0 then
      begin
        C := 0;
        for Y := 0 to H - 1 do
          if Mask.Pixel[X, Y] <> 0 then
              Inc(C);
        Result[N] := C / Max(1, H);
        Inc(N);
      end;
  SetLength(Result, N);
end;

function TjMedianOf(const Values: array of Double): Double;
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

function TjAnalyze(const Plane: TRasterPlane8; out Tiles: TTjTileArray;
  const M: TTjModel): TTjResult;
var
  W, H, I, K, C, N, Dark: Integer;
  Mask, Bright: TRasterPlane8;
  CC: TCVTOOLConnectedComponents;
  Stat: TCVTOOLComponentStat;
  RowProf, ColProf: TArray<Double>;
  Sum, SumSq, Mean, Sd: Double;
  Widths, Heights, Rows: array of Double;
  Sx, Sy, Sxx, Sxy: Double;
  Slope, Intercept, WTop, WBottom, Pt: Double;
  ProfLen: Integer;
begin
  FillChar(Result, SizeOf(Result), 0);
  SetLength(Tiles, 0);
  Result.Valid := False;
  if (Plane = nil) or Plane.IsEmpty then
      Exit;
  W := Plane.Width;
  H := Plane.Height;
  Result.Width := W;
  Result.Height := H;
  Result.Level := TjOtsuLevel(Plane);

  Mask := TjDarkMask(Plane, Result.Level);
  try
    Bright := TjOpen(Mask, 1);
    DisposeObject(Mask);
    Mask := Bright;

    Dark := 0;
    for I := 0 to W * H - 1 do
      if Mask.Bits[I] <> 0 then
          Inc(Dark);
    Result.DarkShare := Dark / (W * H);

    RowProf := TjRowProfile(Mask, M.RowStep);
    ColProf := TjColProfile(Mask, M.RowStep);
    Result.RowsSampled := Length(RowProf);
    if Length(RowProf) > 0 then
      begin
        Result.RowShareMin := RowProf[0];
        Result.RowShareMax := RowProf[0];
        Sum := 0;
        SumSq := 0;
        for I := 0 to High(RowProf) do
          begin
            if RowProf[I] < Result.RowShareMin then
                Result.RowShareMin := RowProf[I];
            if RowProf[I] > Result.RowShareMax then
                Result.RowShareMax := RowProf[I];
            Sum := Sum + RowProf[I];
            SumSq := SumSq + RowProf[I] * RowProf[I];
            if (RowProf[I] < M.ShareLow) or (RowProf[I] > M.ShareHigh) then
                Inc(Result.OutOfBandRows);
          end;
        Mean := Sum / Length(RowProf);
        Sd := Sqrt(Max(0.0, SumSq / Length(RowProf) - Mean * Mean));
        if Mean > 0 then
            Result.RowShareCv := Sd / Mean * 100;
        Result.RowShareMedian := TjMedianOf(RowProf);
      end;
    Result.ColShareMedian := TjMedianOf(ColProf);

    { the three horizontal thirds: does the ratio survive the perspective }
    ProfLen := Length(RowProf);
    if ProfLen >= 9 then
      begin
        K := ProfLen div 3;
        C := 0;
        Result.TopShare := 0;
        for I := 0 to K - 1 do
          begin
            Result.TopShare := Result.TopShare + RowProf[I];
            Inc(C);
          end;
        Result.TopShare := Result.TopShare / Max(1, C);
        C := 0;
        Result.MidShare := 0;
        for I := K to 2 * K - 1 do
          begin
            Result.MidShare := Result.MidShare + RowProf[I];
            Inc(C);
          end;
        Result.MidShare := Result.MidShare / Max(1, C);
        C := 0;
        Result.BottomShare := 0;
        for I := 2 * K to High(RowProf) do
          begin
            Result.BottomShare := Result.BottomShare + RowProf[I];
            Inc(C);
          end;
        Result.BottomShare := Result.BottomShare / Max(1, C);
      end;

    { tiles: the bright side }
    Bright := TRasterPlane8.Create;
    Bright.SetSize(W, H, 0);
    for I := 0 to W * H - 1 do
      if Mask.Bits[I] = 0 then
          Bright.Bits[I] := 1;
    try
      CC := ConnectedComponentsPlane(Bright, True);
      try
        Result.TileRawCount := CC.Count;
        for I := 1 to CC.Count do
          begin
            Stat := CC.Stat(I);
            if Stat.Area < M.MinTileArea then
                Continue;
            N := Length(Tiles);
            SetLength(Tiles, N + 1);
            Tiles[N].Cx := Stat.CentroidX;
            Tiles[N].Cy := Stat.CentroidY;
            Tiles[N].Area := Stat.Area;
            Tiles[N].Left := Stat.Left;
            Tiles[N].Top := Stat.Top;
            Tiles[N].Right := Stat.Left + Stat.Width - 1;
            Tiles[N].Bottom := Stat.Top + Stat.Height - 1;
            Tiles[N].OnEdge := (Stat.Left <= 1) or (Stat.Top <= 1)
              or (Stat.Left + Stat.Width >= W - 1)
              or (Stat.Top + Stat.Height >= H - 1);
            if Tiles[N].OnEdge then
                Inc(Result.EdgeTiles);
          end;
      finally
        DisposeObject(CC);
      end;
    finally
      DisposeObject(Bright);
    end;
    Result.TileCount := Length(Tiles);

    SetLength(Widths, 0);
    SetLength(Heights, 0);
    SetLength(Rows, 0);
    for I := 0 to Result.TileCount - 1 do
      if not Tiles[I].OnEdge then
        begin
          K := Length(Widths);
          SetLength(Widths, K + 1);
          SetLength(Heights, K + 1);
          SetLength(Rows, K + 1);
          Widths[K] := Tiles[I].Right - Tiles[I].Left + 1;
          Heights[K] := Tiles[I].Bottom - Tiles[I].Top + 1;
          Rows[K] := Tiles[I].Cy;
        end;

    Result.MedianTileW := TjMedianOf(Widths);
    Result.MedianTileH := TjMedianOf(Heights);

    { width = a + b * row, least squares over the inner tiles }
    if Length(Widths) >= 3 then
      begin
        Sx := 0;
        Sy := 0;
        Sxx := 0;
        Sxy := 0;
        for I := 0 to High(Widths) do
          begin
            Sx := Sx + Rows[I];
            Sy := Sy + Widths[I];
            Sxx := Sxx + Rows[I] * Rows[I];
            Sxy := Sxy + Rows[I] * Widths[I];
          end;
        N := Length(Widths);
        Pt := N * Sxx - Sx * Sx;
        if Abs(Pt) > 1 then
          begin
            Slope := (N * Sxy - Sx * Sy) / Pt;
            Intercept := (Sy - Slope * Sx) / N;
            Result.WidthSlopePer100 := Slope * 100;
            WTop := Intercept;
            WBottom := Intercept + Slope * (H - 1);
            if (WTop > 1) and (WBottom > 1) then
                Result.PerspGain := WBottom / WTop
            else
                Result.PerspGain := 0;
          end;
      end;

    Result.Valid := (Result.DarkShare >= 0.03) and (Result.TileCount >= 4)
      and (Result.RowShareMedian > 0);
  finally
    DisposeObject(Mask);
  end;
end;

{ ---- display ------------------------------------------------------------ }

function TjGreyRaster(const Plane: TRasterPlane8): TMRaster;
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

function TjMaskRaster(const Plane: TRasterPlane8): TMRaster;
var
  X, Y: Integer;
begin
  Result := NewRaster;
  Result.SetSize(Plane.Width, Plane.Height);
  for Y := 0 to Plane.Height - 1 do
    for X := 0 to Plane.Width - 1 do
      if Plane.Pixel[X, Y] <> 0 then
          Result.Pixel[X, Y] := RColor(42, 42, 42)
      else
          Result.Pixel[X, Y] := RColor(248, 246, 240);
end;

function TjOverlayRaster(const Src: TMRaster; const Mask: TRasterPlane8): TMRaster;
var
  X, Y, V: Integer;
begin
  Result := NewRaster;
  Result.SetSize(Src.Width, Src.Height);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      if Mask.Pixel[X, Y] <> 0 then
        begin
          V := Src.PixelRed[X, Y] * 2 div 5 + 40;
          if V > 255 then
              V := 255;
          Result.Pixel[X, Y] := RColor(Byte(V),
            Byte(Min(255, 110 + Src.PixelGreen[X, Y] div 3)),
            Byte(Min(255, 210 + Src.PixelBlue[X, Y] div 5)));
        end
      else
          Result.Pixel[X, Y] := RColor(Src.PixelRed[X, Y], Src.PixelGreen[X, Y],
            Src.PixelBlue[X, Y]);
end;

function TjTileRaster(const Src: TMRaster; const Tiles: TTjTileArray): TMRaster;
var
  I, X, Y, W, H, L, T, R, B: Integer;
  Col: TRColor;
begin
  Result := NewRaster;
  Result.SetSize(Src.Width, Src.Height);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        Result.Pixel[X, Y] := RColor(Src.PixelRed[X, Y], Src.PixelGreen[X, Y],
          Src.PixelBlue[X, Y]);
  W := Src.Width;
  H := Src.Height;
  for I := 0 to Length(Tiles) - 1 do
    begin
      L := Max(0, Tiles[I].Left);
      T := Max(0, Tiles[I].Top);
      R := Min(W - 1, Tiles[I].Right);
      B := Min(H - 1, Tiles[I].Bottom);
      if Tiles[I].OnEdge then
          Col := RColor(150, 150, 150)
      else
          Col := RColor(20, 120, 255);
      { two pixels thick: a one pixel box disappears when the page shows the
        picture at a third of its size }
      for X := L to R do
        begin
          Result.Pixel[X, T] := Col;
          Result.Pixel[X, Min(H - 1, T + 1)] := Col;
          Result.Pixel[X, B] := Col;
          Result.Pixel[X, Max(0, B - 1)] := Col;
        end;
      for Y := T to B do
        begin
          Result.Pixel[L, Y] := Col;
          Result.Pixel[Min(W - 1, L + 1), Y] := Col;
          Result.Pixel[R, Y] := Col;
          Result.Pixel[Max(0, R - 1), Y] := Col;
        end;
    end;
end;

{ ---- money -------------------------------------------------------------- }

function TjDefaultCase: TTjCaseModel;
begin
  Result.M2PerYear := 3000000.0;
  Result.InspectShare := 0.05;
  Result.MinutesPer100M2 := 40.0;
  Result.YuanPerHour := 45.0;
  Result.DefectShare := 0.012;
  Result.ManualCatchShare := 0.30;
  Result.CameraCatchShare := 0.95;
  Result.ReworkYuanPerM2 := 45.0;
  Result.CameraYuanPerM2 := 0.02;
end;

function TjMoneyOf(const M: TTjCaseModel): TTjMoney;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.InspectArea := M.M2PerYear * M.InspectShare;
  Result.LaborSaved := Result.InspectArea / 100.0 * M.MinutesPer100M2 / 60.0
    * M.YuanPerHour;
  Result.ReworkBefore := M.M2PerYear * M.DefectShare
    * (1.0 - M.ManualCatchShare) * M.ReworkYuanPerM2;
  Result.ReworkAfter := M.M2PerYear * M.DefectShare
    * (1.0 - M.CameraCatchShare) * M.ReworkYuanPerM2;
  Result.CameraCost := M.M2PerYear * M.CameraYuanPerM2;
  Result.GainPerYear := Result.LaborSaved + Result.ReworkBefore
    - Result.ReworkAfter - Result.CameraCost;
  if M.M2PerYear > 0 then
      Result.GainPerM2 := Result.GainPerYear / M.M2PerYear;
end;

function TjGainAt(const M: TTjCaseModel; const DefectShare: Double): Double;
var
  T: TTjCaseModel;
  R: TTjMoney;
begin
  T := M;
  T.DefectShare := DefectShare;
  R := TjMoneyOf(T);
  Result := R.GainPerYear;
end;

end.
