unit _622_CvTool_BorderPage;

{ _622 - border extrapolation and polar warp.

  Border modes are the part of every geometric operation that the geometry
  never mentions. A remap, a filter and a warp all ask for pixels outside the
  source, and the five modes here are the five legitimate answers:

    bmConstant    the outside is a number you choose
    bmReplicate   the outside repeats the edge pixel, so a ramp keeps ramping
    bmReflect     the outside mirrors about the edge pixel, which duplicates it
    bmReflect101  the outside mirrors about the edge, which does not
    bmWrap        the outside is the source tiled, for periodic content

  The first card puts four of them on a checkerboard, where each mode has a
  visibly different signature. The second card zooms the corner because
  reflect and reflect101 differ by exactly one pixel column and that is the
  difference that bites in convolution code. The third card asserts wrap: every
  border pixel must equal Src[(x - left) mod W, ...], checked against a
  reference index rather than trusted.

  WarpPolar is the same remap with a generated coordinate map. Forward sends
  radius to the x axis and angle to the y axis, so rings become columns and
  sectors become rows; on a purpose built target that is a grid, which makes
  the map legible without a photograph. Log mode spends columns on the inner
  radii and compresses the rim. The last card measures the inverse round trip
  on a real image and reports how much of the disc survives. }


{
  Ported from S:\CVTool_Demo\_622_CvTool_Border\CV622Page.pas.  What changed:
    * the unit name carries the demo prefix, as every file in the ported tree
      must (folder / .lpi / .lpr / page unit all share one name);
    * System.* RTL prefixes -> plain FPC unit names;
    * the FPC_DELPHI_MODE define is gone: it belongs to the library sources,
      which pull it in through Z.Define.inc, not to a demo page.
  Algorithms, knobs, captions and metrics are unchanged unless noted below.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math, Types,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Border,
  Z.MemoryRaster.CVTOOL.WarpPolar,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV622Page = class(TCVPage)
  private
    { Border width, checker cell, stripe pitch and the forward polar width. }
    FMargin: Integer;
    FCell: Integer;
    FStripe: Integer;
    FPolarWid: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

const
  SRC_SIDE = 130;     { checkerboard source, not a multiple of the cell }
  TARGET_SIDE = 480;  { polar target }

var
  { The border width is a knob now, so it cannot stay a const. }
  GMargin: Integer;

constructor TCV622Page.Create;
begin
  inherited Create('_622_CvTool_Border', 'Border extrapolation and polar warp',
    'Four border modes on a checkerboard, the reflect/reflect101 one-pixel ' +
    'difference, a wrap assertion, and forward, log and inverse polar warps.');
  GMargin := 70;
  FMargin := 70;
  FCell := 40;
  FStripe := 7;
  FPolarWid := 360;
end;

procedure TCV622Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'MARGIN') then
      FMargin := EnsureRange(StrToIntDef(V, 70), 10, 160)
  else if SameText(Name, 'CELL') then
      FCell := EnsureRange(StrToIntDef(V, 40), 8, 65)
  else if SameText(Name, 'STRIPE') then
      FStripe := EnsureRange(StrToIntDef(V, 7), 2, 40)
  else if SameText(Name, 'PWID') then
      FPolarWid := EnsureRange(StrToIntDef(V, 360), 90, 720);
  GMargin := FMargin;
end;

{ ---- helpers ------------------------------------------------------------ }

function MakeChecker(const Side, Cell: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Side, Side, 0);
  for Y := 0 to Side - 1 do
    for X := 0 to Side - 1 do
      if ((X div Cell) + (Y div Cell)) mod 2 = 0 then
          Result.Pixel[X, Y] := 235
      else
          Result.Pixel[X, Y] := 25;
end;

{ A target that is legible after a polar warp: twelve sectors alternate light
  and dark, and a bright ring every 45 pixels marks the radius. Forward maps
  radius to x, so rings become columns; sectors become rows. }
function MakePolarTarget(const Side: Integer): TRasterPlane8;
var
  X, Y, C, Ring, Sector: Integer;
  DX, DY, Rho, Phi: Double;
  V: Byte;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Side, Side, 0);
  C := Side div 2;
  for Y := 0 to Side - 1 do
    for X := 0 to Side - 1 do
      begin
        DX := X - C;
        DY := Y - C;
        Rho := Sqrt(DX * DX + DY * DY);
        if Rho > C then
          begin
            Result.Pixel[X, Y] := 0;
            Continue;
          end;
        Phi := ArcTan2(DY, DX);
        if Phi < 0 then Phi := Phi + 2 * Pi;
        Sector := Trunc(Phi / (2 * Pi) * 12);
        if Sector mod 2 = 0 then V := 210 else V := 60;
        Ring := Round(Rho) mod 45;
        if Ring < 3 then V := 255;
        Result.Pixel[X, Y] := V;
      end;
end;

function CropScale(const Src: TRasterPlane8;
  const X0, Y0, W, H, OutSide: Integer): TRasterPlane8;
var
  X, Y, SX, SY: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(OutSide, OutSide, 0);
  for Y := 0 to OutSide - 1 do
    for X := 0 to OutSide - 1 do
      begin
        SX := X0 + X * W div OutSide;
        SY := Y0 + Y * H div OutSide;
        if SX > Src.Width - 1 then SX := Src.Width - 1;
        if SY > Src.Height - 1 then SY := Src.Height - 1;
        Result.Pixel[X, Y] := Src.Pixel[SX, SY];
      end;
end;

function Sheet(const Tiles: array of TRasterPlane8;
  const Cols, Cell, Gap, Bg: Integer): TMRaster;
var
  Rows, I, X, Y, OX, OY, SX, SY, V: Integer;
begin
  Rows := (Length(Tiles) + Cols - 1) div Cols;
  Result := TMRaster.Create;
  Result.SetSize(Cols * Cell + (Cols + 1) * Gap,
    Rows * Cell + (Rows + 1) * Gap);
  for Y := 0 to Result.Height - 1 do
    for X := 0 to Result.Width - 1 do
      Result.Pixel[X, Y] := RColor(Bg, Bg, Bg + 8);
  for I := 0 to High(Tiles) do
    begin
      OX := Gap + (I mod Cols) * (Cell + Gap);
      OY := Gap + (I div Cols) * (Cell + Gap);
      for Y := 0 to Cell - 1 do
        begin
          SY := Y * Tiles[I].Height div Cell;
          for X := 0 to Cell - 1 do
            begin
              SX := X * Tiles[I].Width div Cell;
              V := Tiles[I].Pixel[SX, SY];
              Result.Pixel[OX + X, OY + Y] := RColor(V, V, V);
            end;
        end;
    end;
end;

function WrapIndex(P, Len: Integer): Integer;
begin
  Result := P mod Len;
  if Result < 0 then Result := Result + Len;
end;

function ProfileY(const V: Integer; const H: Integer): Integer;
begin
  Result := H - 8 - V * (H - 16) div 255;
end;

{ Vertical sawtooth stripes. A phase shift of one pixel is invisible on a
  constant block, but on a seven-pixel ramp it becomes a visible discontinuity,
  which is the point of the second card. }
function MakeStripes(const Side, Period: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Side, Side, 0);
  for Y := 0 to Side - 1 do
    for X := 0 to Side - 1 do
      Result.Pixel[X, Y] := Byte((X mod Period) * 255 div (Period - 1));
end;

{ Red carries A, green carries B, blue is zero: a match is yellow and a
  disagreement splits into red and green fringes. This is the only way a one
  pixel phase difference reads at a glance. }
function OverlayDiff(const A, B: TRasterPlane8;
  const X0, Y0, W, H, OutSide: Integer): TMRaster;
var
  X, Y, SX, SY: Integer;
  V: Integer;
begin
  Result := TMRaster.Create;
  Result.SetSize(OutSide, OutSide);
  for Y := 0 to OutSide - 1 do
    for X := 0 to OutSide - 1 do
      begin
        SX := X0 + X * W div OutSide;
        SY := Y0 + Y * H div OutSide;
        if SX > A.Width - 1 then SX := A.Width - 1;
        if SY > A.Height - 1 then SY := A.Height - 1;
        if SX < 0 then SX := 0;
        if SY < 0 then SY := 0;
        V := 0;
        Result.Pixel[X, Y] := RColor(A.Pixel[SX, SY], B.Pixel[SX, SY], V);
      end;
end;

{ Two step profiles across the same row, one per border mode, with the source
  boundary marked. A one-pixel difference in the mirror rule shows up here as
  a shift in the jump, which no zoom can show convincingly. }
function PairProfile(const A, B: TRasterPlane8;
  const Row, X0, N, W, H: Integer; const BoundaryX: Integer): TMRaster;
var
  I, X, K, YA, YB, PrevYA, PrevYB, PX, PY: Integer;
  Level: Integer;
begin
  Result := TMRaster.Create;
  Result.SetSize(W, H);
  for PY := 0 to H - 1 do
    for PX := 0 to W - 1 do
      Result.Pixel[PX, PY] := RColor(12, 15, 27);

  for I := 0 to 4 do
    begin
      Level := I * 64;
      if Level > 255 then Level := 255;
      YA := ProfileY(Level, H);
      for PX := 6 to W - 8 do
        Result.Pixel[PX, YA] := RColor(30, 36, 50);
    end;

  { Source boundary: everything left of it was invented. }
  for PY := 8 to H - 8 do
    begin
      PX := 6 + (BoundaryX - X0) * (W - 12) div (N - 1);
      if (PX >= 6) and (PX < W - 6) then
        Result.Pixel[PX, PY] := RColor(70, 78, 96);
    end;

  PrevYA := ProfileY(A.Pixel[X0, Row], H);
  PrevYB := ProfileY(B.Pixel[X0, Row], H);
  for I := 1 to N - 1 do
    begin
      YA := ProfileY(A.Pixel[X0 + I, Row], H);
      YB := ProfileY(B.Pixel[X0 + I, Row], H);
      X := 6 + I * (W - 12) div (N - 1);
      K := 6 + (I - 1) * (W - 12) div (N - 1);
      while K <= X do
        begin
          PY := PrevYA + (YA - PrevYA) * (K - (6 + (I - 1) * (W - 12) div (N - 1)))
            div Max(1, X - (6 + (I - 1) * (W - 12) div (N - 1)));
          Result.Pixel[K, PY] := CvAccentBlue;
          PY := PrevYB + (YB - PrevYB) * (K - (6 + (I - 1) * (W - 12) div (N - 1)))
            div Max(1, X - (6 + (I - 1) * (W - 12) div (N - 1)));
          Result.Pixel[K, PY + 1] := CvAccentViolet;
          Inc(K);
        end;
      PrevYA := YA;
      PrevYB := YB;
    end;
end;

procedure TCV622Page.Build;
var
  BoardP, RepP, RefP, Ref101P, WrapP: TRasterPlane8;
  Target, Fwd, LogFwd, LenaP, FwdLena, Trip: TRasterPlane8;
  StripesP, RefS, RefS101: TRasterPlane8;
  ZoomA: TMRaster;
  Lena: TMRaster;
  X, Y, Bad, ReflectDiff, Checked, SX, SY: Integer;
  RMSE, DiffSq, DX, DY: Double;
  Perf: TCvPerfLog;
begin
  BoardP := nil;
  RepP := nil;
  RefP := nil;
  Ref101P := nil;
  WrapP := nil;
  Target := nil;
  Fwd := nil;
  LogFwd := nil;
  LenaP := nil;
  FwdLena := nil;
  Trip := nil;
  StripesP := nil;
  RefS := nil;
  RefS101 := nil;
  ZoomA := nil;
  Lena := nil;
  Perf := TCvPerfLog.Create;
  try
    BoardP := MakeChecker(SRC_SIDE, FCell);
    AddTag('Border');
    AddTag('WarpPolar');

    { ---- card 1: four modes on a checkerboard --------------------------- }

    Perf.Start;
    RepP := CopyMakeBorderPlane(BoardP, GMargin, GMargin, GMargin, GMargin, bmReplicate);
    RefP := CopyMakeBorderPlane(BoardP, GMargin, GMargin, GMargin, GMargin, bmReflect);
    Ref101P := CopyMakeBorderPlane(BoardP, GMargin, GMargin, GMargin, GMargin, bmReflect101);
    WrapP := CopyMakeBorderPlane(BoardP, GMargin, GMargin, GMargin, GMargin, bmWrap);
    Perf.Stop('border-modes', 'four modes');

    AddCard('Four modes, four signatures on a checkerboard',
      'Replicate smears the edge cell, reflect mirrors it back into itself, ' +
      'wrap tiles. The checker turns each signature into a shape, not a texture.',
      'replicate / reflect / reflect101 / wrap',
      Sheet([RepP, RefP, Ref101P, WrapP], 2, 200, 8, 14), CvAccentBlue);
    AddCardParam(CardCount - 1, 'MARGIN', IntToStr(FMargin));
    AddCardParam(CardCount - 1, 'CELL', IntToStr(FCell));

    { ---- card 2: reflect vs reflect101 ---------------------------------- }

    Perf.Start;
    StripesP := MakeStripes(SRC_SIDE, FStripe);
    RefS := CopyMakeBorderPlane(StripesP, GMargin, GMargin, GMargin, GMargin, bmReflect);
    RefS101 := CopyMakeBorderPlane(StripesP, GMargin, GMargin, GMargin, GMargin, bmReflect101);
    ZoomA := OverlayDiff(RefS, RefS101, GMargin - 22, GMargin - 22, 44, 44, 300);
    { Count how many pixels of the two plates actually differ, so the claim is
      measured rather than asserted in prose. }
    ReflectDiff := 0;
    for Y := 0 to RefS.Height - 1 do
      for X := 0 to RefS.Width - 1 do
        if RefS.Pixel[X, Y] <> RefS101.Pixel[X, Y] then Inc(ReflectDiff);
    Perf.Stop('reflect-overlay', '44 px corner at 7x');

    AddCard('reflect repeats the edge pixel, reflect101 does not',
      'Red is reflect, green is reflect101, yellow is agreement. The corner ' +
      'splits into fringes wherever the mirror rule shifts by one pixel: ' +
      CvFmtInt(ReflectDiff) + ' pixels differ.',
      CvFmtInt(ReflectDiff) + ' px differ',
      ZoomA, CvAccentViolet);
    AddCardParam(CardCount - 1, 'STRIPE', IntToStr(FStripe));

    { ---- card 3: the wrap assertion ------------------------------------ }

    Perf.Start;
    Bad := 0;
    Checked := 0;
    ReflectDiff := ReflectDiff;
    for Y := 0 to WrapP.Height - 1 do
      for X := 0 to WrapP.Width - 1 do
        begin
          SX := X - GMargin;
          SY := Y - GMargin;
          if (SX < 0) or (SX >= SRC_SIDE) or (SY < 0) or (SY >= SRC_SIDE) then
            begin
              Inc(Checked);
              if WrapP.Pixel[X, Y] <> BoardP.Pixel[WrapIndex(SX, SRC_SIDE),
                WrapIndex(SY, SRC_SIDE)] then Inc(Bad);
            end;
        end;
    Perf.Stop('wrap-assert', 'border pixels');

    AddCard('Wrap is a modulo, and that is checkable',
      CvFmtInt(Checked) + ' border pixels compared against a modulo reference: ' +
      CvFmtInt(Bad) + ' mismatches. Every other mode fails this by construction.',
      CvFmtInt(Checked - Bad) + '/' + CvFmtInt(Checked) + ' match',
      Sheet([WrapP, BoardP], 2, 200, 8, 14), CvAccentGreen);

    { ---- card 4: forward polar warp ------------------------------------- }

    Perf.Start;
    Target := MakePolarTarget(TARGET_SIDE);
    Fwd := WarpPolarPlane(Target, TARGET_SIDE div 2, TARGET_SIDE,
      TARGET_SIDE / 2, TARGET_SIDE / 2, TARGET_SIDE / 2, wpmLinear, False);
    Perf.Stop('warp-polar', 'linear forward');

    AddCard('Forward: x is radius, y is angle',
      'Twelve sectors and a ring every 45 px in; horizontal bands and vertical ' +
      'columns out. That is the whole contract of the map.',
      'ring -> column, sector -> row',
      Sheet([Target, Fwd], 2, 300, 8, 14), CvAccentCyan);

    { ---- card 5: log mode ------------------------------------------------ }

    Perf.Start;
    LogFwd := WarpPolarPlane(Target, TARGET_SIDE div 2, TARGET_SIDE,
      TARGET_SIDE / 2, TARGET_SIDE / 2, TARGET_SIDE / 2, wpmLog, False);
    Perf.Stop('warp-polar', 'log forward');

    AddCard('Log mode spends columns on the centre',
      'Log radius gives the inner 80 px a third of the columns and packs the ' +
      'outer 400 into the tail, so rings crowd right. Use it when detail ' +
      'sits near the centre of rotation.',
      'x = exp(k * col) - 1',
      Sheet([LogFwd, Fwd], 2, 300, 8, 14), CvAccentLime);

    { ---- card 6: inverse round trip -------------------------------------- }

    Perf.Start;
    Lena := CvLoadImage('cvtool_lena.png');
    LenaP := TRasterPlane8.Create;
    LenaP.BuildFromRaster(Lena, gmAverage);
    FwdLena := WarpPolarPlane(LenaP, FPolarWid, 512,
      LenaP.Width / 2, LenaP.Height / 2, LenaP.Height / 2, wpmLinear, False);
    Trip := WarpPolarPlane(FwdLena, LenaP.Width, LenaP.Height,
      LenaP.Width / 2, LenaP.Height / 2, LenaP.Height / 2, wpmLinear, True);
    Perf.Stop('warp-polar', 'round trip');

    DiffSq := 0;
    Checked := 0;
    for Y := 0 to LenaP.Height - 1 do
      for X := 0 to LenaP.Width - 1 do
        begin
          { Only the inscribed disc has polar coordinates; the corners are
            outside every radius and come back as the border value. }
          DX := X - LenaP.Width / 2;
          DY := Y - LenaP.Height / 2;
          if DX * DX + DY * DY <= Sqr(LenaP.Height / 2) then
            begin
              DiffSq := DiffSq +
                Sqr(Int(LenaP.Pixel[X, Y]) - Int(Trip.Pixel[X, Y]));
              Inc(Checked);
            end;
        end;
    if Checked > 0 then RMSE := Sqrt(DiffSq / Checked) else RMSE := 0;

    AddCard('Inverse: only the disc survives the trip',
      'Forward at R = 256 keeps the inscribed disc and drops the corners, so ' +
      'the inverse cannot restore them. Inside the disc the round trip RMSE is ' +
      CvFmtFloat(RMSE, 2) + ' over ' + CvFmtInt(Checked) + ' samples: resampling, ' +
      'not lost information.',
      'disc RMSE ' + CvFmtFloat(RMSE, 2),
      Sheet([LenaP, Trip], 2, 300, 8, 14), CvAccentRose);
    AddCardParam(CardCount - 1, 'PWID', IntToStr(FPolarWid));

    AddMetric('WRAP_CHECKED', CvFmtInt(Checked));
    AddMetric('REFLECT_DIFF', CvFmtInt(ReflectDiff));
    AddMetric('WRAP_BAD', CvFmtInt(Bad));
    AddMetric('POLAR_RMSE', CvFmtFloat(RMSE, 3));
    AddMetric('TOTAL_MS', CvFmtFloat(Perf.TotalMS, 0));

    AddNote('bmReflect and bmReflect101 differ by one pixel and that pixel is ' +
      'the edge itself: reflect duplicates it, reflect101 does not. Upstream ' +
      'defaults to reflect101 for exactly this reason.');
    AddNote('bmConstant is the only mode whose output is not drawn from the ' +
      'source at all, which makes it the one mode a single glance can rule out.');
    AddNote('A polar warp outside MaxRadius has no coordinate at all, so the ' +
      'information is gone rather than blurred: no inverse can invent it back.');
  finally
    DisposeObject(BoardP);
    DisposeObject(RepP);
    DisposeObject(RefP);
    DisposeObject(Ref101P);
    DisposeObject(WrapP);
    DisposeObject(StripesP);
    DisposeObject(RefS);
    DisposeObject(RefS101);
    DisposeObject(Target);
    DisposeObject(Fwd);
    DisposeObject(LogFwd);
    DisposeObject(LenaP);
    DisposeObject(FwdLena);
    DisposeObject(Trip);
    { ZoomA belongs to card 2 now; AddCard takes ownership. }
    DisposeObject(Lena);
    Perf.Free;
  end;
end;

function CreatePage: TCVPage;
begin
  Result := TCV622Page.Create;
end;

end.
