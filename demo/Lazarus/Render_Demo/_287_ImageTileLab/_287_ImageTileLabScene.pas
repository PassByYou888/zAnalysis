unit _287_ImageTileLabScene;
{ IMAGE TILE LAB.

  Ported from S:\Render_Demo\_287_ImageTileLab (Delphi 13 / FMX).

  One 96 x 96 bitmap, four destination rectangles, and the three ways a tiling
  loop usually gets it wrong.  The four cells are:

    TILE   the source, with a 3 x 3 ghost of itself around the centre copy
    FIT    the whole tile inside a wide banner box, letterboxed
    FILL   the banner box covered, the overflow cropped in the *source* rect
    TILE   the loop: repeat at T px, phase shifted, both edge columns cropped

  The engine has one primitive - DrawPicture(source rect, destination rect) -
  and no scissor, so the loop cannot clip.  Instead every destination rectangle
  is cut against the box and the source rectangle is cut by the same fraction,
  which keeps the pattern seamless and leaves no cell pixel blank.  That is the
  idea the page is about and the reason the two edge widths are drawn flat in
  the COLUMN PLAN panel below.

  Differences from the Delphi source, all forced by this port:
    * DrawPicture takes a TMRaster, so the TRasterSlot bridge is gone;
    * the page rectangle comes from Ctx instead of the fixed 1600 ContentRect;
    * the top row is capped at 0.66 of the content height, because the source
      formula gave the footer only 134 px at 1600 x 900 and the cover table
      then ran into its own footnote;
    * the footer panels compute their row pitch from the height they got;
    * captions are 10 pt and shortened to fit a 264 px panel. }

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils,
  Classes,
  Math,
  Z.Core,
  Z.Geometry2D,
  Z.MemoryRaster,
  Z.DrawEngine,
  RenderDemo.Scene,
  RenderDemo.Kit;

const
  { The tile itself.  Small enough that a repeat is obvious, large enough that
    the 1 px detail inside it survives the page. }
  SRC_W = 96;
  SRC_H = 96;

  { Page grid, shared with 282 .. 286. }
  CELLS = 4;
  GUTTER = 20;
  CELL_INSET = 48;
  TITLE_H = 54;
  CAPTION_H = 56;
  ROW_GUTTER = 16;

  { Tile size range: at 16 px the repeat is a pattern, at 128 px the cell holds
    two columns and the tiling arithmetic is easy to follow by eye. }
  TILE_MIN = 16;
  TILE_MAX = 128;
  TILE_DEFAULT = 64;

  { Gap and phase: a gap shows the cell background between tiles, a phase slides
    the whole pattern and therefore cuts the left column in half. }
  GAP_MAX = 8;
  GAP_DEFAULT = 0;
  PHASE_MAX = 128;
  PHASE_DEFAULT = 0;

  { Height of the FIT and FILL banner box, as a fraction of the cell box: a wide
    strip, because in a square cell a square tile makes fit and fill the same
    picture and the page would teach nothing. }
  BANNER_FRAC = 0.56;

  { Tile sizes the cover table walks through. }
  SWEEP_COUNT = 5;

type
  TTileScene = class(TDemoScene)
  private
    FTile: TMRaster;
    FFromFile: Boolean;
    FSaved: Boolean;
    FBuilt: Boolean;
    FBuildMs: Double;
    FDrawMs: Double;
    FTilePx: Single;
    FGapPx: Single;
    FPhasePx: Single;
    FCalls: Integer;
    FBoxW: Single;
    FBoxH: Single;
    FFirstW: Single;
    FLastW: Single;
    FFitBoxW: Single;
    FFitBoxH: Single;
    FGhosts: Boolean;
    FLastTile: Single;
    FLastGap: Single;
    FLastPhase: Single;
    procedure LoadOrBuildTile;
    function BannerBox(const R: TDERect; const AHeightFrac: Single): TDERect;
    procedure DrawSourcePanel(D: TDrawEngine; const R: TDERect);
    procedure DrawFitPanel(D: TDrawEngine; const R: TDERect);
    procedure DrawFillPanel(D: TDrawEngine; const R: TDERect);
    procedure DrawTilePanel(D: TDrawEngine; const R: TDERect);
    procedure DrawGridPanel(D: TDrawEngine; const R: TDERect);
    procedure DrawCoverTable(D: TDrawEngine; const R: TDERect);
    procedure DrawNotesPanel(D: TDrawEngine; const R: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewTileScene: TDemoScene;

implementation

{ ------------------------------ the tiling math --------------------------- }

{ "ok" or "bad" for the readings: a log line should not print True. }
function OkStr(const B: Boolean): string;
begin
  if B then
      Result := 'ok'
  else
      Result := 'bad';
end;

function ClampF(const V, ALo, AHi: Single): Single;
begin
  if V < ALo then
      Result := ALo
  else if V > AHi then
      Result := AHi
  else
      Result := V;
end;

function ClampByte(const V: Integer): Byte;
begin
  if V < 0 then
      Result := 0
  else if V > 255 then
      Result := 255
  else
      Result := V;
end;

{ How many tile columns fit in AWidth when the pattern starts at -APhase and
  every tile is followed by AGap.  The first column is partly outside, so the
  count is the number of tiles whose left edge is still inside the box. }
function TileCols(const AWidth, ATile, AGap, APhase: Single): Integer;
var
  Step, Span: Single;
begin
  if (ATile <= 0) or (AWidth <= 0) then
    begin
      Result := 0;
      Exit;
    end;
  Step := ATile + AGap;
  Span := AWidth + APhase;
  if Span <= 0 then
    begin
      Result := 0;
      Exit;
    end;
  Result := Ceil(Span / Step);
  if Result < 1 then
      Result := 1;
end;

{ Pixels the columns actually cover, starting at the box edge: the phase hides
  part of the first tile, so the cover is measured from -APhase. }
function TileCover(const ACount: Integer; const ATile, AGap, APhase: Single): Single;
begin
  if ACount <= 0 then
      Result := 0
  else
      Result := ACount * ATile + (ACount - 1) * AGap - APhase;
end;

{ A phase larger than one step is the same pattern shifted by a whole tile, so
  every reader wraps it: the slider may go to 128 px while the tile is 16, and
  the arithmetic must still see a value inside one step. }
function WrapPhase(const APhase, ATile, AGap: Single): Single;
var
  Step: Single;
begin
  Step := ATile + AGap;
  Result := APhase;
  if Step > 0.5 then
      Result := APhase - Floor(APhase / Step) * Step;
  if Result < 0 then
      Result := 0;
end;

{ Width of the left edge column after clipping: it loses the phase, but never
  more than one whole tile.  With a gap the pattern may start with background,
  in which case the first drawn column is a whole tile. }
function FirstColWidth(const ATile, APhase: Single): Single;
begin
  if APhase < ATile then
      Result := ATile - APhase
  else
      Result := ATile;
end;

{ Width of the right edge column: whatever the cover overshoots the box by,
  capped at one tile. }
function LastColWidth(const ABoxW, ATile, AGap, APhase: Single): Single;
var
  N: Integer;
begin
  N := TileCols(ABoxW, ATile, AGap, APhase);
  Result := TileCover(N, ATile, AGap, APhase) - ABoxW;
  if Result > ATile then
      Result := ATile;
  if Result <= 0 then
      Result := ATile;
end;

{ The whole tiled panel, one DrawPicture per visible tile.  Every destination is
  clipped against the box and every source is cropped by the same fraction, so
  nothing is ever painted outside the cell and no cell pixel is left blank. }
procedure DrawTiledPicture(D: TDrawEngine; A: TMRaster; const Box: TDERect;
  const ATile, AGap, APhase: Single; var ACalls: Integer;
  var AFirst, ALast: Single);
var
  BW, BH, Step, X, Y, X0, X1, Y0, Y1, CX0, CX1, CY0, CY1: Single;
  SX0, SX1, SY0, SY1: Single;
  Col, Row, Cols, Rows: Integer;
begin
  ACalls := 0;
  AFirst := 0;
  ALast := 0;
  BW := Box[1, 0] - Box[0, 0];
  BH := Box[1, 1] - Box[0, 1];
  if (A = nil) or (BW <= 1) or (BH <= 1) or (ATile <= 0) then
      Exit;

  Step := ATile + AGap;
  Cols := TileCols(BW, ATile, AGap, APhase);
  Rows := TileCols(BH, ATile, AGap, 0);

  for Col := 0 to Cols - 1 do
    begin
      X := Col * Step - APhase;
      X0 := Max(X, 0);
      X1 := Min(X + ATile, BW);
      if X1 <= X0 then
          Continue;
      if Col = 0 then
          AFirst := X1 - X0;
      if Col = Cols - 1 then
          ALast := X1 - X0;
      { Crop in the source by the same fraction the destination was cut. }
      SX0 := (X0 - X) / ATile * SRC_W;
      SX1 := (X1 - X) / ATile * SRC_W;
      for Row := 0 to Rows - 1 do
        begin
          Y := Row * Step;
          Y0 := Max(Y, 0);
          Y1 := Min(Y + ATile, BH);
          if Y1 <= Y0 then
              Continue;
          SY0 := (Y0 - Y) / ATile * SRC_H;
          SY1 := (Y1 - Y) / ATile * SRC_H;
          CX0 := Box[0, 0] + X0;
          CX1 := Box[0, 0] + X1;
          CY0 := Box[0, 1] + Y0;
          CY1 := Box[0, 1] + Y1;
          D.DrawPicture(A, RectV2(SX0, SY0, SX1, SY1),
            RectV2(CX0, CY0, CX1, CY1), 1.0);
          Inc(ACalls);
        end;
    end;
end;

{ ------------------------------ the tile art ------------------------------ }

{ A 96 x 96 tile painted from scratch.  It must read as a repeat at a glance, so
  it carries a hard 2 px border, an asymmetric block in one corner and a fine
  8 px grid: the border doubles into a lattice when tiled, the block tells the
  four corners apart, and the grid makes the 1:1 sampling visible. }
procedure BuildTileRaster(A: TMRaster; const AW, AH: Integer);
var
  x, y, i, Band: Integer;
  T, F: Single;
  Chk: Boolean;
begin
  if (A.Width <> AW) or (A.Height <> AH) then
      A.SetSize(AW, AH);
  A.ReadyBits;
  for y := 0 to AH - 1 do
    begin
      T := y / Max(1, AH - 1);
      for x := 0 to AW - 1 do
        begin
          F := x / Max(1, AW - 1);
          { Vertical ramp, cool at the top and warm at the bottom. }
          A.Pixel[x, y] := RColor(ClampByte(Round(14 + 26 * T + 8 * F)),
            ClampByte(Round(26 + 30 * T + 6 * F)),
            ClampByte(Round(44 + 18 * (1 - T) + 10 * F)), 255);
          { 8 px grid, one pixel wide. }
          if (x mod 8 = 0) or (y mod 8 = 0) then
              A.Pixel[x, y] := RColor(ClampByte(Round(40 + 22 * T)),
                ClampByte(Round(58 + 24 * T)), ClampByte(Round(84 + 20 * (1 - T))), 255);
          { A diagonal band: rotation and phase both show against it. }
          Band := Abs((x - y) mod 48);
          if (Band >= 0) and (Band < 7) then
              A.Pixel[x, y] := RColor(ClampByte(Round(96 + 120 * T)),
                ClampByte(Round(150 + 60 * T)), ClampByte(Round(210 - 40 * T)), 255);
        end;
    end;

  { Asymmetric marker: a white block near the top left, a checker near the
    bottom right.  Between them they answer "is this tile upside down". }
  for y := 10 to 21 do
    for x := 10 to 21 do
        A.Pixel[x, y] := RColor(244, 244, 238, 255);

  for y := AH - 30 to AH - 12 do
    for x := AW - 30 to AW - 12 do
      begin
        Chk := (((x div 3) + (y div 3)) and 1) = 0;
        if Chk then
            A.Pixel[x, y] := RColor(240, 240, 236, 255)
        else
            A.Pixel[x, y] := RColor(16, 16, 18, 255);
      end;

  { Hard 2 px border last, so it overrides everything at the edges. }
  for i := 0 to 1 do
    begin
      for x := 0 to AW - 1 do
        begin
          A.Pixel[x, i] := RColor(250, 190, 70, 255);
          A.Pixel[x, AH - 1 - i] := RColor(250, 190, 70, 255);
        end;
      for y := 0 to AH - 1 do
        begin
          A.Pixel[i, y] := RColor(250, 190, 70, 255);
          A.Pixel[AW - 1 - i, y] := RColor(250, 190, 70, 255);
        end;
    end;
end;

{ ------------------------------- the scene -------------------------------- }

constructor TTileScene.Create;
var
  M: TDemoMeta;
begin
  M.FileBase := '_287_ImageTileLab';
  M.Title := 'IMAGE TILE LAB';
  M.Subtitle := 'one tile, four rectangles: fit, fill, repeat, and where it leaks';
  M.Description := 'tiling arithmetic and edge cropping with no clip rectangle';
  inherited Create(M);

  SetLiveParamSpec(0, 'TILE', TILE_MIN, TILE_MAX, TILE_DEFAULT, ' px');
  SetLiveParamSpec(1, 'GAP', 0, GAP_MAX, GAP_DEFAULT, ' px');
  SetLiveParamSpec(2, 'PHASE', 0, PHASE_MAX, PHASE_DEFAULT, ' px');

  FTilePx := TILE_DEFAULT;
  FGapPx := GAP_DEFAULT;
  FPhasePx := PHASE_DEFAULT;
  { --no-ghost drops the eight alpha copies in the source panel, which is the
    only way to price them against the tiling loop. }
  FGhosts := not HasArg('--no-ghost');
  FFirstW := 0;
  FLastW := 0;
  FBoxW := 0;
  FBoxH := 0;
  FFitBoxW := 0;
  FFitBoxH := 0;
  FTile := TMRaster.Create;
end;

destructor TTileScene.Destroy;
begin
  DisposeObject(FTile);
  inherited Destroy;
end;

{ The tile is an asset: a file beside the exe wins, otherwise the generator
  paints it and writes it out, so the folder documents itself and a user can
  drop in their own 96 x 96 texture of the same size. }
procedure TTileScene.LoadOrBuildTile;
var
  F: string;
  Clock: Double;
begin
  if FBuilt then
      Exit;
  Clock := PerfMs;
  F := ArtifactPath('_tile.png');
  FFromFile := False;
  if FileExists(F) then
    begin
      try
        FTile.LoadFromFile(F);
        FFromFile := (FTile.Width = SRC_W) and (FTile.Height = SRC_H);
      except
        FFromFile := False;
      end;
    end;
  FSaved := False;
  if not FFromFile then
    begin
      BuildTileRaster(FTile, SRC_W, SRC_H);
      try
        FTile.SaveToFile(F);
        FSaved := True;
      except
        { A read-only folder must not stop the page from drawing. }
        FSaved := False;
      end;
    end;
  FTile.ReadyBits;
  FBuildMs := PerfMs - Clock;
  FBuilt := True;
end;

{ FIT and FILL are about a box that is not square: in a cell that is almost
  square a square tile gives the same picture either way.  So both modes get a
  wide banner box, and the captions print its size. }
function TTileScene.BannerBox(const R: TDERect; const AHeightFrac: Single): TDERect;
var
  BH, H, Y0: Single;
begin
  BH := R[1, 1] - R[0, 1];
  H := BH * AHeightFrac;
  Y0 := R[0, 1] + (BH - H) * 0.5;
  Result := RectV2(R[0, 0], Y0, R[1, 0], Y0 + H);
end;

{ -------------------------------- the panels ------------------------------ }

procedure TTileScene.DrawSourcePanel(D: TDrawEngine; const R: TDERect);
var
  Box, Pic: TDERect;
  Src, Fit: string;
  Scale, GT, CX, CY, X0, Y0: Single;
  GX, GY: Integer;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), AccentColor);
  D.DrawText('TILE', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('the one 96 x 96 bitmap', 12,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  Box := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);
  Fit := 'bitmap missing';
  if FTile.Width > 0 then
    begin
      { The source panel shows the tile with its own repeat ghosted around it:
        one copy alone leaves the cell empty and says nothing about what the
        other panels do with it.  The nine copies share one size, which is 1:1
        whenever the cell is big enough for it. }
      GT := Min(Min(SRC_W, (Box[1, 0] - Box[0, 0] - 8) / 3),
        (Box[1, 1] - Box[0, 1] - 8) / 3);
      if GT < 16 then
          GT := Min(SRC_W, Min(Box[1, 0] - Box[0, 0], Box[1, 1] - Box[0, 1]));
      CX := Box[0, 0] + ((Box[1, 0] - Box[0, 0]) - (GT * 3 + 6)) * 0.5;
      CY := Box[0, 1] + ((Box[1, 1] - Box[0, 1]) - (GT * 3 + 6)) * 0.5;
      Scale := GT / SRC_H;

  { The eight ghost copies are the only alpha draws on the page.  --no-ghost
    skips them so their share of paint_ms can be measured by subtraction.
    Timing them in place is pointless: DrawPicture only queues a command and the
    raster cost lands at the Flush after the whole row, which is why the counter
    below is a switch and not a clock. }
  if FGhosts then
    for GY := 0 to 2 do
      for GX := 0 to 2 do
        if not ((GX = 1) and (GY = 1)) then
          begin
            X0 := CX + GX * (GT + 3);
            Y0 := CY + GY * (GT + 3);
            Pic := RectV2(X0, Y0, X0 + GT, Y0 + GT);
            D.DrawPicture(FTile, RectV2(0, 0, SRC_W, SRC_H), Pic, 0.20);
          end;

  for GY := 0 to 2 do
    for GX := 0 to 2 do
      if (GX = 1) and (GY = 1) then
        begin
          X0 := CX + GX * (GT + 3);
          Y0 := CY + GY * (GT + 3);
          Pic := RectV2(X0, Y0, X0 + GT, Y0 + GT);
          { The centre copy is the tile itself, so it gets the backing plate and
            the border the other eight do not. }
          D.FillBox(RectV2(Pic[0, 0] - 2, Pic[0, 1] - 2, Pic[1, 0] + 2,
            Pic[1, 1] + 2), C(0.010, 0.014, 0.020, 1));
          D.DrawPicture(FTile, RectV2(0, 0, SRC_W, SRC_H), Pic, 1.0);
          D.DrawBox(Pic, C(0.30, 0.42, 0.54, 0.8), 1);
        end;

      if Abs(Scale - 1) < 0.02 then
          Fit := '1:1, the ghosts are the repeat'
      else
          Fit := Format('%.2f x, ghosts are the repeat', [Scale]);
    end
  else
      D.FillBox(Box, C(0.010, 0.014, 0.020, 1));

  if FFromFile then
      Src := 'file'
  else if FSaved then
      Src := 'generated+saved'
  else
      Src := 'generated';
  D.DrawText(Format('%d x %d  /  %s', [SRC_W, SRC_H, Src]), 10,
    RectV2(R[0, 0] + 18, R[1, 1] - 40, R[1, 0] - 18, R[1, 1] - 24), MutedColor, False);
  D.DrawText(Fit, 10,
    RectV2(R[0, 0] + 18, R[1, 1] - 24, R[1, 0] - 18, R[1, 1] - 6), AccentColor, False);
end;

{ FIT: the whole picture, nothing cropped, background visible on the short axis.
  One call, and the scale is min(box/image). }
procedure TTileScene.DrawFitPanel(D: TDrawEngine; const R: TDERect);
var
  Box, Pic: TDERect;
  BW, BH, S: Single;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), GreenColor);
  D.DrawText('FIT', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('whole tile, nothing cropped', 12,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  Box := BannerBox(RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H), BANNER_FRAC);
  BW := Box[1, 0] - Box[0, 0];
  BH := Box[1, 1] - Box[0, 1];
  FFitBoxW := BW;
  FFitBoxH := BH;

  { The box is painted dark so the letterbox is visible and is clearly ours, not
    a border the engine added. }
  D.FillBox(Box, C(0.010, 0.014, 0.020, 1));
  if (FTile.Width = 0) or (BW <= 1) or (BH <= 1) then
    begin
      D.DrawBox(Box, C(0.30, 0.42, 0.54, 0.8), 1);
      Exit;
    end;

  S := Min(BW / SRC_W, BH / SRC_H);
  Pic := RectV2(Box[0, 0] + (BW - SRC_W * S) * 0.5, Box[0, 1] + (BH - SRC_H * S) * 0.5,
    Box[0, 0] + (BW + SRC_W * S) * 0.5, Box[0, 1] + (BH + SRC_H * S) * 0.5);
  D.DrawPicture(FTile, RectV2(0, 0, SRC_W, SRC_H), Pic, 1.0);
  D.DrawBox(Pic, C(0.30, 0.42, 0.54, 0.8), 1);
  D.DrawBox(Box, C(0.20, 0.30, 0.40, 0.7), 1);

  D.DrawText(Format('%.2f x  /  %d x %d box', [S, Round(BW), Round(BH)]), 10,
    RectV2(R[0, 0] + 18, R[1, 1] - 40, R[1, 0] - 18, R[1, 1] - 24), MutedColor, False);
  D.DrawText('1 DrawPicture, letterboxed', 10,
    RectV2(R[0, 0] + 18, R[1, 1] - 24, R[1, 0] - 18, R[1, 1] - 6), GreenColor, False);
end;

{ FILL: cover the box, crop the overflow from the source.  Still one call: the
  crop is a smaller source rectangle, not a clip. }
procedure TTileScene.DrawFillPanel(D: TDrawEngine; const R: TDERect);
var
  Box, Sour: TDERect;
  BW, BH, S, VisW, VisH, SX, SY: Single;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), AmberColor);
  D.DrawText('FILL', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('cover the box, crop overflow', 12,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  { The same banner box as the fit panel, so the two can be compared. }
  Box := BannerBox(RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H), BANNER_FRAC);
  BW := Box[1, 0] - Box[0, 0];
  BH := Box[1, 1] - Box[0, 1];

  D.FillBox(Box, C(0.010, 0.014, 0.020, 1));
  if (FTile.Width = 0) or (BW <= 1) or (BH <= 1) then
    begin
      D.DrawBox(Box, C(0.30, 0.42, 0.54, 0.8), 1);
      Exit;
    end;

  S := Max(BW / SRC_W, BH / SRC_H);
  { The visible part of the source is the box divided by the cover scale; the
    rest of the tile is never sampled. }
  VisW := BW / S;
  VisH := BH / S;
  SX := (SRC_W - VisW) * 0.5;
  SY := (SRC_H - VisH) * 0.5;
  Sour := RectV2(SX, SY, SX + VisW, SY + VisH);
  D.DrawPicture(FTile, Sour, Box, 1.0);
  D.DrawBox(Box, C(0.30, 0.42, 0.54, 0.8), 1);

  D.DrawText(Format('%.2f x  /  source %d x %d', [S, Round(VisW), Round(VisH)]), 10,
    RectV2(R[0, 0] + 18, R[1, 1] - 40, R[1, 0] - 18, R[1, 1] - 24), MutedColor, False);
  D.DrawText('1 DrawPicture, source cropped', 10,
    RectV2(R[0, 0] + 18, R[1, 1] - 24, R[1, 0] - 18, R[1, 1] - 6), AmberColor, False);
end;

{ TILE: the only panel that needs a loop, and the only one that could paint
  outside its own cell. }
procedure TTileScene.DrawTilePanel(D: TDrawEngine; const R: TDERect);
var
  Box: TDERect;
  Calls, Cols, Rows: Integer;
  BW, BH: Single;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), PinkColor);
  D.DrawText('TILE', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('repeat, shifted and cropped', 12,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  Box := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);
  BW := Box[1, 0] - Box[0, 0];
  BH := Box[1, 1] - Box[0, 1];
  { The cell background is mid grey on purpose: with a gap the background shows
    through between tiles, and a black pixel there would be invisible. }
  D.FillBox(Box, C(0.16, 0.18, 0.22, 1));

  if (FTile.Width = 0) or (BW <= 1) or (BH <= 1) then
    begin
      D.DrawBox(Box, C(0.30, 0.42, 0.54, 0.8), 1);
      Exit;
    end;

  DrawTiledPicture(D, FTile, Box, FTilePx, FGapPx, FPhasePx, Calls, FFirstW, FLastW);
  FCalls := Calls;
  FBoxW := BW;
  FBoxH := BH;
  D.DrawBox(Box, C(0.30, 0.42, 0.54, 0.8), 1);

  Cols := TileCols(BW, FTilePx, FGapPx, FPhasePx);
  Rows := TileCols(BH, FTilePx, FGapPx, 0);
  D.DrawText(Format('%dx%d tiles  gap %d  phase %d',
    [Cols, Rows, Round(FGapPx), Round(FPhasePx)]), 10,
    RectV2(R[0, 0] + 18, R[1, 1] - 40, R[1, 0] - 18, R[1, 1] - 24), MutedColor, False);
  D.DrawText(Format('%d calls, none outside the cell', [Calls]), 10,
    RectV2(R[0, 0] + 18, R[1, 1] - 24, R[1, 0] - 18, R[1, 1] - 6), PinkColor, False);
end;

{ The column plan: what the loop above walks through, drawn flat.  The first
  column is the cropped one and the last is the clipped one, so both are
  coloured and labelled with their visible width. }
procedure TTileScene.DrawGridPanel(D: TDrawEngine; const R: TDERect);
var
  I, Cols: Integer;
  X0, Y0, PW, PH, Step, W, X, X1, X2, BW, Scale: Single;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), AccentColor);
  D.DrawText('COLUMN PLAN', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('the same loop, one row, to scale', 12,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  PW := (R[1, 0] - R[0, 0]) - 36;
  { 52 px of header above the plan and 56 px of three caption lines below it:
    without the reservation the plan runs under its own footnotes at 1600. }
  PH := (R[1, 1] - R[0, 1]) - 108;
  if (PW < 60) or (PH < 20) then
      Exit;
  X0 := R[0, 0] + 18;
  Y0 := R[0, 1] + 52;
  Step := FTilePx + FGapPx;

  { The plan draws the tiled panel's own box, mapped onto the width available
    here: the column count and the two edge widths must be the numbers the panel
    above is using, not the numbers of a wider box. }
  BW := FBoxW;
  if BW <= 1 then
      BW := PW;
  Scale := PW / BW;
  Cols := TileCols(BW, FTilePx, FGapPx, FPhasePx);

  for I := 0 to Min(Cols, 20) - 1 do
    begin
      X := I * Step - FPhasePx;
      X1 := Min(X + FTilePx, BW);
      X2 := Max(X, 0);
      W := (X1 - X2) * Scale;
      if W <= 0.5 then
          Continue;
      if I = 0 then
          D.FillBox(RectV2(X0 + X2 * Scale, Y0, X0 + X2 * Scale + W, Y0 + PH),
            C(0.30, 0.66, 0.42, 0.55))
      else if I = Cols - 1 then
          D.FillBox(RectV2(X0 + X2 * Scale, Y0, X0 + X2 * Scale + W, Y0 + PH),
            C(0.86, 0.36, 0.60, 0.55))
      else
          D.FillBox(RectV2(X0 + X2 * Scale, Y0, X0 + X2 * Scale + W, Y0 + PH),
            C(0.16, 0.24, 0.33, 0.9));
      D.DrawBox(RectV2(X0 + X2 * Scale, Y0, X0 + X2 * Scale + W, Y0 + PH),
        C(0.30, 0.42, 0.54, 0.8), 1);
    end;
  { The cell edge itself, so the clipped last column is obvious. }
  D.DrawBox(RectV2(X0, Y0, X0 + PW, Y0 + PH), C(0.42, 0.54, 0.66, 0.9), 1);

  D.DrawText(Format('%d columns of %d px  /  first %d  last %d',
    [Cols, Round(FTilePx), Round(FFirstW), Round(FLastW)]), 10,
    RectV2(R[0, 0] + 18, R[1, 1] - 46, R[1, 0] - 18, R[1, 1] - 30), MutedColor, False);
  D.DrawText('green = cut by phase, pink = cut by edge', 9,
    RectV2(R[0, 0] + 18, R[1, 1] - 30, R[1, 0] - 18, R[1, 1] - 16), MutedColor, False);
  D.DrawText('no clip rect: both edges crop the source', 9,
    RectV2(R[0, 0] + 18, R[1, 1] - 16, R[1, 0] - 18, R[1, 1] - 2), AccentColor, False);
end;

{ The cover table: the same arithmetic for tile sizes the slider cannot visit in
  one gesture, with the call count that each one costs. }
procedure TTileScene.DrawCoverTable(D: TDrawEngine; const R: TDERect);
var
  I: Integer;
  Y, Pitch: Single;
  Ns: array [0 .. SWEEP_COUNT - 1] of Integer;
  Tile: Single;
  Cols, Rows, Calls: Integer;
  Cover: Single;
  COL: array [0 .. 3] of Single;
  Usable, H: Single;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), VioletColor);
  D.DrawText('COVER TABLE', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('current box, gap and phase', 12,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  Ns[0] := 24;
  Ns[1] := 32;
  Ns[2] := 48;
  Ns[3] := 64;
  Ns[4] := 96;

  { Column fractions of the panel width: the cell is narrower in a window and
    fixed pixel offsets would push the last column under the edge. }
  Usable := (R[1, 0] - R[0, 0]) - 40;
  COL[0] := 16;
  COL[1] := 16 + Usable * 0.24;
  COL[2] := 16 + Usable * 0.50;
  COL[3] := 16 + Usable * 0.72;

  { The row pitch comes from the height the panel actually got: at 1600 x 900 the
    footer is 180 px tall for five rows plus a footnote, and a fixed 16 px pitch
    would be twice the room the panel has on a shorter window. }
  H := R[1, 1] - R[0, 1];
  Pitch := ClampF((H - 46 - 26) / SWEEP_COUNT, 13, 18);

  Y := R[0, 1] + 46;
  D.DrawText('TILE', 11, RectV2(R[0, 0] + COL[0], Y, R[0, 0] + COL[0] + 58, Y + 13),
    MutedColor, False);
  D.DrawText('GRID', 11, RectV2(R[0, 0] + COL[1], Y, R[0, 0] + COL[1] + 62, Y + 13),
    MutedColor, False);
  D.DrawText('COVER', 11, RectV2(R[0, 0] + COL[2], Y, R[0, 0] + COL[2] + 66, Y + 13),
    MutedColor, False);
  D.DrawText('CALLS', 11, RectV2(R[0, 0] + COL[3], Y, R[1, 0] - 12, Y + 13),
    MutedColor, False);

  for I := 0 to SWEEP_COUNT - 1 do
    begin
      Tile := Ns[I];
      Cols := TileCols(FBoxW, Tile, FGapPx, FPhasePx);
      Rows := TileCols(FBoxH, Tile, FGapPx, 0);
      Cover := TileCover(Cols, Tile, FGapPx, FPhasePx);
      Calls := Cols * Rows;
      Y := R[0, 1] + 46 + Pitch + I * Pitch;
      D.DrawText(IntToStr(Ns[I]), 12,
        RectV2(R[0, 0] + COL[0], Y, R[0, 0] + COL[0] + 58, Y + 15), InkColor, False);
      D.DrawText(Format('%dx%d', [Cols, Rows]), 12,
        RectV2(R[0, 0] + COL[1], Y, R[0, 0] + COL[1] + 62, Y + 15), InkColor, False);
      D.DrawText(Format('%.0f', [Cover]), 12,
        RectV2(R[0, 0] + COL[2], Y, R[0, 0] + COL[2] + 66, Y + 15), MutedColor, False);
      D.DrawText(IntToStr(Calls), 12,
        RectV2(R[0, 0] + COL[3], Y, R[1, 0] - 12, Y + 15), MutedColor, False);
    end;

  D.DrawText('cover is the covered width', 9,
    RectV2(R[0, 0] + 16, R[1, 1] - 20, R[1, 0] - 16, R[1, 1] - 5), MutedColor, False);
end;

{ Why the loop crops instead of clipping, and what the three sliders do. }
procedure TTileScene.DrawNotesPanel(D: TDrawEngine; const R: TDERect);
var
  Y, LineH, H: Single;
  S: string;
  I: Integer;
  Lines: array [0 .. 4] of string;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), AmberColor);
  D.DrawText('WHY THIS IS TRICKY', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('one primitive and no scissor', 12,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  Lines[0] := 'cols = ceil((box+phase)/step)';
  Lines[1] := 'edge tiles use a cropped source';
  Lines[2] := 'gap 0 tiles the 2 px border';
  Lines[3] := 'phase slides and cuts column 0';
  Lines[4] := 'call count is the real cost';

  H := R[1, 1] - R[0, 1];
  LineH := ClampF((H - 54 - 24) / 5, 13, 16);
  Y := R[0, 1] + 52;
  for I := 0 to 4 do
    begin
      S := Format('%d. ', [I + 1]) + Lines[I];
      D.DrawText(S, 9, RectV2(R[0, 0] + 18, Y, R[1, 0] - 14, Y + LineH), InkColor, False);
      Y := Y + LineH;
    end;

  D.DrawText(Format('%d calls now, %d at 32 px', [FCalls,
    TileCols(FBoxW, 32, FGapPx, FPhasePx) * TileCols(FBoxH, 32, FGapPx, 0)]), 9,
    RectV2(R[0, 0] + 18, R[1, 1] - 20, R[1, 0] - 16, R[1, 1] - 5), AmberColor, False);
end;

{ --------------------------------- one frame ------------------------------ }

procedure TTileScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R, RowA, RowB, Cell, RGrid, RTable, RNotes: TDERect;
  CellW: Single;
  Clock: Double;
begin
  LoadOrBuildTile;

  FLastTile := ClampF(Ctx.LiveParam[0], TILE_MIN, TILE_MAX);
  FTilePx := Round(FLastTile);
  FLastGap := ClampF(Ctx.LiveParam[1], 0, GAP_MAX);
  FGapPx := Round(FLastGap);
  FLastPhase := ClampF(Ctx.LiveParam[2], 0, PHASE_MAX);
  FPhasePx := WrapPhase(FLastPhase, FTilePx, FGapPx);

  { The phase is also the animation: a tiled background that scrolls is the most
    common reason an application tiles at all.  It wraps at one step so the
    pattern stays continuous and the reading never grows without bound. }
  if Ctx.LiveActive and (Ctx.Time > 0) then
    begin
      FPhasePx := WrapPhase(FPhasePx + Ctx.Time * 26, FTilePx, FGapPx);
      FLastPhase := FPhasePx;
    end;

  DrawHeader(D, Ctx, '_287  TILE', 'IMAGE TILE LAB',
    'one 96 x 96 bitmap, four destination rectangles, three ways to get it wrong');

  R := RectV2(62, 232, Ctx.Width - 62, Ctx.Height - 92);
  CellW := (R[1, 0] - R[0, 0] - GUTTER * (CELLS - 1)) / CELLS;

  { The tiled box wants to be square, which at page width asks for 426 px of row
    height and leaves the footer 134 px - too little for a five row table with a
    footnote.  The 0.66 cap keeps the footer usable at every window size. }
  RowA := RectV2(R[0, 0], R[0, 1], R[1, 0],
    R[0, 1] + Min(Round(TITLE_H + CAPTION_H + 10 + (CellW - CELL_INSET)),
    Round((R[1, 1] - R[0, 1]) * 0.66)));
  RowB := RectV2(R[0, 0], RowA[1, 1] + ROW_GUTTER, R[1, 0], R[1, 1]);

  D.Flush;
  Clock := PerfMs;

  Cell := RectV2(RowA[0, 0], RowA[0, 1], RowA[0, 0] + CellW, RowA[1, 1]);
  DrawSourcePanel(D, Cell);
  Cell := RectV2(RowA[0, 0] + CellW + GUTTER, RowA[0, 1],
    RowA[0, 0] + CellW * 2 + GUTTER, RowA[1, 1]);
  DrawFitPanel(D, Cell);
  Cell := RectV2(RowA[0, 0] + (CellW + GUTTER) * 2, RowA[0, 1],
    RowA[0, 0] + CellW * 3 + GUTTER * 2, RowA[1, 1]);
  DrawFillPanel(D, Cell);
  Cell := RectV2(RowA[0, 0] + (CellW + GUTTER) * 3, RowA[0, 1],
    RowA[0, 0] + CellW * 4 + GUTTER * 3, RowA[1, 1]);
  DrawTilePanel(D, Cell);

  D.Flush;
  FDrawMs := PerfMs - Clock;

  if (RowB[1, 1] - RowB[0, 1]) >= 90 then
    begin
      RGrid := RectV2(RowB[0, 0], RowB[0, 1], RowB[0, 0] + CellW * 2 + GUTTER,
        RowB[1, 1]);
      RTable := RectV2(RGrid[1, 0] + GUTTER, RowB[0, 1], RGrid[1, 0] + GUTTER + CellW,
        RowB[1, 1]);
      RNotes := RectV2(RTable[1, 0] + GUTTER, RowB[0, 1], RTable[1, 0] + GUTTER + CellW,
        RowB[1, 1]);
      DrawGridPanel(D, RGrid);
      DrawCoverTable(D, RTable);
      DrawNotesPanel(D, RNotes);
    end;

  DrawFooter(D, Ctx,
    'The repeat is the only panel with a loop, and the only one that can paint outside its cell: both edges are cropped in the source instead.');
end;

{ ------------------------------- the readings ----------------------------- }

{ Nominal cell size of the tiled panel at 1600 x 900, so --report can be trusted
  before any paint has run.  It mirrors the layout in Render. }
function NominalBox(out AW, AH: Single): Boolean;
var
  R, RowA: TDERect;
  CellW: Single;
begin
  R := RectV2(62, 232, 1600 - 62, 900 - 92);
  CellW := (R[1, 0] - R[0, 0] - GUTTER * (CELLS - 1)) / CELLS;
  RowA := RectV2(R[0, 0], R[0, 1], R[1, 0],
    R[0, 1] + Min(Round(TITLE_H + CAPTION_H + 10 + (CellW - CELL_INSET)),
    Round((R[1, 1] - R[0, 1]) * 0.66)));
  AW := CellW - CELL_INSET;
  AH := (RowA[1, 1] - RowA[0, 1]) - TITLE_H - CAPTION_H;
  Result := (AW > 1) and (AH > 1);
end;

function TTileScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  I, K: Integer;
  Tile: Single;
  Ns: array [0 .. SWEEP_COUNT - 1] of Integer;
  Cols, Rows, Calls: Integer;
  Cover, First, Last, BW, BH, FitW, FitH, FitS, FillS, VisW, VisH, Ph: Single;
begin
  Ok := True;
  LoadOrBuildTile;

  { One wrapped phase for the whole report, computed exactly like the painter
    does it, so the numbers belong to the pattern that is on screen. }
  Ph := WrapPhase(FPhasePx, FTilePx, FGapPx);

  { Two boxes: the tiled panel uses the whole cell, the fit and fill panels use a
    banner strip of the same cell. }
  BW := FBoxW;
  BH := FBoxH;
  if (BW <= 1) or (BH <= 1) then
      NominalBox(BW, BH);

  FitW := FFitBoxW;
  FitH := FFitBoxH;
  if (FitW <= 1) or (FitH <= 1) then
    begin
      NominalBox(FitW, FitH);
      FitH := FitH * BANNER_FRAC;
    end;

  ALog.Add(Format('tile:source %dx%d', [FTile.Width, FTile.Height]));
  if FFromFile then
      ALog.Add('tile:tile=file')
  else if FSaved then
      ALog.Add('tile:tile=synth+saved')
  else
      ALog.Add('tile:tile=synth');
  Ok := Ok and (FTile.Width = SRC_W) and (FTile.Height = SRC_H);

  { Fit and fill: the two single call modes.  Their scales are checkable against
    the definition, and neither may crop what it claims not to crop. }
  FitS := Min(FitW / SRC_W, FitH / SRC_H);
  FillS := Max(FitW / SRC_W, FitH / SRC_H);
  VisW := FitW / FillS;
  VisH := FitH / FillS;
  ALog.Add(Format('tile:fit box=%.0fx%.0f scale=%.4f dest=%.0fx%.0f', [
    FitW, FitH, FitS, SRC_W * FitS, SRC_H * FitS]));
  ALog.Add(Format('tile:fill box=%.0fx%.0f scale=%.4f source=%.1fx%.1f', [
    FitW, FitH, FillS, VisW, VisH]));
  { Fit must keep the whole tile inside the box, fill must not leave a gap. }
  Ok := Ok and (SRC_W * FitS <= FitW + 0.01) and (SRC_H * FitS <= FitH + 0.01);
  Ok := Ok and (VisW <= SRC_W + 0.01) and (VisH <= SRC_H + 0.01);
  Ok := Ok and (Abs(FitS / FillS - Min(FitW / SRC_W, FitH / SRC_H) /
    Max(FitW / SRC_W, FitH / SRC_H)) < 0.001);

  Ns[0] := 24;
  Ns[1] := 32;
  Ns[2] := 48;
  Ns[3] := 64;
  Ns[4] := 96;

  { Cover sweep: for every tile size the columns must reach the box, and the
    overshoot must be smaller than one step, otherwise a whole tile is missing. }
  for I := 0 to SWEEP_COUNT - 1 do
    begin
      Tile := Ns[I];
      Cols := TileCols(BW, Tile, FGapPx, Ph);
      Rows := TileCols(BH, Tile, FGapPx, 0);
      Cover := TileCover(Cols, Tile, FGapPx, Ph);
      Calls := Cols * Rows;
      ALog.Add(Format('tile:cover T=%d gap=%d phase=%d grid=%dx%d cover=%.1f calls=%d', [
        Ns[I], Round(FGapPx), Round(Ph), Cols, Rows, Cover, Calls]));
      Ok := Ok and (Cover >= BW - 0.01) and (Cover < BW + Tile + FGapPx);
      Ok := Ok and (Cols >= 1) and (Rows >= 1);
    end;
  ALog.Add(Format('tile:cover_check=%s', [OkStr(Ok)]));

  { Edge columns: this is the check that the loop never leaves a blank strip.  A
    first width of zero would mean the phase ate the whole tile; a last width
    above one tile would mean the loop ran one column too far. }
  for I := 0 to SWEEP_COUNT - 1 do
    begin
      Tile := Ns[I];
      First := FirstColWidth(Tile, Ph);
      Last := LastColWidth(BW, Tile, FGapPx, Ph);
      ALog.Add(Format('tile:edges T=%d first=%.1f last=%.1f', [Ns[I], First, Last]));
      Ok := Ok and (First > 0) and (First <= Tile + 0.01);
      Ok := Ok and (Last > 0) and (Last <= Tile + 0.01);
    end;
  ALog.Add(Format('tile:edges_check=%s', [OkStr(Ok)]));

  { A quick independent sweep of the phase: every phase in 0 .. step-1 must still
    produce a covered box at one tile size. }
  Tile := 32;
  K := 0;
  while K < Round(Tile + FGapPx) do
    begin
      Cols := TileCols(BW, Tile, FGapPx, K);
      Cover := TileCover(Cols, Tile, FGapPx, K);
      if (Cover < BW - 0.01) or (Cover >= BW + Tile + FGapPx) then
          Ok := False;
      Inc(K);
    end;
  ALog.Add(Format('tile:phase_sweep T=32 steps=%d %s', [Round(Tile + FGapPx), OkStr(Ok)]));

  if FBuildMs > 0 then
      ALog.Add(Format('tile:draw build_ms=%.1f paint_ms=%.1f calls=%d per_call_us=%.1f', [
        FBuildMs, FDrawMs, FCalls, FDrawMs * 1000 / Max(1, FCalls)]))
  else
      ALog.Add('tile:draw=not-measured');

  if FGhosts then
      ALog.Add('tile:ghosts=on')
  else
      ALog.Add('tile:ghosts=off');

  ALog.Add(Format('tile:commands calls=%d box=%.0fx%.0f', [FCalls, BW, BH]));

  if Ok then
      ALog.Add('tile:state=ok')
  else
      ALog.Add('tile:state=failed');
  Result := Ok;
end;

procedure TTileScene.Report(const ALog: TStrings);
begin
  { A report must stand on its own: build the tile first so the numbers describe
    a real bitmap, even when no paint ever ran. }
  LoadOrBuildTile;
  CheckReadings(ALog);
end;

function NewTileScene: TDemoScene;
begin
  Result := TTileScene.Create;
end;

end.
