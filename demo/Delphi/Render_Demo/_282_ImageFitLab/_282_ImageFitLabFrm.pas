unit _282_ImageFitLabFrm;

{
  IMAGE FIT LAB - form and scene (demo 282)

  WHAT THIS DEMO DOES
  -------------------
  Takes one source picture and draws it four times into four identical frames.
  Each frame uses a different placement policy, and the page states what that
  policy did to the pixels: the scale it needed, how much of the picture
  survived, how much was cropped away, and how far a stretch deformed it.

    CONTAIN   the whole picture, as large as it fits; the leftover is bars
    COVER     the frame filled edge to edge; the overflow is cropped away
    STRETCH   the whole picture forced into the frame; nothing is lost and
              everything is deformed
    TILE      the picture repeated at a chosen size; the edge cells are cut

  WHY IT IS A SEPARATE PAGE
  -------------------------
  The rest of the suite draws synthetic rasters that were built to fit their
  panel exactly, so no demo ever had to answer "where does this picture go".
  Every real viewer has to, and the answer is always one of the four above.
  This page is the reference for that decision, and it is the only page in the
  suite that draws a TBitmap through the engine's source / destination
  rectangle pair instead of through a letterbox helper.

  THE DRAWING CHAIN
    1  source     1024 x 640, synthesised once and written beside the exe as
                  <exe>_source.png; a later run loads that file instead, so the
                  user can drop a real photograph in its place and the page
                  keeps working with whatever size that file has
    2  geometry   for every placement the page computes a source rectangle and
                  a destination rectangle, in box local coordinates.  Nothing
                  is clipped by the engine: COVER crops by asking for a smaller
                  source rectangle, TILE cuts its edge cells by shrinking their
                  source rectangle in the same proportion.  That is why a crop
                  costs nothing and why a cut edge tile never spills
    3  draw       one TDrawEngine.DrawPicture call per placement (per tile for
                  TILE), timed with a stopwatch and reported
    4  verify     the geometry is checked against the arithmetic definition of
                  each policy, so the page cannot look plausible while the
                  numbers on it are wrong

  PARAMETERS
    CROP FOCUS X   0 .. 100 %   which horizontal slice of the source COVER keeps
    COVER ZOOM     100 .. 200 % how much tighter than "just covers" to crop
    TILE SCALE     50 .. 200 %  tile width as a share of the 128 px base tile

  READINGS (written to <exe>_run.log)
    adt:fit      contain / cover scales, the share of the source COVER keeps,
                 the crop it pays and the deformation STRETCH causes
    adt:tile     tile size, grid, how many edge tiles are cut short
    adt:draw     the sum of the four placement blits, in milliseconds
    adt:source   whether the picture came from the png beside the exe
    adt:state    ok only when every geometry check passes

  PANELS
    CONTAIN / COVER / STRETCH / TILE   the four placements, same source, same
                                       frame, same background
    PLACEMENT GEOMETRY                 the numbers behind the four cells
    CROP WINDOW                        a map of the source with the COVER
                                       window, its sweep range and the picture
                                       edge drawn on it
    SOURCE PICTURE                     the file the page is drawing, and where
                                       it came from

  TRY THIS
    * CROP FOCUS X at 0 and at 100: the COVER cell walks its window across the
      source while the crop percentage never moves.  The window is the cost;
      the focus only decides which part of the picture pays it.
    * COVER ZOOM at 200 %: the kept share drops to about a fifth of the source
      and the cell is still sharp, because the source is bigger than the frame.
      Zoom hard enough into a small file and the cell turns soft - that limit
      belongs to demo 283.
    * TILE SCALE at 50 %: the grid doubles and the cut edge cells become
      obvious; watch the right and bottom borders, where the source rectangle
      is shortened rather than the destination being clipped.
}

interface

uses
  System.SysUtils,
  System.Types,
  System.UITypes,
  System.Classes,
  System.Variants,
  System.Math,
  System.Math.Vectors,
  System.Diagnostics,
  System.StrUtils,
  FMX.Types,
  FMX.Controls,
  FMX.Controls.Presentation,
  FMX.Forms,
  FMX.Graphics,
  FMX.Dialogs,
  FMX.Objects,
  FMX.StdCtrls,
  Z.Core,
  Z.Geometry2D,
  Z.MemoryRaster,
  Z.DrawEngine,
  Z.DrawEngine.FMX,
  MotionDemo.Chrome,
  MotionDemo.Host;

const
  { The source picture.  The synthesiser uses these numbers; a replacement png
    may be any size, and every reading on the page follows the real file. }
  SRC_W = 1024;
  SRC_H = 640;

  { Page grid: four cells across, three gutters, a fixed share for the top row
    and the rest for the reading panels.  The frame inside a cell is derived
    from the cell width, so the same page survives a 1280 px live canvas and a
    1600 px capture without moving a single control. }
  CELLS = 4;
  GUTTER = 20;
  CELL_INSET = 48;          { horizontal margin inside a cell, 24 px each side }
  TITLE_H = 54;             { cell header before the picture frame }
  CAPTION_H = 56;           { cell footer after the picture frame }
  ROW_GUTTER = 16;

  { Tile base width in source pixels at 100 %. }
  TILE_BASE = 128;

type
  TPlacement = (plContain, plCover, plStretch, plTile);

  { Everything one placement needs, in one record, so the paint and the report
    cannot disagree: both call FitGeometry and read the same fields. }
  TFitGeometry = record
    BoxW, BoxH: Single;       { the frame, in page pixels }
    ScaleX, ScaleY: Single;   { source pixels -> frame pixels, per axis }
    SrcRect: TDERect;         { the part of the source that is used }
    DestRect: TDERect;        { where it lands, box local }
    Visible: Single;          { share of the source that survives, 0 .. 1 }
    PadX, PadY: Single;       { letterbox margin per side, page pixels }
    TilePx, TilePy: Integer;  { tile size, TILE only }
    Cols, Rows: Integer;      { tile grid, TILE only }
    Partial: Integer;         { edge tiles that are cut short, TILE only }
  end;

  TGeometrySet = array [TPlacement] of TFitGeometry;

  TImageFitScene = class(TDemoScene)
  private
    FSource: TMRaster;
    FSourceSlot: TRasterSlot;
    FSourceFromFile: Boolean;
    FSourceSaved: Boolean;
    FSourceReady: Boolean;
    FBuildMs: Double;
    FCellMs: Double;
    { The parameters the last paint used, before the animation touched them,
      so Report can restate the page without asking the host for anything. }
    FLastFocus: Single;
    FLastZoom: Single;
    FLastTile: Single;
    procedure LoadOrBuildSource;
    procedure BuildSource;
    function SourceFileName: string;
    procedure BuildPageGeometry(const AFocus, AZoom, ATile: Single;
      out G: TGeometrySet);
    procedure DrawCell(D: TDrawEngine; const R: TDERect; APlacement: TPlacement;
      const G: TFitGeometry);
    procedure DrawTable(D: TDrawEngine; const R: TDERect; const G: TGeometrySet);
    procedure DrawWindowMap(D: TDrawEngine; const R: TDERect;
      const G: TGeometrySet);
    procedure DrawSourcePanel(D: TDrawEngine; const R: TDERect);
    function CheckGeometry(const G: TGeometrySet; const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_282_ImageFitLabForm = class(TForm)
    pbScene: TPaintBox;
    Timer1: TTimer;
    { The parameter deck.  Every control below is a designed object from the
      .fmx file; this unit only forwards its events to the host. }
    deckSidebar: TRectangle;
    lblDeckTitle: TLabel;
    lblDeckSub: TLabel;
    lblDeckScene: TLabel;
    lblDeckParams: TLabel;
    lblParam0: TLabel;
    valParam0: TLabel;
    lblParam1: TLabel;
    valParam1: TLabel;
    lblParam2: TLabel;
    valParam2: TLabel;
    lblSpeed: TLabel;
    valSpeed: TLabel;
    trkParam0: TTrackBar;
    trkParam1: TTrackBar;
    trkParam2: TTrackBar;
    trkSpeed: TTrackBar;
    chkAnimate: TCheckBox;
    lblAnimate: TLabel;
    btnReset: TButton;
    btnSnapshot: TButton;
    btnExit: TButton;
    lblStatus: TLabel;
    lblNote: TLabel;
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure pbScenePaint(Sender: TObject; Canvas: TCanvas);
    procedure Timer1Timer(Sender: TObject);
    { Deck forwarders.  The .fmx binds its controls to these names, so the
      layout file states which event goes where and the unit stays declarative. }
    procedure DeckParamChange(Sender: TObject);
    procedure DeckSpeedChange(Sender: TObject);
    procedure DeckAnimateChange(Sender: TObject);
    procedure AnimateCaptionClick(Sender: TObject);
    procedure DeckResetClick(Sender: TObject);
    procedure DeckSnapshotClick(Sender: TObject);
    procedure DeckExitClick(Sender: TObject);
  private
    FScene: TImageFitScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _282_ImageFitLabForm: T_282_ImageFitLabForm;

implementation

{$R *.fmx}


{ ------------------------------ small helpers ----------------------------- }


{ A triangle wave in -1 .. 1.  Used by the live animation: a crop window that
  slides back and forth reads better than one that jumps back at the end. }
function Triangle(const T: Double): Single;
var
  F: Double;
begin
  F := T - Floor(T);
  if F < 0.5 then
      Result := F * 4 - 1
  else
      Result := 3 - F * 4;
end;

function PlacTitle(APlacement: TPlacement): string;
begin
  case APlacement of
    plContain: Result := 'CONTAIN';
    plCover: Result := 'COVER';
    plStretch: Result := 'STRETCH';
  else
    Result := 'TILE';
  end;
end;

function PlacNote(APlacement: TPlacement): string;
begin
  case APlacement of
    plContain: Result := 'the whole picture, as large as it fits';
    plCover: Result := 'the frame filled, the overflow cropped';
    plStretch: Result := 'the whole picture, forced to the frame';
  else
    Result := 'the picture repeated until the frame fills';
  end;
end;

{ Cell geometry for a content width.  Shared by the paint path and the report,
  so a captured page and a logged number come from one formula. }
function CellWidthFor(const AContentW: Single): Single;
begin
  Result := (AContentW - GUTTER * (CELLS - 1)) / CELLS;
end;

{ The frame keeps a 6 : 5 shape: close to a printed photograph, and far enough
  from the 1.6 : 1 source that every policy shows at a glance. }
procedure FrameSizeFor(const ACellW: Single; out AW, AH: Single);
begin
  AW := Max(60, ACellW - CELL_INSET);
  AH := AW * 5 / 6;
end;

{ The placement arithmetic.  Every branch answers the same two questions:
  which source rectangle, and where does it land.  Deliberately free of any
  drawing call, so the report can run it with no engine present. }
function FitGeometry(APlacement: TPlacement;
  const ABoxW, ABoxH: Single;
  const AFocus, AZoom, ATile: Single;
  const ASrcW, ASrcH: Integer): TFitGeometry;
var
  S, SW, SH, TileH, LastW, LastH: Single;
  CutCol, CutRow: Boolean;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.BoxW := ABoxW;
  Result.BoxH := ABoxH;

  case APlacement of
    plContain:
      begin
        S := Min(ABoxW / ASrcW, ABoxH / ASrcH);
        Result.ScaleX := S;
        Result.ScaleY := S;
        Result.SrcRect := RectV2(0, 0, ASrcW, ASrcH);
        Result.PadX := (ABoxW - ASrcW * S) * 0.5;
        Result.PadY := (ABoxH - ASrcH * S) * 0.5;
        Result.DestRect := RectV2(Result.PadX, Result.PadY,
          ABoxW - Result.PadX, ABoxH - Result.PadY);
        Result.Visible := 1;
      end;

    plCover:
      begin
        { "Just covers" is the larger of the two ratios; the zoom parameter asks
          for more, which crops harder on the axis that was already cropped.
          The window is then clamped to the source, so the focus cannot scroll
          the crop off the picture. }
        S := Max(ABoxW / ASrcW, ABoxH / ASrcH) * AZoom;
        SW := Min(ASrcW, ABoxW / S);
        SH := Min(ASrcH, ABoxH / S);
        Result.ScaleX := S;
        Result.ScaleY := S;
        Result.SrcRect := RectV2((ASrcW - SW) * AFocus, (ASrcH - SH) * 0.5,
          (ASrcW - SW) * AFocus + SW, (ASrcH - SH) * 0.5 + SH);
        Result.DestRect := RectV2(0, 0, ABoxW, ABoxH);
        Result.Visible := (SW * SH) / (ASrcW * ASrcH);
      end;

    plStretch:
      begin
        Result.ScaleX := ABoxW / ASrcW;
        Result.ScaleY := ABoxH / ASrcH;
        Result.SrcRect := RectV2(0, 0, ASrcW, ASrcH);
        Result.DestRect := RectV2(0, 0, ABoxW, ABoxH);
        Result.Visible := 1;
      end;

    plTile:
      begin
        Result.ScaleX := 1;
        Result.ScaleY := 1;
        Result.TilePx := Max(8, Round(TILE_BASE * ATile));
        TileH := Result.TilePx * ASrcH / ASrcW;
        Result.TilePy := Max(4, Round(TileH));
        Result.Cols := Ceil(ABoxW / Result.TilePx);
        Result.Rows := Ceil(ABoxH / Result.TilePy);
        Result.Visible := 1;

        { A cell is cut when the frame edge lands inside it.  Counting them here
          keeps the cell footer and the report honest about how many are. }
        LastW := ABoxW - (Result.Cols - 1) * Result.TilePx;
        LastH := ABoxH - (Result.Rows - 1) * Result.TilePy;
        CutCol := LastW < Result.TilePx - 0.5;
        CutRow := LastH < Result.TilePy - 0.5;
        Result.Partial := 0;
        if CutCol then
            Inc(Result.Partial, Result.Rows);
        if CutRow then
            Inc(Result.Partial, Result.Cols);
        if CutCol and CutRow then
            Dec(Result.Partial);      { the corner cell was counted twice }
      end;
  end;
end;

{ ------------------------------ the source -------------------------------- }

function TImageFitScene.SourceFileName: string;
begin
  { Beside the exe, prefixed with the exe name: the whole point of the suite's
    file rule is that the exe plus its files can be copied anywhere and run. }
  Result := ExtractFilePath(ParamStr(0)) + Meta.FileBase + '_source.png';
end;

procedure TImageFitScene.BuildSource;
begin
  { The picture itself lives in the shared chrome unit: demo 283 shrinks the
    very same art, so the suite has one definition of it, not two. }
  BuildPhotoRaster(FSource, SRC_W, SRC_H);
end;
procedure TImageFitScene.LoadOrBuildSource;
var
  Clock: TStopwatch;
  FN: string;
begin
  if FSourceReady then
      Exit;
  FN := SourceFileName;
  FSourceFromFile := False;
  FSourceSaved := False;

  { A png beside the exe wins.  That is the whole affordance: drop a real
    photograph there and this page draws it instead of its own art. }
  if FileExists(FN) then
    try
      FSource.LoadFromFile(FN);
      FSourceFromFile := (FSource.Width > 0) and (FSource.Height > 0);
    except
      FSourceFromFile := False;
    end;

  if not FSourceFromFile then
    begin
      Clock := TStopwatch.StartNew;
      BuildSource;
      FBuildMs := Clock.Elapsed.TotalMilliseconds;
      try
        FSource.SaveToFile(FN);
        FSourceSaved := True;
      except
        { A read only folder is no reason to fail the demo: the page still
          draws, it just cannot hand the picture out. }
        FSourceSaved := False;
      end;
    end;

  FSourceSlot.Invalidate;
  FSourceReady := True;
end;

procedure TImageFitScene.BuildPageGeometry(const AFocus, AZoom, ATile: Single;
  out G: TGeometrySet);
var
  CellW, BoxW, BoxH, ContentW: Single;
  T: TPlacement;
begin
  { The page is laid out for the capture size; the live path derives the same
    numbers from whatever width it has, because Render passes its own cell. }
  ContentW := DEMO_WIDTH - 124;
  CellW := CellWidthFor(ContentW);
  FrameSizeFor(CellW, BoxW, BoxH);
  for T := Low(TPlacement) to High(TPlacement) do
      G[T] := FitGeometry(T, BoxW, BoxH, AFocus, AZoom, ATile, FSource.Width,
        FSource.Height);
end;

{ -------------------------------- scene ----------------------------------- }

constructor TImageFitScene.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '_282_ImageFitLab';
  Meta.Title := 'IMAGE FIT LAB';
  Meta.Subtitle :=
    'one photograph, four placements: what contain, cover, stretch and tile do to the same pixels';
  Meta.Description :=
    'A single 1024 x 640 source drawn four times into the same frame; each cell ' +
    'states its scale, the share of the picture it keeps and what it costs.';

  inherited Create(Meta);

  { All three parameters are percentages.  The host formats a suffixed value as
    a whole number, and a whole number is what a reader wants here. }
  SetLiveParamSpec(0, 'CROP FOCUS X', 0, 100, 50, ' %');
  SetLiveParamSpec(1, 'COVER ZOOM', 100, 200, 100, ' %');
  SetLiveParamSpec(2, 'TILE SCALE', 50, 200, 100, ' %');
  PhaseCount := 1;

  FSource := TMRaster.Create;
  FSourceSlot := TRasterSlot.Create;
  FCellMs := 0;
  FLastFocus := 0.5;
  FLastZoom := 1;
  FLastTile := 1;
end;

destructor TImageFitScene.Destroy;
begin
  FSourceSlot.Free;
  FSource.Free;
  inherited Destroy;
end;

procedure TImageFitScene.DrawCell(D: TDrawEngine; const R: TDERect;
  APlacement: TPlacement; const G: TFitGeometry);
var
  FX0, FY0, X0, Y0, W, H, SXW, SYH, TY: Single;
  Bmp: TBitmap;
  I, J: Integer;
  L1, L2, L3: string;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), AccentColor);
  D.DrawText(PlacTitle(APlacement), 13,
    RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12, R[0, 1] + 28), InkColor, False);
  D.DrawText(PlacNote(APlacement), 10,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor,
    False);

  FX0 := R[0, 0] + ((R[1, 0] - R[0, 0]) - G.BoxW) * 0.5;
  FY0 := R[0, 1] + TITLE_H;

  { The frame is a dark well.  CONTAIN's bars are then visibly empty space and
    not the page background, which is the difference between "letterboxed" and
    "transparent". }
  D.FillBox(RectV2(FX0, FY0, FX0 + G.BoxW, FY0 + G.BoxH),
    C(0.012, 0.016, 0.024, 1));

  Bmp := FSourceSlot.BitmapOf(FSource);
  if Bmp <> nil then
    begin
      if APlacement = plTile then
        begin
          for J := 0 to G.Rows - 1 do
            for I := 0 to G.Cols - 1 do
              begin
                X0 := FX0 + I * G.TilePx;
                Y0 := FY0 + J * G.TilePy;
                W := Min(G.TilePx, FX0 + G.BoxW - X0);
                H := Min(G.TilePy, FY0 + G.BoxH - Y0);
                if (W <= 0) or (H <= 0) then
                    Continue;
                { The cut is made in the source rectangle, so the destination is
                  never larger than the space that is left. }
                SXW := W * FSource.Width / G.TilePx;
                SYH := H * FSource.Height / G.TilePy;
                D.DrawPicture(Bmp, RectV2(0, 0, SXW, SYH),
                  RectV2(X0, Y0, X0 + W, Y0 + H), 1.0);
              end;
        end
      else
        D.DrawPicture(Bmp, G.SrcRect,
          RectV2(FX0 + G.DestRect[0, 0], FY0 + G.DestRect[0, 1],
            FX0 + G.DestRect[1, 0], FY0 + G.DestRect[1, 1]), 1.0);
    end;

  D.DrawBox(RectV2(FX0, FY0, FX0 + G.BoxW, FY0 + G.BoxH),
    C(0.30, 0.42, 0.54, 0.9), 1);

  { Footer: the same three questions in every cell. }
  case APlacement of
    plContain:
      begin
        L1 := Format('fit %.3f', [G.ScaleX]);
        L2 := Format('bars %.0f px top and bottom', [G.PadY]);
        L3 := 'kept 100 % of the source';
      end;
    plCover:
      begin
        L1 := Format('fill %.3f', [G.ScaleX]);
        L2 := Format('kept %.0f %%  /  cropped %.0f %%', [G.Visible * 100,
          (1 - G.Visible) * 100]);
        L3 := 'no bars, no distortion';
      end;
    plStretch:
      begin
        L1 := Format('x %.3f  /  y %.3f', [G.ScaleX, G.ScaleY]);
        L2 := Format('deformation %.2f x', [G.ScaleY / Max(0.0001, G.ScaleX)]);
        L3 := 'kept 100 % of the source, deformed';
      end;
  else
    begin
      L1 := Format('tile %d x %d px', [G.TilePx, G.TilePy]);
      L2 := Format('%d x %d grid  /  %d edge tiles cut', [G.Cols, G.Rows, G.Partial]);
      L3 := 'the source repeated, edges shortened';
    end;
  end;

  TY := FY0 + G.BoxH + 8;
  D.DrawText(L1, 11, RectV2(R[0, 0] + 18, TY, R[1, 0] - 12, TY + 18),
    InkColor, False);
  D.DrawText(L2, 10, RectV2(R[0, 0] + 18, TY + 18, R[1, 0] - 12, TY + 34),
    AccentColor, False);
  D.DrawText(L3, 9, RectV2(R[0, 0] + 18, TY + 34, R[1, 0] - 12, TY + 50),
    MutedColor, False);
end;

procedure TImageFitScene.DrawTable(D: TDrawEngine; const R: TDERect;
  const G: TGeometrySet);
var
  Y, XLabel, XValue, XNote: Single;

  { Three proportional columns, because this panel is two cells wide on the
    capture page and only two narrow cells wide in the live window.  Fixed
    offsets would push the note column over the panel edge at 1280 px. }
  procedure Line(const ALabel, AValue, ANote: string);
  begin
    D.DrawText(ALabel, 10, RectV2(XLabel, Y, XValue - 6, Y + 18), MutedColor, False);
    D.DrawText(AValue, 10, RectV2(XValue, Y, XNote - 6, Y + 18), InkColor, False);
    D.DrawText(ANote, 10, RectV2(XNote, Y, R[1, 0] - 14, Y + 18), AccentColor, False);
    Y := Y + 18;
  end;

begin
  Panel(D, R, C(0.045, 0.060, 0.082, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), VioletColor);
  D.DrawText('PLACEMENT GEOMETRY', 11,
    RectV2(R[0, 0] + 16, R[0, 1] + 8, R[1, 0] - 14, R[0, 1] + 26), InkColor, False);

  XLabel := R[0, 0] + 16;
  XValue := R[0, 0] + (R[1, 0] - R[0, 0]) * 0.34;
  XNote := R[0, 0] + (R[1, 0] - R[0, 0]) * 0.66;

  Y := R[0, 1] + 32;
  Line('SOURCE', Format('%d x %d px', [FSource.Width, FSource.Height]),
    Format('aspect %.2f : 1', [FSource.Width / FSource.Height]));
  Line('FRAME', Format('%.0f x %.0f px', [G[plContain].BoxW, G[plContain].BoxH]),
    Format('aspect %.2f : 1', [G[plContain].BoxW / G[plContain].BoxH]));
  Line('CONTAIN', Format('scale %.4f', [G[plContain].ScaleX]),
    Format('bars %.0f px', [G[plContain].PadY]));
  Line('COVER', Format('scale %.4f', [G[plCover].ScaleX]),
    Format('kept %.1f %%', [G[plCover].Visible * 100]));
  Line('STRETCH', Format('x %.4f y %.4f', [G[plStretch].ScaleX,
    G[plStretch].ScaleY]),
    Format('deform %.2f x', [G[plStretch].ScaleY / Max(0.0001,
    G[plStretch].ScaleX)]));
  Line('TILE', Format('%d x %d px', [G[plTile].TilePx, G[plTile].TilePy]),
    Format('%d x %d, %d cut', [G[plTile].Cols, G[plTile].Rows, G[plTile].Partial]));
  Line('FOCUS', Format('%.0f %%', [FLastFocus * 100]),
    Format('zoom %.0f %%', [FLastZoom * 100]));
  Line('SWEEP', Format('%.0f px', [FSource.Width - (G[plCover].SrcRect[1, 0] -
    G[plCover].SrcRect[0, 0])]), 'window slide');
  Line('AREA', Format('%.0f K px', [G[plContain].BoxW * G[plContain].BoxH / 1000]),
    Format('%.0f K px drawn', [G[plContain].BoxW * G[plContain].BoxH * 4 / 1000]));
  Line('SOURCE RAM', Format('%.1f MB', [FSource.Width * FSource.Height * 4 /
    1048576]), 'rgba32, one copy');
  Line('DRAW', Format('%.1f ms', [FCellMs]), 'four cells');
end;
procedure TImageFitScene.DrawWindowMap(D: TDrawEngine; const R: TDERect;
  const G: TGeometrySet);
var
  Inner: TDERect;
  SX0, SY0, SW, SH, K: Single;
  WW, WH, WX, WY, BoxAspect: Single;
begin
  Panel(D, R, C(0.045, 0.060, 0.082, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), PinkColor);
  D.DrawText('CROP WINDOW', 11, RectV2(R[0, 0] + 16, R[0, 1] + 8, R[1, 0] - 14,
    R[0, 1] + 26), InkColor, False);

  { Fit the source outline into the panel, leaving room for two caption lines. }
  Inner := RectV2(R[0, 0] + 16, R[0, 1] + 30, R[1, 0] - 16, R[1, 1] - 34);
  K := Min((Inner[1, 0] - Inner[0, 0]) / FSource.Width,
    (Inner[1, 1] - Inner[0, 1]) / FSource.Height);
  SW := FSource.Width * K;
  SH := FSource.Height * K;
  SX0 := Inner[0, 0] + ((Inner[1, 0] - Inner[0, 0]) - SW) * 0.5;
  SY0 := Inner[0, 1] + ((Inner[1, 1] - Inner[0, 1]) - SH) * 0.5;

  { The map is the picture itself: a window drawn on a grey rectangle says
    nothing about which part of the photograph it is keeping. }
  FSourceSlot.Draw(D, RectV2(SX0, SY0, SX0 + SW, SY0 + SH), FSource);
  D.DrawBox(RectV2(SX0, SY0, SX0 + SW, SY0 + SH), C(0.30, 0.42, 0.54, 0.8), 1);

  { COVER's window: it keeps the full source height and has the frame's aspect,
    so its shape is fixed and only its x position follows the focus. }
  BoxAspect := G[plContain].BoxW / Max(0.0001, G[plContain].BoxH);
  WH := SH;
  WW := Min(SW, WH * BoxAspect);
  WX := SX0 + (SW - WW) * FLastFocus;
  WY := SY0;

  { The sweep range: the window may slide from the left edge to the right one,
    and these two guides say how far that is. }
  D.DrawLine(Vec2(SX0, SY0 - 6), Vec2(SX0, SY0 + SH + 6), C(0.35, 0.45, 0.55, 0.5), 1);
  D.DrawLine(Vec2(SX0 + SW - WW, SY0 - 6), Vec2(SX0 + SW - WW, SY0 + SH + 6),
    C(0.35, 0.45, 0.55, 0.5), 1);
  D.DrawBox(RectV2(WX, WY, WX + WW, WY + WH), AmberColor, 2);

  D.DrawText(Format('crop window %.0f %% of the width', [WW / SW * 100]), 9,
    RectV2(R[0, 0] + 16, R[1, 1] - 32, R[1, 0] - 14, R[1, 1] - 18),
    AmberColor, False);
  D.DrawText('amber: the window COVER keeps', 9,
    RectV2(R[0, 0] + 16, R[1, 1] - 18, R[1, 0] - 14, R[1, 1] - 4), MutedColor,
    False);
end;

procedure TImageFitScene.DrawSourcePanel(D: TDrawEngine; const R: TDERect);
var
  Inner: TDERect;
  S: string;
begin
  Panel(D, R, C(0.045, 0.060, 0.082, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), AccentColor);
  D.DrawText('SOURCE PICTURE', 11, RectV2(R[0, 0] + 16, R[0, 1] + 8, R[1, 0] - 14,
    R[0, 1] + 26), InkColor, False);

  Inner := RectV2(R[0, 0] + 16, R[0, 1] + 32, R[1, 0] - 16, R[1, 1] - 40);
  FSourceSlot.Draw(D, Inner, FSource);

  if FSourceFromFile then
      S := Meta.FileBase + '_source.png  (loaded)'
  else if FSourceSaved then
      S := Meta.FileBase + '_source.png  (built, saved)'
  else
      S := Meta.FileBase + '_source.png  (built, not saved)';
  D.DrawText(S, 9, RectV2(R[0, 0] + 16, R[1, 1] - 38, R[1, 0] - 14, R[1, 1] - 22),
    AccentColor, False);
  D.DrawText(Format('%d x %d px  /  built in %.1f ms', [FSource.Width,
    FSource.Height, FBuildMs]), 9,
    RectV2(R[0, 0] + 16, R[1, 1] - 22, R[1, 0] - 14, R[1, 1] - 6), MutedColor,
    False);
end;

procedure TImageFitScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R, RowA, RowB, Cell, RTable, RMap, RSrc: TDERect;
  Focus, Zoom, Tile, CellW, BoxW, BoxH: Single;
  G: TGeometrySet;
  T: TPlacement;
  Clock: TStopwatch;
begin
  LoadOrBuildSource;

  Focus := EnsureRange(Ctx.LiveParam[0] / 100, 0, 1);
  Zoom := EnsureRange(Ctx.LiveParam[1] / 100, 1, 2);
  Tile := EnsureRange(Ctx.LiveParam[2] / 100, 0.5, 2);

  { The user's own values, before the animation touches them.  The report is
    stated against these, so a capture is reproducible whether or not the
    animation is running. }
  FLastFocus := Focus;
  FLastZoom := Zoom;
  FLastTile := Tile;

  { Only the COVER cell has a free parameter that changes what the picture
    looks like, so the animation slides its crop window and leaves the rest of
    the page alone. }
  if Ctx.LiveActive and (Ctx.Time > 0) then
      Focus := EnsureRange(Focus + 0.18 * Triangle(Ctx.Time * 0.22), 0, 1);

  FCellMs := 0;

  DrawHeader(D, Ctx, '_282  IMAGE FIT', 'IMAGE FIT LAB',
    'one photograph, four placements: what contain, cover, stretch and tile do to the same pixels',
    'Z.DRAWENGINE  /  DRAW PICTURE', 'FOUR PLACEMENTS');

  R := ContentRect(Ctx);
  CellW := CellWidthFor(R[1, 0] - R[0, 0]);
  FrameSizeFor(CellW, BoxW, BoxH);

  { The top row is exactly as tall as a cell needs, capped so the reading
    strip below always survives: a narrow window would otherwise leave a band
    of empty panel under every caption. }
  RowA := RectV2(R[0, 0], R[0, 1], R[1, 0],
    R[0, 1] + Min(Round((R[1, 1] - R[0, 1]) * 0.72),
    Round(TITLE_H + BoxH + CAPTION_H + 10)));
  RowB := RectV2(R[0, 0], RowA[1, 1] + ROW_GUTTER, R[1, 0], R[1, 1]);

  { Geometry first: the cells, the table and the map all read one set of
    records, so a caption can never disagree with what was drawn. }
  for T := Low(TPlacement) to High(TPlacement) do
      G[T] := FitGeometry(T, BoxW, BoxH, Focus, Zoom, Tile, FSource.Width,
        FSource.Height);

  { The engine books picture commands and rasterises them on flush, so the
    honest cost of the four cells is the flush that follows them.  The header is
    settled first, or its text would be charged to the cells. }
  D.Flush;
  Clock := TStopwatch.StartNew;
  for T := Low(TPlacement) to High(TPlacement) do
    begin
      Cell := ColumnRect(RowA, Ord(T), CELLS, GUTTER);
      DrawCell(D, Cell, T, G[T]);
    end;
  D.Flush;
  FCellMs := Clock.Elapsed.TotalMilliseconds;

  { Bottom strip: the numbers, the map of the crop, the source itself. }
  if (RowB[1, 1] - RowB[0, 1]) >= 90 then
    begin
      RTable := RectV2(RowB[0, 0], RowB[0, 1],
        RowB[0, 0] + CellW * 2 + GUTTER, RowB[1, 1]);
      RMap := RectV2(RTable[1, 0] + GUTTER, RowB[0, 1],
        RTable[1, 0] + GUTTER + CellW, RowB[1, 1]);
      RSrc := RectV2(RMap[1, 0] + GUTTER, RowB[0, 1],
        RMap[1, 0] + GUTTER + CellW, RowB[1, 1]);

      DrawTable(D, RTable, G);
      DrawWindowMap(D, RMap, G);
      DrawSourcePanel(D, RSrc);
    end;

  DrawFooter(D, Ctx,
    'One source drawn through TDrawEngine.DrawPicture; only the source and destination rectangles differ per cell.',
    Format('CELLS %.1f ms  /  SRC %d x %d', [FCellMs, FSource.Width,
    FSource.Height]));
end;

function TImageFitScene.CheckGeometry(const G: TGeometrySet;
  const ALog: TStrings): Boolean;
var
  SMin, SMax, BoxW, BoxH: Single;
  Ok: Boolean;

  function Near(const A, B, AEps: Single): Boolean;
  begin
    Result := Abs(A - B) <= AEps;
  end;

  function Inside(const AR: TDERect; const AW, AH: Single): Boolean;
  begin
    Result := (AR[0, 0] >= -0.01) and (AR[0, 1] >= -0.01) and
      (AR[1, 0] <= AW + 0.01) and (AR[1, 1] <= AH + 0.01);
  end;

begin
  BoxW := G[plContain].BoxW;
  BoxH := G[plContain].BoxH;
  SMin := Min(BoxW / FSource.Width, BoxH / FSource.Height);
  SMax := Max(BoxW / FSource.Width, BoxH / FSource.Height);

  Ok := True;
  { CONTAIN spends the smaller ratio, COVER the larger one; both are exact, so
    a mismatch means the arithmetic is wrong, not the paint. }
  Ok := Ok and Near(G[plContain].ScaleX, SMin, 1E-6);
  Ok := Ok and Near(G[plCover].ScaleX, SMax * FLastZoom, 1E-6);
  Ok := Ok and (G[plContain].ScaleX <= G[plCover].ScaleX + 1E-6);
  Ok := Ok and (G[plCover].Visible > 0) and (G[plCover].Visible <= 1 + 1E-6);

  { STRETCH has no scale in common between its axes. }
  Ok := Ok and Near(G[plStretch].ScaleX, BoxW / FSource.Width, 1E-6);
  Ok := Ok and Near(G[plStretch].ScaleY, BoxH / FSource.Height, 1E-6);

  { Nothing may be asked for outside the source, and nothing may land outside
    the frame.  This is the check that makes the "crop by source rectangle"
    claim true rather than decorative. }
  Ok := Ok and Inside(G[plContain].SrcRect, FSource.Width, FSource.Height);
  Ok := Ok and Inside(G[plCover].SrcRect, FSource.Width, FSource.Height);
  Ok := Ok and Inside(G[plStretch].SrcRect, FSource.Width, FSource.Height);
  Ok := Ok and Inside(G[plContain].DestRect, BoxW, BoxH);
  Ok := Ok and Inside(G[plCover].DestRect, BoxW, BoxH);
  Ok := Ok and Inside(G[plStretch].DestRect, BoxW, BoxH);

  { The tile grid must cover the frame with the fewest possible cells. }
  Ok := Ok and (G[plTile].TilePx > 0) and (G[plTile].TilePy > 0);
  Ok := Ok and (G[plTile].Cols * G[plTile].TilePx >= BoxW);
  Ok := Ok and ((G[plTile].Cols - 1) * G[plTile].TilePx < BoxW);
  Ok := Ok and (G[plTile].Rows * G[plTile].TilePy >= BoxH);
  Ok := Ok and ((G[plTile].Rows - 1) * G[plTile].TilePy < BoxH);
  Ok := Ok and (G[plTile].Partial >= 0) and
    (G[plTile].Partial <= G[plTile].Cols * G[plTile].Rows);

  if Ok then
      ALog.Add(Format('adt:fit=ok contain=%.5f cover=%.5f kept=%.1f%% cropped=%.1f%% ' +
        'stretch=%.3fx box=%.0fx%.0f src=%dx%d', [
        G[plContain].ScaleX, G[plCover].ScaleX, G[plCover].Visible * 100,
        (1 - G[plCover].Visible) * 100,
        G[plStretch].ScaleY / Max(0.0001, G[plStretch].ScaleX),
        BoxW, BoxH, FSource.Width, FSource.Height]))
  else
      ALog.Add('adt:fit=failed');

  Result := Ok;
end;

procedure TImageFitScene.Report(const ALog: TStrings);
var
  G: TGeometrySet;
  Ok: Boolean;
begin
  { Recompute from the stored parameters: the report must not depend on whether
    a paint happened to run, or on how far the animation had advanced. }
  BuildPageGeometry(FLastFocus, FLastZoom, FLastTile, G);

  { The readings describe the 1600 x 900 capture page, which is also the page
    the frame files show.  A live window is narrower, so its own table prints
    its own frame size; saying which page the log is about removes the doubt. }
  ALog.Add(Format('adt:page=ok size=%dx%d box=%.0fx%.0f', [DEMO_WIDTH,
    DEMO_HEIGHT, G[plContain].BoxW, G[plContain].BoxH]));

  Ok := CheckGeometry(G, ALog);

  ALog.Add(Format('adt:tile=ok tile=%d x %d grid=%d x %d partial=%d focus=%.0f%% zoom=%.0f%% scale=%.0f%%',
    [G[plTile].TilePx, G[plTile].TilePy, G[plTile].Cols, G[plTile].Rows,
    G[plTile].Partial, FLastFocus * 100, FLastZoom * 100, FLastTile * 100]));

  { The blit time is measured during the paint; zero means nothing was painted,
    and a report that claims a time it did not measure would be worse than none. }
  if FCellMs > 0 then
      ALog.Add(Format('adt:draw=ok cell_ms=%.1f', [FCellMs]))
  else
      ALog.Add('adt:draw=not-measured');

  if FSourceFromFile then
      ALog.Add('adt:source=file')
  else if FSourceSaved then
      ALog.Add('adt:source=synth+saved')
  else
      ALog.Add('adt:source=synth');

  if Ok and (FCellMs > 0) then
      ALog.Add('adt:state=ok')
  else
      ALog.Add('adt:state=incomplete');
end;

{ -------------------------------- the form -------------------------------- }

procedure T_282_ImageFitLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TImageFitScene.Create;
  FHost := TMotionDemoHost.Create(Self, pbScene, FScene);

  Deck.ParamBar[0] := trkParam0;
  Deck.ParamBar[1] := trkParam1;
  Deck.ParamBar[2] := trkParam2;
  Deck.ParamValue[0] := valParam0;
  Deck.ParamValue[1] := valParam1;
  Deck.ParamValue[2] := valParam2;
  Deck.ParamName[0] := lblParam0;
  Deck.ParamName[1] := lblParam1;
  Deck.ParamName[2] := lblParam2;
  Deck.SpeedBar := trkSpeed;
  Deck.SpeedValue := valSpeed;
  Deck.AnimateCheck := chkAnimate;
  Deck.StatusLabel := lblStatus;
  Deck.ResetButton := btnReset;
  Deck.SnapshotButton := btnSnapshot;
  Deck.ExitButton := btnExit;
  FHost.AttachDeck(Deck);

  FHost.ParseCommandLine;
end;

procedure T_282_ImageFitLabForm.FormShow(Sender: TObject);
begin
  if FHost.UsesAutomation then
    begin
      Timer1.Enabled := False;
      Exit;
    end;
  { --deck-test drives every deck verb once, then writes the exit files. }
  if FHost.DeckTestPending then
    begin
      Timer1.Enabled := False;
      FHost.RunDeckTest;
      FHost.WriteExitArtifacts;
      Application.Terminate;
      Exit;
    end;
  Timer1.Enabled := True;
end;

procedure T_282_ImageFitLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FScene.Free;
end;

procedure T_282_ImageFitLabForm.pbScenePaint(Sender: TObject;
  Canvas: TCanvas);
begin
  FHost.PaintLive;
end;

procedure T_282_ImageFitLabForm.Timer1Timer(Sender: TObject);
begin
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_282_ImageFitLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_282_ImageFitLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_282_ImageFitLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_282_ImageFitLabForm.AnimateCaptionClick(Sender: TObject);
begin
  { Clicking the caption toggles the box; the box OnChange does the rest. }
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_282_ImageFitLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_282_ImageFitLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_282_ImageFitLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_282_ImageFitLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

function T_282_ImageFitLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 1;
end;

end.
