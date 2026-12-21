unit _282_ImageFitLabScene;
{ IMAGE FIT LAB.

  Ported from S:\Render_Demo\_282_ImageFitLab (Delphi 13 / FMX).

  One 1024 x 640 photograph is drawn four times into the same 6 : 5 frame so the
  four placement policies can be compared on identical pixels:

    CONTAIN  the whole picture, as large as it fits, letterboxed
    COVER    the frame filled, the overflow removed by the source rectangle
    STRETCH  both axes scaled independently, shape destroyed
    TILE     the source repeated, the edge cells shortened in the source

  Every branch of FitGeometry answers the same two questions - which part of the
  source is used, and where it lands - and both the paint and the report read
  that one record, so a caption can never disagree with the picture.  The
  bottom strip adds the numbers, a map of the COVER window sliding across the
  source, and the source itself.

  Differences from the Delphi source, all forced by this port:
    * the LCL OpenGL backend takes a TMRaster straight into DrawPicture, so the
      TRasterSlot / TBitmap bridge is gone; DrawRasterFit keeps its aspect
      preserving fit and its border;
    * the page rectangle is derived from Ctx, because the shared ContentRect is
      a 1600 page design and this demo also runs in a 1240 window;
    * captions are 10 pt (the port's floor, the Delphi version used 9 pt) and
      the wording is shortened where a 264 px cell could not hold it. }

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
  Z.DrawEngine.LCL.OpenGL,
  RenderDemo.Scene,
  RenderDemo.Kit;

const
  { The source picture.  The synthesiser uses these numbers; a replacement png
    may be any size, and every reading on the page follows the real file. }
  SRC_W = 1024;
  SRC_H = 640;

  { Page grid: four cells, three gutters, a fixed share for the top row and the
    rest for the reading strip. }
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
    { The same pixels as a GL owned texture.  A plain raster is re-tiled and
      re-uploaded on every DrawPicture call (KB defect D6: the cost scales with
      the texture size, not with the number of quads), and this page issues
      sixteen blits of a 1024 x 640 picture per frame.  TDETexture_OpenGL keeps
      its tiles, so the upload happens once. }
    FSourceTex: TDETexture_OpenGL;
    FSourceFromFile: Boolean;
    FSourceSaved: Boolean;
    FSourceReady: Boolean;
    FBuildMs: Single;
    FCellMs: Single;
    { The parameters the last paint used, before the animation touched them,
      so Report can restate the page without asking the host for anything. }
    FLastFocus: Single;
    FLastZoom: Single;
    FLastTile: Single;
    procedure LoadOrBuildSource;
    procedure BuildSource;
    procedure EnsureSourceTex;
    function PictureRaster: TMRaster;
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

function NewImageFitScene: TDemoScene;

implementation

{ Diagnostic switch, set from the command line: --no-pic skips every picture
  blit so a timing run can say how much of the cell cost is the blit and how
  much is the panel and its captions.  It changes nothing unless asked for. }
var
  GNoPic: Boolean = False;
  { --one-pic keeps the picture in the CONTAIN cell only, which separates a per
    frame cost (one blit is as slow as sixteen) from a per blit cost. }
  GOnePic: Boolean = False;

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

function ClampF(const V, ALo, AHi: Single): Single;
begin
  if V < ALo then
      Result := ALo
  else if V > AHi then
      Result := AHi
  else
      Result := V;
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

{ The one line under each title.  Shorter than the Delphi wording on purpose:
  a 264 px cell at 10 pt holds about 34 lower case characters and these notes
  have to stay inside it in the window build. }
function PlacNote(APlacement: TPlacement): string;
begin
  case APlacement of
    plContain: Result := 'whole picture, largest fit';
    plCover: Result := 'frame filled, overflow cropped';
    plStretch: Result := 'whole picture, forced to frame';
  else
    Result := 'picture repeated to fill frame';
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

{ The placement arithmetic.  Every branch answers the same two questions: which
  source rectangle, and where does it land.  Deliberately free of any drawing
  call, so the report can run it with no engine present. }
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

{ The port's replacement for the Delphi TRasterSlot.Draw: aspect preserving fit
  inside R, centred, with the same thin border.  The bitmap conversion the
  original needed is not part of this backend. }
function DrawRasterFit(D: TDrawEngine; const R: TDERect; ARaster: TMRaster): TDERect;
var
  SW, SH, AW, AH, Scale, DW, DH, X0, Y0: Single;
begin
  if (ARaster = nil) or (ARaster.Width <= 0) or (ARaster.Height <= 0) then
    begin
      Panel(D, R, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);
      TextCenter(D, R, 'NO DATA', 14, MutedColor);
      Exit(R);
    end;

  SW := ARaster.Width;
  SH := ARaster.Height;
  AW := R[1, 0] - R[0, 0];
  AH := R[1, 1] - R[0, 1];
  Scale := Min(AW / SW, AH / SH);
  DW := SW * Scale;
  DH := SH * Scale;
  X0 := R[0, 0] + (AW - DW) * 0.5;
  Y0 := R[0, 1] + (AH - DH) * 0.5;

  Result := RectV2(X0, Y0, X0 + DW, Y0 + DH);
  D.DrawPicture(ARaster, RectV2(0, 0, SW, SH), Result, 1.0);
  D.DrawBox(Result, C(0.28, 0.40, 0.54, 0.9), 1);
end;

{ Saturating byte clamp: every channel ramp in the picture arithmetic can over-
  or under-shoot, and the raster stores bytes. }
function ClampByte(const V: Integer): Byte;
begin
  if V < 0 then
      Result := 0
  else if V > 255 then
      Result := 255
  else
      Result := V;
end;

{ --------------------------- photographic source --------------------------- }

{ The synthetic photograph the whole suite shares: sky ramp, two ridges, a sun
  with a glow, a fine hair texture, two checker patches of different periods,
  a concentric ring and a glitter path on the water.  Ported one for one from
  MotionDemo.Chrome.BuildPhotoRaster, because the sampling demos of this batch
  measure resamplers against exactly this content. }
procedure BuildPhotoRaster(A: TMRaster; const AW, AH: Integer);
var
  RidgeA, RidgeB: array of Integer;
  X, Y, HY, SunPX, SunPY: Integer;
  P: PRColor;
  SR, SG, SB, R, G, B: Integer;
  FT, Glow, Band, Sky: Single;
  DX, DY, RR, CoreR, GlowR, HairEvery, CheckX0, CheckX1, CheckY0, CheckY1: Integer;
  CheckCell, FineX0, FineX1, FineCell: Integer;
  RingX, RingY, RingR, RingStep, Glitter: Integer;
  PhaseX: Single;

  function Dist(const AX, AY: Integer): Single;
  begin
    Result := Sqrt(Sqr(AX - SunPX) + Sqr(AY - SunPY));
  end;

begin
  if (A.Width <> AW) or (A.Height <> AH) then
      A.SetSize(AW, AH);
  A.ReadyBits;

  HY := Round(AH * 0.56);
  SunPX := Round(AW * 0.72);
  SunPY := Round(AH * 0.30);
  CoreR := Max(4, Round(AW * 0.045));
  GlowR := Max(8, Round(AW * 0.166));
  HairEvery := Max(2, Round(AW / 16));
  CheckX0 := Round(AW * 0.0469);
  CheckX1 := Round(AW * 0.2031);
  CheckY0 := Round(AH * 0.7125);
  CheckY1 := Round(AH * 0.9625);
  CheckCell := Max(2, Round(AW / 128));
  { A second patch, four times finer, sits beside the first.  At every target
    width this suite offers, its period falls well inside the box kernel, so an
    area average must erase it while a point sample keeps the squares. }
  FineX0 := Round(AW * 0.2188);
  FineX1 := Round(AW * 0.3281);
  FineCell := Max(1, Round(AW / 512));
  RingX := Round(AW * 0.1465);
  RingY := Round(AH * 0.21875);
  RingR := Max(8, Round(AW * 0.0742));
  RingStep := Max(2, Round(AW / 146));
  Glitter := Round(AW * 0.09375);
  PhaseX := 13 / AW;            { 0.013 per pixel at 1024 wide }

  SetLength(RidgeA, AW);
  SetLength(RidgeB, AW);
  for X := 0 to AW - 1 do
    begin
      RidgeA[X] := Round(HY - AH * (0.150 +
        0.050 * Sin(X * PhaseX * 0.546) +
        0.028 * Sin(X * PhaseX * 1.462 + 1.7) +
        0.014 * Sin(X * PhaseX * 3.615 + 0.6)));
      RidgeB[X] := Round(HY - AH * (0.062 +
        0.030 * Sin(X * PhaseX * 0.931 + 2.3) +
        0.018 * Sin(X * PhaseX * 2.385 + 0.9)));
    end;

  for Y := 0 to AH - 1 do
    begin
      { The sky ramp depends on the row alone: one Power per row, not per pixel. }
      Sky := Y / Max(1, HY);
      SR := Round(10 + 92 * Power(Min(1, Sky), 0.75));
      SG := Round(24 + 110 * Power(Min(1, Sky), 0.75));
      SB := Round(48 + 122 * Power(Min(1, Sky), 0.75));
      P := A.PixelPtr[0, Y];
      for X := 0 to AW - 1 do
        begin
          if Y < RidgeA[X] then
            begin
              R := SR;
              G := SG;
              B := SB;
              if (Abs(X - SunPX) < GlowR * 3) and (Abs(Y - SunPY) < GlowR * 3) then
                begin
                  FT := Dist(X, Y);
                  if FT <= CoreR then
                    begin
                      R := 252;
                      G := 240;
                      B := 196;
                    end
                  else
                    begin
                      Glow := Exp(-(FT - CoreR) / GlowR) * 150;
                      R := ClampByte(Round(R + Glow));
                      G := ClampByte(Round(G + Glow * 0.84));
                      B := ClampByte(Round(B + Glow * 0.52));
                    end;
                end;
            end
          else if Y < RidgeB[X] then
            begin
              FT := (Y - RidgeA[X]) / Max(1, RidgeB[X] - RidgeA[X]);
              R := Round(34 + 16 * FT);
              G := Round(46 + 18 * FT);
              B := Round(66 + 20 * FT);
            end
          else if Y < HY then
            begin
              R := 20;
              G := 27;
              B := 40;
            end
          else
            begin
              Band := Sin((Y - HY) * 0.55 + Sin(X * PhaseX * 1.0) * 2.0);
              R := Round(14 + 5 * Band);
              G := Round(30 + 7 * Band);
              B := Round(52 + 9 * Band);
              DX := Abs(X - SunPX);
              if (DX < Glitter) and
                (((Y + Round(Sin(X * PhaseX * 3.846) * 4)) mod 7) = 0) then
                begin
                  RR := Round((Glitter - DX) / Glitter * 70);
                  R := ClampByte(R + RR);
                  G := ClampByte(G + Round(RR * 0.85));
                  B := ClampByte(B + Round(RR * 0.55));
                end;
            end;

          if (Y < HY) and ((X mod HairEvery) = 0) then
            begin
              R := ClampByte(R + 20);
              G := ClampByte(G + 20);
              B := ClampByte(B + 18);
            end;

          if (X >= CheckX0) and (X < CheckX1) and (Y >= CheckY0) and (Y < CheckY1) then
            begin
              if (((X div CheckCell) + (Y div CheckCell)) and 1) = 0 then
                begin
                  R := 22;
                  G := 22;
                  B := 24;
                end
              else
                begin
                  R := 232;
                  G := 232;
                  B := 226;
                end;
            end;

          if (X >= FineX0) and (X < FineX1) and (Y >= CheckY0) and (Y < CheckY1) then
            begin
              if (((X div FineCell) + (Y div FineCell)) and 1) = 0 then
                begin
                  R := 24;
                  G := 26;
                  B := 28;
                end
              else
                begin
                  R := 230;
                  G := 230;
                  B := 224;
                end;
            end;

          if (X >= RingX - RingR) and (X < RingX + RingR) and
             (Y >= RingY - RingR) and (Y < RingY + RingR) then
            begin
              DX := X - RingX;
              DY := Y - RingY;
              RR := Round(Sqrt(DX * DX + DY * DY));
              if (RR <= RingR) and ((RR mod RingStep) = 0) then
                begin
                  R := ClampByte(R + 40);
                  G := ClampByte(G + 38);
                  B := ClampByte(B + 34);
                end;
            end;

          P^ := RColor(ClampByte(R), ClampByte(G), ClampByte(B), 255);
          Inc(P);
        end;
    end;

  { A thin dark rim, so the picture edge never reads as a letterbox bar. }
  for X := 0 to AW - 1 do
    begin
      A.Pixel[X, 0] := RColor(8, 10, 14, 255);
      A.Pixel[X, AH - 1] := RColor(8, 10, 14, 255);
    end;
  for Y := 0 to AH - 1 do
    begin
      A.Pixel[0, Y] := RColor(8, 10, 14, 255);
      A.Pixel[AW - 1, Y] := RColor(8, 10, 14, 255);
    end;
end;

{ ------------------------------ the source -------------------------------- }

function TImageFitScene.SourceFileName: string;
begin
  { Beside the exe, prefixed with the exe name: the whole point of the suite's
    file rule is that the exe plus its files can be copied anywhere and run. }
  Result := ArtifactPath('_source.png');
end;

procedure TImageFitScene.BuildSource;
begin
  BuildPhotoRaster(FSource, SRC_W, SRC_H);
end;

{ Called once, after the pixels are final.  A failure here is not fatal: the
  page then draws the plain raster, which is correct but slower, and the report
  still says so. }
procedure TImageFitScene.EnsureSourceTex;
begin
  if FSourceTex <> nil then
      Exit;
  try
    FSourceTex := TDETexture_OpenGL.Create;
    FSourceTex.Assign(FSource);
  except
    DisposeObject(FSourceTex);
    FSourceTex := nil;
  end;
end;

function TImageFitScene.PictureRaster: TMRaster;
begin
  if FSourceTex <> nil then
      Result := FSourceTex
  else
      Result := FSource;
end;

procedure TImageFitScene.LoadOrBuildSource;
var
  Clock: Double;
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
      Clock := PerfMs;
      BuildSource;
      FBuildMs := PerfMs - Clock;
      try
        FSource.SaveToFile(FN);
        FSourceSaved := True;
      except
        { A read only folder is no reason to fail the demo: the page still
          draws, it just cannot hand the picture out. }
        FSourceSaved := False;
      end;
    end;

  FSourceReady := True;
  EnsureSourceTex;
end;

procedure TImageFitScene.BuildPageGeometry(const AFocus, AZoom, ATile: Single;
  out G: TGeometrySet);
var
  CellW, BoxW, BoxH: Single;
  T: TPlacement;
begin
  { The report describes the 1600 x 900 capture page, which is also the page the
    frame files show.  The live paint derives the same numbers from its own
    width, so both come from this one pair of formulas. }
  CellW := CellWidthFor(DEMO_WIDTH - 124);
  FrameSizeFor(CellW, BoxW, BoxH);
  for T := Low(TPlacement) to High(TPlacement) do
      G[T] := FitGeometry(T, BoxW, BoxH, AFocus, AZoom, ATile, FSource.Width,
        FSource.Height);
end;

{ -------------------------------- scene ----------------------------------- }

constructor TImageFitScene.Create;
var
  M: TDemoMeta;
begin
  M.FileBase := '_282_ImageFitLab';
  M.Title := 'IMAGE FIT LAB';
  M.Subtitle :=
    'one photograph, four placements: what contain, cover, stretch and tile do to the same pixels';
  M.Description :=
    'A single 1024 x 640 source drawn four times into the same frame; each cell ' +
    'states its scale, the share of the picture it keeps and what it costs.';

  inherited Create(M);

  { All three parameters are percentages.  The host formats a suffixed value as
    a whole number, and a whole number is what a reader wants here. }
  SetLiveParamSpec(0, 'CROP FOCUS X', 0, 100, 50, ' %');
  SetLiveParamSpec(1, 'COVER ZOOM', 100, 200, 100, ' %');
  SetLiveParamSpec(2, 'TILE SCALE', 50, 200, 100, ' %');

  FSource := TMRaster.Create;
  FCellMs := 0;
  FLastFocus := 0.5;
  FLastZoom := 1;
  FLastTile := 1;
end;

destructor TImageFitScene.Destroy;
begin
  DisposeObject(FSourceTex);
  DisposeObject(FSource);
  inherited Destroy;
end;

procedure TImageFitScene.DrawCell(D: TDrawEngine; const R: TDERect;
  APlacement: TPlacement; const G: TFitGeometry);
var
  FX0, FY0, X0, Y0, W, H, SXW, SYH, TY: Single;
  I, J: Integer;
  Picture: TMRaster;
  L1, L2, L3: string;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), AccentColor);
  D.DrawText(PlacTitle(APlacement), 13,
    RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12, R[0, 1] + 28), InkColor, False);
  D.DrawText(PlacNote(APlacement), 12,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor,
    False);

  FX0 := R[0, 0] + ((R[1, 0] - R[0, 0]) - G.BoxW) * 0.5;
  FY0 := R[0, 1] + TITLE_H;

  { The frame is a dark well.  CONTAIN's bars are then visibly empty space and
    not the page background, which is the difference between "letterboxed" and
    "transparent". }
  D.FillBox(RectV2(FX0, FY0, FX0 + G.BoxW, FY0 + G.BoxH),
    C(0.012, 0.016, 0.024, 1));

  Picture := PictureRaster;
  if (Picture <> nil) and not GNoPic and ((not GOnePic) or (APlacement = plContain)) then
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
                D.DrawPicture(Picture, RectV2(0, 0, SXW, SYH),
                  RectV2(X0, Y0, X0 + W, Y0 + H), 1.0);
              end;
        end
      else
        D.DrawPicture(Picture, G.SrcRect,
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
        L3 := 'the whole source, letterboxed';
      end;
    plCover:
      begin
        L1 := Format('fill %.3f', [G.ScaleX]);
        L2 := Format('kept %.0f %%  crop %.0f %%', [G.Visible * 100,
          (1 - G.Visible) * 100]);
        L3 := 'frame filled, no distortion';
      end;
    plStretch:
      begin
        L1 := Format('x %.3f  /  y %.3f', [G.ScaleX, G.ScaleY]);
        L2 := Format('deformation %.2f x', [G.ScaleY / Max(0.0001, G.ScaleX)]);
        L3 := 'whole source, deformed';
      end;
  else
    begin
      L1 := Format('tile %d x %d px', [G.TilePx, G.TilePy]);
      L2 := Format('%d x %d grid, %d edge cut', [G.Cols, G.Rows, G.Partial]);
      L3 := 'repeated, edges shortened';
    end;
  end;

  TY := FY0 + G.BoxH + 8;
  D.DrawText(L1, 13, RectV2(R[0, 0] + 18, TY, R[1, 0] - 12, TY + 18),
    InkColor, False);
  D.DrawText(L2, 12, RectV2(R[0, 0] + 18, TY + 18, R[1, 0] - 12, TY + 34),
    AccentColor, False);
  D.DrawText(L3, 12, RectV2(R[0, 0] + 18, TY + 34, R[1, 0] - 12, TY + 50),
    MutedColor, False);
end;

procedure TImageFitScene.DrawTable(D: TDrawEngine; const R: TDERect;
  const G: TGeometrySet);
var
  Y, Pitch, XLabel, XValue, XNote: Single;

  { Three proportional columns, because this panel is two cells wide on the
    capture page and only two narrow cells wide in the live window.  Fixed
    offsets would push the note column over the panel edge at 1240 px. }
  procedure Line(const ALabel, AValue, ANote: string);
  begin
    D.DrawText(ALabel, 12, RectV2(XLabel, Y, XValue - 6, Y + 16), MutedColor, False);
    D.DrawText(AValue, 12, RectV2(XValue, Y, XNote - 6, Y + 16), InkColor, False);
    D.DrawText(ANote, 12, RectV2(XNote, Y, R[1, 0] - 14, Y + 16), AccentColor, False);
    Y := Y + Pitch;
  end;

begin
  Panel(D, R, C(0.045, 0.060, 0.082, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), VioletColor);
  D.DrawText('PLACEMENT GEOMETRY', 13,
    RectV2(R[0, 0] + 16, R[0, 1] + 8, R[1, 0] - 14, R[0, 1] + 26), InkColor, False);

  XLabel := R[0, 0] + 16;
  XValue := R[0, 0] + (R[1, 0] - R[0, 0]) * 0.34;
  XNote := R[0, 0] + (R[1, 0] - R[0, 0]) * 0.66;

  { Ten rows have to fit the strip that is left, and the strip is 187 px tall on
    the 1600 page but 260 px in the window.  A fixed 18 px pitch would push the
    last two rows out of the panel on the page, so the pitch follows the panel
    instead (10 pt text stays legible down to 14 px of leading). }
  Pitch := ClampF((R[1, 1] - R[0, 1] - 36) / 10, 14, 18);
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
  D.DrawText('CROP WINDOW', 13, RectV2(R[0, 0] + 16, R[0, 1] + 8, R[1, 0] - 14,
    R[0, 1] + 26), InkColor, False);

  { Fit the source outline into the panel, leaving room for two caption lines. }
  Inner := RectV2(R[0, 0] + 16, R[0, 1] + 30, R[1, 0] - 16, R[1, 1] - 36);
  K := Min((Inner[1, 0] - Inner[0, 0]) / FSource.Width,
    (Inner[1, 1] - Inner[0, 1]) / FSource.Height);
  SW := FSource.Width * K;
  SH := FSource.Height * K;
  SX0 := Inner[0, 0] + ((Inner[1, 0] - Inner[0, 0]) - SW) * 0.5;
  SY0 := Inner[0, 1] + ((Inner[1, 1] - Inner[0, 1]) - SH) * 0.5;

  { The map is the picture itself: a window drawn on a grey rectangle says
    nothing about which part of the photograph it is keeping. }
  if not GNoPic then
      D.DrawPicture(PictureRaster, RectV2(0, 0, FSource.Width, FSource.Height),
        RectV2(SX0, SY0, SX0 + SW, SY0 + SH), 1.0);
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

  D.DrawText(Format('crop window %.0f %% of width', [WW / SW * 100]), 10,
    RectV2(R[0, 0] + 16, R[1, 1] - 34, R[1, 0] - 14, R[1, 1] - 18),
    AmberColor, False);
  D.DrawText('amber: the COVER window', 10,
    RectV2(R[0, 0] + 16, R[1, 1] - 18, R[1, 0] - 14, R[1, 1] - 4), MutedColor,
    False);
end;

procedure TImageFitScene.DrawSourcePanel(D: TDrawEngine; const R: TDERect);
var
  Inner: TDERect;
  S2, S3: string;
begin
  Panel(D, R, C(0.045, 0.060, 0.082, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), AccentColor);
  D.DrawText('SOURCE PICTURE', 13, RectV2(R[0, 0] + 16, R[0, 1] + 8, R[1, 0] - 14,
    R[0, 1] + 26), InkColor, False);

  Inner := RectV2(R[0, 0] + 16, R[0, 1] + 30, R[1, 0] - 16, R[1, 1] - 58);
  DrawRasterFit(D, Inner, PictureRaster);

  { Three short lines instead of the source's one long one: the filename, its
    pixel size and the provenance each get their own row, because a 264 px
    panel at 10 pt cannot hold "_282_ImageFitLab_source.png  (built, saved)". }
  D.DrawText(Meta.FileBase + '_source.png', 10,
    RectV2(R[0, 0] + 16, R[1, 1] - 56, R[1, 0] - 14, R[1, 1] - 40),
    AccentColor, False);
  D.DrawText(Format('%d x %d px', [FSource.Width, FSource.Height]), 10,
    RectV2(R[0, 0] + 16, R[1, 1] - 40, R[1, 0] - 14, R[1, 1] - 24),
    InkColor, False);

  if FSourceFromFile then
      S2 := 'loaded from file'
  else if FSourceSaved then
      S2 := Format('built %.1f ms, saved', [FBuildMs])
  else
      S2 := Format('built %.1f ms', [FBuildMs]);
  S3 := S2;
  D.DrawText(S3, 10, RectV2(R[0, 0] + 16, R[1, 1] - 24, R[1, 0] - 14, R[1, 1] - 8),
    MutedColor, False);
end;

procedure TImageFitScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R, RowA, RowB, Cell, RTable, RMap, RSrc: TDERect;
  Focus, Zoom, Tile, CellW, BoxW, BoxH: Single;
  G: TGeometrySet;
  T: TPlacement;
  Clock: Double;
begin
  LoadOrBuildSource;

  GNoPic := HasArg('--no-pic');
  GOnePic := HasArg('--one-pic');

  Focus := ClampF(Ctx.LiveParam[0] / 100, 0, 1);
  Zoom := ClampF(Ctx.LiveParam[1] / 100, 1, 2);
  Tile := ClampF(Ctx.LiveParam[2] / 100, 0.5, 2);

  { The user's own values, before the animation touches them.  The report is
    stated against these, so a capture is reproducible whether or not the
    animation is running. }
  FLastFocus := Focus;
  FLastZoom := Zoom;
  FLastTile := Tile;

  { Only the COVER cell has a free parameter that changes what the picture looks
    like, so the animation slides its crop window and leaves the rest of the
    page alone. }
  if Ctx.LiveActive and (Ctx.Time > 0) then
      Focus := ClampF(Focus + 0.18 * Triangle(Ctx.Time * 0.22), 0, 1);

  FCellMs := 0;

  DrawHeader(D, Ctx, '_282  IMAGE FIT', 'IMAGE FIT LAB',
    'one photograph, four placements: what contain, cover, stretch and tile do to the same pixels');

  { The shared ContentRect is fixed at the 1600 page, so the live window would
    draw outside its own canvas; derive the strip from Ctx instead. }
  R := RectV2(62, 232, Ctx.Width - 62, Ctx.Height - 92);
  CellW := CellWidthFor(R[1, 0] - R[0, 0]);
  FrameSizeFor(CellW, BoxW, BoxH);

  { The top row is exactly as tall as a cell needs, capped so the reading strip
    below always survives: a narrow window would otherwise leave a band of empty
    panel under every caption. }
  RowA := RectV2(R[0, 0], R[0, 1], R[1, 0],
    R[0, 1] + Min(Round((R[1, 1] - R[0, 1]) * 0.72),
    Round(TITLE_H + BoxH + CAPTION_H + 10)));
  RowB := RectV2(R[0, 0], RowA[1, 1] + ROW_GUTTER, R[1, 0], R[1, 1]);

  { Geometry first: the cells, the table and the map all read one set of
    records, so a caption can never disagree with what was drawn. }
  for T := Low(TPlacement) to High(TPlacement) do
      G[T] := FitGeometry(T, BoxW, BoxH, Focus, Zoom, Tile, FSource.Width,
        FSource.Height);

  { Picture commands are queued and rasterised on flush, so the honest cost of
    the four cells is the flush that follows them.  The header is settled first,
    or its text would be charged to the cells. }
  D.Flush;
  Clock := PerfMs;
  for T := Low(TPlacement) to High(TPlacement) do
    begin
      Cell := RectV2(RowA[0, 0] + Ord(T) * (CellW + GUTTER), RowA[0, 1],
        RowA[0, 0] + Ord(T) * (CellW + GUTTER) + CellW, RowA[1, 1]);
      DrawCell(D, Cell, T, G[T]);
    end;
  D.Flush;
  FCellMs := PerfMs - Clock;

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
    'One source drawn through TDrawEngine.DrawPicture; only the source and destination rectangles differ per cell.');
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
  { CONTAIN spends the smaller ratio, COVER the larger one; both are exact, so a
    mismatch means the arithmetic is wrong, not the paint. }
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

  { The readings describe the 1600 x 900 capture page, which is also the page the
    frame files show.  A live window is narrower, so its own table prints its own
    frame size; saying which page the log is about removes the doubt. }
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

  { Which upload path the blits took.  A GL owned texture keeps its tiles, a
    plain raster does not (KB D6), so this line is the difference between the
    fast and the slow variant and has to be visible in the log, not assumed. }
  if FSourceTex <> nil then
      ALog.Add('adt:tex=gl')
  else
      ALog.Add('adt:tex=raster');

  if Ok and (FCellMs > 0) then
      ALog.Add('adt:state=ok')
  else
      ALog.Add('adt:state=incomplete');
end;

function NewImageFitScene: TDemoScene;
begin
  Result := TImageFitScene.Create;
end;

end.
