unit _297_AlphaTexGenScene;

{ Delphi 13 demo _297_AlphaTexGen, rebuilt for Lazarus 4.8 + FPC 3.2.2.

  The original is a console tool: it writes six 512x192 RGBA cards to disk and
  exits.  Rule 14 of the port says a console demo becomes a UI demo on the same
  theme, so this page does exactly what the tool does - builds the six cards - and
  then shows what the tool could only claim in its help text:

    01 CARD PLATE
       All six cards at once, three by two, each one a different photograph painted
       from arithmetic.  One of them is ringed and has a scan bar running down it;
       the selection cycles with the clock, so a capture is reproducible.
    02 ALPHA MASK
       The selected card's alpha channel on its own, white where the card is solid.
       The die cut in the top right corner is visible here as a notch, and that
       notch is the reason these cards exist: a shadow cast from this channel shows
       the cut, a shadow cast from a bounding box cannot.

  Two scan lines are drawn over the mask - a horizontal one through the middle and
  an anti-diagonal through the cut - and the readings count the alpha transitions
  along both.  A plateau with two edges and a diagonal that ends at zero is the
  proof that the silhouette is a rounded rectangle with one corner removed, and not
  a filled box.

  Assets, written beside the exe on first run and reusable afterwards:
    _297_AlphaTexGen_tex0.png .. _tex5.png
}

{$MODE DELPHI}{$H+}{$POINTERMATH ON}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  Z.DrawEngine, Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.AlphaCards;

const
  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_FRACTION = 0.615;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

  GRID_COLS = 3;
  GRID_GAP_X = 12;
  GRID_GAP_Y = 10;

  { One card per 1.6 seconds.  Time based, not frame based, so the same wall clock
    always yields the same selection. }
  PICK_PERIOD = 1.6;

type
  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

  TAlphaTexGenScene = class(TDemoScene)
  private
    Cards: array [0 .. CARD_KINDS - 1] of TMRaster;
    Stats: array [0 .. CARD_KINDS - 1] of TCardStats;
    Mask: TMRaster;
    MaskKind: Integer;

    BuildMs: Double;
    SavedCount: Integer;
    CacheHit: Boolean;
    CutProbe: Integer;
    Pick: Integer;
    PickName: string;
    Cols: Integer;
    ScanSpeed: Single;
    RowTransitions: Integer;
    DiagTransitions: Integer;
    RowLast: Integer;
    DiagLast: Integer;
    SolidPx: Integer;
    FeatherPx: Integer;

    procedure EnsureCards;
    procedure EnsureMask(const AKind: Integer);
    procedure BuildMask(const AKind: Integer);
    procedure MeasureMask;
    procedure DrawPlate(D: TDrawEngine; const Rc: TDERect; const ATime: Double);
    procedure DrawMask(D: TDrawEngine; const Rc: TDERect);
    procedure DrawCards(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewAlphaTexGenScene: TDemoScene;

implementation

{ ------------------------------ small helpers ------------------------------ }

function FitsText(D: TDrawEngine; const S: string; const ASize,
  AMaxW: Single): Boolean;
begin
  Result := (S = '') or (D.GetTextSize(S, ASize)[0] * 1.20 <= AMaxW);
end;

function CaptionFor(D: TDrawEngine; const ALong, AShort: string;
  const AMaxW: Single): string;
begin
  if FitsText(D, ALong, 10, AMaxW) then
      Result := ALong
  else
      Result := AShort;
end;

function ColumnRect(const R: TDERect; const AIndex, ACount: Integer;
  const AGutter: Single): TDERect;
var
  W: Single;
begin
  W := (R[1, 0] - R[0, 0] - (ACount - 1) * AGutter) / ACount;
  Result := RectV2(R[0, 0] + AIndex * (W + AGutter), R[0, 1],
    R[0, 0] + AIndex * (W + AGutter) + W, R[1, 1]);
end;

function LayoutOf(const AW, AH: Integer): TPageLayout;
var
  Top, StageW: Single;
begin
  Result.Content := RectV2(62, 218, AW - 62, AH - 74);
  Top := Round((Result.Content[1, 1] - Result.Content[0, 1]) * 0.70);
  StageW := (Result.Content[1, 0] - Result.Content[0, 0] - GUTTER) *
    STAGE_FRACTION;
  Result.StageCell := RectV2(Result.Content[0, 0], Result.Content[0, 1],
    Result.Content[0, 0] + StageW, Result.Content[0, 1] + Top);
  Result.SignalCell := RectV2(Result.StageCell[1, 0] + GUTTER,
    Result.Content[0, 1], Result.Content[1, 0], Result.Content[0, 1] + Top);
  Result.CardRow := RectV2(Result.Content[0, 0], Result.StageCell[1, 1] + GUTTER,
    Result.Content[1, 0], Result.Content[1, 1]);
end;

function CellBoxOf(const R: TDERect): TDERect;
begin
  Result := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);
end;

procedure CellChrome(D: TDrawEngine; const R: TDERect; Accent: TDEColor;
  const ANum, ATitle, ANote, ANoteShort: string);
var
  Box: TDERect;
  Note: string;
begin
  Box := CellBoxOf(R);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[1, 0], R[1, 1]), PanelColor);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), Accent);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 40, ANum, 10, Accent);
  TextAt(D, R[0, 0] + 46, R[0, 1] + 9, R[1, 0] - R[0, 0] - 60, ATitle, 15,
    InkColor);
  Note := ANote;
  if not FitsText(D, Note, 10, R[1, 0] - R[0, 0] - 36) then
      Note := ANoteShort;
  TextAt(D, R[0, 0] + 18, R[0, 1] + 32, R[1, 0] - R[0, 0] - 36, Note, 10,
    MutedColor);
  D.FillBox(Box, C(0.020, 0.030, 0.050, 1));
  D.DrawBox(Box, C(0.20, 0.28, 0.40, 0.55), 1);
end;

{ Counts how many times the alpha crosses halfway while walking the samples. }
function CountEdges(const ASamples: array of Byte): Integer;
var
  I: Integer;
  WasIn: Boolean;
begin
  Result := 0;
  if Length(ASamples) = 0 then
      Exit;
  WasIn := ASamples[0] >= 128;
  for I := 1 to High(ASamples) do
    begin
      if (ASamples[I] >= 128) <> WasIn then
        begin
          Inc(Result);
          WasIn := ASamples[I] >= 128;
        end;
    end;
end;

{ ------------------------------- the scene -------------------------------- }

constructor TAlphaTexGenScene.Create;
var
  I: Integer;
begin
  Meta.FileBase := '_297_AlphaTexGen';
  Meta.Title := 'ALPHA CARDS';
  Meta.Subtitle :=
    'six photographs, one silhouette: a rounded card with the top right corner die cut';
  Meta.Description :=
    'arithmetic RGBA cards -> signed distance silhouette -> alpha channel shown on its own';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'HOLD', 0.4, 6.0, PICK_PERIOD, ' s');
  SetLiveParamSpec(1, 'SCAN', 0.1, 2.0, 0.55, ' /s');
  SetLiveParamSpec(2, 'GRID', 2, 3, GRID_COLS, ' cols');

  for I := 0 to CARD_KINDS - 1 do
      Cards[I] := TMRaster.Create;
  Mask := TMRaster.Create;
  MaskKind := -1;
  BuildMs := 0;
  SavedCount := 0;
  CacheHit := False;
  CutProbe := 0;
  Pick := 0;
  PickName := '';
  RowTransitions := 0;
  DiagTransitions := 0;
  RowLast := 255;
  DiagLast := 255;
  SolidPx := 0;
  FeatherPx := 0;
end;

destructor TAlphaTexGenScene.Destroy;
var
  I: Integer;
begin
  for I := 0 to CARD_KINDS - 1 do
      Cards[I].Free;
  Mask.Free;
  inherited;
end;

procedure TAlphaTexGenScene.EnsureCards;
var
  I: Integer;
  F: string;
  Saved: Integer;
  LoadedAll: Boolean;
begin
  if Cards[0].Width = CARD_W then
      Exit;
  { A capture has to be reproducible, so the six plates are written once beside the
    exe and read back afterwards when they are all there.  If any file is missing
    the whole set is rebuilt, so a half written folder cannot produce a mix of two
    generations of the silhouette. }
  Saved := 0;
  LoadedAll := True;
  for I := 0 to CARD_KINDS - 1 do
    begin
      F := ArtifactPath(Format('_tex%d.png', [I]));
      if not FileExists(F) then
        begin
          LoadedAll := False;
          Break;
        end;
    end;
  if LoadedAll then
    begin
      for I := 0 to CARD_KINDS - 1 do
        begin
          try
              Cards[I].LoadFromFile(ArtifactPath(Format('_tex%d.png', [I])));
          except
              LoadedAll := False;
          end;
          if Cards[I].Width <> CARD_W then
              LoadedAll := False;
        end;
    end;
  if not LoadedAll then
    begin
      BuildCardSet([Cards[0], Cards[1], Cards[2], Cards[3], Cards[4], Cards[5]]);
      for I := 0 to CARD_KINDS - 1 do
        begin
          try
            Cards[I].SaveToFile(ArtifactPath(Format('_tex%d.png', [I])));
            Inc(Saved);
          except
            { A read only folder must not stop the page from drawing. }
          end;
        end;
    end;
  SavedCount := Saved;
  CacheHit := LoadedAll;
  for I := 0 to CARD_KINDS - 1 do
      MeasureCard(Cards[I], Stats[I]);
  SolidPx := Stats[0].Solid;
  FeatherPx := Stats[0].Feather;
end;

{ The mask is the alpha channel alone: white where the card is solid, black where it
  is empty, opaque either way, so it can be stretched over the panel without the
  engine compositing it twice. }
procedure TAlphaTexGenScene.BuildMask(const AKind: Integer);
var
  X, Y, Al: Integer;
begin
  Mask.SetSize(CARD_W, CARD_H);
  for Y := 0 to CARD_H - 1 do
    for X := 0 to CARD_W - 1 do
      begin
        Al := Cards[AKind].PixelAlpha[X, Y];
        { RGB carries the coverage so the scan lines can be measured on the red
          channel, and A carries it too so an empty pixel lets the plate behind show
          through instead of painting a black rectangle over it. }
        Mask.Pixel[X, Y] := RColor(Al, Al, Al, Al);
      end;
  Mask.ReadyBits;
  MaskKind := AKind;
end;

procedure TAlphaTexGenScene.EnsureMask(const AKind: Integer);
begin
  if (MaskKind <> AKind) or (Mask.Width <> CARD_W) then
      BuildMask(AKind);
end;

procedure TAlphaTexGenScene.DrawPlate(D: TDrawEngine; const Rc: TDERect;
  const ATime: Double);
var
  Box: TDERect;
  I, Col, Row, Rows: Integer;
  CW, CH, Scale, W, H, X0, Y0, BlockH, BlockY: Single;
  Dest, Sour: TDERect;
  Scan, ScanY: Single;
begin
  CellChrome(D, Rc, AccentColor, '01', 'CARD PLATE',
    'six plates, one silhouette: only the painted content differs, the alpha is shared',
    'six plates, one shared silhouette');
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 120) or (Box[1, 1] - Box[0, 1] < 90) then
      Exit;

  Cols := EnsureRange(Cols, 2, 3);
  Rows := (CARD_KINDS + Cols - 1) div Cols;
  CW := ((Box[1, 0] - Box[0, 0]) - (Cols - 1) * GRID_GAP_X) / Cols;
  CH := ((Box[1, 1] - Box[0, 1]) - (Rows - 1) * GRID_GAP_Y) / Rows;
  Scale := Min(CW / CARD_W, CH / CARD_H);
  W := CARD_W * Scale;
  H := CARD_H * Scale;

  { The cards are usually width bound, so they are laid out as one block and the
    block is centred: giving every card its own tall slot leaves a band of dead air
    between the rows, which reads as a missing row. }
  BlockH := Rows * H + (Rows - 1) * GRID_GAP_Y;
  BlockY := Box[0, 1] + ((Box[1, 1] - Box[0, 1]) - BlockH) * 0.5;

  Sour := RectV2(0, 0, CARD_W, CARD_H);
  for I := 0 to CARD_KINDS - 1 do
    begin
      Col := I mod Cols;
      Row := I div Cols;
      X0 := Box[0, 0] + Col * (CW + GRID_GAP_X) + (CW - W) * 0.5;
      Y0 := BlockY + Row * (H + GRID_GAP_Y);
      Dest := RectV2(X0, Y0, X0 + W, Y0 + H);

      { A card never sits straight on the panel: a two pixel shelf under it keeps
        the bottom edge from dissolving into the dark. }
      D.FillBox(RectV2(X0 - 2, Y0 - 2, X0 + W + 2, Y0 + H + 2),
        C(0.10, 0.13, 0.18, 1));
      D.DrawPicture(Cards[I], Sour, Dest, 0, 1);

      if I = Pick then
        begin
          D.DrawBox(RectV2(X0 - 3, Y0 - 3, X0 + W + 3, Y0 + H + 3), AccentColor, 2);
          { A scan bar on the selected card: it says "this one is live" without a
            cursor, and it is a clock function so a capture is exact. }
          Scan := Frac(ATime * ScanSpeed);
          ScanY := Y0 + Scan * H;
          D.FillBox(RectV2(X0, ScanY - 1, X0 + W, ScanY + 1),
            C(0.55, 0.95, 1.00, 0.55));
        end
      else
          D.DrawBox(RectV2(X0 - 2, Y0 - 2, X0 + W + 2, Y0 + H + 2),
            C(0.18, 0.24, 0.33, 0.9), 1);

      TextAt(D, X0 + 4, Y0 + H - 16, W - 8, CardName(I), 9,
        C(0.92, 0.96, 1.00, 0.92));
    end;
end;

{ Walks the two scan lines across the mask and counts alpha edges.  Kept apart from
  the drawing so the report measures the same thing even when the cell is too small
  to paint. }
procedure TAlphaTexGenScene.MeasureMask;
var
  K, X, Y: Integer;
  V: array [0 .. 255] of Byte;
begin
  if Mask.Width <> CARD_W then
      Exit;
  for K := 0 to 255 do
      V[K] := Mask.PixelRed[K * 2, CARD_H div 2];
  RowTransitions := CountEdges(V);
  RowLast := V[255];
  { The alpha exactly on the cut line: the ramp is centred on zero distance, so a
    sample taken on it must be half covered.  This is what ties the magenta line in
    the picture to the pixels behind it. }
  CutProbe := Mask.PixelRed[479, 42];
  for K := 0 to 255 do
    begin
      X := K * 2;
      Y := CARD_H - 1 - Round(X * ((CARD_H - 1) / (CARD_W - 1)));
      V[K] := Mask.PixelRed[X, Y];
    end;
  DiagTransitions := CountEdges(V);
  DiagLast := V[255];
end;

procedure TAlphaTexGenScene.DrawMask(D: TDrawEngine; const Rc: TDERect);
var
  Box: TDERect;
  Scale, W, H, X0, Y0, RowY: Single;
  Dest, Sour: TDERect;
begin
  CellChrome(D, Rc, GreenColor, '02', 'ALPHA MASK',
    'the selected card with the colour thrown away: the notch is the die cut',
    'alpha only: the notch is the die cut');
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 100) or (Box[1, 1] - Box[0, 1] < 60) then
      Exit;

  Scale := Min((Box[1, 0] - Box[0, 0]) / CARD_W,
    (Box[1, 1] - Box[0, 1] - 18) / CARD_H);
  if Scale <= 0 then
      Exit;
  W := CARD_W * Scale;
  H := CARD_H * Scale;
  X0 := Box[0, 0] + ((Box[1, 0] - Box[0, 0]) - W) * 0.5;
  Y0 := Box[0, 1] + ((Box[1, 1] - Box[0, 1]) - H) * 0.5;

  Sour := RectV2(0, 0, CARD_W, CARD_H);
  Dest := RectV2(X0, Y0, X0 + W, Y0 + H);
  D.FillBox(Dest, C(0.085, 0.100, 0.130, 1));
  D.DrawPicture(Mask, Sour, Dest, 0, 1);

  { The cut, drawn where the geometry says it is: (447, 10) to (511, 74) on the
    plate.  If the picture and this line ever disagree, the alpha is lying. }
  D.DrawLine(Vec2(X0 + (CARD_W - 65) * Scale, Y0 + 10 * Scale),
    Vec2(X0 + (CARD_W - 1) * Scale, Y0 + 74 * Scale),
    C(1.00, 0.45, 0.70, 0.85), 1.5);

  { The two scan lines the readings walk. }
  RowY := Y0 + H * 0.5;
  D.DrawLine(Vec2(X0, RowY), Vec2(X0 + W, RowY), C(0.40, 0.90, 1.00, 0.75), 1);
  D.DrawLine(Vec2(X0, Y0 + H), Vec2(X0 + W, Y0),
    C(1.00, 0.75, 0.30, 0.70), 1);

  { A tiny legend, in the cell rather than in the footer, because the colours are
    meaningless without it. }
  TextAt(D, X0, Y0 + H + 2, W, 'cyan: row 96      amber: anti diagonal',
    9, MutedColor);

  MeasureMask;
end;

procedure TAlphaTexGenScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardH, Pitch, Y: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  Labels[0] := 'CARDS';
  Values[0] := Format('%d', [CARD_KINDS]);
  if CacheHit then
      Notes[0] := Format('cached, %.0f ms to load', [BuildMs])
  else
      Notes[0] := Format('built in %.0f ms, %d written', [BuildMs, SavedCount]);
  Accents[0] := AccentColor;

  Labels[1] := 'PLATE';
  Values[1] := Format('%d x %d', [CARD_W, CARD_H]);
  Notes[1] := 'straight alpha, one pixel feather';
  Accents[1] := GreenColor;

  Labels[2] := 'DIE CUT';
  Values[2] := Format('%d px', [Stats[Pick].CutPixels]);
  Notes[2] := Format('reaches x=%d, y=%d', [Stats[Pick].CutX1,
    Stats[Pick].CutY1]);
  Accents[2] := AmberColor;

  Labels[3] := 'ALPHA EDGE';
  Values[3] := Format('%d px', [FeatherPx]);
  Notes[3] := Format('solid %d px, same on all six', [SolidPx]);
  Accents[3] := PinkColor;

  { StatCard needs about 76 px; below that the value would be printed outside its
    own card, so the row degrades to one metric per line. }
  CardH := Rc[1, 1] - Rc[0, 1];
  if CardH < 76 then
    begin
      Pitch := (CardH - 4) / 4;
      if Pitch < 20 then
          Exit;
      for K := 0 to 3 do
        begin
          Y := Rc[0, 1] + 2 + K * Pitch;
          TextAt(D, Rc[0, 0] + 44, Y, 200, Labels[K], 9, MutedColor);
          TextAt(D, Rc[0, 0] + 150, Y - 1, 150, Values[K], 10, InkColor);
          TextAt(D, Rc[0, 0] + 300, Y + 1, Rc[1, 0] - Rc[0, 0] - 310, Notes[K],
            8.5, Accents[K]);
        end;
      Exit;
    end;
  for K := 0 to 3 do
      StatCard(D, ColumnRect(Rc, K, 4, CARD_GUTTER), Labels[K], Values[K],
        Notes[K], Accents[K]);
end;

{ ------------------------------- the verdict ------------------------------ }

function TAlphaTexGenScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  I, Base: Integer;
  Same: Boolean;
begin
  Ok := True;
  ALog.Add(Format('tex:build ms=%.1f written=%d cached=%s', [BuildMs, SavedCount,
    BoolToStr(CacheHit, True)]));
  ALog.Add(Format('tex:plate w=%d h=%d cards=%d', [CARD_W, CARD_H, CARD_KINDS]));

  Base := Stats[0].Ink;
  Same := True;
  for I := 0 to CARD_KINDS - 1 do
    begin
      ALog.Add(Format('tex:ink k=%d px=%d solid=%d feather=%d', [I,
        Stats[I].Ink, Stats[I].Solid, Stats[I].Feather]));
      if Stats[I].Ink <> Base then
          Same := False;
    end;
  ALog.Add(Format('tex:alpha min=%d max=%d solid=%d feather=%d', [
    Stats[0].MinAlpha, Stats[0].MaxAlpha, SolidPx, FeatherPx]));
  ALog.Add(Format('tex:cut px=%d bbox=(%d,%d) probe=%d', [Stats[Pick].CutPixels,
    Stats[Pick].CutX1, Stats[Pick].CutY1, CutProbe]));
  ALog.Add(Format('tex:edge row=%d last=%d diag=%d last=%d',
    [RowTransitions, RowLast, DiagTransitions, DiagLast]));
  ALog.Add(Format('tex:pick k=%d name=%s', [Pick, PickName]));

  if Base < 70000 then
    begin
      ALog.Add(Format('tex:fail the silhouette only covers %d px', [Base]));
      Ok := False;
    end;
  if not Same then
    begin
      ALog.Add('tex:fail the six alphas disagree, the silhouette is not shared');
      Ok := False;
    end;
  if SolidPx + FeatherPx >= CARD_W * CARD_H then
    begin
      ALog.Add('tex:fail every pixel is inside the card, there is no outline');
      Ok := False;
    end;
  if FeatherPx < 400 then
    begin
      ALog.Add(Format('tex:fail only %d feathered pixels, the edge is hard',
        [FeatherPx]));
      Ok := False;
    end;
  if (Stats[Pick].CutPixels < 800) or (Stats[Pick].CutPixels > 3000) then
    begin
      ALog.Add(Format('tex:fail the die cut measures %d px', [Stats[Pick].CutPixels]));
      Ok := False;
    end;
  if (Stats[Pick].CutX1 < CARD_W - CARD_RADIUS - 4) then
    begin
      { The corner radius clips the tip of the cut, so the cut stops a radius short
        of the right edge.  Any further than that and the cut is not in the corner
        at all. }
      ALog.Add(Format('tex:fail the die cut stops at x=%d, short of the corner',
        [Stats[Pick].CutX1]));
      Ok := False;
    end;
  if Stats[Pick].CutY1 > CARD_RADIUS + 40 then
    begin
      ALog.Add(Format('tex:fail the die cut reaches y=%d, that is not a corner',
        [Stats[Pick].CutY1]));
      Ok := False;
    end;
  if (RowTransitions <> 2) or (RowLast <> 0) then
    begin
      ALog.Add(Format('tex:fail the middle row has %d edges and ends at alpha %d',
        [RowTransitions, RowLast]));
      Ok := False;
    end;
  if (CutProbe < 60) or (CutProbe > 200) then
    begin
      ALog.Add(Format('tex:fail the alpha on the cut line reads %d, the line and the ' +
        'pixels disagree', [CutProbe]));
      Ok := False;
    end;
  if (DiagTransitions <> 2) or (DiagLast <> 0) then
    begin
      ALog.Add(Format('tex:fail the diagonal has %d edges and ends at alpha %d',
        [DiagTransitions, DiagLast]));
      Ok := False;
    end;

  if Ok then
      ALog.Add('tex:state=ok')
  else
      ALog.Add('tex:state=fail');

  Result := Ok;
end;

procedure TAlphaTexGenScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  T0: Double;
  Hold: Single;
begin
  { Timed only on the frame that actually builds the plates.  Timing it every frame
    and reporting the last value would always print zero, because after the first
    frame the cards come from the cache and the call is a two field test. }
  if Cards[0].Width <> CARD_W then
    begin
      T0 := PerfMs;
      EnsureCards;
      BuildMs := PerfMs - T0;
    end
  else
      EnsureCards;

  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Hold := EnsureRange(Ctx.LiveParam[0], 0.2, 20);
  ScanSpeed := EnsureRange(Ctx.LiveParam[1], 0.05, 5);
  Cols := Round(EnsureRange(Ctx.LiveParam[2], 2, 3));
  Pick := Trunc(Ctx.Time / Hold);
  Pick := Abs(Pick) mod CARD_KINDS;
  PickName := CardName(Pick);
  EnsureMask(Pick);

  DrawHeader(D, Ctx, '297 ALPHA', 'ALPHA CARDS',
    'six photographs, one silhouette: a rounded card with the top right corner die cut');
  DrawPlate(D, Lay.StageCell, Ctx.Time);
  DrawMask(D, Lay.SignalCell);
  DrawCards(D, Lay.CardRow);

  DrawFooter(D, Ctx,
    'the shadow demo blurs this alpha, so the corner cut survives the blur and a bounding box would not');
end;

procedure TAlphaTexGenScene.Report(const ALog: TStrings);
begin
  EnsureCards;
  if PickName = '' then
      PickName := CardName(Pick);
  EnsureMask(Pick);
  MeasureMask;
  CheckReadings(ALog);
end;

function NewAlphaTexGenScene: TDemoScene;
begin
  Result := TAlphaTexGenScene.Create;
end;

end.
