unit _257_TextMatrixScene;

{
  Render_Demo 257 - Text Matrix: the scene.

  Ported from S:\Render_Demo\_257_TextMatrix\_257_TextMatrixFrm.pas
  (TDemoTextMatrix).

  A specimen sheet for every text path in Z.DrawEngine: screen text (left /
  centre / right anchored), a rotated text, Draw_BK_Text, capture-shadow, the
  segmented |color(),s:| grammar with per-segment R4 boxes, DrawTextInScene under
  a scaled camera, and DrawTextPackingInScene.

  Port note on layout.  The source pinned five cards to 1600 px coordinates
  (three across, two under).  Card contents are written here relative to each
  card rect, so the sheet keeps three cards across on the 1600 page and folds
  into two columns in the windowed build (where the page is 1240 px wide) without
  any text leaving its card.  Font sizes are unchanged - that is the point of the
  demo, so shrinking the page was not an option.

  Live parameters: ROTATE, ZOOM, SHADOW.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoTextMatrix = class(TDemoScene)
  private
    FSegInfo: TDSegmentionText_Draw_Info;
    FDrawMs: Double;
    procedure DrawCard(D: TDrawEngine; const R: TDERect; Accent: TDEColor);
    procedure DrawScreenCalls(D: TDrawEngine; const R: TDERect;
      Angle, Shadow: Single);
    procedure DrawAnchors(D: TDrawEngine; const R: TDERect);
    procedure DrawSegmented(D: TDrawEngine; const R: TDERect);
    procedure DrawSceneText(D: TDrawEngine; const R: TDERect; Zoom: Single);
    procedure DrawPacking(D: TDrawEngine; const R: TDERect);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewTextMatrixScene: TDemoScene;

implementation

{ The segmented sample: |key:value,...| prefix sets the style of the run that
  follows it, |id:7| tags one run so the demo can box it afterwards. }
const
  SEG_SAMPLE =
    '|s:30|EXPRESSION||' + #13#10 +
    '|color(0.2,0.8,0.95),s:18|DrawText||' +
    '|color(0.52,0.58,0.66),s:13|  / grammar / segments||' + #13#10 +
    '|bk(0.05,0.10,0.16,0.95),s:15| background ||' +
    '|box(0.4,1,0.7),l:1,id:7,s:20| boxed 7 ||' + #13#10 +
    '|color(1,0.72,0.25),s:16|numbers 42 24 16|| ' +
    '|color(0.46,0.94,0.62),s:22|green||' + #13#10 +
    '|color(0.62,0.45,1.0),s:14|violet / alpha||' + #13#10 +
    '|color(0.95,0.97,1,1),s:12|size / color / bk / box / id||';

constructor TDemoTextMatrix.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '41_text_matrix';
  Meta.Title := 'Text Matrix';
  Meta.Subtitle := 'Screen text, anchors, segmented expressions, scene text and packing';
  Meta.Description := 'Every text path available in Z.DrawEngine, shown in one specimen sheet.';
  FSegInfo := TDSegmentionText_Draw_Info.Create;
  inherited Create(Meta);
  SetLiveParamSpec(0, 'ROTATE', 0.0, 60.0, 14.0, ' deg');
  SetLiveParamSpec(1, 'ZOOM', 0.80, 1.80, 1.35, ' x');
  SetLiveParamSpec(2, 'SHADOW', 0.0, 1.50, 1.0, ' x');
end;

destructor TDemoTextMatrix.Destroy;
begin
  FSegInfo.Free;
  inherited Destroy;
end;

procedure TDemoTextMatrix.DrawCard(D: TDrawEngine; const R: TDERect; Accent: TDEColor);
begin
  Panel(D, R, C(0.050, 0.068, 0.094, 1.0), C(0.20, 0.30, 0.42, 0.55), 1);
  { Coloured spine: the five cards are told apart at a glance. }
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[1, 1]), Accent);
end;

procedure TDemoTextMatrix.DrawScreenCalls(D: TDrawEngine; const R: TDERect;
  Angle, Shadow: Single);
var
  X, Y, W, H, CW, Split, BkY: Single;
  R4: TV2Rect4;
begin
  X := R[0, 0];
  Y := R[0, 1];
  W := R[1, 0] - X;
  H := R[1, 1] - Y;
  CW := W - 40;

  D.DrawText('01 / SCREEN CALLS', 13, RectV2(X + 20, Y + 10, X + 260, Y + 26),
    MutedColor, False);
  D.DrawText('SCREEN POINT', 10, RectV2(X + 20, Y + 32, X + 200, Y + 44),
    MutedColor, False);
  { A 22 pt glyph is about 28 px tall and is laid out with its bottom on the rect
    bottom, so the head line needs 6 px more headroom than its nominal size
    suggests; the first attempt put the 9 pt caption on top of the P. }
  D.DrawText('LEFT TOP', 22, RectV2(X + 20, Y + 40, X + W - 20, Y + 70),
    InkColor, False);

  { Text lays out from the rect bottom, so every label rect has to end a full
    line above the block below it: at 20 px of clearance the CENTERED box bracket
    cut through the caption. }
  D.DrawText('CENTER + RETURNED TV2R4', 10, RectV2(X + 20, Y + 74, X + W - 20, Y + 86),
    MutedColor, False);
  R4 := D.DrawText('CENTERED', 30, RectV2(X + 20, Y + 92, X + 20 + CW, Y + 152),
    InkColor, True);
  D.DrawCorner(R4, C(0.35, 0.86, 1.0, 0.70), 12, 1);

  D.DrawText_R(Format('ROTATE %.0f / CENTRE AXIS', [Angle]), 10,
    RectV2(X + W - 216, Y + 164, X + W - 20, Y + 176), MutedColor, False);
  R4 := D.DrawText(Format('ROTATE %.0f', [Angle]), 20,
    RectV2(X + 20, Y + 180, X + 20 + Min(CW, 368), Y + 226), AmberColor,
    False, Vec2(0.5, 0.5), Angle);
  D.DrawCorner(R4, C(1.0, 0.75, 0.30, 0.65), 12, 1);

  { The last two probes share a row anchored to the card bottom, so the block
    never leaves the card whatever height the sheet gives it. }
  BkY := H - 62;
  Split := Min(300, W * 0.55);
  D.DrawText('DRAW_BK_TEXT', 10, RectV2(X + 20, Y + BkY, X + 20 + Split - 10, Y + BkY + 12),
    MutedColor, False);
  D.Draw_BK_Text('BACKGROUND', 16,
    RectV2(X + 20, Y + BkY + 16, X + 20 + Split - 20, Y + BkY + 48),
    InkColor, C(0.02, 0.08, 0.14, 0.95), False);

  D.DrawText('CAPTURE_SHADOW', 10, RectV2(X + 20 + Split, Y + BkY,
    X + W - 20, Y + BkY + 12), MutedColor, False);
  D.FillBox(RectV2(X + 16 + Split, Y + BkY + 22, X + 16 + Split + 162, Y + BkY + 54),
    C(0.24, 0.30, 0.38, 1.0));
  D.DrawBox(RectV2(X + 16 + Split, Y + BkY + 22, X + 16 + Split + 162, Y + BkY + 54),
    C(0.46, 0.58, 0.72, 0.70), 1);
  { Capture-shadow records every draw between Begin and End into an offset
    silhouette, so the shadow follows the glyph shape, not a blurred box. }
  D.BeginCaptureShadow(Vec2(4 * Shadow, 6 * Shadow), 0.90);
  D.DrawText('SHADOW', 18, RectV2(X + 20 + Split, Y + BkY + 25,
    X + W - 20, Y + BkY + 53), InkColor, False);
  D.EndCaptureShadow;
end;

procedure TDemoTextMatrix.DrawAnchors(D: TDrawEngine; const R: TDERect);
var
  X, Y, W, H, Mid, GuideTop, GuideBottom, T1, T2, T3: Single;
begin
  X := R[0, 0];
  Y := R[0, 1];
  W := R[1, 0] - X;
  H := R[1, 1] - Y;
  Mid := X + W * 0.5;

  { Rows follow the card height so the card works both in the 3-across sheet
    and in the shorter windowed column. }
  T1 := Y + 40;
  T2 := Y + Max(96.0, H * 0.40);
  T3 := Y + Max(150.0, H * 0.64);
  GuideTop := Y + 34;
  GuideBottom := T3 + 40;

  D.DrawText('02 / ANCHORS', 13, RectV2(X + 20, Y + 10, X + 260, Y + 26),
    MutedColor, False);
  D.DrawLine(Vec2(X + 20, GuideTop), Vec2(X + W - 20, GuideTop),
    C(0.25, 0.36, 0.48, 0.55), 1);
  D.DrawLine(Vec2(X + 20, GuideTop), Vec2(X + 20, GuideBottom),
    C(0.25, 0.36, 0.48, 0.45), 1);
  D.DrawLine(Vec2(Mid, GuideTop), Vec2(Mid, GuideBottom),
    C(0.25, 0.36, 0.48, 0.30), 1);
  D.DrawLine(Vec2(X + W - 20, GuideTop), Vec2(X + W - 20, GuideBottom),
    C(0.25, 0.36, 0.48, 0.45), 1);

  D.DrawText('L', 10, RectV2(X + 20, T1 - 12, X + 40, T1 + 2), AccentColor, False);
  D.DrawText_L('LEFT ANCHOR', 18, RectV2(X + 26, T1, X + W - 20, T1 + 38),
    InkColor, False);
  D.DrawText('C', 10, RectV2(Mid, T2 - 22, Mid + 20, T2 - 8), GreenColor, False);
  D.DrawText('CENTER ANCHOR', 18, RectV2(X + 26, T2, X + W - 20, T2 + 38),
    InkColor, True);
  D.DrawText('R', 10, RectV2(Mid, T3 - 22, Mid + 20, T3 - 8), AmberColor, False);
  D.DrawText_R('RIGHT ANCHOR', 18, RectV2(Mid + 4, T3, X + W - 20, T3 + 38),
    InkColor, False);
  D.DrawText('DrawText_L / DrawText / DrawText_R', 10,
    RectV2(X + 20, Y + H - 26, X + W - 20, Y + H - 8), MutedColor, False);
end;

procedure TDemoTextMatrix.DrawSegmented(D: TDrawEngine; const R: TDERect);
var
  X, Y, W, H: Single;
  R4: TV2Rect4;
begin
  X := R[0, 0];
  Y := R[0, 1];
  W := R[1, 0] - X;
  H := R[1, 1] - Y;

  D.DrawText('03 / SEGMENTED EXPRESSION', 13, RectV2(X + 20, Y + 10, X + 340, Y + 26),
    MutedColor, False);

  FSegInfo.Clear;
  R4 := D.DrawText_L(SEG_SAMPLE, 12,
    RectV2(X + 20, Y + 34, X + W - 20, Y + H - 34), InkColor,
    False, Vec2(0.5, 0.5), 0, FSegInfo);
  D.DrawCorner(R4, C(0.95, 0.72, 0.30, 0.35), 10, 1);

  { id:7 marks the run " boxed 7 " - find it by id and box exactly that rect. }
  if FSegInfo.Num > 0 then
    with FSegInfo.Repeat_ do
      repeat
        if (queue^.Data.ID = 7) and (queue^.Data.R4.Area > 0) then
            D.DrawCorner(queue^.Data.R4, C(1.0, 0.76, 0.28, 0.95), 12, 2);
      until not Next;

  D.DrawText('Seg_Info -> TDSegmentionText_Draw_ / R4: TV2R4', 9,
    RectV2(X + 20, Y + H - 26, X + W - 20, Y + H - 10), MutedColor, False);
end;

procedure TDemoTextMatrix.DrawSceneText(D: TDrawEngine; const R: TDERect; Zoom: Single);
var
  X, Y, W, H, Step, SX, SY, Sc: Single;
  Panel_, TextR: TDERect;
begin
  X := R[0, 0];
  Y := R[0, 1];
  W := R[1, 0] - X;
  H := R[1, 1] - Y;

  D.DrawText('04 / SCENE TEXT + CAMERA', 13, RectV2(X + 20, Y + 8, X + 360, Y + 24),
    MutedColor, False);

  { Everything inside this panel is scene space: the camera below is what makes
    the text bigger, not a bigger font size. }
  D.ScaleCamera(Zoom);
  Sc := D.Scale;
  Panel_ := D.ScreenToScene(RectV2(X + 22, Y + 32, X + W - 22, Y + H - 10));
  D.FillBoxInScene(Panel_, C(0.025, 0.060, 0.100, 0.82));
  D.DrawBoxInScene(Panel_, C(0.26, 0.56, 0.78, 0.75), 1);

  Step := 42 / Sc;
  SX := Panel_[0, 0];
  while SX < Panel_[1, 0] do
    begin
      D.DrawLineInScene(Vec2(SX, Panel_[0, 1]), Vec2(SX, Panel_[1, 1]),
        C(0.24, 0.54, 0.72, 0.16), 1);
      SX := SX + Step;
    end;
  SY := Panel_[0, 1];
  while SY < Panel_[1, 1] do
    begin
      D.DrawLineInScene(Vec2(Panel_[0, 0], SY), Vec2(Panel_[1, 0], SY),
        C(0.24, 0.54, 0.72, 0.16), 1);
      SY := SY + Step;
    end;

  TextR := RectV2(Panel_[0, 0] + 18 / Sc, Panel_[0, 1] + 12 / Sc,
    Panel_[1, 0] - 18 / Sc, Panel_[0, 1] + 60 / Sc);
  D.DrawTextInScene('SCENE TEXT', 30 / Sc, TextR, C(0.58, 0.88, 1.0, 1.0), True);
  { Short cards keep the headline only; the caption would not fit. }
  if H >= 126 then
    begin
      TextR := RectV2(Panel_[0, 0] + 20 / Sc, Panel_[0, 1] + 66 / Sc,
        Panel_[1, 0] - 20 / Sc, Panel_[0, 1] + 90 / Sc);
      D.DrawTextInScene(Format('CAMERA %.2fx / DrawTextInScene', [Sc]), 12 / Sc, TextR,
        C(0.74, 0.88, 1.0, 0.92), True);
    end;
  D.DrawCornerInScene(Panel_, C(0.40, 0.78, 1.0, 0.50), 12, 1);
  D.ResetCamera;
end;

procedure TDemoTextMatrix.DrawPacking(D: TDrawEngine; const R: TDERect);
var
  X, Y, W, H: Single;
  Words: TArrayPascalString;
  Box: TDERect;
  Siz: TVec2;
  InfoY, LineH: Single;
begin
  X := R[0, 0];
  Y := R[0, 1];
  W := R[1, 0] - X;
  H := R[1, 1] - Y;

  D.DrawText('05 / PACKING', 13, RectV2(X + 20, Y + 10, X + 150, Y + 26),
    MutedColor, False);

  SetLength(Words, 4);
  Words[0] := 'DrawText';
  Words[1] := 'DrawText_L';
  Words[2] := 'DrawText_R';
  Words[3] := 'DrawTextInScene';

  { Packing runs through DrawTextInScene, so the camera must be identity here. }
  Box := D.DrawTextPackingInScene(Words, C(0.86, 0.93, 1.0, 1.0), 12, 5,
    Vec2(X + 20, Y + 24), False);
  D.DrawBox(Box, C(0.36, 0.52, 0.70, 0.65), 1);

  Siz := D.GetTextSize('MEASURE 24', 24);
  LineH := Box[1, 1] - Box[0, 1];
  { Short cards get the measurements folded into the title row; taller cards get
    two plain lines under the box. }
  if Y + 30 + LineH + 40 <= R[1, 1] then
    begin
      InfoY := Box[1, 1] + 6;
      D.DrawText(Format('MEASURE 24 -> %.1f x %.1f px', [Siz[0], Siz[1]]), 12,
        RectV2(X + 20, InfoY, X + W - 20, InfoY + 16), AccentColor, False);
      InfoY := InfoY + 18;
      D.DrawText('DrawText returns TV2R4 / Seg_Info holds every R4', 12,
        RectV2(X + 20, InfoY, X + W - 20, InfoY + 16), C(1.0, 0.78, 0.34, 0.95), False);
    end
  else
    D.DrawText_R(Format('measure %.0fx%.0f', [Siz[0], Siz[1]]), 12,
      RectV2(X + 160, Y + 10, X + W - 20, Y + 26),
      C(1.0, 0.78, 0.34, 0.95), False);
end;

procedure TDemoTextMatrix.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  C1, C2, C3, B1, B2: TDERect;
  T, Angle, Zoom, Shadow, Wd, ColW, HalfW, Top, Bottom: Single;
  Watch: Double;
begin
  Watch := PerfMs;
  T := Ctx.Time;
  Angle := Ctx.LiveParam[0] + Sin(T * 0.45) * 4.0;
  Zoom := Ctx.LiveParam[1] * (1.0 + Sin(T * 0.35) * 0.05);
  Shadow := Ctx.LiveParam[2];

  D.ResetCamera;
  DrawHeader(D, Ctx, '41', 'Text Matrix',
    'Screen text, anchors, segmented expressions, scene text and packing');

  Wd := Ctx.Width - 124;
  Top := 230;
  Bottom := Ctx.Height - 92;

  if Wd >= 1400 then
    begin
      { Wide page: the source's own 3 across + 2 under arrangement. }
      ColW := (Wd - 32) / 3;
      C1 := RectV2(62, Top, 62 + ColW, 548);
      C2 := RectV2(C1[1, 0] + 16, Top, C1[1, 0] + 16 + ColW, 548);
      C3 := RectV2(C2[1, 0] + 16, Top, Ctx.Width - 62, 548);
      HalfW := (Wd - 16) / 2;
      B1 := RectV2(62, 560, 62 + HalfW, Bottom);
      B2 := RectV2(B1[1, 0] + 16, 560, Ctx.Width - 62, Bottom);
    end
  else
    begin
      { Windowed page: two columns.  The left column carries the screen calls,
        which need 288 px for four stacked blocks, then the scene-text sample and
        the packing sample; the right column is the anchors card over the
        segmented specimen, which wants the full height.  The heights are the
        minimum each painter needs - a shorter scene-text card clipped its own
        headline against the card above. }
      ColW := (Wd - 16) / 2;
      C1 := RectV2(62, Top, 62 + ColW, Top + 288);
      B1 := RectV2(62, Top + 300, 62 + ColW, Top + 432);
      B2 := RectV2(62, Top + 444, 62 + ColW, Bottom);
      C2 := RectV2(C1[1, 0] + 16, Top, Ctx.Width - 62, Top + 240);
      C3 := RectV2(C1[1, 0] + 16, Top + 252, Ctx.Width - 62, Bottom);
    end;

  DrawCard(D, C1, AccentColor);
  DrawCard(D, C2, GreenColor);
  DrawCard(D, C3, AmberColor);
  DrawCard(D, B1, VioletColor);
  DrawCard(D, B2, PinkColor);

  DrawScreenCalls(D, C1, Angle, Shadow);
  DrawAnchors(D, C2);
  DrawSegmented(D, C3);
  DrawSceneText(D, B1, Zoom);
  DrawPacking(D, B2);

  FDrawMs := PerfMs - Watch;

  DrawFooter(D, Ctx, 'LIVE TEXT: rotate / zoom / shadow');
end;

procedure TDemoTextMatrix.Report(const ALog: TStrings);
begin
  ALog.Add(Format('textmatrix: cards=5 segments=%d queue_ms=%.2f',
    [FSegInfo.Num, FDrawMs]));
end;

function NewTextMatrixScene: TDemoScene;
begin
  Result := TDemoTextMatrix.Create;
end;

end.
