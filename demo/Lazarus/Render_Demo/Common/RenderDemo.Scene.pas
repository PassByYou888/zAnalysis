unit RenderDemo.Scene;

{
  Shared scene contract for the Render_Demo port (S:\Render_Demo -> Lazarus/FPC).

  Why this unit exists
  --------------------
  The Delphi suite folds one copy of the same scaffolding into every demo unit:
  the scene base class (TDemoScene), the live-parameter descriptors, and the
  chrome helpers (palette, Panel, TextAt, DrawHeader, StatCard, ...).  That code
  is pure Z.DrawEngine and never touches FMX, so it is lifted here verbatim in
  behaviour instead of being copied 58 times.

  What is deliberately identical to the Delphi source
  ---------------------------------------------------
    * DEMO_WIDTH / DEMO_HEIGHT (1600 x 900 authoring space)
    * PHASE_PERIOD (0.90 s between capture phases, used by the host)
    * every palette entry, font size, padding and stroke width
    * the signature of every helper, so a scene unit ports by changing only its
      uses clause and its host references

  What changed
  ------------
    * the footer/backend caption says "OPENGL" instead of "FMX": the port really
      presents through Z.DrawEngine.LCL.OpenGL, and a demo that names the wrong
      backend is a lie in the product.
    * TStopwatch does not exist in FPC; the host owns the clock, not the scene.

  Nothing here draws a window, so it compiles without LCL.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  { for CanvasLabel / CanvasWord: the page must name the backend that is really
    presenting it, and both paths exist for every demo now. }
  RenderDemo.Kit;

const
  { Authoring resolution shared by every ported scene.

    D50 remains open, but the 1:1 pilot of 2026-12-11 says the design box is not
    what softens the type: rendering this page at 1600x900 and resampling it to
    the 1516x852 surface *raises* edge contrast (hardEdge 48.8 -> 52.2 % over a
    text tile, mean step 67.6 -> 69.5), so matching the surface would not buy
    sharpness and the 100+ page re-layout is not justified by it.  See README
    section 44. }
  DEMO_WIDTH = 1600;
  DEMO_HEIGHT = 900;

  { Seconds between two captured phases of an --auto run. }
  PHASE_PERIOD = 0.90;

type
  { One scene descriptor.  Kept verbatim from the demo suite so the port stays
    comparable with the original. }
  TDemoMeta = record
    FileBase: string;
    Title: string;
    Subtitle: string;
    Description: string;
  end;

  { A live parameter exposed by a scene: display name, range, default, suffix. }
  TDemoLiveParam = record
    Name: string;
    Min: Single;
    Max: Single;
    Default: Single;
    Suffix: string;
  end;

  { Everything a scene needs for one frame.  Output handling was dropped: the
    ported demo writes its own files through the host, never through the scene. }
  TDemoContext = record
    Width: Integer;
    Height: Integer;
    Time: Double;
    SceneIndex: Integer;
    SceneCount: Integer;
    LiveParam: array [0 .. 2] of Single;
    LiveActive: Boolean;
  end;

  { Base class for a portable scene.  Concrete scenes implement Render, and may
    override Report to publish the numbers they measured (the host writes them
    into the run log, which is what makes an unattended run verifiable). }
  TDemoScene = class
  public
    Meta: TDemoMeta;
    LiveParamCount: Integer;
    LiveParams: array [0 .. 2] of TDemoLiveParam;
    constructor Create(const AMeta: TDemoMeta);
    procedure SetLiveParamSpec(AIndex: Integer; const AName: string;
      AMin, AMax, ADefault: Single; const ASuffix: string = '');
    { Number of distinct animation phases the scene cycles through.  0 means
      "not phase based"; the host then reports the raw phase index. }
    function PhaseCount: Integer; virtual;
    { Appends human readable measurements to ALog. }
    procedure Report(const ALog: TStrings); virtual;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); virtual; abstract;
  end;

{ ------------------------------- palette ---------------------------------- }

function C(r, g, b, a: Single): TDEColor;
function BgColor: TDEColor;
function PanelColor: TDEColor;
function InkColor: TDEColor;
function MutedColor: TDEColor;
function AccentColor: TDEColor;
function GreenColor: TDEColor;
function AmberColor: TDEColor;
function PinkColor: TDEColor;
function VioletColor: TDEColor;

{ ---------------------------- chrome helpers ------------------------------ }

procedure Panel(D: TDrawEngine; const R: TDERect; Fill, Stroke: TDEColor;
  LineWidth: Single = 1.0);
procedure TextAt(D: TDrawEngine; X, Y, MaxWidth: Single; const S: string;
  Size: Single; Color: TDEColor);
procedure TextCenter(D: TDrawEngine; const R: TDERect; const S: string;
  Size: Single; Color: TDEColor);
procedure Eyebrow(D: TDrawEngine; X, Y: Single; const S: string;
  Color: TDEColor);
procedure Tag(D: TDrawEngine; X, Y, W: Single; const S: string;
  Color: TDEColor);
procedure DrawGrid(D: TDrawEngine; const R: TDERect; Step: Single;
  Color: TDEColor);
procedure DrawHeader(D: TDrawEngine; const Ctx: TDemoContext;
  const Code, Title, Subtitle: string);
procedure DrawFooter(D: TDrawEngine; const Ctx: TDemoContext; const Note: string);
function ContentRect: TDERect;
procedure StatCard(D: TDrawEngine; const R: TDERect;
  const LabelText, ValueText, NoteText: string; Accent: TDEColor);

implementation

var
  { Footer note shortening, cached: the source note and the text that fits.  A
    scene keeps one note for its whole life, so the measurement runs once rather
    than once per frame. }
  GFooterNoteSrc: string = '';
  GFooterNoteFit: string = '';

const
  { U+2026, the single character ellipsis.  Written as bytes because the ported
    units stay source encoded in plain ASCII. }
  ELLIPSIS = #$E2#$80#$A6;

{ ------------------------------- palette ---------------------------------- }

function C(r, g, b, a: Single): TDEColor;
begin
  Result := DEColor(r, g, b, a);
end;

function BgColor: TDEColor;
begin
  Result := C(0.0, 0.0, 0.0, 1.0);
end;

function PanelColor: TDEColor;
begin
  Result := C(0.060, 0.078, 0.105, 1.0);
end;

function InkColor: TDEColor;
begin
  Result := C(0.930, 0.950, 0.980, 1.0);
end;

function MutedColor: TDEColor;
begin
  Result := C(0.520, 0.575, 0.650, 1.0);
end;

function AccentColor: TDEColor;
begin
  Result := C(0.200, 0.800, 0.950, 1.0);
end;

function GreenColor: TDEColor;
begin
  Result := C(0.350, 0.930, 0.610, 1.0);
end;

function AmberColor: TDEColor;
begin
  Result := C(1.000, 0.720, 0.250, 1.0);
end;

function PinkColor: TDEColor;
begin
  Result := C(1.000, 0.360, 0.560, 1.0);
end;

function VioletColor: TDEColor;
begin
  Result := C(0.620, 0.450, 1.000, 1.0);
end;

{ ---------------------------- chrome helpers ------------------------------ }

procedure Panel(D: TDrawEngine; const R: TDERect; Fill, Stroke: TDEColor;
  LineWidth: Single);
begin
  D.FillBox(R, Fill);
  D.DrawBox(R, Stroke, LineWidth);
end;

{ Vertical origin that centres the *ink* of S inside a band.

  The engine measures a glyph cell, and the cell is twice the ink height with the
  ink sitting low inside it (a 12 px face reports a 24 px cell with ~8 px of air
  above the first ink row).  Drawing at the band top therefore leaves every label
  visibly low in its pill or card.  This returns the origin to pass to DrawText so
  the ink is optically centred; the caller keeps its own left edge. }
function InkCenterTop(D: TDrawEngine; BandTop, BandHeight: Single;
  const S: string; Size: Single): Single;
var
  ink: TDEVec;
begin
  ink := D.GetTextInkSize(S, Size);
  Result := BandTop + (BandHeight - ink[1]) * 0.5 - D.GetTextInkTop(S, Size);
end;

procedure TextAt(D: TDrawEngine; X, Y, MaxWidth: Single; const S: string;
  Size: Single; Color: TDEColor);
begin
  D.DrawText(S, Size, RectV2(X, Y, X + MaxWidth, Y + Size * 1.8), Color, False);
end;

procedure TextCenter(D: TDrawEngine; const R: TDERect; const S: string;
  Size: Single; Color: TDEColor);
begin
  D.DrawText(S, Size, R, Color, True);
end;

procedure Eyebrow(D: TDrawEngine; X, Y: Single; const S: string;
  Color: TDEColor);
begin
  D.DrawText(S, 12, RectV2(X, Y, X + 1000, Y + 22), Color, False);
  D.DrawLine(Vec2(X, Y + 20), Vec2(X + 34, Y + 20), Color, 2);
end;

procedure Tag(D: TDrawEngine; X, Y, W: Single; const S: string;
  Color: TDEColor);
begin
  D.FillBox(RectV2(X, Y, X + W, Y + 26),
    C(Color[0], Color[1], Color[2], 0.16));
  D.DrawBox(RectV2(X, Y, X + W, Y + 26),
    C(Color[0], Color[1], Color[2], 0.55), 1);
  { The pill is 26 px tall; the ink is centred in it, not hung off the top edge. }
  D.DrawText(S, 11, RectV2(X + 10, InkCenterTop(D, Y, 26, S, 11), X + W - 4, Y + 26),
    C(0.9, 0.95, 1.0, 1.0), False);
end;

procedure DrawGrid(D: TDrawEngine; const R: TDERect; Step: Single;
  Color: TDEColor);
var
  x, y: Single;
begin
  x := R[0, 0];
  while x <= R[1, 0] do
    begin
      D.DrawLine(Vec2(x, R[0, 1]), Vec2(x, R[1, 1]), Color, 1);
      x := x + Step;
    end;
  y := R[0, 1];
  while y <= R[1, 1] do
    begin
      D.DrawLine(Vec2(R[0, 0], y), Vec2(R[1, 0], y), Color, 1);
      y := y + Step;
    end;
end;

procedure DrawHeader(D: TDrawEngine; const Ctx: TDemoContext;
  const Code, Title, Subtitle: string);
var
  W, TagX: Single;
  TagW: TDEVec;
  sceneText: string;
begin
  W := Ctx.Width;
  D.FillBox(RectV2(0, 0, W, Ctx.Height), BgColor);
  D.FillEllipse(RectV2(-260, -330, 720, 520), C(0.08, 0.32, 0.50, 0.12));
  D.FillEllipse(RectV2(W - 620, -360, W + 220, 390), C(0.42, 0.16, 0.58, 0.10));

  D.FillBox(RectV2(0, 0, W, 3), AccentColor);
  Eyebrow(D, 62, 34, 'Z.DRAWENGINE  /  ' + CanvasLabel, AccentColor);
  D.DrawText(Code, 12, RectV2(62, 58, 260, 80), MutedColor, False);
  D.DrawText(Title, 44, RectV2(62, 84, W - 230, 152), InkColor, False);
  D.DrawText(Subtitle, 16, RectV2(64, 158, W - 240, 194), MutedColor, False);

  { The demo is one page, so "page N of M" would be a false statement - the
    older form of this line printed the frame index and read "SCENE 06 / 0 OF
    4" on a demo that has a single page.  Identify the page, nothing more.

    The tag is measured and right aligned instead of being dropped into a fixed
    268 px box: a scene whose code is a dotted type path (280 passes
    'Z.MEMORYRASTER.MOTION  /  TRACKING') ran off the page and was clipped by
    the page edge mid word, which reads as a rendering fault rather than as the
    long label it is. }
  sceneText := Format('SCENE %s', [Code]);
  { TDEVec is TVec2 = array[0..1] of TGeoFloat, so the width is element 0 and
    the measure has to be stored before it is indexed - Delphi mode rejects
    qualifying a function result. }
  TagW := D.GetTextSize(sceneText, 12);
  TagX := W - 62 - TagW[0];
  if TagX < 62 then
      TagX := 62;
  D.DrawText(sceneText, 12, RectV2(TagX, 48, W - 62, 70), MutedColor, False);
  TagW := D.GetTextSize(CanvasLabel, 12);
  TagX := W - 62 - TagW[0];
  if TagX < 62 then
      TagX := 62;
  D.DrawText(CanvasLabel, 12, RectV2(TagX, 70, W - 62, 92),
    AccentColor, False);
  D.DrawLine(Vec2(62, 205), Vec2(W - 62, 205), C(0.3, 0.42, 0.52, 0.4), 1);
end;

procedure DrawFooter(D: TDrawEngine; const Ctx: TDemoContext;
  const Note: string);
var
  W, H, Avail: Single;
  rightText, Fit: string;
  Size: TDEVec;
begin
  W := Ctx.Width;
  H := Ctx.Height;
  D.DrawLine(Vec2(62, H - 58), Vec2(W - 62, H - 58), C(0.3, 0.42, 0.52, 0.3), 1);
  { The note and the right hand caption share one line.  A scene with a long note
    that reaches into the caption region printed as two overlapping strings -
    "...drawn beside the fixLIVE OPENGL CANVAS" in _289 - so the note is measured
    and shortened with an ellipsis before the caption box starts.
    Measuring is done once per distinct note: GetTextSize walks the glyphs, and
    the note of a scene does not change from frame to frame. }
  Avail := W - 470 - 62;
  if Avail < 120 then
      Avail := 120;
  if GFooterNoteSrc <> Note then
    begin
      Size := D.GetTextSize(Note, 11);
      if Size[0] <= Avail then
          Fit := Note
      else
        begin
          Fit := Note;
          while Length(Fit) > 8 do
            begin
              SetLength(Fit, Length(Fit) - 1);
              Size := D.GetTextSize(Fit + ELLIPSIS, 11);
              if Size[0] <= Avail then
                  Break;
            end;
          Fit := Trim(Fit) + ELLIPSIS;
        end;
      GFooterNoteSrc := Note;
      GFooterNoteFit := Fit;
    end;
  D.DrawText(GFooterNoteFit, 11, RectV2(62, H - 44, W - 470, H - 20),
    MutedColor, False);
  rightText := Format(CanvasLabel + '  /  FRAME %03d', [Ctx.SceneIndex]);
  D.DrawText(rightText, 11, RectV2(W - 460, H - 44, W - 62, H - 20),
    MutedColor, False);
end;

function ContentRect: TDERect;
begin
  Result := RectV2(62, 230, DEMO_WIDTH - 62, DEMO_HEIGHT - 92);
end;

procedure StatCard(D: TDrawEngine; const R: TDERect;
  const LabelText, ValueText, NoteText: string; Accent: TDEColor);
begin
  Panel(D, R, C(0.075, 0.095, 0.125, 1.0), C(0.2, 0.3, 0.4, 0.55), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), Accent);
  { Each of the three lines is centred by ink inside its own band: label 20 px,
    value 44 px, note 18 px. }
  D.DrawText(LabelText, 11, RectV2(R[0, 0] + 18,
    InkCenterTop(D, R[0, 1] + 14, 20, LabelText, 11), R[1, 0] - 12,
    R[0, 1] + 34), MutedColor, False);
  D.DrawText(ValueText, 30, RectV2(R[0, 0] + 18,
    InkCenterTop(D, R[0, 1] + 38, 44, ValueText, 30), R[1, 0] - 12,
    R[0, 1] + 82), InkColor, False);
  D.DrawText(NoteText, 10, RectV2(R[0, 0] + 18,
    InkCenterTop(D, R[1, 1] - 26, 18, NoteText, 10), R[1, 0] - 12,
    R[1, 1] - 8), Accent, False);
end;

{ ----------------------------- scene base --------------------------------- }

constructor TDemoScene.Create(const AMeta: TDemoMeta);
begin
  inherited Create;
  Meta := AMeta;
  LiveParamCount := 0;
  FillChar(LiveParams, SizeOf(LiveParams), 0);
end;

procedure TDemoScene.SetLiveParamSpec(AIndex: Integer; const AName: string;
  AMin, AMax, ADefault: Single; const ASuffix: string);
begin
  if (AIndex < 0) or (AIndex > 2) then
      Exit;
  LiveParams[AIndex].Name := AName;
  LiveParams[AIndex].Min := AMin;
  LiveParams[AIndex].Max := AMax;
  LiveParams[AIndex].Default := ADefault;
  LiveParams[AIndex].Suffix := ASuffix;
  if AIndex >= LiveParamCount then
      LiveParamCount := AIndex + 1;
end;

function TDemoScene.PhaseCount: Integer;
begin
  Result := 0;
end;

procedure TDemoScene.Report(const ALog: TStrings);
begin
  { A scene without measurements still reports its identity, so the host log is
    never empty for a demo that simply draws. }
  ALog.Add('scene=' + Meta.FileBase);
  ALog.Add('title=' + Meta.Title);
end;

end.
