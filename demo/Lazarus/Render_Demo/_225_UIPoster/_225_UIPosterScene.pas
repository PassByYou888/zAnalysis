unit _225_UIPosterScene;

{
  Render_Demo 225 - UI Poster: the scene.

  Ported from S:\Render_Demo\_225_UIPoster\_225_UIPosterFrm.pas
  (TDemoUIPoster).

  The demo's argument is that a complete UI poster - hero type, solid and
  outlined buttons, a progress meter, a bar chart and a closing statement - is
  produced with no bitmap anywhere: every element is a FillBox, a DrawBox or a
  DrawText call.  The port keeps that promise; nothing in this unit creates a
  raster.

  Backend truth: the Delphi original printed "FMX CANVAS" in the hero card, the
  renderer row and the footer.  This port presents the page through
  Z.DrawEngine.LCL.OpenGL, so those three strings name OpenGL and the BUILD row
  names the toolchain that actually built the binary.

  Live parameters: PROGRESS (build meter), SHIFT (side card offset, px),
  PULSE (bar chart amplitude).
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene;

type
  TDemoUIPoster = class(TDemoScene)
  private
    { Wall time of the last Render call.  A poster is cheap, but the host log
      wants a number, and a number is cheaper than an opinion. }
    FLastMs: Double;
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewUIPosterScene: TDemoScene;

implementation

uses
  RenderDemo.Kit;

const
  { Bar index 01..08: relative frame cost, animated by PULSE. }
  Bars: array [0 .. 7] of Single = (0.34, 0.52, 0.41, 0.68, 0.58, 0.82, 0.73, 0.91);
  BarLabels: array [0 .. 7] of string = ('01', '02', '03', '04', '05', '06', '07', '08');

constructor TDemoUIPoster.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '09_ui_poster';
  Meta.Title := 'UI Poster';
  Meta.Subtitle := 'Typography, status, progress and a fixed canvas';
  Meta.Description := 'No controls. Every pixel is a DrawEngine command.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'PROGRESS', 0.0, 1.0, 0.82, '');
  SetLiveParamSpec(1, 'SHIFT', -40.0, 40.0, 0.0, ' px');
  SetLiveParamSpec(2, 'PULSE', 0.0, 2.0, 1.0, ' x');
end;

procedure TDemoUIPoster.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R, Hero, Side, Bottom, BarArea: TDERect;
  I: Integer;
  BarW, BarGap, BarX, BarH: Single;
  T, AProgress, AShift, APulse, BarV: Single;
  Watch: QWord;
begin
  Watch := GetTickCount64;
  T := Ctx.Time;
  AProgress := Ctx.LiveParam[0];
  AShift := Ctx.LiveParam[1];
  APulse := Ctx.LiveParam[2];

  DrawHeader(D, Ctx, '09', 'UI Poster',
    'Typography, status, progress and a fixed canvas');
  R := ContentRect;

  { ---------------------------- hero card -------------------------------- }
  Hero := RectV2(62, 230, 850, 690);
  Panel(D, Hero, C(0.040, 0.058, 0.078, 1.0), C(0.2, 0.3, 0.4, 0.65), 1);
  { Cyan keyline: the only colour the card owns. }
  D.FillBox(RectV2(Hero[0, 0], Hero[0, 1], Hero[0, 0] + 6, Hero[1, 1]),
    C(0.1, 0.8, 1.0, 0.9));
  D.DrawText('SCENE 09 / UI POSTER', 13,
    RectV2(Hero[0, 0] + 30, Hero[0, 1] + 18, Hero[1, 0] - 30, Hero[0, 1] + 38),
    AccentColor, False);
  D.DrawText('RENDER', 64,
    RectV2(Hero[0, 0] + 28, Hero[0, 1] + 66, Hero[1, 0] - 28, Hero[0, 1] + 150),
    InkColor, False);
  D.DrawText('WITHOUT A BITMAP', 30,
    RectV2(Hero[0, 0] + 30, Hero[0, 1] + 158, Hero[1, 0] - 30, Hero[0, 1] + 198),
    C(0.35, 0.85, 1.0, 1.0), False);
  D.DrawText('A deterministic command pass, drawn live.', 12,
    RectV2(Hero[0, 0] + 30, Hero[0, 1] + 230, Hero[1, 0] - 30, Hero[0, 1] + 252),
    MutedColor, False);
  { "direct <word> canvas": the word follows the backend that is actually`r`n  drawing, see CanvasWord - the page must not name a backend it is not using.
    the user actually sees, so the copy has to match the port. }
  D.DrawText('Live window, live timer, direct ' + CanvasWord + ' canvas.', 12,
    RectV2(Hero[0, 0] + 30, Hero[0, 1] + 256, Hero[1, 0] - 30, Hero[0, 1] + 278),
    MutedColor, False);

  { Two buttons: one solid, one outlined.  Both are inert by design - the poster
    illustrates a UI, it is not one. }
  D.FillBox(RectV2(Hero[0, 0] + 30, Hero[0, 1] + 318, Hero[0, 0] + 226,
    Hero[0, 1] + 362), C(0.1, 0.72, 0.86, 1.0));
  D.DrawText('LIVE FRAME', 13,
    RectV2(Hero[0, 0] + 30, Hero[0, 1] + 318, Hero[0, 0] + 226, Hero[0, 1] + 362),
    C(0.02, 0.06, 0.08, 1.0), True);
  D.DrawBox(RectV2(Hero[0, 0] + 250, Hero[0, 1] + 318, Hero[0, 0] + 430,
    Hero[0, 1] + 362), C(0.3, 0.7, 0.8, 0.8), 1);
  D.DrawText('LIVE TIMER', 12,
    RectV2(Hero[0, 0] + 250, Hero[0, 1] + 318, Hero[0, 0] + 430, Hero[0, 1] + 362),
    InkColor, True);

  { Output and renderer facts.  A poster that lies about its pipeline is worse
    than one that says nothing. }
  D.DrawText('OUTPUT', 12, RectV2(Hero[0, 0] + 30, Hero[0, 1] + 362,
    Hero[0, 0] + 180, Hero[0, 1] + 378), MutedColor, False);
  D.DrawText(CanvasWordUpper + ' CANVAS / EDGE TO EDGE', 18,
    RectV2(Hero[0, 0] + 30, Hero[0, 1] + 380, Hero[1, 0] - 30, Hero[0, 1] + 408),
    InkColor, False);

  D.DrawText('RENDERER', 12, RectV2(Hero[0, 0] + 30, Hero[0, 1] + 412,
    Hero[0, 0] + 180, Hero[0, 1] + 428), MutedColor, False);
  D.DrawText('Z.DrawEngine / OpenGL', 14,
    RectV2(Hero[0, 0] + 30, Hero[0, 1] + 430, Hero[1, 0] - 30, Hero[0, 1] + 452),
    InkColor, False);

  { --------------------------- status card -------------------------------- }
  Side := RectV2(890 + AShift, 230, 1538 + AShift, 690);
  Panel(D, Side, C(0.045, 0.060, 0.085, 1.0), C(0.2, 0.3, 0.4, 0.65), 1);
  D.DrawText('BUILD STATUS', 13,
    RectV2(Side[0, 0] + 30, Side[0, 1] + 16, Side[1, 0] - 30, Side[0, 1] + 36),
    AccentColor, False);
  D.DrawText(Format('%.0f%%', [AProgress * 100]), 64,
    RectV2(Side[0, 0] + 28, Side[0, 1] + 44, Side[0, 0] + 260, Side[0, 1] + 126),
    InkColor, False);
  D.DrawText('SCENES READY', 13,
    RectV2(Side[0, 0] + 280, Side[0, 1] + 72, Side[1, 0] - 30, Side[0, 1] + 92),
    MutedColor, False);
  D.DrawText(Format('%.1f / 10', [AProgress * 10]), 20,
    RectV2(Side[0, 0] + 280, Side[0, 1] + 94, Side[1, 0] - 30, Side[0, 1] + 124),
    GreenColor, False);

  { Progress meter: the track is drawn opaque, the fill alpha 0.95, so the
    track colour never bleeds through the fill. }
  D.FillBox(RectV2(Side[0, 0] + 30, Side[0, 1] + 154, Side[1, 0] - 30,
    Side[0, 1] + 172), C(0.16, 0.23, 0.30, 1.0));
  D.FillBox(RectV2(Side[0, 0] + 30, Side[0, 1] + 154,
    Side[0, 0] + 30 + (Side[1, 0] - Side[0, 0] - 60) * AProgress,
    Side[0, 1] + 172), C(0.1, 0.8, 1.0, 0.95));
  D.DrawText(Format('COVERAGE %.0f%%', [AProgress * 100]), 12,
    RectV2(Side[0, 0] + 30, Side[0, 1] + 180, Side[1, 0] - 30, Side[0, 1] + 198),
    MutedColor, False);

  D.DrawText('PRIMITIVES / VECTORS / RASTER / RTT', 12,
    RectV2(Side[0, 0] + 30, Side[0, 1] + 222, Side[1, 0] - 30, Side[0, 1] + 240),
    MutedColor, False);
  D.DrawText('10 / 10', 18, RectV2(Side[0, 0] + 30, Side[0, 1] + 242,
    Side[0, 0] + 180, Side[0, 1] + 274), InkColor, False);
  D.DrawText('BUILD', 12, RectV2(Side[0, 0] + 30, Side[0, 1] + 284,
    Side[0, 0] + 180, Side[0, 1] + 302), MutedColor, False);
  { "DELPHI 13 / WIN32" in the original; this binary is Lazarus 4.8 / FPC 3.2.2
    x86_64, and the poster claims what it was built with. }
  D.DrawText('FPC 3.2.2 / WIN64', 18,
    RectV2(Side[0, 0] + 30, Side[0, 1] + 302, Side[1, 0] - 30, Side[0, 1] + 334),
    InkColor, False);

  { Bar chart.  The gap is a constant, so the bar width is whatever is left:
    the row always fills the card exactly, at any SHIFT. }
  BarArea := RectV2(Side[0, 0] + 30, Side[0, 1] + 362, Side[1, 0] - 30,
    Side[0, 1] + 432);
  D.DrawText('FRAME COST / INDEX', 10,
    RectV2(BarArea[0, 0], BarArea[0, 1] - 24, BarArea[1, 0], BarArea[0, 1] - 6),
    MutedColor, False);
  BarGap := 18;
  BarW := ((BarArea[1, 0] - BarArea[0, 0]) - BarGap * 7) / 8;
  for I := 0 to 7 do
    begin
      BarX := BarArea[0, 0] + I * (BarW + BarGap);
      { PULSE scales the oscillation, it does not offset the base height, so
        PULSE = 0 freezes the chart instead of flattening it. }
      BarV := Bars[I] * (1.0 + Sin(T * 2.0 + I) * 0.18 * APulse);
      BarV := EnsureRange(BarV, 0.05, 1.0);
      BarH := (BarArea[1, 1] - BarArea[0, 1]) * BarV;
      D.FillBox(RectV2(BarX, BarArea[1, 1] - BarH, BarX + BarW, BarArea[1, 1]),
        C(0.15, 0.55 + BarV * 0.35, 0.55 + BarV * 0.4, 0.85));
      D.DrawText(BarLabels[I], 12,
        RectV2(BarX, BarArea[1, 1] + 6, BarX + BarW, BarArea[1, 1] + 22),
        MutedColor, False);
    end;

  { --------------------------- closing card ------------------------------- }
  Bottom := RectV2(62, 710, R[1, 0], R[1, 1]);
  Panel(D, Bottom, C(0.060, 0.080, 0.108, 1.0), C(0.2, 0.3, 0.4, 0.6), 1);
  D.DrawText('THE OUTPUT IS THE PRODUCT.', 28,
    RectV2(Bottom[0, 0] + 24, Bottom[0, 1] + 22, Bottom[0, 0] + 900,
      Bottom[0, 1] + 62), InkColor, False);
  D.DrawText('ONE ENGINE / ONE LIVE CANVAS / ZERO BITMAP COPIES', 12,
    RectV2(Bottom[0, 0] + 1000, Bottom[0, 1] + 34, Bottom[1, 0] - 24,
      Bottom[0, 1] + 56), AccentColor, True);

  DrawFooter(D, Ctx,
    'LIVE POSTER: progress / shift / pulse  /  OUTPUT: ' + CanvasLabelLower);

  FLastMs := (GetTickCount64 - Watch);
end;

procedure TDemoUIPoster.Report(const ALog: TStrings);
begin
  ALog.Add(Format('ui_poster: build_ms=%.1f', [FLastMs]));
end;

function NewUIPosterScene: TDemoScene;
begin
  Result := TDemoUIPoster.Create;
end;

end.
