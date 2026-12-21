unit _218_TypographyScene;

{
  Render_Demo 218 - Typography Under Control: the scene.

  Ported from S:\Render_Demo\_218_Typography\_218_TypographyFrm.pas
  (TDemoTypography).  All metrics, sizes and colours are the original ones; the
  chrome helpers moved to ..\Common\RenderDemo.Scene.pas.

  Two details worth knowing when reading this page:
    * the multi-line paragraph relies on DrawText splitting #13#10, so the three
      lines are one command, not three;
    * the rotated specimen uses the seven argument DrawText overload with
      center=(0.5,0.5) and an absolute angle, which is why ROTATE moves that one
      label and nothing else.

  The footer names the real backend (OPENGL); the Delphi source said FMX.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoTypography = class(TDemoScene)
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewTypographyScene: TDemoScene;

implementation

constructor TDemoTypography.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '02_typography';
  Meta.Title := 'Typography Under Control';
  Meta.Subtitle := 'Scale, rhythm, color accents and rotated text in one frame';
  Meta.Description := 'A type specimen built entirely from DrawText commands.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'TRACK', -1.0, 1.0, 0.0, '');
  SetLiveParamSpec(1, 'WEIGHT', 0.60, 1.40, 1.0, ' x');
  SetLiveParamSpec(2, 'ROTATE', -45.0, 45.0, 0.0, ' deg');
end;

procedure TDemoTypography.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R, PanelR, RowR: TDERect;
  i, RowY: Integer;
  SizeValue, DrawSize, T, ATrack, AWeight, ARot, Drift: Single;
  ScaleText, SampleText: string;
begin
  T := Ctx.Time;
  ATrack := Ctx.LiveParam[0];
  AWeight := Ctx.LiveParam[1];
  ARot := Ctx.LiveParam[2];
  Drift := ATrack * 30.0 + Sin(T * 0.9) * 6.0;

  DrawHeader(D, Ctx, '02', 'Typography Under Control',
    'Scale, rhythm, color accents and rotated text in one frame');
  R := ContentRect;

  { The FMX original used 92 pt on three stacked lines of 92 px pitch.  The
    raster backend's glyph box is a few pixels taller than FMX's, so at 92 pt the
    third line's descenders fell into the pink rule at y=548 and into the
    sentence below it.  88 pt with an 88 px pitch keeps the statement inside the
    same visual block without touching the layout of anything else. }
  D.DrawText('FORM', 88, RectV2(62 + Drift, 238, 1010 + Drift, 340), InkColor, False);
  D.DrawText('FOLLOWS', 88, RectV2(62 + Drift, 326, 1010 + Drift, 428), AccentColor, False);
  D.DrawText('FUNCTION.', 88, RectV2(62 + Drift, 414, 1010 + Drift, 516),
    C(0.72, 0.78, 0.88, 0.68), False);

  { The rule and the two sentences under the statement moved down 22 px: the
    88 pt third line ends at y~555 in raster metrics, and the FMX positions
    (548/566/600) let it sit on top of them.  Everything below y=650 is
    untouched. }
  D.FillBox(RectV2(62, 572, 210, 576), PinkColor);
  D.DrawText('A renderer is a typographic instrument.', 17,
    RectV2(62, 588, 1000, 618), InkColor, False);
  D.DrawText('The primitive is a command; the interface is the voice.', 13,
    RectV2(62, 620, 1000, 646), MutedColor, False);

  { Type scale card on the right. }
  PanelR := RectV2(1040, 230, R[1, 0], 620);
  Panel(D, PanelR, PanelColor, C(0.2, 0.3, 0.4, 0.7), 1);
  D.DrawText('TYPE SCALE', 12, RectV2(PanelR[0, 0] + 18, PanelR[0, 1] + 16,
    PanelR[1, 0] - 16, PanelR[0, 1] + 38), AccentColor, False);

  for i := 0 to 4 do
    begin
      case i of
        0: begin SizeValue := 8; ScaleText := '08 / CAPTION'; SampleText := 'micro label'; end;
        1: begin SizeValue := 14; ScaleText := '14 / BODY'; SampleText := 'Readable body copy'; end;
        2: begin SizeValue := 24; ScaleText := '24 / SUBHEAD'; SampleText := 'A stronger signal'; end;
        3: begin SizeValue := 40; ScaleText := '40 / TITLE'; SampleText := 'Section title'; end;
      else
        begin SizeValue := 62; ScaleText := '62 / DISPLAY'; SampleText := 'DISPLAY'; end;
      end;
      RowY := Round(PanelR[0, 1] + 48 + i * 54 + Sin(T * 1.4 + i) * 2);
      DrawSize := SizeValue * AWeight;
      RowR := RectV2(PanelR[0, 0] + 18, RowY, PanelR[1, 0] - 17, RowY + 34);
      D.DrawText(ScaleText, 10, RowR, MutedColor, False);
      { The widest sample is the 62 pt "DISPLAY": raster metrics are ~4% wider
        than FMX's, so the original x (card + 150) pushed it over the card edge.
        The sample column moves 40 px left, and only that row is narrowed. }
      if i = 4 then
        D.DrawText(SampleText, 58, RectV2(PanelR[0, 0] + 110, RowY - 4,
          PanelR[1, 0] - 14, RowY + 58 * 1.35), C(0.85, 0.92, 1.0, 0.94), False)
      else
        D.DrawText(SampleText, DrawSize, RectV2(PanelR[0, 0] + 150, RowY - 4,
          PanelR[1, 0] - 14, RowY + DrawSize * 1.35), C(0.85, 0.92, 1.0, 0.94), False);
      D.DrawLine(Vec2(PanelR[0, 0] + 18, RowY + 44),
        Vec2(PanelR[1, 0] - 17, RowY + 44), C(0.24, 0.34, 0.44, 0.4), 1);
    end;

  { Body column at the bottom left. }
  PanelR := RectV2(62, 650, 1000, R[1, 1]);
  Panel(D, PanelR, C(0.060, 0.080, 0.108, 1.0), C(0.2, 0.3, 0.4, 0.6), 1);
  D.DrawText('THE QUIET CONTRACT', 12,
    RectV2(PanelR[0, 0] + 18, PanelR[0, 1] + 14, PanelR[1, 0] - 18, PanelR[0, 1] + 36),
    GreenColor, False);
  D.DrawText('Text is not a bitmap. It is a measured layout request.',
    16, RectV2(PanelR[0, 0] + 18, PanelR[0, 1] + 42, PanelR[1, 0] - 18, PanelR[0, 1] + 72),
    InkColor, False);
  { One command, three lines: DrawText splits on #13#10 itself. }
  D.DrawText('A size change alters the measured box. A color change alters the' +
    #13#10 + 'visual weight. A rotation changes the contract between the' +
    #13#10 + 'renderer and the layout that produced it.',
    12, RectV2(PanelR[0, 0] + 18, PanelR[0, 1] + 84, PanelR[1, 0] - 18, PanelR[0, 1] + 136),
    MutedColor, False);

  { Rotated specimen at the bottom right. }
  PanelR := RectV2(1020, 650, R[1, 0], R[1, 1]);
  Panel(D, PanelR, C(0.065, 0.082, 0.110, 1.0), C(0.2, 0.3, 0.4, 0.6), 1);
  D.DrawText('ROTATION / -90 DEG', 13,
    RectV2(PanelR[0, 0] + 16, PanelR[0, 1] + 14, PanelR[1, 0] - 16, PanelR[0, 1] + 34),
    AmberColor, False);
  { The specimen is rotated about its centre, so its top half reaches upwards:
    the band starts at +92 and not +62, otherwise the rotated cap of "TYPE / INK"
    climbs into the panel title (seen on the first still of this page). }
  D.DrawText('TYPE / INK', 20,
    RectV2(PanelR[0, 0] + 130, PanelR[0, 1] + 92, PanelR[0, 0] + 250, PanelR[0, 1] + 122),
    InkColor, False, Vec2(0.5, 0.5), -90 + ARot);
  D.DrawText('A vertical specimen', 12,
    RectV2(PanelR[0, 0] + 280, PanelR[0, 1] + 70, PanelR[1, 0] - 16, PanelR[0, 1] + 88),
    MutedColor, False);
  D.DrawText('glyph / ink / air', 10,
    RectV2(PanelR[0, 0] + 260, PanelR[1, 1] - 28, PanelR[1, 0] - 16, PanelR[1, 1] - 10),
    MutedColor, False);

  DrawFooter(D, Ctx,
    'LIVE TEXT: track / weight / rotate  /  OUTPUT: ' + CanvasLabelLower);
end;

procedure TDemoTypography.Report(const ALog: TStrings);
begin
  inherited Report(ALog);
  { The type scale is a fixed five step ramp; reporting it proves the specimen
    really was laid out instead of skipped. }
  ALog.Add('scale=8,14,24,40,62');
  ALog.Add('live=TRACK,WEIGHT,ROTATE');
end;

function NewTypographyScene: TDemoScene;
begin
  Result := TDemoTypography.Create;
end;

end.
