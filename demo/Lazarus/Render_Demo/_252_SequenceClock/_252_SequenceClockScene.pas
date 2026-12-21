unit _252_SequenceClockScene;

{
  Render_Demo 252 - Sequence Clock: the scene.

  Ported from S:\Render_Demo\_252_SequenceClock\_252_SequenceClockFrm.pas
  (TDemoSequenceClock).

  One procedural 512x512 atlas holds 16 frames in 4 columns; twenty-three
  TSequenceAnimationBase instances read that atlas at independent phases.  The
  point of the demo is that the animation clock lives in the engine: every cell
  is drawn by passing a time into DrawSequenceTexture, no per-cell timer.

  Port note: the source allocated TDETexture_FMX, which only adds an FMX
  TBitmap cache on top of TDETexture.  The atlas here is a plain TDETexture -
  it is a raster, so FillEllipse/LineF/DrawMode come from TRaster, and the
  OpenGL backend tiles any TMRaster into POT textures itself.

  Live parameters: SPEED, PHASE, GLOW.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoSequenceClock = class(TDemoScene)
  private
    FAtlas: TDETexture;
    FLiveSpeed: Single;
    FLivePhase: Single;
    FLiveGlow: Single;
    FDrawMs: Double;
    procedure BuildAtlas;
    procedure DrawCell(D: TDrawEngine; const Flag: string; const Dest: TDERect;
      Phase, Alpha: Single; const Caption: string);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewSequenceClockScene: TDemoScene;

implementation

const
  { 192 px frames in a 4 x 4 grid: the central master cell is drawn about 1:1,
    so the satellite dots stay crisp instead of being upscaled from 128. }
  FRAME_SIZE = 192;
  ATLAS_SIZE = FRAME_SIZE * 4;
  FRAME_TOTAL = 16;
  FRAME_COLUMN = 4;
  INNER_CELLS = 14;
  OUTER_CELLS = 8;
  MAGIC_PI = 3.1415926535897932385;
  { One full atlas cycle, in seconds at speed 1.0. }
  CYCLE_SECONDS = 1.6;

function FrameColor(Index: Integer): TDEColor;
begin
  case Index mod 5 of
    0: Result := C(0.27, 0.85, 1.00, 1.0);
    1: Result := C(1.00, 0.78, 0.32, 1.0);
    2: Result := C(1.00, 0.38, 0.59, 1.0);
    3: Result := C(0.46, 0.95, 0.66, 1.0);
    else Result := C(0.73, 0.59, 1.00, 1.0);
  end;
end;

function Tone(const Color: TDEColor; Alpha: Byte): TRColor;
begin
  Result := RColor(
    EnsureRange(Round(Color[0] * 255), 0, 255),
    EnsureRange(Round(Color[1] * 255), 0, 255),
    EnsureRange(Round(Color[2] * 255), 0, 255),
    Alpha);
end;

constructor TDemoSequenceClock.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '36_sequence_clock';
  Meta.Title := 'Sequence Clock';
  Meta.Subtitle := 'TSequenceAnimationBase driven by a procedural 16-frame atlas';
  Meta.Description := 'Twenty-three live sequence instances with independent phase offsets.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'SPEED', 0.30, 2.00, 1.0, ' x');
  SetLiveParamSpec(1, 'PHASE', 0.00, 1.00, 0.00, '');
  SetLiveParamSpec(2, 'GLOW', 0.50, 1.50, 1.0, ' x');
end;

destructor TDemoSequenceClock.Destroy;
begin
  FAtlas.Free;
  inherited Destroy;
end;

procedure TDemoSequenceClock.BuildAtlas;
var
  I, J, CX, CY: Integer;
  A, B, S: Single;
  PC: TDEColor;
begin
  if FAtlas <> nil then
      Exit;

  FAtlas := TDETexture.Create;
  FAtlas.SetSize(ATLAS_SIZE, ATLAS_SIZE, RColor(0, 0, 0, 0));
  FAtlas.DrawMode := dmBlend;
  FAtlas.Total := FRAME_TOTAL;
  FAtlas.Column := FRAME_COLUMN;

  { All frame geometry is authored against a 128 px frame and scaled by S, so the
    proportions stay identical if FRAME_SIZE changes again. }
  S := FRAME_SIZE / 128.0;

  { Each frame is a rotor: one bright satellite per frame rotated by a fixed
    step, so a 16-frame loop reads as three full turns. }
  for I := 0 to FRAME_TOTAL - 1 do
    begin
      CX := (I mod FRAME_COLUMN) * FRAME_SIZE + FRAME_SIZE div 2;
      CY := (I div FRAME_COLUMN) * FRAME_SIZE + FRAME_SIZE div 2;
      A := I * 2 * MAGIC_PI / FRAME_TOTAL;
      PC := FrameColor(I);

      FAtlas.FillEllipse(Vec2(CX, CY), 58 * S, 58 * S, RColor(8, 18, 30, 38));
      FAtlas.FillEllipse(Vec2(CX, CY), 44 * S, 44 * S, RColor(12, 48, 80, 70));
      FAtlas.FillEllipse(Vec2(CX, CY), 30 * S, 30 * S, RColor(18, 78, 120, 96));

      for J := 0 to 7 do
        begin
          B := A + J * 2 * MAGIC_PI / 8;
          FAtlas.FillEllipse(Vec2(CX + Cos(B) * 32 * S, CY + Sin(B) * 32 * S),
            (10 - (J mod 2) * 3) * S, (10 - (J mod 2) * 3) * S, Tone(PC, 210));
        end;

      FAtlas.FillEllipse(Vec2(CX, CY), 19 * S, 19 * S, RColor(220, 248, 255, 255));
      FAtlas.FillEllipse(Vec2(CX, CY), 8 * S, 8 * S, RColor(255, 255, 255, 255));
      for J := 0 to 15 do
        begin
          B := A + J * 2 * MAGIC_PI / 16;
          FAtlas.LineF(Vec2(CX + Cos(B) * 42 * S, CY + Sin(B) * 42 * S),
            Vec2(CX + Cos(B) * 54 * S, CY + Sin(B) * 54 * S), Tone(PC, 100), False);
        end;
    end;
end;

procedure TDemoSequenceClock.DrawCell(D: TDrawEngine; const Flag: string;
  const Dest: TDERect; Phase, Alpha: Single; const Caption: string);
var
  SA: TSequenceAnimationBase;
begin
  SA := D.GetOrCreateSequenceAnimation(Flag, FAtlas);
  SA.Width := ATLAS_SIZE;
  SA.Height := ATLAS_SIZE;
  SA.Total := FRAME_TOTAL;
  SA.Column := FRAME_COLUMN;
  SA.CompleteTime := CYCLE_SECONDS / FLiveSpeed;
  SA.PlayMode := sapmLoop;
  { The cell's own phase is the phase slider plus a per-cell offset; the engine
    turns that time into a frame index. }
  SA.CurrentTime := Frac(Phase + FLivePhase) * SA.CompleteTime;
  SA.Last_Draw_Is_Used := True;

  D.FillEllipse(Dest, C(0.04, 0.12, 0.18, 0.18 * FLiveGlow));
  D.DrawSequenceTexture(SA, TDE4V.Init(Dest, 0), Alpha * FLiveGlow);
  D.DrawText(Caption, 9,
    RectV2(Dest[0, 0] + 4, Dest[1, 1] - 16, Dest[1, 0] - 4, Dest[1, 1] - 1),
    C(0.82, 0.94, 1.0, 0.72), False);
end;

procedure TDemoSequenceClock.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R, Dest, Core: TDERect;
  I: Integer;
  A, Phase, Cycle, X, SX: Single;
  SA: TSequenceAnimationBase;
  MasterFrame: Integer;
  Watch: Double;
begin
  Watch := PerfMs;
  FLiveSpeed := Ctx.LiveParam[0];
  FLivePhase := Ctx.LiveParam[1];
  FLiveGlow := Ctx.LiveParam[2];
  BuildAtlas;
  { Dial is authored around x = 800 on a 1600 px page; the windowed canvas is
    narrower, so the whole compass is shifted onto the live content centre. }
  SX := (62 + (Ctx.Width - 62)) * 0.5 - 800;

  DrawHeader(D, Ctx, '36', 'Sequence Clock',
    'TSequenceAnimationBase driven by a procedural 16-frame atlas');

  R := RectV2(62, 230, Ctx.Width - 62, Ctx.Height - 92);
  D.FillBox(R, C(0.014, 0.020, 0.038, 1.0));
  D.FillEllipse(RectV2(SX + 380, 260, SX + 1220, 770), C(0.03, 0.12, 0.24, 0.50));
  D.FillEllipse(RectV2(SX + 560, 350, SX + 1040, 700), C(0.18, 0.10, 0.30, 0.30));
  DrawGrid(D, R, 80, C(0.22, 0.32, 0.44, 0.10));

  { The master instance is advanced by the engine clock, so the bar under the
    dial always shows the frame the engine would pick right now. }
  Cycle := Frac(Ctx.Time * FLiveSpeed / CYCLE_SECONDS + FLivePhase);
  SA := D.GetOrCreateSequenceAnimation('master', FAtlas);
  SA.Width := ATLAS_SIZE;
  SA.Height := ATLAS_SIZE;
  SA.Total := FRAME_TOTAL;
  SA.Column := FRAME_COLUMN;
  SA.CompleteTime := CYCLE_SECONDS / FLiveSpeed;
  SA.PlayMode := sapmLoop;
  SA.CurrentTime := Cycle * SA.CompleteTime;
  SA.Last_Draw_Is_Used := True;
  MasterFrame := Trunc(Cycle * FRAME_TOTAL) mod FRAME_TOTAL;

  D.DrawEllipse(Vec2(SX + 800, 460), 300, C(0.25, 0.54, 0.68, 0.24), 1);
  D.DrawEllipse(RectV2(SX + 420, 268, SX + 1180, 700), C(0.25, 0.54, 0.68, 0.18));
  D.DrawEllipse(Vec2(SX + 800, 460), 248, C(1.00, 0.72, 0.28, 0.22), 1);
  D.DrawEllipse(Vec2(SX + 800, 460), 132, C(0.28, 0.80, 0.92, 0.34), 1);
  for I := 0 to 23 do
    begin
      A := I * 2 * MAGIC_PI / 24;
      D.DrawLine(Vec2(SX + 800 + Cos(A) * 132, 460 + Sin(A) * 132),
        Vec2(SX + 800 + Cos(A) * 300, 460 + Sin(A) * 300),
        C(0.25, 0.54, 0.68, 0.09), 1);
      if I mod 3 = 0 then
          D.DrawLine(Vec2(SX + 800 + Cos(A) * 294, 460 + Sin(A) * 294),
            Vec2(SX + 800 + Cos(A) * 310, 460 + Sin(A) * 310),
            C(1.0, 0.72, 0.28, 0.5), 2);
    end;

  { Fourteen inner cells, one per shared clock slot. }
  for I := 0 to INNER_CELLS - 1 do
    begin
      A := -0.4 + I * 2 * MAGIC_PI / INNER_CELLS;
      Phase := I * 1.0 / INNER_CELLS;
      Dest := RectV2(SX + 800 + Cos(A) * 250 - 44, 460 + Sin(A) * 145 - 44,
        SX + 800 + Cos(A) * 250 + 44, 460 + Sin(A) * 145 + 44);
      DrawCell(D, Format('inner%d', [I]), Dest, Phase, 0.92,
        Format('%02d', [I + 1]));
    end;

  { Eight outer cells, deliberately off-phase against the inner ring. }
  for I := 0 to OUTER_CELLS - 1 do
    begin
      A := 0.18 + I * 2 * MAGIC_PI / OUTER_CELLS;
      Phase := 0.23 + I * 0.17;
      Dest := RectV2(SX + 800 + Cos(A) * 400 - 29, 460 + Sin(A) * 218 - 29,
        SX + 800 + Cos(A) * 400 + 29, 460 + Sin(A) * 218 + 29);
      DrawCell(D, Format('outer%d', [I]), Dest, Phase, 0.82,
        Format('P%d', [I + 1]));
    end;

  { Central master instance, 192 px - the atlas frame at native size. }
  Core := RectV2(SX + 704, 364, SX + 896, 556);
  D.FillEllipse(Core, C(0.08, 0.22, 0.30, 0.30));
  D.DrawSequenceTexture(SA, TDE4V.Init(Core, 0), 1.0 * FLiveGlow);
  D.DrawEllipse(Core, C(0.55, 0.92, 1.0, 0.45), 2);
  D.DrawEllipse(Vec2(SX + 800, 460), 118, C(0.55, 0.92, 1.0, 0.18), 1);
  D.DrawEllipse(Vec2(SX + 800, 460), 86, C(1.0, 0.72, 0.28, 0.5), 1);
  D.FillEllipse(Vec2(SX + 800, 460), 4, C(1.0, 0.98, 0.88, 0.95));

  { Phase timeline, kept in its own band so no cell can sit on it. }
  D.DrawLine(Vec2(SX + 330, 736), Vec2(SX + 1270, 736), C(0.28, 0.42, 0.54, 0.6), 1);
  for I := 0 to FRAME_TOTAL - 1 do
    begin
      X := SX + 330 + I * (940 / (FRAME_TOTAL - 1));
      D.DrawLine(Vec2(X, 729), Vec2(X, 743), C(0.35, 0.58, 0.68, 0.45), 1);
      if I mod 4 = 0 then
          D.DrawText(Format('%02d', [I]), 12,
            RectV2(X - 10, 745, X + 18, 759), MutedColor, False);
    end;
  X := SX + 330 + MasterFrame * (940 / (FRAME_TOTAL - 1));
  D.FillBox(RectV2(X - 3, 722, X + 3, 752), C(1.0, 0.72, 0.28, 0.95));

  FDrawMs := PerfMs - Watch;

  D.DrawLine(Vec2(62, 766), Vec2(Ctx.Width - 62, 766), C(0.3, 0.42, 0.52, 0.35), 1);
  D.DrawText(Format('MASTER FRAME %02d / %d  /  CURRENT %.2f s  /  %d LIVE INSTANCES  /  QUEUE %.2f ms',
    [MasterFrame, FRAME_TOTAL, SA.CurrentTime, INNER_CELLS + OUTER_CELLS + 1, FDrawMs]), 13,
    RectV2(62, 774, 900, 794), AccentColor, False);
  D.DrawText('TSequenceAnimationBase  /  GetOrCreateSequenceAnimation  /  PlayMode = sapmLoop', 10,
    RectV2(62, 794, 920, 806), MutedColor, False);
  D.DrawText('ATLAS 768  /  16 FRAMES  /  4 COLUMNS', 12,
    RectV2(Ctx.Width - 330, 776, Ctx.Width - 62, 806), GreenColor, False);

  DrawFooter(D, Ctx, 'LIVE SEQUENCE: speed / phase / glow');
end;

procedure TDemoSequenceClock.Report(const ALog: TStrings);
begin
  ALog.Add(Format('sequenceclock: frames=%d instances=%d speed=%.2f phase=%.2f queue_ms=%.2f',
    [FRAME_TOTAL, INNER_CELLS + OUTER_CELLS + 1, FLiveSpeed, FLivePhase, FDrawMs]));
end;

function NewSequenceClockScene: TDemoScene;
begin
  Result := TDemoSequenceClock.Create;
end;

end.
