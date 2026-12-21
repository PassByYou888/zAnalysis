unit _307_LSystemLabFrm;

{
  L SYSTEM GARDEN  (demo 307)
  --------------------------

  Rewrite, then walk the string with a turtle and a stack.
  The page is the algorithm: the left cell is the plant, the right cell is the
  segment count per level, the cards carry the rewrite cost.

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
  Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.Base,
  Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Series,
  Z.DrawEngine.Chart.Line,
  Z.DrawEngine.Chart.Reference,
  MotionDemo.Chrome,
  MotionDemo.Kit,
  MotionDemo.Host;

type
  TLSystemScene = class(TDemoScene)
  private
    FDepth: Integer;
    FAngle, FShrink: Single;
    PX, PY: array [0 .. 8191] of Single;
    PLevel: array [0 .. 8191] of Integer;
    SegCount: Integer;
    BuildMs, DrawMs: Double;
    MinX, MinY, MaxX, MaxY: Single;
    LevelCount: array [0 .. 7] of Integer;
    ChartData: array [0 .. 7] of Single;
    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows, FChartRenders: Integer;
    procedure Rewrite;
    procedure DrawPlant(D: TDrawEngine; const Box: TDERect);
    procedure DrawGrowth(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;


  T_307_LSystemLabForm = class(TForm)
    pbScene: TPaintBox;
    Timer1: TTimer;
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
    procedure DeckParamChange(Sender: TObject);
    procedure DeckSpeedChange(Sender: TObject);
    procedure DeckAnimateChange(Sender: TObject);
    procedure AnimateCaptionClick(Sender: TObject);
    procedure DeckResetClick(Sender: TObject);
    procedure DeckSnapshotClick(Sender: TObject);
    procedure DeckExitClick(Sender: TObject);
  private
    FScene: TLSystemScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _307_LSystemLabForm: T_307_LSystemLabForm;

implementation

{$R *.fmx}

constructor TLSystemScene.Create;
begin
  Meta.FileBase := '_307_LSystemLab';
  Meta.Title := 'L SYSTEM GARDEN';
  Meta.Subtitle :=
    'one rewrite rule, four letters of turtle, and a plant nobody drew by hand';
  Meta.Description :=
    'string rewrite -> turtle with a stack -> segment list in unit space -> bbox fit -> heat by depth -> level histogram';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'DEPTH', 2, 6, 6, '');
  SetLiveParamSpec(1, 'ANGLE', 15, 45, 22, '');
  SetLiveParamSpec(2, 'SHRINK', 0.60, 0.95, 0.74, '');

  PhaseCount := 1;
  FDepth := 6;
  FAngle := 22;
  FShrink := 0.74;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'SEGMENTS PER LEVEL';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('k');
  FChart.Data.AddColumn('n');
  FChart.AddSeries('line', 'k', 'n',
    'smooth=true;linewidth=2.4;marker=circle').Name := 'segments';

  Rewrite;
end;

destructor TLSystemScene.Destroy;
begin
  FChart.Free;
  inherited;
end;

{ The rewrite is done on a string, because that is what an L system is.  The
  interpreter then walks the string: F draws, brackets push and pop the turtle,
  plus and minus turn it.  The stack is the only reason a plant can branch. }

procedure TLSystemScene.Rewrite;
var
  Src, Dst: string;
  I, Iter, K, Level: Integer;
  Lex, Ley, Lex2, Ley2, Lang, Lscale: Single;
  SX, SY, SA, SS: array [0 .. 63] of Single;
  SP: Integer;
  Ch: Char;

  procedure Emit(X0, Y0, X1, Y1: Single; ALvl: Integer);
  begin
    if SegCount >= 8191 then
        Exit;
    PX[SegCount] := X0;
    PY[SegCount] := Y0;
    PLevel[SegCount] := ALvl;
    Inc(SegCount);
    PX[SegCount] := X1;
    PY[SegCount] := Y1;
    PLevel[SegCount] := ALvl;
  end;

begin
  Src := 'F';
  if FDepth < 1 then
      FDepth := 1;
  for Iter := 1 to FDepth - 1 do
    begin
      if Length(Src) > 6000 then
          Break;
      Dst := '';
      for I := 1 to Length(Src) do
          if Src[I] = 'F' then
              Dst := Dst + 'F[+F]F[-F][F]'
          else
              Dst := Dst + Src[I];
      Src := Dst;
    end;

  SegCount := 0;
  MinX := 0;
  MinY := 0;
  MaxX := 0;
  MaxY := 0;
  Lex := 0;
  Ley := 0;
  Lang := -Pi / 2;
  Lscale := 1.0;
  SP := 0;
  Level := 0;

  for I := 1 to Length(Src) do
    begin
      Ch := Src[I];
      case Ch of
        'F':
          begin
            Lex2 := Lex + Cos(Lang) * Lscale;
            Ley2 := Ley + Sin(Lang) * Lscale;
            Emit(Lex, Ley, Lex2, Ley2, Level);
            Lex := Lex2;
            Ley := Ley2;
            if Lex < MinX then
                MinX := Lex;
            if Lex > MaxX then
                MaxX := Lex;
            if Ley < MinY then
                MinY := Ley;
            if Ley > MaxY then
                MaxY := Ley;
          end;
        '+':
            Lang := Lang + FAngle * Pi / 180;
        '-':
            Lang := Lang - FAngle * Pi / 180;
        '[':
          begin
            if SP < 63 then
              begin
                SX[SP] := Lex;
                SY[SP] := Ley;
                SA[SP] := Lang;
                SS[SP] := Lscale;
                Inc(SP);
              end;
            Lscale := Lscale * FShrink;
            Inc(Level);
          end;
        ']':
          begin
            if SP > 0 then
              begin
                Dec(SP);
                Lex := SX[SP];
                Ley := SY[SP];
                Lang := SA[SP];
                Lscale := SS[SP];
              end;
            if Level > 0 then
                Dec(Level);
          end;
      end;
    end;

  for K := 0 to 7 do
      LevelCount[K] := 0;
  K := 0;
  while K < SegCount do
    begin
      Level := PLevel[K];
      if Level > 7 then
          Level := 7;
      LevelCount[Level] := LevelCount[Level] + 1;
      K := K + 2;
    end;
end;

procedure TLSystemScene.DrawPlant(D: TDrawEngine; const Box: TDERect);
var
  I, L: Integer;
  W, H, Sx, Sy, Pad, Span: Single;
  Col: TDEColor;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  Pad := 12;
  Span := 1;
  if (MaxX - MinX) > Span then
      Span := MaxX - MinX;
  if (MaxY - MinY) > Span then
      Span := MaxY - MinY;
  Sx := (W - Pad * 2) / Span;
  Sy := (H - Pad * 2) / Span;
  if Sy < Sx then
      Sx := Sy;

  I := 0;
  while I < SegCount do
    begin
      L := PLevel[I];
      if L > 7 then
          L := 7;
      { Depth is the only colour key: trunk, branch, twig, and the hue walks
        from bark to leaf as the level climbs. }
      Col := Hsv(0.28 - 0.22 * (L / 7), 0.55 + 0.10 * L, 0.55 + 0.06 * L, 1.0);
      D.DrawLine(
        Vec2(Box[0, 0] + W * 0.5 + (PX[I] - (MinX + MaxX) * 0.5) * Sx,
        Box[0, 1] + H - Pad - (MaxY - PY[I]) * Sx),
        Vec2(Box[0, 0] + W * 0.5 + (PX[I + 1] - (MinX + MaxX) * 0.5) * Sx,
        Box[0, 1] + H - Pad - (MaxY - PY[I + 1]) * Sx), Col,
        Max(0.8, 3.4 - L * 0.34));
      Inc(I, 2);
    end;

  { Leaves at the tips of the deepest level: the same segment list, one dot
    per end point, so the plant reads as foliage and not as a wireframe. }
  I := 0;
  while I < SegCount do
    begin
      L := PLevel[I];
      if L >= FDepth - 1 then
          D.FillEllipse(RectV2(
            Box[0, 0] + W * 0.5 + (PX[I + 1] - (MinX + MaxX) * 0.5) * Sx - 2.4,
            Box[0, 1] + H - Pad - (MaxY - PY[I + 1]) * Sx - 2.4,
            Box[0, 0] + W * 0.5 + (PX[I + 1] - (MinX + MaxX) * 0.5) * Sx + 2.4,
            Box[0, 1] + H - Pad - (MaxY - PY[I + 1]) * Sx + 2.4),
            Hsv(0.30, 0.70, 0.85, 0.85));
      Inc(I, 2);
    end;

  D.FillEllipse(RectV2(Box[0, 0] + W * 0.5 + (0 - (MinX + MaxX) * 0.5) * Sx - 4,
    Box[0, 1] + H - Pad - (MaxY - 0) * Sx - 4,
    Box[0, 0] + W * 0.5 + (0 - (MinX + MaxX) * 0.5) * Sx + 4,
    Box[0, 1] + H - Pad - (MaxY - 0) * Sx + 4), C(1.0, 0.78, 0.35, 1.0));
end;

procedure TLSystemScene.DrawGrowth(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, N: Integer;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  N := FDepth;
  if N < 2 then
      N := 2;
  if N > 7 then
      N := 7;
  for I := 0 to N - 1 do
    begin
      FChart.Data.SetNumber('k', I, I);
      FChart.Data.SetNumber('n', I, LevelCount[I]);
    end;
  FChart.Data.RowCount := N;
  FChartRows := N;
  FChart.ClearReferences;

  Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
  FChartOk := FChart.Render(D, Plot, ccmScreen);
  Inc(FChartRenders);
  if not FChartOk then
      FChartError := FChart.LastError
  else
      FChartError := '';

  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 6,
    Rc[1, 0] - Rc[0, 0] - 36,
    Format('%d segments  /  %d levels  /  angle %.0f deg', [SegCount div 2, N, FAngle]),
    10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'each level carries four times the segments of the one above it, which is the whole bargain of an L system',
    10, MutedColor);
end;

procedure TLSystemScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Box: TDERect;
  Clock: TStopwatch;
begin
  FDepth := Round(Ctx.LiveParam[0]);
  if FDepth < 2 then
      FDepth := 2;
  if FDepth > 6 then
      FDepth := 6;
  FAngle := ClampF(Ctx.LiveParam[1], 15, 45);
  FShrink := ClampF(Ctx.LiveParam[2], 0.60, 0.95);

  Lay := LabLayout(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  DrawHeader(D, Ctx, '307 L SYSTEM', 'L SYSTEM GARDEN',
    'one rewrite rule, four letters of turtle, and a plant nobody drew by hand',
    'Z.DRAWENGINE  /  REWRITE + TURTLE', 'GROWTH');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE PLANT',
    'F draws, brackets branch, plus and minus turn, and the width shrinks with depth');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'GROWTH BY LEVEL',
    'how many segments each branching level owns');

  D.Flush;

  Clock := TStopwatch.StartNew;
  Rewrite;
  BuildMs := Clock.Elapsed.TotalMilliseconds;

  Clock := TStopwatch.StartNew;
  DrawPlant(D, Box);
  D.Flush;
  DrawMs := Clock.Elapsed.TotalMilliseconds;

  DrawGrowth(D, Lay.SignalCell);

  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'SEGMENT COUNT',
    Format('%d', [SegCount div 2]),
    Format('depth %d  /  %.1f us per segment', [FDepth, BuildMs * 1000 / Max(1, SegCount div 2)]),
    AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'REWRITE COST',
    Format('%.2f ms', [BuildMs]),
    Format('angle %.0f  /  shrink %.2f', [FAngle, FShrink]), GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'BOUNDS',
    Format('%.1f x %.1f', [MaxX - MinX, MaxY - MinY]),
    'unit turtle, fitted once, every frame', AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.2f ms', [BuildMs + DrawMs]),
    Format('%.2f build  /  %.2f draw+flush', [BuildMs, DrawMs]), PinkColor);

  DrawFooter(D, Ctx,
    'change one letter of the rule and every branch of the plant changes with it',
    Format('%d segments  /  depth %d  /  %.2f ms a frame',
    [SegCount div 2, FDepth, BuildMs + DrawMs]));
end;

function TLSystemScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('report: lsystem:depth=%d angle=%.1f shrink=%.2f',
    [FDepth, FAngle, FShrink]));
  ALog.Add(Format('report: lsystem:segments=%d bounds=%.2fx%.2f',
    [SegCount div 2, MaxX - MinX, MaxY - MinY]));
  ALog.Add(Format('report: lsystem:time build=%.3f draw=%.3f', [BuildMs, DrawMs]));
  ALog.Add(Format('report: chart:render ok=%s err="%s" rows=%d series=%d',
    [BoolToStr(FChartOk, True), FChartError, FChartRows, FChart.SeriesCount]));

  if SegCount < 4 then
    begin
      ALog.Add('report: lsystem:fail the rewrite produced no turtle path');
      Ok := False;
    end;
  if (MaxX - MinX) <= 0 then
    begin
      ALog.Add('report: lsystem:fail the plant has no width');
      Ok := False;
    end;
  if BuildMs <= 0 then
    begin
      ALog.Add('report: lsystem:fail the rewrite was never measured');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('report: lsystem:fail chart:' + FChartError);
      Ok := False;
    end;
  if Ok then
      ALog.Add('report: lsystem:state=ok')
  else
      ALog.Add('report: lsystem:state=fail');
  Result := Ok;
end;

procedure TLSystemScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;



procedure T_307_LSystemLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TLSystemScene.Create;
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

procedure T_307_LSystemLabForm.FormShow(Sender: TObject);
begin
  if FHost.UsesAutomation then
    begin
      Timer1.Enabled := False;
      Exit;
    end;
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

procedure T_307_LSystemLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_307_LSystemLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_307_LSystemLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_307_LSystemLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_307_LSystemLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_307_LSystemLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_307_LSystemLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_307_LSystemLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_307_LSystemLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_307_LSystemLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_307_LSystemLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_307_LSystemLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
