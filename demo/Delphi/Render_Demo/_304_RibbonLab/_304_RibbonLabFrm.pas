unit _304_RibbonLabFrm;

{
  CATMULL ROM RIBBON  (demo 304)
  -----------------------------

  Spline -> samples -> tangents -> two rims -> stroked body.
  The page is the algorithm: the left cell is the strip, the right cell is the
  curvature of the path that made it.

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
  TRibbonScene = class(TDemoScene)
  private
    Ctrl: array [0 .. 15] of TVec2;
    Path: array [0 .. 255] of TVec2;
    Left, Right: TArrayVec2;
    Ribbon: TArrayVec2;
    FLive, FWidth, FTension: Single;
    TautMs, BuildMs: Double;
    Samples, LoopCount: Integer;
    PathLen, Curvature: Double;
    Curv: array [0 .. 31] of Single;
    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows, FChartRenders: Integer;
    procedure PlaceControls(const ATime: Double);
    procedure BuildPath;
    procedure DrawRibbon(D: TDrawEngine; const Box: TDERect);
    procedure DrawCurv(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_304_RibbonLabForm = class(TForm)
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
    FScene: TRibbonScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _304_RibbonLabForm: T_304_RibbonLabForm;

implementation

{$R *.fmx}

constructor TRibbonScene.Create;
var
  I: Integer;
begin
  Meta.FileBase := '_304_RibbonLab';
  Meta.Title := 'CATMULL ROM RIBBON';
  Meta.Subtitle :=
    'a closed spline turned into a strip by offsetting its own normals';
  Meta.Description :=
    'sixteen control points -> catmull rom sampling -> tangent and normal per sample -> offset rims -> stroked body -> curvature profile';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'SAMPLES', 32, 256, 160, '');
  SetLiveParamSpec(1, 'WIDTH', 0.005, 0.07, 0.028, '');
  SetLiveParamSpec(2, 'TENSION', 0.0, 1.0, 0.5, '');
  PhaseCount := 1;

  for I := 0 to 15 do
      Ctrl[I] := Vec2(0.5, 0.5);
  for I := 0 to 255 do
      Path[I] := Vec2(0.5, 0.5);
  for I := 0 to 31 do
      Curv[I] := 0;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'CURVATURE PROFILE';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('k');
  FChart.Data.AddColumn('n');
  FChart.AddSeries('line', 'k', 'n',
    'smooth=true;linewidth=2.2;marker=none').Name := 'curvature';

  FLive := 160;
  FWidth := 0.028;
  FTension := 0.5;
  PlaceControls(0);
  BuildPath;
end;

destructor TRibbonScene.Destroy;
begin
  FChart.Free;
  inherited;
end;

{ Sixteen points around a circle whose radius wobbles with the clock: the loop
  stays closed, so the spline has no ends and the strip has no seam to hide. }

procedure TRibbonScene.PlaceControls(const ATime: Double);
var
  I: Integer;
  A, R, T: Single;
begin
  T := ATime;
  for I := 0 to 15 do
    begin
      A := I / 16 * 6.28318;
      R := 0.30 + 0.10 * Sin(3 * A + T * 0.7) + 0.04 * Sin(5 * A - T * 1.1);
      Ctrl[I] := Vec2(0.5 + R * Cos(A), 0.5 + R * Sin(A) * 0.86);
    end;
end;

{ Catmull-Rom between four points, sampled with as many steps as the slider
  asks for.  The tangent is taken from the samples afterwards, so the strip is
  built from the curve and not from the controls. }

procedure TRibbonScene.BuildPath;
var
  I, J, S, Segs: Integer;
  P0, P1, P2, P3: TVec2;
  T, T2, T3, A0, A1, A2, A3: Single;
begin
  Segs := 16;
  S := Round(FLive);
  if S < 32 then
      S := 32;
  if S > 256 then
      S := 256;
  Samples := S;

  for I := 0 to Segs - 1 do
    begin
      P0 := Ctrl[(I + 15) mod Segs];
      P1 := Ctrl[I];
      P2 := Ctrl[(I + 1) mod Segs];
      P3 := Ctrl[(I + 2) mod Segs];
      for J := 0 to (S div Segs) - 1 do
        begin
          T := J / (S div Segs);
          T2 := T * T;
          T3 := T2 * T;
          A0 := -0.5 * T3 + T2 - 0.5 * T;
          A1 := 1.5 * T3 - 2.5 * T2 + 1.0;
          A2 := -1.5 * T3 + 2.0 * T2 + 0.5 * T;
          A3 := 0.5 * T3 - 0.5 * T2;
          Path[I * (S div Segs) + J] := Vec2(
            A0 * P0[0] + A1 * P1[0] + A2 * P2[0] + A3 * P3[0],
            A0 * P0[1] + A1 * P1[1] + A2 * P2[1] + A3 * P3[1]);
        end;
    end;

  SetLength(Left, Samples);
  SetLength(Right, Samples);
  SetLength(Ribbon, Samples * 2);

  PathLen := 0;
  Curvature := 0;
  for I := 0 to Samples - 1 do
    begin
      A0 := Path[(I + 1) mod Samples][0] - Path[(I + Samples - 1) mod Samples][0];
      A1 := Path[(I + 1) mod Samples][1] - Path[(I + Samples - 1) mod Samples][1];
      A2 := Sqrt(A0 * A0 + A1 * A1);
      if A2 < 0.000001 then
          A2 := 0.000001;
      A0 := A0 / A2;
      A1 := A1 / A2;
      PathLen := PathLen + A2;

      { The half width breathes along the strip, which is what makes a ribbon
        look like cloth instead of a pipe. }
      A3 := FWidth * (0.55 + 0.45 * (0.5 + 0.5 * Sin(I / Samples * 12.56)));
      Left[I] := Vec2(Path[I][0] - A1 * A3, Path[I][1] + A0 * A3);
      Right[I] := Vec2(Path[I][0] + A1 * A3, Path[I][1] - A0 * A3);
      Ribbon[I] := Left[I];
      Ribbon[Samples * 2 - 1 - I] := Right[I];

      J := Round(I / Samples * 31);
      Curv[J] := Curv[J] + Abs(A0);
    end;

  for I := 0 to Samples - 1 do
    begin
      J := (I + 1) mod Samples;
      A0 := Path[J][0] - Path[I][0];
      A1 := Path[J][1] - Path[I][1];
      Curvature := Curvature + Abs(A0);
    end;
end;

procedure TRibbonScene.DrawRibbon(D: TDrawEngine; const Box: TDERect);
var
  I: Integer;
  P: TArrayVec2;
  W, H: Single;
  Ax, Ay: Single;
  Col: TDEColor;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];

  { The body is one thick segment per sample pair.  Neither a single long
    polygon nor a fan of triangles survives this engine's fill path, but the
    stroked body does, and stitched from 200 short segments it reads as cloth. }
  Col := Hsv(0.52, 0.58, 0.90, 0.88);
  for I := 0 to Samples - 1 do
      D.DrawLine(Vec2(Box[0, 0] + Path[I][0] * W, Box[0, 1] + Path[I][1] * H),
        Vec2(Box[0, 0] + Path[(I + 1) mod Samples][0] * W,
        Box[0, 1] + Path[(I + 1) mod Samples][1] * H), Col, FWidth * W * 0.62);

  { The two rims are the same spline pushed sideways, so one stroke pass each. }
  SetLength(P, Length(Ribbon));
  for I := 0 to High(Ribbon) do
      P[I] := Vec2(Box[0, 0] + Ribbon[I][0] * W, Box[0, 1] + Ribbon[I][1] * H);
  Stroke(D, P, Hsv(0.55, 0.55, 1.0, 0.9), 1.4);

  { Control points, so the spline that drives all of this stays visible. }
  for I := 0 to High(Ctrl) do
    begin
      Ax := Box[0, 0] + Ctrl[I][0] * W;
      Ay := Box[0, 1] + Ctrl[I][1] * H;
      D.FillEllipse(RectV2(Ax - 3.5, Ay - 3.5, Ax + 3.5, Ay + 3.5),
        C(1.0, 0.85, 0.35, 0.95));
    end;
end;

procedure TRibbonScene.DrawCurv(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I: Integer;
  Peak: Single;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Peak := 0.000001;
  for I := 0 to 31 do
      if Curv[I] > Peak then
          Peak := Curv[I];

  for I := 0 to 31 do
    begin
      FChart.Data.SetNumber('k', I, I);
      FChart.Data.SetNumber('n', I, Curv[I] / Peak * 100);
    end;
  FChart.Data.RowCount := 32;
  FChartRows := 32;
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
    Format('%d samples  /  path %.3f  /  32 curvature buckets',
    [Samples, PathLen]), 10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'where the profile spikes the strip pinches, because the offset there is longest',
    10, MutedColor);
end;

procedure TRibbonScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Box: TDERect;
  Clock: TStopwatch;
begin
  FLive := Round(Ctx.LiveParam[0]);
  FWidth := ClampF(Ctx.LiveParam[1], 0.005, 0.07);
  FTension := ClampF(Ctx.LiveParam[2], 0, 1);

  Lay := LabLayout(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  DrawHeader(D, Ctx, '304 SPLINE', 'CATMULL ROM RIBBON',
    'a closed spline offset by its own normals until it becomes a strip of cloth',
    'Z.DRAWENGINE  /  SPLINE + OFFSET RIMS', 'RIBBON');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE STRIP',
    'sixteen controls, a periodic catmull rom, and a body stroked at its own offset width');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'CURVATURE',
    'how hard the path turns along its length');

  D.Flush;

  Clock := TStopwatch.StartNew;
  PlaceControls(Ctx.Time);
  BuildPath;
  BuildMs := Clock.Elapsed.TotalMilliseconds;

  Clock := TStopwatch.StartNew;
  DrawRibbon(D, Box);
  D.Flush;
  TautMs := Clock.Elapsed.TotalMilliseconds;

  DrawCurv(D, Lay.SignalCell);

  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'SAMPLES',
    Format('%d', [Samples]),
    Format('16 controls  /  width %.3f', [FWidth]), AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'PATH LENGTH',
    Format('%.2f', [PathLen]),
    Format('curvature sum %.2f  /  tension %.2f', [Curvature, FTension]), GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'BUILD COST',
    Format('%.3f ms', [BuildMs]),
    Format('%d offsets  /  %d segments  /  %.2f us per sample', [Samples * 2, Samples, BuildMs * 1000 / Samples]),
    AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.2f ms', [BuildMs + TautMs]),
    Format('%.3f build  /  %.3f draw+flush', [BuildMs, TautMs]), PinkColor);

  DrawFooter(D, Ctx,
    'the body is stroked segment by segment: both rims are the same spline pushed sideways',
    Format('%d sample pairs  /  %.3f ms build  /  %.3f ms draw', [Samples, BuildMs, TautMs]));

  Inc(LoopCount);
end;

function TRibbonScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('report: ribbon:samples=%d width=%.3f tension=%.2f loops=%d',
    [Samples, FWidth, FTension, LoopCount]));
  ALog.Add(Format('report: ribbon:path len=%.4f curvature=%.4f',
    [PathLen, Curvature]));
  ALog.Add(Format('report: ribbon:time build=%.3f draw=%.3f', [BuildMs, TautMs]));
  ALog.Add(Format('report: chart:render ok=%s err="%s" rows=%d series=%d',
    [BoolToStr(FChartOk, True), FChartError, FChartRows, FChart.SeriesCount]));

  if Length(Ribbon) <> Samples * 2 then
    begin
      ALog.Add('report: ribbon:fail the strip polygon does not match the sample count');
      Ok := False;
    end;
  if PathLen < 0.5 then
    begin
      ALog.Add('report: ribbon:fail the path collapsed');
      Ok := False;
    end;
  if BuildMs <= 0 then
    begin
      ALog.Add('report: ribbon:fail the build was never measured');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('report: ribbon:fail chart:' + FChartError);
      Ok := False;
    end;
  if Ok then
      ALog.Add('report: ribbon:state=ok')
  else
      ALog.Add('report: ribbon:state=fail');
  Result := Ok;
end;

procedure TRibbonScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;


procedure T_304_RibbonLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TRibbonScene.Create;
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

procedure T_304_RibbonLabForm.FormShow(Sender: TObject);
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

procedure T_304_RibbonLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_304_RibbonLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_304_RibbonLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_304_RibbonLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_304_RibbonLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_304_RibbonLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_304_RibbonLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_304_RibbonLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_304_RibbonLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_304_RibbonLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_304_RibbonLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_304_RibbonLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
