unit _309_TerrainLabFrm;

{
  CONTOUR TERRAIN  (demo 309)
  --------------------------

  Sample, band, contour, profile.  Nothing is generated twice.
  The page is the algorithm: the left cell is the map, the right cell is one
  row of it, the cards carry the per sample cost.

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
  TTerrainScene = class(TDemoScene)
  private
    GSize, FOct: Integer;
    FH: array [0 .. 95 * 95 - 1] of Single;
    FWarp: Single;
    BuildMs, DrawMs: Double;
    CacheSize, CacheOct: Integer;
    CacheWarp: Single;
    Rebuilds: Integer;
    MinH, MaxH, MeanH: Double;
    Profile: array [0 .. 95] of Single;
    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows, FChartRenders: Integer;
    procedure Build;
    procedure DrawMap(D: TDrawEngine; const Box: TDERect);
    procedure DrawProfile(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;


  T_309_TerrainLabForm = class(TForm)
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
    FScene: TTerrainScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _309_TerrainLabForm: T_309_TerrainLabForm;

implementation

{$R *.fmx}

constructor TTerrainScene.Create;
begin
  Meta.FileBase := '_309_TerrainLab';
  Meta.Title := 'CONTOUR TERRAIN';
  Meta.Subtitle :=
    'a height field, eight contour bands, and the ridgelines fall out of both';
  Meta.Description :=
    'value noise fbm with a warp term -> height grid -> contour banding -> ridge lines where the band steps -> elevation profile';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'SIZE', 48, 96, 72, '');
  SetLiveParamSpec(1, 'OCTAVES', 2, 6, 4, '');
  SetLiveParamSpec(2, 'WARP', 0, 1, 0.4, '');

  PhaseCount := 1;
  GSize := 72;
  FOct := 4;
  FWarp := 0.4;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'ELEVATION PROFILE';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('k');
  FChart.Data.AddColumn('n');
  FChart.AddSeries('line', 'k', 'n',
    'smooth=true;linewidth=2.2;marker=none').Name := 'height';

  Build;
end;

destructor TTerrainScene.Destroy;
begin
  FChart.Free;
  inherited;
end;

{ Two noise fields instead of one: the first is the terrain, the second moves
  the sampling point sideways, which is what turns round blobs into ridges and
  valleys that look like they were pushed up rather than drawn. }

procedure TTerrainScene.Build;
var
  X, Y, I, N: Integer;
  U, V, Wx, Wy, H: Single;
begin
  N := GSize * GSize;
  MinH := 1.0e9;
  MaxH := -1.0e9;
  MeanH := 0;
  for Y := 0 to GSize - 1 do
    for X := 0 to GSize - 1 do
      begin
        U := X / (GSize - 1);
        V := Y / (GSize - 1);
        Wx := Fbm(U * 3.5 + 11.3, V * 3.5 + 4.7, 3) * FWarp * 0.55;
        Wy := Fbm(U * 3.5 + 21.9, V * 3.5 + 17.1, 3) * FWarp * 0.55;
        H := Fbm(U * 4.2 + Wx, V * 4.2 + Wy, FOct);
        FH[Y * GSize + X] := H;
        if H < MinH then
            MinH := H;
        if H > MaxH then
            MaxH := H;
        MeanH := MeanH + H;
      end;
  MeanH := MeanH / N;

  I := (GSize div 2) * GSize;
  for X := 0 to GSize - 1 do
      Profile[X] := FH[I + X];

  CacheSize := GSize;
  CacheOct := FOct;
  CacheWarp := FWarp;
  Inc(Rebuilds);
end;

procedure TTerrainScene.DrawMap(D: TDrawEngine; const Box: TDERect);
var
  X, Y, B, X0, BL, BU: Integer;
  W, H, Cw, Ch, V, Span: Single;
  Col: TDEColor;

  function BandOf(IX, IY: Integer): Integer;
  var
    T: Single;
  begin
    T := (FH[IY * GSize + IX] - MinH) / Span * 7.99;
    Result := Trunc(T);
    if Result < 0 then
        Result := 0;
    if Result > 7 then
        Result := 7;
  end;

begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  Cw := W / GSize;
  Ch := H / GSize;
  Span := MaxH - MinH;
  if Span < 0.0001 then
      Span := 1;

  { Run length first: a banded row is a short list of constant runs, so one box
    per run draws exactly the same picture as one box per cell, for a fraction
    of the calls.  Eight bands means about eight runs a row, not seventy two. }
  for Y := 0 to GSize - 1 do
    begin
      X := 0;
      while X < GSize do
        begin
          B := BandOf(X, Y);
          X0 := X;
          Inc(X);
          while (X < GSize) and (BandOf(X, Y) = B) do
              Inc(X);
          Col := Hsv(0.56 - 0.50 * (B / 7), 0.62, 0.16 + 0.72 * (B / 7), 1.0);
          Col[3] := 1.0;
          D.FillBox(RectV2(Box[0, 0] + X0 * Cw, Box[0, 1] + Y * Ch,
            Box[0, 0] + X * Cw + 0.7, Box[0, 1] + (Y + 1) * Ch + 0.7), Col);
        end;
    end;

  { Contours only where the band actually steps, vertical then horizontal. }
  for Y := 0 to GSize - 1 do
    for X := 1 to GSize - 1 do
      begin
        B := BandOf(X, Y);
        BL := BandOf(X - 1, Y);
        if BL <> B then
            D.DrawLine(Vec2(Box[0, 0] + X * Cw, Box[0, 1] + Y * Ch),
              Vec2(Box[0, 0] + X * Cw, Box[0, 1] + (Y + 1) * Ch),
              C(0.02, 0.03, 0.05, 0.55), 1.1);
      end;
  for Y := 1 to GSize - 1 do
    for X := 0 to GSize - 1 do
      begin
        B := BandOf(X, Y);
        BU := BandOf(X, Y - 1);
        if BU <> B then
            D.DrawLine(Vec2(Box[0, 0] + X * Cw, Box[0, 1] + Y * Ch),
              Vec2(Box[0, 0] + (X + 1) * Cw, Box[0, 1] + Y * Ch),
              C(0.02, 0.03, 0.05, 0.55), 1.1);
      end;
end;
procedure TTerrainScene.DrawProfile(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, Npts: Integer;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Npts := GSize;
  for I := 0 to Npts - 1 do
    begin
      FChart.Data.SetNumber('k', I, I);
      FChart.Data.SetNumber('n', I, Profile[I] * 100);
    end;
  FChart.Data.RowCount := Npts;
  FChartRows := Npts;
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
    Format('range %.3f  /  mean %.3f  /  %d octaves', [MaxH - MinH, MeanH, FOct]),
    10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'the cut is the middle row of the map, so the chart and the picture are the same numbers',
    10, MutedColor);
end;

procedure TTerrainScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Box: TDERect;
  Clock: TStopwatch;
  CostText: string;
begin
  GSize := Round(Ctx.LiveParam[0]);
  if GSize < 48 then
      GSize := 48;
  if GSize > 96 then
      GSize := 96;
  FOct := Round(Ctx.LiveParam[1]);
  if FOct < 2 then
      FOct := 2;
  if FOct > 6 then
      FOct := 6;
  FWarp := ClampF(Ctx.LiveParam[2], 0, 1);

  Lay := LabLayout(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  DrawHeader(D, Ctx, '309 TERRAIN', 'CONTOUR TERRAIN',
    'a height field, eight contour bands, and the ridgelines fall out of both',
    'Z.DRAWENGINE  /  NOISE + BANDING', 'HEIGHT');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE MAP',
    'band edges are contours, and the warp term is why they are not circles');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'ELEVATION',
    'the middle row of the map, plotted as it is');

  D.Flush;

  { The field only depends on three numbers, so it is built when one of them
    moves and reused otherwise.  A static picture should not pay for itself
    sixty times a second. }
  if (GSize <> CacheSize) or (FOct <> CacheOct) or
    (Abs(FWarp - CacheWarp) > 0.0005) then
    begin
      Clock := TStopwatch.StartNew;
      Build;
      BuildMs := Clock.Elapsed.TotalMilliseconds;
    end;

  Clock := TStopwatch.StartNew;
  DrawMap(D, Box);
  D.Flush;
  DrawMs := Clock.Elapsed.TotalMilliseconds;

  DrawProfile(D, Lay.SignalCell);

  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'GRID',
    Format('%dx%d', [GSize, GSize]),
    Format('%d samples  /  cached until a slider moves', [GSize * GSize]), AccentColor);
  if BuildMs > 0 then
      CostText := Format('%.2f ms', [BuildMs])
  else
      CostText := 'cached';
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'FIELD COST',
    CostText,
    Format('%d octaves  /  %d rebuilds so far', [FOct, Rebuilds]),
    GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'HEIGHT RANGE',
    Format('%.3f', [MaxH - MinH]),
    Format('warp %.2f  /  eight bands', [FWarp]), AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.2f ms', [BuildMs + DrawMs]),
    Format('%.2f build  /  %.2f draw+flush', [BuildMs, DrawMs]), PinkColor);

  DrawFooter(D, Ctx,
    'one more octave is one more multiply per sample, and one more scale of ridge on the map',
    Format('%d samples  /  %d octaves  /  %.2f ms a frame',
    [GSize * GSize, FOct, BuildMs + DrawMs]));
end;

function TTerrainScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('report: terrain:grid=%d octaves=%d warp=%.2f',
    [GSize, FOct, FWarp]));
  ALog.Add(Format('report: terrain:range=%.4f mean=%.4f', [MaxH - MinH, MeanH]));
  ALog.Add(Format('report: terrain:time build=%.3f draw=%.3f rebuilds=%d',
    [BuildMs, DrawMs, Rebuilds]));
  ALog.Add(Format('report: chart:render ok=%s err="%s" rows=%d series=%d',
    [BoolToStr(FChartOk, True), FChartError, FChartRows, FChart.SeriesCount]));

  if GSize < 48 then
    begin
      ALog.Add('report: terrain:fail the field was never sized');
      Ok := False;
    end;
  if (MaxH - MinH) < 0.05 then
    begin
      ALog.Add('report: terrain:fail the field is flat, noise did nothing');
      Ok := False;
    end;
  if Rebuilds < 1 then
    begin
      ALog.Add('report: terrain:fail the field was never built');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('report: terrain:fail chart:' + FChartError);
      Ok := False;
    end;
  if Ok then
      ALog.Add('report: terrain:state=ok')
  else
      ALog.Add('report: terrain:state=fail');
  Result := Ok;
end;

procedure TTerrainScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;



procedure T_309_TerrainLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TTerrainScene.Create;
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

procedure T_309_TerrainLabForm.FormShow(Sender: TObject);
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

procedure T_309_TerrainLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_309_TerrainLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_309_TerrainLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_309_TerrainLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_309_TerrainLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_309_TerrainLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_309_TerrainLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_309_TerrainLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_309_TerrainLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_309_TerrainLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_309_TerrainLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_309_TerrainLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
