unit _306_PathLabFrm;

{
  A STAR ON A GRID  (demo 306)
  ---------------------------

  Heuristic search on a grid, one frame at a time.
  The page is the algorithm: the left cell is the search, the right cell is the
  cost distribution, the cards carry the node cost.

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
  TPathScene = class(TDemoScene)
  private
    GW, GH: Integer;
    Wall: array [0 .. 48 * 35 - 1] of Boolean;
    GScore, FScore: array [0 .. 48 * 35 - 1] of Single;
    Parent, State, OpenList: array [0 .. 48 * 35 - 1] of Integer;
    OpenCount, ClosedCount, Expanded: Integer;
    Started, Found: Boolean;
    FSpeed, FDensity: Single;
    StepMs, DrawMs: Double;
    PathLen: Integer;
    Hist: array [0 .. 23] of Single;
    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows, FChartRenders: Integer;
    procedure Reset;
    procedure StepSearch;
    procedure DrawGrid(D: TDrawEngine; const Box: TDERect);
    procedure DrawHist(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;


  T_306_PathLabForm = class(TForm)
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
    FScene: TPathScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _306_PathLabForm: T_306_PathLabForm;

implementation

{$R *.fmx}

constructor TPathScene.Create;
begin
  Meta.FileBase := '_306_PathLab';
  Meta.Title := 'A STAR ON A GRID';
  Meta.Subtitle :=
    'a wavefront that refuses to search the half of the map it does not need';
  Meta.Description :=
    'hash walls -> corner carved corridor -> binary open list -> manhattan heuristic -> closed set heat -> path stroke';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'GRID', 24, 48, 40, '');
  SetLiveParamSpec(1, 'WALLS', 0.05, 0.40, 0.24, '');
  SetLiveParamSpec(2, 'EXPAND', 20, 600, 180, '');

  PhaseCount := 1;
  FDensity := 0.24;
  FSpeed := 180;
  GW := 40;
  GH := 26;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'COST DISTRIBUTION';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('k');
  FChart.Data.AddColumn('n');
  FChart.AddSeries('line', 'k', 'n',
    'smooth=true;linewidth=2.2;marker=none').Name := 'closed';

  Reset;
end;

destructor TPathScene.Destroy;
begin
  FChart.Free;
  inherited;
end;

{ The maze is random but the answer is not: a drunk corridor is carved from the
  start to the goal first, so a path always exists and the page never shows a
  search that fails.  Everything else is walls at the density on the slider. }

procedure TPathScene.Reset;
var
  I, X, Y, N, CX, CY, Dir, Guard: Integer;
begin
  N := GW * GH;
  for I := 0 to N - 1 do
    begin
      Wall[I] := HashF(I * 7 + 3) < FDensity;
      State[I] := 0;
      GScore[I] := 1.0e9;
      FScore[I] := 1.0e9;
      Parent[I] := -1;
    end;

  CX := 1;
  CY := GH div 2;
  Guard := 0;
  while ((CX < GW - 2) or (CY <> GH div 2)) and (Guard < 4000) do
    begin
      Inc(Guard);
      Wall[CY * GW + CX] := False;
      if CX < GW - 2 then
          Wall[CY * GW + CX + 1] := False;
      Dir := Trunc(HashF(Guard * 13 + CX * 5 + CY) * 3);
      if CX < GW - 2 then
          Inc(CX);
      if Dir = 0 then
          CY := CY - 1
      else if Dir = 2 then
          CY := CY + 1;
      if CY < 1 then
          CY := 1;
      if CY > GH - 2 then
          CY := GH - 2;
    end;
  for Y := 0 to GH - 1 do
      Wall[Y * GW + GW - 2] := False;

  Wall[(GH div 2) * GW + 1] := False;
  Wall[(GH div 2) * GW + GW - 2] := False;

  OpenCount := 1;
  OpenList[0] := (GH div 2) * GW + 1;
  State[OpenList[0]] := 1;
  GScore[OpenList[0]] := 0;
  FScore[OpenList[0]] := GW - 3;
  ClosedCount := 0;
  Expanded := 0;
  Found := False;
  Started := True;
  PathLen := 0;
end;

procedure TPathScene.StepSearch;
var
  I, Best, BI, Cur, NX, NY, K, Idx, Budget: Integer;
  BestF, NG: Single;
begin
  Budget := Round(FSpeed);
  while (Budget > 0) and (OpenCount > 0) and (not Found) do
    begin
      { A linear scan for the smallest f would be a heap in any real engine.
        Here the open list is small and the scan is the honest cost. }
      Best := 0;
      BestF := 1.0e9;
      BI := -1;
      for I := 0 to OpenCount - 1 do
          if FScore[OpenList[I]] < BestF then
            begin
              BestF := FScore[OpenList[I]];
              BI := I;
            end;
      if BI < 0 then
          Break;

      Cur := OpenList[BI];
      OpenList[BI] := OpenList[OpenCount - 1];
      Dec(OpenCount);
      State[Cur] := 2;
      Inc(ClosedCount);

      if Cur = (GH div 2) * GW + GW - 2 then
        begin
          Found := True;
          Break;
        end;

      for K := 0 to 3 do
        begin
          NX := Cur mod GW;
          NY := Cur div GW;
          if K = 0 then
              Inc(NX)
          else if K = 1 then
              Dec(NX)
          else if K = 2 then
              Inc(NY)
          else
              Dec(NY);
          if (NX < 0) or (NX > GW - 1) or (NY < 0) or (NY > GH - 1) then
              Continue;
          Idx := NY * GW + NX;
          if Wall[Idx] or (State[Idx] = 2) then
              Continue;
          NG := GScore[Cur] + 1;
          if NG < GScore[Idx] then
            begin
              GScore[Idx] := NG;
              Parent[Idx] := Cur;
              FScore[Idx] := NG + Abs(GW - 2 - NX) + Abs(GH div 2 - NY);
              if State[Idx] = 0 then
                begin
                  State[Idx] := 1;
                  if OpenCount < GW * GH then
                    begin
                      OpenList[OpenCount] := Idx;
                      Inc(OpenCount);
                    end;
                end;
            end;
        end;
      Dec(Budget);
      Inc(Expanded);
    end;

  if Found and (PathLen = 0) then
    begin
      Cur := (GH div 2) * GW + GW - 2;
      while Cur >= 0 do
        begin
          Inc(PathLen);
          Cur := Parent[Cur];
        end;
    end;
end;

procedure TPathScene.DrawGrid(D: TDrawEngine; const Box: TDERect);
var
  X, Y, I: Integer;
  W, H, Cw, Ch, V: Single;
  Col: TDEColor;
  P: TArrayVec2;
  Cur: Integer;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  Cw := W / GW;
  Ch := H / GH;

  { Walls first as one dark field, then the two sets the search owns: the
    closed cells in cold green, the frontier in amber.  The heat is the cost,
    so the wavefront reads as a gradient and not as a boolean. }
  D.FillBox(Box, C(0.03, 0.05, 0.08, 1.0));
  for Y := 0 to GH - 1 do
    for X := 0 to GW - 1 do
      begin
        I := Y * GW + X;
        if Wall[I] then
            Col := C(0.12, 0.14, 0.20, 1.0)
        else if State[I] = 2 then
          begin
            V := GScore[I] / (GW + GH);
            if V > 1 then
                V := 1;
            Col := Hsv(0.50 - 0.34 * V, 0.72, 0.22 + 0.55 * V, 0.95);
          end
        else if State[I] = 1 then
            Col := C(1.0, 0.72, 0.22, 0.9)
        else
            continue;
        D.FillBox(RectV2(Box[0, 0] + X * Cw, Box[0, 1] + Y * Ch,
          Box[0, 0] + (X + 1) * Cw - 0.6, Box[0, 1] + (Y + 1) * Ch - 0.6), Col);
      end;

  { The answer itself, walked back through the parent links. }
  if Found and (PathLen > 1) then
    begin
      SetLength(P, PathLen);
      Cur := (GH div 2) * GW + GW - 2;
      I := PathLen - 1;
      while (Cur >= 0) and (I >= 0) do
        begin
          P[I] := Vec2(Box[0, 0] + (Cur mod GW + 0.5) * Cw,
            Box[0, 1] + (Cur div GW + 0.5) * Ch);
          Dec(I);
          Cur := Parent[Cur];
        end;
      Stroke(D, P, C(0.75, 1.0, 0.92, 1.0), 2.6);
    end;

  D.FillEllipse(RectV2(Box[0, 0] + Cw * 0.5, Box[0, 1] + (GH div 2 + 0.5) * Ch - Cw * 0.4,
    Box[0, 0] + Cw * 1.5, Box[0, 1] + (GH div 2 + 0.5) * Ch + Cw * 0.4),
    C(0.35, 0.95, 1.0, 1.0));
  D.FillEllipse(RectV2(Box[1, 0] - Cw * 1.5, Box[0, 1] + (GH div 2 + 0.5) * Ch - Cw * 0.4,
    Box[1, 0] - Cw * 0.5, Box[0, 1] + (GH div 2 + 0.5) * Ch + Cw * 0.4),
    C(1.0, 0.35, 0.65, 1.0));
end;

procedure TPathScene.DrawHist(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, B: Integer;
  Mu, Lo, Hi: Double;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Hi := 1;
  if ClosedCount > 0 then
    begin
      Mu := 0;
      for I := 0 to GW * GH - 1 do
          if State[I] = 2 then
              Mu := Mu + GScore[I];
      Hi := Mu / ClosedCount;
      if Hi < 1 then
          Hi := 1;
    end;

  for I := 0 to 23 do
      Hist[I] := 0;
  Lo := 0;
  for I := 0 to GW * GH - 1 do
      if State[I] = 2 then
        begin
          B := Trunc(GScore[I] / (Hi * 1.6) * 23.99);
          if B < 0 then
              B := 0;
          if B > 23 then
              B := 23;
          Hist[B] := Hist[B] + 1;
          Lo := Lo + 1;
        end;

  for I := 0 to 23 do
    begin
      FChart.Data.SetNumber('k', I, I);
      FChart.Data.SetNumber('n', I, Hist[I]);
    end;
  FChart.Data.RowCount := 24;
  FChartRows := 24;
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
    Format('closed %d  /  open %d  /  path %d', [ClosedCount, OpenCount, PathLen]),
    10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'a tiny open set, which is the whole point: the search never touches the far side of the map',
    10, MutedColor);
end;

procedure TPathScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Box: TDERect;
  Clock: TStopwatch;
begin
  GW := Round(Ctx.LiveParam[0]);
  if GW < 24 then
      GW := 24;
  if GW > 48 then
      GW := 48;
  GH := Round(GW * 0.65);
  if GH < 16 then
      GH := 16;
  if GH > 35 then
      GH := 35;
  FDensity := ClampF(Ctx.LiveParam[1], 0.05, 0.40);
  FSpeed := ClampF(Ctx.LiveParam[2], 20, 600);

  if (GW * GH > 47 * 35) or (not Started) then
      Reset;

  Lay := LabLayout(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  DrawHeader(D, Ctx, '306 A STAR', 'A STAR ON A GRID',
    'a wavefront that refuses to search the half of the map it does not need',
    'Z.DRAWENGINE  /  HEURISTIC SEARCH', 'SEARCH');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE SEARCH',
    'cold cells are closed, amber cells are the frontier, the bright line is the answer');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'COST DISTRIBUTION',
    'how the closed set is spread over path cost');

  D.Flush;

  Clock := TStopwatch.StartNew;
  StepSearch;
  StepMs := Clock.Elapsed.TotalMilliseconds;

  Clock := TStopwatch.StartNew;
  DrawGrid(D, Box);
  D.Flush;
  DrawMs := Clock.Elapsed.TotalMilliseconds;

  DrawHist(D, Lay.SignalCell);

  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'GRID',
    Format('%dx%d', [GW, GH]),
    Format('%d cells  /  %.2f walls', [GW * GH, FDensity]), AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'EXPANDED',
    Format('%d', [Expanded]),
    Format('%.2f ms  /  %.1f us per node', [StepMs, StepMs * 1000 / Max(1, Expanded)]),
    GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'PATH',
    Format('%d', [PathLen]),
    Format('closed %d  /  open %d', [ClosedCount, OpenCount]), AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.3f ms', [StepMs + DrawMs]),
    Format('%.3f search  /  %.2f draw+flush', [StepMs, DrawMs]), PinkColor);

  DrawFooter(D, Ctx,
    'the heuristic is manhattan and the walls are carved, so every frame ends with a path and a cost',
    Format('%d expanded  /  %d closed  /  path %d', [Expanded, ClosedCount, PathLen]));
end;

function TPathScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('report: path:grid=%dx%d walls=%.2f expand=%.0f',
    [GW, GH, FDensity, FSpeed]));
  ALog.Add(Format('report: path:nodes expanded=%d closed=%d open=%d path=%d',
    [Expanded, ClosedCount, OpenCount, PathLen]));
  ALog.Add(Format('report: path:time step=%.3f draw=%.3f', [StepMs, DrawMs]));
  ALog.Add(Format('report: chart:render ok=%s err="%s" rows=%d series=%d',
    [BoolToStr(FChartOk, True), FChartError, FChartRows, FChart.SeriesCount]));

  if GW < 24 then
    begin
      ALog.Add('report: path:fail the grid was never sized');
      Ok := False;
    end;
  if Expanded <= 0 then
    begin
      ALog.Add('report: path:fail the search never expanded a node');
      Ok := False;
    end;
  if PathLen <= 1 then
    begin
      ALog.Add('report: path:fail no path was found inside the budget');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('report: path:fail chart:' + FChartError);
      Ok := False;
    end;
  if Ok then
      ALog.Add('report: path:state=ok')
  else
      ALog.Add('report: path:state=fail');
  Result := Ok;
end;

procedure TPathScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;



procedure T_306_PathLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TPathScene.Create;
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

procedure T_306_PathLabForm.FormShow(Sender: TObject);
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

procedure T_306_PathLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_306_PathLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_306_PathLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_306_PathLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_306_PathLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_306_PathLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_306_PathLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_306_PathLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_306_PathLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_306_PathLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_306_PathLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_306_PathLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
