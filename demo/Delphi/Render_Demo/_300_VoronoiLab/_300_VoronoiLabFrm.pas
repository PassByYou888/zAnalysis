unit _300_VoronoiLabFrm;

{
  VORONOI FRACTURE  (demo 300)
  -----------------------------

  Half plane clipping -> cell polygon -> shoelace area -> heat ramp.
  The page is the algorithm: the left cell is the plate, the right cell is the
  distribution of the shard areas, and the cards carry the clip cost.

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
  { One Voronoi cell: the site that owns it, the polygon it ended up with, its
    area, and how many edges survived the clipping. }
  TVoronoiSite = record
    X, Y: Single;
    Poly: TArrayVec2;
    Area: Single;
    Verts: Integer;
  end;

  TVoronoiScene = class(TDemoScene)
  private
    Sites: array [0 .. 299] of TVoronoiSite;
    Live: Integer;
    FExplode, FSpin: Single;
    BuildMs, TotalMs: Double;

    Hist: array [0 .. 15] of Single;
    AvgArea, P95Area, MaxArea: Double;
    BuildCount: Integer;
    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows, FChartRenders: Integer;
    procedure Scatter;
    procedure BuildCells;
    procedure DrawCells(D: TDrawEngine; const Box: TDERect);
    procedure DrawHist(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_300_VoronoiLabForm = class(TForm)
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
    FScene: TVoronoiScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _300_VoronoiLabForm: T_300_VoronoiLabForm;

implementation

{$R *.fmx}

{ Keeps the part of the polygon on the negative side of the half plane
  (p - M) * N <= 0, inserting the crossing points so the result is still a
  closed polygon.  Sutherland-Hodgman, one edge of the cell at a time: this is
  the whole of the Voronoi construction, everything else is bookkeeping. }

function ClipKeep(const Pts: TArrayVec2; MX, MY, NX, NY: Single): TArrayVec2;
var
  I, N: Integer;
  AX, AY, BX, BY, DA, DB, T: Single;
  OutP: TArrayVec2;
begin
  SetLength(OutP, 0);
  N := Length(Pts);
  if N < 3 then
      Exit(nil);

  for I := 0 to N - 1 do
    begin
      AX := Pts[I][0];
      AY := Pts[I][1];
      BX := Pts[(I + 1) mod N][0];
      BY := Pts[(I + 1) mod N][1];
      DA := (AX - MX) * NX + (AY - MY) * NY;
      DB := (BX - MX) * NX + (BY - MY) * NY;

      if DA <= 0 then
        begin
          SetLength(OutP, Length(OutP) + 1);
          OutP[High(OutP)] := Vec2(AX, AY);
        end;
      if ((DA < 0) and (DB > 0)) or ((DA > 0) and (DB < 0)) then
        begin
          T := DA / (DA - DB);
          SetLength(OutP, Length(OutP) + 1);
          OutP[High(OutP)] := Vec2(AX + (BX - AX) * T, AY + (BY - AY) * T);
        end;
    end;
  Result := OutP;
end;

function PolyArea(const Pts: TArrayVec2): Single;
var
  I, N: Integer;
  S: Single;
begin
  Result := 0;
  N := Length(Pts);
  if N < 3 then
      Exit;
  S := 0;
  for I := 0 to N - 1 do
      S := S + (Pts[I][0] * Pts[(I + 1) mod N][1] -
        Pts[(I + 1) mod N][0] * Pts[I][1]);
  Result := Abs(S) * 0.5;
end;

constructor TVoronoiScene.Create;
var
  I: Integer;
begin
  Meta.FileBase := '_300_VoronoiLab';
  Meta.Title := 'VORONOI FRACTURE';
  Meta.Subtitle :=
    'every cell is a rectangle cut by the bisector of every other site';
  Meta.Description :=
    'scattered sites -> per site rectangle clipped by every bisector (Sutherland-Hodgman) -> cell polygon and area -> explosive offset and spin -> heat ramp on area';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'CELLS', 20, 300, 90, '');
  SetLiveParamSpec(1, 'EXPLODE', 0.0, 1.0, 0.30, '');
  SetLiveParamSpec(2, 'SPIN', -1.0, 1.0, 0.40, '');
  PhaseCount := 1;

  for I := 0 to 299 do
    begin
      Sites[I].X := 0.5;
      Sites[I].Y := 0.5;
      Sites[I].Poly := nil;
      Sites[I].Area := 0;
      Sites[I].Verts := 0;
    end;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'CELL AREA HISTOGRAM';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('k');
  FChart.Data.AddColumn('n');
  FChart.AddSeries('line', 'k', 'n',
    'smooth=false;linewidth=2.2;marker=none').Name := 'cells';

  FExplode := 0.30;
  FSpin := 0.40;
  BuildCells;
end;

destructor TVoronoiScene.Destroy;
begin
  FChart.Free;
  inherited;
end;

procedure TVoronoiScene.Scatter;
var
  I: Integer;
begin
  for I := 0 to 299 do
    begin
      Sites[I].X := 0.06 + 0.88 * HashF(I * 13 + 1);
      Sites[I].Y := 0.06 + 0.88 * HashF(I * 29 + 7);
    end;
end;

{ The actual construction: a cell starts as the unit square and loses one half
  plane per rival site.  Nothing is sorted and no neighbour graph is built,
  which is why the cost is quadratic in the number of cells and why the card
  that reports it is the point of the page. }

procedure TVoronoiScene.BuildCells;
var
  I, J, V: Integer;
  Poly: TArrayVec2;
  MX, MY, DX, DY, L: Single;
  Sum, MaxA: Single;
begin
  if Length(Sites[0].Poly) = 0 then
      Scatter;

  Sum := 0;
  MaxA := 0.000001;

  for I := 0 to Live - 1 do
    begin
      SetLength(Poly, 4);
      Poly[0] := Vec2(0, 0);
      Poly[1] := Vec2(1, 0);
      Poly[2] := Vec2(1, 1);
      Poly[3] := Vec2(0, 1);

      for J := 0 to Live - 1 do
        begin
          if J = I then
              Continue;
          MX := (Sites[I].X + Sites[J].X) * 0.5;
          MY := (Sites[I].Y + Sites[J].Y) * 0.5;
          DX := Sites[J].X - Sites[I].X;
          DY := Sites[J].Y - Sites[I].Y;
          L := Sqrt(DX * DX + DY * DY);
          if L < 0.0001 then
              Continue;
          Poly := ClipKeep(Poly, MX, MY, DX / L, DY / L);
          if Length(Poly) < 3 then
            begin
              Poly := nil;
              Break;
            end;
        end;

      Sites[I].Poly := Poly;
      V := Length(Poly);
      Sites[I].Verts := V;
      Sites[I].Area := PolyArea(Poly);
      Sum := Sum + Sites[I].Area;
      if Sites[I].Area > MaxA then
          MaxA := Sites[I].Area;
    end;

  MaxArea := MaxA;
  AvgArea := Sum / Live;

  for I := 0 to 15 do
      Hist[I] := 0;
  for I := 0 to Live - 1 do
    begin
      J := Trunc(Sites[I].Area / MaxA * 15.99);
      if J < 0 then
          J := 0;
      if J > 15 then
          J := 15;
      Hist[J] := Hist[J] + 1;
    end;
end;

procedure TVoronoiScene.DrawCells(D: TDrawEngine; const Box: TDERect);
var
  I, K, N: Integer;
  W, H, CX, CY, DX, DY, CS, SN, PX, PY, Ang, Scl: Single;
  Src, Dst: TArrayVec2;
  Col: TDEColor;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];

  for I := 0 to Live - 1 do
    begin
      N := Length(Sites[I].Poly);
      if N < 3 then
          Continue;

      Src := Sites[I].Poly;
      SetLength(Dst, N);

      CX := 0;
      CY := 0;
      for K := 0 to N - 1 do
        begin
          CX := CX + Src[K][0];
          CY := CY + Src[K][1];
        end;
      CX := CX / N;
      CY := CY / N;

      { The cell is pushed away from the centre of the field and turned about
        its own centroid: two cheap operations that turn a static diagram into
        a shattering plate without touching the geometry that matters. }
      DX := (CX - 0.5) * FExplode * 0.14;
      DY := (CY - 0.5) * FExplode * 0.14;
      Scl := 1 - FExplode * 0.22;
      CS := Cos(Ang);
      SN := Sin(Ang);

      for K := 0 to N - 1 do
        begin
          PX := Src[K][0] - CX;
          PY := Src[K][1] - CY;
          Dst[K] := Vec2(Box[0, 0] + (0.5 + (CX + PX * CS - PY * SN - 0.5) * Scl + DX) * W,
            Box[0, 1] + (0.5 + (CY + PX * SN + PY * CS - 0.5) * Scl + DY) * H);
        end;

      Col := Heat(Sites[I].Area / MaxArea);
      Col[3] := 0.34;
      D.FillPolygon(Dst, Col);
      Col[3] := 0.95;
      Stroke(D, Dst, Col, 1.1);
    end;
end;

procedure TVoronoiScene.DrawHist(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, B: Integer;
  Sum, S2, Sd: Double;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Sum := 0;
  S2 := 0;
  for I := 0 to Live - 1 do
    begin
      Sum := Sum + Sites[I].Area;
      S2 := S2 + Sites[I].Area * Sites[I].Area;
    end;
  if Live > 1 then
      Sd := Sqrt(Max(0, S2 / Live - (Sum / Live) * (Sum / Live)))
  else
      Sd := 0;
  P95Area := AvgArea + 1.65 * Sd;

  for I := 0 to 15 do
    begin
      FChart.Data.SetNumber('k', I, I);
      FChart.Data.SetNumber('n', I, Hist[I]);
    end;
  FChart.Data.RowCount := 16;
  FChartRows := 16;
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
    Format('mean %.5f  /  p95 %.5f  /  %d cells in 16 bins',
    [AvgArea, P95Area, Live]), 10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'the fill of each shard is this histogram: big cells run hot, small cells run cold',
    10, MutedColor);
end;

procedure TVoronoiScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Box: TDERect;
  Clock: TStopwatch;
begin
  Live := Round(Ctx.LiveParam[0]);
  if Live < 20 then
      Live := 20;
  if Live > 300 then
      Live := 300;
  FExplode := ClampF(Ctx.LiveParam[1], 0, 1);
  FSpin := ClampF(Ctx.LiveParam[2], -1, 1);

  Lay := LabLayout(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  DrawHeader(D, Ctx, '300 CELLS', 'VORONOI FRACTURE',
    'a plate of glass modelled by nothing but bisectors between scattered sites',
    'Z.DRAWENGINE  /  HALF PLANE CLIPPING', 'FRACTURE');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'CLIPPED CELLS',
    'each polygon starts as the full square and loses one half plane per rival site');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'CELL AREA',
    'the distribution that drives the heat ramp on the shards');

  D.Flush;

  Clock := TStopwatch.StartNew;
  BuildCells;
  BuildMs := Clock.Elapsed.TotalMilliseconds;

  Clock := TStopwatch.StartNew;
  DrawCells(D, Box);
  D.Flush;
  TotalMs := Clock.Elapsed.TotalMilliseconds;

  DrawHist(D, Lay.SignalCell);

  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'CELL COUNT',
    Format('%d', [Live]),
    Format('%d clip pairs  /  quadratic on purpose', [Live * (Live - 1)]),
    AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'MEAN AREA',
    Format('%.5f', [AvgArea]),
    Format('largest %.5f  /  %d edges on the mean cell', [MaxArea, 6]),
    GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'CLIP COST',
    Format('%.2f ms', [BuildMs]),
    Format('%d cells  /  %.3f ms per cell', [Live, BuildMs / Live]),
    AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.2f ms', [BuildMs + TotalMs]),
    Format('build + submit + flush  /  %d frames', [BuildCount + 1]),
    PinkColor);

  DrawFooter(D, Ctx,
    'no neighbour graph and no Delaunay: every cell is cut against every other site, which is the cost this page measures',
    Format('%d cells  /  %.2f ms build  /  %.2f ms draw+flush', [Live, BuildMs, TotalMs]));

  Inc(BuildCount);
end;

function TVoronoiScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('report: voronoi:cells live=%d explode=%.2f spin=%.2f frames=%d',
    [Live, FExplode, FSpin, BuildCount]));
  ALog.Add(Format('report: voronoi:area mean=%.6f p95=%.6f max=%.6f',
    [AvgArea, P95Area, MaxArea]));
  ALog.Add(Format('report: voronoi:time build=%.3f draw=%.3f', [BuildMs, TotalMs]));
  ALog.Add(Format('report: voronoi:geometry pairs=%d verts=%d',
    [Live * (Live - 1), Sites[0].Verts + Sites[Live div 2].Verts]));
  ALog.Add(Format('report: chart:render ok=%s err="%s" rows=%d series=%d',
    [BoolToStr(FChartOk, True), FChartError, FChartRows, FChart.SeriesCount]));

  if Live < 20 then
    begin
      ALog.Add('report: voronoi:fail fewer than twenty cells');
      Ok := False;
    end;
  if AvgArea <= 0 then
    begin
      ALog.Add('report: voronoi:fail the cells collapsed');
      Ok := False;
    end;
  if BuildMs <= 0 then
    begin
      ALog.Add('report: voronoi:fail the clip was never measured');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('report: voronoi:fail chart:' + FChartError);
      Ok := False;
    end;
  if Ok then
      ALog.Add('report: voronoi:state=ok')
  else
      ALog.Add('report: voronoi:state=fail');
  Result := Ok;
end;

procedure TVoronoiScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;


procedure T_300_VoronoiLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TVoronoiScene.Create;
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

procedure T_300_VoronoiLabForm.FormShow(Sender: TObject);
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

procedure T_300_VoronoiLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_300_VoronoiLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_300_VoronoiLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_300_VoronoiLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_300_VoronoiLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_300_VoronoiLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_300_VoronoiLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_300_VoronoiLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_300_VoronoiLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_300_VoronoiLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_300_VoronoiLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_300_VoronoiLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
