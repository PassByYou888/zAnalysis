unit _301_MetaballLabFrm;

{
  METABALL ISOLINE  (demo 301)
  ----------------------------

  Scalar field -> grid sampling -> marching squares -> triple stroke.
  The page is the algorithm: the left cell is the contour, the right cell is
  a slice of the field that produced it.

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
  { One metaball: a centre that wanders on a Lissajous and the mass it carries. }
  TBlob = record
    X, Y: Single;
    M: Single;
  end;

  TMetaballScene = class(TDemoScene)
  private
    Blobs: array [0 .. 23] of TBlob;
    Live: Integer;
    FIso: Single;
    Grid: Integer;
    FieldMs, ContourMs: Double;
    ISOCount, SegCount: Integer;
    SampleCount: Integer;
    AvgField, PeakField: Double;
    Cross: array [0 .. 63] of Single;
    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows, FChartRenders: Integer;
    procedure MoveBlobs(const ATime: Double);
    function FieldAt(const X, Y: Single): Single;
    procedure DrawContours(D: TDrawEngine; const Box: TDERect);
    procedure DrawCross(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_301_MetaballLabForm = class(TForm)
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
    FScene: TMetaballScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _301_MetaballLabForm: T_301_MetaballLabForm;

implementation

{$R *.fmx}

constructor TMetaballScene.Create;
var
  I: Integer;
begin
  Meta.FileBase := '_301_MetaballLab';
  Meta.Title := 'METABALL ISOLINE';
  Meta.Subtitle :=
    'eight wandering masses and the curve where their summed field crosses the threshold';
  Meta.Description :=
    'metaball field on a sampling grid -> marching squares -> iso contour drawn three times for weight -> field cross section on the chart';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'BLOBS', 3, 24, 8, '');
  SetLiveParamSpec(1, 'ISO LEVEL', 0.2, 1.0, 0.5, '');
  SetLiveParamSpec(2, 'GRID', 16, 96, 56, '');
  PhaseCount := 1;

  for I := 0 to 23 do
    begin
      Blobs[I].X := 0.5;
      Blobs[I].Y := 0.5;
      Blobs[I].M := 1;
    end;
  for I := 0 to 63 do
      Cross[I] := 0;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'FIELD CROSS SECTION';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('k');
  FChart.Data.AddColumn('n');
  FChart.AddSeries('line', 'k', 'n',
    'smooth=true;linewidth=2.2;marker=none').Name := 'field';

  FIso := 0.5;
  Grid := 56;
  MoveBlobs(0);
end;

destructor TMetaballScene.Destroy;
begin
  FChart.Free;
  inherited;
end;

{ The masses drift on coprime Lissajous loops, so the picture never repeats on
  a short cycle and every frame has to be re-sampled: there is no cached
  geometry anywhere in this demo. }

procedure TMetaballScene.MoveBlobs(const ATime: Double);
var
  I: Integer;
  T: Double;
begin
  T := ATime;
  for I := 0 to Live - 1 do
    begin
      Blobs[I].X := 0.5 + 0.34 * Sin(T * (0.31 + 0.07 * I) + I * 1.7);
      Blobs[I].Y := 0.5 + 0.32 * Cos(T * (0.27 + 0.05 * I) + I * 2.3);
      Blobs[I].M := 0.6 + 0.5 * HashF(I * 7 + 5);
    end;
end;

{ Sum of inverse square potentials: the cheapest field that still looks like
  liquid, because two nearby masses add up and the iso curve around them fuses
  into one shape long before the circles touch. }

function TMetaballScene.FieldAt(const X, Y: Single): Single;
var
  I: Integer;
  DX, DY: Single;
begin
  Result := 0;
  for I := 0 to Live - 1 do
    begin
      DX := X - Blobs[I].X;
      DY := Y - Blobs[I].Y;
      Result := Result + Blobs[I].M * 0.00005 / Sqr(DX * DX + DY * DY + 0.0004);


    end;
end;

procedure TMetaballScene.DrawContours(D: TDrawEngine; const Box: TDERect);
var
  I, J, N: Integer;
  W, H, CX, CY, V0, V1, V2, V3, T: Single;
  PX, PY: array [0 .. 3] of Single;
  Cnt: Integer;
  Hits: Integer;
  Col: TDEColor;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  N := Grid;
  if N < 8 then
      N := 8;
  Hits := 0;
  SegCount := 0;

  for J := 0 to N - 1 do
    for I := 0 to N - 1 do
      begin
        CX := I / N;
        CY := J / N;
        V0 := FieldAt(CX, CY);
        V1 := FieldAt(CX + 1 / N, CY);
        V2 := FieldAt(CX + 1 / N, CY + 1 / N);
        V3 := FieldAt(CX, CY + 1 / N);

        Hits := 0;
        { One crossing per edge, placed by linear interpolation of the field:
          four edge tests, no lookup table and no ambiguous case table. }
        if ((V0 < FIso) <> (V1 < FIso)) then
          begin
            T := (FIso - V0) / (V1 - V0);
            PX[Hits] := Box[0, 0] + (CX + T / N) * W;
            PY[Hits] := Box[0, 1] + CY * H;
            Inc(Hits);
          end;
        if ((V1 < FIso) <> (V2 < FIso)) then
          begin
            T := (FIso - V1) / (V2 - V1);
            PX[Hits] := Box[0, 0] + (CX + 1 / N) * W;
            PY[Hits] := Box[0, 1] + (CY + T / N) * H;
            Inc(Hits);
          end;
        if ((V2 < FIso) <> (V3 < FIso)) then
          begin
            T := (FIso - V2) / (V3 - V2);
            PX[Hits] := Box[0, 0] + (CX + (1 - T) / N) * W;
            PY[Hits] := Box[0, 1] + (CY + 1 / N) * H;
            Inc(Hits);
          end;
        if ((V3 < FIso) <> (V0 < FIso)) then
          begin
            T := (FIso - V3) / (V0 - V3);
            PX[Hits] := Box[0, 0] + CX * W;
            PY[Hits] := Box[0, 1] + (CY + (1 - T) / N) * H;
            Inc(Hits);
          end;

        if Hits = 2 then
          begin
            D.DrawLine(Vec2(PX[0], PY[0]), Vec2(PX[1], PY[1]),
              C(0.10, 0.62, 0.95, 0.22), 9.0);
            D.DrawLine(Vec2(PX[0], PY[0]), Vec2(PX[1], PY[1]),
              C(0.35, 0.86, 0.98, 0.55), 3.4);
            D.DrawLine(Vec2(PX[0], PY[0]), Vec2(PX[1], PY[1]),
              C(0.92, 1.0, 1.0, 0.95), 1.2);
            Inc(SegCount);
          end
        else if Hits = 4 then
          begin
            { Saddle cell: the two crossings are paired in reading order.  A
              proper marching squares would consult the centre value; the two
              pairings differ by a small diagonal and never break a contour. }
            D.DrawLine(Vec2(PX[0], PY[0]), Vec2(PX[1], PY[1]),
              C(0.10, 0.62, 0.95, 0.22), 9.0);
            D.DrawLine(Vec2(PX[0], PY[0]), Vec2(PX[1], PY[1]),
              C(0.35, 0.86, 0.98, 0.55), 3.4);
            D.DrawLine(Vec2(PX[0], PY[0]), Vec2(PX[1], PY[1]),
              C(0.92, 1.0, 1.0, 0.95), 1.2);
            D.DrawLine(Vec2(PX[2], PY[2]), Vec2(PX[3], PY[3]),
              C(0.10, 0.62, 0.95, 0.22), 9.0);
            D.DrawLine(Vec2(PX[2], PY[2]), Vec2(PX[3], PY[3]),
              C(0.35, 0.86, 0.98, 0.55), 3.4);
            D.DrawLine(Vec2(PX[2], PY[2]), Vec2(PX[3], PY[3]),
              C(0.92, 1.0, 1.0, 0.95), 1.2);
            Inc(SegCount, 2);
          end;
      end;

  ISOCount := SegCount;
  for I := 0 to Live - 1 do
    begin
      Col := Hsv(0.55 + 0.1 * I, 0.55, 0.95, 0.9);
      D.FillEllipse(RectV2(Box[0, 0] + (Blobs[I].X - 0.008) * W,
        Box[0, 1] + (Blobs[I].Y - 0.012) * H,
        Box[0, 0] + (Blobs[I].X + 0.008) * W,
        Box[0, 1] + (Blobs[I].Y + 0.012) * H), Col);
    end;
end;

procedure TMetaballScene.DrawCross(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, J: Integer;
  Sum, Peak: Double;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Sum := 0;
  Peak := 0;
  for I := 0 to 63 do
    begin
      Cross[I] := 0;
      for J := 0 to 15 do
          Cross[I] := Cross[I] + FieldAt(I / 63, J / 15);
      Cross[I] := Cross[I] / 16;
      Sum := Sum + Cross[I];

      if Cross[I] > Peak then
          Peak := Cross[I];
    end;
  AvgField := Sum / 64;
  PeakField := Peak;

  for I := 0 to 63 do
    begin
      FChart.Data.SetNumber('k', I, I);
      FChart.Data.SetNumber('n', I, Cross[I]);
    end;
  FChart.Data.RowCount := 64;
  FChartRows := 64;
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
    Format('column mean %.3f  /  peak %.3f  /  iso %.2f across 64 columns',
    [AvgField, PeakField, FIso]), 10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'each column of the field averaged over sixteen rows: where this line crosses the iso level the contour above must pass',
    10, MutedColor);
end;

procedure TMetaballScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Box: TDERect;
  Clock: TStopwatch;
  I: Integer;
  N: Integer;
begin
  Live := Round(Ctx.LiveParam[0]);
  if Live < 3 then
      Live := 3;
  if Live > 24 then
      Live := 24;
  FIso := ClampF(Ctx.LiveParam[1], 0.2, 1.0);
  N := Round(Ctx.LiveParam[2]);
  if N < 16 then
      N := 16;
  if N > 96 then
      N := 96;
  Grid := N;

  Lay := LabLayout(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  DrawHeader(D, Ctx, '301 ISO', 'METABALL ISOLINE',
    'the curve where eight wandering inverse square potentials add up to the threshold',
    'Z.DRAWENGINE  /  FIELD + MARCHING SQUARES', 'ISO LINE');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'ISO CONTOUR',
    'sampled on a grid, crossed edge by edge, drawn three times for weight');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'FIELD PROFILE',
    'the field averaged down each column, sixteen rows deep');

  D.Flush;

  Clock := TStopwatch.StartNew;
  MoveBlobs(Ctx.Time);
  FieldMs := Clock.Elapsed.TotalMilliseconds;

  Clock := TStopwatch.StartNew;
  DrawContours(D, Box);
  ContourMs := Clock.Elapsed.TotalMilliseconds;

  DrawCross(D, Lay.SignalCell);

  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'BLOB COUNT',
    Format('%d', [Live]),
    Format('iso %.2f  /  grid %d x %d', [FIso, Grid, Grid]), AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'CONTOUR',
    Format('%d seg', [SegCount]),
    Format('%d cells sampled  /  %d crossings', [Grid * Grid, SegCount]),
    GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'FIELD COST',
    Format('%.2f ms', [FieldMs + ContourMs]),
    Format('%.2f ms move  /  %.2f ms contour', [FieldMs, ContourMs]), AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'PEAK',
    Format('%.2f', [PeakField]),
    Format('mean %.2f  /  %d frames', [AvgField, SampleCount + 1]), PinkColor);

  DrawFooter(D, Ctx,
    'nothing is tessellated and nothing is cached: the curve is rebuilt from the field every frame',
    Format('%d blobs  /  %d x %d grid  /  %.2f ms', [Live, Grid, Grid, FieldMs + ContourMs]));

  Inc(SampleCount);
end;

function TMetaballScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('report: metaball:blobs live=%d iso=%.2f grid=%d',
    [Live, FIso, Grid]));
  ALog.Add(Format('report: metaball:contour segs=%d cells=%d',
    [SegCount, Grid * Grid]));
  ALog.Add(Format('report: metaball:field mean=%.4f peak=%.4f',
    [AvgField, PeakField]));
  ALog.Add(Format('report: metaball:time move=%.3f contour=%.3f',
    [FieldMs, ContourMs]));
  ALog.Add(Format('report: chart:render ok=%s err="%s" rows=%d series=%d',
    [BoolToStr(FChartOk, True), FChartError, FChartRows, FChart.SeriesCount]));

  if SegCount < 8 then
    begin
      ALog.Add('report: metaball:fail the contour vanished');
      Ok := False;
    end;
  if PeakField <= 0.05 then
    begin
      ALog.Add('report: metaball:fail the field is flat');
      Ok := False;
    end;
  if ContourMs <= 0 then
    begin
      ALog.Add('report: metaball:fail the contour was never measured');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('report: metaball:fail chart:' + FChartError);
      Ok := False;
    end;
  if Ok then
      ALog.Add('report: metaball:state=ok')
  else
      ALog.Add('report: metaball:state=fail');
  Result := Ok;
end;

procedure TMetaballScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;


procedure T_301_MetaballLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TMetaballScene.Create;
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

procedure T_301_MetaballLabForm.FormShow(Sender: TObject);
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

procedure T_301_MetaballLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_301_MetaballLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_301_MetaballLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_301_MetaballLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_301_MetaballLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_301_MetaballLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_301_MetaballLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_301_MetaballLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_301_MetaballLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_301_MetaballLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_301_MetaballLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_301_MetaballLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
