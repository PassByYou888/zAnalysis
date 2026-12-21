unit _303_BoidsLabFrm;

{
  BOIDS WITH A HASH  (demo 303)
  ---------------------------

  Spatial hash -> nine cell scan -> three forces -> clamped velocity.
  The page is the algorithm: the left cell is the flock, the right cell is the
  speed distribution, the cards carry the per bird cost.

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
  TBoidScene = class(TDemoScene)
  private
    BX, BY, BVX, BVY: array [0 .. 1499] of Single;
    Next: array [0 .. 1499] of Integer;
    Head: array [0 .. 35 * 35 - 1] of Integer;
    Live: Integer;
    FPercept, FSep: Single;
    StepMs, DrawMs: Double;
    SumNeigh, SumSpeed: Double;
    SpeedHist: array [0 .. 23] of Single;
    AvgNeigh, AvgSpeed: Double;
    SampleCount: Integer;
    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows, FChartRenders: Integer;
    procedure Seed;
    procedure Step(const Ctx: TDemoContext);
    procedure DrawFlock(D: TDrawEngine; const Box: TDERect);
    procedure DrawSpeed(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_303_BoidsLabForm = class(TForm)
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
    FScene: TBoidScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _303_BoidsLabForm: T_303_BoidsLabForm;

implementation

{$R *.fmx}

constructor TBoidScene.Create;
var
  I: Integer;
begin
  Meta.FileBase := '_303_BoidsLab';
  Meta.Title := 'BOIDS WITH A HASH';
  Meta.Subtitle :=
    'one thousand birds, nine cells of neighbours each, separation kept honest';
  Meta.Description :=
    'spatial hash grid -> nine cell neighbour scan -> separation alignment cohesion -> clamped speed -> triangle per bird -> speed histogram';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'BOIDS', 100, 1500, 600, '');
  SetLiveParamSpec(1, 'PERCEPTION', 0.02, 0.12, 0.06, '');
  SetLiveParamSpec(2, 'SEPARATION', 0.5, 3.0, 1.6, 'x');
  PhaseCount := 1;

  for I := 0 to 1499 do
    begin
      BX[I] := 0;
      BY[I] := 0;
      BVX[I] := 0;
      BVY[I] := 0;
      Next[I] := -1;
    end;
  for I := 0 to 35 * 35 - 1 do
      Head[I] := -1;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'SPEED HISTOGRAM';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('k');
  FChart.Data.AddColumn('n');
  FChart.AddSeries('line', 'k', 'n',
    'smooth=true;linewidth=2.2;marker=none').Name := 'boids';

  FPercept := 0.06;
  FSep := 1.6;
  Live := 600;
  Seed;
end;

destructor TBoidScene.Destroy;
begin
  FChart.Free;
  inherited;
end;

procedure TBoidScene.Seed;
var
  I: Integer;
  A: Single;
begin
  for I := 0 to Live - 1 do
    begin
      BX[I] := HashF(I * 11 + 2);
      BY[I] := HashF(I * 23 + 5);
      A := HashF(I * 7 + 9) * 6.28318;
      BVX[I] := Cos(A) * 0.06;
      BVY[I] := Sin(A) * 0.06;
    end;
end;

{ A spatial hash and not a neighbour list: the flock is rebuilt into a grid of
  cells every frame, each bird scans only the nine cells around it, and the
  link array is the grid.  Without it the same picture costs N times N. }

procedure TBoidScene.Step(const Ctx: TDemoContext);
const
  G = 32;
var
  I, J, CX, CY, OX, OY, C, K, Count: Integer;
  DX, DY, D2, R2, DT: Single;
  AX, AY, CXsum, CYsum, SX, SY, VX, VY, SP, Inv: Single;
begin
  DT := 0.016;
  if Ctx.Time > 0 then
    begin
      DT := 0.016;
    end;

  R2 := FPercept * FPercept;

  for I := 0 to G * G - 1 do
      Head[I] := -1;
  for I := 0 to Live - 1 do
    begin
      CX := Trunc(BX[I] * G);
      if CX < 0 then
          CX := 0;
      if CX > G - 1 then
          CX := G - 1;
      CY := Trunc(BY[I] * G);
      if CY < 0 then
          CY := 0;
      if CY > G - 1 then
          CY := G - 1;
      C := CY * G + CX;
      Next[I] := Head[C];
      Head[C] := I;
    end;

  SumNeigh := 0;
  SumSpeed := 0;

  for I := 0 to Live - 1 do
    begin
      CX := Trunc(BX[I] * G);
      CY := Trunc(BY[I] * G);
      AX := 0;
      AY := 0;
      CXsum := 0;
      CYsum := 0;
      SX := 0;
      SY := 0;
      Count := 0;

      for OY := -1 to 1 do
        for OX := -1 to 1 do
          begin
            K := (CY + OY) * G + (CX + OX);
            if (CY + OY < 0) or (CY + OY > G - 1) or (CX + OX < 0) or
              (CX + OX > G - 1) then
                Continue;
            J := Head[K];
            while J >= 0 do
              begin
                if J <> I then
                  begin
                    DX := BX[J] - BX[I];
                    DY := BY[J] - BY[I];
                    D2 := DX * DX + DY * DY;
                    if D2 < R2 then
                      begin
                        Inc(Count);
                        AX := AX + BVX[J];
                        AY := AY + BVY[J];
                        CXsum := CXsum + DX;
                        CYsum := CYsum + DY;
                        if D2 > 0.0000001 then
                          begin
                            SX := SX - DX / D2;
                            SY := SY - DY / D2;
                          end;
                      end;
                  end;
                J := Next[J];
              end;
          end;

      VX := BVX[I];
      VY := BVY[I];
      if Count > 0 then
        begin
          Inv := 1 / Count;
          VX := VX + (AX * Inv - VX) * 0.06 + CXsum * Inv * 0.35 +
            SX * 0.000004 * FSep;
          VY := VY + (AY * Inv - VY) * 0.06 + CYsum * Inv * 0.35 +
            SY * 0.000004 * FSep;
        end;

      SP := Sqrt(VX * VX + VY * VY);
      if SP > 0.075 then
        begin
          VX := VX / SP * 0.075;
          VY := VY / SP * 0.075;
        end
      else if SP < 0.03 then
        begin
          if SP < 0.0001 then
            begin
              VX := 0.03;
              VY := 0;
            end
          else
            begin
              VX := VX / SP * 0.03;
              VY := VY / SP * 0.03;
            end;
        end;

      BVX[I] := VX;
      BVY[I] := VY;
      BX[I] := BX[I] + VX * DT * 12;
      BY[I] := BY[I] + VY * DT * 12;

      if BX[I] < 0.01 then
          BX[I] := 1.01;
      if BX[I] > 1.01 then
          BX[I] := 0.01;
      if BY[I] < 0.01 then
          BY[I] := 1.01;
      if BY[I] > 1.01 then
          BY[I] := 0.01;

      SumNeigh := SumNeigh + Count;
      SumSpeed := SumSpeed + Sqrt(VX * VX + VY * VY);
    end;

  if Live > 0 then
    begin
      AvgNeigh := SumNeigh / Live;
      AvgSpeed := SumSpeed / Live;
    end;
end;

procedure TBoidScene.DrawFlock(D: TDrawEngine; const Box: TDERect);
var
  I: Integer;
  W, H, X, Y, A, CS, SN, L, WD: Single;
  P: TArrayVec2;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  SetLength(P, 3);

  for I := 0 to Live - 1 do
    begin
      X := Box[0, 0] + BX[I] * W;
      Y := Box[0, 1] + BY[I] * H;
      A := ArcTan2(BVY[I], BVX[I]);
      CS := Cos(A);
      SN := Sin(A);
      L := 6.0;
      WD := 2.6;
      { A triangle whose nose points where the bird is flying: three vertices,
        no texture, no batch.  The cost of this loop is the cost of the page. }
      P[0] := Vec2(X + CS * L, Y + SN * L);
      P[1] := Vec2(X - CS * L * 0.55 - SN * WD, Y - SN * L * 0.55 + CS * WD);
      P[2] := Vec2(X - CS * L * 0.55 + SN * WD, Y - SN * L * 0.55 - CS * WD);
      D.FillPolygon(P, Heat(Sqrt(BVX[I] * BVX[I] + BVY[I] * BVY[I]) / 0.075));
    end;
end;

procedure TBoidScene.DrawSpeed(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I: Integer;
  Sum, S2, Sd: Double;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  for I := 0 to 23 do
      SpeedHist[I] := 0;
  for I := 0 to Live - 1 do
    begin
      Sum := Trunc(Sqrt(BVX[I] * BVX[I] + BVY[I] * BVY[I]) / 0.075 * 23.99);
      if Sum < 0 then
          Sum := 0;
      if Sum > 23 then
          Sum := 23;
      SpeedHist[Round(Sum)] := SpeedHist[Round(Sum)] + 1;
    end;

  Sum := 0;
  S2 := 0;
  for I := 0 to Live - 1 do
    begin
      Sum := Sum + Sqrt(BVX[I] * BVX[I] + BVY[I] * BVY[I]);
      S2 := S2 + BVX[I] * BVX[I] + BVY[I] * BVY[I];
    end;
  if Live > 1 then
      Sd := Sqrt(Max(0, S2 / Live - (Sum / Live) * (Sum / Live)))
  else
      Sd := 0;

  for I := 0 to 23 do
    begin
      FChart.Data.SetNumber('k', I, I);
      FChart.Data.SetNumber('n', I, SpeedHist[I]);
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
    Format('mean %.4f  /  spread %.4f  /  %d boids in 24 bins',
    [AvgSpeed, Sd, Live]), 10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'speed is clamped at both ends, which is why the histogram has hard walls instead of tails',
    10, MutedColor);
end;

procedure TBoidScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Box: TDERect;
  Clock: TStopwatch;
begin
  Live := Round(Ctx.LiveParam[0]);
  if Live < 100 then
      Live := 100;
  if Live > 1500 then
      Live := 1500;
  FPercept := ClampF(Ctx.LiveParam[1], 0.02, 0.12);
  FSep := ClampF(Ctx.LiveParam[2], 0.5, 3.0);

  Lay := LabLayout(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  DrawHeader(D, Ctx, '303 HASH', 'BOIDS WITH A HASH',
    'a thousand birds, nine cells of neighbours, and a speed clamp that keeps them honest',
    'Z.DRAWENGINE  /  SPATIAL HASH + FLOCKING', 'FLOCK');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE FLOCK',
    'separation, alignment and cohesion over a nine cell neighbourhood, colour by speed');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'SPEED SPREAD',
    'the same numbers the birds are coloured by');

  D.Flush;

  Clock := TStopwatch.StartNew;
  Step(Ctx);
  StepMs := Clock.Elapsed.TotalMilliseconds;

  Clock := TStopwatch.StartNew;
  DrawFlock(D, Box);
  D.Flush;
  DrawMs := Clock.Elapsed.TotalMilliseconds;

  DrawSpeed(D, Lay.SignalCell);

  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'BOID COUNT',
    Format('%d', [Live]),
    Format('%d cells  /  %.2f percept', [32 * 32, FPercept]), AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'AVG NEIGHBOURS',
    Format('%.1f', [AvgNeigh]),
    Format('separation weight %.2fx  /  nine cell scan', [FSep]), GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'FLOCK COST',
    Format('%.2f ms', [StepMs]),
    Format('%.3f us per bird  /  hash rebuild included', [StepMs * 1000 / Live]),
    AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.2f ms', [StepMs + DrawMs]),
    Format('%.2f step  /  %.2f draw+flush', [StepMs, DrawMs]), PinkColor);

  DrawFooter(D, Ctx,
    'without the hash this loop would be N times N and the slider would die at three hundred birds',
    Format('%d boids  /  %.1f neighbours each  /  %.2f ms step', [Live, AvgNeigh, StepMs]));

  Inc(SampleCount);
end;

function TBoidScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('report: boids:live=%d percept=%.3f sep=%.2f frames=%d',
    [Live, FPercept, FSep, SampleCount]));
  ALog.Add(Format('report: boids:neighbours avg=%.2f speed avg=%.4f',
    [AvgNeigh, AvgSpeed]));
  ALog.Add(Format('report: boids:time step=%.3f draw=%.3f', [StepMs, DrawMs]));
  ALog.Add(Format('report: chart:render ok=%s err="%s" rows=%d series=%d',
    [BoolToStr(FChartOk, True), FChartError, FChartRows, FChart.SeriesCount]));

  if Live < 100 then
    begin
      ALog.Add('report: boids:fail the flock is empty');
      Ok := False;
    end;
  if AvgNeigh <= 0 then
    begin
      ALog.Add('report: boids:fail no bird ever sees another (perception too small or hash broken)');
      Ok := False;
    end;
  if StepMs <= 0 then
    begin
      ALog.Add('report: boids:fail the step was never measured');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('report: boids:fail chart:' + FChartError);
      Ok := False;
    end;
  if Ok then
      ALog.Add('report: boids:state=ok')
  else
      ALog.Add('report: boids:state=fail');
  Result := Ok;
end;

procedure TBoidScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;


procedure T_303_BoidsLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TBoidScene.Create;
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

procedure T_303_BoidsLabForm.FormShow(Sender: TObject);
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

procedure T_303_BoidsLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_303_BoidsLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_303_BoidsLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_303_BoidsLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_303_BoidsLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_303_BoidsLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_303_BoidsLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_303_BoidsLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_303_BoidsLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_303_BoidsLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_303_BoidsLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_303_BoidsLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
