unit _312_LifeLabFrm;

{
  LIFE ON A GRID  (demo 312)
  -------------------------

  Count neighbours, apply two rules, draw what is left.
  The page is the algorithm: the left cell is the field, the right cell is the
  population over time, the cards carry the per generation cost.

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
  TLifeScene = class(TDemoScene)
  private
    GW, GH, N, Gen: Integer;
    CA, CB: array [0 .. 119 * 67 - 1] of Boolean;
    Age: array [0 .. 119 * 67 - 1] of Integer;
    Ghost: array [0 .. 119 * 67 - 1] of Single;
    FSpeed, FSoup: Single;
    StepMs, DrawMs: Double;
    Pop, Births, Deaths: Integer;
    PopHist: array [0 .. 63] of Single;
    HistPos: Integer;
    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows, FChartRenders: Integer;
    procedure Seed;
    procedure Generation;
    procedure DrawCells(D: TDrawEngine; const Box: TDERect);
    procedure DrawPop(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;


  T_312_LifeLabForm = class(TForm)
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
    FScene: TLifeScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _312_LifeLabForm: T_312_LifeLabForm;

implementation

{$R *.fmx}

constructor TLifeScene.Create;
begin
  Meta.FileBase := '_312_LifeLab';
  Meta.Title := 'LIFE ON A GRID';
  Meta.Subtitle :=
    'two rules, one neighbour count, and a population that finds its own level';
  Meta.Description :=
    'hashed soup -> eight neighbour count -> birth and survival masks -> age tinted cells -> population history';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'SPEED', 1, 8, 2, '');
  SetLiveParamSpec(1, 'SOUP', 0.15, 0.45, 0.30, '');
  SetLiveParamSpec(2, 'FADE', 0, 1, 0.55, '');

  PhaseCount := 1;
  GW := 96;
  GH := 54;
  N := GW * GH;
  FSpeed := 2;
  FSoup := 0.30;
  Gen := 0;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'POPULATION';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('k');
  FChart.Data.AddColumn('n');
  FChart.AddSeries('line', 'k', 'n',
    'smooth=true;linewidth=2.2;marker=none').Name := 'alive';

  Seed;
end;

destructor TLifeScene.Destroy;
begin
  FChart.Free;
  inherited;
end;

procedure TLifeScene.Seed;
var
  I: Integer;
begin
  for I := 0 to 119 * 67 - 1 do
    begin
      CA[I] := False;
      CB[I] := False;
      Age[I] := 0;
      Ghost[I] := 0;
    end;
  for I := 0 to N - 1 do
      CA[I] := HashF(I * 7 + 3) < FSoup;
  for I := 0 to 63 do
      PopHist[I] := 0;
  HistPos := 0;
  Gen := 0;
  Pop := 0;
end;

{ Birth on three, survival on two or three, nothing else.  The neighbour count
  is done in one sweep with no branching per cell, and the age array is the only
  extra state: it is what makes an old block look different from a newborn. }

procedure TLifeScene.Generation;
var
  X, Y, I, C, Cnt: Integer;
  A, B: Boolean;
begin
  Births := 0;
  Deaths := 0;
  Pop := 0;
  for Y := 0 to GH - 1 do
    for X := 0 to GW - 1 do
      begin
        I := Y * GW + X;
        Cnt := 0;
        if CA[((Y + GH - 1) mod GH) * GW + ((X + GW - 1) mod GW)] then
            Inc(Cnt);
        if CA[((Y + GH - 1) mod GH) * GW + X] then
            Inc(Cnt);
        if CA[((Y + GH - 1) mod GH) * GW + ((X + 1) mod GW)] then
            Inc(Cnt);
        if CA[Y * GW + ((X + GW - 1) mod GW)] then
            Inc(Cnt);
        if CA[Y * GW + ((X + 1) mod GW)] then
            Inc(Cnt);
        if CA[((Y + 1) mod GH) * GW + ((X + GW - 1) mod GW)] then
            Inc(Cnt);
        if CA[((Y + 1) mod GH) * GW + X] then
            Inc(Cnt);
        if CA[((Y + 1) mod GH) * GW + ((X + 1) mod GW)] then
            Inc(Cnt);

        A := CA[I];
        B := (Cnt = 3) or (A and (Cnt = 2));
        CB[I] := B;
        if B then
          begin
            Inc(Pop);
            if A then
                Inc(Age[I])
            else
              begin
                Age[I] := 0;
                Inc(Births);
              end;
          end
        else
          begin
            if A then
              begin
                Inc(Deaths);
                Age[I] := 0;
              end;
            Age[I] := 0;
          end;
      end;

  for I := 0 to N - 1 do
    begin
      CA[I] := CB[I];
      if CA[I] then
          Ghost[I] := 1.0
      else
          Ghost[I] := Ghost[I] * 0.86;
    end;
  Inc(Gen);
end;

procedure TLifeScene.DrawCells(D: TDrawEngine; const Box: TDERect);
var
  X, Y, I, L: Integer;
  W, H, Cw, Ch, G: Single;
  Col: TDEColor;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  Cw := W / GW;
  Ch := H / GH;

  for Y := 0 to GH - 1 do
    for X := 0 to GW - 1 do
      begin
        I := Y * GW + X;
        if CA[I] then
          begin
            { Age is the colour key: a newborn is teal, an oscillator that has
              been running for two hundred generations is white hot. }
            L := Age[I];
            if L > 40 then
                L := 40;
            Col := Hsv(0.53 - 0.42 * (L / 40), 0.65, 0.55 + 0.45 * (L / 40), 1.0);
            D.FillBox(RectV2(Box[0, 0] + X * Cw, Box[0, 1] + Y * Ch,
              Box[0, 0] + (X + 1) * Cw - 0.5, Box[0, 1] + (Y + 1) * Ch - 0.5), Col);
          end
        else if Ghost[I] > 0.08 then
          begin
            G := Ghost[I];
            D.FillBox(RectV2(Box[0, 0] + X * Cw, Box[0, 1] + Y * Ch,
              Box[0, 0] + (X + 1) * Cw - 0.5, Box[0, 1] + (Y + 1) * Ch - 0.5),
              C(0.16 * G, 0.28 * G, 0.34 * G, 0.55 * G));
          end;
      end;
end;

procedure TLifeScene.DrawPop(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, P: Integer;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  for I := 0 to 63 do
    begin
      P := (HistPos + I) mod 64;
      FChart.Data.SetNumber('k', I, I);
      FChart.Data.SetNumber('n', I, PopHist[P]);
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
    Format('gen %d  /  alive %d  /  born %d  /  died %d', [Gen, Pop, Births, Deaths]),
    10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'the level a soup settles at is not a rule of the game, it is a property of the starting pattern',
    10, MutedColor);
end;

procedure TLifeScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Box: TDERect;
  Clock: TStopwatch;
  K, Gens: Integer;
  Density: Double;
begin
  Gens := Round(Ctx.LiveParam[0]);
  if Gens < 1 then
      Gens := 1;
  if Gens > 8 then
      Gens := 8;
  FSoup := ClampF(Ctx.LiveParam[1], 0.15, 0.45);
  FSpeed := ClampF(Ctx.LiveParam[2], 0, 1);

  if Gen = 0 then
      Seed;

  Lay := LabLayout(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  DrawHeader(D, Ctx, '312 LIFE', 'LIFE ON A GRID',
    'two rules, one neighbour count, and a population that finds its own level',
    'Z.DRAWENGINE  /  CELLULAR AUTOMATON', 'CELLS');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE FIELD',
    'teal is newborn, white is old, and the faint cells are the ones that just died');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'POPULATION',
    'alive cells per generation, last sixty four');

  D.Flush;

  Clock := TStopwatch.StartNew;
  for K := 1 to Gens do
      Generation;
  StepMs := Clock.Elapsed.TotalMilliseconds;

  PopHist[HistPos] := Pop;
  HistPos := (HistPos + 1) mod 64;

  if Pop < 6 then
      Seed;

  Clock := TStopwatch.StartNew;
  DrawCells(D, Box);
  D.Flush;
  DrawMs := Clock.Elapsed.TotalMilliseconds;

  DrawPop(D, Lay.SignalCell);

  Density := Pop / N;
  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'GRID',
    Format('%dx%d', [GW, GH]),
    Format('%d cells  /  wrapped edges', [N]), AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'GENERATION COST',
    Format('%.2f ms', [StepMs]),
    Format('%d per frame  /  %.2f us per gen', [Gens, StepMs * 1000 / Gens]), GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'DENSITY',
    Format('%.3f', [Density]),
    Format('alive %d  /  soup %.2f', [Pop, FSoup]), AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.2f ms', [StepMs + DrawMs]),
    Format('%.2f step  /  %.2f draw+flush', [StepMs, DrawMs]), PinkColor);

  DrawFooter(D, Ctx,
    'birth on exactly three, survive on two or three: every pattern on this page is a consequence of that line',
    Format('%d cells  /  %d gens a frame  /  %.2f ms',
    [N, Gens, StepMs + DrawMs]));
end;

function TLifeScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('report: life:grid=%dx%d gens=%d soup=%.2f', [GW, GH, 2, FSoup]));
  ALog.Add(Format('report: life:pop=%d births=%d deaths=%d gen=%d',
    [Pop, Births, Deaths, Gen]));
  ALog.Add(Format('report: life:time step=%.3f draw=%.3f', [StepMs, DrawMs]));
  ALog.Add(Format('report: chart:render ok=%s err="%s" rows=%d series=%d',
    [BoolToStr(FChartOk, True), FChartError, FChartRows, FChart.SeriesCount]));

  if Gen < 2 then
    begin
      ALog.Add('report: life:fail no generation ever ran');
      Ok := False;
    end;
  if Pop <= 0 then
    begin
      ALog.Add('report: life:fail the grid went extinct');
      Ok := False;
    end;
  if StepMs <= 0 then
    begin
      ALog.Add('report: life:fail the generation was never measured');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('report: life:fail chart:' + FChartError);
      Ok := False;
    end;
  if Ok then
      ALog.Add('report: life:state=ok')
  else
      ALog.Add('report: life:state=fail');
  Result := Ok;
end;

procedure TLifeScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;



procedure T_312_LifeLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TLifeScene.Create;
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

procedure T_312_LifeLabForm.FormShow(Sender: TObject);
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

procedure T_312_LifeLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_312_LifeLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_312_LifeLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_312_LifeLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_312_LifeLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_312_LifeLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_312_LifeLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_312_LifeLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_312_LifeLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_312_LifeLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_312_LifeLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_312_LifeLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
