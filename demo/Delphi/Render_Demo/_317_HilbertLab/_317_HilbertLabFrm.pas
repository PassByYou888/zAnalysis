unit _317_HilbertLabFrm;

{
  HILBERT RANGES  (demo 317)
  ---------------------------

  Locality is the product, and the run count is the invoice.
  The left cell is the curve and the box, the right cell is the run
  counts over time, the cards carry the numbers.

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
  THilbertScene = class(TDemoScene)
  private
    Order: Integer;
    N: Integer;
    DH: array [0 .. 4095] of Integer;
    PX, PY: array [0 .. 4095] of Single;
    InH: array [0 .. 4095] of Boolean;
    InR: array [0 .. 4095] of Boolean;
    RunsH, RunsR: Integer;
    AvgH, AvgR: Single;
    HistH: array [0 .. 63] of Single;
    HistR: array [0 .. 63] of Single;
    HSlots: Integer;
    FFrame: Integer;
    FSpeed, FBox: Single;
    ScanMs, DrawMs: Double;
    QX0, QY0, QX1, QY1: Single;
    LastOrder: Integer;
    procedure BuildIndex;
    procedure HilbertD2XY(AD: Integer; out X, Y: Integer);
    procedure UpdateQuery;
    procedure CountRuns;
    procedure DrawCurve(D: TDrawEngine; const Box: TDERect);
    procedure DrawRuns(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_317_HilbertLabForm = class(TForm)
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
    FScene: THilbertScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _317_HilbertLabForm: T_317_HilbertLabForm;

implementation

{$R *.fmx}

constructor THilbertScene.Create;
begin
  Meta.FileBase := '_317_HilbertLab';
  Meta.Title := 'HILBERT RANGES';
  Meta.Subtitle :=
    'a tall strip is one run per row in row order, and a handful on the curve';
  Meta.Description :=
    'order N curve -> one index per cell -> an animated query box -> cells sorted by curve order collapse into a few runs -> the same box in row order does not';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'ORDER', 3, 5, 5, '');
  SetLiveParamSpec(1, 'SPEED', 0.2, 1.4, 0.55, 'x');
  SetLiveParamSpec(2, 'WIDTH', 0.008, 0.08, 0.018, '');

  PhaseCount := 1;
  Order := 5;
  FSpeed := 0.55;
  FBox := 0.018;
  FFrame := 0;
  LastOrder := 0;

  BuildIndex;
end;

destructor THilbertScene.Destroy;
begin
  inherited;
end;

{ The classic iterative d to (x, y): walk the bits of d two at a time, and fold
  the square back over itself at every level. }
procedure THilbertScene.HilbertD2XY(AD: Integer; out X, Y: Integer);
var
  T, S, RX, RY, Swap: Integer;
begin
  X := 0;
  Y := 0;
  T := AD;
  S := 1;
  while S < N do
    begin
      RX := (T div 2) and 1;
      RY := (T xor RX) and 1;
      if RY = 0 then
        begin
          if RX = 1 then
            begin
              X := S - 1 - X;
              Y := S - 1 - Y;
            end;
          Swap := X;
          X := Y;
          Y := Swap;
        end;
      X := X + S * RX;
      Y := Y + S * RY;
      T := T div 4;
      S := S * 2;
    end;
end;

procedure THilbertScene.BuildIndex;
var
  D, X, Y: Integer;
begin
  N := 1 shl Order;
  for D := 0 to N * N - 1 do
    begin
      HilbertD2XY(D, X, Y);
      PX[D] := (X + 0.5) / N;
      PY[D] := (Y + 0.5) / N;
      DH[Y * N + X] := D;
    end;
  LastOrder := Order;
  HSlots := 0;
end;

{ The query is a tall strip, almost the full height and a few cells wide, and it
  slides across the grid.  That shape is the honest test, because in row order a
  tall strip costs one run per row it touches, no matter how narrow it is, while
  the curve folds the strip into a handful of runs.  A full width strip would go
  the other way, which is why a scan and a box query want different indexes. }
procedure THilbertScene.UpdateQuery;
var
  A, CX, R: Single;
begin
  A := FFrame * 0.030 * FSpeed;
  CX := 0.5 + 0.34 * Sin(A * 0.85);
  R := FBox;

  QX0 := CX - R;
  QX1 := CX + R;
  QY0 := 0.035 + 0.030 * Sin(A * 0.6);
  QY1 := 0.965 - 0.030 * Cos(A * 0.5);
  if QX0 < 0 then
      QX0 := 0;
  if QY0 < 0 then
      QY0 := 0;
  if QX1 > 1 then
      QX1 := 1;
  if QY1 > 1 then
      QY1 := 1;
end;

{ A query box asks for every cell whose centre is inside it.  Sorted by Hilbert
  index those cells arrive in a few runs, which is what makes a range query on a
  space filling curve worth doing.  Sorted by row order the same cells are
  scattered one short run per row. }
procedure THilbertScene.CountRuns;
var
  I, X, Y, CX, CY: Integer;
  InQ: Boolean;
begin
  for I := 0 to N * N - 1 do
    begin
      InH[I] := False;
      InR[I] := False;
    end;

  for Y := 0 to N - 1 do
    for X := 0 to N - 1 do
      begin
        CX := X;
        CY := Y;
        InQ := ((CX + 0.5) / N >= QX0) and ((CX + 0.5) / N <= QX1) and
               ((CY + 0.5) / N >= QY0) and ((CY + 0.5) / N <= QY1);
        if InQ then
          begin
            InH[DH[CY * N + CX]] := True;
            InR[CY * N + CX] := True;
          end;
      end;

  RunsH := 0;
  for I := 0 to N * N - 1 do
    if InH[I] and ((I = 0) or (not InH[I - 1])) then
        Inc(RunsH);
  RunsR := 0;
  for I := 0 to N * N - 1 do
    if InR[I] and ((I = 0) or (not InR[I - 1])) then
        Inc(RunsR);
end;

procedure THilbertScene.DrawCurve(D: TDrawEngine; const Box: TDERect);
var
  I: Integer;
  W, H, S, Ox, Oy, X1, Y1, X2, Y2, T: Single;
  Col: TDEColor;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  if (W < 60) or (H < 60) then
      Exit;
  if W < H then
      S := W * 0.92
  else
      S := H * 0.92;
  Ox := Box[0, 0] + (W - S) * 0.5;
  Oy := Box[0, 1] + (H - S) * 0.5;

  { The visited cells first, dim, so the box has something to sit on. }
  for I := 0 to N * N - 1 do
    if InH[I] then
      begin
        X1 := Ox + (PX[I] - 0.5 / N) * S;
        Y1 := Oy + (PY[I] - 0.5 / N) * S;
        D.FillBox(RectV2(X1, Y1, X1 + S / N, Y1 + S / N), C(0.85, 0.95, 1.0, 0.12));
      end;

  for I := 0 to N * N - 2 do
    begin
      T := I / (N * N - 1);
      Col := Hsv(0.60 - 0.52 * T, 0.62, 0.98);
      X1 := Ox + PX[I] * S;
      Y1 := Oy + PY[I] * S;
      X2 := Ox + PX[I + 1] * S;
      Y2 := Oy + PY[I + 1] * S;
      D.DrawLine(Vec2(X1, Y1), Vec2(X2, Y2), Col, 1.7);
    end;

  D.DrawLine(Vec2(Ox + QX0 * S, Oy + QY0 * S),
    Vec2(Ox + QX1 * S, Oy + QY0 * S), C(0.35, 0.95, 1.0, 0.95), 1.4);
  D.DrawLine(Vec2(Ox + QX1 * S, Oy + QY0 * S),
    Vec2(Ox + QX1 * S, Oy + QY1 * S), C(0.35, 0.95, 1.0, 0.95), 1.4);
  D.DrawLine(Vec2(Ox + QX1 * S, Oy + QY1 * S),
    Vec2(Ox + QX0 * S, Oy + QY1 * S), C(0.35, 0.95, 1.0, 0.95), 1.4);
  D.DrawLine(Vec2(Ox + QX0 * S, Oy + QY1 * S),
    Vec2(Ox + QX0 * S, Oy + QY0 * S), C(0.35, 0.95, 1.0, 0.95), 1.4);
end;

procedure THilbertScene.DrawRuns(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, K: Integer;
  W, H, Xa, Xb, Ya, Yb, Va, Vb, Yg, YMax: Single;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 44, Box[0, 1] + 14, Box[1, 0] - 14, Box[1, 1] - 44);
  W := Plot[1, 0] - Plot[0, 0];
  H := Plot[1, 1] - Plot[0, 1];

  YMax := 1;
  for I := 0 to 63 do
    if HistR[I] > YMax then
        YMax := HistR[I];
  if HistH[0] > YMax then
      YMax := HistH[0];

  for K := 0 to 2 do
    begin
      Yg := Plot[1, 1] - K * 0.5 * H;
      D.DrawLine(Vec2(Plot[0, 0], Yg), Vec2(Plot[1, 0], Yg),
        C(0.22, 0.30, 0.40, 0.9), 1);
      TextAt(D, Box[0, 0] + 6, Yg - 7, 34,
        Format('%.0f', [K * 0.5 * YMax]), 9, MutedColor);
    end;

  Xa := Plot[0, 0];
  for I := 0 to 63 do
    begin
      if I < HSlots then
          Va := HistH[I] / YMax
      else
          Va := 0;
      Xb := Plot[0, 0] + I / 63 * W;
      Yb := Plot[1, 1] - Va * H;
      if I = 0 then
        begin
          Xa := Xb;
          Ya := Yb;
        end
      else
        begin
          D.DrawLine(Vec2(Xa, Ya), Vec2(Xb, Ya), C(0.42, 0.92, 0.86, 1.0), 1.8);
          if Abs(Yb - Ya) > 0.4 then
              D.DrawLine(Vec2(Xb, Ya), Vec2(Xb, Yb), C(0.42, 0.92, 0.86, 1.0), 1.8);
          Xa := Xb;
          Ya := Yb;
        end;
    end;

  Xa := Plot[0, 0];
  for I := 0 to 63 do
    begin
      if I < HSlots then
          Vb := HistR[I] / YMax
      else
          Vb := 0;
      Xb := Plot[0, 0] + I / 63 * W;
      Yb := Plot[1, 1] - Vb * H;
      if I = 0 then
        begin
          Xa := Xb;
          Ya := Yb;
        end
      else
        begin
          D.DrawLine(Vec2(Xa, Ya), Vec2(Xb, Ya), C(1.0, 0.66, 0.30, 0.95), 1.8);
          if Abs(Yb - Ya) > 0.4 then
              D.DrawLine(Vec2(Xb, Ya), Vec2(Xb, Yb), C(1.0, 0.66, 0.30, 0.95), 1.8);
          Xa := Xb;
          Ya := Yb;
        end;
    end;

  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 6,
    Rc[1, 0] - Rc[0, 0] - 36,
    Format('now %d vs %d runs  /  mean over %d frames %.1f vs %.1f',
    [RunsH, RunsR, HSlots, AvgH, AvgR]),
    10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'teal is curve order, amber is row order, and the box is doing the same thing to both',
    10, MutedColor);
end;

procedure THilbertScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Clock: TStopwatch;
  I: Integer;
  Pct: Single;
begin
  Order := Round(Ctx.LiveParam[0]);
  if Order < 2 then
      Order := 2;
  if Order > 5 then
      Order := 5;
  FSpeed := ClampF(Ctx.LiveParam[1], 0.2, 1.4);
  FBox := ClampF(Ctx.LiveParam[2], 0.008, 0.08);

  if Order <> LastOrder then
      BuildIndex;

  Inc(FFrame);
  Lay := LabLayout(Ctx.Width, Ctx.Height);

  DrawHeader(D, Ctx, '317 HILBERT', 'HILBERT RANGES',
    'a tall strip is one run per row in row order, and a handful on the curve',
    'Z.DRAWENGINE  /  SPACE FILLING INDEX', 'QUERY BOX');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE CURVE',
    'the line is the visiting order, blue first and amber last, and the strip is a query that slides');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'RUNS PER FRAME',
    'how many disjoint index runs the same box needs in each order');

  D.Flush;

  Clock := TStopwatch.StartNew;
  UpdateQuery;
  CountRuns;
  for I := 63 downto 1 do
    begin
      HistH[I] := HistH[I - 1];
      HistR[I] := HistR[I - 1];
    end;
  HistH[0] := RunsH;
  HistR[0] := RunsR;
  if HSlots < 64 then
      Inc(HSlots);
  AvgH := 0;
  AvgR := 0;
  for I := 0 to HSlots - 1 do
    begin
      AvgH := AvgH + HistH[I];
      AvgR := AvgR + HistR[I];
    end;
  if HSlots > 0 then
    begin
      AvgH := AvgH / HSlots;
      AvgR := AvgR / HSlots;
    end;
  ScanMs := Clock.Elapsed.TotalMilliseconds;

  Clock := TStopwatch.StartNew;
  DrawCurve(D, CellBoxOf(Lay.StageCell));
  DrawRuns(D, Lay.SignalCell);
  D.Flush;
  DrawMs := Clock.Elapsed.TotalMilliseconds;

  if RunsR > 0 then
      Pct := RunsH * 100 / RunsR
  else
      Pct := 0;

  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'CELL COUNT',
    Format('%d', [N * N]),
    Format('order %d  /  %dx%d cells, one index each', [Order, N, N]), AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'HILBERT RUNS',
    Format('%d', [RunsH]),
    Format('mean %.1f over the sweep  /  one range query per run', [AvgH]), GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'ROW RUNS',
    Format('%d', [RunsR]),
    Format('mean %.1f  /  one run every row it touches', [AvgR]), AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.2f ms', [ScanMs + DrawMs]),
    Format('%.2f scan  /  %.2f draw+flush', [ScanMs, DrawMs]), PinkColor);

  DrawFooter(D, Ctx,
    'a tall strip costs row order one run per row and the curve a handful, whatever the width',
    Format('%d cells  /  %d vs %d runs  /  %.2f ms a frame',
    [N * N, RunsH, RunsR, ScanMs + DrawMs]));
end;

function THilbertScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  I, D, P, X, Y, Steps: Integer;
  Seen: array [0 .. 4095] of Boolean;
  CellCount: Integer;
begin
  Ok := True;
  CellCount := N * N;

  ALog.Add(Format('report: hilbert:order=%d cells=%d speed=%.2f box=%.2f',
    [Order, CellCount, FSpeed, FBox]));
  ALog.Add(Format('report: hilbert:runs hilbert=%d row=%d box=(%.2f,%.2f)-(%.2f,%.2f)',
    [RunsH, RunsR, QX0, QY0, QX1, QY1]));
  ALog.Add(Format('report: hilbert:time=%.3f draw=%.3f slots=%d',
    [ScanMs, DrawMs, HSlots]));

  { The curve must be a permutation of the cells and every consecutive pair must
    be four-neighbours.  A curve that skips or jumps is not a Hilbert curve. }
  for I := 0 to CellCount - 1 do
      Seen[I] := False;
  for D := 0 to CellCount - 1 do
    begin
      HilbertD2XY(D, X, Y);
      if (X < 0) or (Y < 0) or (X >= N) or (Y >= N) then
        begin
          ALog.Add(Format('report: hilbert:fail index %d lands outside the grid', [D]));
          Ok := False;
          Break;
        end;
      P := Y * N + X;
      if Seen[P] then
        begin
          ALog.Add(Format('report: hilbert:fail cell %d,%d is visited twice', [X, Y]));
          Ok := False;
          Break;
        end;
      Seen[P] := True;
    end;

  Steps := 0;
  for D := 0 to CellCount - 2 do
    begin
      HilbertD2XY(D, X, Y);
      HilbertD2XY(D + 1, P, I);
      if (Abs(P - X) + Abs(I - Y)) <> 1 then
        begin
          ALog.Add(Format('report: hilbert:fail step %d jumps instead of stepping', [D]));
          Ok := False;
          Break;
        end;
      Inc(Steps);
    end;

  if RunsR <= 0 then
    begin
      ALog.Add('report: hilbert:fail the query box caught nothing');
      Ok := False;
    end;
  if RunsH > RunsR then
    begin
      ALog.Add(Format('report: hilbert:fail curve order needed %d runs against %d',
        [RunsH, RunsR]));
      Ok := False;
    end;
  if Steps <> CellCount - 1 then
    begin
      ALog.Add(Format('report: hilbert:fail only %d steps were checked', [Steps]));
      Ok := False;
    end;

  if Ok then
      ALog.Add('report: hilbert:state=ok')
  else
      ALog.Add('report: hilbert:state=fail');
  Result := Ok;
end;

procedure THilbertScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;


procedure T_317_HilbertLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := THilbertScene.Create;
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

procedure T_317_HilbertLabForm.FormShow(Sender: TObject);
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

procedure T_317_HilbertLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_317_HilbertLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_317_HilbertLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_317_HilbertLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_317_HilbertLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_317_HilbertLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_317_HilbertLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_317_HilbertLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_317_HilbertLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_317_HilbertLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_317_HilbertLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_317_HilbertLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
