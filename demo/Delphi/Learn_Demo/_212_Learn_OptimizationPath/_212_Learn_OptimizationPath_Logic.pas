unit _212_Learn_OptimizationPath_Logic;

{ ------------------------------------------------------------------------------
  Demo 212: Levenberg-Marquardt path over the Rosenbrock valley.

  Z.Learn MinLM performs the optimization with an analytic gradient and Hessian.
  Every accepted iterate is recorded, so the GUI can show the actual path over a
  log-scaled cost landscape instead of an idealized cartoon.  The report checks
  both the final point and the final cost.
  ------------------------------------------------------------------------------ }

interface

uses
  System.SysUtils, System.Classes, System.Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.Learn.Type_LIB, Z.Learn,
  LearnDemo.Canvas, LearnDemo.Kit;

type
  TOptPoint = record
    X, Y, F: Double;
  end;

  TOptPoints = array of TOptPoint;

  TOptModel = record
    Path: TOptPoints;
    StartX, StartY, FinalX, FinalY, FinalF: Double;
    Iterations, NFunc, Termination: Integer;
    Converged: Boolean;
    ModelOK: Boolean;
  end;

function RunRosenbrockLM(out Model: TOptModel): Boolean;
procedure RenderOptimizationPath(const Model: TOptModel; const C: TLearnCanvas;
  const Width, Height: Integer);
function BuildOptimizationReport(const Model: TOptModel): string;

implementation

const
  PANEL_X = 20;
  PANEL_Y = 98;
  PANEL_W = 560;
  PANEL_H = 432;
  PLOT_X = 72;
  PLOT_Y = 144;
  PLOT_W = 480;
  PLOT_H = 352;
  X_MIN = -1.8;
  X_MAX = 1.8;
  Y_MIN = -0.55;
  Y_MAX = 2.4;
  RIGHT_X = 594;
  RIGHT_Y = 98;
  RIGHT_W = 326;
  RIGHT_H = 432;
  CONV_X = 616;
  CONV_Y = 148;
  CONV_W = 278;
  CONV_H = 344;

function Rosenbrock(const X, Y: Double): Double;
begin
  Result := Sqr(1 - X) + 100 * Sqr(Y - Sqr(X));
end;

function RunRosenbrockLM(out Model: TOptModel): Boolean;
var
  State: TMinLMState;
  X: TLVec;
  Rep: TMinLMReport;
  LastX, LastY: Double;

  procedure RecordPoint(const PX, PY: Double);
  begin
    if (Length(Model.Path) > 0) and
       (Abs(Model.Path[High(Model.Path)].X - PX) < 1e-10) and
       (Abs(Model.Path[High(Model.Path)].Y - PY) < 1e-10) then
        Exit;
    SetLength(Model.Path, Length(Model.Path) + 1);
    Model.Path[High(Model.Path)].X := PX;
    Model.Path[High(Model.Path)].Y := PY;
    Model.Path[High(Model.Path)].F := Rosenbrock(PX, PY);
  end;

begin
  Result := False;
  FillChar(Model, SizeOf(Model), 0);
  Model.ModelOK := False;
  X := LVec(2);
  X[0] := -1.2;
  X[1] := 1.0;
  Model.StartX := X[0];
  Model.StartY := X[1];
  RecordPoint(X[0], X[1]);

  MinLMCreateFGH(2, X, State);
  MinLMSetCond(State, 1e-10, 1e-10, 1e-10, 200);
  MinLMSetXRep(State, True);
  LastX := X[0];
  LastY := X[1];

  while MinLMIteration(State) do
    begin
      if (Abs(State.x[0] - LastX) > 1e-10) or (Abs(State.x[1] - LastY) > 1e-10) then
        begin
          RecordPoint(State.x[0], State.x[1]);
          LastX := State.x[0];
          LastY := State.x[1];
        end;
      State.f := Rosenbrock(State.x[0], State.x[1]);
      if State.NeedFG or State.NeedFGH then
        begin
          State.g[0] := -2 * (1 - State.x[0]) - 400 * State.x[0] *
            (State.x[1] - Sqr(State.x[0]));
          State.g[1] := 200 * (State.x[1] - Sqr(State.x[0]));
        end;
      if State.NeedFGH then
        begin
          State.h[0, 0] := 2 - 400 * (State.x[1] - Sqr(State.x[0])) +
            800 * Sqr(State.x[0]);
          State.h[0, 1] := -400 * State.x[0];
          State.h[1, 0] := -400 * State.x[0];
          State.h[1, 1] := 200;
        end;
    end;

  MinLMResults(State, X, Rep);
  Model.FinalX := X[0];
  Model.FinalY := X[1];
  Model.FinalF := Rosenbrock(X[0], X[1]);
  Model.Iterations := Rep.IterationsCount;
  Model.NFunc := Rep.NFunc;
  Model.Termination := Rep.TerminationType;
  RecordPoint(X[0], X[1]);
  Model.Converged := (Abs(X[0] - 1) < 1e-6) and (Abs(X[1] - 1) < 1e-6) and
    (Model.FinalF < 1e-10);
  Model.ModelOK := Model.Converged and (Length(Model.Path) >= 3);
  Result := Model.ModelOK;
end;

function MapX(const X: Double; const Left, Width: Integer): Double;
begin
  Result := Left + (X - X_MIN) / (X_MAX - X_MIN) * Width;
end;

function MapY(const Y: Double; const Top, Height: Integer): Double;
begin
  Result := Top + (Y_MAX - Y) / (Y_MAX - Y_MIN) * Height;
end;

procedure DrawPanelBox(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title, Subtitle: string);
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.DrawText(Title, X + 12, Y + 8, 10, VDemoText);
  C.DrawText(Subtitle, X + 12, Y + 24, 8, VDemoMuted);
end;

procedure DrawLandscape(const C: TLearnCanvas);
var
  I, J: Integer;
  GX, GY, FX, FY: Double;
  Cost, T, PX, PY, CellW, CellH: Double;
  Col: TRColor;
begin
  CellW := PLOT_W / 48;
  CellH := PLOT_H / 30;
  for I := 0 to 47 do
    for J := 0 to 29 do
      begin
        GX := X_MIN + (I + 0.5) / 48 * (X_MAX - X_MIN);
        GY := Y_MIN + (J + 0.5) / 30 * (Y_MAX - Y_MIN);
        Cost := Rosenbrock(GX, GY);
        T := Log10(1 + Cost) / Log10(1 + 3500);
        T := Max(0.0, Min(1.0, T));
        Col := RasterColor(Round(22 + 210 * T), Round(48 + 150 * T),
          Round(94 - 55 * T), 255);
        PX := PLOT_X + I * CellW;
        PY := PLOT_Y + PLOT_H - (J + 1) * CellH;
        C.FillRect(PX, PY, PX + CellW + 1, PY + CellH + 1, Col);
      end;
  FX := MapX(1.0, PLOT_X, PLOT_W);
  FY := MapY(1.0, PLOT_Y, PLOT_H);
  C.DrawCircle(Vec2(FX, FY), 9, VDemoGreen);
  C.DrawText('optimum', FX + 12, FY - 8, 9, VDemoGreen);
end;

procedure RenderOptimizationPath(const Model: TOptModel; const C: TLearnCanvas;
  const Width, Height: Integer);
var
  I: Integer;
  PX, PY, QX, QY, LastX, LastY, MinLog, MaxLog, VX, VY: Double;
  LogF: Double;
begin
  C.SetSize(Width, Height, VDemoBg);
  DrawVDemoHeader(C, 'Levenberg-Marquardt - following the Rosenbrock valley',
    Format('start (%.1f, %.1f) -> (%.4f, %.4f), f=%.3e',
      [Model.StartX, Model.StartY, Model.FinalX, Model.FinalY, Model.FinalF]),
    'MinLM with analytic gradient and Hessian; every accepted iterate is drawn.',
    VDemoAmber);

  DrawPanelBox(C, PANEL_X, PANEL_Y, PANEL_W, PANEL_H, 'COST LANDSCAPE + LM PATH',
    'dark = low cost, warm = high cost; amber line = accepted iterates');
  DrawLandscape(C);
  C.DrawText('x', PLOT_X + PLOT_W div 2, PLOT_Y + PLOT_H + 16, 9, VDemoMuted);
  C.DrawText('y', PLOT_X - 26, PLOT_Y + PLOT_H div 2, 9, VDemoMuted);

  { Polyline is drawn after the landscape and before markers. }
  LastX := 0;
  LastY := 0;
  for I := 0 to Length(Model.Path) - 1 do
    begin
      PX := MapX(Model.Path[I].X, PLOT_X, PLOT_W);
      PY := MapY(Model.Path[I].Y, PLOT_Y, PLOT_H);
      if I > 0 then
          C.LineF(LastX, LastY, PX, PY, VDemoAmber, False);
      LastX := PX;
      LastY := PY;
    end;
  for I := 0 to Length(Model.Path) - 1 do
    begin
      PX := MapX(Model.Path[I].X, PLOT_X, PLOT_W);
      PY := MapY(Model.Path[I].Y, PLOT_Y, PLOT_H);
      if I = 0 then
          C.FillCircle(Vec2(PX, PY), 4.5, VDemoGreen)
      else if I = High(Model.Path) then
          C.FillCircle(Vec2(PX, PY), 4.5, VDemoRed)
      else
          { Mark every recorded iterate: the path doubles back on rejected
            curvature steps and bare segment ends looked like drawing errors. }
          C.FillCircle(Vec2(PX, PY), 1.6, VDemoAmber);
    end;

  DrawPanelBox(C, RIGHT_X, RIGHT_Y, RIGHT_W, RIGHT_H, 'CONVERGENCE',
    'log10 cost at each recorded iterate');
  DrawVPlotGrid(C, CONV_X, CONV_Y, CONV_W, CONV_H, 4, 4);
  MinLog := Log10(1 + Model.Path[0].F);
  MaxLog := MinLog;
  for I := 1 to Length(Model.Path) - 1 do
    begin
      LogF := Log10(1 + Model.Path[I].F);
      MinLog := Min(MinLog, LogF);
      MaxLog := Max(MaxLog, LogF);
    end;
  if MaxLog - MinLog < 1e-9 then
      MaxLog := MinLog + 1;
  LastX := 0;
  LastY := 0;
  for I := 0 to Length(Model.Path) - 1 do
    begin
      LogF := Log10(1 + Model.Path[I].F);
      VX := CONV_X + I / Max(1, Length(Model.Path) - 1) * CONV_W;
      VY := CONV_Y + (MaxLog - LogF) / (MaxLog - MinLog) * CONV_H;
      if I > 0 then
          C.LineF(LastX, LastY, VX, VY, VDemoBlue, False);
      C.FillCircle(Vec2(VX, VY), 2.0, VDemoBlue);
      LastX := VX;
      LastY := VY;
    end;
  C.DrawText(Format('%.1f', [MaxLog]), CONV_X - 28, CONV_Y - 8, 8, VDemoMuted);
  C.DrawText(Format('%.1f', [MinLog]), CONV_X - 28, CONV_Y + CONV_H - 8, 8, VDemoMuted);
  C.DrawText('iterate', CONV_X + 8, CONV_Y + CONV_H + 8, 8, VDemoMuted);
  C.DrawText('log(1+f)', CONV_X + 8, CONV_Y + 8, 8, VDemoMuted);

  DrawVKpiRow(C, 20, 548, 900, 92,
    ['ITERATIONS', 'FUNCTION CALLS', 'FINAL COST', 'DISTANCE TO OPTIMUM'],
    [IntToStr(Model.Iterations), IntToStr(Model.NFunc),
     Format('%.2e', [Model.FinalF]),
     Format('%.2e', [Sqrt(Sqr(Model.FinalX - 1) + Sqr(Model.FinalY - 1))])],
    ['accepted steps', 'gradient + Hessian', 'Rosenbrock f(x,y)', 'exact target (1, 1)'],
    VDemoAmber);
  C.DrawText(Format('termination type=%d, path points=%d, converged=%s',
    [Model.Termination, Length(Model.Path), BoolToStr(Model.Converged, True)]),
    24, 646, 9, VDemoMuted);
  DrawVFooter(C, 'LM bends the steepest-descent step with curvature; the valley makes plain descent crawl.');
end;

function BuildOptimizationReport(const Model: TOptModel): string;
var
  Lines: TStringList;
  FailCount: Integer;
begin
  Lines := TStringList.Create;
  try
    FailCount := 0;
    if Model.Iterations < 1 then
        Inc(FailCount);
    if Model.NFunc < 10 then
        Inc(FailCount);
    if Length(Model.Path) < 3 then
        Inc(FailCount);
    if Abs(Model.FinalX - 1) > 1e-5 then
        Inc(FailCount);
    if Abs(Model.FinalY - 1) > 1e-5 then
        Inc(FailCount);
    if Model.FinalF > 1e-8 then
        Inc(FailCount);
    if not Model.Converged then
        Inc(FailCount);

    Lines.Add('OPTIMIZATION_PATH_SELFTEST');
    Lines.Add(Format('iterations=%d', [Model.Iterations]));
    Lines.Add(Format('nfunc=%d', [Model.NFunc]));
    Lines.Add(Format('termination=%d', [Model.Termination]));
    Lines.Add(Format('start=%.9f,%.9f', [Model.StartX, Model.StartY]));
    Lines.Add(Format('final=%.9f,%.9f', [Model.FinalX, Model.FinalY]));
    Lines.Add(Format('final_cost=%.12e', [Model.FinalF]));
    Lines.Add(Format('path_points=%d', [Length(Model.Path)]));
    Lines.Add(Format('converged=%s', [BoolToStr(Model.Converged, True)]));
    Lines.Add(Format('TOTAL_FAIL=%d', [FailCount]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.
</content>
