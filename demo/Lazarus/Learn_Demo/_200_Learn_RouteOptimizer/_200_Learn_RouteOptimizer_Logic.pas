unit _200_Learn_RouteOptimizer_Logic;

{$MODE DELPHI}{$H+}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  LearnDemo.Canvas,
  SysUtils, Math, Classes, Z.Core, Z.Learn.Type_LIB,
  Z.MemoryRaster, LearnDemo.Compat, Z.Learn.TSP;

const
  RT_CHART_WIDTH = 940;
  RT_CHART_HEIGHT = 680;
  RT_POINT_COUNT = 14;

type
  TRouteModel = record
    Points: TSPPointArray;
    NNTour, OptTour: TSPTour;
    NNLength, OptLength, Improvement: Double;
    Passes, Evaluations: Integer;
    History: TSPDoubleArray;
    OK: Boolean;
    Message: string;
  end;

function BuildRouteModel(out Model: TRouteModel): Boolean;
function BuildRouteChart(const Model: TRouteModel;
  const Width, Height: Integer): TLearnCanvas;
function BuildRouteReport(const Model: TRouteModel): string;
function BuildRouteInput(const Model: TRouteModel): string;
{ Builds the tour model, runs nearest neighbour plus 2-opt, and renders the page. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;

implementation

procedure AddPoint(var Model: TRouteModel; const X, Y: Double; const Name: string);
var
  N: Integer;
begin
  N := Length(Model.Points);
  SetLength(Model.Points, N + 1);
  Model.Points[N].X := X;
  Model.Points[N].Y := Y;
  Model.Points[N].Name := Name;
end;

function BuildRouteModel(out Model: TRouteModel): Boolean;
var
  Tour: TSPTour;
  Passes, I: Integer;
begin
  Model := Default(TRouteModel);
  AddPoint(Model, 0, 0, 'Depot');
  AddPoint(Model, 18, 24, 'S01');
  AddPoint(Model, 42, 12, 'S02');
  AddPoint(Model, -22, 18, 'S03');
  AddPoint(Model, -34, -12, 'S04');
  AddPoint(Model, 12, -28, 'S05');
  AddPoint(Model, 46, -22, 'S06');
  AddPoint(Model, 62, 8, 'S07');
  AddPoint(Model, 28, 52, 'S08');
  AddPoint(Model, -12, 48, 'S09');
  AddPoint(Model, 54, 40, 'S10');
  AddPoint(Model, 34, -44, 'S11');
  AddPoint(Model, -42, 6, 'S12');
  AddPoint(Model, -8, -40, 'S13');

  NearestNeighborTour(Model.Points, 0, Tour);
  Model.NNTour := Copy(Tour);
  Model.NNLength := TourLength(Model.Points, Tour);
  Model.OptTour := Copy(Tour);
  Model.OptLength := TwoOptImprove(Model.Points, Model.OptTour, 40,
    Passes, Model.History);
  Model.Passes := Passes;
  if Model.NNLength > 0 then
    Model.Improvement := 1 - Model.OptLength / Model.NNLength
  else
    Model.Improvement := 0;
  Model.Evaluations := 0;
  for I := 1 to High(Model.History) do Inc(Model.Evaluations);
  Model.OK := ValidateTour(Model.NNTour, Length(Model.Points)) and
    ValidateTour(Model.OptTour, Length(Model.Points));
  Result := Model.OK;
end;

function MapX(const Model: TRouteModel; const X: Double): Double;
const
  MINX = -52.0;
  MAXX = 72.0;
begin
  Result := 48 + (X - MINX) / (MAXX - MINX) * 500;
end;

function MapY(const Model: TRouteModel; const Y: Double): Double;
const
  MINY = -56.0;
  MAXY = 62.0;
begin
  Result := 444 - (Y - MINY) / (MAXY - MINY) * 320;
end;

procedure DrawRoute(const R: TLearnCanvas; const Model: TRouteModel;
  const Tour: TSPTour; const Color: TRColor; const Width: Integer);
var
  I, J, K: Integer;
  X1, Y1, X2, Y2: Double;
begin
  for I := 0 to High(Tour) do
    begin
      J := Tour[I];
      K := Tour[(I + 1) mod Length(Tour)];
      X1 := MapX(Model, Model.Points[J].X);
      Y1 := MapY(Model, Model.Points[J].Y);
      X2 := MapX(Model, Model.Points[K].X);
      Y2 := MapY(Model, Model.Points[K].Y);
      R.LineF(X1, Y1, X2, Y2, Color, False);
      if Width > 1 then R.LineF(X1 + 1, Y1, X2 + 1, Y2, Color, False);
    end;
end;

function BuildRouteChart(const Model: TRouteModel;
  const Width, Height: Integer): TLearnCanvas;
var
  I, X1, Y1, BarW: Integer;
  MinV, MaxV, V, PX, PY: Double;
  TextY: Double;
begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, DemoBg);
  DrawDemoHeader(Result,
    'Route optimizer - a good first tour, then 2-opt repairs it',
    Format('nearest neighbour %s km  ->  2-opt %s km  |  saved %s',
      [FmtNum(Model.NNLength, 1), FmtNum(Model.OptLength, 1),
       FmtPct(Model.Improvement, 1)]),
    'Nearest neighbour builds; 2-opt reverses crossing segments until no edge swap improves.',
    DemoAccentGreen);

  Result.FillRect(20, 100, 600, 480, DemoPanel);
  Result.DrawText('DELIVERY MAP  /  grey = first tour, green = optimized', 34, 108, 10, DemoText);
  DrawPlotGrid(Result, 48, 124, 500, 320, 5, 5);
  DrawRoute(Result, Model, Model.NNTour, DemoAxis, 1);
  DrawRoute(Result, Model, Model.OptTour, DemoAccentGreen, 2);
  for I := 0 to High(Model.Points) do
    begin
      X1 := Round(MapX(Model, Model.Points[I].X));
      Y1 := Round(MapY(Model, Model.Points[I].Y));
      if I = 0 then
        begin
          Result.FillRect(X1 - 5, Y1 - 5, X1 + 5, Y1 + 5, DemoAccentAmber);
          Result.DrawText('DEPOT', X1 + 8, Y1 - 4, 8, DemoAccentAmber);
        end
      else
        begin
          Result.FillRect(X1 - 3, Y1 - 3, X1 + 3, Y1 + 3, DemoAccentBlue);
          Result.DrawText(Model.Points[I].Name, X1 + 7, Y1 - 4, 8, DemoMuted);
        end;
    end;
  Result.DrawText(Format('stops=%d  nn=%s  opt=%s', [Length(Model.Points) - 1,
    FmtNum(Model.NNLength, 1), FmtNum(Model.OptLength, 1)]), 34, 462, 8, DemoMuted);

  DrawInfoPanel(Result, 620, 100, 300, 330,
    'A courier route is a TSP: the order of stops changes fuel, time and promises.',
    'Last-mile delivery, field service, warehouse pick paths, school bus routes.',
    'Nearest neighbour seed -> segment reversal (2-opt) -> stop when no swap improves.',
    '2-opt is local: it can still settle in a bad valley. Use OR-tools or LKH for hundreds of stops.', DemoAccentGreen);

  Result.FillRect(20, 492, 600, 566, DemoPanel);
  Result.DrawText('BEFORE / AFTER  /  tour length in kilometres', 34, 500, 9, DemoText);
  MaxV := Model.NNLength * 1.1;
  Result.DrawText('nearest neighbour', 34, 520, 8, DemoMuted);
  BarW := Round(330 * Model.NNLength / MaxV);
  Result.FillRect(180, 522, 180 + BarW, 532, DemoAxis);
  Result.DrawText(FmtNum(Model.NNLength, 1), 184 + BarW, 520, 8, DemoMuted);
  Result.DrawText('2-opt', 34, 542, 8, DemoMuted);
  BarW := Round(330 * Model.OptLength / MaxV);
  Result.FillRect(180, 544, 180 + BarW, 554, DemoAccentGreen);
  Result.DrawText(FmtNum(Model.OptLength, 1), 184 + BarW, 542, 8, DemoAccentGreen);
  Result.DrawText(Format('saved %s  in %d passes', [FmtPct(Model.Improvement, 1),
    Model.Passes]), 34, 560, 8, DemoAccentAmber);

  DrawKpiRow(Result, 20, 580, 880, 62,
    ['SAVED', 'PASSES', 'NN LENGTH', '2-OPT LENGTH'],
    [FmtPct(Model.Improvement, 1), IntToStr(Model.Passes),
     FmtNum(Model.NNLength, 1), FmtNum(Model.OptLength, 1)],
    ['vs first tour', 'until stable', 'kilometres', 'kilometres'],
    DemoAccentGreen);
  DrawDemoFooter(Result,
    'RouteOptimizer  |  nearest neighbour + deterministic 2-opt, no external solver.');
end;

function BuildRouteReport(const Model: TRouteModel): string;
var
  I: Integer;
  Lines: TStringList;
  S: string;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('ROUTE OPTIMIZER REPORT');
    Lines.Add('----------------------');
    Lines.Add(Format('points=%d nn=%.2f opt=%.2f saved=%.2f%% passes=%d',
      [Length(Model.Points), Model.NNLength, Model.OptLength,
       Model.Improvement * 100, Model.Passes]));
    S := '';
    for I := 0 to High(Model.OptTour) do
      begin
        if S <> '' then S := S + ' -> ';
        S := S + Model.Points[Model.OptTour[I]].Name;
      end;
    S := S + ' -> ' + Model.Points[Model.OptTour[0]].Name;
    Lines.Add('route=' + S);
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildRouteInput(const Model: TRouteModel): string;
begin
  Result := Format('points=%d depot=0 metric=euclidean',
    [Length(Model.Points)]);
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Model: TRouteModel;
begin
  Result := nil;
  if not BuildRouteModel(Model) then
      Exit;
  Result := BuildRouteChart(Model, Width, Height);
end;

function RunSelfTest: string;
var
  Model: TRouteModel;
  Lines: TStringList;
  Pass: Boolean;
begin
  Pass := True;
  Lines := TStringList.Create;
  try
    BuildRouteModel(Model);
    Lines.Add('ROUTE OPTIMIZER SELFTEST');
    Lines.Add('------------------------');
    Lines.Add(Format('points=%d', [Length(Model.Points)]));
    Lines.Add(Format('nn_length=%.3f', [Model.NNLength]));
    Lines.Add(Format('opt_length=%.3f', [Model.OptLength]));
    Lines.Add(Format('improvement=%.4f', [Model.Improvement]));
    Lines.Add(Format('passes=%d', [Model.Passes]));
    Lines.Add(Format('nn_valid=%s opt_valid=%s',
      [BoolToStr(ValidateTour(Model.NNTour, Length(Model.Points)), True),
       BoolToStr(ValidateTour(Model.OptTour, Length(Model.Points)), True)]));

    if Length(Model.Points) <> RT_POINT_COUNT then Pass := False;
    if not ValidateTour(Model.NNTour, Length(Model.Points)) then Pass := False;
    if not ValidateTour(Model.OptTour, Length(Model.Points)) then Pass := False;
    if Model.OptLength >= Model.NNLength then Pass := False;
    if Model.Improvement < 0.05 then Pass := False;
    if Model.Passes < 1 then Pass := False;

    Lines.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    Lines.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.
