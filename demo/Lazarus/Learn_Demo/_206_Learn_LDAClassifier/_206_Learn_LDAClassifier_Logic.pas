unit _206_Learn_LDAClassifier_Logic;

{$MODE DELPHI}{$H+}

{ ------------------------------------------------------------------------------
  Demo 206: Fisher linear discriminant analysis.

  Three labeled Gaussian clusters are projected from the original two features
  onto the two Fisher axes.  The right panel also paints the nearest-centroid
  decision regions in the projected space, so the separation is visible rather
  than only reported as an accuracy number.

  FisherLDAN comes from Z.Learn; all geometry is drawn through TLearnCanvas.
  ------------------------------------------------------------------------------ }

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.Learn.Type_LIB, Z.Learn,
  LearnDemo.Canvas, LearnDemo.Kit;

type
  TLdaPoint = record
    X1, X2: Double;
    ClassId: Integer;
  end;

  TLdaPoints = array of TLdaPoint;

  TLdaResult = record
    W: TLMatrix;
    MeanX, MeanY: Double;
    ClassCenterX, ClassCenterY: array[0..2] of Double;
    Accuracy: Double;
    ProjMinX, ProjMaxX, ProjMinY, ProjMaxY: Double;
    Info: Integer;
    ModelOK: Boolean;
  end;

function GenerateLdaPoints(const PerClass, Seed: Integer): TLdaPoints;
function TrainLdaModel(const Points: TLdaPoints; out Model: TLdaResult): Boolean;
procedure RenderLdaClassifier(const Points: TLdaPoints;
  const Model: TLdaResult; const C: TLearnCanvas;
  const Width, Height: Integer);
function BuildLdaReport(const Points: TLdaPoints;
  const Model: TLdaResult): string;

implementation

const
  DATA_MIN = -2.0;
  DATA_MAX = 6.5;
  LEFT_X = 24;
  PANEL_Y = 94;
  PANEL_W = 430;
  PANEL_H = 390;
  PANEL2_X = LEFT_X + PANEL_W + 20;
  PLOT_LEFT = 42;
  PROJ_PLOT_LEFT = PANEL2_X + 18;
  { The panel note is drawn at PANEL_Y + 32 with a 10 pt face; starting the
    plot area at 142 cut the descenders of that note.  150 leaves a real gap
    and still keeps the 300 px plot inside the 390 px panel. }
  PLOT_TOP = 150;
  PLOT_W = 396;
  PLOT_H = 300;
  GRID_SIZE = 40;

function ClassColor(const ClassId: Integer): TRColor;
begin
  case ClassId of
    0: Result := VDemoGreen;
    1: Result := VDemoAmber;
  else
    Result := VDemoBlue;
  end;
end;

function ClassDark(const ClassId: Integer): TRColor;
begin
  case ClassId of
    0: Result := RColor(24, 58, 49);
    1: Result := RColor(66, 50, 30);
  else
    Result := RColor(30, 45, 72);
  end;
end;

function GaussNoise: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 1 to 6 do
      Result := Result + Random;
  Result := (Result - 3.0) / 1.5;
end;

function GenerateLdaPoints(const PerClass, Seed: Integer): TLdaPoints;
var
  I, C, Index: Integer;
  BaseX, BaseY: Double;
begin
  RandSeed := Seed;
  SetLength(Result, PerClass * 3);
  Index := 0;
  for C := 0 to 2 do
    begin
      case C of
        0: begin BaseX := 0.0; BaseY := 0.0; end;
        1: begin BaseX := 4.2; BaseY := 0.0; end;
      else
        begin BaseX := 2.0; BaseY := 4.2; end;
      end;
      for I := 0 to PerClass - 1 do
        begin
          Result[Index].X1 := BaseX + 0.72 * GaussNoise;
          Result[Index].X2 := BaseY + 0.72 * GaussNoise;
          Result[Index].ClassId := C;
          Inc(Index);
        end;
    end;
end;

procedure ProjectPoint(const Point: TLdaPoint; const Model: TLdaResult;
  out Q1, Q2: Double);
var
  DX, DY: Double;
begin
  DX := Point.X1 - Model.MeanX;
  DY := Point.X2 - Model.MeanY;
  Q1 := DX * Model.W[0][0] + DY * Model.W[1][0];
  Q2 := DX * Model.W[0][1] + DY * Model.W[1][1];
end;

function NearestClass(const Model: TLdaResult;
  const Q1, Q2: Double): Integer;
var
  C, Best: Integer;
  D, Dist: Double;
begin
  Best := 0;
  Dist := Sqrt(Sqr(Q1 - Model.ClassCenterX[0]) + Sqr(Q2 - Model.ClassCenterY[0]));
  for C := 1 to 2 do
    begin
      D := Sqrt(Sqr(Q1 - Model.ClassCenterX[C]) + Sqr(Q2 - Model.ClassCenterY[C]));
      if D < Dist then
        begin
          Dist := D;
          Best := C;
        end;
    end;
  Result := Best;
end;

function TrainLdaModel(const Points: TLdaPoints; out Model: TLdaResult): Boolean;
var
  XY: TLMatrix;
  I, Info, C: Integer;
  Q1, Q2, Acc: Double;
  ClassTotalX, ClassTotalY: array[0..2] of Double;
  ClassCount: array[0..2] of Integer;
begin
  Result := False;
  Model.Info := -1;
  Model.Accuracy := 0;
  Model.ModelOK := False;
  if Length(Points) < 12 then
      Exit;

  SetLength(XY, Length(Points));
  for I := 0 to Length(Points) - 1 do
    begin
      SetLength(XY[I], 3);
      XY[I][0] := Points[I].X1;
      XY[I][1] := Points[I].X2;
      XY[I][2] := Points[I].ClassId;
    end;

  FisherLDAN(XY, Length(Points), 2, 3, Info, Model.W);
  Model.Info := Info;
  if Info <= 0 then
      Exit;

  Model.MeanX := 0;
  Model.MeanY := 0;
  for I := 0 to Length(Points) - 1 do
    begin
      Model.MeanX := Model.MeanX + Points[I].X1;
      Model.MeanY := Model.MeanY + Points[I].X2;
    end;
  Model.MeanX := Model.MeanX / Length(Points);
  Model.MeanY := Model.MeanY / Length(Points);

  for C := 0 to 2 do
    begin
      ClassTotalX[C] := 0;
      ClassTotalY[C] := 0;
      ClassCount[C] := 0;
    end;

  Model.ProjMinX := 1E30;
  Model.ProjMaxX := -1E30;
  Model.ProjMinY := 1E30;
  Model.ProjMaxY := -1E30;
  for I := 0 to Length(Points) - 1 do
    begin
      ProjectPoint(Points[I], Model, Q1, Q2);
      C := Points[I].ClassId;
      ClassTotalX[C] := ClassTotalX[C] + Q1;
      ClassTotalY[C] := ClassTotalY[C] + Q2;
      Inc(ClassCount[C]);
      if Q1 < Model.ProjMinX then Model.ProjMinX := Q1;
      if Q1 > Model.ProjMaxX then Model.ProjMaxX := Q1;
      if Q2 < Model.ProjMinY then Model.ProjMinY := Q2;
      if Q2 > Model.ProjMaxY then Model.ProjMaxY := Q2;
    end;

  for C := 0 to 2 do
    begin
      if ClassCount[C] > 0 then
        begin
          Model.ClassCenterX[C] := ClassTotalX[C] / ClassCount[C];
          Model.ClassCenterY[C] := ClassTotalY[C] / ClassCount[C];
        end;
    end;

  Acc := 0;
  for I := 0 to Length(Points) - 1 do
    begin
      ProjectPoint(Points[I], Model, Q1, Q2);
      if NearestClass(Model, Q1, Q2) = Points[I].ClassId then
          Acc := Acc + 1;
    end;
  Model.Accuracy := Acc / Length(Points);
  Model.ModelOK := (Model.Accuracy >= 0.95);
  Result := Model.ModelOK;
end;

function MapOriginalX(const V: Double): Double;
begin
  Result := PLOT_LEFT + (V - DATA_MIN) / (DATA_MAX - DATA_MIN) * PLOT_W;
end;

function MapOriginalY(const V: Double): Double;
begin
  Result := PLOT_TOP + (DATA_MAX - V) / (DATA_MAX - DATA_MIN) * PLOT_H;
end;

procedure ProjectedBounds(const Model: TLdaResult;
  out XLo, XHi, YLo, YHi: Double);
var
  Pad: Double;
begin
  { Use one padded range for both the pixel mapping and the decision-region
    grid.  Mixing normalized -1..1 grid coordinates with projected LD
    coordinates would paint a decision map for the wrong space. }
  XLo := Model.ProjMinX;
  XHi := Model.ProjMaxX;
  Pad := Max(0.8, (XHi - XLo) * 0.08);
  XLo := XLo - Pad;
  XHi := XHi + Pad;
  if XHi - XLo < 1.0 then
      XHi := XLo + 1.0;

  YLo := Model.ProjMinY;
  YHi := Model.ProjMaxY;
  Pad := Max(0.8, (YHi - YLo) * 0.08);
  YLo := YLo - Pad;
  YHi := YHi + Pad;
  if YHi - YLo < 1.0 then
      YHi := YLo + 1.0;
end;

function MapProjectedX(const Model: TLdaResult; const V: Double): Double;
var
  Lo, Hi, DummyLo, DummyHi: Double;
begin
  ProjectedBounds(Model, Lo, Hi, DummyLo, DummyHi);
  Result := PROJ_PLOT_LEFT + (V - Lo) / (Hi - Lo) * PLOT_W;
end;

function MapProjectedY(const Model: TLdaResult; const V: Double): Double;
var
  Lo, Hi, DummyLo, DummyHi: Double;
begin
  ProjectedBounds(Model, DummyLo, DummyHi, Lo, Hi);
  Result := PLOT_TOP + (Hi - V) / (Hi - Lo) * PLOT_H;
end;

procedure DrawPanelChrome(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title: string; const Note: string);
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.LineF(X, Y, X + W, Y, VDemoAxis, False);
  C.LineF(X, Y + H, X + W, Y + H, VDemoAxis, False);
  C.LineF(X, Y, X, Y + H, VDemoAxis, False);
  C.LineF(X + W, Y, X + W, Y + H, VDemoAxis, False);
  C.DrawText(Title, X + 14, Y + 10, 13, VDemoText);
  if Note <> '' then
      C.DrawText(Note, X + 14, Y + 32, 10, VDemoMuted);
end;

procedure DrawClassLegend(const C: TLearnCanvas; const X, Y: Integer;
  const StartX: Integer);
var
  Cid, PX: Integer;
begin
  PX := StartX;
  for Cid := 0 to 2 do
    begin
      C.FillCircle(Vec2(PX, Y + 5), 4, ClassColor(Cid));
      C.DrawText(Format('C%d', [Cid]), PX + 9, Y, 9, VDemoMuted);
      Inc(PX, 46);
    end;
  C.DrawText('training labels', X, Y, 9, VDemoMuted);
end;

procedure DrawOriginalPanel(const Points: TLdaPoints; const C: TLearnCanvas);
var
  I, Cid: Integer;
  PX, PY: Double;
begin
  DrawPanelChrome(C, LEFT_X, PANEL_Y, PANEL_W, PANEL_H,
    'ORIGINAL FEATURE SPACE', 'X1 / X2, class labels visible');
  DrawVPlotGrid(C, PLOT_LEFT, PLOT_TOP, PLOT_W, PLOT_H, 5, 5);
  for I := 0 to Length(Points) - 1 do
    begin
      Cid := Points[I].ClassId;
      PX := MapOriginalX(Points[I].X1);
      PY := MapOriginalY(Points[I].X2);
      C.FillCircle(Vec2(PX, PY), 4.6, RColor(10, 14, 22));
      C.FillCircle(Vec2(PX, PY), 3.2, ClassColor(Cid));
    end;
  DrawClassLegend(C, LEFT_X + 16, PANEL_Y + PANEL_H - 16, LEFT_X + 128);
end;

procedure DrawProjectedPanel(const Model: TLdaResult;
  const Points: TLdaPoints; const C: TLearnCanvas);
var
  I, GX, GY, Cid: Integer;
  CellW, CellH, PX, PY, Q1, Q2: Double;
  XLo, XHi, YLo, YHi: Double;
begin
  DrawPanelChrome(C, LEFT_X + PANEL_W + 20, PANEL_Y, PANEL_W, PANEL_H,
    'FISHER DISCRIMINANT PROJECTION',
    Format('LD1 / LD2, nearest-centroid accuracy %.1f%%',
    [Model.Accuracy * 100]));

  CellW := PLOT_W / GRID_SIZE;
  CellH := PLOT_H / GRID_SIZE;
  ProjectedBounds(Model, XLo, XHi, YLo, YHi);
  for GY := 0 to GRID_SIZE - 1 do
    for GX := 0 to GRID_SIZE - 1 do
      begin
        { The background is a cheap nearest-centroid decision map.  It is not
          a second classifier; it explains the linear regions induced by the
          projected class centers. }
        Q1 := XLo + (GX + 0.5) / GRID_SIZE * (XHi - XLo);
        Q2 := YHi - (GY + 0.5) / GRID_SIZE * (YHi - YLo);
        Cid := NearestClass(Model, Q1, Q2);
        C.FillRect(PROJ_PLOT_LEFT + GX * CellW, PLOT_TOP + GY * CellH,
          PROJ_PLOT_LEFT + (GX + 1) * CellW + 0.5,
          PLOT_TOP + (GY + 1) * CellH + 0.5, ClassDark(Cid));
      end;

  for I := 0 to Length(Points) - 1 do
    begin
      ProjectPoint(Points[I], Model, Q1, Q2);
      PX := MapProjectedX(Model, Q1);
      PY := MapProjectedY(Model, Q2);
      C.FillCircle(Vec2(PX, PY), 4.6, RColor(10, 14, 22));
      C.FillCircle(Vec2(PX, PY), 3.2, ClassColor(Points[I].ClassId));
    end;

  for Cid := 0 to 2 do
    begin
      PX := MapProjectedX(Model, Model.ClassCenterX[Cid]);
      PY := MapProjectedY(Model, Model.ClassCenterY[Cid]);
      C.FillCircle(Vec2(PX, PY), 7.5, VDemoText);
      C.FillCircle(Vec2(PX, PY), 5.2, ClassColor(Cid));
    end;

  DrawClassLegend(C, PANEL2_X + 16, PANEL_Y + PANEL_H - 16,
    PANEL2_X + 128);
end;

procedure RenderLdaClassifier(const Points: TLdaPoints;
  const Model: TLdaResult; const C: TLearnCanvas;
  const Width, Height: Integer);
begin
  C.SetSize(Width, Height, VDemoBg);
  DrawVDemoHeader(C, 'Fisher LDA - a projection that keeps classes apart',
    Format('3 classes, %d points; nearest-centroid accuracy %.1f%%',
    [Length(Points), Model.Accuracy * 100]),
    'LDA uses class labels; PCA would ignore them and only chase variance.',
    VDemoAmber);
  DrawOriginalPanel(Points, C);
  DrawProjectedPanel(Model, Points, C);

  DrawVKpiRow(C, 24, 500, 892, 92,
    ['LDA ACC', 'CLASSES', 'POINTS', 'FISHER AXES'],
    [Format('%.1f%%', [Model.Accuracy * 100]), '3',
     IntToStr(Length(Points)), '2'],
    ['nearest centroid', 'labeled', 'balanced', '2-D to 2-D'], VDemoGreen);

  DrawVFooter(C,
    'Fisher LDA maximizes between-class scatter relative to within-class scatter.');
end;

function BuildLdaReport(const Points: TLdaPoints;
  const Model: TLdaResult): string;
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('LDA_CLASSIFIER_SELFTEST');
    Lines.Add(Format('points=%d', [Length(Points)]));
    Lines.Add(Format('info=%d', [Model.Info]));
    Lines.Add(Format('accuracy=%.4f', [Model.Accuracy]));
    Lines.Add(Format('basis=%.4f/%.4f/%.4f/%.4f',
      [Model.W[0][0], Model.W[0][1], Model.W[1][0], Model.W[1][1]]));
    Lines.Add(Format('center0=%.3f/%.3f',
      [Model.ClassCenterX[0], Model.ClassCenterY[0]]));
    Lines.Add(Format('center1=%.3f/%.3f',
      [Model.ClassCenterX[1], Model.ClassCenterY[1]]));
    Lines.Add(Format('center2=%.3f/%.3f',
      [Model.ClassCenterX[2], Model.ClassCenterY[2]]));
    if Model.ModelOK then
        Lines.Add('TOTAL_FAIL=0')
    else
        Lines.Add('TOTAL_FAIL=1');
    Result := Lines.Text;
  finally
      Lines.Free;
  end;
end;

end.
