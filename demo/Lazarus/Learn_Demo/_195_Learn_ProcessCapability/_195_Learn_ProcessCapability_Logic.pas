unit _195_Learn_ProcessCapability_Logic;

{$MODE DELPHI}{$H+}

{ SPC demo: capability indices plus an individuals control chart.

  The process is deliberately capable at first glance but has a slow drift and
  one special-cause excursion.  Cp/Cpk use within-sigma from the moving range;
  Ppk uses the overall standard deviation.  The expected PPM comes from the
  normal tails, not from a pass/fail count. }

interface

uses
  LearnDemo.Canvas,
  SysUtils, Math, Classes,
  Z.Core, Z.Learn.Type_LIB, Z.Learn, Z.MemoryRaster, LearnDemo.Compat;

const
  SPC_PART_COUNT = 240;
  SPC_CHART_WIDTH = 940;
  SPC_CHART_HEIGHT = 680;
  SPC_TARGET = 10.0;
  SPC_LSL = 9.40;
  SPC_USL = 10.60;

type
  TDoubleArray = array of Double;

  TSpcModel = record
    OK: Boolean;
    Message: string;
    Values: TDoubleArray;
    Mean: Double;
    SigmaOverall: Double;
    SigmaWithin: Double;
    MRBar: Double;
    Cp: Double;
    Cpk: Double;
    Ppk: Double;
    PPM: Double;
    UCL: Double;
    LCL: Double;
    Center: Double;
    OutOfControl: Integer;
    MinV, MaxV: Double;
  end;

function GenerateSpcParts(const Count, Seed: Integer;
  out Values: TDoubleArray): Boolean;
function AnalyzeSpc(const Values: TDoubleArray; out Model: TSpcModel): Boolean;
function BuildSpcChart(const Model: TSpcModel;
  const Width, Height: Integer): TLearnCanvas;
function BuildSpcText(const Values: TDoubleArray): string;
function BuildSpcReport(const Model: TSpcModel): string;
function ExportSpcCSV(const Model: TSpcModel; const FileName: string): Boolean;
{ Generates the measured parts, computes Cp/Cpk/Ppk and control limits, and
  renders the page. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;

implementation

function NumText(const V: Double; const Digits: Integer = 4): string;
var
  D: Integer;
begin
  D := Digits;
  if (D < 0) or (D > 12) then D := 4;
  Result := FormatFloat('0.' + StringOfChar('#', D), V);
  Result := StringReplace(Result, ',', '.', [rfReplaceAll]);
end;

function GaussNoise: Double;
var
  U1, U2: Double;
begin
  U1 := 0.0001 + TMT19937.Random * 0.9998;
  U2 := TMT19937.Random;
  Result := Sqrt(-2.0 * Ln(U1)) * Cos(2.0 * Pi * U2);
end;

function GenerateSpcParts(const Count, Seed: Integer;
  out Values: TDoubleArray): Boolean;
var
  I: Integer;
  Drift, Noise: Double;
begin
  Result := False;
  SetLength(Values, 0);
  if Count < 30 then Exit;
  TMT19937.SetSeed(Seed);
  SetLength(Values, Count);
  for I := 0 to Count - 1 do
    begin
      { A gentle tool-wear drift plus one special-cause spike near the end.
        The spike is what a capability index alone tends to average away. }
      Drift := 0.00075 * I;
      Noise := 0.145 * GaussNoise;
      Values[I] := SPC_TARGET + Drift + Noise;
      if I = Count - 12 then Values[I] := Values[I] + 0.52;
    end;
  Result := True;
end;

function AnalyzeSpc(const Values: TDoubleArray; out Model: TSpcModel): Boolean;
var
  I, N, OOC: Integer;
  Sum, SumSq, MRSum, S: Double;
begin
  Result := False;
  Model := Default(TSpcModel);
  N := Length(Values);
  if N < 30 then
    begin
      Model.Message := 'need at least 30 parts';
      Exit;
    end;

  Sum := 0;
  SumSq := 0;
  for I := 0 to N - 1 do
    begin
      Sum := Sum + Values[I];
      SumSq := SumSq + Values[I] * Values[I];
    end;
  Model.Mean := Sum / N;
  Model.SigmaOverall := Sqrt(Max(0.0, (SumSq - N * Model.Mean * Model.Mean) / (N - 1)));

  MRSum := 0;
  for I := 1 to N - 1 do MRSum := MRSum + Abs(Values[I] - Values[I - 1]);
  Model.MRBar := MRSum / (N - 1);
  { d2 for n=2 is 1.128; within sigma is the short-term voice of the process. }
  Model.SigmaWithin := Model.MRBar / 1.128;

  if Model.SigmaWithin < 1.0E-9 then Model.Cp := 0
  else Model.Cp := (SPC_USL - SPC_LSL) / (6.0 * Model.SigmaWithin);
  if Model.SigmaWithin < 1.0E-9 then Model.Cpk := 0
  else Model.Cpk := Min((SPC_USL - Model.Mean), (Model.Mean - SPC_LSL)) /
      (3.0 * Model.SigmaWithin);
  if Model.SigmaOverall < 1.0E-9 then Model.Ppk := 0
  else Model.Ppk := Min((SPC_USL - Model.Mean), (Model.Mean - SPC_LSL)) /
      (3.0 * Model.SigmaOverall);

  Model.Center := Model.Mean;
  Model.UCL := Model.Mean + 2.66 * Model.MRBar;
  Model.LCL := Model.Mean - 2.66 * Model.MRBar;
  OOC := 0;
  Model.MinV := Values[0];
  Model.MaxV := Values[0];
  for I := 0 to N - 1 do
    begin
      if Values[I] < Model.MinV then Model.MinV := Values[I];
      if Values[I] > Model.MaxV then Model.MaxV := Values[I];
      if (Values[I] > Model.UCL) or (Values[I] < Model.LCL) then Inc(OOC);
    end;
  Model.OutOfControl := OOC;

  S := (NormalDistribution((SPC_USL - Model.Mean) / Model.SigmaOverall) -
    NormalDistribution((SPC_LSL - Model.Mean) / Model.SigmaOverall)) * 1000000.0;
  Model.PPM := Max(0.0, 1000000.0 - S);

  Model.Values := Values;
  Model.OK := True;
  Model.Message := Format('Cp=%.3f Cpk=%.3f Ppk=%.3f PPM=%.0f', [
    Model.Cp, Model.Cpk, Model.Ppk, Model.PPM]);
  Result := True;
end;

function BuildSpcChart(const Model: TSpcModel;
  const Width, Height: Integer): TLearnCanvas;
const
  LEFT_X = 56;
  TOP_Y = 118;
  TOP_W = 540;
  TOP_H = 214;
  BOT_Y = 378;
  BOT_H = 150;
  PANEL_X = 620;
  PANEL_Y = 104;
  PANEL_W = 300;
  PANEL_H = 462;
const
  BINS = 26;
var
  I, B: Integer;
  X0, X1, YBase, YTop, BinW, V, Count, Dens, MaxDens: Double;
  Step, CurveX, CurveY, PrevX, PrevY: Double;
  BinCounts: array[0..BINS - 1] of Integer;
  XMin, XMax, YLo, YHi: Double;

  function MapHistX(const V: Double): Double;
  begin
    Result := LEFT_X + (V - XMin) / (XMax - XMin) * TOP_W;
  end;

  function MapIndexX(const I: Integer): Double;
  begin
    if Length(Model.Values) <= 1 then Result := LEFT_X
    else Result := LEFT_X + I / (Length(Model.Values) - 1) * TOP_W;
  end;

  function MapValueY(const V: Double): Double;
  begin
    Result := BOT_Y + BOT_H - (V - YLo) / (YHi - YLo) * BOT_H;
  end;

  function MapDensY(const D: Double): Double;
  begin
    Result := TOP_Y + TOP_H - (D / MaxDens) * TOP_H;
  end;

begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, DemoBg);
  DrawDemoHeader(Result,
    'Process capability - a Cpk number is not a control chart',
    'Cp says the voice of the process fits the spec; it does not say the process is stable.',
    'I-MR chart -> within sigma -> Cp/Cpk/Ppk -> normal-tail PPM.',
    DemoAccentAmber);

  XMin := SPC_LSL - 3.2 * Model.SigmaOverall;
  XMax := SPC_USL + 3.2 * Model.SigmaOverall;
  YLo := Min(Model.MinV, Model.LCL) - 0.04;
  YHi := Max(Model.MaxV, Model.UCL) + 0.04;
  if YHi - YLo < 0.10 then
    begin
      YLo := YLo - 0.05;
      YHi := YHi + 0.05;
    end;
  for I := 0 to BINS - 1 do BinCounts[I] := 0;
  for I := 0 to High(Model.Values) do
    begin
      B := Trunc((Model.Values[I] - XMin) / (XMax - XMin) * BINS);
      if B < 0 then B := 0;
      if B > BINS - 1 then B := BINS - 1;
      Inc(BinCounts[B]);
    end;

  Result.FillRect(LEFT_X - 34, TOP_Y - 24, LEFT_X + TOP_W + 8, TOP_Y + TOP_H + 30,
    DemoPanel);
  Result.DrawText('Distribution vs specification', LEFT_X - 26, TOP_Y - 19, 11, DemoText);
  DrawPlotGrid(Result, LEFT_X, TOP_Y, TOP_W, TOP_H, 4, 5);
  Step := (XMax - XMin) / BINS;
  BinW := (TOP_W / BINS) - 2;
  YBase := TOP_Y + TOP_H;
  MaxDens := 0;
  for I := 0 to BINS - 1 do
    begin
      Dens := BinCounts[I] / Max(1, Length(Model.Values)) / Step;
      if Dens > MaxDens then MaxDens := Dens;
    end;
  if MaxDens < 1.0E-9 then MaxDens := 1
  else MaxDens := MaxDens * 1.10;
  for I := 0 to BINS - 1 do
    begin
      X0 := LEFT_X + I * (TOP_W / BINS) + 1;
      Count := BinCounts[I];
      Dens := Count / Max(1, Length(Model.Values)) / Step;
      YTop := MapDensY(Dens);
      Result.FillRect(Round(X0), Round(YTop), Round(X0 + BinW), Round(YBase),
        DemoAccentBlue);
    end;

  { Specification limits and the fitted normal density. }
  Result.LineF(MapHistX(SPC_LSL), TOP_Y, MapHistX(SPC_LSL), YBase, DemoAccentRed, False);
  Result.LineF(MapHistX(SPC_USL), TOP_Y, MapHistX(SPC_USL), YBase, DemoAccentRed, False);
  { The histogram has no numeric x axis, so the limit value is printed next to
    its name; otherwise the reader cannot tell where 9.40 actually sits. }
  Result.DrawText(Format('LSL %.2f', [SPC_LSL]),
    Round(MapHistX(SPC_LSL)) + 4, TOP_Y + 4, 9, DemoAccentRed);
  Result.DrawText(Format('USL %.2f', [SPC_USL]),
    Round(MapHistX(SPC_USL)) - 58, TOP_Y + 4, 9, DemoAccentRed);
  PrevX := 0; PrevY := 0;
  for I := 0 to 80 do
    begin
      V := XMin + (XMax - XMin) * I / 80.0;
      Dens := Exp(-0.5 * Sqr((V - Model.Mean) / Model.SigmaOverall)) /
        (Model.SigmaOverall * Sqrt(2.0 * Pi));
      CurveX := MapHistX(V);
      CurveY := MapDensY(Dens);
      if I = 0 then
          Result.LineF(CurveX, CurveY, CurveX, CurveY, DemoAccentAmber, False)
      else
          Result.LineF(PrevX, PrevY, CurveX, CurveY, DemoAccentAmber, False);
      PrevX := CurveX;
      PrevY := CurveY;
    end;

  Result.FillRect(LEFT_X - 34, BOT_Y - 24, LEFT_X + TOP_W + 8, BOT_Y + BOT_H + 30,
    DemoPanel);
  Result.DrawText('Individuals chart: drift and special cause', LEFT_X - 26, BOT_Y - 19, 11, DemoText);
  DrawPlotGrid(Result, LEFT_X, BOT_Y, TOP_W, BOT_H, 3, 5);
  Result.LineF(LEFT_X, MapValueY(Model.UCL), LEFT_X + TOP_W, MapValueY(Model.UCL),
    DemoAccentRed, False);
  Result.LineF(LEFT_X, MapValueY(Model.LCL), LEFT_X + TOP_W, MapValueY(Model.LCL),
    DemoAccentRed, False);
  Result.LineF(LEFT_X, MapValueY(Model.Center), LEFT_X + TOP_W, MapValueY(Model.Center),
    DemoMuted, False);
  Result.DrawText('UCL', LEFT_X + TOP_W + 4, Round(MapValueY(Model.UCL)) - 6, 9, DemoAccentRed);
  Result.DrawText('LCL', LEFT_X + TOP_W + 4, Round(MapValueY(Model.LCL)) - 6, 9, DemoAccentRed);
  PrevX := 0; PrevY := 0;
  for I := 0 to High(Model.Values) do
    begin
      X1 := MapIndexX(I);
      YTop := MapValueY(Model.Values[I]);
      if (Model.Values[I] > Model.UCL) or (Model.Values[I] < Model.LCL) then
        begin
          Result.FillRect(Round(X1) - 3, Round(YTop) - 3, Round(X1) + 4, Round(YTop) + 4,
            DemoAccentRed);
        end;
      if I > 0 then Result.LineF(PrevX, PrevY, X1, YTop, DemoAccentBlue, False);
      PrevX := X1;
      PrevY := YTop;
    end;
  Result.DrawText('part index', LEFT_X + TOP_W - 48, BOT_Y + BOT_H + 8, 9, DemoMuted);

  DrawInfoPanel(Result, PANEL_X, PANEL_Y, PANEL_W, PANEL_H,
    'Cp compares specification width with process width. Cpk adds centering. ' +
    'Neither is valid if the control chart shows drift or special causes.',
    'Automotive tolerances, semiconductor CD, pharma fill-finish, food weight control.',
    'I-MR chart -> moving-range sigma -> Cp/Cpk/Ppk -> normal-tail PPM.',
    'Normality is an assumption. Gauge R&R can dominate a tight tolerance. ' +
    'Spec limits are not customer requirements by themselves. Check stability first.',
    DemoAccentAmber);

  DrawKpiRow(Result, 20, 580, 580, 62,
    ['Cp', 'Cpk', 'EXPECTED PPM', 'OUT OF CONTROL'],
    [NumText(Model.Cp, 3), NumText(Model.Cpk, 3), FmtNum(Model.PPM, 0),
     IntToStr(Model.OutOfControl)],
    ['width only', 'centering + width', 'normal tails', 'special causes'],
    DemoAccentAmber);

  DrawDemoFooter(Result,
    'Synthetic 240-part run with tool-wear drift and one injected excursion.');
end;

function BuildSpcText(const Values: TDoubleArray): string;
var
  I, N: Integer;
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('part_index,value');
    N := Min(Length(Values), 80);
    for I := 0 to N - 1 do
      Lines.Add(Format('%d,%s', [I, NumText(Values[I], 4)]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildSpcReport(const Model: TSpcModel): string;
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('PROCESS CAPABILITY / I-MR');
    Lines.Add('------------------------');
    Lines.Add(Format('parts          : %d', [Length(Model.Values)]));
    Lines.Add(Format('target         : %.3f', [SPC_TARGET]));
    Lines.Add(Format('LSL / USL      : %.3f / %.3f', [SPC_LSL, SPC_USL]));
    Lines.Add(Format('mean           : %.4f', [Model.Mean]));
    Lines.Add(Format('sigma overall  : %.4f', [Model.SigmaOverall]));
    Lines.Add(Format('sigma within   : %.4f', [Model.SigmaWithin]));
    Lines.Add(Format('MR bar         : %.4f', [Model.MRBar]));
    Lines.Add(Format('Cp             : %.4f', [Model.Cp]));
    Lines.Add(Format('Cpk            : %.4f', [Model.Cpk]));
    Lines.Add(Format('Ppk            : %.4f', [Model.Ppk]));
    Lines.Add(Format('expected PPM   : %.0f', [Model.PPM]));
    Lines.Add(Format('UCL / LCL      : %.4f / %.4f', [Model.UCL, Model.LCL]));
    Lines.Add(Format('out of control : %d', [Model.OutOfControl]));
    Lines.Add('');
    Lines.Add('Cp/Cpk use the short-term sigma estimated from the moving range;');
    Lines.Add('Ppk uses the overall standard deviation.  A capable index with a');
    Lines.Add('trending or out-of-control chart is a stability problem, not a');
    Lines.Add('capability win.  The expected PPM is a normal-tail projection, not');
    Lines.Add('an observed defect count.');
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function ExportSpcCSV(const Model: TSpcModel; const FileName: string): Boolean;
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('part_index,value,center,ucl,lcl');
    for I := 0 to High(Model.Values) do
      Lines.Add(Format('%d,%s,%s,%s,%s', [I, NumText(Model.Values[I], 4),
        NumText(Model.Center, 4), NumText(Model.UCL, 4), NumText(Model.LCL, 4)]));
    Lines.Add('');
    Lines.Add('cp,' + NumText(Model.Cp, 4));
    Lines.Add('cpk,' + NumText(Model.Cpk, 4));
    Lines.Add('ppk,' + NumText(Model.Ppk, 4));
    Lines.Add('ppm,' + NumText(Model.PPM, 0));
    Lines.SaveToFile(FileName);
    Result := True;
  finally
    Lines.Free;
  end;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Values: TDoubleArray;
  Model: TSpcModel;
begin
  Result := nil;
  if not GenerateSpcParts(SPC_PART_COUNT, 20261124, Values) then
      Exit;
  if not AnalyzeSpc(Values, Model) then
      Exit;
  Result := BuildSpcChart(Model, Width, Height);
end;

function RunSelfTest: string;
var
  Values: TDoubleArray;
  Model: TSpcModel;
  Lines: TStringList;
  Pass: Boolean;
begin
  Pass := True;
  Lines := TStringList.Create;
  try
    Pass := GenerateSpcParts(SPC_PART_COUNT, 20261124, Values) and Pass;
    Pass := AnalyzeSpc(Values, Model) and Pass;
    Lines.Add('PROCESS CAPABILITY SELFTEST');
    Lines.Add('---------------------------');
    Lines.Add(Format('parts=%d', [Length(Values)]));
    Lines.Add(Format('mean=%.4f sigma=%.4f within=%.4f', [
      Model.Mean, Model.SigmaOverall, Model.SigmaWithin]));
    Lines.Add(Format('cp=%.4f cpk=%.4f ppk=%.4f', [Model.Cp, Model.Cpk, Model.Ppk]));
    Lines.Add(Format('ppm=%.0f', [Model.PPM]));
    Lines.Add(Format('ucl=%.4f lcl=%.4f ooc=%d', [Model.UCL, Model.LCL, Model.OutOfControl]));
    if not Model.OK then Pass := False;
    if Model.Cp < 1.0 then Pass := False;
    if Model.Cpk < 0.9 then Pass := False;
    if Model.PPM > 5000 then Pass := False;
    if Model.OutOfControl < 1 then Pass := False;
    Lines.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    Lines.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.

