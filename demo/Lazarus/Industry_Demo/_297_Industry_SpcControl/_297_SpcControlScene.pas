unit _297_SpcControlScene;

{

  Demo _297 - industry SPC control room.  FPC/LCL port of
  S:\Industry_Demo\_297_Industry_SpcControl\_297_SpcControlScene.pas.

  Story: a bearing-seat bore is measured once per part on a gauged line.  The
  process starts centred and then drifts, which is exactly the situation SPC
  was invented for: the last ten points are still inside the drawing tolerance,
  yet the chart already says "special cause".  The demo shows both answers at
  once, because conflating "in tolerance" with "in control" is the single most
  common quality mistake on a shop floor.

  Split of responsibility (unchanged from the Delphi build):

    * the window chrome - title, KPI cells, explanation memo, buttons, status
      line - is made of real LCL controls declared in _297_SpcControlForm.lfm;
    * this unit owns only the numbers and the two plots, and draws them into a
      rectangle handed over by the paint box, so the form can be resized or
      maximised without any pixel being stretched;
    * every number comes from Z.Industry.SPC / Z.Industry.Common.  The
      measurement stream is synthetic (deterministic LCG) so a screenshot is a
      stable regression baseline.

  Port changes, deliberately minimal:
    * System.* dotted unit names -> plain FPC names (fpc 3.2.2 has no
      namespace resolution);
    * inline `var` declarations (Delphi 10.3 syntax, used in GenerateProcess,
      ComputeModels and DrawIChart) hoisted to the local var block, because
      fpc 3.2.2 rejects `for var I := ...`.

  Nothing else was rewritten: the maths, the wording and the drawing order are
  the originals, so the two builds can be compared number for number.
}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math, Classes, StrUtils,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Check,
  Z.Industry.Common, Z.Industry.SPC;

type
  TSpcControlScene = class
  private
    FSeed: Int64;
    FValues: TIndFloatArray;
    FMR: TIndFloatArray;
    FChart: TIndIMRChart;
    FCaps: TIndCapability;
    FGRR: TIndGRR;
    FChecks: TDemoChecks;
    FTraceFile: string;
    procedure ST(const Stage: string);
    function NextUniform: Double;
    function NextNormal: Double;
    procedure GenerateProcess;
    procedure ComputeModels;
    procedure RunChecks;
    procedure DrawIChart(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    procedure DrawMRChart(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    function GetCp: Double;
    function GetCpk: Double;
    function GetPp: Double;
    function GetPpk: Double;
    function GetPpmOverall: Double;
    function GetSigmaLevel: Double;
    function GetViolations: Integer;
    function GetBeyondLimit: Integer;
    function GetPercentGRR: Double;
    function GetNDC: Double;
  public
    { ATraceFile may be empty; when set, every stage of construction, maths and
      drawing appends one line, which is the only way to locate a fault inside
      a GUI process that has no console. }
    constructor Create(const ATraceFile: string = '');
    destructor Destroy; override;
    { Builds the synthetic stream and the statistics.  Kept out of the
      constructor so the caller can install the trace file first. }
    procedure Prepare;
    { Draws both plots into the given rectangle.  The caller sizes the canvas,
      this routine never calls SetSize and never assumes a design width. }
    procedure DrawCharts(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    { A new deterministic sample: the button in the window proves that the
      chart, the KPI cells and the report all follow the data. }
    procedure Resample(const ASeed: Int64);
    function Report: string;
    { Human readable verdict, the same wording the chart prints. }
    function VerdictText: string;
    property TraceFile: string read FTraceFile write FTraceFile;
    property Cp: Double read GetCp;
    property Cpk: Double read GetCpk;
    property Pp: Double read GetPp;
    property Ppk: Double read GetPpk;
    property PpmOverall: Double read GetPpmOverall;
    property SigmaLevel: Double read GetSigmaLevel;
    property Violations: Integer read GetViolations;
    property BeyondLimit: Integer read GetBeyondLimit;
    property PercentGRR: Double read GetPercentGRR;
    property NDC: Double read GetNDC;
  end;

implementation

const
  { Nominal bore and drawing limits, in millimetres.  Kept as constants because
    the checks below assert the capability maths against them. }
  BoreNominal = 42.0000;
  BoreLSL = 41.9900;
  BoreUSL = 42.0100;
  BoreCount = 40;
  { Drift start and size: the process moves 4.5 um after part 30, i.e. still
    inside the 10 um tolerance, which is the point of the demo. }
  DriftAt = 30;
  DriftSize = 0.0045;

constructor TSpcControlScene.Create(const ATraceFile: string = '');
begin
  inherited Create;
  FTraceFile := ATraceFile;
  ST('ctor.begin');
  FSeed := 20261127;
  ST('ctor.seed');
  FChecks := TDemoChecks.Create;
  ST('ctor.checks');
end;

procedure TSpcControlScene.Prepare;
begin
  ST('prepare.generate.begin');
  GenerateProcess;
  ST('prepare.generate.done');
  ComputeModels;
  ST('prepare.models.done');
  RunChecks;
  ST('prepare.checks.done');
end;

procedure TSpcControlScene.Resample(const ASeed: Int64);
begin
  FSeed := ASeed;
  Prepare;
end;

destructor TSpcControlScene.Destroy;
begin
  FChecks.Free;
  inherited Destroy;
end;

procedure TSpcControlScene.ST(const Stage: string);
begin
  if FTraceFile <> '' then
      TraceStage(FTraceFile, Stage);
end;

function TSpcControlScene.NextUniform: Double;
begin
  { 31-bit LCG. Deterministic on purpose: a preview that changes every run
    cannot be used as a regression baseline. }
  FSeed := (FSeed * 1103515245 + 12345) mod 2147483648;
  Result := FSeed / 2147483648.0;
end;

function TSpcControlScene.NextNormal: Double;
var
  I: Integer;
  S: Double;
begin
  { Irwin-Hall approximation of N(0,1): sum of 12 uniforms minus 6.  Cheaper
    than Box-Muller and accurate enough for a 40 point demo. }
  S := 0;
  for I := 1 to 12 do
      S := S + NextUniform;
  Result := S - 6.0;
end;

procedure TSpcControlScene.GenerateProcess;
var
  I: Integer;
begin
  SetLength(FValues, BoreCount);
  for I := 0 to BoreCount - 1 do
    begin
      FValues[I] := BoreNominal + 0.0020 * NextNormal;
      if I >= DriftAt then
          FValues[I] := FValues[I] + DriftSize;
    end;
end;

procedure TSpcControlScene.ComputeModels;
var
  I, Op, Tr: Integer;
  Parts, Operators, Trials: Integer;
  Meas: TIndFloatArray;
  PartValue, OpBias, Noise: Double;
begin
  ST('model.imr.begin');
  BuildIMRChart(FValues, FChart);
  ST('model.imr.done valid=' + BoolToStr(FChart.Valid, True));
  FCaps := ComputeCapability(FValues, BoreLSL, BoreUSL);
  ST('model.caps.done valid=' + BoolToStr(FCaps.Valid, True));

  { Moving ranges are recomputed here only for drawing: the chart record keeps
    the aggregate (MRBar) but not the per-point ranges. }
  SetLength(FMR, BoreCount - 1);
  for I := 1 to BoreCount - 1 do
      FMR[I - 1] := Abs(FValues[I] - FValues[I - 1]);

  { Gauge study on three parts with a deliberately good gauge: if %GRR were
    above 30, the capability above would have to be thrown away. }
  Parts := 3;
  Operators := 3;
  Trials := 3;
  SetLength(Meas, Parts * Operators * Trials);
  for I := 0 to Parts - 1 do
    begin
      PartValue := BoreNominal - 0.006 + 0.006 * I;
      for Op := 0 to Operators - 1 do
        begin
          OpBias := (-0.0003) + 0.0003 * Op;
          for Tr := 0 to Trials - 1 do
            begin
              Noise := 0.0005 * NextNormal;
              Meas[(I * Operators + Op) * Trials + Tr] :=
                PartValue + OpBias + Noise;
            end;
        end;
    end;
  ComputeGRR(Meas, Parts, Operators, Trials, FGRR);
  ST('model.grr.done valid=' + BoolToStr(FGRR.Valid, True));
end;

function MapX(const Index, Count, X, W: Integer): Double;
begin
  if Count <= 1 then
      Result := X + W / 2
  else
      Result := X + W * Index / (Count - 1);
end;

function MapY(const Value, VMin, VMax: Double; const Y, H: Integer): Double;
begin
  if Abs(VMax - VMin) < 1E-12 then
      Result := Y + H / 2
  else
      Result := Y + H * (VMax - Value) / (VMax - VMin);
end;

procedure TSpcControlScene.RunChecks;
var
  MeanText, SigmaText: Double;
  RuleCount: Integer;
  ExpectedCp: Double;
begin
  FChecks.Check('imr-built', FChart.Valid, FChart.Message);
  FChecks.Check('imr-points', FChart.Points = BoreCount,
    'points=' + IntToStr(FChart.Points));

  { Centre line must be the sample mean: this is the definition, not a
    convenience. }
  MeanText := IndMean(FValues);
  FChecks.CheckClose('imr-center-is-mean', FChart.Center, MeanText, 1E-9);

  { Within sigma must be MRBar / d2(2) with d2(2) = 1.128.  If this drifts, the
    capability numbers below are meaningless. }
  SigmaText := FChart.MRBar / 1.128;
  FChecks.CheckClose('imr-sigma-is-mrbar-d2', FChart.SigmaWithin, SigmaText, 1E-9);
  FChecks.CheckClose('imr-ucl', FChart.UCL, FChart.Center + 3 * FChart.SigmaWithin, 1E-9);
  FChecks.CheckClose('imr-lcl', FChart.LCL, FChart.Center - 3 * FChart.SigmaWithin, 1E-9);

  RuleCount := FChart.ViolationCount;
  FChecks.Check('imr-detects-drift', RuleCount >= 2,
    Format('violations=%d after part %d', [RuleCount, DriftAt]));

  FChecks.Check('caps-valid', FCaps.Valid, FCaps.Message);
  FChecks.Check('caps-limits', (Abs(FCaps.LSL - BoreLSL) < 1E-12) and
    (Abs(FCaps.USL - BoreUSL) < 1E-12), 'limits carried through');
  ExpectedCp := (BoreUSL - BoreLSL) / (6 * FCaps.SigmaWithin);
  FChecks.CheckClose('caps-cp-formula', FCaps.Cp, ExpectedCp, 1E-9);
  FChecks.Check('caps-verdict-matches-cpk',
    ((FCaps.Cpk >= 1.33) and (FCaps.Verdict = ivPass)) or
    ((FCaps.Cpk >= 1.0) and (FCaps.Cpk < 1.33) and (FCaps.Verdict = ivWarn)) or
    ((FCaps.Cpk < 1.0) and (FCaps.Verdict = ivFail)),
    'cpk=' + DemoNum(FCaps.Cpk) + ' verdict=' + IndVerdictText(FCaps.Verdict));
  FChecks.Check('caps-cpk-below-ppk-sign-order', FCaps.Cpk <= FCaps.Cp + 1E-9,
    'Cpk cannot exceed Cp');

  FChecks.Check('grr-built', FGRR.Valid, FGRR.Message);
  FChecks.Check('grr-percent-usable', FGRR.PercentGRR <= 30.0,
    Format('%%GRR=%s', [DemoNum(FGRR.PercentGRR, 2)]));
  FChecks.Check('grr-ndc-at-least-5', FGRR.NDC >= 5.0,
    'ndc=' + DemoNum(FGRR.NDC, 2));
end;

function TSpcControlScene.GetCp: Double;
begin
  Result := FCaps.Cp;
end;

function TSpcControlScene.GetCpk: Double;
begin
  Result := FCaps.Cpk;
end;

function TSpcControlScene.GetPp: Double;
begin
  Result := FCaps.Pp;
end;

function TSpcControlScene.GetPpk: Double;
begin
  Result := FCaps.Ppk;
end;

function TSpcControlScene.GetPpmOverall: Double;
begin
  Result := FCaps.PPMOverall;
end;

function TSpcControlScene.GetSigmaLevel: Double;
begin
  Result := FCaps.SigmaLevel;
end;

function TSpcControlScene.GetViolations: Integer;
begin
  Result := FChart.ViolationCount;
end;

function TSpcControlScene.GetBeyondLimit: Integer;
begin
  Result := FChart.BeyondLimitCount;
end;

function TSpcControlScene.GetPercentGRR: Double;
begin
  Result := FGRR.PercentGRR;
end;

function TSpcControlScene.GetNDC: Double;
begin
  Result := FGRR.NDC;
end;

function TSpcControlScene.VerdictText: string;
begin
  Result := VDemoVerdictText(FCaps.Verdict);
end;

procedure TSpcControlScene.DrawCharts(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  TopH, Gap: Integer;
begin
  ST('draw.begin ' + IntToStr(W) + 'x' + IntToStr(H));
  Gap := 10;
  { The I chart gets the larger share: it carries the drift the demo is about.
    Both plots are re-laid out in the allocated rectangle, never stretched. }
  TopH := Round((H - Gap) * 0.62);
  DrawIChart(Canvas, X, Y, W, TopH);
  DrawMRChart(Canvas, X, Y + TopH + Gap, W, H - TopH - Gap);
  ST('draw.done');
end;

procedure TSpcControlScene.DrawIChart(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  I, Line: Integer;
  PX, PY, PW, PH: Integer;
  VMin, VMax, XPos, YPos, Pad: Double;
  FlagBits: Integer;
  Col, LC: TRColor;
  LV: Double;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  Canvas.DrawTextFit('单值图 / 孔径，标称 42.000 mm，公差 ±0.010',
    X + 14, Y + 9, 13, X + W - 14, VDemoText);

  Pad := 0.18 * (FChart.UCL - FChart.LCL);
  VMin := FChart.LCL - Pad;
  VMax := FChart.UCL + Pad;
  { Right gutter holds the three limit labels (8 pt), the left gutter the
    vertical numbers, so the plot never runs under its own annotations. }
  PX := X + 62;
  PY := Y + 34;
  PW := Max(120, W - 62 - 92);
  PH := Max(60, H - 34 - 44);
  DrawVPlotGrid(Canvas, PX, PY, PW, PH, 5, BoreCount div 8 + 2);

  { Limits first, points last: a point hidden behind a limit line reads as a
    rendering bug on a printed chart. }
  for Line := 0 to 2 do
    begin
      if Line = 0 then
        begin
          LV := FChart.UCL; LC := VDemoAmber;
        end
      else if Line = 1 then
        begin
          LV := FChart.Center; LC := VDemoMuted;
        end
      else
        begin
          LV := FChart.LCL; LC := VDemoAmber;
        end;
      YPos := MapY(LV, VMin, VMax, PY, PH);
      Canvas.LineF(PX, YPos, PX + PW, YPos, LC, False);
      Canvas.DrawText(DemoNum(LV, 3), PX + PW + 6, YPos - 5, 8, LC);
    end;

  for I := 0 to BoreCount - 1 do
    begin
      { Stop 8 px short of the right gutter: the last point must not sit on the
        limit labels drawn there. }
      XPos := MapX(I, BoreCount, PX, PW - 10);
      YPos := MapY(FValues[I], VMin, VMax, PY, PH);
      FlagBits := FChart.RuleFlags[I];
      if (FlagBits and SPCRuleBeyond3Sigma) <> 0 then
        begin
          Col := VDemoRed;
          Canvas.FillCircle(MakeVec2(XPos, YPos), 5.0, Col);
        end
      else if FlagBits <> 0 then
        begin
          Col := VDemoAmber;
          Canvas.FillCircle(MakeVec2(XPos, YPos), 4.5, Col);
        end
      else
        begin
          Col := VDemoBlue;
          Canvas.FillCircle(MakeVec2(XPos, YPos), 3.5, Col);
        end;
    end;
  DrawVAxisLabels(Canvas, PX, PY, PW, PH, '第 1 件',
    '第 ' + IntToStr(BoreCount) + ' 件', DemoNum(VMin, 3), DemoNum(VMax, 3));

  Canvas.DrawText(Format('中心线 %s   上限 %s   下限 %s   组内 σ %s',
    [DemoNum(FChart.Center, 3), DemoNum(FChart.UCL, 3), DemoNum(FChart.LCL, 3),
     DemoNum(FChart.SigmaWithin, 4)]), PX, Y + H - 18, 10, VDemoMuted);
end;

procedure TSpcControlScene.DrawMRChart(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  I, N, PX, PY, PW, PH: Integer;
  VMin, VMax, XPos, YPos, Pad: Double;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  Canvas.DrawTextFit('移动极差 / σ 的估计就藏在这里',
    X + 14, Y + 9, 13, X + W - 14, VDemoText);

  PX := X + 62;
  PY := Y + 32;
  PW := Max(120, W - 62 - 92);
  PH := Max(40, H - 32 - 40);
  Pad := 0.12 * FChart.MRUCL;
  VMin := 0;
  VMax := FChart.MRUCL + Pad;
  DrawVPlotGrid(Canvas, PX, PY, PW, PH, 4, 6);

  YPos := MapY(FChart.MRBar, VMin, VMax, PY, PH);
  Canvas.LineF(PX, YPos, PX + PW, YPos, VDemoMuted, False);
  YPos := MapY(FChart.MRUCL, VMin, VMax, PY, PH);
  Canvas.LineF(PX, YPos, PX + PW, YPos, VDemoAmber, False);
  { The two horizontal lines are about 10 px apart, so their labels would
    collide in the right gutter.  MRUCL keeps the gutter, MRbar moves inside the
    plot at its own line, where nothing else is drawn. }
  Canvas.DrawText(DemoNum(FChart.MRUCL, 3), PX + PW + 6, YPos - 14, 8, VDemoAmber);
  Canvas.DrawText(DemoNum(FChart.MRBar, 3), PX + 6, MapY(FChart.MRBar, VMin, VMax, PY, PH) + 4,
    8, VDemoMuted);

  N := Length(FMR);
  for I := 0 to N - 1 do
    begin
      XPos := MapX(I, N, PX, PW - 10);
      YPos := MapY(FMR[I], VMin, VMax, PY, PH);
      if FMR[I] > FChart.MRUCL + 1E-12 then
          Canvas.FillCircle(MakeVec2(XPos, YPos), 4.5, VDemoRed)
      else
          Canvas.FillCircle(MakeVec2(XPos, YPos), 3.0, VDemoBlue);
    end;
  Canvas.DrawText(Format('MRbar %s   d2(2)=1.128   σ=MRbar/1.128=%s',
    [DemoNum(FChart.MRBar, 4), DemoNum(FChart.SigmaWithin, 4)]),
    PX, Y + H - 16, 10, VDemoMuted);
end;

function TSpcControlScene.Report: string;
begin
  ST('report.begin');
  Result := FChecks.Report;
  ST('report.done');
end;

end.
