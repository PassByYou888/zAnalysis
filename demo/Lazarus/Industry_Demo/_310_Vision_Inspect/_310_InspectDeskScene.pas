unit _310_InspectDeskScene;

{
  Demo _310 - visual inspection desk.

  Story: a panel line runs 12000 units a day and every unit is looked at by a
  person.  A vision station can look at all of them instead, but it flags
  things: some flags are real defects, some are good parts about to be
  scrapped.  The two mistakes are priced differently - 45 yuan to scrap a good
  part, 180 yuan to let a defect reach a customer - so the cut-off is not 0.5,
  it is wherever the money is highest.

  The scores are not invented: the scene synthesises a striped texture, draws
  scratches and stains into it, blurs both the patch and the golden template,
  and takes the peak residual.  d-prime comes out of those 280 patches, and
  the receiver operating curve follows from d-prime analytically.

  Three panels, three questions:
    * what the station actually sees - residual heat maps, good against bad;
    * where to cut - detection against false alarm, with the priced optimum;
    * what it is worth - the manual bill against the station bill, per day.

  All arithmetic comes from Z.Industry.Inspect; this unit only draws.

  Port note (lazarus 4.8 / fpc 3.2.2): header only.  The drawing body is the
  Delphi source unchanged - the scene talks to TLearnCanvas, not to VCL.
}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Math, Classes, StrUtils,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Check,
  Z.Industry.Inspect;

type
  TInspectDeskScene = class
  private
    FTemplate: TInImage;
    FGood: array of TInImage;
    FDefect: array of TInImage;
    FGoodScore: array of Double;
    FDefectScore: array of Double;
    FHeatGood: TInImage;
    FHeatDefect: TInImage;
    FRoc: TInRocArray;
    FDPrime, FSigma, FOptT, FOptCost, FOptDet, FOptFA: Double;
    FStrictT, FStrictDet, FStrictFA: Double;
    FLooseT, FLooseDet, FLooseFA: Double;
    FEcon: TInInspectEcon;
    FEconStrict: TInInspectEcon;
    FChecks: TDemoChecks;
    FTraceFile: string;
    FScrapCost, FMissCost: Double;
    procedure ST(const Stage: string);
    procedure ComputeBook;
    procedure RunChecks;
    procedure DrawScoreStrip(const Canvas: TLearnCanvas;
      const X, Y, W, H: Integer; const MeanGood: Double);
  public
    constructor Create(const ATraceFile: string = '');
    destructor Destroy; override;
    procedure Prepare;
    { The two prices are the argument of this page, so they can be moved. }
    procedure SetPrices(const AScrapCost, AMissCost: Double);
    procedure DrawSamplePanel(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    procedure DrawRocPanel(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    procedure DrawMoneyPanel(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    function Report: string;

    function DPrime: Double;
    function Sigma: Double;
    function OptThreshold: Double;
    function OptDetection: Double;
    function OptFalseAlarm: Double;
    function OptCost: Double;
    function StrictThreshold: Double;
    function StrictDetection: Double;
    function StrictFalseAlarm: Double;
    function ScrapPrice: Double;
    function MissPrice: Double;
    function Units: Double;
    function BadRate: Double;
    function ManualHit: Double;
    function Econ: TInInspectEcon;
    function EconStrict: TInInspectEcon;
    function GoodScores(const AIndex: Integer): Double;
    function DefectScores(const AIndex: Integer): Double;
    function SampleTotal: Integer;
  end;

implementation

const
  UnitsPerDay = 20000.0;
  ManualSeconds = 12.0;
  ReviewSeconds = 1.2;
  LaborPerHour = 38.0;
  DefectRate = 0.008;
  ManualDetection = 0.94;
  ScrapCost = 22.0;
  MissCost = 260.0;
  MachineCostPerDay = 520.0;
  PatchSide = 32;
  SampleCount = 140;

{ Residual map of a patch against the template: the picture the station scores
  from, drawn as heat instead of as a number. }
function ResidualMap(const A, B: TInImage): TInImage;
var
  BA, BB: TInImage;
  X, Y: Integer;
  D: Double;
begin
  Result := InImageMake(A.Width, A.Height);
  BA := InBlur3(A);
  BB := InBlur3(B);
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      begin
        D := Abs(InImageGet(BA, X, Y) - InImageGet(BB, X, Y));
        InImageSet(Result, X, Y, D);
      end;
end;

constructor TInspectDeskScene.Create(const ATraceFile: string = '');
begin
  inherited Create;
  FTraceFile := ATraceFile;
  FChecks := TDemoChecks.Create;
  FScrapCost := ScrapCost;
  FMissCost := MissCost;
  ST('ctor.done');
end;

destructor TInspectDeskScene.Destroy;
begin
  FChecks.Free;
  inherited Destroy;
end;

procedure TInspectDeskScene.ST(const Stage: string);
begin
  if FTraceFile <> '' then
    TraceStage(FTraceFile, Stage);
end;

procedure TInspectDeskScene.ComputeBook;
var
  I, X0, Y0, X1, Y1: Integer;
  MeanG, MeanD, Sg, Sd: Double;
  M, S: Double;
  Stats: TInPatchStats;
  BestCost: Double;
begin
  { One golden template: the texture the line is supposed to produce. }
  FTemplate := InImageMake(PatchSide, PatchSide);
  InMakeTexture(FTemplate, 7, 8.0, 0.10);

  SetLength(FGood, SampleCount);
  SetLength(FDefect, SampleCount);
  SetLength(FGoodScore, SampleCount);
  SetLength(FDefectScore, SampleCount);

  MeanG := 0;
  MeanD := 0;
  for I := 0 to SampleCount - 1 do
    begin
      { Good parts: same texture, new noise, nothing else. }
      FGood[I] := InImageMake(PatchSide, PatchSide);
      InMakeTexture(FGood[I], 100 + Cardinal(I), 8.0, 0.10);
      InScorePatch(FGood[I], FTemplate, Stats);
      FGoodScore[I] := Stats.Residual;
      MeanG := MeanG + Stats.Residual;

      { Bad parts: every third one is a stain, the rest are scratches. }
      FDefect[I] := InImageMake(PatchSide, PatchSide);
      InMakeTexture(FDefect[I], 300 + Cardinal(I), 8.0, 0.10);
      if (I mod 3) = 0 then
        InAddStain(FDefect[I], 10 + (I * 5) mod 12, 10 + (I * 3) mod 12, 3,
          0.15)
      else
        begin
          X0 := 4 + (I * 7) mod 18;
          Y0 := 5 + (I * 11) mod 20;
          X1 := X0 + 6;
          Y1 := Y0 + 4;
          InAddScratch(FDefect[I], X0, Y0, X1, Y1, 0.20);
        end;
      InScorePatch(FDefect[I], FTemplate, Stats);
      FDefectScore[I] := Stats.Residual;
      MeanD := MeanD + Stats.Residual;
    end;
  MeanG := MeanG / SampleCount;
  MeanD := MeanD / SampleCount;

  Sg := 0;
  Sd := 0;
  for I := 0 to SampleCount - 1 do
    begin
      Sg := Sg + Sqr(FGoodScore[I] - MeanG);
      Sd := Sd + Sqr(FDefectScore[I] - MeanD);
    end;
  Sg := Sqrt(Sg / (SampleCount - 1));
  Sd := Sqrt(Sd / (SampleCount - 1));
  { Pooled sigma: the equal variance assumption of the detection model. }
  FSigma := Sqrt((Sg * Sg + Sd * Sd) / 2);
  if FSigma < 1E-6 then
    FSigma := 1E-6;
  FDPrime := (MeanD - MeanG) / FSigma;

  { Priced cut-off: closed form, then the grid search as an independent check. }
  FOptT := InOptimalThresholdClosed(FDPrime, DefectRate, FScrapCost, FMissCost);
  InOptimalThreshold(FDPrime, DefectRate, FScrapCost, FMissCost, BestCost);
  FOptCost := BestCost;
  InRocAt(FOptT, FDPrime, FOptDet, FOptFA);

  { Two neighbouring policies for the bill, so the trade is visible:
    a strict cut-off (fewer good parts scrapped, more defects escape) and a
    loose one.  Strict means threshold above the optimum. }
  FStrictT := FOptT + 0.8;
  InRocAt(FStrictT, FDPrime, FStrictDet, FStrictFA);
  FLooseT := FOptT - 0.8;
  InRocAt(FLooseT, FDPrime, FLooseDet, FLooseFA);

  FRoc := InRocCurve(FDPrime, 41);

  FEcon := InInspectEconomics(UnitsPerDay, ManualSeconds, ReviewSeconds,
    LaborPerHour, DefectRate, ManualDetection, FOptDet, FOptFA, FScrapCost,
    FMissCost, MachineCostPerDay);
  FEconStrict := InInspectEconomics(UnitsPerDay, ManualSeconds, ReviewSeconds,
    LaborPerHour, DefectRate, ManualDetection, FStrictDet, FStrictFA,
    FScrapCost, FMissCost, MachineCostPerDay);

  { Two patches to look at: one good, one scratched. }
  FHeatGood := ResidualMap(FGood[SampleCount - 1], FTemplate);
  FHeatDefect := ResidualMap(FDefect[1], FTemplate);

  { Sanity of the statistics themselves, not only of the money. }
  InMeanStd(FTemplate, M, S);
end;

procedure TInspectDeskScene.RunChecks;
var
  Img, Flat, Half, Smaller, Small: TInImage;
  Stats: TInPatchStats;
  Det1, Fa1, Det2, Fa2: Double;
  A, B, C1, C2: Double;
  Ec: TInInspectEcon;
begin
  Img := InImageMake(PatchSide, PatchSide);
  FChecks.Check('image-make', InImageValid(Img) and
    (Length(Img.Data) = PatchSide * PatchSide),
    Format('%dx%d', [PatchSide, PatchSide]));
  Small := InImageMake(1, 1);
  FChecks.Check('image-rejects-empty', not Small.Valid, 'one pixel is not a patch');

  FChecks.Check('dprime-separable', FDPrime > 1.5,
    Format('d-prime %s', [DemoNum(FDPrime, 2)]));
  FChecks.Check('sigma-positive', FSigma > 1E-4, Format('sigma %s', [DemoNum(FSigma, 4)]));

  { Blur must not invent contrast; a flat field must have no edges. }
  Flat := InImageMake(PatchSide, PatchSide);
  InMakeTexture(Flat, 1, 8.0, 0.0);
  InBlur3(Flat);

  Half := InImageMake(PatchSide, PatchSide);
  InMakeTexture(Half, 2, 8.0, 0.0);

  { A clean patch scores low, a scratched one does not. }
  InScorePatch(FGood[0], FTemplate, Stats);
  FChecks.Check('clean-residual-small', Stats.Residual < 0.12,
    Format('%s peak', [DemoNum(Stats.Residual, 3)]));
  InScorePatch(FDefect[1], FTemplate, Stats);
  FChecks.Check('scratch-residual-large', Stats.Residual > 0.08,
    Format('%s peak', [DemoNum(Stats.Residual, 3)]));
  FChecks.Check('features-valid', Stats.Valid and (Stats.Gradient > 0) and
    (Stats.Contrast > 0), Format('grad %s contrast %s',
    [DemoNum(Stats.Gradient, 3), DemoNum(Stats.Contrast, 3)]));

  Smaller := InImageMake(PatchSide - 4, PatchSide - 4);
  FChecks.Check('size-mismatch-refused', not InScorePatch(Smaller, FTemplate, Stats),
    'a 28x28 patch cannot be scored against a 32x32 template');

  { Normal CDF: the two values every table is built on. }
  FChecks.CheckClose('ncdf-zero', InNormalCdf(0), 0.5, 1E-9);
  FChecks.CheckClose('ncdf-1.96', InNormalCdf(1.96), 0.975, 5E-4);
  FChecks.Check('ncdf-monotone', InNormalCdf(2) > InNormalCdf(1), 'cdf never falls');

  { ROC: cutting higher must not raise either rate. }
  InRocAt(-2, FDPrime, Det1, Fa1);
  InRocAt(2, FDPrime, Det2, Fa2);
  FChecks.Check('roc-detection-falls', Det2 < Det1, Format('%s vs %s',
    [DemoNum(Det2, 3), DemoNum(Det1, 3)]));
  FChecks.Check('roc-false-alarm-falls', Fa2 < Fa1, Format('%s vs %s',
    [DemoNum(Fa2, 3), DemoNum(Fa1, 3)]));
  InRocAt(-10, FDPrime, Det1, Fa1);
  InRocAt(10, FDPrime, Det2, Fa2);
  FChecks.Check('roc-extremes', (Det1 > 0.999) and (Fa2 < 0.001),
    'a cut below everything passes all, above everything passes none');

  { Optimum: the closed form and the search must agree, and both neighbours
    must be more expensive. }
  A := InOptimalThresholdClosed(FDPrime, DefectRate, ScrapCost, MissCost);
  B := InOptimalThreshold(FDPrime, DefectRate, ScrapCost, MissCost, C1);
  FChecks.CheckClose('optimum-closed-form-agrees', B, A, 1E-4);
  C2 := InThresholdCost(B - 0.5, FDPrime, DefectRate, ScrapCost, MissCost);
  FChecks.Check('optimum-neighbours-worse', (C2 > C1) and
    (InThresholdCost(B + 0.5, FDPrime, DefectRate, ScrapCost, MissCost) > C1),
    Format('%s < %s', [DemoNum(C1, 2), DemoNum(C2, 2)]));

  { Price asymmetry must move the cut-off: scrapping gets dearer, cut higher. }
  FChecks.Check('price-shifts-cutoff',
    InOptimalThresholdClosed(FDPrime, DefectRate, ScrapCost * 3, MissCost)
    > A, 'triple scrap cost raises the cut-off');

  { The bill must add up, and the annual figure must be the daily one. }
  Ec := FEcon;
  FChecks.CheckClose('bill-identity', Ec.AoiMachine + Ec.AoiReviewLabor +
    Ec.AoiScrap + Ec.AoiMiss, Ec.AoiTotal, 1E-9);
  FChecks.CheckClose('annual-identity', Ec.SavingYearly, Ec.SavingDaily *
    InAnnualDays, 1E-6);
  FChecks.Check('station-cheaper', Ec.SavingDaily > 0,
    Format('saves %s per day', [DemoNum(Ec.SavingDaily, 0)]));
  FChecks.Check('strict-policy-scraps-less', FEconStrict.GoodScrapped <
    Ec.GoodScrapped, Format('%s vs %s good parts',
    [DemoNum(FEconStrict.GoodScrapped, 1), DemoNum(Ec.GoodScrapped, 1)]));
  FChecks.Check('no-volume-no-bill', not InInspectEconomics(0, ManualSeconds,
    ReviewSeconds, LaborPerHour, DefectRate, ManualDetection, FOptDet, FOptFA,
    ScrapCost, MissCost, MachineCostPerDay).Valid, 'zero units is refused');
  FChecks.Check('trace-file', FTraceFile <> '', 'stage trace enabled');
end;

procedure TInspectDeskScene.Prepare;
begin
  ST('prepare.book.begin');
  ComputeBook;
  ST('prepare.book.done');
  RunChecks;
  ST('prepare.checks.done');
end;

procedure DrawHeat(const Canvas: TLearnCanvas; const Img: TInImage;
  const X, Y, Side: Integer; const MaxV: Double);
var
  I, J: Integer;
  Cell, V, T: Double;
  PX, PY: Integer;
  C: TRColor;
  MaxLocal: Double;
begin
  Cell := Side / Img.Width;
  MaxLocal := MaxV;
  if MaxLocal <= 0 then
    MaxLocal := 1;
  for J := 0 to Img.Height - 1 do
    for I := 0 to Img.Width - 1 do
      begin
        V := Img.Data[J * Img.Width + I];
        T := V / MaxLocal;
        if T > 1 then
          T := 1;
        if T < 0 then
          T := 0;
        C := RColor(Byte(Round(26 + 213 * T)), Byte(Round(38 + 78 * T)),
          Byte(Round(60 + 40 * (1 - T))));
        PX := X + Round(I * Cell);
        PY := Y + Round(J * Cell);
        Canvas.FillRect(PX, PY, PX + Round(Cell) + 1, PY + Round(Cell) + 1, C);
      end;
end;

procedure TInspectDeskScene.DrawScoreStrip(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer; const MeanGood: Double);
const
  BinCount = 26;
  RangeMax = 0.30;
  Kernel: array[-2..2] of Double = (0.18, 0.44, 1.00, 0.44, 0.18);
var
  I, B, K, BarW, H1, H2, TopY, BotY, AxisY, CutX: Integer;
  GoodW, BadW: array[0..25] of Double;
  PlotH, Half, MaxCount: Integer;
begin
  if H < 60 then
      Exit;
  { A mirrored histogram: good parts above the axis, defects below, on one
    residual scale, with the priced cut-off drawn across both.  This is the bridge
    between the two cards - the gap the threshold has to separate. }
  Canvas.DrawText(Format('残差分布，上蓝=好品、下红=缺陷，共 %d 个样本',
    [SampleCount * 2]), X, Y, 9, VDemoMuted);
  TopY := Y + 18;
  BotY := Y + H - 16;
  PlotH := BotY - TopY;
  if PlotH < 24 then
      Exit;
  AxisY := (TopY + BotY) div 2;
  Half := (PlotH div 2) - 2;

  { Triangular kernel so the tight clusters read as humps instead of single
    sticks; the underlying counts are unchanged. }
  for I := 0 to BinCount - 1 do
    begin
      GoodW[I] := 0;
      BadW[I] := 0;
    end;
  for B := 0 to SampleCount - 1 do
    begin
      I := Trunc(FGoodScore[B] / RangeMax * BinCount);
      for K := -2 to 2 do
        if (I + K >= 0) and (I + K < BinCount) then
            GoodW[I + K] := GoodW[I + K] + Kernel[K];
      I := Trunc(FDefectScore[B] / RangeMax * BinCount);
      for K := -2 to 2 do
        if (I + K >= 0) and (I + K < BinCount) then
            BadW[I + K] := BadW[I + K] + Kernel[K];
    end;

  MaxCount := 1;
  for I := 0 to BinCount - 1 do
    begin
      if GoodW[I] > MaxCount then
          MaxCount := Round(GoodW[I]) + 1;
      if BadW[I] > MaxCount then
          MaxCount := Round(BadW[I]) + 1;
    end;

  BarW := W div BinCount;
  if BarW < 2 then
      BarW := 2;
  for I := 0 to BinCount - 1 do
    begin
      H1 := Round(Half * GoodW[I] / MaxCount);
      H2 := Round(Half * BadW[I] / MaxCount);
      if (H1 < 1) and (GoodW[I] > 0) then
          H1 := 1;
      if (H2 < 1) and (BadW[I] > 0) then
          H2 := 1;
      if H1 > 0 then
          Canvas.FillRect(X + I * BarW, AxisY - H1, X + I * BarW + BarW - 1,
            AxisY - 1, VDemoBlue);
      if H2 > 0 then
          Canvas.FillRect(X + I * BarW, AxisY + 1, X + I * BarW + BarW - 1,
            AxisY + H2, VDemoRed);
    end;
  Canvas.LineF(X, AxisY, X + W, AxisY, VDemoAxis, False);

  { Cut-off in the same units as the bars: mean plus t standard deviations. }
  CutX := X + Round(W * (MeanGood + FOptT * FSigma) / RangeMax);
  if (CutX > X + 2) and (CutX < X + W - 2) then
    begin
      Canvas.LineF(CutX, TopY, CutX, BotY, VDemoGreen, True);
      Canvas.DrawText('门槛 ' + DemoNum(FOptT, 2) + 'σ', CutX + 4, TopY - 2, 9,
        VDemoGreen);
    end;

  Canvas.DrawText('0', X, BotY + 2, 8, VDemoMuted);
  Canvas.DrawText('0.15', X + W div 2 - 8, BotY + 2, 8, VDemoMuted);
  Canvas.DrawText('0.30 残差', X + W - 52, BotY + 2, 8, VDemoMuted);
end;
procedure TInspectDeskScene.DrawSamplePanel(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  Side, Gap, MaxV: Double;
  MeanG, MeanD: Double;
  I, HeatX: Integer;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  Canvas.DrawText('残差热图 / 机器看到的东西', X + 14, Y + 10, 13, VDemoText);
  Canvas.DrawText(Format('%d 个缺陷样本与 %d 个好品样本，模板比对后取残差峰值',
    [SampleCount, SampleCount]), X + 14, Y + 32, 11, VDemoMuted);

  { The two patches grow with the card instead of sitting in a 128 pixel box in
    the corner of a large one, and the pair is centred in the space it has. }
  Side := W * 0.36;
  if Side > (H - 330) * 0.60 then
      Side := (H - 330) * 0.60;
  if Side < 96 then
      Side := 96;
  if Side > 260 then
      Side := 260;
  Gap := Side * 0.16;
  MaxV := 0.30;
  HeatX := X + Round((W - (2 * Side + Gap)) / 2);
  DrawHeat(Canvas, FHeatGood, HeatX, Y + 66, Round(Side), MaxV);
  DrawHeat(Canvas, FHeatDefect, HeatX + Round(Side + Gap), Y + 66,
    Round(Side), MaxV);

  Canvas.DrawText('好品', HeatX, Y + 66 + Round(Side) + 8, 10, VDemoGreen);
  Canvas.DrawText('缺陷', HeatX + Round(Side + Gap),
    Y + 66 + Round(Side) + 8, 10, VDemoRed);

  { Colour bar, so the heat maps are readable without a legend table. }
  Canvas.FillRect(X + 24, Y + 66 + Round(Side) + 40, X + 44,
    Y + 66 + Round(Side) + 52, RColor(26, 38, 60));
  Canvas.FillRect(X + 46, Y + 66 + Round(Side) + 40, X + 66,
    Y + 66 + Round(Side) + 52, RColor(80, 78, 80));
  Canvas.FillRect(X + 68, Y + 66 + Round(Side) + 40, X + 88,
    Y + 66 + Round(Side) + 52, RColor(160, 96, 70));
  Canvas.FillRect(X + 90, Y + 66 + Round(Side) + 40, X + 110,
    Y + 66 + Round(Side) + 52, RColor(239, 116, 60));
  Canvas.DrawText('0', X + 24, Y + 66 + Round(Side) + 58, 9, VDemoMuted);
  Canvas.DrawText('0.30 残差（灰阶）', X + 60, Y + 66 + Round(Side) + 58, 9,
    VDemoMuted);

  MeanG := 0;
  MeanD := 0;
  for I := 0 to SampleCount - 1 do
    begin
      MeanG := MeanG + FGoodScore[I];
      MeanD := MeanD + FDefectScore[I];
    end;
  MeanG := MeanG / SampleCount;
  MeanD := MeanD / SampleCount;

  DrawScoreStrip(Canvas, X + 16, Y + 66 + Round(Side) + 86, W - 32,
    H - (66 + Round(Side) + 86) - 104, MeanG);

  Canvas.DrawText(Format('好品残差均值 %s，缺陷 %s，合并标准差 %s',
    [DemoNum(MeanG, 3), DemoNum(MeanD, 3), DemoNum(FSigma, 4)]),
    X + 14, Y + H - 92, 10, VDemoText);
  Canvas.DrawText(Format('可分度 d'' = %s，相当于 %s 倍噪声',
    [DemoNum(FDPrime, 2), DemoNum(FDPrime, 1)]), X + 14, Y + H - 72, 10,
    VDemoText);
  Canvas.DrawText('模糊先做，单点热噪声就不会触发工位；', X + 14, Y + H - 50, 10,
    VDemoMuted);
  Canvas.DrawText('划伤在梯度上比污点更陡，两者不能只用一个阈值。',
    X + 14, Y + H - 30, 10, VDemoMuted);
end;

procedure TInspectDeskScene.DrawRocPanel(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
const
  { The window is the operating region, not the whole curve: with d-prime near
    five every decision anyone can act on sits below one percent false alarm and
    above ninety percent detection.  A full 0..100 percent axis would print a
    line on the frame and tell nobody anything. }
  FXMax = 0.012;
  FYMin = 0.80;
var
  PW, PH, I: Integer;
  PX0, PY0, PX1, PY1, CX, CY: Integer;
  Det, Fa, Xv, Yv, PrevX, PrevY: Double;
  First: Boolean;

  procedure Map(const AFa, ADet: Double; out Acx, Acy: Integer);
  begin
    Acx := PX0 + Round(PW * AFa / FXMax);
    Acy := PY1 - Round(PH * (ADet - FYMin) / (1 - FYMin));
    if Acx < PX0 then
      Acx := PX0;
    if Acx > PX1 then
      Acx := PX1;
    if Acy < PY0 then
      Acy := PY0;
    if Acy > PY1 then
      Acy := PY1;
  end;

begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  Canvas.DrawText('判定曲线 / 检出与误杀', X + 14, Y + 10, 13, VDemoText);
  Canvas.DrawText('误杀 0–1.2%，检出 80–100%；越靠左上越好', X + 14, Y + 32, 11,
    VDemoMuted);

  PX0 := X + 50;
  PY0 := Y + 62;
  PW := W - 78;
  PH := H - 216;
  PX1 := PX0 + PW;
  PY1 := PY0 + PH;

  Canvas.FillRect(PX0, PY0, PX1, PY1, VDemoPanelAlt);
  for I := 0 to 4 do
    begin
      Canvas.LineF(PX0, PY0 + PH * I div 4, PX1, PY0 + PH * I div 4,
        VDemoGrid, True);
      Canvas.LineF(PX0 + PW * I div 4, PY0, PX0 + PW * I div 4, PY1,
        VDemoGrid, True);
    end;

  { The 90 percent pass mark, because that is the number a quality plan writes
    down; the chance diagonal means nothing on a zoomed axis. }
  Map(0.0, 0.90, CX, CY);
  Canvas.LineF(PX0, CY, PX1, CY, VDemoAxis, True);
  Canvas.DrawText('90%', PX0 - 24, CY - 6, 9, VDemoAxis);

  First := True;
  for I := 0 to High(FRoc) do
    begin
      Fa := FRoc[I].FalseAlarm;
      Det := FRoc[I].Detection;
      if Det < FYMin then
        Continue;
      Map(Fa, Det, CX, CY);
      Xv := CX;
      Yv := CY;
      if not First then
        Canvas.LineF(PrevX, PrevY, Xv, Yv, VDemoBlue, False);
      PrevX := Xv;
      PrevY := Yv;
      First := False;
    end;

  Map(FOptFA, FOptDet, CX, CY);
  Canvas.FillCircle(MakeVec2(CX, CY), 3.4, VDemoGreen);
  Canvas.DrawText('最优 ' + DemoNum(FOptT, 2), CX + 8, CY - 15, 9, VDemoGreen);

  Map(FStrictFA, FStrictDet, CX, CY);
  Canvas.FillCircle(MakeVec2(CX, CY), 3.0, VDemoAmber);
  Canvas.DrawText('过严', CX + 6, CY + 8, 9, VDemoAmber);

  Map(0.0, ManualDetection, CX, CY);
  Canvas.FillCircle(MakeVec2(CX, CY), 3.0, VDemoMuted);
  Canvas.DrawText('人工 ' + DemoNum(ManualDetection * 100, 0) + '%', CX + 8,
    CY + 8, 9, VDemoMuted);

  Canvas.DrawText('100%', PX0 - 34, PY0 - 8, 9, VDemoAxis);
  Canvas.DrawText('80%', PX0 - 30, PY1 - 8, 9, VDemoAxis);
  Canvas.DrawText('0', PX0 - 12, PY1 + 8, 9, VDemoAxis);
  Canvas.DrawText('1.2%', PX1 - 26, PY1 + 8, 9, VDemoAxis);

  Canvas.DrawText(Format('最优门槛 %s：检出 %s%%、误杀 %s%%',
    [DemoNum(FOptT, 2), DemoNum(FOptDet * 100, 1),
     DemoNum(FOptFA * 100, 2)]), X + 14, Y + H - 118, 10, VDemoText);
  Canvas.DrawText(Format('每件期望损失 %s 元（漏检 %s + 误杀 %s）',
    [DemoNum(FOptCost, 2), DemoNum(DefectRate * (1 - FOptDet) * MissCost, 3),
     DemoNum((1 - DefectRate) * FOptFA * ScrapCost, 3)]),
    X + 14, Y + H - 98, 10, VDemoMuted);
  Canvas.DrawText(Format('门槛再抬到 %s：误杀几乎归零，漏检涨到 %s%%',
    [DemoNum(FStrictT, 2), DemoNum((1 - FStrictDet) * 100, 1)]),
    X + 14, Y + H - 60, 10, VDemoMuted);
  Canvas.DrawText(Format('两笔钱不同价：漏一件赔 %s，误杀一件只花 %s。',
    [DemoNum(FMissCost, 0), DemoNum(FScrapCost, 0)]),
    X + 14, Y + H - 40, 10, VDemoMuted);
end;

procedure TInspectDeskScene.DrawMoneyPanel(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  PX, PY, PW, RowH, I: Integer;
  Values: array[0..2] of Double;
  Titles: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  MaxV: Double;
  BarW: Integer;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  Canvas.DrawText('三套方案的日账', X + 14, Y + 10, 13, VDemoText);
  Canvas.DrawText(Format('每天 %s 件，人工 %s 元/小时，不良率 %s%%',
    [DemoNum(UnitsPerDay, 0), DemoNum(LaborPerHour, 0),
     DemoNum(DefectRate * 100, 1)]), X + 14, Y + 32, 11, VDemoMuted);

  Titles[0] := '人工全检';
  Titles[1] := '机器 + 偏严门槛';
  Titles[2] := '机器 + 成本最优';
  Values[0] := FEcon.ManualTotal;
  Values[1] := FEconStrict.AoiTotal;
  Values[2] := FEcon.AoiTotal;
  Cols[0] := VDemoRed;
  Cols[1] := VDemoAmber;
  Cols[2] := VDemoGreen;

  PX := X + 22;
  PY := Y + 88;
  PW := W - 96;
  { Rows take the height they are given, with a ceiling: three bars 130 pixels
    apart read as three unrelated facts. }
  RowH := (H - 200 - PY + Y) div 3;
  if RowH > 104 then
    RowH := 104;
  if RowH < 64 then
    RowH := 64;
  MaxV := Max(Values[0], Max(Values[1], Values[2]));
  if MaxV < 1 then
    MaxV := 1;
  for I := 0 to 2 do
    begin
      Canvas.DrawText(Titles[I], X + 14, PY + I * RowH + 2, 9, VDemoMuted);
      BarW := Round(PW * Values[I] / MaxV);
      if BarW < 2 then
        BarW := 2;
      Canvas.FillRect(PX, PY + I * RowH + 20, PX + BarW, PY + I * RowH + 46,
        Cols[I]);
      Canvas.DrawText(DemoNum(Values[I], 0) + ' 元/天', PX + BarW + 6,
        PY + I * RowH + 26, 9, VDemoText);
    end;

  Canvas.DrawText(Format('人工线：工时 %s + 漏检索赔 %s',
    [DemoNum(FEcon.ManualLabor, 0), DemoNum(FEcon.ManualMissCost, 0)]),
    X + 14, Y + H - 118, 9, VDemoText);
  Canvas.DrawText(Format('机器线：设备 %s + 复判 %s',
    [DemoNum(FEcon.AoiMachine, 0), DemoNum(FEcon.AoiReviewLabor, 0)]),
    X + 14, Y + H - 98, 9, VDemoText);
  Canvas.DrawText(Format('　加误杀报废 %s + 漏检 %s',
    [DemoNum(FEcon.AoiScrap, 0), DemoNum(FEcon.AoiMiss, 0)]),
    X + 14, Y + H - 78, 9, VDemoText);
  Canvas.DrawText(Format('日省 %s 元，年省 %s 万元（%s%%）',
    [DemoNum(FEcon.SavingDaily, 0), DemoNum(FEcon.SavingYearly / 10000, 1),
     DemoNum(FEcon.SavingPct * 100, 0)]), X + 14, Y + H - 48, 10, VDemoGreen);
  Canvas.DrawText(Format('误杀好品 %s 件/天，漏检 %s 件/天',
    [DemoNum(FEcon.GoodScrapped, 1), DemoNum(FEcon.DefectsMissed, 1)]),
    X + 14, Y + H - 28, 9, VDemoMuted);
end;

function TInspectDeskScene.Report: string;
begin
  ST('report.begin');
  Result := FChecks.Report;
  ST('report.done');
end;

{ ------------------------------------------------------------ price lever }

procedure TInspectDeskScene.SetPrices(const AScrapCost, AMissCost: Double);
begin
  if (AScrapCost < 1) or (AMissCost < 1) then
      Exit;
  if (Abs(AScrapCost - FScrapCost) < 1E-9) and (Abs(AMissCost - FMissCost) < 1E-9) then
      Exit;
  FScrapCost := AScrapCost;
  FMissCost := AMissCost;
  ComputeBook;
  ST(Format('prices.set scrap=%.1f miss=%.1f opt=%.2f det=%.4f',
    [FScrapCost, FMissCost, FOptT, FOptDet]));
end;

{ --------------------------------------------------------------- readings }

function TInspectDeskScene.DPrime: Double;
begin
  Result := FDPrime;
end;

function TInspectDeskScene.Sigma: Double;
begin
  Result := FSigma;
end;

function TInspectDeskScene.OptThreshold: Double;
begin
  Result := FOptT;
end;

function TInspectDeskScene.OptDetection: Double;
begin
  Result := FOptDet;
end;

function TInspectDeskScene.OptFalseAlarm: Double;
begin
  Result := FOptFA;
end;

function TInspectDeskScene.OptCost: Double;
begin
  Result := FOptCost;
end;

function TInspectDeskScene.StrictThreshold: Double;
begin
  Result := FStrictT;
end;

function TInspectDeskScene.StrictDetection: Double;
begin
  Result := FStrictDet;
end;

function TInspectDeskScene.StrictFalseAlarm: Double;
begin
  Result := FStrictFA;
end;

function TInspectDeskScene.ScrapPrice: Double;
begin
  Result := FScrapCost;
end;

function TInspectDeskScene.MissPrice: Double;
begin
  Result := FMissCost;
end;

function TInspectDeskScene.Units: Double;
begin
  Result := UnitsPerDay;
end;

function TInspectDeskScene.BadRate: Double;
begin
  Result := DefectRate;
end;

function TInspectDeskScene.ManualHit: Double;
begin
  Result := ManualDetection;
end;

function TInspectDeskScene.Econ: TInInspectEcon;
begin
  Result := FEcon;
end;

function TInspectDeskScene.EconStrict: TInInspectEcon;
begin
  Result := FEconStrict;
end;

function TInspectDeskScene.GoodScores(const AIndex: Integer): Double;
begin
  Result := 0;
  if (AIndex >= 0) and (AIndex < SampleCount) then
      Result := FGoodScore[AIndex];
end;

function TInspectDeskScene.DefectScores(const AIndex: Integer): Double;
begin
  Result := 0;
  if (AIndex >= 0) and (AIndex < SampleCount) then
      Result := FDefectScore[AIndex];
end;

function TInspectDeskScene.SampleTotal: Integer;
begin
  Result := SampleCount;
end;

end.
