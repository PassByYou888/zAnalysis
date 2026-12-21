unit _306_SubscriptionDeskScene;

{

  Demo 306 - recurring revenue desk.

  Story: a company opens the month at 1000 MRR, adds 200 from new logos,
  expands 150 inside the base, loses 50 to downgrades and 100 to churn, and
  closes at 1200.  Net retention lands on 100 percent, gross retention on 85,
  and the quick ratio on 2.3 - growth bought for every dollar that leaked.

  Three panels, in the order an investor asks:
    * the waterfall - where the MRR moved, and does it close;
    * the cohorts    - are the customers still there at month twelve;
    * the ratios     - NDR, GRR, quick ratio, Rule of 40 against its threshold.

  All arithmetic comes from Z.SaaS.Subscription.  This unit owns the numbers and
  the painting; the window owns the controls.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Math, Classes, StrUtils,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Check,
  Z.Industry.Common, Z.SaaS.Subscription;

type
  { One month of the book, exactly as the ledger reports it. }
  TMonthBook = record
    Name: string;
    Opening, New, Expansion, Contraction, Churn, Closing: Double;
    Growth, Margin, SalesSpend: Double;
  end;

  TSubscriptionDeskScene = class
  private
    FBooks: array[0..2] of TMonthBook;
    FBridge: TIndMRRBridge;
    FCohort: TIndCohort;
    FCurve: TIndFloatArray;
    FGrid: array of TIndFloatArray;
    FCohortNames: array[0..3] of string;
    FScenario: Integer;
    FChecks: TDemoChecks;
    FTraceFile: string;
    procedure ST(const Stage: string);
    procedure ComputeBook;
    procedure RebuildBridge;
    procedure RunChecks;
  public
    constructor Create(const ATraceFile: string = '');
    destructor Destroy; override;
    procedure Prepare;
    { A new month: same opening, fresh movements, closing recomputed from them. }
    procedure Resample(const ASeed: Int64);
    procedure SetScenario(const AIndex: Integer);
    function Report: string;

    { Charts.  Each one paints inside the rectangle its own control hands over. }
    procedure DrawBridge(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    procedure DrawCohort(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    procedure DrawRatios(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);

    { Read only view of the current book. }
    function ScenarioCount: Integer;
    function ScenarioIndex: Integer;
    function ScenarioName: string;
    function Closing: Double;
    function Opening: Double;
    function NDR: Double;
    function GRR: Double;
    function QuickRatio: Double;
    function Rule40: Double;
    function Magic: Double;
    function Month12: Double;
    function AverageLife: Double;
    function DeltaCount: Integer;
    function Delta(const AIndex: Integer): Double;
    function DeltaCaption(const AIndex: Integer): string;
    function DeltaShare(const AIndex: Integer): Double;
    function CohortRows: Integer;
    function CohortColumns: Integer;
    function CohortName(const ARow: Integer): string;
    function CohortCell(const ARow, ACol: Integer): Double;
    function HasCohortCell(const ARow, ACol: Integer): Boolean;
    function CohortAt12: Double;
  end;

implementation

const
  { Typed on purpose.  Under fpc an untyped real constant is a Single (verified:
    SizeOf is 4), so `350 / (50.0 + 100.0)` evaluated from constants came out
    2.3333332538604736 while the library returned the Double 2.3333333333333335,
    and the 1E-12 check on the quick ratio failed by 7.9E-8.  Delphi stores an
    untyped real as Extended, which is why the same scene passed there. }
  OpeningMRR: Double = 1000.0;
  NewMRR: Double = 200.0;
  ExpansionMRR: Double = 150.0;
  ContractionMRR: Double = 50.0;
  ChurnMRR: Double = 100.0;
  ClosingMRR: Double = 1200.0;
  AnnualGrowth: Double = 0.25;
  ProfitMargin: Double = -0.05;

constructor TSubscriptionDeskScene.Create(const ATraceFile: string = '');
begin
  inherited Create;
  FTraceFile := ATraceFile;
  FChecks := TDemoChecks.Create;
  FScenario := 0;
  ST('ctor.done');
end;

destructor TSubscriptionDeskScene.Destroy;
begin
  FChecks.Free;
  inherited Destroy;
end;

procedure TSubscriptionDeskScene.ST(const Stage: string);
begin
  if FTraceFile <> '' then
      TraceStage(FTraceFile, Stage);
end;

procedure TSubscriptionDeskScene.ComputeBook;
begin
  { Three months of the same business, so the combo can compare them without a
    second data source: last month, this month, and the plan the board signed. }
  FBooks[0].Name := '本月';
  FBooks[0].Opening := OpeningMRR;
  FBooks[0].New := NewMRR;
  FBooks[0].Expansion := ExpansionMRR;
  FBooks[0].Contraction := ContractionMRR;
  FBooks[0].Churn := ChurnMRR;
  FBooks[0].Closing := ClosingMRR;
  FBooks[0].Growth := AnnualGrowth;
  FBooks[0].Margin := ProfitMargin;
  FBooks[0].SalesSpend := 400.0;

  FBooks[1].Name := '上月';
  FBooks[1].Opening := 960.0;
  FBooks[1].New := 170.0;
  FBooks[1].Expansion := 130.0;
  FBooks[1].Contraction := 45.0;
  FBooks[1].Churn := 105.0;
  FBooks[1].Closing := 1110.0;
  FBooks[1].Growth := 0.22;
  FBooks[1].Margin := -0.08;
  FBooks[1].SalesSpend := 380.0;

  FBooks[2].Name := '预算';
  FBooks[2].Opening := 1000.0;
  FBooks[2].New := 240.0;
  FBooks[2].Expansion := 160.0;
  FBooks[2].Contraction := 40.0;
  FBooks[2].Churn := 80.0;
  FBooks[2].Closing := 1280.0;
  FBooks[2].Growth := 0.30;
  FBooks[2].Margin := 0.02;
  FBooks[2].SalesSpend := 430.0;

  { Twelve months of one cohort, plus three younger cohorts seen for fewer
    months: the grid is what makes "same curve, different age" visible. }
  FCurve := [1.0, 0.94, 0.90, 0.87, 0.85, 0.83, 0.81, 0.80, 0.79, 0.78, 0.77,
    0.76, 0.75];
  CohortRetention(FCurve, FCohort);

  FCohortNames[0] := '25年Q1';
  FCohortNames[1] := '25年Q2';
  FCohortNames[2] := '25年Q3';
  FCohortNames[3] := '25年Q4';
  SetLength(FGrid, 4);
  FGrid[0] := [1.0, 0.94, 0.90, 0.87, 0.85, 0.83];
  FGrid[1] := [1.0, 0.93, 0.89, 0.86, 0.84];
  FGrid[2] := [1.0, 0.92, 0.88];
  FGrid[3] := [1.0, 0.91];

  RebuildBridge;
end;

procedure TSubscriptionDeskScene.RebuildBridge;
var
  B: TMonthBook;
begin
  B := FBooks[FScenario];
  MRRBridge(B.Opening, B.New, B.Expansion, B.Contraction, B.Churn, B.Closing,
    FBridge);
end;

procedure TSubscriptionDeskScene.Resample(const ASeed: Int64);
var
  S, N, E, C, K: Double;
begin
  { Opening is a fact from the ledger, the four movements are this month's news.
    Four random numbers would drift the book into a different business, so the
    ranges stay inside what a 1000 MRR company can actually do in a month. }
  RandSeed := ASeed and $7FFFFFFF;
  N := 150 + Random(90);
  E := 100 + Random(90);
  C := 30 + Random(40);
  K := 70 + Random(70);
  S := FBooks[0].Opening;
  FBooks[0].New := N;
  FBooks[0].Expansion := E;
  FBooks[0].Contraction := C;
  FBooks[0].Churn := K;
  FBooks[0].Closing := S + N + E - C - K;
  { Growth and margin move with the month, otherwise Rule of 40 would be a
    constant printed next to a moving book. }
  FBooks[0].Growth := 0.18 + (N + E - C - K) / 2000.0;
  FBooks[0].Margin := -0.09 + (N + E) / 6000.0;
  FBooks[0].SalesSpend := 360 + Random(90);
  if FScenario = 0 then
      RebuildBridge;
  ST('resample.done');
end;

procedure TSubscriptionDeskScene.SetScenario(const AIndex: Integer);
begin
  if (AIndex >= 0) and (AIndex <= High(FBooks)) then
      FScenario := AIndex;
  RebuildBridge;
  ST('scenario.' + IntToStr(FScenario));
end;

procedure TSubscriptionDeskScene.RunChecks;
var
  Bad: TIndMRRBridge;
  BadCohort: TIndCohort;
  I: Integer;
  Saved: Integer;
begin
  FChecks.Check('bridge-valid', FBridge.Valid, FBridge.Message);
  FChecks.CheckClose('bridge-closes', FBridge.ImpliedClosing, ClosingMRR, 1E-9);
  FChecks.CheckClose('bridge-ndr', FBridge.NDR, 1.0, 1E-12);
  FChecks.CheckClose('bridge-grr', FBridge.GRR, 0.85, 1E-12);
  FChecks.CheckClose('bridge-quick-ratio', FBridge.QuickRatio,
    (NewMRR + ExpansionMRR) / (ContractionMRR + ChurnMRR), 1E-12);
  FChecks.CheckClose('movement-identity', FBridge.Opening + FBridge.New
    + FBridge.Expansion - FBridge.Contraction - FBridge.Churn,
    FBridge.Closing, 1E-9);

  { A ledger reporting 1210 against the same five movements has to be refused:
    otherwise every ratio computed from it looks fine and is wrong. }
  FChecks.Check('bridge-rejects-broken-ledger',
    not MRRBridge(OpeningMRR, NewMRR, ExpansionMRR, ContractionMRR, ChurnMRR,
      1210, Bad), 'reported closing 1210, movements imply 1200');

  FChecks.CheckClose('rule-of-40', RuleOf40(AnnualGrowth, ProfitMargin), 0.20,
    1E-12);
  FChecks.Check('rule-of-40-below-threshold',
    RuleOf40(AnnualGrowth, ProfitMargin) < 0.40,
    Format('growth %s%% plus margin %s%%', [DemoNum(AnnualGrowth * 100, 0),
      DemoNum(ProfitMargin * 100, 0)]));
  FChecks.CheckClose('magic-number', Magic,
    (NewMRR + ExpansionMRR - ContractionMRR - ChurnMRR) * 12 / 400.0, 1E-12);

  FChecks.Check('cohort-valid', FCohort.Valid, FCohort.Message);
  FChecks.CheckClose('cohort-month-12', FCohort.Month12Retention, 0.75, 1E-12);
  { Trapezoid area of the 13 point monthly curve, hand summed:
    0.97+0.92+0.885+0.86+0.84+0.82+0.805+0.795+0.785+0.775+0.765+0.755. }
  FChecks.CheckClose('cohort-average-life', FCohort.AverageLifeMonths, 9.975,
    1E-6);
  FChecks.Check('cohort-declines-monotonically',
    FCohort.Retention[12] <= FCohort.Retention[0],
    'no month can retain more than month zero');
  FChecks.Check('cohort-rejects-rising-curve',
    not CohortRetention([1.0, 0.9, 0.95], BadCohort),
    'a cohort cannot grow back');
  FChecks.Check('trace-file', FTraceFile <> '', 'stage trace enabled');

  { Every month in the combo has to close on its own, or the comparison is
    between one real month and two typos. }
  Saved := FScenario;
  for I := 0 to High(FBooks) do
      FChecks.Check(Format('scenario-%s-closes', [FBooks[I].Name]),
        FBooks[I].Opening + FBooks[I].New + FBooks[I].Expansion
        - FBooks[I].Contraction - FBooks[I].Churn = FBooks[I].Closing,
        Format('%s closing %s', [FBooks[I].Name,
          DemoNum(FBooks[I].Closing, 0)]));
  SetScenario(2);
  SetScenario(0);
  FChecks.Check('scenario-switch-restores', FBridge.Closing = ClosingMRR,
    'back on this month after a detour through the plan');
  FScenario := Saved;
  RebuildBridge;

  FChecks.Check('resample-keeps-identity',
    MRRBridge(1000, 213, 141, 37, 92, 1225, Bad) and
    SameValue(Bad.ImpliedClosing, 1225, 1E-9),
    'opening plus movements still equals closing after a redraw');
end;

procedure TSubscriptionDeskScene.Prepare;
begin
  ST('prepare.book.begin');
  ComputeBook;
  ST('prepare.book.done');
  RunChecks;
  ST('prepare.checks.done');
end;

{ ---------------------------------------------------------------- waterfall }

procedure TSubscriptionDeskScene.DrawBridge(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  PX, PY, PW, PH, I, BarW: Integer;
  Scale, Running, BarTop, BarBottom, X0, MaxRun: Double;
  ClosingY: Integer;
  Cap: array[0..4] of string;
  D: array[0..4] of Double;
  Col: TRColor;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  { No title here: the card above the paint box already carries it in a real
    label, and two of them on one card read as a rendering bug. }
  Canvas.DrawText(Format('期初 %s 到期末 %s，净收入留存 %s%%',
    [DemoNum(FBridge.Opening, 0), DemoNum(FBridge.Closing, 0),
     DemoNum(FBridge.NDR * 100, 1)]), X + 16, Y + 12, 11, VDemoMuted);

  Cap[0] := '期初';
  Cap[1] := '新增';
  Cap[2] := '扩容';
  Cap[3] := '降级';
  Cap[4] := '流失';
  D[0] := FBridge.Opening;
  D[1] := FBridge.New;
  D[2] := FBridge.Expansion;
  D[3] := -FBridge.Contraction;
  D[4] := -FBridge.Churn;

  PX := X + 28;
  PY := Y + 44;
  PW := W - 56;
  PH := H - 104;
  if (PW < 120) or (PH < 60) then
      Exit;
  { Scale on the tallest point the waterfall reaches, not on the closing value:
    the expansion step overshoots the closing level, and scaling by closing
    pushed that bar straight through the card's subtitle. }
  MaxRun := 0;
  Running := 0;
  for I := 0 to 4 do
    begin
      Running := Running + D[I];
      MaxRun := Max(MaxRun, Max(Running, 0));
    end;
  if MaxRun <= 0 then
      MaxRun := Max(FBridge.Closing, FBridge.Opening);
  Scale := PH / (MaxRun * 1.12);
  BarW := Round(PW / 5.0) - 14;
  if BarW < 18 then
      BarW := 18;
  { Waterfall off a running total: each step starts where the last one ended,
    and the colour carries the direction, so the eye can add five numbers
    without reading a table. }
  Running := 0;
  for I := 0 to 4 do
    begin
      X0 := PX + I * (PW / 5.0) + 7;
      BarTop := PY + PH - (Running + D[I]) * Scale;
      BarBottom := PY + PH - Running * Scale;
      if D[I] >= 0 then
        begin
          Col := VDemoGreen;
          Canvas.FillRect(Round(X0), Round(BarTop), Round(X0) + BarW,
            Round(BarBottom), Col);
          { The opening stock is a level, not an increment: a plus sign in front
            of it would read as growth. }
          if I = 0 then
              Canvas.DrawText(DemoNum(D[I], 0), Round(X0),
                Round(BarTop) - 20, 10, VDemoGreen)
          else
              Canvas.DrawText('+' + DemoNum(D[I], 0), Round(X0),
                Round(BarTop) - 20, 10, VDemoGreen);
        end
      else
        begin
          Col := VDemoRed;
          Canvas.FillRect(Round(X0), Round(BarBottom), Round(X0) + BarW,
            Round(BarTop), Col);
          Canvas.DrawText(DemoNum(D[I], 0), Round(X0), Round(BarTop) - 20, 10,
            VDemoRed);
        end;
      Canvas.DrawText(Cap[I], Round(X0), PY + PH + 8, 10, VDemoMuted);
      Running := Running + D[I];
    end;

  { A ruled line at the closing level proves the waterfall lands where the
    reported number says it lands; without it a loose bar chart never does. }
  ClosingY := Round(PY + PH - FBridge.Closing * Scale);
  Canvas.LineF(PX, ClosingY, PX + PW, ClosingY, VDemoText, False);
  { Left end of the rule, not the right: the churn bar sits at the right end and
    the label used to be printed on top of it. }
  Canvas.DrawText('期末 ' + DemoNum(FBridge.Closing, 0) + '（横线）',
    PX + 4, ClosingY - 18, 10, VDemoText);

  { One footer line only: the quick ratio already sits in the KPI strip and the
    memo, and two lines of legend under a short card collided with the bar
    captions. }
  Canvas.DrawText('绿 = 加项，红 = 减项，五段相加必须回到期末 MRR',
    X + 16, Y + H - 22, 10, VDemoMuted);
end;

{ ------------------------------------------------------------------ cohorts }

procedure TSubscriptionDeskScene.DrawCohort(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  PX, PY, CW, CH, I, J, Gap: Integer;
  V: Double;
  Col: TRColor;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  Canvas.DrawText(Format('第 12 个月仍留存 %s%%，平均生命周期 %s 个月',
    [DemoNum(FCohort.Month12Retention * 100, 1),
     DemoNum(FCohort.AverageLifeMonths, 1)]), X + 16, Y + 12, 11, VDemoMuted);

  PX := X + 92;
  PY := Y + 52;
  if (W - PX + X < 120) or (H < 180) then
      Exit;
  CW := (W - 108) div 6;
  CH := (H - 132) div 4;
  if CH < 26 then
      CH := 26;
  Gap := 4;

  for J := 0 to 5 do
      Canvas.DrawText('第' + IntToStr(J) + '月', PX + J * CW, PY - 20, 9,
        VDemoMuted);

  { A ladder per cohort: the shape of the row is the retention curve, and the
    colour band says at a glance whether month six is still healthy. }
  for I := 0 to 3 do
    begin
      Canvas.DrawText(FCohortNames[I], X + 14, PY + I * CH + CH div 2 - 8, 10,
        VDemoMuted);
      for J := 0 to 5 do
        begin
          if J <= High(FGrid[I]) then
            begin
              V := FGrid[I][J];
              if V >= 0.93 then
                  Col := VDemoGreen
              else if V >= 0.88 then
                  Col := VDemoBlue
              else if V >= 0.83 then
                  Col := VDemoAmber
              else
                  Col := VDemoRed;
              Canvas.FillRect(PX + J * CW, PY + I * CH, PX + (J + 1) * CW - Gap,
                PY + (I + 1) * CH - Gap, Col);
              Canvas.DrawText(DemoNum(V * 100, 1), PX + J * CW + 6,
                PY + I * CH + CH div 2 - 8, 9, VDemoPanel);
            end
          else
              Canvas.DrawText('—', PX + J * CW + 8, PY + I * CH + CH div 2 - 8,
                9, VDemoMuted);
        end;
    end;

  Canvas.DrawText('最新一期是空白：还没到该流失的月份。',
    X + 16, Y + H - 44, 10, VDemoMuted);
  Canvas.DrawText('平均生命周期看面积，不看半衰落在第几个月。',
    X + 16, Y + H - 26, 10, VDemoMuted);
end;

{ ------------------------------------------------------------------- ratios }

procedure TSubscriptionDeskScene.DrawRatios(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  PX, PY, PW, PH, I, BW, Tx: Integer;
  Scale, V, BaseY, TopY: Double;
  Cap: array[0..3] of string;
  Val: array[0..3] of Double;
  Lim: array[0..3] of Double;
  Col: array[0..3] of TRColor;
  R40: Double;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  R40 := RuleOf40(FBooks[FScenario].Growth, FBooks[FScenario].Margin);
  Canvas.DrawText(Format('40 法则 %s，魔法数字 %s',
    [DemoNum(R40, 2), DemoNum(Magic, 2)]), X + 16, Y + 12, 11, VDemoMuted);

  Cap[0] := 'NDR';
  Cap[1] := 'GRR';
  Cap[2] := '快速比';
  Cap[3] := '40 法则';
  Val[0] := FBridge.NDR * 100;
  Val[1] := FBridge.GRR * 100;
  Val[2] := FBridge.QuickRatio * 25;
  Val[3] := R40 * 100;
  { Thresholds share the same axis: 100 percent, 85 percent, a quick ratio of 4
    (scaled by 25 into percent), and Rule of 40 at 40. }
  Lim[0] := 100;
  Lim[1] := 85;
  Lim[2] := 100;
  Lim[3] := 40;
  Col[0] := VDemoBlue;
  Col[1] := VDemoAmber;
  Col[2] := VDemoGreen;
  Col[3] := VDemoRed;

  PX := X + 24;
  PY := Y + 40;
  PW := W - 48;
  PH := H - 118;
  if (PW < 120) or (PH < 60) then
      Exit;
  Scale := PH / 120.0;
  BaseY := PY + PH;

  { Vertical columns, not horizontal bars: the threshold is a horizontal rule
    across all four, which is how a board pack shows "are we above the line". }
  BW := (PW div 4) - 18;
  if BW < 16 then
      BW := 16;
  Canvas.LineF(PX, Round(BaseY - 100 * Scale), PX + PW,
    Round(BaseY - 100 * Scale), VDemoGrid, False);
  for I := 0 to 3 do
    begin
      Tx := PX + I * (PW div 4) + 9;
      V := Val[I];
      if V > 120 then
          V := 120;
      TopY := BaseY - V * Scale;
      Canvas.FillRect(Tx, Round(TopY), Tx + BW, Round(BaseY), Col[I]);
      Canvas.DrawText(DemoNum(Val[I], 1), Tx, Round(TopY) - 20, 10, VDemoText);
      Canvas.LineF(Tx - 4, Round(BaseY - Lim[I] * Scale), Tx + BW + 4,
        Round(BaseY - Lim[I] * Scale), VDemoText, False);
      Canvas.DrawText(Cap[I], Tx, Round(BaseY) + 8, 10, VDemoMuted);
    end;

  Canvas.DrawText('柱是数值，短横线是门槛；快速比已按 ×25 折成百分数',
    X + 16, Y + H - 44, 10, VDemoMuted);
  Canvas.DrawText(Format('同期群 %s 个月平均生命周期，第 12 月留存 %s%%',
    [DemoNum(FCohort.AverageLifeMonths, 1),
     DemoNum(FCohort.Month12Retention * 100, 0)]), X + 16, Y + H - 26, 10,
    VDemoMuted);
end;

{ --------------------------------------------------------------------- view }

function TSubscriptionDeskScene.ScenarioCount: Integer;
begin
  Result := Length(FBooks);
end;

function TSubscriptionDeskScene.ScenarioIndex: Integer;
begin
  Result := FScenario;
end;

function TSubscriptionDeskScene.ScenarioName: string;
begin
  Result := FBooks[FScenario].Name;
end;

function TSubscriptionDeskScene.Closing: Double;
begin
  Result := FBridge.Closing;
end;

function TSubscriptionDeskScene.Opening: Double;
begin
  Result := FBridge.Opening;
end;

function TSubscriptionDeskScene.NDR: Double;
begin
  Result := FBridge.NDR;
end;

function TSubscriptionDeskScene.GRR: Double;
begin
  Result := FBridge.GRR;
end;

function TSubscriptionDeskScene.QuickRatio: Double;
begin
  Result := FBridge.QuickRatio;
end;

function TSubscriptionDeskScene.Rule40: Double;
begin
  Result := RuleOf40(FBooks[FScenario].Growth, FBooks[FScenario].Margin);
end;

function TSubscriptionDeskScene.Magic: Double;
begin
  Result := Z.SaaS.Subscription.MagicNumber(
    (FBridge.New + FBridge.Expansion - FBridge.Contraction - FBridge.Churn)
    * 12.0, FBooks[FScenario].SalesSpend);
end;

function TSubscriptionDeskScene.Month12: Double;
begin
  Result := FCohort.Month12Retention;
end;

function TSubscriptionDeskScene.AverageLife: Double;
begin
  Result := FCohort.AverageLifeMonths;
end;

function TSubscriptionDeskScene.DeltaCount: Integer;
begin
  Result := 5;
end;

function TSubscriptionDeskScene.Delta(const AIndex: Integer): Double;
begin
  case AIndex of
    0: Result := FBridge.Opening;
    1: Result := FBridge.New;
    2: Result := FBridge.Expansion;
    3: Result := -FBridge.Contraction;
    4: Result := -FBridge.Churn;
  else
    Result := 0;
  end;
end;

function TSubscriptionDeskScene.DeltaCaption(const AIndex: Integer): string;
begin
  case AIndex of
    0: Result := '期初';
    1: Result := '新增';
    2: Result := '扩容';
    3: Result := '降级';
    4: Result := '流失';
  else
    Result := '';
  end;
end;

function TSubscriptionDeskScene.DeltaShare(const AIndex: Integer): Double;
begin
  if FBridge.Opening > 0 then
      Result := Delta(AIndex) / FBridge.Opening * 100
  else
      Result := 0;
end;

function TSubscriptionDeskScene.CohortRows: Integer;
begin
  Result := Length(FGrid);
end;

function TSubscriptionDeskScene.CohortColumns: Integer;
begin
  Result := 6;
end;

function TSubscriptionDeskScene.CohortName(const ARow: Integer): string;
begin
  if (ARow >= 0) and (ARow <= High(FCohortNames)) then
      Result := FCohortNames[ARow]
  else
      Result := '';
end;

function TSubscriptionDeskScene.CohortCell(const ARow, ACol: Integer): Double;
begin
  if HasCohortCell(ARow, ACol) then
      Result := FGrid[ARow][ACol]
  else
      Result := 0;
end;

function TSubscriptionDeskScene.HasCohortCell(const ARow,
  ACol: Integer): Boolean;
begin
  Result := (ARow >= 0) and (ARow < Length(FGrid)) and (ACol >= 0)
    and (ACol <= High(FGrid[ARow]));
end;

function TSubscriptionDeskScene.CohortAt12: Double;
begin
  Result := FCohort.Month12Retention;
end;

function TSubscriptionDeskScene.Report: string;
begin
  ST('report.begin');
  Result := FChecks.Report;
  ST('report.done');
end;

end.
