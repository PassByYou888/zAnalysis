unit _303_OeePlantScene;

{
  Demo _303 - OEE and plant economics desk.

  Story: one shift on a five station line.  The shift was planned for 480
  minutes, actually ran 420, made 700 pieces against a 0.5 minute ideal cycle,
  and 665 of them were good.  That is an OEE of 69.3 percent, and the three
  losses behind it are 60 minutes of downtime, 70 minutes of running slower
  than the ideal cycle, and 17.5 minutes spent making scrap.

  Three charts, three questions a plant manager is actually asked:
    * where did the shift go - the loss waterfall, which must add up to
      planned minus net production time;
    * can the line meet takt - station times against the takt line, with the
      bottleneck named;
    * what lot size - total cost curves, because a changeover cost that is
      left out of EOQ quietly buys inventory.

  The scene owns the arithmetic and paints into a rectangle; the window owns
  the controls.  "Freight" (the shift) can be resampled and the changeover
  length can be switched, so the same window answers "what if" without a
  rebuild.

  All arithmetic comes from Z.Ops.Manufacturing; this unit only lays out pixels.
}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Check,
  Z.Industry.Common, Z.Ops.Manufacturing;

const
  { Lot size the plant actually runs today; the curve marks it against the
    economic quantity so the gap reads as money instead of theory. }
  CurrentLot = 500.0;

type
  TOeePlantScene = class
  private
    FOee: TIndOEE;
    FStations: TIndFloatArray;
    FStationNames: array[0..4] of string;
    FBalance, FLoss: Double;
    FBottleneck: Integer;
    FTaktMinutes, FTaktValue: Double;
    FEoq30, FEoq90: Double;
    FAvail, FMtbf, FMttr: Double;
    FSetupView: Double;
    FEoqView: Double;
    FSeed: Int64;
    FRngState: Cardinal;
    FShiftTag: string;
    FChecks: TDemoChecks;
    FTraceFile: string;
    procedure ST(const Stage: string);
    procedure ComputeShift;
    procedure RunChecks;
    function LotCost(const Q, SetupMinutes: Double): Double;
    function NextUnit: Double;
    function FGetStationCount: Integer;
  public
    constructor Create(const ATraceFile: string = '');
    destructor Destroy; override;
    procedure Prepare;
    procedure Resample(const ASeed: Int64);
    procedure SetSetupMinutes(const AMinutes: Double);
    function Report: string;

    { Charts: paint into the rectangle the control hands over. }
    procedure DrawLossChart(const Canvas: TLearnCanvas;
      const X, Y, W, H: Integer);
    procedure DrawBalanceChart(const Canvas: TLearnCanvas;
      const X, Y, W, H: Integer);
    procedure DrawLotChart(const Canvas: TLearnCanvas;
      const X, Y, W, H: Integer);

    { Read only view of the shift. }
    property Seed: Int64 read FSeed;
    property ShiftTag: string read FShiftTag;
    property PlannedMinutes: Double read FOee.PlannedMinutes;
    property NetProductionMinutes: Double read FOee.NetProductionMinutes;
    property Oee: Double read FOee.OEE;
    property Availability: Double read FOee.Availability;
    property Performance: Double read FOee.Performance;
    property Quality: Double read FOee.Quality;
    property LossDowntime: Double read FOee.LossDowntime;
    property LossSpeed: Double read FOee.LossSpeed;
    property LossQuality: Double read FOee.LossQuality;
    property StationCount: Integer read FGetStationCount;
    function StationName(const AIndex: Integer): string;
    function StationTime(const AIndex: Integer): Double;
    property Bottleneck: Integer read FBottleneck;
    property Balance: Double read FBalance;
    property BalanceLoss: Double read FLoss;
    property TaktMinutes: Double read FTaktMinutes;
    property TaktValue: Double read FTaktValue;
    property Eoq30: Double read FEoq30;
    property Eoq90: Double read FEoq90;
    property EoqView: Double read FEoqView;
    property SetupView: Double read FSetupView;
    property MtbfHours: Double read FMtbf;
    property MttrHours: Double read FMttr;
    property FleetAvailability: Double read FAvail;
  end;

implementation

const
  PlannedShiftMinutes = 480.0;
  RunMinutes = 420.0;
  IdealCycleMinutes = 0.5;
  TotalPieces = 700.0;
  GoodPieces = 665.0;
  DemandPerShift = 60.0;
  ShiftHours = 8.0;
  AnnualDemand = 12000.0;
  HoldingCost = 2.5;
  LineCostPerHour = 60.0;
  SetupShort = 30.0;
  SetupLong = 90.0;
  { Plot window for the lot size curve: below 100 the setup branch dominates and
    the curve leaves the panel, above 1200 it is a straight holding cost line. }
  QMinLot = 100.0;
  QMaxLot = 1200.0;
  ShiftNames: array[0..3] of string =
    ('早班', '中班', '夜班', '周末班');

constructor TOeePlantScene.Create(const ATraceFile: string = '');
begin
  inherited Create;
  FTraceFile := ATraceFile;
  FSeed := 20261203;
  FSetupView := SetupLong;
  FChecks := TDemoChecks.Create;
  ST('ctor.done');
end;

destructor TOeePlantScene.Destroy;
begin
  FChecks.Free;
  inherited Destroy;
end;

procedure TOeePlantScene.ST(const Stage: string);
begin
  if FTraceFile <> '' then
      TraceStage(FTraceFile, Stage);
end;

function TOeePlantScene.FGetStationCount: Integer;
begin
  Result := Length(FStations);
end;

{ One uniform draw in [0,1).  A 32 bit LCG is enough for a demo that only needs
  a different looking shift per click, and it keeps the scene independent of
  any random unit's seeding rules. }
function TOeePlantScene.NextUnit: Double;
begin
  FRngState := FRngState * 1103515245 + 12345;
  Result := ((FRngState shr 8) and $FFFFFF) / 16777216.0;
end;

function TOeePlantScene.StationName(const AIndex: Integer): string;
begin
  if (AIndex >= 0) and (AIndex <= High(FStationNames)) then
      Result := FStationNames[AIndex]
  else
      Result := '';
end;

function TOeePlantScene.StationTime(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex < Length(FStations)) then
      Result := FStations[AIndex]
  else
      Result := 0;
end;

{ Total annual cost of a lot size: setup per order plus average holding cost. }
function TOeePlantScene.LotCost(const Q, SetupMinutes: Double): Double;
begin
  Result := AnnualDemand / Q * (SetupMinutes / 60.0 * LineCostPerHour)
    + Q / 2.0 * HoldingCost;
end;

procedure TOeePlantScene.ComputeShift;
begin
  ComputeOEE(PlannedShiftMinutes, RunMinutes, IdealCycleMinutes, TotalPieces,
    GoodPieces, FOee);
  FStations := [4.2, 5.6, 4.9, 7.1, 5.3];
  FStationNames[0] := 'S1 下料';
  FStationNames[1] := 'S2 焊接';
  FStationNames[2] := 'S3 涂装';
  FStationNames[3] := 'S4 检测';
  FStationNames[4] := 'S5 包装';
  LineBalance(FStations, FBalance, FLoss, FBottleneck);
  FTaktMinutes := ShiftHours * 60.0;
  FTaktValue := TaktTime(FTaktMinutes, DemandPerShift);
  FEoq30 := SetupAwareLotSize(AnnualDemand, HoldingCost, SetupShort,
    LineCostPerHour);
  FEoq90 := SetupAwareLotSize(AnnualDemand, HoldingCost, SetupLong,
    LineCostPerHour);
  FEoqView := SetupAwareLotSize(AnnualDemand, HoldingCost, FSetupView,
    LineCostPerHour);
  FAvail := AvailabilityFromFailures(1000, 40, 5);
  FMtbf := MTBF(1000, 5);
  FMttr := MTTR(40, 5);
  FShiftTag := ShiftNames[0];
end;

{ A different shift: run time, output and station times all move a little, so
  the page is alive without inventing a second story.  The invariants the
  self test pins are on the canonical shift, not on this draw. }
procedure TOeePlantScene.Resample(const ASeed: Int64);
var
  Run: Double;
  Pieces, Good, Cycle: Double;
  I: Integer;
  Frac: Double;
begin
  FSeed := ASeed;
  FRngState := Cardinal(ASeed and $7FFFFFFF) or 1;
  Run := 400 + NextUnit * 40;
  Cycle := IdealCycleMinutes * (0.96 + NextUnit * 0.08);
  Pieces := Round(Run / Cycle * (0.78 + NextUnit * 0.06));
  Good := Round(Pieces * (0.93 + NextUnit * 0.05));
  if not ComputeOEE(PlannedShiftMinutes, Run, Cycle, Pieces, Good, FOee) then
    begin
      { Keep the page usable even if a draw lands out of range. }
      ComputeOEE(PlannedShiftMinutes, RunMinutes, IdealCycleMinutes,
        TotalPieces, GoodPieces, FOee);
    end;

  for I := 0 to High(FStationNames) do
    begin
      Frac := 0.96 + NextUnit * 0.08;
      if I = 3 then
          Frac := Frac + 0.10;
      FStations[I] := FStations[I] * Frac;
    end;
  LineBalance(FStations, FBalance, FLoss, FBottleneck);
  FShiftTag := ShiftNames[Cardinal(FSeed) mod Length(ShiftNames)];
  FEoqView := SetupAwareLotSize(AnnualDemand, HoldingCost, FSetupView,
    LineCostPerHour);
  ST('resample.done');
end;

procedure TOeePlantScene.SetSetupMinutes(const AMinutes: Double);
begin
  if AMinutes <= 0 then
      Exit;
  FSetupView := AMinutes;
  FEoqView := SetupAwareLotSize(AnnualDemand, HoldingCost, FSetupView,
    LineCostPerHour);
  ST('setup.view');
end;

procedure TOeePlantScene.RunChecks;
var
  Bad: TIndOEE;
  BottleneckTime: Double;
begin
  FChecks.Check('oee-valid', FOee.Valid, FOee.Message);
  { Expectations are written with integer literals on purpose: fpc types a real
    constant as the smallest type that holds it exactly, so 840.0 is a Single
    and 700 / 840.0 is a single precision division (2E-8 off), while 700 / 840
    is done in double.  Delphi evaluates the same expression in Extended, which
    is why the original .pas could write 840.0 here and still hold 1E-12. }
  FChecks.CheckClose('oee-availability', FOee.Availability, 0.875, 1E-9);
  FChecks.CheckClose('oee-performance', FOee.Performance, 700 / 840, 1E-12);
  FChecks.CheckClose('oee-quality', FOee.Quality, 0.95, 1E-12);
  FChecks.CheckClose('oee-value', FOee.OEE, 0.875 * (700 / 840) * 0.95, 1E-12);
  { The whole point of the unit: the three losses are the lost time, and they
    are time, not percentages, so they can be compared with a shift. }
  FChecks.CheckClose('loss-identity',
    FOee.LossDowntime + FOee.LossSpeed + FOee.LossQuality,
    FOee.PlannedMinutes - FOee.NetProductionMinutes, 1E-9);
  FChecks.CheckClose('net-production-minutes', FOee.NetProductionMinutes,
    332.5, 1E-12);
  FChecks.CheckClose('downtime-minutes', FOee.LossDowntime, 60, 1E-12);
  FChecks.CheckClose('speed-minutes', FOee.LossSpeed, 70, 1E-12);
  FChecks.CheckClose('quality-minutes', FOee.LossQuality, 17.5, 1E-12);

  FChecks.CheckClose('takt-minutes', FTaktValue, 8.0, 1E-12);
  BottleneckTime := FStations[FBottleneck];
  FChecks.Check('balance-valid', FBalance > 0, 'rate ' + DemoNum(FBalance, 4));
  FChecks.CheckClose('balance-rate', FBalance, 27.1 / 35.5, 1E-9);
  FChecks.CheckClose('balance-loss', FLoss, 1.0 - 27.1 / 35.5, 1E-9);
  FChecks.Check('bottleneck-is-test', FBottleneck = 3,
    FStationNames[FBottleneck] + ' at ' + DemoNum(BottleneckTime, 1) + ' min');
  FChecks.Check('line-beats-takt', BottleneckTime < FTaktValue,
    Format('bottleneck %s min against takt %s min',
      [DemoNum(BottleneckTime, 1), DemoNum(FTaktValue, 1)]));

  FChecks.CheckClose('mtbf-hours', FMtbf, 200, 1E-12);
  FChecks.CheckClose('mttr-hours', FMttr, 8, 1E-12);
  FChecks.CheckClose('availability-from-failures', FAvail, 200 / 208, 1E-12);

  FChecks.CheckClose('eoq-30-minute-setup', FEoq30, Sqrt(2 * 12000 * 30 / 2.5), 1E-9);
  FChecks.CheckClose('eoq-90-minute-setup', FEoq90, Sqrt(2 * 12000 * 90 / 2.5), 1E-9);
  { Three times the changeover cost is sqrt(3) times the lot, not three times:
    the square root is the reason a changeover reduction pays off faster than
    intuition suggests. }
  FChecks.CheckClose('eoq-scales-with-root-setup', FEoq90 / FEoq30, Sqrt(3), 1E-9);

  FChecks.Check('rejects-good-above-total',
    not ComputeOEE(PlannedShiftMinutes, RunMinutes, IdealCycleMinutes, TotalPieces,
      750, Bad), '750 good out of 700 made');
  FChecks.Check('rejects-run-above-planned',
    not ComputeOEE(PlannedShiftMinutes, 500, IdealCycleMinutes, TotalPieces,
      GoodPieces, Bad), 'run 500 against planned 480');
  FChecks.Check('trace-file', FTraceFile <> '', 'stage trace enabled');
end;

procedure TOeePlantScene.Prepare;
begin
  ST('prepare.shift.begin');
  ComputeShift;
  ST('prepare.shift.done');
  RunChecks;
  ST('prepare.checks.done');
end;

{ ------------------------------------------------------------------- chart 1 }

procedure TOeePlantScene.DrawLossChart(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  PX, PY, PW, BarH, RowH, I: Integer;
  Scale, Cursor, Seg: Double;
  Labels: array[0..3] of string;
  Values: array[0..3] of Double;
  Colors: array[0..3] of TRColor;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  Canvas.DrawText(Format('OEE %s%%　净生产 %s 分钟　共 %s 分钟',
    [DemoNum(FOee.OEE * 100, 1), DemoNum(FOee.NetProductionMinutes, 1),
     DemoNum(FOee.PlannedMinutes, 0)]), X + 16, Y + 10, 11, VDemoMuted);

  PX := X + 16;
  PY := Y + 50;
  PW := W - 32;
  BarH := 46;
  Scale := PW / FOee.PlannedMinutes;

  { One bar, four segments, drawn left to right in the order the minutes were
    actually lost: downtime, then slow running, then scrap, then good time. }
  Values[0] := FOee.LossDowntime;
  Values[1] := FOee.LossSpeed;
  Values[2] := FOee.LossQuality;
  Values[3] := FOee.NetProductionMinutes;
  Colors[0] := VDemoRed;
  Colors[1] := VDemoAmber;
  Colors[2] := VDemoBlue;
  Colors[3] := VDemoGreen;
  Labels[0] := '停机';
  Labels[1] := '降速';
  Labels[2] := '废品';
  Labels[3] := '有效';

  Cursor := PX;
  for I := 0 to 3 do
    begin
      Seg := Values[I] * Scale;
      Canvas.FillRect(Round(Cursor), PY, Round(Cursor + Seg), PY + BarH,
        Colors[I]);
      Cursor := Cursor + Seg;
    end;
  Canvas.DrawText('0', PX, PY + BarH + 8, 9, VDemoMuted);
  Canvas.DrawText('480 分钟', PX + PW - 52, PY + BarH + 8, 9, VDemoMuted);

  { Legend as rows with the same colour chips, so the numbers are readable even
    when a segment is seven pixels wide. }
  PY := PY + BarH + 36;
  RowH := Min(52, (Y + H - 24 - PY) div 4);
  for I := 0 to 3 do
    begin
      Canvas.FillRect(PX, PY + I * RowH + 4, PX + 10, PY + I * RowH + 14,
        Colors[I]);
      Canvas.DrawText(Labels[I], PX + 20, PY + I * RowH + 6, 12, VDemoText);
      Canvas.DrawText(Format('%s 分钟　占计划 %s%%',
        [DemoNum(Values[I], 1),
         DemoNum(Values[I] / FOee.PlannedMinutes * 100, 1)]),
        PX + 74, PY + I * RowH + 6, 12, VDemoMuted);
    end;
end;

{ ------------------------------------------------------------------- chart 2 }

procedure TOeePlantScene.DrawBalanceChart(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  PX, PY, PW, RowH, I, BarTo: Integer;
  MaxScale, Bar, TaktX: Double;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  Canvas.DrawText(Format('平衡率 %s%%　空闲 %s%%　瓶颈 %s',
    [DemoNum(FBalance * 100, 1), DemoNum(FLoss * 100, 1),
     FStationNames[FBottleneck]]), X + 16, Y + 10, 11, VDemoMuted);

  PX := X + 74;
  PY := Y + 60;
  PW := W - 130;
  RowH := (H - 150) div 5;
  { Eighteen percent headroom past takt: the longest bar's minute label has to
    fit inside the panel, and at full width it was clipped by the edge. }
  MaxScale := Max(FTaktValue, FStations[FBottleneck]) * 1.34;

  { Takt is a vertical rule, not a bar: the question is whether every station
    fits under it, so it must span the full plot height. }
  TaktX := PX + PW * (FTaktValue / MaxScale);
  Canvas.LineF(TaktX, PY - 12, TaktX, PY + 5 * RowH, VDemoAmber, False);
  Canvas.DrawText('节拍 ' + DemoNum(FTaktValue, 1) + ' 分钟', TaktX + 6,
    Y + 36, 10, VDemoAmber);

  for I := 0 to 4 do
    begin
      Canvas.DrawText(FStationNames[I], X + 12, PY + I * RowH + 10, 11,
        VDemoMuted);
      Bar := FStations[I] / MaxScale * PW;
      BarTo := Round(PX + Bar);
      if I = FBottleneck then
          Canvas.FillRect(PX, PY + I * RowH + 3, BarTo,
            PY + I * RowH + 17, VDemoRed)
      else
          Canvas.FillRect(PX, PY + I * RowH + 3, BarTo,
            PY + I * RowH + 17, VDemoBlue);
      Canvas.DrawText(DemoNum(FStations[I], 1) + ' 分钟', BarTo + 6,
        PY + I * RowH + 11, 10, VDemoText);
    end;

  Canvas.DrawText(Format('每班 %s 件，节拍按 %s 分钟可用时间折算',
    [DemoNum(DemandPerShift, 0), DemoNum(FTaktMinutes, 0)]),
    X + 16, Y + H - 26, 10, VDemoMuted);
end;

{ ------------------------------------------------------------------- chart 3 }

procedure TOeePlantScene.DrawLotChart(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  PX, PY, PW, PH, I, K, Samples: Integer;
  Q, PrevQ, PrevCost, Cost, CostMax, ScaleX, ScaleY: Double;
  Col: TRColor;
  MarkX, MarkY: Integer;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  Canvas.DrawText(Format('换型 %s 分钟 → 经济批量 %s 件',
    [DemoNum(FSetupView, 0), DemoNum(FEoqView, 0)]),
    X + 16, Y + 10, 11, VDemoMuted);

  PX := X + 56;
  PY := Y + 58;
  PW := W - 80;
  PH := H - 176;
  if PH < 60 then
      PH := 60;
  Samples := 48;

  { Sample the cost function first to fix the vertical scale, so both curves
    share one axis and the long changeover visibly sits above the short one. }
  CostMax := 0;
  for I := 0 to Samples do
    begin
      Q := QMinLot + (QMaxLot - QMinLot) * I / Samples;
      CostMax := Max(CostMax, LotCost(Q, Max(Max(SetupShort, SetupLong), FSetupView)));
    end;
  CostMax := CostMax * 1.05;
  ScaleX := PW / (QMaxLot - QMinLot);
  ScaleY := PH / CostMax;

  DrawVPlotGrid(Canvas, PX, PY, PW, PH, 2, 3);
  Canvas.DrawText(DemoNum(CostMax, 0), PX - 50, PY + 2, 10, VDemoMuted);
  Canvas.DrawText('0', PX - 24, PY + PH + 2, 10, VDemoMuted);
  Canvas.DrawText(DemoNum(QMinLot, 0), PX - 8, PY + PH + 16, 10, VDemoMuted);
  Canvas.DrawText(DemoNum(QMaxLot, 0) + ' 件', PX + PW - 56,
    PY + PH + 16, 10, VDemoMuted);

  for I := 0 to 1 do
    begin
      if I = 0 then
          Col := VDemoBlue
      else
          Col := VDemoAmber;
      PrevQ := QMinLot;
      PrevCost := LotCost(PrevQ, SetupShort + I * (SetupLong - SetupShort));
      for K := 1 to Samples do
        begin
          Q := QMinLot + (QMaxLot - QMinLot) * K / Samples;
          Cost := LotCost(Q, SetupShort + I * (SetupLong - SetupShort));
          Canvas.LineF(PX + (PrevQ - QMinLot) * ScaleX,
            PY + PH - PrevCost * ScaleY, PX + (Q - QMinLot) * ScaleX,
            PY + PH - Cost * ScaleY, Col, False);
          PrevQ := Q;
          PrevCost := Cost;
        end;
    end;

  { The lot the plant runs today against the economic quantity implied by the
    changeover on screen: the gap is inventory somebody is paying for. }
  MarkX := Round(PX + (CurrentLot - QMinLot) * ScaleX);
  MarkY := Round(PY + PH - LotCost(CurrentLot, FSetupView) * ScaleY);
  Canvas.LineF(MarkX, PY, MarkX, PY + PH, VDemoGreen, False);
  Canvas.DrawText('现批 ' + DemoNum(CurrentLot, 0), MarkX + 4, PY + 2, 10,
    VDemoGreen);

  { An economic quantity above the plotted window cannot get a line on the
    axis; say so instead of drawing a marker outside the panel. }
  if FEoqView <= QMaxLot then
    begin
      Canvas.LineF(PX + (FEoqView - QMinLot) * ScaleX, MarkY - 14,
        PX + (FEoqView - QMinLot) * ScaleX, MarkY + 6, VDemoAmber, False);
      Canvas.DrawText('EOQ ' + DemoNum(FEoqView, 0),
        Round(PX + (FEoqView - QMinLot) * ScaleX) - 14, PY + PH + 30, 10,
        VDemoAmber);
    end
  else
      Canvas.DrawText('EOQ ' + DemoNum(FEoqView, 0) + ' ＞ ' + DemoNum(QMaxLot, 0),
        PX + PW - 104, PY + PH + 30, 10, VDemoAmber);

  Canvas.DrawText('蓝色 30 分钟换型　橙色 90 分钟', X + 16, Y + H - 26, 10,
    VDemoMuted);
end;

function TOeePlantScene.Report: string;
begin
  ST('report.begin');
  Result := FChecks.Report;
  ST('report.done');
end;

end.
