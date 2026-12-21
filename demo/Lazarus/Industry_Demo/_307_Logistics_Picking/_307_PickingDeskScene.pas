unit _307_PickingDeskScene;

{
  Demo _307 - Logistics picking desk.

  Story: a manual pick area of four aisles and six bay sections per aisle,
  twenty four SKUs, three hundred orders of six lines per day. Pick travel is
  most of the order labour, so three levers are quantified separately against
  today's practice:
    1. routing      - the S-shape most sites run versus 2-opt on the same lines;
    2. slotting     - fast movers to the front bays, same position pool;
    3. batch picking- three orders per trip, so one walk serves eighteen lines.

  What is drawn:
    * the layout with a 2-opt route drawn over it, zone bands behind it;
    * five travel steps: as-is S-shape, as-is 2-opt, slotted S-shape, slotted
      2-opt, slotted 2-opt with batches, so each lever keeps its own number;
    * the zone mix (SKUs and picks per band) and the labour bill.

  All arithmetic comes from Z.Industry.Warehouse; this unit only builds a
  deterministic book and lays out pixels. No percentage is hard coded: every
  money figure is derived from metres, seconds and a stated labour rate.
}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Math, Classes, StrUtils,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Check,
  Z.Industry.Common, Z.Industry.Warehouse;

type
  TCodes = TArray<string>;

  TPickingDeskScene = class
  private
    FSeed: Int64;
    FSlots: TWhSlotArray;        { slotted layout, the "after" state }
    FSlotsBefore: TWhSlotArray;  { as-is layout, the "before" state }
    FZones: TWhZoneArray;
    FTourS0, FTourO0: TWhTour;   { first sampled order, for the picture }
    FS0, FO0, FS1, FO1, FB1: Double;
    FPasses: Integer;
    FEcon: TWhResult;
    FGoldPicks, FSilverPicks, FBronzePicks: Double;
    FBook: array of TCodes;
    FBatch: Integer;
    FChecks: TDemoChecks;
    FTraceFile: string;
    function NextUniform: Double;
    procedure ST(const Stage: string);
    procedure GenerateBook;
    procedure SimulateOrders;
    procedure RecomputeBatch;
    function IndexOfCode(const Slots: TWhSlotArray; const Code: string): Integer;
    procedure RunChecks;
  public
    constructor Create(const ATraceFile: string = '');
    destructor Destroy; override;
    procedure Prepare;
    function Report: string;

    { A new day of orders over the same racks: the layout is a capital decision,
      the order book is not, so only the second one is resampled here. }
    procedure Resample(const ASeed: Int64);
    procedure SetBatch(const ACount: Integer);
    function BatchCount: Integer;
    function StepCount: Integer;
    function StepTitle(const AIndex: Integer): string;
    function StepMetres(const AIndex: Integer): Double;
    function StepShare(const AIndex: Integer): Double;
    function TravelShare: Double;
    function SavingMin: Double;
    function SavingMoney: Double;
    function SavingFTE: Double;
    function SavingPct: Double;
    function TravelHours: Double;
    function BeforeHours: Double;
    function PassCount: Integer;
    function ZoneCount(const AIndex: Integer): Integer;
    function ZonePicks(const AIndex: Integer): Double;
    function ZoneName(const AIndex: Integer): string;
    function GoldSkuShare: Double;
    function PaybackDays: Double;
    function WalkSpeed: Double;
    function SkuTotal: Integer;

    { Charts.  Each paints inside the rectangle its own control hands over. }
    procedure DrawMap(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    procedure DrawSteps(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    procedure DrawZones(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
  end;

implementation

const
  SkuCount = 24;
  AisleCount = 4;
  BayCount = 6;
  OrdersPerDay = 300;
  LinesPerOrder = 6;
  BatchSize = 3;
  SampleOrders = 45;
  LaborCostPerHour = 42.0;   { loaded cost of a picker, currency units }
  PickersPerShift = 2;
  ParetoExp = 1.15;

constructor TPickingDeskScene.Create(const ATraceFile: string = '');
begin
  inherited Create;
  FTraceFile := ATraceFile;
  ST('ctor.begin');
  FSeed := 20261127;
  FBatch := BatchSize;
  FChecks := TDemoChecks.Create;
  ST('ctor.done');
end;

destructor TPickingDeskScene.Destroy;
begin
  FChecks.Free;
  inherited Destroy;
end;

procedure TPickingDeskScene.ST(const Stage: string);
begin
  if FTraceFile <> '' then
    TraceStage(FTraceFile, Stage);
end;

function TPickingDeskScene.NextUniform: Double;
begin
  FSeed := (FSeed * 1103515245 + 12345) mod 2147483648;
  Result := FSeed / 2147483648.0;
end;

function TPickingDeskScene.IndexOfCode(const Slots: TWhSlotArray;
  const Code: string): Integer;
var
  K: Integer;
begin
  Result := -1;
  for K := 0 to High(Slots) do
    if Slots[K].Code = Code then Exit(K);
end;

procedure TPickingDeskScene.GenerateBook;
var
  I, J, Aisle, Bay: Integer;
  Velocity: Double;
  Pos: TWhPoint;
begin
  { Velocities follow a rank power law: the fastest SKU takes ~90 picks a day,
    the tail takes a handful. Positions cover the area once, so slotting is a
    move of tenants, not a rebuild of racks. }
  SetLength(FSlots, SkuCount);
  SetLength(FSlotsBefore, SkuCount);
  for I := 0 to SkuCount - 1 do
    begin
      Velocity := 90.0 * Power(I + 1, -ParetoExp) + 3.0;
      FSlots[I].Code := 'SKU-' + IntToHex(I + 1, 2);
      FSlots[I].PicksPerDay := Velocity;
      FSlots[I].CubePerUnit := 0.02 + 0.01 * (I mod 3);
      Aisle := I div BayCount;
      Bay := I mod BayCount;
      FSlots[I].Pos := MakeWhPoint(Aisle, Bay);
      FSlotsBefore[I] := FSlots[I];
    end;

  { As-is layout: the same twenty four positions, shuffled. Fisher-Yates over
    the position pool keeps it a permutation, so the story stays "we moved
    stock", not "we built a new warehouse". }
  for I := SkuCount - 1 downto 1 do
    begin
      J := Trunc(NextUniform * (I + 1));
      if J > I then J := I;
      if J <> I then
        begin
          Pos := FSlotsBefore[I].Pos;
          FSlotsBefore[I].Pos := FSlotsBefore[J].Pos;
          FSlotsBefore[J].Pos := Pos;
        end;
    end;

  WhSlotByVelocity(FSlots, FZones);

  FGoldPicks := 0;
  FSilverPicks := 0;
  FBronzePicks := 0;
  for I := 0 to SkuCount - 1 do
    case FZones[I] of
      wzGold: FGoldPicks := FGoldPicks + FSlots[I].PicksPerDay;
      wzSilver: FSilverPicks := FSilverPicks + FSlots[I].PicksPerDay;
    else
      FBronzePicks := FBronzePicks + FSlots[I].PicksPerDay;
    end;
  ST('prepare.book.done');
end;

procedure TPickingDeskScene.SimulateOrders;
var
  Order, Line, I, Attempt: Integer;
  Codes: TCodes;
  Idx0, Idx1: TWhTour;
  TourA, TourB: TWhTour;
  P: Integer;
  Duplicate: Boolean;
begin
  FS0 := 0; FO0 := 0; FS1 := 0; FO1 := 0; FB1 := 0;
  SetLength(FTourS0, 0);
  SetLength(FTourO0, 0);
  SetLength(FBook, SampleOrders);

  for Order := 0 to SampleOrders - 1 do
    begin
      { Six distinct lines, two thirds drawn from the fast half of the
        catalogue: that is the shape that makes slotting worth doing. }
      SetLength(Codes, LinesPerOrder);
      for Line := 0 to LinesPerOrder - 1 do
        begin
          repeat
            if NextUniform < 0.62 then
                I := Trunc(NextUniform * (SkuCount div 3))
            else
                I := Trunc(NextUniform * SkuCount);
            if I > SkuCount - 1 then I := SkuCount - 1;
            Duplicate := False;
            for Attempt := 0 to Line - 1 do
              if Codes[Attempt] = FSlots[I].Code then Duplicate := True;
          until not Duplicate;
          Codes[Line] := FSlots[I].Code;
        end;
      FBook[Order] := Copy(Codes);

      SetLength(Idx0, LinesPerOrder);
      SetLength(Idx1, LinesPerOrder);
      for Line := 0 to LinesPerOrder - 1 do
        begin
          Idx0[Line] := IndexOfCode(FSlotsBefore, Codes[Line]);
          Idx1[Line] := IndexOfCode(FSlots, Codes[Line]);
        end;

      WhSShapedTour(FSlotsBefore, Idx0, TourA);
      FS0 := FS0 + WhTourLength(FSlotsBefore, TourA);
      WhOptimalTour(FSlotsBefore, Idx0, TourB, P);
      FO0 := FO0 + WhTourLength(FSlotsBefore, TourB);

      WhSShapedTour(FSlots, Idx1, TourA);
      FS1 := FS1 + WhTourLength(FSlots, TourA);
      WhOptimalTour(FSlots, Idx1, TourB, P);
      FO1 := FO1 + WhTourLength(FSlots, TourB);

      if Order = 0 then
        begin
          WhSShapedTour(FSlotsBefore, Idx0, FTourS0);
          WhOptimalTour(FSlotsBefore, Idx0, FTourO0, P);
          FPasses := P;
        end;
    end;

  FS0 := FS0 / SampleOrders;
  FO0 := FO0 / SampleOrders;
  FS1 := FS1 / SampleOrders;
  FO1 := FO1 / SampleOrders;

  RecomputeBatch;

  ST(Format('orders.s0=%.2f o0=%.2f s1=%.2f o1=%.2f b%d=%.2f',
    [FS0, FO0, FS1, FO1, FBatch, FB1]));
end;

procedure TPickingDeskScene.RecomputeBatch;
var
  B, K, Line, P: Integer;
  Union, TourB: TWhTour;
  L: Double;
  Batches: Integer;

  procedure AddLine(var T: TWhTour; const Idx: Integer);
  var
    Q: Integer;
    Seen: Boolean;
  begin
    Seen := False;
    for Q := 0 to High(T) do
      if T[Q] = Idx then Seen := True;
    if not Seen then
      begin
        SetLength(T, Length(T) + 1);
        T[High(T)] := Idx;
      end;
  end;

begin
  { Batch picking: one union tour is shared by the whole trip, so the walk is
    paid once per batch instead of once per order.  It is its own step because
    the batch size is the only lever a planner can change on a Monday. }
  FB1 := 0;
  Batches := 0;
  B := 0;
  while B + FBatch <= SampleOrders do
    begin
      SetLength(Union, 0);
      for K := 0 to FBatch - 1 do
        for Line := 0 to LinesPerOrder - 1 do
            AddLine(Union, IndexOfCode(FSlots, FBook[B + K][Line]));
      if Length(Union) > 0 then
        begin
          WhOptimalTour(FSlots, Union, TourB, P);
          L := WhBatchTravel(FSlots, TourB, FBatch);
          FB1 := FB1 + L;
          Inc(Batches);
        end;
      Inc(B, FBatch);
    end;
  if Batches > 0 then FB1 := FB1 / Batches;

  { WhEconomics takes daily metres, which is what the KPI row quotes; the per
    order figures above are scaled by orders per day. }
  FEcon := WhEconomics(OrdersPerDay, LinesPerOrder, FS0 * OrdersPerDay,
    FB1 * OrdersPerDay, LaborCostPerHour, PickersPerShift);
end;

procedure TPickingDeskScene.Resample(const ASeed: Int64);
begin
  FSeed := ASeed and $7FFFFFFF;
  GenerateBook;
  SimulateOrders;
  ST('resample.done');
end;

procedure TPickingDeskScene.SetBatch(const ACount: Integer);
begin
  if (ACount >= 2) and (ACount <= 6) then
      FBatch := ACount;
  RecomputeBatch;
  ST('batch.' + IntToStr(FBatch));
end;

procedure TPickingDeskScene.RunChecks;
var
  I: Integer;
  GoldMax, NonGoldMin, Identity, UnionTour: Double;
  T: TWhTour;
begin
  FChecks.Check('book-size', Length(FSlots) = SkuCount,
    Format('%d slots, %d aisles x %d bays', [SkuCount, AisleCount, BayCount]));
  FChecks.Check('tour-valid', WhTourValid(FTourO0, LinesPerOrder),
    'the drawn tour visits every line once');
  FChecks.Check('travel-symmetric',
    Abs(WhTravel(MakeWhPoint(0, 1), MakeWhPoint(3, 4))
      - WhTravel(MakeWhPoint(3, 4), MakeWhPoint(0, 1))) < 1E-12,
    'the metric does not depend on direction');
  FChecks.Check('travel-prefers-front-cross-aisle',
    WhTravel(MakeWhPoint(0, 0.5), MakeWhPoint(1, 0.5))
      <= WhTravel(MakeWhPoint(0, 5.5), MakeWhPoint(1, 5.5)),
    'a front bay costs less than a back bay over the same aisle change');
  FChecks.Check('travel-at-least-straight-line',
    WhTravel(MakeWhPoint(0, 0), MakeWhPoint(3, 5))
      >= 3 * WhAislePitchM + 5 * WhBayM - 1E-9,
    'rectilinear travel is never below the straight line');

  FChecks.Check('s-shape-vs-2opt', FS0 + 1E-9 >= FO0,
    Format('as-is S %.1f m vs 2-opt %.1f m', [FS0, FO0]));
  FChecks.Check('routing-gain', FO0 < FS0 * 0.97,
    Format('routing alone %.1f%% of the walk', [(FS0 - FO0) / FS0 * 100]));
  FChecks.Check('slotting-gain', FO1 < FO0 * 0.90,
    Format('slotted 2-opt %.1f m vs as-is 2-opt %.1f m', [FO1, FO0]));
  FChecks.Check('batch-gain', FB1 < FO1 * 0.75,
    Format('batch of %d: %.1f m per order vs %.1f m', [FBatch, FB1, FO1]));
  FChecks.Check('total-gain', FB1 < FS0 * 0.55,
    Format('%.1f m to %.1f m, %.1f%%', [FS0, FB1, (FS0 - FB1) / FS0 * 100]));
  FChecks.Check('leverage-monotone', (FB1 < FO1) and (FO1 < FO0) and (FO0 <= FS0),
    'each lever only ever removes walking');

  SetLength(T, 2);
  T[0] := 0; T[1] := 5;
  UnionTour := WhTourLength(FSlots, T);
  FChecks.CheckClose('batch-shares-one-tour', WhBatchTravel(FSlots, T, 2),
    UnionTour / 2, 1E-9);

  GoldMax := 0;
  NonGoldMin := 1.0E30;
  for I := 0 to SkuCount - 1 do
    if FZones[I] = wzGold then
        GoldMax := Max(GoldMax, WhDepotTravel(FSlots[I].Pos))
    else
        NonGoldMin := Min(NonGoldMin, WhDepotTravel(FSlots[I].Pos));
  FChecks.Check('gold-zone-closest', GoldMax <= NonGoldMin,
    Format('gold max %.1f m, rest min %.1f m', [GoldMax, NonGoldMin]));
  FChecks.Check('fastest-sku-front', FSlots[0].Pos.Bay <= 1.5,
    'the fastest mover sits in the front section');
  FChecks.Check('pick-share-pareto',
    FGoldPicks / (FGoldPicks + FSilverPicks + FBronzePicks) > 0.45,
    Format('gold %.1f%% of picks on %.0f%% of SKUs',
      [FGoldPicks / (FGoldPicks + FSilverPicks + FBronzePicks) * 100,
       100.0 / 3]));

  Identity := FEcon.SavingMin / 60.0 * LaborCostPerHour * 250.0;
  FChecks.CheckClose('money-identity', FEcon.SavingMoney, Identity, 1E-6);
  FChecks.Check('saving-is-labour', FEcon.SavingMin > 60,
    Format('%.0f min/day, %.2f FTE', [FEcon.SavingMin, FEcon.SavingFTE]));
  FChecks.Check('travel-share-plausible',
    (FEcon.TravelShare > 0.25) and (FEcon.TravelShare < 0.75),
    Format('%.0f%% of pick labour is walking', [FEcon.TravelShare * 100]));
  FChecks.Check('verdict', FEcon.Verdict = ivPass,
    Format('saving %.1f%%', [FEcon.SavingPct * 100]));
  FChecks.Check('zones-partition-book',
    (ZoneCount(0) + ZoneCount(1) + ZoneCount(2) = SkuCount)
      and (FGoldPicks + FSilverPicks + FBronzePicks > 0),
    Format('gold %d silver %d bronze %d of %d', [ZoneCount(0), ZoneCount(1),
      ZoneCount(2), SkuCount]));
  FChecks.Check('batch-bounded', (FBatch >= 2) and (FBatch <= 6) and (FB1 < FO1),
    Format('batch %d shares one tour, %.1f m < %.1f m', [FBatch, FB1, FO1]));
  FChecks.Check('trace-file', FTraceFile <> '', 'stage trace enabled');
end;

procedure TPickingDeskScene.DrawMap(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  PlotL, PlotR, PlotT, PlotB, LegendL, LegendW, DepotX: Integer;
  CellH, AvailW: Double;
  PitchX, I, J, K, RowH, LegY: Integer;
  AisleX, BayY: TArray<Integer>;
  A, B: TWhPoint;
  ViaFront: Boolean;
  Col, BandTint: TRColor;
  WalkS, WalkO: Double;
  Keys: array[0..4] of string;
  KeyCols: array[0..4] of TRColor;

  { The tour is drawn twice, one pixel apart: a one pixel blue line on a dark
    panel at 96 dpi reads as an artefact, not as a route. }
  procedure Walk(const X1, Y1, X2, Y2: Integer);
  begin
    Canvas.LineF(X1, Y1, X2, Y2, VDemoBlue, False);
    if Y1 = Y2 then
        Canvas.LineF(X1, Y1 + 1, X2, Y2 + 1, VDemoBlue, False)
    else
        Canvas.LineF(X1 + 1, Y1, X2 + 1, Y2, VDemoBlue, False);
  end;

begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  Canvas.DrawText('圆点 = 一条拣货行 · 蓝线 = 2-opt 路径 · 通道之间走前或后横向通道',
    X + 12, Y + 8, 11, VDemoMuted);
  BandTint := RColor(34, 45, 62);

  LegendW := 0;
  if W >= 640 then LegendW := 186;
  LegendL := X + W - LegendW;

  PlotL := X + 72;
  PlotR := X + W - 22 - LegendW;
  if PlotR - PlotL < 90 then PlotR := PlotL + 90;
  PlotT := Y + 42;
  PlotB := Y + H - 56;
  if PlotB - PlotT < 70 then PlotB := PlotT + 70;

  { Cell geometry follows the rack, not the card: an aisle pitch is roughly twice
    a bay pitch, so the plan keeps that proportion and the free space goes to the
    legend instead of stretching the racks into a grid of empty squares. }
  CellH := (PlotB - PlotT) / (BayCount + 0.4);
  AvailW := PlotR - PlotL;
  PitchX := Round(CellH * 1.9);
  if (AisleCount > 1) and (AvailW / (AisleCount - 1) > PitchX) then
      PitchX := Trunc(AvailW) div (AisleCount - 1);
  if PitchX < 24 then PitchX := 24;

  SetLength(AisleX, AisleCount);
  SetLength(BayY, BayCount);
  I := PlotL + (Round(AvailW) - PitchX * (AisleCount - 1)) div 2;
  for K := 0 to AisleCount - 1 do
      AisleX[K] := I + K * PitchX;
  for J := 0 to BayCount - 1 do
      BayY[J] := PlotT + Round(CellH * (J + 0.7));
  RowH := Round(CellH);
  PlotL := AisleX[0];
  PlotR := AisleX[AisleCount - 1];

  { Travel bands, not stock bands: the zone split is a distance decision.  Two
    bays per band, so the shading matches the three labels exactly. }
  if BayCount >= 6 then
    for J := 0 to 2 do
        Canvas.FillRect(PlotL - 10, BayY[J * 2] - RowH div 2, PlotR + 10,
          BayY[J * 2 + 1] + RowH div 2 - 1, BandTint);

  { One label per band, centred on its two bays: three labels stacked on a single
    row would read as one smear. }
  if BayCount >= 6 then
    begin
      Canvas.DrawText('黄金区', X + 4, (BayY[0] + BayY[1]) div 2 - 6, 9,
        VDemoAmber);
      Canvas.DrawText('白银区', X + 4, (BayY[2] + BayY[3]) div 2 - 6, 9,
        VDemoMuted);
      Canvas.DrawText('青铜区', X + 4, (BayY[4] + BayY[5]) div 2 - 6, 9,
        VDemoMuted);
    end;

  { Racks are drawn dimmer than the tour: the racks are the backdrop, the walk is
    the argument, and a blue line on a blue-grey rack line is invisible. }
  for K := 0 to AisleCount - 1 do
    begin
      Canvas.LineF(AisleX[K], PlotT, AisleX[K], PlotB, VDemoGrid, False);
      Canvas.LineF(AisleX[K] + 1, PlotT, AisleX[K] + 1, PlotB, VDemoGrid, False);
      Canvas.DrawText(Format('通道 %d', [K + 1]), AisleX[K] - 16, PlotB + 3, 8,
        VDemoMuted);
      for J := 0 to BayCount - 1 do
        begin
          { A shelf, not a tick: 24 slots on a bare grid read as scattered pixels. }
          Canvas.FillRect(AisleX[K] - 16, BayY[J] - 3, AisleX[K] + 16, BayY[J] + 3,
            VDemoGrid);
        end;
    end;
  Canvas.LineF(PlotL - 10, PlotT, PlotR + 10, PlotT, VDemoAxis, False);
  Canvas.LineF(PlotL - 10, PlotB, PlotR + 10, PlotB, VDemoAxis, False);

  for I := 0 to SkuCount - 1 do
    begin
      case FZones[I] of
        wzGold: Col := VDemoAmber;
        wzSilver: Col := VDemoBlue;
      else
        Col := VDemoMuted;
      end;
      A := FSlots[I].Pos;
      Canvas.FillRect(AisleX[Round(A.Aisle)] - 5, BayY[Round(A.Bay)] - 5,
        AisleX[Round(A.Aisle)] + 5, BayY[Round(A.Bay)] + 5, Col);
    end;

  { The dock sits on the front rail, left of the first aisle: it is where every
    tour starts, so it belongs on the picture. }
  DepotX := PlotL - 26;
  Canvas.FillRect(DepotX - 8, PlotT - 7, DepotX + 8, PlotT + 7, VDemoGreen);
  Canvas.DrawText('出库', X + 4, PlotT - 16, 8, VDemoGreen);

  for K := 0 to High(FTourO0) do
    begin
      B := FSlotsBefore[FTourO0[K]].Pos;
      if K = 0 then
        begin
          Walk(DepotX + 8, PlotT, AisleX[Round(B.Aisle)], PlotT);
          A := MakeWhPoint(0, 0);
        end
      else
          A := FSlotsBefore[FTourO0[K - 1]].Pos;
      if K > 0 then
        begin
          if Abs(A.Aisle - B.Aisle) < 0.01 then
              Walk(AisleX[Round(A.Aisle)], BayY[Round(A.Bay)],
                AisleX[Round(B.Aisle)], BayY[Round(B.Bay)])
          else
            begin
              ViaFront := (A.Bay + B.Bay) <= (2 * (BayCount - 1) - A.Bay - B.Bay);
              if ViaFront then
                begin
                  Walk(AisleX[Round(A.Aisle)], BayY[Round(A.Bay)],
                    AisleX[Round(A.Aisle)], PlotT);
                  Walk(AisleX[Round(A.Aisle)], PlotT,
                    AisleX[Round(B.Aisle)], PlotT);
                  Walk(AisleX[Round(B.Aisle)], PlotT,
                    AisleX[Round(B.Aisle)], BayY[Round(B.Bay)]);
                end
              else
                begin
                  Walk(AisleX[Round(A.Aisle)], BayY[Round(A.Bay)],
                    AisleX[Round(A.Aisle)], PlotB);
                  Walk(AisleX[Round(A.Aisle)], PlotB,
                    AisleX[Round(B.Aisle)], PlotB);
                  Walk(AisleX[Round(B.Aisle)], PlotB,
                    AisleX[Round(B.Aisle)], BayY[Round(B.Bay)]);
                end;
            end;
        end;
      Canvas.FillCircle(MakeVec2(AisleX[Round(B.Aisle)], BayY[Round(B.Bay)]), 3.4,
        VDemoBlue);
    end;

  WalkO := WhTourLength(FSlotsBefore, FTourO0);
  WalkS := WhTourLength(FSlotsBefore, FTourS0);
  Canvas.DrawText(Format('第 1 单 %d 行：2-opt %s 米，S 形 %s 米', [LinesPerOrder,
    DemoNum(WalkO, 1), DemoNum(WalkS, 1)]), X + 12, Y + H - 36, 10, VDemoText);
  Canvas.DrawText('差别全在跨通道的顺序，通道本身没变；走前还是走后，比距离就近',
    X + 12, Y + H - 18, 10, VDemoMuted);

  if LegendW = 0 then
      Exit;

  { The legend earns the right column: colour keys plus the two readings a
    reviewer asks for first, the single order and the whole day. }
  Keys[0] := '黄金区 · 前段';
  Keys[1] := '白银区 · 中段';
  Keys[2] := '青铜区 · 后段';
  Keys[3] := '拣货行 / 路径';
  Keys[4] := '出库口';
  KeyCols[0] := VDemoAmber;
  KeyCols[1] := VDemoBlue;
  KeyCols[2] := VDemoMuted;
  KeyCols[3] := VDemoBlue;
  KeyCols[4] := VDemoGreen;

  Canvas.LineF(LegendL, Y + 40, LegendL, Y + H - 56, VDemoGrid, False);
  LegY := Y + 46;
  Canvas.DrawText('图例', LegendL + 14, LegY, 10, VDemoText);
  Inc(LegY, 22);
  for I := 0 to 4 do
    begin
      Canvas.FillRect(LegendL + 14, LegY + 4, LegendL + 24, LegY + 12,
        KeyCols[I]);
      Canvas.DrawText(Keys[I], LegendL + 30, LegY, 9, VDemoMuted);
      Inc(LegY, 20);
    end;

  Inc(LegY, 10);
  Canvas.DrawText('本单', LegendL + 14, LegY, 9, VDemoMuted);
  Inc(LegY, 18);
  Canvas.DrawText(Format('%d 行 · 4 条通道', [LinesPerOrder]), LegendL + 14,
    LegY, 9, VDemoText);
  Inc(LegY, 18);
  Canvas.DrawText(Format('S 形 %s 米', [DemoNum(WalkS, 1)]), LegendL + 14,
    LegY, 9, VDemoText);
  Inc(LegY, 18);
  Canvas.DrawText(Format('2-opt %s 米', [DemoNum(WalkO, 1)]), LegendL + 14,
    LegY, 9, VDemoText);
  Inc(LegY, 18);
  Canvas.DrawText(Format('省 %s%%', [DemoNum((WalkS - WalkO) / WalkS * 100, 1)]),
    LegendL + 14, LegY, 9, VDemoBlue);

  Inc(LegY, 26);
  Canvas.DrawText('全天', LegendL + 14, LegY, 9, VDemoMuted);
  Inc(LegY, 18);
  Canvas.DrawText(Format('单均 %s 米', [DemoNum(FB1, 1)]), LegendL + 14, LegY, 9,
    VDemoText);
  Inc(LegY, 18);
  Canvas.DrawText(Format('对现状省 %s%%',
    [DemoNum((FS0 - FB1) / FS0 * 100, 0)]), LegendL + 14, LegY, 9, VDemoGreen);
end;

procedure TPickingDeskScene.DrawSteps(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  I, LabelW, BarL, BarR, RowH, BarH, BarW, Top: Integer;
  MaxV, V: Double;
  Titles: array[0..4] of string;
  Cols: array[0..4] of TRColor;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);

  Titles[0] := '现状 S 形';
  Titles[1] := '现状 2-opt';
  Titles[2] := '分区后 S 形';
  Titles[3] := '分区后 2-opt';
  Titles[4] := Format('合并 %d 单', [FBatch]);
  Cols[0] := VDemoMuted;
  Cols[1] := VDemoRed;
  Cols[2] := VDemoMuted;
  Cols[3] := VDemoAmber;
  Cols[4] := VDemoGreen;

  LabelW := 92;
  BarL := X + LabelW;
  BarR := X + W - 78;
  if BarR - BarL < 40 then BarR := BarL + 40;
  Top := Y + 10;
  RowH := (H - 72) div 5;
  if RowH < 22 then RowH := 22;
  BarH := RowH - 10;
  if BarH > 18 then BarH := 18;

  MaxV := 0;
  for I := 0 to 4 do
      MaxV := Max(MaxV, StepMetres(I));
  if MaxV < 1 then MaxV := 1;

  Canvas.LineF(BarL - 6, Top - 2, BarL - 6, Top + 5 * RowH - 4, VDemoAxis,
    False);

  for I := 0 to 4 do
    begin
      V := StepMetres(I);
      Canvas.DrawText(Titles[I], X + 8, Top + I * RowH + (RowH - 12) div 2, 9,
        VDemoMuted);
      BarW := Round((BarR - BarL) * V / MaxV);
      Canvas.FillRect(BarL, Top + I * RowH + (RowH - BarH) div 2, BarL + BarW,
        Top + I * RowH + (RowH - BarH) div 2 + BarH, Cols[I]);
      Canvas.DrawText(Format('%s 米', [DemoNum(V, 1)]), BarL + BarW + 5,
        Top + I * RowH + (RowH - 10) div 2, 9, VDemoText);
    end;

  { Each lever is quoted against the step before it, not against the baseline:
    adding three baseline-relative percentages would double count the walk the
    first lever already removed. }
  Canvas.DrawText(Format('路径 %s%% · 分区 %s%% · 合并 %s%%',
    [DemoNum((FS0 - FO0) / FS0 * 100, 1), DemoNum((FO0 - FO1) / FO0 * 100, 1),
     DemoNum((FO1 - FB1) / FO1 * 100, 1)]),
    X + 8, Y + H - 52, 9, VDemoText);
  Canvas.DrawText(Format('对现状合计 %s%% · %d 单样本 · 2-opt 扫 %d 轮',
    [DemoNum((FS0 - FB1) / FS0 * 100, 1), SampleOrders, FPasses]),
    X + 8, Y + H - 34, 9, VDemoText);
  Canvas.DrawText('三条杠杆不同源，相加就是重复计算', X + 8, Y + H - 16, 9,
    VDemoMuted);
end;

procedure TPickingDeskScene.DrawZones(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  I, LabelW, BarL, BarR, BarMax, RowH, BarW, Top, Split, TextTop, RowStep: Integer;
  RowY: Integer;
  Counts: array[0..2] of Integer;
  Picks: array[0..2] of Double;
  Cols: array[0..2] of TRColor;
  MaxV, Total: Double;
  Lines: TArray<string>;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);

  Counts[0] := 0; Counts[1] := 0; Counts[2] := 0;
  Picks[0] := FGoldPicks; Picks[1] := FSilverPicks; Picks[2] := FBronzePicks;
  for I := 0 to SkuCount - 1 do
    case FZones[I] of
      wzGold: Inc(Counts[0]);
      wzSilver: Inc(Counts[1]);
    else
      Inc(Counts[2]);
    end;
  Cols[0] := VDemoAmber; Cols[1] := VDemoBlue; Cols[2] := VDemoMuted;
  Total := FGoldPicks + FSilverPicks + FBronzePicks;
  if Total < 1 then Total := 1;

  { Upper part: how few slots carry how much picking, one line per zone so the
    rows survive a short card.  Lower part: what that does to the wage bill. }
  Top := Y + 4;
  RowH := ((H * 42 div 100) - 6) div 3;
  if RowH < 22 then RowH := 22;
  Split := Top + 3 * RowH + 2;

  LabelW := 52;
  BarL := X + LabelW;
  BarR := X + W - 16;
  if BarR - BarL < 60 then BarR := BarL + 60;
  { The percentage sits after the bar, so the longest bar must stop short of the
    right edge or its own label would be clipped. }
  BarMax := BarR - BarL - 44;
  if BarMax < 30 then BarMax := 30;
  MaxV := Max(Max(Counts[0], Counts[1]), Counts[2]);
  if MaxV < 1 then MaxV := 1;

  for I := 0 to 2 do
    begin
      RowY := Top + I * RowH + (RowH - 14) div 2;
      Canvas.DrawText(ZoneName(I), X + 6, RowY + 1, 9, VDemoMuted);
      BarW := Round(BarMax * Counts[I] / MaxV);
      Canvas.FillRect(BarL, RowY, BarL + BarW, RowY + 13, Cols[I]);
      Canvas.DrawText(Format('%s%%', [DemoNum(Picks[I] / Total * 100, 0)]),
        BarL + BarW + 6, RowY + 1, 9, VDemoText);
    end;

  Canvas.LineF(X + 8, Split, X + W - 12, Split, VDemoGrid, False);

  Lines := [
    Format('黄金区 %d 个库位（%s%% 的 SKU）承担 %s%% 的拣货行', [Counts[0],
      DemoNum(Counts[0] / SkuCount * 100, 0), DemoNum(FGoldPicks / Total * 100, 0)]),
    Format('白银 %d 个、青铜 %d 个，各占 %s%% 与 %s%% 的拣货行', [Counts[1],
      Counts[2], DemoNum(FSilverPicks / Total * 100, 0),
      DemoNum(FBronzePicks / Total * 100, 0)]),
    Format('日行走 %s 小时降到 %s 小时（%s 米/天）', [DemoNum(BeforeHours, 1),
      DemoNum(TravelHours, 1), DemoNum(FEcon.TravelM, 0)]),
    Format('每天省 %s 分钟 = %s FTE，年省 %s 元', [DemoNum(FEcon.SavingMin, 0),
      DemoNum(FEcon.SavingFTE, 2), DemoNum(FEcon.SavingMoney, 0)]),
    Format('重排一次约 3 工时（%s 元），回本 %s 天', [DemoNum(3 * LaborCostPerHour, 0),
      DemoNum(PaybackDays, 1)]),
    Format('行走占拣货工时 %s%%，其余是拣取与核对；按 250 个工作日折算',
      [DemoNum(FEcon.TravelShare * 100, 0)])];

  { Whatever height the card ended up with: lines that do not fit are dropped,
    never squeezed into each other. }
  TextTop := Split + 8;
  { A 9 pt line needs 14 px of box.  Reserving only 11 px let the last line be
    accepted by the guard and then painted half outside the card, so 14 px plus a
    4 px skirt is required before a line is drawn at all.  When the card is tall
    the step grows up to 24 px so the block fills the space instead of hugging the
    top, and it shrinks first when the card is short. }
  if Length(Lines) > 1 then
      RowStep := (H - 4 - 14 - TextTop) div (Length(Lines) - 1)
  else
      RowStep := 19;
  if RowStep > 24 then RowStep := 24;
  if RowStep < 13 then RowStep := 13;
  for I := 0 to High(Lines) do
      if TextTop + I * RowStep + 14 <= H - 4 then
          Canvas.DrawText(Lines[I], X + 10, TextTop + I * RowStep, 9,
            IfThen(I >= 4, VDemoMuted, VDemoText));
end;
function TPickingDeskScene.BatchCount: Integer;
begin
  Result := FBatch;
end;

function TPickingDeskScene.StepCount: Integer;
begin
  Result := 5;
end;

function TPickingDeskScene.StepTitle(const AIndex: Integer): string;
begin
  case AIndex of
    0: Result := '现状 S 形';
    1: Result := '现状 2-opt';
    2: Result := '分区后 S 形';
    3: Result := '分区后 2-opt';
  else
    Result := Format('合并 %d 单', [FBatch]);
  end;
end;

function TPickingDeskScene.StepMetres(const AIndex: Integer): Double;
begin
  case AIndex of
    0: Result := FS0;
    1: Result := FO0;
    2: Result := FS1;
    3: Result := FO1;
  else
    Result := FB1;
  end;
end;

function TPickingDeskScene.StepShare(const AIndex: Integer): Double;
begin
  if FS0 < 1E-9 then
      Result := 0
  else
      Result := (FS0 - StepMetres(AIndex)) / FS0 * 100;
end;

function TPickingDeskScene.TravelShare: Double;
begin
  Result := FEcon.TravelShare;
end;

function TPickingDeskScene.SavingMin: Double;
begin
  Result := FEcon.SavingMin;
end;

function TPickingDeskScene.SavingMoney: Double;
begin
  Result := FEcon.SavingMoney;
end;

function TPickingDeskScene.SavingFTE: Double;
begin
  Result := FEcon.SavingFTE;
end;

function TPickingDeskScene.SavingPct: Double;
begin
  Result := FEcon.SavingPct;
end;

function TPickingDeskScene.TravelHours: Double;
begin
  Result := FEcon.TravelM / WhWalkSpeed / 3600;
end;

function TPickingDeskScene.BeforeHours: Double;
begin
  Result := (FEcon.TravelM + FEcon.SavingM) / WhWalkSpeed / 3600;
end;

function TPickingDeskScene.PassCount: Integer;
begin
  Result := FPasses;
end;

function TPickingDeskScene.ZoneCount(const AIndex: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to SkuCount - 1 do
    case AIndex of
      0: if FZones[I] = wzGold then Inc(Result);
      1: if FZones[I] = wzSilver then Inc(Result);
    else
      if (FZones[I] <> wzGold) and (FZones[I] <> wzSilver) then Inc(Result);
    end;
end;

function TPickingDeskScene.ZonePicks(const AIndex: Integer): Double;
begin
  case AIndex of
    0: Result := FGoldPicks;
    1: Result := FSilverPicks;
  else
    Result := FBronzePicks;
  end;
end;

function TPickingDeskScene.ZoneName(const AIndex: Integer): string;
begin
  case AIndex of
    0: Result := '黄金区';
    1: Result := '白银区';
  else
    Result := '青铜区';
  end;
end;

function TPickingDeskScene.GoldSkuShare: Double;
begin
  Result := ZoneCount(0) / SkuCount * 100;
end;

function TPickingDeskScene.PaybackDays: Double;
begin
  if FEcon.SavingMin < 0.01 then
      Result := 0
  else
      Result := 3 * 60 / FEcon.SavingMin;
end;

function TPickingDeskScene.WalkSpeed: Double;
begin
  Result := WhWalkSpeed;
end;

function TPickingDeskScene.SkuTotal: Integer;
begin
  Result := SkuCount;
end;

function TPickingDeskScene.Report: string;
begin
  ST('report.begin');
  Result := FChecks.Report;
  ST('report.done');
end;

procedure TPickingDeskScene.Prepare;
begin
  ST('prepare.begin');
  GenerateBook;
  SimulateOrders;
  RunChecks;
  ST('prepare.checks.done');
end;

end.
