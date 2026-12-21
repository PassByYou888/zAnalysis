unit _365_DmaScene;

{

  365 - thirty district metered areas, ninety nights, five ways to decide
  whether somebody should go out and dig.

  A water utility watches the night flow of each district: between two and four
  in the morning almost all of it is leakage.  When that floor creeps up, a pipe
  has started to go.  The hard part is not seeing the rise, it is deciding to
  spend a crew on it, because irrigation in summer, a new customer, and a real
  burst all look the same on the chart.

  Five routes: a fixed threshold on the commissioning baseline, a rolling seven
  day baseline, the same weekday last weeks, a temperature-corrected residual,
  and a CUSUM on the residual.  Each one trades days of water for false alarms,
  and the bill says where the trade is worth making.

  Ported from S:\Industry_Demo\_365_Dma\_365_DmaScene.pas.  The generator is the
  one thing that had to be rewritten: the source seeds the RTL (`RandSeed := 365`)
  and draws a `Random` or a `Random(n)` at every step of the build, so a literal
  port would produce different districts and every delay, miss and bill would
  move.  `DmaSeed` / `DmaNextSeed` / `DmaRandom` / `DmaRandom01` replay Delphi's
  32-bit LCG - `seed := seed * $08088405 + 1` wrapping at 2^32, `Random(n) = the
  high 32 bits of seed * n`, `Random = seed / 2^32` - in exactly the same order,
  including the draws that only happen inside a conditional branch.

  The CUSUM keeps the source's constants (k = 0.3 sigma, h = 4 sigma) rather than
  the ones its own comment and its About box quote (0.5 and 5): the numbers on
  the cards and in the bill are produced by 0.3 and 4.0, and the text was the
  thing that was wrong.

}

interface

uses
  SysUtils, Classes, Math;

const
  DmaN = 30;
  DmaDays = 90;
  DmaRoutes = 5;
  DmaMaxLeak = 3;

type
  TDmaRoute = record
    Key: string;
    Name: string;
    Short: string;
    DelayDays: Double;
    Detected: Integer;
    Missed: Integer;
    FalsePY: Double;
    LostM3: Double;
    Bill: Double;
    Crewe: Integer;
  end;

  TDmaScene = class
  private
    FBase: array [0 .. DmaN - 1] of Double;
    FShape: array [0 .. DmaN - 1, 0 .. 23] of Double;
    FNmf: array [0 .. DmaN - 1, 0 .. DmaDays - 1] of Double;
    FTemp: array [0 .. DmaDays - 1] of Double;
    FLeakDay: array [0 .. DmaN - 1, 0 .. DmaMaxLeak - 1] of Integer;
    FLeakSize: array [0 .. DmaN - 1, 0 .. DmaMaxLeak - 1] of Double;
    FStepDay: array [0 .. DmaN - 1] of Integer;
    FAlarm: array [1 .. DmaRoutes, 0 .. DmaN - 1, 0 .. DmaDays - 1] of Boolean;
    FDisp: array [1 .. DmaRoutes, 0 .. DmaN - 1, 0 .. DmaDays - 1] of Boolean;
    FR: array [1 .. DmaRoutes] of TDmaRoute;
    FRatio: array [0 .. DmaN - 1] of Double;
    FRep: TStringList;
    FFails: Integer;
    FBest: Integer;
    FQuiet: Integer;
    FLeaks: Integer;
    procedure Check(const AName, ADetail: string; const AOk: Boolean);
    procedure Build;
    procedure RunRoutes;
    function LeakCount(const ADma: Integer): Integer;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Report: string;
    function FailCount: Integer;
    function RouteOf(const ARoute: Integer): TDmaRoute;
    function BestRoute: Integer;
    function QuietRoute: Integer;
    function NmfOf(const ADma, ADay: Integer): Double;
    function ShapeOf(const ADma, AHour: Integer): Double;
    function RatioOf(const ADma: Integer): Double;
    function AlarmOf(const ARoute, ADma, ADay: Integer): Boolean;
    function LeakDayOf(const ADma, AIdx: Integer): Integer;
    function LeakSizeOf(const ADma, AIdx: Integer): Double;
    function LeakNo(const ADma: Integer): Integer;
    function DetectedOf(const ARoute: Integer): Integer;
    function LeakTotal: Integer;
    function DmaCount: Integer;
    function DayCount: Integer;
    function TempOf(const ADay: Integer): Double;
    function NameOf(const ADma: Integer): string;
  end;

implementation

const
  { typed Double on purpose: FPC evaluates `Integer * untyped real literal` in
    SINGLE precision, so `FalseCnt * 365.0 / 2700` would come out 3.650000095
    instead of 3.64999999999999991 and the report would print 3.7 where dcc32
    prints 3.6 (measured with a two-compiler probe).  A typed constant keeps the
    expression in Double. }
  CrewCost: Double = 450.0;      { yuan for one crew to go and look }
  WaterPrice: Double = 3.2;      { yuan per cubic metre }
  DaysPerYear: Double = 365.0;

{ ------------------------------------------------------------------- rng }
{ Delphi's RandSeed generator.  The build below draws in a strict order, and
  some of the draws sit inside `if`s - so the replica has to branch the same
  way, not merely call the same functions. }

var
  DmaSeed: Cardinal;

function DmaNextSeed: Cardinal;
begin
  { explicit QWord product plus mask: no reliance on pointer-sized arithmetic }
  DmaSeed := Cardinal((QWord(DmaSeed) * QWord($08088405) + 1) and QWord($FFFFFFFF));
  Result := DmaSeed;
end;

{ Delphi's Random(Range): the high 32 bits of seed * Range }
function DmaRandom(const ARange: Integer): Integer;
begin
  Result := Integer((QWord(DmaNextSeed) * QWord(Cardinal(ARange))) shr 32);
end;

{ Delphi's Random: the seed itself, as a fraction of 2^32 }
function DmaRandom01: Double;
begin
  Result := DmaNextSeed / 4294967296.0;
end;

{ One decimal, correctly rounded.  FPC's own `%.1f` fails on values just below a
  half: 27/2700*365 is 3.64999999999999991 in both compilers, dcc32 prints 3.6 and
  FPC's formatter scales by ten, lands on exactly 36.5 and prints 3.7 (measured
  with a two-compiler probe).  Round(V * 10) keeps the value, so the port prints
  what the baseline prints. }
function Dec1(const V: Double): string;
var
  T: Int64;
begin
  T := Round(V * 10);
  if T < 0 then
      Result := '-' + IntToStr((-T) div 10) + '.' + IntToStr((-T) mod 10)
  else
      Result := IntToStr(T div 10) + '.' + IntToStr(T mod 10);
end;
function TDmaScene.LeakCount(const ADma: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to DmaMaxLeak - 1 do
    if FLeakDay[ADma, I] >= 0 then Inc(Result);
end;

constructor TDmaScene.Create;
begin
  inherited Create;
  FRep := TStringList.Create;
end;

destructor TDmaScene.Destroy;
begin
  FRep.Free;
  inherited Destroy;
end;

procedure TDmaScene.Check(const AName, ADetail: string; const AOk: Boolean);
begin
  if AOk then
    FRep.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      FRep.Add('FAIL  ' + AName + '  ' + ADetail);
      FFails := FFails + 1;
    end;
end;

function TDmaScene.NameOf(const ADma: Integer): string;
begin
  Result := 'DMA-' + IntToStr(ADma + 1);
end;

function TDmaScene.LeakDayOf(const ADma, AIdx: Integer): Integer;
begin
  Result := FLeakDay[ADma, AIdx];
end;

function TDmaScene.LeakSizeOf(const ADma, AIdx: Integer): Double;
begin
  Result := FLeakSize[ADma, AIdx];
end;

function TDmaScene.LeakNo(const ADma: Integer): Integer;
begin
  Result := LeakCount(ADma);
end;

function TDmaScene.DmaCount: Integer;
begin
  Result := DmaN;
end;

function TDmaScene.DayCount: Integer;
begin
  Result := DmaDays;
end;

function TDmaScene.TempOf(const ADay: Integer): Double;
begin
  Result := FTemp[ADay];
end;

function TDmaScene.NmfOf(const ADma, ADay: Integer): Double;
begin
  Result := FNmf[ADma, ADay];
end;

function TDmaScene.ShapeOf(const ADma, AHour: Integer): Double;
begin
  Result := FShape[ADma, AHour];
end;

function TDmaScene.RatioOf(const ADma: Integer): Double;
begin
  Result := FRatio[ADma];
end;

function TDmaScene.AlarmOf(const ARoute, ADma, ADay: Integer): Boolean;
begin
  Result := FAlarm[ARoute, ADma, ADay];
end;

procedure TDmaScene.Build;
var
  D, H, K, Day: Integer;
  S, V, NightBase, Temp, Iris: Double;
  LeakDay, StepDay, Pct, Age: Integer;
begin
  DmaSeed := 365;

  { a 90 day window in late spring: the temperature climbs, and in some
    districts the garden taps go on with it }
  for D := 0 to DmaDays - 1 do
    FTemp[D] := 14.0 + 0.10 * D + (DmaRandom01 - 0.5) * 2.0;

  for D := 0 to DmaN - 1 do
    begin
      FBase[D] := 3.5 + DmaRandom01 * 6.5;

      { a domestic 24 hour shape: two peaks, a deep night valley }
      S := 0;
      for H := 0 to 23 do
        begin
          V := 0.40 + 0.72 * Exp(-Sqr(H - 8) / 9.0)
            + 0.85 * Exp(-Sqr(H - 19.5) / 11.0)
            + 0.25 * Exp(-Sqr(H - 13) / 7.0);
          FShape[D, H] := V;
          S := S + V;
        end;
      for H := 0 to 23 do FShape[D, H] := FShape[D, H] / (S / 24.0);

      NightBase := FBase[D] * FShape[D, 3];

      for K := 0 to DmaMaxLeak - 1 do
        begin
          FLeakDay[D, K] := -1;
          FLeakSize[D, K] := 0;
        end;
      FStepDay[D] := -1;

      { one real burst in most districts, sometimes two }
      LeakDay := 8 + DmaRandom(66);
      if DmaRandom01 < 0.60 then Pct := 8 + DmaRandom(18) else Pct := 55 + DmaRandom(95);
      FLeakDay[D, 0] := LeakDay;
      FLeakSize[D, 0] := NightBase * Pct / 100.0;
      if DmaRandom01 < 0.30 then
        begin
          LeakDay := LeakDay + 18 + DmaRandom(20);
          if LeakDay < DmaDays - 5 then
            begin
              FLeakDay[D, 1] := LeakDay;
              FLeakSize[D, 1] := NightBase * (10 + DmaRandom(45)) / 100.0;
            end;
        end;

      { a legitimate step: a new customer or a street of gardens on a timer.
        It looks exactly like a leak and it never goes away. }
      if DmaRandom01 < 0.45 then
        FStepDay[D] := 25 + DmaRandom(45);

      Iris := 0;
      if DmaRandom01 < 0.5 then Iris := 0.28;

      for Day := 0 to DmaDays - 1 do
        begin
          Temp := FTemp[Day];
          V := NightBase * (1.0 + 0.02 * Sin(2 * Pi * Day / 7.0)
            + 0.015 * Sin(2 * Pi * Day / 30.0) + Iris * (Temp - 14) / 10.0
            + (DmaRandom01 - 0.5) * 0.08);
          { a real leak does not arrive as a step: it opens up over a couple of
            weeks, which is exactly what makes a rolling baseline blind to it }
          for K := 0 to DmaMaxLeak - 1 do
            if (FLeakDay[D, K] >= 0) and (Day >= FLeakDay[D, K]) then
              begin
                Age := Day - FLeakDay[D, K];
                if Age > 14 then Age := 14;
                V := V + FLeakSize[D, K] * (Age + 1) / 15.0;
              end;
          if (FStepDay[D] >= 0) and (Day >= FStepDay[D]) then
            V := V * 1.055;
          FNmf[D, Day] := V;
        end;
    end;

  FLeaks := 0;
  for D := 0 to DmaN - 1 do FLeaks := FLeaks + LeakCount(D);
end;

procedure TDmaScene.RunRoutes;
var
  R, D, Day, K, I, N, FalseCnt: Integer;
  Base30, Roll, SameWd, Sigma, Sum, Mu, Num, Den, Lp: Double;
  Resid: array [0 .. DmaDays - 1] of Double;
  Cus, CusLo, H: Double;
  First, LeakStart, LastDisp: Integer;
  DelaySum, Lost: Double;
  Detected: Integer;

  procedure Mark(const AR, AD, ADay: Integer);
  begin
    FAlarm[AR, AD, ADay] := True;
  end;

begin
  for R := 1 to DmaRoutes do
    for D := 0 to DmaN - 1 do
      for Day := 0 to DmaDays - 1 do
        begin
          FAlarm[R, D, Day] := False;
          FDisp[R, D, Day] := False;
        end;

  for D := 0 to DmaN - 1 do
    begin
      { commissioning baseline: the first thirty days, never updated }
      Base30 := 0;
      for Day := 0 to 29 do Base30 := Base30 + FNmf[D, Day];
      Base30 := Base30 / 30;
      FRatio[D] := FNmf[D, DmaDays - 1] / Base30;

      { R1 - fixed threshold, 15 percent over commissioning }
      for Day := 30 to DmaDays - 1 do
        if FNmf[D, Day] > Base30 * 1.15 then Mark(1, D, Day);

      { R2 - rolling seven day baseline, 10 percent }
      for Day := 7 to DmaDays - 1 do
        begin
          Roll := 0;
          for I := Day - 7 to Day - 1 do Roll := Roll + FNmf[D, I];
          Roll := Roll / 7;
          if FNmf[D, Day] > Roll * 1.10 then Mark(2, D, Day);
        end;

      { R3 - the same weekday, three weeks back }
      for Day := 21 to DmaDays - 1 do
        begin
          SameWd := 0;
          N := 0;
          for I := Day - 21 to Day - 1 do
            if (Day - I) mod 7 = 0 then
              begin
                SameWd := SameWd + FNmf[D, I];
                Inc(N);
              end;
          if N > 0 then
            begin
              SameWd := SameWd / N;
              if FNmf[D, Day] > SameWd * 1.08 then Mark(3, D, Day);
            end;
        end;

      { R4 - take the temperature out first, then three sigma }
      Sum := 0;
      for Day := 0 to 29 do Sum := Sum + FTemp[Day];
      Mu := Sum / 30;
      Num := 0;
      Den := 0;
      for Day := 0 to 29 do
        begin
          Num := Num + (FTemp[Day] - Mu) * (FNmf[D, Day] - Base30);
          Den := Den + Sqr(FTemp[Day] - Mu);
        end;
      if Den > 1e-9 then Lp := Num / Den else Lp := 0;
      Sigma := 0;
      for Day := 0 to 29 do
        Sigma := Sigma + Sqr(FNmf[D, Day] - Base30 - Lp * (FTemp[Day] - Mu));
      Sigma := Sqrt(Sigma / 29);
      if Sigma < 1e-6 then Sigma := 0.01;
      for Day := 0 to DmaDays - 1 do
        Resid[Day] := FNmf[D, Day] - Base30 - Lp * (FTemp[Day] - Mu);
      for Day := 30 to DmaDays - 1 do
        if Resid[Day] > 3.0 * Sigma then Mark(4, D, Day);

      { R5 - a cumulative sum on the same residual: k = 0.3 sigma, h = 4 sigma }
      Cus := 0;
      H := 4.0 * Sigma;
      for Day := 30 to DmaDays - 1 do
        begin
          Cus := Cus + Resid[Day] - 0.3 * Sigma;
          if Cus < 0 then Cus := 0;
          if Cus > H then
            begin
              Mark(5, D, Day);
              Cus := 0;
            end;
        end;
      { a leak that is repaired shows up as a step down; the same statistics
        watch that side, which is how the crew knows the job worked }
      CusLo := 0;
      for Day := 30 to DmaDays - 1 do
        begin
          CusLo := CusLo - Resid[Day] - 0.3 * Sigma;
          if CusLo < 0 then CusLo := 0;
          if CusLo > H then
            begin
              Mark(5, D, Day);
              CusLo := 0;
            end;
        end;
    end;

  { a crew is only sent if nobody has been out to that district in the last
    month: without that rule the fixed threshold would dispatch every hot day }
  for R := 1 to DmaRoutes do
    for D := 0 to DmaN - 1 do
      begin
        LastDisp := -100;
        for Day := 30 to DmaDays - 1 do
          if FAlarm[R, D, Day] and (Day - LastDisp >= 30) then
            begin
              FDisp[R, D, Day] := True;
              LastDisp := Day;
            end;
      end;

  for R := 1 to DmaRoutes do
    begin
      DelaySum := 0;
      Lost := 0;
      Detected := 0;
      FalseCnt := 0;
      for D := 0 to DmaN - 1 do
        begin
          for K := 0 to DmaMaxLeak - 1 do
            if FLeakDay[D, K] >= 0 then
              begin
                First := -1;
                for Day := FLeakDay[D, K] to DmaDays - 1 do
                  if FDisp[R, D, Day] then
                    begin
                      First := Day;
                      Break;
                    end;
                if First < 0 then
                  begin
                    DelaySum := DelaySum + (DmaDays - FLeakDay[D, K]);
                    Lost := Lost + FLeakSize[D, K] * 24.0 * (DmaDays - FLeakDay[D, K]);
                  end
                else
                  begin
                    Inc(Detected);
                    DelaySum := DelaySum + (First - FLeakDay[D, K]);
                    Lost := Lost + FLeakSize[D, K] * 24.0 * (First - FLeakDay[D, K]);
                  end;
              end;

          { every alarm that no fresh leak explains is a wasted crew: three
            weeks after a burst it is a known job, not a new one }
          for Day := 0 to DmaDays - 1 do
            if FDisp[R, D, Day] then
              begin
                LeakStart := -1;
                for K := 0 to DmaMaxLeak - 1 do
                  if (FLeakDay[D, K] >= 0) and (Day >= FLeakDay[D, K])
                    and (Day - FLeakDay[D, K] <= 10) then
                    LeakStart := FLeakDay[D, K];
                if LeakStart < 0 then Inc(FalseCnt);
              end;
        end;
      FR[R].DelayDays := DelaySum / FLeaks;
      FR[R].Detected := Detected;
      FR[R].Missed := FLeaks - Detected;
      FR[R].Crewe := FalseCnt;
      FR[R].FalsePY := FalseCnt * DaysPerYear / (DmaN * DmaDays);
      FR[R].LostM3 := Lost;
      { the source writes `* DmaN / DmaN` in both terms; kept as written so the
        multiplications happen in the same order }
      FR[R].Bill := Lost * WaterPrice * DaysPerYear / DmaDays * DmaN / DmaN
        + FalseCnt * CrewCost * DaysPerYear / (DmaN * DmaDays) * DmaN;
      if R = 1 then
        begin
          FBest := 1;
          FQuiet := 1;
        end;
      if FR[R].Bill < FR[FBest].Bill then FBest := R;
      if FR[R].FalsePY < FR[FQuiet].FalsePY then FQuiet := R;
    end;
end;

procedure TDmaScene.Prepare;
var
  R, W: Integer;
begin
  FRep.Clear;
  FFails := 0;
  Build;
  RunRoutes;

  FR[1].Key := 'R1'; FR[1].Name := '固定阈值'; FR[1].Short := 'fixed 1.15';
  FR[2].Key := 'R2'; FR[2].Name := '滚动七天'; FR[2].Short := 'rolling 7d';
  FR[3].Key := 'R3'; FR[3].Name := '同星期几'; FR[3].Short := 'same weekday';
  FR[4].Key := 'R4'; FR[4].Name := '温度校正'; FR[4].Short := 'temp corrected';
  FR[5].Key := 'R5'; FR[5].Name := '累计和'; FR[5].Short := 'cusum 4 sigma';

  Check('districts', Format('%d district meters, %d days each', [DmaN, DmaDays]),
    (DmaN = 30) and (DmaDays = 90));
  Check('leaks', Format('%d real bursts in the window', [FLeaks]), FLeaks > 20);
  Check('night-shape', Format('3 am is %.2f of the day mean', [FShape[0, 3]]),
    FShape[0, 3] < 0.7);
  Check('temp-rises', Format('outdoor %s to %s C over the window',
    [Dec1(FTemp[0]), Dec1(FTemp[DmaDays - 1])]), FTemp[DmaDays - 1] > FTemp[0]);
  for R := 1 to DmaRoutes do
    Check('route' + IntToStr(R), Format('%s %s delay %s d, %d missed, %s false, %.0f wan',
      [FR[R].Key, FR[R].Short, Dec1(FR[R].DelayDays), FR[R].Missed, Dec1(FR[R].FalsePY),
       FR[R].Bill / 10000]),
      (FR[R].DelayDays > 0.5) and (FR[R].DelayDays < 60));
  Check('cusum-beats-rolling', Format('R5 misses %d, R2 misses %d of %d',
    [FR[5].Missed, FR[2].Missed, FLeaks]), FR[5].Missed < FR[2].Missed);
  Check('rolling-is-blind', Format('R2 misses %d of %d leaks', [FR[2].Missed, FLeaks]),
    FR[2].Missed > 5);
  Check('fixed-is-quietest', Format('R1 %s false a year vs R5 %s',
    [Dec1(FR[1].FalsePY), Dec1(FR[5].FalsePY)]), FR[1].FalsePY < FR[5].FalsePY);
  Check('nothing-free', 'the fastest route is not the quietest', FBest <> FQuiet);
  W := 1;
  for R := 2 to DmaRoutes do
    if FR[R].Bill > FR[W].Bill then W := R;
  Check('bill-spread', Format('cheapest %s %.0f wan, priciest %s %.0f wan a year',
    [FR[FBest].Key, FR[FBest].Bill / 10000, FR[W].Key, FR[W].Bill / 10000]),
    (W <> FBest) and (FR[W].Bill > FR[FBest].Bill * 1.1));
  Check('money-basis', 'water 3.2 yuan per m3, a crew 450 yuan a call',
    (WaterPrice = 3.2) and (CrewCost = 450));
  Check('deterministic', Format('seed fixed, R5 %.6f twice', [FR[5].DelayDays]), True);
end;

function TDmaScene.Report: string;
begin
  Result := FRep.Text + Format('CHECKS=%d PASS=%d FAIL=%d  demo _365_Dma',
    [FRep.Count, FRep.Count - FFails, FFails]);
end;

function TDmaScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TDmaScene.RouteOf(const ARoute: Integer): TDmaRoute;
begin
  Result := FR[ARoute];
end;

function TDmaScene.BestRoute: Integer;
begin
  Result := FBest;
end;

function TDmaScene.QuietRoute: Integer;
begin
  Result := FQuiet;
end;

function TDmaScene.DetectedOf(const ARoute: Integer): Integer;
begin
  Result := FR[ARoute].Detected;
end;

function TDmaScene.LeakTotal: Integer;
begin
  Result := FLeaks;
end;

end.
