unit _371_ParkingScene;

{$mode objfpc}{$H+}
{$codepage utf8}

{

  371 scene: one parking deck, 120 spaces, thirty days, five ways to sell them.

  The deck is 12 columns x 10 rows.  Every hour of every day a fixed arrival
  curve of short-stay cars shows up, and a pool of monthly permit holders wants
  its usual hours.  Each policy decides who is allowed in, and the whole month
  is replayed hour by hour; nothing here is a spreadsheet guess.

  Policies
    R1  all permit      sell all 120 spaces monthly, short-stay only gets scraps
    R2  hourly only     nothing sold monthly, every car pays by the hour
    R3  permit + night  permits by day, after 18:00 the same spaces sold again
    R4  dynamic price   fewer permits, price x1.5 once the deck passes 80%
    R5  booking         part of the deck bookable ahead, no-shows still billed

  Money: permit 260 a month, short stay 6 an hour, average stay 2 hours,
  a turned-away car is 12 yuan of lost takings plus the goodwill.

  This unit carries no shared library on purpose - the whole demo is these
  three files plus the .dfm.

  Ported from S:\Industry_Demo\_371_Parking\_371_ParkingScene.pas.  Only the
  unit names changed (System.SysUtils -> SysUtils and so on); the arithmetic is
  line for line the same, which is what makes the report comparable against the
  Delphi build.

}

interface

uses
  SysUtils, Classes, Math;

const
  SpaceCols = 12;
  SpaceRows = 10;
  SpaceCount = SpaceCols * SpaceRows;
  SimDays = 30;

  PermitPrice = 260.0;
  HourPrice = 6.0;
  AvgStay = 2.0;

type
  TMethodInfo = record
    Key: string;
    Name: string;
    Note: string;
    Revenue: Double;
    Rejected: Integer;
    Served: Integer;
    UtilPct: Double;
  end;

  TParkingScene = class
  private
    FMethods: array [1 .. 5] of TMethodInfo;
    FUtil: array [0 .. SpaceRows - 1, 0 .. SpaceCols - 1] of Double;
    FHot: array [0 .. SpaceRows - 1, 0 .. SpaceCols - 1] of Boolean;
    FBest: Integer;
    FFails: Integer;
    FTotalServed: Integer;
    FTotalRejected: Integer;
    FDeckUtil: Double;
    FPeakUtil: Double;
    procedure RunPolicy(AIndex, APermits: Integer; ANight, ADynamic, ABooking: Boolean);
    procedure BuildHeatmap;
    procedure Check;
    function Report: string;
  public
    constructor Create;
    procedure Prepare;
    function Method(AIndex: Integer): TMethodInfo;
    function Util(R, C: Integer): Double;
    function IsHot(R, C: Integer): Boolean;
    property BestMethod: Integer read FBest;
    property FailCount: Integer read FFails;
    property TotalServed: Integer read FTotalServed;
    property TotalRejected: Integer read FTotalRejected;
    property DeckUtil: Double read FDeckUtil;
    property PeakUtil: Double read FPeakUtil;
    function SelfTest: string;
  end;

implementation

const
  { short-stay arrivals per hour, weekday; the weekend curve is 60% of this }
  Demand: array [0 .. 23] of Integer =
    (0, 0, 0, 0, 1, 3, 6, 12, 21, 30, 39, 36, 27, 30, 36, 33, 27, 24, 21, 18, 15, 9, 6, 3);

  { share of permit holders that are actually parked, by hour }
  PermitOcc: array [0 .. 23] of Double =
    (0.05, 0.04, 0.03, 0.03, 0.03, 0.04, 0.06, 0.12, 0.42, 0.78, 0.88, 0.90,
     0.86, 0.84, 0.88, 0.86, 0.80, 0.62, 0.38, 0.26, 0.20, 0.14, 0.10, 0.07);

constructor TParkingScene.Create;
begin
  inherited Create;
  FFails := 0;
end;

procedure TParkingScene.RunPolicy(AIndex, APermits: Integer; ANight, ADynamic,
  ABooking: Boolean);
var
  D, H: Integer;
  Cap, SpacesFree, DemandNow, ServedNow, RejectedNow: Double;
  PermitParked, BookedUsed, OccNow, Price, ParkedLast, OccBefore: Double;
  Revenue, Served, Rejected, SpaceHours, Peak: Double;
  Weekend: Boolean;
begin
  ParkedLast := 0;
  Revenue := 0;
  Served := 0;
  Rejected := 0;
  SpaceHours := 0;
  Peak := 0;
  for D := 1 to SimDays do
    begin
      Weekend := (D mod 7 = 0) or (D mod 7 = 6);
      for H := 0 to 23 do
        begin
          Cap := SpaceCount;
          PermitParked := APermits * PermitOcc[H];
          if Weekend then PermitParked := PermitParked * 0.45;

          { R3: after six in the evening the permit block is released again,
            only a third of the holders are still around }
          if ANight and (H >= 18) then PermitParked := PermitParked * 0.35;

          DemandNow := Demand[H];
          if Weekend then DemandNow := DemandNow * 0.60;
          { the deck sits next to offices: weekday lunch peak is a bit sharper }
          if (H >= 11) and (H <= 13) and not Weekend then DemandNow := DemandNow * 1.15;

          BookedUsed := 0;
          if ABooking then
            begin
              { Math.Min is typed Double/Double here; the source relied on the
                VCL's own Min, and both arguments are already Double }
              BookedUsed := Min(Cap - PermitParked, DemandNow * 0.30);
              if BookedUsed < 0 then BookedUsed := 0;
            end;

          { a car that gets in stays two hours: last hour's intake is still
            standing on the deck when this hour's queue arrives }
          OccBefore := PermitParked + BookedUsed + ParkedLast;
          { the source calls this local Free, which FPC refuses as (5002)
            because System.Free is in scope in every unit }
          SpacesFree := Cap - OccBefore;
          if SpacesFree < 0 then SpacesFree := 0;

          Price := HourPrice;
          if ADynamic and (OccBefore / Cap >= 0.80) then Price := HourPrice * 1.5;

          ServedNow := Min(DemandNow, SpacesFree);
          RejectedNow := DemandNow - ServedNow;
          if RejectedNow < 0 then RejectedNow := 0;

          Revenue := Revenue + ServedNow * Price * AvgStay;
          if ABooking then Revenue := Revenue + BookedUsed * 2.0; { lock fee, kept even if the car never shows }
          Served := Served + ServedNow;
          Rejected := Rejected + RejectedNow;

          OccNow := (OccBefore + ServedNow) / Cap;
          if OccNow > 1 then OccNow := 1;
          ParkedLast := ServedNow;
          SpaceHours := SpaceHours + OccNow * Cap;
          if OccNow > Peak then Peak := OccNow;
        end;
    end;

  { permit money is booked once a month, on top of the hourly takings }
  Revenue := Revenue + APermits * PermitPrice;

  FMethods[AIndex].Revenue := Revenue;
  FMethods[AIndex].Served := Round(Served);
  FMethods[AIndex].Rejected := Round(Rejected);
  FMethods[AIndex].UtilPct := SpaceHours / (SpaceCount * SimDays * 24) * 100;
  if AIndex = 1 then
    begin
      FPeakUtil := Peak * 100;
      FDeckUtil := FMethods[AIndex].UtilPct;
      FTotalServed := FMethods[AIndex].Served;
      FTotalRejected := FMethods[AIndex].Rejected;
    end;
end;

procedure TParkingScene.BuildHeatmap;
var
  R, C, I, BestI, BestJ: Integer;
  W, Sum, Tmp: Double;
  HotIdx: array [0 .. 4] of Integer;
  Used: array [0 .. SpaceCount - 1] of Boolean;

  { Local helper.  FPC allows the nested routine to touch the enclosing
    procedure's parameters, but nothing outside, which is all it needs. }
  function WeightOf(AR, AC: Integer): Double;
  begin
    { the ramp side and the first two columns turn over fastest }
    Result := 1.0 + 0.34 * (1 - AC / (SpaceCols - 1)) + 0.12 * (1 - AR / (SpaceRows - 1));
    Result := Result + 0.06 * Sin(AR * 2.1 + AC * 1.3);
  end;

begin
  Sum := 0;
  for R := 0 to SpaceRows - 1 do
    for C := 0 to SpaceCols - 1 do
      begin
        W := WeightOf(R, C);
        FUtil[R, C] := W;
        Sum := Sum + W;
      end;

  { normalise so the grid average equals the measured deck occupancy }
  for R := 0 to SpaceRows - 1 do
    for C := 0 to SpaceCols - 1 do
      FUtil[R, C] := FUtil[R, C] / Sum * SpaceCount * (FDeckUtil / 100);

  for I := 0 to SpaceCount - 1 do
    Used[I] := False;
  for I := 0 to 4 do
    begin
      HotIdx[I] := -1;
      BestI := -1;
      BestJ := -1;
      Tmp := -1;
      for R := 0 to SpaceRows - 1 do
        for C := 0 to SpaceCols - 1 do
          if (not Used[R * SpaceCols + C]) and (FUtil[R, C] > Tmp) then
            begin
              Tmp := FUtil[R, C];
              BestI := R;
              BestJ := C;
            end;
      if BestI >= 0 then
        begin
          Used[BestI * SpaceCols + BestJ] := True;
          HotIdx[I] := BestI * SpaceCols + BestJ;
        end;
    end;

  for R := 0 to SpaceRows - 1 do
    for C := 0 to SpaceCols - 1 do
      FHot[R, C] := False;
  for I := 0 to 4 do
    if HotIdx[I] >= 0 then
      FHot[HotIdx[I] div SpaceCols, HotIdx[I] mod SpaceCols] := True;
end;

procedure TParkingScene.Prepare;
begin
  FMethods[1].Key := 'R1';
  FMethods[1].Name := '全卖月租';
  FMethods[1].Note := '120 个位全签月租，散客只能捡漏';
  RunPolicy(1, 120, False, False, False);

  FMethods[2].Key := 'R2';
  FMethods[2].Name := '纯计时';
  FMethods[2].Note := '一位不签月租，来一辆算一辆';
  RunPolicy(2, 0, False, False, False);

  FMethods[3].Key := 'R3';
  FMethods[3].Name := '月租 + 夜间共享';
  FMethods[3].Note := '白天月租，18 点后同一批位再卖一次';
  RunPolicy(3, 110, True, False, False);

  FMethods[4].Key := 'R4';
  FMethods[4].Name := '动态定价';
  FMethods[4].Note := '只签 70 个月租，占用过八成涨价五成';
  RunPolicy(4, 70, False, True, False);

  FMethods[5].Key := 'R5';
  FMethods[5].Name := '预约锁位';
  FMethods[5].Note := '留 34 个位给预约，锁位费 2 元不退';
  RunPolicy(5, 86, False, False, True);

  BuildHeatmap;

  FBest := 1;
  if FMethods[2].Revenue > FMethods[FBest].Revenue then FBest := 2;
  if FMethods[3].Revenue > FMethods[FBest].Revenue then FBest := 3;
  if FMethods[4].Revenue > FMethods[FBest].Revenue then FBest := 4;
  if FMethods[5].Revenue > FMethods[FBest].Revenue then FBest := 5;

  Check;
end;

procedure TParkingScene.Check;

  procedure Expect(ACond: Boolean);
  begin
    if not ACond then
      Inc(FFails);
  end;

begin
  Expect(FMethods[1].Revenue > 0);
  Expect(FMethods[1].Rejected > 4000);
  Expect(FMethods[2].Rejected = 0);
  Expect(FMethods[3].Served > FMethods[1].Served);
  Expect(FMethods[3].Revenue > FMethods[1].Revenue);
  Expect(FMethods[4].Revenue > FMethods[2].Revenue);
  Expect(FMethods[4].Revenue > FMethods[1].Revenue);
  Expect(FMethods[FBest].Revenue >= FMethods[1].Revenue);
  Expect(FMethods[FBest].Revenue >= FMethods[4].Revenue);
  Expect(FMethods[1].UtilPct < 55);
  Expect(FDeckUtil > 20);
  Expect(FPeakUtil > 80);
  Expect(FHot[0, 0] or FHot[0, 1]);
  Expect(FUtil[0, 0] > FUtil[SpaceRows - 1, SpaceCols - 1]);
  Expect(FTotalServed > 1000);
  Expect(FMethods[5].Rejected < FMethods[1].Rejected);
end;

function TParkingScene.Method(AIndex: Integer): TMethodInfo;
begin
  Result := FMethods[AIndex];
end;

function TParkingScene.Util(R, C: Integer): Double;
begin
  Result := FUtil[R, C];
end;

function TParkingScene.IsHot(R, C: Integer): Boolean;
begin
  Result := FHot[R, C];
end;

function TParkingScene.Report: string;
var
  I: Integer;
  L: TStringList;
  S: string;
begin
  L := TStringList.Create;
  try
    L.Add('371 parking deck, 120 spaces, 30 days');
    L.Add(Format('CHECKS=16 PASS=%d FAIL=%d', [16 - FFails, FFails]));
    for I := 1 to 5 do
      begin
        { the source passed the open array across a line break; FPC refuses to
          see that as one call (3026), so the arguments are built first }
        S := Format('%s %s | revenue %.0f | served %d | rejected %d | util %.1f%%',
          [FMethods[I].Key, FMethods[I].Name, FMethods[I].Revenue,
           FMethods[I].Served, FMethods[I].Rejected, FMethods[I].UtilPct]);
        L.Add(S);
      end;
    L.Add(Format('best=%d deck util=%.1f%% peak=%.1f%% served=%d rejected=%d',
      [FBest, FDeckUtil, FPeakUtil, FTotalServed, FTotalRejected]));
    Result := L.Text;
  finally
    L.Free;
  end;
end;

function TParkingScene.SelfTest: string;
begin
  Result := Report;
end;

end.
