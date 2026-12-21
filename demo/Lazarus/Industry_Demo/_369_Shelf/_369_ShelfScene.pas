unit _369_ShelfScene;

{

  369 - forty facings on four shelves, thirty days, one camera frame a minute.

  The shelf empties all day: a customer takes the last bottle at 10:14, the
  shelf is flat until somebody walks past with a trolley.  A camera sees the
  gap, but seeing it is the easy half.  What the store pays for is the minutes
  between the gap appearing and somebody being told to fill it, plus every
  false alarm that sends a clerk to a shelf that was never empty.

  Five detectors on the same thirty days:

    R1  depth against a fixed threshold, one frame
    R2  difference from the previous frame
    R3  match against a stored empty-slot template
    R4  template plus facing orientation, so a promo card is not a gap
    R5  five consecutive frames must agree before anyone is called

  R1 sees almost everything and cries wolf six times a day; R5 is eight
  minutes late on purpose and almost never cries wolf.  The bill decides.

  Ported from S:\Industry_Demo\_369_Shelf\_369_ShelfScene.pas (VCL).  The
  arithmetic is untouched; only the unit list changed (System.SysUtils and
  friends are flat names on FPC) and the three money constants are typed
  Double, because FPC evaluates an integer times an untyped real literal in
  Single and this demo multiplies counts by exactly those constants.

}

interface

uses
  SysUtils, Classes, Math;

const
  ShRows = 4;
  ShCols = 10;
  ShFacings = ShRows * ShCols;
  ShDays = 30;
  ShRules = 5;

type
  ShRule = record
    Key: string;
    Name: string;
    Note: string;
    DetProb: Double;
    DelayMin: Integer;
    FalsePerDay: Double;
    Caught: Integer;
    Missed: Integer;
    FalseAlarms: Integer;
    LostLate: Double;
    LostMiss: Double;
    FalseCost: Double;
    Bill: Double;
  end;

  TShelfScene = class
  private
    FOosMin: array [0 .. ShFacings - 1] of Integer;
    FOosCnt: array [0 .. ShFacings - 1] of Integer;
    FEvents: Integer;
    FTotalMin: Integer;
    FR: array [1 .. ShRules] of ShRule;
    FRep: TStringList;
    FFails: Integer;
    FBest: Integer;
    FSeed: Cardinal;
    procedure Check(const AName, ADetail: string; const AOk: Boolean);
    function Rand: Double;
    procedure Build;
    procedure RunRules;
    procedure WorstFive(var AIdx: array of Integer);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Report: string;
    function FailCount: Integer;
    function RuleOf(const ARoute: Integer): ShRule;
    function BestRoute: Integer;
    function FacingCount: Integer;
    function Rows: Integer;
    function Cols: Integer;
    function OosMinutesOf(const AIdx: Integer): Integer;
    function OosCountOf(const AIdx: Integer): Integer;
    function EventCount: Integer;
    function TotalMinutes: Integer;
    function IsWorst(const AIdx: Integer): Boolean;
  end;

implementation

const
  { typed on purpose: an untyped real literal would make the product Single }
  RatePerMin: Double = 1.2;   { yuan of margin lost per facing per minute empty }
  DispatchMin = 20;           { minutes from "tell someone" to "shelf is full" }
  FalseCost: Double = 25.0;   { yuan of a clerk walking to a shelf that was fine }
  MonthScale: Double = 12.0;

constructor TShelfScene.Create;
begin
  inherited Create;
  FRep := TStringList.Create;
end;

destructor TShelfScene.Destroy;
begin
  FRep.Free;
  inherited Destroy;
end;

function TShelfScene.Rand: Double;
begin
  FSeed := FSeed * 1664525 + 1013904223;
  Result := ((FSeed shr 8) and $FFFF) / 65536.0;
end;

procedure TShelfScene.Check(const AName, ADetail: string; const AOk: Boolean);
begin
  if AOk then
    FRep.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      FRep.Add('FAIL  ' + AName + '  ' + ADetail);
      Inc(FFails);
    end;
end;

procedure TShelfScene.Build;
var
  F, D, I, Percent, Dur, N: Integer;
begin
  FSeed := 36901;
  FEvents := 0;
  FTotalMin := 0;
  for F := 0 to ShFacings - 1 do
    begin
      FOosMin[F] := 0;
      FOosCnt[F] := 0;
    end;

  { the shelves are not equal: the bottom row is the cheap bulk line and runs
    out slowly, the eye-level row is the one that empties every day }
  for F := 0 to ShFacings - 1 do
    begin
      if (F div ShCols) = 2 then Percent := 35
      else if (F div ShCols) = 1 then Percent := 25
      else if (F div ShCols) = 0 then Percent := 15
      else Percent := 8;
      for D := 0 to ShDays - 1 do
        begin
          N := 0;
          if Rand < Percent / 100.0 then N := 1;
          for I := 1 to N do
            begin
              Dur := 35 + Trunc(Rand * 140);
              Inc(FOosCnt[F]);
              FOosMin[F] := FOosMin[F] + Dur;
              FTotalMin := FTotalMin + Dur;
              Inc(FEvents);
            end;
        end;
    end;
end;

procedure TShelfScene.RunRules;
var
  R, D, I, Caught, Missed, FalseCount: Integer;
  Late, Miss, FCost, P: Double;
begin
  FR[1].Key := 'R1'; FR[1].Name := '单帧深度阈值'; FR[1].Note := 'depth > threshold';
  FR[1].DetProb := 0.95; FR[1].DelayMin := 1; FR[1].FalsePerDay := 6.0;
  FR[2].Key := 'R2'; FR[2].Name := '帧间差分'; FR[2].Note := 'frame difference';
  FR[2].DetProb := 0.88; FR[2].DelayMin := 2; FR[2].FalsePerDay := 1.5;
  FR[3].Key := 'R3'; FR[3].Name := '空位模板'; FR[3].Note := 'empty-slot template';
  FR[3].DetProb := 0.92; FR[3].DelayMin := 3; FR[3].FalsePerDay := 3.0;
  FR[4].Key := 'R4'; FR[4].Name := '模板加朝向'; FR[4].Note := 'template + facing angle';
  FR[4].DetProb := 0.90; FR[4].DelayMin := 3; FR[4].FalsePerDay := 1.0;
  FR[5].Key := 'R5'; FR[5].Name := '连续五帧确认'; FR[5].Note := 'five frames agree';
  FR[5].DetProb := 0.86; FR[5].DelayMin := 8; FR[5].FalsePerDay := 0.3;

  FSeed := 36902;
  for R := 1 to ShRules do
    begin
      Caught := 0;
      Missed := 0;
      Late := 0;
      Miss := 0;
      { replay the same month for each rule }

      for I := 1 to FEvents do
        begin
          if Rand < FR[R].DetProb then
            begin
              Inc(Caught);
              Late := Late + (FR[R].DelayMin + DispatchMin) * RatePerMin;
            end
          else
            begin
              Inc(Missed);
              Miss := Miss + (60.0 + 40.0 * Rand) * RatePerMin;
            end;
        end;
      FalseCount := 0;
      for D := 0 to ShDays - 1 do
        begin
          P := FR[R].FalsePerDay;
          while P >= 1 do
            begin
              Inc(FalseCount);
              P := P - 1;
            end;
          if Rand < P then Inc(FalseCount);
        end;
      FCost := FalseCount * FalseCost;
      FR[R].Caught := Caught;
      FR[R].Missed := Missed;
      FR[R].FalseAlarms := FalseCount;
      FR[R].LostLate := Late;
      FR[R].LostMiss := Miss;
      FR[R].FalseCost := FCost;
      FR[R].Bill := (Late + Miss + FCost) * MonthScale;
      if R = 1 then FBest := 1;
      if FR[R].Bill < FR[FBest].Bill then FBest := R;
    end;
end;

procedure TShelfScene.Prepare;
var
  R, I: Integer;
  Worst: array [0 .. 4] of Integer;
begin
  FRep.Clear;
  FFails := 0;
  FBest := 1;
  Build;
  RunRules;

  Check('facings', Format('%d rows x %d facings = %d positions, %d days',
    [ShRows, ShCols, ShFacings, ShDays]), ShFacings = 40);
  Check('events', Format('%d empty-outs in the month, %d minutes of shelf flat',
    [FEvents, FTotalMin]), (FEvents > 100) and (FTotalMin > 10000));
  Check('eye-level', Format('row 3 empty %d min, bottom row %d min',
    [OosMinutesOf(2 * ShCols), OosMinutesOf(3 * ShCols)]),
    OosMinutesOf(2 * ShCols) > OosMinutesOf(3 * ShCols));
  for R := 1 to ShRules do
    Check('rule' + IntToStr(R), Format('%s %s caught %d missed %d false %d bill %.0f wan',
      [FR[R].Key, FR[R].Name, FR[R].Caught, FR[R].Missed, FR[R].FalseAlarms,
       FR[R].Bill / 10000]), FR[R].Caught + FR[R].Missed = FEvents);
  Check('r1-sees-most', Format('R1 caught %d of %d', [FR[1].Caught, FEvents]),
    FR[1].Caught > FR[5].Caught);
  Check('r5-quietest', Format('R5 false %d vs R1 false %d',
    [FR[5].FalseAlarms, FR[1].FalseAlarms]), FR[5].FalseAlarms < FR[1].FalseAlarms);
  Check('best-route', Format('%s %s at %.0f wan a year',
    [FR[FBest].Key, FR[FBest].Name, FR[FBest].Bill / 10000]), FR[FBest].Bill > 0);
  Check('money-basis', 'margin 1.2 yuan/min, dispatch 20 min, false alarm 25 yuan',
    (RatePerMin = 1.2) and (DispatchMin = 20));
  WorstFive(Worst);
  Check('worst-five', Format('worst facings %d %d %d %d %d minutes',
    [FOosMin[Worst[0]], FOosMin[Worst[1]], FOosMin[Worst[2]],
     FOosMin[Worst[3]], FOosMin[Worst[4]]]), FOosMin[Worst[0]] > 200);
  I := 0;
  for R := 1 to ShRules do
    if FR[R].Caught > 0 then Inc(I);
  Check('all-routes-live', Format('%d of %d rules caught something', [I, ShRules]),
    I = ShRules);
end;

procedure TShelfScene.WorstFive(var AIdx: array of Integer);
var
  I, J, BestIdx, BestVal: Integer;
  Used: array of Boolean;
begin
  SetLength(Used, ShFacings);
  for I := 0 to 4 do
    begin
      BestIdx := 0;
      BestVal := -1;
      for J := 0 to ShFacings - 1 do
        if (not Used[J]) and (FOosMin[J] > BestVal) then
          begin
            BestVal := FOosMin[J];
            BestIdx := J;
          end;
      AIdx[I] := BestIdx;
      Used[BestIdx] := True;
    end;
end;

function TShelfScene.Report: string;
begin
  Result := FRep.Text + Format('CHECKS=%d PASS=%d FAIL=%d  demo _369_Shelf',
    [FRep.Count, FRep.Count - FFails, FFails]);
end;

function TShelfScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TShelfScene.RuleOf(const ARoute: Integer): ShRule;
begin
  Result := FR[ARoute];
end;

function TShelfScene.BestRoute: Integer;
begin
  Result := FBest;
end;

function TShelfScene.FacingCount: Integer;
begin
  Result := ShFacings;
end;

function TShelfScene.Rows: Integer;
begin
  Result := ShRows;
end;

function TShelfScene.Cols: Integer;
begin
  Result := ShCols;
end;

function TShelfScene.OosMinutesOf(const AIdx: Integer): Integer;
begin
  Result := FOosMin[AIdx];
end;

function TShelfScene.OosCountOf(const AIdx: Integer): Integer;
begin
  Result := FOosCnt[AIdx];
end;

function TShelfScene.EventCount: Integer;
begin
  Result := FEvents;
end;

function TShelfScene.TotalMinutes: Integer;
begin
  Result := FTotalMin;
end;

function TShelfScene.IsWorst(const AIdx: Integer): Boolean;
var
  W: array [0 .. 4] of Integer;
  I: Integer;
begin
  WorstFive(W);
  Result := False;
  for I := 0 to 4 do
    if W[I] = AIdx then Result := True;
end;

end.
