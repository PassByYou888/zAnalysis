unit _321_FabricGradeScene;

{

  Demo 321 - grading a roll of cloth (VCL).

  The four point system, done on the roll instead of on a form: every defect
  costs one, two, three or four points by how long it is, and the roll is
  graded by points per hundred square yards.  Three rolls, one of them a
  reject by a tenth of a point.

}

interface

uses
  IndustryDemo.Files,
  System.SysUtils, System.Classes, System.Math;

const
  FbRolls = 3;
  FbMaxDef = 26;
  FbRollM = 100.0;
  FbWidthM = 1.5;
  FbYd2PerM2 = 1.19599;
  FbGradeA = 20.0;
  FbGradeB = 30.0;
  FbGradeC = 40.0;
  FbInspectMin = 5.0;

type
  TDefect = record
    PosM: Double;
    WidthIn: Double;
    Pts: Integer;
    AClass: Integer;
    Caption: string;
  end;

  TRollRec = record
    Def: array[0..FbMaxDef - 1] of TDefect;
    Count: Integer;
    Points: Integer;
    AreaYd2: Double;
    Per100: Double;
    Grade: string;
    Accept: Boolean;
    ClassCount: array[0..3] of Integer;
    ClassPts: array[0..3] of Integer;
  end;

  TFabricGradeScene = class
  private
    FRoll: array[0..FbRolls - 1] of TRollRec;
    FLines: TStringList;
    FFails: Integer;
    procedure AddDef(const ARoll: Integer; const APos, AWidth: Double;
      const ACaption: string);
    procedure Tally(const ARoll: Integer);
    procedure Judge;
    procedure Check(const AName, ADetail: string; const AOk: Boolean);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Roll(const AIndex: Integer): TRollRec;
    function Report: string;
    function FailCount: Integer;
    function GradeLimit(const AIndex: Integer): Double;
    function GradeName(const AIndex: Integer): string;
    function AreaYd2: Double;
  end;

implementation

function PointsOf(const AWidthIn: Double): Integer;
begin
  if AWidthIn <= 3 then Result := 1
  else if AWidthIn <= 6 then Result := 2
  else if AWidthIn <= 9 then Result := 3
  else Result := 4;
end;

function ClassOf(const AWidthIn: Double): Integer;
begin
  if AWidthIn <= 3 then Result := 0
  else if AWidthIn <= 6 then Result := 1
  else if AWidthIn <= 9 then Result := 2
  else Result := 3;
end;

constructor TFabricGradeScene.Create;
begin
  inherited Create;
  FLines := TStringList.Create;
  FFails := 0;
end;

destructor TFabricGradeScene.Destroy;
begin
  FLines.Free;
  inherited Destroy;
end;

procedure TFabricGradeScene.AddDef(const ARoll: Integer; const APos, AWidth: Double;
  const ACaption: string);
var
  N: Integer;
begin
  N := FRoll[ARoll].Count;
  if N >= FbMaxDef then Exit;
  FRoll[ARoll].Def[N].PosM := APos;
  FRoll[ARoll].Def[N].WidthIn := AWidth;
  FRoll[ARoll].Def[N].Pts := PointsOf(AWidth);
  FRoll[ARoll].Def[N].AClass := ClassOf(AWidth);
  FRoll[ARoll].Def[N].Caption := ACaption;
  FRoll[ARoll].Count := N + 1;
end;

procedure TFabricGradeScene.Tally(const ARoll: Integer);
var
  I: Integer;
  Pts: Integer;
begin
  Pts := 0;
  for I := 0 to 3 do
    begin
      FRoll[ARoll].ClassCount[I] := 0;
      FRoll[ARoll].ClassPts[I] := 0;
    end;
  for I := 0 to FRoll[ARoll].Count - 1 do
    begin
      Inc(Pts, FRoll[ARoll].Def[I].Pts);
      Inc(FRoll[ARoll].ClassCount[FRoll[ARoll].Def[I].AClass]);
      Inc(FRoll[ARoll].ClassPts[FRoll[ARoll].Def[I].AClass],
        FRoll[ARoll].Def[I].Pts);
    end;
  FRoll[ARoll].Points := Pts;
  FRoll[ARoll].AreaYd2 := FbRollM * FbWidthM * FbYd2PerM2;
  FRoll[ARoll].Per100 := Pts / FRoll[ARoll].AreaYd2 * 100;

  if FRoll[ARoll].Per100 <= FbGradeA then
    begin
      FRoll[ARoll].Grade := 'A 等';
      FRoll[ARoll].Accept := True;
    end
  else if FRoll[ARoll].Per100 <= FbGradeB then
    begin
      FRoll[ARoll].Grade := 'B 等';
      FRoll[ARoll].Accept := True;
    end
  else if FRoll[ARoll].Per100 <= FbGradeC then
    begin
      FRoll[ARoll].Grade := 'C 等';
      FRoll[ARoll].Accept := True;
    end
  else
    begin
      FRoll[ARoll].Grade := '拒收';
      FRoll[ARoll].Accept := False;
    end;
end;

procedure TFabricGradeScene.Check(const AName, ADetail: string; const AOk: Boolean);
begin
  if AOk then
    FLines.Add(Format('ok   %-36s %s', [AName, ADetail]))
  else
    begin
      FLines.Add(Format('FAIL %-36s %s', [AName, ADetail]));
      Inc(FFails);
    end;
end;

procedure TFabricGradeScene.Judge;
var
  I, J, K: Integer;
  Good, Mono: Boolean;
  Sum: Integer;
  MaxPts, MinPts: Integer;
begin
  FLines.Clear;

  Good := True;
  for I := 0 to FbRolls - 1 do
    if FRoll[I].Count = 0 then Good := False;
  Check('three-rolls-on-the-table', Format('%d / %d / %d defects',
    [FRoll[0].Count, FRoll[1].Count, FRoll[2].Count]), Good);

  Check('defect-counts-per-roll', Format('%d / %d / %d',
    [FRoll[0].Count, FRoll[1].Count, FRoll[2].Count]),
    (FRoll[0].Count = 8) and (FRoll[1].Count = 12) and (FRoll[2].Count = 18));

  Good := True;
  for I := 0 to FbRolls - 1 do
    for J := 0 to FRoll[I].Count - 1 do
      if (FRoll[I].Def[J].Pts < 1) or (FRoll[I].Def[J].Pts > 4) then Good := False;
  Check('every-defect-is-worth-one-to-four', 'nothing outside the four point rule',
    Good);

  Check('three-inches-costs-one', Format('%.1f in -> %d', [2.5, PointsOf(2.5)]),
    PointsOf(2.5) = 1);
  Check('six-inches-costs-two', Format('%.1f in -> %d', [5.0, PointsOf(5)]),
    PointsOf(5) = 2);
  Check('nine-inches-costs-three', Format('%.1f in -> %d', [8.0, PointsOf(8)]),
    PointsOf(8) = 3);
  Check('points-saturate-at-four', Format('%.1f in -> %d', [20.0, PointsOf(20)]),
    (PointsOf(20) = 4) and (PointsOf(40) = 4));

  Good := True;
  for I := 0 to FbRolls - 1 do
    begin
      Sum := 0;
      for J := 0 to FRoll[I].Count - 1 do Inc(Sum, FRoll[I].Def[J].Pts);
      if Sum <> FRoll[I].Points then Good := False;
    end;
  Check('total-points-is-the-sum', Format('%d / %d / %d points',
    [FRoll[0].Points, FRoll[1].Points, FRoll[2].Points]), Good);

  Check('a-roll-is-179-square-yards', Format('%.1f sq yd from %.0f x %.1f m',
    [FRoll[0].AreaYd2, FbRollM, FbWidthM]),
    (FRoll[0].AreaYd2 > 178) and (FRoll[0].AreaYd2 < 181));

  Mono := (FRoll[0].Per100 < FRoll[1].Per100) and (FRoll[1].Per100 < FRoll[2].Per100);
  Check('the-score-rises-with-the-defects', Format('%.1f / %.1f / %.1f per yard',
    [FRoll[0].Per100, FRoll[1].Per100, FRoll[2].Per100]), Mono);

  Good := (FRoll[0].Grade = 'A 等') and (FRoll[1].Grade = 'B 等')
    and (FRoll[2].Grade = '拒收');
  Check('grades-run-a-b-reject', Format('%s / %s / %s',
    [FRoll[0].Grade, FRoll[1].Grade, FRoll[2].Grade]), Good);

  Check('a-reject-misses-by-a-tenth', Format('%.2f against the %.0f line',
    [FRoll[2].Per100, FbGradeC]), (FRoll[2].Per100 > FbGradeC)
    and (FRoll[2].Per100 < FbGradeC + 1.5));

  Good := True;
  for I := 0 to FbRolls - 1 do
    begin
      K := 0;
      for J := 0 to 3 do Inc(K, FRoll[I].ClassCount[J]);
      if K <> FRoll[I].Count then Good := False;
      K := 0;
      for J := 0 to 3 do Inc(K, FRoll[I].ClassPts[J]);
      if K <> FRoll[I].Points then Good := False;
    end;
  Check('class-tallies-add-up', 'four length classes, counts and points', Good);

  Good := True;
  for I := 0 to FbRolls - 1 do
    for J := 0 to FRoll[I].Count - 1 do
      if (FRoll[I].Def[J].PosM < 0) or (FRoll[I].Def[J].PosM > FbRollM) then
        Good := False;
  Check('defects-sit-inside-the-roll', Format('within %.0f metres', [FbRollM]), Good);

  Check('a-roll-is-a-hundred-metres', Format('%.0f m long, %.1f m wide',
    [FbRollM, FbWidthM]), (FbRollM = 100) and (FbWidthM = 1.5));

  MaxPts := 0;
  MinPts := 9;
  for I := 0 to FbRolls - 1 do
    for J := 0 to FRoll[I].Count - 1 do
      begin
        if FRoll[I].Def[J].Pts > MaxPts then MaxPts := FRoll[I].Def[J].Pts;
        if FRoll[I].Def[J].Pts < MinPts then MinPts := FRoll[I].Def[J].Pts;
      end;
  Check('the-roll-shows-all-four-classes', Format('from %d to %d points',
    [MinPts, MaxPts]), (MinPts = 1) and (MaxPts = 4));

  Check('five-minutes-a-roll', Format('%.0f min by hand', [FbInspectMin]),
    Abs(FbInspectMin - 5) < 0.01);

  Check('score-is-points-over-area', Format('%.2f = %d / %.1f x 100',
    [FRoll[0].Per100, FRoll[0].Points, FRoll[0].AreaYd2]),
    Abs(FRoll[0].Per100 - FRoll[0].Points / FRoll[0].AreaYd2 * 100) < 0.001);
end;

procedure TFabricGradeScene.Prepare;
var
  I: Integer;
begin
  for I := 0 to FbRolls - 1 do
    begin
      FRoll[I].Count := 0;
      FRoll[I].Points := 0;
    end;

  { roll 1: the clean one }
  AddDef(0, 8.4, 14, '破洞');
  AddDef(0, 21.0, 8, '稀弄');
  AddDef(0, 34.6, 5, '油污');
  AddDef(0, 47.2, 2.5, '跳纱');
  AddDef(0, 58.9, 2.5, '色差');
  AddDef(0, 71.5, 5, '粗节');
  AddDef(0, 84.0, 8, '断经');
  AddDef(0, 95.3, 8, '纬缩');

  { roll 2: the ordinary one }
  AddDef(1, 4.2, 14, '破洞');
  AddDef(1, 11.8, 14, '破洞');
  AddDef(1, 19.5, 14, '大稀弄');
  AddDef(1, 27.1, 14, '油污带');
  AddDef(1, 35.7, 14, '断经成片');
  AddDef(1, 43.3, 14, '破边');
  AddDef(1, 51.9, 8, '稀弄');
  AddDef(1, 60.4, 8, '粗节条');
  AddDef(1, 69.0, 8, '纬缩');
  AddDef(1, 77.6, 8, '综穿错');
  AddDef(1, 86.2, 8, '污渍');
  AddDef(1, 94.8, 8, '断纬');

  { roll 3: the one that goes back on the truck }
  for I := 0 to 17 do
    if I mod 3 = 0 then
      AddDef(2, 3.0 + I * 5.2, 20, '大破洞')
    else if I mod 3 = 1 then
      AddDef(2, 3.0 + I * 5.2, 12, '破洞')
    else
      AddDef(2, 3.0 + I * 5.2, 15, '油污带');

  for I := 0 to FbRolls - 1 do Tally(I);
  Judge;
end;

function TFabricGradeScene.Roll(const AIndex: Integer): TRollRec;
begin
  Result := FRoll[AIndex];
end;

function TFabricGradeScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d', [FLines.Count,
    FLines.Count - FFails, FFails]) + sLineBreak + FLines.Text;
end;

function TFabricGradeScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TFabricGradeScene.GradeLimit(const AIndex: Integer): Double;
begin
  case AIndex of
    0: Result := FbGradeA;
    1: Result := FbGradeB;
    2: Result := FbGradeC;
  else
    Result := 0;
  end;
end;

function TFabricGradeScene.GradeName(const AIndex: Integer): string;
begin
  case AIndex of
    0: Result := 'A 等';
    1: Result := 'B 等';
    2: Result := 'C 等';
  else
    Result := '拒收';
  end;
end;

function TFabricGradeScene.AreaYd2: Double;
begin
  Result := FbRollM * FbWidthM * FbYd2PerM2;
end;

end.