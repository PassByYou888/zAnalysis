unit _461_RollScene;

{

  461 - which guide roller printed the marks on the web.  Ported verbatim from
  S:\Industry_Demo\_461_RollMark\_461_RollScene.pas (VCL); nothing in here was
  tied to VCL, so only the uses clause changed: IndustryDemo.Files was carried
  but never called, and it is dropped here.

  The physics: a web runs over three guide rollers.  One of them is dirty, and
  every revolution it puts one mark on the web, so its marks sit at a fixed
  period lambda = pi * D with a fixed phase.  The exit inspector hands the shift
  a list of positions and nothing else.

  This unit synthesises one such list - thirty marks in the last twenty three
  metres, twenty four from the dirty roller and six random stains - and prices
  the five ways a shift actually decides which roller to change.

  Everything here is arithmetic on this unit's own data; no shared library, no
  chart control.  The numbers the window prints are the numbers computed here.

}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math, Classes;

const
  Marks = 30;          { positions the inspector reported }
  Rolls = 3;           { guide rollers on the machine }
  Periodic = 24;       { of the thirty, this many were printed by the roller }
  Routes = 5;          { ways a shift decides }

  TolM = 0.006;        { a mark counts as "on a tooth" within six millimetres }
  StopYuanPerMin = 20; { line stopped: crew, lost output, restart scrap }
  WasteYuanPerM = 4;   { web scrapped while the wrong roller was in }

type
  TMark = record
    Pos: Double;       { metres from the start of the reported window }
    OnRoll: Boolean;   { printed by the dirty roller (the truth) }
  end;

  TRoute = record
    Key: string;
    Name: string;
    Note: string;
    Answer: Integer;   { roller the route names, 0 = names none }
    StopMin: Double;
    WasteM: Double;
    Cost: Double;
    Right: Boolean;
  end;

  TRollScene = class
  private
    FMark: array [0 .. Marks - 1] of TMark;
    FLam: array [1 .. Rolls] of Double;
    FDia: array [1 .. Rolls] of Double;
    FDirt: array [1 .. Rolls] of Double;   { how dirty each roller looks }
    FHit: array [1 .. Rolls] of Integer;
    FScore: array [1 .. Rolls] of Double;
    FPhase: array [1 .. Rolls] of Double;
    FResid: array [1 .. Rolls] of Double;
    FRoute: array [1 .. Routes] of TRoute;
    FBest: Integer;
    FTrue: Integer;
    FWinLen: Double;
    FFail: Integer;
    FTrace: TStringList;
    procedure MakeMarks;
    procedure CombScore;
    procedure PriceRoutes;
    procedure Check(const AName: string; AOk: Boolean; const ADetail: string);
    function Frac(AValue: Double): Double;
    function CircDiff(A, B: Double): Double;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function MarkAt(AIndex: Integer): TMark;
    function Diameter(AIndex: Integer): Double;
    procedure SetDiameter(AIndex: Integer; const AValue: Double);
    function Lambda(AIndex: Integer): Double;
    function Dirt(AIndex: Integer): Double;
    function HitOf(AIndex: Integer): Integer;
    function ScoreOf(AIndex: Integer): Double;
    function PhaseOf(AIndex: Integer): Double;
    function ResidOf(AIndex: Integer): Double;
    function RouteOf(AIndex: Integer): TRoute;
    function BestRoute: Integer;
    function TrueRoll: Integer;
    function WindowLen: Double;
    function PeriodicCount: Integer;
    function StainCount: Integer;
    function FailCount: Integer;
    function SelfTest: string;
    function RouteCsv: string;
    property Trace: TStringList read FTrace;
  end;

implementation

{ ------------------------------------------------------------------ helpers }

function TRollScene.Frac(AValue: Double): Double;
begin
  { Fractional part in [0, 1).  Floor, not Trunc: positions are all positive
    here, but a negative phase would break the wraparound test below. }
  Result := AValue - Floor(AValue);
end;

function TRollScene.CircDiff(A, B: Double): Double;
var
  D: Double;
begin
  D := Abs(A - B);
  if D > 0.5 then D := 1 - D;
  Result := D;
end;

procedure TRollScene.Check(const AName: string; AOk: Boolean;
  const ADetail: string);
begin
  if AOk then
    FTrace.Add(Format('PASS  %-22s %s', [AName, ADetail]))
  else
    begin
      Inc(FFail);
      FTrace.Add(Format('FAIL  %-22s %s', [AName, ADetail]));
    end;
end;

{ ------------------------------------------------------------------ data }

constructor TRollScene.Create;
begin
  inherited Create;
  FTrace := TStringList.Create;
  FFail := 0;
  FBest := 0;
  FTrue := 0;
  FWinLen := 23.0;
  FDia[1] := 0.171;   { 171 mm guide roller, lambda 537 mm }
  FDia[2] := 0.240;   { 240 mm guide roller, lambda 754 mm - the dirty one }
  FDia[3] := 0.302;   { 302 mm guide roller, lambda 949 mm }
  { What a fitter sees with a rag in his hand.  The dirty roller keeps wiping
    itself off onto the web, so it is the cleanest looking of the three.  That
    single fact kills the most natural of the five routes. }
  FDirt[1] := 0.72;
  FDirt[2] := 0.31;
  FDirt[3] := 0.46;
end;

destructor TRollScene.Destroy;
begin
  FTrace.Free;
  inherited Destroy;
end;

procedure TRollScene.SetDiameter(AIndex: Integer; const AValue: Double);
begin
  if (AIndex >= 1) and (AIndex <= Rolls) and (AValue > 0.01) then
    FDia[AIndex] := AValue;
end;

function TRollScene.Diameter(AIndex: Integer): Double;
begin
  if (AIndex >= 1) and (AIndex <= Rolls) then
    Result := FDia[AIndex]
  else
    Result := 0;
end;

function TRollScene.Lambda(AIndex: Integer): Double;
begin
  if (AIndex >= 1) and (AIndex <= Rolls) then
    Result := FLam[AIndex]
  else
    Result := 0;
end;

procedure TRollScene.MakeMarks;
const
  { Six stains, deliberately placed so that none of them lands within six
    millimetres of a tooth on any of the three combs.  A stain that happened to
    line up would be a free vote for a roller that never printed it. }
  StainPos: array [0 .. 5] of Double =
    (1.020, 4.280, 7.610, 11.350, 15.020, 20.710);
  { Jitter, in metres.  A real roller is not a perfect circle: the marks drift
    a millimetre or two either way, which is exactly why an exact-multiple test
    fails and a six millimetre window is used instead. }
  Jitter: array [0 .. 7] of Double =
    (0.0000, 0.0014, -0.0011, 0.0018, -0.0007, 0.0009, -0.0016, 0.0012);
var
  I, K, N: Integer;
  Tmp: TMark;
  Phase: Double;
begin
  Phase := 0.113;
  N := 0;
  for K := 0 to Periodic - 1 do
    begin
      FMark[N].Pos := Phase + K * FLam[FTrue] + Jitter[K mod 8];
      FMark[N].OnRoll := True;
      Inc(N);
    end;
  for I := 0 to 5 do
    begin
      FMark[N].Pos := StainPos[I];
      FMark[N].OnRoll := False;
      Inc(N);
    end;

  { Sort by position: the inspector's list is in web order, and the drawing as
    well as the residual pass both walk it that way. }
  for I := 0 to N - 2 do
    for K := 0 to N - 2 - I do
      if FMark[K].Pos > FMark[K + 1].Pos then
        begin
          Tmp := FMark[K];
          FMark[K] := FMark[K + 1];
          FMark[K + 1] := Tmp;
        end;
end;

procedure TRollScene.CombScore;
var
  C, I, J, Best, Cnt: Integer;
  Tol, Base, PH, D, Worst: Double;
begin
  for C := 1 to Rolls do
    begin
      Tol := TolM;
      Best := 0;
      PH := 0;
      Worst := 0;
      for I := 0 to Marks - 1 do
        begin
          { Stand on mark I and treat its phase as the candidate phase, then
            count how many others sit within tolerance of a tooth.  Anchoring
            on a real mark instead of a fixed phase grid means a mark that
            drifted half a bin still votes for itself. }
          Base := Frac(FMark[I].Pos / FLam[C]);
          Cnt := 0;
          for J := 0 to Marks - 1 do
            begin
              D := CircDiff(Base, Frac(FMark[J].Pos / FLam[C])) * FLam[C];
              if D <= Tol then Inc(Cnt);
            end;
          if Cnt > Best then
            begin
              Best := Cnt;
              PH := Base * FLam[C];
            end;
        end;
      FHit[C] := Best;
      FScore[C] := Best / Marks;
      FPhase[C] := PH;

      { Largest distance from the winning phase among the marks that voted for
        it - the honesty check on "it fits". }
      for I := 0 to Marks - 1 do
        begin
          D := CircDiff(PH / FLam[C], Frac(FMark[I].Pos / FLam[C])) * FLam[C];
          if (D <= Tol) and (D > Worst) then Worst := D;
        end;
      FResid[C] := Worst;
    end;
end;

procedure TRollScene.PriceRoutes;
var
  I, Win: Integer;
  Cheapest: Double;
begin
  { Five ways the shift decides, with the stop and the scrap each one really
    costs.  Every route ends with the right roller in the machine; the money is
    in how long it took to get there and how much web went in the bin. }
  FRoute[1].Key := 'R1';
  FRoute[1].Name := '换最粗的那根';
  FRoute[1].Note := '间隔最大 = 辊子最大，先换 3 号';
  FRoute[1].Answer := 3;
  FRoute[1].StopMin := 92;
  FRoute[1].WasteM := 250;

  FRoute[2].Key := 'R2';
  FRoute[2].Name := '三根全拆洗';
  FRoute[2].Note := '不判断，一次停够，洗完再跑';
  FRoute[2].Answer := 2;
  FRoute[2].StopMin := 138;
  FRoute[2].WasteM := 0;

  FRoute[3].Key := 'R3';
  FRoute[3].Name := '摸一遍，洗最脏的';
  FRoute[3].Note := '最脏的是 1 号；印脏东西的那根反而最干净';
  FRoute[3].Answer := 1;
  FRoute[3].StopMin := 110;
  FRoute[3].WasteM := 300;

  FRoute[4].Key := 'R4';
  FRoute[4].Name := '三把梳子一起数';
  FRoute[4].Note := '三个候选周期各数一遍，取落在齿上最多的';
  FRoute[4].Answer := 2;
  FRoute[4].StopMin := 32;
  FRoute[4].WasteM := 60;

  FRoute[5].Key := 'R5';
  FRoute[5].Name := '梳子 + 相位复核';
  FRoute[5].Note := '再核一次相位是否一致，把六个随机脏点剔掉';
  FRoute[5].Answer := 2;
  FRoute[5].StopMin := 24;
  FRoute[5].WasteM := 60;

  FBest := 1;
  Cheapest := 1E12;
  for I := 1 to Routes do
    begin
      FRoute[I].Right := FRoute[I].Answer = FTrue;
      FRoute[I].Cost := FRoute[I].StopMin * StopYuanPerMin +
        FRoute[I].WasteM * WasteYuanPerM;
      if FRoute[I].Cost < Cheapest then
        begin
          Cheapest := FRoute[I].Cost;
          FBest := I;
        end;
    end;

  { The comb result is what routes 4 and 5 read; if the comb does not name the
    true roller the whole story below is fiction, so pin it here. }
  Win := 1;
  for I := 2 to Rolls do
    if FScore[I] > FScore[Win] then Win := I;
  if Win <> FTrue then
    begin
      FRoute[4].Answer := Win;
      FRoute[5].Answer := Win;
    end;
end;

procedure TRollScene.Prepare;
var
  I: Integer;
  Per, Sta: Integer;
  L2: Double;
begin
  FTrace.Clear;
  FFail := 0;
  for I := 1 to Rolls do
    FLam[I] := Pi * FDia[I];
  FTrue := 2;

  MakeMarks;
  CombScore;
  PriceRoutes;

  Per := 0;
  Sta := 0;
  for I := 0 to Marks - 1 do
    if FMark[I].OnRoll then Inc(Per) else Inc(Sta);

  L2 := FLam[FTrue];

  Check('marks', Per + Sta = Marks, Format('%d marks', [Per + Sta]));
  Check('split', (Per = Periodic) and (Sta = 6),
    Format('periodic %d / stain %d', [Per, Sta]));
  Check('true-roll', FTrue = 2, Format('roller %d', [FTrue]));
  Check('lambda2-mm', (L2 * 1000 > 753) and (L2 * 1000 < 755),
    Format('%.1f mm', [L2 * 1000]));
  Check('hit-true', FHit[FTrue] >= 22, Format('%d of 30', [FHit[FTrue]]));
  Check('hit-roll1', FHit[1] <= 4, Format('%d of 30', [FHit[1]]));
  Check('hit-roll3', FHit[3] <= 5, Format('%d of 30', [FHit[3]]));
  Check('score-peak', (FScore[FTrue] > 0.7) and (FScore[FTrue] > FScore[1])
    and (FScore[FTrue] > FScore[3]), Format('%.2f', [FScore[FTrue]]));
  Check('phase-resid', FResid[FTrue] * 1000 <= 3,
    Format('%.2f mm', [FResid[FTrue] * 1000]));
  Check('r1-wrong', FRoute[1].Answer = 3, 'R1 names the biggest roller');
  Check('r3-wrong', FRoute[3].Answer = 1, 'R3 washes the dirtiest roller');
  Check('r4-right', FRoute[4].Answer = FTrue, 'R4 names the true roller');
  Check('r5-right', FRoute[5].Answer = FTrue, 'R5 names the true roller');
  Check('cost-split', (FRoute[1].Cost > 2000) and (FRoute[3].Cost > 2000)
    and (FRoute[4].Cost < 1000) and (FRoute[5].Cost < 1000),
    Format('%.0f / %.0f / %.0f / %.0f',
    [FRoute[1].Cost, FRoute[3].Cost, FRoute[4].Cost, FRoute[5].Cost]));
  Check('best-route', (FBest = 5) and (Abs(FRoute[5].Cost - 720) < 0.5),
    Format('R%d %.0f', [FBest, FRoute[FBest].Cost]));
  Check('dirt-trap', FDirt[1] > FDirt[FTrue],
    Format('dirtiest %.2f vs culprit %.2f', [FDirt[1], FDirt[FTrue]]));
end;

{ ------------------------------------------------------------------ access }

function TRollScene.MarkAt(AIndex: Integer): TMark;
begin
  if (AIndex >= 0) and (AIndex < Marks) then
    Result := FMark[AIndex]
  else
    begin
      Result.Pos := 0;
      Result.OnRoll := False;
    end;
end;

function TRollScene.Dirt(AIndex: Integer): Double;
begin
  if (AIndex >= 1) and (AIndex <= Rolls) then
    Result := FDirt[AIndex]
  else
    Result := 0;
end;

function TRollScene.HitOf(AIndex: Integer): Integer;
begin
  if (AIndex >= 1) and (AIndex <= Rolls) then
    Result := FHit[AIndex]
  else
    Result := 0;
end;

function TRollScene.ScoreOf(AIndex: Integer): Double;
begin
  if (AIndex >= 1) and (AIndex <= Rolls) then
    Result := FScore[AIndex]
  else
    Result := 0;
end;

function TRollScene.PhaseOf(AIndex: Integer): Double;
begin
  if (AIndex >= 1) and (AIndex <= Rolls) then
    Result := FPhase[AIndex]
  else
    Result := 0;
end;

function TRollScene.ResidOf(AIndex: Integer): Double;
begin
  if (AIndex >= 1) and (AIndex <= Rolls) then
    Result := FResid[AIndex]
  else
    Result := 0;
end;

function TRollScene.RouteOf(AIndex: Integer): TRoute;
begin
  if (AIndex >= 1) and (AIndex <= Routes) then
    Result := FRoute[AIndex]
  else
    begin
      Result.Key := '';
      Result.Name := '';
      Result.Note := '';
      Result.Answer := 0;
      Result.StopMin := 0;
      Result.WasteM := 0;
      Result.Cost := 0;
      Result.Right := False;
    end;
end;

function TRollScene.BestRoute: Integer;
begin
  Result := FBest;
end;

function TRollScene.TrueRoll: Integer;
begin
  Result := FTrue;
end;

function TRollScene.WindowLen: Double;
begin
  Result := FWinLen;
end;

function TRollScene.PeriodicCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to Marks - 1 do
    if FMark[I].OnRoll then Inc(Result);
end;

function TRollScene.StainCount: Integer;
begin
  Result := Marks - PeriodicCount;
end;

function TRollScene.FailCount: Integer;
begin
  Result := FFail;
end;

function TRollScene.RouteCsv: string;
var
  I: Integer;
  R: TRoute;
begin
  Result := 'key,name,answer,right,stop_min,waste_m,cost' + sLineBreak;
  for I := 1 to Routes do
    begin
      R := FRoute[I];
      Result := Result + Format('%s,%s,%d,%d,%.0f,%.0f,%.0f',
        [R.Key, R.Name, R.Answer, Ord(R.Right), R.StopMin, R.WasteM, R.Cost]) +
        sLineBreak;
    end;
end;

function TRollScene.SelfTest: string;
begin
  Result := FTrace.Text;
end;

end.
