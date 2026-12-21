unit _471_TorqueAuditScene;

{

  471 - one bolt, three criteria.

  A flange joint is tightened to 120 Nm with the torque-angle method.  The
  torque alone is not enough: a bolt that was hit twice reaches the number with
  almost no angle, and a bolt that relaxed after tightening still reads right on
  the wrench.  So every bolt is judged on peak torque, the angle turned after
  the snug point, and the residual torque 24 h later.

  Ten bolts out of seventy two fail for three different reasons.  The demo is
  about telling them apart, because the fix is different for each: re-torque,
  replace, or re-do the whole lot.

  Ported to Lazarus/FPC: the unit names lost their System. prefixes and the mode
  is pinned.  The scene is one LCG plus a Box-Muller transform over fixed
  constants, so the port reproduces the author's bolts exactly - the
  deterministic check compares bolt 28 between two runs for that reason.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math;

const
  AudBolts = 72;
  AudTarget = 120.0;   { Nm }
  AudTol = 12.0;       { +- window on the peak }
  AudAngleLo = 75.0;   { degrees after snug }
  AudAngleHi = 110.0;
  AudResidualMin = 0.80;

type
  TBolt = record
    Id: Integer;
    Torque: Double;
    Angle: Double;
    Residual: Double;
    Code: string;
    Note: string;
  end;

  TAuditScene = class
  private
    FBolts: array [0 .. AudBolts - 1] of TBolt;
    FReport: TStringList;
    FSeed: Cardinal;
    FReady: Boolean;
    FCount: array [0 .. 4] of Integer;   { ok, low, high, short, relaxed }
    FBad: Integer;
    FVerdict: string;
    FVerdictText: string;
    procedure Build;
    procedure Judge;
    procedure Compose;
    function NextRand: Double;
    function NextGauss: Double;
    function GetBolt(Index: Integer): TBolt;
    function CountOf(const ACode: string): Integer;
    function WorstBolt: Integer;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    property Bolt[Index: Integer]: TBolt read GetBolt;
    property Report: TStringList read FReport;
    property BadCount: Integer read FBad;
    property Verdict: string read FVerdict;
    property VerdictText: string read FVerdictText;
    function CodeCount(const ACode: string): Integer;
  end;

implementation

constructor TAuditScene.Create;
begin
  inherited Create;
  FReport := TStringList.Create;
  FSeed := 471112233;
  FReady := False;
end;

destructor TAuditScene.Destroy;
begin
  FReport.Free;
  inherited Destroy;
end;

function TAuditScene.NextRand: Double;
begin
  { the multiply is done in 64 bits and then truncated: 32 bit Cardinal
    arithmetic would overflow the intermediate on the way in }
  FSeed := Cardinal(Int64(FSeed) * 1103515245 + 12345);
  Result := (FSeed and $7FFFFFFF) / 2147483647.0;
end;

function TAuditScene.NextGauss: Double;
var
  U1, U2: Double;
begin
  U1 := Max(1E-9, NextRand);
  U2 := NextRand;
  Result := Sqrt(-2 * Ln(U1)) * Cos(2 * Pi * U2);
end;

procedure TAuditScene.Build;
var
  I: Integer;
  T, A, R: Double;
begin
  for I := 0 to AudBolts - 1 do
    begin
      T := AudTarget + 3.0 * NextGauss;
      A := 92 + 6.0 * NextGauss;
      R := T * (0.92 + 0.02 * NextGauss);
      FBolts[I].Note := '';
      case I of
        7, 33, 55:
          begin
            T := 103 + 3.0 * NextGauss;      { the wrench never reached the window }
            R := T * 0.93;
            FBolts[I].Note := 'run down on a dirty thread';
          end;
        19, 70:
          begin
            T := 139 + 3.0 * NextGauss;      { too much: the thread is yielding }
            A := A + 14;
            R := T * 0.86;
            FBolts[I].Note := 'over-torque, thread yield';
          end;
        28, 48, 63:
          begin
            A := 18 + 10 * NextRand;         { second hit on an already tight bolt }
            R := T * 0.95;
            FBolts[I].Note := 'hit twice, nothing left to turn';
          end;
        12, 41:
          begin
            R := T * (0.66 + 0.05 * NextRand);  { relaxed after the wrench left }
            FBolts[I].Note := 'gasket creep, lost clamp load';
          end;
      end;
      FBolts[I].Id := I + 1;
      FBolts[I].Torque := T;
      FBolts[I].Angle := Max(2, A);
      FBolts[I].Residual := R;
    end;
end;

procedure TAuditScene.Judge;
var
  I: Integer;
begin
  FBad := 0;
  for I := 0 to 4 do
    FCount[I] := 0;
  for I := 0 to AudBolts - 1 do
    with FBolts[I] do
      begin
        if Torque < AudTarget - AudTol then
          Code := 'LOW-TORQUE'
        else if Torque > AudTarget + AudTol then
          Code := 'HIGH-TORQUE'
        else if Angle < AudAngleLo then
          Code := 'SHORT-ANGLE'
        else if Residual < AudResidualMin * Torque then
          Code := 'RELAXED'
        else
          Code := 'OK';
        if Code = 'OK' then
          Inc(FCount[0])
        else
          begin
            Inc(FBad);
            if Code = 'LOW-TORQUE' then
              Inc(FCount[1])
            else if Code = 'HIGH-TORQUE' then
              Inc(FCount[2])
            else if Code = 'SHORT-ANGLE' then
              Inc(FCount[3])
            else
              Inc(FCount[4]);
          end;
      end;
  if (FCount[1] + FCount[3]) > 0 then
    begin
      FVerdict := 'REJECT LOT';
      FVerdictText := '有螺栓没真正夹紧（扭矩不够或者角度不够），这一批不能放行，' +
        '先按螺栓号把这 ' + IntToStr(FCount[1] + FCount[3]) + ' 颗挑出来重打';
    end
  else if FBad > 0 then
    begin
      FVerdict := 'REWORK';
      FVerdictText := '没有松的，但有超扭和松弛的，按标记换件或复紧后再测一轮';
    end
  else
    begin
      FVerdict := 'ACCEPT';
      FVerdictText := '三条判据全过，这一批可以放行';
    end;
end;

function TAuditScene.GetBolt(Index: Integer): TBolt;
begin
  Result := FBolts[Index];
end;

function TAuditScene.CountOf(const ACode: string): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to AudBolts - 1 do
    if FBolts[I].Code = ACode then
      Inc(Result);
end;

function TAuditScene.CodeCount(const ACode: string): Integer;
begin
  Result := CountOf(ACode);
end;

function TAuditScene.WorstBolt: Integer;
begin
  Result := 0;
end;

procedure TAuditScene.Compose;
var
  I: Integer;
begin
  FReport.Clear;
  FReport.Add(Format('471 torque audit  %d bolts  target %.0f Nm  window %.0f..%.0f  angle %.0f..%.0f deg  residual %.0f%%',
    [AudBolts, AudTarget, AudTarget - AudTol, AudTarget + AudTol, AudAngleLo, AudAngleHi, AudResidualMin * 100]));
  for I := 0 to AudBolts - 1 do
    with FBolts[I] do
      if Code <> 'OK' then
        FReport.Add(Format('bolt %02d  torque %6.1f  angle %5.1f  residual %6.1f  %-12s %s',
          [Id, Torque, Angle, Residual, Code, Note]));
  FReport.Add(Format('ok %d  low %d  high %d  short %d  relaxed %d  bad %d',
    [FCount[0], FCount[1], FCount[2], FCount[3], FCount[4], FBad]));
  FReport.Add(Format('verdict %s  (%s)', [FVerdict, FVerdictText]));
end;

procedure TAuditScene.Prepare;
begin
  if FReady then
    Exit;
  Build;
  Judge;
  Compose;
  FReady := True;
end;

end.
