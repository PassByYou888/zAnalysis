unit _376_NetScene;

{$mode objfpc}{$H+}
{$codepage utf8}

{

  376 - the arithmetic.  Eighteen floors of scaffold, four faces, seventy-two
  safety-net panels, and five ways of deciding which of them to look at.

  A panel is either sound or torn.  An inspector who looks at a panel finds the
  tear 85 times in a hundred (97 with the tension gauge); a panel nobody looks
  at is found by gravity.  That is the whole trade: examination costs money per
  panel, a missed tear costs money per panel and a lot more of it.

  The risk is not flat up the building.  A tear on the third floor drops tools
  onto the pavement; a tear on the seventeenth drops them onto the net below.
  The model multiplies the cost of a miss by 1.4 low, 1.0 in the middle and 0.7
  high - the only place in this demo where a judgement enters.

  Deterministic: xorshift32, one seed, two runs agree.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  SysUtils, Classes, Math;

const
  Floors = 18;
  Faces = 4;
  Panels = Floors * Faces;      { seventy-two panels }

type
  TPanelState = record
    Floor: Integer;
    Face: Integer;
    Defects: Integer;           { 0 = sound, 1..3 = number of tears }
  end;

  TMethodInfo = record
    Key: string;
    Name: string;
    Note: string;
    Looked: Integer;            { panels examined }
    ExamCost: Double;           { yuan }
    Missed: Integer;            { torn panels nobody caught }
    MissCost: Double;           { expected, yuan }
    Total: Double;
  end;

  TNetScene = class
  private
    FPanels: array [0 .. Panels - 1] of TPanelState;
    FMethods: array [1 .. 5] of TMethodInfo;
    FBest: Integer;
    FFail: Integer;
    FLog: TStringList;
    FCardSeed: Cardinal;        { which panels are torn }
    FDieSeed: Cardinal;         { whether the eyes caught it }
    FSpotSeed: Cardinal;        { the random sampling }
    procedure BuildPanels;
    function  RiskFactor(AFloor: Integer): Double;
    function  TornCount: Integer;
    procedure RunRule(AKind: Integer; var AM: TMethodInfo);
    procedure Check(const AName: string; ACond: Boolean);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Method(AIndex: Integer): TMethodInfo;
    function BestMethod: Integer;
    function PanelAt(AFloor, AFace: Integer): TPanelState;   { floor 1..18 }
    function FaceName(AFace: Integer): string;
    function FailCount: Integer;
    function SelfTest: string;
  end;

implementation

const
  ExamPerPanel = 45.0;          { yuan per panel, man on the scaffold }
  GaugePerPanel = 30.0;         { extra for the tension gauge }
  MissBase = 900.0;             { yuan, expected cost of one missed tear }
  FindRate = 0.85;              { eyes }
  GaugeFindRate = 0.97;         { eyes plus gauge }

function XorShift(var AState: Cardinal): Cardinal;
var
  X: Cardinal;
begin
  X := AState;
  X := X xor (X shl 13);
  X := X xor (X shr 17);
  X := X xor (X shl 5);
  AState := X;
  Result := X;
end;

constructor TNetScene.Create;
begin
  inherited Create;
  FLog := TStringList.Create;
  FBest := 1;
  FCardSeed := $376CA4D5;
  FDieSeed := $376D1E00;
  FSpotSeed := $3765F070;
end;

destructor TNetScene.Destroy;
begin
  FLog.Free;
  inherited;
end;

procedure TNetScene.BuildPanels;
var
  F, C, I, Threshold, Roll: Integer;
begin
  { Tears are not evenly spread: the low floors take the knocks, the two end
    faces take the wind, and the middle of the building is comparatively quiet. }
  I := 0;
  for F := 1 to Floors do
    for C := 1 to Faces do
      begin
        FPanels[I].Floor := F;
        FPanels[I].Face := C;

        if F <= 3 then Threshold := 55
        else if F <= 8 then Threshold := 30
        else Threshold := 12;
        if (C = 1) or (C = Faces) then Inc(Threshold, 10);

        Roll := Integer(XorShift(FCardSeed) mod 100);
        if Roll < Threshold then
          FPanels[I].Defects := 1 + Integer(XorShift(FCardSeed) mod 3)
        else
          FPanels[I].Defects := 0;

        Inc(I);
      end;
end;

function TNetScene.RiskFactor(AFloor: Integer): Double;
begin
  if AFloor <= 3 then Result := 1.4
  else if AFloor <= 10 then Result := 1.0
  else Result := 0.7;
end;

function TNetScene.TornCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to Panels - 1 do
    if FPanels[I].Defects > 0 then Inc(Result);
end;

procedure TNetScene.RunRule(AKind: Integer; var AM: TMethodInfo);
var
  Look: array [0 .. Panels - 1] of Boolean;
  I, F, C, Seen, Pick: Integer;
  Rate, R: Double;
begin
  for I := 0 to Panels - 1 do
    Look[I] := False;

  Rate := FindRate;
  AM.Looked := 0;
  AM.ExamCost := 0;
  FDieSeed := $376D1E00;   { every rule faces the same inspector luck }

  case AKind of
    1: { every panel, eyes }
      for I := 0 to Panels - 1 do
        Look[I] := True;

    2: { only the six lowest floors - where the tools fall from }
      for I := 0 to Panels - 1 do
        if FPanels[I].Floor <= 6 then Look[I] := True;

    3: { a flat twenty per cent, chosen at random }
      begin
        Seen := 0;
        while Seen < Panels div 5 do
          begin
            Pick := Integer(XorShift(FSpotSeed) mod Panels);
            if not Look[Pick] then
              begin
                Look[Pick] := True;
                Inc(Seen);
              end;
          end;
      end;

    4: { risk weighted: the two end faces and the bottom six floors outright,
         plus one in ten of everything else }
      for I := 0 to Panels - 1 do
        begin
          F := FPanels[I].Floor;
          C := FPanels[I].Face;
          if (F <= 6) or (C = 1) or (C = Faces) then
            Look[I] := True
          else if (Integer(XorShift(FSpotSeed) mod 10) = 0) then
            Look[I] := True;
        end;

    5: { every panel, and the gauge on all of them }
      begin
        for I := 0 to Panels - 1 do
          Look[I] := True;
        Rate := GaugeFindRate;
      end;
  end;

  AM.Missed := 0;
  AM.MissCost := 0;
  for I := 0 to Panels - 1 do
    if Look[I] then
      begin
        Inc(AM.Looked);
        if AKind = 5 then
          AM.ExamCost := AM.ExamCost + ExamPerPanel + GaugePerPanel
        else
          AM.ExamCost := AM.ExamCost + ExamPerPanel;

        if FPanels[I].Defects > 0 then
          begin
            R := XorShift(FDieSeed) mod 1000 / 1000.0;
            if R >= Rate then
              begin
                Inc(AM.Missed);
                AM.MissCost := AM.MissCost + MissBase * RiskFactor(FPanels[I].Floor);
              end;
          end;
      end
    else if FPanels[I].Defects > 0 then
      begin
        Inc(AM.Missed);
        AM.MissCost := AM.MissCost + MissBase * RiskFactor(FPanels[I].Floor);
      end;

  AM.Total := AM.ExamCost + AM.MissCost;
end;

procedure TNetScene.Prepare;
var
  I: Integer;
  M: TMethodInfo;
begin
  BuildPanels;
  FLog.Clear;

  for I := 1 to 5 do
    begin
      M.Key := 'R' + IntToStr(I);
      case I of
        1: begin
             M.Name := '全网目检';
             M.Note := '72 片全看，眼睛找破口，85% 发现率';
           end;
        2: begin
             M.Name := '只查低六层';
             M.Note := '只看到第 6 层，上面那片交给运气';
           end;
        3: begin
             M.Name := '抽两成';
             M.Note := '随机抽 14 片，其余不看';
           end;
        4: begin
             M.Name := '按风险查';
             M.Note := '两个端面加密低六层全查，其余抽一成';
           end;
        5: begin
             M.Name := '全网＋张紧仪';
             M.Note := '72 片全看，加张紧仪，97% 发现率';
           end;
      end;
      FMethods[I] := M;
    end;

  for I := 1 to 5 do
    RunRule(I, FMethods[I]);

  FBest := 1;
  for I := 2 to 5 do
    if FMethods[I].Total < FMethods[FBest].Total then
      FBest := I;

  Check('floors', Floors = 18);
  Check('faces', Faces = 4);
  Check('panels', Panels = 72);
  Check('some-torn', (TornCount > 10) and (TornCount < 60));
  Check('five-rules', FMethods[5].Key = 'R5');

  Check('R1-looks-all', FMethods[1].Looked = Panels);
  Check('R2-looks-low', FMethods[2].Looked = 6 * Faces);
  Check('R3-looks-fifth', FMethods[3].Looked = Panels div 5);
  Check('R4-between', (FMethods[4].Looked > FMethods[3].Looked) and
    (FMethods[4].Looked < Panels));
  Check('R5-looks-all', FMethods[5].Looked = Panels);

  Check('R5-better-eyes', FMethods[5].Missed <= FMethods[1].Missed);
  Check('R1-beats-sampling', FMethods[1].Missed < FMethods[3].Missed);
  Check('risk-beats-flat', FMethods[4].Missed < FMethods[3].Missed);
  Check('gauge-costs-more', FMethods[5].ExamCost > FMethods[1].ExamCost);
  Check('best-is-cheapest-total', FMethods[FBest].Total <= FMethods[1].Total);
end;

function TNetScene.Method(AIndex: Integer): TMethodInfo;
begin
  Result := FMethods[AIndex];
end;

function TNetScene.BestMethod: Integer;
begin
  Result := FBest;
end;

function TNetScene.PanelAt(AFloor, AFace: Integer): TPanelState;
begin
  Result := FPanels[(AFloor - 1) * Faces + (AFace - 1)];
end;

function TNetScene.FaceName(AFace: Integer): string;
const
  Names: array [1 .. 4] of string = ('东', '南', '西', '北');
begin
  Result := Names[AFace];
end;

procedure TNetScene.Check(const AName: string; ACond: Boolean);
begin
  if ACond then
    FLog.Add('ok ' + AName)
  else
    begin
      Inc(FFail);
      FLog.Add('FAIL ' + AName);
    end;
end;

function TNetScene.FailCount: Integer;
begin
  Result := FFail;
end;

function TNetScene.SelfTest: string;
var
  I: Integer;
  M: TMethodInfo;
  L: TStringList;
  S: string;
begin
  L := TStringList.Create;
  try
    S := Format('demo=376 net, %d panels (%d x %d), torn=%d',
      [Panels, Floors, Faces, TornCount]);
    L.Add(S);
    for I := 1 to 5 do
      begin
        M := FMethods[I];
        S := Format('%s,%s,looked=%d,exam=%.0f,missed=%d,miss_cost=%.0f,total=%.0f',
          [M.Key, M.Name, M.Looked, M.ExamCost, M.Missed, M.MissCost, M.Total]);
        L.Add(S);
      end;
    M := FMethods[FBest];
    S := Format('best=%d (%s) total=%.0f missed=%d',
      [FBest, M.Name, M.Total, M.Missed]);
    L.Add(S);
    L.Add(Format('CHECKS=%d PASS=%d FAIL=%d', [FLog.Count, FLog.Count - FFail, FFail]));
    for I := 0 to FLog.Count - 1 do
      if Pos('FAIL', FLog[I]) = 1 then
        L.Add('DIAG ' + FLog[I]);
    Result := L.Text;
  finally
    L.Free;
  end;
end;

end.
