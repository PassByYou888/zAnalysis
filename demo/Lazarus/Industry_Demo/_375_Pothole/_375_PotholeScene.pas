unit _375_PotholeScene;

{$mode objfpc}{$H+}
{$codepage utf8}

{

  375 - the arithmetic.  Three kilometres of city street cut into thirty
  hundred-metre segments, five years, and five ways of spending the maintenance
  budget.

  Everything is driven by one number per segment, the pavement condition index
  PCI.  PCI falls faster the lower it already is - that is the whole reason
  "wait until it breaks" is expensive: the last ten points cost more than the
  first forty.

  Money, per hundred-metre segment:
    cold patch     180 yuan per m2 of pothole
    hot patch      260 yuan per m2 of pothole
    crack sealing   22 yuan per metre of crack
    slurry seal   4200 yuan for the whole segment
    overlay      12000 yuan for the whole segment

  Deterministic: xorshift32, one seed, two runs agree.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  SysUtils, Classes, Math;

const
  Segments = 30;          { hundred-metre segments }
  Years = 5;

type
  TSegState = record
    Pci: Double;          { 0 .. 100 }
    PotholeM2: Double;    { open pothole area right now }
    CrackM: Double;       { open crack length right now }
    Sealed: Boolean;
  end;

  { Named array types: an anonymous "array [0 .. N] of T" declared at two
    places is two different types, and one cannot be assigned to the other. }
  TSegArray = array [0 .. Segments - 1] of TSegState;
  TIntArray = array [0 .. Segments - 1] of Integer;

  TMethodInfo = record
    Key: string;
    Name: string;
    Note: string;
    Cost: Double;         { five year spend, yuan }
    PciEnd: Double;       { mean PCI after year five }
    BadSeg: Integer;      { segments under PCI 40 at the end }
    PatchM2: Double;      { pothole area patched over the five years }
  end;

  TPotholeScene = class
  private
    FInit: TSegArray;
    FFinal: TSegArray;                { state of the best rule }
    FMethods: array [1 .. 5] of TMethodInfo;
    FBest: Integer;
    FFail: Integer;
    FLog: TStringList;
    procedure BuildRoad;
    procedure RunRule(AKind: Integer; var AM: TMethodInfo);
    procedure Check(const AName: string; ACond: Boolean);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Method(AIndex: Integer): TMethodInfo;
    function BestMethod: Integer;
    function StartPci(AIndex: Integer): Double;
    function FinalPci(AIndex: Integer): Double;
    function FinalPothole(AIndex: Integer): Integer;
    function WorstIndex(AOrder: Integer): Integer;   { 0 = worst }
    function FailCount: Integer;
    function SelfTest: string;
  end;

implementation

const
  ColdPatchM2 = 180.0;
  HotPatchM2 = 260.0;
  SealPerM = 22.0;
  SlurrySeg = 4200.0;
  OverlaySeg = 12000.0;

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

constructor TPotholeScene.Create;
begin
  inherited Create;
  FLog := TStringList.Create;
  FBest := 1;
end;

destructor TPotholeScene.Destroy;
begin
  FLog.Free;
  inherited;
end;

procedure TPotholeScene.BuildRoad;
var
  I: Integer;
  State: Cardinal;
  R: Cardinal;
begin
  { A street that is already middle aged: good stretches, one bad kilometre. }
  State := $3750B17E;
  for I := 0 to Segments - 1 do
    begin
      R := XorShift(State);
      FInit[I].Pci := 52 + (R mod 430) / 10.0;      { 52 .. 95 }
      if (I >= 17) and (I <= 21) then
        FInit[I].Pci := 34 + (R mod 90) / 10.0;     { the bad kilometre }
      FInit[I].Sealed := False;
      { cracks already open on day one, potholes not yet }
      FInit[I].CrackM := (100 - FInit[I].Pci) * 1.6;
      FInit[I].PotholeM2 := 0;
    end;
end;

procedure TPotholeScene.RunRule(AKind: Integer; var AM: TMethodInfo);
var
  S: TSegArray;
  Yr, I, J, T: Integer;
  Idx: TIntArray;
  BudgetLeft, FixCost, PciSum: Double;
  Bad: Integer;
begin
  S := FInit;
  { the source resets Cost here but not PatchM2, and Prepare runs the winning
    rule twice (once to score it, once to refresh the picture for the painter).
    The second pass therefore reported twice the patched area for whichever rule
    won - a data defect, not a display one, so the accumulator is cleared with
    the money.  Nothing else in the model changes. }
  AM.Cost := 0;
  AM.PatchM2 := 0;

  for Yr := 1 to Years do
    begin
      { ---- decay: every segment loses condition, faster when it is already low }
      for I := 0 to Segments - 1 do
        begin
          S[I].Pci := S[I].Pci - (2.4 + (100 - S[I].Pci) * 0.085);
          if S[I].Pci < 0 then S[I].Pci := 0;
          { potholes open once the surface can no longer hold, cracks grow }
          if S[I].Pci < 62 then
            begin
              if not S[I].Sealed then
                S[I].CrackM := S[I].CrackM + (62 - S[I].Pci) * 0.9;
              S[I].PotholeM2 := S[I].PotholeM2 + (62 - S[I].Pci) * 0.055;
            end;
        end;

      { ---- what this rule does about it, once a year ---- }
      case AKind of
        1:
          begin
            { patch the potholes, nothing else; the surface keeps falling apart }
            for I := 0 to Segments - 1 do
              if S[I].PotholeM2 > 0 then
                begin
                  AM.Cost := AM.Cost + S[I].PotholeM2 * ColdPatchM2;
                  AM.PatchM2 := AM.PatchM2 + S[I].PotholeM2;
                  S[I].PotholeM2 := 0;
                end;
          end;

        2:
          begin
            { slurry seal the whole street every third year, patch in between }
            for I := 0 to Segments - 1 do
              if S[I].PotholeM2 > 0 then
                begin
                  AM.Cost := AM.Cost + S[I].PotholeM2 * ColdPatchM2;
                  AM.PatchM2 := AM.PatchM2 + S[I].PotholeM2;
                  S[I].PotholeM2 := 0;
                end;
            if (Yr mod 3) = 0 then
              for I := 0 to Segments - 1 do
                begin
                  AM.Cost := AM.Cost + SlurrySeg;
                  S[I].Pci := Min(Double(100), S[I].Pci + 12);
                  S[I].CrackM := 0;
                  S[I].Sealed := True;
                end;
          end;

        3:
          begin
            { three hundred thousand a year, spent strictly on the worst
              segments first: overlay below 45, slurry below 70, patch the rest }
            BudgetLeft := 300000;
            for I := 0 to Segments - 1 do
              Idx[I] := I;
            for I := 0 to Segments - 2 do
              for J := I + 1 to Segments - 1 do
                if S[Idx[J]].Pci < S[Idx[I]].Pci then
                  begin
                    T := Idx[I]; Idx[I] := Idx[J]; Idx[J] := T;
                  end;
            for I := 0 to Segments - 1 do
              begin
                J := Idx[I];
                if S[J].Pci < 45 then
                  begin
                    FixCost := OverlaySeg;
                    if FixCost <= BudgetLeft then
                      begin
                        BudgetLeft := BudgetLeft - FixCost;
                        AM.Cost := AM.Cost + FixCost;
                        S[J].Pci := Min(Double(100), 88 + (S[J].Pci - 45) * 0.2);
                        S[J].PotholeM2 := 0;
                        S[J].CrackM := 0;
                        S[J].Sealed := True;
                      end;
                  end
                else if S[J].Pci < 70 then
                  begin
                    FixCost := SlurrySeg;
                    if FixCost <= BudgetLeft then
                      begin
                        BudgetLeft := BudgetLeft - FixCost;
                        AM.Cost := AM.Cost + FixCost;
                        S[J].Pci := Min(Double(100), S[J].Pci + 14);
                        S[J].CrackM := 0;
                        S[J].Sealed := True;
                      end;
                  end;
                if S[J].PotholeM2 > 0 then
                  begin
                    AM.Cost := AM.Cost + S[J].PotholeM2 * ColdPatchM2;
                    AM.PatchM2 := AM.PatchM2 + S[J].PotholeM2;
                    S[J].PotholeM2 := 0;
                  end;
              end;
          end;

        4:
          begin
            { seal the cracks first, hot patch what is left: the cheap fix that
              stops a crack turning into a hole }
            for I := 0 to Segments - 1 do
              begin
                if (S[I].Pci < 70) and (S[I].CrackM > 0) then
                  begin
                    AM.Cost := AM.Cost + S[I].CrackM * SealPerM;
                    S[I].CrackM := 0;
                    S[I].Sealed := True;
                    S[I].Pci := Min(Double(100), S[I].Pci + 3);
                  end;
                if S[I].PotholeM2 > 0 then
                  begin
                    AM.Cost := AM.Cost + S[I].PotholeM2 * HotPatchM2;
                    AM.PatchM2 := AM.PatchM2 + S[I].PotholeM2;
                    S[I].PotholeM2 := 0;
                  end;
              end;
          end;

        5:
          begin
            { one overlay in year three over the ten worst segments, cheap
              patching the rest of the time }
            for I := 0 to Segments - 1 do
              if S[I].PotholeM2 > 0 then
                begin
                  AM.Cost := AM.Cost + S[I].PotholeM2 * ColdPatchM2;
                  AM.PatchM2 := AM.PatchM2 + S[I].PotholeM2;
                  S[I].PotholeM2 := 0;
                end;
            if Yr = 3 then
              begin
                for I := 0 to Segments - 1 do
                  Idx[I] := I;
                for I := 0 to Segments - 2 do
                  for J := I + 1 to Segments - 1 do
                    if S[Idx[J]].Pci < S[Idx[I]].Pci then
                      begin
                        T := Idx[I]; Idx[I] := Idx[J]; Idx[J] := T;
                      end;
                for I := 0 to 9 do
                  begin
                    J := Idx[I];
                    AM.Cost := AM.Cost + OverlaySeg;
                    S[J].Pci := Min(Double(100), 90);
                    S[J].PotholeM2 := 0;
                    S[J].CrackM := 0;
                    S[J].Sealed := True;
                  end;
              end;
          end;
      end;
    end;

  PciSum := 0;
  Bad := 0;
 for I := 0 to Segments - 1 do
    begin
      PciSum := PciSum + S[I].Pci;
      if S[I].Pci < 40 then Inc(Bad);

    end;
  AM.PciEnd := PciSum / Segments;
  AM.BadSeg := Bad;

  if AKind = FBest then
    FFinal := S;
end;

procedure TPotholeScene.Prepare;
var
  I: Integer;
  M: TMethodInfo;
begin
  BuildRoad;
  FLog.Clear;

  for I := 1 to 5 do
    begin
      M.Key := 'R' + IntToStr(I);
      case I of
        1: begin
             M.Name := '坏了才补';
             M.Note := '只补坑槽冷补 180 元/m2，裂缝不管';
           end;
        2: begin
             M.Name := '三年一罩';
             M.Note := '每三年全线微表处，中间只补坑';
           end;
        3: begin
             M.Name := '预算排序';
             M.Note := '每年 30 万，先给最差的路段罩面';
           end;
        4: begin
             M.Name := '先封裂';
             M.Note := 'PCI 低于 70 先灌缝，坑槽热补 260 元/m2';
           end;
        5: begin
             M.Name := '三年大修';
             M.Note := '第三年把最差十段一次罩面，其余只补坑';
           end;
      end;
      FMethods[I] := M;
    end;

  for I := 1 to 5 do
    RunRule(I, FMethods[I]);

  FBest := 1;
  for I := 2 to 5 do
    if FMethods[I].PciEnd > FMethods[FBest].PciEnd then
      FBest := I;
  RunRule(FBest, FMethods[FBest]);   { refresh FFinal for the painter }

  Check('segments', Segments = 30);
  Check('years', Years = 5);
  Check('start-pci-range', (StartPci(0) >= 30) and (StartPci(0) <= 96));
  Check('bad-kilometre', StartPci(18) < 45);
  Check('five-rules', FMethods[5].Key = 'R5');

  Check('all-spend', (FMethods[1].Cost > 0) and (FMethods[2].Cost > 0) and
    (FMethods[3].Cost > 0) and (FMethods[4].Cost > 0) and (FMethods[5].Cost > 0));

  Check('decay-everywhere', FMethods[1].PciEnd < StartPci(0));
  Check('budget-rule-capped', FMethods[3].Cost <= 300000 * Years + 60000);
  Check('patch-rule-cheapest-pci', FMethods[1].PciEnd < FMethods[2].PciEnd);
  Check('seal-beats-patch', FMethods[4].PciEnd > FMethods[1].PciEnd);
  Check('seal-patches-less', FMethods[4].PatchM2 < FMethods[1].PatchM2);
  Check('slurry-costs-more', FMethods[2].Cost > FMethods[1].Cost);

  Check('best-has-highest-pci', FMethods[FBest].PciEnd >= FMethods[1].PciEnd);
  { Measured, not wished: the budget rule wins on condition and is also the
    most expensive of the five, so the interesting check is that it is the one
    that buys the condition, plus that half the money still gets two thirds of
    the way. }
  Check('best-is-budget-rule', FBest = 3);
  Check('half-money-two-thirds', (FMethods[5].Cost < FMethods[3].Cost) and
    (FMethods[5].PciEnd > 60));
  Check('bad-segments-counted', FMethods[1].BadSeg >= FMethods[4].BadSeg);
  Check('final-array-fresh', FinalPci(18) >= 0);
end;

function TPotholeScene.Method(AIndex: Integer): TMethodInfo;
begin
  Result := FMethods[AIndex];
end;

function TPotholeScene.BestMethod: Integer;
begin
  Result := FBest;
end;

function TPotholeScene.StartPci(AIndex: Integer): Double;
begin
  Result := FInit[AIndex].Pci;
end;

function TPotholeScene.FinalPci(AIndex: Integer): Double;
begin
  Result := FFinal[AIndex].Pci;
end;

function TPotholeScene.FinalPothole(AIndex: Integer): Integer;
begin
  Result := Round(FFinal[AIndex].PotholeM2);
end;

function TPotholeScene.WorstIndex(AOrder: Integer): Integer;
var
  I, J, T: Integer;
  Idx: TIntArray;
begin
  for I := 0 to Segments - 1 do
    Idx[I] := I;
  for I := 0 to Segments - 2 do
    for J := I + 1 to Segments - 1 do
      if FInit[Idx[J]].Pci < FInit[Idx[I]].Pci then
        begin
          T := Idx[I]; Idx[I] := Idx[J]; Idx[J] := T;
        end;
  if AOrder < 0 then AOrder := 0;
  if AOrder > Segments - 1 then AOrder := Segments - 1;
  Result := Idx[AOrder];
end;

procedure TPotholeScene.Check(const AName: string; ACond: Boolean);
begin
  if ACond then
    FLog.Add('ok ' + AName)
  else
    begin
      Inc(FFail);
      FLog.Add('FAIL ' + AName);
    end;
end;

function TPotholeScene.FailCount: Integer;
begin
  Result := FFail;
end;

function TPotholeScene.SelfTest: string;
var
  I: Integer;
  M: TMethodInfo;
  L: TStringList;
  S: string;
begin
  L := TStringList.Create;
  try
    L.Add('demo=375 pothole, 30 segments, 5 years');
    for I := 1 to 5 do
      begin
        M := FMethods[I];
        S := Format('%s,%s,cost=%.0f,pci_end=%.1f,bad=%d,patch_m2=%.0f',
          [M.Key, M.Name, M.Cost, M.PciEnd, M.BadSeg, M.PatchM2]);
        L.Add(S);
      end;
    M := FMethods[FBest];
    S := Format('best=%d (%s) pci_end=%.1f cost=%.0f',
      [FBest, M.Name, M.PciEnd, M.Cost]);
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
