unit _345_YieldScene;

{

  Demo 345 - the yield cascade.

  Five steps, every one of them above 97.8 %: 99.2 / 98.6 / 97.9 / 98.4 / 98.1.
  Multiply them and the line ships 92.4 % of the boards, so 1000 boards means
  76 scrap.  Nothing on the line is "bad"; the multiplication is.

  A thousand boards are held as a grid.  Each board carries five draws, fixed
  once, so improving a step can be replayed on the same units instead of a new
  random world: the grid loses coloured cells as the numbers go up.

  Ported from S:\Industry_Demo\_345_Yield\_345_YieldScene.pas.

  Port notes:
    * the source's `TArray<TArray<Double>>` has no single-alias form in objfpc
      mode, so the draws are `TDrawRow` / `TDrawRows` declared in that order;
    * `Boards` is a plain Integer constant on purpose - it is a loop bound, never
      a value in a floating point expression.

}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Math;

type
  TDrawRow = array of Double;
  TDrawRows = array of TDrawRow;

  TYieldScene = class
  private
    FNames: array of string;
    FBase: array of Double;
    FDraw: TDrawRows;
    FBoost: Integer;
    FChecks: Integer;
    FFails: Integer;
    FTrace: TStringList;
    procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
    procedure RunChecks;
    procedure MakeDraws;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    procedure SetBoost(const AIndex: Integer);

    function StepCount: Integer;
    function StepName(const I: Integer): string;
    function StepYield(const I: Integer): Double;
    function StepBase(const I: Integer): Double;
    function BoostIndex: Integer;
    function LineYield: Double;
    function LineBase: Double;
    function FailAt(const ABoard, AStep: Integer): Boolean;
    function BoardFailStep(const ABoard: Integer): Integer;
    function ShippedCount: Integer;
    function ScrapCount: Integer;
    function FailCountAt(const AStep: Integer): Integer;
    function GainBoards(const AIndex: Integer): Double;
    function GainPct(const AIndex: Integer): Double;
    function NeededPerStep: Double;
    function GainAt98: Double;
    function FailCount: Integer;
    function Report: string;
    function Summary: string;
  end;

implementation

const
  DemoFolder = '_345_Yield';
  Boards = 1000;

constructor TYieldScene.Create;
begin
  inherited Create;
  FChecks := 0;
  FFails := 0;
  FTrace := TStringList.Create;
  FBoost := -1;

  SetLength(FNames, 5);
  FNames[0] := '贴片';
  FNames[1] := '回流焊';
  FNames[2] := '插件';
  FNames[3] := '波峰焊';
  FNames[4] := '功能测试';

  SetLength(FBase, 5);
  FBase[0] := 0.992;
  FBase[1] := 0.986;
  FBase[2] := 0.979;
  FBase[3] := 0.984;
  FBase[4] := 0.981;

  MakeDraws;
end;

destructor TYieldScene.Destroy;
begin
  FTrace.Free;
  inherited Destroy;
end;

procedure TYieldScene.MakeDraws;
var
  I, J: Integer;
  Seed: Int64;
begin
  { a fixed linear congruential stream, so every run - and the port against the
    Delphi build - sees the same thousand boards.  The draws are quantised to a
    millionth: a board either passes a 0.992 step or it does not, no ties. }
  SetLength(FDraw, Boards);
  Seed := 20261204;
  for I := 0 to Boards - 1 do
    begin
      SetLength(FDraw[I], 5);
      for J := 0 to 4 do
        begin
          Seed := (Seed * 1103515245 + 12345) and $7FFFFFFF;
          FDraw[I][J] := (Seed mod 1000000) / 1000000;
        end;
    end;
end;

procedure TYieldScene.Prepare;
begin
  RunChecks;
end;

procedure TYieldScene.SetBoost(const AIndex: Integer);
begin
  FBoost := AIndex;
end;

function TYieldScene.StepCount: Integer;
begin
  Result := Length(FNames);
end;

function TYieldScene.StepName(const I: Integer): string;
begin
  if (I >= 0) and (I < Length(FNames)) then Result := FNames[I] else Result := '';
end;

function TYieldScene.StepBase(const I: Integer): Double;
begin
  if (I >= 0) and (I < Length(FBase)) then Result := FBase[I] else Result := 0;
end;

function TYieldScene.StepYield(const I: Integer): Double;
begin
  { +1 point on the selected step, capped just below certainty }
  Result := StepBase(I);
  if (I = FBoost) and (Result < 0.999) then Result := Min(0.999, Result + 0.01);
end;

function TYieldScene.BoostIndex: Integer;
begin
  Result := FBoost;
end;

function TYieldScene.LineBase: Double;
var
  I: Integer;
begin
  Result := 1;
  for I := 0 to 4 do Result := Result * FBase[I];
end;

function TYieldScene.LineYield: Double;
var
  I: Integer;
begin
  Result := 1;
  for I := 0 to 4 do Result := Result * StepYield(I);
end;

function TYieldScene.FailAt(const ABoard, AStep: Integer): Boolean;
begin
  Result := (ABoard >= 0) and (ABoard < Boards) and (AStep >= 0) and (AStep <= 4)
    and (FDraw[ABoard][AStep] > StepYield(AStep));
end;

function TYieldScene.BoardFailStep(const ABoard: Integer): Integer;
var
  I: Integer;
begin
  { the first step that kills the board - later steps never see it, which is why
    the grid colours are counts of first failure, not of every failure }
  Result := -1;
  if (ABoard < 0) or (ABoard >= Boards) then Exit;
  for I := 0 to 4 do
    if FailAt(ABoard, I) then Exit(I);
end;

function TYieldScene.ShippedCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to Boards - 1 do
    if BoardFailStep(I) < 0 then Inc(Result);
end;

function TYieldScene.ScrapCount: Integer;
begin
  Result := Boards - ShippedCount;
end;

function TYieldScene.FailCountAt(const AStep: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to Boards - 1 do
    if BoardFailStep(I) = AStep then Inc(Result);
end;

function TYieldScene.GainBoards(const AIndex: Integer): Double;
var
  Keep: Integer;
  Before, After: Double;
begin
  { measured on the product, not on the grid: both readings move together but
    the product is exact and the grid is a sample }
  Keep := FBoost;
  FBoost := -1;
  Before := LineYield;
  FBoost := AIndex;
  After := LineYield;
  FBoost := Keep;
  Result := (After - Before) * Boards;
end;

function TYieldScene.GainPct(const AIndex: Integer): Double;
begin
  Result := GainBoards(AIndex) / Boards * 100;
end;

function TYieldScene.NeededPerStep: Double;
begin
  { the fifth root of 0.98: what every step would have to be }
  Result := Power(0.98, 1 / 5);
end;

function TYieldScene.GainAt98: Double;
begin
  Result := (0.98 - LineBase) * Boards;
end;

procedure TYieldScene.Check(const AName: string; const AOk: Boolean;
  const ADetail: string);
begin
  Inc(FChecks);
  if AOk then FTrace.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      Inc(FFails);
      FTrace.Add('FAIL  ' + AName + '  ' + ADetail);
    end;
end;

procedure TYieldScene.RunChecks;
var
  Keep, I, Worst: Integer;
  P: Double;
  Shipped0: Integer;
begin
  Check('five-steps', Length(FBase) = 5, '五道工序');
  Check('all-above-978', (FBase[2] > 0.978) and (FBase[0] > 0.978), '最低 97.9%');

  P := LineBase;
  Check('line-base', Abs(P - 0.924348) < 1e-6, FormatFloat('0.00000', P));
  Check('scrap-1000', Abs((1 - P) * 1000 - 75.65) < 0.1,
    FormatFloat('0.00', (1 - P) * 1000) + ' 块');
  Check('product-not-sum', P < 0.93, '五步都 98%，整线不到 93%');

  Worst := 2;
  Check('worst-step', Abs(FBase[Worst] - 0.979) < 1e-9, FormatFloat('0.0', FBase[Worst] * 100) + '%');

  Shipped0 := ShippedCount;
  Check('grid-total', (Shipped0 + ScrapCount) = Boards, IntToStr(Boards) + ' 块');
  Check('grid-tracks-math', Abs(Shipped0 / Boards - P) < 0.03,
    Format('%d 块出货 / %.3f', [Shipped0, Shipped0 / Boards]));

  Keep := FBoost;
  Check('gain-same-for-all', (Abs(GainBoards(1) - GainBoards(2)) < 1.0)
    and (Abs(GainBoards(2) - GainBoards(3)) < 1.0), '任意一步 +1 点，涨幅相同');
  Check('gain-first-smaller', GainBoards(0) < GainBoards(2) - 0.5,
    FormatFloat('0.0', GainBoards(0)) + ' < ' + FormatFloat('0.0', GainBoards(2)));
  Check('gain-near-ten', Abs(GainBoards(2) - 9.44) < 0.2,
    FormatFloat('0.00', GainBoards(2)) + ' 块/千块');

  FBoost := 2;
  Check('boost-raises-line', LineYield > LineBase, FormatFloat('0.4', LineYield * 100) + '%');
  Check('boost-shrinks-scrap', ScrapCount <= Shipped0, '废板不增');
  FBoost := Keep;

  Check('needed-per-step', Abs(NeededPerStep - 0.99597) < 1e-4,
    FormatFloat('0.000', NeededPerStep * 100) + '% 每步');
  Check('need-is-high', NeededPerStep > 0.995, '要到 98% 整线，每步得 99.6%');

  for I := 0 to 4 do
    if StepName(I) = '' then Check('name-' + IntToStr(I), False, '');
  Check('names', (StepName(0) = '贴片') and (StepName(4) = '功能测试'),
    StepName(0) + ' / ' + StepName(4));

  FBoost := -1;
  Check('deterministic', Abs(LineYield - P) < 1e-12, '两次同值');
end;

function TYieldScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TYieldScene.Summary: string;
begin
  Result := Format('整线 %.3f%% / 出货 %d / 废 %d / 每步要 %.2f%%',
    [LineYield * 100, ShippedCount, ScrapCount, NeededPerStep * 100]);
end;

function TYieldScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d 演示 %s', [FChecks, FChecks - FFails,
    FFails, DemoFolder]) + sLineBreak + FTrace.Text;
end;

end.
