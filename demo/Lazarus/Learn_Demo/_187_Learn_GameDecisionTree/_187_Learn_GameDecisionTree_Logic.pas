unit _187_Learn_GameDecisionTree_Logic;

{$MODE DELPHI}{$H+}

{ Game AI decision tree demo.

  A small RTS squad simulator produces tactical observations.  A shallow CART
  tree learns a veteran's action policy (Attack / Flank / Defend / Retreat /
  Regroup).  At runtime the tree's leaf posterior is blended with a tactical
  utility model, then four policies are compared in a deterministic skirmish
  simulator.  The point is not to claim a production game AI; it is to make
  the statistical decision path visible. }

interface

uses
  LearnDemo.Canvas,
  SysUtils, Types, Math, Classes,
  Z.Core, Z.Learn.Type_LIB, Z.Learn.DecisionTree, Z.MemoryRaster,
  LearnDemo.Compat;

const
  GAME_FEATURE_COUNT = 8;
  GAME_ACTION_COUNT = 5;
  GAME_SAMPLE_COUNT = 1800;
  GAME_BATTLE_COUNT = 240;
  GAME_CHART_WIDTH = 940;
  GAME_CHART_HEIGHT = 680;

type
  TGameAction = (gaAttack, gaFlank, gaDefend, gaRetreat, gaRegroup);
  TGameFeatureArray = array[0..GAME_FEATURE_COUNT - 1] of Double;
  TGameProbArray = array[0..GAME_ACTION_COUNT - 1] of Double;

  TGameSample = record
    Features: TGameFeatureArray;
    LabelAction: TGameAction;
  end;
  TGameSamples = array of TGameSample;

  TGameUnit = record
    X, Y: Double;
    HP, Ammo, Cover: Double;
    Team: Integer;
    Alive: Boolean;
    Action: TGameAction;
    Selected: Boolean;
  end;

  TGameScene = record
    Units: array of TGameUnit;
    SelectedIndex: Integer;
    NearestEnemy: Integer;
    Turn: Integer;
    ObjectiveX, ObjectiveY: Double;
    Action: TGameAction;
    Confidence: Double;
  end;

  TGameModel = record
    OK: Boolean;
    Message: string;
    TrainCount: Integer;
    TestCount: Integer;
    TrainAccuracy: Double;
    Accuracy: Double;
    MacroF1: Double;
    BaselineAccuracy: Double;
    LogLoss: Double;
    Confusion: array[0..GAME_ACTION_COUNT - 1, 0..GAME_ACTION_COUNT - 1] of Integer;
    Tree: TDecisionTree;
    TreeNodes: Integer;
    TreeLeaves: Integer;
    TreeDepth: Integer;
    SelectedFeatures: TGameFeatureArray;
    SelectedAction: TGameAction;
    SelectedConfidence: Double;
    SelectedProbs: TGameProbArray;
    SelectedPath: TIntArray;
    SelectedUtilityAction: TGameAction;
    SelectedUtilityScore: Double;
    SelectedUtilityScores: TGameProbArray;
    SelectedText: string;
    Scene: TGameScene;
    WinTree: Integer;
    WinTreeArgmax: Integer;
    WinAggressive: Integer;
    WinRandom: Integer;
    RewardTree: Double;
    RewardTreeArgmax: Double;
    RewardAggressive: Double;
    RewardRandom: Double;
    BattleCount: Integer;
    FeatureImportance: TDoubleArray;
    TreeText: string;
  end;

const
  GAME_FEATURE_NAMES: array[0..GAME_FEATURE_COUNT - 1] of string =
    ('own_hp', 'enemy_hp', 'distance', 'enemy_count',
     'cover', 'ammo', 'objective', 'ally_support');

  GAME_ACTION_NAMES: array[0..GAME_ACTION_COUNT - 1] of string =
    ('Attack', 'Flank', 'Defend', 'Retreat', 'Regroup');

  GAME_ACTION_SHORT: array[0..GAME_ACTION_COUNT - 1] of string =
    ('Attack', 'Flank', 'Defend', 'Retreat', 'Regroup');

  GAME_FEATURE_SHORT: array[0..GAME_FEATURE_COUNT - 1] of string =
    ('HP', 'EHP', 'DIST', 'ENEMY', 'COVER', 'AMMO', 'OBJ', 'ALLY');

function GenerateGameSamples(const Count, Seed: Integer;
  out Samples: TGameSamples): Boolean;
function BuildGameModel(out Model: TGameModel): Boolean;
function BuildGameChart(const Model: TGameModel;
  const Width, Height: Integer): TLearnCanvas;
function BuildGameReport(const Model: TGameModel): string;
function BuildGameInputText(const Model: TGameModel): string;
{ Builds samples, fits the tree and renders the page.  The tree object is
  released here because the raster keeps no reference to it. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;
procedure FreeGameModel(var Model: TGameModel);
function ActionName(const A: TGameAction): string;

implementation

type
  TGamePolicy = (gpTreeUtility, gpTreeArgmax, gpAggressive, gpRandom);

  TGameBattleUnit = record
    HP, Ammo, Cover, Range: Double;
    Alive: Boolean;
  end;

  TNodeXY = record
    X, Y: Double;
  end;

function Rand01: Double;
begin
  Result := TMT19937.Random;
  if Result <= 0 then Result := 0.000001;
  if Result >= 1 then Result := 0.999999;
end;

function Clamp01(const V: Double): Double;
begin
  if V < 0 then Result := 0
  else if V > 1 then Result := 1
  else Result := V;
end;

function Signed(const V: Double; const Digits: Integer): string;
begin
  if V >= 0 then
    Result := '+' + FormatFloat('0.' + StringOfChar('0', Digits), V)
  else
    Result := FormatFloat('0.' + StringOfChar('0', Digits), V);
end;

function ActionName(const A: TGameAction): string;
begin
  Result := GAME_ACTION_NAMES[Ord(A)];
end;

function ShortFeatureName(const Index: Integer): string;
begin
  if (Index >= 0) and (Index < GAME_FEATURE_COUNT) then
    Result := GAME_FEATURE_SHORT[Index]
  else
    Result := 'F' + IntToStr(Index);
end;

function ActionColor(const A: TGameAction): TRColor;
begin
  case A of
    gaAttack: Result := RasterColor(214, 84, 96, 255);
    gaFlank: Result := RasterColor(230, 170, 76, 255);
    gaDefend: Result := RasterColor(84, 180, 120, 255);
    gaRetreat: Result := RasterColor(80, 145, 220, 255);
    gaRegroup: Result := RasterColor(120, 190, 190, 255);
  else
    Result := DemoMuted;
  end;
end;

function ActionIsDark(const A: TGameAction): Boolean;
begin
  Result := (A = gaFlank) or (A = gaDefend) or (A = gaRegroup);
end;

function SideColor(const Team: Integer): TRColor;
begin
  if Team = 0 then
    Result := RasterColor(72, 132, 220, 255)
  else
    Result := RasterColor(214, 84, 96, 255);
end;

function ExpertAction(const F: TGameFeatureArray): TGameAction;
begin
  if F[0] < 0.30 then
    Result := gaRetreat
  else if F[5] < 0.22 then
    Result := gaRegroup
  else if (F[1] < 0.45) and (F[2] < 6.5) then
    Result := gaAttack
  else if (F[4] > 0.48) and (F[2] > 3.0) then
    Result := gaFlank
  else if (F[3] >= 4) and (F[7] < 0.50) then
    Result := gaDefend
  else if F[2] > 8.0 then
    Result := gaFlank
  else
    Result := gaDefend;
end;

function TacticalUtility(const F: TGameFeatureArray;
  const A: TGameAction): Double;
begin
  case A of
    gaAttack:
      Result := 0.30 + 0.30 * F[5] + 0.15 * F[7] +
        0.12 * (1 - F[1]) - 0.10 * (F[3] / 5) - 0.06 * (F[2] / 12);
    gaFlank:
      Result := 0.24 + 0.30 * F[4] + 0.18 * (1 - F[1]) +
        0.10 * F[5] - 0.12 * (F[3] / 5);
    gaDefend:
      Result := 0.10 + 0.20 * F[6] + 0.14 * F[4] +
        0.08 * (1 - F[0]) + 0.05 * F[7];
    gaRetreat:
      Result := 0.06 + 0.42 * (1 - F[0]) + 0.18 * (F[3] / 5) +
        0.10 * (F[2] / 12);
    gaRegroup:
      Result := 0.08 + 0.38 * (1 - F[5]) + 0.12 * (1 - F[7]) +
        0.08 * (1 - F[0]);
  else
    Result := 0;
  end;
  Result := Clamp01(Result);
end;

function FeaturesFromFields(const OwnHP, TargetHP, Distance, EnemyCount,
  Cover, Ammo, Objective, AllySupport: Double): TGameFeatureArray;
begin
  Result[0] := Clamp01(OwnHP);
  Result[1] := Clamp01(TargetHP);
  Result[2] := Clamp01(Distance / 12.0) * 12.0;
  Result[3] := Clamp01(EnemyCount / 5.0) * 5.0;
  Result[4] := Clamp01(Cover);
  Result[5] := Clamp01(Ammo);
  Result[6] := Clamp01(Objective);
  Result[7] := Clamp01(AllySupport);
end;

function GenerateGameSamples(const Count, Seed: Integer;
  out Samples: TGameSamples): Boolean;
var
  I, NoiseAction: Integer;
  F: TGameFeatureArray;
begin
  SetLength(Samples, 0);
  Result := False;
  if Count <= 0 then Exit;
  TMT19937.SetSeed(Seed);
  SetLength(Samples, Count);
  for I := 0 to Count - 1 do
    begin
      F[0] := 0.12 + 0.84 * Rand01;
      F[1] := 0.10 + 0.86 * Rand01;
      F[2] := 1.0 + 11.0 * Rand01;
      F[3] := 1.0 + TMT19937.RandomRange(0, GAME_ACTION_COUNT);
      if F[3] > 5.0 then F[3] := 5.0;
      F[4] := Rand01;
      F[5] := 0.10 + 0.90 * Rand01;
      F[6] := Rand01;
      F[7] := Rand01;
      Samples[I].Features := F;
      Samples[I].LabelAction := ExpertAction(F);
      { The demonstrations are intentionally noisy.  The tree must learn a
        distribution, not memorize one deterministic script. }
      if Rand01 < 0.05 then
        begin
          NoiseAction := TMT19937.RandomRange(0, GAME_ACTION_COUNT);
          if NoiseAction >= GAME_ACTION_COUNT then
            NoiseAction := GAME_ACTION_COUNT - 1;
          Samples[I].LabelAction := TGameAction(NoiseAction);
        end;
    end;
  Result := True;
end;

procedure BuildScene(const F: TGameFeatureArray; const Tree: TDecisionTree;
  const AAction: TGameAction; const AConfidence: Double;
  out Scene: TGameScene);
var
  I, K, Pred: Integer;
  FF: TGameFeatureArray;
  Probs: TDoubleArray;
  Path: TIntArray;
begin
  Scene := Default(TGameScene);
  SetLength(Scene.Units, 12);
  Scene.SelectedIndex := 0;
  Scene.NearestEnemy := 6;
  Scene.Turn := 4;
  Scene.ObjectiveX := 0.52;
  Scene.ObjectiveY := 0.44;
  Scene.Action := AAction;
  Scene.Confidence := AConfidence;
  TMT19937.SetSeed(20261128);

  for I := 0 to 5 do
    begin
      if I = 0 then
        begin
          Scene.Units[I].X := 0.18;
          Scene.Units[I].Y := 0.78;
          Scene.Units[I].HP := F[0];
          Scene.Units[I].Ammo := F[5];
          Scene.Units[I].Cover := F[4];
          Scene.Units[I].Action := AAction;
          Scene.Units[I].Selected := True;
        end
      else
        begin
          Scene.Units[I].X := 0.08 + 0.22 * Rand01;
          Scene.Units[I].Y := 0.60 + 0.32 * Rand01;
          Scene.Units[I].HP := 0.50 + 0.45 * Rand01;
          Scene.Units[I].Ammo := 0.30 + 0.65 * Rand01;
          Scene.Units[I].Cover := Rand01;
          FF := FeaturesFromFields(Scene.Units[I].HP, F[1],
            2 + 9 * Rand01, 5, Scene.Units[I].Cover,
            Scene.Units[I].Ammo, Rand01, 0.70);
          Pred := Tree.Predict(FF, Probs, Path);
          Scene.Units[I].Action := TGameAction(Pred);
          Scene.Units[I].Selected := False;
        end;
      Scene.Units[I].Team := 0;
      Scene.Units[I].Alive := True;
    end;

  for I := 0 to 5 do
    begin
      K := 6 + I;
      if I = 0 then
        begin
          Scene.Units[K].X := 0.18 + 0.55 * (F[2] / 12.0);
          Scene.Units[K].Y := 0.78 - 0.35 * (F[2] / 12.0);
          Scene.Units[K].HP := F[1];
          Scene.Units[K].Ammo := 0.75;
          Scene.Units[K].Cover := 0.30 + 0.45 * Rand01;
        end
      else
        begin
          Scene.Units[K].X := 0.68 + 0.25 * Rand01;
          Scene.Units[K].Y := 0.16 + 0.32 * Rand01;
          Scene.Units[K].HP := 0.50 + 0.48 * Rand01;
          Scene.Units[K].Ammo := 0.70 + 0.30 * Rand01;
          Scene.Units[K].Cover := 0.20 + 0.65 * Rand01;
        end;
      Scene.Units[K].Team := 1;
      Scene.Units[K].Alive := True;
      Scene.Units[K].Action := gaAttack;
      Scene.Units[K].Selected := False;
    end;
end;

function PolicyAction(const Tree: TDecisionTree;
  const F: TGameFeatureArray; const Policy: TGamePolicy): TGameAction;
var
  Probs: TDoubleArray;
  Path: TIntArray;
  A, Best: Integer;
  BestScore, Score: Double;
begin
  if Policy = gpAggressive then Exit(gaAttack);
  if Policy = gpRandom then
    Exit(TGameAction(TMT19937.RandomRange(0, GAME_ACTION_COUNT)));

  Best := 0;
  Tree.Predict(F, Probs, Path);
  if Policy = gpTreeArgmax then
    begin
      for A := 1 to GAME_ACTION_COUNT - 1 do
        if Probs[A] > Probs[Best] then Best := A;
      Exit(TGameAction(Best));
    end;

  BestScore := -1.0E30;
  for A := 0 to GAME_ACTION_COUNT - 1 do
    begin
      Score := TacticalUtility(F, TGameAction(A)) + 0.30 * Probs[A];
      if Score > BestScore then
        begin
          BestScore := Score;
          Best := A;
        end;
    end;
  Result := TGameAction(Best);
end;

procedure DamageUnit(var U: TGameBattleUnit; const Amount: Double);
begin
  if not U.Alive then Exit;
  U.HP := U.HP - Amount;
  if U.HP <= 0.02 then
    begin
      U.HP := 0;
      U.Alive := False;
    end;
end;

function RunBattle(const Tree: TDecisionTree; const Policy: TGamePolicy;
  const Seed: Integer; out Reward: Double): Boolean;
var
  Blue, Red: array[0..4] of TGameBattleUnit;
  I, K, RoundNo, Target, AliveBlue, AliveRed: Integer;
  Guard: array[0..4] of Double;
  F: TGameFeatureArray;
  A: TGameAction;
  Dmg, BlueHP, RedHP, ObjPressure, RandTarget: Double;
begin
  TMT19937.SetSeed(Seed);
  for I := 0 to 4 do
    begin
      Blue[I].HP := 0.72 + 0.28 * Rand01;
      Blue[I].Ammo := 0.55 + 0.45 * Rand01;
      Blue[I].Cover := Rand01;
      Blue[I].Range := 3.0 + 8.0 * Rand01;
      Blue[I].Alive := True;
      Red[I].HP := 0.72 + 0.28 * Rand01;
      Red[I].Ammo := 0.80;
      Red[I].Cover := 0.15 + 0.55 * Rand01;
      Red[I].Range := 3.0 + 8.0 * Rand01;
      Red[I].Alive := True;
    end;

  for RoundNo := 1 to 8 do
    begin
      for I := 0 to 4 do Guard[I] := 0;

      AliveRed := 0;
      for K := 0 to 4 do if Red[K].Alive then Inc(AliveRed);
      AliveBlue := 0;
      for K := 0 to 4 do if Blue[K].Alive then Inc(AliveBlue);
      RedHP := 0;
      for K := 0 to 4 do if Red[K].Alive then RedHP := RedHP + Red[K].HP;
      BlueHP := 0;
      for K := 0 to 4 do if Blue[K].Alive then BlueHP := BlueHP + Blue[K].HP;
      ObjPressure := Clamp01(1.0 - BlueHP / Max(0.01, RedHP));

      for I := 0 to 4 do
        if Blue[I].Alive and (AliveRed > 0) then
          begin
            Target := -1;
            for K := 0 to 4 do
              if Red[K].Alive and ((Target < 0) or (Red[K].HP < Red[Target].HP)) then
                Target := K;
            F := FeaturesFromFields(Blue[I].HP, Red[Target].HP,
              Blue[I].Range, AliveRed, Blue[I].Cover, Blue[I].Ammo,
              ObjPressure, AliveBlue / 5.0);
            A := PolicyAction(Tree, F, Policy);
            case A of
              gaAttack:
                if Blue[I].Ammo >= 0.12 then
                  begin
                    Dmg := (0.065 + 0.045 * Rand01) *
                      (1.0 - 0.45 * Red[Target].Cover);
                    DamageUnit(Red[Target], Dmg);
                    Blue[I].Ammo := Max(0, Blue[I].Ammo - 0.12);
                  end;
              gaFlank:
                if Blue[I].Ammo >= 0.16 then
                  begin
                    Dmg := (0.085 + 0.055 * Rand01) *
                      (1.0 - 0.70 * Red[Target].Cover);
                    DamageUnit(Red[Target], Dmg);
                    Blue[I].Ammo := Max(0, Blue[I].Ammo - 0.16);
                  end;
              gaDefend:
                Guard[I] := 0.35;
              gaRetreat:
                begin
                  Guard[I] := 0.55;
                  Blue[I].HP := Min(1.0, Blue[I].HP + 0.012);
                end;
              gaRegroup:
                begin
                  Blue[I].Ammo := Min(1.0, Blue[I].Ammo + 0.24);
                  Blue[I].HP := Min(1.0, Blue[I].HP + 0.010);
                end;
            end;
          end;

      for I := 0 to 4 do
        if Red[I].Alive and (AliveBlue > 0) then
          begin
            RandTarget := Rand01;
            Target := Trunc(RandTarget * 5);
            if Target > 4 then Target := 4;
            K := 0;
            while (K < 5) and (not Blue[Target].Alive) do
              begin
                Target := (Target + 1) mod 5;
                Inc(K);
              end;
            if Blue[Target].Alive then
              begin
                Dmg := (0.060 + 0.050 * Rand01) *
                  (1.0 - 0.45 * Blue[Target].Cover) *
                  Max(0.0, 1.0 - Guard[Target]);
                DamageUnit(Blue[Target], Dmg);
              end;
          end;
    end;

  BlueHP := 0;
  RedHP := 0;
  for I := 0 to 4 do
    begin
      if Blue[I].Alive then BlueHP := BlueHP + Blue[I].HP;
      if Red[I].Alive then RedHP := RedHP + Red[I].HP;
    end;
  Reward := BlueHP - RedHP;
  Result := Reward > 0.01;
end;

procedure EvaluatePolicy(const Tree: TDecisionTree; const Policy: TGamePolicy;
  const Count: Integer; out Wins: Integer; out AvgReward: Double);
var
  I, W: Integer;
  Reward, Total: Double;
  Win: Boolean;
begin
  W := 0;
  Total := 0;
  for I := 0 to Count - 1 do
    begin
      Win := RunBattle(Tree, Policy, 20261200 + I, Reward);
      if Win then Inc(W);
      Total := Total + Reward;
    end;
  Wins := W;
  if Count > 0 then AvgReward := Total / Count else AvgReward := 0;
end;

function CountLeaves(const Tree: TDecisionTree; const NodeIndex: Integer): Integer;
var
  Nodes: TDecisionNodeArray;
begin
  Nodes := Tree.Nodes;
  if Nodes[NodeIndex].Feature < 0 then
    Result := 1
  else
    Result := CountLeaves(Tree, Nodes[NodeIndex].LeftChild) +
      CountLeaves(Tree, Nodes[NodeIndex].RightChild);
end;

procedure LayoutTree(const Tree: TDecisionTree; const NodeIndex, Depth: Integer;
  const Left, Right: Double; const TotalLeaves: Integer;
  var Slot: Integer; var Pos: array of TNodeXY);
var
  Nodes: TDecisionNodeArray;
begin
  Nodes := Tree.Nodes;
  Pos[NodeIndex].Y := 362 + Depth * 42;
  if Nodes[NodeIndex].Feature < 0 then
    begin
      Pos[NodeIndex].X := Left + (Slot + 0.5) * (Right - Left) / TotalLeaves;
      Inc(Slot);
    end
  else
    begin
      LayoutTree(Tree, Nodes[NodeIndex].LeftChild, Depth + 1,
        Left, Right, TotalLeaves, Slot, Pos);
      LayoutTree(Tree, Nodes[NodeIndex].RightChild, Depth + 1,
        Left, Right, TotalLeaves, Slot, Pos);
      Pos[NodeIndex].X := (Pos[Nodes[NodeIndex].LeftChild].X +
        Pos[Nodes[NodeIndex].RightChild].X) * 0.5;
    end;
end;

procedure DrawNodeBox(const R: TLearnCanvas; const X, Y, W, H: Integer;
  const Fill, Border: TRColor);
begin
  R.FillRect(X, Y, X + W, Y + H, Fill);
  R.LineF(X, Y, X + W, Y, Border, False);
  R.LineF(X + W, Y, X + W, Y + H, Border, False);
  R.LineF(X + W, Y + H, X, Y + H, Border, False);
  R.LineF(X, Y + H, X, Y, Border, False);
end;

function BuildGameChart(const Model: TGameModel;
  const Width, Height: Integer): TLearnCanvas;
const
  MAP_X = 38;
  MAP_Y = 148;
  MAP_W = 548;
  MAP_H = 150;
  TREE_X = 38;
  TREE_Y = 356;
  TREE_W = 544;
var
  I, J, K, NodeIdx, Slot, Leaves, X1, Y1, X2, Y2, W, H: Integer;
  LeafIdx, BarW: Integer;
  TextY: Double;
  Nodes: TDecisionNodeArray;
  Pos: array of TNodeXY;
  OnPath: array of Boolean;
  IsPath: Boolean;
  TextColor: TRColor;
  S: string;

  function MapX(const V: Double): Integer;
  begin
    Result := MAP_X + Round(V * MAP_W);
  end;

  function MapY(const V: Double): Integer;
  begin
    Result := MAP_Y + Round(V * MAP_H);
  end;

begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, DemoBg);
  DrawDemoHeader(Result,
    'Game AI decision tree - readable tactics, measurable outcomes',
    'A shallow CART tree makes squad intent inspectable; a utility layer keeps it honest.',
    'Tactical features -> Gini split -> leaf posterior -> utility blend -> skirmish simulation.',
    DemoAccentAmber);

  Result.FillRect(24, 108, 600, 318, DemoPanel);
  Result.DrawText('TACTICAL SNAPSHOT  /  Alpha squad, turn 4', 38, 116, 10, DemoText);
  Result.DrawText('FINAL: ' + ActionName(Model.Scene.Action), 492, 116, 9,
    ActionColor(Model.Scene.Action));
  Result.DrawText('tree: ' + ActionName(Model.SelectedAction) + ' p=' +
    FormatFloat('0.00', Model.SelectedConfidence) + '  ->  utility order: ' +
    ActionName(Model.SelectedUtilityAction) + '  score=' +
    FormatFloat('0.00', Model.SelectedUtilityScore), 38, 127, 9, DemoAccentAmber);

  Result.FillRect(MAP_X, MAP_Y, MAP_X + MAP_W, MAP_Y + MAP_H,
    RasterColor(24, 31, 43, 255));
  for I := 1 to 7 do
    Result.LineF(MAP_X + I * MAP_W / 8, MAP_Y,
      MAP_X + I * MAP_W / 8, MAP_Y + MAP_H, DemoGrid, False);
  for I := 1 to 4 do
    Result.LineF(MAP_X, MAP_Y + I * MAP_H / 5,
      MAP_X + MAP_W, MAP_Y + I * MAP_H / 5, DemoGrid, False);

  { Terrain patches: forest, hill, and a shallow river. }
  Result.FillRect(MapX(0.08), MapY(0.18), MapX(0.22), MapY(0.38),
    RasterColor(34, 66, 52, 255));
  Result.FillRect(MapX(0.68), MapY(0.34), MapX(0.84), MapY(0.52),
    RasterColor(70, 57, 35, 255));
  Result.FillRect(MapX(0.40), MapY(0.04), MapX(0.43), MapY(0.96),
    RasterColor(28, 48, 76, 255));

  { Objective flag. }
  X1 := MapX(Model.Scene.ObjectiveX);
  Y1 := MapY(Model.Scene.ObjectiveY);
  Result.LineF(X1, Y1, X1, Y1 - 18, DemoAccentAmber, False);
  Result.LineF(X1, Y1 - 18, X1 + 12, Y1 - 13, DemoAccentAmber, False);
  Result.LineF(X1 + 12, Y1 - 13, X1, Y1 - 8, DemoAccentAmber, False);
  Result.DrawText('OBJ', X1 + 15, Y1 - 18, 8, DemoAccentAmber);

  { Selected unit's line to the nearest hostile. }
  if Model.Scene.NearestEnemy < Length(Model.Scene.Units) then
    begin
      X1 := MapX(Model.Scene.Units[Model.Scene.SelectedIndex].X);
      Y1 := MapY(Model.Scene.Units[Model.Scene.SelectedIndex].Y);
      X2 := MapX(Model.Scene.Units[Model.Scene.NearestEnemy].X);
      Y2 := MapY(Model.Scene.Units[Model.Scene.NearestEnemy].Y);
      Result.LineF(X1, Y1, X2, Y2, DemoAccentAmber, False);
      Result.DrawText(FormatFloat('0.0', Model.SelectedFeatures[2]) + 'm',
        (X1 + X2) div 2 + 4, (Y1 + Y2) div 2 - 10, 8, DemoAccentAmber);
    end;

  for I := 0 to High(Model.Scene.Units) do
    if Model.Scene.Units[I].Alive then
      begin
        X1 := MapX(Model.Scene.Units[I].X);
        Y1 := MapY(Model.Scene.Units[I].Y);
        if Model.Scene.Units[I].Team = 0 then
          begin
            Result.FillRect(X1 - 5, Y1 - 5, X1 + 5, Y1 + 5, SideColor(0));
            Result.FillRect(X1 - 5, Y1 - 5, X1 - 2, Y1 + 5, ActionColor(Model.Scene.Units[I].Action));
          end
        else
          begin
            Result.LineF(X1, Y1 - 6, X1 + 6, Y1, SideColor(1), False);
            Result.LineF(X1 + 6, Y1, X1, Y1 + 6, SideColor(1), False);
            Result.LineF(X1, Y1 + 6, X1 - 6, Y1, SideColor(1), False);
            Result.LineF(X1 - 6, Y1, X1, Y1 - 6, SideColor(1), False);
          end;
        { HP bar above the unit. }
        Result.FillRect(X1 - 8, Y1 - 12, X1 + 8, Y1 - 10, DemoGrid);
        Result.FillRect(X1 - 8, Y1 - 12,
          X1 - 8 + Round(16 * Model.Scene.Units[I].HP), Y1 - 10,
          ActionColor(Model.Scene.Units[I].Action));
        if Model.Scene.Units[I].Selected then
          begin
            Result.LineF(X1 - 9, Y1 - 9, X1 + 9, Y1 - 9, DemoAccentAmber, False);
            Result.LineF(X1 + 9, Y1 - 9, X1 + 9, Y1 + 9, DemoAccentAmber, False);
            Result.LineF(X1 + 9, Y1 + 9, X1 - 9, Y1 + 9, DemoAccentAmber, False);
            Result.LineF(X1 - 9, Y1 + 9, X1 - 9, Y1 - 9, DemoAccentAmber, False);
          end;
      end;

  Result.DrawText('BLUE = friendly    RED = hostile    AMBER = selected    action strip = AI pick',
    38, 302, 8, DemoMuted);

  Result.FillRect(24, 328, 600, 574, DemoPanel);
  Result.DrawText('CART POLICY TREE  /  orange path = selected unit', 38, 334, 10, DemoText);
  Result.DrawText('node: feature split + Gini    leaf: action probability',
    38, 348, 8, DemoMuted);
  if (Model.Tree <> nil) and (Model.Tree.NodeCount > 0) then
    begin
      Nodes := Model.Tree.Nodes;
      SetLength(Pos, Length(Nodes));
      SetLength(OnPath, Length(Nodes));
      for I := 0 to High(OnPath) do OnPath[I] := False;
      for I := 0 to High(Model.SelectedPath) do
        if (Model.SelectedPath[I] >= 0) and (Model.SelectedPath[I] < Length(OnPath)) then
          OnPath[Model.SelectedPath[I]] := True;

      Leaves := CountLeaves(Model.Tree, 0);
      if Leaves < 1 then Leaves := 1;
      Slot := 0;
      LayoutTree(Model.Tree, 0, 0, TREE_X + 16, TREE_X + TREE_W - 16,
        Leaves, Slot, Pos);

      { Edges first, so node boxes cover their ends. }
      for I := 0 to High(Nodes) do
        if Nodes[I].Feature >= 0 then
          begin
            K := Nodes[I].LeftChild;
            if K >= 0 then
              begin
                IsPath := OnPath[I] and OnPath[K];
                if IsPath then
                  Result.LineF(Pos[I].X, Pos[I].Y + 26, Pos[K].X, Pos[K].Y,
                    DemoAccentAmber, False)
                else
                  Result.LineF(Pos[I].X, Pos[I].Y + 26, Pos[K].X, Pos[K].Y,
                    DemoGrid, False);
              end;
            K := Nodes[I].RightChild;
            if K >= 0 then
              begin
                IsPath := OnPath[I] and OnPath[K];
                if IsPath then
                  Result.LineF(Pos[I].X, Pos[I].Y + 26, Pos[K].X, Pos[K].Y,
                    DemoAccentAmber, False)
                else
                  Result.LineF(Pos[I].X, Pos[I].Y + 26, Pos[K].X, Pos[K].Y,
                    DemoGrid, False);
              end;
          end;

      for I := 0 to High(Nodes) do
        begin
          NodeIdx := I;
          IsPath := OnPath[I];
          if Nodes[I].Feature >= 0 then
            begin
              W := 112;
              H := 26;
              X1 := Round(Pos[I].X) - W div 2;
              Y1 := Round(Pos[I].Y);
              if IsPath then
                DrawNodeBox(Result, X1, Y1, W, H, DemoAccentAmber, DemoAccentAmber)
              else
                DrawNodeBox(Result, X1, Y1, W, H, DemoPanelAlt, DemoGrid);
              if IsPath then TextColor := DemoBg else TextColor := DemoText;
              S := ShortFeatureName(Nodes[I].Feature) + ' < ' +
                FormatFloat('0.00', Nodes[I].Threshold);
              Result.DrawText(S, X1 + 5, Y1 + 3, 9, TextColor);
              Result.DrawText('n=' + IntToStr(Nodes[I].SampleCount) +
                ' g=' + FormatFloat('0.00', Nodes[I].Impurity),
                X1 + 5, Y1 + 14, 7, TextColor);
            end
          else
            begin
              W := 72;
              H := 26;
              X1 := Round(Pos[I].X) - W div 2;
              Y1 := Round(Pos[I].Y);
              K := 0;
              for J := 1 to GAME_ACTION_COUNT - 1 do
                if Nodes[I].Counts[J] > Nodes[I].Counts[K] then K := J;
              if IsPath then
                DrawNodeBox(Result, X1, Y1, W, H, ActionColor(TGameAction(K)),
                  DemoAccentAmber)
              else
                DrawNodeBox(Result, X1, Y1, W, H, ActionColor(TGameAction(K)),
                  ActionColor(TGameAction(K)));
              if ActionIsDark(TGameAction(K)) then TextColor := DemoBg
              else TextColor := DemoText;
              Result.DrawText(GAME_ACTION_SHORT[K], X1 + 5, Y1 + 3, 9, TextColor);
              Result.DrawText('p=' + FormatFloat('0.00',
                Nodes[I].Counts[K] / Max(1, Nodes[I].SampleCount)) +
                ' n=' + IntToStr(Nodes[I].SampleCount),
                X1 + 5, Y1 + 14, 7, TextColor);
            end;
        end;

      Result.DrawText('Gini impurity is the split criterion. Leaf counts become action probabilities.',
        38, 560, 8, DemoMuted);
    end;

  Result.FillRect(620, 104, 920, 566, DemoPanel);
  Result.FillRect(620, 104, 920, 107, DemoAccentAmber);
  Result.DrawText('DECISION READOUT  /  one held-out state', 636, 116, 9, DemoAccentAmber);

  LeafIdx := 0;
  if Length(Model.SelectedPath) > 0 then
    LeafIdx := Model.SelectedPath[High(Model.SelectedPath)];

  if (Model.Tree <> nil) and (LeafIdx < Model.Tree.NodeCount) then
    begin
      Nodes := Model.Tree.Nodes;
      Result.DrawText(Format('leaf n=%d   gini=%.3f',
        [Nodes[LeafIdx].SampleCount, Nodes[LeafIdx].Impurity]),
        636, 134, 8, DemoMuted);
    end
  else
    Nodes := nil;

  Result.DrawText('P(action | state)  from leaf class counts', 636, 150, 8, DemoMuted);
  for I := 0 to GAME_ACTION_COUNT - 1 do
    begin
      Y1 := 164 + I * 21;
      Result.DrawText(GAME_ACTION_SHORT[I], 636, Y1, 8, DemoText);
      Result.FillRect(694, Y1 + 2, 846, Y1 + 11, DemoPanelAlt);
      BarW := Round(152 * Clamp01(Model.SelectedProbs[I]));
      if BarW > 0 then
        Result.FillRect(694, Y1 + 2, 694 + BarW, Y1 + 11,
          ActionColor(TGameAction(I)));
      Result.DrawText(FmtPct(Model.SelectedProbs[I], 1), 852, Y1, 8, DemoText);
    end;

  Result.DrawText('TREE ARGMAX', 636, 274, 8, DemoMuted);
  Result.DrawText(ActionName(Model.SelectedAction) + '  ' +
    FmtPct(Model.SelectedConfidence, 1), 740, 270, 11,
    ActionColor(Model.SelectedAction));

  Result.DrawText('UTILITY BLEND  /  payoff + 0.30 x posterior', 636, 292, 8, DemoMuted);
  for I := 0 to GAME_ACTION_COUNT - 1 do
    begin
      Y1 := 306 + I * 19;
      if TGameAction(I) = Model.SelectedUtilityAction then
        begin
          Result.FillRect(630, Y1 - 2, 910, Y1 + 13, DemoPanelAlt);
          Result.FillRect(630, Y1 - 2, 633, Y1 + 13, DemoAccentAmber);
        end;
      Result.DrawText(GAME_ACTION_SHORT[I], 636, Y1, 8, DemoText);
      Result.FillRect(694, Y1 + 2, 786, Y1 + 10, DemoPanelAlt);
      BarW := Round(92 * Clamp01(Model.SelectedUtilityScores[I]));
      if BarW > 0 then
        Result.FillRect(694, Y1 + 2, 694 + BarW, Y1 + 10,
          ActionColor(TGameAction(I)));
      Result.DrawText(FmtNum(Model.SelectedUtilityScores[I], 2), 792, Y1, 8, DemoText);
    end;

  Result.FillRect(630, 404, 910, 438, DemoPanelAlt);
  Result.DrawText('FINAL ORDER', 636, 408, 8, DemoAccentAmber);
  Result.DrawText(ActionName(Model.SelectedUtilityAction), 636, 418, 17,
    ActionColor(Model.SelectedUtilityAction));
  Result.DrawText('score ' + FmtNum(Model.SelectedUtilityScore, 3),
    790, 422, 9, DemoText);

  Result.DrawText('Leaf = statistical memory.', 636, 450, 8, DemoText);
  Result.DrawText('Utility layer = tactical judgment.', 636, 462, 8, DemoText);
  Result.DrawText('Tree: p(action | state).', 636, 478, 9, DemoText);
  Result.DrawText('Order: p + payoff + risk.', 636, 492, 9, DemoAccentAmber);
  Result.DrawText('A confident leaf is still not an order.', 636, 508, 8, DemoMuted);

  Result.DrawText('Gini -> posterior -> utility -> skirmish', 636, 530, 8,
    DemoAccentAmber);
  TextY := 544;
  { Port note: the readout panel is only 284 px wide (636..920).  The original
    budget of 44 characters let this sentence run out of the panel and off the
    canvas, so the budget is tightened to 33 - the wrap then produces two lines
    that both end inside the panel. }
  DrawWrappedText(Result,
    'Synthetic demonstrations and hand-tuned weights: a teaching model, not a shipped bot.',
    636, TextY, 8, 33, DemoMuted);

  DrawKpiRow(Result, 20, 580, 580, 62,
    ['HOLDOUT ACC', 'MACRO F1', 'SKIRMISH WIN', 'UTILITY SWING'],
    [FmtPct(Model.Accuracy, 1), FormatFloat('0.000', Model.MacroF1),
     FmtPct(Model.WinTree / Max(1, Model.BattleCount), 1),
     Signed(Model.RewardTree - Model.RewardAggressive, 3)],
    ['vs majority ' + FmtPct(Model.BaselineAccuracy, 1), '5 action classes',
     IntToStr(Model.BattleCount) + ' mock battles', 'tree vs aggressive'],
    DemoAccentAmber);

  DrawDemoFooter(Result,
    'Synthetic tactical samples; utility weights and win thresholds are design choices.');
end;

function BuildGameModel(out Model: TGameModel): Boolean;
var
  Samples: TGameSamples;
  TrainX, TestX: TDoubleMatrix;
  TrainY, TestY: TIntArray;
  I, J, C, TI, VI, Pred, TP, ColSum, RowSum, N: Integer;
  Probs: TDoubleArray;
  Path: TIntArray;
  Config: TDecisionTreeConfig;
  Score, BestScore, P: Double;
  SelScore, UtilBest: Double;
  UtilPick: TGameAction;
  UF: TGameFeatureArray;
  SelectedFound: Boolean;
begin
  Model := Default(TGameModel);
  Model.Message := '';
  Result := False;
  if not GenerateGameSamples(GAME_SAMPLE_COUNT, 20261127, Samples) then
    begin
      Model.Message := 'sample generation failed';
      Exit;
    end;

  Model.TrainCount := GAME_SAMPLE_COUNT - GAME_SAMPLE_COUNT div 4;
  Model.TestCount := GAME_SAMPLE_COUNT div 4;
  SetLength(TrainX, Model.TrainCount);
  SetLength(TrainY, Model.TrainCount);
  SetLength(TestX, Model.TestCount);
  SetLength(TestY, Model.TestCount);
  TI := 0;
  VI := 0;
  for I := 0 to GAME_SAMPLE_COUNT - 1 do
    begin
      if I mod 4 = 0 then
        begin
          SetLength(TestX[VI], GAME_FEATURE_COUNT);
          for J := 0 to GAME_FEATURE_COUNT - 1 do
            TestX[VI][J] := Samples[I].Features[J];
          TestY[VI] := Ord(Samples[I].LabelAction);
          Inc(VI);
        end
      else
        begin
          SetLength(TrainX[TI], GAME_FEATURE_COUNT);
          for J := 0 to GAME_FEATURE_COUNT - 1 do
            TrainX[TI][J] := Samples[I].Features[J];
          TrainY[TI] := Ord(Samples[I].LabelAction);
          Inc(TI);
        end;
    end;

  Config := DefaultDecisionTreeConfig;
  Config.MaxDepth := 4;
  Config.MinSamplesLeaf := 30;
  Config.MinGain := 0.002;
  Config.Seed := 20261127;
  Model.Tree := TDecisionTree.Create(Config, GAME_FEATURE_NAMES, GAME_ACTION_COUNT);
  Model.Tree.Fit(TrainX, TrainY);
  if not Model.Tree.Fitted then
    begin
      Model.Message := Format('tree fit failed: train=%d rowlen=%d label0=%d features=%d',
        [Model.TrainCount, Length(TrainX[0]), TrainY[0], GAME_FEATURE_COUNT]);
      FreeGameModel(Model);
      Exit;
    end;

  Model.TreeNodes := Model.Tree.NodeCount;
  Model.TreeLeaves := Model.Tree.LeafCount;
  Model.TreeDepth := Model.Tree.TreeDepth;
  Model.FeatureImportance := Model.Tree.FeatureImportance;

  FillChar(Model.Confusion, SizeOf(Model.Confusion), 0);
  for I := 0 to Model.TestCount - 1 do
    begin
      Pred := Model.Tree.Predict(TestX[I], Probs, Path);
      if Pred >= 0 then
        Inc(Model.Confusion[TestY[I], Pred]);
    end;
  Model.Accuracy := 0;
  for I := 0 to Model.TestCount - 1 do
    begin
      Pred := Model.Tree.PredictClass(TestX[I]);
      if Pred = TestY[I] then Model.Accuracy := Model.Accuracy + 1;
    end;
  Model.Accuracy := Model.Accuracy / Max(1, Model.TestCount);

  Model.LogLoss := 0;
  for I := 0 to Model.TestCount - 1 do
    begin
      Model.Tree.Predict(TestX[I], Probs, Path);
      P := Probs[TestY[I]];
      if P < 1.0E-9 then P := 1.0E-9;
      Model.LogLoss := Model.LogLoss - Ln(P);
    end;
  Model.LogLoss := Model.LogLoss / Max(1, Model.TestCount);

  Model.TrainAccuracy := 0;
  for I := 0 to Model.TrainCount - 1 do
    if Model.Tree.PredictClass(TrainX[I]) = TrainY[I] then
      Model.TrainAccuracy := Model.TrainAccuracy + 1;
  Model.TrainAccuracy := Model.TrainAccuracy / Max(1, Model.TrainCount);

  N := 0;
  for C := 0 to GAME_ACTION_COUNT - 1 do
    for I := 0 to GAME_ACTION_COUNT - 1 do
      N := N + Model.Confusion[C, I];

  for C := 0 to GAME_ACTION_COUNT - 1 do
    begin
      TP := Model.Confusion[C, C];
      ColSum := 0;
      RowSum := 0;
      for I := 0 to GAME_ACTION_COUNT - 1 do
        begin
          ColSum := ColSum + Model.Confusion[I, C];
          RowSum := RowSum + Model.Confusion[C, I];
        end;
      if (ColSum > 0) and (RowSum > 0) and (TP > 0) then
        Score := 2.0 * TP / (ColSum + RowSum)
      else
        Score := 0;
      Model.MacroF1 := Model.MacroF1 + Score;
    end;
  Model.MacroF1 := Model.MacroF1 / GAME_ACTION_COUNT;

  Model.BaselineAccuracy := 0;
  for C := 0 to GAME_ACTION_COUNT - 1 do
    begin
      J := 0;
      for I := 0 to GAME_ACTION_COUNT - 1 do
        J := J + Model.Confusion[C, I];
      if J / Max(1, N) > Model.BaselineAccuracy then
        Model.BaselineAccuracy := J / Max(1, N);
    end;

  { Pick a representative test observation: deep enough to draw a path,
    reasonably confident, and not the trivial "always attack" branch. }
  BestScore := -1.0E30;
  SelectedFound := False;
  for I := 0 to Model.TestCount - 1 do
    begin
      Pred := Model.Tree.Predict(TestX[I], Probs, Path);
      if (Length(Path) < 3) or (Probs[Pred] < 0.35) or (Probs[Pred] > 0.92) then
        Continue;
      Score := Length(Path) * 1.0 + Probs[Pred];
      if Pred <> Ord(gaAttack) then Score := Score + 0.35;
      if (TestX[I][2] >= 3.5) and (TestX[I][2] <= 9.5) then Score := Score + 0.20;
      SelScore := Score;

      { Prefer a state where the utility layer actually changes the tree's
        argmax; that disagreement is the clearest visual lesson. }
      UtilBest := -1.0E30;
      UtilPick := TGameAction(Pred);
      for J := 0 to GAME_FEATURE_COUNT - 1 do
        UF[J] := TestX[I][J];
      for J := 0 to GAME_ACTION_COUNT - 1 do
        begin
          Score := TacticalUtility(UF, TGameAction(J)) + 0.30 * Probs[J];
          if Score > UtilBest then
            begin
              UtilBest := Score;
              UtilPick := TGameAction(J);
            end;
        end;
      if UtilPick <> TGameAction(Pred) then SelScore := SelScore + 0.80;

      if SelScore > BestScore then
        begin
          BestScore := SelScore;
          SelectedFound := True;
          Model.SelectedAction := TGameAction(Pred);
          Model.SelectedConfidence := Probs[Pred];
          Model.SelectedPath := Path;
          for J := 0 to GAME_FEATURE_COUNT - 1 do
            Model.SelectedFeatures[J] := TestX[I][J];
          for J := 0 to GAME_ACTION_COUNT - 1 do
            Model.SelectedProbs[J] := Probs[J];
        end;
    end;
  if not SelectedFound then
    begin
      Model.SelectedAction := TGameAction(Model.Tree.PredictClass(TestX[0]));
      Model.SelectedConfidence := 0;
      for J := 0 to GAME_FEATURE_COUNT - 1 do
        Model.SelectedFeatures[J] := TestX[0][J];
    end;

  { The tree's posterior is only the first half of the order.  Expected payoff
    and risk are added here, and the highest blended score becomes the order. }
  BestScore := -1.0E30;
  for J := 0 to GAME_ACTION_COUNT - 1 do
    begin
      Score := TacticalUtility(Model.SelectedFeatures, TGameAction(J)) +
        0.30 * Model.SelectedProbs[J];
      Model.SelectedUtilityScores[J] := Score;
      if Score > BestScore then
        begin
          BestScore := Score;
          Model.SelectedUtilityAction := TGameAction(J);
        end;
    end;
  Model.SelectedUtilityScore := BestScore;

  BuildScene(Model.SelectedFeatures, Model.Tree, Model.SelectedUtilityAction,
    Model.SelectedConfidence, Model.Scene);
  Model.SelectedText := Model.Tree.Explain(Model.SelectedFeatures, GAME_ACTION_NAMES);
  Model.TreeText := Model.Tree.ToText(GAME_ACTION_NAMES);

  Model.BattleCount := GAME_BATTLE_COUNT;
  EvaluatePolicy(Model.Tree, gpTreeUtility, Model.BattleCount,
    Model.WinTree, Model.RewardTree);
  EvaluatePolicy(Model.Tree, gpTreeArgmax, Model.BattleCount,
    Model.WinTreeArgmax, Model.RewardTreeArgmax);
  EvaluatePolicy(Model.Tree, gpAggressive, Model.BattleCount,
    Model.WinAggressive, Model.RewardAggressive);
  EvaluatePolicy(Model.Tree, gpRandom, Model.BattleCount,
    Model.WinRandom, Model.RewardRandom);

  Model.OK := True;
  Model.Message := Format('samples=%d train=%d test=%d nodes=%d leaves=%d depth=%d acc=%.4f',
    [GAME_SAMPLE_COUNT, Model.TrainCount, Model.TestCount, Model.TreeNodes,
     Model.TreeLeaves, Model.TreeDepth, Model.Accuracy]);
  Result := True;
end;

procedure FreeGameModel(var Model: TGameModel);
begin
  if Model.Tree <> nil then
    begin
      Model.Tree.Free;
      Model.Tree := nil;
    end;
end;

function BuildGameInputText(const Model: TGameModel): string;
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('GAME AI STATE FEATURES');
    Lines.Add('----------------------');
    for I := 0 to GAME_FEATURE_COUNT - 1 do
      Lines.Add(Format('%-14s = %s', [GAME_FEATURE_NAMES[I],
        FormatFloat('0.000', Model.SelectedFeatures[I])]));
    Lines.Add('');
    Lines.Add(Format('samples       : %d', [GAME_SAMPLE_COUNT]));
    Lines.Add(Format('tree nodes    : %d', [Model.TreeNodes]));
    Lines.Add(Format('tree leaves   : %d', [Model.TreeLeaves]));
    Lines.Add(Format('tree depth    : %d', [Model.TreeDepth]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildGameReport(const Model: TGameModel): string;
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('GAME AI DECISION TREE');
    Lines.Add('----------------------');
    Lines.Add(Format('samples         : %d', [Model.TrainCount + Model.TestCount]));
    Lines.Add(Format('train / test    : %d / %d', [Model.TrainCount, Model.TestCount]));
    Lines.Add(Format('tree            : %d nodes / %d leaves / depth %d',
      [Model.TreeNodes, Model.TreeLeaves, Model.TreeDepth]));
    Lines.Add(Format('train accuracy  : %.4f', [Model.TrainAccuracy]));
    Lines.Add(Format('holdout accuracy: %.4f', [Model.Accuracy]));
    Lines.Add(Format('macro F1        : %.4f', [Model.MacroF1]));
    Lines.Add(Format('baseline        : %.4f', [Model.BaselineAccuracy]));
    Lines.Add(Format('log loss        : %.4f', [Model.LogLoss]));
    Lines.Add('');
    Lines.Add('CONFUSION MATRIX (rows=actual, cols=predicted)');
    for I := 0 to GAME_ACTION_COUNT - 1 do
      begin
        Lines.Add(Format('%-8s %5d %5d %5d %5d %5d',
          [GAME_ACTION_NAMES[I],
           Model.Confusion[I, 0], Model.Confusion[I, 1],
           Model.Confusion[I, 2], Model.Confusion[I, 3],
           Model.Confusion[I, 4]]));
      end;
    Lines.Add('');
    Lines.Add('SELECTED TACTICAL STATE');
    for I := 0 to GAME_FEATURE_COUNT - 1 do
      Lines.Add(Format('%-14s = %.3f', [GAME_FEATURE_NAMES[I],
        Model.SelectedFeatures[I]]));
    Lines.Add(Format('tree posterior  : %s (p=%.4f)',
      [ActionName(Model.SelectedAction), Model.SelectedConfidence]));
    Lines.Add(Format('utility final   : %s (score=%.4f)',
      [ActionName(Model.SelectedUtilityAction), Model.SelectedUtilityScore]));
    Lines.Add(Format('utility scores  : Attack %.3f  Flank %.3f  Defend %.3f  Retreat %.3f  Regroup %.3f',
      [Model.SelectedUtilityScores[0], Model.SelectedUtilityScores[1],
       Model.SelectedUtilityScores[2], Model.SelectedUtilityScores[3],
       Model.SelectedUtilityScores[4]]));
    Lines.Add(Format('path nodes      : %d', [Length(Model.SelectedPath)]));
    Lines.Add('');
    Lines.Add(Model.SelectedText);
    Lines.Add('');
    Lines.Add('SKIRMISH SIMULATION');
    Lines.Add(Format('battles         : %d', [Model.BattleCount]));
    Lines.Add(Format('tree+utility    : win %.2f%%  avg HP swing %s',
      [Model.WinTree / Max(1, Model.BattleCount) * 100,
       Signed(Model.RewardTree, 4)]));
    Lines.Add(Format('tree argmax     : win %.2f%%  avg HP swing %s',
      [Model.WinTreeArgmax / Max(1, Model.BattleCount) * 100,
       Signed(Model.RewardTreeArgmax, 4)]));
    Lines.Add(Format('aggressive      : win %.2f%%  avg HP swing %s',
      [Model.WinAggressive / Max(1, Model.BattleCount) * 100,
       Signed(Model.RewardAggressive, 4)]));
    Lines.Add(Format('random          : win %.2f%%  avg HP swing %s',
      [Model.WinRandom / Max(1, Model.BattleCount) * 100,
       Signed(Model.RewardRandom, 4)]));
    Lines.Add('');
    Lines.Add('The tree is a statistical policy: each leaf stores p(action|state).');
    Lines.Add('The utility blend is a design choice, not a learned value function.');
    Lines.Add('For a real game, validate the reward model against player telemetry.');
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Model: TGameModel;
begin
  Result := nil;
  Model := Default(TGameModel);
  try
    if not BuildGameModel(Model) then
        Exit;
    Result := BuildGameChart(Model, Width, Height);
  finally
    FreeGameModel(Model);
  end;
end;

function RunSelfTest: string;
var
  Model: TGameModel;
  Lines: TStringList;
  Pass: Boolean;
  I: Integer;
begin
  Pass := True;
  Model := Default(TGameModel);
  Lines := TStringList.Create;
  try
    Pass := BuildGameModel(Model) and Pass;
    Lines.Add('GAME AI DECISION TREE SELFTEST');
    Lines.Add('------------------------------');
    Lines.Add(Format('samples=%d train=%d test=%d',
      [GAME_SAMPLE_COUNT, Model.TrainCount, Model.TestCount]));
    Lines.Add(Format('nodes=%d leaves=%d depth=%d',
      [Model.TreeNodes, Model.TreeLeaves, Model.TreeDepth]));
    Lines.Add(Format('train_accuracy=%.4f', [Model.TrainAccuracy]));
    Lines.Add(Format('accuracy=%.4f', [Model.Accuracy]));
    Lines.Add(Format('macro_f1=%.4f', [Model.MacroF1]));
    Lines.Add(Format('baseline=%.4f', [Model.BaselineAccuracy]));
    Lines.Add(Format('logloss=%.4f', [Model.LogLoss]));
    Lines.Add(Format('selected_action=%s', [ActionName(Model.SelectedAction)]));
    Lines.Add(Format('selected_p=%.4f', [Model.SelectedConfidence]));
    Lines.Add(Format('selected_utility_action=%s', [ActionName(Model.SelectedUtilityAction)]));
    Lines.Add(Format('selected_utility_score=%.4f', [Model.SelectedUtilityScore]));
    Lines.Add(Format('selected_depth=%d', [Length(Model.SelectedPath) - 1]));
    for I := 0 to GAME_FEATURE_COUNT - 1 do
      Lines.Add(Format('feature_%s=%.3f', [GAME_FEATURE_NAMES[I],
        Model.SelectedFeatures[I]]));
    Lines.Add(Format('battle_count=%d', [Model.BattleCount]));
    Lines.Add(Format('win_tree=%.4f win_argmax=%.4f win_aggressive=%.4f win_random=%.4f',
      [Model.WinTree / Max(1, Model.BattleCount),
       Model.WinTreeArgmax / Max(1, Model.BattleCount),
       Model.WinAggressive / Max(1, Model.BattleCount),
       Model.WinRandom / Max(1, Model.BattleCount)]));
    Lines.Add(Format('reward_tree=%s reward_argmax=%s reward_aggressive=%s reward_random=%s',
      [Signed(Model.RewardTree, 4), Signed(Model.RewardTreeArgmax, 4),
       Signed(Model.RewardAggressive, 4), Signed(Model.RewardRandom, 4)]));

    if not Model.OK then Pass := False;
    if Model.Accuracy < 0.75 then Pass := False;
    if Model.MacroF1 < 0.65 then Pass := False;
    if Model.TreeDepth < 3 then Pass := False;
    if Model.TreeLeaves < 5 then Pass := False;
    if Model.WinTree < Model.WinAggressive then Pass := False;
    if Model.RewardTree <= Model.RewardAggressive then Pass := False;
    Lines.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    Lines.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := Lines.Text;
  finally
    FreeGameModel(Model);
    Lines.Free;
  end;
end;

end.

