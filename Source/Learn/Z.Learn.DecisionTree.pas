{
  ==============================================================================
  Paper References:
  1. Breiman, L., Friedman, J. H., Olshen, R. A., & Stone, C. J. (1984).
     Classification and Regression Trees. Wadsworth.
  2. Quinlan, J. R. (1986). Induction of decision trees. Machine Learning, 1(1),
     81-106.
  3. Hastie, T., Tibshirani, R., & Friedman, J. (2009). The Elements of
     Statistical Learning (2nd ed.). Springer, Chapter 9.

  Core Knowledge Points:
  - CART binary splitting on numeric features
  - Gini impurity and information gain
  - Depth / minimum-leaf regularization
  - Leaf class posteriors and decision-path explanation
  - Feature importance from impurity reduction

  Main Functions:
  1. Fit a single interpretable classification tree
  2. Predict class probabilities and return the visited node path
  3. Explain one decision as a sequence of threshold tests
  4. Export the tree as text for debugging and design review
  ==============================================================================
}

unit Z.Learn.DecisionTree;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes, Z.Core;

const
  DECISION_MAX_CLASSES = 8;

type
  TDecisionTreeConfig = record
    MaxDepth: Integer;
    MinSamplesLeaf: Integer;
    MinGain: Double;
    Seed: Integer;
  end;

  TDecisionCounts = array[0..DECISION_MAX_CLASSES - 1] of Integer;

  TDecisionTreeNode = record
    Feature: Integer;
    Threshold: Double;
    LeftChild: Integer;
    RightChild: Integer;
    Depth: Integer;
    SampleCount: Integer;
    Impurity: Double;
    Gain: Double;
    Counts: TDecisionCounts;
  end;

  TDoubleArray = array of Double;
  TDoubleMatrix = array of TDoubleArray;
  TIntArray = array of Integer;
  TDecisionNodeArray = array of TDecisionTreeNode;
  TDecisionTree = class
  private
    FConfig: TDecisionTreeConfig;
    FFeatureNames: array of string;
    FClassCount: Integer;
    FFeatureCount: Integer;
    FNodes: TDecisionNodeArray;
    FImportance: TDoubleArray;
    FTrainX: TDoubleMatrix;
    FTrainY: TIntArray;
    FTrainCount: Integer;
    FFitted: Boolean;
    procedure Reset;
    function AddNode(const ADepth, ASamples: Integer; const AImpurity: Double): Integer;
    function GiniFromCounts(const Counts: TDecisionCounts; N: Integer): Double;
    procedure SortIndicesByFeature(var A: TIntArray; L, R, F: Integer);
    function BuildNode(const Indices: TIntArray; Depth: Integer): Integer;
    function GetNodeCount: Integer;
    function GetLeafCount: Integer;
    function GetTreeDepth: Integer;
  public
    constructor Create(const AConfig: TDecisionTreeConfig;
      const AFeatureNames: array of string; AClassCount: Integer);
    destructor Destroy; override;

    procedure Fit(const X: TDoubleMatrix; const Y: TIntArray);
    function Predict(const X: array of Double; out Probs: TDoubleArray;
      out Path: TIntArray): Integer;
    function PredictClass(const X: array of Double): Integer;
    function Explain(const X: array of Double;
      const AClassNames: array of string): string;
    function ToText(const AClassNames: array of string): string;

    property Config: TDecisionTreeConfig read FConfig;
    property Fitted: Boolean read FFitted;
    property NodeCount: Integer read GetNodeCount;
    property LeafCount: Integer read GetLeafCount;
    property TreeDepth: Integer read GetTreeDepth;
    property ClassCount: Integer read FClassCount;
    property FeatureCount: Integer read FFeatureCount;
    property Nodes: TDecisionNodeArray read FNodes;
    property FeatureImportance: TDoubleArray read FImportance;
  end;

function DefaultDecisionTreeConfig: TDecisionTreeConfig;

implementation

function DefaultDecisionTreeConfig: TDecisionTreeConfig;
begin
  Result.MaxDepth := 4;
  Result.MinSamplesLeaf := 30;
  Result.MinGain := 0.005;
  Result.Seed := 20261127;
end;

constructor TDecisionTree.Create(const AConfig: TDecisionTreeConfig;
  const AFeatureNames: array of string; AClassCount: Integer);
var
  I: Integer;
begin
  inherited Create;
  FConfig := AConfig;
  if FConfig.MaxDepth < 1 then FConfig.MaxDepth := 1;
  if FConfig.MinSamplesLeaf < 1 then FConfig.MinSamplesLeaf := 1;
  if FConfig.MinGain < 0 then FConfig.MinGain := 0;
  FClassCount := AClassCount;
  if FClassCount > DECISION_MAX_CLASSES then FClassCount := DECISION_MAX_CLASSES;
  FFeatureCount := Length(AFeatureNames);
  SetLength(FFeatureNames, FFeatureCount);
  for I := 0 to FFeatureCount - 1 do
    FFeatureNames[I] := AFeatureNames[I];
  SetLength(FImportance, FFeatureCount);
  FFitted := False;
end;

destructor TDecisionTree.Destroy;
begin
  Reset;
  inherited Destroy;
end;

procedure TDecisionTree.Reset;
begin
  SetLength(FNodes, 0);
  SetLength(FImportance, FFeatureCount);
  SetLength(FTrainX, 0);
  SetLength(FTrainY, 0);
  FTrainCount := 0;
  FFitted := False;
end;

function TDecisionTree.GetNodeCount: Integer;
begin
  Result := Length(FNodes);
end;

function TDecisionTree.GetLeafCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(FNodes) do
    if FNodes[I].Feature < 0 then Inc(Result);
end;

function TDecisionTree.GetTreeDepth: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(FNodes) do
    if FNodes[I].Depth + 1 > Result then Result := FNodes[I].Depth + 1;
end;

function TDecisionTree.AddNode(const ADepth, ASamples: Integer;
  const AImpurity: Double): Integer;
begin
  Result := Length(FNodes);
  SetLength(FNodes, Result + 1);
  FNodes[Result].Feature := -1;
  FNodes[Result].Threshold := 0;
  FNodes[Result].LeftChild := -1;
  FNodes[Result].RightChild := -1;
  FNodes[Result].Depth := ADepth;
  FNodes[Result].SampleCount := ASamples;
  FNodes[Result].Impurity := AImpurity;
  FNodes[Result].Gain := 0;
  FillChar(FNodes[Result].Counts, SizeOf(FNodes[Result].Counts), 0);
end;

function TDecisionTree.GiniFromCounts(const Counts: TDecisionCounts;
  N: Integer): Double;
var
  C: Integer;
  P: Double;
begin
  Result := 1.0;
  if N <= 0 then Exit;
  for C := 0 to FClassCount - 1 do
    begin
      P := Counts[C] / N;
      Result := Result - P * P;
    end;
  if Result < 0 then Result := 0;
end;

procedure TDecisionTree.SortIndicesByFeature(var A: TIntArray;
  L, R, F: Integer);
var
  I, J, Pivot, T: Integer;
  function LessIdx(const IAIdx, IBIdx: Integer): Boolean;
  var
    VA, VB: Double;
  begin
    VA := FTrainX[IAIdx, F];
    VB := FTrainX[IBIdx, F];
    if VA < VB then Exit(True);
    if VA > VB then Exit(False);
    Result := IAIdx < IBIdx;
  end;
begin
  I := L;
  J := R;
  Pivot := A[(L + R) shr 1];
  repeat
    while LessIdx(A[I], Pivot) do Inc(I);
    while LessIdx(Pivot, A[J]) do Dec(J);
    if I <= J then
      begin
        T := A[I];
        A[I] := A[J];
        A[J] := T;
        Inc(I);
        Dec(J);
      end;
  until I > J;
  if L < J then SortIndicesByFeature(A, L, J, F);
  if I < R then SortIndicesByFeature(A, I, R, F);
end;

function TDecisionTree.BuildNode(const Indices: TIntArray;
  Depth: Integer): Integer;
var
  NodeIdx, N, I, J, F, C, NL, NR, BestFeature, SplitPos: Integer;
  ParentCounts, LeftCounts, RightCounts: TDecisionCounts;
  Sorted, LeftIdx, RightIdx: TIntArray;
  ParentImp, BestGain, CurGain, WImp, Threshold, V1, V2: Double;
  SplitThreshold: Double;
begin
  N := Length(Indices);
  FillChar(ParentCounts, SizeOf(ParentCounts), 0);
  for I := 0 to N - 1 do
    Inc(ParentCounts[FTrainY[Indices[I]]]);
  ParentImp := GiniFromCounts(ParentCounts, N);

  NodeIdx := AddNode(Depth, N, ParentImp);
  for C := 0 to FClassCount - 1 do
    FNodes[NodeIdx].Counts[C] := ParentCounts[C];

  if (Depth >= FConfig.MaxDepth) or (N < FConfig.MinSamplesLeaf) or
     (ParentImp <= 1.0E-9) then
    Exit(NodeIdx);

  BestFeature := -1;
  BestGain := -1.0;
  SplitThreshold := 0;
  SplitPos := 0;

  for F := 0 to FFeatureCount - 1 do
    begin
      SetLength(Sorted, N);
      for I := 0 to N - 1 do Sorted[I] := Indices[I];
      SortIndicesByFeature(Sorted, 0, N - 1, F);

      FillChar(LeftCounts, SizeOf(LeftCounts), 0);
      RightCounts := ParentCounts;

      for I := 0 to N - 2 do
        begin
          C := FTrainY[Sorted[I]];
          Inc(LeftCounts[C]);
          Dec(RightCounts[C]);
          NL := I + 1;
          NR := N - NL;
          if (NL < FConfig.MinSamplesLeaf) or (NR < FConfig.MinSamplesLeaf) then
            Continue;
          V1 := FTrainX[Sorted[I], F];
          V2 := FTrainX[Sorted[I + 1], F];
          if V1 = V2 then Continue;

          Threshold := (V1 + V2) * 0.5;
          WImp := (NL / N) * GiniFromCounts(LeftCounts, NL) +
            (NR / N) * GiniFromCounts(RightCounts, NR);
          CurGain := ParentImp - WImp;
          if CurGain > BestGain + 1.0E-12 then
            begin
              BestGain := CurGain;
              BestFeature := F;
              SplitThreshold := Threshold;
              SplitPos := NL;
            end;
        end;
    end;

  if (BestFeature < 0) or (BestGain < FConfig.MinGain) then
    Exit(NodeIdx);

  { Rebuild the split from the original index set.  The temporary sorted array
    is only a split-selection aid; the actual partition must be deterministic. }
  SetLength(LeftIdx, SplitPos);
  SetLength(RightIdx, N - SplitPos);
  J := 0;
  for I := 0 to N - 1 do
    if FTrainX[Indices[I], BestFeature] < SplitThreshold then
      begin
        LeftIdx[J] := Indices[I];
        Inc(J);
      end;
  J := 0;
  for I := 0 to N - 1 do
    if FTrainX[Indices[I], BestFeature] >= SplitThreshold then
      begin
        RightIdx[J] := Indices[I];
        Inc(J);
      end;

  FNodes[NodeIdx].Feature := BestFeature;
  FNodes[NodeIdx].Threshold := SplitThreshold;
  FNodes[NodeIdx].Gain := BestGain;
  FNodes[NodeIdx].LeftChild := BuildNode(LeftIdx, Depth + 1);
  FNodes[NodeIdx].RightChild := BuildNode(RightIdx, Depth + 1);

  FImportance[BestFeature] := FImportance[BestFeature] +
    BestGain * N / Max(1, FTrainCount);

  Result := NodeIdx;
end;

procedure TDecisionTree.Fit(const X: TDoubleMatrix; const Y: TIntArray);
var
  I, J, N: Integer;
  Indices: TIntArray;
  Labels: TIntArray;
begin
  Reset;
  N := Length(X);
  if (N <= 0) or (Length(Y) <> N) then Exit;

  SetLength(FTrainX, N);
  SetLength(FTrainY, N);
  for I := 0 to N - 1 do
    begin
      if Length(X[I]) < FFeatureCount then Exit;
      SetLength(FTrainX[I], FFeatureCount);
      for J := 0 to FFeatureCount - 1 do FTrainX[I][J] := X[I][J];
      if (Y[I] < 0) or (Y[I] >= FClassCount) then Exit;
      FTrainY[I] := Y[I];
    end;
  FTrainCount := N;
  SetLength(Indices, N);
  for I := 0 to N - 1 do Indices[I] := I;
  SetLength(FImportance, FFeatureCount);
  BuildNode(Indices, 0);
  FFitted := True;
end;

function TDecisionTree.Predict(const X: array of Double; out Probs: TDoubleArray;
  out Path: TIntArray): Integer;
var
  NodeIdx, C, Best, Count: Integer;
  Guard: Integer;
begin
  SetLength(Probs, FClassCount);
  SetLength(Path, 0);
  if (not FFitted) or (Length(FNodes) = 0) then Exit(-1);

  NodeIdx := 0;
  SetLength(Path, 1);
  Path[0] := 0;
  Guard := 0;
  while FNodes[NodeIdx].Feature >= 0 do
    begin
      if Length(X) <= FNodes[NodeIdx].Feature then Break;
      if X[FNodes[NodeIdx].Feature] < FNodes[NodeIdx].Threshold then
        NodeIdx := FNodes[NodeIdx].LeftChild
      else
        NodeIdx := FNodes[NodeIdx].RightChild;
      if (NodeIdx < 0) or (NodeIdx >= Length(FNodes)) then Break;
      SetLength(Path, Length(Path) + 1);
      Path[High(Path)] := NodeIdx;
      Inc(Guard);
      if Guard > 64 then Break;
    end;

  Count := Max(1, FNodes[NodeIdx].SampleCount);
  Best := 0;
  for C := 0 to FClassCount - 1 do
    begin
      Probs[C] := FNodes[NodeIdx].Counts[C] / Count;
      if Probs[C] > Probs[Best] then Best := C;
    end;
  Result := Best;
end;

function TDecisionTree.PredictClass(const X: array of Double): Integer;
var
  Probs: TDoubleArray;
  Path: TIntArray;
begin
  Result := Predict(X, Probs, Path);
end;

function TDecisionTree.Explain(const X: array of Double;
  const AClassNames: array of string): string;
var
  Lines: TStringList;
  NodeIdx, C, Best: Integer;
  Branch, Name, ThresholdText, ValueText: string;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('DECISION PATH');
    if not FFitted then
      begin
        Lines.Add('tree is not fitted');
        Exit(Lines.Text);
      end;
    NodeIdx := 0;
    while FNodes[NodeIdx].Feature >= 0 do
      begin
        if FNodes[NodeIdx].Feature < Length(FFeatureNames) then
          Name := FFeatureNames[FNodes[NodeIdx].Feature]
        else
          Name := 'f' + IntToStr(FNodes[NodeIdx].Feature);
        if FNodes[NodeIdx].Feature < Length(X) then
          ValueText := FormatFloat('0.000', X[FNodes[NodeIdx].Feature])
        else
          ValueText := '?';
        ThresholdText := FormatFloat('0.000', FNodes[NodeIdx].Threshold);
        if X[FNodes[NodeIdx].Feature] < FNodes[NodeIdx].Threshold then
          Branch := 'left (<)'
        else
          Branch := 'right (>=)';
        Lines.Add(Format('%s = %s, split at %s -> %s',
          [Name, ValueText, ThresholdText, Branch]));
        if X[FNodes[NodeIdx].Feature] < FNodes[NodeIdx].Threshold then
          NodeIdx := FNodes[NodeIdx].LeftChild
        else
          NodeIdx := FNodes[NodeIdx].RightChild;
      end;
    Lines.Add(Format('LEAF  n=%d  gini=%s',
      [FNodes[NodeIdx].SampleCount, FormatFloat('0.000', FNodes[NodeIdx].Impurity)]));
    Best := 0;
    for C := 0 to FClassCount - 1 do
      begin
        if C < Length(AClassNames) then Name := AClassNames[C]
        else Name := 'class' + IntToStr(C);
        Lines.Add(Format('  P(%s) = %s',
          [Name, FormatFloat('0.000', FNodes[NodeIdx].Counts[C] /
            Max(1, FNodes[NodeIdx].SampleCount))]));
        if FNodes[NodeIdx].Counts[C] > FNodes[NodeIdx].Counts[Best] then
          Best := C;
      end;
    if Best < Length(AClassNames) then Name := AClassNames[Best]
    else Name := 'class' + IntToStr(Best);
    Lines.Add('ARGMAX -> ' + Name);
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function TDecisionTree.ToText(const AClassNames: array of string): string;
var
  Lines: TStringList;
  I, C, Best: Integer;
  FeatureName, ActionName: string;
begin
  Lines := TStringList.Create;
  try
    Lines.Add(Format('CART TREE nodes=%d leaves=%d depth=%d',
      [NodeCount, LeafCount, TreeDepth]));
    for I := 0 to High(FNodes) do
      begin
        if FNodes[I].Feature >= 0 then
          begin
            if FNodes[I].Feature < Length(FFeatureNames) then
              FeatureName := FFeatureNames[FNodes[I].Feature]
            else
              FeatureName := 'f' + IntToStr(FNodes[I].Feature);
            Lines.Add(Format('N%d depth=%d n=%d gini=%s split: %s < %s  -> L%d / R%d  gain=%s',
              [I, FNodes[I].Depth, FNodes[I].SampleCount,
               FormatFloat('0.000', FNodes[I].Impurity), FeatureName,
               FormatFloat('0.000', FNodes[I].Threshold),
               FNodes[I].LeftChild, FNodes[I].RightChild,
               FormatFloat('0.000', FNodes[I].Gain)]));
          end
        else
          begin
            Best := 0;
            for C := 0 to FClassCount - 1 do
              if FNodes[I].Counts[C] > FNodes[I].Counts[Best] then Best := C;
            if Best < Length(AClassNames) then ActionName := AClassNames[Best]
            else ActionName := 'class' + IntToStr(Best);
            Lines.Add(Format('L%d depth=%d n=%d gini=%s leaf: %s p=%s',
              [I, FNodes[I].Depth, FNodes[I].SampleCount,
               FormatFloat('0.000', FNodes[I].Impurity), ActionName,
               FormatFloat('0.000', FNodes[I].Counts[Best] /
                 Max(1, FNodes[I].SampleCount))]));
          end;
      end;
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.
