unit _196_Learn_QualityInspection_Logic;

{$MODE DELPHI}{$H+}

{ ------------------------------------------------------------------------------
  Surface-defect inspection: HOG descriptor -> multi-class SVM.

  Three synthetic classes model a classic industrial vision task:
    OK       smooth brushed metal
    Scratch  thin high-contrast line
    Stain    soft circular contamination

  The demo uses a stratified train/test split and reports a confusion matrix,
  accuracy, precision and recall.  The 6x6 HOG cell grid is flattened into a
  spatial feature vector and classified by a one-vs-one linear SVM.
  ------------------------------------------------------------------------------ }

interface

uses
  LearnDemo.Canvas,
  SysUtils, Classes, Math,
  Z.Core, Z.Learn.Type_LIB, Z.Learn, Z.Learn.SVM, Z.MemoryRaster,
  Z.MemoryRaster.Histogram;

type
  TInspectionSample = record
    Image: TMRaster;
    { Class IDs are 1..3 for readable logs.  The selftest also trains a
      0-based copy; both encodings work in the current Learn build. }
    LabelId: Integer;
    Features: TLVec;
  end;

  TInspectionDataset = array of TInspectionSample;

  TInspectionResult = record
    OK: Boolean;
    Accuracy: Double;
    Confusion: array [0 .. 2, 0 .. 2] of Integer;
    Predictions: array of Integer;
    FeatureCount: Integer;
    Summary: string;
  end;

function GenerateDataset(const PerClass, Seed: Integer): TInspectionDataset;
procedure FreeDataset(var Data: TInspectionDataset);
function TrainAndEvaluate(const TrainData, TestData: TInspectionDataset;
  out Result_: TInspectionResult): Boolean;
function BuildInspectionSheet(const TestData: TInspectionDataset;
  const Result_: TInspectionResult; const Width, Height: Integer): TLearnCanvas;
{ Builds both synthetic inspection sets, trains the classifier and renders the
  contact sheet of test parts with their predicted class. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;

implementation

const
  ClassNames: array [0 .. 2] of string = ('OK', 'Scratch', 'Stain');
  ImgSize = 32;

var
  LastHogRows: Integer = 0;
  LastHogCols: Integer = 0;

function ClampB(const v: Double): Byte;
begin
  if v < 0 then Result := 0
  else if v > 255 then Result := 255
  else Result := Round(v);
end;

function GaussNoise: Double;
var
  i: Integer;
begin
  Result := 0;
  for i := 1 to 6 do
      Result := Result + Random;
  Result := (Result - 3.0) / 1.5;
end;

function MakeDefectImage(const LabelId, Seed: Integer): TMRaster;
var
  x, y, i: Integer;
  v, base, d, theta, cx, cy, radius, lineD: Double;
  c: Byte;
begin
  RandSeed := Seed;
  Result := NewRaster();
  Result.SetSize(ImgSize, ImgSize, RasterColor(0, 0, 0, 255));

  cx := ImgSize / 2;
  cy := ImgSize / 2;
  theta := Random * Pi;
  radius := 4.5 + Random * 3.0;

  for y := 0 to ImgSize - 1 do
    for x := 0 to ImgSize - 1 do
      begin
        base := 150 + 7 * Sin(x * 0.33) + 5 * Cos(y * 0.27) +
          3 * GaussNoise;

        case LabelId of
          0: ; // OK: only the brushed-metal texture
          1:
            begin
              { One or two thin scratches. }
              for i := 0 to 1 do
                begin
                  lineD := Abs((x - cx) * Sin(theta + i * 0.8) -
                    (y - cy) * Cos(theta + i * 0.8));
                  if lineD < 1.4 then
                      base := base - 72 + 8 * Random;
                end;
            end;
          2:
            begin
              d := Sqrt(Sqr(x - cx) + Sqr(y - cy));
              if d < radius then
                  base := base - 70 * Exp(-Sqr(d) / (2 * Sqr(radius / 2.2)));
            end;
        end;

        v := base;
        c := ClampB(v);
        Result.Pixel[x, y] := RasterColor(c, c, c, 255);
      end;
end;

function ExtractFeatures(const Img: TMRaster; const Table: THOGTable): TLVec;
var
  hog: THOG;
  m: TLMatrix;
  i, j, cols, idx, cells: Integer;
  sum, sum2, norm: Double;
begin
  SetLength(Result, 0);
  hog := THOG.CreateAntiLight(Table, Img);
  try
    hog.BuildFeatureMatrix(m);
    if (Length(m) = 0) or (Length(m[0]) = 0) then
        Exit;

    { Flatten the whole HOG matrix.  Spatial layout matters for local defects;
      averaging all rows would erase where the scratch or stain sits. }
    cols := Length(m[0]);
    cells := Length(m) * cols;
    LastHogRows := Length(m);
    LastHogCols := cols;
    SetLength(Result, cells + 3);
    idx := 0;
    sum := 0;
    for i := 0 to High(m) do
      for j := 0 to cols - 1 do
        begin
          Result[idx] := m[i, j];
          sum := sum + m[i, j];
          Inc(idx);
        end;

    Result[cells] := sum / cells;
    sum2 := 0;
    for i := 0 to cells - 1 do
        sum2 := sum2 + Sqr(Result[i] - Result[cells]);
    Result[cells + 1] := Sqrt(sum2 / cells);

    norm := 0;
    for i := 0 to cells + 1 do
        norm := norm + Sqr(Result[i]);
    Result[cells + 2] := Sqrt(norm);

    norm := 0;
    for i := 0 to High(Result) do
        norm := norm + Sqr(Result[i]);
    if norm > 1E-12 then
      for i := 0 to High(Result) do
          Result[i] := Result[i] / Sqrt(norm);
  finally
    DisposeObject(hog);
  end;
end;

function GenerateDataset(const PerClass, Seed: Integer): TInspectionDataset;
var
  c, i, idx: Integer;
  table: THOGTable;
begin
  SetLength(Result, PerClass * 3);
  table := THOGTable.Create(9, 18, 8);
  try
    idx := 0;
    for c := 0 to 2 do
      for i := 0 to PerClass - 1 do
        begin
          Result[idx].LabelId := c + 1;
          Result[idx].Image := MakeDefectImage(c, Seed + c * 1000 + i);
          Result[idx].Features := ExtractFeatures(Result[idx].Image, table);
          Inc(idx);
        end;
  finally
    DisposeObject(table);
  end;
end;

procedure FreeDataset(var Data: TInspectionDataset);
var
  i: Integer;
begin
  for i := 0 to High(Data) do
    if Data[i].Image <> nil then
        DisposeObject(Data[i].Image);
  SetLength(Data, 0);
end;

function TrainAndEvaluate(const TrainData, TestData: TInspectionDataset;
  out Result_: TInspectionResult): Boolean;
var
  samples: TSamples;
  labels: TLabels;
  classifier: TMultiClassClassifier;
  i, k, correct, trueIdx, predIdx: Integer;
  classCount, classCorrect, classPredicted: array [0 .. 2] of Integer;
  precision: Double;
  pred: Integer;
begin
  Result := False;
  Result_ := Default(TInspectionResult);
  if (Length(TrainData) < 6) or (Length(TestData) < 3) then
      Exit;

  SetLength(samples, Length(TrainData));
  SetLength(labels, Length(TrainData));
  for i := 0 to High(TrainData) do
    begin
      samples[i] := TrainData[i].Features;
      labels[i] := TrainData[i].LabelId;
    end;

  classifier := TrainMultiClassSVM(samples, labels, 10.0, 0.5, ktLinear);
  try
    SetLength(Result_.Predictions, Length(TestData));
    for i := 0 to High(TestData) do
      begin
        pred := PredictMultiClassSVM(classifier, TestData[i].Features);
        Result_.Predictions[i] := pred;
        trueIdx := TestData[i].LabelId - 1;
        predIdx := pred - 1;
        if (trueIdx >= 0) and (trueIdx <= 2) and
          (predIdx >= 0) and (predIdx <= 2) then
            Inc(Result_.Confusion[trueIdx, predIdx]);
      end;
  finally
    Reset_MultiClassClassifier(classifier);
  end;

  correct := 0;
  for i := 0 to High(TestData) do
    if Result_.Predictions[i] = TestData[i].LabelId then
        Inc(correct);
  Result_.Accuracy := correct / Length(TestData);
  Result_.FeatureCount := Length(TestData[0].Features);
  Result_.OK := True;

  Result_.Summary := Format('test=%d  features=%d  accuracy=%.1f%%',
    [Length(TestData), Result_.FeatureCount, Result_.Accuracy * 100]);
  for k := 0 to 2 do
    begin
      classCount[k] := 0;
      classCorrect[k] := 0;
      classPredicted[k] := 0;
      for i := 0 to High(TestData) do
        begin
          if TestData[i].LabelId = k + 1 then
              Inc(classCount[k]);
          if Result_.Predictions[i] = k + 1 then
              Inc(classPredicted[k]);
          if (TestData[i].LabelId = k + 1) and (Result_.Predictions[i] = k + 1) then
              Inc(classCorrect[k]);
        end;
      if classCount[k] > 0 then
          precision := classCorrect[k] / classCount[k]
      else
          precision := 0;
      if classPredicted[k] > 0 then
          Result_.Summary := Result_.Summary + sLineBreak + Format(
            '%s recall=%.1f%%  precision=%.1f%%', [ClassNames[k], precision * 100,
            classCorrect[k] / classPredicted[k] * 100])
      else
          Result_.Summary := Result_.Summary + sLineBreak + Format(
            '%s recall=%.1f%%  precision=0.0%%', [ClassNames[k], precision * 100]);
    end;
  Result_.Summary := Result_.Summary + sLineBreak +
    'Confusion matrix rows=true, cols=predicted.';

  Result := True;
end;

function BuildInspectionSheet(const TestData: TInspectionDataset;
  const Result_: TInspectionResult; const Width, Height: Integer): TLearnCanvas;
const
  CellW = 215;
  Thumb = 104;
var
  CellH: Integer;
  c, i, idx, row, col, sx, sy, x0, y0, perClass, sampleStep: Integer;
  scaled: TMRaster;
  pred: Integer;
  predName: string;
  correct: Boolean;
  border: TRasterColor;
  chartSummary: string;
begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, RasterColor(14, 18, 26, 255));

  { The sheet has three fixed rows; the row height follows the requested raster
    height so the last row can never be clipped by the host image area. }
  CellH := (Height - 120 - 16) div 3;
  if CellH > 196 then
      CellH := 196;
  if CellH < Thumb + 46 then
      CellH := Thumb + 46;

  Result.DrawText('Surface defect inspection - HOG + linear SVM',
    20, 14, 20, RasterColor(235, 240, 250, 255));
  chartSummary := Result_.Summary;
  if Pos(sLineBreak, chartSummary) > 0 then
      chartSummary := Copy(chartSummary, 1, Pos(sLineBreak, chartSummary) - 1);
  Result.DrawText(chartSummary, 20, 46, 13, RasterColor(180, 190, 210, 255));
  Result.DrawText('Confusion matrix rows=true, cols=predicted. Green=correct, red=error.',
    20, 68, 12, RasterColor(150, 160, 180, 255));

  perClass := Length(TestData) div 3;
  sampleStep := perClass div 4;
  if sampleStep < 1 then
      sampleStep := 1;

  for c := 0 to 2 do
    for i := 0 to 3 do
      begin
        idx := c * perClass + i * sampleStep; // dataset is block-ordered by class
        if idx > High(TestData) then
            Continue;
        col := i mod 4;
        row := c;
        x0 := 18 + col * CellW;
        y0 := 120 + row * CellH;
        pred := Result_.Predictions[idx];
        correct := pred = TestData[idx].LabelId;
        if correct then
            border := RasterColor(105, 219, 124, 255)
        else
            border := RasterColor(255, 99, 72, 255);

        Result.FillRect(x0, y0, x0 + CellW - 10, y0 + CellH - 10,
          RasterColor(24, 30, 42, 255));
        Result.LineF(x0, y0, x0 + CellW - 10, y0, border, True);
        Result.LineF(x0 + CellW - 10, y0, x0 + CellW - 10, y0 + CellH - 10, border, True);
        Result.LineF(x0 + CellW - 10, y0 + CellH - 10, x0, y0 + CellH - 10, border, True);
        Result.LineF(x0, y0 + CellH - 10, x0, y0, border, True);

        scaled := TestData[idx].Image.FitScaleAsNew(Thumb, Thumb);
        try
          for sy := 0 to Thumb - 1 do
            for sx := 0 to Thumb - 1 do
                Result.Pixel[x0 + 10 + sx, y0 + 10 + sy] :=
                  scaled.Pixel[sx, sy];
        finally
          DisposeObject(scaled);
        end;

        if (pred >= 1) and (pred <= 3) then
            predName := ClassNames[pred - 1]
        else
            predName := '?';

        Result.DrawText(Format('%s  ->  %s', [ClassNames[TestData[idx].LabelId - 1],
          predName]), x0 + 10, y0 + Thumb + 18, 14, border);
      end;
end;

function CentroidAccuracy(const TrainData, TestData: TInspectionDataset): Double;
var
  means: array [0 .. 2] of TLVec;
  counts: array [0 .. 2] of Integer;
  i, c, d, k, best: Integer;
  dist, bestDist: Double;
begin
  Result := 0;
  if (Length(TrainData) = 0) or (Length(TestData) = 0) then
      Exit;
  for c := 0 to 2 do
    begin
      SetLength(means[c], Length(TrainData[0].Features));
      counts[c] := 0;
    end;
  for i := 0 to High(TrainData) do
    begin
      c := TrainData[i].LabelId - 1;
      Inc(counts[c]);
      for d := 0 to High(TrainData[i].Features) do
          means[c][d] := means[c][d] + TrainData[i].Features[d];
    end;
  for c := 0 to 2 do
    if counts[c] > 0 then
      for d := 0 to High(means[c]) do
          means[c][d] := means[c][d] / counts[c];

  i := 0;
  for c := 0 to High(TestData) do
    begin
      best := -1;
      bestDist := 1E30;
      for d := 0 to 2 do
        begin
          dist := 0;
          for k := 0 to High(TestData[c].Features) do
              dist := dist + Sqr(TestData[c].Features[k] - means[d][k]);
          if dist < bestDist then
            begin
              bestDist := dist;
              best := d;
            end;
        end;
      if best = TestData[c].LabelId - 1 then
          Inc(i);
    end;
  Result := i / Length(TestData);
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  trainData, testData: TInspectionDataset;
  r: TInspectionResult;
begin
  Result := nil;
  trainData := GenerateDataset(36, 20261124);
  testData := GenerateDataset(18, 20261124 + 777);
  try
    if not TrainAndEvaluate(trainData, testData, r) then
        Exit;
    Result := BuildInspectionSheet(testData, r, Width, Height);
  finally
    FreeDataset(trainData);
    FreeDataset(testData);
  end;
end;

function RunSelfTest: string;
var
  trainData, testData: TInspectionDataset;
  zeroTrain, zeroTest: TInspectionDataset;
  r, zr: TInspectionResult;
  sl: TStringList;
  ok, zeroOK: Boolean;
  i: Integer;
  zeroError: string;
begin
  trainData := GenerateDataset(36, 20261124);
  testData := GenerateDataset(18, 20261124 + 777);
  ok := TrainAndEvaluate(trainData, testData, r);

  { Diagnostic only: prove whether Learn's multi-class SVM accepts 0-based
    labels.  The shallow copy shares image pointers; the arrays are not freed
    through FreeDataset because the images are owned by trainData/testData. }
  SetLength(zeroTrain, Length(trainData));
  for i := 0 to High(trainData) do
    begin
      zeroTrain[i] := trainData[i];
      zeroTrain[i].LabelId := trainData[i].LabelId - 1;
    end;
  SetLength(zeroTest, Length(testData));
  for i := 0 to High(testData) do
    begin
      zeroTest[i] := testData[i];
      zeroTest[i].LabelId := testData[i].LabelId - 1;
    end;
  zeroOK := False;
  zeroError := '';
  try
    zeroOK := TrainAndEvaluate(zeroTrain, zeroTest, zr);
  except
    on E: Exception do
        zeroError := E.Message;
  end;

  sl := TStringList.Create;
  try
    sl.Add('QUALITY_INSPECTION_SELFTEST');
    sl.Add(Format('train=%d', [Length(trainData)]));
    sl.Add(Format('test=%d', [Length(testData)]));
    sl.Add(Format('model_ok=%s', [BoolToStr(ok, True)]));
    if ok then
      begin
        sl.Add(Format('features=%d', [r.FeatureCount]));
        sl.Add(Format('hog_matrix=%dx%d', [LastHogRows, LastHogCols]));
        sl.Add(Format('centroid_accuracy=%.4f',
          [CentroidAccuracy(trainData, testData)]));
        if zeroOK then
            sl.Add(Format('zerobase_accuracy=%.4f', [zr.Accuracy]))
        else
          begin
            sl.Add('zerobase_accuracy=training_failed');
            if zeroError <> '' then
                sl.Add('zerobase_error=' + zeroError);
          end;
        sl.Add(Format('accuracy=%.4f', [r.Accuracy]));
        sl.Add(Format('confusion_00=%d', [r.Confusion[0, 0]]));
        sl.Add(Format('confusion_11=%d', [r.Confusion[1, 1]]));
        sl.Add(Format('confusion_22=%d', [r.Confusion[2, 2]]));
      end;
    sl.Add(Format('thresholds_ok=%s',
      [BoolToStr(ok and (r.Accuracy >= 0.80), True)]));
    sl.Add(Format('TOTAL_FAIL=%d', [IfThen(ok and (r.Accuracy >= 0.80), 0, 1)]));
    Result := sl.Text;
  finally
    sl.Free;
    FreeDataset(trainData);
    FreeDataset(testData);
  end;
end;

end.


