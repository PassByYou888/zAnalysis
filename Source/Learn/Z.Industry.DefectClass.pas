{ ******************************************************************************** }
{ * Z.Industry.DefectClass : HOG + SURF features, SVM classifier, confusion       * }
{ * analysis for real-photo fabric defect patches.                               * }
{ *                                                                              * }
{ * The value question this unit answers: a defect class label is only worth     * }
{ * money if the classifier can tell the classes apart on real photographs, and   * }
{ * the analyst can see WHICH classes it confuses. So the unit ships three       * }
{ * things together:                                                            * }
{ *   1. a patch pipeline (gray8 panel -> fixed 48x48 windows on a grid);        * }
{ *   2. a two-view feature vector (CVTOOL HOG texture + CVTOOL SURF keypoint    * }
{ *      statistics), because a linear defect and a blob defect differ in         * }
{ *      gradient layout as well as in blob density;                            * }
{ *   3. a one-vs-one multi-class SVM plus a 6x6 confusion matrix with per-class  * }
{ *      recall / precision and Cohen kappa, so the analysis is not a single     * }
{ *      accuracy number.                                                       * }
{ *                                                                              * }
{ * Deliberate limits:                                                           * }
{ *   - The plates are 48 px wide because SURF needs a scale pyramid and a        * }
{ *     48 px window still yields a usable octave set with two octaves.          * }
{ *   - HOG uses cell 8, block 2x2, block stride 2 (324 values), not the dense    * }
{ *     stride 1 layout, so the vector stays small enough for a 100-sample SMO.  * }
{ *   - Features are computed once per patch and cached; the SVM never sees the   * }
{ *     pixels. This is the whole point: the classifier is a function of the      * }
{ *     descriptor, not of the raw image.                                       * }
{ ******************************************************************************** }

unit Z.Industry.DefectClass;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.PascalStrings,
  Z.Learn, Z.Learn.SVM, Z.Learn.Type_LIB,
  Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.HOG,
  Z.MemoryRaster.CVTOOL.Surf,
  Z.MemoryRaster.CVTOOL.Features;

const
  DcClassCount = 6;
  DcPatchPx = 48;
  DcPatchStride = 24;
  DcHogCell = 8;
  DcHogBlock = 2;
  DcHogBlockStride = 2;
  DcHogBins = 9;
  { (48 / 8 - 2) / 2 + 1 = 3 blocks per axis, 2x2 cells, 9 bins }
  DcHogLen = 324;
  DcSurfBins = 8;
  DcSurfExtra = 3;
  DcFeatureLen = DcHogLen + DcSurfBins + DcSurfExtra;
  DcSurfHessian = 60.0;
  DcSurfOctaves = 2;
  DcSurfLayers = 2;

type
  TDcPatch = record
    ClassIndex: Integer;
    X, Y: Integer;
  end;
  TDcPatchArray = array of TDcPatch;

  TDcDoubleArray = array of Double;
  TDcIndexArray = array of Integer;

  TDcConfusion = record
    N: Integer;
    Correct: Integer;
    Matrix: array [0 .. DcClassCount - 1, 0 .. DcClassCount - 1] of Integer;
    Recall: array [0 .. DcClassCount - 1] of Double;
    Precision: array [0 .. DcClassCount - 1] of Double;
    Accuracy: Double;
    Kappa: Double;
    ErrorRate: Double;
    DistBefore: Double;
  end;

  TDcDataset = record
    Planes: array [0 .. DcClassCount - 1] of TRasterPlane8;
    PlaneW: array [0 .. DcClassCount - 1] of Integer;
    PlaneH: array [0 .. DcClassCount - 1] of Integer;
    Patches: TDcPatchArray;
    Features: TSamples;
    Labels: TLabels;
    ClassCount: array [0 .. DcClassCount - 1] of Integer;
    PatchCount: Integer;
  end;

{ Short code used in logs and file names, e.g. 'bar'. }
function DcClassCode(const Index: Integer): string;
{ Chinese label used by the demo panel. }
function DcClassCn(const Index: Integer): string;
{ Four point system penalty for one occurrence of this class. }
function DcPenaltyPoints(const Index: Integer): Integer;

{ Reads the G8 header ('G8 w h' + LF) and the raw byte plane. }
function DcLoadPlane(const FileName: string; out W, H: Integer): TRasterPlane8;

{ Slices one Size x Size window, clipped to the plane. }
function DcPatchOf(const Src: TRasterPlane8; const PX, PY, Size: Integer): TRasterPlane8;

{ All windows on a Size stride grid inside the plane, tagged with ClassIndex. }
function DcTilesOf(const Src: TRasterPlane8; const ClassIndex, Size,
  Stride: Integer): TDcPatchArray;

{ CVTOOL HOG descriptor of a patch. Raises if the patch is smaller than one block. }
function DcHogOf(const Patch: TRasterPlane8): TCVTOOLHOGDescriptor;

{ SURF keypoint statistics: [count, mean size, mean response, 8 angle bins]. }
function DcSurfOf(const Patch: TRasterPlane8): TDcDoubleArray;

{ HOG followed by SURF statistics, length DcFeatureLen. }
procedure DcFeatureOf(const Patch: TRasterPlane8; var Vec: TLVec);

{ Loads DcClassCount panels, tiles them, computes every feature vector once. }
function DcBuildDataset(const Files: array of string; out Data: TDcDataset;
  out Errs: string): Boolean;
procedure DcReleaseDataset(var Data: TDcDataset);

{ Deterministic split: every Third patch of each class goes to the test set,
  so both sets see the same cloth and the same defect population. }
procedure DcSplitData(const Data: TDcDataset; const EveryNth: Integer;
  var TrainIdx, TestIdx: TDcIndexArray);

function DcTrain(const Data: TDcDataset; const Idx: array of Integer;
  const C, Gamma: Double; const KType: TKernelType): TMultiClassClassifier;

function DcEvaluate(const Classifier: TMultiClassClassifier;
  const Data: TDcDataset; const Idx: array of Integer): TDcConfusion;

{ Row-major sub-matrix of the given indices, the SVM input contract. }
function DcSubMatrix(const Data: TDcDataset; const Idx: array of Integer): TSamples;
function DcSubLabels(const Data: TDcDataset; const Idx: array of Integer): TLabels;

function DcLeakCount(const Conf: TDcConfusion): Integer;
{ Cuts every feature vector to its first NewLen values, which is how the demo
  measures the contribution of the SURF block without recomputing HOG. }
procedure DcTrimFeatures(var Data: TDcDataset; const NewLen: Integer);

{ Deep copy of the label and feature side only: the panels stay borrowed. A
  plain record assignment would share the dynamic arrays and a trim on the
  copy would silently damage the original, which is exactly the trap the
  ablation in this demo has to avoid. }
procedure DcCloneFeatures(const Src: TDcDataset; var Dst: TDcDataset);

{ Money bridge: pieces per roll, rolls per day, payout per escaped defect. }
function DcEscapeCost(const Conf: TDcConfusion; const DefectsPerRoll,
  RollsPerDay, YuanPerEscape: Double): Double;

{ Average penalty point drift per defect: how far the four point score moves
  when the class is wrong, counted over the off diagonal cells. A confusion
  between two four point classes costs nothing, a 4 read as a 2 costs two
  points, which is the number the settlement actually argues about. }
function DcPenaltyDrift(const Conf: TDcConfusion): Double;

implementation

const
  DC_CODE: array [0 .. DcClassCount - 1] of string =
    ('bar', 'slub', 'dye', 'holes', 'pin', 'burst');
  DC_CN: array [0 .. DcClassCount - 1] of string =
    ('条痕', '粗节', '色渍', '破洞', '针痕', '破边');
  DC_PENALTY: array [0 .. DcClassCount - 1] of Integer =
    (4, 3, 4, 4, 2, 4);

function DcClassCode(const Index: Integer): string;
begin
  if (Index >= 0) and (Index < DcClassCount) then
    Result := DC_CODE[Index]
  else
    Result := '?';
end;

function DcClassCn(const Index: Integer): string;
begin
  if (Index >= 0) and (Index < DcClassCount) then
    Result := DC_CN[Index]
  else
    Result := '?';
end;

function DcPenaltyPoints(const Index: Integer): Integer;
begin
  if (Index >= 0) and (Index < DcClassCount) then
    Result := DC_PENALTY[Index]
  else
    Result := 0;
end;

function DcLoadPlane(const FileName: string; out W, H: Integer): TRasterPlane8;
var
  FS: TFileStream;
  B: Byte;
  Line: string;
  P, I: Integer;
  Bytes: TBytes;
  Got: Integer;
begin
  W := 0;
  H := 0;
  FS := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
  try
    Line := '';
    repeat
      Got := FS.Read(B, 1);
      if Got = 0 then
        Break;
      if B = 10 then
        Break;
      Line := Line + Char(B);
    until False;
    if (Length(Line) < 2) or (Copy(Line, 1, 2) <> 'G8') then
      raise Exception.Create('not a gray8 header: ' + FileName);
    P := Pos(' ', Line);
    if P = 0 then
      raise Exception.Create('bad gray8 header: ' + FileName);
    I := 0;
    while (P <= Length(Line)) and (Line[P] = ' ') do
      Inc(P);
    while (P <= Length(Line)) and (Line[P] >= '0') and (Line[P] <= '9') do
      begin
        I := I * 10 + (Ord(Line[P]) - Ord('0'));
        Inc(P);
      end;
    W := I;
    while (P <= Length(Line)) and (Line[P] = ' ') do
      Inc(P);
    I := 0;
    while (P <= Length(Line)) and (Line[P] >= '0') and (Line[P] <= '9') do
      begin
        I := I * 10 + (Ord(Line[P]) - Ord('0'));
        Inc(P);
      end;
    H := I;
    if (W <= 0) or (H <= 0) then
      raise Exception.Create('bad gray8 size: ' + FileName);

    SetLength(Bytes, W * H);
    FS.ReadBuffer(Bytes[0], W * H);
    Result := TRasterPlane8.Create;
    Result.SetSize(W, H, 0);
    Move(Bytes[0], Result.Bits^, W * H);
  finally
    FS.Free;
  end;
end;

function DcPatchOf(const Src: TRasterPlane8; const PX, PY, Size: Integer): TRasterPlane8;
var
  R, SY, SX, X0, X1: Integer;
  SrcRow, DstRow: PByte;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Size, Size, 0);
  X0 := Max(0, -PX);
  X1 := Min(Size, Src.Width - PX);
  for R := 0 to Size - 1 do
    begin
      SY := PY + R;
      if (SY < 0) or (SY >= Src.Height) or (X1 <= X0) then
        Continue;
      SrcRow := Src.ScanLine[SY];
      DstRow := Result.ScanLine[R];
      for SX := X0 to X1 - 1 do
        DstRow[SX] := SrcRow[PX + SX];
    end;
end;

function DcTilesOf(const Src: TRasterPlane8; const ClassIndex, Size,
  Stride: Integer): TDcPatchArray;
var
  X, Y, N: Integer;
begin
  SetLength(Result, 0);
  N := 0;
  Y := 0;
  while Y + Size <= Src.Height do
    begin
      X := 0;
      while X + Size <= Src.Width do
        begin
          SetLength(Result, N + 1);
          Result[N].ClassIndex := ClassIndex;
          Result[N].X := X;
          Result[N].Y := Y;
          Inc(N);
          Inc(X, Stride);
        end;
      Inc(Y, Stride);
    end;
end;

function DcHogOf(const Patch: TRasterPlane8): TCVTOOLHOGDescriptor;
begin
  Result := HOGDescriptorPlane(Patch, DcHogCell, DcHogBlock, DcHogBlockStride,
    DcHogBins, 0.2);
end;

function DcSurfOf(const Patch: TRasterPlane8): TDcDoubleArray;
var
  Keys: TCVTOOLKeyPointArray;
  I, B: Integer;
  SumResp, SumSize, Ang: Double;
  Hist: array [0 .. DcSurfBins - 1] of Double;
  Best: Double;
begin
  SetLength(Result, DcSurfBins + DcSurfExtra);
  FillChar(Result[0], Length(Result) * SizeOf(Double), 0);
  Keys := SurfDetectPlane(Patch, DcSurfHessian, DcSurfOctaves, DcSurfLayers, True);
  if Length(Keys) = 0 then
    Exit;
  SumResp := 0;
  SumSize := 0;
  for I := 0 to DcSurfBins - 1 do
    Hist[I] := 0;
  for I := 0 to Length(Keys) - 1 do
    begin
      SumResp := SumResp + Keys[I].Response;
      SumSize := SumSize + Keys[I].Size;
      Ang := Keys[I].Angle;
      while Ang < 0 do
        Ang := Ang + 360;
      while Ang >= 360 do
        Ang := Ang - 360;
      B := Trunc(Ang / (360 / DcSurfBins));
      if B >= DcSurfBins then
        B := DcSurfBins - 1;
      Hist[B] := Hist[B] + 1;
    end;
  { count is normalised by 20 because a 48 px patch rarely exceeds that }
  Result[0] := Length(Keys) / 20;
  Result[1] := SumSize / Length(Keys) / 10;
  Result[2] := SumResp / Length(Keys) / 400;
  Best := 0;
  for I := 0 to DcSurfBins - 1 do
    begin
      Result[DcSurfExtra + I] := Hist[I] / Length(Keys);
      if Hist[I] > Best then
        Best := Hist[I];
    end;
end;

procedure DcFeatureOf(const Patch: TRasterPlane8; var Vec: TLVec);
var
  Hog: TCVTOOLHOGDescriptor;
  Surf: TDcDoubleArray;
  I: Integer;
begin
  SetLength(Vec, DcFeatureLen);
  Hog := DcHogOf(Patch);
  for I := 0 to Min(Length(Hog), DcHogLen) - 1 do
    Vec[I] := Hog[I];
  for I := Length(Hog) to DcHogLen - 1 do
    Vec[I] := 0;
  Surf := DcSurfOf(Patch);
  for I := 0 to DcSurfBins + DcSurfExtra - 1 do
    Vec[DcHogLen + I] := Surf[I];
end;

function DcBuildDataset(const Files: array of string; out Data: TDcDataset;
  out Errs: string): Boolean;
var
  I, K, N, PX, PY: Integer;
  Plane: TRasterPlane8;
  Tiles: TDcPatchArray;
  Patch: TRasterPlane8;
  Vec: TLVec;
  W, H: Integer;
begin
  Errs := '';
  Result := False;
  Data.PatchCount := 0;
  for I := 0 to DcClassCount - 1 do
    begin
      Data.Planes[I] := nil;
      Data.PlaneW[I] := 0;
      Data.PlaneH[I] := 0;
      Data.ClassCount[I] := 0;
    end;
  SetLength(Data.Patches, 0);
  SetLength(Data.Features, 0);
  SetLength(Data.Labels, 0);

  if Length(Files) < DcClassCount then
    begin
      Errs := 'need ' + IntToStr(DcClassCount) + ' panel files';
      Exit;
    end;

  N := 0;
  for I := 0 to DcClassCount - 1 do
    begin
      if not FileExists(Files[I]) then
        begin
          Errs := 'missing panel: ' + ExtractFileName(Files[I]);
          Exit;
        end;
      Plane := DcLoadPlane(Files[I], W, H);
      Data.Planes[I] := Plane;
      Data.PlaneW[I] := W;
      Data.PlaneH[I] := H;
      Tiles := DcTilesOf(Plane, I, DcPatchPx, DcPatchStride);
      Data.ClassCount[I] := Length(Tiles);
      for K := 0 to Length(Tiles) - 1 do
        begin
          PX := Tiles[K].X;
          PY := Tiles[K].Y;
          Patch := DcPatchOf(Plane, PX, PY, DcPatchPx);
          try
            DcFeatureOf(Patch, Vec);
          finally
            Patch.Free;
          end;
          SetLength(Data.Patches, N + 1);
          Data.Patches[N] := Tiles[K];
          SetLength(Data.Features, N + 1);
          Data.Features[N] := Vec;
          SetLength(Data.Labels, N + 1);
          Data.Labels[N] := I;
          Inc(N);
        end;
    end;
  Data.PatchCount := N;
  Result := N > 0;
end;

procedure DcReleaseDataset(var Data: TDcDataset);
var
  I: Integer;
begin
  for I := 0 to DcClassCount - 1 do
    begin
      Data.Planes[I] := nil;
      Data.PlaneW[I] := 0;
      Data.PlaneH[I] := 0;
      Data.ClassCount[I] := 0;
    end;
  SetLength(Data.Patches, 0);
  SetLength(Data.Features, 0);
  SetLength(Data.Labels, 0);
  Data.PatchCount := 0;
end;

procedure DcSplitData(const Data: TDcDataset; const EveryNth: Integer;
  var TrainIdx, TestIdx: TDcIndexArray);
var
  I, C, Tr, Te: Integer;
  Seen: array [0 .. DcClassCount - 1] of Integer;
begin
  SetLength(TrainIdx, 0);
  SetLength(TestIdx, 0);
  for I := 0 to DcClassCount - 1 do
    Seen[I] := 0;
  Tr := 0;
  Te := 0;
  for I := 0 to Data.PatchCount - 1 do
    begin
      C := Data.Patches[I].ClassIndex;
      Inc(Seen[C]);
      if (Seen[C] mod EveryNth) = 0 then
        begin
          SetLength(TestIdx, Te + 1);
          TestIdx[Te] := I;
          Inc(Te);
        end
      else
        begin
          SetLength(TrainIdx, Tr + 1);
          TrainIdx[Tr] := I;
          Inc(Tr);
        end;
    end;
end;

function DcSubMatrix(const Data: TDcDataset; const Idx: array of Integer): TSamples;
var
  I: Integer;
begin
  SetLength(Result, Length(Idx));
  for I := 0 to Length(Idx) - 1 do
    Result[I] := Data.Features[Idx[I]];
end;

function DcSubLabels(const Data: TDcDataset; const Idx: array of Integer): TLabels;
var
  I: Integer;
begin
  SetLength(Result, Length(Idx));
  for I := 0 to Length(Idx) - 1 do
    Result[I] := Data.Labels[Idx[I]];
end;

function DcTrain(const Data: TDcDataset; const Idx: array of Integer;
  const C, Gamma: Double; const KType: TKernelType): TMultiClassClassifier;
var
  Samples: TSamples;
  Labels: TLabels;
begin
  Samples := DcSubMatrix(Data, Idx);
  Labels := DcSubLabels(Data, Idx);
  Result := TrainMultiClassSVM(Samples, Labels, C, Gamma, KType);
end;

function DcEvaluate(const Classifier: TMultiClassClassifier;
  const Data: TDcDataset; const Idx: array of Integer): TDcConfusion;
var
  I, J, R, Pred, Act, Col: Integer;
  Sample: TSample;
  RowSum, ColSum, P0, Pe: Double;
  N: Integer;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.N := Length(Idx);
  for I := 0 to DcClassCount - 1 do
    for J := 0 to DcClassCount - 1 do
      Result.Matrix[I, J] := 0;
  if Result.N = 0 then
    Exit;

  for I := 0 to Result.N - 1 do
    begin
      Sample := Data.Features[Idx[I]];
      Pred := PredictMultiClassSVM(Classifier, Sample);
      Act := Trunc(Data.Labels[Idx[I]]);
      if (Pred < 0) or (Pred >= DcClassCount) then
        Pred := 0;
      if (Act < 0) or (Act >= DcClassCount) then
        Act := 0;
      Inc(Result.Matrix[Act, Pred]);
      if Pred = Act then
        Inc(Result.Correct);
    end;

  Result.Accuracy := Result.Correct / Result.N;
  Result.ErrorRate := 1 - Result.Accuracy;

  { per class: row = truth, column = prediction }
  for R := 0 to DcClassCount - 1 do
    begin
      RowSum := 0;
      ColSum := 0;
      for J := 0 to DcClassCount - 1 do
        begin
          RowSum := RowSum + Result.Matrix[R, J];
          ColSum := ColSum + Result.Matrix[J, R];
        end;
      if RowSum > 0 then
        Result.Recall[R] := Result.Matrix[R, R] / RowSum
      else
        Result.Recall[R] := 0;
      if ColSum > 0 then
        Result.Precision[R] := Result.Matrix[R, R] / ColSum
      else
        Result.Precision[R] := 0;
    end;

  { Cohen kappa: agreement above chance }
  P0 := Result.Accuracy;
  Pe := 0;
  for R := 0 to DcClassCount - 1 do
    begin
      RowSum := 0;
      Col := 0;
      for J := 0 to DcClassCount - 1 do
        begin
          RowSum := RowSum + Result.Matrix[R, J];
          Col := Col + Result.Matrix[J, R];
        end;
      Pe := Pe + (RowSum / Result.N) * (Col / Result.N);
    end;
  if Pe >= 1 then
    Result.Kappa := 0
  else
    Result.Kappa := (P0 - Pe) / (1 - Pe);
  Result.DistBefore := 0;
end;

function DcLeakCount(const Conf: TDcConfusion): Integer;
begin
  Result := Conf.N - Conf.Correct;
end;

procedure DcTrimFeatures(var Data: TDcDataset; const NewLen: Integer);
var
  I, J, Keep: Integer;
  Vec: TLVec;
begin
  if NewLen <= 0 then
    Exit;
  for I := 0 to Length(Data.Features) - 1 do
    begin
      Keep := Min(NewLen, Length(Data.Features[I]));
      SetLength(Vec, Keep);
      for J := 0 to Keep - 1 do
        Vec[J] := Data.Features[I][J];
      Data.Features[I] := Vec;
    end;
end;

procedure DcCloneFeatures(const Src: TDcDataset; var Dst: TDcDataset);
var
  I, J, K: Integer;
  Vec: TLVec;
begin
  Dst.PatchCount := Src.PatchCount;
  for I := 0 to DcClassCount - 1 do
    begin
      Dst.Planes[I] := nil;
      Dst.PlaneW[I] := Src.PlaneW[I];
      Dst.PlaneH[I] := Src.PlaneH[I];
      Dst.ClassCount[I] := Src.ClassCount[I];
    end;
  SetLength(Dst.Patches, Length(Src.Patches));
  for I := 0 to Length(Src.Patches) - 1 do
    Dst.Patches[I] := Src.Patches[I];
  SetLength(Dst.Labels, Length(Src.Labels));
  for I := 0 to Length(Src.Labels) - 1 do
    Dst.Labels[I] := Src.Labels[I];
  SetLength(Dst.Features, Length(Src.Features));
  for I := 0 to Length(Src.Features) - 1 do
    begin
      K := Length(Src.Features[I]);
      SetLength(Vec, K);
      for J := 0 to K - 1 do
        Vec[J] := Src.Features[I][J];
      Dst.Features[I] := Vec;
    end;
end;

function DcEscapeCost(const Conf: TDcConfusion; const DefectsPerRoll,
  RollsPerDay, YuanPerEscape: Double): Double;
begin
  Result := Conf.ErrorRate * DefectsPerRoll * RollsPerDay * YuanPerEscape;
end;

function DcPenaltyDrift(const Conf: TDcConfusion): Double;
var
  R, C: Integer;
  Total: Double;
begin
  Result := 0;
  if Conf.N <= 0 then
    Exit;
  Total := 0;
  for R := 0 to DcClassCount - 1 do
    for C := 0 to DcClassCount - 1 do
      if (R <> C) and (Conf.Matrix[R, C] > 0) then
        Total := Total + Conf.Matrix[R, C] * Abs(DcPenaltyPoints(R) -
          DcPenaltyPoints(C));
  Result := Total / Conf.N;
end;

initialization

end.
