unit _184_Learn_DocumentClustering_Logic;

{$MODE DELPHI}{$H+}

{ ------------------------------------------------------------------------------
  Support-ticket topic clustering: synthetic ticket text -> TF-IDF matrix ->
  KMeans++ -> PCA 2-D projection.

  This demo deliberately owns the text-to-vector step.  Z.Learn supplies the
  clustering and PCA primitives, but TF-IDF, L2 normalisation and the purity /
  silhouette evaluation are explicit here so the numeric behaviour is visible.

  Data are synthetic.  Ground-truth topics are used only for evaluation; the
  clustering algorithm never sees the topic label.
  ------------------------------------------------------------------------------ }

interface

uses
  LearnDemo.Canvas,
  SysUtils, Classes, Math, LearnDemo.Diagnostics,
  Z.Core, Z.Learn.Type_LIB, Z.Learn.KM, Z.Learn, Z.MemoryRaster, Z.Geometry2D;

const
  TOPIC_COUNT = 6;
  DOCS_PER_TOPIC = 80;
  DOCUMENT_COUNT = TOPIC_COUNT * DOCS_PER_TOPIC;
  TOPIC_TERM_COUNT = 6;
  COMMON_TERM_COUNT = 12;
  VOCABULARY_SIZE = TOPIC_COUNT * TOPIC_TERM_COUNT + COMMON_TERM_COUNT;
  TOKENS_PER_DOCUMENT = 16;

type
  TVocabularyArray = array of string;

  TDocument = record
    Text: string;          // space-separated ticket keywords
    Topic: Integer;        // planted ground truth, 0 .. TOPIC_COUNT-1
    Counts: TKMIntegerArray; // term frequencies, length VOCABULARY_SIZE
  end;

  TDocumentArray = array of TDocument;

  TDocumentClusteringResult = record
    K: Integer;
    VocabularySize: Integer;
    Assign: TKMIntegerArray;          // cluster id per document
    ClusterCounts: array of Integer;
    TopTerms: array of string;        // four strongest terms per cluster
    Centers: TKMFloat2DArray;         // [term, cluster] in TF-IDF space
    EigenValues: TLVec;
    PC1: array of Double;
    PC2: array of Double;
    CenterPC1: array of Double;
    CenterPC2: array of Double;
    Purity: Double;
    Silhouette: Double;
    BuildMs: Int64;
    ClusterMs: Int64;
    Summary: string;
  end;

function GenerateDocuments(const Seed: Integer): TDocumentArray;
function ClusterDocuments(const Documents: TDocumentArray; const K: Integer;
  out Result_: TDocumentClusteringResult): Boolean;
function BuildDocumentChart(const Result_: TDocumentClusteringResult;
  const Width, Height: Integer): TLearnCanvas;
{ Generates the ticket corpus, clusters it and renders the page. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;

implementation

const
  TOPIC_NAMES: array [0 .. TOPIC_COUNT - 1] of string = (
    'Billing', 'Delivery', 'Account', 'Technical', 'Refund', 'Security');

  { Six discriminative terms per topic.  The vocabulary is intentionally small
    and disjoint so the demo can show exactly why TF-IDF separates the topics. }
  TOPIC_TERMS: array [0 .. TOPIC_COUNT - 1, 0 .. TOPIC_TERM_COUNT - 1] of string = (
    ('invoice', 'payment', 'charge', 'tax', 'receipt', 'balance'),
    ('parcel', 'courier', 'shipment', 'late', 'address', 'tracking'),
    ('password', 'login', 'profile', 'email', 'verify', 'locked'),
    ('crash', 'error', 'server', 'latency', 'database', 'timeout'),
    ('refund', 'return', 'warranty', 'exchange', 'damaged', 'policy'),
    ('fraud', 'phishing', 'breach', 'suspicious', 'access', 'alert'));

  COMMON_TERMS: array [0 .. COMMON_TERM_COUNT - 1] of string = (
    'customer', 'please', 'team', 'issue', 'urgent', 'again',
    'today', 'yesterday', 'help', 'status', 'contact', 'reply');

function BuildVocabulary: TVocabularyArray;
var
  t, j, idx: Integer;
begin
  SetLength(Result, VOCABULARY_SIZE);
  idx := 0;
  for t := 0 to TOPIC_COUNT - 1 do
    for j := 0 to TOPIC_TERM_COUNT - 1 do
      begin
        Result[idx] := TOPIC_TERMS[t, j];
        Inc(idx);
      end;
  for j := 0 to COMMON_TERM_COUNT - 1 do
    begin
      Result[idx] := COMMON_TERMS[j];
      Inc(idx);
    end;
end;

function GenerateDocuments(const Seed: Integer): TDocumentArray;
var
  vocabulary: TVocabularyArray;
  i, t, d, k, termIndex, topicBase, commonBase: Integer;
  counts: TKMIntegerArray;
  text: string;

  procedure AppendToken(const Index: Integer);
  begin
    Inc(counts[Index]);
    if text <> '' then
        text := text + ' ';
    text := text + vocabulary[Index];
  end;

begin
  { The demo uses the Z.Core MT19937 stream so a seed reproduces the exact
    same ticket corpus on every run.  Delphi's RandSeed is not used here. }
  TMT19937.SetSeed(Seed);
  vocabulary := BuildVocabulary;
  SetLength(Result, DOCUMENT_COUNT);
  i := 0;
  for t := 0 to TOPIC_COUNT - 1 do
    begin
      topicBase := t * TOPIC_TERM_COUNT;
      commonBase := TOPIC_COUNT * TOPIC_TERM_COUNT;
      for d := 0 to DOCS_PER_TOPIC - 1 do
        begin
          SetLength(counts, VOCABULARY_SIZE);
          FillChar(counts[0], VOCABULARY_SIZE * SizeOf(Integer), 0);
          text := '';

          { Ten topic terms create the signal; six common terms create the
            shared boilerplate that TF-IDF must down-weight. }
          for k := 0 to 9 do
            begin
              termIndex := topicBase + TMT19937.Rand32(TOPIC_TERM_COUNT);
              AppendToken(termIndex);
            end;
          for k := 0 to 5 do
            begin
              termIndex := commonBase + TMT19937.Rand32(COMMON_TERM_COUNT);
              AppendToken(termIndex);
            end;

          Result[i].Text := text;
          Result[i].Topic := t;
          Result[i].Counts := counts;
          Inc(i);
        end;
    end;
end;

procedure BuildTfidfMatrix(const Documents: TDocumentArray;
  const VocabularySize: Integer; out Matrix: TLMatrix; out DocumentFrequency: TKMIntegerArray);
var
  i, j, docLength: Integer;
  tf, idf, norm: Double;
begin
  SetLength(DocumentFrequency, VocabularySize);
  FillChar(DocumentFrequency[0], VocabularySize * SizeOf(Integer), 0);
  for i := 0 to High(Documents) do
    for j := 0 to VocabularySize - 1 do
      if Documents[i].Counts[j] > 0 then
          Inc(DocumentFrequency[j]);

  SetLength(Matrix, Length(Documents), VocabularySize);
  for i := 0 to High(Documents) do
    begin
      docLength := 0;
      for j := 0 to VocabularySize - 1 do
          Inc(docLength, Documents[i].Counts[j]);
      if docLength = 0 then
          docLength := 1;

      for j := 0 to VocabularySize - 1 do
        begin
          if Documents[i].Counts[j] = 0 then
              Matrix[i][j] := 0.0
          else
            begin
              tf := Documents[i].Counts[j] / docLength;
              { Smooth IDF keeps every term finite even when it occurs in all
                documents.  The +1 floor prevents common terms from becoming
                zero-weight noise. }
              idf := Ln((1.0 + Length(Documents)) / (1.0 + DocumentFrequency[j])) + 1.0;
              Matrix[i][j] := tf * idf;
            end;
        end;

      { L2 normalise every document.  Euclidean KMeans on unit rows is then
        equivalent to cosine clustering, which is the standard text metric. }
      norm := 0.0;
      for j := 0 to VocabularySize - 1 do
          norm := norm + Sqr(Matrix[i][j]);
      norm := Sqrt(norm);
      if norm > 1E-12 then
        for j := 0 to VocabularySize - 1 do
            Matrix[i][j] := Matrix[i][j] / norm;
    end;
end;

function ComputeSilhouette(const Matrix: TLMatrix; const Assign: TKMIntegerArray;
  const K: Integer): Double;
var
  i, j, c, v: Integer;
  own: Integer;
  distance, a, b, meanOther, s: Double;
  sums: array of Double;
  counts: array of Integer;
begin
  Result := 0.0;
  if (Length(Matrix) < 2) or (K < 2) then
      Exit;

  for i := 0 to High(Matrix) do
    begin
      SetLength(sums, K);
      SetLength(counts, K);
      for c := 0 to K - 1 do
        begin
          sums[c] := 0.0;
          counts[c] := 0;
        end;

      for j := 0 to High(Matrix) do
        begin
          if i = j then
              Continue;
          distance := 0.0;
          for v := 0 to High(Matrix[i]) do
              distance := distance + Sqr(Matrix[i][v] - Matrix[j][v]);
          distance := Sqrt(distance);
          c := Assign[j];
          if (c >= 0) and (c < K) then
            begin
              sums[c] := sums[c] + distance;
              Inc(counts[c]);
            end;
        end;

      own := Assign[i];
      if (own < 0) or (own >= K) or (counts[own] = 0) then
        begin
          s := 0.0;
        end
      else
        begin
          a := sums[own] / counts[own];
          if counts[own] = 1 then
              { A singleton cluster has no within-cluster neighbour.  Defining
                its silhouette as zero is the standard convention. }
              s := 0.0
          else
            begin
              b := MaxDouble;
              for c := 0 to K - 1 do
                if (c <> own) and (counts[c] > 0) then
                  begin
                    meanOther := sums[c] / counts[c];
                    if meanOther < b then
                        b := meanOther;
                  end;

              if b = MaxDouble then
                  s := 0.0
              else if (a > 0.0) or (b > 0.0) then
                  s := (b - a) / Max(a, b)
              else
                  s := 0.0;
            end;
        end;
      Result := Result + s;
    end;

  Result := Result / Length(Matrix);
end;

function ShortenText(const Text: string; const MaxChars: Integer): string;
begin
  if Length(Text) <= MaxChars then
      Result := Text
  else
      Result := Copy(Text, 1, MaxChars - 3) + '...';
end;

function ClusterDocuments(const Documents: TDocumentArray; const K: Integer;
  out Result_: TDocumentClusteringResult): Boolean;
var
  vocabulary: TVocabularyArray;
  matrix, pcaMatrix, basis: TLMatrix;
  documentFrequency: TKMIntegerArray;
  means: TLVec;
  i, j, c, rc, info, n, vocabularySize: Integer;
  counts2D: array of array of Integer;
  bestCount, sumCount, bestTerm, selected: Integer;
  scores: array of Double;
  bestScore: Double;
  used: array of Boolean;
  watch: TStopwatch;
begin
  Result := False;
  Result_ := Default(TDocumentClusteringResult);
  n := Length(Documents);
  if (n < K) or (K < 2) or (K > 8) then
      Exit;

  vocabulary := BuildVocabulary;
  vocabularySize := Length(vocabulary);
  Result_.K := K;
  Result_.VocabularySize := vocabularySize;

  { Data generation has already consumed its own MT19937 stream.  Re-seeding
    here makes KMeans++ restarts reproducible independently from the corpus. }
  TMT19937.SetSeed(77113);

  watch := TStopwatch.StartNew;
  BuildTfidfMatrix(Documents, vocabularySize, matrix, documentFrequency);
  watch.Stop;
  Result_.BuildMs := watch.ElapsedMilliseconds;

  watch := TStopwatch.StartNew;
  rc := KMeansCluster(matrix, vocabularySize, K, 8, Result_.Centers, Result_.Assign);
  watch.Stop;
  Result_.ClusterMs := watch.ElapsedMilliseconds;
  if rc <> 1 then
      Exit;

  SetLength(Result_.ClusterCounts, K);
  for c := 0 to K - 1 do
      Result_.ClusterCounts[c] := 0;
  for i := 0 to n - 1 do
    if (Result_.Assign[i] >= 0) and (Result_.Assign[i] < K) then
        Inc(Result_.ClusterCounts[Result_.Assign[i]]);

  { Purity: assign each ground-truth topic to its majority discovered cluster.
    This is an evaluation-only mapping and does not affect the clustering. }
  SetLength(counts2D, TOPIC_COUNT, K);
  for i := 0 to TOPIC_COUNT - 1 do
    for c := 0 to K - 1 do
        counts2D[i][c] := 0;
  for i := 0 to n - 1 do
    if (Documents[i].Topic >= 0) and (Documents[i].Topic < TOPIC_COUNT) and
      (Result_.Assign[i] >= 0) and (Result_.Assign[i] < K) then
        Inc(counts2D[Documents[i].Topic, Result_.Assign[i]]);

  sumCount := 0;
  for i := 0 to TOPIC_COUNT - 1 do
    begin
      bestCount := -1;
      for c := 0 to K - 1 do
        if counts2D[i][c] > bestCount then
            bestCount := counts2D[i][c];
      Inc(sumCount, bestCount);
    end;
  Result_.Purity := sumCount / n;

  { Cluster keywords: sum TF-IDF weight per term inside the cluster.  Common
    boilerplate has low IDF, so discriminative topic terms rise to the top. }
  SetLength(Result_.TopTerms, K);
  for c := 0 to K - 1 do
    begin
      SetLength(scores, vocabularySize);
      for j := 0 to vocabularySize - 1 do
          scores[j] := 0.0;
      for i := 0 to n - 1 do
        if Result_.Assign[i] = c then
          for j := 0 to vocabularySize - 1 do
              scores[j] := scores[j] + matrix[i][j];

      SetLength(used, vocabularySize);
      for j := 0 to vocabularySize - 1 do
          used[j] := False;

      Result_.TopTerms[c] := '';
      for selected := 0 to 3 do
        begin
          bestScore := -1.0;
          bestTerm := -1;
          for j := 0 to vocabularySize - 1 do
            if (not used[j]) and (scores[j] > bestScore) then
              begin
                bestScore := scores[j];
                bestTerm := j;
              end;
          if bestTerm >= 0 then
            begin
              used[bestTerm] := True;
              if Result_.TopTerms[c] <> '' then
                  Result_.TopTerms[c] := Result_.TopTerms[c] + ' ';
              Result_.TopTerms[c] := Result_.TopTerms[c] + vocabulary[bestTerm];
            end;
        end;
    end;

  { PCA is fitted on the centred TF-IDF matrix.  KMeans itself ran on the
    uncentred unit rows; centring is required by PCA, not by KMeans. }
  SetLength(pcaMatrix, n, vocabularySize);
  SetLength(means, vocabularySize);
  for j := 0 to vocabularySize - 1 do
    begin
      means[j] := 0.0;
      for i := 0 to n - 1 do
          means[j] := means[j] + matrix[i][j];
      means[j] := means[j] / n;
    end;
  for i := 0 to n - 1 do
    for j := 0 to vocabularySize - 1 do
        pcaMatrix[i][j] := matrix[i][j] - means[j];

  info := PCA(pcaMatrix, n, vocabularySize, Result_.EigenValues, basis);
  if not (info in [1, 2]) then
      Exit;

  SetLength(Result_.PC1, n);
  SetLength(Result_.PC2, n);
  for i := 0 to n - 1 do
    begin
      Result_.PC1[i] := 0.0;
      Result_.PC2[i] := 0.0;
      for j := 0 to vocabularySize - 1 do
        begin
          Result_.PC1[i] := Result_.PC1[i] + pcaMatrix[i][j] * basis[j, 0];
          Result_.PC2[i] := Result_.PC2[i] + pcaMatrix[i][j] * basis[j, 1];
        end;
    end;

  SetLength(Result_.CenterPC1, K);
  SetLength(Result_.CenterPC2, K);
  for c := 0 to K - 1 do
    begin
      Result_.CenterPC1[c] := 0.0;
      Result_.CenterPC2[c] := 0.0;
      for j := 0 to vocabularySize - 1 do
        begin
          Result_.CenterPC1[c] := Result_.CenterPC1[c] +
            (Result_.Centers[j, c] - means[j]) * basis[j, 0];
          Result_.CenterPC2[c] := Result_.CenterPC2[c] +
            (Result_.Centers[j, c] - means[j]) * basis[j, 1];
        end;
    end;

  watch := TStopwatch.StartNew;
  Result_.Silhouette := ComputeSilhouette(matrix, Result_.Assign, K);
  watch.Stop;

  Result_.Summary := Format(
    'documents=%d  vocabulary=%d  k=%d  purity=%.4f  silhouette=%.4f  build=%d ms  kmeans=%d ms',
    [n, vocabularySize, K, Result_.Purity, Result_.Silhouette,
     Result_.BuildMs, Result_.ClusterMs]);

  Result := True;
end;

function ClusterColor(const Index: Integer): TRasterColor;
begin
  case Index mod 6 of
    0: Result := RasterColor(255, 99, 72, 255);
    1: Result := RasterColor(64, 196, 255, 255);
    2: Result := RasterColor(255, 205, 86, 255);
    3: Result := RasterColor(99, 224, 143, 255);
    4: Result := RasterColor(196, 132, 255, 255);
  else
    Result := RasterColor(255, 148, 210, 255);
  end;
end;

function MinMaxVec(const Values: array of Double; out MinValue, MaxValue: Double): Boolean;
var
  i: Integer;
begin
  Result := False;
  MinValue := 0.0;
  MaxValue := 0.0;
  if Length(Values) = 0 then
      Exit;
  MinValue := Values[0];
  MaxValue := Values[0];
  for i := 1 to High(Values) do
    begin
      if Values[i] < MinValue then
          MinValue := Values[i];
      if Values[i] > MaxValue then
          MaxValue := Values[i];
    end;
  Result := True;
end;

function BuildDocumentChart(const Result_: TDocumentClusteringResult;
  const Width, Height: Integer): TLearnCanvas;
const
  LeftPanelX = 20;
  LeftPanelY = 88;
  LeftPanelW = 552;
  LeftPanelH = 470;
  PlotX = 64;
  PlotY = 132;
  PlotW = 466;
  PlotH = 388;
  RightPanelX = 584;
  RightPanelY = 88;
  RightPanelW = 336;
  RightPanelH = 470;
var
  i, c, rowY: Integer;
  minX, maxX, minY, maxY, dx, dy, px, py: Double;
  centersX, centersY: Double;
  summaryFirstLine: string;
  buildLabel: string;
begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, RasterColor(14, 18, 26, 255));

  Result.DrawText('Support-ticket topic clustering', 20, 14, 20,
    RasterColor(235, 240, 250, 255));
  Result.DrawText(
    'Synthetic tickets -> TF-IDF -> KMeans++ -> PCA 2-D.  Ground truth is used only for purity.',
    20, 44, 12, RasterColor(130, 145, 170, 255));

  summaryFirstLine := Result_.Summary;
  if Pos(sLineBreak, summaryFirstLine) > 0 then
      summaryFirstLine := Copy(summaryFirstLine, 1, Pos(sLineBreak, summaryFirstLine) - 1);
  Result.DrawText(summaryFirstLine, 20, 66, 12, RasterColor(180, 190, 210, 255));

  { Left: PCA projection. }
  Result.FillRect(LeftPanelX, LeftPanelY, LeftPanelX + LeftPanelW,
    LeftPanelY + LeftPanelH, RasterColor(20, 26, 38, 255));
  if not MinMaxVec(Result_.PC1, minX, maxX) then
      Exit;
  if not MinMaxVec(Result_.PC2, minY, maxY) then
      Exit;
  dx := maxX - minX;
  dy := maxY - minY;
  if dx < 1E-9 then
      dx := 1.0;
  if dy < 1E-9 then
      dy := 1.0;

  Result.FillRect(PlotX, PlotY, PlotX + PlotW, PlotY + PlotH,
    RasterColor(25, 32, 45, 255));
  for i := 0 to 5 do
    begin
      px := PlotX + PlotW * i / 5;
      py := PlotY + PlotH * i / 5;
      Result.LineF(px, PlotY, px, PlotY + PlotH, RasterColor(48, 58, 76, 255), False);
      Result.LineF(PlotX, py, PlotX + PlotW, py, RasterColor(48, 58, 76, 255), False);
    end;
  Result.LineF(PlotX, PlotY + PlotH, PlotX + PlotW, PlotY + PlotH,
    RasterColor(160, 170, 190, 255), False);
  Result.LineF(PlotX, PlotY, PlotX, PlotY + PlotH, RasterColor(160, 170, 190, 255), False);

  Result.DrawText('TF-IDF PCA projection (first two components)', PlotX, 106, 14,
    RasterColor(210, 220, 235, 255));
  Result.DrawText('PC1', PlotX + PlotW div 2 - 12, PlotY + PlotH + 8, 13,
    RasterColor(160, 170, 190, 255));
  Result.DrawText('PC2', 18, PlotY + PlotH div 2, 13,
    RasterColor(160, 170, 190, 255));

  for i := 0 to High(Result_.PC1) do
    begin
      px := PlotX + (Result_.PC1[i] - minX) / dx * PlotW;
      py := PlotY + PlotH - ((Result_.PC2[i] - minY) / dy * PlotH);
      Result.FillCircle(Make2DPoint(px, py), 3.2,
        ClusterColor(Result_.Assign[i]));
    end;

  for c := 0 to Result_.K - 1 do
    begin
      centersX := PlotX + (Result_.CenterPC1[c] - minX) / dx * PlotW;
      centersY := PlotY + PlotH - ((Result_.CenterPC2[c] - minY) / dy * PlotH);
      Result.DrawCircle(Make2DPoint(centersX, centersY), 9.0,
        RasterColor(255, 255, 255, 255));
      Result.DrawText(Format('C%d', [c]), centersX + 11, centersY - 7, 12,
        RasterColor(255, 255, 255, 255));
    end;

  { Right: keywords and evaluation. }
  Result.FillRect(RightPanelX, RightPanelY, RightPanelX + RightPanelW,
    RightPanelY + RightPanelH, RasterColor(20, 26, 38, 255));
  Result.DrawText('Cluster keywords', RightPanelX + 16, 106, 16,
    RasterColor(210, 220, 235, 255));
  for c := 0 to Result_.K - 1 do
    begin
      rowY := 136 + c * 56;
      Result.FillRect(RightPanelX + 16, rowY, RightPanelX + 26, rowY + 10,
        ClusterColor(c));
      Result.DrawText(Format('C%d  n=%d', [c, Result_.ClusterCounts[c]]),
        RightPanelX + 34, rowY - 2, 13, RasterColor(235, 240, 250, 255));
      Result.DrawText(ShortenText(Result_.TopTerms[c], 44),
        RightPanelX + 34, rowY + 17, 11, RasterColor(150, 165, 190, 255));
    end;

  Result.DrawText(Format('purity = %.4f', [Result_.Purity]),
    RightPanelX + 16, 474, 13, RasterColor(180, 190, 210, 255));
  Result.DrawText(Format('silhouette = %.4f', [Result_.Silhouette]),
    RightPanelX + 16, 496, 13, RasterColor(180, 190, 210, 255));
  Result.DrawText(Format('TF-IDF terms = %d', [Result_.VocabularySize]),
    RightPanelX + 16, 518, 13, RasterColor(180, 190, 210, 255));
  Result.DrawText(Format('KMeans k = %d, restarts = 8', [Result_.K]),
    RightPanelX + 16, 540, 13, RasterColor(180, 190, 210, 255));

  { Bottom strip: dataset provenance and timing. }
  Result.DrawText(Format('documents = %d   topics = %d   vocabulary = %d   seeded synthetic tickets',
    [DOCUMENT_COUNT, TOPIC_COUNT, VOCABULARY_SIZE]), 20, 584, 13,
    RasterColor(160, 175, 200, 255));
  if Result_.BuildMs > 0 then
      buildLabel := Format('%d ms', [Result_.BuildMs])
  else
      buildLabel := '<1 ms';
  Result.DrawText(Format('build = %s   KMeans = %d ms   silhouette is measured on L2-normalised TF-IDF rows',
    [buildLabel, Result_.ClusterMs]), 20, 608, 12,
    RasterColor(130, 145, 170, 255));
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Documents: TDocumentArray;
  R: TDocumentClusteringResult;
begin
  Result := nil;
  Documents := GenerateDocuments(20261124);
  if not ClusterDocuments(Documents, TOPIC_COUNT, R) then
      Exit;
  Result := BuildDocumentChart(R, Width, Height);
end;

function RunSelfTest: string;
var
  Documents: TDocumentArray;
  R: TDocumentClusteringResult;
  SL: TStringList;
  OK, Pass: Boolean;
  C: Integer;
begin
  Documents := GenerateDocuments(20261124);
  OK := ClusterDocuments(Documents, TOPIC_COUNT, R);
  Pass := OK and (R.Purity >= 0.85) and (R.Silhouette >= 0.20) and
    (Length(R.PC1) = Length(Documents));

  SL := TStringList.Create;
  try
    SL.Add('DOCUMENT_CLUSTERING_SELFTEST');
    SL.Add(Format('documents=%d', [Length(Documents)]));
    SL.Add(Format('topics=%d', [TOPIC_COUNT]));
    SL.Add(Format('vocabulary=%d', [VOCABULARY_SIZE]));
    SL.Add(Format('model_ok=%s', [BoolToStr(OK, True)]));
    if OK then
      begin
        SL.Add(Format('k=%d', [R.K]));
        SL.Add(Format('purity=%.4f', [R.Purity]));
        SL.Add(Format('silhouette=%.4f', [R.Silhouette]));
        SL.Add(Format('build_ms=%d', [R.BuildMs]));
        SL.Add(Format('cluster_ms=%d', [R.ClusterMs]));
        SL.Add(Format('pc1_len=%d', [Length(R.PC1)]));
        SL.Add(Format('pc2_len=%d', [Length(R.PC2)]));
        for C := 0 to R.K - 1 do
          begin
            SL.Add(Format('cluster%d_count=%d', [C, R.ClusterCounts[C]]));
            SL.Add(Format('cluster%d_top=%s', [C, R.TopTerms[C]]));
          end;
      end;
    SL.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    SL.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := SL.Text;
  finally
    SL.Free;
  end;
end;

end.

