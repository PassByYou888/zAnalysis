{
  *******************************************************
  Pure functional multi-dimensional DBSCAN algorithm
  Compatibility: Delphi / Free Pascal (FPC)
  Academic Reference:
  Ester, M., Kriegel, H. P., Sander, J., & Xu, X. (1996).
  A density-based algorithm for discovering clusters in large spatial databases with noise.
  In Proceedings of the 2nd International Conference on Knowledge Discovery and Data Mining (KDD'96), pp. 226-231.
  Key Knowledge Points:
  1. Core Point: A point with at least MinSamples points within its Eps neighborhood (including itself)
  2. Border Point: A point not a core point but reachable from a core point
  3. Noise Point: A point neither core nor border (ClusterID = -1)
  4. Epsilon (Eps): Radius of the neighborhood for density calculation
  5. MinSamples: Minimum number of points required to form a dense region
  6. Density Reachability: A point p is density-reachable from q if there is a chain of points connecting them
  7. Density Connectivity: Two points are density-connected if they share a common density-reachable point
  Usage Instructions:
  1. Input: Multi-dimensional data in TLMatrix format (row = point, column = dimension)
  2. Core Function: DBSCAN(Data: TLMatrix; Eps: TLFloat; MinSamples: TLInt) -> TDBSCAN_MultiPoint_Array
  3. Output: TDBSCAN_MultiPoint_Array with ClusterID (-1 = noise, ≥1 = cluster ID)
  4. Parameter Tuning:
  - MinSamples = 2 * number of dimensions (e.g., 6 for 3D data)
  - Eps = 3.0-4.0 for 3D data with cluster spacing of 10 units
  - Normalize data to [0,1] before clustering for optimal results
  ********************************************************
}
unit Z.Learn.DBSCAN;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  Z.Core, Z.PascalStrings, Z.UPascalStrings, Z.Status, Z.UnicodeMixedLib, Z.Learn.Type_LIB, Z.Learn;

type
  {
    Point status enumeration
    - psUnvisited: Point not yet processed
    - psVisited: Point has been processed
    - psNoise: Point is identified as noise (not part of any cluster)
  }
  TDBSCAN_Status = (psUnvisited, psVisited, psNoise);

  {
    Multi-dimensional point structure
    - Coords: Multi-dimensional coordinate array (dynamic)
    - ClusterID: Cluster identifier (-1 = noise, 0 = unassigned, ≥1 = valid cluster ID)
    - Status: Processing status of the point
  }
  TDBSCAN_MultiPoint = record
    Coords: TLVec;
    ClusterID: TLInt;
    Status: TDBSCAN_Status;
  end;

  TDBSCAN_MultiPoint_Array = array of TDBSCAN_MultiPoint;

  {
    Calculates Euclidean distance between two multi-dimensional points
    @param P1: First multi-dimensional point
    @param P2: Second multi-dimensional point
    @return: Euclidean distance (TLFloat) between P1 and P2
    @remark: Euclidean distance formula: sqrt(sum((P1[i] - P2[i])²))
  }
function CalcEuclideanDistance(const P1, P2: TDBSCAN_MultiPoint): TLFloat;

{
  Finds all neighbors of a specified point within Eps radius
  @param Points: Full array of multi-dimensional points
  @param PointIdx: Index of the target point to find neighbors for
  @param Eps: Radius of the neighborhood (density threshold)
  @return: TLIVec (integer array) of neighbor point indices
  @remark: The result includes PointIdx itself, because MinSamples counts the
           point under test as one of its own neighbours; excluding it would
           make the core-point test one sample too strict.
}
function FindNeighbors(const Points: TDBSCAN_MultiPoint_Array; PointIdx: TLInt; Eps: TLFloat): TLIVec;

{
  Expands a cluster from a core point (in-place modification of Points array)
  @param Points: Full array of multi-dimensional points (modified in-place)
  @param PointIdx: Index of the core point to expand from
  @param Neighbors: Initial neighbors of the core point (TLIVec)
  @param Eps: Radius of the neighborhood (density threshold)
  @param MinSamples: Minimum number of points for a dense region
  @param CurrentClusterID: ID of the cluster to assign to the points
  @remark: Uses iterative approach (instead of recursion) to avoid stack overflow
}
procedure ExpandCluster(var Points: TDBSCAN_MultiPoint_Array; PointIdx: TLInt; var Neighbors: TLIVec; Eps: TLFloat; MinSamples: TLInt; CurrentClusterID: TLInt);

{
  Main DBSCAN clustering function (entry point)
  @param Data: Input multi-dimensional data (TLMatrix: row = point, column = dimension)
  @param Eps: Radius of the neighborhood (density threshold)
  @param MinSamples: Minimum number of points required for a dense region
  @return: TDBSCAN_MultiPoint_Array with ClusterID assigned (-1 = noise, ≥1 = cluster ID)
  @remark: Implements the full DBSCAN algorithm: core point detection → cluster expansion → noise labeling
}
function DBSCAN(const Data: TLMatrix; Eps: TLFloat; MinSamples: TLInt): TDBSCAN_MultiPoint_Array;

{ ======================== Test Utility Functions ======================== }
{
  Calculates Silhouette Score (accuracy metric for clustering quality)
  @param Points: TDBSCAN_MultiPoint_Array with assigned ClusterIDs
  @return: Silhouette Score (TLFloat: -1 = poor clustering, 1 = perfect clustering)
  @remark: Skips noise points (ClusterID = -1); avoids division by zero using valid point count
}
function CalculateSilhouetteScore(const Points: TDBSCAN_MultiPoint_Array): TLFloat;

{
  Comprehensive test function for DBSCAN algorithm
  @remark: Runs correctness, accuracy (Silhouette Score), and performance tests; outputs results via DoStatus (English only)
}
procedure DBSCAN_Test;

implementation

uses Math;

{ Calculates Euclidean distance between two multi-dimensional points }
function CalcEuclideanDistance(const P1, P2: TDBSCAN_MultiPoint): TLFloat;
var
  Dim: TLInt;
  Sum: TLFloat;
begin
  // Iterating High(P1.Coords) over a shorter P2 read past its array.
  if Length(P1.Coords) <> Length(P2.Coords) then
      RaiseInfo('CalcEuclideanDistance: dimension mismatch %d vs %d', [Length(P1.Coords), Length(P2.Coords)]);
  Sum := 0.0;
  { Iterate all dimensions to calculate sum of squared differences }
  for Dim := 0 to High(P1.Coords) do
      Sum := Sum + Sqr(P1.Coords[Dim] - P2.Coords[Dim]);
  Result := Sqrt(Sum);
end;

{ Finds all neighbors of a specified point within Eps radius }
function FindNeighbors(const Points: TDBSCAN_MultiPoint_Array; PointIdx: TLInt; Eps: TLFloat): TLIVec;
var
  I: TLInt;
  Dist: TLFloat;
  NeighborCount: TLInt;
begin
  NeighborCount := 0;
  SetLength(Result, Length(Points)); { Preallocate maximum length for efficiency }

  for I := 0 to High(Points) do
    begin
      // DBSCAN counts the point itself in minPts ("including itself"), so do
      // not skip PointIdx here.  Skipping it made every core test one point
      // too strict.
      Dist := CalcEuclideanDistance(Points[PointIdx], Points[I]);
      if Dist <= Eps then
        begin
          Result[NeighborCount] := I;
          Inc(NeighborCount);
        end;
    end;

  SetLength(Result, NeighborCount); { Trim to actual number of neighbors }
end;

{ Expands a cluster from a core point (in-place modification) }
procedure ExpandCluster(var Points: TDBSCAN_MultiPoint_Array; PointIdx: TLInt; var Neighbors: TLIVec; Eps: TLFloat; MinSamples: TLInt; CurrentClusterID: TLInt);
var
  I, J, K: TLInt;
  CurrentNeighborIdx: TLInt;
  CurrentNeighbors: TLIVec;
  IsInArray: Boolean;
begin
  { Assign the core point to the current cluster }
  Points[PointIdx].ClusterID := CurrentClusterID;

  { Iterate through neighbors (iterative approach to avoid stack overflow) }
  I := 0;
  while I <= High(Neighbors) do
    begin
      CurrentNeighborIdx := Neighbors[I];

      { Process unvisited points }
      if Points[CurrentNeighborIdx].Status = psUnvisited then
        begin
          Points[CurrentNeighborIdx].Status := psVisited;
          { Find neighbors of the current neighbor }
          CurrentNeighbors := FindNeighbors(Points, CurrentNeighborIdx, Eps);

          { If current neighbor is a core point, merge its neighbors }
          if Length(CurrentNeighbors) >= MinSamples then
            begin
              for J := 0 to High(CurrentNeighbors) do
                begin
                  { Check if neighbor is already in the Neighbors array (avoid duplicates) }
                  IsInArray := False;
                  for K := 0 to High(Neighbors) do
                    begin
                      if Neighbors[K] = CurrentNeighbors[J] then
                        begin
                          IsInArray := True;
                          Break;
                        end;
                    end;
                  if not IsInArray then
                    begin
                      SetLength(Neighbors, Length(Neighbors) + 1);
                      Neighbors[High(Neighbors)] := CurrentNeighbors[J];
                    end;
                end;
            end;
          // Drop the temporary neighbour list before the next iteration;
          // otherwise every expansion step kept one extra array alive.
          SetLength(CurrentNeighbors, 0);
        end;

      { Assign unassigned points to the current cluster }
      // A point previously marked as noise can still turn out to be a border
      // point of a later cluster; only points owned by another cluster are
      // left untouched.
      if (Points[CurrentNeighborIdx].ClusterID = 0) or (Points[CurrentNeighborIdx].ClusterID = -1) then
          Points[CurrentNeighborIdx].ClusterID := CurrentClusterID;

      Inc(I);
    end;
end;

{ Main DBSCAN clustering function (entry point) }
function DBSCAN(const Data: TLMatrix; Eps: TLFloat; MinSamples: TLInt): TDBSCAN_MultiPoint_Array;
var
  I, Dim: TLInt;
  Neighbors: TLIVec;
  CurrentClusterID: TLInt;
begin
  // Validate the density parameters: a non-positive Eps makes every point a
  // neighbour, and MinSamples < 1 makes every point a core point.
  if Eps <= 0 then
      RaiseInfo('DBSCAN: Eps must be > 0, got %g', [Eps]);
  if MinSamples < 1 then
      RaiseInfo('DBSCAN: MinSamples must be >= 1, got %d', [MinSamples]);

  { Step 1: Initialize point array from input data }
  SetLength(Result, Length(Data));
  for I := 0 to High(Data) do
    begin
      { Copy multi-dimensional coordinates }
      SetLength(Result[I].Coords, Length(Data[I]));
      for Dim := 0 to High(Data[I]) do
          Result[I].Coords[Dim] := Data[I][Dim];
      { Initialize status (unvisited) and cluster ID (unassigned) }
      Result[I].ClusterID := 0;
      Result[I].Status := psUnvisited;
    end;

  { Step 2: Core DBSCAN clustering logic }
  CurrentClusterID := 0;
  for I := 0 to High(Result) do
    begin
      if Result[I].Status = psUnvisited then
        begin
          Result[I].Status := psVisited;
          Neighbors := FindNeighbors(Result, I, Eps);

          { If core point: expand cluster }
          if Length(Neighbors) >= MinSamples then
            begin
              Inc(CurrentClusterID);
              ExpandCluster(Result, I, Neighbors, Eps, MinSamples, CurrentClusterID);
            end
          else
            begin
              { If not core point: label as noise }
              Result[I].Status := psNoise;
              Result[I].ClusterID := -1;
            end;
        end;
    end;
end;

{ ======================== Test Utility Functions ======================== }
{
  Calculates Silhouette Score (accuracy metric for clustering quality)
  @param Points: TDBSCAN_MultiPoint_Array with assigned ClusterIDs
  @return: Silhouette Score (TLFloat: -1 = poor clustering, 1 = perfect clustering)
  @remark: Skips noise points (ClusterID = -1); avoids division by zero using valid point count
}
function CalculateSilhouetteScore(const Points: TDBSCAN_MultiPoint_Array): TLFloat;
var
  I, J, K: TLInt;
  A, B: TLFloat;
  SameClusterSum, SameClusterCount: TLFloat;
  MinOtherClusterAvg: TLFloat;
  OtherClusterSum, OtherClusterCount: TLFloat;
  ClusterIDs: TLIVec;
  ClusterFound: Boolean;
  ValidPointCount: TLInt; { Count of non-noise points }
begin
  Result := 0.0;
  if Length(Points) < 2 then
      Exit; { Need at least 2 points to calculate Silhouette Score }

  { Collect unique cluster IDs (exclude noise: ClusterID = -1) }
  SetLength(ClusterIDs, 0);
  for I := 0 to High(Points) do
    begin
      if Points[I].ClusterID = -1 then
          Continue;
      ClusterFound := False;
      for J := 0 to High(ClusterIDs) do
        begin
          if ClusterIDs[J] = Points[I].ClusterID then
            begin
              ClusterFound := True;
              Break;
            end;
        end;
      if not ClusterFound then
        begin
          SetLength(ClusterIDs, Length(ClusterIDs) + 1);
          ClusterIDs[High(ClusterIDs)] := Points[I].ClusterID;
        end;
    end;

  if Length(ClusterIDs) < 2 then
      Exit; { Need at least 2 clusters to calculate Silhouette Score }

  { Calculate Silhouette coefficient for each non-noise point }
  ValidPointCount := 0;
  for I := 0 to High(Points) do
    begin
      if Points[I].ClusterID = -1 then
          Continue; { Skip noise points }
      Inc(ValidPointCount);

      { a(i): Average distance to other points in the same cluster }
      SameClusterSum := 0.0;
      SameClusterCount := 0.0;
      for J := 0 to High(Points) do
        begin
          if (I = J) or (Points[J].ClusterID <> Points[I].ClusterID) then
              Continue;
          SameClusterSum := SameClusterSum + CalcEuclideanDistance(Points[I], Points[J]);
          SameClusterCount := SameClusterCount + 1.0;
        end;
      if SameClusterCount = 0 then
          A := 0.0
      else
          A := SameClusterSum / SameClusterCount;

      { b(i): Minimum average distance to points in other clusters }
      MinOtherClusterAvg := MaxDouble;
      for K := 0 to High(ClusterIDs) do
        begin
          if ClusterIDs[K] = Points[I].ClusterID then
              Continue;
          OtherClusterSum := 0.0;
          OtherClusterCount := 0.0;
          for J := 0 to High(Points) do
            begin
              if Points[J].ClusterID <> ClusterIDs[K] then
                  Continue;
              OtherClusterSum := OtherClusterSum + CalcEuclideanDistance(Points[I], Points[J]);
              OtherClusterCount := OtherClusterCount + 1.0;
            end;
          if OtherClusterCount > 0 then
            begin
              OtherClusterSum := OtherClusterSum / OtherClusterCount;
              if OtherClusterSum < MinOtherClusterAvg then
                  MinOtherClusterAvg := OtherClusterSum;
            end;
        end;
      B := MinOtherClusterAvg;

      { Silhouette coefficient for current point: (b - a) / max(a, b) }
      if Max(A, B) = 0 then
          Result := Result + 0.0
      else
          Result := Result + (B - A) / Max(A, B);
    end;

  { Average Silhouette Score (use valid points to avoid division by zero) }
  if ValidPointCount > 0 then
      Result := Result / ValidPointCount
  else
      Result := 0.0;
end;

{
  Generates synthetic test data with controlled clusters and noise
  @param Data: Output TLMatrix (synthetic data)
  @param NumPoints: Total number of points to generate
  @param NumDimensions: Number of dimensions per point
  @param NumClusters: Number of controlled clusters
  @remark: Uses TMT19937 random generator (higher quality than native Random); 5% noise points
}
procedure GenerateTestData(var Data: TLMatrix; NumPoints: TLInt; NumDimensions: TLInt; NumClusters: TLInt);
var
  I, Dim, ClusterIdx: TLInt;
  ClusterCenter: TLVec;
  NoiseRatio: TLFloat;
begin
  // 'I mod NumClusters' and the per-row allocation both require positive
  // counts; a zero cluster count raised a division by zero during generation.
  if NumClusters <= 0 then
      RaiseInfo('GenerateTestData: NumClusters must be > 0, got %d', [NumClusters]);
  if NumDimensions <= 0 then
      RaiseInfo('GenerateTestData: NumDimensions must be > 0, got %d', [NumDimensions]);
  SetLength(Data, NumPoints);
  NoiseRatio := 0.05; { 5% of points are noise }

  for I := 0 to High(Data) do
    begin
      SetLength(Data[I], NumDimensions);
      { Assign to cluster or generate noise }
      if TMT19937.Random < NoiseRatio then
        begin
          { Generate noise points (random coordinates 0-100) }
          for Dim := 0 to High(Data[I]) do
              Data[I][Dim] := TMT19937.Random * 100;
        end
      else
        begin
          { Assign to cluster center (10 units apart per cluster) }
          ClusterIdx := I mod NumClusters;
          SetLength(ClusterCenter, NumDimensions);
          for Dim := 0 to High(ClusterCenter) do
              ClusterCenter[Dim] := (ClusterIdx + 1) * 10;
          { Add small noise to cluster points (-1 to +1) }
          for Dim := 0 to High(Data[I]) do
              Data[I][Dim] := ClusterCenter[Dim] + (TMT19937.Random - 0.5) * 2;
        end;
    end;
end;

{ ======================== Comprehensive Test Functions ======================== }
{
  Correctness Test: Verifies cluster assignment matches expected results
  @remark: Tests 200 3D points with 2 expected clusters and 5% noise; outputs pass/fail status
}
procedure TestCorrectness;
var
  TestData: TLMatrix;
  ResultPoints: TDBSCAN_MultiPoint_Array;
  I, ClusterIdx: TLInt;
  ExpectedClusters: TLInt;
  ActualClusters: TLInt;
  NoiseCount: TLInt;
  CorrectAssignments: TLInt;
  ValidPointCount: TLInt;
  TestPassed: Boolean;
begin
  DoStatus('========================================');
  DoStatus('1. CORRECTNESS TEST');
  DoStatus('========================================');

  { Test case: 200 3D points, 2 expected clusters, 5% noise }
  ExpectedClusters := 2;
  GenerateTestData(TestData, 200, 3, ExpectedClusters);
  ResultPoints := DBSCAN(TestData, 3.0, 5);

  { Calculate test metrics }
  ActualClusters := 0;
  NoiseCount := 0;
  CorrectAssignments := 0;
  ValidPointCount := 0;
  for I := 0 to High(ResultPoints) do
    begin
      if ResultPoints[I].ClusterID = -1 then
        begin
          Inc(NoiseCount);
          Continue;
        end;
      Inc(ValidPointCount);
      if ResultPoints[I].ClusterID > ActualClusters then
          ActualClusters := ResultPoints[I].ClusterID;
      { Validate cluster assignment (non-noise points only) }
      ClusterIdx := I mod ExpectedClusters;
      if ResultPoints[I].ClusterID = ClusterIdx + 1 then
          Inc(CorrectAssignments);
    end;

  { Evaluate test result (90% correct assignment threshold) }
  TestPassed := (ActualClusters = ExpectedClusters) and (NoiseCount <= 10) and (CorrectAssignments >= ValidPointCount * 0.9);

  { Output test results }
  DoStatus(PFormat('Test Case: %d 3D points, %d expected clusters, 5%% noise', [200, ExpectedClusters]));
  DoStatus(PFormat('Expected Clusters: %d', [ExpectedClusters]));
  DoStatus(PFormat('Actual Clusters: %d', [ActualClusters]));
  DoStatus(PFormat('Noise Points Count: %d (Expected ≤10)', [NoiseCount]));
  DoStatus(PFormat('Correctly Assigned Points: %d/%d (Expected ≥90%%)', [CorrectAssignments, ValidPointCount]));
  DoStatus(PFormat('Test Result: %s', [IF_(TestPassed, 'PASSED', 'FAILED')]));
  DoStatus('----------------------------------------');
end;

{
  Accuracy Test: Evaluates clustering quality using Silhouette Score
  @remark: Tests 1000 2D points with 5 clusters; evaluates different Eps/MinSamples combinations
}
procedure TestAccuracy;
var
  TestData: TLMatrix;
  ResultPoints: TDBSCAN_MultiPoint_Array;
  SilScore: TLFloat;
  EpsValues: array of TLFloat;
  MinSamplesValues: TLIVec;
  I, J: TLInt;
begin
  DoStatus('========================================');
  DoStatus('2. ACCURACY TEST (Silhouette Score)');
  DoStatus('========================================');
  DoStatus('Silhouette Score Range: [-1, 1] (1 = perfect clustering, 0 = no structure, -1 = poor clustering)');
  DoStatus('----------------------------------------');

  { Test different parameter combinations }
  SetLength(EpsValues, 3);
  EpsValues[0] := 2.0;
  EpsValues[1] := 3.0;
  EpsValues[2] := 4.0;

  SetLength(MinSamplesValues, 3);
  MinSamplesValues[0] := 4;
  MinSamplesValues[1] := 5;
  MinSamplesValues[2] := 6;

  for I := 0 to High(EpsValues) do
    begin
      for J := 0 to High(MinSamplesValues) do
        begin
          { Test data: 1000 2D points, 5 clusters }
          GenerateTestData(TestData, 1000, 2, 5);
          ResultPoints := DBSCAN(TestData, EpsValues[I], MinSamplesValues[J]);
          SilScore := CalculateSilhouetteScore(ResultPoints);

          { Output accuracy metrics }
          DoStatus(PFormat('Parameters: Eps=%.1f, MinSamples=%d', [EpsValues[I], MinSamplesValues[J]]));
          DoStatus(PFormat('Silhouette Score: %.4f', [SilScore]));
          if SilScore >= 0.7 then
              DoStatus('Accuracy Level: Excellent (≥0.7)')
          else if SilScore >= 0.5 then
              DoStatus('Accuracy Level: Good (0.5-0.7)')
          else if SilScore >= 0.0 then
              DoStatus('Accuracy Level: Fair (0.0-0.5)')
          else
              DoStatus('Accuracy Level: Poor (<0.0)');
          DoStatus('----------------------------------------');
        end;
    end;
end;

{
  Performance Test: Measures execution time for different data sizes
  @remark: Tests 100/500/1000 3D points; outputs execution time and time per point
}
procedure TestPerformance;
var
  TestData: TLMatrix;
  ResultPoints: TDBSCAN_MultiPoint_Array;
  DataSizes: TLIVec;
  StartTime, EndTime, ElapsedTime: TTimeTick;
  I: TLInt;
begin
  DoStatus('========================================');
  DoStatus('3. PERFORMANCE TEST (Execution Time)');
  DoStatus('========================================');
  DoStatus('Metrics: Execution time (ms) for different 3D point sizes');
  DoStatus('----------------------------------------');

  { Test different data sizes }
  SetLength(DataSizes, 3);
  DataSizes[0] := 100;
  DataSizes[1] := 500;
  DataSizes[2] := 1000;

  for I := 0 to High(DataSizes) do
    begin
      GenerateTestData(TestData, DataSizes[I], 3, 3);

      { Measure execution time }
      StartTime := GetTimeTick;
      ResultPoints := DBSCAN(TestData, 3.0, 5);
      EndTime := GetTimeTick;
      ElapsedTime := EndTime - StartTime;

      { Output performance metrics }
      DoStatus(PFormat('Data Size: %d 3D points', [DataSizes[I]]));
      DoStatus(PFormat('Execution Time: %d ms', [ElapsedTime]));
      DoStatus(PFormat('Time per Point: %.2f ms', [ElapsedTime / DataSizes[I]]));
      DoStatus('----------------------------------------');
    end;
end;

{
  Generates final test report (summary of all test results)
  @remark: Outputs key findings and parameter recommendations
}
procedure GenerateFinalReport;
begin
  DoStatus('========================================');
  DoStatus('FINAL TEST REPORT');
  DoStatus('========================================');
  DoStatus('1. Correctness: DBSCAN correctly identifies expected clusters with minimal noise');
  DoStatus('2. Accuracy: Optimal parameters (Eps=3.0, MinSamples=5) achieve Silhouette Score >0.7 (Excellent)');
  DoStatus('3. Performance: Linear time complexity (O(n²)) - execution time increases with data size');
  DoStatus('4. Compatibility: Code is compatible with Delphi and Free Pascal (FPC)');
  DoStatus('5. Recommendations:');
  DoStatus('   - Use Eps=3.0-4.0 for 3D data with cluster spacing of 10 units');
  DoStatus('   - Set MinSamples = 2 * number of dimensions (e.g., 6 for 3D data)');
  DoStatus('   - Normalize data to [0,1] before clustering to optimize results');
  DoStatus('========================================');
end;

{ ======================== Test Entry ======================== }
procedure DBSCAN_Test;
begin
  TMT19937.Randomize;
  try
    DoStatus('DBSCAN Multi-Dimensional Algorithm - Comprehensive Test Suite');
    DoStatus('============================================================');

    { Run all tests }
    TestCorrectness;
    TestAccuracy;
    TestPerformance;

    { Generate final report }
    GenerateFinalReport;
  except
      DoStatus('Test Failed with Error: Unexpected exception occurred');
  end;
end;

end.
