unit Z.DrawEngine.Chart.Learn;
{ Learn-algorithm chart recipes.

  A recipe turns a table plus parameters into a chart window: it calls the
  algorithm from the Learn library, derives a small table from the result and
  hands the window a chart type and params. Recipes live in a registry, so a
  host (or the ScriptChart front end) can add one without touching this unit.

  First batch:
    correlation  Pearson or Spearman matrix      -> heatmap
    normal       empirical density + normal pdf  -> two line series
    describe     mean and standard deviation     -> two bar series
    kmeans       two columns into k clusters       -> one tinted scatter
    spc          one column against I-MR limits   -> a run chart with markers
    survival     durations and events             -> a Kaplan-Meier staircase
    elbow        inertia against k                -> a line, so k is chosen from the bend
    logrank      two arms, one test               -> two staircases plus chi2 and p
    xbar         subgroups, mean and range        -> two run charts with R-bar limits
    pareto       category totals, running share   -> bars, a share line and the cutoff
    trend        two columns, one straight line   -> the cloud plus the fitted line
}

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{$DEFINE Z_DRAWENGINE_CHART_LEARN}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib,
  Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.Window,
  Z.Learn, Z.Learn.KDTree, Z.Learn.Type_LIB, Z.Learn.KM, Z.Learn.Survival,
  Z.Industry.Common, Z.Industry.SPC;

type
  { A recipe produces a chart for one window. It must not free the cell; the
    board owns it. Params is the usual ';' separated name=value list. }
  TChartLearnRecipe = class(TCore_Object_Intermediate)
  public
    { Name the recipe is registered under, e.g. 'correlation'. }
    function RecipeName: SystemString; virtual; abstract;
    { Which Learn functions it calls, shown in diagnostics. }
    function Algorithm: SystemString; virtual;
    function Description: SystemString; virtual;
    function Build(const AData: TChartDataTable; const AParams: SystemString;
      const ACell: TChartBoardCell): Boolean; virtual; abstract;
  end;

  TChartLearnRecipes = class
  private
    class var FList: TCore_StringList;
    class function GetList: TCore_StringList;
  public
    { The registry owns the recipe; Unregister hands it back. }
    class function Register(const ARecipe: TChartLearnRecipe): Boolean;
    class function Unregister(const AName: SystemString): TChartLearnRecipe;
    class function Find(const AName: SystemString): TChartLearnRecipe;
    class function Names: TCore_StringList;
    class procedure Shutdown;
  end;

{ Builds a chart for AName into ACell. Returns False for an unknown recipe or
  a table that does not carry the columns the recipe needs. }
function ChartLearnBuild(const AName: SystemString; const AData: TChartDataTable;
  const ACell: TChartBoardCell; const AParams: SystemString = ''): Boolean;

{ Parameter helpers shared by the recipes and useful to any caller that keeps
  params in the same ';' separated form as the chart series do. }
function ChartLearnParamText(const AParams, AName, ADefault: SystemString): SystemString;
function ChartLearnParamFloat(const AParams, AName: SystemString; const ADefault: Double): Double;
function ChartLearnParamInt(const AParams, AName: SystemString; const ADefault: Integer): Integer;

{ Numeric columns of a table that are not listed in AExclude, in table order. }
function ChartLearnNumericColumns(const AData: TChartDataTable;
  const AExclude: TChartStringArray): TChartStringArray;

{ Reads a numeric column into a Learn vector; rows without a value are skipped
  and the count is returned in N. Returns False when the column is missing. }
function ChartLearnColumnVector(const AData: TChartDataTable; const AName: SystemString;
  out V: TLVec; out N: Integer): Boolean;

{ Mean and sample standard deviation of a filled vector. }
procedure ChartLearnMeanStd(const V: TLVec; const N: Integer;
  out AMean, AStd: Double);

implementation

uses
  Z.DrawEngine.Chart.Heatmap, Z.DrawEngine.Chart.Line, Z.DrawEngine.Chart.Bar;

{ ---------------------------------------------------------------------------- }
{ Parameters                                                                   }
{ ---------------------------------------------------------------------------- }

function SplitParams(const AParams: SystemString): TChartStringArray;
var
  Rest, Part: SystemString;
  P: Integer;
begin
  SetLength(Result, 0);
  Rest := AParams;
  while Rest <> '' do
  begin
    P := Pos(';', Rest);
    if P = 0 then
    begin
      SetLength(Result, Length(Result) + 1);
      Result[High(Result)] := Rest;
      Break;
    end;
    Part := Copy(Rest, 1, P - 1);
    SetLength(Result, Length(Result) + 1);
    Result[High(Result)] := Part;
    Rest := Copy(Rest, P + 1, MaxInt);
  end;
end;

function ChartLearnParamText(const AParams, AName, ADefault: SystemString): SystemString;
var
  Items: TChartStringArray;
  I, P: Integer;
begin
  Result := ADefault;
  Items := SplitParams(AParams);
  for I := 0 to High(Items) do
  begin
    P := Pos('=', Items[I]);
    if P <= 0 then
      Continue;
    if SameText(Trim(Copy(Items[I], 1, P - 1)), AName) then
      Exit(Trim(Copy(Items[I], P + 1, MaxInt)));
  end;
end;

function ChartLearnParamFloat(const AParams, AName: SystemString; const ADefault: Double): Double;
var
  S: SystemString;
  Candidate: Double;
begin
  S := ChartLearnParamText(AParams, AName, '');
  Candidate := StrToFloatDef(S, ADefault);
  Result := Candidate;
end;

function ChartLearnParamInt(const AParams, AName: SystemString; const ADefault: Integer): Integer;
begin
  Result := Round(ChartLearnParamFloat(AParams, AName, ADefault));
end;

{ ---------------------------------------------------------------------------- }
{ Column helpers                                                               }
{ ---------------------------------------------------------------------------- }

function ChartLearnNumericColumns(const AData: TChartDataTable;
  const AExclude: TChartStringArray): TChartStringArray;
var
  I, J: Integer;
  Col: TChartColumn;
  Excluded: Boolean;
begin
  SetLength(Result, 0);
  if AData = nil then
    Exit;
  for I := 0 to AData.ColumnCount - 1 do
  begin
    Col := AData.Columns[I];
    if Col.Kind <> cckNumber then
      Continue;
    Excluded := False;
    for J := 0 to High(AExclude) do
      if SameText(AExclude[J], Col.Name) then
        Excluded := True;
    if Excluded then
      Continue;
    SetLength(Result, Length(Result) + 1);
    Result[High(Result)] := Col.Name;
  end;
end;

function ChartLearnColumnVector(const AData: TChartDataTable; const AName: SystemString;
  out V: TLVec; out N: Integer): Boolean;
var
  Col: TChartColumn;
  I, K: Integer;
begin
  Result := False;
  SetLength(V, 0);
  N := 0;
  if AData = nil then
    Exit;
  Col := AData.FindColumn(AName);
  if Col = nil then
    Exit;
  K := 0;
  SetLength(V, AData.RowCount);
  for I := 0 to AData.RowCount - 1 do
    if Col.HasValue(I) then
    begin
      V[K] := Col.Numbers[I];
      Inc(K);
    end;
  N := K;
  SetLength(V, K);
  Result := K > 0;
end;

procedure ChartLearnMeanStd(const V: TLVec; const N: Integer;
  out AMean, AStd: Double);
var
  I: Integer;
  Sum, SumSq: Double;
begin
  AMean := 0;
  AStd := 0;
  if N <= 0 then
    Exit;
  Sum := 0;
  SumSq := 0;
  for I := 0 to N - 1 do
  begin
    Sum := Sum + V[I];
    SumSq := SumSq + V[I] * V[I];
  end;
  AMean := Sum / N;
  if N > 1 then
    AStd := Sqrt(Max(0.0, (SumSq - N * AMean * AMean) / (N - 1)));
end;

{ ---------------------------------------------------------------------------- }
{ Recipe base                                                                  }
{ ---------------------------------------------------------------------------- }

function TChartLearnRecipe.Algorithm: SystemString;
begin
  Result := 'none';
end;

function TChartLearnRecipe.Description: SystemString;
begin
  Result := '';
end;

{ ---------------------------------------------------------------------------- }
{ correlation                                                                  }
{ ---------------------------------------------------------------------------- }

type
  TChartLearnCorrelationRecipe = class(TChartLearnRecipe)
  public
    function RecipeName: SystemString; override;
    function Algorithm: SystemString; override;
    function Description: SystemString; override;
    function Build(const AData: TChartDataTable; const AParams: SystemString;
      const ACell: TChartBoardCell): Boolean; override;
  end;

function TChartLearnCorrelationRecipe.RecipeName: SystemString;
begin
  Result := 'correlation';
end;

function TChartLearnCorrelationRecipe.Algorithm: SystemString;
begin
  Result := 'Z.Learn.PearsonCorrelation / SpearmanRankCorrelation';
end;

function TChartLearnCorrelationRecipe.Description: SystemString;
begin
  Result := 'Correlation matrix of the numeric columns, drawn as a diverging heatmap.';
end;

function TChartLearnCorrelationRecipe.Build(const AData: TChartDataTable;
  const AParams: SystemString; const ACell: TChartBoardCell): Boolean;
var
  Cols: TChartStringArray;
  V1, V2: TLVec;
  N1, N2, I, J, Row: Integer;
  Method: SystemString;
  R: Double;
  Derived: TChartDataTable;
begin
  Result := False;
  Cols := ChartLearnNumericColumns(AData, nil);
  if Length(Cols) < 2 then
  begin
    ACell.Caption := ACell.Caption + ' (needs two numeric columns)';
    Exit;
  end;
  Method := LowerCase(ChartLearnParamText(AParams, 'method', 'pearson'));

  Derived := TChartDataTable.Create;
  try
    Derived.AddColumn('row', cckText);
    Derived.AddColumn('col', cckText);
    Derived.AddColumn('r', cckNumber);
    Row := 0;
    for I := 0 to High(Cols) do
      for J := 0 to High(Cols) do
      begin
        if not ChartLearnColumnVector(AData, Cols[I], V1, N1) then
          Continue;
        if not ChartLearnColumnVector(AData, Cols[J], V2, N2) then
          Continue;
        if N1 <> N2 then
        begin
          { Two columns with different row coverage cannot be paired without
            inventing values, so the cell stays empty instead. }
          ACell.Caption := ACell.Caption + ' (uneven row coverage)';
          Exit;
        end;
        if SameText(Method, 'spearman') then
          R := Z.Learn.SpearmanRankCorrelation(V1, V2, N1)
        else
          R := Z.Learn.PearsonCorrelation(V1, V2, N1);
        Derived.AddRow;
        Derived.SetText('row', Row, Cols[I]);
        Derived.SetText('col', Row, Cols[J]);
        Derived.SetNumber('r', Row, R);
        Inc(Row);
      end;
    if Row = 0 then
      Exit;
    Derived.RowCount := Row;
    ChartBoardCopyData(Derived, ACell.Chart.Data);
    ACell.Chart.AddSeries('heatmap', 'row', 'r',
      'ycat=col;diverging=true;showvalues=true;valueformat=0.00;gap=2;cellborder=false');
    ACell.Caption := Format('%s (%s)', [ACell.Caption, Method]);
    Result := True;
  finally
    Derived.Free;
  end;
end;

{ ---------------------------------------------------------------------------- }
{ normal                                                                       }
{ ---------------------------------------------------------------------------- }

type
  TChartLearnNormalRecipe = class(TChartLearnRecipe)
  public
    function RecipeName: SystemString; override;
    function Algorithm: SystemString; override;
    function Description: SystemString; override;
    function Build(const AData: TChartDataTable; const AParams: SystemString;
      const ACell: TChartBoardCell): Boolean; override;
  end;

function TChartLearnNormalRecipe.RecipeName: SystemString;
begin
  Result := 'normal';
end;

function TChartLearnNormalRecipe.Algorithm: SystemString;
begin
  Result := 'Z.Learn.NormalDistribution';
end;

function TChartLearnNormalRecipe.Description: SystemString;
begin
  Result := 'Empirical density of a column against the fitted normal density.';
end;

function TChartLearnNormalRecipe.Build(const AData: TChartDataTable;
  const AParams: SystemString; const ACell: TChartBoardCell): Boolean;
var
  Column: SystemString;
  Report: SystemString;
  V: TLVec;
  N, Bins, I, BinIndex, Row, RowCount: Integer;
  AMean, AStd, Lo, Hi, Step, Width: Double;
  Counts: array of Integer;
  Derived: TChartDataTable;
  Density: Double;
begin
  Result := False;
  Report := ChartLearnParamText(AParams, 'column', '');
  if Report <> '' then
    Column := Report
  else
  begin
    { No column given: the first numeric column is the natural default, which
      keeps 'data + algorithm' usable without extra wiring. }
    Column := '';
    for I := 0 to AData.ColumnCount - 1 do
      if AData.Columns[I].Kind = cckNumber then
      begin
        Column := AData.Columns[I].Name;
        Break;
      end;
  end;
  if not ChartLearnColumnVector(AData, Column, V, N) then
  begin
    ACell.Caption := ACell.Caption + ' (no numeric column)';
    Exit;
  end;
  Bins := Max(4, Min(48, ChartLearnParamInt(AParams, 'bins', 18)));
  ChartLearnMeanStd(V, N, AMean, AStd);
  if AStd <= ChartEpsilon then
  begin
    ACell.Caption := ACell.Caption + ' (column has no spread)';
    Exit;
  end;

  Lo := V[0];
  Hi := V[0];
  for I := 1 to N - 1 do
  begin
    Lo := Min(Lo, V[I]);
    Hi := Max(Hi, V[I]);
  end;
  { The bins cover roughly four standard deviations, so the tails of the
    fitted curve are visible instead of clipped at the raw range. }
  Lo := Min(Lo, AMean - 4 * AStd);
  Hi := Max(Hi, AMean + 4 * AStd);
  Step := (Hi - Lo) / Bins;
  Width := Step;
  SetLength(Counts, Bins);
  for I := 0 to Bins - 1 do
    Counts[I] := 0;
  for I := 0 to N - 1 do
  begin
    BinIndex := Trunc((V[I] - Lo) / Step);
    if BinIndex < 0 then
      BinIndex := 0;
    if BinIndex > Bins - 1 then
      BinIndex := Bins - 1;
    Inc(Counts[BinIndex]);
  end;

  Derived := TChartDataTable.Create;
  try
    Derived.AddColumn('x', cckNumber);
    Derived.AddColumn('empirical', cckNumber);
    Derived.AddColumn('normal', cckNumber);
    RowCount := Bins;
    for I := 0 to Bins - 1 do
    begin
      Density := Counts[I] / (N * Width);
      Derived.AddRow;
      Derived.SetNumber('x', I, Lo + (I + 0.5) * Step);
      Derived.SetNumber('empirical', I, Density);
      Derived.SetNumber('normal', I, 0);
    end;
    Derived.RowCount := RowCount;
    { The fitted curve is sampled on the same x grid, so the two series share
      one axis and one scale. }
    for I := 0 to Bins - 1 do
      Derived.SetNumber('normal', I,
        Z.Learn.NormalDistribution((Derived.GetNumber('x', I) - AMean) / AStd) / AStd);
    ChartBoardCopyData(Derived, ACell.Chart.Data);
    ACell.Chart.AddSeries('line', 'x', 'empirical', 'marker=none;linewidth=1.6');
    ACell.Chart.AddSeries('line', 'x', 'normal', 'marker=none;linewidth=2.2;dash=1');
    ACell.Caption := Format('%s  %s  mu=%.2f sigma=%.2f n=%d',
      [ACell.Caption, Column, AMean, AStd, N]);
    Result := True;
  finally
    Derived.Free;
  end;
end;

{ ---------------------------------------------------------------------------- }
{ describe                                                                     }
{ ---------------------------------------------------------------------------- }

type
  TChartLearnDescribeRecipe = class(TChartLearnRecipe)
  public
    function RecipeName: SystemString; override;
    function Algorithm: SystemString; override;
    function Description: SystemString; override;
    function Build(const AData: TChartDataTable; const AParams: SystemString;
      const ACell: TChartBoardCell): Boolean; override;
  end;

function TChartLearnDescribeRecipe.RecipeName: SystemString;
begin
  Result := 'describe';
end;

function TChartLearnDescribeRecipe.Algorithm: SystemString;
begin
  Result := 'sample mean and standard deviation (ChartLearnMeanStd)';
end;

function TChartLearnDescribeRecipe.Description: SystemString;
begin
  Result := 'Mean and standard deviation of every numeric column, drawn as bars.';
end;

function TChartLearnDescribeRecipe.Build(const AData: TChartDataTable;
  const AParams: SystemString; const ACell: TChartBoardCell): Boolean;
var
  Cols: TChartStringArray;
  V: TLVec;
  N, I, Row: Integer;
  AMean, AStd: Double;
  Derived: TChartDataTable;
begin
  Result := False;
  Cols := ChartLearnNumericColumns(AData, nil);
  if Length(Cols) = 0 then
  begin
    ACell.Caption := ACell.Caption + ' (no numeric column)';
    Exit;
  end;
  Derived := TChartDataTable.Create;
  try
    Derived.AddColumn('column', cckText);
    Derived.AddColumn('mean', cckNumber);
    Derived.AddColumn('std', cckNumber);
    Row := 0;
    for I := 0 to High(Cols) do
    begin
      if not ChartLearnColumnVector(AData, Cols[I], V, N) then
        Continue;
      ChartLearnMeanStd(V, N, AMean, AStd);
      Derived.AddRow;
      Derived.SetText('column', Row, Cols[I]);
      Derived.SetNumber('mean', Row, AMean);
      Derived.SetNumber('std', Row, AStd);
      Inc(Row);
    end;
    if Row = 0 then
      Exit;
    Derived.RowCount := Row;
    ChartBoardCopyData(Derived, ACell.Chart.Data);
    ACell.Chart.AddSeries('bar', 'column', 'mean', 'barwidth=0.36');
    ACell.Chart.AddSeries('bar', 'column', 'std', 'barwidth=0.36');
    ACell.Caption := Format('%s  (%d columns)', [ACell.Caption, Row]);
    Result := True;
  finally
    Derived.Free;
  end;
end;

{ ---------------------------------------------------------------------------- }
{ kmeans                                                                       }
{ ---------------------------------------------------------------------------- }

type
  TChartLearnKMeansRecipe = class(TChartLearnRecipe)
  public
    function RecipeName: SystemString; override;
    function Algorithm: SystemString; override;
    function Description: SystemString; override;
    function Build(const AData: TChartDataTable; const AParams: SystemString;
      const ACell: TChartBoardCell): Boolean; override;
  end;

function TChartLearnKMeansRecipe.RecipeName: SystemString;
begin
  Result := 'kmeans';
end;

function TChartLearnKMeansRecipe.Algorithm: SystemString;
begin
  Result := 'Z.Learn.KM.KMeansCluster';
end;

function TChartLearnKMeansRecipe.Description: SystemString;
begin
  Result := 'k-means over two numeric columns, drawn as a scatter tinted by cluster.';
end;

function TChartLearnKMeansRecipe.Build(const AData: TChartDataTable;
  const AParams: SystemString; const ACell: TChartBoardCell): Boolean;
var
  XName, YName, Mode, SizesText: SystemString;
  Cols: TChartStringArray;
  XCol, YCol: TChartColumn;
  I, J, Row, K, Restarts, Cluster: Integer;
  Source: TKMFloat2DArray;
  Centroids: TKMFloat2DArray;
  Index: TKMIntegerArray;
  RawX, RawY: array of Double;
  XMin, XMax, YMin, YMax, MX, SX, MY, SY: Double;
  State: ShortInt;
  Derived: TChartDataTable;
  Sizes: array of Integer;
begin
  Result := False;
  { Two columns define a plane, so the recipe needs at least two numeric ones. }
  Cols := ChartLearnNumericColumns(AData, nil);
  if Length(Cols) < 2 then
  begin
    ACell.Caption := ACell.Caption + ' (needs two numeric columns)';
    Exit;
  end;

  XName := ChartLearnParamText(AParams, 'x', '');
  YName := ChartLearnParamText(AParams, 'y', '');
  if XName = '' then
    XName := Cols[0];
  if YName = '' then
    YName := Cols[1];
  XCol := AData.FindColumn(XName);
  if XCol = nil then
  begin
    ACell.Caption := ACell.Caption + ' (unknown x column "' + XName + '")';
    Exit;
  end;
  YCol := AData.FindColumn(YName);
  if YCol = nil then
  begin
    ACell.Caption := ACell.Caption + ' (unknown y column "' + YName + '")';
    Exit;
  end;

  K := Max(1, Min(10, ChartLearnParamInt(AParams, 'k', 3)));
  Restarts := Max(1, Min(32, ChartLearnParamInt(AParams, 'restarts', 4)));
  Mode := LowerCase(ChartLearnParamText(AParams, 'normalize', 'zscore'));

  { Only rows that carry both values can be clustered; a missing half would
    invent a coordinate. The raw pair is kept for the plot, because the scatter
    must show the numbers the reader gave, not the standardised ones. }
  Row := 0;
  SetLength(Source, 0);
  SetLength(RawX, 0);
  SetLength(RawY, 0);
  for I := 0 to AData.RowCount - 1 do
  begin
    if not XCol.HasValue(I) then
      Continue;
    if not YCol.HasValue(I) then
      Continue;
    SetLength(Source, Row + 1);
    SetLength(Source[Row], 2);
    SetLength(RawX, Row + 1);
    SetLength(RawY, Row + 1);
    RawX[Row] := AData.GetNumber(XName, I);
    RawY[Row] := AData.GetNumber(YName, I);
    Source[Row][0] := RawX[Row];
    Source[Row][1] := RawY[Row];
    Inc(Row);
  end;
  if Row < K then
  begin
    ACell.Caption := ACell.Caption + Format(' (only %d complete rows)', [Row]);
    Exit;
  end;

  { The two axes usually live on different scales (money against units), so a
    plain euclidean k-means would only honour the wider one. }
  XMin := RawX[0];
  XMax := RawX[0];
  YMin := RawY[0];
  YMax := RawY[0];
  for I := 1 to Row - 1 do
  begin
    XMin := Min(XMin, RawX[I]);
    XMax := Max(XMax, RawX[I]);
    YMin := Min(YMin, RawY[I]);
    YMax := Max(YMax, RawY[I]);
  end;
  if SameText(Mode, 'none') or SameText(Mode, 'raw') then
  begin
    MX := 0;
    SX := 1;
    MY := 0;
    SY := 1;
  end
  else
  begin
    MX := (XMin + XMax) * 0.5;
    SX := Max(XMax - XMin, ChartEpsilon) * 0.5;
    MY := (YMin + YMax) * 0.5;
    SY := Max(YMax - YMin, ChartEpsilon) * 0.5;
  end;
  for I := 0 to Row - 1 do
  begin
    Source[I][0] := (Source[I][0] - MX) / SX;
    Source[I][1] := (Source[I][1] - MY) / SY;
  end;

  State := KMeansCluster(Source, 2, K, Restarts, Centroids, Index);
  if State <> 1 then
  begin
    ACell.Caption := ACell.Caption + Format(' (kmeans state %d)', [State]);
    Exit;
  end;

  SetLength(Sizes, K);
  for Cluster := 0 to K - 1 do
    Sizes[Cluster] := 0;
  for I := 0 to Row - 1 do
  begin
    J := Index[I];
    if (J >= 0) and (J < K) then
      Inc(Sizes[J]);
  end;
  SizesText := '';
  for Cluster := 0 to K - 1 do
    SizesText := Trim(SizesText + Format(' C%d=%d', [Cluster + 1, Sizes[Cluster]]));

  Derived := TChartDataTable.Create;
  try
    Derived.AddColumn('px', cckNumber);
    Derived.AddColumn('py', cckNumber);
    Derived.AddColumn('cluster', cckText);
    for I := 0 to Row - 1 do
    begin
      J := Index[I];
      if (J < 0) or (J >= K) then
        J := 0;
      Derived.AddRow;
      Derived.SetNumber('px', I, RawX[I]);
      Derived.SetNumber('py', I, RawY[I]);
      Derived.SetText('cluster', I, Format('C%d', [J + 1]));
    end;
    Derived.RowCount := Row;
    ChartBoardCopyData(Derived, ACell.Chart.Data);
    { One scatter, tinted by the cluster column: the group parameter is what
      turns the label into a colour and a legend item. }
    ACell.Chart.AddSeries('scatter', 'px', 'py',
      'group=cluster;markersize=4.8;outline=true');
    ACell.Caption := Format('%s  k=%d  %s vs %s', [ACell.Caption, K, XName, YName]);
    ACell.Chart.SubTitle := Format('k=%d  restarts=%d  %s',
      [K, Restarts, Trim(SizesText)]);
    Result := True;
  finally
    Derived.Free;
  end;
end;

type
  TChartLearnSPCRecipe = class(TChartLearnRecipe)
  public
    function RecipeName: SystemString; override;
    function Algorithm: SystemString; override;
    function Description: SystemString; override;
    function Build(const AData: TChartDataTable; const AParams: SystemString;
      const ACell: TChartBoardCell): Boolean; override;
  end;

function TChartLearnSPCRecipe.RecipeName: SystemString;
begin
  Result := 'spc';
end;

function TChartLearnSPCRecipe.Algorithm: SystemString;
begin
  Result := 'Z.Industry.SPC.BuildIMRChart';
end;

function TChartLearnSPCRecipe.Description: SystemString;
begin
  Result := 'Individuals chart with moving-range limits; out-of-control points marked.';
end;

function TChartLearnSPCRecipe.Build(const AData: TChartDataTable;
  const AParams: SystemString; const ACell: TChartBoardCell): Boolean;
var
  Cols: TChartStringArray;
  ColName: SystemString;
  Col: TChartColumn;
  Values: TIndFloatArray;
  Chart: TIndIMRChart;
  Cap: TIndCapability;
  Sigma, LSL, USL: Double;
  HasLSL, HasUSL, HasCap: Boolean;
  I, N, Flags: Integer;
  Derived: TChartDataTable;
  SubText: SystemString;
begin
  Result := False;
  Cols := ChartLearnNumericColumns(AData, nil);
  if Length(Cols) = 0 then
  begin
    ACell.Caption := ACell.Caption + ' (needs a numeric column)';
    Exit;
  end;
  ColName := ChartLearnParamText(AParams, 'column', '');
  if ColName = '' then
    ColName := Cols[0];
  Col := AData.FindColumn(ColName);
  if Col = nil then
  begin
    ACell.Caption := ACell.Caption + ' (unknown column "' + ColName + '")';
    Exit;
  end;

  Sigma := EnsureRange(ChartLearnParamFloat(AParams, 'sigma', 3.0), 1.0, 6.0);
  HasLSL := ChartLearnParamText(AParams, 'lsl', '') <> '';
  HasUSL := ChartLearnParamText(AParams, 'usl', '') <> '';
  LSL := ChartLearnParamFloat(AParams, 'lsl', 0.0);
  USL := ChartLearnParamFloat(AParams, 'usl', 0.0);

  { Time order comes from row order: an SPC chart is a run chart, so a gap in
    the column is skipped but the sequence of the remaining points is kept. }
  SetLength(Values, 0);
  for I := 0 to AData.RowCount - 1 do
    if Col.HasValue(I) then
    begin
      SetLength(Values, Length(Values) + 1);
      Values[High(Values)] := AData.GetNumber(ColName, I);
    end;
  N := Length(Values);
  if N < 4 then
  begin
    ACell.Caption := ACell.Caption + Format(' (only %d points)', [N]);
    Exit;
  end;

  if not BuildIMRChart(Values, Chart, Sigma) then
  begin
    ACell.Caption := ACell.Caption + ' (chart refused)';
    Exit;
  end;

  Derived := TChartDataTable.Create;
  try
    Derived.AddColumn('step', cckNumber);
    Derived.AddColumn('value', cckNumber);
    Derived.AddColumn('ucl', cckNumber);
    Derived.AddColumn('lcl', cckNumber);
    Derived.AddColumn('centre', cckNumber);
    Derived.AddColumn('violation', cckNumber);
    Flags := 0;
    for I := 0 to N - 1 do
    begin
      Derived.AddRow;
      Derived.SetNumber('step', I, I + 1);
      Derived.SetNumber('value', I, Values[I]);
      Derived.SetNumber('ucl', I, Chart.UCL);
      Derived.SetNumber('lcl', I, Chart.LCL);
      Derived.SetNumber('centre', I, Chart.Center);
      if (I <= High(Chart.RuleFlags)) and (Chart.RuleFlags[I] <> 0) then
      begin
        { Only the violating rows carry a value here, so the marker series
          draws exactly the points a rule fired on and nothing else. }
        Derived.SetNumber('violation', I, Values[I]);
        Inc(Flags);
      end;
    end;
    Derived.RowCount := N;
    ChartBoardCopyData(Derived, ACell.Chart.Data);

    ACell.Chart.AddSeries('line', 'step', 'value', 'linewidth=2.0');
    ACell.Chart.AddSeries('line', 'step', 'ucl',
      'color=#C08A45FF;linewidth=1.0;legend=false');
    ACell.Chart.AddSeries('line', 'step', 'lcl',
      'color=#C08A45FF;linewidth=1.0;legend=false');
    ACell.Chart.AddSeries('line', 'step', 'centre',
      'color=#7A8290FF;linewidth=1.0;legend=false');
    if Flags > 0 then
      ACell.Chart.AddSeries('scatter', 'step', 'violation',
        'color=#E05A5AFF;marker=circle;markersize=5.5;legend=false');

    SubText := Format('I-MR  centre=%.2f  sigma=%.2f  UCL=%.2f  LCL=%.2f  %d of %d flagged',
      [Chart.Center, Chart.SigmaWithin, Chart.UCL, Chart.LCL, Flags, N]);
    HasCap := HasLSL or HasUSL;
    if HasCap then
    begin
      { Capability is only meaningful against stated limits, so it is reported
        as a subtitle rather than drawn: a second chart would need its own axes. }
      Cap := ComputeCapability(Values, LSL, USL, HasLSL, HasUSL);
      if Cap.Valid then
        SubText := SubText + Format('   Cpk=%.2f  PPM=%.0f',
          [Cap.Cpk, Cap.PPMOverall]);
    end;
    ACell.Chart.SubTitle := SubText;
    Result := True;
  finally
    Derived.Free;
  end;
end;

type
  TChartLearnSurvivalRecipe = class(TChartLearnRecipe)
  public
    function RecipeName: SystemString; override;
    function Algorithm: SystemString; override;
    function Description: SystemString; override;
    function Build(const AData: TChartDataTable; const AParams: SystemString;
      const ACell: TChartBoardCell): Boolean; override;
  end;

function TChartLearnSurvivalRecipe.RecipeName: SystemString;
begin
  Result := 'survival';
end;

function TChartLearnSurvivalRecipe.Algorithm: SystemString;
begin
  Result := 'Z.Learn.Survival.KaplanMeier';
end;

function TChartLearnSurvivalRecipe.Description: SystemString;
begin
  Result := 'Kaplan-Meier survival curve per group, drawn as a staircase.';
end;

function TChartLearnSurvivalRecipe.Build(const AData: TChartDataTable;
  const AParams: SystemString; const ACell: TChartBoardCell): Boolean;
var
  Cols: TChartStringArray;
  TimeName, EventName, GroupName, Label_, SubText, SeriesParams: SystemString;
  TimeCol, EventCol, GroupCol: TChartColumn;
  Groups: array of TSurvivalData;
  GroupNames: TChartStringArray;
  Curve: TKaplanCurve;
  G, I, Row, N, MaxTime, Duration, GroupIndex: Integer;
  IsEvent: Boolean;
  Derived: TChartDataTable;
  Series: TChartSeries;
  Counts: array of Integer;
  Events: array of Integer;

  function GroupIndexFor(const AName: SystemString): Integer;
  var
    K: Integer;
  begin
    Result := -1;
    for K := 0 to High(GroupNames) do
      if SameText(GroupNames[K], AName) then
      begin
        Result := K;
        Exit;
      end;
  end;
begin
  Result := False;
  Cols := ChartLearnNumericColumns(AData, nil);
  if Length(Cols) = 0 then
  begin
    ACell.Caption := ACell.Caption + ' (needs a numeric time column)';
    Exit;
  end;
  TimeName := ChartLearnParamText(AParams, 'time', '');
  if TimeName = '' then
    TimeName := Cols[0];
  TimeCol := AData.FindColumn(TimeName);
  if TimeCol = nil then
  begin
    ACell.Caption := ACell.Caption + ' (unknown time column "' + TimeName + '")';
    Exit;
  end;

  EventName := ChartLearnParamText(AParams, 'event', '');
  EventCol := nil;
  if EventName <> '' then
  begin
    EventCol := AData.FindColumn(EventName);
    if EventCol = nil then
    begin
      ACell.Caption := ACell.Caption + ' (unknown event column "' + EventName + '")';
      Exit;
    end;
  end;

  GroupName := ChartLearnParamText(AParams, 'group', '');
  GroupCol := nil;
  if GroupName <> '' then
  begin
    GroupCol := AData.FindColumn(GroupName);
    if GroupCol = nil then
    begin
      ACell.Caption := ACell.Caption + ' (unknown group column "' + GroupName + '")';
      Exit;
    end;
  end;

  SetLength(Groups, 0);
  SetLength(GroupNames, 0);
  SetLength(Counts, 0);
  SetLength(Events, 0);
  MaxTime := 0;
  for I := 0 to AData.RowCount - 1 do
  begin
    if not TimeCol.HasValue(I) then
      Continue;
    Duration := Round(AData.GetNumber(TimeName, I));
    if Duration < 1 then
      Continue;
    { A row without an event column is treated as an observed event: a table
      of durations alone is a complete survival sample. }
    IsEvent := True;
    if EventCol <> nil then
      IsEvent := (not EventCol.HasValue(I)) or (AData.GetNumber(EventName, I) <> 0);
    Label_ := '';
    if GroupCol <> nil then
      Label_ := Trim(AData.GetText(GroupName, I));
    GroupIndex := GroupIndexFor(Label_);
    if GroupIndex < 0 then
    begin
      GroupIndex := Length(GroupNames);
      SetLength(GroupNames, GroupIndex + 1);
      SetLength(Groups, GroupIndex + 1);
      SetLength(Counts, GroupIndex + 1);
      SetLength(Events, GroupIndex + 1);
      GroupNames[GroupIndex] := Label_;
      Counts[GroupIndex] := 0;
      Events[GroupIndex] := 0;
    end;
    G := Length(Groups[GroupIndex]);
    SetLength(Groups[GroupIndex], G + 1);
    Groups[GroupIndex][G].Duration := Duration;
    Groups[GroupIndex][G].Event := IsEvent;
    Inc(Counts[GroupIndex]);
    if IsEvent then
      Inc(Events[GroupIndex]);
    if Duration > MaxTime then
      MaxTime := Duration;
  end;

  if Length(GroupNames) = 0 then
  begin
    ACell.Caption := ACell.Caption + ' (no rows with a time value)';
    Exit;
  end;

  { One row per period across the whole sample, so every curve shares one x
    axis and a step series has no gaps to break on. }
  MaxTime := Max(1, Min(240, ChartLearnParamInt(AParams, 'maxtime', MaxTime)));

  Derived := TChartDataTable.Create;
  try
    Derived.AddColumn('time', cckNumber);
    for G := 0 to High(GroupNames) do
      Derived.AddColumn('s' + IntToStr(G), cckNumber);
    for I := 1 to MaxTime do
    begin
      Derived.AddRow;
      Derived.SetNumber('time', I - 1, I);
      for G := 0 to High(GroupNames) do
      begin
        KaplanMeier(Groups[G], MaxTime, Curve);
        Derived.SetNumber('s' + IntToStr(G), I - 1, SurvivalAt(Curve, I));
      end;
    end;
    Derived.RowCount := MaxTime;
    ChartBoardCopyData(Derived, ACell.Chart.Data);

    SubText := '';
    for G := 0 to High(GroupNames) do
    begin
      KaplanMeier(Groups[G], MaxTime, Curve);
      Label_ := GroupNames[G];
      if Label_ = '' then
        Label_ := 'all';
      Label_ := StringReplace(Label_, ';', '/', [rfReplaceAll]);
      SeriesParams := Format('step=true;linewidth=2.0;name=%s', [Label_]);
      Series := ACell.Chart.AddSeries('line', 'time', 's' + IntToStr(G), SeriesParams);
      if Series <> nil then
        Series.Tag := G;
      if SubText = '' then
        SubText := Format('%s n=%d ev=%d med=%s', [Label_, Counts[G], Events[G],
          ChartFormatNumber(MedianSurvival(Curve, MaxTime), 0)])
      else
        SubText := SubText + Format('   |   %s n=%d ev=%d med=%s',
          [Label_, Counts[G], Events[G],
          ChartFormatNumber(MedianSurvival(Curve, MaxTime), 0)]);
    end;
    ACell.Chart.SubTitle := Trim(SubText);
    Result := True;
  finally
    Derived.Free;
  end;
end;

type
  { logrank: two survival curves plus the test that says whether the gap between
    them could be chance. The recipe takes the group column and refuses any table
    that does not split into exactly two arms, because a two-sample test on three
    arms would be a quiet lie. }
  TChartLearnLogRankRecipe = class(TChartLearnRecipe)
  public
    function RecipeName: SystemString; override;
    function Algorithm: SystemString; override;
    function Description: SystemString; override;
    function Build(const AData: TChartDataTable; const AParams: SystemString;
      const ACell: TChartBoardCell): Boolean; override;
  end;

function TChartLearnLogRankRecipe.RecipeName: SystemString;
begin
  Result := 'logrank';
end;

function TChartLearnLogRankRecipe.Algorithm: SystemString;
begin
  Result := 'Z.Learn.Survival.LogRankTest';
end;

function TChartLearnLogRankRecipe.Description: SystemString;
begin
  Result := 'Kaplan-Meier for two arms plus a log-rank chi-square and p value.';
end;

function TChartLearnLogRankRecipe.Build(const AData: TChartDataTable;
  const AParams: SystemString; const ACell: TChartBoardCell): Boolean;
var
  Cols: TChartStringArray;
  TimeName, EventName, GroupName, Label_, SubText, Params: SystemString;
  TimeCol, EventCol, GroupCol: TChartColumn;
  Arms: array[0..1] of TSurvivalData;
  ArmNames: array[0..1] of SystemString;
  ArmCount: Integer;
  ArmIndex, I, G, N, MaxTime, Duration: Integer;
  IsEvent: Boolean;
  Chi2, PValue: Double;
  Tested: Boolean;
  Curve: TKaplanCurve;
  Derived: TChartDataTable;
  Series: TChartSeries;

  function ArmFor(const AName: SystemString): Integer;
  var
    K: Integer;
  begin
    Result := -1;
    for K := 0 to ArmCount - 1 do
      if SameText(ArmNames[K], AName) then
      begin
        Result := K;
        Exit;
      end;
  end;
begin
  Result := False;
  Cols := ChartLearnNumericColumns(AData, nil);
  if Length(Cols) = 0 then
  begin
    ACell.Caption := ACell.Caption + ' (needs a numeric time column)';
    Exit;
  end;
  TimeName := ChartLearnParamText(AParams, 'time', '');
  if TimeName = '' then
    TimeName := Cols[0];
  TimeCol := AData.FindColumn(TimeName);
  if TimeCol = nil then
  begin
    ACell.Caption := ACell.Caption + ' (unknown time column "' + TimeName + '")';
    Exit;
  end;

  EventName := ChartLearnParamText(AParams, 'event', '');
  EventCol := nil;
  if EventName <> '' then
  begin
    EventCol := AData.FindColumn(EventName);
    if EventCol = nil then
    begin
      ACell.Caption := ACell.Caption + ' (unknown event column "' + EventName + '")';
      Exit;
    end;
  end;

  { A log-rank needs two arms, so the group column is mandatory here and not
    optional as it is in the plain survival recipe. }
  GroupName := ChartLearnParamText(AParams, 'group', '');
  if GroupName = '' then
  begin
    ACell.Caption := ACell.Caption + ' (needs group=)';
    Exit;
  end;
  GroupCol := AData.FindColumn(GroupName);
  if GroupCol = nil then
  begin
    ACell.Caption := ACell.Caption + ' (unknown group column "' + GroupName + '")';
    Exit;
  end;

  ArmCount := 0;
  SetLength(Arms[0], 0);
  SetLength(Arms[1], 0);
  MaxTime := 0;
  for I := 0 to AData.RowCount - 1 do
  begin
    if not TimeCol.HasValue(I) then
      Continue;
    Duration := Round(AData.GetNumber(TimeName, I));
    if Duration < 1 then
      Continue;
    IsEvent := True;
    if EventCol <> nil then
      IsEvent := (not EventCol.HasValue(I)) or (AData.GetNumber(EventName, I) <> 0);
    Label_ := Trim(AData.GetText(GroupName, I));
    if Label_ = '' then
      Continue;
    ArmIndex := ArmFor(Label_);
    if ArmIndex < 0 then
    begin
      if ArmCount >= 2 then
      begin
        ACell.Caption := ACell.Caption + ' (more than two groups)';
        Exit;
      end;
      ArmIndex := ArmCount;
      ArmNames[ArmIndex] := Label_;
      Inc(ArmCount);
    end;
    N := Length(Arms[ArmIndex]);
    SetLength(Arms[ArmIndex], N + 1);
    Arms[ArmIndex][N].Duration := Duration;
    Arms[ArmIndex][N].Event := IsEvent;
    if Duration > MaxTime then
      MaxTime := Duration;
  end;

  if ArmCount < 2 then
  begin
    ACell.Caption := ACell.Caption + ' (needs two groups)';
    Exit;
  end;

  Tested := LogRankTest(Arms[0], Arms[1], Chi2, PValue);
  if not Tested then
  begin
    ACell.Caption := ACell.Caption + ' (test refused)';
    Exit;
  end;

  MaxTime := Max(1, Min(240, ChartLearnParamInt(AParams, 'maxtime', MaxTime)));

  Derived := TChartDataTable.Create;
  try
    Derived.AddColumn('time', cckNumber);
    Derived.AddColumn('a', cckNumber);
    Derived.AddColumn('b', cckNumber);
    for I := 1 to MaxTime do
    begin
      Derived.AddRow;
      Derived.SetNumber('time', I - 1, I);
      KaplanMeier(Arms[0], MaxTime, Curve);
      Derived.SetNumber('a', I - 1, SurvivalAt(Curve, I));
      KaplanMeier(Arms[1], MaxTime, Curve);
      Derived.SetNumber('b', I - 1, SurvivalAt(Curve, I));
    end;
    Derived.RowCount := MaxTime;
    ChartBoardCopyData(Derived, ACell.Chart.Data);

    for G := 0 to 1 do
    begin
      Label_ := StringReplace(ArmNames[G], ';', '/', [rfReplaceAll]);
      Params := Format('step=true;linewidth=2.0;name=%s', [Label_]);
      if G = 0 then
        Series := ACell.Chart.AddSeries('line', 'time', 'a', Params)
      else
        Series := ACell.Chart.AddSeries('line', 'time', 'b', Params);
      if Series <> nil then
        Series.Tag := G;
    end;

    if PValue < 0.001 then
      SubText := 'p<0.001'
    else
      SubText := 'p=' + ChartFormatNumber(PValue, 3);
    ACell.Chart.SubTitle := Format('logrank  %s vs %s  chi2=%s  %s  n=%d/%d',
      [ArmNames[0], ArmNames[1], ChartFormatNumber(Chi2, 2), SubText,
      Length(Arms[0]), Length(Arms[1])]);
    Result := True;
  finally
    Derived.Free;
  end;
end;

type
  { xbar: an X-bar chart with the limits that come from the within-subgroup
    range, not from the overall sigma. Rows are folded into subgroups by the
    label column (contiguous runs, which is how a lot column is filled) or, when
    no label column is given, by a fixed size. chart=r draws the range chart
    from the same fold. }
  TChartLearnXbarRecipe = class(TChartLearnRecipe)
  public
    function RecipeName: SystemString; override;
    function Algorithm: SystemString; override;
    function Description: SystemString; override;
    function Build(const AData: TChartDataTable; const AParams: SystemString;
      const ACell: TChartBoardCell): Boolean; override;
  end;

function TChartLearnXbarRecipe.RecipeName: SystemString;
begin
  Result := 'xbar';
end;

function TChartLearnXbarRecipe.Algorithm: SystemString;
begin
  Result := 'Z.Industry.SPC.BuildXbarRChart';
end;

function TChartLearnXbarRecipe.Description: SystemString;
begin
  Result := 'X-bar (or R) chart folded from subgroups, with range-based limits. ' +
    'A text subgroup column folds contiguous label runs; a numeric one groups by id.';
end;

function TChartLearnXbarRecipe.Build(const AData: TChartDataTable;
  const AParams: SystemString; const ACell: TChartBoardCell): Boolean;
var
  Cols: TChartStringArray;
  ValueName, SubName, Mode, SubText, Params, Label_: SystemString;
  ValueCol, SubCol: TChartColumn;
  Groups: TIndGroups;
  Chart: TIndXbarRChart;
  Derived: TChartDataTable;
  I, K, J, N, Size, GroupCount, Flags: Integer;
  Started, WantRange, Flagged: Boolean;
  IdVals: array of Double;
  IdCount: Integer;
  Id: Double;

  procedure NewGroup;
  begin
    Inc(GroupCount);
    SetLength(Groups, GroupCount);
    SetLength(Groups[GroupCount - 1], 0);
  end;

  procedure AddValueTo(const G: Integer; const V: Double);
  var
    L: Integer;
  begin
    if G < 0 then
      Exit;
    L := Length(Groups[G]);
    SetLength(Groups[G], L + 1);
    Groups[G][L] := V;
  end;

  procedure AddValue(const V: Double);
  begin
    if GroupCount = 0 then
      NewGroup;
    AddValueTo(GroupCount - 1, V);
  end;
begin
  Result := False;
  Cols := ChartLearnNumericColumns(AData, nil);
  if Length(Cols) = 0 then
  begin
    ACell.Caption := ACell.Caption + ' (needs a numeric column)';
    Exit;
  end;
  ValueName := ChartLearnParamText(AParams, 'value', '');
  if ValueName = '' then
    ValueName := Cols[0];
  ValueCol := AData.FindColumn(ValueName);
  if ValueCol = nil then
  begin
    ACell.Caption := ACell.Caption + ' (unknown value column "' + ValueName + '")';
    Exit;
  end;

  SubName := ChartLearnParamText(AParams, 'subgroup', '');
  SubCol := nil;
  if SubName <> '' then
  begin
    SubCol := AData.FindColumn(SubName);
    if SubCol = nil then
    begin
      ACell.Caption := ACell.Caption + ' (unknown subgroup column "' + SubName + '")';
      Exit;
    end;
  end;

  Size := EnsureRange(ChartLearnParamInt(AParams, 'size', 5), 2, 10);
  Mode := LowerCase(Trim(ChartLearnParamText(AParams, 'chart', 'x')));
  WantRange := (Mode = 'r') or (Mode = 'range');

  GroupCount := 0;
  SetLength(Groups, 0);
  if (SubCol <> nil) and (SubCol.Kind = cckNumber) then
  begin
    { An explicit id column: rows that carry the same number are one subgroup
      wherever they sit in the table, which is what a sample id from a
      measurement export looks like. Ids are numbered in the order they first
      appear, and a row with no id is skipped rather than folded into the group
      before it, because a guess there would silently mix two samples. }
    IdCount := 0;
    SetLength(IdVals, 0);
    for I := 0 to AData.RowCount - 1 do
    begin
      if not ValueCol.HasValue(I) then
        Continue;
      if not SubCol.HasValue(I) then
        Continue;
      Id := AData.GetNumber(SubName, I);
      K := -1;
      for J := 0 to IdCount - 1 do
        if Abs(IdVals[J] - Id) <= ChartEpsilon then
        begin
          K := J;
          Break;
        end;
      if K < 0 then
      begin
        K := IdCount;
        Inc(IdCount);
        SetLength(IdVals, IdCount);
        IdVals[K] := Id;
        NewGroup;
      end;
      { The value belongs to the group that owns this id, which is not
        necessarily the last group: an id can come back after another one
        started, and appending to the newest group would move the row into the
        wrong sample. }
      AddValueTo(K, AData.GetNumber(ValueName, I));
    end;
  end
  else if SubCol <> nil then
  begin
    { Contiguous runs of the label column: a lot column repeats its label for
      the rows of one sample, and the next lot starts a new subgroup even when
      the same label eventually comes round again. }
    Started := False;
    K := -1;
    for I := 0 to AData.RowCount - 1 do
    begin
      if not ValueCol.HasValue(I) then
        Continue;
      if SubCol.HasValue(I) then
        Params := Trim(AData.GetText(SubName, I))
      else
        Params := '';
      if (not Started) or (Params <> Label_) then
      begin
        NewGroup;
        Started := True;
        Label_ := Params;
      end;
      AddValue(AData.GetNumber(ValueName, I));
    end;
  end
  else
  begin
    N := 0;
    for I := 0 to AData.RowCount - 1 do
      if ValueCol.HasValue(I) then
        Inc(N);
    if N < Size * 2 then
    begin
      ACell.Caption := ACell.Caption + Format(' (only %d values for size=%d)',
        [N, Size]);
      Exit;
    end;
    { Full subgroups only: a short tail would break the equal-size rule the
      d2 table is indexed by. }
    GroupCount := N div Size;
    SetLength(Groups, GroupCount);
    for K := 0 to GroupCount - 1 do
      SetLength(Groups[K], Size);
    J := 0;
    for I := 0 to AData.RowCount - 1 do
      if ValueCol.HasValue(I) then
      begin
        Groups[J div Size][J mod Size] := AData.GetNumber(ValueName, I);
        Inc(J);
        if J >= GroupCount * Size then
          Break;
      end;
  end;

  if GroupCount < 2 then
  begin
    ACell.Caption := ACell.Caption + ' (only one subgroup)';
    Exit;
  end;

  if not BuildXbarRChart(Groups, Chart) then
  begin
    if Chart.Message <> '' then
      ACell.Caption := ACell.Caption + ' (' + Chart.Message + ')'
    else
      ACell.Caption := ACell.Caption + ' (chart refused)';
    Exit;
  end;

  Derived := TChartDataTable.Create;
  try
    Derived.AddColumn('subgroup', cckNumber);
    Derived.AddColumn('mean', cckNumber);
    Derived.AddColumn('range', cckNumber);
    Derived.AddColumn('centre', cckNumber);
    Derived.AddColumn('ucl', cckNumber);
    Derived.AddColumn('lcl', cckNumber);
    Derived.AddColumn('rcentre', cckNumber);
    Derived.AddColumn('rucl', cckNumber);
    Derived.AddColumn('violation', cckNumber);
    { FlaggedSubgroups is a list of subgroup indices, not one mask per subgroup.
      It is not used here: it mixes the mean side and the range side, and each
      window below has to flag its own. }
    Flags := 0;
    for I := 0 to Chart.SubgroupCount - 1 do
    begin
      Derived.AddRow;
      Derived.SetNumber('subgroup', I, I + 1);
      Derived.SetNumber('mean', I, Chart.Means[I]);
      Derived.SetNumber('range', I, Chart.Ranges[I]);
      Derived.SetNumber('centre', I, Chart.GrandMean);
      Derived.SetNumber('ucl', I, Chart.XUCL);
      Derived.SetNumber('lcl', I, Chart.XLCL);
      Derived.SetNumber('rcentre', I, Chart.RBar);
      Derived.SetNumber('rucl', I, Chart.RUCL);
      { Only the flagged subgroups carry a marker value, same trick as the I-MR
        recipe uses for its rule hits. Each window answers its own question: the
        mean chart marks the means outside their limits, the range chart the
        ranges outside theirs. The library's FlaggedSubgroups list mixes both
        sides into one index list, so it cannot be used here without putting a
        red dot on a healthy mean just because that lot's range was wide. }
      if WantRange then
        Flagged := (Chart.Ranges[I] > Chart.RUCL + 1E-9) or
          ((Chart.RLCL > 0) and (Chart.Ranges[I] < Chart.RLCL - 1E-9))
      else
        Flagged := (Chart.Means[I] > Chart.XUCL + 1E-9) or
          (Chart.Means[I] < Chart.XLCL - 1E-9);
      if Flagged then
      begin
        if WantRange then
          Derived.SetNumber('violation', I, Chart.Ranges[I])
        else
          Derived.SetNumber('violation', I, Chart.Means[I]);
        Inc(Flags);
      end;
    end;
    Derived.RowCount := Chart.SubgroupCount;
    ChartBoardCopyData(Derived, ACell.Chart.Data);

    Params := 'linewidth=2.0';
    if WantRange then
    begin
      ACell.Chart.AddSeries('line', 'subgroup', 'range', Params);
      ACell.Chart.AddSeries('line', 'subgroup', 'rcentre',
        'color=#7A8290FF;linewidth=1.0;legend=false');
      ACell.Chart.AddSeries('line', 'subgroup', 'rucl',
        'color=#C08A45FF;linewidth=1.0;legend=false');
      SubText := Format('R  k=%d n=%d  Rbar=%.2f  UCL=%.2f  %d of %d flagged',
        [Chart.SubgroupCount, Chart.SubgroupSize, Chart.RBar, Chart.RUCL, Flags,
        Chart.SubgroupCount]);
    end
    else
    begin
      ACell.Chart.AddSeries('line', 'subgroup', 'mean', Params);
      ACell.Chart.AddSeries('line', 'subgroup', 'ucl',
        'color=#C08A45FF;linewidth=1.0;legend=false');
      ACell.Chart.AddSeries('line', 'subgroup', 'lcl',
        'color=#C08A45FF;linewidth=1.0;legend=false');
      ACell.Chart.AddSeries('line', 'subgroup', 'centre',
        'color=#7A8290FF;linewidth=1.0;legend=false');
      SubText := Format('Xbar  k=%d n=%d  centre=%.2f  UCL=%.2f  LCL=%.2f  %d of %d flagged',
        [Chart.SubgroupCount, Chart.SubgroupSize, Chart.GrandMean, Chart.XUCL,
        Chart.XLCL, Flags, Chart.SubgroupCount]);
    end;
    if Flags > 0 then
      ACell.Chart.AddSeries('scatter', 'subgroup', 'violation',
        'color=#E05A5AFF;marker=circle;markersize=5.5;legend=false');

    ACell.Chart.SubTitle := SubText;
    Result := True;
  finally
    Derived.Free;
  end;
end;

type
  TChartLearnElbowRecipe = class(TChartLearnRecipe)
  public
    function RecipeName: SystemString; override;
    function Algorithm: SystemString; override;
    function Description: SystemString; override;
    function Build(const AData: TChartDataTable; const AParams: SystemString;
      const ACell: TChartBoardCell): Boolean; override;
  end;

function TChartLearnElbowRecipe.RecipeName: SystemString;
begin
  Result := 'elbow';
end;

function TChartLearnElbowRecipe.Algorithm: SystemString;
begin
  Result := 'Z.Learn.KM.KMeansCluster, swept over k';
end;

function TChartLearnElbowRecipe.Description: SystemString;
begin
  Result := 'Inertia against k, so the number of clusters can be chosen from the bend.';
end;

function TChartLearnElbowRecipe.Build(const AData: TChartDataTable;
  const AParams: SystemString; const ACell: TChartBoardCell): Boolean;
var
  XName, YName: SystemString;
  Cols: TChartStringArray;
  XCol, YCol: TChartColumn;
  I, Row, K, KMax, Restarts, Cluster, LastK: Integer;
  State: ShortInt;
  Source: TKMFloat2DArray;
  Centroids: TKMFloat2DArray;
  Index: TKMIntegerArray;
  Inertia: array of Double;
  Inertias: array of Double;
  D1, D2, Score, BestScore: Double;
  XMin, XMax, YMin, YMax, MX, SX, MY, SY, DistX, DistY: Double;
  Knee: Integer;
  Derived: TChartDataTable;
begin
  Result := False;
  Cols := ChartLearnNumericColumns(AData, nil);
  if Length(Cols) < 2 then
  begin
    ACell.Caption := ACell.Caption + ' (needs two numeric columns)';
    Exit;
  end;
  XName := ChartLearnParamText(AParams, 'x', '');
  YName := ChartLearnParamText(AParams, 'y', '');
  if XName = '' then
    XName := Cols[0];
  if YName = '' then
    YName := Cols[1];
  XCol := AData.FindColumn(XName);
  if XCol = nil then
  begin
    ACell.Caption := ACell.Caption + ' (unknown x column "' + XName + '")';
    Exit;
  end;
  YCol := AData.FindColumn(YName);
  if YCol = nil then
  begin
    ACell.Caption := ACell.Caption + ' (unknown y column "' + YName + '")';
    Exit;
  end;

  KMax := Max(2, Min(12, ChartLearnParamInt(AParams, 'kmax', 8)));
  Restarts := Max(1, Min(32, ChartLearnParamInt(AParams, 'restarts', 4)));

  Row := 0;
  SetLength(Source, 0);
  for I := 0 to AData.RowCount - 1 do
  begin
    if not XCol.HasValue(I) then
      Continue;
    if not YCol.HasValue(I) then
      Continue;
    SetLength(Source, Row + 1);
    SetLength(Source[Row], 2);
    Source[Row][0] := AData.GetNumber(XName, I);
    Source[Row][1] := AData.GetNumber(YName, I);
    Inc(Row);
  end;
  if Row < 3 then
  begin
    ACell.Caption := ACell.Caption + Format(' (only %d complete rows)', [Row]);
    Exit;
  end;

  { The sweep must run on the same coordinates the real clustering uses, or the
    bend of one scale would recommend a k for another. }
  XMin := Source[0][0];
  XMax := Source[0][0];
  YMin := Source[0][1];
  YMax := Source[0][1];
  for I := 1 to Row - 1 do
  begin
    XMin := Min(XMin, Source[I][0]);
    XMax := Max(XMax, Source[I][0]);
    YMin := Min(YMin, Source[I][1]);
    YMax := Max(YMax, Source[I][1]);
  end;
  MX := (XMin + XMax) * 0.5;
  SX := Max(XMax - XMin, ChartEpsilon) * 0.5;
  MY := (YMin + YMax) * 0.5;
  SY := Max(YMax - YMin, ChartEpsilon) * 0.5;
  for I := 0 to Row - 1 do
  begin
    Source[I][0] := (Source[I][0] - MX) / SX;
    Source[I][1] := (Source[I][1] - MY) / SY;
  end;

  SetLength(Inertias, 0);
  LastK := 0;
  for K := 1 to Min(KMax, Row) do
  begin
    State := KMeansCluster(Source, 2, K, Restarts, Centroids, Index);
    if State <> 1 then
      Break;
    Score := 0;
    for I := 0 to Row - 1 do
    begin
      Cluster := Index[I];
      { KMeansCluster hands back its centroids TRANSPOSED: the array is
        [variable][cluster], not [cluster][variable]. Indexing it as
        [cluster][variable] reads a different centre and, for k >= 3, runs off
        the shorter row; the elbow then rises, which is what caught it. }
      if (Cluster < 0) or (Cluster >= Length(Centroids[0])) then
        Cluster := 0;
      DistX := Source[I][0] - Centroids[0][Cluster];
      DistY := Source[I][1] - Centroids[1][Cluster];
      Score := Score + DistX * DistX + DistY * DistY;
    end;
    SetLength(Inertias, Length(Inertias) + 1);
    Inertias[High(Inertias)] := Score;
    LastK := K;
  end;

  if Length(Inertias) < 2 then
  begin
    ACell.Caption := ACell.Caption + ' (sweep produced fewer than two points)';
    Exit;
  end;

  { The knee is the k whose drop is largest compared with the drop after it:
    a bend, not simply the biggest fall, which is always k=1 to k=2. }
  Knee := 2;
  BestScore := 0;
  for K := 0 to High(Inertias) - 1 do
  begin
    D1 := Inertias[K] - Inertias[K + 1];
    if K + 1 <= High(Inertias) then
      D2 := Inertias[K + 1] - Inertias[K + 2]
    else
      D2 := 0;
    Score := D1 / Max(D2, ChartEpsilon);
    if Score > BestScore then
    begin
      BestScore := Score;
      Knee := K + 2;
    end;
  end;

  Derived := TChartDataTable.Create;
  try
    Derived.AddColumn('k', cckNumber);
    Derived.AddColumn('inertia', cckNumber);
    for I := 0 to High(Inertias) do
    begin
      Derived.AddRow;
      Derived.SetNumber('k', I, I + 1);
      Derived.SetNumber('inertia', I, Inertias[I]);
    end;
    Derived.RowCount := Length(Inertias);
    ChartBoardCopyData(Derived, ACell.Chart.Data);
    ACell.Chart.AddSeries('line', 'k', 'inertia',
      'linewidth=2.2;marker=circle;markersize=5.5');
    ACell.Chart.SubTitle := Format('k=1..%d   knee at k=%d   inertia %.2f -> %.2f',
      [LastK, Knee, Inertias[0], Inertias[High(Inertias)]]);
    ACell.Caption := Format('%s  %s vs %s', [ACell.Caption, XName, YName]);
    Result := True;
  finally
    Derived.Free;
  end;
end;

class function TChartLearnRecipes.GetList: TCore_StringList;
begin
  if FList = nil then
    FList := TCore_StringList.Create;
  Result := FList;
end;

class function TChartLearnRecipes.Register(const ARecipe: TChartLearnRecipe): Boolean;
var
  L: TCore_StringList;
  I: Integer;
  Key: SystemString;
begin
  Result := False;
  if ARecipe = nil then
    Exit;
  Key := LowerCase(ARecipe.RecipeName);
  if Key = '' then
    Exit;
  L := GetList;
  I := L.IndexOf(Key);
  if I >= 0 then
  begin
    if L.Objects[I] <> ARecipe then
    begin
      L.Objects[I].Free;
      L.Objects[I] := ARecipe;
    end;
  end
  else
    I := L.AddObject(Key, ARecipe);
  Result := I >= 0;
end;

class function TChartLearnRecipes.Unregister(const AName: SystemString): TChartLearnRecipe;
var
  L: TCore_StringList;
  I: Integer;
begin
  Result := nil;
  if FList = nil then
    Exit;
  L := FList;
  I := L.IndexOf(LowerCase(AName));
  if I < 0 then
    Exit;
  Result := TChartLearnRecipe(L.Objects[I]);
  L.Objects[I] := nil;
  L.Delete(I);
end;

class function TChartLearnRecipes.Find(const AName: SystemString): TChartLearnRecipe;
var
  I: Integer;
begin
  Result := nil;
  if FList = nil then
    Exit;
  I := FList.IndexOf(LowerCase(AName));
  if I >= 0 then
    Result := TChartLearnRecipe(FList.Objects[I]);
end;

class function TChartLearnRecipes.Names: TCore_StringList;
begin
  Result := GetList;
end;

class procedure TChartLearnRecipes.Shutdown;
var
  I: Integer;
begin
  if FList = nil then
    Exit;
  for I := 0 to FList.Count - 1 do
    FList.Objects[I].Free;
  FreeAndNil(FList);
end;

function ChartLearnBuild(const AName: SystemString; const AData: TChartDataTable;
  const ACell: TChartBoardCell; const AParams: SystemString): Boolean;
var
  R: TChartLearnRecipe;
begin
  Result := False;
  if (ACell = nil) or (AData = nil) then
    Exit;
  R := TChartLearnRecipes.Find(AName);
  if R = nil then
    Exit;
  ACell.Chart.Clear;
  Result := R.Build(AData, AParams, ACell);
end;

{ ---------------------------------------------------------------------------- }
{ pareto                                                                       }
{ ---------------------------------------------------------------------------- }

type
  { A Pareto is a sort, not a chart type. The recipe sums a value column per
    label, sorts the sums down, and puts the running share on the same axis as
    the bars, so the 80% rule is a horizontal line the reader can see instead of
    a number in a table. A plain bar window over the same table draws one bar
    per row, which is exactly the reading the recipe replaces. }
  TChartLearnParetoRecipe = class(TChartLearnRecipe)
  public
    function RecipeName: SystemString; override;
    function Algorithm: SystemString; override;
    function Description: SystemString; override;
    function Build(const AData: TChartDataTable; const AParams: SystemString;
      const ACell: TChartBoardCell): Boolean; override;
  end;

function TChartLearnParetoRecipe.RecipeName: SystemString;
begin
  Result := 'pareto';
end;

function TChartLearnParetoRecipe.Algorithm: SystemString;
begin
  Result := 'inline group-and-sum + Z.Industry.Common.IndSum';
end;

function TChartLearnParetoRecipe.Description: SystemString;
begin
  Result := 'Category totals sorted down, with the running share and the cutoff rule.';
end;

function TChartLearnParetoRecipe.Build(const AData: TChartDataTable;
  const AParams: SystemString; const ACell: TChartBoardCell): Boolean;
var
  NameName, ValueName, Text: SystemString;
  NameCol, ValueCol: TChartColumn;
  Items: array of SystemString;
  Sums: TIndFloatArray;
  Count, I, J, K, Keep, Top, Vital, Rows: Integer;
  Total, Cutoff, Running, Reached: Double;
  SwapS: SystemString;
  SwapV: Double;
  Derived: TChartDataTable;
begin
  Result := False;
  { Default columns: the first text column labels the categories and the first
    numeric one is summed, so 'data + algorithm name' works without wiring. }
  NameName := Trim(ChartLearnParamText(AParams, 'name', ''));
  ValueName := Trim(ChartLearnParamText(AParams, 'value', ''));
  if NameName = '' then
    for I := 0 to AData.ColumnCount - 1 do
      if AData.Columns[I].Kind = cckText then
      begin
        NameName := AData.Columns[I].Name;
        Break;
      end;
  if ValueName = '' then
    for I := 0 to AData.ColumnCount - 1 do
      if AData.Columns[I].Kind = cckNumber then
      begin
        ValueName := AData.Columns[I].Name;
        Break;
      end;
  NameCol := AData.FindColumn(NameName);
  ValueCol := AData.FindColumn(ValueName);
  if (NameCol = nil) or (ValueCol = nil) then
  begin
    ACell.Caption := ACell.Caption + ' (needs a label column and a value column)';
    Exit;
  end;

  Count := 0;
  SetLength(Items, 0);
  SetLength(Sums, 0);
  for I := 0 to AData.RowCount - 1 do
  begin
    if not ValueCol.HasValue(I) then
      Continue;
    Text := Trim(AData.GetText(NameName, I));
    if Text = '' then
      Text := '(blank)';
    K := -1;
    for J := 0 to Count - 1 do
      if Items[J] = Text then
      begin
        K := J;
        Break;
      end;
    if K < 0 then
    begin
      K := Count;
      Inc(Count);
      SetLength(Items, Count);
      SetLength(Sums, Count);
      Items[K] := Text;
      Sums[K] := 0;
    end;
    Sums[K] := Sums[K] + AData.GetNumber(ValueName, I);
  end;
  if Count < 2 then
  begin
    ACell.Caption := ACell.Caption + ' (needs two categories)';
    Exit;
  end;

  { Descending selection sort; the table is small and this keeps the pairing of
    label and sum obvious instead of sorting two arrays in parallel by hand. }
  for I := 0 to Count - 2 do
    for J := I + 1 to Count - 1 do
      if Sums[J] > Sums[I] then
      begin
        SwapV := Sums[I];
        Sums[I] := Sums[J];
        Sums[J] := SwapV;
        SwapS := Items[I];
        Items[I] := Items[J];
        Items[J] := SwapS;
      end;

  Total := IndSum(Sums);
  if Total <= ChartEpsilon then
  begin
    ACell.Caption := ACell.Caption + ' (values sum to zero)';
    Exit;
  end;
  Cutoff := EnsureRange(ChartLearnParamFloat(AParams, 'cutoff', 0.8), 0.05, 1.0);
  Top := EnsureRange(ChartLearnParamInt(AParams, 'top', 10), 2, 32);

  { Past the top the tail is folded into one row, so the last bar still answers
    "how much is left" instead of the window drawing twenty tiny bars. }
  Keep := Count;
  if Count > Top then
    Keep := Top;
  Rows := Keep;
  if Count > Top then
    Inc(Rows);

  Derived := TChartDataTable.Create;
  try
    Derived.AddColumn('item', cckText);
    Derived.AddColumn('value', cckNumber);
    Derived.AddColumn('cum', cckNumber);
    Derived.AddColumn('cut', cckNumber);
    Running := 0;
    Vital := 0;
    Reached := 0;
    for I := 0 to Rows - 1 do
    begin
      Derived.AddRow;
      if (Count > Top) and (I = Rows - 1) then
      begin
        Derived.SetText('item', I, 'OTHER');
        Sums[0] := 0;
        for J := Keep to Count - 1 do
          Sums[0] := Sums[0] + Sums[J];
        Derived.SetNumber('value', I, Sums[0]);
      end
      else
        Derived.SetNumber('value', I, Sums[I]);
      if I < Keep then
        Derived.SetText('item', I, Items[I]);
      Running := Running + Derived.GetNumber('value', I);
      { Shares are stored as percentages and read on the right axis, so the bars
        keep the full left scale instead of being squeezed under a 100% line. }
      Derived.SetNumber('cum', I, IndSafeDiv(Running, Total) * 100);
      Derived.SetNumber('cut', I, Cutoff * 100);
      { The vital few are counted on the real sorted list, not on the folded
        table, so the count is the same whether the tail was folded or not. }
      if (I < Keep) and (Vital = 0) and (Running >= Cutoff * Total - 1E-9) then
      begin
        Vital := I + 1;
        Reached := Running;
      end;
    end;
    Derived.RowCount := Rows;
    ChartBoardCopyData(Derived, ACell.Chart.Data);

    ACell.Chart.AddSeries('bar', 'item', 'value', 'legend=false');
    ACell.Chart.AddSeries('line', 'item', 'cum',
      'color=#8FA0B8FF;linewidth=1.6;marker=circle;markersize=3.2' +
      ';legend=true;name=cumulative;axis=right');
    ACell.Chart.AddSeries('line', 'item', 'cut',
      'color=#C08A45FF;linewidth=1.0;legend=false;dash=1;axis=right');
    { A fixed 0..100 share axis: auto-ranging it would make the 80% rule drift
      from one dataset to the next, which defeats the point of the diagram. }
    ACell.Chart.RightAxis.SetRange(0, 100);
    ACell.Chart.RightAxis.Title := 'share %';
    ACell.Caption := Format('%s  %s by %s  total=%.1f',
      [ACell.Caption, ValueName, NameName, Total]);
    ACell.Chart.SubTitle := Format(
      '%d of %d categories carry %.0f%% (cutoff %.0f%%)',
      [Vital, Count, IndSafeDiv(Reached, Total) * 100, Cutoff * 100]);
    Result := True;
  finally
    Derived.Free;
  end;
end;

{ ---------------------------------------------------------------------------- }
{ trend                                                                        }
{ ---------------------------------------------------------------------------- }

type
  { One straight line through a cloud, with the three numbers that decide
    whether the line is worth drawing: slope, intercept and R squared. The
    columns are sorted by x before they are written out, because the fitted line
    is drawn in row order and an unsorted table would zigzag between two points
    that belong at opposite ends. }
  TChartLearnTrendRecipe = class(TChartLearnRecipe)
  public
    function RecipeName: SystemString; override;
    function Algorithm: SystemString; override;
    function Description: SystemString; override;
    function Build(const AData: TChartDataTable; const AParams: SystemString;
      const ACell: TChartBoardCell): Boolean; override;
  end;

function TChartLearnTrendRecipe.RecipeName: SystemString;
begin
  Result := 'trend';
end;

function TChartLearnTrendRecipe.Algorithm: SystemString;
begin
  Result := 'Z.Industry.Common.IndOlsSlope/Intercept/R2';
end;

function TChartLearnTrendRecipe.Description: SystemString;
begin
  Result := 'Ordinary least squares over two columns: the cloud plus the fitted line.';
end;

function TChartLearnTrendRecipe.Build(const AData: TChartDataTable;
  const AParams: SystemString; const ACell: TChartBoardCell): Boolean;
var
  Cols: TChartStringArray;
  XName, YName: SystemString;
  XCol, YCol: TChartColumn;
  X, Y, Fit: TIndFloatArray;
  N, I, J: Integer;
  Slope, Intercept, R2, Swap: Double;
  Derived: TChartDataTable;
  Spread: Boolean;
begin
  Result := False;
  Cols := ChartLearnNumericColumns(AData, nil);
  XName := Trim(ChartLearnParamText(AParams, 'x', ''));
  YName := Trim(ChartLearnParamText(AParams, 'y', ''));
  if XName = '' then
  begin
    if Length(Cols) = 0 then
    begin
      ACell.Caption := ACell.Caption + ' (needs two numeric columns)';
      Exit;
    end;
    XName := Cols[0];
  end;
  if YName = '' then
  begin
    if Length(Cols) < 2 then
    begin
      ACell.Caption := ACell.Caption + ' (needs two numeric columns)';
      Exit;
    end;
    YName := Cols[1];
  end;
  XCol := AData.FindColumn(XName);
  YCol := AData.FindColumn(YName);
  if (XCol = nil) or (YCol = nil) then
  begin
    ACell.Caption := ACell.Caption + ' (unknown column)';
    Exit;
  end;

  N := 0;
  SetLength(X, AData.RowCount);
  SetLength(Y, AData.RowCount);
  for I := 0 to AData.RowCount - 1 do
  begin
    if (not XCol.HasValue(I)) or (not YCol.HasValue(I)) then
      Continue;
    X[N] := AData.GetNumber(XName, I);
    Y[N] := AData.GetNumber(YName, I);
    Inc(N);
  end;
  SetLength(X, N);
  SetLength(Y, N);
  if N < 3 then
  begin
    ACell.Caption := ACell.Caption + Format(' (only %d complete rows)', [N]);
    Exit;
  end;

  { Sorting the pairs by x: the fit rows are written in this order and the line
    series draws them in row order. }
  for I := 0 to N - 2 do
    for J := I + 1 to N - 1 do
      if X[J] < X[I] then
      begin
        Swap := X[I];
        X[I] := X[J];
        X[J] := Swap;
        Swap := Y[I];
        Y[I] := Y[J];
        Y[J] := Swap;
      end;

  Spread := False;
  for I := 1 to N - 1 do
    if Abs(X[I] - X[0]) > ChartEpsilon then
      Spread := True;
  if not Spread then
  begin
    ACell.Caption := ACell.Caption + ' (' + XName + ' has no spread)';
    Exit;
  end;

  Slope := IndOlsSlope(X, Y);
  Intercept := IndOlsIntercept(X, Y);
  R2 := IndOlsR2(X, Y);

  Derived := TChartDataTable.Create;
  try
    Derived.AddColumn('x', cckNumber);
    Derived.AddColumn('y', cckNumber);
    Derived.AddColumn('fit', cckNumber);
    SetLength(Fit, N);
    for I := 0 to N - 1 do
    begin
      Fit[I] := Intercept + Slope * X[I];
      Derived.AddRow;
      Derived.SetNumber('x', I, X[I]);
      Derived.SetNumber('y', I, Y[I]);
      Derived.SetNumber('fit', I, Fit[I]);
    end;
    Derived.RowCount := N;
    ChartBoardCopyData(Derived, ACell.Chart.Data);

    ACell.Chart.AddSeries('scatter', 'x', 'y',
      'marker=circle;markersize=4.4;legend=false');
    ACell.Chart.AddSeries('line', 'x', 'fit',
      'linewidth=2.0;marker=none;color=#C08A45FF;legend=true;name=fit');
    ACell.Caption := Format('%s  %s on %s  slope=%.3f  intercept=%.2f',
      [ACell.Caption, YName, XName, Slope, Intercept]);
    ACell.Chart.SubTitle := Format('OLS  R2=%.3f  n=%d', [R2, N]);
    Result := True;
  finally
    Derived.Free;
  end;
end;

initialization
  TChartLearnRecipes.Register(TChartLearnCorrelationRecipe.Create);
  TChartLearnRecipes.Register(TChartLearnNormalRecipe.Create);
  TChartLearnRecipes.Register(TChartLearnDescribeRecipe.Create);
  TChartLearnRecipes.Register(TChartLearnKMeansRecipe.Create);
  TChartLearnRecipes.Register(TChartLearnSPCRecipe.Create);
  TChartLearnRecipes.Register(TChartLearnSurvivalRecipe.Create);
  TChartLearnRecipes.Register(TChartLearnElbowRecipe.Create);
  TChartLearnRecipes.Register(TChartLearnLogRankRecipe.Create);
  TChartLearnRecipes.Register(TChartLearnXbarRecipe.Create);
  TChartLearnRecipes.Register(TChartLearnParetoRecipe.Create);
  TChartLearnRecipes.Register(TChartLearnTrendRecipe.Create);

finalization
  TChartLearnRecipes.Shutdown;

end.
