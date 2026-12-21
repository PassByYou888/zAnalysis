unit _296_ScriptChart_OverviewPages;

{ The catalogue of the ScriptChart overview suite (Lazarus / FPC port).

  Ported from S:\Chart_Demo\_296_ScriptChart_Overview\ScriptDemo.Pages.pas.

  Every page and, verbatim, the script that produces it. Two dialects are
  demonstrated side by side:
    * diagram pages - a mermaid subset parsed by TScriptChart,
    * chart pages   - a keyword document parsed by TScriptChartDoc, which
                      drives every registered series type of the
                      Z.DrawEngine.Chart family.

  Each script is written as an array of lines, never as one concatenated
  literal: every line stays its own string, so the panel, the parser and this
  source file agree byte for byte, and no compile-time literal folding can merge
  two lines or damage a non-ASCII line.

  The two side-car files of the CSV page (a .chart document and the .csv table
  it names) are written next to the executable when they are missing, so a run
  from a fresh folder produces a complete, self-contained set of inputs. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Contnrs,
  Z.PascalStrings,
  _296_ScriptChart_OverviewPage;

const
  { Page identifiers double as snapshot file names, so they stay ASCII and free
    of spaces. }
  PageFlowTopDown = 'flow_td';
  PageUserFlow = 'userflow_lr';
  PageShapes = 'shapes';
  PagePipeline = 'pipeline_block';
  PageCjkDiagram = 'cjk_diagram';
  PageCombo = 'chart_combo';
  PageStacked = 'chart_stacked';
  PagePie = 'chart_pie';
  PageScatter = 'chart_scatter';
  PageLog = 'chart_log';
  PageHeatmap = 'chart_heatmap';
  PageCsv = 'chart_csv';
  PageWarnings = 'chart_warnings';
  PageCjkChart = 'cjk_chart';

  { Names of the two files the CSV page reads. Both carry the executable prefix
    so a folder can be copied as a whole. }
  SideCarCsv = '_296_ScriptChart_Overview_sales.csv';
  SideCarChart = '_296_ScriptChart_Overview_sales.chart';

{ Builds the whole catalogue. ADataRoot is the directory holding the side-car
  files of the CSV page (a chart script reads its data table from there). }
function BuildScriptPages(const ADataRoot: SystemString): TObjectList;

{ Writes the side-car files next to the executable if they are missing. An
  existing file is never touched: a reader who edited the CSV keeps their edit. }
procedure EnsureSideCars(const ADir: SystemString);

implementation

{ Joins script lines with LF. Written as a loop rather than as an operator chain
  so that no literal is ever folded with its neighbour. }
function L(const ALines: array of SystemString): SystemString;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to High(ALines) do
    if I = 0 then
      Result := ALines[I]
    else
      Result := Result + #10 + ALines[I];
end;

function AddPage(const AList: TObjectList;
  const AId, ATitle, ASubTitle, ADescription, AReadme, ATypes: SystemString;
  const AKind: TScriptPageKind; const AScript: SystemString): TScriptPage;
begin
  Result := TScriptPage.Create;
  Result.Id := AId;
  Result.Title := ATitle;
  Result.SubTitle := ASubTitle;
  Result.Description := ADescription;
  Result.ReadmeLine := AReadme;
  Result.TypeList := ATypes;
  Result.Kind := AKind;
  Result.ScriptText := AScript;
  AList.Add(Result);
end;

{ Writes UTF-8 without BOM. The chart reader strips a BOM when it finds one, but
  a BOM-less file is what the Delphi side produced and what every other tool in
  this suite reads, so the bytes stay comparable. }
procedure WriteTextUtf8(const AFileName, AText: SystemString);
var
  Stream: TFileStream;
  Data: UTF8String;
begin
  Data := UTF8String(AText);
  Stream := TFileStream.Create(AFileName, fmCreate);
  try
    if Length(Data) > 0 then
      Stream.WriteBuffer(Data[1], Length(Data));
  finally
    Stream.Free;
  end;
end;

{ ------------------------------- diagrams --------------------------------- }

function ScriptFlowTopDown: SystemString;
begin
  Result := L([
    'flowchart TD',
    '  A([Order placed]) --> B{Stock check}',
    '  B -->|in stock| C[Reserve units]',
    '  B -->|backorder| D[Notify customer]',
    '  C --> E[(Warehouse ledger)]',
    '  D --> E',
    '  E --> F[Pick and pack]',
    '  F --> G([Shipment booked])',
    '  subgraph audit [Audit trail]',
    '    H[Append ledger entry]',
    '  end',
    '  F --> H',
    '  note "Order to shipment; the backorder branch rejoins before picking"']);
end;

function ScriptUserFlow: SystemString;
begin
  Result := L([
    'userflow LR',
    '  S([Open app]) --> L(Role check)',
    '  L ==> M[Dashboard]',
    '  L -.-> X[Access denied]',
    '  M --> P[Profile settings]',
    '  P -.-> L',
    '  note "Bold edge is the main path; the dotted edge loops back"']);
end;

function ScriptShapes: SystemString;
begin
  Result := L([
    'block TD',
    '  R[Normal step]',
    '  O(Rounded step)',
    '  S([Stadium step])',
    '  C((Circle step))',
    '  D{Decision point}',
    '  H{{Hexagon}}',
    '  P[/Parallelogram/]',
    '  U[[Subroutine]]',
    '  Y[(Cylinder)]',
    '  R --> O --> S --> C --> D --> H --> P --> U --> Y',
    '  note "One of every silhouette the node model supports"']);
end;

function ScriptPipeline: SystemString;
begin
  Result := L([
    'block LR',
    '  A[Ingest] & B[Transcode] --> Q[Queue]',
    '  Q --> R{Route}',
    '  R -->|hot| H1[Live packager]',
    '  R -->|cold| C1[Archive writer]',
    '  H1 & C1 --> Z[(Object store)]',
    '  Q <--> M[Metrics sink]']);
end;

function ScriptCjkDiagram: SystemString;
begin
  Result := L([
    'flowchart TD',
    '  A([客户下单]) --> B{库存校验}',
    '  B -->|有货| C[锁定库存]',
    '  B -->|缺货| D[通知客户]',
    '  C --> E[拣货出库]',
    '  D --> E',
    '  E --> F([运单生成])',
    '  note "中文标签：字宽按字形测量，折行按节点宽度自动计算"']);
end;

{ ------------------------------- charts ----------------------------------- }

function ScriptCombo: SystemString;
begin
  Result := L([
    'chart bar',
    'title: Revenue trajectory, twelve months',
    'subtitle: plan against actual, ARR in K USD',
    'footer: source: finance extract, fiscal 2026',
    'legend: top',
    'x: Month | category | ticks=12',
    'y: ARR KUSD | integer',
    'table',
    'month, actual, plan',
    'M01, 41, 38',
    'M02, 46, 43',
    'M03, 51, 48',
    'M04, 55, 52',
    'M05, 58, 55',
    'M06, 63, 60',
    'M07, 68, 65',
    'M08, 62, 66',
    'M09, 71, 68',
    'M10, 74, 71',
    'M11, 78, 74',
    'M12, 81, 77',
    'end',
    'series actual',
    'series plan: type=line; color=#8a8f98; linewidth=1.6; marker=circle',
    'ref: 60 | y | TARGET 60',
    'note: 9,78 | Q4 launch | size=9']);
end;

function ScriptStacked: SystemString;
begin
  Result := L([
    'chart bar',
    'title: Channel contribution by month',
    'subtitle: three series sharing one stack group',
    'legend: top',
    'x: Month | category | ticks=6',
    'y: Users K | integer',
    'table',
    'month, direct, partner, organic',
    'M01, 18, 11, 9',
    'M02, 19, 12, 9',
    'M03, 21, 13, 10',
    'M04, 22, 13, 11',
    'M05, 24, 14, 12',
    'M06, 25, 15, 12',
    'end',
    'series direct: stack=main',
    'series partner: stack=main',
    'series organic: stack=main',
    'ref: 55 | y | PLAN 55']);
end;

function ScriptPie: SystemString;
begin
  Result := L([
    'chart pie',
    'title: Portfolio mix',
    'subtitle: donut with collision-aware percentage labels',
    'legend: outside-right',
    'x: Segment | category',
    'y: Share | integer',
    'table',
    'segment, share',
    'Core, 34',
    'Edge, 22',
    'Cloud, 18',
    'Mobile, 12',
    'Lab, 8',
    'Other, 6',
    'end',
    'series share: type=pie; donut=0.42; startangle=90; showpercent=true; showlabels=true']);
end;

function ScriptScatter: SystemString;
begin
  Result := L([
    'chart scatter',
    'title: Latency against payload',
    'subtitle: one dot per request batch, plus a trend line',
    'legend: inside-top-right',
    'x: Payload KB | linear',
    'y: P95 ms | integer',
    'table',
    'payload, latency',
    '4, 38',
    '9, 41',
    '14, 46',
    '22, 52',
    '31, 56',
    '48, 61',
    '63, 58',
    '80, 70',
    '96, 74',
    'end',
    'series latency: type=scatter; name=samples; marker=circle; markersize=6',
    'series latency: type=line; name=trend; color=#c0304f; linewidth=1.2']);
end;

function ScriptLog: SystemString;
begin
  Result := L([
    'chart line',
    'title: Request volume, five orders of magnitude',
    'subtitle: log10 vertical axis with six ticks',
    'x: Day | linear',
    'y: Requests | log | ticks=6 | integer',
    'table',
    'day, requests',
    '1, 12',
    '5, 240',
    '10, 3800',
    '15, 61000',
    '20, 940000',
    '25, 12000000',
    'end',
    'series requests: marker=circle; width=2.2']);
end;

function ScriptHeatmap: SystemString;
begin
  { The hour labels carry an 'h' prefix on purpose: a bare "00" would be
    promoted to a number by the type inference of the data layer, and a numeric
    column is not a usable category column. }
  Result := L([
    'chart heatmap',
    'title: Activity by hour and region',
    'subtitle: long-form rows folded into a matrix',
    'legend: none',
    'x: hour | category',
    'table',
    'hour, region, load',
    'h00, east, 12',
    'h00, west, 8',
    'h00, north, 14',
    'h00, south, 6',
    'h03, east, 18',
    'h03, west, 13',
    'h03, north, 20',
    'h03, south, 8',
    'h09, east, 36',
    'h09, west, 30',
    'h09, north, 39',
    'h09, south, 17',
    'h12, east, 41',
    'h12, west, 38',
    'h12, north, 45',
    'h12, south, 19',
    'h18, east, 33',
    'h18, west, 30',
    'h18, north, 36',
    'h18, south, 15',
    'h21, east, 26',
    'h21, west, 22',
    'h21, north, 28',
    'h21, south, 12',
    'h23, east, 16',
    'h23, west, 12',
    'h23, north, 18',
    'h23, south, 7',
    'end',
    'series load: type=heatmap; ycolumn=region; showvalues=true']);
end;

function ScriptWarnings: SystemString;
begin
  Result := L([
    'chart bar',
    'title: Fault tolerance',
    'subtitle: three deliberate mistakes, the picture still draws',
    'x: Quarter | category',
    'y: Revenue | integer',
    'warn: this keyword does not exist',
    'table',
    'quarter, revenue',
    'Q1, 70',
    'Q2, 66',
    'Q3, 82',
    'Q4, 95',
    'end',
    'series revenu: type=line',
    'series revenue: type=banana',
    'series revenue: width=1.2']);
end;

function ScriptCjkChart: SystemString;
begin
  Result := L([
    'chart bar',
    'title: 各区域营收对比',
    'subtitle: 2026 财年第一季度 / 单位：万元',
    'footer: 数据来源：财务月结快照',
    'theme: paper',
    'legend: inside-top-right',
    'x: 区域 | category',
    'y: 营收 | integer',
    'table',
    '区域, 营收, 计划',
    '华东, 128, 110',
    '华南, 96, 100',
    '华北, 84, 92',
    '西部, 52, 48',
    'end',
    'series 营收',
    'series 计划: type=line; color=#8a8f98; marker=diamond']);
end;

{ ------------------------------- side cars -------------------------------- }

procedure EnsureSideCars(const ADir: SystemString);
var
  CsvName, ChartName: SystemString;
begin
  CsvName := IncludeTrailingPathDelimiter(ADir) + SideCarCsv;
  if not FileExists(CsvName) then
    { Four quarters, a revenue column and a target column. Chinese headers are
      intentional: the CSV reader must decode UTF-8 for this page to work at
      all, so the file is the test. }
    WriteTextUtf8(CsvName,
      '季度,营收,目标' + #10 +
      'Q1, 70, 66' + #10 +
      'Q2, 66, 70' + #10 +
      'Q3, 82, 78' + #10 +
      'Q4, 95, 90' + #10);

  ChartName := IncludeTrailingPathDelimiter(ADir) + SideCarChart;
  if not FileExists(ChartName) then
    { The data: line names the CSV relative to this script, not to the
      executable, which is the rule the page demonstrates. }
    WriteTextUtf8(ChartName,
      'chart bar' + #10 +
      'title: Revenue from a CSV file' + #10 +
      'subtitle: data: ' + SideCarCsv + ' resolves next to this script' + #10 +
      'footer: source: warehouse extract' + #10 +
      'x: 季度 | category' + #10 +
      'y: 营收 | integer' + #10 +
      'data: ' + SideCarCsv + #10 +
      'series 营收' + #10 +
      'series 目标: type=line; color=#8a8f98; marker=diamond' + #10);
end;

{ ------------------------------- factory ---------------------------------- }

function BuildScriptPages(const ADataRoot: SystemString): TObjectList;
var
  P: TScriptPage;
begin
  Result := TObjectList.Create(True);

  P := AddPage(Result, PageFlowTopDown,
    'Order fulfilment, top down',
    'flowchart TD: decision branch, database store, subgraph box',
    'The header selects direction and node shape. A subgraph becomes a titled ' +
    'group box drawn behind its nodes; edge labels sit inside the arrow.',
    'Header + subgraph + caption note; one statement per line',
    'flowchart TD / diamond / cylinder / subgraph / edge label / note',
    spkDiagram, ScriptFlowTopDown);
  { "Append ledger entry" sits inside a subgraph and the caption is a full
    sentence, so this page asks for a wider label column. }
  P.DiagramLabelWidth := 260;

  AddPage(Result, PageUserFlow,
    'Onboarding path, left to right',
    'userflow LR: rounded nodes, thick main path, dotted loop',
    'userflow switches to left-to-right flow with rounded nodes. Edge weight ' +
    'encodes priority: thick for the main path, dotted for the exception and ' +
    'the return edge. A cycle is routed around the flow, never through it.',
    'Edge styles -->, ==>, -.->; a back edge gets its own lane',
    'userflow LR / rounded nodes / thick and dotted edges / cycle routing',
    spkDiagram, ScriptUserFlow);

  AddPage(Result, PageShapes,
    'Every node silhouette',
    'block TD: the nine bracket forms the model supports',
    'One page answers "which shapes can a script ask for": rectangle, rounded, ' +
    'stadium, circle, diamond, hexagon, parallelogram, subroutine, cylinder. ' +
    'The brackets are mermaid spelling, so the same text also renders in a ' +
    'browser.',
    'A[ ] A( ) A([ ]) A(( )) A{ } A{{ }} A[/ /] A[[ ]] A[( )]',
    'block TD / nine shapes / chain edges',
    spkDiagram, ScriptShapes);

  AddPage(Result, PagePipeline,
    'Media pipeline',
    'block LR: fan in, fan out, two-headed feedback edge',
    'The & group syntax merges two sources into one target and splits one ' +
    'source into two. The <--> edge is drawn with arrowheads at both ends and ' +
    'enters the layout as a cycle, so it is routed around the boxes.',
    'Fan in and fan out with &, two-headed edges, orthogonal block routing',
    'block LR / & fan in-out / <--> / cylinder',
    spkDiagram, ScriptPipeline);

  AddPage(Result, PageCjkDiagram,
    'Chinese labels',
    'flowchart TD: CJK node text, branch labels and caption',
    'Labels are measured glyph by glyph and wrapped when wider than the node, ' +
    'so Latin and Chinese text mix without a fixed-width assumption. The script ' +
    'is UTF-8, which the reader detects once when the text is loaded.',
    'Text measurement and wrapping work for CJK without extra setup',
    'flowchart TD / CJK labels / caption note',
    spkDiagram, ScriptCjkDiagram);

  AddPage(Result, PageCombo,
    'Revenue trajectory',
    'chart bar: bars plus a line series, a reference line and a note',
    'One chart document, three layers: bars for actual, a line series for the ' +
    'plan, a horizontal reference line at the target, and an annotation. Every ' +
    'series type belongs to the chart library, so the script never ' +
    're-implements drawing.',
    'A series line carries type=; ref: and note: add annotations',
    'bar / line / marker / reference line / annotation / category axis',
    spkChart, ScriptCombo);

  AddPage(Result, PageStacked,
    'Channel contribution',
    'chart bar: three series in one stack group',
    'stack=<group> sets Stacked and the group name in one parameter, so three ' +
    'columns become one stacked bar per month. The stacked total is what the ' +
    'axis range and the reference line are computed against.',
    'stack=<group> is shorthand for Stacked plus StackGroup',
    'stacked bar / stack group / category axis / reference line',
    spkChart, ScriptStacked);

  AddPage(Result, PagePie,
    'Portfolio mix',
    'chart pie: donut with percentage labels and an outside legend',
    'Pie parameters are ordinary name=value pairs: donut, startangle, ' +
    'showpercent, showlabels. The legend moves outside the plot because the ' +
    'slice labels already carry the numbers.',
    'Pie parameters pass straight through SetParam, no special syntax',
    'pie / donut / startangle / percent labels / outside legend',
    spkChart, ScriptPie);

  AddPage(Result, PageScatter,
    'Latency against payload',
    'chart scatter: dots plus a line series over the same column',
    'Two series may read one column with different types: dots for the ' +
    'measurements, a line for the trend. The script states the axis scale ' +
    'explicitly, so the reader of the script knows what the picture asserts.',
    'Two series over one column show how type= changes the drawing',
    'scatter / line / marker size / linear axes',
    spkChart, ScriptScatter);

  AddPage(Result, PageLog,
    'Request volume, five decades',
    'chart line: log10 vertical axis, six ticks, integer labels',
    'The log axis is an axis flag, not a chart type: "y: Requests | log" ' +
    're-scales the same series. Tick count and integer formatting are axis ' +
    'parameters, so the script states the scale it wants.',
    'Axis flags log, integer, ticks; the series code is untouched',
    'line / log10 axis / tick control / integer format',
    spkChart, ScriptLog);

  AddPage(Result, PageHeatmap,
    'Activity by hour and region',
    'chart heatmap: long-form rows folded into a matrix',
    'A heatmap needs three things per row: x category, y category and value. ' +
    'ycolumn= names the column that supplies the vertical categories, so the ' +
    'table stays a flat extract instead of a pre-pivoted grid. Missing cells ' +
    'stay transparent instead of becoming zero.',
    'ycolumn= picks the vertical category column; holes stay holes',
    'heatmap / long-form data / gradient stops / printed cell values',
    spkChart, ScriptHeatmap);

  { The CSV page reads a real file: "data:" resolves next to the script, and
    the panel shows the file text the parser actually saw. }
  P := AddPage(Result, PageCsv,
    'Revenue from a CSV file',
    'chart bar: data: <csv>, Chinese headers, script read from disk',
    'A chart document may name its data file instead of carrying rows inline. ' +
    'The path resolves against the script file, not the executable, so a ' +
    'script and its CSV travel together. The headers are Chinese, which ' +
    'exercises the reader path from file to pixels.',
    'data: <file> replaces the inline table; the panel shows the loaded text',
    'data: file / CSV reader / CJK headers / relative path',
    spkChart, '');
  { Both the script and its CSV sit next to the executable and carry the exe
    prefix, and the script's own data: line names the prefixed CSV. That keeps
    the "script and data travel together" property inside one flat folder. }
  P.ScriptFilePath := IncludeTrailingPathDelimiter(ADataRoot) + SideCarChart;

  AddPage(Result, PageWarnings,
    'Fault tolerance',
    'chart bar: a misspelled column, an unknown type, a usable series',
    'A half-wrong script still draws. Unknown keywords, unknown series types ' +
    'and unknown columns become warnings, and a missing column warning lists ' +
    'the columns that do exist. Only "no rows" and "no series" fail a parse, ' +
    'so a script can be iterated without losing the picture.',
    'Warnings are collected, not fatal; the panel lists them under the chart',
    'warning collection / unknown column / unknown type / unknown keyword',
    spkChart, ScriptWarnings);

  P := AddPage(Result, PageCjkChart,
    'Chinese chart document',
    'chart bar: CJK title, axes, categories and a script-chosen theme',
    'A chart document may carry its own theme statement, and this page keeps ' +
    'it instead of following the window theme switch: that is the difference ' +
    'between a document and a widget. Titles, axis names and category labels ' +
    'are all CJK, so the text path is exercised from parse to pixel.',
    'theme: inside a script wins over the host theme on this page',
    'CJK document / script-side theme / category axis / legend inside',
    spkChart, ScriptCjkChart);
  P.ScriptOwnsTheme := True;
end;

end.
