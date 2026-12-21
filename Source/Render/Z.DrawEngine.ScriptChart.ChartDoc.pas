{ ****************************************************************************** }
{ * Z.DrawEngine.ScriptChart.ChartDoc                                       * }
{ * Text document whose output is the chart system (Z.DrawEngine.Chart*.pas). * }
{ *                                                                           * }
{ * Z.DrawEngine.ScriptChart turns a script into a node/edge diagram. This     * }
{ * unit adds the sibling document kind: a script that describes a data table  * }
{ * plus the parameters of TChart, so the picture is drawn by the chart layer  * }
{ * (series, axes, legend, titles, reference lines) rather than by the diagram * }
{ * layout. Same family, same theme presets, and a caller may choose per block * }
{ * whether a section is structure (flowchart) or numbers (chart).             * }
{ *                                                                           * }
{ * Grammar: one statement per line, indentation is not significant.          * }
{ *                                                                           * }
{ *   chart bar                     header: the series type used by lines that  * }
{ *                                 do not name one                             * }
{ *   title: Revenue by region                                                 * }
{ *   subtitle: FY26 Q1                                                        * }
{ *   footer: source: warehouse extract                                        * }
{ *   theme: paper                  light|dark|blueprint|paper|learn(dashboard) * }
{ *   legend: top|inside-top-right|inside-top-left|outside-right|none          * }
{ *   background: #ffffff           theme overrides; applied after the series,  * }
{ *   plot: #fbfbfb                  so the order in the script does not matter * }
{ *   frame: #c9ced6                                                           * }
{ *   text: #14171c                                                            * }
{ *   palette: #4E79A7,#F28E2B                                                 * }
{ *   padding: 14                   chart border to plot, pixels               * }
{ *   range: 0.04                   automatic range padding, fraction of span  * }
{ *   x: Month | category | ticks=12    axis: title | flags | key=value        * }
{ *   y: Revenue | zero                                                       * }
{ *   table                         inline CSV, first row is the header; rows   * }
{ *   month, revenue, plan           continue until a blank line, a keyword    * }
{ *   Jan, 120, 100                  line that carries a colon, or "end"       * }
{ *   Feb, 140, 130                                                           * }
{ *   end                                                                     * }
{ *   series revenue                one series per line; params follow ':'      * }
{ *   series plan: type=line; color=#8a8f98; linewidth=1.6; marker=circle      * }
{ *   ref: 150 | y | SLA            value | axis | label [| color=#c00]        * }
{ *   note: 2,140 | spike           x,y | text [| color=#c00; size=12]         * }
{ *   data: sales.csv               table from CSV instead of inline           * }
{ *                                                                           * }
{ * Reading rules, all chosen so a half-wrong script still draws something:    * }
{ *   * "//" starts a comment outside double quotes; a line starting with "%%"  * }
{ *     is a mermaid initialisation comment and is skipped;                    * }
{ *   * only the first ':' separates keyword and value, so titles may contain  * }
{ *     colons and colours never confuse the reader;                           * }
{ *   * a value wrapped in double quotes keeps its spaces, commas and pipes;    * }
{ *   * unknown keywords, unknown axis flags and unknown legend positions are  * }
{ *     warnings, not errors; only "no rows" and "no series" fail the parse;   * }
{ *   * axis flags: log, category, linear, time, reverse, nogrid, nolabels,    * }
{ *     noticks, zeroline, integer, noaxis; axis keys: title, scale, min, max, * }
{ *     ticks, format. "min"/"max" switch AutoRange off.                       * }
{ *                                                                           * }
{ * Why the work is delegated: data columns are handed to TChartDataTable, so  * }
{ * CSV quoting, delimiter detection and numeric promotion are the chart       * }
{ * library's own code; series and parameters go through TChart.AddSeries and  * }
{ * TChartSeries.SetParam; colours and numbers go through Chart.Base helpers.  * }
{ * There is no second CSV reader and no second parameter vocabulary here.     * }
{ ****************************************************************************** }
unit Z.DrawEngine.ScriptChart.ChartDoc;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib,
  Z.DrawEngine, Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series,
  Z.DrawEngine.Chart.Legend, Z.DrawEngine.Chart.Reference,
  Z.DrawEngine.Chart,
  { Used for one thing: ScriptChartLoadTextFile, the byte level text reader of
    this family. It decides UTF-8 versus system code page once, so a chart with
    a Chinese title decodes exactly like a diagram script does. The dependency
    runs one way only: the diagram unit never refers to this one. }
  Z.DrawEngine.ScriptChart;

type
  { A chart document: script in, TChart out.

    Chart is created once and cleared in place on every Parse, so a caller may
    keep a reference to it and adjust typography or theme between Parse and
    Render, the way a direct chart program would. }
  TScriptChartDoc = class(TCore_Object_Intermediate)
  private
    FScript: SystemString;
    FFileName: SystemString;
    FChart: TChart;
    FWarnings: TCore_StringList;
    FSeriesSpecs: TCore_StringList;
    FTableLines: TCore_StringList;
    FInTable: Boolean;
    FTableStartLine: Integer;
    FLastError: SystemString;
    FLastDiagnostics: SystemString;
    FHeaderType: SystemString;
    FThemeName: SystemString;
    FThemeBackground: SystemString;
    FThemePlot: SystemString;
    FThemeFrame: SystemString;
    FThemeText: SystemString;
    FThemePalette: SystemString;
    FRowCountAtParse: Integer;
    FSeriesCountAtParse: Integer;
    procedure Warn(const LineNo: Integer; const Msg: SystemString);
    function Fail(const LineNo: Integer; const Msg: SystemString): Boolean;
    procedure ResetDocument;
    procedure FlushTable;
    function ResolveDataPath(const Path: SystemString): SystemString;
    function DefaultXColumn(const YColumn: SystemString): SystemString;
    { Applies one statement. Failures go to LastError, never to an exception. }
    procedure ApplyStatement(const Line: SystemString);
    procedure ApplyAxis(const Vertical: Boolean; const Value: SystemString;
      const LineNo: Integer);
    procedure ApplyLegend(const Value: SystemString; const LineNo: Integer);
    procedure ApplySeries(const Value: SystemString; const LineNo: Integer);
    procedure ApplyReference(const Value: SystemString; const LineNo: Integer);
    procedure ApplyNote(const Value: SystemString; const LineNo: Integer);
    procedure ApplyThemeAtEnd;
    procedure SetScript(const Value: SystemString);
  public
    constructor Create; virtual;
    destructor Destroy; override;

    property Script: SystemString read FScript write SetScript;
    { The file the script was read from; also the base for a relative "data:"
      path, and empty when the script came from LoadText. }
    property FileName: SystemString read FFileName;
    { The chart document. Never nil; owned by this object. }
    property Chart: TChart read FChart;

    function LoadText(const AText: SystemString): Boolean;
    function LoadFile(const AFileName: SystemString): Boolean;

    { Parses Script into Chart. False means nothing can be drawn: see LastError.
      Recoverable problems land in Warnings as 'line N: text'. }
    function Parse: Boolean;

    function Render(const AEngine: TDrawEngine; const ARect: TRectV2;
      const AMode: TChartCoordMode = ccmScreen): Boolean;

    { Structural summary, valid after Render because axis ranges are computed
      there: kind, row/column/series counts, axis scale and range, series
      identity. Deliberately free of pixel coordinates so the same document can
      be compared between FPC and Delphi, whose font engines differ. }
    function Digest: SystemString;

    property Warnings: TCore_StringList read FWarnings;
    property LastError: SystemString read FLastError;
    property LastDiagnostics: SystemString read FLastDiagnostics;
    property HeaderType: SystemString read FHeaderType;
    property RowCount: Integer read FRowCountAtParse;
    property SeriesCount: Integer read FSeriesCountAtParse;
  end;

{ True when the first meaningful line is "chart" or "chart <type>". Lets a
  caller route a block to this document class before paying for a parse. }
function ScriptChartDocIsChartScript(const AText: SystemString): Boolean;

{ The keyword vocabulary, '|' separated, for a --help screen or a validator. }
function ScriptChartDocKeywords: SystemString;

implementation

uses
  { Registration only: these units' initialisation sections call
    RegisterChartSeries for every built-in type. Nothing here is referenced,
    the linker keeps them because the unit is in the uses list. }
  Z.DrawEngine.Chart.All;

const
  { Keywords this reader understands. A table row may begin with one of these
    words ("title, 12") and stays data, because a table is only closed by a
    keyword that carries a colon, by a blank line, or by "end". }
  DocKeywords: array [0 .. 20] of SystemString = (
    'chart', 'title', 'subtitle', 'footer', 'theme', 'background', 'plot',
    'frame', 'text', 'palette', 'legend', 'padding', 'range', 'x', 'y',
    'table', 'end', 'series', 'ref', 'note', 'data');

function ScriptChartDocKeywords: SystemString;
var
  i: Integer;
begin
  Result := '';
  for i := 0 to High(DocKeywords) do
    if Result = '' then
      Result := DocKeywords[i]
    else
      Result := Result + '|' + DocKeywords[i]; { ASCII only, safe to concatenate }
end;

{ Splits on LF and drops one trailing CR per line. Byte-copy only: no character
  by character appending, which would let a CP936 conversion mangle CJK text. }
function DocSplitLines(const AText: SystemString): TCore_StringList;
var
  i, StartPos: Integer;
  Line: SystemString;
begin
  Result := TCore_StringList.Create;
  if AText = '' then
    Exit;
  StartPos := 1;
  for i := 1 to Length(AText) do
    if AText[i] = #10 then
    begin
      Line := Copy(AText, StartPos, i - StartPos);
      if (Line <> '') and (Line[Length(Line)] = #13) then
        Delete(Line, Length(Line), 1);
      Result.Add(Line);
      StartPos := i + 1;
    end;
  if StartPos <= Length(AText) then
  begin
    Line := Copy(AText, StartPos, Length(AText) - StartPos + 1);
    if (Line <> '') and (Line[Length(Line)] = #13) then
      Delete(Line, Length(Line), 1);
    Result.Add(Line);
  end;
end;

{ Trims spaces and tabs. Plain Trim leaves leading tabs, which would leak into
  the keyword of an indented table. }
function DocTrim(const S: SystemString): SystemString;
begin
  Result := S;
  while (Result <> '') and ((Result[1] = ' ') or (Result[1] = #9)) do
    Delete(Result, 1, 1);
  while (Result <> '') and ((Result[Length(Result)] = ' ') or
    (Result[Length(Result)] = #9)) do
    Delete(Result, Length(Result), 1);
end;

{ Removes a trailing comment. "//" counts only outside double quotes, so a
  title or a path may contain it. }
function DocStripComment(const S: SystemString): SystemString;
var
  i: Integer;
  InQuote: Boolean;
begin
  Result := S;
  InQuote := False;
  i := 1;
  while i < Length(Result) do
  begin
    if Result[i] = '"' then
      InQuote := not InQuote
    else if (not InQuote) and (Result[i] = '/') and (Result[i + 1] = '/') then
    begin
      Result := Copy(Result, 1, i - 1);
      Exit;
    end;
    Inc(i);
  end;
end;

function DocIsKeyword(const Word_: SystemString): Boolean;
var
  i: Integer;
begin
  Result := False;
  for i := 0 to High(DocKeywords) do
    if SameText(Word_, DocKeywords[i]) then
      Exit(True);
end;

{ The statement word: text before the first ':' or first space, lower cased.
  A table row like "North, 120" yields "north," which is no keyword, so the row
  stays data. }
function DocWordOf(const S: SystemString): SystemString;
var
  Text: SystemString;
  P: Integer;
begin
  Text := DocTrim(S);
  P := Pos(':', Text);
  if P > 0 then
    Text := Copy(Text, 1, P - 1);
  P := Pos(' ', Text);
  if P > 0 then
    Text := Copy(Text, 1, P - 1);
  P := Pos(#9, Text);
  if P > 0 then
    Text := Copy(Text, 1, P - 1);
  Result := LowerCase(DocTrim(Text));
end;

{ Payload of a statement: the line without its leading keyword, and without the
  ':' that may follow it. Only the keyword is removed, never the first colon of
  the line, because the payload itself may contain colons: "title: p50: a
  survey", "series plan: color=#c00" and "note: 2,3 | time: 12ms" must all keep
  their inner colon. }
function DocPayloadOf(const S, Word_: SystemString): SystemString;
begin
  Result := DocTrim(Copy(S, Length(Word_) + 1, MaxInt));
  if (Result <> '') and (Result[1] = ':') then
    Result := DocTrim(Copy(Result, 2, MaxInt));
end;

function DocUnquote(const S: SystemString): SystemString;
begin
  Result := DocTrim(S);
  if (Length(Result) >= 2) and (Result[1] = '"') and
    (Result[Length(Result)] = '"') then
    Result := Copy(Result, 2, Length(Result) - 2);
end;

{ Removes every double quote. In this dialect a quote only ever protects a
  separator or a space, so the quotes themselves are punctuation, not text:
  "Bucket "1s|5s"" becomes "Bucket 1s|5s" and a column may be written
  series "p99 ms" and still bind to the CSV header p99 ms. Delete based, so a
  CJK string is never rebuilt character by character. }
function DocStripQuotes(const S: SystemString): SystemString;
var
  P: Integer;
begin
  Result := S;
  P := Pos('"', Result);
  while P > 0 do
  begin
    Delete(Result, P, 1);
    P := Pos('"', Result);
  end;
end;

{ Splits a value on a separator that does not appear inside double quotes.
  Axis, reference and annotation lines use '|' for their fields; the note
  position uses ','. }
function DocSplitFields(const S: SystemString; const Sep: Char): TChartStringArray;
var
  i, N, StartPos: Integer;
  InQuote: Boolean;
  C: Char;
  Part: SystemString;
begin
  SetLength(Result, 0);
  InQuote := False;
  StartPos := 1;
  N := 0;
  for i := 1 to Length(S) do
  begin
    C := S[i];
    if C = '"' then
    begin
      InQuote := not InQuote;
      Continue;
    end;
    if InQuote or (C <> Sep) then
      Continue;
    Part := DocTrim(Copy(S, StartPos, i - StartPos));
    SetLength(Result, N + 1);
    Result[N] := DocStripQuotes(DocUnquote(Part));
    Inc(N);
    StartPos := i + 1;
  end;
  { Trailing field, also the whole string when there is no separator at all. }
  Part := DocTrim(Copy(S, StartPos, MaxInt));
  SetLength(Result, N + 1);
  Result[N] := DocStripQuotes(DocUnquote(Part));
end;

{ Column names joined for a diagnostic message: "a", "b", "c". }
function ColumnNameList(const Data: TChartDataTable): SystemString;
var
  i: Integer;
  Col: TChartColumn;
begin
  Result := '';
  for i := 0 to Data.ColumnCount - 1 do
  begin
    Col := Data.Columns[i];
    if Col = nil then
      Continue;
    if Result = '' then
      Result := '"' + Col.Name + '"'
    else
      { String concatenation, never a Char append: CJK column names must keep
        their bytes. }
      Result := Result + ', "' + Col.Name + '"';
  end;
  if Result = '' then
    Result := '(none)';
end;

function DocAxisScaleFromName(const S: SystemString;
  out Scale: TChartAxisScale): Boolean;var
  N: SystemString;
begin
  Result := True;
  N := LowerCase(DocTrim(S));
  if (N = 'linear') or (N = 'number') then
    Scale := casLinear
  else if (N = 'log') or (N = 'log10') then
    Scale := casLog10
  else if (N = 'category') or (N = 'cat') then
    Scale := casCategory
  else if (N = 'time') or (N = 'date') then
    Scale := casTime
  else
    Result := False;
end;

function ScriptChartDocIsChartScript(const AText: SystemString): Boolean;
var
  Lines: TCore_StringList;
  i: Integer;
  Line, W: SystemString;
begin
  Result := False;
  Lines := DocSplitLines(AText);
  try
    for i := 0 to Lines.Count - 1 do
    begin
      Line := DocTrim(DocStripComment(Lines[i]));
      if Line = '' then
        Continue;
      if Copy(Line, 1, 2) = '%%' then
        Continue;
      W := DocWordOf(Line);
      Exit(W = 'chart');
    end;
  finally
    Lines.Free;
  end;
end;

{ ---------------------------------------------------------------------------- }
{ TScriptChartDoc                                                              }
{ ---------------------------------------------------------------------------- }

constructor TScriptChartDoc.Create;
begin
  inherited Create;
  FChart := TChart.Create;
  FWarnings := TCore_StringList.Create;
  FSeriesSpecs := TCore_StringList.Create;
  FTableLines := TCore_StringList.Create;
  FScript := '';
  FFileName := '';
  FLastError := '';
  FLastDiagnostics := '';
  FInTable := False;
  FTableStartLine := 0;
  FRowCountAtParse := 0;
  FSeriesCountAtParse := 0;
  ResetDocument;
end;

destructor TScriptChartDoc.Destroy;
begin
  FTableLines.Free;
  FSeriesSpecs.Free;
  FWarnings.Free;
  FChart.Free;
  inherited Destroy;
end;

procedure TScriptChartDoc.SetScript(const Value: SystemString);
begin
  FScript := Value;
  { A text script has no file identity, so a relative data path must not keep
    pointing at a previously loaded file's directory. }
  FFileName := '';
end;

procedure TScriptChartDoc.Warn(const LineNo: Integer; const Msg: SystemString);
begin
  { Numbered the same way as the diagram reader's warnings, so one log can
    collect both document kinds. }
  if LineNo > 0 then
    FWarnings.Add(Format('line %d: %s', [LineNo, Msg]))
  else
    FWarnings.Add(Msg);
end;

function TScriptChartDoc.Fail(const LineNo: Integer; const Msg: SystemString): Boolean;
begin
  if LineNo > 0 then
    FLastError := Format('line %d: %s', [LineNo, Msg])
  else
    FLastError := Msg;
  Result := False;
end;

procedure TScriptChartDoc.ResetDocument;
begin
  FChart.Clear;
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := True;
  FChart.Padding := 12;
  FChart.RangePadding := 0.04;
  FChart.Legend.Visible := True;
  FChart.Legend.Position := clpInsideTopRight;
  FChart.XAxis.Scale := casCategory;
  FChart.YAxis.Scale := casLinear;
  FHeaderType := '';
  FThemeName := 'light';
  FThemeBackground := '';
  FThemePlot := '';
  FThemeFrame := '';
  FThemeText := '';
  FThemePalette := '';
  FSeriesSpecs.Clear;
  FRowCountAtParse := 0;
  FSeriesCountAtParse := 0;
end;

procedure TScriptChartDoc.FlushTable;
var
  Ok: Boolean;
begin
  if not FInTable then
    Exit;
  FInTable := False;
  if FTableLines.Count = 0 then
    Exit;
  { The chart library's CSV reader: quoted fields, delimiter detection and
    numeric column promotion all come from there, so an inline table and a CSV
    file behave the same. LoadCSVText clears the table first. }
  Ok := FChart.Data.LoadCSVText(FTableLines.Text);
  FTableLines.Clear;
  if not Ok then
    Warn(FTableStartLine, 'the table has no usable rows');
end;

function TScriptChartDoc.ResolveDataPath(const Path: SystemString): SystemString;
var
  T: SystemString;
begin
  T := DocTrim(Path);
  if T = '' then
    Exit('');
  { A relative data path is resolved against the script's own directory: a
    reader started from another working directory still finds its table. }
  if (ExtractFileDrive(T) = '') and (FFileName <> '') then
    T := IncludeTrailingPathDelimiter(ExtractFileDir(ExpandFileName(FFileName))) + T;
  Result := T;
end;

{ The X column of a series that did not name one: the first textual column, as
  long as it is not the value column. This is what a category chart needs; with
  no textual column the chart falls back to the row index. }
function TScriptChartDoc.DefaultXColumn(const YColumn: SystemString): SystemString;
var
  i: Integer;
  Col: TChartColumn;
begin
  { A series without an explicit x column is plotted against row index. That is
    right for a bar chart over named categories, and wrong for a line or scatter
    whose rows carry their own numeric abscissa: the points land on 0..N-1 and
    the picture silently claims something the data does not say.

    So: prefer the first text column, and when the table has none (a pure
    numeric extract, e.g. day,requests), fall back to the first numeric column
    that is not the y column. }
  Result := '';
  for i := 0 to FChart.Data.ColumnCount - 1 do
  begin
    Col := FChart.Data.Columns[i];
    if (Col <> nil) and (Col.Kind = cckText) and
      (not SameText(Col.Name, YColumn)) then
      Exit(Col.Name);
  end;
  for i := 0 to FChart.Data.ColumnCount - 1 do
  begin
    Col := FChart.Data.Columns[i];
    if (Col <> nil) and (not SameText(Col.Name, YColumn)) then
      Exit(Col.Name);
  end;
end;

procedure TScriptChartDoc.ApplyStatement(const Line: SystemString);
var
  W, V: SystemString;
  D: Double;
begin
  W := DocWordOf(Line);
  V := DocPayloadOf(Line, W);

  if W = 'chart' then
  begin
    if V <> '' then
      FHeaderType := LowerCase(DocTrim(V));
    Exit;
  end;

  if W = 'title' then
    FChart.Title := DocUnquote(V)
  else if W = 'subtitle' then
    FChart.SubTitle := DocUnquote(V)
  else if W = 'footer' then
    FChart.Footer := DocUnquote(V)
  else if W = 'theme' then
  begin
    if V = '' then
      Warn(0, '"theme" without a name; light is used')
    else
      FThemeName := LowerCase(DocTrim(V));
  end
  else if W = 'background' then
    FThemeBackground := V
  else if W = 'plot' then
    FThemePlot := V
  else if W = 'frame' then
    FThemeFrame := V
  else if W = 'text' then
    FThemeText := V
  else if W = 'palette' then
    FThemePalette := V
  else if W = 'legend' then
    ApplyLegend(V, 0)
  else if W = 'padding' then
  begin
    { Nested instead of "and": a failed conversion must not be followed by a
      comparison on the untouched out parameter. }
    if ChartTryStrToFloat(V, D) then
    begin
      if D >= 0 then
        FChart.Padding := D
      else
        Warn(0, 'padding cannot be negative; the default is kept');
    end
    else
      Warn(0, 'padding needs a number; the default is kept');
  end
  else if W = 'range' then
  begin
    if ChartTryStrToFloat(V, D) then
    begin
      if (D >= 0) and (D < 1) then
        FChart.RangePadding := D
      else
        Warn(0, 'range needs a fraction between 0 and 1; the default is kept');
    end
    else
      Warn(0, 'range needs a number; the default is kept');
  end
  else if W = 'x' then
    ApplyAxis(False, V, 0)
  else if W = 'y' then
    ApplyAxis(True, V, 0)
  else if W = 'data' then
  begin
    if V = '' then
      Warn(0, '"data" without a file name')
    else if not FChart.Data.LoadCSVFile(ResolveDataPath(V)) then
      Warn(0, Format('data file "%s" could not be read as CSV', [ResolveDataPath(V)]));
  end
  else if W = 'series' then
    ApplySeries(V, 0)
  else if W = 'ref' then
    ApplyReference(V, 0)
  else if W = 'note' then
    ApplyNote(V, 0)
  else if W = 'table' then
  begin
    if V <> '' then
      Warn(0, 'text after "table" is ignored; rows start on the next line');
    FlushTable;
    FInTable := True;
  end
  else if W = 'end' then
    FlushTable
  else
    Warn(0, Format('unknown statement "%s" ignored', [W]));
end;

procedure TScriptChartDoc.ApplyAxis(const Vertical: Boolean; const Value: SystemString;
  const LineNo: Integer);
var
  Fields: TChartStringArray;
  Axis: TChartAxis;
  i, Eq: Integer;
  Field, Key, ParamValue: SystemString;
  Scale: TChartAxisScale;
  D: Double;
begin
  if Vertical then
    Axis := FChart.YAxis
  else
    Axis := FChart.XAxis;
  Fields := DocSplitFields(Value, '|');
  { First field is the axis title, where a reader expects it. An empty value
    ("x:") leaves the title untouched. }
  if (Length(Fields) > 0) and (DocTrim(Fields[0]) <> '') then
    Axis.Title := Fields[0];
  for i := 1 to High(Fields) do
  begin
    Field := DocTrim(Fields[i]);
    if Field = '' then
      Continue;
    Eq := Pos('=', Field);
    if Eq > 0 then
    begin
      Key := LowerCase(DocTrim(Copy(Field, 1, Eq - 1)));
      ParamValue := DocTrim(Copy(Field, Eq + 1, MaxInt));
      if Key = 'title' then
        Axis.Title := ParamValue
      else if Key = 'scale' then
      begin
        if DocAxisScaleFromName(ParamValue, Scale) then
          Axis.Scale := Scale
        else
          Warn(LineNo, Format('unknown axis scale "%s"; the current one is kept',
            [ParamValue]));
      end
      else if Key = 'min' then
      begin
        if ChartTryStrToFloat(ParamValue, D) then
        begin
          Axis.MinValue := D;
          Axis.AutoRange := False;
        end
        else
          Warn(LineNo, 'axis min needs a number');
      end
      else if Key = 'max' then
      begin
        if ChartTryStrToFloat(ParamValue, D) then
        begin
          Axis.MaxValue := D;
          Axis.AutoRange := False;
        end
        else
          Warn(LineNo, 'axis max needs a number');
      end
      else if Key = 'ticks' then
        Axis.TickCount := ChartStrToIntDef(ParamValue, Axis.TickCount)
      else if (Key = 'format') or (Key = 'tickformat') then
        Axis.TickFormat := ParamValue
      else
        Warn(LineNo, Format('unknown axis key "%s" ignored', [Key]));
    end
    else
    begin
      Key := LowerCase(Field);
      if Key = 'log' then
        Axis.Scale := casLog10
      else if Key = 'category' then
        Axis.Scale := casCategory
      else if Key = 'linear' then
        Axis.Scale := casLinear
      else if Key = 'time' then
        Axis.Scale := casTime
      else if Key = 'reverse' then
        Axis.Reversed := True
      else if Key = 'nogrid' then
        Axis.ShowGrid := False
      else if Key = 'nolabels' then
        Axis.ShowLabels := False
      else if Key = 'noticks' then
        Axis.ShowTicks := False
      else if (Key = 'zero') or (Key = 'zeroline') then
        Axis.ShowZeroLine := True
      else if Key = 'integer' then
        Axis.TickInteger := True
      else if Key = 'noaxis' then
        Axis.ShowAxis := False
      else
        Warn(LineNo, Format('unknown axis flag "%s" ignored', [Key]));
    end;
  end;
end;

procedure TScriptChartDoc.ApplyLegend(const Value: SystemString; const LineNo: Integer);
var
  N: SystemString;
begin
  N := LowerCase(DocTrim(Value));
  if N = '' then
  begin
    Warn(LineNo, '"legend" without a position');
    Exit;
  end;
  if N = 'none' then
  begin
    FChart.Legend.Visible := False;
    FChart.Legend.Position := clpNone;
  end
  else if N = 'top' then
  begin
    FChart.Legend.Visible := True;
    FChart.Legend.Position := clpTop;
  end
  else if (N = 'inside-top-right') or (N = 'inside') or (N = 'right') then
  begin
    FChart.Legend.Visible := True;
    FChart.Legend.Position := clpInsideTopRight;
  end
  else if N = 'inside-top-left' then
  begin
    FChart.Legend.Visible := True;
    FChart.Legend.Position := clpInsideTopLeft;
  end
  else if (N = 'outside-right') or (N = 'outside') then
  begin
    FChart.Legend.Visible := True;
    FChart.Legend.Position := clpOutsideRight;
  end
  else
    Warn(LineNo, Format('unknown legend position "%s"; inside-top-right is kept',
      [Value]));
end;

procedure TScriptChartDoc.ApplySeries(const Value: SystemString; const LineNo: Integer);
var
  ColPart, ParamPart, TypeName, XColumn, SpecText: SystemString;
  P, i: Integer;
  Names, Values: TChartStringArray;
  S: TChartSeries;
  Key: SystemString;
  ExplicitX: Boolean;
  YCatColumn, AltColumn: SystemString;
begin
  { "series <y column>: params"; only the first ':' separates, the rest is a
    ';' separated name=value list handled by ChartSplitParams. }
  P := Pos(':', Value);
  if P > 0 then
  begin
    { A column name may be quoted to carry a space, as in series "p99 ms". }
    ColPart := DocStripQuotes(DocTrim(Copy(Value, 1, P - 1)));
    ParamPart := DocTrim(Copy(Value, P + 1, MaxInt));
  end
  else
  begin
    ColPart := DocStripQuotes(DocTrim(Value));
    ParamPart := '';
  end;
  if ColPart = '' then
  begin
    Warn(LineNo, 'series needs a column name');
    Exit;
  end;
  if FChart.Data.FindColumn(ColPart) = nil then
  begin
    { Listing the columns turns a "not found" into an actionable message; a
      column name mismatch is the most common script error by far. }
    Warn(LineNo, Format('series column "%s" is not in the table; skipped ' +
      '(available: %s)', [ColPart, ColumnNameList(FChart.Data)]));
    Exit;
  end;

  { The type is decided before the series is created: a bar does not accept
    fillalpha and a pie does not accept barwidth, so the object has to be the
    right class before the remaining parameters are applied. }
  ChartSplitParams(ParamPart, Names, Values);
  TypeName := FHeaderType;
  XColumn := '';
  YCatColumn := '';
  ExplicitX := False;
  for i := 0 to High(Names) do
  begin
    Key := LowerCase(DocTrim(Names[i]));
    if Key = 'type' then
      TypeName := LowerCase(DocTrim(Values[i]))
    else if (Key = 'x') or (Key = 'xcolumn') then
    begin
      XColumn := DocStripQuotes(DocTrim(Values[i]));
      ExplicitX := True;
    end
    else if (Key = 'ycolumn') or (Key = 'ycat') then
      YCatColumn := DocStripQuotes(DocTrim(Values[i]));
  end;
  if TypeName = '' then
  begin
    TypeName := 'bar';
    Warn(LineNo, 'no type in the header and none in the line; bar is used');
  end;
  if not IsChartSeriesRegistered(TypeName) then
  begin
    Warn(LineNo, Format('unknown series type "%s"; skipped', [TypeName]));
    Exit;
  end;
  if not ExplicitX then
    XColumn := DefaultXColumn(ColPart);

  { A heatmap builds a matrix from x category, y category and value. If both
    categories resolve to the same column the matrix collapses onto a diagonal
    and every row overwrites its neighbour - a wrong picture with no warning.
    Prefer a different column, and say so when even that is impossible. }
  if SameText(TypeName, 'heatmap') and (YCatColumn <> '') then
  begin
    if SameText(XColumn, YCatColumn) or (XColumn = '') then
    begin
      AltColumn := '';
      for i := 0 to FChart.Data.ColumnCount - 1 do
        if (FChart.Data.Columns[i] <> nil) and
          (not SameText(FChart.Data.Columns[i].Name, ColPart)) and
          (not SameText(FChart.Data.Columns[i].Name, YCatColumn)) then
        begin
          AltColumn := FChart.Data.Columns[i].Name;
          Break;
        end;
      if (not ExplicitX) and (AltColumn <> '') then
        XColumn := AltColumn
      else
        Warn(LineNo, Format('heatmap: x and y category are both column "%s"; ' +
          'the matrix would collapse onto a diagonal. Set an explicit x column.',
          [YCatColumn]));
    end;
  end;

  try
    S := FChart.AddSeries(TypeName, XColumn, ColPart, '');
  except
    on E: Exception do
    begin
      { AddSeries raises only for an unregistered type, which was checked
        above; anything else here is a real bug and must not disappear. }
      Fail(LineNo, Format('series "%s" could not be created: %s',
        [ColPart, E.Message]));
      Exit;
    end;
  end;

  for i := 0 to High(Names) do
  begin
    Key := LowerCase(DocTrim(Names[i]));
    if (Key = 'type') or (Key = 'x') or (Key = 'xcolumn') then
      Continue
    else if Key = 'name' then
      S.Name := DocTrim(Values[i])
    else if (Key = 'color') or (Key = 'colour') then
      S.SetParam('color', DocTrim(Values[i]))
    else if Key = 'width' then
      S.SetParam('linewidth', DocTrim(Values[i]))
    else if Key = 'stack' then
    begin
      { "stack=group" is the short form for a stacked series in a named group. }
      S.Stacked := True;
      S.StackGroup := DocTrim(Values[i]);
    end
    else
      { Everything else belongs to the series class (barwidth, fillalpha, inner,
        depth, ...). SetParam ignores names it does not know, so a script written
        for a newer library still opens in an older one. }
      S.SetParam(DocTrim(Names[i]), DocTrim(Values[i]));
  end;

  SpecText := TypeName + '(' + S.XColumn + '->' + S.YColumn + ')';
  if ParamPart <> '' then
    SpecText := SpecText + ':' + ParamPart;
  FSeriesSpecs.Add(SpecText);
end;

procedure TScriptChartDoc.ApplyReference(const Value: SystemString; const LineNo: Integer);
var
  Fields: TChartStringArray;
  V: Double;
  Dir: TChartAxisDirection;
  LabelText, AxisName, ParamPart, Key, ParamValue: SystemString;
  P: Integer;
  R: TChartReferenceLine;
begin
  Fields := DocSplitFields(Value, '|');
  if (Length(Fields) = 0) or (Fields[0] = '') then
  begin
    Warn(LineNo, 'ref needs "value | axis | label"');
    Exit;
  end;
  if not ChartTryStrToFloat(Fields[0], V) then
  begin
    Warn(LineNo, Format('ref value "%s" is not a number', [Fields[0]]));
    Exit;
  end;
  Dir := cadHorizontal;
  LabelText := '';
  if Length(Fields) > 1 then
  begin
    AxisName := LowerCase(DocTrim(Fields[1]));
    if (AxisName = 'x') or (AxisName = 'vertical') or (AxisName = 'v') then
      Dir := cadVertical
    else if (AxisName = 'y') or (AxisName = 'horizontal') or (AxisName = 'h') then
      Dir := cadHorizontal
    else if AxisName <> '' then
      Warn(LineNo, Format('unknown ref axis "%s"; horizontal is used', [Fields[1]]));
  end;
  if Length(Fields) > 2 then
    LabelText := Fields[2];
  R := FChart.AddReferenceLine(V, Dir, LabelText);
  if (Length(Fields) > 3) and (R <> nil) then
  begin
    ParamPart := Fields[3];
    P := Pos('=', ParamPart);
    if P > 0 then
    begin
      Key := LowerCase(DocTrim(Copy(ParamPart, 1, P - 1)));
      ParamValue := DocTrim(Copy(ParamPart, P + 1, MaxInt));
      if Key = 'color' then
        R.Color := ChartStrToColorDef(ParamValue, R.Color)
      else
        Warn(LineNo, Format('unknown ref key "%s" ignored', [Key]));
    end;
  end;
end;

procedure TScriptChartDoc.ApplyNote(const Value: SystemString; const LineNo: Integer);
var
  Fields, Coords: TChartStringArray;
  X, Y: Double;
  A: TChartAnnotation;
  Text, ParamPart, Key, ParamValue: SystemString;
  P: Integer;
begin
  Fields := DocSplitFields(Value, '|');
  if (Length(Fields) = 0) or (Fields[0] = '') then
  begin
    Warn(LineNo, 'note needs "x,y | text"');
    Exit;
  end;
  Coords := DocSplitFields(Fields[0], ',');
  if Length(Coords) < 2 then
  begin
    Warn(LineNo, Format('note position "%s" needs "x,y"', [Fields[0]]));
    Exit;
  end;
  if not ChartTryStrToFloat(Coords[0], X) then
  begin
    Warn(LineNo, Format('note x "%s" is not a number', [Coords[0]]));
    Exit;
  end;
  if not ChartTryStrToFloat(Coords[1], Y) then
  begin
    Warn(LineNo, Format('note y "%s" is not a number', [Coords[1]]));
    Exit;
  end;
  Text := '';
  if Length(Fields) > 1 then
    Text := Fields[1];
  A := FChart.AddAnnotation(X, Y, Text);
  if (Length(Fields) > 2) and (A <> nil) then
  begin
    ParamPart := Fields[2];
    P := Pos('=', ParamPart);
    if P > 0 then
    begin
      Key := LowerCase(DocTrim(Copy(ParamPart, 1, P - 1)));
      ParamValue := DocTrim(Copy(ParamPart, P + 1, MaxInt));
      if Key = 'color' then
        A.Color := ChartStrToColorDef(ParamValue, A.Color)
      else if Key = 'size' then
        A.FontSize := ChartStrToFloatDef(ParamValue, A.FontSize)
      else
        Warn(LineNo, Format('unknown note key "%s" ignored', [Key]));
    end;
  end;
end;

procedure TScriptChartDoc.ApplyThemeAtEnd;
var
  T: TChartTheme;
  Colors: TChartStringArray;
  i: Integer;
  C: TDEColor;
begin
  { Applied once, after every series exists: ApplyTheme recolours only series
    that never had an explicit colour, which is exactly what a script palette
    means, and it makes the order of "theme:" in the script irrelevant. }
  FChart.ApplyTheme(FThemeName);
  T := FChart.Theme;
  if FThemeBackground <> '' then
    T.ChartBackground := ChartStrToColorDef(FThemeBackground, T.ChartBackground);
  if FThemePlot <> '' then
    T.PlotBackground := ChartStrToColorDef(FThemePlot, T.PlotBackground);
  if FThemeFrame <> '' then
    T.FrameColor := ChartStrToColorDef(FThemeFrame, T.FrameColor);
  if FThemeText <> '' then
  begin
    T.TextColor := ChartStrToColorDef(FThemeText, T.TextColor);
    T.TitleColor := T.TextColor;
    T.AxisTitleColor := T.TextColor;
    T.SubtitleColor := ChartColorMix(T.TextColor, T.ChartBackground, 0.45);
    T.TickLabelColor := ChartColorMix(T.TextColor, T.ChartBackground, 0.25);
  end;
  if FThemePalette <> '' then
  begin
    Colors := DocSplitFields(FThemePalette, ',');
    SetLength(T.Palette, 0);
    for i := 0 to High(Colors) do
      if Colors[i] <> '' then
      begin
        C := ChartStrToColorDef(Colors[i], ChartColor(0.40, 0.50, 0.60, 1));
        SetLength(T.Palette, Length(T.Palette) + 1);
        T.Palette[High(T.Palette)] := C;
      end;
    { Recolour by hand: ApplyTheme ran with the preset palette, so series
      colours follow the preset, not the one the script just named. Guarded on
      PaletteCount because Colors[] computes an index modulo the palette size. }
    if T.PaletteCount > 0 then
      for i := 0 to FChart.SeriesCount - 1 do
        if (FChart.Series[i] <> nil) and (not FChart.Series[i].ColorExplicit) then
          FChart.Series[i].SetDefaultColor(T.Colors[i]);
  end;
  if T.PaletteCount = 0 then
    Warn(0, 'the palette is empty; series colours fall back to grey');
end;

function TScriptChartDoc.LoadText(const AText: SystemString): Boolean;
begin
  FScript := AText;
  FFileName := '';
  Result := True;
end;

function TScriptChartDoc.LoadFile(const AFileName: SystemString): Boolean;
var
  Text: SystemString;
begin
  Result := False;
  FLastError := '';
  if not FileExists(AFileName) then
    Exit(Fail(0, Format('script file not found: %s', [AFileName])));
  if not ScriptChartLoadTextFile(AFileName, Text) then
    Exit(Fail(0, Format('script file could not be read: %s', [AFileName])));
  FScript := Text;
  FFileName := AFileName;
  Result := True;
end;

function TScriptChartDoc.Parse: Boolean;
var
  Lines: TCore_StringList;
  i: Integer;
  Line, W: SystemString;
  SeenHeader, SeenData: Boolean;
  LineNo: Integer;
begin
  Result := False;
  FLastError := '';
  FLastDiagnostics := '';
  FWarnings.Clear;
  ResetDocument;
  FTableLines.Clear;
  FInTable := False;

  Lines := DocSplitLines(FScript);
  try
    SeenHeader := False;
    SeenData := False;
    for i := 0 to Lines.Count - 1 do
    begin
      LineNo := i + 1;
      Line := DocStripComment(Lines[i]);
      Line := DocTrim(Line);
      if Line = '' then
      begin
        { A blank line closes an inline table: the cheapest way to say the data
          stops here without an explicit "end". }
        FlushTable;
        Continue;
      end;
      if Copy(Line, 1, 2) = '%%' then
        Continue;

      W := DocWordOf(Line);
      if FInTable then
      begin
        if W = 'end' then
        begin
          FlushTable;
          Continue;
        end;
        if not (DocIsKeyword(W) and (Pos(':', Line) > 0)) then
        begin
          if FTableLines.Count = 0 then
            FTableStartLine := LineNo;
          FTableLines.Add(Line);
          Continue;
        end;
      end;
      FlushTable;

      if W = 'chart' then
      begin
        if SeenHeader then
        begin
          Warn(LineNo, 'a second "chart" header is ignored');
          Continue;
        end;
        SeenHeader := True;
      end
      else if (W = 'table') or (W = 'data') then
      begin
        { One data source per document. A second one simply replaces the first,
          which is worth a line in the log rather than a silent row loss. }
        if SeenData then
          Warn(LineNo, '"' + W + '" replaces the previous data source');
        SeenData := True;
      end;

      ApplyStatement(Line);
      if FLastError <> '' then
        Exit;
    end;
    FlushTable;
  finally
    Lines.Free;
  end;

  if FChart.Data.RowCount = 0 then
    Exit(Fail(0, 'the document has no data rows; add a "table" block or a "data" line'));
  if FChart.SeriesCount = 0 then
    Exit(Fail(0, 'the document has no series; add a "series <column>" line'));

  ApplyThemeAtEnd;

  FRowCountAtParse := FChart.Data.RowCount;
  FSeriesCountAtParse := FChart.SeriesCount;
  FLastDiagnostics := Format('rows=%d columns=%d series=%d warnings=%d',
    [FChart.Data.RowCount, FChart.Data.ColumnCount, FChart.SeriesCount, FWarnings.Count]);
  Result := True;
end;

function TScriptChartDoc.Render(const AEngine: TDrawEngine; const ARect: TRectV2;
  const AMode: TChartCoordMode): Boolean;
begin
  Result := FChart.Render(AEngine, ARect, AMode);
  { The chart facade owns the diagnostics; mirror them so a caller has one place
    to look after either a parse or a render failure. }
  FLastError := FChart.LastError;
  FLastDiagnostics := FChart.LastDiagnostics;
end;

function TScriptChartDoc.Digest: SystemString;
var
  Lines: TCore_StringList;
  i, j: Integer;
  S: TChartSeries;
  Col: TChartColumn;
begin
  Lines := TCore_StringList.Create;
  try
    Lines.Add(Format('chartdoc: kind=%s rows=%d columns=%d series=%d',
      [FHeaderType, FChart.Data.RowCount, FChart.Data.ColumnCount,
       FChart.SeriesCount]));
    Lines.Add(Format('  text: title=%s sub=%s footer=%s',
      [FChart.Title, FChart.SubTitle, FChart.Footer]));
    Lines.Add(Format('  look: theme=%s legend=%d padding=%.3f range=%.3f',
      [FChart.Theme.Name, Ord(FChart.Legend.Position), FChart.Padding,
       FChart.RangePadding]));
    Lines.Add(Format('  xaxis: scale=%d ticks=%d min=%.3f max=%.3f rev=%s',
      [Ord(FChart.XAxis.Scale), FChart.XAxis.TickCountActual,
       FChart.XAxis.MinValue, FChart.XAxis.MaxValue,
       ChartBoolText(FChart.XAxis.Reversed)]));
    Lines.Add(Format('  yaxis: scale=%d ticks=%d min=%.3f max=%.3f rev=%s',
      [Ord(FChart.YAxis.Scale), FChart.YAxis.TickCountActual,
       FChart.YAxis.MinValue, FChart.YAxis.MaxValue,
       ChartBoolText(FChart.YAxis.Reversed)]));
    for j := 0 to FChart.Data.ColumnCount - 1 do
    begin
      Col := FChart.Data.Columns[j];
      if Col = nil then
        Continue;
      Lines.Add(Format('  column %d: %s kind=%d rows=%d', [j, Col.Name,
        Ord(Col.Kind), Col.RowCount]));
    end;
    for i := 0 to FChart.SeriesCount - 1 do
    begin
      S := FChart.Series[i];
      if S = nil then
        Continue;
      Lines.Add(Format('  series %d: type=%s name=%s x=%s y=%s color=%s ' +
        'visible=%s stacked=%s group=%s valid=%s',
        [i, S.SeriesTypeName, S.Name, S.XColumn, S.YColumn,
         ChartColorToHex(S.Color), ChartBoolText(S.Visible),
         ChartBoolText(S.Stacked), S.StackGroup, ChartBoolText(S.Valid)]));
    end;
    for i := 0 to FSeriesSpecs.Count - 1 do
      Lines.Add('  spec ' + IntToStr(i) + ': ' + FSeriesSpecs[i]);
    Lines.Add(Format('  markup: refs=%d notes=%d warnings=%d',
      [FChart.ReferenceCount, FChart.AnnotationCount, FWarnings.Count]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.
