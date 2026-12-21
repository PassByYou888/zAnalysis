unit Z.DrawEngine.Chart.ScriptBoard;
{ Board script front end.

  A board is a stack of bands (title, text, chart grid, memo) and a list of
  windows. This unit lets a plain text script describe the whole thing, so the
  window system, its themes, every chart type, the Learn recipes and the node
  diagram engine all come from one document:

    board
      layout title:10%;chart:2x2:72%;memo:18%
      theme learn
      title Quarterly review
      subtitle FY26 Q3, six stores
      text Correlations are stable across the quarter; units lead revenue.
      memo Source: ERP export. Correlation uses Pearson.
      window "Revenue by store" bars3d x=month y=revenue z=quarter
      window "Correlation" learn correlation method=pearson
      window "Demand fit" learn normal column=units;bins=16
      window "Order flow" script flowchart TD\nA[Order]-->B[Pick]

  Grammar rules, kept deliberately plain so a language model can emit them:
    - one directive per line, '#' or '//' starts a comment
    - free text directives (title, subtitle, text, memo) take the rest of the line
    - a window is: window <caption> <kind> [rest], caption may be quoted
    - kind is either a registered script kind ('learn', 'script', ...) or a
      chart series type ('bar', 'bars3d', 'surface3d', ...)
    - chart windows read the normal ';' parameter list; '\n' inside a line
      becomes a newline so a diagram can live on one script line

  Window kinds live in a registry, so a host can add 'sparkline' or 'kpi'
  without touching the parser.
}

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{$DEFINE Z_DRAWENGINE_CHART_SCRIPTBOARD}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib,
  Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Series,
  Z.DrawEngine.Chart, Z.DrawEngine.Chart.Window, Z.DrawEngine.Chart.Learn,
  Z.DrawEngine.ScriptChart;

const
  ChartBoardScriptKindLearn = 'learn';
  ChartBoardScriptKindScript = 'script';

type
  { One window kind. Build fills the cell it is given and returns False when
    the parameters do not fit the data, which the parser records as a warning
    instead of silently drawing an empty panel. The parser owns the cell. }
  TChartBoardScriptKind = class(TCore_Object_Intermediate)
  public
    function KindName: SystemString; virtual; abstract;
    function Description: SystemString; virtual;
    function Build(const ABoard: TChartBoard; const ACell: TChartBoardCell;
      const AParams: SystemString; const AData: TChartDataTable): Boolean; virtual; abstract;
  end;

  TChartBoardScriptKinds = class
  private
    class var FItems: TCore_StringList;
    class function GetList: TCore_StringList;
  public
    { The registry owns the kind, exactly like the band role registry: a host
      that registers one must not free it, and Unregister hands it back. }
    class function Register(const AKind: TChartBoardScriptKind): Boolean;
    class function Unregister(const AName: SystemString): TChartBoardScriptKind;
    class function Find(const AName: SystemString): TChartBoardScriptKind;
    class function Names: TCore_StringList;
    class procedure Shutdown;
  end;

{ Applies one board script to ABoard. The board is cleared first. AData may be
  nil, in which case only diagram and text windows make sense. ADiagnostics
  receives one line per band, window and warning, which is what a demo prints
  when a snapshot looks wrong. Returns False when no band or no window could
  be built. }
function ChartBoardApplyScript(const ABoard: TChartBoard; const AScript: SystemString;
  const AData: TChartDataTable; out ADiagnostics: SystemString): Boolean;

{ Same, but loads the data from a CSV file whose first row is the header. }
function ChartBoardApplyScriptFile(const ABoard: TChartBoard; const AScript: SystemString;
  const ACSVFile: SystemString; out ADiagnostics: SystemString): Boolean;

{ Quote-aware token reader. Reads the next token from S starting at Index,
  skipping blanks, and leaves Index just past it. Quoted tokens may contain
  blanks and are returned without the quotes. }
function ChartBoardScriptToken(const S: SystemString; var Index: Integer): SystemString;

{ Splits a parameter list on ';' and blanks, keeping quoted values together. }
function ChartBoardScriptParams(const S: SystemString): TChartStringArray;

{ Returns the value of 'key=value' in a parameter list, or ADefault. }
function ChartBoardScriptParam(const AParams, AKey, ADefault: SystemString): SystemString;

{ Removes the window keys (legend, xticks, yticks, xtitle, ytitle) from a
  parameter list, so a series or a recipe never receives a layout instruction. }
function ChartBoardFilterParams(const AParams: SystemString): SystemString;

implementation

{ ---------------------------------------------------------------------------- }
{ Registry                                                                     }
{ ---------------------------------------------------------------------------- }

class function TChartBoardScriptKinds.GetList: TCore_StringList;
begin
  if FItems = nil then
  begin
    FItems := TCore_StringList.Create;
    FItems.CaseSensitive := False;
  end;
  Result := FItems;
end;

class function TChartBoardScriptKinds.Register(const AKind: TChartBoardScriptKind): Boolean;
var
  L: TCore_StringList;
  I: Integer;
  Name: SystemString;
begin
  Result := False;
  if AKind = nil then
    Exit;
  Name := LowerCase(AKind.KindName);
  if Name = '' then
    Exit;
  L := GetList;
  I := L.IndexOf(Name);
  if I >= 0 then
  begin
    if L.Objects[I] <> AKind then
    begin
      L.Objects[I].Free;
      L.Objects[I] := AKind;
    end;
  end
  else
    I := L.AddObject(Name, AKind);
  Result := I >= 0;
end;

class function TChartBoardScriptKinds.Unregister(const AName: SystemString): TChartBoardScriptKind;
var
  L: TCore_StringList;
  I: Integer;
begin
  Result := nil;
  if FItems = nil then
    Exit;
  L := FItems;
  I := L.IndexOf(LowerCase(AName));
  if I < 0 then
    Exit;
  Result := TChartBoardScriptKind(L.Objects[I]);
  { Clearing the slot first keeps Shutdown from freeing what the caller took. }
  L.Objects[I] := nil;
  L.Delete(I);
end;

class function TChartBoardScriptKinds.Find(const AName: SystemString): TChartBoardScriptKind;
var
  L: TCore_StringList;
  I: Integer;
begin
  Result := nil;
  if FItems = nil then
    Exit;
  L := FItems;
  I := L.IndexOf(LowerCase(AName));
  if I >= 0 then
    Result := TChartBoardScriptKind(L.Objects[I]);
end;

class function TChartBoardScriptKinds.Names: TCore_StringList;
begin
  Result := GetList;
end;

class procedure TChartBoardScriptKinds.Shutdown;
var
  I: Integer;
begin
  if FItems = nil then
    Exit;
  for I := 0 to FItems.Count - 1 do
    FItems.Objects[I].Free;
  FreeAndNil(FItems);
end;

{ ---------------------------------------------------------------------------- }
{ Tokenizer                                                                    }
{ ---------------------------------------------------------------------------- }

function ChartBoardScriptToken(const S: SystemString; var Index: Integer): SystemString;
var
  Quote: Char;
  Start: Integer;
begin
  Result := '';
  { Both a blank and a semicolon end a token: the parameter list uses ';' as a
    hard separator, and the window header uses blanks. }
  while (Index <= Length(S)) and ((S[Index] <= ' ') or (S[Index] = ';')) do
    Inc(Index);
  if Index > Length(S) then
    Exit;
  if (S[Index] = '"') or (S[Index] = '''') then
  begin
    Quote := S[Index];
    Inc(Index);
    Start := Index;
    while (Index <= Length(S)) and (S[Index] <> Quote) do
      Inc(Index);
    Result := Copy(S, Start, Index - Start);
    Inc(Index);
  end
  else
  begin
    Start := Index;
    while (Index <= Length(S)) and (S[Index] > ' ') and (S[Index] <> ';') do
      Inc(Index);
    Result := Copy(S, Start, Index - Start);
  end;
end;

function ChartBoardScriptParams(const S: SystemString): TChartStringArray;
var
  P, N: Integer;
  Tok: SystemString;
  Buf: TCore_StringList;
begin
  SetLength(Result, 0);
  if Trim(S) = '' then
    Exit;
  Buf := TCore_StringList.Create;
  try
    { A ';' is a hard separator, blanks separate too, and a quoted token keeps
      its blanks. Reusing the token reader for every piece keeps the quoting
      rules in one place. }
    P := 1;
    N := 0;
    while P <= Length(S) do
    begin
      if S[P] <= ' ' then
      begin
        Inc(P);
        Continue;
      end;
      if S[P] = ';' then
      begin
        Inc(P);
        Continue;
      end;
      Tok := ChartBoardScriptToken(S, P);
      if Tok <> '' then
      begin
        Buf.Add(Tok);
        Inc(N);
      end;
    end;
    SetLength(Result, N);
    for P := 0 to N - 1 do
      Result[P] := Buf[P];
  finally
    Buf.Free;
  end;
end;

function ChartBoardScriptParam(const AParams, AKey, ADefault: SystemString): SystemString;
var
  Items: TChartStringArray;
  I, P: Integer;
  Key: SystemString;
begin
  Result := ADefault;
  Items := ChartBoardScriptParams(AParams);
  Key := LowerCase(AKey) + '=';
  for I := 0 to High(Items) do
  begin
    P := Pos('=', Items[I]);
    if P < 2 then
      Continue;
    if LowerCase(Copy(Items[I], 1, P - 1)) + '=' = Key then
      Exit(Copy(Items[I], P + 1, MaxInt));
  end;
end;

{ ---------------------------------------------------------------------------- }
{ Window kinds                                                                 }
{ ---------------------------------------------------------------------------- }

function TChartBoardScriptKind.Description: SystemString;
begin
  Result := KindName;
end;

type
  { The Learn bridge: 'learn <recipe> <params>'. Any recipe in the recipe
    registry works, so a host that adds kmeans gets it here for free. }
  TChartBoardLearnKind = class(TChartBoardScriptKind)
  public
    function KindName: SystemString; override;
    function Description: SystemString; override;
    function Build(const ABoard: TChartBoard; const ACell: TChartBoardCell;
      const AParams: SystemString; const AData: TChartDataTable): Boolean; override;
  end;

  { The diagram bridge: the parameters are the node script itself. }
  TChartBoardDiagramKind = class(TChartBoardScriptKind)
  public
    function KindName: SystemString; override;
    function Description: SystemString; override;
    function Build(const ABoard: TChartBoard; const ACell: TChartBoardCell;
      const AParams: SystemString; const AData: TChartDataTable): Boolean; override;
  end;

  { The sparkline card: one bare trend and the last value, no axes, no legend.
    'spark <col> [note=...]'. It exists because a KPI page wants a number with a
    shape behind it, not a measured chart: the window keeps its frame and
    caption, the chart gives up every tick to the line. }
  TChartBoardSparkKind = class(TChartBoardScriptKind)
  public
    function KindName: SystemString; override;
    function Description: SystemString; override;
    function Build(const ABoard: TChartBoard; const ACell: TChartBoardCell;
      const AParams: SystemString; const AData: TChartDataTable): Boolean; override;
  end;

  { Owns a diagram and paints it into the window plot area. Lives in the cell
    Content slot, so the window frees it together with itself. }
  TChartBoardDiagramContent = class
  private
    FChart: TScriptChart;
    FTheme: TScriptChartTheme;
  public
    constructor Create(const AScript: SystemString);
    destructor Destroy; override;
    procedure ApplyChartTheme(const ATheme: TChartTheme);
    procedure Paint(const ACell: TChartBoardCell; const ACanvas: TChartCanvas;
      const AEngine: TDrawEngine; const ARect: TRectV2; const ATheme: TChartTheme;
      var AHandled: Boolean);
    property Chart: TScriptChart read FChart;
  end;

constructor TChartBoardDiagramContent.Create(const AScript: SystemString);
begin
  inherited Create;
  FChart := TScriptChart.Create;
  FChart.Script := AScript;
  FChart.ShowChartNote := False;
  { A window is wide, so a four node diagram may grow past the default fit cap;
    letting it scale up keeps the label readable at any window size. }
  FChart.MaxFitScale := 2.4;
  FChart.FitMargin := 8;
  { The window frame already is the box, so the diagram must not paint another
    background over it. }
  FChart.DrawBackground := False;
  FTheme := TScriptChartTheme.Learn;
end;

destructor TChartBoardDiagramContent.Destroy;
begin
  FChart.Free;
  FTheme.Free;
  inherited Destroy;
end;

procedure TChartBoardDiagramContent.ApplyChartTheme(const ATheme: TChartTheme);
var
  T: TScriptChartTheme;
begin
  if (ATheme = nil) or (FChart = nil) then
    Exit;
  T := TScriptChartTheme.FromChartTheme(ATheme);
  try
    FChart.ApplyThemeObject(T);
    if FTheme <> nil then
      FTheme.Assign(T);
  finally
    T.Free;
  end;
end;

procedure TChartBoardDiagramContent.Paint(const ACell: TChartBoardCell;
  const ACanvas: TChartCanvas; const AEngine: TDrawEngine; const ARect: TRectV2;
  const ATheme: TChartTheme; var AHandled: Boolean);
begin
  AHandled := False;
  if FChart = nil then
    Exit;
  if ChartRectIsEmpty(ARect) then
  begin
    AHandled := True;
    Exit;
  end;
  { The diagram keeps the plot area, minus a small margin, and fits itself. }
  AHandled := FChart.Render(AEngine, ChartRectDeflate(ARect, 2), ccmScreen);
end;

function TChartBoardLearnKind.KindName: SystemString;
begin
  Result := ChartBoardScriptKindLearn;
end;

function TChartBoardLearnKind.Description: SystemString;
begin
  Result := 'learn <recipe> <params> - runs a Learn recipe into the window';
end;

function TChartBoardLearnKind.Build(const ABoard: TChartBoard; const ACell: TChartBoardCell;
  const AParams: SystemString; const AData: TChartDataTable): Boolean;
var
  Index: Integer;
  Recipe, Rest: SystemString;
begin
  Result := False;
  if (ACell = nil) or (AData = nil) then
    Exit;
  Index := 1;
  Recipe := ChartBoardScriptToken(AParams, Index);
  if Recipe = '' then
    Exit;
  Rest := Trim(Copy(AParams, Index, MaxInt));
  ACell.Chart.Clear;
  Result := ChartLearnBuild(Recipe, AData, ACell, Rest);
end;

function TChartBoardDiagramKind.KindName: SystemString;
begin
  Result := ChartBoardScriptKindScript;
end;

function TChartBoardDiagramKind.Description: SystemString;
begin
  Result := 'script <diagram source> - renders a node diagram in the window';
end;

function TChartBoardDiagramKind.Build(const ABoard: TChartBoard; const ACell: TChartBoardCell;
  const AParams: SystemString; const AData: TChartDataTable): Boolean;
var
  Content: TChartBoardDiagramContent;
  Src: SystemString;
begin
  Result := False;
  if (ACell = nil) or (Trim(AParams) = '') then
    Exit;
  { '\n' is the escape a host writes when the whole script is one line. }
  Src := StringReplace(AParams, '\n', #10, [rfReplaceAll]);
  Src := StringReplace(Src, '\t', '  ', [rfReplaceAll]);
  Content := TChartBoardDiagramContent.Create(Src);
  try
    Content.ApplyChartTheme(ABoard.Theme);
    { The cell owns the content from here on; Chart also reads the table when
      the script binds node labels to columns. }
    ACell.Content := Content;
    ACell.OnPaint := Content.Paint;
    Result := True;
  except
    Content.Free;
    raise;
  end;
end;

function TChartBoardSparkKind.KindName: SystemString;
begin
  Result := 'spark';
end;

function TChartBoardSparkKind.Description: SystemString;
begin
  Result := 'spark <y column> [note=...] - a bare trend line with its last value';
end;

function TChartBoardSparkKind.Build(const ABoard: TChartBoard; const ACell: TChartBoardCell;
  const AParams: SystemString; const AData: TChartDataTable): Boolean;
var
  Index, I, Rows: Integer;
  YCol, XCol, Note, Extra, SeriesText: SystemString;
  Series: TChartSeries;
  V, Last, First: Double;
  S: SystemString;
begin
  Result := False;
  if (ACell = nil) or (AData = nil) or (AData.RowCount = 0) then
    Exit;
  Index := 1;
  YCol := ChartBoardScriptToken(AParams, Index);
  if YCol = '' then
  begin
    { No column named: take the last numeric column, which is the usual shape of
      a page table (label, then one or more measures). }
    for I := 0 to AData.ColumnCount - 1 do
      if AData.Columns[I].Kind = cckNumber then
        YCol := AData.Columns[I].Name;
  end;
  if (YCol = '') or (AData.FindColumn(YCol) = nil) then
    Exit;
  Note := ChartBoardScriptParam(AParams, 'note', '');
  Extra := ChartBoardFilterParams(AParams);

  ACell.Chart.Clear;
  ChartBoardCopyData(AData, ACell.Chart.Data);
  { A sparkline does not need a category axis: a synthetic row index keeps the
    line continuous whatever the label column looks like. It is written after
    the copy, because Clear empties the table the copy just filled. }
  for I := 0 to AData.RowCount - 1 do
    ACell.Chart.Data.SetNumber('_i', I, I);
  XCol := '_i';
  ACell.Chart.Data.RowCount := AData.RowCount;
  ACell.Chart.Title := '';
  ACell.Chart.ShowAxes := False;
  ACell.Chart.Legend.Position := clpNone;
  ACell.Chart.Padding := 2;
  SeriesText := 'linewidth=2;marker=none';
  if Extra <> '' then
    SeriesText := SeriesText + ';' + Extra;
  if XCol <> '' then
    Series := ACell.Chart.AddSeries('line', XCol, YCol, SeriesText)
  else
    Series := ACell.Chart.AddSeries('line', YCol, YCol, SeriesText);
  if Series = nil then
  begin
    ACell.Chart.Clear;
    Exit;
  end;

  { The card reads as "value now, and where it came from": the caption is the
    page's own label, so the trend line needs only the number spelled out. }
  Rows := AData.RowCount;
  First := AData.GetNumber(YCol, 0, 0);
  Last := AData.GetNumber(YCol, Rows - 1, 0);
  S := ChartFormatNumber(Last, 1);
  if Abs(First) > ChartEpsilon then
  begin
    V := (Last - First) / Abs(First) * 100;
    if V >= 0 then
      S := S + '   +' + ChartFormatNumber(V, 1) + '%'
    else
      S := S + '   ' + ChartFormatNumber(V, 1) + '%';
  end;
  if Note <> '' then
    S := Note + '   ' + S;
  ACell.Chart.SubTitle := S;
  ACell.FrameStyle := cbfAccent;
  ACell.HeadStyle := cbhInline;
  Result := True;
end;

{ ---------------------------------------------------------------------------- }
{ Window chrome                                                                }
{ ---------------------------------------------------------------------------- }

const
  { Keys a window consumes for itself. They are never forwarded to a series,
    never forwarded to a recipe, and never printed back into a caption, so
    'legend=none' stays a quiet layout instruction. }
  ChartBoardWindowKeys: array [0 .. 10] of SystemString = (
    'legend', 'xticks', 'yticks', 'xtitle', 'ytitle', 'pad', 'frame', 'head',
    'accent', 'theme', 'skin');

function ChartBoardIsWindowKey(const AKey: SystemString): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 0 to High(ChartBoardWindowKeys) do
    if AKey = ChartBoardWindowKeys[I] then
      Exit(True);
end;

{ Drops the window keys from a key=value parameter text and returns it in the
  same ';' form the series and the recipes read. }
function ChartBoardFilterParams(const AParams: SystemString): SystemString;
var
  Items: TChartStringArray;
  I, P: Integer;
  Item, Key, Acc: SystemString;
begin
  Acc := '';
  Items := ChartBoardScriptParams(AParams);
  for I := 0 to High(Items) do
  begin
    Item := Trim(Items[I]);
    if Item = '' then
      Continue;
    P := Pos('=', Item);
    if P > 1 then
    begin
      Key := LowerCase(Trim(Copy(Item, 1, P - 1)));
      if ChartBoardIsWindowKey(Key) then
        Continue;
    end;
    if Acc <> '' then
      Acc := Acc + ';';
    Acc := Acc + Item;
  end;
  Result := Acc;
end;

{ Applies the window keys to whatever chart the window ended up holding. Called
  after the content is built, so a recipe window and a series window obey the
  same script option. }
procedure ChartBoardApplyChrome(const ACell: TChartBoardCell; const AParams: SystemString);
var
  Key: SystemString;
  N: Integer;
begin
  if (ACell = nil) or (ACell.Chart = nil) then
    Exit;
  Key := LowerCase(ChartBoardScriptParam(AParams, 'legend', ''));
  if (Key = 'none') or (Key = 'off') or (Key = 'false') or (Key = 'no') then
    ACell.Chart.Legend.Position := clpNone
  else if Key = 'right' then
    ACell.Chart.Legend.Position := clpInsideTopRight
  else if (Key = 'top') or (Key = 'above') then
    { A horizontal row above the plot is the layout an office deck uses: it
      costs a line of height and never sits on top of a column. }
    ACell.Chart.Legend.Position := clpTop
  else if (Key = 'outside') or (Key = 'outside_right') then
    ACell.Chart.Legend.Position := clpOutsideRight
  else if Key = 'topleft' then
    ACell.Chart.Legend.Position := clpInsideTopRight;
  { Window chrome: the frame and the header are properties of the window, not
    of the series, so a recipe and a series window can share the same look. }
  Key := LowerCase(ChartBoardScriptParam(AParams, 'frame', ''));
  if Key = 'plain' then
    ACell.FrameStyle := cbfPlain
  else if Key = 'inset' then
    ACell.FrameStyle := cbfInset
  else if Key = 'accent' then
    ACell.FrameStyle := cbfAccent
  else if Key = 'card' then
    ACell.FrameStyle := cbfCard;
  Key := LowerCase(ChartBoardScriptParam(AParams, 'head', ''));
  if Key = 'inline' then
    ACell.HeadStyle := cbhInline
  else if Key = 'banner' then
    ACell.HeadStyle := cbhBanner
  else if (Key = 'stacked') or (Key = 'stack') then
    ACell.HeadStyle := cbhStacked;
  Key := ChartBoardScriptParam(AParams, 'accent', '');
  if Key <> '' then
    ACell.Accent := ChartColorHex(Key);
  { Per-window skin: a page may paint four different themes in one 2x2, which is
    how a deck compares a light and a dark variant side by side. `skin=` and
    `theme=` mean the same thing here; the board-level `theme` line still sets
    the default for every window that does not name one. }
  Key := ChartBoardScriptParam(AParams, 'skin', '');
  if Key = '' then
    Key := ChartBoardScriptParam(AParams, 'theme', '');
  if Key <> '' then
    ACell.ApplySkin(Key);
  N := Round(ChartLearnParamFloat(AParams, 'xticks', 0));
  if N > 1 then
    ACell.Chart.XAxis.TickCount := N;
  N := Round(ChartLearnParamFloat(AParams, 'yticks', 0));
  if N > 1 then
    ACell.Chart.YAxis.TickCount := N;
  Key := ChartBoardScriptParam(AParams, 'xtitle', '');
  if Key <> '' then
    ACell.Chart.XAxis.Title := Key;
  Key := ChartBoardScriptParam(AParams, 'ytitle', '');
  if Key <> '' then
    ACell.Chart.YAxis.Title := Key;
  { A 3D grid paints its depth labels outside the projection box, so a window
    may reserve a margin for them instead of clipping at the frame. }
  N := Round(ChartLearnParamFloat(AParams, 'pad', 0));
  if N > 0 then
    ACell.Chart.Padding := N;
end;

{ ---------------------------------------------------------------------------- }
{ Chart windows                                                                }
{ ---------------------------------------------------------------------------- }

{ Fills a window from a series type plus 'x=', 'y=', 'z=' and anything else
  the series understands. y may list several columns, which yields one series
  per column - the usual 'compare three metrics' request. }
function ChartBoardBuildChartWindow(const ABoard: TChartBoard; const ACell: TChartBoardCell;
  const AKind, AParams: SystemString; const AData: TChartDataTable;
  out AError: SystemString): Boolean;
var
  XColumn, ZColumn, YText, Params, Keyword: SystemString;
  YColumns: TChartStringArray;
  Items: TChartStringArray;
  I, P, N: Integer;
  Col: TChartColumn;
  Keep: TCore_StringList;
  Series: TChartSeries;
begin
  Result := False;
  AError := '';
  if (AData = nil) or (AData.ColumnCount = 0) or (AData.RowCount = 0) then
  begin
    AError := 'no data';
    Exit;
  end;
  XColumn := ChartBoardScriptParam(AParams, 'x', '');
  ZColumn := ChartBoardScriptParam(AParams, 'z', '');
  YText := ChartBoardScriptParam(AParams, 'y', '');
  { Everything except the keys the window itself consumes is a series hint
    (vertical, bins, showvalues...). The window keys are removed so a series
    never sees a parameter it would only ignore. }
  Keep := TCore_StringList.Create;
  try
    Items := ChartBoardScriptParams(AParams);
    for I := 0 to High(Items) do
    begin
      P := Pos('=', Items[I]);
      if P > 1 then
      begin
        Keyword := LowerCase(Copy(Items[I], 1, P - 1));
        if (Keyword = 'x') or (Keyword = 'y') or (Keyword = 'z') or
          (Keyword = 'legend') or (Keyword = 'xticks') or (Keyword = 'yticks') or
          (Keyword = 'xtitle') or (Keyword = 'ytitle') or (Keyword = 'pad') then
          Continue;
      end;
      Keep.Add(Items[I]);
    end;
    Params := Keep.Text;
    Params := StringReplace(Trim(Params), #13#10, ';', [rfReplaceAll]);
    Params := StringReplace(Params, #10, ';', [rfReplaceAll]);
  finally
    Keep.Free;
  end;

  if XColumn = '' then
    XColumn := AData.Columns[0].Name;
  if AData.FindColumn(XColumn) = nil then
  begin
    AError := 'unknown x column "' + XColumn + '"';
    Exit;
  end;

  YColumns := ChartBoardScriptParams(StringReplace(YText, ',', ' ', [rfReplaceAll]));
  if Length(YColumns) = 0 then
  begin
    { No explicit y: take every numeric column that is not the x column. }
    SetLength(YColumns, 0);
    N := 0;
    for I := 0 to AData.ColumnCount - 1 do
    begin
      Col := AData.Columns[I];
      if (Col.Kind = cckNumber) and (not SameText(Col.Name, XColumn)) then
      begin
        SetLength(YColumns, N + 1);
        YColumns[N] := Col.Name;
        Inc(N);
      end;
    end;
  end;
  if Length(YColumns) = 0 then
  begin
    AError := 'no numeric y column';
    Exit;
  end;

  ChartBoardCopyData(AData, ACell.Chart.Data);
  ACell.Chart.Title := '';
  Result := True;
  for I := 0 to High(YColumns) do
  begin
    if ACell.Chart.Data.FindColumn(YColumns[I]) = nil then
    begin
      AError := 'unknown y column "' + YColumns[I] + '"';
      ACell.Chart.Clear;
      Exit(False);
    end;
    { AddSeries returns nil for a type name the series registry does not know,
      so a typo is reported instead of drawing an empty window. }
    if ZColumn <> '' then
      Series := ACell.Chart.AddSeries(AKind, XColumn, YColumns[I],
        Params + ';zcolumn=' + ZColumn)
    else
      Series := ACell.Chart.AddSeries(AKind, XColumn, YColumns[I], Params);
    if Series = nil then
    begin
      AError := 'unknown series type "' + AKind + '"';
      ACell.Chart.Clear;
      Exit(False);
    end;
  end;

  { Window level chrome: a heatmap does not need a legend, and a depth grid
    wants fewer ticks than the default, so both are script options. }
  ChartBoardApplyChrome(ACell, AParams);
end;

{ ---------------------------------------------------------------------------- }
{ Script                                                                       }
{ ---------------------------------------------------------------------------- }

function ChartBoardApplyScript(const ABoard: TChartBoard; const AScript: SystemString;
  const AData: TChartDataTable; out ADiagnostics: SystemString): Boolean;
var
  Lines: TCore_StringList;
  Log: TCore_StringList;
  I, N, J, Index: Integer;
  Line, Keyword, Rest, Caption, Kind, ParamText, ChromeText, Err: SystemString;
  XColumn, ZColumn, YText, SeriesType, YNorm: SystemString;
  SeriesCount: Integer;
  Columns: TChartStringArray;
  Cell: TChartBoardCell;
  KindImpl: TChartBoardScriptKind;
  Windows, Failures: Integer;
begin
  Result := False;
  ADiagnostics := '';
  if ABoard = nil then
  begin
    ADiagnostics := 'board script: nil board';
    Exit;
  end;
  ABoard.ClearCells;
  Windows := 0;
  Failures := 0;
  Log := TCore_StringList.Create;
  Lines := TCore_StringList.Create;
  try
    Lines.Text := AScript;
    for I := 0 to Lines.Count - 1 do
    begin
      Line := Trim(Lines[I]);
      if (Line = '') or (Line[1] = '#') then
        Continue;
      if (Length(Line) >= 2) and (Copy(Line, 1, 2) = '//') then
        Continue;
      Index := 1;
      Keyword := LowerCase(ChartBoardScriptToken(Line, Index));
      Rest := Trim(Copy(Line, Index, MaxInt));
      if Keyword = 'board' then
        Continue
      else if Keyword = 'layout' then
      begin
        try
          ABoard.BandSpec := Rest;
          Log.Add('layout ' + Rest);
        except
          on E: Exception do
          begin
            Inc(Failures);
            Log.Add(Format('line %d: layout "%s" rejected: %s', [I + 1, Rest, E.Message]));
          end;
        end;
      end
      else if Keyword = 'theme' then
      begin
        ABoard.ApplyTheme(Rest);
        Log.Add('theme ' + Rest);
      end
      else if Keyword = 'title' then
        ABoard.Title := Rest
      else if Keyword = 'subtitle' then
        ABoard.SubTitle := Rest
      else if Keyword = 'text' then
        ABoard.Text := Rest
      else if Keyword = 'memo' then
        ABoard.Memo := Rest
      else if Keyword = 'kpi' then
        { Tile row: LABEL=VALUE@DELTA items separated by '|'. Kept as raw text;
          the kpi band parses it at paint time, so a bad item shows up in the
          tile instead of failing the whole script. }
        ABoard.Kpi := Rest
      else if Keyword = 'padding' then
        ABoard.Padding := StrToFloatDef(Rest, ABoard.Padding)
      else if Keyword = 'gap' then
        ABoard.Gap := StrToFloatDef(Rest, ABoard.Gap)
      else if Keyword = 'window' then
      begin
        { The token reader advances a position relative to the string it is
          given, so reset it for the remainder - the header index belongs to
          the whole line. }
        Index := 1;
        Caption := ChartBoardScriptToken(Rest, Index);
        Kind := LowerCase(ChartBoardScriptToken(Rest, Index));
        { The parameters stay raw: a diagram or a recipe can need blanks and
          semicolons that a token split would eat. }
        ParamText := Trim(Copy(Rest, Index, MaxInt));
        { The window keys are read from the untouched text, because a recipe
          call may shorten ParamText before the chrome is applied. }
        ChromeText := ParamText;
        if Kind = '' then
          Kind := 'auto';
        Cell := ABoard.AddCell(Caption);
        Inc(Windows);
        KindImpl := TChartBoardScriptKinds.Find(Kind);
        if KindImpl <> nil then
        begin
          { A recipe takes key=value pairs, so the window keys are cut out
            before the call and replayed onto the finished chart. A diagram
            takes free text and is left alone. }
          if Kind = ChartBoardScriptKindLearn then
            ParamText := ChartBoardFilterParams(ParamText);
          try
            if KindImpl.Build(ABoard, Cell, ParamText, AData) then
            begin
              if Kind <> ChartBoardScriptKindScript then
                ChartBoardApplyChrome(Cell, ChromeText);
              Log.Add('window ' + Caption + ' [' + Kind + ']')
            end
            else
            begin
              Inc(Failures);
              Log.Add(Format('window %s [%s] failed: %s', [Caption, Kind, ParamText]));
            end;
          except
            on E: Exception do
            begin
              Inc(Failures);
              Log.Add(Format('window %s [%s] raised: %s', [Caption, Kind, E.Message]));
            end;
          end;
        end
        else if Kind = 'auto' then
        begin
          if AData = nil then
          begin
            Inc(Failures);
            Log.Add('window ' + Caption + ' [auto] needs a data table');
          end
          else
          begin
            { 'auto' picks the type, then reuses the chart window builder,
              so x=, y=, z= and the window keys all keep their meaning. }
            XColumn := ChartBoardScriptParam(ChromeText, 'x', AData.Columns[0].Name);
            if AData.FindColumn(XColumn) = nil then
              XColumn := AData.Columns[0].Name;
            YText := ChartBoardScriptParam(ChromeText, 'y', '');
            if YText = '' then
            begin
              for J := 0 to AData.ColumnCount - 1 do
                if (AData.Columns[J].Kind = cckNumber) and
                  (not SameText(AData.Columns[J].Name, XColumn)) then
                begin
                  YText := AData.Columns[J].Name;
                  Break;
                end;
            end;
            SetLength(Columns, 1);
            Columns[0] := XColumn;
            ZColumn := ChartBoardScriptParam(ChromeText, 'z', '');
            if ZColumn = '' then
              ZColumn := ChartBoardDetectZ(AData, Columns);
            YNorm := StringReplace(YText, ',', ' ', [rfReplaceAll]);
            SeriesCount := Length(ChartBoardScriptParams(YNorm));
            SeriesType := ChartBoardPickSeriesType(AData, XColumn,
              SeriesCount, ZColumn, True);
            try
              if ChartBoardBuildChartWindow(ABoard, Cell, SeriesType, ChromeText,
                AData, Err) then
                Log.Add('window ' + Caption + ' [auto:' + SeriesType + ']')
              else
              begin
                Inc(Failures);
                Log.Add(Format('window %s [auto:%s] failed: %s',
                  [Caption, SeriesType, Err]));
              end;
            except
              on E: Exception do
              begin
                Inc(Failures);
                Log.Add(Format('window %s [auto:%s] raised: %s',
                  [Caption, SeriesType, E.Message]));
              end;
            end;
          end;
        end
        else
        begin
          try
            if ChartBoardBuildChartWindow(ABoard, Cell, Kind, ParamText, AData, Err) then
              Log.Add('window ' + Caption + ' [' + Kind + ']')
            else
            begin
              Inc(Failures);
              Log.Add(Format('window %s [%s] failed: %s', [Caption, Kind, Err]));
            end;
          except
            { TChart.AddSeries raises for an unregistered type name, so the
              handler has to convert that into a warning too. }
            on E: Exception do
            begin
              Inc(Failures);
              Log.Add(Format('window %s [%s] raised: %s', [Caption, Kind, E.Message]));
            end;
          end;
        end;
      end
      else
      begin
        Inc(Failures);
        Log.Add(Format('line %d: unknown directive "%s"', [I + 1, Keyword]));
      end;
    end;
    N := ABoard.CellCount;
    Log.Add(Format('windows=%d cells=%d failures=%d', [Windows, N, Failures]));
    ADiagnostics := Trim(Log.Text);
    Result := (Windows > 0) and (Failures = 0);
  finally
    Lines.Free;
    Log.Free;
  end;
end;

function ChartBoardApplyScriptFile(const ABoard: TChartBoard; const AScript: SystemString;
  const ACSVFile: SystemString; out ADiagnostics: SystemString): Boolean;
var
  Data: TChartDataTable;
begin
  Result := False;
  Data := TChartDataTable.Create;
  try
    if (ACSVFile <> '') and not Data.LoadCSVFile(ACSVFile) then
    begin
      ADiagnostics := 'board script: cannot read ' + ACSVFile;
      Exit;
    end;
    Result := ChartBoardApplyScript(ABoard, AScript, Data, ADiagnostics);
  finally
    Data.Free;
  end;
end;

initialization
  TChartBoardScriptKinds.Register(TChartBoardLearnKind.Create);
  TChartBoardScriptKinds.Register(TChartBoardDiagramKind.Create);
  TChartBoardScriptKinds.Register(TChartBoardSparkKind.Create);

finalization
  TChartBoardScriptKinds.Shutdown;

end.
