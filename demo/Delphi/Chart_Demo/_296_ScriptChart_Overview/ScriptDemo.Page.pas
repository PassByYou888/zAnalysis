unit ScriptDemo.Page;

{ One page of the ScriptChart overview suite.

  A page owns nothing but a script: either a flow-diagram script for
  TScriptChart, or a chart document for TScriptChartDoc, which drives the whole
  Z.DrawEngine.Chart family (every registered series type, axes, legend,
  reference line, annotation).

  A page renders two things side by side, so the demo shows cause and effect:
    * left  - the picture produced from the script,
    * right - the script itself, line numbered.
  Chrome, theming and the window around it belong to TScriptDemoHost, so every
  page is guaranteed to look identical. }

interface

uses
  System.SysUtils, System.Diagnostics, System.Math, System.Types,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base,
  Z.DrawEngine.ScriptChart,
  Z.DrawEngine.ScriptChart.ChartDoc,
  ChartDemo.Common;

type
  { A page is either a diagram page or a chart page. They share the chrome but
    drive two different renderers, which is the point of the suite: one script
    dialect per target system. }
  TScriptPageKind = (spkDiagram, spkChart);

const
  { Caption pill text size. Kept as one constant so the measurement and the
    drawing can never disagree. }
  CaptionPillSize = 9.0;

type
  TScriptPage = class
  private
    FDiagram: TScriptChart;
    FDoc: TScriptChartDoc;
    FLastError: SystemString;
    FThemeName: SystemString;
    FWarnings: TCore_StringList;
    FScriptLines: TCore_StringList;
    FParseMS: Double;
    procedure ParseDiagram;
    procedure ParseChart;
    procedure SplitScriptLines;
    procedure CollectWarnings;
    procedure DrawCaption(const D: TDrawEngine; const R: TRectV2);
    procedure DrawScriptPanel(const D: TDrawEngine; const R: TRectV2);
    procedure DrawDiagnostics(const D: TDrawEngine; const R: TRectV2);
    function GetWarningCount: Integer;
  public
    { Identity and wording. The host prints Title and SubTitle in the window
      header, so the card only repeats the identifier and the ingredient list. }
    Id: SystemString;
    Title: SystemString;
    SubTitle: SystemString;
    Description: SystemString;
    ReadmeLine: SystemString;
    TypeList: SystemString;
    Kind: TScriptPageKind;
    { The DSL source of this page, shown verbatim in the right-hand panel, so
      the demo doubles as documentation of both dialects. When ScriptFilePath
      is set, it is replaced by the text actually read from the file. }
    ScriptText: SystemString;
    { Optional script file (absolute path, resolved by the host). A chart page
      loaded from a file demonstrates the "data: relative to the script"
      rule, and the panel shows the file contents rather than a copy. }
    ScriptFilePath: SystemString;
    { When the script itself carries a theme statement, the host must not
      override it: this page exists to show script-side theme control. }
    ScriptOwnsTheme: Boolean;
    { Optional diagram label wrap width, in design units. The raster font atlas
      has a fixed wide cell, so its measured advance is much larger than the
      drawn glyphs; a page with long labels raises this so a label is not
      chopped inside a word. 0 keeps the engine default. }
    DiagramLabelWidth: Double;

    constructor Create;
    destructor Destroy; override;

    { Parses the script once. The host calls it after the global theme is set;
      a theme switch never re-parses. }
    function Prepare: Boolean;
    { Re-applies a theme preset to the live object, keeping all script state. }
    procedure ApplyTheme(const AName: SystemString);
    procedure ResetStatus;

    { Paints the page card: caption, picture, script panel, diagnostics.
      Never raises; problems land in LastError. }
    procedure Render(const AEngine: TDrawEngine; const ARect: TRectV2);

    { Footer metric: node/edge counts for a diagram, row/series counts for a
      chart document. }
    function Metric: SystemString;
    function KindName: SystemString;

    property LastError: SystemString read FLastError;
    property Warnings: TCore_StringList read FWarnings;
    property WarningCount: Integer read GetWarningCount;
    property ParseMS: Double read FParseMS;
    property Diagram: TScriptChart read FDiagram;
    property Doc: TScriptChartDoc read FDoc;
    property ThemeName: SystemString read FThemeName;
  end;

implementation

{ ---------------------------- helpers ------------------------------------- }

function PageClamp(const V, Lo, Hi: Double): Double; inline;
begin
  if V < Lo then
    Result := Lo
  else if V > Hi then
    Result := Hi
  else
    Result := V;
end;

{ Trims spaces and tabs without any per-character string concatenation, which
  would run text through the default code page and damage non-ASCII characters. }
function PageTrimmed(const S: SystemString): SystemString;
var
  A, B: Integer;
begin
  A := 1;
  B := Length(S);
  while (A <= B) and (S[A] <= ' ') do
    Inc(A);
  while (B >= A) and (S[B] <= ' ') do
    Dec(B);
  if A > B then
    Result := ''
  else
    Result := Copy(S, A, B - A + 1);
end;

{ First whitespace-delimited token of a line, used only for colouring. }
function PageFirstWord(const S: SystemString): SystemString;
var
  I, L, Start: Integer;
begin
  L := Length(S);
  I := 1;
  while (I <= L) and (S[I] <= ' ') do
    Inc(I);
  if I > L then
  begin
    Result := '';
    Exit;
  end;
  Start := I;
  while (I <= L) and (S[I] > ' ') do
    Inc(I);
  Result := Copy(S, Start, I - Start);
end;

{ ---------------------------- lifecycle ------------------------------------ }

constructor TScriptPage.Create;
begin
  inherited Create;
  FDiagram := nil;
  FDoc := nil;
  FWarnings := TCore_StringList.Create;
  FScriptLines := TCore_StringList.Create;
  FThemeName := 'learn';
  FLastError := '';
  FParseMS := 0;
  Kind := spkDiagram;
  ScriptFilePath := '';
  ScriptOwnsTheme := False;
  DiagramLabelWidth := 0;
end;

destructor TScriptPage.Destroy;
begin
  FreeAndNil(FDiagram);
  FreeAndNil(FDoc);
  FreeAndNil(FWarnings);
  FreeAndNil(FScriptLines);
  inherited Destroy;
end;

procedure TScriptPage.ResetStatus;
begin
  FLastError := '';
  FWarnings.Clear;
  FParseMS := 0;
end;

function TScriptPage.GetWarningCount: Integer;
begin
  Result := FWarnings.Count;
end;

function TScriptPage.KindName: SystemString;
begin
  if Kind = spkChart then
    Result := 'chart-document'
  else
    Result := 'flow-diagram';
end;

procedure TScriptPage.SplitScriptLines;
var
  Rest, Line: SystemString;
  P: Integer;
begin
  FScriptLines.Clear;
  { Splits on LF and drops a trailing CR, so CRLF and LF scripts both display
    correctly. Copy-based, no per-character concatenation. }
  Rest := ScriptText;
  while True do
  begin
    P := Pos(#10, Rest);
    if P = 0 then
    begin
      Line := Rest;
      Rest := '';
    end
    else
    begin
      Line := Copy(Rest, 1, P - 1);
      Rest := Copy(Rest, P + 1, MaxInt);
    end;
    if (Length(Line) > 0) and (Line[Length(Line)] = #13) then
      Line := Copy(Line, 1, Length(Line) - 1);
    FScriptLines.Add(Line);
    if P = 0 then
      Break;
  end;
end;

{ Parses into a fresh object so that a re-parse (for instance after editing a
  script at design time) cannot inherit stale series or stale warnings. }
procedure TScriptPage.ParseDiagram;
var
  T0: TStopwatch;
begin
  FreeAndNil(FDiagram);
  FDiagram := TScriptChart.Create;
  FDiagram.Script := ScriptText;
  { The label wrap width must be set before the layout runs, which happens
    inside Render; setting it after Parse is early enough and keeps the script
    untouched. }
  if DiagramLabelWidth > 0 then
    FDiagram.MaxLabelWidth := DiagramLabelWidth;
  T0 := TStopwatch.StartNew;
  try
    if not FDiagram.Parse then
      if FDiagram.LastError <> '' then
        FLastError := 'diagram: ' + FDiagram.LastError
      else
        FLastError := 'diagram: script could not be parsed';
  except
    on E: Exception do
      FLastError := 'diagram: ' + E.ClassName + ': ' + E.Message;
  end;
  T0.Stop;
  FParseMS := T0.Elapsed.TotalMilliseconds;
end;

procedure TScriptPage.ParseChart;
var
  T0: TStopwatch;
  Loaded: Boolean;
begin
  FreeAndNil(FDoc);
  FDoc := TScriptChartDoc.Create;
  T0 := TStopwatch.StartNew;
  try
    Loaded := True;
    if ScriptFilePath <> '' then
    begin
      { Loading from a file is what makes "data: sales.csv" resolve next to the
        script instead of next to the executable. The panel then shows the
        file text, so a viewer sees exactly what the parser saw. }
      Loaded := FDoc.LoadFile(ScriptFilePath);
      if Loaded then
      begin
        ScriptText := FDoc.Script;
        SplitScriptLines;
      end;
    end
    else
      FDoc.Script := ScriptText;
    if not Loaded then
      FLastError := 'chart: script file could not be read: ' + ScriptFilePath
    else if not FDoc.Parse then
      if FDoc.LastError <> '' then
        FLastError := 'chart: ' + FDoc.LastError
      else
        FLastError := 'chart: script could not be parsed';
  except
    on E: Exception do
      FLastError := 'chart: ' + E.ClassName + ': ' + E.Message;
  end;
  T0.Stop;
  FParseMS := T0.Elapsed.TotalMilliseconds;
end;

procedure TScriptPage.CollectWarnings;
var
  I: Integer;
  L: TCore_StringList;
begin
  FWarnings.Clear;
  L := nil;
  if Kind = spkChart then
  begin
    if FDoc <> nil then
      L := FDoc.Warnings;
  end
  else if FDiagram <> nil then
    L := FDiagram.Warnings;
  if L <> nil then
    for I := 0 to L.Count - 1 do
      FWarnings.Add(L[I]);
end;

function TScriptPage.Prepare: Boolean;
begin
  FLastError := '';
  SplitScriptLines;
  if Kind = spkChart then
    ParseChart
  else
    ParseDiagram;
  CollectWarnings;
  { A diagram with no nodes, or a chart document with neither series nor
    warnings, produced nothing: say so instead of showing a blank card. }
  if FLastError = '' then
  begin
    if Kind = spkChart then
    begin
      if (FDoc <> nil) and (FDoc.SeriesCount = 0) and (FDoc.Warnings.Count = 0) then
        FLastError := 'chart document produced no series';
    end
    else if (FDiagram = nil) or (FDiagram.NodeCount = 0) then
      FLastError := 'diagram produced no nodes';
  end;
  { A script "theme:" statement is applied at the end of Parse, so this is the
    authoritative theme name for the page and for the footer. }
  if (FLastError = '') and (Kind = spkChart) and (FDoc <> nil) then
    if FDoc.Chart.Theme.Name <> '' then
      FThemeName := FDoc.Chart.Theme.Name;
  Result := FLastError = '';
end;

procedure TScriptPage.ApplyTheme(const AName: SystemString);
var
  ChartTheme: TChartTheme;
  DiagramTheme: TScriptChartTheme;
begin
  { Pages that demonstrate script-side theming keep what the script chose. }
  if ScriptOwnsTheme and (Kind = spkChart) and (FDoc <> nil) then
    Exit;
  FThemeName := AName;
  { The demo registry carries thirty palettes while TChartTheme.Preset knows
    five names; anything else falls back to the light preset without saying so.
    Building the theme from the registry means a page really renders the
    palette the footer claims, for both diagrams and charts. }
  ChartTheme := DemoCreateChartTheme;
  try
    if Kind = spkChart then
    begin
      if FDoc <> nil then
        FDoc.Chart.ApplyThemeObject(ChartTheme);
    end
    else if FDiagram <> nil then
    begin
      DiagramTheme := TScriptChartTheme.FromChartTheme(ChartTheme);
      try
        FDiagram.ApplyThemeObject(DiagramTheme);
      finally
        DiagramTheme.Free;
      end;
    end;
  finally
    ChartTheme.Free;
  end;
end;

function TScriptPage.Metric: SystemString;
begin
  Result := '';
  if Kind = spkChart then
  begin
    if FDoc <> nil then
      Result := Format('%d rows / %d series', [FDoc.RowCount, FDoc.SeriesCount]);
  end
  else if FDiagram <> nil then
    Result := Format('%d nodes / %d edges',
      [FDiagram.NodeCount, FDiagram.EdgeCount]);
end;

{ ---------------------------- painting ------------------------------------- }

procedure TScriptPage.DrawCaption(const D: TDrawEngine; const R: TRectV2);
var
  PillWidth, TextX: Double;
begin
  { The identifier pill must fit its text: page ids differ in length and a
    fixed width silently overlapped the ingredient list with longer ones. The
    engine measures the text, so nothing is guessed. }
  PillWidth := D.GetTextSize(Id, CaptionPillSize)[0] + 18;
  DemoPill(D, R[0, 0], R[0, 1] + 2, PillWidth, 20, Id, DemoAccent,
    CaptionPillSize);
  TextX := R[0, 0] + PillWidth + 10;
  DemoText(D, TextX, R[0, 1] + 4, R[1, 0] - TextX, 18, TypeList, 9.4,
    DemoMuted, False);
end;

procedure TScriptPage.DrawScriptPanel(const D: TDrawEngine; const R: TRectV2);
var
  I, LineCount: Integer;
  Y, LineHeight, Size: Double;
  S, Word: SystemString;
  C: TDEColor;
begin
  DemoFill(D, R, DemoPanelRaised);
  D.DrawBox(R, DAlpha(DemoBorder, 0.9), 1.0);

  DemoText(D, R[0, 0] + 10, R[0, 1] + 8, R[1, 0] - R[0, 0] - 20, 14,
    'SCRIPT / ' + UpperCase(KindName), 8.6, DemoAccent, False);
  D.DrawLine(Vec2(R[0, 0] + 10, R[0, 1] + 24),
    Vec2(R[1, 0] - 10, R[0, 1] + 24), DAlpha(DemoBorder, 0.8), 1.0);

  LineHeight := 12.6;
  Size := 8.6;
  Y := R[0, 1] + 30;
  LineCount := FScriptLines.Count;
  for I := 0 to LineCount - 1 do
  begin
    if Y + LineHeight > R[1, 1] - 2 then
      Break;
    S := FScriptLines[I];
    Word := PageFirstWord(S);
    { '#' opens a comment. Document headers and the diagram opener are accent;
      'end' closes a block and is violet; everything else is body ink. }
    if Word = '' then
      C := DAlpha(DemoMuted, 0.30)
    else if Word[1] = '#' then
      C := DAlpha(DemoMuted, 0.70)
    else if (Word = 'chart') or (Word = 'flowchart') or (Word = 'graph') or
      (Word = 'digraph') then
      C := DemoAccent
    else if Word = 'end' then
      C := DemoViolet
    else
      C := DemoInk;
    DemoText(D, R[0, 0] + 8, Y, 24, LineHeight, IntToStr(I + 1), Size,
      DAlpha(DemoMuted, 0.55), False);
    DemoText(D, R[0, 0] + 32, Y, R[1, 0] - R[0, 0] - 42, LineHeight,
      PageTrimmed(S), Size, C, False);
    Y := Y + LineHeight;
  end;
end;

procedure TScriptPage.DrawDiagnostics(const D: TDrawEngine; const R: TRectV2);
var
  I, Shown: Integer;
  Y: Double;
  S: SystemString;
begin
  if FLastError <> '' then
  begin
    DemoText(D, R[0, 0], R[0, 1] + 20, R[1, 0] - R[0, 0], 22,
      'SCRIPT ERROR', 11.5, DemoPink, False);
    DemoText(D, R[0, 0], R[0, 1] + 46, R[1, 0] - R[0, 0], 60, FLastError,
      9.6, DemoMuted, False);
    Exit;
  end;
  { Warnings are not fatal: the picture is still drawn and the first few
    warnings appear underneath, so a mistyped column name is visible and
    actionable rather than silent. }
  Shown := Min(FWarnings.Count, 4);
  Y := R[1, 1] - Shown * 13;
  for I := 0 to Shown - 1 do
  begin
    S := FWarnings[I];
    DemoText(D, R[0, 0], Y, R[1, 0] - R[0, 0], 13, 'WARN  ' + S, 8.6,
      DemoAmber, False);
    Y := Y + 13;
  end;
end;

procedure TScriptPage.Render(const AEngine: TDrawEngine; const ARect: TRectV2);
var
  Card, Caption, Body, Picture, Panel, Strip: TRectV2;
  PanelWidth, Pad, CaptionHeight, WarnReserve: Double;
begin
  Card := ARect;
  DemoFill(AEngine, Card, DemoPanel);
  AEngine.DrawBox(Card, DemoBorder, 1.0);

  Pad := 14;
  CaptionHeight := 26;
  Caption := DemoRect(Card[0, 0] + Pad, Card[0, 1] + Pad,
    Card[1, 0] - Pad, Card[0, 1] + Pad + CaptionHeight);
  DrawCaption(AEngine, Caption);

  Body := DemoRect(Card[0, 0] + Pad, Caption[1, 1] + 8,
    Card[1, 0] - Pad, Card[1, 1] - Pad);

  { The script panel is proportional but bounded, so a 1280-wide window and a
    1920-wide window both keep the picture the dominant element. }
  PanelWidth := PageClamp((Card[1, 0] - Card[0, 0]) * 0.34, 340, 520);
  Picture := DemoRect(Body[0, 0], Body[0, 1], Body[1, 0] - PanelWidth - 14,
    Body[1, 1]);
  Panel := DemoRect(Picture[1, 0] + 14, Body[0, 1], Body[1, 0], Body[1, 1]);
  DrawScriptPanel(AEngine, Panel);

  if FLastError = '' then
  begin
    WarnReserve := Min(FWarnings.Count, 4) * 13 + 4;
    Strip := DemoRect(Picture[0, 0], Picture[1, 1] - WarnReserve, Picture[1, 0],
      Picture[1, 1]);
    Picture := DemoRect(Picture[0, 0], Picture[0, 1], Picture[1, 0],
      Picture[1, 1] - WarnReserve);
    if Kind = spkChart then
    begin
      if FDoc <> nil then
        FDoc.Render(AEngine, Picture);
    end
    else if FDiagram <> nil then
      FDiagram.Render(AEngine, Picture);
    DrawDiagnostics(AEngine, Strip);
  end
  else
    DrawDiagnostics(AEngine, Picture);
end;

end.
