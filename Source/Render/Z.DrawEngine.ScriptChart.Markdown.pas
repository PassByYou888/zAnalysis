{ ****************************************************************************** }
{ * Z.DrawEngine.ScriptChart.Markdown                                         * }
{ * Markdown reader for chart scripts: finds the fenced code blocks a          * }
{ * document embeds (the ```mermaid / ```scriptchart / ```userflow / ... form  * }
{ * every language model emits today), keeps them together with the heading    * }
{ * path they sit under, and renders each block through TScriptChart.          * }
{ *                                                                           * }
{ * Design boundaries:                                                        * }
{ *   - the reader is pure text processing, no drawing, so it can run in any   * }
{ *     thread and be unit tested without a canvas;                            * }
{ *   - rendering is a thin bridge: it creates a TScriptChart from one block,   * }
{ *     applies the per-block options and calls Render, nothing else;          * }
{ *   - a broken block never breaks the document: parse failures are returned  * }
{ *     as an error string for that block, the reader keeps every other block. * }
{ *                                                                           * }
{ * Recognised fence languages: mermaid, scriptchart, flowchart, flow, graph,  * }
{ * userflow, block (plus the user-flow / block-diagram spellings).            * }
{ *                                                                           * }
{ * Per-block options travel in the info string, e.g.                          * }
{ *   ```scriptchart theme=dark direction=LR route=elbow order=data            * }
{ * Unknown keys or values are reported as reader warnings instead of being    * }
{ * silently dropped.                                                         * }
{ ****************************************************************************** }
unit Z.DrawEngine.ScriptChart.Markdown;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Classes, StrUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib,
  Z.DrawEngine, Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.ScriptChart;

const
  { CommonMark lets a fence (and a heading) carry up to three leading spaces. }
  ScriptMarkdownMaxIndent = 3;

type
  { Per-block overrides read from the fence info string. An empty field means
    "whatever the script header or the chart default says". }
  TScriptMarkdownChartOptions = record
    Theme: SystemString;
    Direction: SystemString;
    Route: SystemString;
    Ordering: SystemString;
    function Any: Boolean;
  end;

  { One fenced block that carries a chart script.

    Line numbers are 1-based file lines. BodyLine is the first body line that
    holds text, so an error reported by TScriptChart as "line N" maps back to
    BodyLine + N - 1 in the document (ScriptMarkdownBlockFileLine does that).
    EndLine is 0 when the fence was never closed; such a block still renders,
    its body simply runs to the end of the file. }
  TScriptMarkdownBlock = record
    Lang: SystemString;
    Info: SystemString;
    Script: SystemString;
    StartLine: Integer;
    BodyLine: Integer;
    EndLine: Integer;
    Closed: Boolean;
    Index: Integer;
    HeadingLevel: Integer;
    Heading: SystemString;
    HeadingPath: SystemString;
    Options: TScriptMarkdownChartOptions;
  end;

  TScriptMarkdownBlockArray = array of TScriptMarkdownBlock;

  { Splits a Markdown document into chart blocks. One reader instance holds one
    document; call LoadFile or assign Text and then Parse. }
  TScriptMarkdownReader = class(TCore_Object_Intermediate)
  private
    FText: SystemString;
    FFileName: SystemString;
    FLastError: SystemString;
    FBlocks: TScriptMarkdownBlockArray;
    FBlockCount: Integer;
    FWarnings: TCore_StringList;

    { Heading stack of the parse: level + text, deepest last. }
    FHeadingLevels: TScriptChartIntArray;
    FHeadingTexts: TScriptChartStringArray;

    function GetBlock(const Index: Integer): TScriptMarkdownBlock;
    procedure SetText(const Value: SystemString);
    function GetBlockCount: Integer;

    procedure ResetHeadings;
    procedure PushHeading(const ALevel: Integer; const AText: SystemString);
    function GetHeadingLevel: Integer;
    function GetHeadingLeaf: SystemString;
    function GetHeadingPath: SystemString;

    procedure AddWarning(const ALineNo: Integer; const AMsg: SystemString);
    procedure ValidateOptions(var ABlock: TScriptMarkdownBlock);
    procedure AddBlock(var ABlock: TScriptMarkdownBlock);
  public
    constructor Create; virtual;
    destructor Destroy; override;

    { Reads a file as raw bytes: the payload is kept byte exact (UTF-8 labels
      survive untouched) and only a leading BOM is removed. Returns False when
      the file cannot be read. }
    function LoadFile(const FileName: SystemString): Boolean;
    { Pure text entry point, same normalisation as LoadFile. }
    procedure LoadText(const AValue: SystemString);

    { Walks the document and collects the chart blocks. Safe to call twice. }
    procedure Parse;

    { 0-based index of the block whose fences contain ALineNo, -1 when the line
      is plain Markdown. Lets an editor map a cursor position to a diagram. }
    function BlockAtLine(const ALineNo: Integer): Integer;

    property Text: SystemString read FText write SetText;
    property FileName: SystemString read FFileName;
    property LastError: SystemString read FLastError;
    property BlockCount: Integer read GetBlockCount;
    property Blocks[const Index: Integer]: TScriptMarkdownBlock read GetBlock;
    { Non fatal issues: unclosed fences, unknown options, unknown theme names. }
    property Warnings: TCore_StringList read FWarnings;
  end;

{ ---------------------------------------------------------------------------- }
{ Language tags and text helpers (exposed because editors want them too)       }
{ ---------------------------------------------------------------------------- }

{ Comma separated list of accepted info-string languages, for docs and UI. }
function ScriptChartMarkdownLanguages: SystemString;
function IsScriptChartMarkdownLanguage(const ALang: SystemString): Boolean;

{ Expands CRLF/CR to LF and drops a leading UTF-8 BOM. Everything else is left
  byte exact so UTF-8 labels keep their meaning. }
function ScriptMarkdownNormalize(const AText: SystemString): SystemString;

{ Splits normalised text into lines. A trailing newline does not create an
  extra empty line, which keeps line numbers equal to what an editor shows. }
procedure ScriptMarkdownSplitLines(const AText: SystemString;
  ALines: TCore_StringList);

{ Caption a block contributes: the leaf heading, or the whole "A > B" path. }
function ScriptMarkdownBlockCaption(const ABlock: TScriptMarkdownBlock;
  const AUsePath: Boolean): SystemString;

{ Maps a body line of the block (1 = first body line) to a document line. }
function ScriptMarkdownBlockFileLine(const ABlock: TScriptMarkdownBlock;
  const ABodyLine: Integer): Integer;

{ ---------------------------------------------------------------------------- }
{ Rendering bridge                                                             }
{ ---------------------------------------------------------------------------- }

{ Builds a parsed chart from one block. Returns nil on a syntax error and puts
  the chart's message (with its own body line numbers) into AError. The caller
  owns the returned chart. ACaption becomes the chart caption when the script
  itself does not carry a "note" caption. }
function ScriptMarkdownCreateChart(const ABlock: TScriptMarkdownBlock;
  const ACaption: SystemString; out AError: SystemString): TScriptChart;

{ CreateChart plus Render into ARect (AMode units). Returns the chart that was
  drawn, nil when parsing or rendering failed. }
function ScriptMarkdownRenderBlock(const ABlock: TScriptMarkdownBlock;
  const AEngine: TDrawEngine; const ARect: TRectV2;
  const AMode: TChartCoordMode; const ACaption: SystemString;
  out AError: SystemString): TScriptChart;

{ Applies the option fields onto a chart. Values the reader already validated;
  unknown text falls back to the chart's current setting. }
procedure ScriptMarkdownApplyOptions(const AChart: TScriptChart;
  const AOptions: TScriptMarkdownChartOptions);

implementation

{ ============================================================================ }
{ Record helpers                                                               }
{ ============================================================================ }

function TScriptMarkdownChartOptions.Any: Boolean;
begin
  Result := (Theme <> '') or (Direction <> '') or (Route <> '') or (Ordering <> '');
end;

{ ============================================================================ }
{ Text helpers                                                                 }
{ ============================================================================ }

function ScriptMarkdownNormalize(const AText: SystemString): SystemString;
begin
  Result := AText;
  if (Length(Result) >= 3) and (Result[1] = #$EF) and (Result[2] = #$BB) and
    (Result[3] = #$BF) then
    Delete(Result, 1, 3);
  if Pos(#13, Result) > 0 then
  begin
    Result := StringReplace(Result, #13#10, #10, [rfReplaceAll]);
    Result := StringReplace(Result, #13, #10, [rfReplaceAll]);
  end;
end;

procedure ScriptMarkdownSplitLines(const AText: SystemString;
  ALines: TCore_StringList);
var
  i, StartPos: Integer;
begin
  ALines.Clear;
  if AText = '' then
    Exit;
  StartPos := 1;
  for i := 1 to Length(AText) do
    if AText[i] = #10 then
    begin
      ALines.Add(Copy(AText, StartPos, i - StartPos));
      StartPos := i + 1;
    end;
  { Text after the last newline is the final line; an empty tail means the
    document ended with a newline and adds no line. }
  if StartPos <= Length(AText) then
    ALines.Add(Copy(AText, StartPos, Length(AText) - StartPos + 1));
end;

{ Growing a string one character at a time is not a byte append under FPC: the
  result is built in DefaultSystemCodePage, so a UTF-8 line converted through
  CP936 comes back as question marks. The chart unit solves this in SCAddChar;
  this unit needs the same two helpers for its own text builders (info tokens,
  first words, line splitting, heading paths). }
procedure MDAddChar(var S: SystemString; const C: SystemChar); inline;
begin
  SetLength(S, Length(S) + 1);
  S[Length(S)] := C;
end;

procedure MDAppendText(var Dst: SystemString; const Src: SystemString);
var
  n0, i: Integer;
begin
  n0 := Length(Dst);
  if Length(Src) = 0 then
    Exit;
  SetLength(Dst, n0 + Length(Src));
  for i := 1 to Length(Src) do
    Dst[n0 + i] := Src[i];
end;

{ Number of leading space characters, capped by the caller. Tabs are not
  treated as indentation anywhere in this unit. }
function ScriptMarkdownLeadingSpaces(const ALine: SystemString): Integer;
begin
  Result := 0;
  while (Result < Length(ALine)) and (ALine[Result + 1] = ' ') do
    Inc(Result);
end;

{ Brace/bracket free split of a fence info string into tokens.

  Separators are spaces, tabs, commas and the braces some writers wrap options
  in. Quoted values keep their spaces so  title="Flow chart"  stays one token;
  the quotes themselves are preserved and removed later by the value reader. }
function ScriptMarkdownInfoTokens(const AInfo: SystemString): TCore_StringList;
var
  i, N: Integer;
  Ch, Quote: SystemChar;
  Cur: SystemString;
begin
  Result := TCore_StringList.Create;
  Cur := '';
  Quote := #0;
  N := Length(AInfo);
  for i := 1 to N do
  begin
    Ch := AInfo[i];
    if Quote <> #0 then
    begin
      { Inside quotes everything is literal until the closing quote. }
      if Ch = Quote then
        Quote := #0;
      MDAddChar(Cur, Ch);
    end
    else if (Ch = '"') or (Ch = '''') then
    begin
      Quote := Ch;
      MDAddChar(Cur, Ch);
    end
    else if (Ch = ' ') or (Ch = #9) or (Ch = ',') or (Ch = '{') or (Ch = '}') then
    begin
      if Cur <> '' then
      begin
        Result.Add(Cur);
        Cur := '';
      end;
    end
    else
      MDAddChar(Cur, Ch);
  end;
  if Cur <> '' then
    Result.Add(Cur);
end;

{ Removes one layer of matching quotes and trims the result. }
function ScriptMarkdownUnquote(const S: SystemString): SystemString;
begin
  Result := Trim(S);
  if Length(Result) >= 2 then
    if ((Result[1] = '"') and (Result[Length(Result)] = '"')) or
      ((Result[1] = '''') and (Result[Length(Result)] = '''')) then
      Result := Copy(Result, 2, Length(Result) - 2);
end;

{ ============================================================================ }
{ Fence and heading recognition                                                }
{ ============================================================================ }

function ScriptMarkdownTryFenceOpen(const ALine: SystemString;
  out AMarker: SystemChar; out ALength: Integer;
  out AInfo: SystemString): Boolean;
var
  Indent, i, N, Run: Integer;
  Ch: SystemChar;
begin
  Result := False;
  AMarker := #0;
  ALength := 0;
  AInfo := '';
  Indent := ScriptMarkdownLeadingSpaces(ALine);
  if Indent > ScriptMarkdownMaxIndent then
    Exit;
  N := Length(ALine);
  i := Indent + 1;
  if i > N then
    Exit;
  Ch := ALine[i];
  if (Ch <> '`') and (Ch <> '~') then
    Exit;
  Run := 0;
  while (i <= N) and (ALine[i] = Ch) do
  begin
    Inc(Run);
    Inc(i);
  end;
  if Run < 3 then
    Exit;
  AInfo := Trim(Copy(ALine, i, N - i + 1));
  { CommonMark: a backtick fence may not carry a backtick in its info string,
    otherwise it is an inline code span that happens to start a line. }
  if (Ch = '`') and (Pos('`', AInfo) > 0) then
    Exit;
  AMarker := Ch;
  ALength := Run;
  Result := True;
end;

function ScriptMarkdownIsFenceClose(const ALine: SystemString;
  const AMarker: SystemChar; const ALength: Integer): Boolean;
var
  Indent, i, N, Run: Integer;
begin
  Result := False;
  Indent := ScriptMarkdownLeadingSpaces(ALine);
  if Indent > ScriptMarkdownMaxIndent then
    Exit;
  N := Length(ALine);
  i := Indent + 1;
  if i > N then
    Exit;
  if ALine[i] <> AMarker then
    Exit;
  Run := 0;
  while (i <= N) and (ALine[i] = AMarker) do
  begin
    Inc(Run);
    Inc(i);
  end;
  if Run < ALength then
    Exit;
  { Nothing but spaces may follow the closing run. }
  Result := Trim(Copy(ALine, i, N - i + 1)) = '';
end;

{ ATX heading: up to three spaces, one to six '#', then a space or end of line.
  A trailing '#' run is decoration and is removed. }
function ScriptMarkdownTryAtxHeading(const ALine: SystemString;
  out ALevel: Integer; out AText: SystemString): Boolean;
var
  Indent, i, N: Integer;
begin
  Result := False;
  ALevel := 0;
  AText := '';
  Indent := ScriptMarkdownLeadingSpaces(ALine);
  if Indent > ScriptMarkdownMaxIndent then
    Exit;
  N := Length(ALine);
  i := Indent + 1;
  while (i <= N) and (ALine[i] = '#') do
  begin
    Inc(ALevel);
    Inc(i);
  end;
  if (ALevel = 0) or (ALevel > 6) then
  begin
    ALevel := 0;
    Exit;
  end;
  if (i <= N) and (ALine[i] <> ' ') then
  begin
    ALevel := 0;
    Exit;
  end;
  AText := Trim(Copy(ALine, i, N - i + 1));
  while (AText <> '') and (AText[Length(AText)] = '#') do
    Delete(AText, Length(AText), 1);
  AText := Trim(AText);
  Result := True;
end;

{ Setext underline: a run of '=' (level 1) or '-' (level 2), spaces allowed
  around it. Used for the "Title\n=====" style the older documents use. }
function ScriptMarkdownTrySetextUnderline(const ALine: SystemString;
  out ALevel: Integer): Boolean;
var
  Indent, i, N, Run: Integer;
  Ch: SystemChar;
begin
  Result := False;
  ALevel := 0;
  Indent := ScriptMarkdownLeadingSpaces(ALine);
  if Indent > ScriptMarkdownMaxIndent then
    Exit;
  N := Length(ALine);
  i := Indent + 1;
  if i > N then
    Exit;
  Ch := ALine[i];
  if (Ch <> '=') and (Ch <> '-') then
    Exit;
  Run := 0;
  while (i <= N) and (ALine[i] = Ch) do
  begin
    Inc(Run);
    Inc(i);
  end;
  if Run < 1 then
    Exit;
  if Trim(Copy(ALine, i, N - i + 1)) <> '' then
    Exit;
  if Ch = '=' then
    ALevel := 1
  else
    ALevel := 2;
  Result := True;
end;

{ YAML/TOML front matter occupies the top of the file. Returns the first line
  index that belongs to the document body (0 when there is no front matter or
  the opening marker is never closed, in which case the text is parsed as
  Markdown as usual). }
function ScriptMarkdownSkipFrontMatter(const ALines: TCore_StringList): Integer;
var
  Mark: SystemString;
  i: Integer;
begin
  Result := 0;
  if ALines.Count = 0 then
    Exit;
  Mark := Trim(ALines[0]);
  if (Mark <> '---') and (Mark <> '+++') then
    Exit;
  for i := 1 to ALines.Count - 1 do
    if Trim(ALines[i]) = Mark then
      Exit(i + 1);
  Result := 0;
end;

{ True when the line would open a block construct and therefore cannot be the
  text line of a setext heading. }
function ScriptMarkdownLineStartsBlock(const ALine: SystemString): Boolean;
var
  T: SystemString;
begin
  T := Trim(ALine);
  Result := (T = '') or (T[1] = '|') or (T[1] = '>') or (T[1] = '#');
end;

{ The first meaningful line of a mermaid fenced block names the diagram kind.
  When it names one of the kinds this renderer cannot draw, the block is skipped
  with a warning instead of being parsed as a flowchart: an answer that mixes a
  class diagram with a flowchart must still render the flowchart. Returns the
  owning kind in lower case, or '' when the block is a flowchart-family script.
  "block-beta" is deliberately absent: it is this unit's own block dialect. }
function ScriptMarkdownUnsupportedKind(const AScript: SystemString): SystemString;
const
  Kinds: array [0 .. 24] of SystemString =
    ('classdiagram', 'statediagram', 'statediagram-v2', 'sequencediagram',
     'erdiagram', 'gantt', 'pie', 'journey', 'mindmap', 'timeline', 'gitgraph',
     'quadrantchart', 'requirementdiagram', 'c4context', 'c4container',
     'c4component', 'c4dynamic', 'c4deployment', 'sankey-beta', 'xychart-beta',
     'architecture-beta', 'packet-beta', 'kanban', 'radar', 'zenuml');
var
  Lines: TStringList;
  i, k, P: Integer;
  Line, First: SystemString;
begin
  Result := '';
  Lines := TStringList.Create;
  try
    Lines.Text := AScript;
    for i := 0 to Lines.Count - 1 do
    begin
      Line := Trim(Lines[i]);
      if (Line = '') or (Copy(Line, 1, 2) = '%%') then
        Continue;
      First := '';
      P := 1;
      while (P <= Length(Line)) and (Line[P] > ' ') and (Line[P] <> ':') do
      begin
        MDAddChar(First, Line[P]);
        Inc(P);
      end;
      First := LowerCase(First);
      for k := 0 to High(Kinds) do
        if First = Kinds[k] then
          Exit(Kinds[k]);
      Exit;
    end;
  finally
    Lines.Free;
  end;
end;

{ ============================================================================ }
{ Language tags                                                                }
{ ============================================================================ }

{ True when the fence body holds at least one statement, so a fence that only
  carries a header line, blank lines or %% comments is recognised as an empty
  placeholder. Rendering such a fence would report "nothing to lay out" and
  fail the containing document, which is the wrong behaviour for an answer that
  leaves a stub block behind. }
function ScriptMarkdownHasChartContent(const AScript: SystemString): Boolean;
var
  Lines: TStringList;
  i, P: Integer;
  Line, First, Cur: SystemString;
  HeaderSeen: Boolean;
begin
  Result := False;
  Lines := TStringList.Create;
  try
    { Split on any line break: the reader already normalised CRLF, but this
      helper is also called with the raw fence body. }
    Cur := '';
    for i := 1 to Length(AScript) do
    begin
      if (AScript[i] = #13) or (AScript[i] = #10) then
      begin
        if (AScript[i] = #13) and (i < Length(AScript)) and (AScript[i + 1] = #10) then
          Continue;
        Lines.Add(Cur);
        Cur := '';
      end
      else
        MDAddChar(Cur, AScript[i]);
    end;
    Lines.Add(Cur);

    HeaderSeen := False;
    for i := 0 to Lines.Count - 1 do
    begin
      Line := Trim(Lines[i]);
      if (Line = '') or (Copy(Line, 1, 2) = '%%') then
        Continue;
      First := '';
      P := 1;
      while (P <= Length(Line)) and (Line[P] > ' ') and (Line[P] <> ':') do
      begin
        MDAddChar(First, Line[P]);
        Inc(P);
      end;
      First := LowerCase(First);
      if (not HeaderSeen) and ((First = 'flowchart') or (First = 'graph') or
        (First = 'flow') or (First = 'userflow') or (First = 'user-flow') or
        (First = 'block') or (First = 'scriptchart')) then
      begin
        HeaderSeen := True;
        Continue;
      end;
      Exit(True);
    end;
  finally
    Lines.Free;
  end;
end;

function ScriptChartMarkdownLanguages: SystemString;
begin
  Result := 'mermaid, scriptchart, flowchart, graph, userflow, block';
end;

function IsScriptChartMarkdownLanguage(const ALang: SystemString): Boolean;
var
  T: SystemString;
begin
  T := LowerCase(Trim(ALang));
  Result :=
    (T = 'mermaid') or
    (T = 'scriptchart') or (T = 'script-chart') or (T = 'script_chart') or
    (T = 'flowchart') or (T = 'flow') or (T = 'graph') or
    (T = 'userflow') or (T = 'user-flow') or (T = 'user_flow') or
    (T = 'block') or (T = 'blockdiagram') or (T = 'block-diagram') or
    (T = 'block_beta') or (T = 'block-beta');
end;

{ ============================================================================ }
{ Option validation                                                            }
{ ============================================================================ }

{ A theme is known when the preset factory keeps its name; unknown names fall
  back to the light preset and change the name, which is exactly the signal.
  Direction/route/ordering validity comes from the chart unit so the vocabulary
  lives in one place. }
function ScriptMarkdownThemeKnown(const S: SystemString): Boolean;
var
  T: TScriptChartTheme;
  Want: SystemString;
begin
  Result := False;
  Want := Trim(S);
  if Want = '' then
    Exit;
  T := TScriptChartTheme.Preset(Want);
  try
    Result := SameText(T.Name, Want);
  finally
    T.Free;
  end;
end;

{ ============================================================================ }
{ Reader                                                                       }
{ ============================================================================ }

constructor TScriptMarkdownReader.Create;
begin
  inherited Create;
  FWarnings := TCore_StringList.Create;
  FText := '';
  FFileName := '';
  FLastError := '';
end;

destructor TScriptMarkdownReader.Destroy;
begin
  FWarnings.Free;
  FHeadingLevels := nil;
  FHeadingTexts := nil;
  FBlocks := nil;
  inherited Destroy;
end;

function TScriptMarkdownReader.GetBlockCount: Integer;
begin
  Result := FBlockCount;
end;

function TScriptMarkdownReader.GetBlock(const Index: Integer): TScriptMarkdownBlock;
begin
  if (Index < 0) or (Index >= FBlockCount) then
    raise Exception.CreateFmt('ScriptMarkdownReader: block index %d out of range (count %d)',
      [Index, FBlockCount]);
  Result := FBlocks[Index];
end;

procedure TScriptMarkdownReader.SetText(const Value: SystemString);
begin
  FText := ScriptMarkdownNormalize(Value);
end;

function TScriptMarkdownReader.LoadFile(const FileName: SystemString): Boolean;
var
  S: SystemString;
begin
  Result := False;
  FFileName := FileName;
  FLastError := '';
  if not FileExists(FileName) then
  begin
    FLastError := 'markdown file not found: ' + FileName;
    Exit;
  end;
  { One loader for both units: a document and a diagram script must decode
    identically, otherwise a block copied out of the document into a .sc file
    would change meaning. }
  if not ScriptChartLoadTextFile(FileName, S) then
  begin
    FLastError := 'cannot read markdown file: ' + FileName;
    Exit;
  end;
  { Normalisation also strips the BOM, so both loader paths agree. }
  Text := S;
  Result := True;
end;

procedure TScriptMarkdownReader.LoadText(const AValue: SystemString);
begin
  FFileName := '';
  FLastError := '';
  Text := AValue;
end;

procedure TScriptMarkdownReader.ResetHeadings;
begin
  FHeadingLevels := nil;
  FHeadingTexts := nil;
end;

procedure TScriptMarkdownReader.PushHeading(const ALevel: Integer;
  const AText: SystemString);
var
  n: Integer;
begin
  { A heading closes every open heading of the same or deeper level. }
  n := Length(FHeadingLevels);
  while (n > 0) and (FHeadingLevels[n - 1] >= ALevel) do
    Dec(n);
  SetLength(FHeadingLevels, n + 1);
  SetLength(FHeadingTexts, n + 1);
  FHeadingLevels[n] := ALevel;
  FHeadingTexts[n] := AText;
end;

function TScriptMarkdownReader.GetHeadingLevel: Integer;
begin
  if Length(FHeadingLevels) = 0 then
    Result := 0
  else
    Result := FHeadingLevels[High(FHeadingLevels)];
end;

function TScriptMarkdownReader.GetHeadingLeaf: SystemString;
begin
  if Length(FHeadingTexts) = 0 then
    Result := ''
  else
    Result := FHeadingTexts[High(FHeadingTexts)];
end;

function TScriptMarkdownReader.GetHeadingPath: SystemString;
var
  i: Integer;
begin
  Result := '';
  for i := 0 to High(FHeadingTexts) do
  begin
    if i > 0 then
      MDAppendText(Result, ' > ');
    MDAppendText(Result, FHeadingTexts[i]);
  end;
end;

procedure TScriptMarkdownReader.AddWarning(const ALineNo: Integer;
  const AMsg: SystemString);
begin
  if ALineNo > 0 then
    FWarnings.Add(Format('line %d: %s', [ALineNo, AMsg]))
  else
    FWarnings.Add(AMsg);
end;

procedure TScriptMarkdownReader.ValidateOptions(var ABlock: TScriptMarkdownBlock);
var
  Tokens: TCore_StringList;
  i, Sep: Integer;
  Tok, Key, Val: SystemString;
begin
  ABlock.Options.Theme := '';
  ABlock.Options.Direction := '';
  ABlock.Options.Route := '';
  ABlock.Options.Ordering := '';
  Tokens := ScriptMarkdownInfoTokens(ABlock.Info);
  try
    { Token 0 is the language tag itself; options start at 1. }
    for i := 1 to Tokens.Count - 1 do
    begin
      Tok := Tokens[i];
      Sep := Pos('=', Tok);
      if Sep = 0 then
        Sep := Pos(':', Tok);
      if Sep = 0 then
      begin
        AddWarning(ABlock.StartLine,
          Format('chart option "%s" has no value and was ignored', [Tok]));
        Continue;
      end;
      Key := LowerCase(Trim(Copy(Tok, 1, Sep - 1)));
      Val := ScriptMarkdownUnquote(Copy(Tok, Sep + 1, MaxInt));
      if Val = '' then
      begin
        AddWarning(ABlock.StartLine,
          Format('chart option "%s" has an empty value and was ignored', [Key]));
        Continue;
      end;
      if (Key = 'theme') or (Key = 'skin') then
      begin
        if ScriptMarkdownThemeKnown(Val) then
          ABlock.Options.Theme := Val
        else
          AddWarning(ABlock.StartLine,
            Format('unknown theme "%s"; the default is used', [Val]));
      end
      else if (Key = 'direction') or (Key = 'dir') then
      begin
        if ScriptChartDirectionIsValid(Val) then
          ABlock.Options.Direction := Val
        else
          AddWarning(ABlock.StartLine,
            Format('unknown direction "%s"; the script header is used', [Val]));
      end
      else if (Key = 'route') or (Key = 'edge') or (Key = 'edges') then
      begin
        if ScriptChartRouteIsValid(Val) then
          ABlock.Options.Route := Val
        else
          AddWarning(ABlock.StartLine,
            Format('unknown route "%s"; the script header is used', [Val]));
      end
      else if (Key = 'order') or (Key = 'ordering') or (Key = 'sort') then
      begin
        if ScriptChartOrderingIsValid(Val) then
          ABlock.Options.Ordering := Val
        else
          AddWarning(ABlock.StartLine,
            Format('unknown ordering "%s"; auto is used', [Val]));
      end
      else
        AddWarning(ABlock.StartLine,
          Format('unknown chart option "%s" was ignored', [Key]));
    end;
  finally
    Tokens.Free;
  end;
end;

procedure TScriptMarkdownReader.AddBlock(var ABlock: TScriptMarkdownBlock);
begin
  ABlock.Index := FBlockCount;
  ABlock.HeadingLevel := GetHeadingLevel;
  ABlock.Heading := GetHeadingLeaf;
  ABlock.HeadingPath := GetHeadingPath;
  ValidateOptions(ABlock);
  SetLength(FBlocks, FBlockCount + 1);
  FBlocks[FBlockCount] := ABlock;
  Inc(FBlockCount);
end;

procedure TScriptMarkdownReader.Parse;
var
  Lines, Body, Tokens: TCore_StringList;
  i, j, Level, FirstBody: Integer;
  Line, Info, HText, Kind: SystemString;
  Marker: SystemChar;
  FenceLen: Integer;
  Blk: TScriptMarkdownBlock;
begin
  FBlocks := nil;
  FBlockCount := 0;
  FLastError := '';
  FWarnings.Clear;
  ResetHeadings;

  Lines := TCore_StringList.Create;
  Body := TCore_StringList.Create;
  try
    ScriptMarkdownSplitLines(FText, Lines);
    i := ScriptMarkdownSkipFrontMatter(Lines);
    while i < Lines.Count do
    begin
      Line := Lines[i];

      { 1. Fenced code block. Consumed whole, so headings or fences quoted
           inside a block never leak into the document structure. }
      if ScriptMarkdownTryFenceOpen(Line, Marker, FenceLen, Info) then
      begin
        Body.Clear;
        FirstBody := 0;
        Blk.StartLine := i + 1;
        Blk.EndLine := 0;
        Blk.Closed := False;
        j := i + 1;
        while j < Lines.Count do
        begin
          if ScriptMarkdownIsFenceClose(Lines[j], Marker, FenceLen) then
          begin
            Blk.Closed := True;
            Blk.EndLine := j + 1;
            Break;
          end;
          if (FirstBody = 0) and (Trim(Lines[j]) <> '') then
            FirstBody := j + 1;
          Body.Add(Lines[j]);
          Inc(j);
        end;
        if not Blk.Closed then
          AddWarning(Blk.StartLine,
            Format('unclosed "%s" fence runs to the end of the document',
              [Trim(Info)]));
        { Trailing blank lines inside the fence are not part of the script. }
        while (Body.Count > 0) and (Trim(Body[Body.Count - 1]) = '') do
          Body.Delete(Body.Count - 1);

        Blk.Lang := '';
        Blk.Info := Trim(Info);
        Blk.Script := Body.Text;
        Blk.BodyLine := FirstBody;
        { The language tag is the first token of the info string; parsing tokens
          instead of splitting at the first space keeps quoted options intact. }
        Tokens := ScriptMarkdownInfoTokens(Blk.Info);
        try
          if Tokens.Count > 0 then
            Blk.Lang := LowerCase(Tokens[0]);
        finally
          Tokens.Free;
        end;
        if IsScriptChartMarkdownLanguage(Blk.Lang) then
        begin
          Kind := ScriptMarkdownUnsupportedKind(Blk.Script);
          if Kind <> '' then
            AddWarning(Blk.StartLine,
              Format('"%s" diagram at line %d is not supported: the block was ' +
                'skipped, its neighbours still render', [Kind, Blk.StartLine]))
          else if not ScriptMarkdownHasChartContent(Blk.Script) then
            AddWarning(Blk.StartLine,
              Format('"%s" fence at line %d has no statements and was skipped',
                [Blk.Lang, Blk.StartLine]))
          else
            AddBlock(Blk);
        end;
        { Advance past the block: at the closing fence + 1, or past the end. }
        if Blk.Closed then
          i := Blk.EndLine
        else
          i := Lines.Count;
        Continue;
      end;

      { 2. ATX heading: "# Title". }
      if ScriptMarkdownTryAtxHeading(Line, Level, HText) then
      begin
        PushHeading(Level, HText);
        Inc(i);
        Continue;
      end;

      { 3. Setext heading: a text line underlined by "===" or "---". }
      if (i + 1 < Lines.Count) and (not ScriptMarkdownLineStartsBlock(Line)) and
        ScriptMarkdownTrySetextUnderline(Lines[i + 1], Level) then
      begin
        PushHeading(Level, Trim(Line));
        Inc(i, 2);
        Continue;
      end;

      Inc(i);
    end;
  finally
    Body.Free;
    Lines.Free;
  end;
end;

function TScriptMarkdownReader.BlockAtLine(const ALineNo: Integer): Integer;
var
  i: Integer;
  Last: Integer;
begin
  Result := -1;
  for i := 0 to FBlockCount - 1 do
  begin
    Last := FBlocks[i].EndLine;
    if Last = 0 then
      Last := MaxInt;
    if (ALineNo >= FBlocks[i].StartLine) and (ALineNo <= Last) then
      Exit(i);
  end;
end;

{ ============================================================================ }
{ Free helpers                                                                 }
{ ============================================================================ }

function ScriptMarkdownBlockCaption(const ABlock: TScriptMarkdownBlock;
  const AUsePath: Boolean): SystemString;
begin
  if AUsePath then
    Result := ABlock.HeadingPath
  else
    Result := ABlock.Heading;
end;

function ScriptMarkdownBlockFileLine(const ABlock: TScriptMarkdownBlock;
  const ABodyLine: Integer): Integer;
begin
  if ABodyLine <= 0 then
    Exit(ABlock.StartLine);
  if ABlock.BodyLine <= 0 then
    Exit(ABlock.StartLine + ABodyLine);
  Result := ABlock.BodyLine + ABodyLine - 1;
end;

procedure ScriptMarkdownApplyOptions(const AChart: TScriptChart;
  const AOptions: TScriptMarkdownChartOptions);
begin
  if AOptions.Theme <> '' then
    AChart.ApplyTheme(AOptions.Theme);
  if AOptions.Direction <> '' then
    AChart.Direction := ScriptChartDirectionFromName(AOptions.Direction, AChart.Direction);
  if AOptions.Route <> '' then
    AChart.Route := ScriptChartRouteFromName(AOptions.Route, AChart.Route);
  if AOptions.Ordering <> '' then
    AChart.Ordering := ScriptChartOrderingFromName(AOptions.Ordering, AChart.Ordering);
end;

function ScriptMarkdownCreateChart(const ABlock: TScriptMarkdownBlock;
  const ACaption: SystemString; out AError: SystemString): TScriptChart;
var
  Chart: TScriptChart;
begin
  Result := nil;
  AError := '';
  Chart := TScriptChart.Create;
  try
    ScriptMarkdownApplyOptions(Chart, ABlock.Options);
    Chart.Script := ABlock.Script;
    if not Chart.Parse then
    begin
      { The chart's line numbers are block body lines; the caller can translate
        them with ScriptMarkdownBlockFileLine. }
      AError := Chart.LastError;
      if AError = '' then
        AError := 'parse failed';
      FreeAndNil(Chart);
      Exit;
    end;
    { A heading above the block names the diagram; a caption written by the
      script itself ("note ...") stays authoritative. }
    if (ACaption <> '') and (Chart.ChartNote = '') then
      Chart.ChartNote := ACaption;
    Result := Chart;
  except
    Chart.Free;
    raise;
  end;
end;

function ScriptMarkdownRenderBlock(const ABlock: TScriptMarkdownBlock;
  const AEngine: TDrawEngine; const ARect: TRectV2;
  const AMode: TChartCoordMode; const ACaption: SystemString;
  out AError: SystemString): TScriptChart;
begin
  Result := ScriptMarkdownCreateChart(ABlock, ACaption, AError);
  if Result = nil then
    Exit;
  if not Result.Render(AEngine, ARect, AMode) then
  begin
    if AError = '' then
    begin
      AError := Result.LastError;
      if AError = '' then
        AError := 'nothing to draw';
    end;
    FreeAndNil(Result);
  end;
end;

end.
