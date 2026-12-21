unit Z.DrawEngine.Chart.Window;
{ Window and board layer: a chart is a window, several windows are a board.

  A board owns one theme and one band spec, and lays its area out as a stack
  of horizontal bands. Each band has a role; the built-in roles are title,
  text, memo and chart, and a host may register more (a KPI strip, a legend
  band, a table) without touching this unit. The chart role splits its band
  into a cols x rows grid and fills those cells with chart windows, so
  "title on top, two charts in the middle, memo below" is one string.

  A window draws its own chrome (panel, border, caption) and renders the
  inner TChart into what is left, which means a 2D and a 3D chart are the
  same kind of window and the board never needs to know which is which. }

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{$DEFINE Z_DRAWENGINE_CHART_WINDOW}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib,
  Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.Space, Z.DrawEngine.Chart.Scene;

const
  { Ready-made band specs. The grammar is documented in ChartBoardParseBands:
    ';' separates bands, each band is role[:colsxrows][:weight]. }
  ChartBoardLayoutTitleQuad = 'title:10%;chart:2x2:72%;memo:18%';
  ChartBoardLayoutTitleTwoRows = 'title:10%;chart:2x1:72%;memo:18%';
  ChartBoardLayoutTextQuad = 'text:14%;chart:2x2:68%;memo:18%';
  ChartBoardLayoutThreeColumns = 'title:10%;chart:1x3:90%';
  ChartBoardLayoutChartOnly = 'chart:1x1:100%';

  { Role names. Registered renderers are looked up by these lowercase
    strings, so a custom role never collides with the built-ins. }
  ChartBoardRoleTitle = 'title';
  ChartBoardRoleText = 'text';
  ChartBoardRoleMemo = 'memo';
  ChartBoardRoleChart = 'chart';
  { A row of tiles, each one big number under a small label. It reads the
    board's Kpi string, so the numbers stay with the page and not with a chart. }
  ChartBoardRoleKpi = 'kpi';

type
  TChartBoardRects = array of TRectV2;

  { One horizontal band: its role, the grid a chart band is split into, and
    its share of the board height. }
  TChartBoardBand = record
    Role: SystemString;
    Cols: Integer;
    Rows: Integer;
    Weight: Double;
  end;

  TChartBoardBands = array of TChartBoardBand;

  TChartBoard = class;
  { Forward, because the paint hook below mentions the window it receives. }
  TChartBoardCell = class;

  { One registered band renderer. A custom role only has to override Render;
    the cursor it advances is the number of chart windows already consumed,
    which keeps role registration order-independent of the chart grid. }
  TChartBoardRoleRenderer = class(TCore_Object_Intermediate)
  public
    procedure Render(const ABoard: TChartBoard; const ACanvas: TChartCanvas;
      const AEngine: TDrawEngine; const ARect: TRectV2;
      const ABands: TChartBoardBands; const AIndex: Integer;
      var ACellCursor: Integer); virtual; abstract;
  end;

  TChartBoardRoles = class
  private
    class var FNames: TCore_StringList;
    class function GetList: TCore_StringList;
  public
    { Registering the same name twice replaces the earlier renderer. The
      registry takes ownership of the instance, so the caller must not free it;
      Unregister returns it to the caller when they want it back. }
    class function Register(const AName: SystemString;
      const ARenderer: TChartBoardRoleRenderer): Boolean;
    class function Unregister(const AName: SystemString): TChartBoardRoleRenderer;
    class function Find(const AName: SystemString): TChartBoardRoleRenderer;
    class function Names: TCore_StringList;
    class procedure Shutdown;
  end;

  { A window can host more than a chart: a node diagram, a custom canvas painter
    or any object with its own Render. The hook runs after the panel, frame and
    caption are drawn, inside the plot area, and tells the board it took over. }
  TChartBoardCellPaintEvent = procedure(const ACell: TChartBoardCell;
    const ACanvas: TChartCanvas; const AEngine: TDrawEngine;
    const ARect: TRectV2; const ATheme: TChartTheme;
    var AHandled: Boolean) of object;

  { A single window. It owns one chart, keeps the caption the board shows in
    the window header, and knows whether it renders in screen or scene mode. }
  { Window chrome variants. The default card is the flat panel with a one pixel
    frame the demos have always drawn; plain drops the frame, inset darkens the
    panel and mutes the frame, accent keeps the card and adds a colour bar on
    the left edge. }
  TChartBoardFrameStyle = (cbfCard, cbfPlain, cbfInset, cbfAccent);
  { Header variants. Stacked is caption over sub-caption (the original layout),
    inline puts the sub-caption on the same line at the right edge, banner
    paints a filled strip behind the caption so a dense page can group windows
    by tone. }
  TChartBoardHeadStyle = (cbhStacked, cbhInline, cbhBanner);

  TChartBoardCell = class(TCore_Object_Intermediate)
  private
    FChart: TChart;
    FCaption: SystemString;
    FMode: TChartCoordMode;
    FShowCaption: Boolean;
    FContent: TObject;
    FOnPaint: TChartBoardCellPaintEvent;
    FFrameStyle: TChartBoardFrameStyle;
    FHeadStyle: TChartBoardHeadStyle;
    FAccent: TDEColor;
    FAccentSet: Boolean;
    { The type scale the theme arrived with, kept so a narrow window can shrink
      its own copy without losing the original for the next, wider paint. }
    FBaseFontSize: Double;
    FBaseTitleFontSize: Double;
    FBaseSubtitleFontSize: Double;
    FBaseAxisTitleFontSize: Double;
    FBaseTickFontSize: Double;
    FBaseLegendFontSize: Double;
    { A window may carry its own skin even when the board carries another; the
      name is stored rather than the object so a board-wide theme switch can
      re-price the windows that did not opt out. }
    FSkinName: SystemString;
    procedure CaptureTypeScale(const ATheme: TChartTheme);
    procedure SetAccent(const Value: TDEColor);
  public
    constructor Create;
    destructor Destroy; override;

    property Chart: TChart read FChart;
    property Caption: SystemString read FCaption write FCaption;
    property Mode: TChartCoordMode read FMode write FMode;
    property ShowCaption: Boolean read FShowCaption write FShowCaption;
    property FrameStyle: TChartBoardFrameStyle read FFrameStyle write FFrameStyle;
    property HeadStyle: TChartBoardHeadStyle read FHeadStyle write FHeadStyle;
    { Colour of the accent bar. Unset means the theme's first palette colour,
      resolved at paint time so a theme switch still re-tints the page. }
    property Accent: TDEColor read FAccent write SetAccent;
    { Optional payload, owned by the window. A host that wants to draw its own
      content puts it here so the window frees it with itself. }
    property Content: TObject read FContent write FContent;
    property OnPaint: TChartBoardCellPaintEvent read FOnPaint write FOnPaint;

    procedure ApplyThemeObject(const ATheme: TChartTheme);
    { Gives this window its own preset. An empty name returns the window to the
      board theme on the next push. }
    procedure ApplySkin(const AName: SystemString);
    property SkinName: SystemString read FSkinName;
    { Draws chrome + inner chart. Returns the rect the chart actually used. }
    function Render(const ACanvas: TChartCanvas; const AEngine: TDrawEngine;
      const ARect: TRectV2; const ATheme: TChartTheme): Boolean;
  end;

  TChartBoard = class(TCore_Object_Intermediate)
  private
    FTheme: TChartTheme;
    FTitle: SystemString;
    FSubTitle: SystemString;
    FMemo: SystemString;
    FText: SystemString;
    FKpi: SystemString;
    FBandSpec: SystemString;
    FBands: TChartBoardBands;
    FCells: array of TChartBoardCell;
    FPadding: Double;
    FGap: Double;
    FLastDiagnostics: SystemString;
    FLastBandRects: TChartBoardRects;
    procedure SetBandSpec(const Value: SystemString);
    procedure SetTitle(const Value: SystemString);
    function GetCellCount: Integer;
    function GetCell(const Index: Integer): TChartBoardCell;
    procedure PushTheme;
    procedure DrawBackground(const ACanvas: TChartCanvas; const ARect: TRectV2);
  public
    constructor Create;
    destructor Destroy; override;

    property Theme: TChartTheme read FTheme;
    property Title: SystemString read FTitle write SetTitle;
    property SubTitle: SystemString read FSubTitle write FSubTitle;
    { Body copy for a 'text' band. When a board has both a title band and a
      text band, the text band prints this instead of repeating the subtitle. }
    property Text: SystemString read FText write FText;
    { Tile row for a 'kpi' band. One tile per '|' separated item, each written
      as LABEL=VALUE or LABEL=VALUE@DELTA, e.g.
      'Revenue=2317|Units=612@+1.8%|Margin=39%'. The delta only decides the
      colour: a leading - is drawn as a drop, + as a rise, anything else muted. }
    property Kpi: SystemString read FKpi write FKpi;
    { Operator note shown by the memo band, e.g. the data source and caveats. }
    property Memo: SystemString read FMemo write FMemo;
    { Band spec; assigning it re-parses the bands immediately. Invalid specs
      raise, because a wrong layout is a programming error, not a data issue. }
    property BandSpec: SystemString read FBandSpec write SetBandSpec;
    property Bands: TChartBoardBands read FBands;
    { Space between the board edge and its bands, and between cells. }
    property Padding: Double read FPadding write FPadding;
    property Gap: Double read FGap write FGap;

    property CellCount: Integer read GetCellCount;
    property Cells[const Index: Integer]: TChartBoardCell read GetCell;

    function AddCell(const ACaption: SystemString): TChartBoardCell;
    procedure ClearCells;

    procedure ApplyTheme(const AName: SystemString); overload;
    procedure ApplyThemeObject(const ATheme: TChartTheme);

    { Fills the board from a table: AColumns[0] is the x column, the rest are
      value columns, and one window is created per value column. Types are
      chosen by ChartBoardPickSeriesType, which is also exported so a host or
      a script front end can explain the decision it would take. }
    function FillFromData(const AData: TChartDataTable;
      const AColumns: TChartStringArray; const AAutoType: Boolean = True;
      const AParams: SystemString = ''; const AMaxCells: Integer = 4): Integer;

    { Lays out the bands and renders every window. The engine is not flushed;
      the caller owns the frame, which is what the demos already do. }
    function Render(const AEngine: TDrawEngine; const ARect: TRectV2;
      const AMode: TChartCoordMode = ccmScreen): Boolean;

    property LastDiagnostics: SystemString read FLastDiagnostics;
    { Band rectangles of the last Render, for tests and hit testing. }
    property LastBandRects: TChartBoardRects read FLastBandRects;
  end;

{ Parses 'title:10%;chart:2x2:72%;memo:18%'. Returns False for an empty spec
  or a malformed band, in which case the caller keeps its previous bands. }
function ChartBoardParseBands(const Spec: SystemString; out Bands: TChartBoardBands): Boolean;

{ Splits ARect into horizontal bands. Weights are normalised, so they may be
  percentages, plain numbers or a mix of both. }
procedure ChartBoardSplitBands(const ARect: TRectV2; const Bands: TChartBoardBands;
  out Rects: TChartBoardRects);

{ Splits one band into its cols x rows grid. Cells are returned row major. }
procedure ChartBoardSplitGrid(const ARect: TRectV2; const Cols, Rows: Integer;
  const Gap: Double; out Rects: TChartBoardRects);

{ Chooses the series type for a window from the data shape. The rules are
  explicit so a demo can print them:
    z column present          -> 'bars3d' (text x) / 'surface3d' (numeric x)
    >= 3 value columns, auto  -> 'bar3d'  (text x) / 'area3d'    (numeric x)
    otherwise                 -> 'bar'    (text x) / 'line'      (numeric x)
  AAutoDepth = False disables every 3D branch, which keeps a board predictable
  when a host wants flat charts only. }
function ChartBoardPickSeriesType(const AData: TChartDataTable; const AXColumn: SystemString;
  const AValueCount: Integer; const AZColumn: SystemString;
  const AAutoDepth: Boolean): SystemString;

{ Returns the name of a numeric depth column the chart should fold in, or ''.
  It is the first column called z, depth or level that is not part of
  AColumns, which makes 'give me the data and pick the chart' deterministic. }
function ChartBoardDetectZ(const AData: TChartDataTable;
  const AColumns: TChartStringArray): SystemString;

{ Splits a string on a multi-character delimiter, dropping empty pieces. The
  board grammar needs ';', ':' and space, which ChartSplitBars (pipe only)
  cannot express. }
function ChartBoardSplit(const S, Delim: SystemString): TChartStringArray;

{ Copies every column and row, so two windows never share one table. }
procedure ChartBoardCopyData(const Source, Dest: TChartDataTable);

{ Greedy word wrap. Long tokens fall back to character breaks, which is what
  CJK text needs because it has no spaces. }
function ChartBoardWrapText(const ACanvas: TChartCanvas; const AText: SystemString;
  const AMaxWidth, AFontSize: Double): TChartStringArray;

implementation

uses
  Z.DrawEngine.Chart.Line, Z.DrawEngine.Chart.Bar, Z.DrawEngine.Chart.Depth3D,
  Z.DrawEngine.Chart.Solid3D, Z.DrawEngine.Chart.Surface3D, Z.DrawEngine.Chart.Disc3D;

function ChartBoardSplit(const S, Delim: SystemString): TChartStringArray;
var
  Rest, Part: SystemString;
  P: Integer;
begin
  SetLength(Result, 0);
  if (S = '') or (Delim = '') then
    Exit;
  Rest := S;
  while True do
  begin
    P := Pos(Delim, Rest);
    if P = 0 then
    begin
      if Rest <> '' then
      begin
        SetLength(Result, Length(Result) + 1);
        Result[High(Result)] := Rest;
      end;
      Break;
    end;
    Part := Copy(Rest, 1, P - 1);
    if Part <> '' then
    begin
      SetLength(Result, Length(Result) + 1);
      Result[High(Result)] := Part;
    end;
    Rest := Copy(Rest, P + Length(Delim), MaxInt);
  end;
end;

{ ---------------------------------------------------------------------------- }
{ Band spec                                                                    }
{ ---------------------------------------------------------------------------- }

function TrimToken(const S: SystemString): SystemString;
begin
  Result := S;
  while (Length(Result) > 0) and (Result[1] = ' ') do
    Delete(Result, 1, 1);
  while (Length(Result) > 0) and (Result[Length(Result)] = ' ') do
    Delete(Result, Length(Result), 1);
end;

function ParseGridToken(const S: SystemString; out Cols, Rows: Integer): Boolean;
var
  P: Integer;
  A, B: SystemString;
begin
  Cols := 0;
  Rows := 0;
  P := Pos('x', LowerCase(S));
  if P <= 0 then
    Exit(False);
  A := TrimToken(Copy(S, 1, P - 1));
  B := TrimToken(Copy(S, P + 1, MaxInt));
  if (A = '') or (B = '') then
    Exit(False);
  Cols := StrToIntDef(A, 0);
  Rows := StrToIntDef(B, 0);
  Result := (Cols > 0) and (Rows > 0);
end;

function ParseWeightToken(const S: SystemString; out Weight: Double): Boolean;
var
  T: SystemString;
begin
  T := TrimToken(S);
  if (Length(T) > 0) and (T[Length(T)] = '%') then
    Delete(T, Length(T), 1);
  Weight := StrToFloatDef(T, -1);
  Result := Weight > 0;
end;

function ChartBoardParseBands(const Spec: SystemString; out Bands: TChartBoardBands): Boolean;
var
  Segs: TChartStringArray;
  Parts: TChartStringArray;
  I, J, N, Cols, Rows: Integer;
  Weight: Double;
begin
  SetLength(Bands, 0);
  Result := False;
  if TrimToken(Spec) = '' then
    Exit;
  Segs := ChartBoardSplit(Spec, ';');
  N := 0;
  for I := 0 to High(Segs) do
    if TrimToken(Segs[I]) <> '' then
      Inc(N);
  if N = 0 then
    Exit;
  SetLength(Bands, N);
  N := 0;
  for I := 0 to High(Segs) do
  begin
    if TrimToken(Segs[I]) = '' then
      Continue;
    Parts := ChartBoardSplit(Segs[I], ':');
    if Length(Parts) < 1 then
      Exit;
    Bands[N].Role := LowerCase(TrimToken(Parts[0]));
    Bands[N].Cols := 1;
    Bands[N].Rows := 1;
    Bands[N].Weight := 1;
    if Bands[N].Role = '' then
      Exit;
    { Second token: either colsxrows or the weight. }
    if Length(Parts) >= 2 then
    begin
      if ParseGridToken(Parts[1], Cols, Rows) then
      begin
        Bands[N].Cols := Cols;
        Bands[N].Rows := Rows;
        if Length(Parts) >= 3 then
        begin
          if not ParseWeightToken(Parts[2], Weight) then
            Exit;
          Bands[N].Weight := Weight;
        end;
      end
      else
      begin
        if not ParseWeightToken(Parts[1], Weight) then
          Exit;
        Bands[N].Weight := Weight;
      end;
    end;
    Inc(N);
  end;
  SetLength(Bands, N);
  Result := N > 0;
  { A chart band must have a non-empty grid; the parser rejects zero values
    already, so nothing else to check here. }
  for J := 0 to High(Bands) do
    if (Bands[J].Role = ChartBoardRoleChart) and ((Bands[J].Cols < 1) or (Bands[J].Rows < 1)) then
      Exit(False);
end;

procedure ChartBoardSplitBands(const ARect: TRectV2; const Bands: TChartBoardBands;
  out Rects: TChartBoardRects);
var
  I: Integer;
  Total, Acc, BandTop, BandHeight: Double;
begin
  SetLength(Rects, Length(Bands));
  Total := 0;
  for I := 0 to High(Bands) do
    Total := Total + Math.Max(Bands[I].Weight, 0);
  if Total <= 0 then
  begin
    SetLength(Rects, 0);
    Exit;
  end;
  Acc := ARect[0, 1];
  for I := 0 to High(Bands) do
  begin
    BandHeight := ChartRectHeight(ARect) * Math.Max(Bands[I].Weight, 0) / Total;
    BandTop := Acc;
    Rects[I] := ChartRect(ARect[0, 0], BandTop, ARect[1, 0], BandTop + BandHeight);
    Acc := BandTop + BandHeight;
  end;
  { Snap the last band to the bottom edge so rounding never leaves a seam. }
  if Length(Rects) > 0 then
    Rects[High(Rects)][1, 1] := ARect[1, 1];
end;

procedure ChartBoardSplitGrid(const ARect: TRectV2; const Cols, Rows: Integer;
  const Gap: Double; out Rects: TChartBoardRects);
var
  C, R, N: Integer;
  CellW, CellH, Left, Top: Double;
begin
  SetLength(Rects, 0);
  if (Cols < 1) or (Rows < 1) or ChartRectIsEmpty(ARect) then
    Exit;
  CellW := (ChartRectWidth(ARect) - Gap * (Cols - 1)) / Cols;
  CellH := (ChartRectHeight(ARect) - Gap * (Rows - 1)) / Rows;
  if (CellW <= 0) or (CellH <= 0) then
    Exit;
  SetLength(Rects, Cols * Rows);
  N := 0;
  for R := 0 to Rows - 1 do
  begin
    Top := ARect[0, 1] + R * (CellH + Gap);
    for C := 0 to Cols - 1 do
    begin
      Left := ARect[0, 0] + C * (CellW + Gap);
      Rects[N] := ChartRect(Left, Top, Left + CellW, Top + CellH);
      Inc(N);
    end;
  end;
end;

{ ---------------------------------------------------------------------------- }
{ Text helpers                                                                 }
{ ---------------------------------------------------------------------------- }

function ChartBoardWrapText(const ACanvas: TChartCanvas; const AText: SystemString;
  const AMaxWidth, AFontSize: Double): TChartStringArray;
var
  Paragraphs, Words: TChartStringArray;
  I, J, K: Integer;
  Line, Word, Chunk: SystemString;
  WordW, LineW, ChunkW: Double;

  function WidthOf(const S: SystemString): Double;
  begin
    if S = '' then
      Result := 0
    else
      Result := ACanvas.TextSize(S, AFontSize)[0];
  end;

  procedure PushLine;
  begin
    SetLength(Result, Length(Result) + 1);
    Result[High(Result)] := Line;
    Line := '';
    LineW := 0;
  end;

var
  AvailWidth: Double;
begin
  SetLength(Result, 0);
  if TrimToken(AText) = '' then
  begin
    SetLength(Result, 1);
    Result[0] := '';
    Exit;
  end;
  AvailWidth := Math.Max(AMaxWidth, 1);
  Paragraphs := ChartBoardSplit(AText, SystemString(#10));
  for I := 0 to High(Paragraphs) do
  begin
    { '#13' may survive a CRLF split, so strip it per paragraph. }
    while (Length(Paragraphs[I]) > 0) and (Paragraphs[I][Length(Paragraphs[I])] = #13) do
      Delete(Paragraphs[I], Length(Paragraphs[I]), 1);
    if Paragraphs[I] = '' then
    begin
      SetLength(Result, Length(Result) + 1);
      Result[High(Result)] := '';
      Continue;
    end;
    Words := ChartBoardSplit(Paragraphs[I], ' ');
    Line := '';
    LineW := 0;
    for J := 0 to High(Words) do
    begin
      Word := Words[J];
      if Word = '' then
        Continue;
      WordW := WidthOf(Word);
      if (LineW > 0) and (LineW + WidthOf(' ') + WordW > AvailWidth) then
        PushLine;
      if WordW > AvailWidth then
      begin
        { Over-long token: break by characters so CJK and URLs still wrap. }
        Chunk := '';
        ChunkW := 0;
        for K := 1 to Length(Word) do
        begin
          ChunkW := WidthOf(Chunk + Word[K]);
          if (Chunk <> '') and (ChunkW > AvailWidth) then
          begin
            if LineW > 0 then
              PushLine;
            Line := Chunk;
            LineW := WidthOf(Chunk);
            PushLine;
            Chunk := '';
            ChunkW := 0;
          end;
          Chunk := Chunk + Word[K];
        end;
        if Chunk <> '' then
        begin
          Line := Chunk;
          LineW := WidthOf(Chunk);
        end;
      end
      else
      begin
        if LineW > 0 then
        begin
          Line := Line + ' ' + Word;
          LineW := LineW + WidthOf(' ') + WordW;
        end
        else
        begin
          Line := Word;
          LineW := WordW;
        end;
      end;
    end;
    PushLine;
  end;
end;

procedure DrawWrappedText(const ACanvas: TChartCanvas; const ARect: TRectV2;
  const AText: SystemString; const AFontSize: Double; const AColor: TDEColor;
  const AAlign: TChartTextAlign; const ALineGap: Double);
var
  Lines: TChartStringArray;
  I: Integer;
  Y, LineH, X: Double;
begin
  if (AText = '') or ChartRectIsEmpty(ARect) then
    Exit;
  Lines := ChartBoardWrapText(ACanvas, AText, ChartRectWidth(ARect), AFontSize);
  if Length(Lines) = 0 then
    Exit;
  LineH := ACanvas.TextSize('Ag', AFontSize)[1] + ALineGap;
  Y := ARect[0, 1];
  for I := 0 to High(Lines) do
  begin
    if Y + LineH > ARect[1, 1] + 0.5 then
      Break;
    case AAlign of
      ctaCenter: X := (ARect[0, 0] + ARect[1, 0]) * 0.5;
      ctaRight: X := ARect[1, 0];
    else
      X := ARect[0, 0];
    end;
    if Lines[I] <> '' then
      ACanvas.Text(ChartVec(X, Y), Lines[I], AFontSize, AColor, AAlign, ctbTop);
    Y := Y + LineH;
  end;
end;

{ ---------------------------------------------------------------------------- }
{ Role registry                                                                }
{ ---------------------------------------------------------------------------- }

class function TChartBoardRoles.GetList: TCore_StringList;
begin
  if FNames = nil then
    FNames := TCore_StringList.Create;
  Result := FNames;
end;

class function TChartBoardRoles.Register(const AName: SystemString;
  const ARenderer: TChartBoardRoleRenderer): Boolean;
var
  L: TCore_StringList;
  I: Integer;
begin
  Result := False;
  if (AName = '') or (ARenderer = nil) then
    Exit;
  L := GetList;
  I := L.IndexOf(AName);
  if I >= 0 then
  begin
    { Replacing keeps the registry bounded; the old renderer is freed here
      because the registry owns what it holds. }
    if L.Objects[I] <> ARenderer then
    begin
      L.Objects[I].Free;
      L.Objects[I] := ARenderer;
    end;
  end
  else
  begin
    I := L.AddObject(AName, ARenderer);
  end;
  Result := I >= 0;
end;

class function TChartBoardRoles.Unregister(const AName: SystemString): TChartBoardRoleRenderer;
var
  L: TCore_StringList;
  I: Integer;
begin
  Result := nil;
  if FNames = nil then
    Exit;
  L := FNames;
  I := L.IndexOf(LowerCase(AName));
  if I < 0 then
    Exit;
  Result := TChartBoardRoleRenderer(L.Objects[I]);
  { Clearing the object slot first keeps Shutdown from freeing an instance the
    caller has just taken back. }
  L.Objects[I] := nil;
  L.Delete(I);
end;

class function TChartBoardRoles.Find(const AName: SystemString): TChartBoardRoleRenderer;
var
  L: TCore_StringList;
  I: Integer;
begin
  Result := nil;
  if FNames = nil then
    Exit;
  L := FNames;
  I := L.IndexOf(LowerCase(AName));
  if I >= 0 then
    Result := TChartBoardRoleRenderer(L.Objects[I]);
end;

class function TChartBoardRoles.Names: TCore_StringList;
begin
  Result := GetList;
end;

class procedure TChartBoardRoles.Shutdown;
var
  I: Integer;
begin
  if FNames = nil then
    Exit;
  for I := 0 to FNames.Count - 1 do
    FNames.Objects[I].Free;
  FreeAndNil(FNames);
end;

{ ---------------------------------------------------------------------------- }
{ Built-in role renderers                                                      }
{ ---------------------------------------------------------------------------- }

type
  TChartBoardTitleRole = class(TChartBoardRoleRenderer)
  public
    procedure Render(const ABoard: TChartBoard; const ACanvas: TChartCanvas;
      const AEngine: TDrawEngine; const ARect: TRectV2;
      const ABands: TChartBoardBands; const AIndex: Integer;
      var ACellCursor: Integer); override;
  end;

  TChartBoardTextRole = class(TChartBoardRoleRenderer)
  public
    procedure Render(const ABoard: TChartBoard; const ACanvas: TChartCanvas;
      const AEngine: TDrawEngine; const ARect: TRectV2;
      const ABands: TChartBoardBands; const AIndex: Integer;
      var ACellCursor: Integer); override;
  end;

  TChartBoardMemoRole = class(TChartBoardRoleRenderer)
  public
    procedure Render(const ABoard: TChartBoard; const ACanvas: TChartCanvas;
      const AEngine: TDrawEngine; const ARect: TRectV2;
      const ABands: TChartBoardBands; const AIndex: Integer;
      var ACellCursor: Integer); override;
  end;

  TChartBoardChartRole = class(TChartBoardRoleRenderer)
  public
    procedure Render(const ABoard: TChartBoard; const ACanvas: TChartCanvas;
      const AEngine: TDrawEngine; const ARect: TRectV2;
      const ABands: TChartBoardBands; const AIndex: Integer;
      var ACellCursor: Integer); override;
  end;

  TChartBoardKpiRole = class(TChartBoardRoleRenderer)
  public
    procedure Render(const ABoard: TChartBoard; const ACanvas: TChartCanvas;
      const AEngine: TDrawEngine; const ARect: TRectV2;
      const ABands: TChartBoardBands; const AIndex: Integer;
      var ACellCursor: Integer); override;
  end;

procedure TChartBoardTitleRole.Render(const ABoard: TChartBoard; const ACanvas: TChartCanvas;
  const AEngine: TDrawEngine; const ARect: TRectV2;
  const ABands: TChartBoardBands; const AIndex: Integer; var ACellCursor: Integer);
var
  R: TRectV2;
  TitleSize, SubSize: Double;
begin
  R := ChartRectDeflate(ARect, ABoard.Padding * 0.5);
  TitleSize := ABoard.Theme.TitleFontSize;
  SubSize := ABoard.Theme.SubtitleFontSize;
  if ABoard.Title <> '' then
    ACanvas.Text(ChartVec(R[0, 0], R[0, 1]), ABoard.Title, TitleSize,
      ABoard.Theme.TitleColor, ctaLeft, ctbTop);
  if ABoard.SubTitle <> '' then
    ACanvas.Text(ChartVec(R[0, 0], R[0, 1] + ACanvas.TextSize('Ag', TitleSize)[1] + 2),
      ABoard.SubTitle, SubSize, ABoard.Theme.SubtitleColor, ctaLeft, ctbTop);
end;

procedure TChartBoardTextRole.Render(const ABoard: TChartBoard; const ACanvas: TChartCanvas;
  const AEngine: TDrawEngine; const ARect: TRectV2;
  const ABands: TChartBoardBands; const AIndex: Integer; var ACellCursor: Integer);
var
  S: SystemString;
  I: Integer;
  HasTitleBand: Boolean;
begin
  S := ABoard.Text;
  if S = '' then
  begin
    { A board whose title band already prints the subtitle must not print it
      again, so the text band falls back to it only when no title band exists. }
    HasTitleBand := False;
    for I := 0 to High(ABands) do
      if ABands[I].Role = ChartBoardRoleTitle then
      begin
        HasTitleBand := True;
        Break;
      end;
    if HasTitleBand then
      Exit;
    S := ABoard.SubTitle;
  end;
  if S = '' then
    Exit;
  DrawWrappedText(ACanvas, ChartRectDeflate(ARect, ABoard.Padding * 0.5),
    S, ABoard.Theme.TickFontSize, ABoard.Theme.SubtitleColor, ctaLeft, 2);
end;

procedure TChartBoardMemoRole.Render(const ABoard: TChartBoard; const ACanvas: TChartCanvas;
  const AEngine: TDrawEngine; const ARect: TRectV2;
  const ABands: TChartBoardBands; const AIndex: Integer; var ACellCursor: Integer);
var
  R: TRectV2;
begin
  R := ChartRectDeflate(ARect, ABoard.Padding * 0.5);
  DrawWrappedText(ACanvas, R, ABoard.Memo, ABoard.Theme.TickFontSize,
    ABoard.Theme.TickLabelColor, ctaLeft, 1.5);
end;

procedure TChartBoardChartRole.Render(const ABoard: TChartBoard; const ACanvas: TChartCanvas;
  const AEngine: TDrawEngine; const ARect: TRectV2;
  const ABands: TChartBoardBands; const AIndex: Integer; var ACellCursor: Integer);
var
  Cells: TChartBoardRects;
  I: Integer;
begin
  ChartBoardSplitGrid(ARect, ABands[AIndex].Cols, ABands[AIndex].Rows, ABoard.Gap, Cells);
  for I := 0 to High(Cells) do
  begin
    if ACellCursor < ABoard.CellCount then
    begin
      ABoard.Cells[ACellCursor].Render(ACanvas, AEngine, Cells[I], ABoard.Theme);
      Inc(ACellCursor);
    end
    else
    begin
      { An empty cell still gets its panel, so a four-slot layout keeps its
        shape while the data only fills two of them. }
      ACanvas.FillRectangle(Cells[I], ABoard.Theme.PlotBackground);
      ACanvas.Rectangle(Cells[I], ABoard.Theme.FrameColor, ABoard.Theme.FrameWidth);
    end;
  end;
end;

{ A tile row of headline numbers. The band gives the tile count through its
  cols token (kpi:4), and falls back to one tile per item when the spec leaves
  it at the default. Nothing here touches the chart cell cursor: tiles are not
  windows, so a chart band below still gets the first cell. }
{ Evaluates an aggregate item for the kpi band: 'sum(revenue)', 'avg(price)',
  'max(score)', 'min(score)', 'first(col)', 'last(col)' and 'count(col)'.
  Returns False when the text is not an aggregate call, so a literal value
  passes through untouched. The column is looked up by name in the page table,
  which is where the script front end put the data. }
function ChartBoardKpiAggregate(const AData: TChartDataTable; const ASpec: SystemString;
  out AText: SystemString): Boolean;
var
  Agg, ColName: SystemString;
  OpenPos, ClosePos, I, Rows: Integer;
  V, Acc: Double;
  Got: Boolean;
  Col: TChartColumn;
begin
  Result := False;
  AText := '';
  if AData = nil then
    Exit;
  OpenPos := Pos('(', ASpec);
  ClosePos := Length(ASpec);
  if (OpenPos < 2) or (ASpec[ClosePos] <> ')') then
    Exit;
  Agg := LowerCase(Trim(Copy(ASpec, 1, OpenPos - 1)));
  ColName := Trim(Copy(ASpec, OpenPos + 1, ClosePos - OpenPos - 1));
  if (ColName = '') or (Agg = '') then
    Exit;
  Col := AData.FindColumn(ColName);
  if Col = nil then
  begin
    { A missing column is a page error the tile should show, not hide. }
    AText := '?';
    Result := True;
    Exit;
  end;
  Rows := Col.RowCount;
  if Agg = 'count' then
  begin
    AText := IntToStr(Rows);
    Result := True;
    Exit;
  end;
  if (Agg = 'first') or (Agg = 'last') then
  begin
    if Rows > 0 then
    begin
      if Agg = 'first' then
        I := 0
      else
        I := Rows - 1;
      AText := ChartFormatNumber(AData.GetNumber(ColName, I, 0), 2);
    end
    else
      AText := '0';
    Result := True;
    Exit;
  end;
  Acc := 0;
  Got := False;
  for I := 0 to Rows - 1 do
  begin
    V := AData.GetNumber(ColName, I, 0);
    if Col.HasValue(I) then
    begin
      if not Got then
      begin
        Acc := V;
        Got := True;
      end
      else if Agg = 'max' then
      begin
        if V > Acc then
          Acc := V;
      end
      else if Agg = 'min' then
      begin
        if V < Acc then
          Acc := V;
      end
      else
        Acc := Acc + V;
    end;
  end;
  if (Agg = 'avg') and (Rows > 0) then
    Acc := Acc / Rows;
  AText := ChartFormatNumber(Acc, 2);
  Result := True;
end;

procedure TChartBoardKpiRole.Render(const ABoard: TChartBoard; const ACanvas: TChartCanvas;
  const AEngine: TDrawEngine; const ARect: TRectV2;
  const ABands: TChartBoardBands; const AIndex: Integer; var ACellCursor: Integer);
var
  Items: TChartStringArray;
  Rects: TChartBoardRects;
  I, Count, Cols, Rows, EqPos, AtPos: Integer;
  Item, Caption, ValueText, DeltaText: SystemString;
  R, Inner: TRectV2;
  CaptionSize, ValueSize, DeltaSize: Double;
  CaptionW, ValueW, DeltaW: TVec2;
  ValueTop, DeltaTop: Double;
  DeltaColor: TDEColor;
  PageData: TChartDataTable;
  AggText: SystemString;
  K: Integer;
begin
  { Aggregate items are resolved against the page table. The script front end
    copies the table into every window it builds, so the first window with rows
    carries the same numbers the kpi band is summarising. }
  PageData := nil;
  for K := 0 to ABoard.CellCount - 1 do
    if ABoard.Cells[K].Chart.Data.RowCount > 0 then
    begin
      PageData := ABoard.Cells[K].Chart.Data;
      Break;
    end;
  Items := ChartBoardSplit(ABoard.Kpi, '|');
  Count := Length(Items);
  if Count = 0 then
    Exit;
  Cols := ABands[AIndex].Cols;
  Rows := ABands[AIndex].Rows;
  if (Cols < 1) or (Cols > Count) then
    Cols := Count;
  if Rows < 1 then
    Rows := 1;
  ChartBoardSplitGrid(ARect, Cols, Rows, ABoard.Gap, Rects);
  CaptionSize := ABoard.Theme.TickFontSize;
  ValueSize := ABoard.Theme.TitleFontSize * 1.25;
  DeltaSize := ABoard.Theme.TickFontSize + 1;
  for I := 0 to High(Rects) do
  begin
    R := ChartRectDeflate(Rects[I], 1);
    ACanvas.FillRectangle(R, ABoard.Theme.PlotBackground);
    ACanvas.Rectangle(R, ABoard.Theme.FrameColor, ABoard.Theme.FrameWidth);
    if I >= Count then
      Continue;
    { LABEL=VALUE@DELTA. A missing '=' leaves the whole item as the label, which
      is the readable failure for a typo instead of a blank tile. }
    Item := Trim(Items[I]);
    EqPos := Pos('=', Item);
    if EqPos < 1 then
    begin
      Caption := Item;
      ValueText := '';
    end
    else
    begin
      Caption := Trim(Copy(Item, 1, EqPos - 1));
      ValueText := Trim(Copy(Item, EqPos + 1, MaxInt));
    end;
    DeltaText := '';
    AtPos := Pos('@', ValueText);
    if AtPos > 0 then
    begin
      DeltaText := Trim(Copy(ValueText, AtPos + 1, MaxInt));
      ValueText := Trim(Copy(ValueText, 1, AtPos - 1));
    end;
    { 'sum(revenue)' and friends become numbers here; a plain value stays as
      typed. The delta keeps its literal text, so a page can write
      'Revenue=sum(revenue)@+2'. }
    if ChartBoardKpiAggregate(PageData, ValueText, AggText) then
      ValueText := AggText;
    Inner := ChartRectDeflate(R, ABoard.Padding * 0.5);
    if Caption <> '' then
      ACanvas.Text(ChartVec(Inner[0, 0], Inner[0, 1]), Caption, CaptionSize,
        ABoard.Theme.SubtitleColor, ctaLeft, ctbTop);
    CaptionW := ACanvas.TextSize('Ag', CaptionSize);
    ValueW := ACanvas.TextSize(ValueText, ValueSize);
    { The value sits under the caption when the band is tall enough and is
      centred otherwise, so a thin kpi strip still shows its number. }
    if Inner[0, 1] + CaptionW[1] + 2 + ValueW[1] <= Inner[1, 1] then
      ValueTop := Inner[0, 1] + CaptionW[1] + 2
    else
      ValueTop := Inner[0, 1] + (ChartRectHeight(Inner) - ValueW[1]) * 0.5;
    if ValueText <> '' then
      ACanvas.Text(ChartVec(Inner[0, 0], ValueTop), ValueText, ValueSize,
        ABoard.Theme.TitleColor, ctaLeft, ctbTop);
    if DeltaText <> '' then
    begin
      DeltaW := ACanvas.TextSize(DeltaText, DeltaSize);
      if DeltaText[1] = '-' then
        DeltaColor := ChartColorHex('#E0736FFF')
      else if DeltaText[1] = '+' then
        DeltaColor := ChartColorHex('#5BC78EFF')
      else
        DeltaColor := ABoard.Theme.SubtitleColor;
      DeltaTop := ValueTop + (ValueW[1] - DeltaW[1]) * 0.5;
      ACanvas.Text(ChartVec(Inner[1, 0] - DeltaW[0], DeltaTop), DeltaText,
        DeltaSize, DeltaColor, ctaLeft, ctbTop);
    end;
  end;
  ACellCursor := ACellCursor;
end;

{ ---------------------------------------------------------------------------- }
{ Window (cell)                                                                }
{ ---------------------------------------------------------------------------- }
constructor TChartBoardCell.Create;
begin
  inherited Create;
  FChart := TChart.Create;
  FChart.ShowTitle := False;
  FChart.ShowSubTitle := False;
  FCaption := '';
  FMode := ccmScreen;
  FShowCaption := True;
  FContent := nil;
  FOnPaint := nil;
  FFrameStyle := cbfCard;
  FHeadStyle := cbhStacked;
  FAccent := DEColor(0, 0, 0, 0);
  FAccentSet := False;
  FSkinName := '';
  FBaseFontSize := 9;
  FBaseTitleFontSize := 16;
  FBaseSubtitleFontSize := 9;
  FBaseAxisTitleFontSize := 9.5;
  FBaseTickFontSize := 9;
  FBaseLegendFontSize := 8.5;
end;

destructor TChartBoardCell.Destroy;
begin
  FChart.Free;
  FContent.Free;
  inherited Destroy;
end;

procedure TChartBoardCell.CaptureTypeScale(const ATheme: TChartTheme);
begin
  if ATheme = nil then
    Exit;
  FBaseFontSize := ATheme.FontSize;
  FBaseTitleFontSize := ATheme.TitleFontSize;
  FBaseSubtitleFontSize := ATheme.SubtitleFontSize;
  FBaseAxisTitleFontSize := ATheme.AxisTitleFontSize;
  FBaseTickFontSize := ATheme.TickFontSize;
  FBaseLegendFontSize := ATheme.LegendFontSize;
end;

procedure TChartBoardCell.ApplyThemeObject(const ATheme: TChartTheme);
begin
  if ATheme <> nil then
  begin
    FChart.ApplyThemeObject(ATheme);
    CaptureTypeScale(ATheme);
  end;
end;

procedure TChartBoardCell.ApplySkin(const AName: SystemString);
var
  T: TChartTheme;
begin
  FSkinName := AName;
  if Trim(AName) = '' then
    Exit;
  T := TChartTheme.Preset(AName);
  if T = nil then
  begin
    FSkinName := '';
    Exit;
  end;
  try
    FChart.ApplyThemeObject(T);
    CaptureTypeScale(T);
  finally
    T.Free;
  end;
end;

procedure TChartBoardCell.SetAccent(const Value: TDEColor);
begin
  FAccent := Value;
  FAccentSet := True;
end;

function TChartBoardCell.Render(const ACanvas: TChartCanvas; const AEngine: TDrawEngine;
  const ARect: TRectV2; const ATheme: TChartTheme): Boolean;
var
  Inner, PlotArea, HeadStrip: TRectV2;
  CaptionH, SubH, Bar, LineH, Scale: Double;
  Handled: Boolean;
  AccentColor: TDEColor;
  SubSize: TVec2;
begin
  Result := False;
  if ChartRectIsEmpty(ARect) then
    Exit;
  if FAccentSet then
    AccentColor := FAccent
  else
  begin
    if ATheme.PaletteCount > 0 then
      AccentColor := ATheme.Colors[0]
    else
      AccentColor := ATheme.FrameColor;
  end;
  Inner := ChartRectDeflate(ARect, 8);
  case FFrameStyle of
    cbfPlain:
      ACanvas.FillRectangle(ARect, ATheme.PlotBackground);
    cbfInset:
      begin
        { A darker panel with a muted frame: reads as a well cut into the page
          instead of a card laid on it. }
        ACanvas.FillRectangle(ARect, ChartColorDarken(ATheme.PlotBackground, 0.07));
        ACanvas.Rectangle(ARect, ChartColorAlpha(ATheme.FrameColor, 0.55), 1.0);
        Inner := ChartRectDeflate(ARect, 9);
      end;
    cbfAccent:
      begin
        ACanvas.FillRectangle(ARect, ATheme.PlotBackground);
        ACanvas.Rectangle(ARect, ATheme.FrameColor, ATheme.FrameWidth);
        Bar := 3;
        ACanvas.FillRectangle(ChartRect(ARect[0, 0], ARect[0, 1],
          ARect[0, 0] + Bar, ARect[1, 1]), AccentColor);
        Inner := ChartRectDeflate(ARect, 8);
        Inner[0, 0] := Inner[0, 0] + Bar + 2;
      end;
  else
    begin
      ACanvas.FillRectangle(ARect, ATheme.PlotBackground);
      ACanvas.Rectangle(ARect, ATheme.FrameColor, ATheme.FrameWidth);
    end;
  end;
  CaptionH := 0;
  LineH := ACanvas.TextSize('Ag', ATheme.SubtitleFontSize)[1] + 3;
  if FShowCaption and (FCaption <> '') then
  begin
    if FHeadStyle = cbhBanner then
    begin
      { A filled header strip turns the caption row into a band of its own,
        which is how a dense page groups windows without moving the charts. }
      HeadStrip := ChartRect(ARect[0, 0], ARect[0, 1], ARect[1, 0],
        ARect[0, 1] + LineH + 7);
      ACanvas.FillRectangle(HeadStrip, ChartColorAlpha(AccentColor, 0.22));
      ACanvas.Line(ChartVec(HeadStrip[0, 0], HeadStrip[1, 1]),
        ChartVec(HeadStrip[1, 0], HeadStrip[1, 1]), AccentColor, 1.0);
      ACanvas.Text(ChartVec(Inner[0, 0], Inner[0, 1]), FCaption,
        ATheme.SubtitleFontSize, ATheme.TitleColor, ctaLeft, ctbTop);
      CaptionH := LineH + 5;
    end
    else
    begin
      ACanvas.Text(ChartVec(Inner[0, 0], Inner[0, 1]), FCaption,
        ATheme.SubtitleFontSize, ATheme.SubtitleColor, ctaLeft, ctbTop);
      CaptionH := LineH;
    end;
  end;
  { A chart may carry one line of its own detail (the SPC limits, the cluster
    sizes, the median). It sits under the caption in the tick size, so a window
    whose chart says nothing keeps exactly the height it always had. In the
    inline head it moves to the right edge of the caption row and costs no
    height at all. }
  if FChart.SubTitle <> '' then
  begin
    if FHeadStyle = cbhInline then
    begin
      SubSize := ACanvas.TextSize(FChart.SubTitle, ATheme.TickFontSize);
      if SubSize[0] <= ChartRectWidth(Inner) * 0.55 then
        ACanvas.Text(ChartVec(Inner[1, 0], Inner[0, 1] + 1), FChart.SubTitle,
          ATheme.TickFontSize, ATheme.SubtitleColor, ctaRight, ctbTop)
      else
      begin
        SubH := ACanvas.TextSize('Ag', ATheme.TickFontSize)[1] + 2;
        ACanvas.Text(ChartVec(Inner[0, 0], Inner[0, 1] + CaptionH),
          FChart.SubTitle, ATheme.TickFontSize, ATheme.SubtitleColor, ctaLeft, ctbTop);
        CaptionH := CaptionH + SubH;
      end;
    end
    else
    begin
      SubH := ACanvas.TextSize('Ag', ATheme.TickFontSize)[1] + 2;
      ACanvas.Text(ChartVec(Inner[0, 0], Inner[0, 1] + CaptionH), FChart.SubTitle,
        ATheme.TickFontSize, ATheme.SubtitleColor, ctaLeft, ctbTop);
      CaptionH := CaptionH + SubH;
    end;
  end;
  PlotArea := ChartRect(Inner[0, 0], Inner[0, 1] + CaptionH, Inner[1, 0], Inner[1, 1]);
  if ChartRectIsEmpty(PlotArea) then
    Exit;
  { A narrow window keeps the theme but not the same type scale. At a third of a
    slide the tick font that reads well on a full-width card sits on its
    neighbour, and the axis gutter it needs is a bigger share of a smaller box.
    The scale bottoms out at 0.72 so a five-across strip stays legible instead of
    losing its numbers altogether. }
  if FBaseTickFontSize > 0 then
  begin
    Scale := EnsureRange(ChartRectWidth(ARect) / 320.0, 0.72, 1.0);
    FChart.Theme.FontSize := FBaseFontSize * Scale;
    FChart.Theme.TitleFontSize := FBaseTitleFontSize * Scale;
    FChart.Theme.SubtitleFontSize := FBaseSubtitleFontSize * Scale;
    FChart.Theme.AxisTitleFontSize := FBaseAxisTitleFontSize * Scale;
    FChart.Theme.TickFontSize := FBaseTickFontSize * Scale;
    FChart.Theme.LegendFontSize := FBaseLegendFontSize * Scale;
  end;
  { A hosted payload draws itself and reports whether it did, so the window
    still owns the frame and the chart stays a plain chart. }
  if Assigned(FOnPaint) then
  begin
    Handled := False;
    FOnPaint(Self, ACanvas, AEngine, PlotArea, ATheme, Handled);
    if Handled then
      Exit(True);
  end;
  FChart.Padding := 4;
  Result := FChart.Render(AEngine, PlotArea, FMode);
end;

{ ---------------------------------------------------------------------------- }
{ Board                                                                        }
{ ---------------------------------------------------------------------------- }

constructor TChartBoard.Create;
begin
  inherited Create;
  FTheme := TChartTheme.Preset('learn');
  if FTheme = nil then
    FTheme := TChartTheme.Dark;
  FTitle := '';
  FSubTitle := '';
  FMemo := '';
  FKpi := '';
  FPadding := 14;
  FGap := 8;
  FBandSpec := ChartBoardLayoutTitleQuad;
  SetBandSpec(FBandSpec);
end;

destructor TChartBoard.Destroy;
begin
  ClearCells;
  FTheme.Free;
  inherited Destroy;
end;

procedure TChartBoard.SetTitle(const Value: SystemString);
begin
  FTitle := Value;
end;

procedure TChartBoard.SetBandSpec(const Value: SystemString);
var
  Parsed: TChartBoardBands;
begin
  if not ChartBoardParseBands(Value, Parsed) then
    raise Exception.Create('Invalid chart board band spec: ' + Value);
  FBandSpec := Value;
  FBands := Parsed;
end;

function TChartBoard.GetCellCount: Integer;
begin
  Result := Length(FCells);
end;

function TChartBoard.GetCell(const Index: Integer): TChartBoardCell;
begin
  Result := FCells[Index];
end;

procedure TChartBoard.PushTheme;
var
  I: Integer;
begin
  for I := 0 to High(FCells) do
    { A window that was given its own skin keeps it: the board theme is the
      default, not an override of an explicit choice. }
    if Trim(FCells[I].SkinName) = '' then
      FCells[I].ApplyThemeObject(FTheme);
end;

function TChartBoard.AddCell(const ACaption: SystemString): TChartBoardCell;
var
  N, I: Integer;
begin
  N := Length(FCells);
  SetLength(FCells, N + 1);
  FCells[N] := TChartBoardCell.Create;
  FCells[N].Caption := ACaption;
  { A new window inherits the board theme, and every other window keeps its
    own copy, so a later theme change only has to walk the list again. }
  FCells[N].ApplyThemeObject(FTheme);
  Result := FCells[N];
  for I := 0 to N - 1 do
    FCells[I].Mode := ccmScreen;
end;

procedure TChartBoard.ClearCells;
var
  I: Integer;
begin
  for I := 0 to High(FCells) do
    FCells[I].Free;
  SetLength(FCells, 0);
end;

procedure TChartBoard.ApplyTheme(const AName: SystemString);
var
  NewTheme: TChartTheme;
begin
  NewTheme := TChartTheme.Preset(AName);
  if NewTheme = nil then
    Exit;
  FTheme.Free;
  FTheme := NewTheme;
  PushTheme;
end;

procedure TChartBoard.ApplyThemeObject(const ATheme: TChartTheme);
begin
  if ATheme = nil then
    Exit;
  FTheme.Assign(ATheme);
  PushTheme;
end;

procedure TChartBoard.DrawBackground(const ACanvas: TChartCanvas; const ARect: TRectV2);
begin
  ACanvas.FillRectangle(ARect, FTheme.ChartBackground);
end;

function TChartBoard.Render(const AEngine: TDrawEngine; const ARect: TRectV2;
  const AMode: TChartCoordMode): Boolean;
var
  ACanvas: TChartCanvas;
  Body: TRectV2;
  Rects: TChartBoardRects;
  I, Cursor, Items: Integer;
  Renderer: TChartBoardRoleRenderer;
  Lines: TCore_StringList;
begin
  Result := False;
  FLastDiagnostics := '';
  SetLength(FLastBandRects, 0);
  if (AEngine = nil) or ChartRectIsEmpty(ARect) then
  begin
    FLastDiagnostics := 'board: empty rect or nil engine';
    Exit;
  end;
  ACanvas := TChartCanvas.Create(AEngine, AMode);
  try
    DrawBackground(ACanvas, ARect);
    Body := ChartRectDeflate(ARect, FPadding);
    ChartBoardSplitBands(Body, FBands, Rects);
    FLastBandRects := Rects;

    Lines := TCore_StringList.Create;
    try
      Cursor := 0;
      Items := 0;
      for I := 0 to High(FBands) do
      begin
        Renderer := TChartBoardRoles.Find(FBands[I].Role);
        if Renderer = nil then
        begin
          Lines.Add(Format('band %d: unknown role "%s" (registered: %s)',
            [I, FBands[I].Role, TChartBoardRoles.Names.Text]));
          Continue;
        end;
        Renderer.Render(Self, ACanvas, AEngine, Rects[I], FBands, I, Cursor);
        Inc(Items);
      end;
      Lines.Add(Format('bands=%d rendered=%d cells=%d used=%d',
        [Length(FBands), Items, Length(FCells), Cursor]));
      FLastDiagnostics := Lines.Text;
      Result := Items = Length(FBands);
    finally
      Lines.Free;
    end;
  finally
    ACanvas.Free;
  end;
end;

{ ---------------------------------------------------------------------------- }
{ Data driven filling                                                          }
{ ---------------------------------------------------------------------------- }

function ChartBoardDetectZ(const AData: TChartDataTable;
  const AColumns: TChartStringArray): SystemString;
var
  I, J: Integer;
  Col: TChartColumn;
  Lower: SystemString;
  Used: Boolean;
begin
  Result := '';
  if AData = nil then
    Exit;
  for I := 0 to AData.ColumnCount - 1 do
  begin
    Col := AData.Columns[I];
    Lower := LowerCase(Col.Name);
    if (Lower <> 'z') and (Lower <> 'depth') and (Lower <> 'level') then
      Continue;
    if Col.Kind <> cckNumber then
      Continue;
    Used := False;
    for J := 0 to High(AColumns) do
      if SameText(AColumns[J], Col.Name) then
        Used := True;
    if not Used then
      Exit(Col.Name);
  end;
end;

function ChartBoardPickSeriesType(const AData: TChartDataTable; const AXColumn: SystemString;
  const AValueCount: Integer; const AZColumn: SystemString;
  const AAutoDepth: Boolean): SystemString;
var
  XText: Boolean;
  Col: TChartColumn;
begin
  XText := True;
  if (AData <> nil) and (AXColumn <> '') then
  begin
    Col := AData.FindColumn(AXColumn);
    if Col <> nil then
      XText := Col.Kind = cckText;
  end;
  if AAutoDepth and (AZColumn <> '') then
  begin
    if XText then
      Exit('bars3d')
    else
      Exit('surface3d');
  end;
  if AAutoDepth and (AValueCount >= 3) then
  begin
    if XText then
      Exit('bar3d')
    else
      Exit('area3d');
  end;
  if XText then
    Result := 'bar'
  else
    Result := 'line';
end;

procedure ChartBoardCopyData(const Source, Dest: TChartDataTable);
var
  I, J: Integer;
  Col: TChartColumn;
  Target: TChartColumn;
begin
  if (Source = nil) or (Dest = nil) then
    Exit;
  Dest.Clear;
  for I := 0 to Source.ColumnCount - 1 do
  begin
    Col := Source.Columns[I];
    Target := Dest.AddColumn(Col.Name, Col.Kind);
    for J := 0 to Source.RowCount - 1 do
    begin
      { A cell without a value must stay without one: a recipe that hands over a
        sparse column (the SPC flags are exactly that) relies on the gap, and
        writing the storage's zero would turn every unflagged row into a plotted
        point at zero. }
      if not Col.HasValue(J) then
        Continue;
      if Target.Kind = cckText then
        Dest.SetText(Col.Name, J, Col.Texts[J])
      else
        Dest.SetNumber(Col.Name, J, Col.Numbers[J]);
    end;
  end;
  Dest.RowCount := Source.RowCount;
end;

function TChartBoard.FillFromData(const AData: TChartDataTable;
  const AColumns: TChartStringArray; const AAutoType: Boolean;
  const AParams: SystemString; const AMaxCells: Integer): Integer;
var
  I, N, Limit: Integer;
  XColumn, ZColumn, SeriesType: SystemString;
  Cell: TChartBoardCell;
begin
  Result := 0;
  ClearCells;
  if (AData = nil) or (Length(AColumns) < 2) then
    Exit;
  XColumn := AColumns[0];
  ZColumn := ChartBoardDetectZ(AData, AColumns);
  Limit := Math.Min(AMaxCells, Length(AColumns) - 1);
  if Limit < 1 then
    Exit;
  for I := 1 to Limit do
  begin
    Cell := AddCell(Format('%s / %s', [AColumns[I], XColumn]));
    ChartBoardCopyData(AData, Cell.Chart.Data);
    if AAutoType then
    begin
      SeriesType := ChartBoardPickSeriesType(AData, XColumn, Length(AColumns) - 1,
        ZColumn, True);
      Cell.Chart.AddSeries(SeriesType, XColumn, AColumns[I], AParams);
    end
    else
    begin
      SeriesType := '';
      Cell.Chart.AddSeriesAuto(XColumn, AColumns[I], AParams);
    end;
    Cell.Chart.Title := '';
    Inc(Result);
  end;
end;

{ ---------------------------------------------------------------------------- }
{ Registration                                                                 }
{ ---------------------------------------------------------------------------- }

procedure RegisterChartBoardRole(const AName: SystemString;
  const ARenderer: TChartBoardRoleRenderer);
begin
  TChartBoardRoles.Register(AName, ARenderer);
end;

initialization
  TChartBoardRoles.Register(ChartBoardRoleTitle, TChartBoardTitleRole.Create);
  TChartBoardRoles.Register(ChartBoardRoleText, TChartBoardTextRole.Create);
  TChartBoardRoles.Register(ChartBoardRoleMemo, TChartBoardMemoRole.Create);
  TChartBoardRoles.Register(ChartBoardRoleChart, TChartBoardChartRole.Create);
  TChartBoardRoles.Register(ChartBoardRoleKpi, TChartBoardKpiRole.Create);

finalization
  TChartBoardRoles.Shutdown;

end.
