unit ChartDemo.Base;

{ Shared visual language and page base class for the ported Chart_Demo suite.

  Ported from S:\Chart_Demo\Common\ChartDemo.Common.pas (Delphi 13 / FMX).
  The contract is unchanged:

    * a demo page derives from TDemoPage and overrides Render;
    * every chart it owns is created through TDemoPage.CreateChart so the page
      can re-theme the whole page in one call;
    * the chrome (page background, header band, cards, footer) is painted by
      this unit, so all seventeen demos keep one layout while each page only
      contributes its charts and its captions.

  What changed against the Delphi unit, and why:

    * System.JSON is Delphi only.  The port uses Z.Json, which is the library's
      own cross compiler JSON tree; the file layout stays one object per chart
      with the columns of its TChartDataTable.
    * A column row that carries no value used to be written as JSON null.
      Z.Json has no null element, so the port writes the placeholder value and
      lists the row numbers in a parallel "missing" array; the reader skips
      those rows, which leaves HasValue false exactly as the original did.
    * Delphi string helpers (Replace / Split) do not exist in FPC; SplitLines
      below is the one place that is repeated.
    * DEColor takes four arguments in this library (alpha is not optional), so
      every literal that used three now passes 1.0.

  The unit owns no window and no timer: ChartDemo.Host does that. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.DrawEngine,
  Z.Json,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Data, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Reference, Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.All;

const
  { Layout constants in pixels. They are used by every page and by the host
    footer, so changing a value here moves the whole suite at once. }
  DemoHeaderHeight = 112;
  DemoFooterHeight = 26;
  DemoPageMargin = 14;
  DemoCardCaptionHeight = 46;

type
  { One palette of the registry. Colours are stored as '#RRGGBB' text because
    the table below is also the source of the README theme list; parsing happens
    once per switch, not per frame. }
  TDemoThemeDef = record
    Name: SystemString;
    Preset: SystemString;
    Bg: SystemString;
    Head: SystemString;
    Panel: SystemString;
    Raised: SystemString;
    Border: SystemString;
    Ink: SystemString;
    Muted: SystemString;
  end;

var
  { Active theme name, lower case, as listed in DemoThemes. }
  DemoThemeName: SystemString;

  { Header text of the page that is currently painting. TDemoPage.PublishChrome
    copies it here because DemoIntro is a free function and must not depend on
    a page instance. }
  DemoPageId: SystemString = '';
  DemoPageTitle: SystemString = '';
  DemoPageSubTitle: SystemString = '';
  DemoPageDescription: SystemString = '';

  { Active chrome colours. RefreshTheme() rewrites them from DemoThemes, and
    every paint helper reads them, so a theme switch needs no page change. }
  DemoBg: TDEColor;
  DemoHeader: TDEColor;
  DemoPanel: TDEColor;
  DemoPanelRaised: TDEColor;
  DemoBorder: TDEColor;
  DemoInk: TDEColor;
  DemoMuted: TDEColor;

  { Semantic accent slots. A page uses these instead of literal hex strings so
    the accents follow the active theme. }
  DemoAccent: TDEColor;
  DemoGreen: TDEColor;
  DemoAmber: TDEColor;
  DemoPink: TDEColor;
  DemoCyan: TDEColor;
  DemoViolet: TDEColor;

  { Registry of palettes. Order is the T-key order. }
  DemoThemes: array [0 .. 29] of TDemoThemeDef;

  { Incremented on every theme change; a page may cache theme-dependent values
    and compare against it. }
  DemoThemeVersion: Integer = 0;

{ Applies a theme by name (unknown names fall back to 'learn') and repaints the
  chrome colours. Called by the host before the first frame and on every T key. }
procedure SetDemoTheme(const AName: SystemString);
function DemoThemeIndex(const AName: SystemString): Integer;

{ True when AName names one of the 30 palettes. SetDemoTheme falls back to the
  first entry on a typo, so callers that want to warn about it need this. }
function DemoHasTheme(const AName: SystemString): Boolean;
procedure CycleDemoTheme(const ADelta: Integer);
function DemoThemeNames: SystemString;

{ Rect helpers. TRectV2 is [0..1][0..1]: [0,0]=left, [0,1]=top,
  [1,0]=right, [1,1]=bottom. }
function DemoRect(const X1, Y1, X2, Y2: Double): TRectV2;
function ChartRectWidth(const R: TRectV2): Double;
function ChartRectHeight(const R: TRectV2): Double;
function InsetRect(const R: TRectV2; const DX, DY: Double): TRectV2;

{ Paint helpers shared by every page. }

{ Same colour with a different alpha; used for dividers and frames that must
  stay on the chrome hue but softer than a full strength border. }
function DAlpha(const C: TDEColor; const A: Double): TDEColor;

procedure DemoFill(const D: TDrawEngine; const R: TRectV2; const C: TDEColor);
procedure DemoText(const D: TDrawEngine; const X, Y, W, H: Double;
  const Text_: SystemString; const Size: Double; const C: TDEColor;
  const Bold: Boolean = False);
procedure DemoPill(const D: TDrawEngine; const X, Y, W, H: Double;
  const Text_: SystemString; const C: TDEColor; const Size: Double);

{ Splits a multi line caption on CR/LF and returns the lines. The Delphi source
  used the string helper TypeList.Replace(#13, '').Split([#10]); FPC has no
  string helpers, so this is the single place that behaviour lives. }
function DemoLines(const S: SystemString): TChartStringArray;

{ Builds a TChartTheme from the 30 entry demo registry: surfaces, text, grid and
  the six semantic accents become the palette. Pages that need a real theme
  object (script documents, apply-theme-object paths) use this instead of
  TChartTheme.Preset, which only knows a handful of names. }
function DemoCreateChartTheme: TChartTheme;

{ Draws the header band for the current page and returns the body rectangle
  left for the cards. The footer strip is reserved at the bottom. }
function DemoIntro(const D: TDrawEngine; const R: TRectV2;
  const ReadmeLine, TypeList: SystemString): TRectV2;

{ Cell (Col, Row) of a ColCount x RowCount grid inside Body. }
function DemoGridCell(const Body: TRectV2;
  const Col, Row, ColCount, RowCount: Integer;
  const GapX, GapY: Double): TRectV2;

{ Paints one card and returns the inner rectangle for a chart. }
procedure DemoCard(const D: TDrawEngine; const Cell: TRectV2;
  const Index, ATitle, Detail: SystemString; const Accent: TDEColor;
  out Body: TRectV2); overload;

{ Compact card: no detail line and a shorter caption band, used by the small
  multiple grids where every pixel of plot height counts. }
procedure DemoCard(const D: TDrawEngine; const Cell: TRectV2;
  const Index, ATitle, Detail: SystemString; const Accent: TDEColor;
  out Body: TRectV2; const Compact: Boolean); overload;

type
  TDemoPage = class(TObject)
  private
    FCharts: array of TChart;
    FLastError: SystemString;
    function GetChart(const Index: Integer): TChart;
    function GetChartCount: Integer;
  protected
    procedure ClearCharts;
    { Generic data-file support: the JSON holds one object per chart with the
      columns of its TChartDataTable. Restoring writes values into the column
      objects the page already built, so the series keep their bindings. }
    function RestoreChartData(const Root: TZ_JsonObject): Integer;
    procedure DumpChartData(const Root: TZ_JsonObject);
  public
    Id: SystemString;
    Title: SystemString;
    SubTitle: SystemString;
    Description: SystemString;
    ReadmeLine: SystemString;
    TypeList: SystemString;

    { Bump when the page's generated data changes shape or values: the startup
      data file stores the signature Id:Revision and is regenerated instead of
      loaded when an older export is found. }
    DataRevision: Integer;

    constructor Create; virtual;
    destructor Destroy; override;

    { Creates a chart owned by the page, with the active theme and the page's
      typography defaults applied. Empty title/subtitle keep the header off. }
    function CreateChart(const ATitle, ASubTitle, ANote: SystemString): TChart;
    procedure RenderChart(const C: TChart; const D: TDrawEngine;
      const R: TRectV2);

    { Re-applies the active theme to every owned chart. Pages whose series
      carry semantic palette roles can override this to re-tint their series
      after the chrome has changed. }
    procedure RefreshTheme; virtual;

    { Copies Id/Title/SubTitle into the header globals. The host calls it once
      before each frame, after the page has finished its constructor. }
    procedure PublishChrome;

    { Reads the startup data file and returns the number of charts restored.
      Returns -1 when the file was written by an older data revision and has
      been regenerated from the page's own data instead of being loaded. }
    function LoadData(const AFileName: SystemString): Integer;
    { Writes the current data of every owned chart, which is also how a first
      run creates the file next to the executable. }
    procedure SaveData(const AFileName: SystemString);

    property ChartCount: Integer read GetChartCount;
    property Charts[const Index: Integer]: TChart read GetChart;
    property LastError: SystemString read FLastError;

    { Each page paints its own cards into ARect. }
    procedure Render(const D: TDrawEngine; const R: TRectV2); virtual; abstract;
  end;

implementation

{ ---------------------------------------------------------------------------- }
{ Theme registry                                                               }
{ ---------------------------------------------------------------------------- }
{ Every entry names a chart preset plus the seven chrome colours. The preset
  supplies typography and the series palette; the seven colours then override
  the chart surfaces so a card looks like part of the page, not like a pasted
  screenshot. }
procedure InitThemes;
begin
  DemoThemes[0].Name := 'learn'; DemoThemes[0].Preset := 'learn';
  DemoThemes[0].Bg := '#0D1524'; DemoThemes[0].Head := '#101A2B';
  DemoThemes[0].Panel := '#141E30'; DemoThemes[0].Raised := '#1B2740';
  DemoThemes[0].Border := '#24304A'; DemoThemes[0].Ink := '#E8EEF8';
  DemoThemes[0].Muted := '#8FA2BE';

  DemoThemes[1].Name := 'dark'; DemoThemes[1].Preset := 'dark';
  DemoThemes[1].Bg := '#101214'; DemoThemes[1].Head := '#15181B';
  DemoThemes[1].Panel := '#191D21'; DemoThemes[1].Raised := '#22272D';
  DemoThemes[1].Border := '#2C3238'; DemoThemes[1].Ink := '#F0F3F6';
  DemoThemes[1].Muted := '#9AA4AE';

  DemoThemes[2].Name := 'light'; DemoThemes[2].Preset := 'light';
  DemoThemes[2].Bg := '#F3F6FA'; DemoThemes[2].Head := '#FFFFFF';
  DemoThemes[2].Panel := '#FFFFFF'; DemoThemes[2].Raised := '#F5F8FC';
  DemoThemes[2].Border := '#D5DDE7'; DemoThemes[2].Ink := '#1B2430';
  DemoThemes[2].Muted := '#64707E';

  DemoThemes[3].Name := 'paper'; DemoThemes[3].Preset := 'paper';
  DemoThemes[3].Bg := '#F7F2E7'; DemoThemes[3].Head := '#FBF8F1';
  DemoThemes[3].Panel := '#FFFDF8'; DemoThemes[3].Raised := '#F5EFE2';
  DemoThemes[3].Border := '#DFD6C4'; DemoThemes[3].Ink := '#2A2620';
  DemoThemes[3].Muted := '#7A7163';

  DemoThemes[4].Name := 'blueprint'; DemoThemes[4].Preset := 'blueprint';
  DemoThemes[4].Bg := '#0A1A2F'; DemoThemes[4].Head := '#0D2138';
  DemoThemes[4].Panel := '#102A46'; DemoThemes[4].Raised := '#16375A';
  DemoThemes[4].Border := '#24557F'; DemoThemes[4].Ink := '#DDEBFA';
  DemoThemes[4].Muted := '#8FB3D9';

  DemoThemes[5].Name := 'warm'; DemoThemes[5].Preset := 'warm';
  DemoThemes[5].Bg := '#1C1410'; DemoThemes[5].Head := '#241A14';
  DemoThemes[5].Panel := '#2A1F17'; DemoThemes[5].Raised := '#33261C';
  DemoThemes[5].Border := '#493425'; DemoThemes[5].Ink := '#F6E9DA';
  DemoThemes[5].Muted := '#B79C82';

  DemoThemes[6].Name := 'mono'; DemoThemes[6].Preset := 'mono';
  DemoThemes[6].Bg := '#111111'; DemoThemes[6].Head := '#161616';
  DemoThemes[6].Panel := '#1A1A1A'; DemoThemes[6].Raised := '#232323';
  DemoThemes[6].Border := '#333333'; DemoThemes[6].Ink := '#F2F2F2';
  DemoThemes[6].Muted := '#9E9E9E';

  DemoThemes[7].Name := 'ocean'; DemoThemes[7].Preset := 'ocean';
  DemoThemes[7].Bg := '#04141C'; DemoThemes[7].Head := '#061A24';
  DemoThemes[7].Panel := '#08202C'; DemoThemes[7].Raised := '#0C2A38';
  DemoThemes[7].Border := '#14455A'; DemoThemes[7].Ink := '#DDF4FA';
  DemoThemes[7].Muted := '#7FB3C4';

  DemoThemes[8].Name := 'slate'; DemoThemes[8].Preset := 'slate';
  DemoThemes[8].Bg := '#151A21'; DemoThemes[8].Head := '#1A2129';
  DemoThemes[8].Panel := '#1F272F'; DemoThemes[8].Raised := '#26303A';
  DemoThemes[8].Border := '#35424E'; DemoThemes[8].Ink := '#E6EDF5';
  DemoThemes[8].Muted := '#93A2B3';

  DemoThemes[9].Name := 'candy'; DemoThemes[9].Preset := 'candy';
  DemoThemes[9].Bg := '#201428'; DemoThemes[9].Head := '#271A31';
  DemoThemes[9].Panel := '#2E1F3A'; DemoThemes[9].Raised := '#382648';
  DemoThemes[9].Border := '#4B3560'; DemoThemes[9].Ink := '#FBE9FA';
  DemoThemes[9].Muted := '#C79FD0';

  DemoThemes[10].Name := 'forest'; DemoThemes[10].Preset := 'forest';
  DemoThemes[10].Bg := '#0E1A12'; DemoThemes[10].Head := '#122016';
  DemoThemes[10].Panel := '#16271B'; DemoThemes[10].Raised := '#1C3022';
  DemoThemes[10].Border := '#2A4733'; DemoThemes[10].Ink := '#E4F5E6';
  DemoThemes[10].Muted := '#88AE93';

  DemoThemes[11].Name := 'sunset'; DemoThemes[11].Preset := 'sunset';
  DemoThemes[11].Bg := '#24101A'; DemoThemes[11].Head := '#2C1521';
  DemoThemes[11].Panel := '#341A27'; DemoThemes[11].Raised := '#3F2030';
  DemoThemes[11].Border := '#57303F'; DemoThemes[11].Ink := '#FFE8DE';
  DemoThemes[11].Muted := '#C99A8E';

  DemoThemes[12].Name := 'plum'; DemoThemes[12].Preset := 'plum';
  DemoThemes[12].Bg := '#1A1024'; DemoThemes[12].Head := '#20142C';
  DemoThemes[12].Panel := '#261834'; DemoThemes[12].Raised := '#2F1E40';
  DemoThemes[12].Border := '#432C5A'; DemoThemes[12].Ink := '#F3E7FF';
  DemoThemes[12].Muted := '#B79BD6';

  DemoThemes[13].Name := 'mint'; DemoThemes[13].Preset := 'mint';
  DemoThemes[13].Bg := '#0B1B18'; DemoThemes[13].Head := '#0F2320';
  DemoThemes[13].Panel := '#132B27'; DemoThemes[13].Raised := '#18352F';
  DemoThemes[13].Border := '#23463F'; DemoThemes[13].Ink := '#E3FAF4';
  DemoThemes[13].Muted := '#83B5A8';

  DemoThemes[14].Name := 'nord'; DemoThemes[14].Preset := 'slate';
  DemoThemes[14].Bg := '#2E3440'; DemoThemes[14].Head := '#333B4A';
  DemoThemes[14].Panel := '#3B4252'; DemoThemes[14].Raised := '#434C5E';
  DemoThemes[14].Border := '#4C566A'; DemoThemes[14].Ink := '#ECEFF4';
  DemoThemes[14].Muted := '#A3AEC2';

  DemoThemes[15].Name := 'dracula'; DemoThemes[15].Preset := 'plum';
  DemoThemes[15].Bg := '#282A36'; DemoThemes[15].Head := '#2D2F3D';
  DemoThemes[15].Panel := '#343746'; DemoThemes[15].Raised := '#3C3F52';
  DemoThemes[15].Border := '#4A4D63'; DemoThemes[15].Ink := '#F8F8F2';
  DemoThemes[15].Muted := '#A6A8C0';

  DemoThemes[16].Name := 'gruvbox'; DemoThemes[16].Preset := 'warm';
  DemoThemes[16].Bg := '#282828'; DemoThemes[16].Head := '#2E2C2A';
  DemoThemes[16].Panel := '#32302F'; DemoThemes[16].Raised := '#3A3735';
  DemoThemes[16].Border := '#504945'; DemoThemes[16].Ink := '#EBDBB2';
  DemoThemes[16].Muted := '#A89984';

  DemoThemes[17].Name := 'solarized'; DemoThemes[17].Preset := 'ocean';
  DemoThemes[17].Bg := '#002B36'; DemoThemes[17].Head := '#01313D';
  DemoThemes[17].Panel := '#073642'; DemoThemes[17].Raised := '#0B3F4C';
  DemoThemes[17].Border := '#17505F'; DemoThemes[17].Ink := '#EEE8D5';
  DemoThemes[17].Muted := '#93A1A1';

  DemoThemes[18].Name := 'monokai'; DemoThemes[18].Preset := 'dark';
  DemoThemes[18].Bg := '#1E1F1C'; DemoThemes[18].Head := '#232420';
  DemoThemes[18].Panel := '#272822'; DemoThemes[18].Raised := '#2F302A';
  DemoThemes[18].Border := '#3E3F37'; DemoThemes[18].Ink := '#F8F8F2';
  DemoThemes[18].Muted := '#A6A69C';

  DemoThemes[19].Name := 'github'; DemoThemes[19].Preset := 'slate';
  DemoThemes[19].Bg := '#0D1117'; DemoThemes[19].Head := '#111820';
  DemoThemes[19].Panel := '#161B22'; DemoThemes[19].Raised := '#1C2430';
  DemoThemes[19].Border := '#30363D'; DemoThemes[19].Ink := '#E6EDF3';
  DemoThemes[19].Muted := '#8B949E';

  DemoThemes[20].Name := 'tableau'; DemoThemes[20].Preset := 'learn';
  DemoThemes[20].Bg := '#1A1D24'; DemoThemes[20].Head := '#1F232B';
  DemoThemes[20].Panel := '#242832'; DemoThemes[20].Raised := '#2B303C';
  DemoThemes[20].Border := '#39404F'; DemoThemes[20].Ink := '#F2F4F8';
  DemoThemes[20].Muted := '#9AA3B4';

  DemoThemes[21].Name := 'excel'; DemoThemes[21].Preset := 'light';
  DemoThemes[21].Bg := '#EDF2F8'; DemoThemes[21].Head := '#FFFFFF';
  DemoThemes[21].Panel := '#FFFFFF'; DemoThemes[21].Raised := '#F1F5FA';
  DemoThemes[21].Border := '#C9D3E0'; DemoThemes[21].Ink := '#16202B';
  DemoThemes[21].Muted := '#5C6A7A';

  DemoThemes[22].Name := 'ggplot2'; DemoThemes[22].Preset := 'paper';
  DemoThemes[22].Bg := '#EBEBEB'; DemoThemes[22].Head := '#E4E4E4';
  DemoThemes[22].Panel := '#F5F5F5'; DemoThemes[22].Raised := '#EDEDED';
  DemoThemes[22].Border := '#B8B8B8'; DemoThemes[22].Ink := '#1A1A1A';
  DemoThemes[22].Muted := '#5C5C5C';

  DemoThemes[23].Name := 'economist'; DemoThemes[23].Preset := 'mono';
  DemoThemes[23].Bg := '#F2F5F8'; DemoThemes[23].Head := '#E9EEF2';
  DemoThemes[23].Panel := '#FFFFFF'; DemoThemes[23].Raised := '#F6F8FA';
  DemoThemes[23].Border := '#C7D1D9'; DemoThemes[23].Ink := '#121B22';
  DemoThemes[23].Muted := '#5A6772';

  DemoThemes[24].Name := 'nature'; DemoThemes[24].Preset := 'forest';
  DemoThemes[24].Bg := '#F2F5F2'; DemoThemes[24].Head := '#FFFFFF';
  DemoThemes[24].Panel := '#FFFFFF'; DemoThemes[24].Raised := '#F7FAF7';
  DemoThemes[24].Border := '#CBD8CC'; DemoThemes[24].Ink := '#16211A';
  DemoThemes[24].Muted := '#5C6B60';

  DemoThemes[25].Name := 'science'; DemoThemes[25].Preset := 'blueprint';
  DemoThemes[25].Bg := '#F0F2F7'; DemoThemes[25].Head := '#FFFFFF';
  DemoThemes[25].Panel := '#FFFFFF'; DemoThemes[25].Raised := '#F6F8FC';
  DemoThemes[25].Border := '#C9CEDC'; DemoThemes[25].Ink := '#141A28';
  DemoThemes[25].Muted := '#5D6577';

  DemoThemes[26].Name := 'catppuccin'; DemoThemes[26].Preset := 'candy';
  DemoThemes[26].Bg := '#1E1E2E'; DemoThemes[26].Head := '#232338';
  DemoThemes[26].Panel := '#26263C'; DemoThemes[26].Raised := '#2C2C46';
  DemoThemes[26].Border := '#414160'; DemoThemes[26].Ink := '#CDD6F4';
  DemoThemes[26].Muted := '#9399B2';

  DemoThemes[27].Name := 'tokyo'; DemoThemes[27].Preset := 'ocean';
  DemoThemes[27].Bg := '#16161E'; DemoThemes[27].Head := '#1A1B26';
  DemoThemes[27].Panel := '#1E1F2B'; DemoThemes[27].Raised := '#24283B';
  DemoThemes[27].Border := '#3B4261'; DemoThemes[27].Ink := '#C0CAF5';
  DemoThemes[27].Muted := '#7A88A8';

  DemoThemes[28].Name := 'onedark'; DemoThemes[28].Preset := 'dark';
  DemoThemes[28].Bg := '#21252B'; DemoThemes[28].Head := '#262B33';
  DemoThemes[28].Panel := '#282C34'; DemoThemes[28].Raised := '#2F343D';
  DemoThemes[28].Border := '#3E4451'; DemoThemes[28].Ink := '#ABB2BF';
  DemoThemes[28].Muted := '#7F8794';

  DemoThemes[29].Name := 'bloomberg'; DemoThemes[29].Preset := 'mono';
  DemoThemes[29].Bg := '#0A0A0A'; DemoThemes[29].Head := '#101010';
  DemoThemes[29].Panel := '#141414'; DemoThemes[29].Raised := '#1A1A1A';
  DemoThemes[29].Border := '#2A2A2A'; DemoThemes[29].Ink := '#F2F2F2';
  DemoThemes[29].Muted := '#9A9A9A';
end;

function DemoThemeIndex(const AName: SystemString): Integer;
var
  i: Integer;
begin
  for i := 0 to High(DemoThemes) do
    if SameText(DemoThemes[i].Name, AName) then
    begin
      Result := i;
      Exit;
    end;
  Result := 0;
end;

function DemoHasTheme(const AName: SystemString): Boolean;
var
  i: Integer;
begin
  Result := False;
  for i := 0 to High(DemoThemes) do
    if SameText(DemoThemes[i].Name, AName) then
    begin
      Result := True;
      Exit;
    end;
end;

function DemoThemeNames: SystemString;
var
  i: Integer;
begin
  Result := '';
  for i := 0 to High(DemoThemes) do
  begin
    if i > 0 then
      Result := Result + ', ';
    Result := Result + DemoThemes[i].Name;
  end;
end;

procedure SetDemoTheme(const AName: SystemString);
var
  T: TDemoThemeDef;
begin
  T := DemoThemes[DemoThemeIndex(AName)];
  DemoThemeName := T.Name;
  DemoBg := ChartColorHex(T.Bg);
  DemoHeader := ChartColorHex(T.Head);
  DemoPanel := ChartColorHex(T.Panel);
  DemoPanelRaised := ChartColorHex(T.Raised);
  DemoBorder := ChartColorHex(T.Border);
  DemoInk := ChartColorHex(T.Ink);
  DemoMuted := ChartColorHex(T.Muted);

  { Accent slots keep a fixed meaning across palettes; only their lightness is
    pulled towards the active ink so a dark accent stays readable on a dark
    page. }
  DemoAccent := ChartColorHex('#5FB4FF');
  DemoGreen := ChartColorHex('#56D7A0');
  DemoAmber := ChartColorHex('#FFB04C');
  DemoPink := ChartColorHex('#FF7FA8');
  DemoCyan := ChartColorHex('#4FD8E8');
  DemoViolet := ChartColorHex('#A98BFF');

  if T.Name = 'light' then
  begin
    DemoAccent := ChartColorHex('#1F6FD0');
    DemoGreen := ChartColorHex('#1E9E6A');
    DemoAmber := ChartColorHex('#C97A11');
    DemoPink := ChartColorHex('#C33C6B');
    DemoCyan := ChartColorHex('#117C8C');
    DemoViolet := ChartColorHex('#6A4FC4');
  end
  else if (T.Name = 'paper') or (T.Name = 'ggplot2') or (T.Name = 'economist') or
    (T.Name = 'nature') or (T.Name = 'science') or (T.Name = 'excel') then
  begin
    DemoAccent := ChartColorHex('#1B5FA8');
    DemoGreen := ChartColorHex('#25794F');
    DemoAmber := ChartColorHex('#A5641A');
    DemoPink := ChartColorHex('#A33355');
    DemoCyan := ChartColorHex('#16697A');
    DemoViolet := ChartColorHex('#59439C');
  end;

  Inc(DemoThemeVersion);
end;

procedure CycleDemoTheme(const ADelta: Integer);
var
  i, N: Integer;
begin
  N := Length(DemoThemes);
  i := (DemoThemeIndex(DemoThemeName) + ADelta) mod N;
  if i < 0 then
    Inc(i, N);
  SetDemoTheme(DemoThemes[i].Name);
end;

{ ---------------------------------------------------------------------------- }
{ Rect helpers                                                                 }
{ ---------------------------------------------------------------------------- }

function DemoRect(const X1, Y1, X2, Y2: Double): TRectV2;
begin
  Result[0, 0] := X1;
  Result[0, 1] := Y1;
  Result[1, 0] := X2;
  Result[1, 1] := Y2;
end;

function ChartRectWidth(const R: TRectV2): Double;
begin
  Result := R[1, 0] - R[0, 0];
end;

function ChartRectHeight(const R: TRectV2): Double;
begin
  Result := R[1, 1] - R[0, 1];
end;

function InsetRect(const R: TRectV2; const DX, DY: Double): TRectV2;
begin
  Result := DemoRect(R[0, 0] + DX, R[0, 1] + DY, R[1, 0] - DX, R[1, 1] - DY);
end;

{ ---------------------------------------------------------------------------- }
{ Paint helpers                                                                }
{ ---------------------------------------------------------------------------- }

function DAlpha(const C: TDEColor; const A: Double): TDEColor;
begin
  Result := ChartColor(C[0], C[1], C[2], A);
end;

function DemoLines(const S: SystemString): TChartStringArray;
var
  i, N: Integer;
  Cur: SystemString;
begin
  { nil first: FPC warns when a managed result is only reached through
    SetLength, and an empty check downstream would then read junk. }
  Result := nil;
  Cur := '';
  for i := 1 to Length(S) do
  begin
    if S[i] = #10 then
    begin
      N := Length(Result);
      SetLength(Result, N + 1);
      Result[N] := Cur;
      Cur := '';
    end
    else if S[i] <> #13 then
      Cur := Cur + S[i];
  end;
  if Cur <> '' then
  begin
    N := Length(Result);
    SetLength(Result, N + 1);
    Result[N] := Cur;
  end;
end;

function DemoCreateChartTheme: TChartTheme;
var
  Idx: Integer;
begin
  Idx := DemoThemeIndex(DemoThemeName);
  Result := TChartTheme.Preset(DemoThemes[Idx].Preset);
  try
    Result.Name := DemoThemes[Idx].Name;
    Result.ChartBackground := DemoPanel;
    Result.PlotBackground := DemoBg;
    Result.FrameColor := DemoBorder;
    Result.TextColor := DemoInk;
    Result.TitleColor := DemoInk;
    Result.SubtitleColor := DemoMuted;
    Result.AxisTitleColor := DemoMuted;
    Result.TickLabelColor := DemoMuted;
    Result.AxisColor := DemoBorder;
    { Grid lines sit between surface and border so they never compete with a
      data stroke, in any of the 30 palettes. }
    Result.GridColor := ChartColorMix(DemoBg, DemoBorder, 0.55);
    Result.ZeroLineColor := DemoBorder;
    Result.LegendBackground := DemoPanelRaised;
    Result.LegendFrame := DemoBorder;
    SetLength(Result.Palette, 6);
    Result.Palette[0] := DemoAccent;
    Result.Palette[1] := DemoAmber;
    Result.Palette[2] := DemoGreen;
    Result.Palette[3] := DemoPink;
    Result.Palette[4] := DemoViolet;
    Result.Palette[5] := DemoCyan;
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure DemoFill(const D: TDrawEngine; const R: TRectV2; const C: TDEColor);
begin
  D.FillBox(R, C);
end;

{ Fits Text_ into MaxW by lowering the point size, never by clipping; a caption
  that shrinks is still readable, a clipped one is not. }
function FitSize(const D: TDrawEngine; const Text_: SystemString;
  const Size, MaxW, MinSize: Double): Double;
var
  s: Double;
  Siz: TDEVec;
begin
  Result := Size;
  if (Text_ = '') or (MaxW <= 0) then
    Exit;
  s := Size;
  while s > MinSize do
  begin
    Siz := D.GetTextSize(Text_, s);
    if Siz[0] <= MaxW then
    begin
      Result := s;
      Exit;
    end;
    s := s - 0.5;
  end;
  Result := MinSize;
end;

procedure DemoText(const D: TDrawEngine; const X, Y, W, H: Double;
  const Text_: SystemString; const Size: Double; const C: TDEColor;
  const Bold: Boolean);
var
  s: Double;
  r: TRectV2;
  dy: Double;
begin
  if Text_ = '' then
    Exit;
  s := FitSize(D, Text_, Size, W, 6.0);
  { The built-in raster font positions glyphs with the cell ascent inside the
    requested box, which reads about 12% lower than the optical centre. The
    correction keeps a caption centred in its row instead of hugging the bottom
    edge of the card. }
  dy := Y + Math.Max(0.0, (H - s) * 0.5) - s * 0.12;
  r := DemoRect(X, dy, X + W, dy + s + 2);
  D.DrawText(Text_, s, r, C, False);
  if Bold then
    D.DrawText(Text_, s, DemoRect(X + 0.6, dy, X + W, dy + s + 2), C, False);
end;

procedure DemoPill(const D: TDrawEngine; const X, Y, W, H: Double;
  const Text_: SystemString; const C: TDEColor; const Size: Double);
var
  r: TRectV2;
begin
  r := DemoRect(X, Y, X + W, Y + H);
  D.FillBox(r, C);
  DemoText(D, X + 8, Y, W - 12, H, Text_, Size,
    ChartColorMix(C, DEColor(0, 0, 0, 1.0), 0.72), False);
end;

function DemoIntro(const D: TDrawEngine; const R: TRectV2;
  const ReadmeLine, TypeList: SystemString): TRectV2;
var
  W, X, Y: Double;
  Lines: TChartStringArray;
  i: Integer;
  lh: Double;
  ListW: Double;
begin
  W := ChartRectWidth(R);

  { Header band: page title, subtitle, description, key hint and the type
    inventory. The inventory is drawn right aligned so it never competes with
    the title for the same optical line. }
  DemoFill(D, DemoRect(R[0, 0], R[0, 1], R[1, 0], R[0, 1] + DemoHeaderHeight),
    DemoHeader);
  DemoFill(D, DemoRect(R[0, 0], R[0, 1] + DemoHeaderHeight - 1, R[1, 0],
    R[0, 1] + DemoHeaderHeight), DemoBorder);

  X := R[0, 0] + DemoPageMargin + 8;
  Y := R[0, 1] + 9;
  DemoText(D, X, Y, W * 0.55, 14, 'CHART DEMO  ' + UpperCase(DemoPageId), 8.6,
    DemoAccent, True);
  { The title owns 30 pixels and the subtitle starts below them: a 20 point
    face needs the extra row on themes whose ink is heavier, otherwise the
    descenders of the title land on the subtitle. }
  DemoText(D, X, Y + 15, W * 0.6, 30, DemoPageTitle, 20.0, DemoInk, True);
  DemoText(D, X, Y + 52, W * 0.62, 14, DemoPageSubTitle, 10.0, DemoMuted);
  DemoText(D, X, Y + 69, W * 0.62, 13, DemoPageDescription, 8.6, DemoMuted);
  DemoText(D, X, Y + 85, W * 0.62, 13, ReadmeLine, 8.8, DemoAccent);

  if TypeList <> '' then
  begin
    { The inventory is right aligned and must never cross into the title block:
      at a narrow client width a fixed 470 pixel column started underneath the
      title and printed the type names over it. The column is therefore sized
      from what is actually left of the title block, and dropped entirely when
      that is too narrow to read. }
    ListW := R[1, 0] - DemoPageMargin - (X + W * 0.62 + 24);
    if ListW >= 320 then
    begin
      Lines := DemoLines(TypeList);
      lh := 11.0;
      for i := 0 to High(Lines) do
        DemoText(D, R[1, 0] - DemoPageMargin - ListW, R[0, 1] + 16 + i * lh,
          ListW, lh, Lines[i], 7.4, DemoMuted);
    end;
  end;

  Result := DemoRect(R[0, 0] + DemoPageMargin, R[0, 1] + DemoHeaderHeight + 12,
    R[1, 0] - DemoPageMargin, R[1, 1] - DemoFooterHeight - 8);
end;

function DemoGridCell(const Body: TRectV2;
  const Col, Row, ColCount, RowCount: Integer;
  const GapX, GapY: Double): TRectV2;
var
  cw, ch: Double;
  x1, y1, x2, y2: Double;
begin
  cw := (ChartRectWidth(Body) - GapX * (ColCount - 1)) / ColCount;
  ch := (ChartRectHeight(Body) - GapY * (RowCount - 1)) / RowCount;
  x1 := Body[0, 0] + Col * (cw + GapX);
  y1 := Body[0, 1] + Row * (ch + GapY);
  x2 := x1 + cw;
  y2 := y1 + ch;
  Result := DemoRect(x1, y1, x2, y2);
end;

procedure DemoCard(const D: TDrawEngine; const Cell: TRectV2;
  const Index, ATitle, Detail: SystemString; const Accent: TDEColor;
  out Body: TRectV2; const Compact: Boolean);
var
  w, CaptionH: Double;
begin
  w := ChartRectWidth(Cell);
  DemoFill(D, Cell, DemoPanel);
  D.DrawBox(Cell, DemoBorder, 1.0);
  DemoFill(D, DemoRect(Cell[0, 0], Cell[0, 1], Cell[0, 0] + 3, Cell[1, 1]), Accent);
  DemoText(D, Cell[0, 0] + 12, Cell[0, 1] + 6, 26, 15, Index, 8.6, Accent, True);
  DemoText(D, Cell[0, 0] + 34, Cell[0, 1] + 4, w - 46, 18, ATitle, 10.5, DemoInk,
    True);
  if Compact then
    CaptionH := 28
  else
  begin
    DemoText(D, Cell[0, 0] + 12, Cell[0, 1] + 25, w - 24, 14, Detail, 8.2,
      DemoMuted);
    CaptionH := DemoCardCaptionHeight;
  end;

  Body := DemoRect(Cell[0, 0] + 8, Cell[0, 1] + CaptionH,
    Cell[1, 0] - 8, Cell[1, 1] - 8);
end;

procedure DemoCard(const D: TDrawEngine; const Cell: TRectV2;
  const Index, ATitle, Detail: SystemString; const Accent: TDEColor;
  out Body: TRectV2);
var
  w: Double;
begin
  w := ChartRectWidth(Cell);
  DemoFill(D, Cell, DemoPanel);
  D.DrawBox(Cell, DemoBorder, 1.0);
  { Accent rail marks the card edge; the number and caption sit on one baseline
    so the eye can scan a four card grid in one pass. }
  DemoFill(D, DemoRect(Cell[0, 0], Cell[0, 1], Cell[0, 0] + 3, Cell[1, 1]), Accent);
  DemoText(D, Cell[0, 0] + 12, Cell[0, 1] + 8, 26, 16, Index, 9.0, Accent, True);
  DemoText(D, Cell[0, 0] + 36, Cell[0, 1] + 6, w - 48, 20, ATitle, 11.5, DemoInk,
    True);
  DemoText(D, Cell[0, 0] + 12, Cell[0, 1] + 25, w - 24, 14, Detail, 8.2, DemoMuted);

  Body := DemoRect(Cell[0, 0] + 8, Cell[0, 1] + DemoCardCaptionHeight,
    Cell[1, 0] - 8, Cell[1, 1] - 8);
end;

{ ---------------------------------------------------------------------------- }
{ TDemoPage                                                                    }
{ ---------------------------------------------------------------------------- }

constructor TDemoPage.Create;
begin
  inherited Create;
  SetLength(FCharts, 0);
  DataRevision := 1;
end;

destructor TDemoPage.Destroy;
begin
  ClearCharts;
  inherited Destroy;
end;

procedure TDemoPage.ClearCharts;
var
  i: Integer;
begin
  for i := 0 to High(FCharts) do
    FCharts[i].Free;
  SetLength(FCharts, 0);
end;

function TDemoPage.GetChart(const Index: Integer): TChart;
begin
  if (Index >= 0) and (Index < Length(FCharts)) then
    Result := FCharts[Index]
  else
    Result := nil;
end;

function TDemoPage.GetChartCount: Integer;
begin
  Result := Length(FCharts);
end;

function TDemoPage.CreateChart(const ATitle, ASubTitle, ANote: SystemString): TChart;
var
  n: Integer;
begin
  Result := TChart.Create;
  Result.ApplyTheme('light');
  Result.ShowTitle := ATitle <> '';
  Result.ShowSubTitle := ASubTitle <> '';
  Result.Title := ATitle;
  Result.SubTitle := ASubTitle;
  Result.Footer := ANote;
  Result.Padding := 8;
  Result.RangePadding := 0.06;
  Result.Legend.Position := clpNone;
  Result.XAxis.TickCount := 6;
  Result.YAxis.TickCount := 4;

  n := Length(FCharts);
  SetLength(FCharts, n + 1);
  FCharts[n] := Result;
  RefreshTheme;
end;

procedure TDemoPage.RefreshTheme;
var
  i: Integer;
  C: TChart;
  T: TChartTheme;
  TickSize, LegendSize: Double;
begin
  T := TChartTheme.Preset(DemoThemes[DemoThemeIndex(DemoThemeName)].Preset);
  try
    for i := 0 to High(FCharts) do
    begin
      C := FCharts[i];
      { Per-chart typography is set by the page when it builds the chart (a
        four card grid needs 9.5pt ticks, a single chart can afford 11pt).
        ApplyThemeObject would take it back to the preset value, so it is
        carried across the switch: a theme change must not re-flow the page. }
      TickSize := C.Theme.TickFontSize;
      LegendSize := C.Theme.LegendFontSize;
      C.ApplyThemeObject(T);
      if TickSize > 0 then
        C.Theme.TickFontSize := TickSize;
      if LegendSize > 0 then
        C.Theme.LegendFontSize := LegendSize;
      { Surfaces are re-bound to the chrome palette so a chart card and its
        chart cannot drift apart when a page asks for a different preset than
        the rest of the suite. }
      C.Theme.ChartBackground := DemoPanel;
      C.Theme.PlotBackground := DemoPanelRaised;
      C.Theme.FrameColor := DemoBorder;
      C.Theme.AxisColor := ChartColorMix(DemoBorder, DemoInk, 0.35);
      C.Theme.GridColor := ChartColorMix(DemoPanelRaised, DemoBorder, 0.55);
      C.Theme.ZeroLineColor := ChartColorMix(DemoBorder, DemoInk, 0.2);
      C.Theme.TextColor := DemoInk;
      C.Theme.TitleColor := DemoInk;
      C.Theme.SubtitleColor := DemoMuted;
      C.Theme.AxisTitleColor := DemoMuted;
      C.Theme.TickLabelColor := DemoMuted;
      C.Theme.LegendBackground := DemoPanel;
      C.Theme.LegendFrame := DemoBorder;
    end;
  finally
    DisposeObject(T);
  end;
end;

procedure TDemoPage.PublishChrome;
begin
  DemoPageId := Id;
  DemoPageTitle := Title;
  DemoPageSubTitle := SubTitle;
  DemoPageDescription := Description;
end;

procedure TDemoPage.RenderChart(const C: TChart; const D: TDrawEngine;
  const R: TRectV2);
begin
  if C = nil then
    Exit;
  if ChartRectWidth(R) < 20 then
    Exit;
  if ChartRectHeight(R) < 20 then
    Exit;
  if not C.Render(D, R, ccmScreen) then
    FLastError := C.LastError;
end;

{ ---------------------------------------------------------------------------- }
{ Data file: one JSON object per owned chart                                   }
{ ---------------------------------------------------------------------------- }

procedure TDemoPage.DumpChartData(const Root: TZ_JsonObject);
var
  Arr, CArr, ColArr, MisArr: TZ_JsonArray;
  CObj, ColObj: TZ_JsonObject;
  i, j, k: Integer;
  C: TChart;
  Col: TChartColumn;
begin
  Arr := Root.A['charts'];
  for i := 0 to High(FCharts) do
  begin
    C := FCharts[i];
    CObj := Arr.AddObject;
    CObj.I['index'] := i;
    CArr := CObj.A['columns'];
    for j := 0 to C.Data.ColumnCount - 1 do
    begin
      Col := C.Data.Columns[j];
      ColObj := CArr.AddObject;
      ColObj.S['name'] := Col.Name;
      ColObj.I['kind'] := Ord(Col.Kind);
      ColArr := ColObj.A['values'];
      MisArr := ColObj.A['missing'];
      for k := 0 to Col.RowCount - 1 do
      begin
        if not Col.HasValue(k) then
        begin
          { Z.Json has no null element: keep the array aligned with a
            placeholder and record the row, so the reader can skip it. }
          MisArr.Add(k);
          if Col.Kind = cckText then
            ColArr.Add('')
          else
            ColArr.AddF(0);
        end
        else if Col.Kind = cckText then
          ColArr.Add(Col.Texts[k])
        else
          ColArr.AddF(Col.Numbers[k]);
      end;
    end;
  end;
end;

function TDemoPage.RestoreChartData(const Root: TZ_JsonObject): Integer;
var
  Arr, ColArr, ValArr, MisArr: TZ_JsonArray;
  CObj, ColObj: TZ_JsonObject;
  i, j, k, Idx, N, MisCount: Integer;
  C: TChart;
  Col: TChartColumn;
  Skip: Boolean;
begin
  Result := 0;
  if Root = nil then
    Exit;
  if not Root.Exists('charts') then
    Exit;
  Arr := Root.A['charts'];
  for i := 0 to Arr.Count - 1 do
  begin
    CObj := Arr.O[i];
    Idx := CObj.I['index'];
    if (Idx < 0) or (Idx > High(FCharts)) then
      Continue;
    C := FCharts[Idx];
    if not CObj.Exists('columns') then
      Continue;
    ColArr := CObj.A['columns'];
    for j := 0 to ColArr.Count - 1 do
    begin
      ColObj := ColArr.O[j];
      Col := C.Data.FindColumn(ColObj.S['name']);
      if Col = nil then
        Continue;
      if not ColObj.Exists('values') then
        Continue;
      ValArr := ColObj.A['values'];
      MisArr := nil;
      MisCount := 0;
      if ColObj.Exists('missing') then
      begin
        MisArr := ColObj.A['missing'];
        MisCount := MisArr.Count;
      end;
      N := Min(ValArr.Count, Col.RowCount);
      for k := 0 to N - 1 do
      begin
        Skip := False;
        if MisArr <> nil then
        begin
          { The missing list is short; a linear scan over a handful of rows is
            cheaper than building a set for it. }
          for Idx := 0 to MisCount - 1 do
            if MisArr.I[Idx] = k then
            begin
              Skip := True;
              Break;
            end;
        end;
        if Skip then
          Continue;
        if Col.Kind = cckText then
          Col.SetText(k, ValArr.S[k])
        else
          Col.SetNumber(k, ValArr.F[k]);
      end;
    end;
    Inc(Result);
  end;
end;

function TDemoPage.LoadData(const AFileName: SystemString): Integer;
var
  MS: TMemoryStream;
  Root: TZ_JsonObject;
  Buf: TBytes;
  Stamp, Want: SystemString;
begin
  Result := 0;
  if not FileExists(AFileName) then
    Exit;

  MS := TMemoryStream.Create;
  try
    MS.LoadFromFile(AFileName);
    if MS.Size <= 0 then
      Exit;
    SetLength(Buf, MS.Size);
    MS.Position := 0;
    MS.ReadBuffer(Buf[0], MS.Size);
  finally
    DisposeObject(MS);
  end;

  Root := TZ_JsonObject.Create;
  try
    if not Root.Parae(Buf) then
      Exit;
    { The data file is an input, but a demo whose generator changed must not be
      held hostage by an older export: the signature pairs the page id with the
      page data revision. A mismatch means the file predates the current build,
      so it is rewritten from the freshly built data and nothing is restored. }
    Want := Id + ':' + IntToStr(DataRevision);
    Stamp := Root.S['signature'];
    if Stamp <> Want then
    begin
      SaveData(AFileName);
      Result := -1;
      Exit;
    end;

    if Root.Exists('theme') and (Root.S['theme'] <> '') then
      SetDemoTheme(Root.S['theme']);
    Result := RestoreChartData(Root);
  finally
    DisposeObject(Root);
  end;
end;

procedure TDemoPage.SaveData(const AFileName: SystemString);
var
  Root: TZ_JsonObject;
  MS: TMemoryStream;
begin
  Root := TZ_JsonObject.Create;
  try
    Root.S['demo'] := Id;
    Root.S['signature'] := Id + ':' + IntToStr(DataRevision);
    Root.S['title'] := Title;
    Root.S['theme'] := DemoThemeName;
    Root.S['exported'] := FormatDateTime('yyyy-mm-dd hh:nn:ss', Now);
    DumpChartData(Root);

    { Binary write, not TStringList.SaveToFile: the JSON must stay UTF-8, and a
      TStringList would encode it with the system code page on FPC/Windows. }
    MS := TMemoryStream.Create;
    try
      Root.SaveToStream(MS, True);
      MS.SaveToFile(AFileName);
    finally
      DisposeObject(MS);
    end;
  finally
    DisposeObject(Root);
  end;
end;

initialization
  InitThemes;
  SetDemoTheme('learn');

end.
