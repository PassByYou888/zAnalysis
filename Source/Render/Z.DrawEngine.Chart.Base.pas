{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Base                                                  * }
{ * Shared primitives for the chart library: colour values and helpers,       * }
{ * themes/palettes, numeric ranges, parameter parsing, tick formatting,       * }
{ * stacked-value accumulation and layout diagnostics.                        * }
{ * This unit must stay free of dependencies on other chart units so that     * }
{ * every specialised sub-library can build on it without cycles.             * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Base;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Classes, Math, Types,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine;

const
  { Numeric tolerance used by range and tick computations. }
  ChartEpsilon = 1.0E-9;
  { Upper bound for auto generated ticks; protects against pathological ranges. }
  ChartMaxTicks = 512;

type
  { Coordinate space a chart is rendered into. ccmScreen treats every chart
    coordinate as a screen pixel; ccmScene treats every chart coordinate as a
    scene (world) unit, so the whole chart pans and zooms with the camera. }
  TChartCoordMode = (ccmScreen, ccmScene);

  TChartTextAlign = (ctaLeft, ctaCenter, ctaRight);
  TChartTextBaseline = (ctbTop, ctbMiddle, ctbBottom);

  { Marker shapes shared by line/scatter series. }
  TChartMarkerStyle = (cmsNone, cmsCircle, cmsSquare, cmsDiamond,
    cmsTriangleUp, cmsTriangleDown, cmsCross, cmsPlus, cmsStar);

  { Legend placement. clNone hides the legend. }
  TChartLegendPosition = (clpNone, clpInsideTopRight, clpInsideTopLeft,
    clpOutsideRight, clpTop);

  TArrayTDEColor = array of TDEColor;
  TChartStringArray = array of SystemString;

  TChartRange = record
  public
    Valid: Boolean;
    MinValue: Double;
    MaxValue: Double;
    procedure Reset;
    procedure Include(const V: Double);
    procedure IncludeRange(const R: TChartRange);
    procedure Expand(const Factor: Double);
    procedure Normalize;
    function Span: Double;
    function IsEmpty: Boolean;
    function Clamp(const V: Double): Double;
  end;

  TChartTheme = class(TCore_Object_Intermediate)
  private
    function GetPalette(Index: Integer): TDEColor;
    function GetPaletteCount: Integer;
  public
    Name: SystemString;

    { Surfaces }
    ChartBackground: TDEColor;
    PlotBackground: TDEColor;
    FrameColor: TDEColor;
    FrameWidth: Double;

    { Typography }
    TextColor: TDEColor;
    TitleColor: TDEColor;
    SubtitleColor: TDEColor;
    AxisTitleColor: TDEColor;
    TickLabelColor: TDEColor;
    FontSize: Double;
    TitleFontSize: Double;
    SubtitleFontSize: Double;
    AxisTitleFontSize: Double;
    TickFontSize: Double;
    LegendFontSize: Double;

    { Axes and grid }
    AxisColor: TDEColor;
    GridColor: TDEColor;
    ZeroLineColor: TDEColor;
    AxisLineWidth: Double;
    GridLineWidth: Double;
    TickLength: Double;
    ShowZeroLine: Boolean;

    { Legend }
    LegendBackground: TDEColor;
    LegendFrame: TDEColor;
    LegendFrameWidth: Double;

    { Series palette; index wraps around automatically. }
    Palette: TArrayTDEColor;

    constructor Create; virtual;
    procedure Assign(Source: TChartTheme); virtual;

    { Palette access with wrap-around; always returns an opaque colour. }
    property Colors[Index: Integer]: TDEColor read GetPalette;
    property PaletteCount: Integer read GetPaletteCount;

    { Ready-to-use presets. The caller owns the returned instance. }
    class function Light: TChartTheme; static;
    class function Dark: TChartTheme; static;
    class function Blueprint: TChartTheme; static;
    class function Paper: TChartTheme; static;
    { Dark dashboard language taken from Z.Learn.DemoKit: near-black chart
      surface, a slightly lighter plot panel, steel-blue grid and the four
      demo accent colours as the first palette entries. }
    class function Learn: TChartTheme; static;
    { Warm cream paper for a printed deck, a grey scale that survives a black
      and white printer, and a deep sea board for a night session. }
    class function Warm: TChartTheme; static;
    class function Mono: TChartTheme; static;
    class function Ocean: TChartTheme; static;
    { Six more skins for the same board: a light neutral for a word document,
      a bright pastel for marketing slides, a deep forest for a projector, a
      dusk purple for a keynote where the slides before and after are dark, a
      deep violet cover and a pale green that stays readable on a long table. }
    class function Slate: TChartTheme; static;
    class function Candy: TChartTheme; static;
    class function Forest: TChartTheme; static;
    class function Sunset: TChartTheme; static;
    { Two more skins for the same board: a deep violet with a gold accent for a
      cover slide, and a pale green that keeps a long table readable without
      turning into paper white. }
    class function Plum: TChartTheme; static;
    class function Mint: TChartTheme; static;
    class function Preset(const AName: SystemString): TChartTheme; static;
  end;

  TChartStackBucket = record
    GroupName: SystemString;
    Positive: array of Double;
    Negative: array of Double;
    Total: array of Double;
  end;

  { Accumulates stacked values row by row. Positive and negative contributions
    are accumulated separately, which is the standard behaviour of stacked bar
    and stacked area charts. Row identity is the table row index; series that
    are stacked together are therefore expected to share the same row grid. }
  TChartStackAccumulator = class(TCore_Object_Intermediate)
  private
    FBuckets: array of TChartStackBucket;
    FRowCount: Integer;
    function IndexOfGroup(const GroupName: SystemString): Integer;
    function EnsureBucket(const GroupName: SystemString): Integer;
    procedure EnsureRows(Index, Count: Integer);
  public
    procedure Reset(const ARowCount: Integer);
    { Returns the running base that the given value should be stacked on. }
    function BaseOf(const GroupName: SystemString; const Row: Integer; const Value: Double): Double;
    { Adds a value to the running total of the given group. }
    procedure Add(const GroupName: SystemString; const Row: Integer; const Value: Double);
    { Row totals for the percentage families. The chart fills them in a pass of
      its own before drawing, because a 100% stack cannot know the height of its
      row before every sibling series has reported its value. }
    procedure ResetTotals;
    procedure AddTotal(const GroupName: SystemString; const Row: Integer; const Value: Double);
    function TotalOf(const GroupName: SystemString; const Row: Integer): Double;
    property RowCount: Integer read FRowCount;
  end;

  { Snapshot of the geometry produced by the last Render call. Kept for
    diagnostics and for automated tests that need to assert layout. }
  TChartLayoutInfo = record
    ChartRect: TRectV2;
    TitleRect: TRectV2;
    SubtitleRect: TRectV2;
    PlotRect: TRectV2;
    LegendRect: TRectV2;
    XAxisRect: TRectV2;
    YAxisRect: TRectV2;
    FooterRect: TRectV2;
  end;

{ ---------------------------------------------------------------------------- }
{ Colour helpers                                                               }
{ ---------------------------------------------------------------------------- }

function ChartColor(const R, G, B: Double; const A: Double = 1.0): TDEColor; overload;
function ChartColorAlpha(const C: TDEColor; const A: Double): TDEColor;
{ Readable text colour for a coloured fill: dark on light fills, near white on
  dark fills, Preferred in the mid range. }
function ChartContrastColor(const Background, Preferred: TDEColor): TDEColor;
function ChartColorHex(const S: SystemString): TDEColor;
function ChartColorToHex(const C: TDEColor): SystemString;
function ChartColorMix(const A, B: TDEColor; const T: Double): TDEColor;
function ChartColorLighten(const C: TDEColor; const T: Double): TDEColor;
function ChartColorDarken(const C: TDEColor; const T: Double): TDEColor;

{ ---------------------------------------------------------------------------- }
{ Parameter parsing                                                            }
{ ---------------------------------------------------------------------------- }

function ChartTryStrToFloat(const S: SystemString; out V: Double): Boolean;
function ChartStrToFloatDef(const S: SystemString; const Default: Double): Double;
function ChartStrToIntDef(const S: SystemString; const Default: Integer): Integer;
function ChartStrToBoolDef(const S: SystemString; const Default: Boolean): Boolean;
function ChartStrToColorDef(const S: SystemString; const Default: TDEColor): TDEColor;
function ChartStrToMarkerDef(const S: SystemString; const Default: TChartMarkerStyle): TChartMarkerStyle;

{ Splits 'a=1;b=2;c' into name/value pairs. Names and values are trimmed. }
procedure ChartSplitParams(const S: SystemString; out Names, Values: TChartStringArray);

{ ---------------------------------------------------------------------------- }
{ Number formatting                                                            }
{ ---------------------------------------------------------------------------- }

function ChartBoolText(const B: Boolean): SystemString;
function ChartFormatSettings: TFormatSettings;
function ChartFormatNumber(const V: Double; const Decimals: Integer): SystemString;
{ Formats a tick value using the tick step to choose a sensible precision. }
function ChartFormatTick(const V, Step: Double; const ExplicitFormat: SystemString): SystemString;
function ChartTrimFloatText(const S: SystemString): SystemString;

{ ---------------------------------------------------------------------------- }
{ Geometry helpers                                                             }
{ ---------------------------------------------------------------------------- }

function ChartRect(const Left, Top, Right, Bottom: Double): TRectV2;
function ChartRectWidth(const R: TRectV2): Double;
function ChartRectHeight(const R: TRectV2): Double;
function ChartRectIsEmpty(const R: TRectV2): Boolean;
function ChartRectCentrePoint(const R: TRectV2): TVec2;
function ChartRectDeflate(const R: TRectV2; const D: Double): TRectV2;
function ChartRectInflate(const R: TRectV2; const D: Double): TRectV2;
function ChartRectIntersect(const A, B: TRectV2): TRectV2;
function ChartRectContains(const R: TRectV2; const P: TVec2): Boolean;
function ChartRectContainsRect(const Outer, Inner: TRectV2): Boolean;
function ChartVec(const X, Y: Double): TVec2;
function ChartPointInRect(const P: TVec2; const R: TRectV2): Boolean;

{ ---------------------------------------------------------------------------- }
{ Text file loading                                                            }
{ ---------------------------------------------------------------------------- }

{ Decodes bytes that came from a chart source file.

  One policy for the whole library: valid UTF-8 is decoded as UTF-8, anything
  else falls back to the system code page. A caller strips the BOM before it
  gets here, so line 1 always starts at the first content byte.

  This exists because the obvious implementation - TStringList.LoadFromFile -
  decodes with the system code page. On a Chinese Windows a UTF-8 CSV whose
  header reads 季度 arrives as 瀛ｅ害, every series column fails to match, and
  the failure is silent: the table loads, it is just full of the wrong names. }
function ChartDecodeTextBytes(const Data: TBytes): SystemString;

{ Reads a chart data or document file into Text. Returns False when the file
  cannot be opened. See ChartDecodeTextBytes for the encoding rule. }
function ChartLoadTextFile(const FileName: SystemString;
  out Text: SystemString): Boolean;

implementation

function ChartDecodeTextBytes(const Data: TBytes): SystemString;
var
  Utf8: Boolean;
begin
  Result := '';
  if Length(Data) = 0 then
    Exit;
  Utf8 := IsValidUTF8Bytes(Data);
{$IFDEF FPC}
  { FPC keeps the bytes verbatim and tags the string as UTF-8. Copying into an
    AnsiString without the tag would decode the bytes as CP936 later on. }
  SetLength(Result, Length(Data));
  Move(Data[0], Result[1], Length(Data));
  if Utf8 then
    SetCodePage(RawByteString(Result), CP_UTF8, False);
{$ELSE}
  if Utf8 then
    Result := TEncoding.UTF8.GetString(Data)
  else
    Result := TEncoding.Default.GetString(Data);
{$ENDIF}
end;

function ChartLoadTextFile(const FileName: SystemString;
  out Text: SystemString): Boolean;
var
  FS: TFileStream;
  Data: TBytes;
  Size: Integer;
begin
  Text := '';
  Result := False;
  if not FileExists(FileName) then
    Exit;
  FS := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
  try
    Size := FS.Size;
    SetLength(Data, Size);
    if Size > 0 then
      FS.ReadBuffer(Data[0], Size);
  finally
    FS.Free;
  end;
  { A UTF-8 BOM is a byte order mark, not content: strip it so both compilers
    agree on where line 1 starts. }
  if (Size >= 3) and (Data[0] = $EF) and (Data[1] = $BB) and (Data[2] = $BF) then
    Data := Copy(Data, 3, Size - 3);
  Text := ChartDecodeTextBytes(Data);
  Result := True;
end;

{ ---------------------------------------------------------------------------- }
{ TChartRange                                                                  }
{ ---------------------------------------------------------------------------- }

procedure TChartRange.Reset;
begin
  Valid := False;
  MinValue := 0;
  MaxValue := 0;
end;

procedure TChartRange.Include(const V: Double);
begin
  if Math.IsNan(V) or Math.IsInfinite(V) then
    Exit;
  if not Valid then
  begin
    Valid := True;
    MinValue := V;
    MaxValue := V;
  end
  else
  begin
    if V < MinValue then
      MinValue := V;
    if V > MaxValue then
      MaxValue := V;
  end;
end;

procedure TChartRange.IncludeRange(const R: TChartRange);
begin
  if not R.Valid then
    Exit;
  Include(R.MinValue);
  Include(R.MaxValue);
end;

procedure TChartRange.Expand(const Factor: Double);
var
  Delta: Double;
begin
  if not Valid then
    Exit;
  Delta := Span * Factor;
  if Delta < ChartEpsilon then
    Delta := Math.Max(1.0, Abs(MaxValue) * 0.01);
  MinValue := MinValue - Delta;
  MaxValue := MaxValue + Delta;
end;

procedure TChartRange.Normalize;
var
  T: Double;
begin
  if not Valid then
    Exit;
  if MinValue > MaxValue then
  begin
    T := MinValue;
    MinValue := MaxValue;
    MaxValue := T;
  end;
end;

function TChartRange.Span: Double;
begin
  if Valid then
    Result := MaxValue - MinValue
  else
    Result := 0;
end;

function TChartRange.IsEmpty: Boolean;
begin
  Result := (not Valid) or (Abs(Span) < ChartEpsilon);
end;

function TChartRange.Clamp(const V: Double): Double;
begin
  if not Valid then
    Exit(V);
  if V < MinValue then
    Result := MinValue
  else if V > MaxValue then
    Result := MaxValue
  else
    Result := V;
end;

{ ---------------------------------------------------------------------------- }
{ TChartTheme                                                                  }
{ ---------------------------------------------------------------------------- }

constructor TChartTheme.Create;
begin
  inherited Create;
  Name := 'light';
  ChartBackground := ChartColor(1.00, 1.00, 1.00, 1.0);
  PlotBackground := ChartColor(1.00, 1.00, 1.00, 1.0);
  FrameColor := ChartColor(0.80, 0.83, 0.87, 1.0);
  FrameWidth := 1.0;

  TextColor := ChartColor(0.12, 0.14, 0.18, 1.0);
  TitleColor := ChartColor(0.06, 0.08, 0.11, 1.0);
  SubtitleColor := ChartColor(0.36, 0.40, 0.46, 1.0);
  AxisTitleColor := ChartColor(0.20, 0.23, 0.28, 1.0);
  TickLabelColor := ChartColor(0.28, 0.31, 0.36, 1.0);
  FontSize := 12.0;
  TitleFontSize := 20.0;
  SubtitleFontSize := 12.0;
  AxisTitleFontSize := 13.0;
  TickFontSize := 11.0;
  LegendFontSize := 11.0;

  AxisColor := ChartColor(0.36, 0.40, 0.46, 1.0);
  GridColor := ChartColor(0.88, 0.90, 0.93, 1.0);
  ZeroLineColor := ChartColor(0.62, 0.66, 0.72, 1.0);
  AxisLineWidth := 1.2;
  GridLineWidth := 1.0;
  TickLength := 4.0;
  ShowZeroLine := True;

  LegendBackground := ChartColor(1.0, 1.0, 1.0, 0.92);
  LegendFrame := ChartColor(0.80, 0.83, 0.87, 1.0);
  LegendFrameWidth := 1.0;

  { Tableau-10 inspired palette, tuned for white surfaces. }
  SetLength(Palette, 12);
  Palette[0] := ChartColorHex('#4E79A7');
  Palette[1] := ChartColorHex('#F28E2B');
  Palette[2] := ChartColorHex('#E15759');
  Palette[3] := ChartColorHex('#76B7B2');
  Palette[4] := ChartColorHex('#59A14F');
  Palette[5] := ChartColorHex('#EDC948');
  Palette[6] := ChartColorHex('#B07AA1');
  Palette[7] := ChartColorHex('#FF9DA7');
  Palette[8] := ChartColorHex('#9C755F');
  Palette[9] := ChartColorHex('#BAB0AC');
  Palette[10] := ChartColorHex('#2F5D8A');
  Palette[11] := ChartColorHex('#7F3C8D');
end;

procedure TChartTheme.Assign(Source: TChartTheme);
begin
  if Source = nil then
    Exit;
  Name := Source.Name;
  ChartBackground := Source.ChartBackground;
  PlotBackground := Source.PlotBackground;
  FrameColor := Source.FrameColor;
  FrameWidth := Source.FrameWidth;
  TextColor := Source.TextColor;
  TitleColor := Source.TitleColor;
  SubtitleColor := Source.SubtitleColor;
  AxisTitleColor := Source.AxisTitleColor;
  TickLabelColor := Source.TickLabelColor;
  FontSize := Source.FontSize;
  TitleFontSize := Source.TitleFontSize;
  SubtitleFontSize := Source.SubtitleFontSize;
  AxisTitleFontSize := Source.AxisTitleFontSize;
  TickFontSize := Source.TickFontSize;
  LegendFontSize := Source.LegendFontSize;
  AxisColor := Source.AxisColor;
  GridColor := Source.GridColor;
  ZeroLineColor := Source.ZeroLineColor;
  AxisLineWidth := Source.AxisLineWidth;
  GridLineWidth := Source.GridLineWidth;
  TickLength := Source.TickLength;
  ShowZeroLine := Source.ShowZeroLine;
  LegendBackground := Source.LegendBackground;
  LegendFrame := Source.LegendFrame;
  LegendFrameWidth := Source.LegendFrameWidth;
  Palette := Copy(Source.Palette, 0, Length(Source.Palette));
end;

function TChartTheme.GetPalette(Index: Integer): TDEColor;
begin
  if Length(Palette) = 0 then
    Exit(ChartColor(0.30, 0.45, 0.70, 1.0));
  Result := Palette[Index mod Length(Palette)];
end;

function TChartTheme.GetPaletteCount: Integer;
begin
  Result := Length(Palette);
end;

class function TChartTheme.Light: TChartTheme;
begin
  Result := TChartTheme.Create;
end;

class function TChartTheme.Dark: TChartTheme;
begin
  Result := TChartTheme.Create;
  Result.Name := 'dark';
  Result.ChartBackground := ChartColorHex('#15181D');
  Result.PlotBackground := ChartColorHex('#1C2027');
  Result.FrameColor := ChartColorHex('#3A414C');
  Result.TextColor := ChartColorHex('#E8ECF2');
  Result.TitleColor := ChartColorHex('#F7F9FC');
  Result.SubtitleColor := ChartColorHex('#A7B0BE');
  Result.AxisTitleColor := ChartColorHex('#D5DCE6');
  Result.TickLabelColor := ChartColorHex('#AFB8C6');
  Result.AxisColor := ChartColorHex('#8A94A3');
  Result.GridColor := ChartColorHex('#2E353F');
  Result.ZeroLineColor := ChartColorHex('#4D5765');
  Result.LegendBackground := ChartColor(0.09, 0.10, 0.12, 0.92);
  Result.LegendFrame := ChartColorHex('#3A414C');
  Result.Palette[0] := ChartColorHex('#6BA6E8');
  Result.Palette[1] := ChartColorHex('#F6A04D');
  Result.Palette[2] := ChartColorHex('#E86A6C');
  Result.Palette[3] := ChartColorHex('#63C7C1');
  Result.Palette[4] := ChartColorHex('#7BC86C');
  Result.Palette[5] := ChartColorHex('#F2D06B');
  Result.Palette[6] := ChartColorHex('#C08FD1');
  Result.Palette[7] := ChartColorHex('#FFA7B3');
  Result.Palette[8] := ChartColorHex('#B8917C');
  Result.Palette[9] := ChartColorHex('#C3C7CE');
  Result.Palette[10] := ChartColorHex('#4E8BC4');
  Result.Palette[11] := ChartColorHex('#A56BB5');
end;

class function TChartTheme.Blueprint: TChartTheme;
begin
  Result := TChartTheme.Dark;
  Result.Name := 'blueprint';
  Result.ChartBackground := ChartColorHex('#0B2239');
  Result.PlotBackground := ChartColorHex('#0F2D49');
  Result.FrameColor := ChartColorHex('#2A527A');
  Result.TextColor := ChartColorHex('#D8E9FA');
  Result.TitleColor := ChartColorHex('#EAF5FF');
  Result.SubtitleColor := ChartColorHex('#9FC3E3');
  Result.AxisTitleColor := ChartColorHex('#BFDCF6');
  Result.TickLabelColor := ChartColorHex('#A6C8E6');
  Result.AxisColor := ChartColorHex('#79A8D3');
  Result.GridColor := ChartColorHex('#1B4467');
  Result.ZeroLineColor := ChartColorHex('#2F628F');
  Result.LegendBackground := ChartColor(0.04, 0.14, 0.24, 0.94);
  Result.LegendFrame := ChartColorHex('#2A527A');
  Result.Palette[0] := ChartColorHex('#67C1FF');
  Result.Palette[1] := ChartColorHex('#FFB454');
  Result.Palette[2] := ChartColorHex('#FF7A7A');
  Result.Palette[3] := ChartColorHex('#5FE0D0');
  Result.Palette[4] := ChartColorHex('#8BE38B');
  Result.Palette[5] := ChartColorHex('#FFE066');
  Result.Palette[6] := ChartColorHex('#C9A0FF');
  Result.Palette[7] := ChartColorHex('#FFA3C7');
  Result.Palette[8] := ChartColorHex('#D2B49C');
  Result.Palette[9] := ChartColorHex('#A9B8C9');
  Result.Palette[10] := ChartColorHex('#3E9BE0');
  Result.Palette[11] := ChartColorHex('#B07CE0');
end;

class function TChartTheme.Paper: TChartTheme;
begin
  Result := TChartTheme.Create;
  Result.Name := 'paper';
  Result.ChartBackground := ChartColorHex('#FBF9F4');
  Result.PlotBackground := ChartColorHex('#FFFDF8');
  Result.FrameColor := ChartColorHex('#D8D0C0');
  Result.TextColor := ChartColorHex('#2B2A26');
  Result.TitleColor := ChartColorHex('#14130F');
  Result.SubtitleColor := ChartColorHex('#5A574E');
  Result.AxisTitleColor := ChartColorHex('#3A3831');
  Result.TickLabelColor := ChartColorHex('#55524A');
  Result.AxisColor := ChartColorHex('#6E6A5E');
  Result.GridColor := ChartColorHex('#E7E1D4');
  Result.ZeroLineColor := ChartColorHex('#BDB5A3');
  Result.LegendBackground := ChartColor(1.0, 0.99, 0.96, 0.94);
  Result.LegendFrame := ChartColorHex('#D8D0C0');
  Result.Palette[0] := ChartColorHex('#3E5C76');
  Result.Palette[1] := ChartColorHex('#C97B3C');
  Result.Palette[2] := ChartColorHex('#A94442');
  Result.Palette[3] := ChartColorHex('#4F8A80');
  Result.Palette[4] := ChartColorHex('#5F7D3F');
  Result.Palette[5] := ChartColorHex('#C9A227');
  Result.Palette[6] := ChartColorHex('#7D5A8C');
  Result.Palette[7] := ChartColorHex('#C77F8C');
  Result.Palette[8] := ChartColorHex('#7A6350');
  Result.Palette[9] := ChartColorHex('#9A958A');
  Result.Palette[10] := ChartColorHex('#2C4356');
  Result.Palette[11] := ChartColorHex('#6B456F');
end;

class function TChartTheme.Warm: TChartTheme;
begin
  Result := TChartTheme.Create;
  Result.Name := 'warm';
  Result.ChartBackground := ChartColorHex('#FFF7EE');
  Result.PlotBackground := ChartColorHex('#FFFCF7');
  Result.FrameColor := ChartColorHex('#E0CBB4');
  Result.FrameWidth := 1.0;
  Result.TextColor := ChartColorHex('#3A2B20');
  Result.TitleColor := ChartColorHex('#241812');
  Result.SubtitleColor := ChartColorHex('#6E5645');
  Result.AxisTitleColor := ChartColorHex('#4A382A');
  Result.TickLabelColor := ChartColorHex('#6B5442');
  Result.AxisColor := ChartColorHex('#8C6F57');
  Result.GridColor := ChartColorHex('#EFE0D0');
  Result.ZeroLineColor := ChartColorHex('#C4A88C');
  Result.LegendBackground := ChartColor(1.0, 0.98, 0.95, 0.94);
  Result.LegendFrame := ChartColorHex('#E0CBB4');
  Result.Palette[0] := ChartColorHex('#D9731F');
  Result.Palette[1] := ChartColorHex('#B03A2E');
  Result.Palette[2] := ChartColorHex('#7F5539');
  Result.Palette[3] := ChartColorHex('#C99A3B');
  Result.Palette[4] := ChartColorHex('#5C7A4E');
  Result.Palette[5] := ChartColorHex('#9E5E4B');
  Result.Palette[6] := ChartColorHex('#8A5A7C');
  Result.Palette[7] := ChartColorHex('#3F6E6B');
  Result.Palette[8] := ChartColorHex('#E0A878');
  Result.Palette[9] := ChartColorHex('#6B4A35');
  Result.Palette[10] := ChartColorHex('#A0522D');
  Result.Palette[11] := ChartColorHex('#D9B08C');
end;

class function TChartTheme.Mono: TChartTheme;
begin
  { One hue, twelve steps of lightness: the chart must survive a black and
    white printer, so no palette entry may depend on colour to be told apart. }
  Result := TChartTheme.Create;
  Result.Name := 'mono';
  Result.ChartBackground := ChartColorHex('#FFFFFF');
  Result.PlotBackground := ChartColorHex('#FFFFFF');
  Result.FrameColor := ChartColorHex('#BBBBBB');
  Result.FrameWidth := 1.0;
  Result.TextColor := ChartColorHex('#1A1A1A');
  Result.TitleColor := ChartColorHex('#000000');
  Result.SubtitleColor := ChartColorHex('#555555');
  Result.AxisTitleColor := ChartColorHex('#222222');
  Result.TickLabelColor := ChartColorHex('#444444');
  Result.AxisColor := ChartColorHex('#333333');
  Result.GridColor := ChartColorHex('#DDDDDD');
  Result.ZeroLineColor := ChartColorHex('#888888');
  Result.LegendBackground := ChartColor(1.0, 1.0, 1.0, 0.95);
  Result.LegendFrame := ChartColorHex('#BBBBBB');
  Result.Palette[0] := ChartColorHex('#1F1F1F');
  Result.Palette[1] := ChartColorHex('#4D4D4D');
  Result.Palette[2] := ChartColorHex('#7A7A7A');
  Result.Palette[3] := ChartColorHex('#A6A6A6');
  Result.Palette[4] := ChartColorHex('#2E2E2E');
  Result.Palette[5] := ChartColorHex('#616161');
  Result.Palette[6] := ChartColorHex('#8F8F8F');
  Result.Palette[7] := ChartColorHex('#404040');
  Result.Palette[8] := ChartColorHex('#D0D0D0');
  Result.Palette[9] := ChartColorHex('#737373');
  Result.Palette[10] := ChartColorHex('#B5B5B5');
  Result.Palette[11] := ChartColorHex('#5A5A5A');
end;

class function TChartTheme.Ocean: TChartTheme;
begin
  Result := TChartTheme.Create;
  Result.Name := 'ocean';
  Result.ChartBackground := ChartColorHex('#04141C');
  Result.PlotBackground := ChartColorHex('#08222C');
  Result.FrameColor := ChartColorHex('#1E4A57');
  Result.FrameWidth := 1.0;
  Result.TextColor := ChartColorHex('#E3F4F8');
  Result.TitleColor := ChartColorHex('#F2FCFE');
  Result.SubtitleColor := ChartColorHex('#7FA8B4');
  Result.AxisTitleColor := ChartColorHex('#D6EDF3');
  Result.TickLabelColor := ChartColorHex('#8FB6C0');
  Result.AxisColor := ChartColorHex('#2E6572');
  Result.GridColor := ChartColorHex('#123641');
  Result.ZeroLineColor := ChartColorHex('#3F7C8A');
  Result.LegendBackground := ChartColor(0.03, 0.13, 0.17, 0.94);
  Result.LegendFrame := ChartColorHex('#1E4A57');
  Result.Palette[0] := ChartColorHex('#39C0D4');
  Result.Palette[1] := ChartColorHex('#F4A259');
  Result.Palette[2] := ChartColorHex('#7CD992');
  Result.Palette[3] := ChartColorHex('#E86A6A');
  Result.Palette[4] := ChartColorHex('#8FB8F2');
  Result.Palette[5] := ChartColorHex('#C9A0E8');
  Result.Palette[6] := ChartColorHex('#F2D06B');
  Result.Palette[7] := ChartColorHex('#6EE0C4');
  Result.Palette[8] := ChartColorHex('#4A9FB5');
  Result.Palette[9] := ChartColorHex('#D98C5F');
  Result.Palette[10] := ChartColorHex('#A9D3E0');
  Result.Palette[11] := ChartColorHex('#2F6B78');
end;

class function TChartTheme.Slate: TChartTheme;
begin
  { A neutral document skin: the grey-blue that a Word page and a printed report
    both accept, with a cool palette that does not look tinted on screen. }
  Result := TChartTheme.Create;
  Result.Name := 'slate';
  Result.ChartBackground := ChartColorHex('#F4F6F9');
  Result.PlotBackground := ChartColorHex('#FFFFFF');
  Result.FrameColor := ChartColorHex('#D3DAE3');
  Result.FrameWidth := 1.0;
  Result.TextColor := ChartColorHex('#26313D');
  Result.TitleColor := ChartColorHex('#16202A');
  Result.SubtitleColor := ChartColorHex('#5B6B7B');
  Result.AxisTitleColor := ChartColorHex('#3A4754');
  Result.TickLabelColor := ChartColorHex('#5F6E7D');
  Result.AxisColor := ChartColorHex('#95A3B3');
  Result.GridColor := ChartColorHex('#E6EBF0');
  Result.ZeroLineColor := ChartColorHex('#B4C0CC');
  Result.LegendBackground := ChartColor(1.0, 1.0, 1.0, 0.94);
  Result.LegendFrame := ChartColorHex('#D3DAE3');
  Result.Palette[0] := ChartColorHex('#3D7EB8');
  Result.Palette[1] := ChartColorHex('#E8794A');
  Result.Palette[2] := ChartColorHex('#5AA37A');
  Result.Palette[3] := ChartColorHex('#8B6BB1');
  Result.Palette[4] := ChartColorHex('#D9B23C');
  Result.Palette[5] := ChartColorHex('#4FA6A6');
  Result.Palette[6] := ChartColorHex('#C05C7E');
  Result.Palette[7] := ChartColorHex('#6C7FA8');
  Result.Palette[8] := ChartColorHex('#95C46A');
  Result.Palette[9] := ChartColorHex('#B2703F');
  Result.Palette[10] := ChartColorHex('#4A90C2');
  Result.Palette[11] := ChartColorHex('#9AA7B6');
end;

class function TChartTheme.Candy: TChartTheme;
begin
  { A marketing skin: near-white rose paper and saturated pastels that still
    clear a contrast check against the surface, so the slide reads at a glance
    without turning into confetti. }
  Result := TChartTheme.Create;
  Result.Name := 'candy';
  Result.ChartBackground := ChartColorHex('#FFF5FA');
  Result.PlotBackground := ChartColorHex('#FFFFFF');
  Result.FrameColor := ChartColorHex('#F3CBDD');
  Result.FrameWidth := 1.0;
  Result.TextColor := ChartColorHex('#39232E');
  Result.TitleColor := ChartColorHex('#2A1520');
  Result.SubtitleColor := ChartColorHex('#7A5568');
  Result.AxisTitleColor := ChartColorHex('#553444');
  Result.TickLabelColor := ChartColorHex('#7C5C6C');
  Result.AxisColor := ChartColorHex('#C7909F');
  Result.GridColor := ChartColorHex('#FBE7F1');
  Result.ZeroLineColor := ChartColorHex('#E3AEC3');
  Result.LegendBackground := ChartColor(1.0, 0.98, 0.99, 0.95);
  Result.LegendFrame := ChartColorHex('#F3CBDD');
  Result.Palette[0] := ChartColorHex('#F2568C');
  Result.Palette[1] := ChartColorHex('#FF9E3D');
  Result.Palette[2] := ChartColorHex('#38C1B0');
  Result.Palette[3] := ChartColorHex('#7A5CF0');
  Result.Palette[4] := ChartColorHex('#F7C531');
  Result.Palette[5] := ChartColorHex('#4FB0E3');
  Result.Palette[6] := ChartColorHex('#E45CC0');
  Result.Palette[7] := ChartColorHex('#62C46B');
  Result.Palette[8] := ChartColorHex('#FF7B6B');
  Result.Palette[9] := ChartColorHex('#A06BE0');
  Result.Palette[10] := ChartColorHex('#F2A9C4');
  Result.Palette[11] := ChartColorHex('#3FA9A0');
end;

class function TChartTheme.Forest: TChartTheme;
begin
  { A deep green board: the projector variant of the ocean idea, where the
    surrounding slides are forest photographs and a blue chart would fight them. }
  Result := TChartTheme.Create;
  Result.Name := 'forest';
  Result.ChartBackground := ChartColorHex('#0C1B14');
  Result.PlotBackground := ChartColorHex('#12261C');
  Result.FrameColor := ChartColorHex('#2C4A38');
  Result.FrameWidth := 1.0;
  Result.TextColor := ChartColorHex('#E6F2E9');
  Result.TitleColor := ChartColorHex('#F3FBF5');
  Result.SubtitleColor := ChartColorHex('#8FB29C');
  Result.AxisTitleColor := ChartColorHex('#D2E7D8');
  Result.TickLabelColor := ChartColorHex('#93B8A1');
  Result.AxisColor := ChartColorHex('#3A6350');
  Result.GridColor := ChartColorHex('#1B3326');
  Result.ZeroLineColor := ChartColorHex('#4E7C62');
  Result.LegendBackground := ChartColor(0.06, 0.14, 0.10, 0.94);
  Result.LegendFrame := ChartColorHex('#2C4A38');
  Result.Palette[0] := ChartColorHex('#8FD14F');
  Result.Palette[1] := ChartColorHex('#F2B134');
  Result.Palette[2] := ChartColorHex('#5FD3B4');
  Result.Palette[3] := ChartColorHex('#E8695E');
  Result.Palette[4] := ChartColorHex('#B7E07A');
  Result.Palette[5] := ChartColorHex('#6FA8DC');
  Result.Palette[6] := ChartColorHex('#C9A227');
  Result.Palette[7] := ChartColorHex('#9BE3C4');
  Result.Palette[8] := ChartColorHex('#D98A4F');
  Result.Palette[9] := ChartColorHex('#6FBF73');
  Result.Palette[10] := ChartColorHex('#E4EFB0');
  Result.Palette[11] := ChartColorHex('#3E7A5C');
end;

class function TChartTheme.Sunset: TChartTheme;
begin
  { A dusk purple board with orange and pink: the "opening keynote" skin, dark
    enough to sit between black title slides without flashing white. }
  Result := TChartTheme.Create;
  Result.Name := 'sunset';
  Result.ChartBackground := ChartColorHex('#1B1220');
  Result.PlotBackground := ChartColorHex('#261A2E');
  Result.FrameColor := ChartColorHex('#4A2E4C');
  Result.FrameWidth := 1.0;
  Result.TextColor := ChartColorHex('#F3E8F0');
  Result.TitleColor := ChartColorHex('#FFF3FA');
  Result.SubtitleColor := ChartColorHex('#C29BB4');
  Result.AxisTitleColor := ChartColorHex('#EBD8E4');
  Result.TickLabelColor := ChartColorHex('#B894AB');
  Result.AxisColor := ChartColorHex('#5E3A5E');
  Result.GridColor := ChartColorHex('#33223A');
  Result.ZeroLineColor := ChartColorHex('#7A4E70');
  Result.LegendBackground := ChartColor(0.13, 0.08, 0.15, 0.94);
  Result.LegendFrame := ChartColorHex('#4A2E4C');
  Result.Palette[0] := ChartColorHex('#FF8A5B');
  Result.Palette[1] := ChartColorHex('#F4557E');
  Result.Palette[2] := ChartColorHex('#FFC45B');
  Result.Palette[3] := ChartColorHex('#9B7BE8');
  Result.Palette[4] := ChartColorHex('#54C9B8');
  Result.Palette[5] := ChartColorHex('#E86A9B');
  Result.Palette[6] := ChartColorHex('#F2A65A');
  Result.Palette[7] := ChartColorHex('#B78BE0');
  Result.Palette[8] := ChartColorHex('#FFD98A');
  Result.Palette[9] := ChartColorHex('#C8506E');
  Result.Palette[10] := ChartColorHex('#6FD3C3');
  Result.Palette[11] := ChartColorHex('#8A5C7E');
end;

class function TChartTheme.Plum: TChartTheme;
begin
  { A deep violet cover with a gold accent: dark enough for a title slide, warm
    enough that an amber bar still reads as the one highlighted number. }
  Result := TChartTheme.Create;
  Result.Name := 'plum';
  Result.ChartBackground := ChartColorHex('#1A1029');
  Result.PlotBackground := ChartColorHex('#241636');
  Result.FrameColor := ChartColorHex('#4B3468');
  Result.FrameWidth := 1.0;
  Result.TextColor := ChartColorHex('#F0E6FA');
  Result.TitleColor := ChartColorHex('#FCF4FF');
  Result.SubtitleColor := ChartColorHex('#B49BD0');
  Result.AxisTitleColor := ChartColorHex('#E2D4F2');
  Result.TickLabelColor := ChartColorHex('#A98FC6');
  Result.AxisColor := ChartColorHex('#5A3E7A');
  Result.GridColor := ChartColorHex('#2F1E45');
  Result.ZeroLineColor := ChartColorHex('#77569A');
  Result.LegendBackground := ChartColor(0.12, 0.07, 0.18, 0.94);
  Result.LegendFrame := ChartColorHex('#4B3468');
  Result.Palette[0] := ChartColorHex('#FFC75B');
  Result.Palette[1] := ChartColorHex('#B78BE8');
  Result.Palette[2] := ChartColorHex('#6FD6C8');
  Result.Palette[3] := ChartColorHex('#F0719A');
  Result.Palette[4] := ChartColorHex('#8FA9FF');
  Result.Palette[5] := ChartColorHex('#E8A05A');
  Result.Palette[6] := ChartColorHex('#D6B3FF');
  Result.Palette[7] := ChartColorHex('#5FC7BC');
  Result.Palette[8] := ChartColorHex('#FFE08A');
  Result.Palette[9] := ChartColorHex('#C25A85');
  Result.Palette[10] := ChartColorHex('#9C7BD0');
  Result.Palette[11] := ChartColorHex('#6A4A8A');
end;

class function TChartTheme.Mint: TChartTheme;
begin
  { A pale green board that keeps a long table readable: the plot is nearly
    white with a green cast, and the accents stay dark enough to print. }
  Result := TChartTheme.Create;
  Result.Name := 'mint';
  Result.ChartBackground := ChartColorHex('#F2FAF5');
  Result.PlotBackground := ChartColorHex('#FBFFFC');
  Result.FrameColor := ChartColorHex('#BFE0CD');
  Result.FrameWidth := 1.0;
  Result.TextColor := ChartColorHex('#1E3A2B');
  Result.TitleColor := ChartColorHex('#0F2A1D');
  Result.SubtitleColor := ChartColorHex('#5C8570');
  Result.AxisTitleColor := ChartColorHex('#2A4A38');
  Result.TickLabelColor := ChartColorHex('#4C6B5A');
  Result.AxisColor := ChartColorHex('#3D6B52');
  Result.GridColor := ChartColorHex('#DCEBE2');
  Result.ZeroLineColor := ChartColorHex('#8FBAA4');
  Result.LegendBackground := ChartColor(1.0, 1.0, 1.0, 0.95);
  Result.LegendFrame := ChartColorHex('#BFE0CD');
  Result.Palette[0] := ChartColorHex('#2E8B6A');
  Result.Palette[1] := ChartColorHex('#6B4EA8');
  Result.Palette[2] := ChartColorHex('#D9762E');
  Result.Palette[3] := ChartColorHex('#2F6FA8');
  Result.Palette[4] := ChartColorHex('#B8384E');
  Result.Palette[5] := ChartColorHex('#4C9A3E');
  Result.Palette[6] := ChartColorHex('#8A6B21');
  Result.Palette[7] := ChartColorHex('#2E8A8A');
  Result.Palette[8] := ChartColorHex('#7A5CB8');
  Result.Palette[9] := ChartColorHex('#C2582E');
  Result.Palette[10] := ChartColorHex('#3C7A5E');
  Result.Palette[11] := ChartColorHex('#5A4A78');
end;

class function TChartTheme.Learn: TChartTheme;
begin
  { Values are trimmed from Z.Learn.DemoKit so a chart embedded in a Learn
    demo panel matches its background, grid and accent colours exactly. }
  Result := TChartTheme.Create;
  Result.Name := 'learn';
  Result.ChartBackground := ChartColorHex('#0E121A');
  Result.PlotBackground := ChartColorHex('#151B27');
  Result.FrameColor := ChartColorHex('#2F394A');
  Result.FrameWidth := 1.0;
  Result.TextColor := ChartColorHex('#EBF0FA');
  Result.TitleColor := ChartColorHex('#EBF0FA');
  Result.SubtitleColor := ChartColorHex('#8997AD');
  Result.AxisTitleColor := ChartColorHex('#EBF0FA');
  Result.TickLabelColor := ChartColorHex('#8997AD');
  Result.TitleFontSize := 20.0;
  Result.SubtitleFontSize := 12.0;
  Result.AxisTitleFontSize := 12.0;
  Result.TickFontSize := 10.0;
  Result.LegendFontSize := 10.0;
  Result.AxisColor := ChartColorHex('#96A3B7');
  Result.GridColor := ChartColorHex('#2F394A');
  Result.ZeroLineColor := ChartColorHex('#57647A');
  Result.AxisLineWidth := 1.0;
  Result.GridLineWidth := 1.0;
  Result.LegendBackground := ChartColor(0.10, 0.13, 0.18, 0.94);
  Result.LegendFrame := ChartColorHex('#2F394A');
  Result.Palette[0] := ChartColorHex('#5FB4FF');
  Result.Palette[1] := ChartColorHex('#FFB04C');
  Result.Palette[2] := ChartColorHex('#56D7A0');
  Result.Palette[3] := ChartColorHex('#FF7080');
  Result.Palette[4] := ChartColorHex('#B48CFF');
  Result.Palette[5] := ChartColorHex('#4ED6E8');
  Result.Palette[6] := ChartColorHex('#F5D76E');
  Result.Palette[7] := ChartColorHex('#FF9EC4');
  Result.Palette[8] := ChartColorHex('#9BB7D4');
  Result.Palette[9] := ChartColorHex('#C7A17A');
  Result.Palette[10] := ChartColorHex('#7A8CA8');
  Result.Palette[11] := ChartColorHex('#D9E2F0');
end;

class function TChartTheme.Preset(const AName: SystemString): TChartTheme;
begin
  if SameText(AName, 'dark') then
    Result := TChartTheme.Dark
  else if SameText(AName, 'blueprint') then
    Result := TChartTheme.Blueprint
  else if SameText(AName, 'paper') then
    Result := TChartTheme.Paper
  else if SameText(AName, 'learn') or SameText(AName, 'dashboard') then
    Result := TChartTheme.Learn
  else if SameText(AName, 'warm') then
    Result := TChartTheme.Warm
  else if SameText(AName, 'mono') or SameText(AName, 'print') then
    Result := TChartTheme.Mono
  else if SameText(AName, 'ocean') or SameText(AName, 'night') then
    Result := TChartTheme.Ocean
  else if SameText(AName, 'slate') or SameText(AName, 'office') then
    Result := TChartTheme.Slate
  else if SameText(AName, 'candy') or SameText(AName, 'marketing') then
    Result := TChartTheme.Candy
  else if SameText(AName, 'forest') or SameText(AName, 'wood') then
    Result := TChartTheme.Forest
  else if SameText(AName, 'sunset') or SameText(AName, 'dusk') then
    Result := TChartTheme.Sunset
  else if SameText(AName, 'plum') or SameText(AName, 'violet') then
    Result := TChartTheme.Plum
  else if SameText(AName, 'mint') or SameText(AName, 'sage') then
    Result := TChartTheme.Mint
  else
    Result := TChartTheme.Light;
end;

{ ---------------------------------------------------------------------------- }
{ TChartStackAccumulator                                                      }
{ ---------------------------------------------------------------------------- }

function TChartStackAccumulator.IndexOfGroup(const GroupName: SystemString): Integer;
var
  i: Integer;
begin
  for i := 0 to High(FBuckets) do
    if SameText(FBuckets[i].GroupName, GroupName) then
      Exit(i);
  Result := -1;
end;

procedure TChartStackAccumulator.EnsureRows(Index, Count: Integer);
begin
  if Length(FBuckets[Index].Positive) < Count then
  begin
    SetLength(FBuckets[Index].Positive, Count);
    SetLength(FBuckets[Index].Negative, Count);
  end;
  if Length(FBuckets[Index].Total) < Count then
    SetLength(FBuckets[Index].Total, Count);
end;

function TChartStackAccumulator.EnsureBucket(const GroupName: SystemString): Integer;
var
  N: Integer;
begin
  Result := IndexOfGroup(GroupName);
  if Result >= 0 then
    Exit;
  N := Length(FBuckets);
  SetLength(FBuckets, N + 1);
  FBuckets[N].GroupName := GroupName;
  SetLength(FBuckets[N].Positive, FRowCount);
  SetLength(FBuckets[N].Negative, FRowCount);
  SetLength(FBuckets[N].Total, FRowCount);
  Result := N;
end;

procedure TChartStackAccumulator.Reset(const ARowCount: Integer);
var
  i: Integer;
begin
  FRowCount := Math.Max(0, ARowCount);
  for i := 0 to High(FBuckets) do
  begin
    SetLength(FBuckets[i].Positive, FRowCount);
    SetLength(FBuckets[i].Negative, FRowCount);
    SetLength(FBuckets[i].Total, FRowCount);
    if FRowCount > 0 then
    begin
      FillChar(FBuckets[i].Positive[0], FRowCount * SizeOf(Double), 0);
      FillChar(FBuckets[i].Negative[0], FRowCount * SizeOf(Double), 0);
      FillChar(FBuckets[i].Total[0], FRowCount * SizeOf(Double), 0);
    end;
  end;
end;

function TChartStackAccumulator.BaseOf(const GroupName: SystemString; const Row: Integer; const Value: Double): Double;
var
  Index: Integer;
begin
  Result := 0;
  if (Row < 0) or (Row >= FRowCount) then
    Exit;
  Index := IndexOfGroup(GroupName);
  if Index < 0 then
    Exit;
  if Length(FBuckets[Index].Positive) < FRowCount then
    Exit;
  if Value >= 0 then
    Result := FBuckets[Index].Positive[Row]
  else
    Result := FBuckets[Index].Negative[Row];
end;

procedure TChartStackAccumulator.Add(const GroupName: SystemString; const Row: Integer; const Value: Double);
var
  Index: Integer;
begin
  if (Row < 0) or (Row >= FRowCount) then
    Exit;
  if Math.IsNan(Value) or Math.IsInfinite(Value) then
    Exit;
  Index := EnsureBucket(GroupName);
  EnsureRows(Index, FRowCount);
  if Value >= 0 then
    FBuckets[Index].Positive[Row] := FBuckets[Index].Positive[Row] + Value
  else
    FBuckets[Index].Negative[Row] := FBuckets[Index].Negative[Row] + Value;
end;

procedure TChartStackAccumulator.ResetTotals;
var
  i: Integer;
begin
  for i := 0 to High(FBuckets) do
  begin
    SetLength(FBuckets[i].Total, FRowCount);
    if FRowCount > 0 then
      FillChar(FBuckets[i].Total[0], FRowCount * SizeOf(Double), 0);
  end;
end;

procedure TChartStackAccumulator.AddTotal(const GroupName: SystemString;
  const Row: Integer; const Value: Double);
var
  Index: Integer;
begin
  if (Row < 0) or (Row >= FRowCount) then
    Exit;
  if Math.IsNan(Value) or Math.IsInfinite(Value) then
    Exit;
  Index := EnsureBucket(GroupName);
  EnsureRows(Index, FRowCount);
  { The magnitude is what a percentage chart divides by: a mix of signs in one
    row would otherwise cancel and shrink every segment of it. }
  FBuckets[Index].Total[Row] := FBuckets[Index].Total[Row] + Abs(Value);
end;

function TChartStackAccumulator.TotalOf(const GroupName: SystemString;
  const Row: Integer): Double;
var
  Index: Integer;
begin
  Result := 0;
  if (Row < 0) or (Row >= FRowCount) then
    Exit;
  Index := IndexOfGroup(GroupName);
  if Index < 0 then
    Exit;
  if Length(FBuckets[Index].Total) <= Row then
    Exit;
  Result := FBuckets[Index].Total[Row];
end;

{ ---------------------------------------------------------------------------- }
{ Colour helpers                                                               }
{ ---------------------------------------------------------------------------- }

function ChartColor(const R, G, B: Double; const A: Double = 1.0): TDEColor;
begin
  Result[0] := R;
  Result[1] := G;
  Result[2] := B;
  Result[3] := A;
end;

function ChartColorAlpha(const C: TDEColor; const A: Double): TDEColor;
begin
  Result := C;
  Result[3] := A;
end;

function ChartContrastColor(const Background, Preferred: TDEColor): TDEColor;
var
  Lum: Double;
begin
  { Perceived luminance (Rec.709 weights); text on a light fill needs to turn
    dark, on a dark fill it stays near white. }
  Lum := Background[0] * 0.2126 + Background[1] * 0.7152 + Background[2] * 0.0722;
  if Lum > 0.62 then
    Result := ChartColor(0.10, 0.11, 0.13, 1.0)
  else if Lum < 0.38 then
    Result := ChartColor(0.98, 0.98, 0.98, 1.0)
  else
    Result := Preferred;
end;

function ChartColorHex(const S: SystemString): TDEColor;
var
  T: SystemString;
  V: Integer;
  R, G, B, A: Integer;
begin
  Result := ChartColor(0, 0, 0, 1);
  T := Trim(S);
  if (T <> '') and (T[1] = '#') then
    Delete(T, 1, 1);
  if T = '' then
    Exit;

  if Length(T) = 3 then
  begin
    { #RGB shorthand: each nibble is doubled. }
    R := StrToIntDef('$' + T[1] + T[1], 0);
    G := StrToIntDef('$' + T[2] + T[2], 0);
    B := StrToIntDef('$' + T[3] + T[3], 0);
    Result := ChartColor(R / 255.0, G / 255.0, B / 255.0, 1.0);
    Exit;
  end;

  if Length(T) < 6 then
    Exit;

  V := StrToIntDef('$' + Copy(T, 1, 2), 0);
  R := V;
  V := StrToIntDef('$' + Copy(T, 3, 2), 0);
  G := V;
  V := StrToIntDef('$' + Copy(T, 5, 2), 0);
  B := V;

  if Length(T) >= 8 then
  begin
    V := StrToIntDef('$' + Copy(T, 7, 2), 255);
    A := V;
  end
  else
    A := 255;

  Result := ChartColor(R / 255.0, G / 255.0, B / 255.0, A / 255.0);
end;

function ChartColorToHex(const C: TDEColor): SystemString;
var
  R, G, B, A: Integer;
begin
  R := Round(EnsureRange(C[0], 0, 1) * 255);
  G := Round(EnsureRange(C[1], 0, 1) * 255);
  B := Round(EnsureRange(C[2], 0, 1) * 255);
  A := Round(EnsureRange(C[3], 0, 1) * 255);
  Result := Format('#%.2x%.2x%.2x%.2x', [R, G, B, A]);
end;

function ChartColorMix(const A, B: TDEColor; const T: Double): TDEColor;
var
  K: Double;
  i: Integer;
begin
  K := EnsureRange(T, 0, 1);
  for i := 0 to 3 do
    Result[i] := A[i] + (B[i] - A[i]) * K;
end;

function ChartColorLighten(const C: TDEColor; const T: Double): TDEColor;
begin
  Result := ChartColorMix(C, ChartColor(1, 1, 1, C[3]), T);
end;

function ChartColorDarken(const C: TDEColor; const T: Double): TDEColor;
begin
  Result := ChartColorMix(C, ChartColor(0, 0, 0, C[3]), T);
end;

{ ---------------------------------------------------------------------------- }
{ Parameter parsing                                                            }
{ ---------------------------------------------------------------------------- }

function ChartBoolText(const B: Boolean): SystemString;
begin
  if B then
    Result := 'true'
  else
    Result := 'false';
end;

function ChartFormatSettings: TFormatSettings;
begin
  { Both FPC and Delphi expose a global FormatSettings record. Copy it before
    overriding separators so the rest of the locale configuration is kept. }
  Result := FormatSettings;
  Result.DecimalSeparator := '.';
  Result.ThousandSeparator := ',';
end;

function ChartTryStrToFloat(const S: SystemString; out V: Double): Boolean;
var
  T: SystemString;
  FS: TFormatSettings;
begin
  V := 0;
  T := Trim(S);
  if T = '' then
    Exit(False);
  FS := ChartFormatSettings;
  if TryStrToFloat(T, V, FS) then
    Exit(True);
  { Accept a comma decimal separator when the value is not a CSV delimiter. }
  if (Pos(',', T) > 0) and (Pos('.', T) = 0) then
    T := StringReplace(T, ',', '.', [rfReplaceAll]);
  Result := TryStrToFloat(T, V, FS);
end;

function ChartStrToFloatDef(const S: SystemString; const Default: Double): Double;
begin
  if not ChartTryStrToFloat(S, Result) then
    Result := Default;
end;

function ChartStrToIntDef(const S: SystemString; const Default: Integer): Integer;
var
  D: Double;
begin
  if ChartTryStrToFloat(S, D) then
    Result := Round(D)
  else
    Result := Default;
end;

function ChartStrToBoolDef(const S: SystemString; const Default: Boolean): Boolean;
var
  T: SystemString;
begin
  T := Trim(S);
  if SameText(T, '1') or SameText(T, 'true') or SameText(T, 'yes') or
    SameText(T, 'on') then
    Exit(True);
  if SameText(T, '0') or SameText(T, 'false') or SameText(T, 'no') or
    SameText(T, 'off') then
    Exit(False);
  Result := Default;
end;

function ChartStrToColorDef(const S: SystemString; const Default: TDEColor): TDEColor;
var
  T: SystemString;
begin
  T := Trim(S);
  if T = '' then
    Exit(Default);
  Result := ChartColorHex(T);
end;

function ChartStrToMarkerDef(const S: SystemString; const Default: TChartMarkerStyle): TChartMarkerStyle;
var
  T: SystemString;
begin
  T := Trim(S);
  if SameText(T, 'none') then
    Exit(cmsNone);
  if SameText(T, 'circle') or SameText(T, 'o') then
    Exit(cmsCircle);
  if SameText(T, 'square') or SameText(T, 's') then
    Exit(cmsSquare);
  if SameText(T, 'diamond') or SameText(T, 'd') then
    Exit(cmsDiamond);
  if SameText(T, 'triangle') or SameText(T, 'triangleup') or SameText(T, '^') then
    Exit(cmsTriangleUp);
  if SameText(T, 'triangledown') or SameText(T, 'v') then
    Exit(cmsTriangleDown);
  if SameText(T, 'cross') or SameText(T, 'x') then
    Exit(cmsCross);
  if SameText(T, 'plus') or SameText(T, '+') then
    Exit(cmsPlus);
  if SameText(T, 'star') or SameText(T, '*') then
    Exit(cmsStar);
  Result := Default;
end;

procedure ChartSplitParams(const S: SystemString; out Names, Values: TChartStringArray);
var
  i, StartPos, P: Integer;
  Item, AName, AValue: SystemString;

  procedure Emit(const N, V: SystemString);
  begin
    if N = '' then
      Exit;
    SetLength(Names, Length(Names) + 1);
    SetLength(Values, Length(Values) + 1);
    Names[High(Names)] := N;
    Values[High(Values)] := V;
  end;

begin
  SetLength(Names, 0);
  SetLength(Values, 0);
  if Trim(S) = '' then
    Exit;

  { Manual scan: ';' is the pair separator, '=' splits name and value.
    Empty fields are skipped; quoted values are not supported by design. }
  StartPos := 1;
  for i := 1 to Length(S) + 1 do
    if (i > Length(S)) or (S[i] = ';') then
    begin
      Item := Trim(Copy(S, StartPos, i - StartPos));
      StartPos := i + 1;
      if Item = '' then
        Continue;
      P := Pos('=', Item);
      if P > 0 then
      begin
        AName := Trim(Copy(Item, 1, P - 1));
        AValue := Trim(Copy(Item, P + 1, MaxInt));
      end
      else
      begin
        { A bare token is accepted as "name=" with an empty value. }
        AName := Item;
        AValue := '';
      end;
      Emit(AName, AValue);
    end;
end;

{ ---------------------------------------------------------------------------- }
{ Number formatting                                                            }
{ ---------------------------------------------------------------------------- }

function ChartTrimFloatText(const S: SystemString): SystemString;
var
  T: SystemString;
begin
  T := S;
  if Pos('.', T) > 0 then
  begin
    while (T <> '') and (T[Length(T)] = '0') do
      Delete(T, Length(T), 1);
    if (T <> '') and (T[Length(T)] = '.') then
      Delete(T, Length(T), 1);
  end;
  if T = '-0' then
    T := '0';
  Result := T;
end;

function ChartFormatNumber(const V: Double; const Decimals: Integer): SystemString;
var
  Pattern: SystemString;
begin
  if Math.IsNan(V) or Math.IsInfinite(V) then
    Exit('n/a');
  if Abs(V) >= 1.0E7 then
    Exit(FormatFloat('0.000E+00', V, ChartFormatSettings));
  if (Abs(V) > 0) and (Abs(V) < 1.0E-4) then
    Exit(FormatFloat('0.000E+00', V, ChartFormatSettings));

  if Decimals <= 0 then
    Pattern := '0'
  else
    Pattern := '0.' + StringOfChar('0', Decimals);
  Result := FormatFloat(Pattern, V, ChartFormatSettings);
  if Decimals > 0 then
    Result := ChartTrimFloatText(Result);
end;

function ChartFormatTick(const V, Step: Double; const ExplicitFormat: SystemString): SystemString;
var
  Decimals: Integer;
  Value: Double;
  Scale: Double;
  D: Integer;
begin
  if ExplicitFormat <> '' then
    Exit(FormatFloat(ExplicitFormat, V, ChartFormatSettings));

  if Math.IsNan(V) or Math.IsInfinite(V) then
    Exit('n/a');

  { Choose the smallest number of decimals that represents the tick step
    exactly. Using -log10(step) is not enough: a 0.25 step needs two decimals
    even though its magnitude suggests one. }
  Decimals := 3;
  if Abs(Step) >= ChartEpsilon then
    for D := 0 to 8 do
    begin
      Scale := Power(10, D);
      if Abs(Round(Step * Scale) / Scale - Step) <= Abs(Step) * 1.0E-6 then
      begin
        Decimals := D;
        Break;
      end;
    end;

  Value := V;
  if Abs(Value) < ChartEpsilon then
    Value := 0;
  Result := ChartFormatNumber(Value, Decimals);
end;

{ ---------------------------------------------------------------------------- }
{ Geometry helpers                                                             }
{ ---------------------------------------------------------------------------- }

function ChartRect(const Left, Top, Right, Bottom: Double): TRectV2;
begin
  Result[0, 0] := Left;
  Result[0, 1] := Top;
  Result[1, 0] := Right;
  Result[1, 1] := Bottom;
end;

function ChartRectWidth(const R: TRectV2): Double;
begin
  Result := R[1, 0] - R[0, 0];
end;

function ChartRectHeight(const R: TRectV2): Double;
begin
  Result := R[1, 1] - R[0, 1];
end;

function ChartRectIsEmpty(const R: TRectV2): Boolean;
begin
  Result := (ChartRectWidth(R) <= ChartEpsilon) or (ChartRectHeight(R) <= ChartEpsilon);
end;

function ChartRectCentrePoint(const R: TRectV2): TVec2;
begin
  Result[0] := (R[0, 0] + R[1, 0]) * 0.5;
  Result[1] := (R[0, 1] + R[1, 1]) * 0.5;
end;

function ChartRectDeflate(const R: TRectV2; const D: Double): TRectV2;
begin
  Result := ChartRect(R[0, 0] + D, R[0, 1] + D, R[1, 0] - D, R[1, 1] - D);
end;

function ChartRectInflate(const R: TRectV2; const D: Double): TRectV2;
begin
  Result := ChartRect(R[0, 0] - D, R[0, 1] - D, R[1, 0] + D, R[1, 1] + D);
end;

function ChartRectIntersect(const A, B: TRectV2): TRectV2;
begin
  Result := ChartRect(Math.Max(A[0, 0], B[0, 0]), Math.Max(A[0, 1], B[0, 1]),
    Math.Min(A[1, 0], B[1, 0]), Math.Min(A[1, 1], B[1, 1]));
end;

function ChartPointInRect(const P: TVec2; const R: TRectV2): Boolean;
begin
  Result := (P[0] >= R[0, 0]) and (P[0] <= R[1, 0]) and
    (P[1] >= R[0, 1]) and (P[1] <= R[1, 1]);
end;

function ChartRectContains(const R: TRectV2; const P: TVec2): Boolean;
begin
  Result := ChartPointInRect(P, R);
end;

function ChartRectContainsRect(const Outer, Inner: TRectV2): Boolean;
begin
  Result := (Inner[0, 0] >= Outer[0, 0]) and (Inner[0, 1] >= Outer[0, 1]) and
    (Inner[1, 0] <= Outer[1, 0]) and (Inner[1, 1] <= Outer[1, 1]);
end;

function ChartVec(const X, Y: Double): TVec2;
begin
  Result[0] := X;
  Result[1] := Y;
end;

end.

