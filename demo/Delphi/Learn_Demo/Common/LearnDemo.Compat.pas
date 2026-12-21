unit LearnDemo.Compat;

{
  Compatibility facade for the legacy Learn chart language.

  The original Learn demos called Z.Learn.DemoKit with a TMRaster immediate
  surface.  The V migration keeps their layouts and wording, but every primitive
  must pass through Z.DrawEngine.  This unit exposes the old names while
  forwarding to LearnDemo.Kit, which targets TLearnCanvas.

  It is intentionally a thin facade: no chart geometry is duplicated here.
}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils,
  Z.MemoryRaster,
  LearnDemo.Canvas,
  LearnDemo.Kit;

function DemoBg: TRColor;
function DemoPanel: TRColor;
function DemoPanelAlt: TRColor;
function DemoGrid: TRColor;
function DemoAxis: TRColor;
function DemoText: TRColor;
function DemoMuted: TRColor;
function DemoAccentBlue: TRColor;
function DemoAccentAmber: TRColor;
function DemoAccentGreen: TRColor;
function DemoAccentRed: TRColor;

procedure DrawDemoHeader(const R: TLearnCanvas; const Title, ValueLine,
  SubLine: string; const Accent: TRColor);
procedure DrawPlotGrid(const R: TLearnCanvas; const X, Y, W, H: Integer;
  const Rows, Cols: Integer);
procedure DrawAxisLabels(const R: TLearnCanvas; const X, Y, W, H: Integer;
  const XMinText, XMaxText, YMinText, YMaxText: string);
procedure DrawWrappedText(const R: TLearnCanvas; const Text: string;
  const X: Double; var Y: Double; const Size, MaxChars: Integer;
  const Color: TRColor);
procedure DrawInfoPanel(const R: TLearnCanvas; const X, Y, W, H: Integer;
  const ValueLine, UseCases, Stack, Pitfalls: string; const Accent: TRColor);
procedure DrawKpiRow(const R: TLearnCanvas; const X, Y, W, H: Integer;
  const Captions, Values, Details: array of string; const Accent: TRColor);
procedure DrawDemoFooter(const R: TLearnCanvas; const Text: string);

function FmtNum(const V: Double; const Digits: Integer = 3): string;
function FmtPct(const V: Double; const Digits: Integer = 1): string;
function FmtMoney(const V: Double): string;
function FmtInt(const V: Integer): string;

implementation

function DemoBg: TRColor;
begin
  Result := VDemoBg;
end;

function DemoPanel: TRColor;
begin
  Result := VDemoPanel;
end;

function DemoPanelAlt: TRColor;
begin
  Result := VDemoPanelAlt;
end;

function DemoGrid: TRColor;
begin
  Result := VDemoGrid;
end;

function DemoAxis: TRColor;
begin
  Result := VDemoAxis;
end;

function DemoText: TRColor;
begin
  Result := VDemoText;
end;

function DemoMuted: TRColor;
begin
  Result := VDemoMuted;
end;

function DemoAccentBlue: TRColor;
begin
  Result := VDemoBlue;
end;

function DemoAccentAmber: TRColor;
begin
  Result := VDemoAmber;
end;

function DemoAccentGreen: TRColor;
begin
  Result := VDemoGreen;
end;

function DemoAccentRed: TRColor;
begin
  Result := VDemoRed;
end;

procedure DrawDemoHeader(const R: TLearnCanvas; const Title, ValueLine,
  SubLine: string; const Accent: TRColor);
begin
  DrawVDemoHeader(R, Title, ValueLine, SubLine, Accent);
end;

procedure DrawPlotGrid(const R: TLearnCanvas; const X, Y, W, H: Integer;
  const Rows, Cols: Integer);
begin
  DrawVPlotGrid(R, X, Y, W, H, Rows, Cols);
end;

procedure DrawAxisLabels(const R: TLearnCanvas; const X, Y, W, H: Integer;
  const XMinText, XMaxText, YMinText, YMaxText: string);
begin
  DrawVAxisLabels(R, X, Y, W, H, XMinText, XMaxText, YMinText, YMaxText);
end;

procedure DrawWrappedText(const R: TLearnCanvas; const Text: string;
  const X: Double; var Y: Double; const Size, MaxChars: Integer;
  const Color: TRColor);
begin
  DrawVWrappedText(R, Text, X, Y, Size, MaxChars, Color);
end;

procedure DrawInfoPanel(const R: TLearnCanvas; const X, Y, W, H: Integer;
  const ValueLine, UseCases, Stack, Pitfalls: string; const Accent: TRColor);
begin
  DrawVInfoPanel(R, X, Y, W, H, ValueLine, UseCases, Stack, Pitfalls, Accent);
end;

procedure DrawKpiRow(const R: TLearnCanvas; const X, Y, W, H: Integer;
  const Captions, Values, Details: array of string; const Accent: TRColor);
begin
  DrawVKpiRow(R, X, Y, W, H, Captions, Values, Details, Accent);
end;

procedure DrawDemoFooter(const R: TLearnCanvas; const Text: string);
begin
  DrawVFooter(R, Text);
end;

function FmtNum(const V: Double; const Digits: Integer): string;
begin
  Result := VFmtNum(V, Digits);
end;

function FmtPct(const V: Double; const Digits: Integer): string;
begin
  Result := VFmtPct(V, Digits);
end;

function FmtMoney(const V: Double): string;
begin
  Result := VFmtMoney(V);
end;

function FmtInt(const V: Integer): string;
begin
  Result := VFmtInt(V);
end;

end.
