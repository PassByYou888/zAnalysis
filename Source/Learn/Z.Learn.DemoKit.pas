unit Z.Learn.DemoKit;

{ Shared visual language for the Learn industry demo batch.

  Every demo answers four questions in the same places:
    * why it matters (header value line)
    * where it is used (right panel, first block)
    * what stack produces the result (right panel, second block)
    * what can go wrong (right panel, third block)

  The kit deliberately depends only on Z.MemoryRaster, not FMX, so the same
  chart can be rendered by a console selftest and displayed by an FMX form. }

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.Learn.Type_LIB, Z.MemoryRaster;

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

procedure DrawDemoHeader(const R: TMRaster; const Title, ValueLine,
  SubLine: string; const Accent: TRColor);
procedure DrawPlotGrid(const R: TMRaster; const X, Y, W, H: Integer;
  const Rows, Cols: Integer);
procedure DrawAxisLabels(const R: TMRaster; const X, Y, W, H: Integer;
  const XMinText, XMaxText, YMinText, YMaxText: string);
procedure DrawWrappedText(const R: TMRaster; const Text: string;
  const X: Double; var Y: Double; const Size, MaxChars: Integer;
  const Color: TRColor);
procedure DrawInfoPanel(const R: TMRaster; const X, Y, W, H: Integer;
  const ValueLine, UseCases, Stack, Pitfalls: string; const Accent: TRColor);
procedure DrawKpiRow(const R: TMRaster; const X, Y, W, H: Integer;
  const Captions, Values, Details: array of string; const Accent: TRColor);
procedure DrawDemoFooter(const R: TMRaster; const Text: string);

function FmtNum(const V: Double; const Digits: Integer = 3): string;
function FmtPct(const V: Double; const Digits: Integer = 1): string;
function FmtMoney(const V: Double): string;
function FmtInt(const V: Integer): string;

implementation

function DemoBg: TRColor;
begin
  Result := RasterColor(14, 18, 26, 255);
end;

function DemoPanel: TRColor;
begin
  Result := RasterColor(21, 27, 39, 255);
end;

function DemoPanelAlt: TRColor;
begin
  Result := RasterColor(26, 33, 47, 255);
end;

function DemoGrid: TRColor;
begin
  Result := RasterColor(47, 57, 74, 255);
end;

function DemoAxis: TRColor;
begin
  Result := RasterColor(150, 163, 183, 255);
end;

function DemoText: TRColor;
begin
  Result := RasterColor(235, 240, 250, 255);
end;

function DemoMuted: TRColor;
begin
  Result := RasterColor(137, 151, 173, 255);
end;

function DemoAccentBlue: TRColor;
begin
  Result := RasterColor(95, 180, 255, 255);
end;

function DemoAccentAmber: TRColor;
begin
  Result := RasterColor(255, 176, 76, 255);
end;

function DemoAccentGreen: TRColor;
begin
  Result := RasterColor(86, 215, 160, 255);
end;

function DemoAccentRed: TRColor;
begin
  Result := RasterColor(255, 112, 128, 255);
end;

procedure DrawDemoHeader(const R: TMRaster; const Title, ValueLine,
  SubLine: string; const Accent: TRColor);
begin
  R.DrawText(Title, 20, 12, 20, DemoText);
  R.DrawText(ValueLine, 20, 42, 13, Accent);
  R.DrawText(SubLine, 20, 66, 10, DemoMuted);
end;

procedure DrawPlotGrid(const R: TMRaster; const X, Y, W, H: Integer;
  const Rows, Cols: Integer);
var
  I: Integer;
  PX, PY: Double;
begin
  for I := 0 to Cols - 1 do
    begin
      PX := X + W * I / Max(Cols - 1, 1);
      R.LineF(PX, Y, PX, Y + H, DemoGrid, False);
    end;
  for I := 0 to Rows - 1 do
    begin
      PY := Y + H * I / Max(Rows - 1, 1);
      R.LineF(X, PY, X + W, PY, DemoGrid, False);
    end;
  R.LineF(X, Y + H, X + W, Y + H, DemoAxis, False);
  R.LineF(X, Y, X, Y + H, DemoAxis, False);
end;

procedure DrawAxisLabels(const R: TMRaster; const X, Y, W, H: Integer;
  const XMinText, XMaxText, YMinText, YMaxText: string);
begin
  R.DrawText(XMinText, X, Y + H + 6, 9, DemoMuted);
  R.DrawText(XMaxText, X + W - R.TextSize(XMaxText, 9)[0], Y + H + 6, 9, DemoMuted);
  R.DrawText(YMaxText, X - 42, Y - 6, 9, DemoMuted);
  R.DrawText(YMinText, X - 42, Y + H - 8, 9, DemoMuted);
end;

procedure DrawWrappedText(const R: TMRaster; const Text: string;
  const X: Double; var Y: Double; const Size, MaxChars: Integer;
  const Color: TRColor);
var
  S, Line: string;
  Cut, I, P: Integer;
begin
  S := Trim(Text);
  while (S <> '') and (Y < R.Height - 6) do
    begin
      if Length(S) <= MaxChars then
        begin
          Line := S;
          S := '';
        end
      else
        begin
          Cut := MaxChars;
          P := 0;
          for I := Cut downto Max(Cut div 2, 2) do
            if CharInSet(S[I], [' ', '+', '-', '/', ',']) then
              begin
                P := I;
                Break;
              end;
          if P > 0 then
              Cut := P;
          Line := Copy(S, 1, Cut);
          S := Trim(Copy(S, Cut + 1, Length(S)));
        end;
      R.DrawText(Trim(Line), X, Y, Size, Color);
      Y := Y + Size + 3;
    end;
end;

procedure DrawInfoPanel(const R: TMRaster; const X, Y, W, H: Integer;
  const ValueLine, UseCases, Stack, Pitfalls: string; const Accent: TRColor);
var
  TextY: Double;

  procedure Section(const Label_, Body_: string; const Color_: TRColor);
  begin
    R.DrawText(Label_, X + 14, TextY, 9, Color_);
    TextY := TextY + 14;
    DrawWrappedText(R, Body_, X + 14, TextY, 9, 39, DemoText);
    TextY := TextY + 8;
  end;

begin
  R.FillRect(X, Y, X + W, Y + H, DemoPanel);
  R.FillRect(X, Y, X + W, Y + 3, Accent);
  R.DrawText('WHY IT MATTERS', X + 14, Y + 12, 9, Accent);
  TextY := Y + 28;
  DrawWrappedText(R, ValueLine, X + 14, TextY, 10, 38, DemoText);
  TextY := TextY + 10;
  Section('WHERE IT IS USED', UseCases, DemoAccentBlue);
  Section('STACK', Stack, DemoAccentAmber);
  Section('WATCH OUT', Pitfalls, DemoAccentRed);
end;

procedure DrawKpiRow(const R: TMRaster; const X, Y, W, H: Integer;
  const Captions, Values, Details: array of string; const Accent: TRColor);
var
  I, N, Gap, CardW: Integer;
  X0, TextY: Double;
begin
  N := Length(Captions);
  if N < 1 then
      Exit;
  if (Length(Values) < N) or (Length(Details) < N) then
      Exit;
  Gap := 8;
  CardW := (W - Gap * (N - 1)) div N;
  for I := 0 to N - 1 do
    begin
      X0 := X + I * (CardW + Gap);
      R.FillRect(Round(X0), Y, Round(X0) + CardW, Y + H, DemoPanelAlt);
      R.FillRect(Round(X0), Y, Round(X0) + 3, Y + H, Accent);
      R.DrawText(Captions[I], Round(X0) + 10, Y + 8, 8, DemoMuted);
      R.DrawText(Values[I], Round(X0) + 10, Y + 24, 18, Accent);
      TextY := Y + 50;
      DrawWrappedText(R, Details[I], Round(X0) + 10, TextY, 8,
        (CardW - 16) div 5, DemoMuted);
    end;
end;

procedure DrawDemoFooter(const R: TMRaster; const Text: string);
begin
  R.DrawText(Text, 20, 658, 9, DemoMuted);
end;

function FmtNum(const V: Double; const Digits: Integer = 3): string;
var
  D: Integer;
  Fmt: string;
begin
  D := Digits;
  if (D < 0) or (D > 12) then
      D := 3;
  Fmt := '0';
  if D > 0 then
      Fmt := Fmt + '.' + StringOfChar('#', D);
  Result := FormatFloat(Fmt, V);
  Result := StringReplace(Result, ',', '.', [rfReplaceAll]);
end;

function FmtPct(const V: Double; const Digits: Integer = 1): string;
var
  D: Integer;
begin
  D := Digits;
  if (D < 0) or (D > 6) then
      D := 1;
  Result := Format('%.' + IntToStr(D) + 'f%%', [V * 100.0]);
  Result := StringReplace(Result, ',', '.', [rfReplaceAll]);
end;

function FmtMoney(const V: Double): string;
begin
  if Abs(V) >= 1000000.0 then
      Result := '$' + FmtNum(V / 1000000.0, 2) + 'M'
  else if Abs(V) >= 1000.0 then
      Result := '$' + FmtNum(V / 1000.0, 1) + 'K'
  else
      Result := '$' + FmtNum(V, 0);
end;

function FmtInt(const V: Integer): string;
begin
  Result := IntToStr(V);
end;

end.
