unit LearnDemo.Kit;

{
  Visual language for the industry demo suite.  FPC/LCL port of
  S:\Industry_Demo\Common\LearnDemo.Kit.pas.

  The geometry and the palette are the originals, because cross-demo comparison
  and the tuned previews depend on them.  All primitives target TLearnCanvas
  (Z.DrawEngine), never TMRaster directly.

  Changes against the Delphi unit:
    * System.* unit names -> plain FPC names.
    * CharInSet([]) with CJK punctuation is rewritten as explicit comparisons:
      fpc 3.2.2 rejects a character set that contains non-ASCII members, while
      Delphi accepts it.  Same behaviour, compilable on both.

  Language: SetVDemoChinese(True) switches the block labels to Chinese and
  raises the type sizes, because CJK glyphs need more pixels than Latin ones to
  stay legible.  Text wrapping then measures real pixel widths instead of
  guessing a character count, so a Chinese line never runs past its panel.
}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.Industry.Common,
  LearnDemo.Canvas;

var
  { Set once by each demo right after the surface is built. }
  VDemoChineseMode: Boolean = False;

function VDemoBg: TRColor;
function VDemoPanel: TRColor;
function VDemoPanelAlt: TRColor;
function VDemoGrid: TRColor;
function VDemoAxis: TRColor;
function VDemoText: TRColor;
function VDemoMuted: TRColor;
function VDemoBlue: TRColor;
function VDemoAmber: TRColor;
function VDemoGreen: TRColor;
function VDemoRed: TRColor;

procedure SetVDemoChinese(const Value: Boolean);
function VDemoChinese: Boolean;

procedure DrawVDemoHeader(const R: TLearnCanvas; const Title, ValueLine,
  SubLine: string; const Accent: TRColor);
procedure DrawVPlotGrid(const R: TLearnCanvas; const X, Y, W, H: Integer;
  const Rows, Cols: Integer);
procedure DrawVAxisLabels(const R: TLearnCanvas; const X, Y, W, H: Integer;
  const XMinText, XMaxText, YMinText, YMaxText: string);
procedure DrawVWrappedText(const R: TLearnCanvas; const Text: string;
  const X: Double; var Y: Double; const Size, MaxChars: Integer;
  const Color: TRColor);
{ Wraps by measured width; used whenever the text may contain CJK glyphs. }
procedure DrawVTextPx(const R: TLearnCanvas; const Text: string;
  const X: Double; var Y: Double; const Size, MaxWidth, LineGap,
  StopY: Integer; const Color: TRColor);
procedure DrawVInfoPanel(const R: TLearnCanvas; const X, Y, W, H: Integer;
  const ValueLine, UseCases, Stack, Pitfalls: string; const Accent: TRColor);
procedure DrawVKpiRow(const R: TLearnCanvas; const X, Y, W, H: Integer;
  const Captions, Values, Details: array of string; const Accent: TRColor);
procedure DrawVFooter(const R: TLearnCanvas; const Text: string);

function VFmtNum(const V: Double; const Digits: Integer = 3): string;
function VFmtPct(const V: Double; const Digits: Integer = 1): string;
function VFmtMoney(const V: Double): string;
function VFmtInt(const V: Integer): string;
{ Verdict wording for the industry demos: the library returns PASS/WARN/FAIL,
  the Chinese builds print the same judgement in Chinese. }
function VDemoVerdictText(const V: TIndVerdict): string;

implementation

function VDemoBg: TRColor;
begin
  Result := RColor(14, 18, 26);
end;

function VDemoPanel: TRColor;
begin
  Result := RColor(21, 27, 39);
end;

function VDemoPanelAlt: TRColor;
begin
  Result := RColor(26, 33, 47);
end;

function VDemoGrid: TRColor;
begin
  Result := RColor(47, 57, 74);
end;

function VDemoAxis: TRColor;
begin
  Result := RColor(150, 163, 183);
end;

function VDemoText: TRColor;
begin
  Result := RColor(235, 240, 250);
end;

function VDemoMuted: TRColor;
begin
  Result := RColor(163, 176, 196);
end;

function VDemoBlue: TRColor;
begin
  Result := RColor(95, 180, 255);
end;

function VDemoAmber: TRColor;
begin
  Result := RColor(255, 176, 76);
end;

function VDemoGreen: TRColor;
begin
  Result := RColor(86, 215, 160);
end;

function VDemoRed: TRColor;
begin
  Result := RColor(255, 112, 128);
end;

procedure SetVDemoChinese(const Value: Boolean);
begin
  VDemoChineseMode := Value;
end;

function VDemoChinese: Boolean;
begin
  Result := VDemoChineseMode;
end;

{ Type sizes.  Chinese needs roughly 1.4x the Latin size for the same
  legibility, so every block scales its own numbers instead of reusing the
  English ones. }
function UTitleSize: Integer;
begin
  if VDemoChineseMode then
      Result := 21
  else
      Result := 20;
end;

function UValueSize: Integer;
begin
  if VDemoChineseMode then
      Result := 15
  else
      Result := 13;
end;

function USubSize: Integer;
begin
  if VDemoChineseMode then
      Result := 11
  else
      Result := 10;
end;

function UPanelHeadSize: Integer;
begin
  if VDemoChineseMode then
      Result := 13
  else
      Result := 10;
end;

procedure DrawVDemoHeader(const R: TLearnCanvas; const Title, ValueLine,
  SubLine: string; const Accent: TRColor);
var
  TitleY, ValueY, SubY: Double;
begin
  if VDemoChineseMode then
    begin
      TitleY := 4;
      ValueY := 36;
      SubY := 62;
    end
  else
    begin
      TitleY := 12;
      ValueY := 42;
      SubY := 66;
    end;
  R.DrawText(Title, 20, TitleY, UTitleSize, VDemoText);
  R.DrawText(ValueLine, 20, ValueY, UValueSize, Accent);
  R.DrawText(SubLine, 20, SubY, USubSize, VDemoMuted);
end;

procedure DrawVPlotGrid(const R: TLearnCanvas; const X, Y, W, H: Integer;
  const Rows, Cols: Integer);
var
  I: Integer;
  PX, PY: Double;
begin
  for I := 0 to Cols - 1 do
    begin
      PX := X + W * I / Max(Cols - 1, 1);
      R.LineF(PX, Y, PX, Y + H, VDemoGrid, False);
    end;
  for I := 0 to Rows - 1 do
    begin
      PY := Y + H * I / Max(Rows - 1, 1);
      R.LineF(X, PY, X + W, PY, VDemoGrid, False);
    end;
  R.LineF(X, Y + H, X + W, Y + H, VDemoAxis, False);
  R.LineF(X, Y, X, Y + H, VDemoAxis, False);
end;

procedure DrawVAxisLabels(const R: TLearnCanvas; const X, Y, W, H: Integer;
  const XMinText, XMaxText, YMinText, YMaxText: string);
var
  S: Integer;
begin
  S := 9;
  if VDemoChineseMode then
      S := 10;
  R.DrawText(XMinText, X, Y + H + 6, S, VDemoMuted);
  R.DrawText(XMaxText, X + W - R.TextSize(XMaxText, S)[0], Y + H + 6, S,
    VDemoMuted);
  R.DrawText(YMaxText, X - 46, Y - 6, S, VDemoMuted);
  R.DrawText(YMinText, X - 46, Y + H - 8, S, VDemoMuted);
end;

procedure DrawVWrappedText(const R: TLearnCanvas; const Text: string;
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
          { MaxChars is a nominal budget, but a CJK glyph is about one Size
            wide while a Latin one is narrower, so cutting on character count
            alone can push a line past the panel edge.  Cut on measured width
            and keep the character budget as the hard ceiling. }
          Cut := 0;
          P := 0;
          for I := 1 to Min(MaxChars, Length(S)) do
            begin
              if R.TextSize(Copy(S, 1, I), Size)[0] > MaxChars * Size then
                  Break;
              Cut := I;
              if (S[I] = ' ') or (S[I] = '+') or (S[I] = '-') or (S[I] = '/')
                or (S[I] = ',') or (S[I] = '、') or (S[I] = '，') then
                  P := I;
            end;
          if Cut = 0 then
              Cut := 1
          else if (Cut < Length(S)) and (P > 0) and (Cut - P < 8) then
              Cut := P;
          Line := Copy(S, 1, Cut);
          S := Trim(Copy(S, Cut + 1, Length(S)));
        end;
      R.DrawText(Trim(Line), X, Y, Size, Color);
      Y := Y + Size + 3;
    end;
end;

procedure DrawVTextPx(const R: TLearnCanvas; const Text: string;
  const X: Double; var Y: Double; const Size, MaxWidth, LineGap,
  StopY: Integer; const Color: TRColor);
var
  S, Line, Candidate: string;
  I, BestBreak, Cut, LocalStop: Integer;
  W: Double;
  LineH: Double;
begin
  S := Trim(Text);
  LineH := Size + LineGap;
  { Y arrives in design units; StopY is the caller's panel bottom. }
  LocalStop := StopY;
  if LocalStop <= 0 then
      LocalStop := 652;
  while (S <> '') and (Y + Size < LocalStop) do
    begin
      { Grow the line character by character until the next glyph would cross
        MaxWidth, remembering the last break opportunity on the way. }
      Cut := 0;
      BestBreak := 0;
      for I := 1 to Length(S) do
        begin
          Candidate := Copy(S, 1, I);
          W := R.TextSize(Candidate, Size)[0];
          if W > MaxWidth then
              Break;
          Cut := I;
          if (S[I] = ' ') or (S[I] = ',') or (S[I] = ';') or (S[I] = '|')
            or (S[I] = '/') or (S[I] = '+') or (S[I] = '、') or (S[I] = '，') then
              BestBreak := I;
        end;
      if Cut = 0 then
          Cut := 1;
      if (Cut < Length(S)) and (BestBreak > 0) and (Cut - BestBreak < 8) then
          Cut := BestBreak;
      { A line may not start with closing punctuation: pull it back onto the
        line it belongs to, otherwise the panel shows a lone full stop. }
      while (Cut < Length(S)) and ((S[Cut + 1] = '。') or (S[Cut + 1] = '，')
        or (S[Cut + 1] = '、') or (S[Cut + 1] = '；') or (S[Cut + 1] = '：')
        or (S[Cut + 1] = '）')) do
          Inc(Cut);
      Line := Trim(Copy(S, 1, Cut));
      S := Trim(Copy(S, Cut + 1, Length(S)));
      if Line <> '' then
          R.DrawText(Line, X, Y, Size, Color);
      Y := Y + LineH;
    end;
end;

procedure DrawVInfoPanel(const R: TLearnCanvas; const X, Y, W, H: Integer;
  const ValueLine, UseCases, Stack, Pitfalls: string; const Accent: TRColor);
var
  TextY: Double;
  HeadSize, BodySize, InnerW: Integer;

  procedure Section(const Label_, Body_: string; const Color_: TRColor);
  begin
    R.DrawText(Label_, X + 14, TextY, HeadSize, Color_);
    TextY := TextY + HeadSize + 6;
    DrawVTextPx(R, Body_, X + 14, TextY, BodySize, InnerW, 6, Y + H - 12,
      VDemoText);
    TextY := TextY + 12;
  end;

begin
  R.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  R.FillRect(X, Y, X + W, Y + 3, Accent);
  if VDemoChineseMode then
    begin
      HeadSize := 13;
      BodySize := 12;
    end
  else
    begin
      HeadSize := 9;
      BodySize := 10;
    end;
  InnerW := W - 28;
  if VDemoChineseMode then
      R.DrawText('核心结论', X + 14, Y + 12, HeadSize, Accent)
  else
      R.DrawText('WHY IT MATTERS', X + 14, Y + 12, HeadSize, Accent);
  TextY := Y + 12 + HeadSize + 8;
  DrawVTextPx(R, ValueLine, X + 14, TextY, BodySize, InnerW, 6, Y + H - 12,
    VDemoText);
  TextY := TextY + 14;
  if VDemoChineseMode then
    begin
      Section('适用场景', UseCases, VDemoBlue);
      Section('所用库', Stack, VDemoAmber);
      Section('常见误区', Pitfalls, VDemoRed);
    end
  else
    begin
      Section('WHERE IT IS USED', UseCases, VDemoBlue);
      Section('STACK', Stack, VDemoAmber);
      Section('WATCH OUT', Pitfalls, VDemoRed);
    end;
end;

procedure DrawVKpiRow(const R: TLearnCanvas; const X, Y, W, H: Integer;
  const Captions, Values, Details: array of string; const Accent: TRColor);
var
  I, N, Gap, CardW, CapSize, ValSize, DetSize: Integer;
  X0, TextY: Double;
begin
  N := Length(Captions);
  if N < 1 then
      Exit;
  if (Length(Values) < N) or (Length(Details) < N) then
      Exit;
  Gap := 8;
  CardW := (W - Gap * (N - 1)) div N;
  if VDemoChineseMode then
    begin
      CapSize := 11;
      ValSize := 20;
      DetSize := 11;
    end
  else
    begin
      CapSize := 8;
      ValSize := 18;
      DetSize := 8;
    end;
  for I := 0 to N - 1 do
    begin
      X0 := X + I * (CardW + Gap);
      R.FillRect(Round(X0), Y, Round(X0) + CardW, Y + H, VDemoPanelAlt);
      R.FillRect(Round(X0), Y, Round(X0) + 3, Y + H, Accent);
      R.DrawText(Captions[I], Round(X0) + 10, Y + 8, CapSize, VDemoMuted);
      R.DrawText(Values[I], Round(X0) + 10, Y + 24, ValSize, Accent);
      TextY := Y + 52;
      DrawVTextPx(R, Details[I], Round(X0) + 10, TextY, DetSize, CardW - 18,
        3, Y + H - 6, VDemoMuted);
    end;
end;

procedure DrawVFooter(const R: TLearnCanvas; const Text: string);
var
  S: Integer;
  Y: Double;
begin
  S := 9;
  Y := 658;
  if VDemoChineseMode then
    begin
      S := 10;
      Y := 660;
    end;
  R.DrawText(Text, 20, Y, S, VDemoMuted);
end;

function VFmtNum(const V: Double; const Digits: Integer = 3): string;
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

function VFmtPct(const V: Double; const Digits: Integer = 1): string;
var
  D: Integer;
begin
  D := Digits;
  if (D < 0) or (D > 6) then
      D := 1;
  Result := Format('%.' + IntToStr(D) + 'f%%', [V * 100.0]);
  Result := StringReplace(Result, ',', '.', [rfReplaceAll]);
end;

function VFmtMoney(const V: Double): string;
begin
  if Abs(V) >= 1000000.0 then
      Result := '$' + VFmtNum(V / 1000000.0, 2) + 'M'
  else if Abs(V) >= 1000.0 then
      Result := '$' + VFmtNum(V / 1000.0, 1) + 'K'
  else
      Result := '$' + VFmtNum(V, 0);
end;

function VFmtInt(const V: Integer): string;
begin
  Result := IntToStr(V);
end;

{ Verdict wording for the industry demos: the library returns PASS/WARN/FAIL,
  the Chinese builds print the same judgement in Chinese. }
function VDemoVerdictText(const V: TIndVerdict): string;
begin
  case V of
    ivPass: Result := '合格';
    ivWarn: Result := '临界';
  else
    Result := '不合格';
  end;
end;

end.
