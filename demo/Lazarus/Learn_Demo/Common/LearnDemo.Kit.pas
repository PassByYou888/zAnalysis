unit LearnDemo.Kit;

{
  Visual language shared by the Learn demos - Lazarus/FPC port.

  The four blocks (header, plot grid, information panel, KPI row) are the same
  geometry as the Delphi suite, so a screenshot of a ported demo can be compared
  with the original one.  Everything is drawn through TLearnCanvas, which in
  turn owns one TDrawEngine raster.

  Language: SetVDemoChinese(True) switches the block labels to Chinese and
  raises the type sizes.  Under FPC a string is UTF-8, so S[i] is a byte and a
  full-width punctuation mark spans three of them; the wrap helpers therefore
  decode the code point at a byte position instead of comparing single chars.
  None of the 39 ported demos switches Chinese mode on, but the helpers stay
  correct so a future demo can.
}

{$MODE DELPHI}{$H+}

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
{ Verdict wording for the industry demos: the library returns PASS/WARN/FAIL. }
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
  legibility, so every block scales its own numbers. }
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

{ Byte length of the UTF-8 sequence that starts with B.  1 for ASCII, so the
  callers can walk a string by code point. }
function VUtf8SeqLen(const B: Byte): Integer; inline;
begin
  if B < $80 then
      Result := 1
  else if B < $E0 then
      Result := 2
  else if B < $F0 then
      Result := 3
  else
      Result := 4;
end;

{ True when the UTF-8 sequence at byte position I (1 based) of S is a CJK
  punctuation mark used by the wrap rules.  Under FPC a string is UTF-8, so a
  full width mark spans three bytes and cannot be compared to a Char.
  U+3002 。 U+3001 、 are closing marks, U+FF0C ， U+FF1B ； U+FF1A ： U+FF09 ）
  are closing marks, and all of them are also break opportunities. }
function VCjkMarkAt(const S: string; const I: Integer;
  out IsClosing: Boolean): Boolean;
var
  P: Cardinal;
begin
  Result := False;
  IsClosing := False;
  if (I < 1) or (I + 2 > Length(S)) then
      Exit;
  if VUtf8SeqLen(Byte(S[I])) <> 3 then
      Exit;
  P := (Cardinal(Byte(S[I])) shl 16) or (Cardinal(Byte(S[I + 1])) shl 8) or
    Cardinal(Byte(S[I + 2]));
  case P of
    $E38082, $E38081,
    $EFBC8C, $EFBC9B, $EFBC9A, $EFBC89:
      begin
        IsClosing := True;
        Result := True;
      end;
  end;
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

{ Cuts the next display line off S using measured pixel width.
  Returns False when S is exhausted.  The drawing and the measuring path share
  it so a panel can be fitted to its height before anything is painted. }
function VNextWrappedLine(const R: TLearnCanvas; var S: string;
  const Size, MaxWidth: Integer; out Line: string): Boolean;
var
  Candidate: string;
  I, Cut, BestBreak, Step: Integer;
  W: Double;
  IsClosing: Boolean;
begin
  Line := '';
  S := Trim(S);
  if S = '' then
      Exit(False);
  Cut := 0;
  BestBreak := 0;
  I := 1;
  while I <= Length(S) do
    begin
      Step := VUtf8SeqLen(Byte(S[I]));
      if Step = 1 then
        begin
          if CharInSet(S[I], [' ', ',', ';', '|', '/', '+']) then
              BestBreak := I;
        end
      else if VCjkMarkAt(S, I, IsClosing) then
          BestBreak := I;
      Inc(I, Step);
      { Ink width of the candidate line is measured on whole code points only,
        so a Chinese line is never cut in the middle of a glyph. }
      Candidate := Copy(S, 1, I - 1);
      W := R.TextSize(Candidate, Size)[0];
      if W > MaxWidth then
          Break;
      Cut := I - 1;
    end;
  { Prefer a word boundary: back up to the last break opportunity whenever the
    shortened line still fills most of the budget.  The old rule only backed up
    within eight characters of the cut, which is why long words used to be
    split in half ("discover / y").  The 55% floor keeps the right edge from
    turning ragged, and a line never grows past the budget this way. }
  if Cut = 0 then
      Cut := 1
  else if (Cut < Length(S)) and (BestBreak > 0) then
    begin
      if R.TextSize(Trim(Copy(S, 1, BestBreak)), Size)[0] >= MaxWidth * 0.55 then
          Cut := BestBreak;
    end;
  { A line may not start with closing punctuation: pull it back onto the line
    it belongs to, otherwise the panel shows a lone full stop. }
  while (Cut < Length(S)) do
    begin
      if not VCjkMarkAt(S, Cut + 1, IsClosing) or (not IsClosing) then
          Break;
      Inc(Cut, 3);
    end;
  if Cut > Length(S) then
      Cut := Length(S);
  Line := Trim(Copy(S, 1, Cut));
  S := Trim(Copy(S, Cut + 1, Length(S)));
  Result := Line <> '';
end;

{ Number of display lines a text needs at the given width. }
function VWrappedLineCount(const R: TLearnCanvas; const Text: string;
  const Size, MaxWidth: Integer): Integer;
var
  S, Line: string;
begin
  Result := 0;
  S := Text;
  while VNextWrappedLine(R, S, Size, MaxWidth, Line) do
      Inc(Result);
end;

procedure DrawVWrappedText(const R: TLearnCanvas; const Text: string;
  const X: Double; var Y: Double; const Size, MaxChars: Integer;
  const Color: TRColor);
var
  S, Line: string;
begin
  S := Trim(Text);
  while (S <> '') and (Y < R.Height - 6) do
    begin
      if not VNextWrappedLine(R, S, Size, MaxChars * Size, Line) then
          Break;
      R.DrawText(Line, X, Y, Size, Color);
      Y := Y + Size + 3;
    end;
end;

procedure DrawVTextPx(const R: TLearnCanvas; const Text: string;
  const X: Double; var Y: Double; const Size, MaxWidth, LineGap,
  StopY: Integer; const Color: TRColor);
var
  S, Line: string;
  LocalStop: Integer;
  LineH: Double;
begin
  S := Trim(Text);
  LineH := Size + LineGap;
  LocalStop := StopY;
  if LocalStop <= 0 then
      LocalStop := 652;
  while (Y + Size < LocalStop) and VNextWrappedLine(R, S, Size, MaxWidth, Line) do
    begin
      R.DrawText(Line, X, Y, Size, Color);
      Y := Y + LineH;
    end;
end;

{ Height a titled block needs: head line, gap, body lines, bottom gap. }
function VSectionHeight(const R: TLearnCanvas; const Body_: string;
  const HeadSize, BodySize, LineGap, MaxWidth: Integer): Integer;
begin
  Result := HeadSize + 6 +
    VWrappedLineCount(R, Body_, BodySize, MaxWidth) * (BodySize + LineGap) + 8;
end;

procedure DrawVInfoPanel(const R: TLearnCanvas; const X, Y, W, H: Integer;
  const ValueLine, UseCases, Stack, Pitfalls: string; const Accent: TRColor);
var
  TextY: Double;
  HeadSize, BodySize, InnerW, LineGap, Needed, Available, TryHead, TryBody: Integer;
  Head1, Use1, Stack1, Pit1: string;

  function PanelNeeds(const AHead, ABody, AGap: Integer): Integer;
  begin
    Result := 12 + AHead + 8 +
      VWrappedLineCount(R, ValueLine, ABody, InnerW) * (ABody + AGap) + 10 +
      VSectionHeight(R, UseCases, AHead, ABody, AGap, InnerW) +
      VSectionHeight(R, Stack, AHead, ABody, AGap, InnerW) +
      VSectionHeight(R, Pitfalls, AHead, ABody, AGap, InnerW);
  end;

  procedure Section(const Label_, Body_: string; const Color_: TRColor);
  begin
    { Never start a section that cannot at least show its heading plus one body
      line: a heading with nothing under it reads like a layout bug. }
    if TextY + HeadSize + BodySize + 6 > Y + H - 6 then
        Exit;
    R.DrawText(Label_, X + 14, TextY, HeadSize, Color_);
    TextY := TextY + HeadSize + 6;
    DrawVTextPx(R, Body_, X + 14, TextY, BodySize, InnerW, LineGap, Y + H - 6,
      VDemoText);
    TextY := TextY + 8;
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
  Available := H - 4;

  { Fit the block to the panel instead of painting past its bottom edge: step
    the body size down first, then the line gap, and keep the smallest size
    that still fits. }
  LineGap := 5;
  TryHead := HeadSize;
  TryBody := BodySize;
  while True do
    begin
      Needed := PanelNeeds(TryHead, TryBody, LineGap);
      if (Needed <= Available) or (TryBody <= 8) then
          Break;
      Dec(TryBody);
      if TryBody <= 8 then
          LineGap := 3
      else if TryBody <= 9 then
          LineGap := 4;
    end;
  HeadSize := TryHead;
  BodySize := TryBody;

  if VDemoChineseMode then
      Head1 := '核心结论'
  else
      Head1 := 'WHY IT MATTERS';
  R.DrawText(Head1, X + 14, Y + 12, HeadSize, Accent);
  TextY := Y + 12 + HeadSize + 8;
  DrawVTextPx(R, ValueLine, X + 14, TextY, BodySize, InnerW, LineGap,
    Y + H - 6, VDemoText);
  TextY := TextY + 10;
  if VDemoChineseMode then
    begin
      Section('适用场景', UseCases, VDemoBlue);
      Section('所用库', Stack, VDemoAmber);
      Section('常见误区', Pitfalls, VDemoRed);
    end
  else
    begin
      Use1 := 'WHERE IT IS USED';
      Stack1 := 'STACK';
      Pit1 := 'WATCH OUT';
      Section(Use1, UseCases, VDemoBlue);
      Section(Stack1, Stack, VDemoAmber);
      Section(Pit1, Pitfalls, VDemoRed);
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

function VFmtNum(const V: Double; const Digits: Integer): string;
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

function VFmtPct(const V: Double; const Digits: Integer): string;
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
