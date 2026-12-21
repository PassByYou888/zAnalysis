unit CvToolDemo.Kit;

{
  Shared visual language and small tools for the CVTOOL demo suite.

  Ported from S:\CVTool_Demo\Common\CvToolDemo.Kit.pas (Delphi) to Lazarus/FPC.
  What changed and why:
    * the System.* RTL prefixes became plain FPC unit names (SysUtils, Classes,
      Math, Types): FPC has no "System." namespace;
    * {$DEFINE FPC_DELPHI_MODE} was replaced by an explicit {$MODE DELPHI}, the
      only thing that define ever did once Z.Define.inc was reached;
    * EFileNotFoundException does not exist in FPC 3.2.2 SysUtils, so the asset
      resolver raises EFOpenError with the same message.  Nothing catches the
      class by type, so behaviour is unchanged.

  Everything here is deliberately independent of the window toolkit: colours,
  number formats, a performance stopwatch, an immediate raster pen, the asset
  resolver and two composite helpers.  The pages use only these, which keeps
  every demo free of window code.

  Asset policy (requirement of the suite):
    * a demo reads and writes only inside the folder that holds the executable;
    * every file name starts with the executable base name, so an exe can be
      copied anywhere together with its few files;
    * the page asks for the historical name ('cvtool_lena.png') and the resolver
      maps it to '<exe base>_lena.png', i.e. the name actually shipped.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math, Types,
  Z.Core, Z.Geometry2D, Z.MemoryRaster;

type
  { One named stop of a page build.  Milliseconds is wall clock time between
    Start and Stop for that stop, not CPU time. }
  TCVPerfItem = record
    Name: string;
    Detail: string;
    Milliseconds: Double;
  end;

  { Stopwatch used by every page.  A page calls Start before an algorithm and
    Stop after it; the cards then print Item(i).Milliseconds, which is what
    makes the timing numbers on the cards reproducible instead of invented. }
  TCVPerfLog = class
  private
    FItems: array of TCVPerfItem;
    FStart: TDateTime;
    FRunning: Boolean;
    function GetItem(const Index: Integer): TCVPerfItem;
    function GetCount: Integer;
    function GetTotalMS: Double;
  public
    constructor Create;
    procedure Start;
    procedure Stop(const AName, ADetail: string);
    function ByName(const AName: string): TCVPerfItem;
    { Read as Perf.Item(i).Milliseconds from a page; a method rather than an
      array property because the pages call it with parentheses. }
    function Item(const Index: Integer): TCVPerfItem;
    property Count: Integer read GetCount;
    property TotalMS: Double read GetTotalMS;
  end;

  { Immediate pen over a TMRaster.  Card decoration has to land in the raster
    itself (the card owns the raster, the board only blits it), so a small
    immediate painter is the right tool here; the board's vector drawing goes
    through TCVCanvas instead. }
  TCVPen = class
  private
    FRaster: TMRaster;
    FFinished: Boolean;
    procedure Plot(const X, Y: Integer; const C: TRColor);
    procedure Stamp(const CX, CY, Radius: Double; const C: TRColor);
  public
    constructor Create(const ARaster: TMRaster);
    procedure Line(const X1, Y1, X2, Y2: Double; const C: TRColor;
      const Width: Double = 1.0);
    procedure Disc(const CX, CY, Radius: Double; const C: TRColor);
    procedure Circle(const CX, CY, Radius: Double; const C: TRColor;
      const Width: Double = 1.0);
    procedure Box(const X1, Y1, X2, Y2: Double; const C: TRColor;
      const Width: Double = 1.0);
    procedure Cross(const CX, CY, Size: Double; const C: TRColor;
      const Width: Double = 1.0);
    procedure Finish;
  end;

{ Palette.  One dark theme for the whole suite so pages can be compared. }
function CvBg: TRColor;
function CvBgDeep: TRColor;
function CvPanel: TRColor;
function CvPanelRaised: TRColor;
function CvInk: TRColor;
function CvMuted: TRColor;
function CvDim: TRColor;
function CvBorder: TRColor;
function CvGrid: TRColor;
function CvAccent: TRColor;
function CvAccentBlue: TRColor;
function CvAccentCyan: TRColor;
function CvAccentGreen: TRColor;
function CvAccentLime: TRColor;
function CvAccentRose: TRColor;
function CvAccentViolet: TRColor;
{ Same colour with a different alpha byte, for translucent overlays. }
function CvAlpha(const C: TRColor; const A: Byte): TRColor;

function CvFmtInt(const V: Integer): string;
function CvFmtFloat(const V: Double; const Digits: Integer = 2): string;
function CvFmtMS(const Milliseconds: Double): string;

{ Division that survives a zero denominator; see the note at the body. }
function CvRatio(const A, B: Double; const Fallback: Double = 0): Double;

const
  { Line pitch of the built in raster font at size 9, measured: glyph height is
    18.38 px, so captions stacked closer than this paint into each other.  A
    page that stacks captions should advance by this value, not by a guess. }
  CvPatchPitch = 18;

{ One caption line drawn into a card patch; returns the Y of the next line.
  The text is truncated with '..' when its measured width would cross the raster
  edge: the built in raster font advances 6.75 px per character at size 9, so a
  caption budget cannot be eyeballed and hand shortened strings silently ran
  off the patch.  Returning Y + CvPatchPitch lets a page stack captions without
  counting pixels: the font is 18 px tall at size 9 and anything closer overlaps. }
function CvPatchText(const Patch: TMRaster; const Text: string;
  const X, Y, Size: Integer; const C: TRColor): Integer;

{ Diagnostic writer.  Used for crashes and for the asset resolver; the normal
  run path writes through the surface, not here. }
procedure CvTrace(const Tag, Text: string);

{ Executable folder with trailing delimiter, never empty. }
function CvExeFolder: string;
{ Executable base name, e.g. _601_CvTool_Overview. }
function CvExeBase: string;
{ <exe folder><exe base><Suffix> }
function CvArtifact(const Suffix: string): string;

{ Resolves a page asset through the <exe>_<short name> rule and loads it.  The
  caller owns the returned raster.  Raises when nothing matches, because a demo
  that silently renders a blank plate is worse than one that fails loudly. }
function CvLoadImage(const Requested: string): TMRaster;

{ Two plates side by side with a gap; both are copied, so the caller may free
  the sources immediately. }
function CvSideBySide(const Left, Right: TMRaster): TMRaster;

{ Two plates side by side with correspondence lines drawn on top, used by every
  matching page.  At most MaxPairs lines are painted so the figure stays
  readable. }
function CvMatchCanvas(const Left, Right: TMRaster;
  const Query, Train: TArray<TVec2>; const Accent: TRColor;
  const MaxPairs: Integer): TMRaster;

implementation

const
  CGap = 8;

function CvBg: TRColor;
begin
  Result := RColor(13, 17, 24);
end;

function CvBgDeep: TRColor;
begin
  Result := RColor(8, 11, 16);
end;

function CvPanel: TRColor;
begin
  Result := RColor(21, 27, 38);
end;

function CvPanelRaised: TRColor;
begin
  Result := RColor(27, 34, 47);
end;

function CvInk: TRColor;
begin
  Result := RColor(236, 241, 250);
end;

function CvMuted: TRColor;
begin
  Result := RColor(166, 178, 197);
end;

function CvDim: TRColor;
begin
  Result := RColor(118, 130, 148);
end;

function CvBorder: TRColor;
begin
  Result := RColor(46, 56, 73);
end;

function CvGrid: TRColor;
begin
  Result := RColor(38, 46, 60);
end;

function CvAccent: TRColor;
begin
  Result := RColor(96, 178, 255);
end;

function CvAccentBlue: TRColor;
begin
  Result := RColor(120, 150, 255);
end;

function CvAccentCyan: TRColor;
begin
  Result := RColor(88, 214, 240);
end;

function CvAccentGreen: TRColor;
begin
  Result := RColor(88, 214, 158);
end;

function CvAccentLime: TRColor;
begin
  Result := RColor(172, 230, 112);
end;

function CvAccentRose: TRColor;
begin
  Result := RColor(255, 116, 132);
end;

function CvAccentViolet: TRColor;
begin
  Result := RColor(178, 142, 255);
end;

function CvAlpha(const C: TRColor; const A: Byte): TRColor;
begin
  Result := RAlphaColor(C, A);
end;

function CvFmtInt(const V: Integer): string;
begin
  Result := IntToStr(V);
end;

{ Fixed decimal text with a dot, independent of the Windows locale: a card that
  prints 2,40 in one locale and 2.40 in another is not comparable.
  A non finite value (a page divided by a stop that measured zero) prints 'n/a'
  instead of '+Inf' or 'NaN': the number does not exist, and saying so is more
  honest than showing a symbol the reader has to decode. }
function CvFmtFloat(const V: Double; const Digits: Integer): string;
var
  D, I: Integer;
  Fmt: string;
  Value, Scale: Double;
begin
  D := Digits;
  if (D < 0) or (D > 9) then
      D := 2;
  Fmt := '0';
  if D > 0 then
      Fmt := Fmt + '.' + StringOfChar('0', D);
  { Delphi's FormatFloat drops the sign when the rounded number is zero, FPC
    keeps it and prints '-0.000'.  Pages such as _642 print residuals that land
    just below zero and the baseline text has no minus sign, so a value that
    rounds to zero at the requested precision is printed as plain zero. }
  Scale := 1;
  for I := 1 to D do
      Scale := Scale * 10;
  Value := V;
  if Value <> Value then
    begin
      { NaN never compares equal to itself, which is the portable test. }
      Result := 'n/a';
      Exit;
    end;
  if (Value > 1E308) or (Value < -1E308) then
    begin
      Result := 'n/a';
      Exit;
    end;
  if Abs(Value) < 0.5 / Scale then
      Value := 0;
  Result := FormatFloat(Fmt, Value);
  Result := StringReplace(Result, ',', '.', [rfReplaceAll]);
end;

{ Ratio of two measured quantities, with a fallback when the denominator is not
  positive.  Several pages print "times the clock" style ratios whose divisor is
  a stopwatch reading; with a 1 ms clock a short stage reads exactly 0 and the
  plain division would print +Inf or, worse, feed Round() an infinity.  The
  fallback keeps the card honest: the stage was below the clock. }
function CvRatio(const A, B, Fallback: Double): Double;
begin
  if B > 0 then
      Result := A / B
  else
      Result := Fallback;
end;

function CvFmtMS(const Milliseconds: Double): string;
begin
  if Milliseconds < 10 then
      Result := CvFmtFloat(Milliseconds, 2) + ' ms'
  else if Milliseconds < 100 then
      Result := CvFmtFloat(Milliseconds, 1) + ' ms'
  else
      Result := CvFmtFloat(Milliseconds, 0) + ' ms';
end;

function CvPatchText(const Patch: TMRaster; const Text: string;
  const X, Y, Size: Integer; const C: TRColor): Integer;
var
  S: string;
  W: Double;
  Guard: Integer;
begin
  Result := Y + CvPatchPitch;
  if (Patch = nil) or (Text = '') then
      Exit;
  S := Text;
  W := Patch.TextSize(S, Size)[0];
  Guard := 0;
  { Two dots are enough to say "there was more"; a single glyph budget is
    trimmed per pass because character advance is uniform but rounding is not. }
  while (W > Patch.Width - X - 2) and (Length(S) > 4) and (Guard < 80) do
    begin
      SetLength(S, Length(S) - 1);
      Inc(Guard);
      W := Patch.TextSize(S + '..', Size)[0];
    end;
  if S <> Text then
      S := S + '..';
  Patch.DrawText(S, X, Y, Size, C);
end;

function CvExeFolder: string;
begin
  Result := ExtractFilePath(ParamStr(0));
  if Result = '' then
      Result := IncludeTrailingPathDelimiter(GetCurrentDir);
end;

function CvExeBase: string;
begin
  Result := ChangeFileExt(ExtractFileName(ParamStr(0)), '');
  if Result = '' then
      Result := 'demo';
end;

function CvArtifact(const Suffix: string): string;
begin
  Result := CvExeFolder + CvExeBase + Suffix;
end;

procedure CvTrace(const Tag, Text: string);
var
  L: TStringList;
  FileName: string;
begin
  FileName := CvArtifact('_trace.log');
  L := TStringList.Create;
  try
    try
      if FileExists(FileName) then
          L.LoadFromFile(FileName);
      L.Add(FormatDateTime('yyyy-mm-dd hh:nn:ss', Now) + ' [' + Tag + '] ' + Text);
      L.SaveToFile(FileName);
    except
      { A diagnostic writer must never be the reason a demo dies. }
      on E: Exception do
          ;
    end;
  finally
    L.Free;
  end;
end;

function CvLoadImage(const Requested: string): TMRaster;
var
  Dir, Base, Short, Cands: string;
  I: Integer;
  Tried: TStringList;
begin
  Dir := CvExeFolder;
  Base := CvExeBase;
  Short := ChangeFileExt(ExtractFileName(Requested), '') + ExtractFileExt(Requested);
  if Pos('cvtool_', LowerCase(Short)) = 1 then
      Delete(Short, 1, Length('cvtool_'));

  Tried := TStringList.Create;
  try
    { 1. the shipped name: <exe>_<short>, which is what the build stages.
      2. the historical name as asked, in case a demo is run next to a plain
         copy of the asset.
      3. <exe>_<full requested name>, the most verbose variant. }
    Tried.Add(Dir + Base + '_' + Short);
    Tried.Add(Dir + Requested);
    Tried.Add(Dir + Base + '_' + ExtractFileName(Requested));

    for I := 0 to Tried.Count - 1 do
      begin
        Cands := Tried[I];
        if FileExists(Cands) then
          begin
            Result := NewRaster;
            try
              Result.LoadFromFile(Cands);
            except
              on E: Exception do
                begin
                  DisposeObject(Result);
                  CvTrace('asset', 'cannot decode ' + Cands + ': ' + E.Message);
                  raise;
                end;
            end;
            Exit;
          end;
      end;

    CvTrace('asset', 'missing ' + Requested + ' ; tried: ' + Tried.CommaText);
    { FPC has no EFileNotFoundException; EFOpenError says the same thing and is
      not caught by class anywhere in the suite. }
    raise EFOpenError.CreateFmt(
      'asset "%s" not found next to the executable (looked for %s)',
      [Requested, Tried.CommaText]);
  finally
    Tried.Free;
  end;
end;

function CvSideBySide(const Left, Right: TMRaster): TMRaster;
var
  W, H: Integer;
begin
  Result := NewRaster;
  W := Max(1, Left.Width) + CGap + Max(1, Right.Width);
  H := Max(Max(1, Left.Height), Max(1, Right.Height));
  Result.SetSize(W, H, RColor(0, 0, 0));
  Left.ProjectionTo(Result, Left.BoundsRectV2,
    RectV2(0, 0, Left.Width, Left.Height), False, 1.0);
  Right.ProjectionTo(Result, Right.BoundsRectV2,
    RectV2(Left.Width + CGap, 0, Left.Width + CGap + Right.Width, Right.Height),
    False, 1.0);
end;

function CvMatchCanvas(const Left, Right: TMRaster;
  const Query, Train: TArray<TVec2>; const Accent: TRColor;
  const MaxPairs: Integer): TMRaster;
var
  Pen: TCVPen;
  N, I, OX: Integer;
  X1, Y1, X2, Y2: Double;
begin
  Result := CvSideBySide(Left, Right);
  OX := Left.Width + CGap;
  Pen := TCVPen.Create(Result);
  try
    N := Min(Length(Query), Length(Train));
    if N > MaxPairs then
        N := MaxPairs;
    for I := 0 to N - 1 do
      begin
        X1 := Query[I][0];
        Y1 := Query[I][1];
        X2 := OX + Train[I][0];
        Y2 := Train[I][1];
        Pen.Line(X1, Y1, X2, Y2, Accent, 1.0);
      end;
    Pen.Finish;
  finally
    Pen.Free;
  end;
end;

{ TCVPerfLog }

constructor TCVPerfLog.Create;
begin
  inherited Create;
  SetLength(FItems, 0);
  FRunning := False;
  FStart := 0;
end;

procedure TCVPerfLog.Start;
begin
  FStart := Now;
  FRunning := True;
end;

procedure TCVPerfLog.Stop(const AName, ADetail: string);
var
  N: Integer;
  MS: Double;
begin
  { Now has a 1 ms resolution on Windows; anything faster reads as 0.00 ms,
    which is honest and still tells the reader "below a millisecond". }
  if FRunning then
    begin
      MS := (Now - FStart) * 24 * 60 * 60 * 1000;
      FRunning := False;
    end
  else
      MS := 0;
  N := Length(FItems);
  SetLength(FItems, N + 1);
  FItems[N].Name := AName;
  FItems[N].Detail := ADetail;
  FItems[N].Milliseconds := MS;
end;

function TCVPerfLog.Item(const Index: Integer): TCVPerfItem;
begin
  Result := GetItem(Index);
end;

function TCVPerfLog.GetItem(const Index: Integer): TCVPerfItem;
begin
  if (Index >= 0) and (Index < Length(FItems)) then
      Result := FItems[Index]
  else
    begin
      Result.Name := '';
      Result.Detail := '';
      Result.Milliseconds := 0;
    end;
end;

function TCVPerfLog.GetCount: Integer;
begin
  Result := Length(FItems);
end;

function TCVPerfLog.GetTotalMS: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(FItems) do
      Result := Result + FItems[I].Milliseconds;
end;

function TCVPerfLog.ByName(const AName: string): TCVPerfItem;
var
  I: Integer;
begin
  for I := 0 to High(FItems) do
    if SameText(FItems[I].Name, AName) then
        Exit(FItems[I]);
  Result.Name := AName;
  Result.Detail := '';
  Result.Milliseconds := 0;
end;

{ TCVPen }

constructor TCVPen.Create(const ARaster: TMRaster);
begin
  inherited Create;
  FRaster := ARaster;
  FFinished := False;
end;

procedure TCVPen.Plot(const X, Y: Integer; const C: TRColor);
begin
  if (FRaster = nil) or FFinished then
      Exit;
  if (X < 0) or (Y < 0) or (X >= FRaster.Width) or (Y >= FRaster.Height) then
      Exit;
  FRaster.Pixel[X, Y] := C;
end;

{ Stamps a filled disc, which is how a stroke wider than one pixel is built:
  walking the centre line and stamping keeps corners round and avoids the gaps
  a naive perpendicular offset leaves on steep segments. }
procedure TCVPen.Stamp(const CX, CY, Radius: Double; const C: TRColor);
var
  X, Y, R: Integer;
  D2: Double;
  R2: Double;
begin
  R := Ceil(Radius);
  if R < 0 then
      R := 0;
  R2 := Radius * Radius + Radius;
  for Y := Floor(CY) - R to Ceil(CY) + R do
    for X := Floor(CX) - R to Ceil(CX) + R do
      begin
        D2 := Sqr(X - CX) + Sqr(Y - CY);
        if D2 <= R2 then
            Plot(X, Y, C);
      end;
end;

procedure TCVPen.Line(const X1, Y1, X2, Y2: Double; const C: TRColor;
  const Width: Double);
var
  Steps, I: Integer;
  DX, DY, T: Double;
  R: Double;
begin
  R := Max(0.0, Width - 1) * 0.5;
  Steps := Ceil(Max(Abs(X2 - X1), Abs(Y2 - Y1)));
  if Steps <= 0 then
    begin
      Stamp(X1, Y1, R, C);
      Exit;
    end;
  for I := 0 to Steps do
    begin
      T := I / Steps;
      DX := X1 + (X2 - X1) * T;
      DY := Y1 + (Y2 - Y1) * T;
      if R <= 0 then
          Plot(Round(DX), Round(DY), C)
      else
          Stamp(DX, DY, R, C);
    end;
end;

procedure TCVPen.Disc(const CX, CY, Radius: Double; const C: TRColor);
begin
  Stamp(CX, CY, Max(0.5, Radius), C);
end;

procedure TCVPen.Circle(const CX, CY, Radius: Double; const C: TRColor;
  const Width: Double);
var
  Steps, I: Integer;
  A, X, Y: Double;
  R: Double;
begin
  R := Max(0.0, Width - 1) * 0.5;
  Steps := Max(16, Ceil(2 * Pi * Max(1.0, Radius)));
  for I := 0 to Steps do
    begin
      A := 2 * Pi * I / Steps;
      X := CX + Cos(A) * Radius;
      Y := CY + Sin(A) * Radius;
      if R <= 0 then
          Plot(Round(X), Round(Y), C)
      else
          Stamp(X, Y, R, C);
    end;
end;

procedure TCVPen.Box(const X1, Y1, X2, Y2: Double; const C: TRColor;
  const Width: Double);
begin
  Line(X1, Y1, X2, Y1, C, Width);
  Line(X2, Y1, X2, Y2, C, Width);
  Line(X2, Y2, X1, Y2, C, Width);
  Line(X1, Y2, X1, Y1, C, Width);
end;

procedure TCVPen.Cross(const CX, CY, Size: Double; const C: TRColor;
  const Width: Double);
begin
  Line(CX - Size, CY, CX + Size, CY, C, Width);
  Line(CX, CY - Size, CX, CY + Size, C, Width);
end;

procedure TCVPen.Finish;
begin
  { Nothing is buffered: every primitive wrote straight into the raster.  The
    call is kept because pages read better when decoration ends explicitly, and
    it guards against use after the card took the raster over. }
  FFinished := True;
end;

end.
