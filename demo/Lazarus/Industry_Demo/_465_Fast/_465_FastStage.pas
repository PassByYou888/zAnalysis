unit _465_FastStage;

{

  465 - the stage behind the window.

  TFastScene (the author's unit) is the whole story: it builds the 8192 x 1024
  band from the built-in photograph, runs tier one, the cascade and the
  three deep pipeline, keeps the column and row deviation profiles and composes
  five pages.  None of that is re-derived here.  This unit only

    * owns the software canvas and the bitmap the window blits,
    * asks the scene to draw one page at its design size,
    * reads the scene's own report, so the strip in the window shows exactly the
      milliseconds the pages show - one source of numbers, no second opinion.

  The five cells are parsed from three lines the scene formats itself; if a
  field ever goes missing the cell reads zero rather than inventing a value.

  Ported from S:\Industry_Demo\_465_Fast\_465_FastStage.pas.  What changed:
  System.* became plain unit names, Vcl.Imaging.pngimage is gone (this LCL has
  no pngimage and IndustryDemo.Host.SaveBitmapAs writes the png instead), the
  one inline loop variable moved to the routine's var block, and the trace save
  drops the TEncoding argument that fpc's TStringList does not take - the list
  is already utf-8 bytes here, so the file is unchanged.

}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Math, StrUtils, Types,
  Graphics,
  Z.Core, Z.MemoryRaster, Z.Geometry2D,
  LearnDemo.Canvas,
  IndustryDemo.Host,
  _465_FastScene;

const
  FastPageCount = 5;
  FastPageNames: array [0 .. FastPageCount - 1] of string =
    ('两档账', '第一档', '盒子', '剖面', '流水线');
  { the scene hard-codes its panels in design coordinates, so every page is
    rastered at this size and the window scales the result }
  FastDesignW = 1440;
  FastDesignH = 690;

type
  { the five cells of the strip under the header }
  TFastKpi = record
    MsT1: Double;           { tier one over the whole band }
    NsT1: Double;
    MsCasc: Double;
    NsCasc: Double;
    MsPipe: Double;
    NsPipe: Double;
    PipeGain: Double;       { cascade / pipeline, the price of the overlap }
    Boxes: Integer;
    Hits: Integer;
    Cov: Integer;           { planted faults inside a reported box, of 3 }
    Lines: Integer;         { planted lines found, of FastLineCount }
    LineTotal: Integer;
    BandW, BandH: Integer;
    PipeSame: Boolean;      { the deep pipeline returns the same hits as the cascade }
    PhotoError: Boolean;
  end;

  TFastStage = class
  private
    FScene: TFastScene;
    FCanvas: TLearnCanvas;
    FBitmap: TBitmap;
    FPage: Integer;
    FW, FH: Integer;
    FMs: Double;            { wall clock of the last page raster }
    FReport: string;
    FKpi: TFastKpi;
    FLogFile: string;
    FLogOn: Boolean;
    procedure Trace(const AText: string);
    procedure ParseReport;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Layout(const AW, AH: Integer);
    procedure SetPage(const AValue: Integer);
    procedure SavePage(const AFile: string);
    { the catalogue card: the five pages on one 1352x446 sheet, the same
      geometry every port in this series writes }
    procedure SavePreview(const AFile: string);
    property Report: string read FReport;
    property Bitmap: TBitmap read FBitmap;
    property Page: Integer read FPage;
    property PageMs: Double read FMs;
    property Kpi: TFastKpi read FKpi;
  end;

implementation

{ fpc in objfpc mode cannot use a generic array type for a variable or a result,
  so the two places the source wrote TArray<Double> name a local array type }
type
  TFastDoubles = array of Double;

{ every number in S, in the order it appears; a leading '-' is kept, because a
  deviation can be negative and a silently dropped sign would read as a value.

  The scanner MUST advance on every pass: the first version put '-' in the
  "starts a number" set but not in the "consumes" set, so a hyphen followed by
  anything other than a digit (an em dash in a report line, for one) left the
  index where it was and Prepare's caller never returned. }
function NumbersIn(const S: string): TFastDoubles;
var
  I, N, L: Integer;
  Tok: string;
  List: TFastDoubles;
begin
  List := nil;
  N := 0;
  I := 1;
  L := Length(S);
  while I <= L do
    begin
      while (I <= L) and not CharInSet(S[I], ['0' .. '9', '-', '.']) do
          Inc(I);
      if I > L then
          Break;
      Tok := '';
      if S[I] = '-' then
        begin
          Tok := '-';
          Inc(I);
        end;
      while (I <= L) and CharInSet(S[I], ['0' .. '9', '.']) do
        begin
          Tok := Tok + S[I];
          Inc(I);
        end;
      { a lone '-' or '.' is not a number: drop it, the index has moved on }
      if (Tok <> '') and (Tok <> '-') and (Tok <> '.') then
        begin
          SetLength(List, N + 1);
          List[N] := StrToFloatDef(Tok, 0);
          Inc(N);
        end;
    end;
  Result := List;
end;

{ the text between AKey and AEnd (AEnd '' means to the end of the line) }
function SliceAfter(const S, AKey, AEnd: string): string;
var
  Q, R: Integer;
begin
  Result := '';
  Q := Pos(AKey, S);
  if Q = 0 then
      Exit;
  Result := Copy(S, Q + Length(AKey), MaxInt);
  if AEnd <> '' then
    begin
      R := Pos(AEnd, Result);
      if R > 0 then
          Result := Copy(Result, 1, R - 1);
    end;
end;

constructor TFastStage.Create;
var
  I: Integer;
begin
  inherited Create;
  { One line per stage, rewritten and flushed on every step: when the window
    never paints, this file is the only witness of where the time went.  It was
    the tool that found the argument scanner's endless loop, and it stays behind
    the --trace switch so a normal run touches no file but its own data folder. }
  FLogFile := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0))) +
    'trace_stage.txt';
  FLogOn := False;
  for I := 1 to ParamCount do
    if SameText(ParamStr(I), '--trace') then
        FLogOn := True;
  if FLogOn then
      DeleteFile(FLogFile);
  Trace('stage.create begin');

  FBitmap := TBitmap.Create;
  FBitmap.PixelFormat := pf24bit;
  FCanvas := NewLearnCanvas;
  { the built-in DrawEngine font is ASCII only; every label here is Chinese }
  FCanvas.NativeText := True;
  FCanvas.FontFace := 'Microsoft YaHei UI';
  Trace('canvas ready');

  FScene := TFastScene.Create;
  Trace('scene created, prepare start');
  FScene.Prepare;
  Trace('prepare done');
  FReport := FScene.Report;
  ParseReport;
  Trace('report parsed');
  FPage := 0;
end;

procedure TFastStage.Trace(const AText: string);
var
  L: TStringList;
begin
  if not FLogOn then
      Exit;
  try
    L := TStringList.Create;
    try
      if FileExists(FLogFile) then
          L.LoadFromFile(FLogFile);
      L.Add(Format('[%s] %s', [FormatDateTime('hh:nn:ss.zzz', Now), AText]));
      { no TEncoding argument: fpc writes the list's own utf-8 bytes, so the file
        is what the delphi build wrote }
      L.SaveToFile(FLogFile);
    finally
      L.Free;
    end;
  except
    { a trace must never be the reason a demo fails }
  end;
end;

destructor TFastStage.Destroy;
begin
  { the scene holds TMRaster objects that must go back to the Z.Core pool while
    that pool is still alive }
  FreeAndNil(FScene);
  FreeAndNil(FCanvas);
  FreeAndNil(FBitmap);
  inherited Destroy;
end;

procedure TFastStage.ParseReport;
var
  Lines: TStringList;
  I: Integer;
  S, Part: string;
  V: TFastDoubles;
begin
  FKpi.MsT1 := 0;
  FKpi.NsT1 := 0;
  FKpi.MsCasc := 0;
  FKpi.NsCasc := 0;
  FKpi.MsPipe := 0;
  FKpi.NsPipe := 0;
  FKpi.PipeGain := 0;
  FKpi.Boxes := 0;
  FKpi.Hits := 0;
  FKpi.Cov := 0;
  FKpi.Lines := 0;
  FKpi.LineTotal := 0;
  FKpi.BandW := 0;
  FKpi.BandH := 0;
  FKpi.PipeSame := False;
  FKpi.PhotoError := Pos('PHOTO_MISSING', FReport) > 0;

  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];

        { "465 two tier  band 8192x1024  8.39 Mpx  tier1 61.2 ms (7.3 ns/px, ...)
           cascade 78.4 ms (... , 21-24x of 464)" }
        if (Pos('two tier', S) > 0) and (Pos('cascade', S) > 0) then
          begin
            V := NumbersIn(SliceAfter(S, 'band ', ' Mpx'));
            if Length(V) >= 2 then
              begin
                FKpi.BandW := Round(V[0]);
                FKpi.BandH := Round(V[1]);
              end;
            Part := SliceAfter(S, 'tier1 ', 'cascade');
            V := NumbersIn(Part);
            { ms, ns/px, Mpx/s, m/min - in that order }
            if Length(V) >= 2 then
              begin
                FKpi.MsT1 := V[0];
                FKpi.NsT1 := V[1];
              end;
            Part := SliceAfter(S, 'cascade ', 'x of 464');
            V := NumbersIn(Part);
            if Length(V) >= 2 then
              begin
                FKpi.MsCasc := V[0];
                FKpi.NsCasc := V[1];
              end;
            Continue;
          end;

        { "boxes 4  hits 3  covered 3/3  lines 2/2  floor col 6.2 row 4.1 of 255" }
        if Pos('boxes ', S) = 1 then
          begin
            V := NumbersIn(SliceAfter(S, 'boxes ', 'hits '));
            if Length(V) >= 1 then
                FKpi.Boxes := Round(V[0]);
            V := NumbersIn(SliceAfter(S, 'hits ', 'covered '));
            if Length(V) >= 1 then
                FKpi.Hits := Round(V[0]);
            V := NumbersIn(SliceAfter(S, 'covered ', 'lines '));
            if Length(V) >= 1 then
                FKpi.Cov := Round(V[0]);
            V := NumbersIn(SliceAfter(S, 'lines ', 'floor '));
            if Length(V) >= 2 then
              begin
                FKpi.Lines := Round(V[0]);
                FKpi.LineTotal := Round(V[1]);
              end;
            Continue;
          end;

        { "pipeline 55.1 ms (6.6 ns/px, ... 1.42x of cascade)  plan ... exec ..." }
        if (Pos('pipeline ', S) = 1) and (Pos('of cascade', S) > 0) then
          begin
            Part := SliceAfter(S, 'pipeline ', 'x of cascade');
            V := NumbersIn(Part);
            { ms, ns/px, Mpx/s, m/min, then the gain itself }
            if Length(V) >= 2 then
              begin
                FKpi.MsPipe := V[0];
                FKpi.NsPipe := V[1];
              end;
            if Length(V) >= 5 then
                FKpi.PipeGain := V[4];
            FKpi.PipeSame := Pos('identical True', S) > 0;
          end;
      end;
  finally
    Lines.Free;
  end;
end;

procedure TFastStage.Layout(const AW, AH: Integer);
var
  Stream: TMemoryStream;
  Start: TDateTime;
begin
  if (AW = FW) and (AH = FH) and (FBitmap.Width = AW) and (FBitmap.Height = AH) then
      Exit;
  FW := AW;
  FH := AH;
  if (FW < 64) or (FH < 64) then
      Exit;

  Start := Now;
  Trace(Format('layout %dx%d page %d begin', [AW, AH, FPage]));
  FCanvas.DesignWidth := FastDesignW;
  FCanvas.DesignHeight := FastDesignH;
  FCanvas.SetSize(FW, FH, $001A120E);
  FScene.Render(FCanvas, FastDesignW, FastDesignH, FPage);
  FCanvas.Flush;
  Trace(Format('render done, flush %.0f ms', [(Now - Start) * 24 * 60 * 60 * 1000]));

  { 24 bit BMP: lossless hand-off with no alpha channel for TBitmap to
    premultiply into grey fringes along every text edge }
  Stream := TMemoryStream.Create;
  try
    FCanvas.Raster.SaveToBmp24Stream(Stream);
    Stream.Position := 0;
    FBitmap.Width := FW;
    FBitmap.Height := FH;
    FBitmap.LoadFromStream(Stream);
  finally
    Stream.Free;
  end;
  FMs := (Now - Start) * 24 * 60 * 60 * 1000;
  Trace(Format('layout done %.0f ms', [FMs]));
end;

procedure TFastStage.SetPage(const AValue: Integer);
begin
  if (AValue < 0) or (AValue >= FastPageCount) then
      Exit;
  FPage := AValue;
  { force a full re-raster even when the raster size did not change }
  FW := 0;
  FH := 0;
end;

procedure TFastStage.SavePage(const AFile: string);
begin
  if (FBitmap.Width < 2) or (FBitmap.Height < 2) then
      Exit;
  { one writer for png and jpg, the same one every other port uses }
  SaveBitmapAs(FBitmap, AFile);
end;

procedure TFastStage.SavePreview(const AFile: string);
const
  { The catalogue card the Delphi build shipped: 1352x446, three 440x212 cells
    with an 8 px gutter and a 7 px outer margin (3*440 + 4*8 = 1352,
    2*212 + 2*7 + 8 = 446).  Measured off the reference instead of guessed; five
    pages fill the first two rows of the 3 x 2 grid the other ports use. }
  CellW = 440;
  CellH = 212;
  GapX = 8;
  GapY = 8;
  MarginX = 8;
  MarginY = 7;
  SheetW = 1352;
  SheetH = 446;
  { the surround is the blue-ish black of the reference card, not the reddish
    one an $001A120E literal gives once it is read as a TRColor }
  SheetBg = TRColor($000E121A);
var
  Big, Sub: TLearnCanvas;
  Bmp: TBitmap;
  Stream: TMemoryStream;
  I, Col, Row, X, Y: Integer;
begin
  Big := NewLearnCanvas;
  try
    { pixel coordinates: the sheet is assembled 1:1, no design scaling }
    Big.DesignWidth := SheetW;
    Big.DesignHeight := SheetH;
    Big.SetSize(SheetW, SheetH, SheetBg);

    Sub := NewLearnCanvas;
    try
      Sub.NativeText := True;
      Sub.FontFace := 'Microsoft YaHei UI';
      for I := 0 to FastPageCount - 1 do
        begin
          { Render at the design size and shrink the finished page into the
            cell.  Composing straight into a 440x212 canvas makes LearnCanvas
            scale every glyph as it draws, which keeps the strokes crisp and
            heavy; the reference card is clearly a shrunken full page (its text
            is dimmer and thinner at the same positions, its background is bit
            identical), so the page is rendered at 1440x690 first and averaged
            down here. }
          Sub.DesignWidth := FastDesignW;
          Sub.DesignHeight := FastDesignH;
          Sub.SetSize(FastDesignW, FastDesignH, $001A120E);
          FScene.Render(Sub, FastDesignW, FastDesignH, I);
          Sub.Flush;
          Col := I mod 3;
          Row := I div 3;
          X := MarginX + Col * (CellW + GapX);
          Y := MarginY + Row * (CellH + GapY);
          Big.DrawRaster(Sub.Raster, RectV2(0, 0, FastDesignW, FastDesignH),
            RectV2(X, Y, X + CellW, Y + CellH), True, 255);
        end;
    finally
      Sub.Free;
    end;
    Big.Flush;

    Bmp := TBitmap.Create;
    try
      Bmp.PixelFormat := pf24bit;
      Stream := TMemoryStream.Create;
      try
        Big.Raster.SaveToBmp24Stream(Stream);
        Stream.Position := 0;
        Bmp.LoadFromStream(Stream);
      finally
        Stream.Free;
      end;
      SaveBitmapAs(Bmp, AFile);
    finally
      Bmp.Free;
    end;
  finally
    Big.Free;
  end;
end;

end.
