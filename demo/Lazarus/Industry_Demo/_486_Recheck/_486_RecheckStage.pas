unit _486_RecheckStage;

{

  486 - the stage behind the window.

  TRecheckScene owns one lot of 60000 parts, each with a true deviation, and
  simulates four inspection policies on the same lot:

    0  one look, ship what passes
    1  one look, then recheck every reject
    3  one look, then three rechecks for every reject
    Y  nine rechecks - past the point of diminishing returns
    F  the fine gauge, one look
    F3 the fine gauge plus three rechecks

  The scene's rule for rechecking is "any pass releases", which is exactly what
  a line does when it rechecks rejects.  It is also why rechecking makes the
  escape rate worse: a part that is out of spec has a fixed probability of
  passing each look, so more looks means more chances to be released, and the
  shipped population becomes cleaner on paper and dirtier in fact.

  This unit is only the pipe: canvas, bitmap, the scene's one report line, CSV.
  The cells in the window read the same report the pages read.

  The author's stage banner says "482" - another copy-paste leftover; the report
  line says `486 recheck` and the fields below are 486's own.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math, Graphics,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas,
  IndustryDemo.Host,
  _486_RecheckScene;

const
  RecheckPageCountWin = 6;
  RecheckPageNames: array [0 .. RecheckPageCountWin - 1] of string =
    ('总览', '为什么', '单调', '口径', '逐件', '出口');
  RecheckDesignW = 1440;
  RecheckDesignH = 690;

type
  TRecheckKpi = record
    Parts: Integer;        { parts in the lot }
    Esc0: Double;          { percent of shipped parts out of spec, one look }
    Esc1: Double;          { ..., one recheck }
    Esc3: Double;          { ..., three rechecks }
    EscY: Double;          { ..., nine rechecks }
    EscF: Double;          { fine gauge, one look }
    EscF3: Double;         { fine gauge plus three rechecks }
    DefRate: Double;       { percent of the lot out of spec - the ceiling }
    Ship0: Double;         { percent shipped, one look }
    Ship3: Double;         { percent shipped, three rechecks }
    Tol: Double;           { drawing tolerance, half width }
    Verdict: string;       { RECHECK-WORSE }
  end;

  TRecheckStage = class
  private
    FScene: TRecheckScene;
    FCanvas: TLearnCanvas;
    FBitmap: TBitmap;
    FPage: Integer;
    FW, FH: Integer;
    FMs: Double;
    FReport: string;
    FKpi: TRecheckKpi;
    procedure ParseReport;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Layout(const AW, AH: Integer);
    procedure SetPage(const AValue: Integer);
    procedure SavePage(const AFile: string);
    procedure SaveCsv(const AFile: string);
    property Report: string read FReport;
    property Bitmap: TBitmap read FBitmap;
    property Page: Integer read FPage;
    property PageMs: Double read FMs;
    property Kpi: TRecheckKpi read FKpi;
  end;

implementation

{ every number in S, in the order it appears - the author's scanner }
function NumbersIn(const S: string): TArray<Double>;
var
  I, N, L: Integer;
  Tok: string;
  List: TArray<Double>;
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
      if (Tok <> '') and (Tok <> '-') and (Tok <> '.') then
        begin
          SetLength(List, N + 1);
          List[N] := StrToFloatDef(Tok, 0);
          Inc(N);
        end;
    end;
  Result := List;
end;

{ the text between AKey and AEnd, so a key cannot match inside a neighbour }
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

function OneNum(const S, AKey, AEnd: string): Integer;
var
  V: TArray<Double>;
begin
  V := NumbersIn(SliceAfter(S, AKey, AEnd));
  if Length(V) >= 1 then
      Result := Round(V[0])
  else
      Result := 0;
end;

{ every escape rate here is a percentage printed with %.2f (ship rates %.1f),
  so nothing may be rounded to an integer on the way in }
function OneReal(const S, AKey, AEnd: string): Double;
var
  V: TArray<Double>;
begin
  V := NumbersIn(SliceAfter(S, AKey, AEnd));
  if Length(V) >= 1 then
      Result := V[0]
  else
      Result := 0;
end;

constructor TRecheckStage.Create;
begin
  inherited Create;
  FBitmap := TBitmap.Create;
  FBitmap.PixelFormat := pf24bit;
  FCanvas := NewLearnCanvas;
  { the built-in DrawEngine font is ASCII only; every label here is Chinese }
  FCanvas.NativeText := True;
  FCanvas.FontFace := 'Microsoft YaHei UI';

  FScene := TRecheckScene.Create;
  FScene.Prepare;
  FReport := FScene.Report;
  ParseReport;
  FPage := 0;
end;

destructor TRecheckStage.Destroy;
begin
  { the scene holds TMRaster objects that must go back to the Z.Core pool while
    that pool is still alive }
  FreeAndNil(FScene);
  FreeAndNil(FCanvas);
  FreeAndNil(FBitmap);
  inherited Destroy;
end;

procedure TRecheckStage.ParseReport;
var
  Lines: TStringList;
  I: Integer;
  S: string;
begin
  FKpi.Parts := 0;
  FKpi.Esc0 := 0;
  FKpi.Esc1 := 0;
  FKpi.Esc3 := 0;
  FKpi.EscY := 0;
  FKpi.EscF := 0;
  FKpi.EscF3 := 0;
  FKpi.DefRate := 0;
  FKpi.Ship0 := 0;
  FKpi.Ship3 := 0;
  FKpi.Tol := 0;
  FKpi.Verdict := '';

  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];

        { "486 recheck  parts 60000  esc0 0.68  esc1 0.94  esc3 1.31
           escy 2.10  escf 0.40  escf3 0.86  deff 2.30  ship0 89.6  ship3 98.9
           tol 0.12  verdict RECHECK-WORSE" }
        if (Pos('486 recheck', S) > 0) and (Pos('verdict', S) > 0) then
          begin
            FKpi.Parts := OneNum(S, 'parts ', 'esc0 ');
            FKpi.Esc0 := OneReal(S, 'esc0 ', 'esc1 ');
            FKpi.Esc1 := OneReal(S, 'esc1 ', 'esc3 ');
            FKpi.Esc3 := OneReal(S, 'esc3 ', 'escy ');
            FKpi.EscY := OneReal(S, 'escy ', 'escf ');
            FKpi.EscF := OneReal(S, 'escf ', 'escf3 ');
            FKpi.EscF3 := OneReal(S, 'escf3 ', 'deff ');
            FKpi.DefRate := OneReal(S, 'deff ', 'ship0 ');
            FKpi.Ship0 := OneReal(S, 'ship0 ', 'ship3 ');
            FKpi.Ship3 := OneReal(S, 'ship3 ', 'tol ');
            FKpi.Tol := OneReal(S, 'tol ', 'verdict ');
            FKpi.Verdict := Trim(SliceAfter(S, 'verdict ', ''));
            Continue;
          end;
      end;
  finally
    Lines.Free;
  end;
end;

procedure TRecheckStage.Layout(const AW, AH: Integer);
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
  FCanvas.DesignWidth := RecheckDesignW;
  FCanvas.DesignHeight := RecheckDesignH;
  FCanvas.SetSize(FW, FH, $001A120E);
  FScene.Render(FCanvas, RecheckDesignW, RecheckDesignH, FPage);
  FCanvas.Flush;

  { 24 bit BMP: a lossless hand-off with no alpha channel for TBitmap to
    premultiply into grey fringes along every text edge }
  Stream := TMemoryStream.Create;
  try
    FCanvas.Raster.SaveToBmp24Stream(Stream);
    Stream.Position := 0;
    FBitmap.Width := FW;
    FBitmap.Height := AH;
    FBitmap.LoadFromStream(Stream);
  finally
    Stream.Free;
  end;
  FMs := (Now - Start) * 24 * 60 * 60 * 1000;
end;

procedure TRecheckStage.SetPage(const AValue: Integer);
begin
  if (AValue < 0) or (AValue >= RecheckPageCountWin) then
      Exit;
  FPage := AValue;
  { force a full re-raster even when the raster size did not change }
  FW := 0;
  FH := 0;
end;

procedure TRecheckStage.SaveCsv(const AFile: string);
begin
  FScene.WriteCsv(AFile);
end;

procedure TRecheckStage.SavePage(const AFile: string);
begin
  if (FBitmap.Width < 2) or (FBitmap.Height < 2) then
      Exit;
  SaveBitmapAs(FBitmap, AFile);
end;

end.
