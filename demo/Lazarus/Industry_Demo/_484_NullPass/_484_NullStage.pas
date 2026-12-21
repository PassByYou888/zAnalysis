unit _484_NullStage;

{

  484 - the stage behind the window.

  TNullScene builds a lot of 24 parts where five parts never reached the gauge.
  The archive's rule is one line:

      if (Value = 0) or (Value <= 3.20) then PASS

  A missing measurement arrives as 0, and 0 satisfies `Value = 0`, so the blank
  passes.  Nothing errors, nothing logs, and the report's yield goes up while
  the real yield goes down.

  This unit is only the pipe:

    * it owns the software canvas and the bitmap the paint box blits;
    * it asks the scene to draw one page at the design size;
    * it reads the scene's own report, so the strip in the window shows exactly
      the numbers the pages show - one source of numbers, no second opinion;
    * it writes the per-part table as CSV.

  No FrameMs: the report line has no timing, and a KPI field without a
  measurement behind it is a number that lies politely.

  Numbers go through NumbersIn, the author's scanner.  Nothing here is negative,
  but `limit %.2f` sits between two counts, so a token-wide conversion would
  still have read the wrong field.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math, Graphics,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas,
  IndustryDemo.Host,
  _484_NullScene;

const
  NullPageCountWin = 6;
  NullPageNames: array [0 .. NullPageCountWin - 1] of string =
    ('总览', '五片', '一行代码', '影响', '后果', '出口');
  NullDesignW = 1440;
  NullDesignH = 690;

type
  TNullKpi = record
    Parts: Integer;          { parts in the lot }
    Measured: Integer;       { parts that actually reached the gauge }
    Missing: Integer;        { parts with no reading at all }
    PassArc: Integer;        { parts the archive releases }
    PassTrue: Integer;       { parts that are actually good }
    Escape: Integer;         { missing parts already over the limit }
    MissOk: Integer;         { missing parts that were good anyway }
    RateArc: Integer;        { yield on paper, percent }
    RateTrue: Integer;       { yield in fact, percent }
    Verdict: string;         { NULL-PASSES / ... }
  end;

  TNullStage = class
  private
    FScene: TNullScene;
    FCanvas: TLearnCanvas;
    FBitmap: TBitmap;
    FPage: Integer;
    FW, FH: Integer;
    FMs: Double;
    FReport: string;
    FKpi: TNullKpi;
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
    property Kpi: TNullKpi read FKpi;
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

constructor TNullStage.Create;
begin
  inherited Create;
  FBitmap := TBitmap.Create;
  FBitmap.PixelFormat := pf24bit;
  FCanvas := NewLearnCanvas;
  { the built-in DrawEngine font is ASCII only; every label here is Chinese }
  FCanvas.NativeText := True;
  FCanvas.FontFace := 'Microsoft YaHei UI';

  FScene := TNullScene.Create;
  FScene.Prepare;
  FReport := FScene.Report;
  ParseReport;
  FPage := 0;
end;

destructor TNullStage.Destroy;
begin
  { the scene holds TMRaster objects that must go back to the Z.Core pool while
    that pool is still alive }
  FreeAndNil(FScene);
  FreeAndNil(FCanvas);
  FreeAndNil(FBitmap);
  inherited Destroy;
end;

procedure TNullStage.ParseReport;
var
  Lines: TStringList;
  I: Integer;
  S: string;
begin
  FKpi.Parts := 0;
  FKpi.Measured := 0;
  FKpi.Missing := 0;
  FKpi.PassArc := 0;
  FKpi.PassTrue := 0;
  FKpi.Escape := 0;
  FKpi.MissOk := 0;
  FKpi.RateArc := 0;
  FKpi.RateTrue := 0;
  FKpi.Verdict := '';

  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];

        { "484 null pass  parts 24  measured 19  missing 5  pass_arc 21
           pass_true 17  escape 3  miss_ok 2  rate_arc 88  rate_true 71
           limit 3.20  verdict NULL-PASSES" }
        if (Pos('484 null pass', S) > 0) and (Pos('verdict', S) > 0) then
          begin
            FKpi.Parts := OneNum(S, 'parts ', 'measured ');
            FKpi.Measured := OneNum(S, 'measured ', 'missing ');
            FKpi.Missing := OneNum(S, 'missing ', 'pass_arc ');
            FKpi.PassArc := OneNum(S, 'pass_arc ', 'pass_true ');
            FKpi.PassTrue := OneNum(S, 'pass_true ', 'escape ');
            FKpi.Escape := OneNum(S, 'escape ', 'miss_ok ');
            FKpi.MissOk := OneNum(S, 'miss_ok ', 'rate_arc ');
            FKpi.RateArc := OneNum(S, 'rate_arc ', 'rate_true ');
            FKpi.RateTrue := OneNum(S, 'rate_true ', 'limit ');
            FKpi.Verdict := Trim(SliceAfter(S, 'verdict ', ''));
            Continue;
          end;
      end;
  finally
    Lines.Free;
  end;
end;

procedure TNullStage.Layout(const AW, AH: Integer);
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
  FCanvas.DesignWidth := NullDesignW;
  FCanvas.DesignHeight := NullDesignH;
  FCanvas.SetSize(FW, FH, $001A120E);
  FScene.Render(FCanvas, NullDesignW, NullDesignH, FPage);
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

procedure TNullStage.SetPage(const AValue: Integer);
begin
  if (AValue < 0) or (AValue >= NullPageCountWin) then
      Exit;
  FPage := AValue;
  { force a full re-raster even when the raster size did not change }
  FW := 0;
  FH := 0;
end;

procedure TNullStage.SaveCsv(const AFile: string);
begin
  FScene.WriteCsv(AFile);
end;

procedure TNullStage.SavePage(const AFile: string);
begin
  if (FBitmap.Width < 2) or (FBitmap.Height < 2) then
      Exit;
  SaveBitmapAs(FBitmap, AFile);
end;

end.
