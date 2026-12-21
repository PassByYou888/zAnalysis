unit _479_ScratchStage;

{

  479 - the stage behind the window.

  TScratchScene owns the lens, the two dark-field lamps, the segment stitching,
  the zone split, the two specification scales and the six page compositions.
  This unit is only the pipe:

    * it owns the software canvas and the bitmap the paint box blits;
    * it asks the scene to draw one page at the design size;
    * it reads the scene's own report, so the strip in the window shows exactly
      the numbers the pages show - one source of numbers, no second opinion;
    * it writes the segment list as CSV, which is what a lens shop would keep
      next to the blank.

  Fields are parsed from the line the scene formats itself; a missing field
  reads zero rather than inventing a value.  The author's own stage used a
  first-number helper for six of these fields, which is safe here because each
  one is a single integer between two keywords - unlike 475, where a field
  carried three numbers and had to be read as a group.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math, StrUtils, Types, Graphics,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas,
  IndustryDemo.Host,
  _479_ScratchScene;

const
  ScratchPageCountWin = 6;
  ScratchPageNames: array [0 .. ScratchPageCountWin - 1] of string =
    ('总览', '号的来源', '规格', '区域与累计', '两盏灯', '出口');
  ScratchDesignW = 1440;
  ScratchDesignH = 690;

type
  TScratchKpi = record
    Regions: Integer;        { indications found, of 8 planted }
    Hits: Integer;           { indications that landed inside the tolerance }
    Merge: Integer;          { segments stitched across a lamp boundary }
    OneWay: Integer;         { indications only one lamp would have seen }
    ZoneOK: Integer;         { indications whose zone was right, of 8 }
    SpecOK: Integer;         { numbers within one grade of the reference, of 7 }
    Verdict: string;
    FrameMs: Double;
  end;

  TScratchStage = class
  private
    FScene: TScratchScene;
    FCanvas: TLearnCanvas;
    FBitmap: TBitmap;
    FPage: Integer;
    FW, FH: Integer;
    FMs: Double;
    FReport: string;
    FKpi: TScratchKpi;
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
    property Kpi: TScratchKpi read FKpi;
  end;

implementation

{ the first number between two keywords; a missing field reads zero }
function OneNum(const S, AKey, AEnd: string): Integer;
var
  Q, R, I, L: Integer;
  Tok: string;
begin
  Result := 0;
  Q := Pos(AKey, S);
  if Q = 0 then
      Exit;
  Tok := Copy(S, Q + Length(AKey), MaxInt);
  if AEnd <> '' then
    begin
      R := Pos(AEnd, Tok);
      if R > 0 then
          Tok := Copy(Tok, 1, R - 1);
    end;
  { walk to the first digit, then take the numeric run only: a field such as
    "zone 8/8  spec 7/7" carries a slash, and StrToIntDef on "8/8" would give
    zero - which is exactly the silent zero this port must not ship }
  L := Length(Tok);
  I := 1;
  while (I <= L) and not CharInSet(Tok[I], ['0' .. '9']) do
      Inc(I);
  if I > L then
      Exit;
  Q := I;
  while (I <= L) and CharInSet(Tok[I], ['0' .. '9', '.']) do
      Inc(I);
  Result := Round(StrToFloatDef(Copy(Tok, Q, I - Q), 0));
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

constructor TScratchStage.Create;
begin
  inherited Create;
  FBitmap := TBitmap.Create;
  FBitmap.PixelFormat := pf24bit;
  FCanvas := NewLearnCanvas;
  { the built-in DrawEngine font is ASCII only; every label here is Chinese }
  FCanvas.NativeText := True;
  FCanvas.FontFace := 'Microsoft YaHei UI';

  FScene := TScratchScene.Create;
  FScene.Prepare;
  FReport := FScene.Report;
  ParseReport;
  FPage := 0;
end;

destructor TScratchStage.Destroy;
begin
  { the scene holds TMRaster objects that must go back to the Z.Core pool while
    that pool is still alive }
  FreeAndNil(FScene);
  FreeAndNil(FCanvas);
  FreeAndNil(FBitmap);
  inherited Destroy;
end;

procedure TScratchStage.ParseReport;
var
  Lines: TStringList;
  I: Integer;
  S: string;
begin
  FKpi.Regions := 0;
  FKpi.Hits := 0;
  FKpi.Merge := 0;
  FKpi.OneWay := 0;
  FKpi.ZoneOK := 0;
  FKpi.SpecOK := 0;
  FKpi.Verdict := '';
  FKpi.FrameMs := 0;

  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];

        { "479 scratch dig  blobs 9  planted 8  hits 8  merged 2  oneway 1
           zone 8/8  spec 7/7  verdict REJECT  frame 140 ms" }
        if (Pos('scratch dig', S) > 0) and (Pos('verdict', S) > 0) then
          begin
            FKpi.Regions := OneNum(S, 'blobs ', 'planted');
            FKpi.Hits := OneNum(S, 'hits ', 'merged');
            FKpi.Merge := OneNum(S, 'merged ', 'oneway');
            FKpi.OneWay := OneNum(S, 'oneway ', 'zone');
            FKpi.ZoneOK := OneNum(S, 'zone ', 'spec');
            FKpi.SpecOK := OneNum(S, 'spec ', 'verdict');
            FKpi.Verdict := Trim(SliceAfter(S, 'verdict ', ' frame'));
            FKpi.FrameMs := StrToFloatDef(Trim(SliceAfter(S, 'frame ', 'ms')), 0);
            Continue;
          end;
      end;
  finally
    Lines.Free;
  end;
end;

procedure TScratchStage.Layout(const AW, AH: Integer);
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
  FCanvas.DesignWidth := ScratchDesignW;
  FCanvas.DesignHeight := ScratchDesignH;
  FCanvas.SetSize(FW, FH, $001A120E);
  FScene.Render(FCanvas, ScratchDesignW, ScratchDesignH, FPage);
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

procedure TScratchStage.SetPage(const AValue: Integer);
begin
  if (AValue < 0) or (AValue >= ScratchPageCountWin) then
      Exit;
  FPage := AValue;
  { force a full re-raster even when the raster size did not change }
  FW := 0;
  FH := 0;
end;

procedure TScratchStage.SaveCsv(const AFile: string);
begin
  FScene.WriteCsv(AFile);
end;

procedure TScratchStage.SavePage(const AFile: string);
begin
  if (FBitmap.Width < 2) or (FBitmap.Height < 2) then
      Exit;
  SaveBitmapAs(FBitmap, AFile);
end;

end.
