unit _473_AoiStage;

{

  473 - the stage behind the window.

  TAoiScene owns the raster, the board, the detection and the four page
  compositions.  This unit is only the pipe:

    * it owns the software canvas and the bitmap the paint box blits;
    * it asks the scene to draw one page at the design size;
    * it reads the scene's own report, so the strip in the window shows exactly
      the numbers the pages show - one source of numbers, no second opinion;
    * it writes the called-pad list as CSV, because that list is the artefact an
      engineer would carry back to the line.

  The cells are parsed from two lines the scene formats itself; a missing field
  reads zero rather than inventing a value.

  Port note: VCL's TPngImage is not in LCL, so SavePage hands the bitmap to
  IndustryDemo.Host.SaveBitmapAs, which writes PNG/JPG through LCL's own
  TPortableNetworkGraphic / TJPEGImage.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math, StrUtils, Types, Graphics,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas,
  IndustryDemo.Host,
  _473_AoiScene;

const
  AoiPageCountWin = 4;
  AoiPageNames: array [0 .. AoiPageCountWin - 1] of string =
    ('板面', '散点', '门限', '结论');
  AoiDesignW = 1440;
  AoiDesignH = 690;

type
  TAoiKpi = record
    Pads: Integer;
    Defects: Integer;        { planted pads }
    Found: Integer;
    FalseCalls: Integer;
    Bridges: Integer;
    MedianArea: Double;
    Verdict: string;
    FrameMs: Double;
  end;

  TAoiStage = class
  private
    FScene: TAoiScene;
    FCanvas: TLearnCanvas;
    FBitmap: TBitmap;
    FPage: Integer;
    FW, FH: Integer;
    FMs: Double;
    FReport: string;
    FKpi: TAoiKpi;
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
    property Kpi: TAoiKpi read FKpi;
  end;

implementation

{ every number in S, in the order it appears; a leading '-' is kept because a
  margin can be negative.  The scanner advances on every pass: a hyphen that
  does not start a number must not leave the index where it was. }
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

constructor TAoiStage.Create;
begin
  inherited Create;
  FBitmap := TBitmap.Create;
  FBitmap.PixelFormat := pf24bit;
  FCanvas := NewLearnCanvas;
  { the built-in DrawEngine font is ASCII only; every label here is Chinese }
  FCanvas.NativeText := True;
  FCanvas.FontFace := 'Microsoft YaHei UI';

  FScene := TAoiScene.Create;
  FScene.Prepare;
  FReport := FScene.Report;
  ParseReport;
  FPage := 0;
end;

destructor TAoiStage.Destroy;
begin
  { the scene holds TMRaster objects that must go back to the Z.Core pool while
    that pool is still alive }
  FreeAndNil(FScene);
  FreeAndNil(FCanvas);
  FreeAndNil(FBitmap);
  inherited Destroy;
end;

procedure TAoiStage.ParseReport;
var
  Lines: TStringList;
  I: Integer;
  S, Part: string;
  V: TArray<Double>;
begin
  FKpi.Pads := 0;
  FKpi.Defects := 0;
  FKpi.Found := 0;
  FKpi.FalseCalls := 0;
  FKpi.Bridges := 0;
  FKpi.MedianArea := 0;
  FKpi.Verdict := '';
  FKpi.FrameMs := 0;

  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];

        { "473 solder aoi  board 1200x620  pads 96  planted 10  found 10
           false 1  median 1400 px  verdict REJECT  frame 30 ms" }
        if (Pos('solder aoi', S) > 0) and (Pos('verdict', S) > 0) then
          begin
            V := NumbersIn(SliceAfter(S, 'pads ', 'planted'));
            if Length(V) >= 1 then
                FKpi.Pads := Round(V[0]);
            V := NumbersIn(SliceAfter(S, 'planted ', 'found'));
            if Length(V) >= 1 then
                FKpi.Defects := Round(V[0]);
            V := NumbersIn(SliceAfter(S, 'found ', 'false'));
            if Length(V) >= 1 then
                FKpi.Found := Round(V[0]);
            V := NumbersIn(SliceAfter(S, 'false ', 'median'));
            if Length(V) >= 1 then
                FKpi.FalseCalls := Round(V[0]);
            V := NumbersIn(SliceAfter(S, 'median ', 'px'));
            if Length(V) >= 1 then
                FKpi.MedianArea := V[0];
            Part := SliceAfter(S, 'verdict ', ' frame');
            FKpi.Verdict := Trim(Part);
            V := NumbersIn(SliceAfter(S, 'frame ', 'ms'));
            if Length(V) >= 1 then
                FKpi.FrameMs := V[0];
            Continue;
          end;

        { "kinds ok 86  low 3  bridge 4  tomb 1  void 2  bridges 2" }
        if Pos('kinds ', S) = 1 then
          begin
            V := NumbersIn(SliceAfter(S, 'bridges ', ''));
            if Length(V) >= 1 then
                FKpi.Bridges := Round(V[0]);
          end;
      end;
  finally
    Lines.Free;
  end;
end;

procedure TAoiStage.Layout(const AW, AH: Integer);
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
  FCanvas.DesignWidth := AoiDesignW;
  FCanvas.DesignHeight := AoiDesignH;
  FCanvas.SetSize(FW, FH, $001A120E);
  FScene.Render(FCanvas, AoiDesignW, AoiDesignH, FPage);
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

procedure TAoiStage.SetPage(const AValue: Integer);
begin
  if (AValue < 0) or (AValue >= AoiPageCountWin) then
      Exit;
  FPage := AValue;
  { force a full re-raster even when the raster size did not change }
  FW := 0;
  FH := 0;
end;

procedure TAoiStage.SaveCsv(const AFile: string);
begin
  FScene.WriteCsv(AFile);
end;

procedure TAoiStage.SavePage(const AFile: string);
begin
  if (FBitmap.Width < 2) or (FBitmap.Height < 2) then
      Exit;
  SaveBitmapAs(FBitmap, AFile);
end;

end.
