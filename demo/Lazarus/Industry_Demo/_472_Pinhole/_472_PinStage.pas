unit _472_PinStage;

{

  472 - the stage behind the window.

  TPinScene owns the raster, the detection, the matching against the planted
  truth and the four page compositions.  This unit is only the pipe:

    * it owns the software canvas and the bitmap the paint box blits;
    * it asks the scene to draw one page at the design size;
    * it reads the scene's own report, so the strip in the window shows exactly
      the numbers the pages show - one source of numbers, no second opinion;
    * it writes the hole list as CSV, because that list is the artefact an
      engineer would actually carry to the line.

  The five cells are parsed from two lines the scene formats itself; a missing
  field reads zero rather than inventing a value.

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
  _472_PinScene;

const
  PinPageCountWin = 4;
  PinPageNames: array [0 .. PinPageCountWin - 1] of string =
    ('总览', '孔径谱', '辨灰尘', '判定');
  PinDesignW = 1440;
  PinDesignH = 690;

type
  TPinKpi = record
    Matched: Integer;
    Planted: Integer;
    FalseAlarms: Integer;
    MaxUm: Double;
    PerM2: Double;
    Blobs: Integer;
    Verdict: string;
    FrameMs: Double;
    CsvRows: Integer;
  end;

  TPinStage = class
  private
    FScene: TPinScene;
    FCanvas: TLearnCanvas;
    FBitmap: TBitmap;
    FPage: Integer;
    FW, FH: Integer;
    FMs: Double;
    FReport: string;
    FKpi: TPinKpi;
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
    property Kpi: TPinKpi read FKpi;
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

constructor TPinStage.Create;
begin
  inherited Create;
  FBitmap := TBitmap.Create;
  FBitmap.PixelFormat := pf24bit;
  FCanvas := NewLearnCanvas;
  { the built-in DrawEngine font is ASCII only; every label here is Chinese }
  FCanvas.NativeText := True;
  FCanvas.FontFace := 'Microsoft YaHei UI';

  FScene := TPinScene.Create;
  FScene.Prepare;
  FReport := FScene.Report;
  ParseReport;
  FPage := 0;
end;

destructor TPinStage.Destroy;
begin
  { the scene holds TMRaster objects that must go back to the Z.Core pool while
    that pool is still alive }
  FreeAndNil(FScene);
  FreeAndNil(FCanvas);
  FreeAndNil(FBitmap);
  inherited Destroy;
end;

procedure TPinStage.ParseReport;
var
  Lines: TStringList;
  I: Integer;
  S, Part: string;
  V: TArray<Double>;
begin
  FKpi.Matched := 0;
  FKpi.Planted := 0;
  FKpi.FalseAlarms := 0;
  FKpi.MaxUm := 0;
  FKpi.PerM2 := 0;
  FKpi.Blobs := 0;
  FKpi.Verdict := '';
  FKpi.FrameMs := 0;
  FKpi.CsvRows := 0;

  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];

        { "472 pinhole  strip 1200x360  50 um/px  60.0 x 18.0 mm  holes 7/8
           false 1  max 205 um  per m2 6481  verdict FAIL  frame 96 ms" }
        if (Pos('pinhole', S) > 0) and (Pos('verdict', S) > 0) then
          begin
            V := NumbersIn(SliceAfter(S, 'holes ', 'false'));
            if Length(V) >= 2 then
              begin
                FKpi.Matched := Round(V[0]);
                FKpi.Planted := Round(V[1]);
              end;
            V := NumbersIn(SliceAfter(S, 'false ', 'max'));
            if Length(V) >= 1 then
                FKpi.FalseAlarms := Round(V[0]);
            V := NumbersIn(SliceAfter(S, 'max ', 'um'));
            if Length(V) >= 1 then
                FKpi.MaxUm := V[0];
            V := NumbersIn(SliceAfter(S, 'per m2 ', 'verdict'));
            if Length(V) >= 1 then
                FKpi.PerM2 := V[0];
            Part := SliceAfter(S, 'verdict ', ' frame');
            FKpi.Verdict := Trim(Part);
            V := NumbersIn(SliceAfter(S, 'frame ', 'ms'));
            if Length(V) >= 1 then
                FKpi.FrameMs := V[0];
            Continue;
          end;

        { "blobs 41  holes 8  dust 31  scratch 2  stain 0" }
        if Pos('blobs ', S) = 1 then
          begin
            V := NumbersIn(SliceAfter(S, 'blobs ', 'holes'));
            if Length(V) >= 1 then
                FKpi.Blobs := Round(V[0]);
          end;
      end;
  finally
    Lines.Free;
  end;
end;

procedure TPinStage.Layout(const AW, AH: Integer);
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
  FCanvas.DesignWidth := PinDesignW;
  FCanvas.DesignHeight := PinDesignH;
  FCanvas.SetSize(FW, FH, $001A120E);
  FScene.Render(FCanvas, PinDesignW, PinDesignH, FPage);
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

procedure TPinStage.SetPage(const AValue: Integer);
begin
  if (AValue < 0) or (AValue >= PinPageCountWin) then
      Exit;
  FPage := AValue;
  { force a full re-raster even when the raster size did not change }
  FW := 0;
  FH := 0;
end;

procedure TPinStage.SaveCsv(const AFile: string);
begin
  FScene.WriteCsv(AFile);
end;

procedure TPinStage.SavePage(const AFile: string);
begin
  if (FBitmap.Width < 2) or (FBitmap.Height < 2) then
      Exit;
  SaveBitmapAs(FBitmap, AFile);
end;

end.
