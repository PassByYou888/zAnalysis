unit _463_FabStage;

{

  463 - the stage behind the window.

  The measurement code is not mine and is not touched here: TFabricScene (the
  author's scene unit) holds the ten photographs, the eight operators, the five
  clean cloths, the K sweep and the six page compositions.  This unit is only
  the pipe between that scene and the window:

    * it owns the software canvas and the bitmap the paint box blits;
    * it asks the scene to draw one page into that bitmap at a given size;
    * it parses the scene's own report so the strip on top shows the same
      numbers the pages show, without a second copy of the arithmetic.

  Why the numbers are parsed instead of exposed: the scene keeps them private
  and reports them as text.  Re-deriving them here would create a second
  source of truth that can drift; reading the author's report keeps one.

  Ported from S:\Industry_Demo\_463_FabricDefect\_463_FabStage.pas.  Two changes
  only: Vcl.Imaging.pngimage is gone (IndustryDemo.Host.SaveBitmapAs writes a
  real png through TFPMemoryImage, because this LCL install has no pngimage or
  Jpeg unit), and System.* / Vcl.* became plain unit names.

}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Math, StrUtils,
  Graphics,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas,
  IndustryDemo.Host,
  _463_FabricScene;

const
  FabPageCount = 6;
  { The pages are composed for this canvas; the scene hard-codes card rectangles
    in these coordinates (cards 20..720, table 732..1072, note 1084..), so the
    raster is produced in design space and the canvas maps it onto the window. }
  FabDesignW = 1440;
  FabDesignH = 690;
  FabPageNames: array [0 .. FabPageCount - 1] of string =
    ('一图', '谱系', '八算', '同门限', '极限', '落地');

type
  { The four cells of the strip.  Filled once, from the author's report. }
  TFabKpi = record
    Hits: Integer;          { defects the eight operators actually reported }
    Points: Integer;        { summed evidence, the four point rule's currency }
    FrameMs: Integer;       { one 800x533 frame, CPU, single thread }
    ClothHit: Integer;      { clean cloths where the planted hole was found }
    ClothTotal: Integer;
    FalseAlarms: Integer;   { false alarms over the five clean cloths }
    Missed: string;         { what the frame could not decide }
    PhotoError: Boolean;
  end;

  TFabStage = class
  private
    FScene: TFabricScene;
    FCanvas: TLearnCanvas;
    FBitmap: TBitmap;
    FPage: Integer;
    FW, FH: Integer;
    FMs: Double;
    FReport: string;
    FKpi: TFabKpi;
    procedure ParseReport;
  public
    constructor Create;
    destructor Destroy; override;
    { Re-rasterises the current page.  Cheap to call on every resize: the scene
      keeps its measurements, only the composition runs again. }
    procedure Layout(const AW, AH: Integer);
    procedure SetPage(const AValue: Integer);
    procedure Step(const ADelta: Integer);
    { Writes the current page as a PNG at its current raster size. }
    procedure SavePage(const AFile: string);
    { The whole report, exactly as the scene wrote it. }
    property Report: string read FReport;
    property Bitmap: TBitmap read FBitmap;
    property Page: Integer read FPage;
    property PageMs: Double read FMs;
    property Kpi: TFabKpi read FKpi;
  end;

implementation

constructor TFabStage.Create;
begin
  inherited Create;
  FBitmap := TBitmap.Create;
  FBitmap.PixelFormat := pf24bit;
  FCanvas := NewLearnCanvas;
  { The built-in DrawEngine font is ASCII only; every label here is Chinese. }
  FCanvas.NativeText := True;
  FCanvas.FontFace := 'Microsoft YaHei UI';

  FScene := TFabricScene.Create;
  FScene.Prepare;
  FReport := FScene.Report;
  ParseReport;
  FPage := 0;
end;

destructor TFabStage.Destroy;
begin
  { Order matters: the scene holds TMRaster objects that must go back to the
    Z.Core pool while that pool is still alive. }
  FreeAndNil(FScene);
  FreeAndNil(FCanvas);
  FreeAndNil(FBitmap);
  inherited Destroy;
end;

procedure TFabStage.ParseReport;
var
  Lines: TStringList;
  I, P: Integer;
  S: string;

  function IntAfter(const AText: string; const AKey: string): Integer;
  var
    Q: Integer;
    T: string;
  begin
    Result := 0;
    Q := Pos(AKey, AText);
    if Q = 0 then
        Exit;
    { a dedicated local: reusing the loop's S here would clobber the line the
      caller is still scanning }
    T := Trim(Copy(AText, Q + Length(AKey), MaxInt));
    Q := 1;
    while (Q <= Length(T)) and CharInSet(T[Q], ['0' .. '9']) do
        Inc(Q);
    Result := StrToIntDef(Copy(T, 1, Q - 1), 0);
  end;

begin
  FKpi.Hits := 0;
  FKpi.Points := 0;
  FKpi.FrameMs := 0;
  FKpi.ClothHit := 0;
  FKpi.ClothTotal := 0;
  FKpi.FalseAlarms := 0;
  FKpi.Missed := '';
  FKpi.PhotoError := Pos('PHOTOS_MISSING', FReport) > 0;

  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];
        { first line: "463 cloth defects  800x533  period 5.0 x 7.0 px  hits 7  points 24  frame 1094 ms" }
        if (FKpi.Hits = 0) and (Pos('hits ', S) > 0) and (Pos('frame', S) > 0) then
          begin
            FKpi.Hits := IntAfter(S, 'hits ');
            FKpi.Points := IntAfter(S, 'points ');
            FKpi.FrameMs := IntAfter(S, 'frame ');
            Continue;
          end;
        { "  cloth 3  clean FP 3  planted hole hits 1  875 ms" }
        if Pos('clean FP', S) > 0 then
          begin
            Inc(FKpi.FalseAlarms, IntAfter(S, 'clean FP '));
            Inc(FKpi.ClothTotal);
            if IntAfter(S, 'planted hole hits ') > 0 then
                Inc(FKpi.ClothHit);
            Continue;
          end;
        { "detected 5/6: ..." }
        if Pos('detected ', S) = 1 then
          begin
            P := Pos('/', S);
            if P > 0 then
              begin
                FKpi.ClothHit := StrToIntDef(Trim(Copy(S, 10, P - 10)), 0);
                FKpi.ClothTotal := StrToIntDef(Trim(Copy(S, P + 1, 3)), 0);
              end;
            Continue;
          end;
        if Pos('missed:', S) = 1 then
            FKpi.Missed := Trim(Copy(S, 8, MaxInt));
      end;
  finally
    Lines.Free;
  end;

  if FKpi.ClothTotal = 0 then
      FKpi.ClothTotal := 6;
end;

procedure TFabStage.Layout(const AW, AH: Integer);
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
  FCanvas.DesignWidth := FabDesignW;
  FCanvas.DesignHeight := FabDesignH;
  FCanvas.SetSize(FW, FH, $001A120E);
  FScene.Render(FCanvas, FabDesignW, FabDesignH, FPage);
  FCanvas.Flush;

  { 24 bit BMP: a lossless hand-off with no alpha channel for TBitmap to
    premultiply into grey fringes along every text edge. }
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
end;

procedure TFabStage.SetPage(const AValue: Integer);
begin
  if (AValue < 0) or (AValue >= FabPageCount) then
      Exit;
  FPage := AValue;
  { force a full re-raster even when the raster size did not change }
  FW := 0;
  FH := 0;
end;

procedure TFabStage.Step(const ADelta: Integer);
begin
  SetPage((FPage + ADelta + FabPageCount) mod FabPageCount);
end;

procedure TFabStage.SavePage(const AFile: string);
begin
  if (FBitmap.Width < 2) or (FBitmap.Height < 2) then
      Exit;
  { one writer for png and jpg, the same one every other port uses }
  SaveBitmapAs(FBitmap, AFile);
end;

end.
