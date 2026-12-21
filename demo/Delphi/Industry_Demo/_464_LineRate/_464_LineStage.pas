unit _464_LineStage;

{

  464 - the stage behind the window.

  TLineRateScene (the author's unit) times one inspection line: it runs the
  whole measuring pass once on a real frame, once on a synthetic 8192 px band
  with and without an eight way strip split, and keeps the per-stage split.
  None of that arithmetic is repeated here.  This unit only

    * owns the software canvas and the bitmap the window blits,
    * asks the scene to draw one page at design size,
    * reads the scene's own report so the strip on the bottom shows the same
      milliseconds the pages show.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.StrUtils,
  Vcl.Graphics, Vcl.Imaging.pngimage,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas,
  _464_LineRateScene;

const
  LinePageCount = 5;
  LinePageNames: array [0 .. LinePageCount - 1] of string =
    ('预算', '趟数', '切条', '一条线', '落地');
  { The five pages are composed for this canvas: the scene hard-codes its
    panels in these coordinates, so the raster is produced in design space and
    the canvas maps it onto the window. }
  LineDesignW = 1440;
  LineDesignH = 690;

type
  { The five cells of the bottom strip.  Filled once, from the author's report. }
  TLineKpi = record
    BudgetMpx: Double;      { what a 100 m/min 8K line allows }
    MeasuredMpx: Double;    { single core, eight way strip split }
    MPerMin: Double;        { the same number folded into cloth speed }
    GapX: Double;           { budget / measured }
    MsWhole: Double;        { the 8K band, one piece }
    MsStrips8: Double;      { the 8K band, eight strips }
    PhotoError: Boolean;
  end;

  TLineStage = class
  private
    FScene: TLineRateScene;
    FCanvas: TLearnCanvas;
    FBitmap: TBitmap;
    FPage: Integer;
    FW, FH: Integer;
    FMs: Double;
    FReport: string;
    FKpi: TLineKpi;
    procedure ParseReport;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Layout(const AW, AH: Integer);
    procedure SetPage(const AValue: Integer);
    procedure SavePage(const AFile: string);
    property Report: string read FReport;
    property Bitmap: TBitmap read FBitmap;
    property Page: Integer read FPage;
    property PageMs: Double read FMs;
    property Kpi: TLineKpi read FKpi;
  end;

implementation

constructor TLineStage.Create;
begin
  inherited Create;
  FBitmap := TBitmap.Create;
  FBitmap.PixelFormat := pf24bit;
  FCanvas := NewLearnCanvas;
  { the built-in DrawEngine font is ASCII only; every label here is Chinese }
  FCanvas.NativeText := True;
  FCanvas.FontFace := 'Microsoft YaHei UI';

  FScene := TLineRateScene.Create;
  FScene.Prepare;
  FReport := FScene.Report;
  ParseReport;
  FPage := 0;
end;

destructor TLineStage.Destroy;
begin
  { the scene holds TMRaster objects that must go back to the Z.Core pool while
    that pool is still alive }
  FreeAndNil(FScene);
  FreeAndNil(FCanvas);
  FreeAndNil(FBitmap);
  inherited Destroy;
end;

procedure TLineStage.ParseReport;
var
  Lines: TStringList;
  I: Integer;
  S: string;

  { first number that follows AKey on this line, or ADefault when absent }
  function NumAfter(const AText, AKey: string; const ADefault: Double): Double;
  var
    Q, K: Integer;
    T: string;
  begin
    Result := ADefault;
    Q := Pos(AKey, AText);
    if Q = 0 then
        Exit;
    T := Trim(Copy(AText, Q + Length(AKey), MaxInt));
    K := 1;
    while (K <= Length(T)) and not CharInSet(T[K], ['0' .. '9', '-', '.']) do
        Inc(K);
    T := Copy(T, K, MaxInt);
    K := 1;
    while (K <= Length(T)) and CharInSet(T[K], ['0' .. '9', '.', '-']) do
        Inc(K);
    Result := StrToFloatDef(Copy(T, 1, K - 1), ADefault);
  end;

begin
  FKpi.BudgetMpx := 0;
  FKpi.MeasuredMpx := 0;
  FKpi.MPerMin := 0;
  FKpi.GapX := 0;
  FKpi.MsWhole := 0;
  FKpi.MsStrips8 := 0;
  FKpi.PhotoError := Pos('PHOTO_MISSING', FReport) > 0;

  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];
        { "464 line rate  band 8192x224  1.84 Mpx  whole 4797 ms (0.38 Mpx/s)  strips8 2797 ms (0.66 Mpx/s)" }
        if (FKpi.MsWhole = 0) and (Pos('whole ', S) > 0) and (Pos('strips8', S) > 0) then
          begin
            FKpi.MsWhole := NumAfter(S, 'whole ', 0);
            FKpi.MsStrips8 := NumAfter(S, 'strips8 ', 0);
            Continue;
          end;
        { "budget 137 Mpx/s at 100 m/min; measured 0.66 Mpx/s = 0.5 m/min; gap 206.9x" }
        if Pos('budget ', S) = 1 then
          begin
            FKpi.BudgetMpx := NumAfter(S, 'budget ', 0);
            FKpi.MeasuredMpx := NumAfter(S, 'measured ', 0);
            FKpi.MPerMin := NumAfter(S, '= ', 0);
            FKpi.GapX := NumAfter(S, 'gap ', 0);
          end;
      end;
  finally
    Lines.Free;
  end;
end;

procedure TLineStage.Layout(const AW, AH: Integer);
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
  FCanvas.DesignWidth := LineDesignW;
  FCanvas.DesignHeight := LineDesignH;
  FCanvas.SetSize(FW, FH, $001A120E);
  FScene.Render(FCanvas, LineDesignW, LineDesignH, FPage);
  FCanvas.Flush;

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
end;

procedure TLineStage.SetPage(const AValue: Integer);
begin
  if (AValue < 0) or (AValue >= LinePageCount) then
      Exit;
  FPage := AValue;
  { force a full re-raster even when the raster size did not change }
  FW := 0;
  FH := 0;
end;

procedure TLineStage.SavePage(const AFile: string);
begin
  if (FBitmap.Width < 2) or (FBitmap.Height < 2) then
      Exit;
  with TPngImage.Create do
    try
      Assign(FBitmap);
      SaveToFile(AFile);
    finally
      Free;
    end;
end;

end.
