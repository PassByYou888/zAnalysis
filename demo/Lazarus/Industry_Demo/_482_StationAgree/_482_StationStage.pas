unit _482_StationStage;

{

  482 - the stage behind the window.

  TStationScene builds the measurement: 24 parts, each read twice at station A
  and twice at station B, then asks the only question that matters when two
  gauges are compared - do they agree?  High correlation is not agreement: two
  stations can rank the parts perfectly and still disagree on every borderline
  part, and the demo counts those flips.

  This unit is only the pipe:

    * it owns the software canvas and the bitmap the paint box blits;
    * it asks the scene to draw one page at the design size;
    * it reads the scene's own report, so the strip in the window shows exactly
      the numbers the pages show - one source of numbers, no second opinion;
    * it writes the per-part table as CSV.

  Note that this record has no FrameMs: the report line carries no timing, so
  inventing one would be a number with no measurement behind it.  The paint
  timing is published separately as PageMs.

  Numbers go through NumbersIn, the author's scanner: bias, sd, loa, tol, rpt
  and the two R2 values are all floats between keywords.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math, Graphics,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas,
  IndustryDemo.Host,
  _482_StationScene;

const
  StationPageCountWin = 6;
  StationPageNames: array [0 .. StationPageCountWin - 1] of string =
    ('总览', '散点', '一致性', '重复性', '判定', '出口');
  StationDesignW = 1440;
  StationDesignH = 690;

type
  TStationKpi = record
    Parts: Integer;          { parts in the lot, two repeats at each station }
    Bias: Double;            { mean difference B minus A, in levels }
    Sd: Double;              { standard deviation of that difference }
    Loa: Double;             { width of the 95 % limits of agreement }
    Tol: Double;             { the tolerance the plan allows }
    Flips: Integer;          { parts the two stations answer differently }
    FlipsCal: Integer;       { flips left after calibrating the bias away }
    RptA: Double;            { repeatability of station A, in levels }
    RptB: Double;            { repeatability of station B, in levels }
    R2: Double;              { correlation over the whole lot }
    R2Win: Double;           { correlation over the parts near the limit }
    WinN: Integer;           { how many parts are near the limit }
    Worst: Integer;          { the part with the largest difference }
    Outliers: Integer;       { differences outside the limits }
    Verdict: string;         { AGREE / NOT-AGREE / ... }
  end;

  TStationStage = class
  private
    FScene: TStationScene;
    FCanvas: TLearnCanvas;
    FBitmap: TBitmap;
    FPage: Integer;
    FW, FH: Integer;
    FMs: Double;
    FReport: string;
    FKpi: TStationKpi;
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
    property Kpi: TStationKpi read FKpi;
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

constructor TStationStage.Create;
begin
  inherited Create;
  FBitmap := TBitmap.Create;
  FBitmap.PixelFormat := pf24bit;
  FCanvas := NewLearnCanvas;
  { the built-in DrawEngine font is ASCII only; every label here is Chinese }
  FCanvas.NativeText := True;
  FCanvas.FontFace := 'Microsoft YaHei UI';

  FScene := TStationScene.Create;
  FScene.Prepare;
  FReport := FScene.Report;
  ParseReport;
  FPage := 0;
end;

destructor TStationStage.Destroy;
begin
  { the scene holds TMRaster objects that must go back to the Z.Core pool while
    that pool is still alive }
  FreeAndNil(FScene);
  FreeAndNil(FCanvas);
  FreeAndNil(FBitmap);
  inherited Destroy;
end;

procedure TStationStage.ParseReport;
var
  Lines: TStringList;
  I: Integer;
  S: string;
begin
  FKpi.Parts := 0;
  FKpi.Bias := 0;
  FKpi.Sd := 0;
  FKpi.Loa := 0;
  FKpi.Tol := 0;
  FKpi.Flips := 0;
  FKpi.FlipsCal := 0;
  FKpi.RptA := 0;
  FKpi.RptB := 0;
  FKpi.R2 := 0;
  FKpi.R2Win := 0;
  FKpi.WinN := 0;
  FKpi.Worst := 0;
  FKpi.Outliers := 0;
  FKpi.Verdict := '';

  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];

        { "482 station agreement  parts 24  bias 0.55  sd 0.31  loa 1.32
           tol 1.00  flips 6  flips_cal 3  rpt_a 0.07  rpt_b 0.46
           r2 0.86  r2_win 0.52  win_n 8  worst 17  outliers 1
           verdict NOT-AGREE" }
        if (Pos('482 station agreement', S) > 0) and (Pos('verdict', S) > 0) then
          begin
            FKpi.Parts := OneNum(S, 'parts ', 'bias ');
            FKpi.Bias := OneReal(S, 'bias ', 'sd ');
            FKpi.Sd := OneReal(S, 'sd ', 'loa ');
            FKpi.Loa := OneReal(S, 'loa ', 'tol ');
            FKpi.Tol := OneReal(S, 'tol ', 'flips ');
            FKpi.Flips := OneNum(S, 'flips ', 'flips_cal ');
            FKpi.FlipsCal := OneNum(S, 'flips_cal ', 'rpt_a ');
            FKpi.RptA := OneReal(S, 'rpt_a ', 'rpt_b ');
            FKpi.RptB := OneReal(S, 'rpt_b ', 'r2 ');
            FKpi.R2 := OneReal(S, 'r2 ', 'r2_win ');
            FKpi.R2Win := OneReal(S, 'r2_win ', 'win_n ');
            FKpi.WinN := OneNum(S, 'win_n ', 'worst ');
            FKpi.Worst := OneNum(S, 'worst ', 'outliers ');
            FKpi.Outliers := OneNum(S, 'outliers ', 'verdict ');
            FKpi.Verdict := Trim(SliceAfter(S, 'verdict ', ''));
            Continue;
          end;
      end;
  finally
    Lines.Free;
  end;
end;

procedure TStationStage.Layout(const AW, AH: Integer);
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
  FCanvas.DesignWidth := StationDesignW;
  FCanvas.DesignHeight := StationDesignH;
  FCanvas.SetSize(FW, FH, $001A120E);
  FScene.Render(FCanvas, StationDesignW, StationDesignH, FPage);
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

procedure TStationStage.SetPage(const AValue: Integer);
begin
  if (AValue < 0) or (AValue >= StationPageCountWin) then
      Exit;
  FPage := AValue;
  { force a full re-raster even when the raster size did not change }
  FW := 0;
  FH := 0;
end;

procedure TStationStage.SaveCsv(const AFile: string);
begin
  FScene.WriteCsv(AFile);
end;

procedure TStationStage.SavePage(const AFile: string);
begin
  if (FBitmap.Width < 2) or (FBitmap.Height < 2) then
      Exit;
  SaveBitmapAs(FBitmap, AFile);
end;

end.
