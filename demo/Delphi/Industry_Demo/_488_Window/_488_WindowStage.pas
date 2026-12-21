unit _488_WindowStage;

{

  488 - the stage behind the window.

  TWindowScene owns the 2400 pieces, the six sampler forms and the six page
  compositions.  This unit is only the pipe: a canvas, a bitmap the paint box
  blits, the scene's one report line parsed into cells, and the piece table as
  CSV.  The cells read the same report the pages read, so there is one set of
  numbers.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.Types,
  Vcl.Graphics, Vcl.Imaging.pngimage,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas,
  _488_WindowScene;

const
  WindowPageCountWin = 6;
  WindowPageNames: array [0 .. WindowPageCountWin - 1] of string =
    ('总览', '为什么', '曲线', '证书', '逐窗口', '出口');
  WindowDesignW = 1440;
  WindowDesignH = 690;

type
  TWindowKpi = record
    Pieces: Integer;
    Hours: Double;
    Cp5: Double;
    Cp10: Double;
    Cp25: Double;
    Cp50: Double;
    Cp100: Double;
    Cp200: Double;
    S5: Double;
    S100: Double;
    Stot: Double;
    CpTot: Double;
    Tol: Double;
    Verdict: string;
  end;

  TWindowStage = class
  private
    FScene: TWindowScene;
    FCanvas: TLearnCanvas;
    FBitmap: TBitmap;
    FPage: Integer;
    FW, FH: Integer;
    FMs: Double;
    FReport: string;
    FKpi: TWindowKpi;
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
    property Kpi: TWindowKpi read FKpi;
  end;

implementation

{ every number in S, in the order it appears }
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
  Result := 0;
  V := NumbersIn(SliceAfter(S, AKey, AEnd));
  if Length(V) >= 1 then
      Result := Round(V[0]);
end;

function OneReal(const S, AKey, AEnd: string): Double;
var
  V: TArray<Double>;
begin
  Result := 0;
  V := NumbersIn(SliceAfter(S, AKey, AEnd));
  if Length(V) >= 1 then
      Result := V[0];
end;

constructor TWindowStage.Create;
begin
  inherited Create;
  FBitmap := TBitmap.Create;
  FBitmap.PixelFormat := pf24bit;
  FCanvas := NewLearnCanvas;
  { the built-in DrawEngine font is ASCII only; every label here is Chinese }
  FCanvas.NativeText := True;
  FCanvas.FontFace := 'Microsoft YaHei UI';

  FScene := TWindowScene.Create;
  FScene.Prepare;
  FReport := FScene.Report;
  ParseReport;
  FPage := 0;
end;

destructor TWindowStage.Destroy;
begin
  FreeAndNil(FScene);
  FreeAndNil(FCanvas);
  FreeAndNil(FBitmap);
  inherited Destroy;
end;

procedure TWindowStage.ParseReport;
var
  Lines: TStringList;
  I: Integer;
  S: string;
begin
  with FKpi do
    begin
      Pieces := 0;
      Hours := 0;
      Cp5 := 0;
      Cp10 := 0;
      Cp25 := 0;
      Cp50 := 0;
      Cp100 := 0;
      Cp200 := 0;
      S5 := 0;
      S100 := 0;
      Stot := 0;
      CpTot := 0;
      Tol := 0;
      Verdict := '';
    end;
  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];
        if (Pos('488 window', S) > 0) and (Pos('verdict', S) > 0) then
          begin
            FKpi.Pieces := OneNum(S, 'pieces ', 'hours ');
            FKpi.Hours := OneReal(S, 'hours ', 'cp5 ');
            FKpi.Cp5 := OneReal(S, 'cp5 ', 'cp10 ');
            FKpi.Cp10 := OneReal(S, 'cp10 ', 'cp25 ');
            FKpi.Cp25 := OneReal(S, 'cp25 ', 'cp50 ');
            FKpi.Cp50 := OneReal(S, 'cp50 ', 'cp100 ');
            FKpi.Cp100 := OneReal(S, 'cp100 ', 'cp200 ');
            FKpi.Cp200 := OneReal(S, 'cp200 ', 's5 ');
            FKpi.S5 := OneReal(S, 's5 ', 's100 ');
            FKpi.S100 := OneReal(S, 's100 ', 'stot ');
            FKpi.Stot := OneReal(S, 'stot ', 'cptot ');
            FKpi.CpTot := OneReal(S, 'cptot ', 'tol ');
            FKpi.Tol := OneReal(S, 'tol ', 'verdict ');
            FKpi.Verdict := Trim(SliceAfter(S, 'verdict ', ''));
            Continue;
          end;
      end;
  finally
    Lines.Free;
  end;
end;

procedure TWindowStage.Layout(const AW, AH: Integer);
var
  Stream: TMemoryStream;
  Start: TDateTime;
begin
  if (AW = FW) and (AH = FH) and (FBitmap.Width = AW) and
     (FBitmap.Height = AH) then
      Exit;
  FW := AW;
  FH := AH;
  if (FW < 64) or (FH < 64) then
      Exit;

  Start := Now;
  FCanvas.DesignWidth := WindowDesignW;
  FCanvas.DesignHeight := WindowDesignH;
  FCanvas.SetSize(FW, FH, $001A120E);
  FScene.Render(FCanvas, WindowDesignW, WindowDesignH, FPage);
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

procedure TWindowStage.SetPage(const AValue: Integer);
begin
  if (AValue < 0) or (AValue >= WindowPageCountWin) then
      Exit;
  FPage := AValue;
  { force a full re-raster even when the raster size did not change }
  FW := 0;
  FH := 0;
end;

procedure TWindowStage.SaveCsv(const AFile: string);
begin
  FScene.WriteCsv(AFile);
end;

procedure TWindowStage.SavePage(const AFile: string);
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
