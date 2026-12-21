unit _489_TolStackStage;

{

  488 - the stage behind the window.

  TTolStackScene owns the three parts, the two hundred assemblies and the six
  page compositions.  This unit is only the pipe: a canvas, a bitmap the paint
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
  _489_TolStackScene;

const
  TolStackPageCount = 6;
  TolStackPageNames: array [0 .. TolStackPageCount - 1] of string =
    ('总览', '为什么', '曲线', '证书', '逐件', '出口');
  TolStackDesignW = 1440;
  TolStackDesignH = 690;

type
  TTolStackKpi = record
    Count: Integer;
    SdA: Double;
    SdB: Double;
    SdC: Double;
    CpA: Double;
    CpB: Double;
    CpC: Double;
    Rho: Double;
    SdSum: Double;
    SdRss: Double;
    SdCor: Double;
    PpmRss: Double;
    PpmCor: Double;
    PpmAct: Double;
    OutN: Integer;
    Margin: Double;
    Verdict: string;
  end;

  TTolStackStage = class
  private
    FScene: TTolStackScene;
    FCanvas: TLearnCanvas;
    FBitmap: TBitmap;
    FPage: Integer;
    FW, FH: Integer;
    FMs: Double;
    FReport: string;
    FKpi: TTolStackKpi;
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
    property Kpi: TTolStackKpi read FKpi;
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

constructor TTolStackStage.Create;
begin
  inherited Create;
  FBitmap := TBitmap.Create;
  FBitmap.PixelFormat := pf24bit;
  FCanvas := NewLearnCanvas;
  { the built-in DrawEngine font is ASCII only; every label here is Chinese }
  FCanvas.NativeText := True;
  FCanvas.FontFace := 'Microsoft YaHei UI';

  FScene := TTolStackScene.Create;
  FScene.Prepare;
  FReport := FScene.Report;
  ParseReport;
  FPage := 0;
end;

destructor TTolStackStage.Destroy;
begin
  FreeAndNil(FScene);
  FreeAndNil(FCanvas);
  FreeAndNil(FBitmap);
  inherited Destroy;
end;

procedure TTolStackStage.ParseReport;
var
  Lines: TStringList;
  I: Integer;
  S: string;
begin
  with FKpi do
    begin
      Count := 0;
      SdA := 0;
      SdB := 0;
      SdC := 0;
      CpA := 0;
      CpB := 0;
      CpC := 0;
      Rho := 0;
      SdSum := 0;
      SdRss := 0;
      SdCor := 0;
      PpmRss := 0;
      PpmCor := 0;
      PpmAct := 0;
      OutN := 0;
      Margin := 0;
      Verdict := '';
    end;
  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];
        if (Pos('489 tolstack', S) > 0) and (Pos('verdict', S) > 0) then
          begin
            FKpi.Count := OneNum(S, 'count ', 'sda ');
            FKpi.SdA := OneReal(S, 'sda ', 'sdb ');
            FKpi.SdB := OneReal(S, 'sdb ', 'sdc ');
            FKpi.SdC := OneReal(S, 'sdc ', 'cpa ');
            FKpi.CpA := OneReal(S, 'cpa ', 'cpb ');
            FKpi.CpB := OneReal(S, 'cpb ', 'cpc ');
            FKpi.CpC := OneReal(S, 'cpc ', 'rho ');
            FKpi.Rho := OneReal(S, 'rho ', 'ssum ');
            FKpi.SdSum := OneReal(S, 'ssum ', 'srss ');
            FKpi.SdRss := OneReal(S, 'srss ', 'scor ');
            FKpi.SdCor := OneReal(S, 'scor ', 'ppmrss ');
            FKpi.PpmRss := OneReal(S, 'ppmrss ', 'ppmcor ');
            FKpi.PpmCor := OneReal(S, 'ppmcor ', 'ppmact ');
            FKpi.PpmAct := OneReal(S, 'ppmact ', 'out ');
            FKpi.OutN := OneNum(S, 'out ', 'margin ');

            FKpi.Margin := OneReal(S, 'margin ', 'verdict ');
            FKpi.Verdict := Trim(SliceAfter(S, 'verdict ', ''));
            Continue;
          end;
      end;
  finally
    Lines.Free;
  end;
end;

procedure TTolStackStage.Layout(const AW, AH: Integer);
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
  FCanvas.DesignWidth := TolStackDesignW;
  FCanvas.DesignHeight := TolStackDesignH;
  FCanvas.SetSize(FW, FH, $001A120E);
  FScene.Render(FCanvas, TolStackDesignW, TolStackDesignH, FPage);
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

procedure TTolStackStage.SetPage(const AValue: Integer);
begin
  if (AValue < 0) or (AValue >= TolStackPageCount) then
      Exit;
  FPage := AValue;
  { force a full re-raster even when the raster size did not change }
  FW := 0;
  FH := 0;
end;

procedure TTolStackStage.SaveCsv(const AFile: string);
begin
  FScene.WriteCsv(AFile);
end;

procedure TTolStackStage.SavePage(const AFile: string);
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
