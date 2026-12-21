unit _489_TolStackStage;

{

  489 - the stage behind the window.

  TTolStackScene owns three shaft sleeves, 200 assemblies and the six page
  compositions.  Each sleeve is 5.000 +/-0.05 and the groove that takes the
  stack is 15.050 wide, so the whole allowance is 0.050 across three parts.

  Every sleeve is individually capable: three Cp values around 1.1, zero pieces
  out of tolerance in each incoming lot.  The classical tolerance stack says the
  assembly sigma is the root-sum-square of the three sigmas, which predicts a
  couple of percent of stacks that will not fit.  But the three sleeves are not
  independent - same heat, same shop temperature, same grinder - and the measured
  correlation is strongly positive.  Positively correlated errors add, not
  cancel: the real stack sigma is the plain sum, roughly sqrt(3) times the RSS
  figure, and the interference rate is several times the prediction.

  This unit is only the pipe: canvas, bitmap, the scene's one report line, CSV.

  The sigmas print %.5f, the Cp values %.2f, rho %.3f, the ppm values %.0f and
  the margin %.3f, so every field except count/out is read with OneReal.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math, Graphics,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas,
  IndustryDemo.Host,
  _489_TolStackScene;

const
  TolStackPageCount = 6;
  TolStackPageNames: array [0 .. TolStackPageCount - 1] of string =
    ('总览', '为什么', '曲线', '证书', '逐件', '出口');
  TolStackDesignW = 1440;
  TolStackDesignH = 690;

type
  TTolStackKpi = record
    Count: Integer;        { assemblies }
    SdA: Double;           { sleeve A sigma }
    SdB: Double;           { sleeve B sigma }
    SdC: Double;           { sleeve C sigma }
    CpA: Double;           { sleeve A capability }
    CpB: Double;           { sleeve B capability }
    CpC: Double;           { sleeve C capability }
    Rho: Double;           { measured correlation between the three sleeves }
    SdSum: Double;         { measured sigma of the stack }
    SdRss: Double;         { root-sum-square sigma, the textbook assumption }
    SdCor: Double;         { sigma implied by the measured correlation }
    PpmRss: Double;        { interference predicted by RSS }
    PpmCor: Double;        { interference predicted with correlation }
    PpmAct: Double;        { interference actually counted }
    OutN: Integer;         { stacks that did not fit }
    Margin: Double;        { nominal allowance across the stack }
    Verdict: string;       { RSS-BLIND }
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
  { the scene holds TMRaster objects that must go back to the Z.Core pool while
    that pool is still alive }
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
  FKpi.Count := 0;
  FKpi.SdA := 0;
  FKpi.SdB := 0;
  FKpi.SdC := 0;
  FKpi.CpA := 0;
  FKpi.CpB := 0;
  FKpi.CpC := 0;
  FKpi.Rho := 0;
  FKpi.SdSum := 0;
  FKpi.SdRss := 0;
  FKpi.SdCor := 0;
  FKpi.PpmRss := 0;
  FKpi.PpmCor := 0;
  FKpi.PpmAct := 0;
  FKpi.OutN := 0;
  FKpi.Margin := 0;
  FKpi.Verdict := '';

  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];

        { "489 tolstack parts 3 count 200 sda 0.01666 sdb 0.01666 sdc 0.01666
           cpa 1.10 cpb 1.10 cpc 1.10 rho 0.667 ssum 0.03333 srss 0.01925
           scor 0.03333 ppmrss 24000 ppmcor 96000 ppmact 78000 out 24
           margin 0.050 verdict RSS-BLIND" }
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
  if (AW = FW) and (AH = FH) and (FBitmap.Width = AW) and (FBitmap.Height = AH) then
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
  SaveBitmapAs(FBitmap, AFile);
end;

end.
