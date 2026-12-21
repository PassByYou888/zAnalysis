unit _485_TamperStage;

{

  482 - the stage behind the window.

  TTamperScene owns the lot, the two repeats per station, the three numbers
  and the six page compositions.  This unit is only the pipe: a canvas, a
  bitmap the paint box blits, the scene's one report line parsed into cells,
  and the part table as CSV.  The cells read the same report the pages read,
  so there is one set of numbers.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.Types,
  Vcl.Graphics, Vcl.Imaging.pngimage,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas,
  _485_TamperScene;

const
  TamperPageCountWin = 6;
  TamperPageNames: array [0 .. TamperPageCountWin - 1] of string =
    ('总览', '两倍', '四条', '证据', '逐件', '出口');
  TamperDesignW = 1440;
  TamperDesignH = 690;

type
  TTamperKpi = record
    Hours: Integer;
    Out0: Integer;
    Out1: Integer;
    Out2: Integer;
    Out3: Integer;
    Sd0: Double;
    Sd1: Double;
    Sd2: Double;
    Sd3: Double;
    Ratio1: Double;
    Ratio2: Double;
    Rho1: Double;
    Rho2: Double;
    Rho1b: Double;
    RhoC: Double;
    Rate0: Integer;
    Rate1: Integer;
    Verdict: string;
  end;

  TTamperStage = class
  private
    FScene: TTamperScene;
    FCanvas: TLearnCanvas;
    FBitmap: TBitmap;
    FPage: Integer;
    FW, FH: Integer;
    FMs: Double;
    FReport: string;
    FKpi: TTamperKpi;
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
    property Kpi: TTamperKpi read FKpi;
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

constructor TTamperStage.Create;
begin
  inherited Create;
  FBitmap := TBitmap.Create;
  FBitmap.PixelFormat := pf24bit;
  FCanvas := NewLearnCanvas;
  { the built-in DrawEngine font is ASCII only; every label here is Chinese }
  FCanvas.NativeText := True;
  FCanvas.FontFace := 'Microsoft YaHei UI';

  FScene := TTamperScene.Create;
  FScene.Prepare;
  FReport := FScene.Report;
  ParseReport;
  FPage := 0;
end;

destructor TTamperStage.Destroy;
begin
  FreeAndNil(FScene);
  FreeAndNil(FCanvas);
  FreeAndNil(FBitmap);
  inherited Destroy;
end;

procedure TTamperStage.ParseReport;
var
  Lines: TStringList;
  I: Integer;
  S: string;
begin
  with FKpi do
    begin
      Hours := 0;
      Out0 := 0;
      Out1 := 0;
      Out2 := 0;
      Out3 := 0;
      Sd0 := 0;
      Sd1 := 0;
      Sd2 := 0;
      Sd3 := 0;
      Ratio1 := 0;
      Ratio2 := 0;
      Rho1 := 0;
      Rho2 := 0;
      Rho1b := 0;
      RhoC := 0;
      Rate0 := 0;
      Rate1 := 0;
      Verdict := '';
    end;
  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];
        if (Pos('485 tamper', S) > 0) and (Pos('verdict', S) > 0) then
          begin
            FKpi.Hours := OneNum(S, 'hours ', 'out0 ');
            FKpi.Out0 := OneNum(S, 'out0 ', 'out1 ');
            FKpi.Out1 := OneNum(S, 'out1 ', 'out2 ');
            FKpi.Out2 := OneNum(S, 'out2 ', 'out3 ');
            FKpi.Out3 := OneNum(S, 'out3 ', 'sd0 ');
            FKpi.Sd0 := OneReal(S, 'sd0 ', 'sd1 ');
            FKpi.Sd1 := OneReal(S, 'sd1 ', 'sd2 ');
            FKpi.Sd2 := OneReal(S, 'sd2 ', 'sd3 ');
            FKpi.Sd3 := OneReal(S, 'sd3 ', 'ratio1 ');
            FKpi.Ratio1 := OneReal(S, 'ratio1 ', 'ratio2 ');
            FKpi.Ratio2 := OneReal(S, 'ratio2 ', 'rho1 ');
            FKpi.Rho1 := OneReal(S, 'rho1 ', 'rho1b ');
            FKpi.Rho1b := OneReal(S, 'rho1b ', 'rho2 ');
            FKpi.Rho2 := OneReal(S, 'rho2 ', 'rho1c ');
            FKpi.RhoC := OneReal(S, 'rho1c ', 'rate0 ');
            FKpi.Rate0 := OneNum(S, 'rate0 ', 'rate1 ');
            FKpi.Rate1 := OneNum(S, 'rate1 ', 'limit ');
            FKpi.Verdict := Trim(SliceAfter(S, 'verdict ', ''));
            Continue;
          end;
      end;
  finally
    Lines.Free;
  end;
end;

procedure TTamperStage.Layout(const AW, AH: Integer);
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
  FCanvas.DesignWidth := TamperDesignW;
  FCanvas.DesignHeight := TamperDesignH;
  FCanvas.SetSize(FW, FH, $001A120E);
  FScene.Render(FCanvas, TamperDesignW, TamperDesignH, FPage);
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

procedure TTamperStage.SetPage(const AValue: Integer);
begin
  if (AValue < 0) or (AValue >= TamperPageCountWin) then
      Exit;
  FPage := AValue;
  { force a full re-raster even when the raster size did not change }
  FW := 0;
  FH := 0;
end;

procedure TTamperStage.SaveCsv(const AFile: string);
begin
  FScene.WriteCsv(AFile);
end;

procedure TTamperStage.SavePage(const AFile: string);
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
