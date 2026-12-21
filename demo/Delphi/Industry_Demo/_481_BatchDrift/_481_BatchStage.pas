unit _481_BatchStage;

{

  480 - the stage behind the window.

  TBatchScene owns the two frames, the registration, the gain, the pairing and
  the six page compositions.  This unit is only the pipe: a canvas, a bitmap
  the paint box blits, the scene's one report line parsed into cells, and the
  pair list as CSV.  The cells read the same report the pages read, so there is
  one set of numbers.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.Types,
  Vcl.Graphics, Vcl.Imaging.pngimage,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas,
  _481_BatchScene;

const
  BatchPageCountWin = 6;
  BatchPageNames: array [0 .. BatchPageCountWin - 1] of string =
    ('总览', '模板', '对齐', '门限', '趋势', '出口');
  BatchDesignW = 1440;
  BatchDesignH = 690;

type
  TBatchKpi = record
    Ok: Integer;
    Ng: Integer;
    NgSlice: Integer;
    Verdict: string;
    Thr: Double;
    Breach: Integer;
    SlopeSeg: Double;
    Rise: Double;
    Phantom: Integer;
    Missed: Integer;
    FrameMs: Double;
  end;

  TBatchStage = class
  private
    FScene: TBatchScene;
    FCanvas: TLearnCanvas;
    FBitmap: TBitmap;
    FPage: Integer;
    FW, FH: Integer;
    FMs: Double;
    FReport: string;
    FKpi: TBatchKpi;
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
    property Kpi: TBatchKpi read FKpi;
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

constructor TBatchStage.Create;
begin
  inherited Create;
  FBitmap := TBitmap.Create;
  FBitmap.PixelFormat := pf24bit;
  FCanvas := NewLearnCanvas;
  { the built-in DrawEngine font is ASCII only; every label here is Chinese }
  FCanvas.NativeText := True;
  FCanvas.FontFace := 'Microsoft YaHei UI';

  FScene := TBatchScene.Create;
  FScene.Prepare;
  FReport := FScene.Report;
  ParseReport;
  FPage := 0;
end;

destructor TBatchStage.Destroy;
begin
  FreeAndNil(FScene);
  FreeAndNil(FCanvas);
  FreeAndNil(FBitmap);
  inherited Destroy;
end;

procedure TBatchStage.ParseReport;
var
  Lines: TStringList;
  I: Integer;
  S: string;
begin
  with FKpi do
    begin
      Ok := 0;
      Ng := 0;
      NgSlice := 0;
      Verdict := '';
      Thr := 0;
      Breach := 0;
      SlopeSeg := 0;
      Rise := 0;
      Phantom := 0;
      Missed := 0;
      FrameMs := 0;
    end;
  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];
        if (Pos('batch drift', S) > 0) and (Pos('verdict', S) > 0) then
          begin
            FKpi.Ok := OneNum(S, 'ok ', 'ng ');
            FKpi.Ng := OneNum(S, 'ng ', 'ng_slice');
            FKpi.NgSlice := OneNum(S, 'ng_slice ', 'thr ');
            FKpi.Thr := OneReal(S, 'thr ', 'thr_fixed');
            FKpi.Missed := OneNum(S, 'missed ', 'phantom');
            FKpi.Phantom := OneNum(S, 'phantom ', 'clean');
            FKpi.Breach := OneNum(S, 'breach ', 'rise');
            FKpi.SlopeSeg := OneReal(S, 'slope ', 'slope_all');
            FKpi.Rise := OneReal(S, 'rise ', 'verdict');
            FKpi.Verdict := Trim(SliceAfter(S, 'verdict ', ' frame'));
            FKpi.FrameMs := StrToFloatDef(Trim(SliceAfter(S, 'frame ', 'ms')), 0);
            Continue;
          end;
      end;
  finally
    Lines.Free;
  end;
end;

procedure TBatchStage.Layout(const AW, AH: Integer);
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
  FCanvas.DesignWidth := BatchDesignW;
  FCanvas.DesignHeight := BatchDesignH;
  FCanvas.SetSize(FW, FH, $001A120E);
  FScene.Render(FCanvas, BatchDesignW, BatchDesignH, FPage);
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

procedure TBatchStage.SetPage(const AValue: Integer);
begin
  if (AValue < 0) or (AValue >= BatchPageCountWin) then
      Exit;
  FPage := AValue;
  { force a full re-raster even when the raster size did not change }
  FW := 0;
  FH := 0;
end;

procedure TBatchStage.SaveCsv(const AFile: string);
begin
  FScene.WriteCsv(AFile);
end;

procedure TBatchStage.SavePage(const AFile: string);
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
