unit _483_ArchiveStage;

{

  482 - the stage behind the window.

  TArchiveScene owns the lot, the two repeats per station, the three numbers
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
  _483_ArchiveScene;

const
  ArchivePageCountWin = 6;
  ArchivePageNames: array [0 .. ArchivePageCountWin - 1] of string =
    ('总览', '一片', '规则', '台站', '后果', '出口');
  ArchiveDesignW = 1440;
  ArchiveDesignH = 690;

type
  TArchiveKpi = record
    Parts: Integer;
    ArcOk: Integer;
    MeanOk: Integer;
    MaxOk: Integer;
    Escape: Integer;
    Kill: Integer;
    BiasArc: Double;
    BiasMean: Double;
    InstB: Double;
    InstS: Double;
    RetArc: Double;
    RetMean: Double;
    RetCust: Double;
    Verdict: string;
  end;

  TArchiveStage = class
  private
    FScene: TArchiveScene;
    FCanvas: TLearnCanvas;
    FBitmap: TBitmap;
    FPage: Integer;
    FW, FH: Integer;
    FMs: Double;
    FReport: string;
    FKpi: TArchiveKpi;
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
    property Kpi: TArchiveKpi read FKpi;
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

constructor TArchiveStage.Create;
begin
  inherited Create;
  FBitmap := TBitmap.Create;
  FBitmap.PixelFormat := pf24bit;
  FCanvas := NewLearnCanvas;
  { the built-in DrawEngine font is ASCII only; every label here is Chinese }
  FCanvas.NativeText := True;
  FCanvas.FontFace := 'Microsoft YaHei UI';

  FScene := TArchiveScene.Create;
  FScene.Prepare;
  FReport := FScene.Report;
  ParseReport;
  FPage := 0;
end;

destructor TArchiveStage.Destroy;
begin
  FreeAndNil(FScene);
  FreeAndNil(FCanvas);
  FreeAndNil(FBitmap);
  inherited Destroy;
end;

procedure TArchiveStage.ParseReport;
var
  Lines: TStringList;
  I: Integer;
  S: string;
begin
  with FKpi do
    begin
      Parts := 0;
      ArcOk := 0;
      MeanOk := 0;
      MaxOk := 0;
      Escape := 0;
      Kill := 0;
      BiasArc := 0;
      BiasMean := 0;
      InstB := 0;
      InstS := 0;
      RetArc := 0;
      RetMean := 0;
      RetCust := 0;
      Verdict := '';
    end;
  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];
        if (Pos('483 archive pick', S) > 0) and (Pos('verdict', S) > 0) then
          begin
            FKpi.Parts := OneNum(S, 'parts ', 'arc_ok ');
            FKpi.ArcOk := OneNum(S, 'arc_ok ', 'mean_ok ');
            FKpi.MeanOk := OneNum(S, 'mean_ok ', 'max_ok ');
            FKpi.MaxOk := OneNum(S, 'max_ok ', 'escape ');
            FKpi.Escape := OneNum(S, 'escape ', 'kill ');
            FKpi.Kill := OneNum(S, 'kill ', 'bias_arc ');
            FKpi.BiasArc := OneReal(S, 'bias_arc ', 'bias_mean ');
            FKpi.BiasMean := OneReal(S, 'bias_mean ', 'inst_b ');
            FKpi.InstB := OneReal(S, 'inst_b ', 'inst_s ');
            FKpi.InstS := OneReal(S, 'inst_s ', 'ret_arc ');
            FKpi.RetArc := OneReal(S, 'ret_arc ', 'ret_mean ');
            FKpi.RetMean := OneReal(S, 'ret_mean ', 'ret_cust ');
            FKpi.RetCust := OneReal(S, 'ret_cust ', 'verdict ');
            FKpi.Verdict := Trim(SliceAfter(S, 'verdict ', ''));
            Continue;
          end;
      end;
  finally
    Lines.Free;
  end;
end;

procedure TArchiveStage.Layout(const AW, AH: Integer);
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
  FCanvas.DesignWidth := ArchiveDesignW;
  FCanvas.DesignHeight := ArchiveDesignH;
  FCanvas.SetSize(FW, FH, $001A120E);
  FScene.Render(FCanvas, ArchiveDesignW, ArchiveDesignH, FPage);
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

procedure TArchiveStage.SetPage(const AValue: Integer);
begin
  if (AValue < 0) or (AValue >= ArchivePageCountWin) then
      Exit;
  FPage := AValue;
  { force a full re-raster even when the raster size did not change }
  FW := 0;
  FH := 0;
end;

procedure TArchiveStage.SaveCsv(const AFile: string);
begin
  FScene.WriteCsv(AFile);
end;

procedure TArchiveStage.SavePage(const AFile: string);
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
