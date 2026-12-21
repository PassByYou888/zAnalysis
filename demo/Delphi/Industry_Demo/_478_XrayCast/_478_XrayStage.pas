unit _478_XrayStage;

{

  478 - the stage behind the window.

  TXrayScene owns the four stations, the tree and the six page compositions.
  This unit is only the pipe: a canvas, a bitmap the paint box blits, the
  scene's report parsed into seven cells, and the region list as CSV.  The
  cells read the same report the pages read, so there is one set of numbers.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.StrUtils, System.Types,
  Vcl.Graphics, Vcl.Imaging.pngimage,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas,
  _478_XrayScene;

const
  XrayPageCountWin = 6;
  XrayPageNames: array [0 .. XrayPageCountWin - 1] of string =
    ('总览', '可探测性', '类型判别', '视差测深', '等级', '处置');
  XrayDesignW = 1440;
  XrayDesignH = 690;

type
  TXrayKpi = record
    Regions: Integer;
    Hits: Integer;
    L1Err: Integer;
    L2Err: Integer;
    Acc: Double;
    Assoc, Naive, LvlOK, TypeOK: Integer;
    Verdict: string;
    FrameMs: Double;
  end;

  TXrayStage = class
  private
    FScene: TXrayScene;
    FCanvas: TLearnCanvas;
    FBitmap: TBitmap;
    FPage: Integer;
    FW, FH: Integer;
    FMs: Double;
    FReport: string;
    FKpi: TXrayKpi;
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
    property Kpi: TXrayKpi read FKpi;
  end;

implementation

{ every number in S, in the order it appears; a leading '-' is kept because a
  margin can be negative.  The scanner advances on every pass. }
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

constructor TXrayStage.Create;
begin
  inherited Create;
  FBitmap := TBitmap.Create;
  FBitmap.PixelFormat := pf24bit;
  FCanvas := NewLearnCanvas;
  { the built-in DrawEngine font is ASCII only; every label here is Chinese }
  FCanvas.NativeText := True;
  FCanvas.FontFace := 'Microsoft YaHei UI';

  FScene := TXrayScene.Create;
  FScene.Prepare;
  FReport := FScene.Report;
  ParseReport;
  FPage := 0;
end;

destructor TXrayStage.Destroy;
begin
  FreeAndNil(FScene);
  FreeAndNil(FCanvas);
  FreeAndNil(FBitmap);
  inherited Destroy;
end;

procedure TXrayStage.ParseReport;
var
  Lines: TStringList;
  I: Integer;
  S, Part: string;
  V: TArray<Double>;
begin
  FKpi.Regions := 0;
  FKpi.Hits := 0;
  FKpi.L1Err := 0;
  FKpi.L2Err := 0;
  FKpi.Acc := 0;
  FKpi.Assoc := 0;
  FKpi.Naive := 0;
  FKpi.LvlOK := 0;
  FKpi.TypeOK := 0;
  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];

        { "476 vial inspect  blobs 18  planted 14  hits 12  l1 1  l2 1  acc 86
           levels 3 4 2  verdict REWORK  frame 120 ms" }
        if (Pos('xray cast', S) > 0) and (Pos('verdict', S) > 0) then
          begin
            V := NumbersIn(SliceAfter(S, 'blobs ', 'planted'));
            if Length(V) >= 1 then
                FKpi.Regions := Round(V[0]);
            V := NumbersIn(SliceAfter(S, 'hits ', 'l1'));
            if Length(V) >= 1 then
                FKpi.Hits := Round(V[0]);
            V := NumbersIn(SliceAfter(S, 'l1 ', 'l2'));
            if Length(V) >= 1 then
                FKpi.L1Err := Round(V[0]);
            V := NumbersIn(SliceAfter(S, 'l2 ', 'assoc'));
            if Length(V) >= 1 then
                FKpi.L2Err := Round(V[0]);
            V := NumbersIn(SliceAfter(S, 'assoc ', 'naive'));
            if Length(V) >= 1 then
                FKpi.Assoc := Round(V[0]);
            V := NumbersIn(SliceAfter(S, 'naive ', 'lvl'));
            if Length(V) >= 1 then
                FKpi.Naive := Round(V[0]);
            V := NumbersIn(SliceAfter(S, 'lvl ', 'type'));
            if Length(V) >= 1 then
                FKpi.LvlOK := Round(V[0]);
            V := NumbersIn(SliceAfter(S, 'type ', 'verdict'));
            if Length(V) >= 1 then
                FKpi.TypeOK := Round(V[0]);
            Part := SliceAfter(S, 'verdict ', ' frame');
            FKpi.Verdict := Trim(Part);
            V := NumbersIn(SliceAfter(S, 'frame ', 'ms'));
            if Length(V) >= 1 then
                FKpi.FrameMs := V[0];
            Continue;
          end;
      end;
  finally
    Lines.Free;
  end;
end;

procedure TXrayStage.Layout(const AW, AH: Integer);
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
  FCanvas.DesignWidth := XrayDesignW;
  FCanvas.DesignHeight := XrayDesignH;
  FCanvas.SetSize(FW, FH, $001A120E);
  FScene.Render(FCanvas, XrayDesignW, XrayDesignH, FPage);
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

procedure TXrayStage.SetPage(const AValue: Integer);
begin
  if (AValue < 0) or (AValue >= XrayPageCountWin) then
      Exit;
  FPage := AValue;
  { force a full re-raster even when the raster size did not change }
  FW := 0;
  FH := 0;
end;

procedure TXrayStage.SaveCsv(const AFile: string);
begin
  FScene.WriteCsv(AFile);
end;

procedure TXrayStage.SavePage(const AFile: string);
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
