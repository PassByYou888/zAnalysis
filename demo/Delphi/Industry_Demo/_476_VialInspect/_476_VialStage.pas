unit _476_VialStage;

{

  476 - the stage behind the window.

  TVialScene owns the four stations, the tree and the six page compositions.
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
  _476_VialScene;

const
  VialPageCountWin = 6;
  VialPageNames: array [0 .. VialPageCountWin - 1] of string =
    ('总览', '瓶身', '瓶口', '胶塞液面', '决策树', '处置');
  VialDesignW = 1440;
  VialDesignH = 690;

type
  TVialKpi = record
    Regions: Integer;
    Hits: Integer;
    L1Err: Integer;
    L2Err: Integer;
    Acc: Double;
    SevA, SevB, SevC: Integer;
    Verdict: string;
    FrameMs: Double;
  end;

  TVialStage = class
  private
    FScene: TVialScene;
    FCanvas: TLearnCanvas;
    FBitmap: TBitmap;
    FPage: Integer;
    FW, FH: Integer;
    FMs: Double;
    FReport: string;
    FKpi: TVialKpi;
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
    property Kpi: TVialKpi read FKpi;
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

constructor TVialStage.Create;
begin
  inherited Create;
  FBitmap := TBitmap.Create;
  FBitmap.PixelFormat := pf24bit;
  FCanvas := NewLearnCanvas;
  { the built-in DrawEngine font is ASCII only; every label here is Chinese }
  FCanvas.NativeText := True;
  FCanvas.FontFace := 'Microsoft YaHei UI';

  FScene := TVialScene.Create;
  FScene.Prepare;
  FReport := FScene.Report;
  ParseReport;
  FPage := 0;
end;

destructor TVialStage.Destroy;
begin
  FreeAndNil(FScene);
  FreeAndNil(FCanvas);
  FreeAndNil(FBitmap);
  inherited Destroy;
end;

procedure TVialStage.ParseReport;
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
  FKpi.SevA := 0;
  FKpi.SevB := 0;
  FKpi.SevC := 0;
  FKpi.Verdict := '';
  FKpi.FrameMs := 0;

  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];

        { "476 vial inspect  blobs 18  planted 14  hits 12  l1 1  l2 1  acc 86
           levels 3 4 2  verdict REWORK  frame 120 ms" }
        if (Pos('vial inspect', S) > 0) and (Pos('verdict', S) > 0) then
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
            V := NumbersIn(SliceAfter(S, 'l2 ', 'acc'));
            if Length(V) >= 1 then
                FKpi.L2Err := Round(V[0]);
            V := NumbersIn(SliceAfter(S, 'acc ', 'levels'));
            if Length(V) >= 1 then
                FKpi.Acc := V[0];
            V := NumbersIn(SliceAfter(S, 'levels ', 'verdict'));
            if Length(V) >= 3 then
              begin
                FKpi.SevA := Round(V[0]);
                FKpi.SevB := Round(V[1]);
                FKpi.SevC := Round(V[2]);
              end;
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

procedure TVialStage.Layout(const AW, AH: Integer);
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
  FCanvas.DesignWidth := VialDesignW;
  FCanvas.DesignHeight := VialDesignH;
  FCanvas.SetSize(FW, FH, $001A120E);
  FScene.Render(FCanvas, VialDesignW, VialDesignH, FPage);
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

procedure TVialStage.SetPage(const AValue: Integer);
begin
  if (AValue < 0) or (AValue >= VialPageCountWin) then
      Exit;
  FPage := AValue;
  { force a full re-raster even when the raster size did not change }
  FW := 0;
  FH := 0;
end;

procedure TVialStage.SaveCsv(const AFile: string);
begin
  FScene.WriteCsv(AFile);
end;

procedure TVialStage.SavePage(const AFile: string);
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
