unit _474_WearStage;

{

  474 - the stage behind the window.

  TWearScene owns the micrograph, the column scan and the three page
  compositions.  This unit is only the pipe: a software canvas, a bitmap the
  paint box blits, the scene's own report parsed into the five cells, and the
  per-column list written as CSV.

  The numbers in the cells come from the report the scene formats itself, so a
  cell and a page can never disagree.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.StrUtils, System.Types,
  Vcl.Graphics, Vcl.Imaging.pngimage,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas,
  _474_WearScene;

const
  WearPageCountWin = 3;
  WearPageNames: array [0 .. WearPageCountWin - 1] of string =
    ('刃口', '沿刃长', '寿命');
  WearDesignW = 1440;
  WearDesignH = 690;

type
  TWearKpi = record
    Cycles: Integer;
    VB: Double;
    VBMax: Double;
    NotchX: Integer;
    ErrUm: Double;
    Rate: Double;
    Life: Double;
    Verdict: string;
    FrameMs: Double;
  end;

  TWearStage = class
  private
    FScene: TWearScene;
    FCanvas: TLearnCanvas;
    FBitmap: TBitmap;
    FPage: Integer;
    FW, FH: Integer;
    FMs: Double;
    FReport: string;
    FKpi: TWearKpi;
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
    property Kpi: TWearKpi read FKpi;
  end;

implementation

{ every number in S, in the order it appears; a leading '-' is kept because a
  margin can be negative.  The scanner advances on every pass, so a hyphen that
  does not start a number cannot leave the index where it was. }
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

constructor TWearStage.Create;
begin
  inherited Create;
  FBitmap := TBitmap.Create;
  FBitmap.PixelFormat := pf24bit;
  FCanvas := NewLearnCanvas;
  { the built-in DrawEngine font is ASCII only; every label here is Chinese }
  FCanvas.NativeText := True;
  FCanvas.FontFace := 'Microsoft YaHei UI';

  FScene := TWearScene.Create;
  FScene.Prepare;
  FReport := FScene.Report;
  ParseReport;
  FPage := 0;
end;

destructor TWearStage.Destroy;
begin
  { the scene holds a TMRaster that must go back to the Z.Core pool while that
    pool is still alive }
  FreeAndNil(FScene);
  FreeAndNil(FCanvas);
  FreeAndNil(FBitmap);
  inherited Destroy;
end;

procedure TWearStage.ParseReport;
var
  Lines: TStringList;
  I: Integer;
  S, Part: string;
  V: TArray<Double>;
begin
  FKpi.Cycles := 0;
  FKpi.VB := 0;
  FKpi.VBMax := 0;
  FKpi.NotchX := 0;
  FKpi.ErrUm := 0;
  FKpi.Rate := 0;
  FKpi.Life := 0;
  FKpi.Verdict := '';
  FKpi.FrameMs := 0;

  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];

        { "474 tool wear  cycles 6  vb 0.283 mm  max 0.451 mm  notch 610
           err 3 um  rate 0.0170 mm/min  life 12.4 min  verdict CHANGE
           frame 14 ms" }
        if (Pos('tool wear', S) > 0) and (Pos('verdict', S) > 0) then
          begin
            V := NumbersIn(SliceAfter(S, 'cycles ', 'vb '));
            if Length(V) >= 1 then
                FKpi.Cycles := Round(V[0]);
            V := NumbersIn(SliceAfter(S, 'vb ', 'mm'));
            if Length(V) >= 1 then
                FKpi.VB := V[0];
            V := NumbersIn(SliceAfter(S, 'max ', 'mm'));
            if Length(V) >= 1 then
                FKpi.VBMax := V[0];
            V := NumbersIn(SliceAfter(S, 'notch ', 'err'));
            if Length(V) >= 1 then
                FKpi.NotchX := Round(V[0]);
            V := NumbersIn(SliceAfter(S, 'err ', 'um'));
            if Length(V) >= 1 then
                FKpi.ErrUm := V[0];
            V := NumbersIn(SliceAfter(S, 'rate ', 'mm/min'));
            if Length(V) >= 1 then
                FKpi.Rate := V[0];
            V := NumbersIn(SliceAfter(S, 'life ', 'min'));
            if Length(V) >= 1 then
                FKpi.Life := V[0];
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

procedure TWearStage.Layout(const AW, AH: Integer);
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
  FCanvas.DesignWidth := WearDesignW;
  FCanvas.DesignHeight := WearDesignH;
  FCanvas.SetSize(FW, FH, $001A120E);
  FScene.Render(FCanvas, WearDesignW, WearDesignH, FPage);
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

procedure TWearStage.SetPage(const AValue: Integer);
begin
  if (AValue < 0) or (AValue >= WearPageCountWin) then
      Exit;
  FPage := AValue;
  { force a full re-raster even when the raster size did not change }
  FW := 0;
  FH := 0;
end;

procedure TWearStage.SaveCsv(const AFile: string);
begin
  FScene.WriteCsv(AFile);
end;

procedure TWearStage.SavePage(const AFile: string);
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
