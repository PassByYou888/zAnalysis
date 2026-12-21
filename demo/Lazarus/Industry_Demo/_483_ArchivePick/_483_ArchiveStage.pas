unit _483_ArchiveStage;

{

  483 - the stage behind the window.

  TArchiveScene builds three stations measuring the same 24 parts once each.
  The part has three numbers; the MES archive keeps one, and the rule it uses to
  pick that one (minimum) is the subject.  A rule that is excellent part by part
  can still be wrong as a rule: the minimum is biased low, so the archive reads
  parts as better than they are, releases parts the mean would reject, and a
  customer who measures the part himself finds the other side of it.

  This unit is only the pipe:

    * it owns the software canvas and the bitmap the paint box blits;
    * it asks the scene to draw one page at the design size;
    * it reads the scene's own report, so the strip in the window shows exactly
      the numbers the pages show - one source of numbers, no second opinion;
    * it writes the per-part table as CSV.

  No FrameMs: the report line has no timing, and a KPI field without a
  measurement behind it is a lie with a decimal point.

  Numbers go through NumbersIn, the author's scanner: nine of these fields are
  floats between keywords, and one of them (`bias_arc`) is negative.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math, Graphics,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas,
  IndustryDemo.Host,
  _483_ArchiveScene;

const
  ArchivePageCountWin = 6;
  ArchivePageNames: array [0 .. ArchivePageCountWin - 1] of string =
    ('总览', '一片', '规则', '台站', '后果', '出口');
  ArchiveDesignW = 1440;
  ArchiveDesignH = 690;

type
  TArchiveKpi = record
    Parts: Integer;          { parts, three stations each }
    ArcOk: Integer;          { parts the archive rule releases }
    MeanOk: Integer;         { parts the mean rule would release }
    MaxOk: Integer;          { parts a maximum rule would release }
    Escape: Integer;         { released by the archive, rejected by the mean }
    Kill: Integer;           { good parts a maximum rule would throw away }
    BiasArc: Double;         { bias of the archived number, in levels }
    BiasMean: Double;        { bias of the mean - the honest one }
    InstB: Double;           { worst per-station bias }
    InstS: Double;           { worst per-station sigma }
    RetArc: Double;          { the returned part, as archived }
    RetMean: Double;         { the returned part, as the mean sees it }
    RetCust: Double;         { the returned part, as the customer measured it }
    Verdict: string;         { ARCHIVE-OPENS / ARCHIVE-CLOSES / ... }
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
  { the scene holds TMRaster objects that must go back to the Z.Core pool while
    that pool is still alive }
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
  FKpi.Parts := 0;
  FKpi.ArcOk := 0;
  FKpi.MeanOk := 0;
  FKpi.MaxOk := 0;
  FKpi.Escape := 0;
  FKpi.Kill := 0;
  FKpi.BiasArc := 0;
  FKpi.BiasMean := 0;
  FKpi.InstB := 0;
  FKpi.InstS := 0;
  FKpi.RetArc := 0;
  FKpi.RetMean := 0;
  FKpi.RetCust := 0;
  FKpi.Verdict := '';

  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];

        { "483 archive pick  parts 24  arc_ok 19  mean_ok 14  max_ok 9
           escape 6  kill 4  bias_arc -0.23  bias_mean 0.01  inst_b 0.09
           inst_s 0.21  ret_arc 2.98  ret_mean 3.24  ret_cust 3.55
           verdict ARCHIVE-OPENS" }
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
  if (AW = FW) and (AH = FH) and (FBitmap.Width = AW) and (FBitmap.Height = AH) then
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
  SaveBitmapAs(FBitmap, AFile);
end;

end.
