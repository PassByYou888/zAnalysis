unit _487_CpkGapStage;

{

  487 - the stage behind the window.

  TCpkGapScene owns 240 subgroups of 50 parts each, the two standard deviations
  and the two capability indices, and the six page compositions.

  The subject is the difference between Cp and Pp: Cp divides the tolerance by
  the *within-subgroup* sigma, Pp divides it by the *total* sigma.  Both are
  computed correctly; they answer different questions.  When the process drifts
  between subgroups the total sigma is much larger, so Cp reads 1.67 while Pp
  reads 0.93, and the same lot that Cp promises 4 ppm for actually ships 5800
  ppm out of spec.

  This unit is only the pipe: canvas, bitmap, the scene's one report line, CSV.
  The cells in the window read the same report the pages read.

  Every field is sliced between two printed keys and read with NumbersIn; the
  indices use %.3f, the sigmas %.4f and the ppm values %.1f, so nothing may be
  rounded on the way in.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math, Graphics,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas,
  IndustryDemo.Host,
  _487_CpkGapScene;

const
  CpkGapPageCountWin = 6;
  CpkGapPageNames: array [0 .. CpkGapPageCountWin - 1] of string =
    ('总览', '为什么', '曲线', '数量级', '逐组', '出口');
  CpkGapDesignW = 1440;
  CpkGapDesignH = 690;

type
  TCpkGapKpi = record
    Groups: Integer;       { subgroups }
    Per: Integer;          { pieces per subgroup }
    Cp: Double;            { tolerance / 6 * within sigma }
    Pp: Double;            { tolerance / 6 * total sigma }
    Sw: Double;            { pooled within-subgroup sigma }
    St: Double;            { total sigma }
    PpmCp: Double;         { out-of-spec ppm predicted from Cp }
    PpmPp: Double;         { out-of-spec ppm predicted from Pp }
    PpmAct: Double;        { out-of-spec ppm actually counted }
    OutN: Integer;         { pieces outside the tolerance }
    Tol: Double;           { drawing tolerance, half width }
    Verdict: string;       { CPK-GAP }
  end;

  TCpkGapStage = class
  private
    FScene: TCpkGapScene;
    FCanvas: TLearnCanvas;
    FBitmap: TBitmap;
    FPage: Integer;
    FW, FH: Integer;
    FMs: Double;
    FReport: string;
    FKpi: TCpkGapKpi;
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
    property Kpi: TCpkGapKpi read FKpi;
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

constructor TCpkGapStage.Create;
begin
  inherited Create;
  FBitmap := TBitmap.Create;
  FBitmap.PixelFormat := pf24bit;
  FCanvas := NewLearnCanvas;
  { the built-in DrawEngine font is ASCII only; every label here is Chinese }
  FCanvas.NativeText := True;
  FCanvas.FontFace := 'Microsoft YaHei UI';

  FScene := TCpkGapScene.Create;
  FScene.Prepare;
  FReport := FScene.Report;
  ParseReport;
  FPage := 0;
end;

destructor TCpkGapStage.Destroy;
begin
  { the scene holds TMRaster objects that must go back to the Z.Core pool while
    that pool is still alive }
  FreeAndNil(FScene);
  FreeAndNil(FCanvas);
  FreeAndNil(FBitmap);
  inherited Destroy;
end;

procedure TCpkGapStage.ParseReport;
var
  Lines: TStringList;
  I: Integer;
  S: string;
begin
  FKpi.Groups := 0;
  FKpi.Per := 0;
  FKpi.Cp := 0;
  FKpi.Pp := 0;
  FKpi.Sw := 0;
  FKpi.St := 0;
  FKpi.PpmCp := 0;
  FKpi.PpmPp := 0;
  FKpi.PpmAct := 0;
  FKpi.OutN := 0;
  FKpi.Tol := 0;
  FKpi.Verdict := '';

  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];

        { "487 cpkgap  groups 240  per 50  cp 1.67  pp 0.93  sw 0.0240
           st 0.0432  ppmcp 4.4  ppmp 6100.0  ppma 5800.0  out 70  tol 0.12
           verdict CPK-GAP" }
        if (Pos('487 cpkgap', S) > 0) and (Pos('verdict', S) > 0) then
          begin
            FKpi.Groups := OneNum(S, 'groups ', 'per ');
            FKpi.Per := OneNum(S, 'per ', 'cp ');
            FKpi.Cp := OneReal(S, 'cp ', 'pp ');
            FKpi.Pp := OneReal(S, 'pp ', 'sw ');
            FKpi.Sw := OneReal(S, 'sw ', 'st ');
            FKpi.St := OneReal(S, 'st ', 'ppmcp ');
            FKpi.PpmCp := OneReal(S, 'ppmcp ', 'ppmp ');
            FKpi.PpmPp := OneReal(S, 'ppmp ', 'ppma ');
            FKpi.PpmAct := OneReal(S, 'ppma ', 'out ');
            FKpi.OutN := OneNum(S, 'out ', 'tol ');
            FKpi.Tol := OneReal(S, 'tol ', 'verdict ');
            FKpi.Verdict := Trim(SliceAfter(S, 'verdict ', ''));
            Continue;
          end;
      end;
  finally
    Lines.Free;
  end;
end;

procedure TCpkGapStage.Layout(const AW, AH: Integer);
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
  FCanvas.DesignWidth := CpkGapDesignW;
  FCanvas.DesignHeight := CpkGapDesignH;
  FCanvas.SetSize(FW, FH, $001A120E);
  FScene.Render(FCanvas, CpkGapDesignW, CpkGapDesignH, FPage);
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

procedure TCpkGapStage.SetPage(const AValue: Integer);
begin
  if (AValue < 0) or (AValue >= CpkGapPageCountWin) then
      Exit;
  FPage := AValue;
  { force a full re-raster even when the raster size did not change }
  FW := 0;
  FH := 0;
end;

procedure TCpkGapStage.SaveCsv(const AFile: string);
begin
  FScene.WriteCsv(AFile);
end;

procedure TCpkGapStage.SavePage(const AFile: string);
begin
  if (FBitmap.Width < 2) or (FBitmap.Height < 2) then
      Exit;
  SaveBitmapAs(FBitmap, AFile);
end;

end.
