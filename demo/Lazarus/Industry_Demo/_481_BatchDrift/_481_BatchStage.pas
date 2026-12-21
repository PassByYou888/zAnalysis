unit _481_BatchStage;

{

  481 - the stage behind the window.

  TBatchScene does the work: twenty four parts from one fixture and one
  exposure, aligned by projection cross-correlation because the parts carry no
  marks of their own, graded against a batch template, then judged twice - once
  per part, and once as a process, because a batch can be out of control while
  every single part is inside its own limit.

  This unit is only the pipe:

    * it owns the software canvas and the bitmap the paint box blits;
    * it asks the scene to draw one page at the design size;
    * it reads the scene's own report, so the strip in the window shows exactly
      the numbers the pages show - one source of numbers, no second opinion;
    * it writes the per-slice table as CSV.

  Numbers go through NumbersIn, the author's scanner: `thr %.1f`, `slope %.3f`
  and `rise %.2f` are floats sitting between keywords, and a token-wide integer
  conversion would read them as zero (the 479 lesson).

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math, Graphics,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas,
  IndustryDemo.Host,
  _481_BatchScene;

const
  BatchPageCountWin = 6;
  BatchPageNames: array [0 .. BatchPageCountWin - 1] of string =
    ('总览', '模板', '对齐', '门限', '趋势', '出口');
  BatchDesignW = 1440;
  BatchDesignH = 690;

type
  TBatchKpi = record
    Ok: Integer;             { parts inside their own limit }
    Ng: Integer;             { parts that fail on their own }
    NgSlice: Integer;        { which slice is the failing one }
    Verdict: string;         { process verdict: DRIFT / PART-NG / IN-CONTROL }
    Thr: Double;             { measured detection threshold, in grey levels }
    Breach: Integer;         { first part to cross the control limit }
    SlopeSeg: Double;        { drift slope over the last ten parts }
    Rise: Double;            { cumulative rise by the last part }
    Phantom: Integer;        { phantoms a single-part template would invent }
    Missed: Integer;         { defects a fixed threshold of 12 would miss }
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
  { the scene holds TMRaster objects that must go back to the Z.Core pool while
    that pool is still alive }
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
  FKpi.Ok := 0;
  FKpi.Ng := 0;
  FKpi.NgSlice := 0;
  FKpi.Verdict := '';
  FKpi.Thr := 0;
  FKpi.Breach := 0;
  FKpi.SlopeSeg := 0;
  FKpi.Rise := 0;
  FKpi.Phantom := 0;
  FKpi.Missed := 0;
  FKpi.FrameMs := 0;

  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];

        { "481 batch drift  lot 24  ok 21  ng 3  ng_slice 12  thr 7.5
           thr_fixed 12.0  missed 2  phantom 46  clean 1  slip 0.42 px
           slope 0.318  slope_all 0.121  breach 16  rise 2.71
           verdict DRIFT  frame 240 ms" }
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
  if (AW = FW) and (AH = FH) and (FBitmap.Width = AW) and (FBitmap.Height = AH) then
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
  SaveBitmapAs(FBitmap, AFile);
end;

end.
