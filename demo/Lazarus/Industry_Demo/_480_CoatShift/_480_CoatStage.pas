unit _480_CoatStage;

{

  480 - the stage behind the window.

  TCoatScene does the work: it builds two shots of the same 38 mm optic (before
  and after the coating), locates three fiducials in each, fits a rigid
  transform, estimates the brightness gain from a clean annulus, warps the
  second shot onto the first, detects defects in both, pairs them and judges
  whether each mark is the same mark as before.

  This unit is only the pipe:

    * it owns the software canvas and the bitmap the paint box blits;
    * it asks the scene to draw one page at the design size;
    * it reads the scene's own report so the strip in the window shows exactly
      the numbers the pages show - one source of numbers, no second opinion;
    * it writes the pairing table as CSV, which is what an optics shop keeps
      next to the part.

  Numbers are taken with NumbersIn, the author's scanner, not with StrToIntDef
  on a whole token: two of these fields are "%.2f" values and two are counts
  printed next to a slash-bearing neighbour, and a token-wide conversion would
  silently read zero.  479 hit exactly that bug; the scanner is the fix, so it
  is used here from the first line.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math, Graphics,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas,
  IndustryDemo.Host,
  _480_CoatScene;

const
  CoatPageCountWin = 6;
  CoatPageNames: array [0 .. CoatPageCountWin - 1] of string =
    ('总览', '三点与配准', '增益归一', '配对表', '差值图', '出口');
  CoatDesignW = 1440;
  CoatDesignH = 690;

type
  TCoatKpi = record
    Pairs: Integer;          { marks matched one-to-one across the two shots }
    Stable: Integer;         { marks unchanged within tolerance }
    Lighter: Integer;        { marks that got shallower - the coating did its job }
    New: Integer;            { marks present only in the coated shot }
    ErrPx: Double;           { rigid-fit residual, in pixels }
    Gain: Double;            { brightness gain of shot B over shot A }
    NaiveNew: Integer;       { phantom "new" marks without registration }
    NaiveDown: Integer;      { false "improvements" without gain normalisation }
    Verdict: string;
    FrameMs: Double;
  end;

  TCoatStage = class
  private
    FScene: TCoatScene;
    FCanvas: TLearnCanvas;
    FBitmap: TBitmap;
    FPage: Integer;
    FW, FH: Integer;
    FMs: Double;
    FReport: string;
    FKpi: TCoatKpi;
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
    property Kpi: TCoatKpi read FKpi;
  end;

implementation

{ every number in S, in the order it appears - the author's scanner, kept
  because the report mixes counts, "%.2f" residuals and "8/8"-style pairs }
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

constructor TCoatStage.Create;
begin
  inherited Create;
  FBitmap := TBitmap.Create;
  FBitmap.PixelFormat := pf24bit;
  FCanvas := NewLearnCanvas;
  { the built-in DrawEngine font is ASCII only; every label here is Chinese }
  FCanvas.NativeText := True;
  FCanvas.FontFace := 'Microsoft YaHei UI';

  FScene := TCoatScene.Create;
  FScene.Prepare;
  FReport := FScene.Report;
  ParseReport;
  FPage := 0;
end;

destructor TCoatStage.Destroy;
begin
  { the scene holds TMRaster objects that must go back to the Z.Core pool while
    that pool is still alive }
  FreeAndNil(FScene);
  FreeAndNil(FCanvas);
  FreeAndNil(FBitmap);
  inherited Destroy;
end;

procedure TCoatStage.ParseReport;
var
  Lines: TStringList;
  I: Integer;
  S: string;
begin
  FKpi.Pairs := 0;
  FKpi.Stable := 0;
  FKpi.Lighter := 0;
  FKpi.New := 0;
  FKpi.ErrPx := 0;
  FKpi.Gain := 0;
  FKpi.NaiveNew := 0;
  FKpi.NaiveDown := 0;
  FKpi.Verdict := '';
  FKpi.FrameMs := 0;

  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];

        { "480 coat shift  pairs 8  stable 5  lighter 1  heavier 0  new 1  lost 1
           planted 8  err 0.42 px  gain 0.61  rot 0.00 deg  naive_new 9
           naive_lost 3  naive_down 6  verdict NEW-DEFECT  frame 180 ms" }
        if (Pos('coat shift', S) > 0) and (Pos('verdict', S) > 0) then
          begin
            FKpi.Pairs := OneNum(S, 'pairs ', 'stable');
            FKpi.Stable := OneNum(S, 'stable ', 'lighter');
            FKpi.Lighter := OneNum(S, 'lighter ', 'heavier');
            FKpi.New := OneNum(S, 'new ', 'lost');
            FKpi.ErrPx := OneReal(S, 'err ', 'px');
            FKpi.Gain := OneReal(S, 'gain ', 'rot');
            FKpi.NaiveNew := OneNum(S, 'naive_new ', 'naive_lost');
            FKpi.NaiveDown := OneNum(S, 'naive_down ', 'verdict');
            FKpi.Verdict := Trim(SliceAfter(S, 'verdict ', ' frame'));
            FKpi.FrameMs := StrToFloatDef(Trim(SliceAfter(S, 'frame ', 'ms')), 0);
            Continue;
          end;
      end;
  finally
    Lines.Free;
  end;
end;

procedure TCoatStage.Layout(const AW, AH: Integer);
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
  FCanvas.DesignWidth := CoatDesignW;
  FCanvas.DesignHeight := CoatDesignH;
  FCanvas.SetSize(FW, FH, $001A120E);
  FScene.Render(FCanvas, CoatDesignW, CoatDesignH, FPage);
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

procedure TCoatStage.SetPage(const AValue: Integer);
begin
  if (AValue < 0) or (AValue >= CoatPageCountWin) then
      Exit;
  FPage := AValue;
  { force a full re-raster even when the raster size did not change }
  FW := 0;
  FH := 0;
end;

procedure TCoatStage.SaveCsv(const AFile: string);
begin
  FScene.WriteCsv(AFile);
end;

procedure TCoatStage.SavePage(const AFile: string);
begin
  if (FBitmap.Width < 2) or (FBitmap.Height < 2) then
      Exit;
  SaveBitmapAs(FBitmap, AFile);
end;

end.
