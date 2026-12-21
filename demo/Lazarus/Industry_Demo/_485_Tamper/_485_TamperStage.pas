unit _485_TamperStage;

{

  485 - the stage behind the window.

  TTamperScene owns one error sequence, four ways of reacting to it, and the six
  page compositions.  This unit is only the pipe:

    * it owns the software canvas and the bitmap the paint box blits;
    * it asks the scene to draw one page at the design size;
    * it reads the scene's one report line into cells, so the strip in the
      window and the pages can never disagree - one source of numbers;
    * it writes the per-part table as CSV.

  The four rules are: leave the tool alone, compensate after every part,
  compensate after every second part, and chase (compensate for the whole
  accumulated error every time).  All four run on the same machine and the same
  error sequence, so every difference in the numbers is caused by the reaction
  itself, not by the process.

  Note for the reader of the original: the author's stage banner says "482".
  That is a copy-paste leftover - the fields below are 485's own, and the report
  line the scene prints is `485 tamper ...`.

  Nothing here is guessed: every cell is sliced between two printed keys and the
  numbers are taken with the author's own NumbersIn scanner.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math, Graphics,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas,
  IndustryDemo.Host,
  _485_TamperScene;

const
  TamperPageCountWin = 6;
  TamperPageNames: array [0 .. TamperPageCountWin - 1] of string =
    ('总览', '两倍', '四条', '证据', '逐件', '出口');
  TamperDesignW = 1440;
  TamperDesignH = 690;

type
  TTamperKpi = record
    Hours: Integer;        { parts produced, one per hour }
    Out0: Integer;         { out of tolerance: do nothing }
    Out1: Integer;         { out of tolerance: compensate every part }
    Out2: Integer;         { out of tolerance: compensate every second part }
    Out3: Integer;         { out of tolerance: chase the accumulated error }
    Sd0: Double;           { sigma of the shipped deviation, do nothing }
    Sd1: Double;           { sigma, compensate every part }
    Sd2: Double;           { sigma, every second part }
    Sd3: Double;           { sigma, chase }
    Ratio1: Double;        { Sd1 / Sd0, theory sqrt(2) }
    Ratio2: Double;        { Sd2 / Sd0, theory sqrt(3) }
    Rho1: Double;          { lag one autocorrelation, compensate every part }
    Rho1b: Double;         { lag one, every second part - cancels }
    Rho2: Double;          { lag two, every second part - the fingerprint }
    RhoC: Double;          { lag one, chase - alternates }
    Rate0: Integer;        { yield, do nothing, percent }
    Rate1: Integer;        { yield, compensate every part, percent }
    Verdict: string;       { TAMPER-WORSE }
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

{ sigma, ratios and the three autocorrelations are printed with %.2f..%.4f, so
  they must not be rounded to integers on the way in }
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
  { the scene holds TMRaster objects that must go back to the Z.Core pool while
    that pool is still alive }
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
  begin
      FKpi.Hours := 0;
      FKpi.Out0 := 0;
      FKpi.Out1 := 0;
      FKpi.Out2 := 0;
      FKpi.Out3 := 0;
      FKpi.Sd0 := 0;
      FKpi.Sd1 := 0;
      FKpi.Sd2 := 0;
      FKpi.Sd3 := 0;
      FKpi.Ratio1 := 0;
      FKpi.Ratio2 := 0;
      FKpi.Rho1 := 0;
      FKpi.Rho1b := 0;
      FKpi.Rho2 := 0;
      FKpi.RhoC := 0;
      FKpi.Rate0 := 0;
      FKpi.Rate1 := 0;
      FKpi.Verdict := '';
    end;

  Lines := TStringList.Create;
  try
    Lines.Text := FReport;
    for I := 0 to Lines.Count - 1 do
      begin
        S := Lines[I];

        { "485 tamper  hours 120  out0 6  out1 9  out2 11  out3 40  sd0 0.0500
           sd1 0.0707  sd2 0.0866  sd3 0.1444  ratio1 1.41  ratio2 1.73
           rho1 -0.50  rho1b 0.00  rho2 -0.33  rho1c -0.50  rate0 95  rate1 92
           limit 0.12  verdict TAMPER-WORSE" }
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
            { 'rho1 ' is a prefix of 'rho1b' and 'rho1c', so the divisor key has
              to be the *next* full key: rho1 -> rho1b, rho1b -> rho2 }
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
  if (AW = FW) and (AH = FH) and (FBitmap.Width = AW) and (FBitmap.Height = AH) then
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
  SaveBitmapAs(FBitmap, AFile);
end;

end.
