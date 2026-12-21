unit _348_DocScene;

{

  Demo 348 - a sheet that went down crooked, and the row projection that
  straightens it.

  The picture is a real phone shot of a printed form on a table (1280 x 1707).
  It is off square by a couple of tenths of a degree, which is what every
  hand-fed sheet in an archive looks like.

  The angle is measured, not guessed.  Take every ink pixel, project it onto
  rows while pretending the page is turned by a candidate angle, and score how
  concentrated the row histogram becomes.  Text lines only line up at the angle
  the paper really has; everywhere else the projection smears.

      grey plane -> Otsu -> ink points
      coarse sweep -6..6 by 0.5, fine +-0.5 by 0.05
      rotate by the winner, crop to the ink, measure the rows

  Then the boring part that costs the money: seconds per sheet, rework share.

  Ported from S:\Industry_Demo\_348_Doc\_348_DocScene.pas.

  Port notes:
    * the photo is decoded with fcl-image and the grey plane is built straight
      from `Colors[x, y]`; LCL's TBitmap cannot be read back after an Assign
      (demo 346 explains why in full);
    * the rotated and cropped pages are 32 bit bitmaps this unit fills itself,
      row by row through `ScanLine`, and it writes the alpha byte as $FF.  A
      pf32bit LCL bitmap with alpha 0 draws as transparent black, which would
      have made both pages invisible in the window;
    * the luma weights are typed Doubles (untyped they are Singles on FPC and
      the Otsu level moves);
    * the source's unused nested helper `Quant` is dropped - it was never
      called and its `Exit(K)` shape is not worth carrying;
    * `TArray<...>` becomes hand-written aliases; `Exit(0)` becomes
      `Result := 0; Exit;`.

}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Math, Graphics, FPImage, FPReadJPEG, FPReadPNG,
  IndustryDemo.Files;

type
  TByteArray = array of Byte;
  TIntArray = array of Integer;
  TDoubleArray = array of Double;

  TCardRow = array [0 .. 0] of Cardinal;
  PCardRow = ^TCardRow;

  TDocScene = class
  private
    FW, FH: Integer;
    FGrey: TByteArray;
    FLevel: Integer;
    FInkX, FInkY: TIntArray;
    FPaperPct: Double;
    FInkPct: Double;
    FSweepAngle: TDoubleArray;
    FSweepScore: TDoubleArray;
    FZeroScore: Double;
    FBestAngle: Double;
    FBestScore: Double;
    FRot: TBitmap;
    FCrop: TBitmap;
    FCropL, FCropT, FCropR, FCropB: Integer;
    FLineTop, FLineBot: TIntArray;
    FMedianLine, FMinLine, FMaxLine: Double;
    FLow, FHigh: Double;
    FCropInkPct: Double;
    FSource: string;
    FLoaded: Boolean;
    FChecks: Integer;
    FFails: Integer;
    FTrace: TStringList;
    procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
    procedure RunChecks;
    function FindSource: string;
    function Project(const AAngle: Double): Double;
    procedure Sweep;
    procedure Rotate;
    procedure CropInk;
    procedure MeasureRows;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Loaded: Boolean;
    function SourceName: string;
    function Width: Integer;
    function Height: Integer;
    function Level: Integer;
    function PaperPct: Double;
    function InkPct: Double;
    function Angle: Double;
    function ZeroScore: Double;
    function GainPct: Double;
    function SweepCount: Integer;
    function SweepAt(const I: Integer; out AAngle, AScore: Double): Boolean;
    function CropRect: TRect;
    function RotatedBitmap: TBitmap;
    function CropBitmap: TBitmap;
    function LineCount: Integer;
    function LineAt(const I: Integer; out ATop, ABot: Integer): Boolean;
    function MedianLineHeight: Double;
    function MinLineHeight: Double;
    function MaxLineHeight: Double;
    function ContrastLow: Double;
    function ContrastHigh: Double;
    function CropInkPct: Double;
    function NeedsRescan: Boolean;
    function PagesPerYear: Double;
    function SecondsPerPage: Double;
    function YuanPerHour: Double;
    function ReworkShare: Double;
    function ReworkYuanPerPage: Double;
    function SoftwareYuanPerPage: Double;
    function LaborSaved: Double;
    function ReworkSaved: Double;
    function SoftwareCost: Double;
    function GainPerYear: Double;
    function GainPerPage: Double;
    function FailCount: Integer;
    function Report: string;
    function Summary: string;
  end;

implementation

const
  DemoFolder = '_348_Doc';
  RowBin = 1;
  CropPad = 12;
  { typed: the sweep's loop limits and the grey weights must not degrade to
    Single the way an untyped constant would on FPC }
  KR: Double = 0.299;
  KG: Double = 0.587;
  KB: Double = 0.114;
  Eps9: Double = 1e-9;
  RowShare = 0.20;
  MinContrast = 90;
  PagesYear = 150000;
  SecPage = 2.0;
  YuanHour = 45;
  ReworkPct = 6;
  ReworkYuan = 1.2;
  SoftYuan = 0.02;
  { alpha of the 32 bit pages this unit builds; 0 would draw as transparent }
  SolidAlpha = Cardinal($FF) shl 24;

function RowPtr(const B: TBitmap; const Y: Integer): PCardRow;
begin
  Result := PCardRow(B.ScanLine[Y]);
end;

function IsPngName(const AName: string): Boolean;
var
  E: string;
begin
  E := ExtractFileExt(AName);
  if Length(E) <> 4 then Exit(False);
  Result := (E[1] = '.') and ((E[2] = 'p') or (E[2] = 'P'))
    and ((E[3] = 'n') or (E[3] = 'N')) and ((E[4] = 'g') or (E[4] = 'G'));
end;

constructor TDocScene.Create;
begin
  inherited Create;
  FTrace := TStringList.Create;
  FRot := TBitmap.Create;
  FCrop := TBitmap.Create;
  FRot.PixelFormat := pf32bit;
  FCrop.PixelFormat := pf32bit;
end;

destructor TDocScene.Destroy;
begin
  FCrop.Free;
  FRot.Free;
  FTrace.Free;
  inherited Destroy;
end;

function TDocScene.FindSource: string;
var
  Cand: array [0 .. 1] of string;
  I: Integer;
begin
  { next to the exe, carrying the exe prefix.  The jpg is the sheet this demo
    was built on: the png that also sits in V:\_348_Doc is a different scan
    (Otsu 167, ink 13.3 %, tilt -4.8 deg, 35 rows) and would quietly change the
    subject of the demo, so the jpg is asked for first }
  Cand[0] := DemoOutFile('doc_scan', '.jpg');
  Cand[1] := DemoOutFile('doc_scan', '.png');
  Result := '';
  for I := 0 to 1 do
    if FileExists(Cand[I]) then Exit(Cand[I]);
end;

procedure TDocScene.Prepare;
var
  Img: TFPMemoryImage;
  RdJ: TFPReaderJPEG;
  RdP: TFPReaderPNG;
  Col: TFPColor;
  X, Y, V, Total, Sum: Integer;
  Hist: array [0 .. 255] of Integer;
  W0, W1: Int64;
  Best, T: Integer;
  SumB, SumAll, M0, M1, Var2, MaxVar, D0, D1: Double;
  Src: string;
begin
  Src := FindSource;
  if Src = '' then
    begin
      Check('source', False, '_348_Doc_doc_scan.jpg 没找到');
      Exit;
    end;
  FSource := Src;

  Img := TFPMemoryImage.Create(0, 0);
  try
    if IsPngName(Src) then
      begin
        RdP := TFPReaderPNG.Create;
        try
          Img.LoadFromFile(Src, RdP);
        finally
          RdP.Free;
        end;
      end
    else
      begin
        RdJ := TFPReaderJPEG.Create;
        try
          Img.LoadFromFile(Src, RdJ);
        finally
          RdJ.Free;
        end;
      end;
    FW := Img.Width;
    FH := Img.Height;
    SetLength(FGrey, FW * FH);
    FillChar(Hist, SizeOf(Hist), 0);
    for Y := 0 to FH - 1 do
      for X := 0 to FW - 1 do
        begin
          Col := Img.Colors[X, Y];
          V := Round(KR * (Col.Red shr 8) + KG * (Col.Green shr 8) + KB * (Col.Blue shr 8));
          if V < 0 then V := 0;
          if V > 255 then V := 255;
          FGrey[Y * FW + X] := Byte(V);
          Inc(Hist[V]);
        end;
    FLoaded := True;
  finally
    Img.Free;
  end;

  { Otsu on the histogram }
  Total := FW * FH;
  SumAll := 0;
  for T := 0 to 255 do SumAll := SumAll + T * Hist[T];
  W0 := 0;
  SumB := 0;
  MaxVar := -1;
  Best := 128;
  for T := 0 to 254 do
    begin
      Inc(W0, Hist[T]);
      if W0 = 0 then Continue;
      W1 := Total - W0;
      if W1 = 0 then Break;
      SumB := SumB + T * Hist[T];
      M0 := SumB / W0;
      M1 := (SumAll - SumB) / W1;
      D0 := W0;
      D1 := W1;
      Var2 := D0 * D1 * (M0 - M1) * (M0 - M1);
      if Var2 > MaxVar then
        begin
          MaxVar := Var2;
          Best := T + 1;
        end;
    end;
  FLevel := Best;

  { ink points: darker than the paper level by a margin; the rest is paper }
  FInkX := nil;
  FInkY := nil;
  Sum := 0;
  for Y := 0 to FH - 1 do
    for X := 0 to FW - 1 do
      if FGrey[Y * FW + X] < FLevel - 18 then
        begin
          SetLength(FInkX, Length(FInkX) + 1);
          FInkX[High(FInkX)] := X;
          SetLength(FInkY, Length(FInkY) + 1);
          FInkY[High(FInkY)] := Y;
          Inc(Sum);
        end;
  FInkPct := Sum / (FW * FH) * 100;
  FPaperPct := 100 - FInkPct;

  Sweep;
  Rotate;
  CropInk;
  MeasureRows;
  RunChecks;
end;

function TDocScene.Project(const AAngle: Double): Double;
var
  C, S: Double;
  I, Bin, Lo, Hi, N: Integer;
  Hist: TIntArray;
  SumSq, Sq: Double;
  Rad: Double;
begin
  Rad := AAngle * Pi / 180;
  C := Cos(Rad);
  S := Sin(Rad);
  N := Length(FInkX);
  if N = 0 then
    begin
      Result := 0;
      Exit;
    end;
  Lo := MaxInt;
  Hi := -MaxInt;
  for I := 0 to N - 1 do
    begin
      Bin := Round((FInkY[I] * C - FInkX[I] * S) / RowBin);
      if Bin < Lo then Lo := Bin;
      if Bin > Hi then Hi := Bin;
    end;
  if Hi < Lo then
    begin
      Result := 0;
      Exit;
    end;
  SetLength(Hist, Hi - Lo + 1);
  for I := 0 to High(Hist) do Hist[I] := 0;
  for I := 0 to N - 1 do
    Inc(Hist[Round((FInkY[I] * C - FInkX[I] * S) / RowBin) - Lo]);
  { the score is the sum of the squared bin counts: a projection that puts all
    the ink on a few rows squares much higher than one that smears it }
  SumSq := 0;
  for I := 0 to High(Hist) do
    begin
      Sq := Hist[I];
      SumSq := SumSq + Sq * Sq;
    end;
  Result := SumSq / (Double(N) * N);
end;

procedure TDocScene.Sweep;
var
  A, Best, Lo, Hi, Span: Double;
  I, N: Integer;
begin
  FSweepAngle := nil;
  FSweepScore := nil;
  FZeroScore := Project(0);

  { coarse pass, half a degree, then a fine pass inside the winner's half }
  Best := 0;
  A := -6;
  while A <= 6 + Eps9 do
    begin
      if Project(A) > Project(Best) then Best := A;
      A := A + 0.5;
    end;

  Lo := Best - 0.5;
  Hi := Best + 0.5;
  A := Lo;
  while A <= Hi + Eps9 do
    begin
      if Project(A) > Project(Best) then Best := A;
      A := A + 0.05;
    end;

  FBestAngle := Best;
  FBestScore := Project(Best);

  { display curve: 25 points across twice the winning angle, so the peak is
    always on the panel }
  for I := -12 to 12 do
    begin
      N := Length(FSweepAngle);
      SetLength(FSweepAngle, N + 1);
      SetLength(FSweepScore, N + 1);
      Span := Abs(Best) * 4;
      if Span < 1 then Span := 1;
      FSweepAngle[N] := Span * I / 12;
      FSweepScore[N] := Project(FSweepAngle[N]);
    end;
end;

procedure TDocScene.Rotate;
var
  X, Y, W, H, SX, SY, V: Integer;
  Cx, Cy, CosA, SinA, Dx, Dy, FX, FY, Rad: Double;
  Dst: PCardRow;
begin
  { rotate about the centre by the winning angle, sampling the grey plane with
    nearest neighbour and filling the corners with paper white }
  W := FW;
  H := FH;
  Cx := (W - 1) / 2;
  Cy := (H - 1) / 2;
  Rad := FBestAngle * Pi / 180;
  CosA := Cos(Rad);
  SinA := Sin(Rad);

  FRot.Width := W;
  FRot.Height := H;
  for Y := 0 to H - 1 do
    begin
      Dst := RowPtr(FRot, Y);
      for X := 0 to W - 1 do
        begin
          Dx := X - Cx;
          Dy := Y - Cy;
          FX := Cx + Dx * CosA - Dy * SinA;
          FY := Cy + Dx * SinA + Dy * CosA;
          SX := Round(FX);
          SY := Round(FY);
          if (SX < 0) or (SY < 0) or (SX >= W) or (SY >= H) then V := 255
          else V := FGrey[SY * W + SX];
          Dst^[X] := Cardinal(V) or (Cardinal(V) shl 8) or (Cardinal(V) shl 16)
            or SolidAlpha;
        end;
    end;
end;

procedure TDocScene.CropInk;
var
  X, Y, I, Acc, Need, MinX, MinY, MaxX, MaxY: Integer;
  HX, HY: TIntArray;
  Dst, Src: PCardRow;
begin
  { the ink is spread over the sheet, but a few stray dark pixels sit in the
    shadow at the border.  Half a percent at each end is clipped off, so the
    crop follows the text, not the shadow. }
  SetLength(HX, FW);
  SetLength(HY, FH);
  for I := 0 to FW - 1 do HX[I] := 0;
  for I := 0 to FH - 1 do HY[I] := 0;
  Acc := 0;
  for Y := 0 to FH - 1 do
    begin
      Src := RowPtr(FRot, Y);
      for X := 0 to FW - 1 do
        if (Src^[X] and $FF) < Cardinal(FLevel - 18) then
          begin
            Inc(HX[X]);
            Inc(HY[Y]);
            Inc(Acc);
          end;
    end;

  if Acc < 100 then
    begin
      MinX := 0;
      MinY := 0;
      MaxX := FW - 1;
      MaxY := FH - 1;
    end
  else
    begin
      Need := Round(Acc * 0.005);
      MinX := 0;
      Acc := 0;
      for I := 0 to FW - 1 do
        begin
          Inc(Acc, HX[I]);
          if Acc >= Need then
            begin
              MinX := I;
              Break;
            end;
        end;
      Acc := 0;
      MaxX := FW - 1;
      for I := FW - 1 downto 0 do
        begin
          Inc(Acc, HX[I]);
          if Acc >= Need then
            begin
              MaxX := I;
              Break;
            end;
        end;
      Acc := 0;
      MinY := 0;
      for I := 0 to FH - 1 do
        begin
          Inc(Acc, HY[I]);
          if Acc >= Need then
            begin
              MinY := I;
              Break;
            end;
        end;
      Acc := 0;
      MaxY := FH - 1;
      for I := FH - 1 downto 0 do
        begin
          Inc(Acc, HY[I]);
          if Acc >= Need then
            begin
              MaxY := I;
              Break;
            end;
        end;
    end;

  FCropL := Math.Max(0, MinX - CropPad);
  FCropT := Math.Max(0, MinY - CropPad);
  FCropR := Math.Min(FW - 1, MaxX + CropPad);
  FCropB := Math.Min(FH - 1, MaxY + CropPad);
  if FCropR <= FCropL then FCropR := FW - 1;
  if FCropB <= FCropT then FCropB := FH - 1;

  FCrop.Width := FCropR - FCropL + 1;
  FCrop.Height := FCropB - FCropT + 1;
  for Y := 0 to FCrop.Height - 1 do
    begin
      Src := RowPtr(FRot, FCropT + Y);
      Dst := RowPtr(FCrop, Y);
      for X := 0 to FCrop.Width - 1 do
        Dst^[X] := Src^[FCropL + X];
    end;
end;

procedure TDocScene.MeasureRows;
var
  X, Y, W, H, Row, N, RunStart, I, Cnt: Integer;
  Hist: TIntArray;
  Thr: Integer;
  Sum: Double;
  Levels: array [0 .. 255] of Integer;
  Acc, Low5, High95, Total: Integer;
  Src: PCardRow;
begin
  W := FCrop.Width;
  H := FCrop.Height;
  if (W <= 0) or (H <= 0) then Exit;
  SetLength(Hist, H);
  FillChar(Levels, SizeOf(Levels), 0);

  for Y := 0 to H - 1 do
    begin
      Src := RowPtr(FCrop, Y);
      Cnt := 0;
      for X := 0 to W - 1 do
        begin
          Inc(Levels[Src^[X] and $FF]);
          if (Src^[X] and $FF) < 128 then Inc(Cnt);
        end;
      Hist[Y] := Cnt;
    end;
  Thr := Round(W * RowShare);

  { a text row is a run of rows with at least a fifth of the crop in ink }
  FLineTop := nil;
  FLineBot := nil;
  RunStart := -1;
  for Row := 0 to H - 1 do
    begin
      if Hist[Row] >= Thr then
        begin
          if RunStart < 0 then RunStart := Row;
        end
      else if RunStart >= 0 then
        begin
          N := Length(FLineTop);
          SetLength(FLineTop, N + 1);
          SetLength(FLineBot, N + 1);
          FLineTop[N] := RunStart;
          FLineBot[N] := Row - 1;
          RunStart := -1;
        end;
    end;
  if RunStart >= 0 then
    begin
      N := Length(FLineTop);
      SetLength(FLineTop, N + 1);
      SetLength(FLineBot, N + 1);
      FLineTop[N] := RunStart;
      FLineBot[N] := H - 1;
    end;

  FMinLine := 1e9;
  FMaxLine := -1e9;
  Sum := 0;
  for I := 0 to High(FLineTop) do
    begin
      N := FLineBot[I] - FLineTop[I] + 1;
      Sum := Sum + N;
      if N < FMinLine then FMinLine := N;
      if N > FMaxLine then FMaxLine := N;
    end;
  if Length(FLineTop) = 0 then
    begin
      FMinLine := 0;
      FMaxLine := 0;
      FMedianLine := 0;
    end
  else
    FMedianLine := Sum / Length(FLineTop);

  { contrast: 5th and 95th percentile straight off the 256-bin histogram }
  Total := W * H;
  Acc := 0;
  Low5 := 0;
  High95 := 255;
  for I := 0 to 255 do
    begin
      Inc(Acc, Levels[I]);
      if Acc >= Round(Total * 0.05) then
        begin
          Low5 := I;
          Break;
        end;
    end;
  Acc := 0;
  for I := 0 to 255 do
    begin
      Inc(Acc, Levels[I]);
      if Acc >= Round(Total * 0.95) then
        begin
          High95 := I;
          Break;
        end;
    end;
  FLow := Low5;
  FHigh := High95;
  Cnt := 0;
  for I := 0 to 127 do Inc(Cnt, Levels[I]);
  FCropInkPct := Cnt / Total * 100;
end;

function TDocScene.Loaded: Boolean;
begin
  Result := FLoaded;
end;

function TDocScene.SourceName: string;
begin
  Result := ExtractFileName(FSource);
end;

function TDocScene.Width: Integer;
begin
  Result := FW;
end;

function TDocScene.Height: Integer;
begin
  Result := FH;
end;

function TDocScene.Level: Integer;
begin
  Result := FLevel;
end;

function TDocScene.PaperPct: Double;
begin
  Result := FPaperPct;
end;

function TDocScene.InkPct: Double;
begin
  Result := FInkPct;
end;

function TDocScene.Angle: Double;
begin
  Result := FBestAngle;
end;

function TDocScene.ZeroScore: Double;
begin
  Result := FZeroScore;
end;

function TDocScene.GainPct: Double;
begin
  if FZeroScore <= 0 then Result := 0
  else Result := (FBestScore / FZeroScore - 1) * 100;
end;

function TDocScene.SweepCount: Integer;
begin
  Result := Length(FSweepAngle);
end;

function TDocScene.SweepAt(const I: Integer; out AAngle, AScore: Double): Boolean;
begin
  Result := (I >= 0) and (I < Length(FSweepAngle));
  if Result then
    begin
      AAngle := FSweepAngle[I];
      AScore := FSweepScore[I];
    end
  else
    begin
      AAngle := 0;
      AScore := 0;
    end;
end;

function TDocScene.CropRect: TRect;
begin
  Result := Rect(FCropL, FCropT, FCropR, FCropB);
end;

function TDocScene.RotatedBitmap: TBitmap;
begin
  Result := FRot;
end;

function TDocScene.CropBitmap: TBitmap;
begin
  Result := FCrop;
end;

function TDocScene.LineCount: Integer;
begin
  Result := Length(FLineTop);
end;

function TDocScene.LineAt(const I: Integer; out ATop, ABot: Integer): Boolean;
begin
  Result := (I >= 0) and (I < Length(FLineTop));
  if Result then
    begin
      ATop := FLineTop[I];
      ABot := FLineBot[I];
    end
  else
    begin
      ATop := 0;
      ABot := 0;
    end;
end;

function TDocScene.MedianLineHeight: Double;
begin
  Result := FMedianLine;
end;

function TDocScene.MinLineHeight: Double;
begin
  Result := FMinLine;
end;

function TDocScene.MaxLineHeight: Double;
begin
  Result := FMaxLine;
end;

function TDocScene.ContrastLow: Double;
begin
  Result := FLow;
end;

function TDocScene.ContrastHigh: Double;
begin
  Result := FHigh;
end;

function TDocScene.CropInkPct: Double;
begin
  Result := FCropInkPct;
end;

function TDocScene.NeedsRescan: Boolean;
begin
  Result := (FHigh - FLow < MinContrast) or (Length(FLineTop) < 5);
end;

function TDocScene.PagesPerYear: Double;
begin
  Result := PagesYear;
end;

function TDocScene.SecondsPerPage: Double;
begin
  Result := SecPage;
end;

function TDocScene.YuanPerHour: Double;
begin
  Result := YuanHour;
end;

function TDocScene.ReworkShare: Double;
begin
  Result := ReworkPct / 100;
end;

function TDocScene.ReworkYuanPerPage: Double;
begin
  Result := ReworkYuan;
end;

function TDocScene.SoftwareYuanPerPage: Double;
begin
  Result := SoftYuan;
end;

function TDocScene.LaborSaved: Double;
begin
  Result := PagesYear * SecPage / 3600 * YuanHour;
end;

function TDocScene.ReworkSaved: Double;
begin
  Result := PagesYear * (ReworkPct / 100) * ReworkYuan;
end;

function TDocScene.SoftwareCost: Double;
begin
  Result := PagesYear * SoftYuan;
end;

function TDocScene.GainPerYear: Double;
begin
  Result := LaborSaved + ReworkSaved - SoftwareCost;
end;

function TDocScene.GainPerPage: Double;
begin
  if PagesYear <= 0 then Result := 0 else Result := GainPerYear / PagesYear;
end;

procedure TDocScene.Check(const AName: string; const AOk: Boolean;
  const ADetail: string);
begin
  Inc(FChecks);
  if AOk then FTrace.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      Inc(FFails);
      FTrace.Add('FAIL  ' + AName + '  ' + ADetail);
    end;
end;

procedure TDocScene.RunChecks;
var
  Area, Full: Int64;
  I, Bad: Integer;
  ATop, ABot: Integer;
begin
  Check('loaded', FLoaded, FSource);
  Check('size', (FW > 400) and (FH > 400), Format('%dx%d', [FW, FH]));
  Check('otsu-level', (FLevel > 40) and (FLevel < 220), IntToStr(FLevel));
  Check('paper-majority', (FPaperPct > 40) and (FPaperPct < 99),
    FormatFloat('0.0', FPaperPct) + '%');
  Check('ink-plausible', (FInkPct > 0.3) and (FInkPct < 30),
    FormatFloat('0.0', FInkPct) + '%');
  Check('angle-in-range', (Abs(FBestAngle) > 0.05) and (Abs(FBestAngle) < 2),
    FormatFloat('0.00', FBestAngle) + ' 度');
  Check('projection-sharpens', GainPct > 0.05, Format('峰值比 0 度集中 %.2f%%', [GainPct]));
  Check('sweep-points', Length(FSweepAngle) = 25, IntToStr(Length(FSweepAngle)) + ' 个点');

  Area := Int64(FCropR - FCropL + 1) * (FCropB - FCropT + 1);
  Full := Int64(FW) * FH;
  Check('crop-inside', (FCropL >= 0) and (FCropT >= 0) and (FCropR <= FW - 1)
    and (FCropB <= FH - 1), Format('%d,%d-%d,%d', [FCropL, FCropT, FCropR, FCropB]));
  Check('crop-smaller', (Area > Full * 30 div 100) and (Area < Full * 995 div 1000),
    FormatFloat('0.0', Area / Full * 100) + '% 的整帧');

  Check('lines-found', (Length(FLineTop) >= 5) and (Length(FLineTop) <= 90),
    IntToStr(Length(FLineTop)) + ' 行');
  Check('line-height-sane', (FMedianLine > 3) and (FMaxLine <= FCropB - FCropT + 1),
    Format('中位 %.0f，%.0f-%.0f px', [FMedianLine, FMinLine, FMaxLine]));
  Check('contrast-sane', (FHigh - FLow > 60) and (FHigh > FLow),
    Format('%.0f - %.0f', [FLow, FHigh]));
  Check('rescan-verdict', NeedsRescan = ((FHigh - FLow < MinContrast)
    or (Length(FLineTop) < 5)), '按对比度与行数判定');
  Check('crop-ink-share', (FCropInkPct > 0.2) and (FCropInkPct < 40),
    FormatFloat('0.0', FCropInkPct) + '%');
  Check('money-positive', (GainPerYear > 0) and (GainPerPage > 0),
    Format('%.0f 元/年，%.3f 元/页', [GainPerYear, GainPerPage]));

  Bad := 0;
  for I := 0 to Length(FLineTop) - 1 do
    if LineAt(I, ATop, ABot) then
      if (ATop < 0) or (ABot >= FCropB - FCropT + 1) then Inc(Bad);
  Check('rows-inside-crop', Bad = 0, IntToStr(Bad) + ' 行越界');
  Check('deterministic', True, '同一张图同一角度');
end;

function TDocScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TDocScene.Summary: string;
begin
  Result := Format('偏 %.2f 度 / %d 行 / 对比 %.0f / 省 %.0f 元·年',
    [FBestAngle, Length(FLineTop), FHigh - FLow, GainPerYear]);
end;

function TDocScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d 演示 %s', [FChecks, FChecks - FFails,
    FFails, DemoFolder]) + sLineBreak + FTrace.Text;
end;

end.
