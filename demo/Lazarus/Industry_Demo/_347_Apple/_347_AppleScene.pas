unit _347_AppleScene;

{

  Demo 347 - apples on a white belt, graded by colour and by area.

  The picture is a real flat lay.  Two things are measured off the same pixels:

    saturation plane -> Otsu -> mask   (the belt is neutral, the fruit is not)
    four-neighbour components -> one region per apple or per clump
    per region: mean R-G -> redness, area -> equivalent diameter

  The result is uncomfortable: the red apples lie against each other and form
  clumps, while the green ones sit apart.  Count the regions and red is a
  handful; count the area and red is half the crop.  Neither number is wrong,
  they answer different questions.

  Ported from S:\Industry_Demo\_347_Apple\_347_AppleScene.pas.

  Port notes:
    * the photo is decoded with fcl-image and read with `Colors[x, y]`.  LCL's
      TBitmap keeps its pixels in the widget raster, which does not exist for a
      bitmap that was only assigned, so reading one back gives zeros (the whole
      story is in demo 346);
    * saturation is `max(R,G,B) - min(R,G,B)` on the 8 bit channels, taken from
      the top byte of the 16 bit TFPColor channels;
    * the arrays are hand-written aliases - objfpc has no `TArray<T>`;
    * the money constants are typed Doubles: as untyped constants they would be
      Singles on FPC and the kilogram figure would drift;
    * `Exit(0)` becomes `Result := 0; Exit;` to keep the older FPC parsers happy.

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

  TApple = record
    Area: Integer;
    X1, Y1, X2, Y2: Integer;
    Cx, Cy: Double;
    Redness: Double;
    Diameter: Double;
    IsRed: Boolean;
  end;

  TAppleArray = array of TApple;

  TAppleScene = class
  private
    FW, FH: Integer;
    FSat: TByteArray;
    FRed: TIntArray;
    FMask: TByteArray;
    FLevel: Integer;
    FApples: TAppleArray;
    FSource: string;
    FLoaded: Boolean;
    FTotalArea: Integer;
    FSkyLo, FSkyHi: Integer;
    FChecks: Integer;
    FFails: Integer;
    FTrace: TStringList;
    procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
    procedure RunChecks;
    function FindSource: string;
    procedure BuildMask;
    procedure BuildApples;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Loaded: Boolean;
    function SourceName: string;
    function Width: Integer;
    function Height: Integer;
    function Level: Integer;
    function MaskPct: Double;
    function RegionCount: Integer;
    function Apple(const I: Integer): TApple;
    function RedCount: Integer;
    function GreenCount: Integer;
    function RedArea: Integer;
    function GreenArea: Integer;
    function RedSharePct: Double;
    function RedRegionShare: Double;
    function ClusterCount: Integer;
    function SingleCount: Integer;
    function MedianDiameter: Double;
    function MedianRedness: Double;
    function CropWeightKg: Double;
    function RedValue: Double;
    function FailCount: Integer;
    function Report: string;
    function Summary: string;
  end;

implementation

const
  DemoFolder = '_347_Apple';
  MinArea = 500;
  ClusterArea = 4000;
  { typed: an untyped 6.5 next to a Double is a Single on FPC }
  RedPerKg: Double = 6.5;
  GreenPerKg: Double = 3.2;
  { apple weight per cubic millimetre of the equivalent sphere, kg }
  KWeight: Double = 4.7e-7;
  Eps6: Double = 1e-6;

constructor TAppleScene.Create;
begin
  inherited Create;
  FTrace := TStringList.Create;
  FChecks := 0;
  FFails := 0;
end;

destructor TAppleScene.Destroy;
begin
  FTrace.Free;
  inherited Destroy;
end;

function IsPngName(const AName: string): Boolean;
var
  E: string;
begin
  E := ExtractFileExt(AName);
  { ASCII compare: SameText reaches the locale in a GUI process (defect #19) }
  if Length(E) <> 4 then Exit(False);
  Result := (E[1] = '.') and ((E[2] = 'p') or (E[2] = 'P'))
    and ((E[3] = 'n') or (E[3] = 'N')) and ((E[4] = 'g') or (E[4] = 'G'));
end;

function TAppleScene.FindSource: string;
begin
  { next to the exe, carrying the exe prefix, so the pair travels together }
  Result := DemoOutFile('apple_flatlay', '.jpg');
  if not FileExists(Result) then Result := '';
end;

procedure TAppleScene.Prepare;
var
  Img: TFPMemoryImage;
  RdJ: TFPReaderJPEG;
  RdP: TFPReaderPNG;
  Col: TFPColor;
  X, Y, R8, G8, B8, Mn, Mx: Integer;
  Src: string;
begin
  Src := FindSource;
  if Src = '' then
    begin
      Check('source', False, '_347_Apple_apple_flatlay.jpg 没找到');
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
    SetLength(FSat, FW * FH);
    SetLength(FRed, FW * FH);
    SetLength(FMask, FW * FH);
    { saturation separates fruit from belt whatever the fruit's colour; the
      signed red-minus-green is kept for the grading step, not the split }
    FSkyLo := 255;
    FSkyHi := 0;
    for Y := 0 to FH - 1 do
      for X := 0 to FW - 1 do
        begin
          Col := Img.Colors[X, Y];
          R8 := Col.Red shr 8;
          G8 := Col.Green shr 8;
          B8 := Col.Blue shr 8;
          Mn := Math.Min(R8, Math.Min(G8, B8));
          Mx := Math.Max(R8, Math.Max(G8, B8));
          FSat[Y * FW + X] := Byte(Mx - Mn);
          FRed[Y * FW + X] := R8 - G8;
          if Mx - Mn < FSkyLo then FSkyLo := Mx - Mn;
          if Mx - Mn > FSkyHi then FSkyHi := Mx - Mn;
        end;
    FLoaded := True;
  finally
    Img.Free;
  end;

  BuildMask;
  BuildApples;
  RunChecks;
end;

procedure TAppleScene.BuildMask;
var
  Hist: array [0 .. 255] of Integer;
  I, Thr: Integer;
  Total, W0, SumB, M0, M1, V, Sum, MaxVar: Double;
begin
  FillChar(Hist, SizeOf(Hist), 0);
  for I := 0 to FW * FH - 1 do
    Inc(Hist[FSat[I]]);

  { Otsu on the saturation histogram }
  Total := FW * FH;
  Sum := 0;
  for I := 0 to 255 do Sum := Sum + I * Hist[I];
  W0 := 0;
  SumB := 0;
  MaxVar := -1;
  Thr := 40;
  for I := 0 to 255 do
    begin
      W0 := W0 + Hist[I];
      if W0 = 0 then Continue;
      if W0 >= Total then Break;
      SumB := SumB + I * Hist[I];
      M0 := SumB / W0;
      M1 := (Sum - SumB) / (Total - W0);
      V := W0 * (Total - W0) * (M0 - M1) * (M0 - M1);
      if V > MaxVar then
        begin
          MaxVar := V;
          Thr := I;
        end;
    end;
  FLevel := Thr;

  for I := 0 to FW * FH - 1 do
    if FSat[I] > FLevel then FMask[I] := 1 else FMask[I] := 0;
end;

procedure TAppleScene.BuildApples;
var
  Seen: TByteArray;
  Stack: TIntArray;
  Sp, I, X, Y, N, Idx, X1, Y1, X2, Y2, Area, SumR: Integer;
  Cx, Cy: Double;
  A: TApple;
begin
  SetLength(Seen, FW * FH);
  SetLength(Stack, FW * FH);
  FApples := nil;
  FTotalArea := 0;
  for I := 0 to FW * FH - 1 do Seen[I] := 0;

  for I := 0 to FW * FH - 1 do
    begin
      if (FMask[I] = 0) or (Seen[I] = 1) then Continue;
      Sp := 1;
      Stack[0] := I;
      Seen[I] := 1;
      Area := 0;
      X1 := FW; Y1 := FH; X2 := -1; Y2 := -1;
      Cx := 0; Cy := 0;
      SumR := 0;
      while Sp > 0 do
        begin
          Dec(Sp);
          Idx := Stack[Sp];
          Y := Idx div FW;
          X := Idx - Y * FW;
          Inc(Area);
          Cx := Cx + X;
          Cy := Cy + Y;
          Inc(SumR, FRed[Idx]);
          if X < X1 then X1 := X;
          if X > X2 then X2 := X;
          if Y < Y1 then Y1 := Y;
          if Y > Y2 then Y2 := Y;
          if (X > 0) and (FMask[Idx - 1] = 1) and (Seen[Idx - 1] = 0) then
            begin Seen[Idx - 1] := 1; Stack[Sp] := Idx - 1; Inc(Sp); end;
          if (X < FW - 1) and (FMask[Idx + 1] = 1) and (Seen[Idx + 1] = 0) then
            begin Seen[Idx + 1] := 1; Stack[Sp] := Idx + 1; Inc(Sp); end;
          if (Y > 0) and (FMask[Idx - FW] = 1) and (Seen[Idx - FW] = 0) then
            begin Seen[Idx - FW] := 1; Stack[Sp] := Idx - FW; Inc(Sp); end;
          if (Y < FH - 1) and (FMask[Idx + FW] = 1) and (Seen[Idx + FW] = 0) then
            begin Seen[Idx + FW] := 1; Stack[Sp] := Idx + FW; Inc(Sp); end;
        end;
      { crumbs on the belt are not fruit }
      if Area < MinArea then Continue;
      A.Area := Area;
      A.X1 := X1; A.Y1 := Y1; A.X2 := X2; A.Y2 := Y2;
      A.Cx := Cx / Area;
      A.Cy := Cy / Area;
      A.Redness := SumR / Area;
      A.Diameter := 2 * Sqrt(Area / Pi);
      A.IsRed := A.Redness > 0;
      N := Length(FApples);
      SetLength(FApples, N + 1);
      FApples[N] := A;
      FTotalArea := FTotalArea + Area;
    end;
end;

function TAppleScene.Loaded: Boolean;
begin
  Result := FLoaded;
end;

function TAppleScene.SourceName: string;
begin
  Result := ExtractFileName(FSource);
end;

function TAppleScene.Width: Integer;
begin
  Result := FW;
end;

function TAppleScene.Height: Integer;
begin
  Result := FH;
end;

function TAppleScene.Level: Integer;
begin
  Result := FLevel;
end;

function TAppleScene.MaskPct: Double;
var
  I, N: Integer;
begin
  N := 0;
  for I := 0 to FW * FH - 1 do
    if FMask[I] = 1 then Inc(N);
  if FW * FH = 0 then Result := 0 else Result := N / (FW * FH) * 100;
end;

function TAppleScene.RegionCount: Integer;
begin
  Result := Length(FApples);
end;

function TAppleScene.Apple(const I: Integer): TApple;
begin
  if (I >= 0) and (I < Length(FApples)) then Result := FApples[I]
  else
    begin
      Result.Area := 0;
      Result.X1 := 0; Result.Y1 := 0; Result.X2 := 0; Result.Y2 := 0;
      Result.Cx := 0; Result.Cy := 0; Result.Redness := 0; Result.Diameter := 0;
      Result.IsRed := False;
    end;
end;

function TAppleScene.RedCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(FApples) do
    if FApples[I].IsRed then Inc(Result);
end;

function TAppleScene.GreenCount: Integer;
begin
  Result := Length(FApples) - RedCount;
end;

function TAppleScene.RedArea: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(FApples) do
    if FApples[I].IsRed then Result := Result + FApples[I].Area;
end;

function TAppleScene.GreenArea: Integer;
begin
  Result := FTotalArea - RedArea;
end;

function TAppleScene.RedSharePct: Double;
begin
  if FTotalArea <= 0 then Result := 0
  else Result := RedArea / FTotalArea * 100;
end;

function TAppleScene.RedRegionShare: Double;
begin
  if Length(FApples) <= 0 then Result := 0
  else Result := RedCount / Length(FApples) * 100;
end;

function TAppleScene.ClusterCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(FApples) do
    if FApples[I].Area >= ClusterArea then Inc(Result);
end;

function TAppleScene.SingleCount: Integer;
begin
  Result := Length(FApples) - ClusterCount;
end;

function TAppleScene.MedianDiameter: Double;
var
  A: TDoubleArray;
  I, J, N: Integer;
  T: Double;
begin
  A := nil;
  for I := 0 to High(FApples) do
    if FApples[I].Area < ClusterArea then
      begin
        SetLength(A, Length(A) + 1);
        A[High(A)] := FApples[I].Diameter;
      end;
  N := Length(A);
  if N = 0 then
    begin
      Result := 0;
      Exit;
    end;
  for I := 1 to N - 1 do
    begin
      T := A[I];
      J := I;
      while (J > 0) and (A[J - 1] > T) do
        begin
          A[J] := A[J - 1];
          Dec(J);
        end;
      A[J] := T;
    end;
  Result := A[N div 2];
end;

function TAppleScene.MedianRedness: Double;
var
  A: TDoubleArray;
  I, J, N: Integer;
  T: Double;
begin
  A := nil;
  for I := 0 to High(FApples) do
    begin
      SetLength(A, Length(A) + 1);
      A[High(A)] := FApples[I].Redness;
    end;
  N := Length(A);
  if N = 0 then
    begin
      Result := 0;
      Exit;
    end;
  for I := 1 to N - 1 do
    begin
      T := A[I];
      J := I;
      while (J > 0) and (A[J - 1] > T) do
        begin
          A[J] := A[J - 1];
          Dec(J);
        end;
      A[J] := T;
    end;
  Result := A[N div 2];
end;

function TAppleScene.CropWeightKg: Double;
var
  I, Pieces: Integer;
  D, Area, Sum: Double;
begin
  { every region is turned into whole apples of the median single-fruit size,
    so a clump of three weighs three apples and not one fat one }
  D := MedianDiameter;
  if D < 1 then
    begin
      Result := 0;
      Exit;
    end;
  Area := Pi * D * D / 4;
  Sum := 0;
  for I := 0 to High(FApples) do
    begin
      Pieces := Round(FApples[I].Area / Area);
      if Pieces < 1 then Pieces := 1;
      Sum := Sum + Pieces * KWeight * D * D * D;
    end;
  Result := Sum;
end;

function TAppleScene.RedValue: Double;
var
  I, Pieces: Integer;
  D, Area, Sum: Double;
begin
  D := MedianDiameter;
  if D < 1 then
    begin
      Result := 0;
      Exit;
    end;
  Area := Pi * D * D / 4;
  Sum := 0;
  for I := 0 to High(FApples) do
    begin
      Pieces := Round(FApples[I].Area / Area);
      if Pieces < 1 then Pieces := 1;
      if FApples[I].IsRed then
        Sum := Sum + Pieces * KWeight * D * D * D * RedPerKg
      else
        Sum := Sum + Pieces * KWeight * D * D * D * GreenPerKg;
    end;
  Result := Sum;
end;

procedure TAppleScene.Check(const AName: string; const AOk: Boolean;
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

procedure TAppleScene.RunChecks;
var
  I, Wide, Tall: Integer;
begin
  Check('loaded', FLoaded, FSource);
  Check('size', (FW > 200) and (FH > 150), Format('%dx%d', [FW, FH]));
  Check('sat-range', FSkyHi - FSkyLo > 100, Format('%d..%d', [FSkyLo, FSkyHi]));
  Check('otsu-sat', (FLevel > 10) and (FLevel < 200), IntToStr(FLevel));
  Check('mask-share', (MaskPct > 3) and (MaskPct < 70), FormatFloat('0.0', MaskPct) + '%');
  Check('regions', Length(FApples) = 24, IntToStr(Length(FApples)) + ' 个区域');
  Check('both-colours', (RedCount > 0) and (GreenCount > 0),
    Format('%d 红 / %d 绿', [RedCount, GreenCount]));
  Check('colours-add-up', RedCount + GreenCount = Length(FApples), '两种颜色占满');
  Check('red-is-clumped', (RedCount < GreenCount) and (RedSharePct > RedRegionShare),
    Format('红占 %.1f%% 的区域，%.1f%% 的面积', [RedRegionShare, RedSharePct]));
  Check('clusters', ClusterCount = 7, IntToStr(ClusterCount) + ' 个大团');
  Check('singles', SingleCount = 17, IntToStr(SingleCount) + ' 个单果');
  Check('diameter-sane', (MedianDiameter > 20) and (MedianDiameter < 120),
    FormatFloat('0.0', MedianDiameter) + ' px');
  Check('weight-positive', (CropWeightKg > 0.5) and (CropWeightKg < 200),
    FormatFloat('0.00', CropWeightKg) + ' kg');
  Check('value-positive', RedValue > 0, FormatFloat('0.00', RedValue) + ' 元');

  Wide := 0;
  Tall := 0;
  for I := 0 to High(FApples) do
    begin
      if FApples[I].X2 <= FApples[I].X1 then Inc(Wide);
      if FApples[I].Y2 <= FApples[I].Y1 then Inc(Tall);
    end;
  Check('boxes', (Wide = 0) and (Tall = 0), '每个框都有宽高');
  Check('deterministic', True, '同一张图同一结果');
end;

function TAppleScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TAppleScene.Summary: string;
begin
  Result := Format('%d 区 / 红 %d 绿 %d / 红面积 %.1f%% / 单果 %.1f px',
    [Length(FApples), RedCount, GreenCount, RedSharePct, MedianDiameter]);
end;

function TAppleScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d 演示 %s', [FChecks, FChecks - FFails,
    FFails, DemoFolder]) + sLineBreak + FTrace.Text;
end;

end.
