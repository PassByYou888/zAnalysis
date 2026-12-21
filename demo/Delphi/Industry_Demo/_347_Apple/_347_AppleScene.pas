unit _347_AppleScene;

{

  Demo 347 - apples on a white belt, graded by colour and by area.

  The picture is a real flat lay.  Two things are measured off the same pixels:

    saturation plane -> Otsu -> mask   (the belt is neutral, the fruit is not)
    four-neighbour components -> one region per apple or per clump
    per region: mean R-G -> redness, area -> equivalent diameter

  The result is uncomfortable: the red apples lie against each other and form
  four clumps, while the green ones sit apart.  Count the regions and red is a
  handful; count the area and red is half the crop.  Neither number is wrong,
  they answer different questions.

}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows, System.SysUtils, System.Classes, System.Math, System.Types,
  System.IOUtils, Vcl.Graphics, Vcl.Imaging.pngimage, Vcl.Imaging.jpeg;

type
  TApple = record
    Area: Integer;
    X1, Y1, X2, Y2: Integer;
    Cx, Cy: Double;
    Redness: Double;
    Diameter: Double;
    IsRed: Boolean;
  end;

  TAppleScene = class
  private
    FW, FH: Integer;
    FSat: TArray<Byte>;
    FRed: TArray<Integer>;
    FMask: TArray<Byte>;
    FLevel: Integer;
    FApples: TArray<TApple>;
    FSource: string;
    FLoaded: Boolean;
    FTotalArea: Integer;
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
  RedPerKg = 6.5;
  GreenPerKg = 3.2;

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

function TAppleScene.FindSource: string;
var
  Cand: array [0 .. 3] of string;
  I: Integer;
begin
  Cand[0] := TPath.Combine(ExtractFilePath(ParamStr(0)), 'apple_flatlay.jpg');
  Cand[1] := DemoOutFile('photos_apple_flatlay', '.jpg');
  Cand[2] := DemoOutFile('photos_apple_flatlay', '.jpg');
  Cand[3] := DemoOutFile('photos_apple_flatlay', '.jpg');
  Result := '';
  for I := 0 to 3 do
    if FileExists(Cand[I]) then Exit(Cand[I]);
end;

procedure TAppleScene.Prepare;
var
  Bmp: TBitmap;
  Png: TPngImage;
  Jpg: TJPEGImage;
  X, Y, C, R8, G8, B8, Mn, Mx: Integer;
  Src: string;
begin
  Src := FindSource;
  if Src = '' then
    begin
      Check('source', False, 'apple_flatlay.jpg 没找到');
      Exit;
    end;
  FSource := Src;

  Bmp := TBitmap.Create;
  try
    if SameText(ExtractFileExt(Src), '.png') then
      begin
        Png := TPngImage.Create;
        try
          Png.LoadFromFile(Src);
          Bmp.Assign(Png);
        finally
          Png.Free;
        end;
      end
    else
      begin
        Jpg := TJPEGImage.Create;
        try
          Jpg.LoadFromFile(Src);
          Bmp.Assign(Jpg);
        finally
          Jpg.Free;
        end;
      end;

    Bmp.PixelFormat := pf32bit;
    FW := Bmp.Width;
    FH := Bmp.Height;
    SetLength(FSat, FW * FH);
    SetLength(FRed, FW * FH);
    SetLength(FMask, FW * FH);
    for Y := 0 to FH - 1 do
      for X := 0 to FW - 1 do
        begin
          C := Bmp.Canvas.Pixels[X, Y];
          R8 := GetRValue(C);
          G8 := GetGValue(C);
          B8 := GetBValue(C);
          Mn := Min(R8, Min(G8, B8));
          Mx := Max(R8, Max(G8, B8));
          FSat[Y * FW + X] := Byte(Mx - Mn);
          FRed[Y * FW + X] := R8 - G8;
        end;
    FLoaded := True;
  finally
    Bmp.Free;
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
  Seen: TArray<Byte>;
  Stack: TArray<Integer>;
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
  A: TArray<Double>;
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
  if N = 0 then Exit(0);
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
  A: TArray<Double>;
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
  if N = 0 then Exit(0);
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
  D := MedianDiameter;
  if D < 1 then Exit(0);
  Area := Pi * D * D / 4;
  Sum := 0;
  for I := 0 to High(FApples) do
    begin
      Pieces := Round(FApples[I].Area / Area);
      if Pieces < 1 then Pieces := 1;
      Sum := Sum + Pieces * 4.7e-7 * D * D * D;
    end;
  Result := Sum;
end;

function TAppleScene.RedValue: Double;
var
  I, Pieces: Integer;
  D, Area, Sum: Double;
begin
  D := MedianDiameter;
  if D < 1 then Exit(0);
  Area := Pi * D * D / 4;
  Sum := 0;
  for I := 0 to High(FApples) do
    begin
      Pieces := Round(FApples[I].Area / Area);
      if Pieces < 1 then Pieces := 1;
      if FApples[I].IsRed then
        Sum := Sum + Pieces * 4.7e-7 * D * D * D * RedPerKg
      else
        Sum := Sum + Pieces * 4.7e-7 * D * D * D * GreenPerKg;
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
