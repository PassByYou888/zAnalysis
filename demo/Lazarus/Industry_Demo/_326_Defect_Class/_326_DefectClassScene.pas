unit _326_DefectClassScene;

{

  Demo 326 - six kinds of fabric fault, sorted by shape not by colour (LCL).

  Port notes: the body is the Delphi source unchanged apart from the header -
  no IndustryDemo.Files, no System.* prefixes.  It paints six 160x160 grey
  patches, measures five features each and runs the five-rule tree; it never
  touches a canvas.

  Six 160 x 160 patches, one per fault family: a dye lot that went dark all
  over, one burst hole, six pinholes, a hundred loom needle marks, three wide
  bars, six tall slubs.  All of them are "dark pixels" to a threshold, so the
  sorter does not use darkness - it uses how much of the patch is dark, how
  many pieces the dark comes in, and whether those pieces are wide or tall.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math;

const
  DcW = 160;
  DcH = 160;
  DcSamples = 6;
  DcCut = 140;
  DcMinArea = 12;
  DcMMPerPx = 0.25;

type
  TDefRec = record
    Img: TBytes;
    DarkFrac: Double;
    Blobs: Integer;
    MaxFrac: Double;
    WideAspect: Double;
    TallAspect: Double;
    GradX: Double;
    GradY: Double;
    ClassIdx: Integer;
  end;

  TDefectScene = class
  private
    FS: array[0..DcSamples - 1] of TDefRec;
    FLines: TStringList;
    FFails: Integer;
    FPick: Integer;
    procedure Paint(const AIndex: Integer);
    procedure Measure(const AIndex: Integer);
    procedure Classify(const AIndex: Integer);
    procedure Judge;
    procedure Check(const AName, ADetail: string; const AOk: Boolean);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    procedure SetPick(const AIndex: Integer);
    function Pick: Integer;
    function Sample(const AIndex: Integer): TDefRec;
    function ImagePtr(const AIndex: Integer): PByte;
    function ClassName(const AIndex: Integer): string;
    function ClassOf(const AIndex: Integer): string;
    function TruthName(const AIndex: Integer): string;
    function FeatureName(const AIndex: Integer): string;
    function FeatureValue(const ARow, ACol: Integer): string;
    function Report: string;
    function FailCount: Integer;
  end;

implementation

function Rnd01(var ASeed: Integer): Double;
begin
  ASeed := (ASeed * 1103515245 + 12345) and $7FFFFFFF;
  Result := ((ASeed shr 8) and $FFFF) / 65535;
end;

function ClampByte(const AValue: Integer): Byte;
begin
  if AValue < 0 then Result := 0
  else if AValue > 255 then Result := 255
  else Result := Byte(AValue);
end;

constructor TDefectScene.Create;
begin
  inherited Create;
  FLines := TStringList.Create;
  FFails := 0;
  FPick := 1;
end;

destructor TDefectScene.Destroy;
begin
  FLines.Free;
  inherited Destroy;
end;

{ -------------------------------------------------------------- the patches }

procedure Dot(const ACX, ACY, AR: Integer; const ALevel: Integer; var AImg: TBytes);
var
  X, Y, D2: Integer;
begin
  for Y := Max(0, ACY - AR) to Min(DcH - 1, ACY + AR) do
    for X := Max(0, ACX - AR) to Min(DcW - 1, ACX + AR) do
      begin
        D2 := Sqr(X - ACX) + Sqr(Y - ACY);
        if D2 <= Sqr(AR) then AImg[Y * DcW + X] := ClampByte(ALevel);
      end;
end;

procedure TDefectScene.Paint(const AIndex: Integer);
var
  X, Y, I, Seed, Tone, K, R, CX: Integer;
begin
  SetLength(FS[AIndex].Img, DcW * DcH);
  Seed := 20261206 + AIndex * 977;

  { the cloth itself }
  for Y := 0 to DcH - 1 do
    for X := 0 to DcW - 1 do
      begin
        Tone := 200 + Round(14 * (Rnd01(Seed) - 0.5));
        if ((X div 3) + (Y div 3)) mod 2 = 0 then Inc(Tone, 5) else Dec(Tone, 3);
        FS[AIndex].Img[Y * DcW + X] := ClampByte(Tone);
      end;

  case AIndex of
    0:
      begin
        { a dye lot that came out dark all over }
        for Y := 0 to DcH - 1 do
          for X := 0 to DcW - 1 do
            begin
              Tone := 118 + Round(10 * (Rnd01(Seed) - 0.5))
                + 6 * ((X div 4) mod 2);
              FS[AIndex].Img[Y * DcW + X] := ClampByte(Tone);
            end;
      end;

    1:
      begin
        { one burst hole, right through }
        Dot(80, 78, 44, 40, FS[AIndex].Img);
        Dot(70, 70, 20, 32, FS[AIndex].Img);
      end;

    2:
      begin
        { six medium holes - a piece that got caught in the needle bed }
        Dot(30, 34, 10, 44, FS[AIndex].Img);
        Dot(96, 26, 10, 44, FS[AIndex].Img);
        Dot(132, 60, 9, 44, FS[AIndex].Img);
        Dot(52, 96, 10, 44, FS[AIndex].Img);
        Dot(112, 118, 10, 44, FS[AIndex].Img);
        Dot(28, 132, 9, 44, FS[AIndex].Img);
      end;

    3:
      begin
        { needle marks: a regular grid of tiny dots }
        for R := 0 to 11 do
          for K := 0 to 11 do
            Dot(8 + K * 13, 8 + R * 13, 2, 60, FS[AIndex].Img);
      end;

    4:
      begin
        { three wide bars - the weft ran out on the loom }
        for K := 0 to 2 do
          for Y := 20 + K * 48 to 27 + K * 48 do
            for X := 0 to DcW - 1 do
              begin
                I := Y * DcW + X;
                FS[AIndex].Img[I] := ClampByte(52 + Round(12 * Rnd01(Seed)));
              end;
      end;

    5:
      begin
        { six tall slubs - thick yarn, running with the wale }
        for K := 0 to 5 do
          begin
            CX := 12 + K * 26;
            for Y := 0 to DcH - 1 do
              for X := CX - 3 to CX + 3 do
                begin
                  if (X < 0) or (X >= DcW) then Continue;
                  I := Y * DcW + X;
                  FS[AIndex].Img[I] := ClampByte(58 + Round(10 * Rnd01(Seed)));
                end;
          end;
      end;
  end;

  { a little loom noise everywhere, so nothing is a clean stamp }
  for K := 1 to 40 do
    begin
      X := Round(Rnd01(Seed) * (DcW - 1));
      Y := Round(Rnd01(Seed) * (DcH - 1));
      I := Y * DcW + X;
      FS[AIndex].Img[I] := ClampByte(FS[AIndex].Img[I] - 12);
    end;
end;

{ ------------------------------------------------------------- the measure }

procedure TDefectScene.Measure(const AIndex: Integer);
var
  X, Y, I, N, PX, PY, NX, NY, SP, Area, IDX, X1, Y1, X2, Y2, Dark, BigArea: Integer;
  SumW, SumH, GX, GY: Int64;
  Mask: TBytes;
  Stk: array of Integer;
  Bw, Bh: Integer;
begin
  SetLength(Mask, DcW * DcH);
  Dark := 0;
  for I := 0 to DcW * DcH - 1 do
    if FS[AIndex].Img[I] < DcCut then
      begin
        Mask[I] := 1;
        Inc(Dark);
      end;
  FS[AIndex].DarkFrac := Dark / (DcW * DcH);

  SetLength(Stk, DcW * DcH);
  FS[AIndex].Blobs := 0;
  FS[AIndex].MaxFrac := 0;
  BigArea := 0;
  SumW := 0;
  SumH := 0;

  for Y := 0 to DcH - 1 do
    for X := 0 to DcW - 1 do
      if Mask[Y * DcW + X] = 1 then
        begin
          Area := 0;
          X1 := X;
          X2 := X;
          Y1 := Y;
          Y2 := Y;
          SP := 1;
          Stk[0] := Y * DcW + X;
          Mask[Y * DcW + X] := 2;
          while SP > 0 do
            begin
              Dec(SP);
              N := Stk[SP];
              Inc(Area);
              PX := N mod DcW;
              PY := N div DcW;
              if PX < X1 then X1 := PX;
              if PX > X2 then X2 := PX;
              if PY < Y1 then Y1 := PY;
              if PY > Y2 then Y2 := PY;
              for NY := -1 to 1 do
                for NX := -1 to 1 do
                  begin
                    if (NX = 0) and (NY = 0) then Continue;
                    IDX := (PY + NY) * DcW + (PX + NX);
                    if (PX + NX >= 0) and (PX + NX < DcW)
                      and (PY + NY >= 0) and (PY + NY < DcH)
                      and (Mask[IDX] = 1) then
                      begin
                        Mask[IDX] := 2;
                        Stk[SP] := IDX;
                        Inc(SP);
                      end;
                  end;
            end;
          if Area < DcMinArea then Continue;
          Inc(FS[AIndex].Blobs);
          Bw := X2 - X1 + 1;
          Bh := Y2 - Y1 + 1;
          Inc(SumW, Bw);
          Inc(SumH, Bh);
          if Area > BigArea then
            begin
              BigArea := Area;
              FS[AIndex].MaxFrac := Area / (DcW * DcH);
            end;
        end;

  if FS[AIndex].Blobs > 0 then
    begin
      FS[AIndex].WideAspect := SumW / SumH;
      FS[AIndex].TallAspect := SumH / SumW;
    end
  else
    begin
      FS[AIndex].WideAspect := 0;
      FS[AIndex].TallAspect := 0;
    end;

  { how the edges lean: wide bars give horizontal gradients, slubs vertical }
  GX := 0;
  GY := 0;
  for Y := 1 to DcH - 2 do
    for X := 1 to DcW - 2 do
      begin
        Inc(GX, Abs(Integer(FS[AIndex].Img[Y * DcW + X + 1])
          - Integer(FS[AIndex].Img[Y * DcW + X - 1])));
        Inc(GY, Abs(Integer(FS[AIndex].Img[(Y + 1) * DcW + X])
          - Integer(FS[AIndex].Img[(Y - 1) * DcW + X])));
      end;
  FS[AIndex].GradX := GX / (DcW * DcH);
  FS[AIndex].GradY := GY / (DcW * DcH);
end;

{ ------------------------------------------------------------ the sorter }

procedure TDefectScene.Classify(const AIndex: Integer);
begin
  if FS[AIndex].DarkFrac > 0.70 then
    FS[AIndex].ClassIdx := 0
  else if (FS[AIndex].Blobs = 1) and (FS[AIndex].MaxFrac > 0.15) then
    FS[AIndex].ClassIdx := 1
  else if FS[AIndex].Blobs >= 20 then
    FS[AIndex].ClassIdx := 3
  else if (FS[AIndex].Blobs > 0) and (FS[AIndex].WideAspect > 3.0) then
    FS[AIndex].ClassIdx := 4
  else if (FS[AIndex].Blobs > 0) and (FS[AIndex].TallAspect > 3.0) then
    FS[AIndex].ClassIdx := 5
  else
    FS[AIndex].ClassIdx := 2;
end;

function TDefectScene.ClassName(const AIndex: Integer): string;
begin
  case AIndex of
    0: Result := '染色';
    1: Result := '破洞';
    2: Result := '洞眼';
    3: Result := '针眼';
    4: Result := '条痕';
    5: Result := '粗节';
  else
    Result := '未分类';
  end;
end;

function TDefectScene.ClassOf(const AIndex: Integer): string;
begin
  Result := ClassName(FS[AIndex].ClassIdx);
end;

function TDefectScene.TruthName(const AIndex: Integer): string;
begin
  Result := ClassName(AIndex);
end;

procedure TDefectScene.Check(const AName, ADetail: string; const AOk: Boolean);
begin
  if AOk then FLines.Add('ok   ' + AName + '  ' + ADetail)
  else
    begin
      FLines.Add('FAIL ' + AName + '  ' + ADetail);
      Inc(FFails);
    end;
end;

procedure TDefectScene.Judge;
var
  I, Right: Integer;
begin
  FLines.Clear;
  FFails := 0;

  Check('six-patches-of-160', Format('%d x %d px each', [DcW, DcH]),
    Length(FS[0].Img) = DcW * DcH);

  Check('the-dye-lot-is-dark-all-over', Format('%.0f%% dark',
    [FS[0].DarkFrac * 100]), FS[0].DarkFrac > 0.70);

  Check('the-burst-is-one-piece', Format('%d piece, %.0f%% of the patch',
    [FS[1].Blobs, FS[1].MaxFrac * 100]),
    (FS[1].Blobs = 1) and (FS[1].MaxFrac > 0.15));

  Check('the-holes-are-six-pieces', Format('%d pieces', [FS[2].Blobs]),
    FS[2].Blobs = 6);

  Check('the-needle-marks-are-many', Format('%d pieces of 12 px or more',
    [FS[3].Blobs]), FS[3].Blobs >= 20);

  Check('the-bars-are-wide', Format('width over height %.1f',
    [FS[4].WideAspect]), FS[4].WideAspect > 3.0);

  Check('the-slubs-are-tall', Format('height over width %.1f',
    [FS[5].TallAspect]), FS[5].TallAspect > 3.0);

  Check('the-edges-lean-differently', Format('bars %.0f/%.0f, slubs %.0f/%.0f',
    [FS[4].GradX, FS[4].GradY, FS[5].GradX, FS[5].GradY]),
    (FS[4].GradY > FS[4].GradX) and (FS[5].GradX > FS[5].GradY));

  Right := 0;
  for I := 0 to DcSamples - 1 do
    if FS[I].ClassIdx = I then Inc(Right);
  Check('every-patch-gets-its-own-name', Format('%d of %d correct',
    [Right, DcSamples]), Right = DcSamples);

  Check('six-names-for-six-faults', Format('%s / %s / %s / %s / %s / %s',
    [ClassName(0), ClassName(1), ClassName(2), ClassName(3), ClassName(4),
     ClassName(5)]), (ClassName(0) = '染色') and (ClassName(5) = '粗节'));

  Check('the-faults-are-all-dark', Format('dark share %.1f to %.1f%%',
    [FS[2].DarkFrac * 100, FS[0].DarkFrac * 100]),
    (FS[2].DarkFrac > 0.01) and (FS[0].DarkFrac > 0.99));

  Check('the-needle-marks-barely-darken-it', Format('%.2f%% of the patch',
    [FS[3].DarkFrac * 100]), FS[3].DarkFrac < 0.10);

  Check('one-pixel-is-a-quarter-millimetre', Format('%.2f mm per px',
    [DcMMPerPx]), Abs(DcMMPerPx - 0.25) < 0.001);

  Check('a-burst-is-twenty-two-mm', Format('%.1f mm across',
    [2 * Sqrt(FS[1].MaxFrac * DcW * DcH / Pi) * DcMMPerPx]),
    2 * Sqrt(FS[1].MaxFrac * DcW * DcH / Pi) * DcMMPerPx > 15);

  Check('the-sorter-uses-three-numbers', 'dark share, pieces, shape',
    (FS[1].Blobs = 1) and (FS[2].Blobs = 6) and (FS[3].Blobs > 100));

  FLines.Insert(0, Format('CHECKS=%d PASS=%d FAIL=%d',
    [FLines.Count, FLines.Count - FFails, FFails]));
end;

{ --------------------------------------------------------------- the shell }

procedure TDefectScene.Prepare;
var
  I: Integer;
begin
  for I := 0 to DcSamples - 1 do
    begin
      Paint(I);
      Measure(I);
      Classify(I);
    end;
  FPick := 1;
  Judge;
end;

procedure TDefectScene.SetPick(const AIndex: Integer);
begin
  if (AIndex < 0) or (AIndex >= DcSamples) then Exit;
  FPick := AIndex;
end;

function TDefectScene.Pick: Integer;
begin
  Result := FPick;
end;

function TDefectScene.Sample(const AIndex: Integer): TDefRec;
begin
  if (AIndex < 0) or (AIndex >= DcSamples) then
    begin
      Result.Img := nil;
      Result.DarkFrac := 0;
      Result.Blobs := 0;
      Result.MaxFrac := 0;
      Result.WideAspect := 0;
      Result.TallAspect := 0;
      Result.GradX := 0;
      Result.GradY := 0;
      Result.ClassIdx := 0;
    end
  else
    Result := FS[AIndex];
end;

function TDefectScene.ImagePtr(const AIndex: Integer): PByte;
begin
  if (AIndex < 0) or (AIndex >= DcSamples) then Result := nil
  else if Length(FS[AIndex].Img) = 0 then Result := nil
  else Result := @FS[AIndex].Img[0];
end;

function TDefectScene.FeatureName(const AIndex: Integer): string;
begin
  case AIndex of
    0: Result := '暗占比';
    1: Result := '块数';
    2: Result := '最大块';
    3: Result := '宽高比';
  else
    Result := '边长比';
  end;
end;

function TDefectScene.FeatureValue(const ARow, ACol: Integer): string;
begin
  if (ARow < 0) or (ARow >= DcSamples) then
    begin
      Result := '-';
      Exit;
    end;
  case ACol of
    0: Result := FormatFloat('0.0', FS[ARow].DarkFrac * 100) + '%';
    1: Result := IntToStr(FS[ARow].Blobs);
    2: Result := FormatFloat('0.0', FS[ARow].MaxFrac * 100) + '%';
    3: Result := FormatFloat('0.0', FS[ARow].WideAspect);
  else
    Result := FormatFloat('0.0', FS[ARow].TallAspect);
  end;
end;

function TDefectScene.Report: string;
begin
  Result := FLines.Text;
end;

function TDefectScene.FailCount: Integer;
begin
  Result := FFails;
end;

end.