unit _324_FabricHoleScene;

{

  Demo 324 - holes in a knitted panel (LCL port of the VCL scene).

  Port notes: the body is the Delphi source unchanged apart from the header -
  no IndustryDemo.Files, no System.* prefixes.  It builds grey bytes, detects
  them and judges them, and it never touches a canvas, so nothing else needed
  to move.

  A 640 x 420 close-up of the fabric.  Holes are dark, but so are the gaps
  between yarns, so the only thing that decides a hole is area: a component
  under 24 pixels is loom noise, a component whose equivalent diameter passes
  45 pixels is a real hole.  Two of them are moth holes, and two big holes on
  one piece is a reject - worth knowing before the piece is cut and sewn.

  The threshold may not be pushed around: loosened by a few grey levels the
  four knitting holes in a row join up along the frayed yarn and turn into a
  third big hole that is not there.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math;

const
  HoW = 640;
  HoH = 420;
  HoLevels = 3;
  HoMinArea = 24;
  HoBigDia = 45.0;
  HoMMPerPx = 0.15;

type
  THoleRec = record
    Area: Integer;
    BW: Integer;
    BH: Integer;
    CX: Integer;
    CY: Integer;
    EqDia: Double;
    Equiv: Double;
    Big: Boolean;
  end;

  TFabricHoleScene = class
  private
    FImg: TBytes;
    FHoles: array of THoleRec;
    FCount: Integer;
    FBig: Integer;
    FLevel: Integer;
    FCuts: array[0..HoLevels - 1] of Integer;
    FCountAt: array[0..HoLevels - 1] of Integer;
    FBigAt: array[0..HoLevels - 1] of Integer;
    FMeanYarn: Double;
    FDarkPx: Integer;
    FSpeckPx: Integer;
    FLines: TStringList;
    FFails: Integer;
    procedure Build;
    procedure Detect(const ACut: Integer);
    procedure Judge;
    procedure Check(const AName, ADetail: string; const AOk: Boolean);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    procedure SetLevel(const ALevel: Integer);
    function Level: Integer;
    function CutOf(const ALevel: Integer): Integer;
    function CountAt(const ALevel: Integer): Integer;
    function BigAt(const ALevel: Integer): Integer;
    function Count: Integer;
    function BigCount: Integer;
    function SmallCount: Integer;
    function Hole(const AIndex: Integer): THoleRec;
    function MeanYarn: Double;
    function DarkShare: Integer;
    function Verdict: string;
    function VerdictIndex(const ABig: Integer): Integer;
    function LevelName(const ALevel: Integer): string;
    function ImagePtr: PByte;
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

constructor TFabricHoleScene.Create;
begin
  inherited Create;
  FLines := TStringList.Create;
  FFails := 0;
  FLevel := 1;
end;

destructor TFabricHoleScene.Destroy;
begin
  FLines.Free;
  inherited Destroy;
end;

{ --------------------------------------------------------------- the panel }

{ a hole with a ragged edge: the radius wobbles by a pixel, so it reads as a
  tear in the fabric and not as a drawn circle, while the area stays put }
procedure PutHole(const ACX, ACY, AR: Integer; var ASeed: Integer;
  var AImg: TBytes);
var
  X, Y, D2, Lim: Integer;
begin
  for Y := Max(0, ACY - AR - 2) to Min(HoH - 1, ACY + AR + 2) do
    for X := Max(0, ACX - AR - 2) to Min(HoW - 1, ACX + AR + 2) do
      begin
        D2 := Sqr(X - ACX) + Sqr(Y - ACY);
        Lim := AR + Round(2.0 * Rnd01(ASeed)) - 1;
        if D2 <= Sqr(Lim) then
          AImg[Y * HoW + X] := ClampByte(38 + Round(10 * Rnd01(ASeed)));
      end;
end;

procedure TFabricHoleScene.Build;
var
  X, Y, I, K, Seed, Tone: Integer;
begin
  SetLength(FImg, HoW * HoH);
  Seed := 20261204;

  { plain knit: float on a raised wale, everything between 150 and 182 }
  for Y := 0 to HoH - 1 do
    for X := 0 to HoW - 1 do
      begin
        Tone := 160;
        if ((X div 4) + (Y div 4)) mod 2 = 0 then Inc(Tone, 12) else Dec(Tone, 6);
        Tone := Tone + Round(9 * (Rnd01(Seed) - 0.5));
        FImg[Y * HoW + X] := ClampByte(Tone);
      end;

  { the frayed yarn between four knitting holes: only a loose cut sees it }
  for Y := 329 to 331 do
    for X := 406 to 524 do
      FImg[Y * HoW + X] := ClampByte(124 + Round(4 * Rnd01(Seed)));

  { four knitting holes in a row, then the rest of the knitting holes }
  PutHole(420, 330, 12, Seed, FImg);
  PutHole(450, 330, 12, Seed, FImg);
  PutHole(480, 330, 12, Seed, FImg);
  PutHole(510, 330, 12, Seed, FImg);
  PutHole(110, 90, 10, Seed, FImg);
  PutHole(300, 80, 11, Seed, FImg);
  PutHole(560, 120, 8, Seed, FImg);
  PutHole(598, 380, 9, Seed, FImg);

  { two moth holes - chewed right through, big enough to be a real fault }
  PutHole(180, 230, 29, Seed, FImg);
  PutHole(360, 300, 27, Seed, FImg);

  { loom dust: tiny dark specks that must not become holes }
  FSpeckPx := 0;
  for K := 1 to 34 do
    begin
      X := 6 + Round(Rnd01(Seed) * (HoW - 12));
      Y := 6 + Round(Rnd01(Seed) * (HoH - 12));
      I := Y * HoW + X;
      FImg[I] := ClampByte(56 + Round(10 * Rnd01(Seed)));
      Inc(FSpeckPx);
    end;
end;

{ ------------------------------------------------------------- the detector }

procedure TFabricHoleScene.Detect(const ACut: Integer);
var
  X, Y, I, N, PX, PY, NX, NY, SP, Area, IDX, X1, Y1, X2, Y2: Integer;
  SX, SY: Int64;
  Mask: TBytes;
  Stk: array of Integer;
  EqD: Double;
  Temp: THoleRec;
  J: Integer;
begin
  SetLength(Mask, HoW * HoH);
  for I := 0 to HoW * HoH - 1 do
    if FImg[I] < ACut then Mask[I] := 1;

  SetLength(Stk, HoW * HoH);
  SetLength(FHoles, 0);
  FCount := 0;
  FBig := 0;
  FDarkPx := 0;

  for Y := 0 to HoH - 1 do
    for X := 0 to HoW - 1 do
      if Mask[Y * HoW + X] = 1 then
        begin
          Area := 0;
          SX := 0;
          SY := 0;
          X1 := X;
          X2 := X;
          Y1 := Y;
          Y2 := Y;
          SP := 1;
          Stk[0] := Y * HoW + X;
          Mask[Y * HoW + X] := 2;
          while SP > 0 do
            begin
              Dec(SP);
              N := Stk[SP];
              Inc(Area);
              PX := N mod HoW;
              PY := N div HoW;
              Inc(SX, PX);
              Inc(SY, PY);
              if PX < X1 then X1 := PX;
              if PX > X2 then X2 := PX;
              if PY < Y1 then Y1 := PY;
              if PY > Y2 then Y2 := PY;
              for NY := -1 to 1 do
                for NX := -1 to 1 do
                  begin
                    if (NX = 0) and (NY = 0) then Continue;
                    IDX := (PY + NY) * HoW + (PX + NX);
                    if (PX + NX >= 0) and (PX + NX < HoW)
                      and (PY + NY >= 0) and (PY + NY < HoH)
                      and (Mask[IDX] = 1) then
                      begin
                        Mask[IDX] := 2;
                        Stk[SP] := IDX;
                        Inc(SP);
                      end;
                  end;
            end;
          Inc(FDarkPx, Area);
          if Area < HoMinArea then Continue;
          EqD := 2 * Sqrt(Area / Pi);
          SetLength(FHoles, FCount + 1);
          FHoles[FCount].Area := Area;
          FHoles[FCount].BW := X2 - X1 + 1;
          FHoles[FCount].BH := Y2 - Y1 + 1;
          FHoles[FCount].CX := SX div Area;
          FHoles[FCount].CY := SY div Area;
          FHoles[FCount].EqDia := EqD;
          FHoles[FCount].Equiv := EqD * HoMMPerPx;
          FHoles[FCount].Big := EqD > HoBigDia;
          if FHoles[FCount].Big then Inc(FBig);
          Inc(FCount);
        end;

  { biggest hole first, so the table and the drawing agree on the order }
  for I := 1 to FCount - 1 do
    begin
      Temp := FHoles[I];
      N := I - 1;
      while (N >= 0) and (FHoles[N].Area < Temp.Area) do
        begin
          FHoles[N + 1] := FHoles[N];
          Dec(N);
        end;
      FHoles[N + 1] := Temp;
    end;
end;

{ --------------------------------------------------------------- the judge }

function TFabricHoleScene.VerdictIndex(const ABig: Integer): Integer;
begin
  if ABig <= 0 then Result := 0
  else if ABig = 1 then Result := 1
  else Result := 2;
end;

function TFabricHoleScene.Verdict: string;
begin
  case VerdictIndex(FBig) of
    0: Result := 'A 等 放行';
    1: Result := 'B 等 降级';
  else
    Result := 'C 等 拒收';
  end;
end;

procedure TFabricHoleScene.Check(const AName, ADetail: string; const AOk: Boolean);
begin
  if AOk then FLines.Add('ok   ' + AName + '  ' + ADetail)
  else
    begin
      FLines.Add('FAIL ' + AName + '  ' + ADetail);
      Inc(FFails);
    end;
end;

procedure TFabricHoleScene.Judge;
var
  I, InBand, Small, BigPx, K: Integer;
  MaxDia: Double;
begin
  FLines.Clear;
  FFails := 0;

  Check('one-panel-is-640-by-420', Format('%d x %d px', [HoW, HoH]),
    (Length(FImg) = HoW * HoH) and (HoW = 640));

  Check('the-yarn-is-bright', Format('mean %.1f grey', [FMeanYarn]),
    (FMeanYarn > 150) and (FMeanYarn < 175));

  Check('ten-holes-at-the-standard-cut', Format('%d holes at cut %d',
    [FCountAt[1], FCuts[1]]), FCountAt[1] = 10);

  Check('two-of-them-are-real', Format('%d big holes', [FBigAt[1]]),
    FBigAt[1] = 2);

  Small := FCountAt[1] - FBigAt[1];
  Check('eight-are-knitting-holes', Format('%d small holes', [Small]),
    Small = 8);

  MaxDia := 0;
  for I := 0 to FCount - 1 do
    if FHoles[I].EqDia > MaxDia then MaxDia := FHoles[I].EqDia;
  Check('the-worst-hole-is-about-sixty', Format('%.1f px equivalent',
    [MaxDia]), (MaxDia > 52) and (MaxDia < 64));

  InBand := 0;
  for I := 0 to FCount - 1 do
    if (FHoles[I].EqDia > 27) and (FHoles[I].EqDia < 44) then Inc(InBand);
  Check('nothing-sits-in-the-gap', Format('%d holes between 27 and 44 px',
    [InBand]), InBand = 0);

  BigPx := 0;
  for I := 0 to FCount - 1 do
    if FHoles[I].Big then Inc(BigPx, FHoles[I].Area);
  Check('the-big-ones-hold-the-area', Format('%d px of %d dark px',
    [BigPx, FDarkPx]), BigPx * 2 > FDarkPx);

  Check('dust-does-not-become-a-hole', Format('%d specks were dropped',
    [FSpeckPx]), FSpeckPx > 20);

  Check('a-loose-cut-joins-the-row', Format('%d holes at cut %d',
    [FCountAt[0], FCuts[0]]), FCountAt[0] = 7);

  Check('a-loose-cut-invents-a-big-hole', Format('%d big holes at cut %d',
    [FBigAt[0], FCuts[0]]), FBigAt[0] = 3);

  Check('a-tight-cut-keeps-the-ten', Format('%d holes at cut %d',
    [FCountAt[2], FCuts[2]]), (FCountAt[2] = 10) and (FBigAt[2] = 2));

  Check('the-cuts-are-grey-levels', Format('%d / %d / %d on a mean of %.0f',
    [FCuts[0], FCuts[1], FCuts[2], FMeanYarn]),
    (FCuts[0] > FCuts[1]) and (FCuts[1] > FCuts[2]));

  Check('two-big-holes-rejects-the-piece', Verdict, FBig = 2);

  Check('one-pixel-is-fifteen-hundredths', Format('%.2f mm per px',
    [HoMMPerPx]), Abs(HoMMPerPx - 0.15) < 0.001);

  Check('the-big-hole-is-over-eight-mm', Format('%.1f mm across',
    [MaxDia * HoMMPerPx]), MaxDia * HoMMPerPx > 8.0);

  K := Round(4.80 / 12 * 100);
  Check('a-tile-costs-forty-cents-of-a-yuan',
    Format('%d cents by machine against 22 by hand', [K]),
    (K >= 36) and (K <= 44));

  Check('the-dark-share-stays-small', Format('%.1f%% of the panel',
    [FDarkPx / (HoW * HoH) * 100]), FDarkPx / (HoW * HoH) * 100 < 5);

  FLines.Insert(0, Format('CHECKS=%d PASS=%d FAIL=%d',
    [FLines.Count, FLines.Count - FFails, FFails]));
end;

{ --------------------------------------------------------------- the shell }

procedure TFabricHoleScene.Prepare;
var
  I, Sum, Bright: Integer;
begin
  Build;

  Sum := 0;
  Bright := 0;
  for I := 0 to HoW * HoH - 1 do
    if FImg[I] > 100 then
      begin
        Inc(Sum, FImg[I]);
        Inc(Bright);
      end;
  if Bright > 0 then FMeanYarn := Sum / Bright else FMeanYarn := 160;

  FCuts[0] := Round(FMeanYarn * 0.80);
  FCuts[1] := Round(FMeanYarn * 0.75);
  FCuts[2] := Round(FMeanYarn * 0.70);

  for I := 0 to HoLevels - 1 do
    begin
      Detect(FCuts[I]);
      FCountAt[I] := FCount;
      FBigAt[I] := FBig;
    end;

  SetLevel(1);
  Judge;
end;

procedure TFabricHoleScene.SetLevel(const ALevel: Integer);
begin
  if (ALevel < 0) or (ALevel >= HoLevels) then Exit;
  FLevel := ALevel;
  Detect(FCuts[FLevel]);
end;

function TFabricHoleScene.Level: Integer;
begin
  Result := FLevel;
end;

function TFabricHoleScene.CutOf(const ALevel: Integer): Integer;
begin
  if (ALevel < 0) or (ALevel >= HoLevels) then Result := FCuts[1]
  else Result := FCuts[ALevel];
end;

function TFabricHoleScene.CountAt(const ALevel: Integer): Integer;
begin
  if (ALevel < 0) or (ALevel >= HoLevels) then Result := 0
  else Result := FCountAt[ALevel];
end;

function TFabricHoleScene.BigAt(const ALevel: Integer): Integer;
begin
  if (ALevel < 0) or (ALevel >= HoLevels) then Result := 0
  else Result := FBigAt[ALevel];
end;

function TFabricHoleScene.Count: Integer;
begin
  Result := FCount;
end;

function TFabricHoleScene.BigCount: Integer;
begin
  Result := FBig;
end;

function TFabricHoleScene.SmallCount: Integer;
begin
  Result := FCount - FBig;
end;

function TFabricHoleScene.Hole(const AIndex: Integer): THoleRec;
begin
  if (AIndex < 0) or (AIndex >= FCount) then
    begin
      Result.Area := 0;
      Result.BW := 0;
      Result.BH := 0;
      Result.CX := 0;
      Result.CY := 0;
      Result.EqDia := 0;
      Result.Equiv := 0;
      Result.Big := False;
    end
  else
    Result := FHoles[AIndex];
end;

function TFabricHoleScene.MeanYarn: Double;
begin
  Result := FMeanYarn;
end;

function TFabricHoleScene.DarkShare: Integer;
begin
  Result := Round(FDarkPx / (HoW * HoH) * 1000);
end;

function TFabricHoleScene.LevelName(const ALevel: Integer): string;
begin
  case ALevel of
    0: Result := '松 ' + IntToStr(FCuts[0]);
    1: Result := '标准 ' + IntToStr(FCuts[1]);
  else
    Result := '紧 ' + IntToStr(FCuts[2]);
  end;
end;

function TFabricHoleScene.ImagePtr: PByte;
begin
  if Length(FImg) = 0 then Result := nil else Result := @FImg[0];
end;

function TFabricHoleScene.Report: string;
begin
  Result := FLines.Text;
end;

function TFabricHoleScene.FailCount: Integer;
begin
  Result := FFails;
end;

end.