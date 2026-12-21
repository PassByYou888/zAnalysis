unit Z.Industry.CrackShape;

{
  Shape of a crack in a real photograph of concrete.

  A crack in a photograph is the darkest long thing in the frame: the concrete
  is lit, the crack goes down into shadow.  The photograph carries no ruler,
  so this unit measures in pixels and converts through a calibration the caller
  supplies (millimetres per pixel); everything money-related hangs off that
  one number, which is why it is an argument and not a constant.

  Measured per crack: area, principal direction, length along that direction,
  mean and maximum thickness, straightness (spread of the perpendicular offset),
  and how much of the ink sits in one connected piece.  Thickness comes from
  the distance map, doubled, because the distance at the centre of a band is
  half its width.

  English only in code and comments, as everywhere in this library.
}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Industry.Inspect;

type
  TCrackShape = record
    Width, Height: Integer;
    AreaPx: Double;
    DarkFrac: Double;
    { degrees, -90..90, against the image x axis }
    AngleDeg: Double;
    { extent along the principal direction, and the two thickness measures }
    LengthPx: Double;
    ThickMeanPx: Double;
    ThickMaxPx: Double;
    { spread of the perpendicular offset: a straight crack is near zero }
    WanderPx: Double;
    Components: Integer;
    MaxCompFrac: Double;
    MmPerPx: Double;
    LengthMm: Double;
    { worst width, corrected for the one pixel the distance map adds, and the
      average width along the crack }
    WidthMm: Double;
    MeanWidthMm: Double;
  end;

const
  { a crack is this much darker than the mean of its neighbourhood: the wall
    itself may be mid grey or bright, an absolute level would drown one or the
    other, a local drop follows the wall }
  CsDrop = 0.13;
  CsBgRadius = 20;
  { one close repairs the lit aggregate specks that break a crack }
  CsCloseSteps = 1;
  { a ten millimetre width limit is the usual repair trigger for a wall }
  CsLimitFineMm = 0.20;
  CsLimitMidMm = 0.35;

{ 1 where the pixel sits at least CsDrop below its neighbourhood }
function CsMaskOf(const Img: TInImage; const Dark: Double = CsDrop): TInImage;
{ the numbers above, measured on that mask }
function CsShapeOf(const Img: TInImage; const MmPerPx: Double;
  const Dark: Double = CsDrop): TCrackShape;
{ the verdict a site engineer writes on the sheet }
function CsVerdict(const Shape: TCrackShape): string;
{ metres of crack that must be sealed or pinned, given the verdict }
{ one crack or several: the largest piece against all the ink }
function CsContinuity(const Shape: TCrackShape): string;
function CsRepairCost(const Shape: TCrackShape; const YuanPerMetre: Double): Double;
{ the same, per running metre: a wide crack costs more material, a broken one
  costs more work because it must be chased out before it can be filled }
function CsCostPerMetre(const Shape: TCrackShape;
  const YuanPerMetre: Double): Double;

implementation

uses
  Z.Industry.RebarEnds;

function CsMaskOf(const Img: TInImage; const Dark: Double): TInImage;
var
  X, Y: Integer;
  M: TInImage;
begin
  FillChar(Result, SizeOf(Result), 0);
  if not InImageValid(Img) then
    Exit;
  M := InImageMake(Img.Width, Img.Height);
  if not InImageValid(M) then
    Exit;
  for Y := 0 to Img.Height - 1 do
    for X := 0 to Img.Width - 1 do
      if Img.Data[Y * Img.Width + X] < Dark then
        M.Data[Y * Img.Width + X] := 1.0
      else
        M.Data[Y * Img.Width + X] := 0.0;
  Result := ReClose(M, CsCloseSteps);
end;

function CsShapeOf(const Img: TInImage; const MmPerPx: Double;
  const Dark: Double): TCrackShape;
var
  Mask, Dist: TInImage;
  X, Y, K, Cols, Rows, On, N, Total: Integer;
  MX, MY, Sxx, Syy, Sxy: Double;
  Ang, Ca, Sa, PU, PV, LoU, HiU, MaxD, MinV, MaxV: Double;
  SumAbsV, SumAbsV2: Double;
  Lens: array of Integer;
  Lbl: array of Integer;
  Stack: array of Integer;
  Q, Idx, PX, PY, Dx, Dy, Best, BestIdx: Integer;
begin
  FillChar(Result, SizeOf(Result), 0);
  if not InImageValid(Img) then
    Exit;
  Result.Width := Img.Width;
  Result.Height := Img.Height;
  Result.MmPerPx := MmPerPx;
  Mask := CsMaskOf(Img, Dark);
  if not InImageValid(Mask) then
    Exit;
  Cols := Mask.Width;
  Rows := Mask.Height;

  On := 0;
  MX := 0;
  MY := 0;
  for K := 0 to Cols * Rows - 1 do
    if Mask.Data[K] > 0.5 then
      begin
        Inc(On);
        MX := MX + (K mod Cols);
        MY := MY + (K div Cols);
      end;
  if On = 0 then
    Exit;
  Result.AreaPx := On;
  Result.DarkFrac := On / (Cols * Rows);
  MX := MX / On;
  MY := MY / On;

  Sxx := 0;
  Syy := 0;
  Sxy := 0;
  for Y := 0 to Rows - 1 do
    for X := 0 to Cols - 1 do
      if Mask.Data[Y * Cols + X] > 0.5 then
        begin
          Sxx := Sxx + Sqr(X - MX);
          Syy := Syy + Sqr(Y - MY);
          Sxy := Sxy + (X - MX) * (Y - MY);
        end;
  Sxx := Sxx / On;
  Syy := Syy / On;
  Sxy := Sxy / On;

  { principal direction of the ink: 2*atan2(2Sxy, Sxx-Syy) / 2 }
  Ang := 0.5 * ArcTan2(2 * Sxy, Sxx - Syy);
  Result.AngleDeg := Ang * 180 / Pi;
  Ca := Cos(Ang);
  Sa := Sin(Ang);

  LoU := 1e9;
  HiU := -1e9;
  MinV := 1e9;
  MaxV := -1e9;
  SumAbsV := 0;
  SumAbsV2 := 0;
  for Y := 0 to Rows - 1 do
    for X := 0 to Cols - 1 do
      if Mask.Data[Y * Cols + X] > 0.5 then
        begin
          PU := (X - MX) * Ca + (Y - MY) * Sa;
          PV := -(X - MX) * Sa + (Y - MY) * Ca;
          if PU < LoU then
            LoU := PU;
          if PU > HiU then
            HiU := PU;
          if PV < MinV then
            MinV := PV;
          if PV > MaxV then
            MaxV := PV;
          SumAbsV := SumAbsV + Abs(PV);
          SumAbsV2 := SumAbsV2 + Sqr(PV);
        end;

  Result.LengthPx := HiU - LoU;
  if Result.LengthPx > 0 then
    Result.ThickMeanPx := Result.AreaPx / Result.LengthPx;
  Result.WanderPx := Sqrt(Max(0, SumAbsV2 / On - Sqr(SumAbsV / On)));

  { thickness at the worst place: twice the largest distance to a background
    pixel, which is the radius of the inscribed disc }
  Dist := ReDistance(Mask);
  MaxD := 0;
  for K := 0 to Cols * Rows - 1 do
    if Dist.Data[K] > MaxD then
      MaxD := Dist.Data[K];
  Result.ThickMaxPx := 2 * MaxD;

  { how fragmented the ink is: one crack should be one piece }
  SetLength(Lbl, Cols * Rows);
  for K := 0 to Cols * Rows - 1 do
    Lbl[K] := 0;
  SetLength(Lens, 0);
  SetLength(Stack, Cols * Rows);
  N := 0;
  for Y := 0 to Rows - 1 do
    for X := 0 to Cols - 1 do
      begin
        K := Y * Cols + X;
        if (Mask.Data[K] <= 0.5) or (Lbl[K] <> 0) then
          Continue;
        Inc(N);
        SetLength(Lens, N);
        Lens[N - 1] := 0;
        Lbl[K] := N;
        Stack[0] := K;
        Q := 1;
        while Q > 0 do
          begin
            Dec(Q);
            Idx := Stack[Q];
            Inc(Lens[N - 1]);
            PX := Idx mod Cols;
            PY := Idx div Cols;
            for Dy := -1 to 1 do
              for Dx := -1 to 1 do
                if (Dx <> 0) or (Dy <> 0) then
                  if (PX + Dx >= 0) and (PX + Dx < Cols) and (PY + Dy >= 0)
                    and (PY + Dy < Rows) then
                    if (Mask.Data[(PY + Dy) * Cols + PX + Dx] > 0.5)
                      and (Lbl[(PY + Dy) * Cols + PX + Dx] = 0) then
                      begin
                        Lbl[(PY + Dy) * Cols + PX + Dx] := N;
                        Stack[Q] := (PY + Dy) * Cols + PX + Dx;
                        Inc(Q);
                      end;
          end;
      end;

  Result.Components := N;
  Best := 0;
  BestIdx := -1;
  Total := 0;
  for K := 0 to N - 1 do
    begin
      Total := Total + Lens[K];
      if Lens[K] > Best then
        begin
          Best := Lens[K];
          BestIdx := K;
        end;
    end;
  if (BestIdx >= 0) and (Total > 0) then
    Result.MaxCompFrac := Best / Total;

  Result.LengthMm := Result.LengthPx * MmPerPx;
  { 2*d overstates a band of w pixels by one pixel, so subtract it }
  Result.WidthMm := Max(0, Result.ThickMaxPx - 1.0) * MmPerPx;
  Result.MeanWidthMm := Result.ThickMeanPx * MmPerPx;
end;

function CsVerdict(const Shape: TCrackShape): string;
begin
  if Shape.AreaPx <= 0 then
    Exit('无裂缝');
  if Shape.WidthMm <= CsLimitFineMm then
    Result := '细缝·可封缝'
  else if Shape.WidthMm <= CsLimitMidMm then
    Result := '中缝·封缝处理'
  else
    Result := '宽缝·需加固';
end;

function CsContinuity(const Shape: TCrackShape): string;
begin
  if Shape.MaxCompFrac >= 0.85 then
    Result := '连续缝'
  else
    Result := '断续缝（骨料截断）';
end;

function CsCostPerMetre(const Shape: TCrackShape;
  const YuanPerMetre: Double): Double;
begin
  Result := YuanPerMetre;
  if Shape.WidthMm > CsLimitMidMm then
    Result := Result * 3
  else if Shape.WidthMm > CsLimitFineMm then
    Result := Result * 2;
  if Shape.MaxCompFrac < 0.85 then
    Result := Result * 1.5;
end;

function CsRepairCost(const Shape: TCrackShape;
  const YuanPerMetre: Double): Double;
begin
  { sealing costs per running metre, and a wide crack costs three times }
  if Shape.WidthMm <= CsLimitFineMm then
    Result := Shape.LengthMm / 1000 * YuanPerMetre
  else if Shape.WidthMm <= CsLimitMidMm then
    Result := Shape.LengthMm / 1000 * YuanPerMetre * 2
  else
    Result := Shape.LengthMm / 1000 * YuanPerMetre * 3;
end;

end.
