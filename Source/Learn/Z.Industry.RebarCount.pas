unit Z.Industry.RebarCount;

{
  Industry value 320 - counting steel bars on a delivery tray.

  The pain: a bundle of rebar arrives at a site gate.  Somebody counts it by
  eye, writes the number on the ticket, and the ticket is what gets paid.  A
  bundle of one hundred bars short by five is two hundred yuan lost, and a
  mixed bundle (16 mm bars hidden inside a 20 mm bundle) is a structural
  problem nobody notices until the pour.

  What a photograph can do, and what this unit computes:
    1. bright bar ends on a dark tray, so one threshold isolates them;
    2. bars touch - they are stacked, not laid out - so the mask is eroded
       until the tangent necks break, then labelled;
    3. area gives an equivalent diameter, the boundary gives circularity, and
       circularity is what separates a bar end from a rust patch or a shadow;
    4. diameter bins name the spec of every single bar, so a mixed bundle is
       not a number but a list;
    5. the bundle diameter is the furthest bar from the centroid;
    6. the theoretical weight follows from diameter and length, so the
       ticket can be checked against the photograph instead of against a
       clipboard.

  Units: 0.5 mm per pixel, so an 800x500 tray is 400x250 mm of real steel.
  All comments in English; the demo speaks Chinese.
}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Industry.Inspect;

type
  TRbKind = (rbSingle12, rbSingle20, rbMixed);
  TRbSpec = (rs12, rs16, rs20, rs25, rsOdd);

  TRbBar = record
    CX, CY: Double;
    AreaPx: Double;
    DiameterMm: Double;
    Circularity: Double;
    Spec: TRbSpec;
  end;

  TRbBars = array of TRbBar;

  TRbResult = record
    Bars: TRbBars;
    Count: Integer;
    Count12, Count16, Count20: Integer;
    Odd: Integer;
    { bundle diameter: twice the furthest bar centre from the bar centroid }
    BundleMm: Double;
    MeanMm: Double;
    MeanCirc: Double;
    Mixed: Boolean;
  end;

  TRbAccount = record
    Bars: Integer;
    ManualCost: Double;
    VisionCost: Double;
    ShortCost: Double;
    TotalManual: Double;
    TotalVision: Double;
  end;

const
  RbW = 800;
  RbH = 500;
  { millimetres per pixel: 800 px is 400 mm of tray }
  RbMmPerPx = 0.5;
  { bar ends are bright, the tray is dark }
  RbThreshold = 0.40;
  { tangent bars share a one or two pixel neck; three steps cut it }
  RbErodeSteps = 3;
  { a bar end reads about 0.62 on the shape factor; a patch reads far less }
  RbMinCirc = 0.52;
  { a bar end smaller than this is noise }
  RbMinArea = 40;
  { the bar length on the ticket, metres }
  RbLengthM = 6.0;
  { steel density, kg per cubic metre }
  RbDensity = 7850.0;

  { money }
  RbManualPerBar = 0.60;
  RbVisionPerBar = 0.02;
  RbShortPerBar = 62.0;

const
  { diameter names, millimetres }
  RbSpecMm: array[TRbSpec] of Double = (12, 16, 20, 25, 0);

var
  RbSpecLower, RbSpecUpper: array[TRbSpec] of Double;

function RbKindName(const Kind: TRbKind): string;
function RbSpecName(const Spec: TRbSpec): string;

{ --- tray synthesis ------------------------------------------------------ }
function RbMakeTray(const Kind: TRbKind; const Seed: Cardinal;
  out Placed: Integer): TInImage;

{ --- the vision chain ---------------------------------------------------- }
function RbMaskOf(const Img: TInImage; const Threshold: Double): TInImage;
function RbErode(const Mask: TInImage; const Steps: Integer): TInImage;
function RbDetect(const Img: TInImage; const Threshold: Double;
  const Steps: Integer): TRbBars;
function RbSpecOf(const DiameterMm: Double): TRbSpec;

function RbResultOf(const Img: TInImage): TRbResult;

{ --- the money ----------------------------------------------------------- }
function RbAccount(const Bars, Short: Integer): TRbAccount;

{ theoretical weight of one bar, kilograms }
function RbBarWeight(const DiameterMm, LengthM: Double): Double;

implementation

function RndNext(var S: Cardinal): Double;
begin
  S := S * 1103515245 + 12345;
  Result := ((S shr 8) and $FFFFFF) / 16777216.0;
end;

function RbKindName(const Kind: TRbKind): string;
begin
  case Kind of
    rbSingle12: Result := 'single 12';
    rbSingle20: Result := 'single 20';
    rbMixed: Result := 'mixed';
  else
    Result := '?';
  end;
end;

function RbSpecName(const Spec: TRbSpec): string;
begin
  case Spec of
    rs12: Result := '12';
    rs16: Result := '16';
    rs20: Result := '20';
    rs25: Result := '25';
  else
    Result := 'odd';
  end;
end;

function RbBarWeight(const DiameterMm, LengthM: Double): Double;
var
  AreaM2: Double;
begin
  AreaM2 := Pi * Sqr(DiameterMm / 2 / 1000);
  Result := AreaM2 * LengthM * RbDensity;
end;

function RbCountAt(const Kind: TRbKind): Integer;
begin
  case Kind of
    rbSingle12: Result := 96;
    rbSingle20: Result := 58;
  else
    Result := 66;
  end;
end;

{ the diameter of the i-th bar of this kind, before the jitter }
function RbDiamAt(const Kind: TRbKind; const Index: Integer): Double;
begin
  case Kind of
    rbSingle12: Result := 12.0;
    rbSingle20: Result := 20.0;
  else
    { one bar in four is a 16 hidden in a 20 bundle }
    if Index mod 4 = 0 then
      Result := 16.0
    else
      Result := 20.0;
  end;
end;

function RbMakeTray(const Kind: TRbKind; const Seed: Cardinal;
  out Placed: Integer): TInImage;
var
  Grid: array of Double;
  S: Cardinal;
  N, K, I, Tries, X, Y, Count: Integer;
  R, Rad, XL, YL, D, V: Double;
  OK: Boolean;
  Radii, PX, PY: array of Double;
begin
  SetLength(Grid, RbW * RbH);
  S := Seed;
  for Y := 0 to RbH - 1 do
    for X := 0 to RbW - 1 do
      Grid[Y * RbW + X] := 0.16 + 0.02 * (RndNext(S) - 0.5);

  N := RbCountAt(Kind);
  SetLength(Radii, 0);
  for K := 0 to N - 1 do
    begin
      { the end cut is never a perfect circle }
      Rad := RbDiamAt(Kind, K) / 2 / RbMmPerPx * (0.96 + 0.08 * RndNext(S));
      SetLength(Radii, Length(Radii) + 1);
      Radii[High(Radii)] := Rad;
    end;

  { larger ends first, so the small ones fill the gaps }
  for I := 0 to High(Radii) - 1 do
    for K := I + 1 to High(Radii) do
      if Radii[K] > Radii[I] then
        begin
          Rad := Radii[I];
          Radii[I] := Radii[K];
          Radii[K] := Rad;
        end;

  SetLength(PX, 0);
  SetLength(PY, 0);
  Count := 0;
  for K := 0 to High(Radii) do
    begin
      R := Radii[K];
      Tries := 0;
      while Tries < 32 do
        begin
          Inc(Tries);
          XL := R + 2 + RndNext(S) * (RbW - 2 * R - 4);
          YL := R + 2 + RndNext(S) * (RbH - 2 * R - 4);
          OK := (XL >= R) and (XL <= RbW - R) and (YL >= R)
            and (YL <= RbH - R);
          if OK then
            for I := 0 to High(PX) do
              { bars are stacked, so they touch: allow the surfaces to meet }
              if Sqrt(Sqr(PX[I] - XL) + Sqr(PY[I] - YL)) <
                (Radii[I] + R) - 0.8 then
                begin
                  OK := False;
                  Break;
                end;
          if not OK then
            Continue;
          SetLength(PX, Length(PX) + 1);
          SetLength(PY, Length(PY) + 1);
          PX[High(PX)] := XL;
          PY[High(PY)] := YL;
          Inc(Count);
          Break;
        end;
    end;

  for K := 0 to High(PX) do
    begin
      R := Radii[K];
      D := 0.60 + 0.10 * RndNext(S);
      for Y := Max(0, Floor(PY[K] - R)) to Min(RbH - 1, Ceil(PY[K] + R)) do
        for X := Max(0, Floor(PX[K] - R)) to Min(RbW - 1, Ceil(PX[K] + R)) do
          begin
            V := Sqrt(Sqr(X - PX[K]) + Sqr(Y - PY[K]));
            if V <= R then
              Grid[Y * RbW + X] := D + 0.04 * (RndNext(S) - 0.5);
          end;
    end;

  Result := InImageMake(RbW, RbH);
  if InImageValid(Result) then
    for X := 0 to RbW * RbH - 1 do
      Result.Data[X] := Grid[X];

  Placed := Count;
end;

function RbMaskOf(const Img: TInImage; const Threshold: Double): TInImage;
var
  X, Y: Integer;
begin
  Result := InImageMake(Img.Width, Img.Height);
  if not (InImageValid(Img) and InImageValid(Result)) then
    Exit;
  for Y := 0 to Img.Height - 1 do
    for X := 0 to Img.Width - 1 do
      if Img.Data[Y * Img.Width + X] > Threshold then
        Result.Data[Y * Img.Width + X] := 1.0
      else
        Result.Data[Y * Img.Width + X] := 0.0;
end;

function RbErode(const Mask: TInImage; const Steps: Integer): TInImage;
var
  A, B: array of Double;
  W, H, X, Y, S: Integer;
begin
  W := Mask.Width;
  H := Mask.Height;
  SetLength(A, W * H);
  SetLength(B, W * H);
  for X := 0 to W * H - 1 do
    A[X] := Mask.Data[X];

  for S := 1 to Steps do
    begin
      for Y := 0 to H - 1 do
        for X := 0 to W - 1 do
          if (A[Y * W + X] > 0.5) and (X > 0) and (Y > 0) and (X < W - 1)
            and (Y < H - 1) and (A[(Y - 1) * W + X] > 0.5)
            and (A[(Y + 1) * W + X] > 0.5) and (A[Y * W + X - 1] > 0.5)
            and (A[Y * W + X + 1] > 0.5) then
            B[Y * W + X] := 1.0
          else
            B[Y * W + X] := 0.0;
      for X := 0 to W * H - 1 do
        A[X] := B[X];
    end;

  Result := InImageMake(W, H);
  if InImageValid(Result) then
    for X := 0 to W * H - 1 do
      Result.Data[X] := A[X];
end;

function RbSpecOf(const DiameterMm: Double): TRbSpec;
begin
  if DiameterMm < RbSpecLower[rs16] then
    Result := rs12
  else if DiameterMm < RbSpecLower[rs20] then
    Result := rs16
  else if DiameterMm < RbSpecLower[rs25] then
    Result := rs20
  else if DiameterMm <= RbSpecUpper[rs25] then
    Result := rs25
  else
    Result := rsOdd;
end;

function RbDetect(const Img: TInImage; const Threshold: Double;
  const Steps: Integer): TRbBars;
var
  Mask, Ero: TInImage;
  Labels: array of Integer;
  Stack: array of Integer;
  W, H, X, Y, Id, Top, Cur, Area, Peri, L, Cx, Cy, N4: Integer;
  SX, SY, R, Circ: Double;
begin
  Result := nil;
  Mask := RbMaskOf(Img, Threshold);
  if not InImageValid(Mask) then
    Exit;
  Ero := RbErode(Mask, Steps);
  if not InImageValid(Ero) then
    Exit;

  W := Ero.Width;
  H := Ero.Height;
  SetLength(Labels, W * H);
  SetLength(Stack, W * H);
  for X := 0 to W * H - 1 do
    Labels[X] := 0;
  Id := 0;
  SetLength(Result, 0);

  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        if (Ero.Data[Y * W + X] <= 0.5) or (Labels[Y * W + X] <> 0) then
          Continue;
        Inc(Id);
        Top := 0;
        Stack[0] := Y * W + X;
        Labels[Y * W + X] := Id;
        Area := 0;
        Peri := 0;
        SX := 0;
        SY := 0;
        while Top >= 0 do
          begin
            Cur := Stack[Top];
            Dec(Top);
            Inc(Area);
            Cx := Cur mod W;
            Cy := Cur div W;
            SX := SX + Cx;
            SY := SY + Cy;

            { perimeter as length of the pixel staircase: every side of every
              region pixel that faces outside counts one.  A digitised circle
              measures 8r instead of 2*pi*r, so the shape factor 4*pi*A/P^2 reads
              pi/4 (0.617) for a perfect disc, not 1.0 - the constant is a
              property of the grid, not a bug }
            if (Cx = 0) or (Ero.Data[Cur - 1] <= 0.5) then
              Inc(Peri);
            if (Cx = W - 1) or (Ero.Data[Cur + 1] <= 0.5) then
              Inc(Peri);
            if (Cy = 0) or (Ero.Data[Cur - W] <= 0.5) then
              Inc(Peri);
            if (Cy = H - 1) or (Ero.Data[Cur + W] <= 0.5) then
              Inc(Peri);

            if (Cx > 0) and (Ero.Data[Cur - 1] > 0.5) and (Labels[Cur - 1] = 0)
              then
              begin
                Labels[Cur - 1] := Id;
                Inc(Top);
                Stack[Top] := Cur - 1;
              end;
            if (Cx < W - 1) and (Ero.Data[Cur + 1] > 0.5)
              and (Labels[Cur + 1] = 0) then
              begin
                Labels[Cur + 1] := Id;
                Inc(Top);
                Stack[Top] := Cur + 1;
              end;
            if (Cy > 0) and (Ero.Data[Cur - W] > 0.5) and (Labels[Cur - W] = 0)
              then
              begin
                Labels[Cur - W] := Id;
                Inc(Top);
                Stack[Top] := Cur - W;
              end;
            if (Cy < H - 1) and (Ero.Data[Cur + W] > 0.5)
              and (Labels[Cur + W] = 0) then
              begin
                Labels[Cur + W] := Id;
                Inc(Top);
                Stack[Top] := Cur + W;
              end;
          end;

        if (Area < RbMinArea) or (Peri < 8) then
          Continue;

        R := Sqrt(Area / Pi) + Steps;
        Circ := 4 * Pi * Area / Sqr(Peri);
        L := Length(Result);
        SetLength(Result, L + 1);
        Result[L].CX := SX / Area;
        Result[L].CY := SY / Area;
        Result[L].AreaPx := Area;
        Result[L].DiameterMm := 2 * R * RbMmPerPx;
        Result[L].Circularity := Circ;
        Result[L].Spec := RbSpecOf(Result[L].DiameterMm);
      end;
end;

function RbResultOf(const Img: TInImage): TRbResult;
var
  I, Odd, RoughCirc: Integer;
  MX, MY, D, Far, SumMm, SumCirc: Double;
begin
  Result := Default(TRbResult);
  Result.Bars := RbDetect(Img, RbThreshold, RbErodeSteps);
  Result.Count := Length(Result.Bars);

  MX := 0;
  MY := 0;
  for I := 0 to Result.Count - 1 do
    begin
      MX := MX + Result.Bars[I].CX;
      MY := MY + Result.Bars[I].CY;
    end;
  if Result.Count > 0 then
    begin
      MX := MX / Result.Count;
      MY := MY / Result.Count;
    end;

  Far := 0;
  SumMm := 0;
  SumCirc := 0;
  Odd := 0;
  RoughCirc := 0;
  for I := 0 to Result.Count - 1 do
    begin
      D := Sqrt(Sqr(Result.Bars[I].CX - MX) + Sqr(Result.Bars[I].CY - MY));
      if D > Far then
        Far := D;
      SumMm := SumMm + Result.Bars[I].DiameterMm;
      SumCirc := SumCirc + Result.Bars[I].Circularity;
      if Result.Bars[I].Circularity < RbMinCirc then
        Inc(RoughCirc);
      case Result.Bars[I].Spec of
        rs12: Inc(Result.Count12);
        rs16: Inc(Result.Count16);
        rs20: Inc(Result.Count20);
      else
        Inc(Odd);
      end;
    end;

  Result.Odd := Odd + RoughCirc;
  if Result.Count > 0 then
    begin
      Result.MeanMm := SumMm / Result.Count;
      Result.MeanCirc := SumCirc / Result.Count;
      { bundle diameter, in millimetres of real steel }
      Result.BundleMm := (Far + Result.MeanMm / 2 / RbMmPerPx) * 2 * RbMmPerPx;
    end;
  Result.Mixed := Result.Count16 > 0;
end;

function RbAccount(const Bars, Short: Integer): TRbAccount;
begin
  Result := Default(TRbAccount);
  Result.Bars := Bars;
  Result.ManualCost := Bars * RbManualPerBar;
  Result.VisionCost := Bars * RbVisionPerBar;
  Result.ShortCost := Short * RbShortPerBar;
  Result.TotalManual := Result.ManualCost + Result.ShortCost;
  Result.TotalVision := Result.VisionCost;
end;

initialization
  RbSpecLower[rs12] := 10.0;
  RbSpecLower[rs16] := 14.0;
  RbSpecLower[rs20] := 18.0;
  RbSpecLower[rs25] := 22.5;
  RbSpecUpper[rs12] := 14.0;
  RbSpecUpper[rs16] := 18.0;
  RbSpecUpper[rs20] := 22.5;
  RbSpecUpper[rs25] := 27.5;
  RbSpecUpper[rsOdd] := 99.0;
  RbSpecLower[rsOdd] := 27.5;

end.
