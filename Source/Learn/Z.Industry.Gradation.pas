unit Z.Industry.Gradation;

{
  Aggregate gradation by camera - particle segmentation, counting, size
  distribution, and the sieve curve a spec actually judges.

  The pain this answers: gradation is measured by drying a sample, running a
  sieve stack and weighing every pan.  That is two hours per truck, so plants
  screen five trucks in a hundred and hope.  A tray photographed flat gives the
  same curve in two seconds - if the picture can be segmented into particles.

  What the unit does, in the order the demo draws it:

    1. a tray image: stones of a known gradation on a lit plate;
    2. a threshold mask (stone is darker than the plate);
    3. a binary erosion, because stones touch: two stones sharing a neck count
       as one big stone, and one big stone is a wrong curve;
    4. connected components on the eroded mask, then the radius is recovered -
       an eroded disc loses one pixel from its rim per step, so the true radius
       is r_eroded + steps, not r_eroded;
    5. mass per size bin (area stands in for mass: same rock, same thickness);
    6. pass percent at the six sieves, compared against the spec envelope, and
       the verdict: in spec, too coarse, or too fine.

  The limit is stated, not hidden: stones smaller than the erosion floor
  disappear, so the finest sieve is the one to distrust.

  All comments in English; the demo speaks Chinese.
}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Industry.Inspect;

type
  TGrKind = (grFine, grGood, grCoarse);
  TGrVerdict = (gvPass, gvCoarse, gvFine);

  TGrParticle = record
    CX, CY: Double;
    Radius: Double;
    AreaPx: Double;
    DiameterMm: Double;
  end;

  TGrParticles = array of TGrParticle;

const
  GrW = 800;
  GrH = 500;
  { millimetres per pixel: an 800x500 tray holds up to ~26 mm aggregate }
  GrMmPerPx = 0.20;
  { stone is darker than the plate }
  GrThreshold = 0.50;
  PlaBase = 0.72;
  StoneBase = 0.28;
  { stones touch; erode this many pixels before counting }
  GrErodeSteps = 2;
  { six sieves of a 5-25 mm graded aggregate }
  GrSieveCount = 6;
  GrBinCount = 7;

var
  GrSieve: array[0..5] of Double;
  GrLower: array[0..5] of Double;
  GrUpper: array[0..5] of Double;

const
  { money, per truck of 32 t }
  GrScreeningCost = 240.0;
  GrVisionCost = 6.0;
  GrSpotShare = 0.05;
  GrBadShare = 0.12;
  GrDowngradeLoss = 800.0;
  GrEscapeLoss = 1500.0;

type
  TGrResult = record
    Particles: TGrParticles;
    Count: Integer;
    { mass share per size bin, percent, sums to 100 }
    MassPct: array[0..GrBinCount - 1] of Double;
    { pass percent at each sieve }
    PassPct: array[0..GrSieveCount - 1] of Double;
    Verdict: TGrVerdict;
    Violations: Integer;
  end;

  TGrAccount = record
    Trucks: Integer;
    Screened: Integer;
    Caught: Integer;
    Escaped: Integer;
    Cost: Double;
    DowngradeCost: Double;
    EscapeCost: Double;
    Total: Double;
  end;

function GrKindName(const Kind: TGrKind): string;
function GrVerdictName(const Verdict: TGrVerdict): string;
function GrBinName(const Bin: Integer): string;
function GrSieveLabel(const Index: Integer): string;

{ --- tray synthesis ------------------------------------------------------ }

function GrMakeTray(const Kind: TGrKind; const Seed: Cardinal;
  out Stones: Integer): TInImage;

{ --- the vision chain ---------------------------------------------------- }

function GrMaskOf(const Img: TInImage; const Threshold: Double): TInImage;
function GrErode(const Mask: TInImage; const Steps: Integer): TInImage;
function GrDetect(const Img: TInImage; const Threshold: Double;
  const Steps: Integer): TGrParticles;

function GrResultOf(const Img: TInImage): TGrResult;
function GrPassAt(const Parts: TGrParticles; const SieveMm: Double): Double;
function GrBinPct(const Parts: TGrParticles; const Bin: Integer): Double;

{ --- the account --------------------------------------------------------- }

{ Full = camera on every truck; otherwise the five-in-a-hundred sieve screen }
function GrAccount(const Trucks: Integer; const Full: Boolean): TGrAccount;

implementation

function RndNext(var S: Cardinal): Double;
begin
  S := S * 1103515245 + 12345;
  Result := ((S shr 8) and $FFFFFF) / 16777216.0;
end;

function KindBands(const Kind: TGrKind; const Band: Integer): Double;
const
  { mass share per size bin, percent: <2.36, 2.36-4.75, 4.75-9.5, 9.5-16,
    16-19, 19-26.5, >26.5 }
  SHARE: array[TGrKind, 0..6] of Double = (
    (26, 36, 16, 14, 8, 0, 0),      { fine: too much under 4.75 }
    (6, 13, 35, 30, 13, 3, 0),      { good: inside the envelope }
    (1, 5, 20, 30, 18, 16, 0));     { coarse: too much over 9.5 }
begin
  Result := SHARE[Kind, Band];
end;

function GrKindName(const Kind: TGrKind): string;
begin
  case Kind of
    grFine: Result := 'fine';
    grGood: Result := 'good';
    grCoarse: Result := 'coarse';
  else
    Result := '?';
  end;
end;

function GrVerdictName(const Verdict: TGrVerdict): string;
begin
  case Verdict of
    gvPass: Result := 'in spec';
    gvCoarse: Result := 'too coarse';
    gvFine: Result := 'too fine';
  else
    Result := '?';
  end;
end;

function GrBinName(const Bin: Integer): string;
begin
  case Bin of
    0: Result := '<2.36';
    1: Result := '2.36-4.75';
    2: Result := '4.75-9.5';
    3: Result := '9.5-16';
    4: Result := '16-19';
    5: Result := '19-26.5';
    6: Result := '>26.5';
  else
    Result := '?';
  end;
end;

function GrSieveLabel(const Index: Integer): string;
begin
  if (Index >= 0) and (Index < GrSieveCount) then
    Result := FormatFloat('0.##', GrSieve[Index])
  else
    Result := '?';
end;

function GrMakeTray(const Kind: TGrKind; const Seed: Cardinal;
  out Stones: Integer): TInImage;
const
  { representative diameter of each band, millimetres }
  BAND_MM: array[0..6] of Double = (1.8, 3.5, 7.0, 12.5, 17.5, 22.5, 30.0);
  Fill = 0.35;
var
  Grid: array of Double;
  S: Cardinal;
  Band, K, N, Tries, I, X, Y, Count: Integer;
  R, XL, YL, D, V, Share, TotalArea, Area: Double;
  OK: Boolean;
  Radii, PX, PY, RArr: array of Double;
begin
  SetLength(Grid, GrW * GrH);

  S := Seed;
  for Y := 0 to GrH - 1 do
    for X := 0 to GrW - 1 do
      Grid[Y * GrW + X] := PlaBase + 0.02 * (RndNext(S) - 0.5);

  { how many stones of each band: mass share divided by the area of a
    representative stone, scaled so the stones cover most of the tray }
  TotalArea := GrW * GrH * Fill;
  SetLength(Radii, 0);
  for Band := 0 to 6 do
    begin
      Share := KindBands(Kind, Band);
      if Share <= 0 then
        Continue;
      R := BAND_MM[Band] / 2 / GrMmPerPx;
      Area := Pi * R * R;
      N := Round(TotalArea * (Share / 100) / Area);
      if N < 1 then
        N := 1;
      for K := 1 to N do
        begin
          SetLength(Radii, Length(Radii) + 1);
          { a little spread, so nothing is a perfect disc }
          Radii[High(Radii)] := R * (0.9 + 0.2 * RndNext(S));
        end;
    end;

  { seat the stones: big ones first, so the small ones fill the gaps }
  for I := 0 to High(Radii) - 1 do
    for K := I + 1 to High(Radii) do
      if Radii[K] > Radii[I] then
        begin
          R := Radii[I];
          Radii[I] := Radii[K];
          Radii[K] := R;
        end;

  SetLength(PX, 0);
  SetLength(PY, 0);
  SetLength(RArr, 0);
  Count := 0;

  for K := 0 to High(Radii) do
    begin
      R := Radii[K];
      { stones are poured, not laid out: a stone may land on its neighbour, so
        a small overlap is allowed.  That overlap is precisely what makes the
        erosion step necessary - without it two grains share one label and one
        oversized diameter }
      Tries := 0;
      while Tries < 28 do
        begin
          Inc(Tries);
          XL := R + 1 + RndNext(S) * (GrW - 2 * R - 2);
          YL := R + 1 + RndNext(S) * (GrH - 2 * R - 2);
          OK := (XL >= R) and (XL <= GrW - R) and (YL >= R)
            and (YL <= GrH - R);
          if OK then
            for N := 0 to High(PX) do
              if Sqrt(Sqr(PX[N] - XL) + Sqr(PY[N] - YL)) <
                (RArr[N] + R) - 0.6 then
                begin
                  OK := False;
                  Break;
                end;
          if not OK then
            Continue;
          SetLength(PX, Length(PX) + 1);
          SetLength(PY, Length(PY) + 1);
          SetLength(RArr, Length(RArr) + 1);
          PX[High(PX)] := XL;
          PY[High(PY)] := YL;
          RArr[High(RArr)] := R;
          Inc(Count);
          Break;
        end;
    end;

  for K := 0 to High(PX) do
    begin
      R := RArr[K];
      D := StoneBase + 0.05 * RndNext(S);
      for Y := Max(0, Floor(PY[K] - R)) to Min(GrH - 1, Ceil(PY[K] + R)) do
        for X := Max(0, Floor(PX[K] - R)) to Min(GrW - 1, Ceil(PX[K] + R)) do
          begin
            V := Sqrt(Sqr(X - PX[K]) + Sqr(Y - PY[K]));
            if V <= R then
              Grid[Y * GrW + X] := D + 0.03 * (RndNext(S) - 0.5);
          end;
    end;

  Result := InImageMake(GrW, GrH);
  if InImageValid(Result) then
    for Y := 0 to GrH - 1 do
      for X := 0 to GrW - 1 do
        Result.Data[Y * GrW + X] := Grid[Y * GrW + X];

  Stones := Count;
end;

function GrMaskOf(const Img: TInImage; const Threshold: Double): TInImage;
var
  X, Y: Integer;
begin
  Result := InImageMake(Img.Width, Img.Height);
  if not (InImageValid(Img) and InImageValid(Result)) then
    Exit;
  for Y := 0 to Img.Height - 1 do
    for X := 0 to Img.Width - 1 do
      if Img.Data[Y * Img.Width + X] < Threshold then
        Result.Data[Y * Img.Width + X] := 1.0
      else
        Result.Data[Y * Img.Width + X] := 0.0;
end;

function GrErode(const Mask: TInImage; const Steps: Integer): TInImage;
var
  A, B: array of Double;
  W, H, X, Y, S: Integer;
begin
  W := Mask.Width;
  H := Mask.Height;
  SetLength(A, W * H);
  SetLength(B, W * H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      A[Y * W + X] := Mask.Data[Y * W + X];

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

function GrDetect(const Img: TInImage; const Threshold: Double;
  const Steps: Integer): TGrParticles;
var
  Mask, Ero: TInImage;
  Labels: array of Integer;
  Stack: array of Integer;
  W, H, X, Y, Id, Top, Cur, Area, L, Cx, Cy: Integer;
  R, SX, SY: Double;
begin
  Result := nil;
  Mask := GrMaskOf(Img, Threshold);
  if not InImageValid(Mask) then
    Exit;
  Ero := GrErode(Mask, Steps);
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
        SX := 0;
        SY := 0;
        while Top >= 0 do
          begin
            Cur := Stack[Top];
            Dec(Top);
            Inc(Area);
            SX := SX + (Cur mod W);
            SY := SY + (Cur div W);
            Cx := Cur mod W;
            Cy := Cur div W;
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
        { a disc eroded by `Steps` loses that much radius: put it back }
        R := Sqrt(Area / Pi) + Steps;
        if Area < 3 then
          Continue;
        L := Length(Result);
        SetLength(Result, L + 1);
        Result[L].AreaPx := Area;
        Result[L].Radius := R;
        Result[L].CX := SX / Area;
        Result[L].CY := SY / Area;
        Result[L].DiameterMm := 2 * R * GrMmPerPx;
      end;
end;

function GrPassAt(const Parts: TGrParticles; const SieveMm: Double): Double;
var
  I: Integer;
  Total, Under: Double;
begin
  Total := 0;
  Under := 0;
  for I := 0 to High(Parts) do
    begin
      Total := Total + Parts[I].AreaPx;
      if Parts[I].DiameterMm < SieveMm then
        Under := Under + Parts[I].AreaPx;
    end;
  if Total <= 0 then
    Exit(0);
  Result := Under / Total * 100;
end;

function GrBinPct(const Parts: TGrParticles; const Bin: Integer): Double;
var
  I: Integer;
  Lo, Hi, Total: Double;
begin
  Result := 0;
  Total := 0;
  for I := 0 to High(Parts) do
    Total := Total + Parts[I].AreaPx;
  if Total <= 0 then
    Exit;
  case Bin of
    0: begin Lo := 0; Hi := GrSieve[0]; end;
    1: begin Lo := GrSieve[0]; Hi := GrSieve[1]; end;
    2: begin Lo := GrSieve[1]; Hi := GrSieve[2]; end;
    3: begin Lo := GrSieve[2]; Hi := GrSieve[3]; end;
    4: begin Lo := GrSieve[3]; Hi := GrSieve[4]; end;
    5: begin Lo := GrSieve[4]; Hi := GrSieve[5]; end;
  else
    begin Lo := GrSieve[5]; Hi := 1E9; end;
  end;
  for I := 0 to High(Parts) do
    if (Parts[I].DiameterMm >= Lo) and (Parts[I].DiameterMm < Hi) then
      Result := Result + Parts[I].AreaPx / Total * 100;
end;

function GrResultOf(const Img: TInImage): TGrResult;
var
  I, Bin, Excess, Deficit: Integer;
begin
  Result := Default(TGrResult);
  Result.Particles := GrDetect(Img, GrThreshold, GrErodeSteps);
  Result.Count := Length(Result.Particles);

  for Bin := 0 to GrBinCount - 1 do
    Result.MassPct[Bin] := GrBinPct(Result.Particles, Bin);
  for I := 0 to GrSieveCount - 1 do
    Result.PassPct[I] := GrPassAt(Result.Particles, GrSieve[I]);

  { every sieve can leave the band in either direction: too much passing is a
    pile that is long on fines, too little passing is a pile that is short of
    them. The side with more breaches names the pile, because a single noisy
    sieve should not outvote four }
  Excess := 0;
  Deficit := 0;
  for I := 0 to GrSieveCount - 1 do
    begin
      if Result.PassPct[I] > GrUpper[I] then
        Inc(Excess);
      if Result.PassPct[I] < GrLower[I] then
        Inc(Deficit);
    end;
  Result.Violations := Excess + Deficit;

  if Result.Violations = 0 then
    Result.Verdict := gvPass
  else if Excess >= Deficit then
    Result.Verdict := gvFine
  else
    Result.Verdict := gvCoarse;
end;

function GrAccount(const Trucks: Integer; const Full: Boolean): TGrAccount;
var
  Bad, Screened, Caught: Integer;
begin
  Result := Default(TGrAccount);
  Result.Trucks := Trucks;
  Bad := Round(Trucks * GrBadShare);

  if Full then
    begin
      Result.Screened := Trucks;
      Caught := Bad;
      Result.Escaped := 0;
      Result.Cost := Trucks * GrVisionCost;
    end
  else
    begin
      Screened := Round(Trucks * GrSpotShare);
      Result.Screened := Screened;
      Caught := Round(Screened * GrBadShare);
      Result.Escaped := Bad - Caught;
      Result.Cost := Screened * GrScreeningCost;
    end;

  Result.Caught := Caught;
  Result.DowngradeCost := Caught * GrDowngradeLoss;
  Result.EscapeCost := Result.Escaped * GrEscapeLoss;
  Result.Total := Result.Cost + Result.DowngradeCost + Result.EscapeCost;
end;

initialization
  GrSieve[0] := 2.36;
  GrSieve[1] := 4.75;
  GrSieve[2] := 9.5;
  GrSieve[3] := 16.0;
  GrSieve[4] := 19.0;
  GrSieve[5] := 26.5;

  GrLower[0] := 2;
  GrLower[1] := 10;
  GrLower[2] := 40;
  GrLower[3] := 70;
  GrLower[4] := 85;
  GrLower[5] := 100;

  GrUpper[0] := 15;
  GrUpper[1] := 40;
  GrUpper[2] := 75;
  GrUpper[3] := 95;
  GrUpper[4] := 100;
  GrUpper[5] := 100;

end.
