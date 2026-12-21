unit Z.Industry.WeaveColor;

{ Wrong warp end ("错经"): one end dyed the wrong colour, or drawn from the wrong
  lot.  Brightness is no help - a navy end in a beige cloth interlocks with the
  weft exactly like its neighbours, so the weave energy ratio of the missing-end
  detector stays at 100 % and the defect is invisible to it.  What does differ is
  the colour, so this unit reads the same geometry and then looks at the chroma
  of the cloth along the warp.

  Two things make it work here where a naive colour threshold does not:

  - the chroma has to be read along the yarn, i.e. sheared by the same warp angle
    the geometry measured.  Averaging rows without the shear walks the yarn 50 px
    sideways over a 480-row frame at six degrees, and the anomaly washes out to a
    tenth of its size;
  - the scale is local.  Cloth is lit unevenly, one lamp on the left makes the
    whole profile ramp, and a global threshold either fires on the ramp or has to
    be so loose it misses a dyed end.  Every bin is compared with the median of
    its own neighbourhood eight pitches wide, and the residual is divided by the
    median absolute residual of the whole frame - a robust sigma that the anomaly
    itself cannot inflate. }

{$IFDEF FPC}
{$MODE DELPHI}
{$ENDIF}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.MemoryRaster, Z.Industry.WeaveGeom;

type
  TWeaveHue = record
    Ok: Boolean;
    Why: string;
    Found: Boolean;
    Metamer: Boolean;          { found under the second light only }
    Count: Integer;            { runs of anomalous bins }
    WorstAtPx: Double;
    WorstScore: Double;        { robust score of the worst bin, sigma }
    Geom: TWeaveGeom;
    Score: TArray<Double>;     { per bin, robust colour distance, light 2 }
    Score1: TArray<Double>;    { per bin, same under light 1 (empty if one shot) }
    AtPx: TArray<Double>;      { per bin, absolute x in the frame }
    Flag: TArray<Byte>;        { 0 clean, 1 wrong colour }
  end;

const
  { one yarn is about a pitch wide, so a real wrong end covers several bins; two
    is the same floor the missing-end detector uses for a run }
  WeaveHueRun = 2;
  { robust sigma multiple.  A single dyed end in beige reads 15-40 sigma, a
    lighting step across the frame reads under 4 once the trend is out. }
  WeaveHueZ = 6.0;
  { neighbourhood used for the local colour baseline, in pitches }
  WeaveHueBase = 8.0;

function DetectWrongWarp(const Ras: TMRaster; const MaxSide: Integer = 0;
  const AngleHint: Double = -999; const PitchHint: Double = 0): TWeaveHue;

{ Two shots of the same cloth under two illuminants.  A metameric pair - two
  different recipes rendered to the same three numbers under one light - cannot
  be told apart by any single-light reading, however good the statistics: the
  difference has been made zero by construction.  It reappears under a second
  spectrum, so the union of the two readings is what the inspector needs. }
function CompareTwoLights(const Light1, Light2: TMRaster;
  const MaxSide: Integer = 0; const AngleHint: Double = -999): TWeaveHue;

implementation

function MedianOf(var A: TArray<Double>): Double;
var
  I, J: Integer;
  T: Double;
begin
  Result := 0;
  if Length(A) = 0 then
    Exit;
  for I := 1 to High(A) do
    begin
      T := A[I];
      J := I - 1;
      while (J >= 0) and (A[J] > T) do
        begin
          A[J + 1] := A[J];
          Dec(J);
        end;
      A[J + 1] := T;
    end;
  Result := A[Length(A) div 2];
end;

function MedianRange(const A: TArray<Double>; const Lo, Hi: Integer): Double;
var
  Win: TArray<Double>;
  I, K: Integer;
begin
  K := 0;
  SetLength(Win, Hi - Lo + 1);
  for I := Lo to Hi do
    begin
      Win[K] := A[I];
      Inc(K);
    end;
  Result := MedianOf(Win);
end;

{ chroma section: two opponent channels, accumulated along the same shear the
  grey section uses.  a = red - green, b = green - blue.  Averaging over rows is
  what makes a two percent dye difference readable at all: 480 rows buy a factor
  of twenty in signal to noise. }
procedure HueSection(const Ras: TMRaster; const W, H: Integer;
  const PhiDeg: Double; out CA, CB, CL: TArray<Double>; out U0: Double);
var
  MaxN, I, X, Y, IU, First, Last, Pix: Integer;
  CX, CY, Phi, EX, EY, U: Double;
  AccA, AccB, AccL: TArray<Double>;
  Cnt: TArray<Integer>;
  RR, GG, BB: Integer;
begin
  SetLength(CA, 0);
  SetLength(CB, 0);
  SetLength(CL, 0);
  U0 := 0;
  if (W < 16) or (H < 16) then
    Exit;
  MaxN := Ceil(Sqrt(W * W + H * H)) + 6;
  SetLength(AccA, MaxN);
  SetLength(AccB, MaxN);
  SetLength(AccL, MaxN);
  SetLength(Cnt, MaxN);
  CX := (W - 1) / 2;
  CY := (H - 1) / 2;
  Phi := PhiDeg * Pi / 180;
  EX := Cos(Phi);
  EY := -Sin(Phi);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        U := (X - CX) * EX + (Y - CY) * EY;
        IU := Round(U) + MaxN div 2;
        if (IU < 0) or (IU >= MaxN) then
          Continue;
        Pix := Ras.Pixel[X, Y];
        RR := (Pix shr 16) and $FF;
        GG := (Pix shr 8) and $FF;
        BB := Pix and $FF;
        AccA[IU] := AccA[IU] + (RR - GG) / 255;
        AccB[IU] := AccB[IU] + (GG - BB) / 255;
        AccL[IU] := AccL[IU] + (RR + GG + BB) / 765;
        Inc(Cnt[IU]);
      end;
  First := -1;
  Last := -1;
  for I := 0 to MaxN - 1 do
    if Cnt[I] > 0 then
      begin
        if First < 0 then
          First := I;
        Last := I;
      end;
  if (First < 0) or (Last - First < 24) then
    Exit;
  U0 := First - MaxN div 2;
  SetLength(CA, Last - First + 1);
  SetLength(CB, Last - First + 1);
  SetLength(CL, Last - First + 1);
  for I := 0 to High(CA) do
    if Cnt[First + I] > 0 then
      begin
        CA[I] := AccA[First + I] / Cnt[First + I];
        CB[I] := AccB[First + I] / Cnt[First + I];
        CL[I] := AccL[First + I] / Cnt[First + I];
      end
    else if I > 0 then
      begin
        CA[I] := CA[I - 1];
        CB[I] := CB[I - 1];
        CL[I] := CL[I - 1];
      end;
end;

function DetectWrongWarp(const Ras: TMRaster; const MaxSide: Integer;
  const AngleHint: Double; const PitchHint: Double): TWeaveHue;
var
  Geo: TWeaveGeom;
  CA, CB, CL, DA, DB, ResA, ResB, Window: TArray<Double>;
  W, H, N, I, R, Cnt, Lo, Hi, Run, Runs, K, K1, K2: Integer;
  P, CX, U0, SA, SB, Sc, WorstScore, WorstAt, Mean, Slope, Stt, Sty: Double;
  Interior: Integer;
begin
  Result := Default(TWeaveHue);
  Result.Found := False;
  Geo := MeasureWeave(Ras, MaxSide, AngleHint, PitchHint);
  Result.Geom := Geo;
  if not Geo.Ok then
    begin
      Result.Why := Geo.Why;
      Exit;
    end;
  W := WeaveW(Ras, MaxSide);
  H := WeaveH(Ras, MaxSide);
  if (W < 48) or (H < 48) then
    begin
      Result.Why := 'frame too small for a colour reading';
      Exit;
    end;
  HueSection(Ras, W, H, Geo.AngleDeg, CA, CB, CL, U0);
  N := Length(CA);
  if N < 64 then
    begin
      Result.Why := 'colour section too short to judge';
      Exit;
    end;
  P := Geo.PeriodPx;
  CX := (W - 1) / 2;

  { a lighting ramp across the frame is common and it is not a dyed end, so a
    straight line comes out first; what is left is what the yarns did }
  SetLength(DA, N);
  SetLength(DB, N);
  for I := 0 to N - 1 do
    begin
      DA[I] := CA[I];
      DB[I] := CB[I];
    end;
  Stt := 0;
  Sty := 0;
  Mean := 0;
  for I := 0 to N - 1 do
    begin
      Mean := Mean + DA[I];
      Stt := Stt + Sqr(I - (N - 1) / 2) * Sqr(I - (N - 1) / 2);
      Sty := Sty + DA[I] * (I - (N - 1) / 2);
    end;
  Mean := Mean / N;
  if Stt > 1E-9 then
    Slope := Sty / Stt
  else
    Slope := 0;
  for I := 0 to N - 1 do
    DA[I] := DA[I] - Mean - Slope * (I - (N - 1) / 2);
  Stt := 0;
  Sty := 0;
  Mean := 0;
  for I := 0 to N - 1 do
    begin
      Mean := Mean + DB[I];
      Stt := Stt + Sqr(I - (N - 1) / 2) * Sqr(I - (N - 1) / 2);
      Sty := Sty + DB[I] * (I - (N - 1) / 2);
    end;
  Mean := Mean / N;
  if Stt > 1E-9 then
    Slope := Sty / Stt
  else
    Slope := 0;
  for I := 0 to N - 1 do
    DB[I] := DB[I] - Mean - Slope * (I - (N - 1) / 2);

  { local baseline, then a robust sigma from the residuals themselves.  The
    three-bin average first: one dyed end is a pitch wide, a rounding wobble is
    one bin wide, and without this a quantised synthetic cloth - where the chroma
    residual is a few thousandths of a level - turns every wobble into a defect. }
  R := Max(4, Round(WeaveHueBase * P));
  SetLength(ResA, N);
  SetLength(ResB, N);
  for I := 0 to N - 1 do
    begin
      Lo := Max(0, I - R);
      Hi := Min(N - 1, I + R);
      ResA[I] := DA[I] - MedianRange(DA, Lo, Hi);
      ResB[I] := DB[I] - MedianRange(DB, Lo, Hi);
    end;
  DA := Copy(ResA);
  DB := Copy(ResB);
  for I := 0 to N - 1 do
    begin
      K1 := Max(0, I - 1);
      K2 := Min(N - 1, I + 1);
      Mean := 0;
      for K := K1 to K2 do
        Mean := Mean + DA[K];
      ResA[I] := Mean / (K2 - K1 + 1);
      Mean := 0;
      for K := K1 to K2 do
        Mean := Mean + DB[K];
      ResB[I] := Mean / (K2 - K1 + 1);
    end;
  Window := Copy(ResA);
  for I := 0 to N - 1 do
    Window[I] := Abs(Window[I]);
  SA := MedianOf(Window);
  Window := Copy(ResB);
  for I := 0 to N - 1 do
    Window[I] := Abs(Window[I]);
  SB := MedianOf(Window);
  { one grey level is the smallest colour difference anyone can be asked to see;
    a sensor with real noise lands far above this floor and the floor never
    matters, a synthetic cloth with a common noise term lands below it }
  if SA < 1 / 255 then
    SA := 1 / 255;
  if SB < 1 / 255 then
    SB := 1 / 255;

  SetLength(Result.Score, N);
  SetLength(Result.AtPx, N);
  SetLength(Result.Flag, N);
  for I := 0 to N - 1 do
    begin
      Result.AtPx[I] := U0 + I + CX;
      Result.Score[I] := Sqrt(Sqr(ResA[I] / SA) + Sqr(ResB[I] / SB));
      Result.Flag[I] := 0;
    end;

  Interior := Max(2, Round(P));
  Runs := 0;
  Run := 0;
  WorstScore := 0;
  WorstAt := 0;
  for I := 0 to N - 1 do
    if (I >= Interior) and (I <= N - 1 - Interior) and
      (Result.Score[I] >= WeaveHueZ) then
      begin
        Inc(Run);
        Result.Flag[I] := 1;
        Sc := Result.Score[I];
        if Sc > WorstScore then
          begin
            WorstScore := Sc;
            WorstAt := Result.AtPx[I];
          end;
      end
    else if Run > 0 then
      begin
        if Run >= WeaveHueRun then
          Inc(Runs);
        Run := 0;
      end;
  if Run >= WeaveHueRun then
    Inc(Runs);

  Cnt := 0;
  for I := 0 to N - 1 do
    if Result.Flag[I] = 1 then
      Inc(Cnt);
  if (Runs = 0) and (Cnt = 0) then
    for I := 1 to N - 2 do
      if Result.Score[I] > WorstScore then
        begin
          WorstScore := Result.Score[I];
          WorstAt := Result.AtPx[I];
        end;

  Result.Ok := True;
  Result.Count := Runs;
  Result.Found := Runs > 0;
  Result.WorstAtPx := WorstAt;
  Result.WorstScore := WorstScore;
  if Result.Found then
    Result.Why := Format('%d wrong-colour end(s), worst at %.0f px at %.1f sigma',
      [Runs, WorstAt, WorstScore])
  else
    Result.Why := Format('all %d pitches carry the cloth colour, worst bin %.1f sigma',
      [Trunc(N / P), WorstScore]);
end;

function CompareTwoLights(const Light1, Light2: TMRaster; const MaxSide: Integer;
  const AngleHint: Double): TWeaveHue;
var
  H1: TWeaveHue;
  Geo: TWeaveGeom;
  A1, B1, L1, A2, B2, L2, DA, DB, RA, RB, Win: TArray<Double>;
  W1, HP1, W2, HP2, N, I, R, Lo, Hi, K, K1, K2: Integer;
  Run, Runs, Cnt, Interior: Integer;
  U0, P, SA, SB, La, Lb, Sc, WorstScore, WorstAt, Mx: Double;
begin
  Result := Default(TWeaveHue);
  Result.Metamer := False;
  Geo := MeasureWeave(Light1, MaxSide, AngleHint);
  Result.Geom := Geo;
  if not Geo.Ok then
    begin
      Result.Why := Geo.Why;
      Exit;
    end;
  W1 := WeaveW(Light1, MaxSide);
  HP1 := WeaveH(Light1, MaxSide);
  W2 := WeaveW(Light2, MaxSide);
  HP2 := WeaveH(Light2, MaxSide);
  HueSection(Light1, W1, HP1, Geo.AngleDeg, A1, B1, L1, U0);
  HueSection(Light2, W2, HP2, Geo.AngleDeg, A2, B2, L2, U0);
  N := Min(Length(A1), Length(A2));
  if N < 64 then
    begin
      Result.Why := 'the two shots do not overlap enough to compare';
      Exit;
    end;

  { chromaticity, not colour difference.  On a matte cloth a = R - G scales with
    the shading, so one dye reads as a wide band of values across a weave repeat
    and a two-level metameric shift drowns in it.  Dividing by the bin's own
    luminance takes the shading out and leaves the recipe. }
  SetLength(DA, N);
  SetLength(DB, N);
  for I := 0 to N - 1 do
    begin
      La := L1[I];
      Lb := L2[I];
      if La < 0.05 then
        La := 0.05;
      if Lb < 0.05 then
        Lb := 0.05;
      DA[I] := A1[I] / La - A2[I] / Lb;
      DB[I] := B1[I] / La - B2[I] / Lb;
    end;

  { the two lamps differ in colour temperature over the whole frame, which is one
    constant offset; the local median takes it out together with any slow drift }
  P := Geo.PeriodPx;
  R := Max(4, Round(WeaveHueBase * P));
  SetLength(RA, N);
  SetLength(RB, N);
  for I := 0 to N - 1 do
    begin
      Lo := Max(0, I - R);
      Hi := Min(N - 1, I + R);
      RA[I] := DA[I] - MedianRange(DA, Lo, Hi);
      RB[I] := DB[I] - MedianRange(DB, Lo, Hi);
    end;
  SetLength(Win, N);
  for I := 0 to N - 1 do
    begin
      K1 := Max(0, I - 1);
      K2 := Min(N - 1, I + 1);
      Mx := 0;
      for K := K1 to K2 do
        Mx := Mx + RA[K];
      Win[I] := Mx / (K2 - K1 + 1);
    end;
  DA := Copy(Win);
  for I := 0 to N - 1 do
    begin
      K1 := Max(0, I - 1);
      K2 := Min(N - 1, I + 1);
      Mx := 0;
      for K := K1 to K2 do
        Mx := Mx + RB[K];
      Win[I] := Mx / (K2 - K1 + 1);
    end;
  DB := Copy(Win);

  SetLength(Win, N);
  for I := 0 to N - 1 do
    Win[I] := Abs(DA[I]);
  SA := MedianOf(Win);
  for I := 0 to N - 1 do
    Win[I] := Abs(DB[I]);
  SB := MedianOf(Win);
  { a third of a level of chromaticity is the smallest difference two lamps can
    settle; the floor only matters on synthetic cloth, a sensor lands far above }
  if SA < 0.004 then
    SA := 0.004;
  if SB < 0.004 then
    SB := 0.004;

  SetLength(Result.Score, N);
  SetLength(Result.AtPx, N);
  SetLength(Result.Flag, N);
  for I := 0 to N - 1 do
    begin
      Result.AtPx[I] := U0 + I + (W1 - 1) / 2;
      Result.Score[I] := Sqrt(Sqr(DA[I] / SA) + Sqr(DB[I] / SB));
      Result.Flag[I] := 0;
    end;

  Interior := Max(2, Round(P));
  Runs := 0;
  Run := 0;
  WorstScore := 0;
  WorstAt := 0;
  for I := 0 to N - 1 do
    if (I >= Interior) and (I <= N - 1 - Interior) and (Result.Score[I] >= WeaveHueZ) then
      begin
        Inc(Run);
        Result.Flag[I] := 1;
        Sc := Result.Score[I];
        if Sc > WorstScore then
          begin
            WorstScore := Sc;
            WorstAt := Result.AtPx[I];
          end;
      end
    else if Run > 0 then
      begin
        if Run >= WeaveHueRun then
          Inc(Runs);
        Run := 0;
      end;
  if Run >= WeaveHueRun then
    Inc(Runs);
  Cnt := 0;
  for I := 0 to N - 1 do
    if Result.Flag[I] = 1 then
      Inc(Cnt);
  if (Runs = 0) and (Cnt = 0) then
    for I := 1 to N - 2 do
      if Result.Score[I] > WorstScore then
        begin
          WorstScore := Result.Score[I];
          WorstAt := Result.AtPx[I];
        end;

  { the single-light reading is kept so the page can show what the first lamp saw
    - which for a metamer is nothing at all }
  H1 := DetectWrongWarp(Light1, MaxSide, Geo.AngleDeg, P);
  Result.Score1 := Copy(H1.Score);

  Result.Ok := True;
  Result.Count := Runs;
  Result.Found := Runs > 0;
  Result.WorstAtPx := WorstAt;
  Result.WorstScore := WorstScore;
  Result.Metamer := Result.Found and (not H1.Found);
  if Result.Metamer then
    Result.Why := Format
      ('metameric end at %.0f px: %.1f sigma under the second lamp, nothing under the first',
      [WorstAt, WorstScore])
  else if Result.Found then
    Result.Why := Format('%d wrong-colour end(s), worst at %.0f px at %.1f sigma',
      [Runs, WorstAt, WorstScore])
  else
    Result.Why := Format
      ('both lamps agree: all bins carry the cloth colour, worst %.1f sigma',
      [WorstScore]);
end;

end.
