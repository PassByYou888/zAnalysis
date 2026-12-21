{ Woven wire mesh: mesh count, wire diameter and open area from one photograph.

  A plain square weave is a periodic grid: along a row the brightness goes wire,
  hole, wire, hole. So the pitch is read from a one dimensional profile by
  autocorrelation, and the wire width from the share of that profile that is
  bright. Everything else follows: aperture = pitch - wire, open area =
  (aperture/pitch)^2, mesh count per inch = 25.4 / pitch.

  What the trade argues about: "20 mesh" is a promise about which particle passes.
  A mesh with a 5 % short pitch screens finer than bought, and the customer's
  powder fails the next test; a mesh with wire that is too thin looks right and
  tears in the first shift. Both are invisible to the eye at arm's length.

  Pitch is reported in pixels because the photograph has no scale; the inch
  column needs the stated millimetres per pixel. }

unit Z.Industry.Mesh;


{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Industry.Inspect, Z.Industry.RebarEnds;

type
  TMeVec = array of Double;

  TMeMesh = record
    Width, Height: Integer;
    Threshold: Double;
    PitchXPx, PitchYPx: Double;
    WireXPx, WireYPx: Double;
    ApertureXPx, ApertureYPx: Double;
    PitchPx: Double;          { mean of the two directions }
    WirePx: Double;
    AperturePx: Double;
    OpenArea: Double;         { aperture^2 over pitch^2 }
    MeshPerInch: Double;      { needs the stated scale }
    WeaveRatioPct: Double;    { hundred: the two directions agree }
    Periodicity: Double;      { autocorrelation height at the chosen lag }
    ProfX: TMeVec;            { column profile, for the picture }
    ProfY: TMeVec;            { row profile }
    Valid: Boolean;
    Message: string;
  end;

const
  { brightness between wire and hole; Otsu is used when the caller passes <= 0 }
  MeThrDefault = 0.50;
  { assumed scale, millimetres per pixel: only the inch column uses it }
  MeMmPerPx = 0.036;
  { a pitch outside this band in pixels is not a weave at this magnification }
  MeMinPitchPx = 7.0;
  MeMaxPitchPx = 140.0;
  { verdict gates }
  MeMaxWeavePct = 6.0;
  MeMinOpen = 0.25;

{ one byte per pixel, header "G8 <w> <h>" then the samples }
function MeLoad(const FileName: string; out W, H: Integer): TInImage;
{ mean brightness along each column, and along each row }
function MeColumnProfile(const Img: TInImage): TMeVec;
function MeRowProfile(const Img: TInImage): TMeVec;
{ normalized autocorrelation of a profile at one lag }
function MeAutoCorrAt(const Profile: TMeVec; const Mean: Double;
  const Lag: Integer): Double;
{ first strong autocorrelation peak: the pitch of the grid in that profile }
function MePitchOfProfile(const Profile: TMeVec; out Periodicity: Double): Double;
{ share of the profile above the level: the wire fraction of one pitch }
function MeMidLevel(const Profile: TMeVec): Double;
function MeWireShareOfProfile(const Profile: TMeVec; const Thr: Double): Double;
function MeMeshOf(const Img: TInImage; const Thr: Double): TMeMesh;
function MeVerdict(const Mesh: TMeMesh): string;
{ yuan a square metre of wrongly woven cloth costs in a screening line }
function MeScreenLossPer1000(const Mesh: TMeMesh; const NominalMesh: Double): Double;

implementation

function MeLoad(const FileName: string; out W, H: Integer): TInImage;
begin
  Result := ReLoadGray8(FileName, W, H);
end;

{ normalized autocorrelation of a profile at one lag }
function MeAutoCorrAt(const Profile: TMeVec; const Mean: Double;
  const Lag: Integer): Double;
var
  I, N: Integer;
  Num, Den1, Den2: Double;
begin
  Result := 0;
  N := Length(Profile);
  if (Lag <= 0) or (Lag >= N) then
    Exit;
  Num := 0;
  Den1 := 0;
  Den2 := 0;
  for I := 0 to N - 1 - Lag do
    begin
      Num := Num + (Profile[I] - Mean) * (Profile[I + Lag] - Mean);
      Den1 := Den1 + Sqr(Profile[I] - Mean);
      Den2 := Den2 + Sqr(Profile[I + Lag] - Mean);
    end;
  if (Den1 > 1e-9) and (Den2 > 1e-9) then
    Result := Num / Sqrt(Den1 * Den2);
end;

function MeColumnProfile(const Img: TInImage): TMeVec;
var
  X, Y: Integer;
  Sum: Double;
begin
  SetLength(Result, Img.Width);
  for X := 0 to Img.Width - 1 do
    begin
      Sum := 0;
      for Y := 0 to Img.Height - 1 do
        Sum := Sum + Img.Data[Y * Img.Width + X];
      if Img.Height > 0 then
        Result[X] := Sum / Img.Height
      else
        Result[X] := 0;
    end;
end;

function MeRowProfile(const Img: TInImage): TMeVec;
var
  X, Y: Integer;
  Sum: Double;
begin
  SetLength(Result, Img.Height);
  for Y := 0 to Img.Height - 1 do
    begin
      Sum := 0;
      for X := 0 to Img.Width - 1 do
        Sum := Sum + Img.Data[Y * Img.Width + X];
      if Img.Width > 0 then
        Result[Y] := Sum / Img.Width
      else
        Result[Y] := 0;
    end;
end;

function MePitchOfProfile(const Profile: TMeVec; out Periodicity: Double): Double;
var
  N, Lag, First, Last, I, PeakLag, BestLag: Integer;
  Mean, Ac, PrevAc, Prev2Ac, BestAc, NextAc, Delta, Den, Ref: Double;
begin
  Result := 0;
  Periodicity := 0;
  N := Length(Profile);
  if N < 12 then
    Exit;
  Mean := 0;
  for I := 0 to N - 1 do
    Mean := Mean + Profile[I];
  Mean := Mean / N;

  First := Round(MeMinPitchPx);
  Last := Min(Round(MeMaxPitchPx), N div 2);
  if Last <= First + 2 then
    Exit;

  { collect every local maximum above 0.20 and keep the strongest; the wire's
    own edge also correlates at half the pitch, so the fundamental is the
    strongest peak, not the first one }
  BestAc := 0;
  BestLag := 0;
  Prev2Ac := -2;
  PrevAc := -2;
  for Lag := First to Last do
    begin
      Ac := MeAutoCorrAt(Profile, Mean, Lag);
      if (Lag > First + 1) and (PrevAc < Prev2Ac) and (PrevAc > 0.20) then
        if PrevAc > BestAc then
          begin
            BestAc := PrevAc;
            BestLag := Lag - 1;
          end;
      Prev2Ac := PrevAc;
      PrevAc := Ac;
    end;
  if BestLag = 0 then
    begin
      Periodicity := 0;
      Exit;
    end;

  { the smallest lag that reaches most of the best peak is the period: a
    multiple of it always scores at least as high, never lower }
  Ref := BestAc * 0.70;
  PeakLag := BestLag;
  Prev2Ac := -2;
  PrevAc := -2;
  NextAc := 0;
  for Lag := First to BestLag do
    begin
      Ac := MeAutoCorrAt(Profile, Mean, Lag);
      if (Lag > First + 1) and (PrevAc < Prev2Ac) and (PrevAc >= Ref) then
        begin
          PeakLag := Lag - 1;
          Periodicity := PrevAc;
          NextAc := Ac;
          Break;
        end;
      Prev2Ac := PrevAc;
      PrevAc := Ac;
    end;

  Delta := 0;
  Den := Prev2Ac - 2 * Periodicity + NextAc;
  if Abs(Den) > 1e-9 then
    Delta := 0.5 * (Prev2Ac - NextAc) / Den;
  if Abs(Delta) > 0.5 then
    Delta := 0;
  Result := PeakLag + Delta;
  if Result < MeMinPitchPx then
    Result := PeakLag;
end;

function MeMidLevel(const Profile: TMeVec): Double;
var
  I: Integer;
  Lo, Hi: Double;
begin
  Lo := 1e9;
  Hi := -1e9;
  for I := 0 to High(Profile) do
    begin
      if Profile[I] < Lo then
        Lo := Profile[I];
      if Profile[I] > Hi then
        Hi := Profile[I];
    end;
  if Hi <= Lo then
    Result := Lo
  else
    Result := (Lo + Hi) / 2;
end;
function MeWireShareOfProfile(const Profile: TMeVec; const Thr: Double): Double;
var
  I, Cnt: Integer;
begin
  Result := 0;
  if Length(Profile) = 0 then
    Exit;
  Cnt := 0;
  for I := 0 to High(Profile) do
    if Profile[I] > Thr then
      Inc(Cnt);
  Result := Cnt / Length(Profile);
end;

function MeMeshOf(const Img: TInImage; const Thr: Double): TMeMesh;
var
  PX, PY: TMeVec;
  PeriodX, PeriodY, ShareX, ShareY: Double;
begin
  Result := Default(TMeMesh);
  Result.Width := Img.Width;
  Result.Height := Img.Height;
  Result.Threshold := Thr;
  Result.Valid := False;
  if not Img.Valid then
    begin
      Result.Message := 'empty frame';
      Exit;
    end;
  PX := MeColumnProfile(Img);
  PY := MeRowProfile(Img);
  PeriodX := MePitchOfProfile(PX, ShareX);
  PeriodY := MePitchOfProfile(PY, ShareY);
  if (PeriodX < MeMinPitchPx) or (PeriodY < MeMinPitchPx) then
    begin
      Result.Message := 'no periodic grid found: crop a plain weave, front on';
      Exit;
    end;

  Result.PitchXPx := PeriodX;
  Result.PitchYPx := PeriodY;
  ShareX := MeWireShareOfProfile(PX, MeMidLevel(PX));
  ShareY := MeWireShareOfProfile(PY, MeMidLevel(PY));
  Result.WireXPx := PeriodX * ShareX;
  Result.WireYPx := PeriodY * ShareY;
  Result.ApertureXPx := PeriodX - Result.WireXPx;
  Result.ApertureYPx := PeriodY - Result.WireYPx;
  Result.PitchPx := (PeriodX + PeriodY) / 2;
  Result.WirePx := (Result.WireXPx + Result.WireYPx) / 2;
  Result.AperturePx := Result.PitchPx - Result.WirePx;
  if Result.PitchPx > 0 then
    Result.OpenArea := Sqr(Result.AperturePx / Result.PitchPx);
  if Result.PitchXPx > 0 then
    Result.WeaveRatioPct := Abs(Result.PitchYPx - Result.PitchXPx) / Result.PitchXPx * 100;
  Result.MeshPerInch := 25.4 / (Result.PitchPx * MeMmPerPx);
  Result.Periodicity := ShareX;
  Result.ProfX := PX;
  Result.ProfY := PY;
  Result.Valid := True;
  Result.Message := 'ok';
end;

function MeVerdict(const Mesh: TMeMesh): string;
begin
  if not Mesh.Valid then
    begin
      Result := '网孔没读到：裁片不是正对的平纹编织面';
      Exit;
    end;
  if Mesh.WeaveRatioPct > MeMaxWeavePct then
    Result := '经纬不匀（经密与纬密不等，筛分孔径带椭圆）'
  else if Mesh.OpenArea < MeMinOpen then
    Result := '开孔率偏低（丝径偏粗，过滤阻力大、易堵）'
  else
    Result := '网面规整';
end;

function MeScreenLossPer1000(const Mesh: TMeMesh; const NominalMesh: Double): Double;
var
  Dev: Double;
begin
  Result := 0;
  if (not Mesh.Valid) or (NominalMesh <= 0) then
    Exit;
  { declared model: every per cent of mesh-count deviation costs one per cent of
    the screened batch in re-screening, at 320 yuan a square metre of cloth }
  Dev := Abs(Mesh.MeshPerInch - NominalMesh) / NominalMesh * 100;
  Result := Dev * 1.0 * 320.0;
end;

end.






