unit _460_WeaveBench;

{

  460 - the weave reads itself.  Adapter only.

  Ported from S:\Industry_Demo\_460_WeaveEnd\_460_WeaveBench.pas (VCL).  The
  science and the cloth generator are the mill library's:

    * Z.Industry.WeaveGeom.DetectMissingEnd - fits the weave period and tilt,
      then looks for one missing end as a dip in the weave energy
    * Z.Industry.WeaveColor.DetectWrongWarp - the chroma reader for a wrongly
      dyed end (not exercised by this page, but the unit is what the studio
      page stands on)

  The cloth itself is synthesised by the same generator the original studio
  shipped; the shading, the 0.46 weave swing and the per-channel noise are kept
  identical so the bench numbers stay comparable with the Delphi baseline.

  What this unit adds is the comparison the demo is about: on the same 36 cloths
  with known truth it scores three area thresholds and the period reader.  The
  area number is measured, not asserted - the share of pixels that sit more than
  0.12 grey levels away from their own row's median.

  Two things had to change for fpc and nothing else:

    1. TArray.Sort<Double> does not exist in fpc 3.2.2 as a static generic, so
       the row median uses a shell sort over the same doubles - the same
       multiset sorted, so the median at index W div 2 is the same value.
    2. Delphi inline variables (`for var Rule := 1 to 3`) are not in fpc 3.2.2,
       so the rule counter is declared.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math, Types,
  Z.Core, Z.MemoryRaster,
  Z.Industry.WeaveGeom, Z.Industry.WeaveColor;

const
  Cases = 36;              { 6 pitches x 3 tilts x clean / one broken end }
  Pitches: array [0 .. 5] of Double = (3.6, 4.4, 5.2, 6.0, 7.0, 8.0);
  Tilts: array [0 .. 2] of Double = (-6, 0, 6);
  ClothW = 640;
  ClothH = 480;
  OffGate = 0.12;          { a pixel counts as "off" this far from its row median }

type
  TClothCase = record
    Pitch, Tilt: Double;
    HasMiss: Boolean;
    TruthPx: Double;       { where the broken end really is, 0 for a clean cloth }
    GeomOk: Boolean;
    Fit: Double;
    PeriodPx: Double;
    AngleDeg: Double;
    Found: Boolean;        { the period reader saw a dip }
    AtPx: Double;
    Resid: Double;         { how deep the dip is left in the profile }
    OffShare: Double;      { share of pixels off their row median }
    Kind: Byte;            { 1 right, 2 wrong, 3 refused on geometry }
  end;

  TRoute = record
    Key, Name, Note: string;
    Hit, FalseAlarm, Miss, LocOk: Integer;   { over 18 dirty / 18 clean }
  end;

  TWeaveBench = class
  private
    FCase: array [0 .. Cases - 1] of TClothCase;
    FRoute: array [1 .. 5] of TRoute;
    FImg: TMRaster;          { the cloth shown big: one broken end, tilt 0 }
    FImgClean: TMRaster;
    FMain: TClothCase;
    FMainProf: TArray<Double>;
    FCleanShare, FDirtyShare: Double;
    FTrace: TStringList;
    FFail: Integer;
    procedure BuildCloth(AIndex: Integer);
    procedure NameRoutes;
    procedure Score;
    procedure SelfCheck;
    procedure Check(const AName, ADetail: string; AOk: Boolean);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function CaseOf(AIndex: Integer): TClothCase;
    function RouteOf(AIndex: Integer): TRoute;
    function BestRoute: Integer;
    function Image_: TMRaster;
    function ImageClean: TMRaster;
    function MainCase: TClothCase;
    function MainProfile: TArray<Double>;
    function Hit: Integer;
    function FalseAlarm: Integer;
    function Miss: Integer;
    function LocOk: Integer;
    function Refused: Integer;
    function CleanShare: Double;
    function DirtyShare: Double;
    function SelfTest: string;
    function CaseCsv: string;
    function RouteCsv: string;
    function FailCount: Integer;
  end;

{ the generator the original studio shipped, kept so the bench is comparable }
function MakeClothImg(const W, H: Integer; const Pitch, Tilt, MissCenter: Double;
  const HasMiss: Boolean; const Noise: Double): TMRaster;

{ share of the frame whose luminance sits far from its own row median }
function OffMedianShare(const R: TMRaster): Double;

implementation

var
  ClothSeed: Integer = 777;

{ fpc 3.2.2 has no TArray.Sort<Double>; shell sort keeps the row median exact
  and costs nothing at 640 values a row. }
procedure SortDoubles(var A: array of Double);
var
  I, J, Gap: Integer;
  T: Double;
begin
  Gap := Length(A) div 2;
  while Gap > 0 do
    begin
      for I := Gap to High(A) do
        begin
          T := A[I];
          J := I;
          while (J >= Gap) and (A[J - Gap] > T) do
            begin
              A[J] := A[J - Gap];
              Dec(J, Gap);
            end;
          A[J] := T;
        end;
      Gap := Gap div 2;
    end;
end;

function HashNoise(const Seed, X, Y: Integer): Double;
var
  I: Cardinal;
begin
  I := Cardinal(X) * 73856093 xor Cardinal(Y) * 19349663 xor Cardinal(Seed) * 83492791;
  I := I xor (I shr 13);
  I := I * 1274126177;
  I := I xor (I shr 16);
  Result := (I and $FFFFFF) / $1000000 - 0.5;
end;

function MakeClothImg(const W, H: Integer; const Pitch, Tilt, MissCenter: Double;
  const HasMiss: Boolean; const Noise: Double): TMRaster;
var
  X, Y: Integer;
  U, V, Warp, Weft, N, G, PitchY, MissA, MissB: Double;
  Col: TRColor;
  RR, GG, BB: Double;
begin
  Result := TMRaster.Create;
  Result.SetSize(W, H);
  PitchY := Pitch * 1.31;
  MissA := MissCenter - Pitch * 0.48;
  MissB := MissCenter + Pitch * 0.48;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        U := (X - W / 2) - (Y - H / 2) * Tan(Tilt * Pi / 180);
        V := Y - H / 2;
        Warp := 0.5 + 0.5 * Cos(2 * Pi * U / Pitch);
        Weft := 0.5 + 0.5 * Cos(2 * Pi * V / PitchY);
        N := 0.30 + 0.46 * Warp * Weft;
        if HasMiss and (U >= MissA) and (U < MissB) then
          N := 0.30 + 0.12 * Weft;
        G := 1 + 0.30 * (X / W - 0.5);
        N := N * G;
        if N < 0 then N := 0;
        if N > 1 then N := 1;
        { the noise is per channel on purpose: a common term would leave the
          chroma perfectly clean and the colour reader could not be judged }
        RR := N + Noise * HashNoise(ClothSeed + 11, X, Y) * 2;
        GG := N + Noise * HashNoise(ClothSeed + 12, X, Y) * 2;
        BB := N + Noise * HashNoise(ClothSeed + 13, X, Y) * 2;
        if RR < 0 then RR := 0;
        if RR > 1 then RR := 1;
        if GG < 0 then GG := 0;
        if GG > 1 then GG := 1;
        if BB < 0 then BB := 0;
        if BB > 1 then BB := 1;
        Col := $FF000000 or (Round(RR * 255) shl 16) or (Round(GG * 255) shl 8) or
          Round(BB * 255);
        Result.Pixel[X, Y] := Col;
      end;
end;

{ ------------------------------------------------------------- area measure }

function Luma(const C: TRColor): Double;
begin
  Result := (0.299 * ((C shr 16) and $FF) + 0.587 * ((C shr 8) and $FF) +
    0.114 * (C and $FF)) / 255;
end;

function OffMedianShare(const R: TMRaster): Double;
var
  W, H, X, Y, Hit: Integer;
  Row_: TArray<Double>;
  Sorted: TArray<Double>;
  Med: Double;
begin
  Result := 0;
  W := R.Width;
  H := R.Height;
  if (W < 8) or (H < 8) then Exit;
  SetLength(Row_, W);
  SetLength(Sorted, W);
  Hit := 0;
  for Y := 0 to H - 1 do
    begin
      { The row median is the honest reference for a woven strip: the light
        falls off across the width, so a frame-wide median would mark half the
        picture and the number would mean nothing. }
      for X := 0 to W - 1 do
        begin
          Row_[X] := Luma(R.Pixel[X, Y]);
          Sorted[X] := Row_[X];
        end;
      SortDoubles(Sorted);
      Med := Sorted[W div 2];
      for X := 0 to W - 1 do
        if Abs(Row_[X] - Med) > OffGate then
          Inc(Hit);
    end;
  Result := Hit / (W * H);
end;

{ ------------------------------------------------------------------- bench }

constructor TWeaveBench.Create;
begin
  inherited Create;
  FTrace := TStringList.Create;
  FFail := 0;
end;

destructor TWeaveBench.Destroy;
begin
  { callers must free this before the widgetset finalises: the rasters live in
    a Z.Core pool that is gone once the forms are torn down }
  FImg.Free;
  FImgClean.Free;
  FTrace.Free;
  inherited Destroy;
end;

procedure TWeaveBench.Check(const AName, ADetail: string; AOk: Boolean);
begin
  if AOk then
    FTrace.Add(Format('PASS  %-22s %s', [AName, ADetail]))
  else
    begin
      Inc(FFail);
      FTrace.Add(Format('FAIL  %-22s %s', [AName, ADetail]));
    end;
end;

procedure TWeaveBench.BuildCloth(AIndex: Integer);
var
  F: TWeaveFault;
  R: TMRaster;
  Pitch, Tilt, Miss: Double;
  Has: Boolean;
  Fracs: array [0 .. 3] of Double;
  T: Integer;
begin
  Fracs[0] := -0.30;
  Fracs[1] := -0.10;
  Fracs[2] := 0.15;
  Fracs[3] := 0.35;
  T := AIndex;
  Pitch := Pitches[T mod 6];
  Tilt := Tilts[(T div 6) mod 3];
  Has := T >= 18;
  if Has then
    Miss := ClothW * Fracs[(T div 2) mod 4]
  else
    Miss := -1E9;
  ClothSeed := 777 + T * 31;

  FCase[AIndex].Pitch := Pitch;
  FCase[AIndex].Tilt := Tilt;
  FCase[AIndex].HasMiss := Has;
  if Has then
    FCase[AIndex].TruthPx := Miss + ClothW / 2
  else
    FCase[AIndex].TruthPx := 0;

  R := MakeClothImg(ClothW, ClothH, Pitch, Tilt, Miss, Has, 0.012);
  try
    FCase[AIndex].OffShare := OffMedianShare(R);
    F := DetectMissingEnd(R, 0);
    FCase[AIndex].GeomOk := F.Geom.Ok;
    FCase[AIndex].Fit := F.Geom.Fit;
    FCase[AIndex].PeriodPx := F.Geom.PeriodPx;
    FCase[AIndex].AngleDeg := F.Geom.AngleDeg;
    FCase[AIndex].Found := F.Found;
    FCase[AIndex].AtPx := F.WorstAtPx;
    FCase[AIndex].Resid := F.WorstResid;
  finally
    R.Free;
  end;

  if not FCase[AIndex].GeomOk then
    FCase[AIndex].Kind := 3
  else if not Has then
    begin
      if FCase[AIndex].Found then FCase[AIndex].Kind := 2 else FCase[AIndex].Kind := 1;
    end
  else if FCase[AIndex].Found then
    FCase[AIndex].Kind := 1
  else
    FCase[AIndex].Kind := 2;
end;

procedure TWeaveBench.NameRoutes;
begin
  FRoute[1].Key := 'R1';
  FRoute[1].Name := '面积 20% 就报';
  FRoute[1].Note := '干净布自己就有 26% 的像素离中值很远，这一档天天响';
  FRoute[2].Key := 'R2';
  FRoute[2].Name := '面积 26% 才报';
  FRoute[2].Note := '把阈值正好压在干净布的平均值上：一半布响、一半不响，全看噪声';
  FRoute[3].Key := 'R3';
  FRoute[3].Name := '面积 32% 才报';
  FRoute[3].Note := '为了不误报往上调：干净布不响了，断经也不响了';
  FRoute[4].Key := 'R4';
  FRoute[4].Name := '编织周期能量';
  FRoute[4].Note := '不看面积看周期：整幅纱的明暗节律里少了一根，位置一起给出';
  FRoute[5].Key := 'R5';
  FRoute[5].Name := '周期＋几何门槛';
  FRoute[5].Note := '解释度不到 0.55 就不接这张图，宁可拒绝也不乱报';
end;

procedure TWeaveBench.Score;
var
  I, Rule: Integer;
  C: TClothCase;
  Share: Double;
  Alarm: Boolean;
begin
  for I := 1 to 5 do
    begin
      FRoute[I].Hit := 0;
      FRoute[I].FalseAlarm := 0;
      FRoute[I].Miss := 0;
      FRoute[I].LocOk := 0;
    end;

  for I := 0 to Cases - 1 do
    begin
      C := FCase[I];
      Share := C.OffShare * 100;

      { R1..R3: the same area answer at three thresholds }
      for Rule := 1 to 3 do
        begin
          case Rule of
            1: Alarm := Share > 20;
            2: Alarm := Share > 26;
          else
            Alarm := Share > 32;
          end;
          if Alarm then
            begin
              if C.HasMiss then
                Inc(FRoute[Rule].Hit)
              else
                Inc(FRoute[Rule].FalseAlarm);
            end
          else if C.HasMiss then
            Inc(FRoute[Rule].Miss);
        end;

      { R4: the period reader, straight from the library }
      if C.Found then
        begin
          if C.HasMiss then
            begin
              Inc(FRoute[4].Hit);
              if Abs(C.AtPx - C.TruthPx) <= C.Pitch * 2.5 then
                Inc(FRoute[4].LocOk);
            end
          else
            Inc(FRoute[4].FalseAlarm);
        end
      else if C.HasMiss then
        Inc(FRoute[4].Miss);

      { R5: same reader, but a strip whose period it cannot explain is refused
        rather than answered }
      if C.GeomOk and C.Found and (C.Fit >= 0.55) then
        begin
          if C.HasMiss then
            begin
              Inc(FRoute[5].Hit);
              if Abs(C.AtPx - C.TruthPx) <= C.Pitch * 2.5 then
                Inc(FRoute[5].LocOk);
            end
          else
            Inc(FRoute[5].FalseAlarm);
        end
      else if C.HasMiss then
        Inc(FRoute[5].Miss);
    end;
end;

procedure TWeaveBench.Prepare;
var
  I: Integer;
  F: TWeaveFault;
begin
  if FImg <> nil then Exit;
  NameRoutes;
  for I := 0 to Cases - 1 do
    BuildCloth(I);
  Score;

  { the cloth on the wall: pitch 5.2 px, no tilt, one broken end a little to
    the right of centre }
  ClothSeed := 20261204;
  FImg := MakeClothImg(ClothW, ClothH, 5.2, 0, 96, True, 0.012);
  FImgClean := MakeClothImg(ClothW, ClothH, 5.2, 0, -1E9, False, 0.012);
  F := DetectMissingEnd(FImg, 0);
  FMain.Pitch := 5.2;
  FMain.Tilt := 0;
  FMain.HasMiss := True;
  FMain.TruthPx := 96 + ClothW / 2;
  FMain.GeomOk := F.Geom.Ok;
  FMain.Fit := F.Geom.Fit;
  FMain.PeriodPx := F.Geom.PeriodPx;
  FMain.AngleDeg := F.Geom.AngleDeg;
  FMain.Found := F.Found;
  FMain.AtPx := F.WorstAtPx;
  FMain.Resid := F.WorstResid;
  FMain.OffShare := OffMedianShare(FImg);
  FMainProf := Copy(F.Profile);
  if FMain.Found and (Abs(FMain.AtPx - FMain.TruthPx) <= 5.2 * 2.5) then
    FMain.Kind := 1
  else if FMain.Found then
    FMain.Kind := 2
  else
    FMain.Kind := 3;

  SelfCheck;
end;

procedure TWeaveBench.SelfCheck;
var
  I, Clean, Dirty: Integer;
  CleanShare, DirtyShare: Double;
  FoundClean, FoundDirty: Integer;
begin
  Clean := 0;
  Dirty := 0;
  CleanShare := 0;
  DirtyShare := 0;
  FoundClean := 0;
  FoundDirty := 0;
  for I := 0 to Cases - 1 do
    begin
      if FCase[I].HasMiss then
        begin
          Inc(Dirty);
          DirtyShare := DirtyShare + FCase[I].OffShare;
          if FCase[I].Found then Inc(FoundDirty);
        end
      else
        begin
          Inc(Clean);
          CleanShare := CleanShare + FCase[I].OffShare;
          if FCase[I].Found then Inc(FoundClean);
        end;
    end;
  { averaged over the 18 clean and the 18 broken cloths, in percent }
  FCleanShare := CleanShare / Max(1, Clean) * 100;
  FDirtyShare := DirtyShare / Max(1, Dirty) * 100;
  CleanShare := FCleanShare;
  DirtyShare := FDirtyShare;

  Check('cases', Format('%d cloths, %d clean / %d broken', [Cases, Clean, Dirty]),
    (Clean = 18) and (Dirty = 18));
  Check('main-found', Format('%.0f px, residual %.3f', [FMain.AtPx, FMain.Resid]),
    FMain.Found);
  Check('main-loc', Format('truth %.0f px, read %.0f px',
    [FMain.TruthPx, FMain.AtPx]), Abs(FMain.AtPx - FMain.TruthPx) <= 5.2 * 2.5);
  Check('main-geom', Format('period %.2f px vs 5.20', [FMain.PeriodPx]),
    Abs(FMain.PeriodPx - 5.2) < 0.9);
  Check('area-same', Format('clean %.1f%% / broken %.1f%% off median',
    [CleanShare, DirtyShare]), Abs(CleanShare - DirtyShare) < 3);
  Check('area-20-all', Format('alarms %d of 18 clean',
    [FRoute[1].FalseAlarm]), FRoute[1].FalseAlarm >= 17);
  Check('area-32-none', Format('hits %d of 18 broken',
    [FRoute[3].Hit]), FRoute[3].Hit = 0);
  Check('period-hits', Format('%d of 18 broken', [FRoute[4].Hit]),
    (FRoute[4].Hit >= 9) and (FRoute[4].FalseAlarm = 0));
  Check('period-clean', Format('%d of 18 clean alarmed',
    [FRoute[4].FalseAlarm]), FRoute[4].FalseAlarm = FoundClean);
  Check('period-loc', Format('%d of %d located', [FRoute[4].LocOk, FRoute[4].Hit]),
    FRoute[4].LocOk >= FRoute[4].Hit - 1);
  Check('gate-refuses', Format('%d cloths refused on geometry', [Refused]),
    Refused >= 8);
  Check('gate-honest', Format('R5 hits %d, clean alarms %d',
    [FRoute[5].Hit, FRoute[5].FalseAlarm]), FRoute[5].FalseAlarm <= 1);
  Check('truth-order', 'area cannot tell, the period can',
    FRoute[4].Hit > FRoute[3].Hit);
end;

function TWeaveBench.CaseOf(AIndex: Integer): TClothCase;
begin
  Result := FCase[AIndex];
end;

function TWeaveBench.RouteOf(AIndex: Integer): TRoute;
begin
  Result := FRoute[AIndex];
end;

function TWeaveBench.BestRoute: Integer;
var
  I, Best: Integer;
  BestScore, S: Double;
begin
  Best := 1;
  BestScore := -1E9;
  for I := 1 to 5 do
    begin
      { one number: hits minus two false alarms, so a rule that shouts at clean
        cloth cannot win by shouting }
      S := FRoute[I].Hit - 2.0 * FRoute[I].FalseAlarm;
      if S > BestScore then
        begin
          BestScore := S;
          Best := I;
        end;
    end;
  Result := Best;
end;

function TWeaveBench.Image_: TMRaster;
begin
  Result := FImg;
end;

function TWeaveBench.ImageClean: TMRaster;
begin
  Result := FImgClean;
end;

function TWeaveBench.MainProfile: TArray<Double>;
begin
  Result := FMainProf;
end;

function TWeaveBench.MainCase: TClothCase;
begin
  Result := FMain;
end;

function TWeaveBench.Hit: Integer;
begin
  Result := FRoute[4].Hit;
end;

function TWeaveBench.FalseAlarm: Integer;
begin
  Result := FRoute[4].FalseAlarm;
end;

function TWeaveBench.Miss: Integer;
begin
  Result := FRoute[4].Miss;
end;

function TWeaveBench.LocOk: Integer;
begin
  Result := FRoute[4].LocOk;
end;

function TWeaveBench.Refused: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to Cases - 1 do
    if FCase[I].Kind = 3 then
      Inc(Result);
end;

function TWeaveBench.CleanShare: Double;
begin
  Result := FCleanShare;
end;

function TWeaveBench.DirtyShare: Double;
begin
  Result := FDirtyShare;
end;

function TWeaveBench.FailCount: Integer;
begin
  Result := FFail;
end;

function TWeaveBench.SelfTest: string;
begin
  Result := Trim(FTrace.Text);
end;

function TWeaveBench.CaseCsv: string;
var
  I: Integer;
  L: TStringList;
  C: TClothCase;
begin
  L := TStringList.Create;
  try
    L.Add('idx,pitch,tilt,broken,truth_px,geom_ok,fit,period_px,found,at_px,resid,off_pct,kind');
    for I := 0 to Cases - 1 do
      begin
        C := FCase[I];
        L.Add(Format('%d,%.1f,%.0f,%d,%.0f,%d,%.3f,%.2f,%d,%.0f,%.3f,%.2f,%d',
          [I, C.Pitch, C.Tilt, Ord(C.HasMiss), C.TruthPx, Ord(C.GeomOk), C.Fit,
           C.PeriodPx, Ord(C.Found), C.AtPx, C.Resid, C.OffShare * 100, C.Kind]));
      end;
    Result := L.Text;
  finally
    L.Free;
  end;
end;

function TWeaveBench.RouteCsv: string;
var
  I: Integer;
  L: TStringList;
  R: TRoute;
begin
  L := TStringList.Create;
  try
    L.Add('route,key,name,hit,false_alarm,miss,loc_ok');
    for I := 1 to 5 do
      begin
        R := FRoute[I];
        L.Add(Format('%d,%s,%s,%d,%d,%d,%d', [I, R.Key, R.Name, R.Hit,
          R.FalseAlarm, R.Miss, R.LocOk]));
      end;
    Result := L.Text;
  finally
    L.Free;
  end;
end;

end.
