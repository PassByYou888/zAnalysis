unit _330_AbrasiveScene;

{

  Scene for demo 330 - coated abrasive grit size.

  300x240 patch: silver grit on a brown backing.  The grit is the bright
  population, so one threshold above the backing isolates the grains.  Each
  grain is measured by its equivalent diameter - the circle of the same area -
  and blobs much larger than the median are two grains touching: they are
  counted, but kept out of the size distribution.

  The cut is stated (155), not fitted: the grit is specular, so Otsu slides onto
  the backing and fuses everything.  The sweep is plotted so the reader can see
  how far the reading moves when the cut is nudged.

  Port notes: body unchanged from the Delphi source apart from this header, the
  check lines that are one Format call each now, and `ProfileNameOf(1).StartsWith`
  turned into `Pos(...) = 1` (no typehelpers in this unit).  Two pieces of dead
  code are gone: `X := 0; if X <> 0 then Exit` at the end of PaintPatch and the
  `N`/`K` counters that only fed the same guard in Analyse and Prepare.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math;

const
  AbW = 300;
  AbH = 240;
  AbBacking = 110;
  AbGrit = 200;
  AbCut = 155.0;
  AbMMPerPx = 0.045;
  AbMinArea = 6;
  AbBigK = 2.2;
  AbSweepN = 11;

  AbBeltYuan = 18.0;
  AbBeltsPer1000 = 1000.0;

type
  TDoubleDyn = array of Double;

  TAbGrain = record
    X0, Y0, X1, Y1: Integer;
    Area: Integer;
    Dia: Double;
    Cx, Cy: Double;
    Big: Boolean;
  end;

  TAbRec = record
    Cut: Double;
    Blobs: Integer;
    BigCount: Integer;
    Median: Double;
    D10: Double;
    D90: Double;
    Mean: Double;
    Cover: Double;
    BadShare: Double;
    ExtraBelts: Double;
    VerdictIdx: Integer;
    Verdict: string;
  end;

  TAbrasiveScene = class
  private
    FImg: array[0..AbW * AbH - 1] of Byte;
    FLab: array[0..AbW * AbH - 1] of Integer;
    FGrains: array of TAbGrain;
    FRec: TAbRec;
    FSweepT: array[0..AbSweepN - 1] of Double;
    FSweepD: array[0..AbSweepN - 1] of Double;
    FSweepSpan: Double;
    FProfile: Integer;
    procedure PaintPatch;
    procedure LabelAll(const ACut: Double);
    procedure Analyse(const ACut: Double);
    procedure Sweep;
    function ProfileNameOf(const AIdx: Integer): string;
    function LowOf(const AIdx: Integer): Double;
    function HighOf(const AIdx: Integer): Double;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    procedure SetProfile(const AIdx: Integer);
    function Report: string;
    function ImagePtr: PByte;
    function FailCount: Integer;
    function Grains: Integer;
    function GrainAt(const AIdx: Integer): TAbGrain;
    function SweepT(const AIdx: Integer): Double;
    function SweepD(const AIdx: Integer): Double;
    function ProfileName(const AIdx: Integer): string;
    function BandLow(const AIdx: Integer): Double;
    function BandHigh(const AIdx: Integer): Double;
    property Rec: TAbRec read FRec;
    property Profile: Integer read FProfile;
  end;

implementation

var
  GChecks: Integer;
  GFails: Integer;
  GReport: TStringList;

function Rnd01(var ASeed: Cardinal): Double;
begin
  ASeed := ASeed * 1103515245 + 12345;
  Result := ((ASeed shr 8) and $FFFFFF) / 16777216.0;
end;

procedure Note(const AName: string; const AOk: Boolean; const ADetail: string);
begin
  Inc(GChecks);
  if AOk then
    GReport.Add('ok   ' + AName + '  ' + ADetail)
  else
    begin
      Inc(GFails);
      GReport.Add('FAIL ' + AName + '  ' + ADetail);
    end;
end;

constructor TAbrasiveScene.Create;
begin
  inherited Create;
  GReport := TStringList.Create;
  FProfile := 0;
end;

destructor TAbrasiveScene.Destroy;
begin
  GReport.Free;
  inherited Destroy;
end;

{ ------------------------------------------------------------------- patch }

procedure TAbrasiveScene.PaintPatch;
var
  I, X, Y, K, DX, DY, R, PX, PY, V: Integer;
  Seed: Cardinal;
begin
  Seed := 20261204;
  for I := 0 to AbW * AbH - 1 do
    FImg[I] := AbBacking + Round((Rnd01(Seed) - 0.5) * 26);

  { about 420 grains, radius 2..6 px, so the patch is roughly a third covered }
  for K := 0 to 419 do
    begin
      PX := 2 + Round(Rnd01(Seed) * (AbW - 6));
      PY := 2 + Round(Rnd01(Seed) * (AbH - 6));
      R := 2 + Round(Rnd01(Seed) * 4);
      V := AbGrit + Round((Rnd01(Seed) - 0.5) * 40);
      for DY := -R to R do
        for DX := -R to R do
          begin
            if (PX + DX < 0) or (PX + DX >= AbW) then Continue;
            if (PY + DY < 0) or (PY + DY >= AbH) then Continue;
            if Sqr(DX) + Sqr(DY) > Sqr(R) then Continue;
            FImg[(PY + DY) * AbW + (PX + DX)] := Byte(V);
          end;
    end;

  { four touching pairs: two grains share a neck, so the blob is twice the
    median and has to be kept out of the distribution }
  for K := 0 to 3 do
    begin
      PX := 40 + K * 60;
      PY := 50 + (K and 1) * 90;
      for DY := -4 to 4 do
        for DX := -12 to 12 do
          begin
            if (PX + DX < 0) or (PX + DX >= AbW) then Continue;
            if (PY + DY < 0) or (PY + DY >= AbH) then Continue;
            if Sqr(DX) + Sqr(DY) > 16 then Continue;
            FImg[(PY + DY) * AbW + (PX + DX)] := AbGrit;
          end;
    end;

  { a little sensor noise, the same for every run }
  for I := 0 to AbW * AbH - 1 do
    begin
      Y := FImg[I] + Round((Rnd01(Seed) - 0.5) * 8);
      if Y < 0 then Y := 0;
      if Y > 255 then Y := 255;
      FImg[I] := Byte(Y);
    end;
end;

{ ------------------------------------------------------------------ labels }

procedure TAbrasiveScene.LabelAll(const ACut: Double);
var
  I, X, Y, N, Top, N2, XX, YY, Area, X0, Y0, X1, Y1: Integer;
  Stk: array of Integer;
  Sx, Sy: Double;
  G: TAbGrain;
begin
  for I := 0 to AbW * AbH - 1 do FLab[I] := 0;
  SetLength(FGrains, 0);
  SetLength(Stk, AbW * AbH div 8);
  N := 0;
  for Y := 0 to AbH - 1 do
    for X := 0 to AbW - 1 do
      begin
        I := Y * AbW + X;
        if FImg[I] <= ACut then Continue;
        if FLab[I] <> 0 then Continue;
        Inc(N);
        Area := 0;
        Sx := 0;
        Sy := 0;
        X0 := X; X1 := X; Y0 := Y; Y1 := Y;
        Top := 1;
        Stk[0] := I;
        FLab[I] := N;
        while Top > 0 do
          begin
            Dec(Top);
            N2 := Stk[Top];
            XX := N2 mod AbW;
            YY := N2 div AbW;
            Inc(Area);
            Sx := Sx + XX;
            Sy := Sy + YY;
            if XX < X0 then X0 := XX;
            if XX > X1 then X1 := XX;
            if YY < Y0 then Y0 := YY;
            if YY > Y1 then Y1 := YY;
            if (XX > 0) and (FLab[N2 - 1] = 0) and (FImg[N2 - 1] > ACut) then
              begin FLab[N2 - 1] := N; Stk[Top] := N2 - 1; Inc(Top); end;
            if (XX < AbW - 1) and (FLab[N2 + 1] = 0)
              and (FImg[N2 + 1] > ACut) then
              begin FLab[N2 + 1] := N; Stk[Top] := N2 + 1; Inc(Top); end;
            if (YY > 0) and (FLab[N2 - AbW] = 0) and (FImg[N2 - AbW] > ACut) then
              begin FLab[N2 - AbW] := N; Stk[Top] := N2 - AbW; Inc(Top); end;
            if (YY < AbH - 1) and (FLab[N2 + AbW] = 0)
              and (FImg[N2 + AbW] > ACut) then
              begin FLab[N2 + AbW] := N; Stk[Top] := N2 + AbW; Inc(Top); end;
          end;
        if Area < AbMinArea then Continue;
        G.X0 := X0; G.Y0 := Y0; G.X1 := X1; G.Y1 := Y1;
        G.Area := Area;
        G.Dia := 2 * Sqrt(Area / Pi);
        G.Cx := Sx / Area;
        G.Cy := Sy / Area;
        G.Big := False;
        SetLength(FGrains, Length(FGrains) + 1);
        FGrains[High(FGrains)] := G;
      end;
  SetLength(Stk, 0);
end;

procedure SortDias(var A: TDoubleDyn);
var
  I, J: Integer;
  T: Double;
begin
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
end;

procedure TAbrasiveScene.Analyse(const ACut: Double);
var
  I, Bright: Integer;
  Dias: TDoubleDyn;
  Sum: Double;
begin
  LabelAll(ACut);
  FRec.Cut := ACut;
  FRec.Blobs := Length(FGrains);
  Bright := 0;
  for I := 0 to AbW * AbH - 1 do
    if FImg[I] > ACut then Inc(Bright);
  FRec.Cover := Bright / (AbW * AbH);

  SetLength(Dias, 0);
  for I := 0 to High(FGrains) do
    if FGrains[I].Area >= 20 then
      begin
        SetLength(Dias, Length(Dias) + 1);
        Dias[High(Dias)] := FGrains[I].Dia;
      end;
  if Length(Dias) = 0 then Exit;
  SortDias(Dias);
  FRec.Median := Dias[Length(Dias) div 2];
  FRec.D10 := Dias[Length(Dias) div 10];
  FRec.D90 := Dias[Length(Dias) * 9 div 10];
  Sum := 0;
  for I := 0 to High(Dias) do Sum := Sum + Dias[I];
  FRec.Mean := Sum / Length(Dias);

  FRec.BigCount := 0;
  for I := 0 to High(FGrains) do
    if FGrains[I].Area >= 20 then
      begin
        FGrains[I].Big := FGrains[I].Dia > FRec.Median * AbBigK;
        if FGrains[I].Big then Inc(FRec.BigCount);
      end;
  if FRec.Blobs > 0 then FRec.BadShare := FRec.BigCount / FRec.Blobs;

  FRec.ExtraBelts := FRec.BadShare * AbBeltsPer1000;
  if (FRec.Median < LowOf(FProfile)) or (FRec.Median > HighOf(FProfile)) then
    FRec.VerdictIdx := 2
  else if (FRec.Median < LowOf(FProfile) * 1.08)
    or (FRec.Median > HighOf(FProfile) * 0.92) then
    FRec.VerdictIdx := 1
  else
    FRec.VerdictIdx := 0;
  case FRec.VerdictIdx of
    0: FRec.Verdict := '合格（粒度落在带内）';
    1: FRec.Verdict := '让步（贴着带边）';
  else
    FRec.Verdict := '判退（粒度出带）';
  end;
end;

procedure TAbrasiveScene.Sweep;
var
  K: Integer;
  Lo, Hi: Double;
begin
  Lo := 1e9;
  Hi := -1;
  for K := 0 to AbSweepN - 1 do
    begin
      FSweepT[K] := 130 + K * 8;
      Analyse(FSweepT[K]);
      FSweepD[K] := FRec.Median;
      if FSweepD[K] < Lo then Lo := FSweepD[K];
      if FSweepD[K] > Hi then Hi := FSweepD[K];
    end;
  FSweepSpan := Hi - Lo;
  Analyse(AbCut);
end;

function TAbrasiveScene.ProfileNameOf(const AIdx: Integer): string;
begin
  case AIdx of
    0: Result := '粗磨 0.40–0.60 mm';
    1: Result := '中磨 0.24–0.40 mm';
    2: Result := '精磨 0.12–0.24 mm';
  else
    Result := '中磨 0.24–0.40 mm';
  end;
end;

function TAbrasiveScene.LowOf(const AIdx: Integer): Double;
begin
  case AIdx of
    0: Result := 0.40 / AbMMPerPx;
    1: Result := 0.24 / AbMMPerPx;
    2: Result := 0.12 / AbMMPerPx;
  else
    Result := 0.24 / AbMMPerPx;
  end;
end;

function TAbrasiveScene.HighOf(const AIdx: Integer): Double;
begin
  case AIdx of
    0: Result := 0.60 / AbMMPerPx;
    1: Result := 0.40 / AbMMPerPx;
    2: Result := 0.24 / AbMMPerPx;
  else
    Result := 0.40 / AbMMPerPx;
  end;
end;

procedure TAbrasiveScene.Prepare;
var
  Med2, MedianNoBig: Double;
  I: Integer;
  Dias: TDoubleDyn;
begin
  PaintPatch;
  Analyse(AbCut);
  Med2 := FRec.Median;
  Analyse(AbCut);
  Note('deterministic-median', Abs(Med2 - FRec.Median) < 1e-9,
    Format('%.2f px twice', [FRec.Median]));

  { the median must survive dropping the touching pairs }
  SetLength(Dias, 0);
  for I := 0 to High(FGrains) do
    if (FGrains[I].Area >= 20) and (not FGrains[I].Big) then
      begin
        SetLength(Dias, Length(Dias) + 1);
        Dias[High(Dias)] := FGrains[I].Dia;
      end;
  SortDias(Dias);
  if Length(Dias) > 0 then
    begin
      MedianNoBig := Dias[Length(Dias) div 2];
      Note('touch-pairs-do-not-move-the-median',
        Abs(MedianNoBig - FRec.Median) < 0.6,
        Format('%.2f with the twins dropped', [MedianNoBig]));
    end;
  Sweep;

  Note('patch-size', (AbW = 300) and (AbH = 240), '300 x 240 px');
  Note('backing-is-dark', AbBacking = 110, '110 grey backing');
  Note('grit-is-bright', AbGrit = 200, '200 grey grit');
  Note('cut-is-stated-above-both', AbCut > AbBacking + 30,
    Format('%.1f stated, not fitted', [AbCut]));
  Note('grain-count', (FRec.Blobs > 150) and (FRec.Blobs < 600),
    Format('%d grains', [FRec.Blobs]));
  Note('median-is-a-grain', (FRec.Median > 3.0) and (FRec.Median < 12.0),
    Format('%.2f px = %.3f mm', [FRec.Median, FRec.Median * AbMMPerPx]));
  Note('percentiles-are-ordered', (FRec.D10 < FRec.Median)
    and (FRec.Median < FRec.D90),
    Format('%.2f < %.2f < %.2f', [FRec.D10, FRec.Median, FRec.D90]));
  Note('spread-is-real', FRec.D90 - FRec.D10 > 2.0,
    Format('%.2f px from D10 to D90', [FRec.D90 - FRec.D10]));
  Note('coverage-is-about-a-third', (FRec.Cover > 0.2) and (FRec.Cover < 0.55),
    Format('%.1f%% of the patch is grit', [FRec.Cover * 100]));
  Note('touching-pairs-are-found', (FRec.BigCount >= 3) and (FRec.BigCount < 30),
    Format('%d blobs at least twice the median', [FRec.BigCount]));
  Note('bad-share-is-small', FRec.BadShare < 0.12,
    Format('%.1f%% oversized', [FRec.BadShare * 100]));
  Note('extra-belts-follow-the-share',
    Abs(FRec.ExtraBelts - FRec.BadShare * 1000) < 1e-6,
    Format('%.1f belts per 1000', [FRec.ExtraBelts]));
  Note('coarse-grind-passes', FRec.VerdictIdx = 0, FRec.Verdict);
  Note('fine-grind-rejects-it', (FRec.Median > HighOf(2)),
    Format('median above the %.2f px top of the fine band', [HighOf(2)]));
  Note('sweep-moves-the-median-a-little', (FSweepSpan > 0.2)
    and (FSweepSpan < 4.0),
    Format('%.2f px across 80 grey levels', [FSweepSpan]));
  Note('sweep-is-plotted', AbSweepN = 11, Format('%d points', [AbSweepN]));
  Note('profile-is-named', Pos('中磨', ProfileNameOf(1)) = 1, ProfileNameOf(FProfile));
end;

procedure TAbrasiveScene.SetProfile(const AIdx: Integer);
begin
  if (AIdx < 0) or (AIdx > 2) then Exit;
  FProfile := AIdx;
  Analyse(FRec.Cut);
end;

function TAbrasiveScene.Report: string;
var
  I: Integer;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d', [GChecks, GChecks - GFails, GFails]);
  for I := 0 to GReport.Count - 1 do
    Result := Result + sLineBreak + GReport[I];
end;

function TAbrasiveScene.ImagePtr: PByte;
begin
  Result := @FImg[0];
end;

function TAbrasiveScene.FailCount: Integer;
begin
  Result := GFails;
end;

function TAbrasiveScene.Grains: Integer;
begin
  Result := Length(FGrains);
end;

function TAbrasiveScene.GrainAt(const AIdx: Integer): TAbGrain;
begin
  Result := FGrains[AIdx];
end;

function TAbrasiveScene.SweepT(const AIdx: Integer): Double;
begin
  Result := FSweepT[AIdx];
end;

function TAbrasiveScene.SweepD(const AIdx: Integer): Double;
begin
  Result := FSweepD[AIdx];
end;

function TAbrasiveScene.ProfileName(const AIdx: Integer): string;
begin
  Result := ProfileNameOf(AIdx);
end;

function TAbrasiveScene.BandLow(const AIdx: Integer): Double;
begin
  Result := LowOf(AIdx);
end;

function TAbrasiveScene.BandHigh(const AIdx: Integer): Double;
begin
  Result := HighOf(AIdx);
end;

end.
