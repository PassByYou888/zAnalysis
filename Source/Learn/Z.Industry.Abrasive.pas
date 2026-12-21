{ Coated abrasive: grit size distribution and planting density from one macro
  photograph.

  The grains are the bright specks, the backing is the dark valley between them,
  so one threshold on brightness gives the grit. Each grain is measured by area:
  the equivalent diameter is 2*sqrt(area/pi).

  What the trade argues about: the grade on the sleeve is a nominal size, and a
  single oversize grain left in the coating scratches a polished face. A sheet
  can pass "P120" on average and still be rejected for one splinter, because the
  customer sees the scratch, not the average. So the count of oversize grains is
  reported next to the mean, and it is the number that gets a batch returned.

  Pixels first. The micrometre column needs a scale in the frame; the demo states
  its assumption once. }

unit Z.Industry.Abrasive;


{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Industry.Inspect, Z.Industry.RebarEnds;

type
  TAbVec = array of Double;

  TAbGrain = record
    AreaPx: Double;
    Cx, Cy: Double;
    DiaPx: Double;         { equivalent diameter, 2*sqrt(area/pi) }
    Fill: Double;
    Oversize: Boolean;     { longer than AbOversize x the median }
  end;

  TAbGrit = record
    Width, Height: Integer;
    Threshold: Double;
    Grains: Integer;
    MedianDiaPx: Double;
    MeanDiaPx: Double;
    CvDia: Double;
    Coverage: Double;       { share of the frame covered by grit }
    OversizeCount: Integer;
    OversizeShare: Double;
    ClusterCount: Integer;    { blobs that are two or more grains stuck together }
    ClusterShare: Double;
    DensityPerCm2: Double;  { needs the stated scale }
    MedianDiaUm: Double;
    GradeText: string;      { nearest FEPA P grade }
    NominalUm: Double;
    Marks: array of TAbGrain;   { per grain, for the picture }
    Valid: Boolean;
    Message: string;
  end;

const
  { the grit is brighter than the backing }
  AbThrDefault = 0.62;
  { specks below this are dust and glare, not a grain }
  AbMinAreaPx = 40.0;
  { a grain this much longer than the median is the one that scratches }
  AbOversize = 1.90;
  { a blob this much larger in diameter than the median is two grains touching:
    a pair doubles the area, which is 1.41 times the diameter, so 1.48 is the
    cut where a pair is a pair and a big single grain still is a grain }
  AbCluster = 1.48;
  { scale assumed for the micrometre column and the density column }
  AbMmPerPx = 0.020;
  { declared model: one percent of oversize grit costs this many square metres
    of rework per thousand square metres of finished face }
  AbReworkM2PerPct = 6.0;
  AbReworkYuanPerM2 = 18.0;
  { nominal grit coverage of a good belt, and what one square metre of board
    is charged for the belt that sanded it }
  AbNominalCover = 0.25;
  AbBeltYuanPerM2 = 6.0;

{ one byte per pixel, header "G8 <w> <h>" then the samples }
function AbLoad(const FileName: string; out W, H: Integer): TInImage;
{ bright grain on a dark backing, closed once so a grain's dark facets do not
  split it into pieces }
function AbMaskOf(const Img: TInImage; const Thr: Double): TInImage;
function AbGritOf(const Img: TInImage; const Thr: Double): TAbGrit;
{ nearest FEPA P grade for a median grain size, micrometres }
function AbGradeOf(const DiaUm: Double): string;
function AbNominalUm(const Grade: string): Double;
function AbVerdict(const Grit: TAbGrit): string;
function AbMedian(const V: array of Double): Double;
function AbPercentile(const V: array of Double; const P: Double): Double;
{ yuan of rework a thousand square metres carries at this oversize share }
function AbReworkPer1000(const Grit: TAbGrit): Double;
function AbBeltCostPer1000M2(const Grit: TAbGrit; const BeltYuanPerM2: Double): Double;

implementation

function AbLoad(const FileName: string; out W, H: Integer): TInImage;
begin
  Result := ReLoadGray8(FileName, W, H);
end;

function AbMaskOf(const Img: TInImage; const Thr: Double): TInImage;
var
  X, Y: Integer;
begin
  Result := InImageMake(Img.Width, Img.Height);
  if not Img.Valid then
    Exit;
  for Y := 0 to Img.Height - 1 do
    for X := 0 to Img.Width - 1 do
      if Img.Data[Y * Img.Width + X] > Thr then
        Result.Data[Y * Img.Width + X] := 1
      else
        Result.Data[Y * Img.Width + X] := 0;
end;

function AbMedian(const V: array of Double): Double;
begin
  Result := AbPercentile(V, 0.5);
end;

function AbPercentile(const V: array of Double; const P: Double): Double;
var
  Buf: TAbVec;
  I, J: Integer;
  T, PP: Double;
begin
  Result := 0;
  if Length(V) = 0 then
    Exit;
  SetLength(Buf, Length(V));
  for I := 0 to High(V) do
    Buf[I] := V[I];
  for I := 0 to High(Buf) - 1 do
    for J := I + 1 to High(Buf) do
      if Buf[J] < Buf[I] then
        begin
          T := Buf[I];
          Buf[I] := Buf[J];
          Buf[J] := T;
        end;
  PP := P;
  if PP < 0 then
    PP := 0;
  if PP > 1 then
    PP := 1;
  Result := Buf[Round((Length(Buf) - 1) * PP)];
end;

function AbGradeOf(const DiaUm: Double): string;
const
  { FEPA P grades: designation, nominal aperture in micrometres }
  GradeNames: array[0..9] of string = ('P24', 'P30', 'P36', 'P40', 'P50', 'P60',
    'P80', 'P100', 'P120', 'P150');
  GradeUm: array[0..9] of Double = (764, 642, 538, 425, 336, 269, 201, 162, 125, 100);
var
  I, Best: Integer;
  Diff, BestDiff: Double;
begin
  Best := 0;
  BestDiff := 1e9;
  for I := 0 to 9 do
    begin
      Diff := Abs(Ln(DiaUm) - Ln(GradeUm[I]));
      if Diff < BestDiff then
        begin
          BestDiff := Diff;
          Best := I;
        end;
    end;
  Result := GradeNames[Best];
end;

function AbNominalUm(const Grade: string): Double;
const
  GradeNames: array[0..9] of string = ('P24', 'P30', 'P36', 'P40', 'P50', 'P60',
    'P80', 'P100', 'P120', 'P150');
  GradeUm: array[0..9] of Double = (764, 642, 538, 425, 336, 269, 201, 162, 125, 100);
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to 9 do
    if SameText(Grade, GradeNames[I]) then
      Result := GradeUm[I];
end;

function AbGritOf(const Img: TInImage; const Thr: Double): TAbGrit;
var
  M: TInImage;
  Blobs: TEndBlobs;
  Dias, Single: TAbVec;
  I, X, Y: Integer;
  Sum, SumSq, Cover, Md: Double;
begin
  Result := Default(TAbGrit);
  { no auto Otsu here: the grit is specular, so the glossy cores drag the
    histogram's dark class upward and Otsu drops to 0.46, which fuses every
    grain into one plateau. The cut has to be stated, and the demo shows the
    sweep so the reader sees how far it can move }
  if Thr <= 0 then
    Result.Threshold := AbThrDefault
  else
    Result.Threshold := Thr;
  Result.Width := Img.Width;
  Result.Height := Img.Height;
  Result.Valid := False;
  if not Img.Valid then
    begin
      Result.Message := 'empty frame';
      Exit;
    end;

  M := AbMaskOf(Img, Result.Threshold);
  try
    M := ReClose(M, 1);
    { one erosion splits the grains that the close glued together; the area is
      small enough that a grain two pixels narrower still counts }
    M := ReErode(M, 1);
    Blobs := ReBlobsOf(M);
    SetLength(Dias, 0);
    Cover := 0;
    for Y := 0 to Img.Height - 1 do
      for X := 0 to Img.Width - 1 do
        if M.Data[Y * Img.Width + X] = 1 then
          Cover := Cover + 1;
    Result.Coverage := Cover / (Img.Width * Img.Height);

    for I := 0 to High(Blobs) do
      if Blobs[I].AreaPx >= AbMinAreaPx then
        begin
          SetLength(Dias, Length(Dias) + 1);
          Dias[High(Dias)] := 2 * Sqrt(Blobs[I].AreaPx / Pi);
          SetLength(Result.Marks, Length(Result.Marks) + 1);
          Result.Marks[High(Result.Marks)].AreaPx := Blobs[I].AreaPx;
          Result.Marks[High(Result.Marks)].Cx := Blobs[I].CX;
          Result.Marks[High(Result.Marks)].Cy := Blobs[I].CY;
          Result.Marks[High(Result.Marks)].DiaPx := Dias[High(Dias)];
        end;
    Result.Grains := Length(Dias);
    if Result.Grains < 8 then
      begin
        Result.Message := 'too few grains resolved at this magnification';
        Exit;
      end;

    { Two grains that touch become one blob, and the reported diameter is then
      the pair rather than either grain. Such a blob is counted and kept out of
      the size distribution: a merged pair must not widen the spread of the
      single grains, and it must not be reported as a splinter either. The cost
      is stated: a single grain a little larger than this cut is called a pair. }
    Md := AbMedian(Dias);
    SetLength(Single, 0);
    for I := 0 to High(Dias) do
      if Dias[I] > AbCluster * Md then
        Inc(Result.ClusterCount)
      else
        begin
          SetLength(Single, Length(Single) + 1);
          Single[High(Single)] := Dias[I];
        end;
    if Length(Single) < 8 then
      begin
        Result.Message := 'grain count too low once clusters are set aside';
        Exit;
      end;
    Result.ClusterShare := Result.ClusterCount / Result.Grains * 100;

    Sum := 0;
    SumSq := 0;
    for I := 0 to High(Single) do
      begin
        Sum := Sum + Single[I];
        SumSq := SumSq + Sqr(Single[I]);
      end;
    Result.MeanDiaPx := Sum / Length(Single);
    Result.MedianDiaPx := AbMedian(Single);
    if Result.MeanDiaPx > 0 then
      Result.CvDia := Sqrt(Max(0, SumSq / Length(Single) - Sqr(Result.MeanDiaPx)))
        / Result.MeanDiaPx;
    Md := Result.MedianDiaPx;
    for I := 0 to High(Single) do
      if Single[I] > AbOversize * Md then
        Result.OversizeCount := Result.OversizeCount + 1;
    Result.OversizeShare := Result.OversizeCount / Length(Single) * 100;
    Result.MedianDiaUm := Result.MedianDiaPx * AbMmPerPx * 1000;
    Result.GradeText := AbGradeOf(Result.MedianDiaUm);
    Result.NominalUm := AbNominalUm(Result.GradeText);
    Result.DensityPerCm2 := Result.Grains / (Img.Width * Img.Height
      * Sqr(AbMmPerPx) / 100);
    Result.Valid := True;
    Result.Message := 'ok';
  finally
    M := Default(TInImage);
  end;
end;

function AbVerdict(const Grit: TAbGrit): string;
begin
  if not Grit.Valid then
    begin
      Result := '粒度没读到：放大倍数不足或光斑过曝';
      Exit;
    end;
  if Grit.OversizeShare >= 3.0 then
    Result := '有超粗颗粒（精磨面会被划出单条深痕）'
  else if Grit.Coverage < 0.25 then
    Result := '植砂偏稀（磨削效率低、寿命短）'
  else if Grit.CvDia > 0.45 then
    Result := '粒径分布过宽（同一标号里粗细并存）'
  else
    Result := '粒度均匀';
end;

function AbReworkPer1000(const Grit: TAbGrit): Double;
begin
  Result := Grit.OversizeShare * AbReworkM2PerPct * AbReworkYuanPerM2;
end;

function AbBeltCostPer1000M2(const Grit: TAbGrit; const BeltYuanPerM2: Double): Double;
begin
  { declared model: a belt lasts as long as the grit it carries, so the cost of
    belt per square metre of board moves inversely with the covered share.
    Sparse grit = fewer cutting points = the same belt does less work }
  Result := 0;
  if (not Grit.Valid) or (Grit.Coverage <= 0) then
    Exit;
  Result := BeltYuanPerM2 * (AbNominalCover / Grit.Coverage) * 1000;
end;

end.











