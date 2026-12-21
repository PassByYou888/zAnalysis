unit Z.Industry.PhotoAudit;

{

  PhotoAudit - one reading core for three photograph audits.

  The three demos 371/372/373 all take real photographs, cut them into
  horizontal bands and decide, column by column, whether that column is in the
  good state (a parked car, unrusted steel, a crop seedling).  Only the cue
  that decides "good" changes:

    pmParking  good = a car      -> edge energy wins, colour is the trap
                                    (most cars are white or silver)
    pmRust     good = clean bar  -> rust chroma wins, texture is the trap
                                    (ribbed steel is textured rusty or not)
    pmCrop     good = a seedling -> green dominance wins, brightness is the trap
                                    (dry bare soil is the brightest thing in the
                                    frame, and it is exactly what is missing)

  Five routes per mode, the same shape as the 370 shelf demo:

    R1  the plain fixed threshold on the mode's own cue
    R2  the plausible but wrong cue (kept as the trap)
    R3  Otsu cut on the composed score, per band
    R4  band median + 0.6 MAD
    R5  vote: R1 says good, or both adaptive cuts say good

  A band is a horizontal strip of the photograph; the demo maps bands back to
  pixels, so the pages can draw the same overlay for any mode.

}

{$H+}
{ Because this unit uses TArray<..> in plain type positions, it needs delphi
  mode on fpc: without it the compiler demands 'specialize' at every use. }
{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.MemoryRaster, Z.DrawEngine;

const
  RsPhotos = 6;
  RsMaxBands = 10;
  RsAnalysisWidth = 448;
  RsDilate = 3;
  RsBandsPerPhoto = 5;
  RsMaxRoutes = 6;

type
  TRsMode = (pmParking, pmRust, pmCrop, pmContainer, pmPothole, pmNet,
    pmMold, pmSoiling, pmBare, pmPeel, pmCure, pmWeed, pmMud, pmHoney,
    pmMoss, pmPond, pmOil, pmStreak,
    pmBoard, pmRug, pmGrease, pmDoodle, pmWhite,
    pmLumber, pmAlgae, pmLeaf, pmMudCoat, pmCloth,
    pmTurf, pmLitter, pmCeiling, pmSnow, pmFoxing,
    pmBallast, pmTread, pmMarking, pmBlade, pmRubber,
    pmGrain, pmFinDust, pmEfflor);

  { Photo quality gate.  Real inspection folders are a mix of dark, soft,
    crooked and well-lit frames, and a threshold read on a blurred frame is a
    number with no meaning.  Every frame is therefore tagged before any route
    runs; a rejected frame is reported, not silently scored. }
  TQc = (qcOk, qcDark, qcSoft, qcTiny);

  TGapSpan = record
    A, B: Integer;
  end;

  TRsPhotoInfo = record
    Key: string;
    FileName: string;
    Title: string;
    GapGrade: Integer;
    RowMargin: Double;
  end;

  TRsPhotoInfoArray = array of TRsPhotoInfo;

  TRsPhoto = record
    Ok: Boolean;
    QC: TQc;
    QCNote: string;
    Key: string;
    Title: string;
    GapGrade: Integer;
    RowMargin: Double;
    Width, Height: Integer;
    AnaW, AnaStep: Integer;
    Bands: Integer;
    BandTop: array [0 .. RsMaxBands - 1] of Integer;
    BandBot: array [0 .. RsMaxBands - 1] of Integer;
    Fill: array [1 .. RsMaxRoutes] of array [0 .. RsMaxBands - 1] of Double;
    GapN: array [0 .. RsMaxBands - 1] of Integer;
    GapSeg: array [0 .. RsMaxBands - 1, 0 .. 2] of TGapSpan;
  end;

  TRsData = record
    Photos: array [0 .. RsPhotos - 1] of TRsPhoto;
    Rasters: array [0 .. RsPhotos - 1] of TMRaster;
    Routes: Integer;
    Summary: string;
  end;

  TRsFit = record
    Score: Double;
    GapMae: Double;
    GradeMae: Double;
    WorstHit: Double;
    CostRel: Double;
    ReviewPhotos: Integer;
    LostTrue: Double;
    LostPred: Double;
    Rows: Integer;
    FillMean: Double;
    OverCalls: Integer;
    UnderCalls: Integer;
    Ms: Integer;
  end;

procedure CoreMakeData(out D: TRsData; const BaseDir: string; const Mode: TRsMode;
  const Info: array of TRsPhotoInfo);
procedure RsFreeData(var D: TRsData);
function RsMakeFit(const D: TRsData; const Route: Integer): TRsFit;
function RsRouteName(const Route: Integer): string;
function RsRouteTag(const Route: Integer): string;
function RsGapOf(const P: TRsPhoto; const Route: Integer): Double;
function RsWorstBand(const D: TRsData; const Route, Photo: Integer): Integer;
function RsGrade(gap: Double): Integer;
function RsAnchor(grade: Integer): Double;
function RsMode: TRsMode;
function RsRouteCountFor(const Mode: TRsMode): Integer;

implementation

var
  GMode: TRsMode = pmParking;

function RsRouteName(const Route: Integer): string;
begin
  case GMode of
    pmParking:
      case Route of
        1: Result := 'R1 固定边缘';
        2: Result := 'R2 固定车色';
        3: Result := 'R3 逐带 Otsu';
        4: Result := 'R4 稳健切分';
      else
        Result := 'R5 合议';
      end;
    pmRust:
      case Route of
        1: Result := 'R1 锈色阈值';
        2: Result := 'R2 固定纹理';
        3: Result := 'R3 逐带 Otsu';
        4: Result := 'R4 稳健切分';
      else
        Result := 'R5 合议';
      end;
    pmCrop:
      case Route of
        1: Result := 'R1 绿度阈值';
        2: Result := 'R2 固定亮度';
        3: Result := 'R3 逐带 Otsu';
        4: Result := 'R4 稳健切分';
      else
        Result := 'R5 合议';
      end;
    pmContainer:
      case Route of
        1: Result := 'R1 箱体色';
        2: Result := 'R2 固定亮度';
        3: Result := 'R3 逐排 Otsu';
        4: Result := 'R4 稳健切分';
      else
        Result := 'R5 合议';
      end;
    pmPothole:
      case Route of
        1: Result := 'R1 路面灰度';
        2: Result := 'R2 固定亮度';
        3: Result := 'R3 逐带 Otsu';
        4: Result := 'R4 稳健切分';
      else
        Result := 'R5 合议';
      end;
    pmNet:
      case Route of
        1: Result := 'R1 绿网覆盖';
        2: Result := 'R2 固定亮度';
        3: Result := 'R3 逐带 Otsu';
        4: Result := 'R4 稳健切分';
      else
        Result := 'R5 合议';
      end;
    pmMold:
      case Route of
        1: Result := 'R1 暗斑阈值';
      else
        Result := 'R2 逐带 Otsu';
      end;
    pmSoiling:
      case Route of
        1: Result := 'R1 低彩积灰';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 合议';
      end;
    pmBare:
      case Route of
        1: Result := 'R1 土色阈值';
        2: Result := 'R2 固定亮度';
        3: Result := 'R3 逐带 Otsu';
      else
        Result := 'R4 合议';
      end;
    pmPeel:
      case Route of
        1: Result := 'R1 色差离群';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmCure:
      case Route of
        1: Result := 'R1 覆盖色';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmWeed:
      case Route of
        1: Result := 'R1 绿度阈值';
      else
        Result := 'R2 逐带 Otsu';
      end;
    pmMud:
      case Route of
        1: Result := 'R1 泥色阈值';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmHoney:
      case Route of
        1: Result := 'R1 暗坑阈值';
      else
        Result := 'R2 逐带 Otsu';
      end;
    pmMoss:
      case Route of
        1: Result := 'R1 暗绿苔面';
      else
        Result := 'R2 逐带 Otsu';
      end;
    pmPond:
      case Route of
        1: Result := 'R1 水面平滑';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmOil:
      case Route of
        1: Result := 'R1 暗油阈值';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmStreak:
      case Route of
        1: Result := 'R1 整列暗痕';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmBoard:
      case Route of
        1: Result := 'R1 白粉笔痕';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmRug:
      case Route of
        1: Result := 'R1 暗渍对比';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmGrease:
      case Route of
        1: Result := 'R1 油膜暖暗';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmDoodle:
      case Route of
        1: Result := 'R1 彩度阈值';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmWhite:
      case Route of
        1: Result := 'R1 墨迹暗痕';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmLumber:
      case Route of
        1: Result := 'R1 蓝变冷色';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmAlgae:
      case Route of
        1: Result := 'R1 绿度覆盖';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmLeaf:
      case Route of
        1: Result := 'R1 褐斑彩度';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmMudCoat:
      case Route of
        1: Result := 'R1 泥色暖斑';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmCloth:
      case Route of
        1: Result := 'R1 霉斑暗点';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmTurf:
      case Route of
        1: Result := 'R1 枯黄转暖';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmLitter:
      case Route of
        1: Result := 'R1 落叶彩度';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmCeiling:
      case Route of
        1: Result := 'R1 水渍暖晕';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmSnow:
      case Route of
        1: Result := 'R1 雪白高亮';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmFoxing:
      case Route of
        1: Result := 'R1 霉斑暗斑';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmBallast:
      case Route of
        1: Result := 'R1 道砟中性';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmTread:
      case Route of
        1: Result := 'R1 沟槽暗部';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmMarking:
      case Route of
        1: Result := 'R1 白漆高亮';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmBlade:
      case Route of
        1: Result := 'R1 点蚀粗糙';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmRubber:
      case Route of
        1: Result := 'R1 橡胶压暗';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmGrain:
      case Route of
        1: Result := 'R1 霉菌偏绿';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmFinDust:
      case Route of
        1: Result := 'R1 翅片纹理';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
    pmEfflor:
      case Route of
        1: Result := 'R1 白华高亮';
        2: Result := 'R2 固定亮度';
      else
        Result := 'R3 逐带 Otsu';
      end;
  else
    case Route of
      1: Result := 'R1 通用';
    else
      Result := 'R2 逐带 Otsu';
    end;
  end;
end;

function RsRouteTag(const Route: Integer): string;
begin
  case GMode of
    pmParking:
      case Route of
        1: Result := 'fixed edge';
        2: Result := 'fixed paint';
        3: Result := 'otsu';
        4: Result := 'robust';
      else
        Result := 'vote';
      end;
    pmRust:
      case Route of
        1: Result := 'rust chroma';
        2: Result := 'fixed texture';
        3: Result := 'otsu';
        4: Result := 'robust';
      else
        Result := 'vote';
      end;
    pmCrop:
      case Route of
        1: Result := 'crop green';
        2: Result := 'fixed luma';
        3: Result := 'otsu';
        4: Result := 'robust';
      else
        Result := 'vote';
      end;
    pmContainer:
      case Route of
        1: Result := 'box paint';
        2: Result := 'fixed luma';
        3: Result := 'otsu';
        4: Result := 'robust';
      else
        Result := 'vote';
      end;
    pmPothole:
      case Route of
        1: Result := 'surface grey';
        2: Result := 'fixed luma';
        3: Result := 'otsu';
        4: Result := 'robust';
      else
        Result := 'vote';
      end;
    pmNet:
      case Route of
        1: Result := 'net green';
        2: Result := 'fixed luma';
        3: Result := 'otsu';
        4: Result := 'robust';
      else
        Result := 'vote';
      end;
    pmMold:
      case Route of
        1: Result := 'mold dark';
      else
        Result := 'otsu';
      end;
    pmSoiling:
      case Route of
        1: Result := 'dust desat';
        2: Result := 'fixed luma';
      else
        Result := 'vote';
      end;
    pmBare:
      case Route of
        1: Result := 'soil warm';
        2: Result := 'fixed luma';
        3: Result := 'otsu';
      else
        Result := 'vote';
      end;
    pmPeel:
      case Route of
        1: Result := 'paint outlier';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmCure:
      case Route of
        1: Result := 'cover paint';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmWeed:
      case Route of
        1: Result := 'weed green';
      else
        Result := 'otsu';
      end;
    pmMud:
      case Route of
        1: Result := 'mud warm';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmHoney:
      case Route of
        1: Result := 'void dark';
      else
        Result := 'otsu';
      end;
    pmMoss:
      case Route of
        1: Result := 'moss dark green';
      else
        Result := 'otsu';
      end;
    pmPond:
      case Route of
        1: Result := 'still water';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmOil:
      case Route of
        1: Result := 'oil dark';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmStreak:
      case Route of
        1: Result := 'streak dark';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmBoard:
      case Route of
        1: Result := 'chalk bright';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmRug:
      case Route of
        1: Result := 'rug stain';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmGrease:
      case Route of
        1: Result := 'grease warm dark';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmDoodle:
      case Route of
        1: Result := 'crayon chroma';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmWhite:
      case Route of
        1: Result := 'marker dark';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmLumber:
      case Route of
        1: Result := 'blue stain';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmAlgae:
      case Route of
        1: Result := 'algae green';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmLeaf:
      case Route of
        1: Result := 'leaf spot brown';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmMudCoat:
      case Route of
        1: Result := 'mud warm';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmCloth:
      case Route of
        1: Result := 'mildew dark';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmTurf:
      case Route of
        1: Result := 'turf yellow';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmLitter:
      case Route of
        1: Result := 'leaf litter chroma';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmCeiling:
      case Route of
        1: Result := 'stain warm ring';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmSnow:
      case Route of
        1: Result := 'snow bright';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmFoxing:
      case Route of
        1: Result := 'foxing dark speck';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmBallast:
      case Route of
        1: Result := 'ballast neutral';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmTread:
      case Route of
        1: Result := 'groove dark';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmMarking:
      case Route of
        1: Result := 'paint bright';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmBlade:
      case Route of
        1: Result := 'pitting rough';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmRubber:
      case Route of
        1: Result := 'rubber dark';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmGrain:
      case Route of
        1: Result := 'mould green';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmFinDust:
      case Route of
        1: Result := 'fin texture';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
    pmEfflor:
      case Route of
        1: Result := 'efflor bright';
        2: Result := 'fixed luma';
      else
        Result := 'otsu';
      end;
  else
    case Route of
      1: Result := 'generic';
    else
      Result := 'otsu';
    end;
  end;
end;

function RsMode: TRsMode;
begin
  Result := GMode;
end;

function RsRouteCountFor(const Mode: TRsMode): Integer;
begin
  case Mode of
    pmMold:
      Result := 2;
    pmSoiling:
      Result := 3;
    pmBare:
      Result := 4;
    pmPeel:
      Result := 3;
    pmCure:
      Result := 3;
    pmWeed:
      Result := 2;
    pmMud:
      Result := 3;
    pmHoney:
      Result := 2;
    pmMoss:
      Result := 2;
    pmPond:
      Result := 3;
    pmOil:
      Result := 3;
    pmStreak:
      Result := 3;
    pmBoard:
      Result := 3;
    pmRug:
      Result := 3;
    pmGrease:
      Result := 3;
    pmDoodle:
      Result := 3;
    pmWhite:
      Result := 3;
    pmLumber:
      Result := 3;
    pmAlgae:
      Result := 3;
    pmLeaf:
      Result := 3;
    pmMudCoat:
      Result := 3;
    pmCloth:
      Result := 3;
    pmTurf:
      Result := 3;
    pmLitter:
      Result := 3;
    pmCeiling:
      Result := 3;
    pmBallast:
      Result := 3;
    pmTread:
      Result := 3;
    pmMarking:
      Result := 3;
    pmBlade:
      Result := 3;
    pmRubber:
      Result := 3;
    pmGrain:
      Result := 3;
    pmFinDust:
      Result := 3;
    pmEfflor:
      Result := 3;
    pmSnow:
      Result := 3;
    pmFoxing:
      Result := 3;
  else
    Result := 5;
  end;
end;
function RsGrade(gap: Double): Integer;
begin
  if gap < 0.12 then
    Result := 0
  else if gap < 0.32 then
    Result := 1
  else if gap < 0.52 then
    Result := 2
  else if gap < 0.72 then
    Result := 3
  else
    Result := 4;
end;

function RsAnchor(grade: Integer): Double;
begin
  case grade of
    0: Result := 0.06;
    1: Result := 0.22;
    2: Result := 0.42;
    3: Result := 0.62;
  else
    Result := 0.88;
  end;
end;
function JpegPath(const BaseDir, FileName: string): string;
begin
  if BaseDir = '' then
    Result := FileName
  else
    Result := IncludeTrailingPathDelimiter(BaseDir) + 'photos' +
      PathDelim + FileName;
end;

{ 256-bin quantile, 0..1 domain. Much cheaper than sorting a column of 120
  values five hundred times per photograph. }
function PctOf(const Hist: array of Integer; const Total: Integer;
  const Q: Double): Double;
var
  I, Acc: Integer;
  Need: Integer;
begin
  Result := 0;
  if Total <= 0 then
    Exit;
  Need := Max(1, Round(Total * Q));
  Acc := 0;
  for I := 0 to 255 do
  begin
    Inc(Acc, Hist[I]);
    if Acc >= Need then
      Exit(I / 255.0);
  end;
  Result := 1.0;
end;

function RsMedian(const V: array of Double): Double;
var
  T: array of Double;
  I, J: Integer;
  Tmp: Double;
begin
  SetLength(T, Length(V));
  for I := 0 to High(V) do
    T[I] := V[I];
  for I := 1 to High(T) do
  begin
    Tmp := T[I];
    J := I - 1;
    while (J >= 0) and (T[J] > Tmp) do
    begin
      T[J + 1] := T[J];
      Dec(J);
    end;
    T[J + 1] := Tmp;
  end;
  if Length(T) = 0 then
    Result := 0
  else if Odd(Length(T)) then
    Result := T[Length(T) div 2]
  else
    Result := (T[Length(T) div 2 - 1] + T[Length(T) div 2]) * 0.5;
end;

function RsMad(const V: array of Double; const Med: Double): Double;
var
  Dev: array of Double;
  I: Integer;
begin
  SetLength(Dev, Length(V));
  for I := 0 to High(V) do
    Dev[I] := Abs(V[I] - Med);
  Result := RsMedian(Dev);
end;

function RsOtsu(const V: array of Double): Double;
var
  Hist: array [0 .. 255] of Integer;
  I, Bucket, Total: Integer;
  SumAll, SumB, Wb, Wf, VarMax, VarBetween, MuB, MuF: Double;
  Threshold: Integer;
  V0, V1: Double;
begin
  Result := 0.5;
  Total := Length(V);
  if Total <= 0 then
    Exit;
  V0 := V[0];
  V1 := V[0];
  for I := 0 to 255 do
    Hist[I] := 0;
  for I := 0 to Total - 1 do
  begin
    V0 := Min(V0, V[I]);
    V1 := Max(V1, V[I]);
  end;
  if (V1 - V0) < 1.0E-6 then
    Exit((V0 + V1) * 0.5);
  for I := 0 to Total - 1 do
  begin
    Bucket := Round((V[I] - V0) / (V1 - V0) * 255);
    Bucket := EnsureRange(Bucket, 0, 255);
    Inc(Hist[Bucket]);
  end;
  SumAll := 0;
  for I := 0 to 255 do
    SumAll := SumAll + I * Hist[I];
  Wb := 0;
  SumB := 0;
  VarMax := -1;
  Threshold := 128;
  for I := 0 to 255 do
  begin
    Wb := Wb + Hist[I];
    if Wb = 0 then
      Continue;
    Wf := Total - Wb;
    if Wf <= 0 then
      Break;
    SumB := SumB + I * Hist[I];
    MuB := SumB / Wb;
    MuF := (SumAll - SumB) / Wf;
    VarBetween := Wb * Wf * Sqr(MuB - MuF);
    if VarBetween > VarMax then
    begin
      VarMax := VarBetween;
      Threshold := I;
    end;
  end;
  Result := V0 + (Threshold / 255.0) * (V1 - V0);
end;

{ Fraction of columns flagged good, each column also reading its neighbours
  within +-RsDilate so a dark seam between two cars or two bars is not a hole. }
function CoverFrac(const M: array of Boolean; const N: Integer): Double;
var
  X, K, Cnt: Integer;
  Hit: Boolean;
begin
  Result := 0;
  if N <= 0 then
    Exit;
  Cnt := 0;
  for X := 0 to N - 1 do
  begin
    Hit := False;
    for K := -RsDilate to RsDilate do
      if (X + K >= 0) and (X + K < N) and M[X + K] then
      begin
        Hit := True;
        Break;
      end;
    if Hit then
      Inc(Cnt);
  end;
  Result := Cnt / N;
end;

procedure MakeSpans(var P: TRsPhoto; const Band: Integer;
  const Bad: array of Boolean; const N: Integer);
var
  X, A, Run, K: Integer;
  S, E: Integer;
begin
  P.GapN[Band] := 0;
  X := 0;
  while X < N do
  begin
    if Bad[X] then
    begin
      A := X;
      Run := 0;
      while (X < N) and Bad[X] do
      begin
        Inc(X);
        Inc(Run);
      end;
      if Run >= 6 then
      begin
        S := A + RsDilate;
        E := X - 1 - RsDilate;
        if E - S >= 3 then
        begin
          K := P.GapN[Band];
          if K < 3 then
          begin
            P.GapSeg[Band, K].A := S;
            P.GapSeg[Band, K].B := E;
            P.GapN[Band] := K + 1;
          end;
        end;
      end;
    end
    else
      Inc(X);
  end;
end;

{ Domains 385..389 read every cue against the band's own median so that a
  dark phone frame and a sunlit frame of the same wall land on the same number.
  They also take the flat-band guard: an Otsu cut on a sheet with no spread
  splits it in half, which is a fabricated defect. }
function RsRelMode(const Mode: TRsMode): Boolean;
begin
  Result := Mode in [pmPond, pmOil, pmStreak,
    pmBoard, pmRug, pmGrease, pmDoodle, pmWhite,
    pmLumber, pmAlgae, pmLeaf, pmMudCoat, pmCloth,
    pmCeiling, pmFoxing,
    pmBallast, pmTread, pmMarking, pmBlade, pmRubber,
    pmGrain, pmFinDust, pmEfflor];
end;

{ A domain whose subject is a flat surface - a wiped board, a carpet, a tiled
  wall - has almost no gradient even when the frame is perfectly sharp.  The
  soft-frame gate would reject exactly the clean sample, so it is not applied
  there; a genuinely blurred frame is still caught by the route scores on the
  pages, but it is not silently dropped. }
function RsFlatSurface(const Mode: TRsMode): Boolean;
begin
  Result := Mode in [pmPond, pmOil, pmStreak,
    pmBoard, pmRug, pmGrease, pmDoodle, pmWhite,
    pmLumber, pmAlgae, pmLeaf, pmMudCoat, pmCloth,
    pmCeiling, pmFoxing, pmMarking, pmBlade, pmRubber,
    pmGrain, pmFinDust, pmEfflor];
end;

procedure LoadPhoto(var P: TRsPhoto; const Raster: TMRaster; const Mode: TRsMode);
var
  Step, W, H, X, Y, I, Bd, T, Bm, Hgt, Cnt: Integer;
  Col: TRColor;
  Rc, Gc, Bc, MX, MN: Integer;
  Gr, Sat, Chr, Gdom, Rdom: array of Double;
  LumP, LumLoP, LumHiP, SatP, ChP, EdgeP, Sco, GdP, RdP: array of Double;
  M1, M2, M3, M4, M5, Bad5, BadL: array of Boolean;
  HistG, HistS, HistC, HistD, HistR: array [0 .. 255] of Integer;
  MedS, MadS, Thr, Hi, Lo: Double;
  MedLum, MedLo: Double;
  MedSat, MadSat: Double;
  MedHi: Double;
  MedEdge: Double;
  GrSum, GradSum, MeanGr, MeanGrad: Double;
  GradN: Integer;
  Good, Bad: Boolean;
begin
  P := Default(TRsPhoto);
  if (Raster = nil) or (Raster.Width = 0) or (Raster.Height = 0) then
    Exit;
  P.Width := Raster.Width;
  P.Height := Raster.Height;
  Step := Max(1, Raster.Width div RsAnalysisWidth);
  W := Raster.Width div Step;
  H := Raster.Height div Step;
  if (W < 64) or (H < 64) then
    Exit;
  P.Ok := True;
  P.AnaW := W;
  P.AnaStep := Step;

  SetLength(Gr, W * H);
  SetLength(Sat, W * H);
  SetLength(Chr, W * H);
  SetLength(Gdom, W * H);
  SetLength(Rdom, W * H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
    begin
      Col := Raster.Pixel[X * Step, Y * Step];
      Rc := (Col shr 16) and $FF;
      Gc := (Col shr 8) and $FF;
      Bc := Col and $FF;
      Gr[Y * W + X] := (0.299 * Rc + 0.587 * Gc + 0.114 * Bc) / 255.0;
      MX := Max(Rc, Max(Gc, Bc));
      MN := Min(Rc, Min(Gc, Bc));
      if MX > 8 then
        Sat[Y * W + X] := (MX - MN) / MX
      else
        Sat[Y * W + X] := 0;
      Chr[Y * W + X] := (MX - MN) / 255.0;
      { how far green sits ahead of the strongest of red and blue: a seedling
        scores high, dry soil and straw score near zero }
      Gdom[Y * W + X] := (Gc - Max(Rc, Bc)) / 255.0;
      { rust sits where red runs ahead of blue; fresh bar and concrete sit near zero }
      if Rc > 40 then
        Rdom[Y * W + X] := (Rc - Bc) / 255.0
      else
        Rdom[Y * W + X] := 0;
    end;

  { --- quality gate ---------------------------------------------------
    An inspection folder is never six tidy shots: it is a phone frame in a
    dark corridor, one taken through a dirty window, one forwarded as a 320 px
    thumbnail.  A route read on such a frame is a number without a meaning,
    so each frame is tagged here and the deck reports it instead of quietly
    scoring it. }
  GrSum := 0;
  GradSum := 0;
  GradN := 0;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
    begin
      GrSum := GrSum + Gr[Y * W + X];
      if X > 0 then
      begin
        GradSum := GradSum + Abs(Gr[Y * W + X] - Gr[Y * W + X - 1]);
        Inc(GradN);
      end;
      if Y > 0 then
      begin
        GradSum := GradSum + Abs(Gr[Y * W + X] - Gr[(Y - 1) * W + X]);
        Inc(GradN);
      end;
    end;
  MeanGr := GrSum / (W * H);
  MeanGrad := GradSum / Max(1, GradN);
  P.QC := qcOk;
  P.QCNote := '';
  if (Raster.Width * Raster.Height) < 140000 then
  begin
    P.QC := qcTiny;
    P.QCNote := '分辨率不足，尺度失真';
  end
  else if MeanGr < 0.14 then
  begin
    P.QC := qcDark;
    P.QCNote := '曝光不足，暗部无细节';
  end
  else if (MeanGrad < 0.008) and not RsFlatSurface(Mode) then
  begin
    P.QC := qcSoft;
    P.QCNote := '失焦或虚焦，边缘不可信';
  end;

  SetLength(LumP, W);
  SetLength(LumLoP, W);
  SetLength(LumHiP, W);
  SetLength(SatP, W);
  SetLength(ChP, W);
  SetLength(EdgeP, W);
  SetLength(Sco, W);
  SetLength(GdP, W);
  SetLength(RdP, W);
  SetLength(M1, W);
  SetLength(M2, W);
  SetLength(M3, W);
  SetLength(M4, W);
  SetLength(M5, W);
  SetLength(Bad5, W);
  SetLength(BadL, W);

  case Mode of
    pmParking: P.Bands := 9;
    pmRust: P.Bands := 5;
  else
    P.Bands := 5;
  end;
  P.Bands := Min(P.Bands, RsMaxBands);
  for Bd := 0 to P.Bands - 1 do
  begin
    T := Round(Bd * H / P.Bands);
    Bm := Round((Bd + 1) * H / P.Bands) - 1;
    T := Max(0, T - Round(H / P.Bands * 0.10));
    Bm := Min(H - 1, Bm + Round(H / P.Bands * 0.10));
    Hgt := Bm - T + 1;
    if Hgt < 8 then
      Continue;
    P.BandTop[Bd] := T;
    P.BandBot[Bd] := Bm;

    for X := 0 to W - 1 do
    begin
      for I := 0 to 255 do
      begin
        HistG[I] := 0;
        HistS[I] := 0;
        HistC[I] := 0;
        HistD[I] := 0;
        HistR[I] := 0;
      end;
      for Y := T to Bm do
      begin
        I := EnsureRange(Round(Gr[Y * W + X] * 255), 0, 255);
        Inc(HistG[I]);
        I := EnsureRange(Round(Sat[Y * W + X] * 255), 0, 255);
        Inc(HistS[I]);
        I := EnsureRange(Round(Chr[Y * W + X] * 255), 0, 255);
        Inc(HistC[I]);
        I := EnsureRange(Round((Gdom[Y * W + X] + 1.0) * 127.5), 0, 255);
        Inc(HistD[I]);
        I := EnsureRange(Round((Rdom[Y * W + X] + 1.0) * 127.5), 0, 255);
        Inc(HistR[I]);
      end;
      LumP[X] := PctOf(HistG, Hgt, 0.50);
      { the 10th percentile of the column: this is the only way a crack three
        pixels wide survives the median, which would otherwise wash it out }
      LumLoP[X] := PctOf(HistG, Hgt, 0.10);
      { the 90th percentile: thin bright features (chalk, a white scratch) never
        move the median, and a median-based read would call a written board
        clean }
      LumHiP[X] := PctOf(HistG, Hgt, 0.90);
      SatP[X] := PctOf(HistS, Hgt, 0.80);
      ChP[X] := PctOf(HistC, Hgt, 0.80);
      { green dominance is centred by the +1.0 above, so pull it back to -1..1 }
      GdP[X] := PctOf(HistD, Hgt, 0.80) * 2.0 - 1.0;
      RdP[X] := PctOf(HistR, Hgt, 0.50) * 2.0 - 1.0;
      { vertical edge energy in this band: a car roof, a bar, or a box edge
        all show up as a jump between neighbouring columns }
      if X > 0 then
      begin
        Cnt := 0;
        for Y := T to Bm do
          Cnt := Cnt + Abs(Round(Gr[Y * W + X] * 255) -
            Round(Gr[Y * W + X - 1] * 255));
        EdgeP[X] := Min(1.0, Cnt / (Hgt * 40.0));
      end
      else
        EdgeP[X] := 0;
    end;

    { The five frame-relative domains read every column against the band's own
      median, not against an absolute grey level.  A phone that expose-compensates
      a dark corner must not turn a clean wall into a defect; the deviation
      survives the exposure change, the absolute value does not. }
    MedLum := RsMedian(LumP);
    MedLo := RsMedian(LumLoP);
    MedHi := RsMedian(LumHiP);
    MedSat := RsMedian(SatP);
    MadSat := RsMad(SatP, MedSat);
    { a finned coil and a plastered lining both show a texture level of their
      own; dust and efflorescence are read against that band's texture, not an
      absolute edge number }
    MedEdge := RsMedian(EdgeP);

    for X := 0 to W - 1 do
      case Mode of
        pmParking:
          Sco[X] := 0.65 * EdgeP[X] + 0.35 * (1.0 - SatP[X]);
        pmRust:
          Sco[X] := 0.70 * (1.0 - RdP[X]) + 0.30 * (1.0 - EdgeP[X]);
        pmCrop:
          Sco[X] := 0.70 * GdP[X] + 0.30 * (LumP[X] * 0.5);
        pmContainer:
          { a loaded bay is painted steel: saturated colour, whatever the hue }
          Sco[X] := 0.60 * SatP[X] + 0.40 * (1.0 - EdgeP[X]);
        pmPothole:
          { intact asphalt is the bright, even surface; a pit is dark and rough }
          Sco[X] := 0.65 * LumP[X] + 0.35 * (1.0 - EdgeP[X]);
        pmMold:
          { mould is dark and rough; a clean tile is bright and even }
          Sco[X] := 0.80 * (1.0 - LumP[X]) + 0.20 * (1.0 - EdgeP[X]);
        pmSoiling:
          { dust is grey and pale; the cells underneath are a saturated blue }
          Sco[X] := 0.65 * (1.0 - SatP[X]) + 0.35 * LumP[X];
        pmBare:
          { excavated soil is warm; the polymer sheeting and the slab are not }
          Sco[X] := 0.60 * ((RdP[X] + 1.0) * 0.5) + 0.40 * (1.0 - GdP[X]);
        pmPeel:
          { a peeled patch loses its coat colour and gains a hard perimeter:
            grey substrate plus a sharp rim, which is what the edge term sees }
          Sco[X] := 0.55 * EdgeP[X] + 0.45 * (1.0 - SatP[X]);
        pmCure:
          { bare concrete is a warm mid-grey; the mat or film is either a bright
            white sheet or a cool blue one, so warmth plus a low luma is the gap }
          Sco[X] := 0.55 * (1.0 - LumP[X]) + 0.45 * ((RdP[X] + 1.0) * 0.5);
        pmWeed:
          { weed is green ahead of red and blue; the slab and the kerb are not }
          Sco[X] := 0.75 * GdP[X] + 0.25 * (1.0 - LumP[X]);
        pmMud:
          { mud carried onto asphalt is warm earth over neutral grey stone }
          Sco[X] := 0.70 * ((RdP[X] + 1.0) * 0.5) + 0.30 * (1.0 - GdP[X]);
        pmHoney:
          { a honeycomb void is a dark pocket in poured concrete }
          Sco[X] := 0.75 * (1.0 - LumP[X]) + 0.25 * EdgeP[X];
        pmMoss:
          { moss is a dark green mat in the seams of a tile; a bright green
            weed on the same roof is the other domain, and the darkness is what
            separates the two }
          Sco[X] := 0.60 * GdP[X] + 0.40 * (1.0 - LumP[X]);
        pmPond:
          { ponding water is darker than the slab and mirror-flat }
          Sco[X] := 0.60 * Min(1.0, Max(0.0, 0.5 + 2.0 * (MedLum - LumP[X]))) +
            0.40 * (1.0 - EdgeP[X]);
        pmOil:
          { oil is darker than the floor and carries pigment; a wet patch is
            darker too but neutral, which is the trap }
          Sco[X] := 0.55 * SatP[X] + 0.45 *
            Min(1.0, Max(0.0, 0.5 + 2.0 * (MedLum - LumP[X])));
        pmStreak:
          { a rain streak darkens its column from the sill to the plinth }
          Sco[X] := 0.70 * Min(1.0, Max(0.0, 0.5 + 2.0 * (MedLo - LumLoP[X]))) +
            0.30 * (1.0 - SatP[X]);
        pmBoard:
          { chalk residue is brighter than the board's own median and carries
            almost no colour; a polished board reflecting a window is bright too,
            which is the trap.  Thin chalk strokes only live above the 90th
            percentile of a column, so that is the read }
          Sco[X] := 0.60 * Min(1.0, Max(0.0, 0.5 + 2.0 * (LumHiP[X] - MedHi))) +
            0.40 * (1.0 - SatP[X]);
        pmRug:
          { a carpet stain is darker than the pile around it and pigmented; a
            shadow is darker and neutral, which is the trap }
          Sco[X] := 0.55 * Min(1.0, Max(0.0, 0.5 + 2.0 * (MedLum - LumP[X]))) +
            0.45 * SatP[X];
        pmGrease:
          { grease is a warm, darker film over pale glaze; the tenth percentile
            carries the dribbles that a median washes out }
          Sco[X] := 0.55 * Min(1.0, Max(0.0, 0.5 + 2.0 * (MedLo - LumLoP[X]))) +
            0.45 * ((RdP[X] + 1.0) * 0.5);
        pmDoodle:
          { crayon on a painted wall keeps its chroma where the wall has none }
          Sco[X] := 0.70 * SatP[X] + 0.30 * (1.0 - LumP[X]);
        pmWhite:
          { dry-erase ink is darker than the panel and still fairly neutral.
            Marker strokes are thin, so the low percentile carries them and the
            median does not }
          Sco[X] := 0.70 * Min(1.0, Max(0.0, 0.5 + 2.0 * (MedLo - LumLoP[X]))) +
            0.30 * (1.0 - LumLoP[X]);
        pmLumber:
          { blue stain and mould on sawn timber are cooler than the warm pine
            around them; a wet board is darker too, which is the trap }
          Sco[X] := 0.50 * (1.0 - RdP[X]) + 0.35 * (1.0 - LumP[X]) +
            0.15 * (1.0 - SatP[X]);
        pmAlgae:
          { an algae mat is green ahead of red and blue and keeps its chroma;
            clear water reflects the sky and stays cold blue }
          Sco[X] := 0.70 * GdP[X] + 0.30 * SatP[X];
        pmLeaf:
          { a necrotic spot turns brown: green dominance collapses and red
            dominance rises, so the two terms move together }
          Sco[X] := 0.55 * (1.0 - GdP[X]) + 0.45 * ((RdP[X] + 1.0) * 0.5);
        pmMudCoat:
          { mud splashed on a painted panel is warm earth and pigmented; a wet
            dark panel is darker without turning warm }
          Sco[X] := 0.60 * ((RdP[X] + 1.0) * 0.5) + 0.40 * SatP[X];
        pmCloth:
          { mildew on white fabric is a dark, low-chroma speck; the tenth
            percentile carries the speck and the median washes it out }
          Sco[X] := 0.65 * Min(1.0, Max(0.0, 0.5 + 3.0 * (MedLo - LumLoP[X]))) +
            0.35 * (1.0 - SatP[X]);
        pmTurf:
          { dry turf turns yellow: red catches up with green and the blade gets
            brighter; healthy turf keeps green well ahead of red }
          Sco[X] := 0.55 * Min(1.0, Max(0.0, 0.5 + 2.2 * (RdP[X] - GdP[X]))) +
            0.25 * LumP[X] + 0.20 * RdP[X];
        pmLitter:
          { fallen leaves are pigmented orange-brown on grey pavement; damp
            asphalt is dark but keeps no chroma }
          Sco[X] := 0.60 * SatP[X] +
            0.25 * Min(1.0, Max(0.0, 0.5 + 2.0 * (RdP[X] - GdP[X]))) +
            0.15 * LumP[X];
        pmCeiling:
          { a leak stain is a warmer, slightly darker halo than the slab around
            it; a dim room darkens the whole slab without warming it }
          Sco[X] := 0.40 * Min(1.0, Max(0.0, 0.5 + 4.0 * (RdP[X] - GdP[X]))) +
            0.30 * Min(1.0, Max(0.0, 0.5 + 2.5 * (MedLum - LumP[X]))) +
            0.30 * SatP[X];
        pmSnow:
          { residual snow is the brightest thing on the sheet and colourless;
            bare asphalt sits near the middle of the range whatever the light }
          Sco[X] := 0.55 * LumHiP[X] + 0.30 * LumP[X] + 0.15 * (1.0 - SatP[X]);
        pmFoxing:
          { foxing is a local dark bloom on paper; the sheet's own tone swings
            from cream to tan between volumes, so only the dip below the band's
            own low percentile is read }
          Sco[X] := 0.80 * Min(1.0, Max(0.0, 0.5 + 3.0 * (MedLo - LumLoP[X]))) +
            0.20 * (1.0 - SatP[X]);
        pmBallast:
          { sound ballast is crushed stone seen as a broken texture: plenty of
            column-to-column break-up, low chroma, no warm cast.  A crib that has
            lost its stone reads flat (sleeper top, subgrade soil), a weedy crib
            reads flat and green, an oil-black compacted crib reads flat }
          Sco[X] := 0.60 * Min(1.0, Max(0.0, (EdgeP[X] - 0.012) / 0.040)) +
            0.25 * (1.0 - SatP[X]) + 0.15 * (1.0 - RdP[X]);
        pmTread:
          { a tread column crosses both a groove and a block, so the cue is the
            spread inside the column: a groove with depth gives a wide top-to-
            bottom range, and a worn tyre flattens that range onto one tone.
            Rubber is neutral, which keeps a wet patch out of the read }
          Sco[X] := 0.60 * Min(1.0, Max(0.0, ((LumHiP[X] - LumLoP[X]) - 0.08) * 3.5)) +
            0.30 * (1.0 - SatP[X]) + 0.10 * EdgeP[X];
        pmMarking:
          { road paint is not "bright", it is brighter than the asphalt around
            it: a column that crosses paint keeps a wide top-to-bottom range and
            a top well above the lane's own tone.  A uniform grey lane has the
            range but no raised top }
          Sco[X] := 0.60 * Min(1.0, Max(0.0, ((LumHiP[X] - LumLoP[X]) - 0.12) / 0.42)) +
            0.25 * (1.0 - SatP[X]) +
            0.15 * Min(1.0, Max(0.0, (LumHiP[X] - MedLum - 0.10) / 0.35));
        pmBlade:
          { eroded leading edge loses its white gelcoat and shows the laminate:
            the break-out carries a yellow-grey cast that sound gelcoat does
            not, and a pit pulls the low percentile under the band's own.  A
            smooth silver blade against cloud is dark but unstained }
          Sco[X] := 0.55 * Min(1.0, Max(0.0, (SatP[X] - 0.15) / 0.40)) +
            0.25 * Min(1.0, Max(0.0, (MedLo - LumLoP[X] - 0.02) / 0.12)) +
            0.20 * Min(1.0, Max(0.0, (MedLum - LumP[X] + 0.10) / 0.30));
        pmRubber:
          { tyre rubber is laid down in the touchdown zone as a black, matte
            smear: the column goes darker than the concrete around it and keeps
            no cast.  The trap is the plain dark rule, and a shaded panel is
            dark without being rubbered }
          Sco[X] := 0.70 * Min(1.0, Max(0.0, (MedLum - LumP[X]) / 0.22)) +
            0.30 * Min(1.0, Max(0.0, (0.30 - SatP[X]) / 0.25));
        pmGrain:
          { sound maize is a warm golden heap: red-dominant, saturated, and the
            mould that matters is the green-white bloom sitting on top of it.
            A bright bag, a steel scoop or a lamp glint is bright without
            turning green, so brightness alone cannot carry this read }
          Sco[X] := 0.55 * Min(1.0, Max(0.0, (GdP[X] + 0.14) / 0.18)) +
            0.30 * Min(1.0, Max(0.0, (0.34 - SatP[X]) / 0.26)) +
            0.15 * Min(1.0, Max(0.0, (LumP[X] - MedLum) / 0.22));
        pmFinDust:
          { a clean coil is a wall of vertical fins, so the column keeps a
            strong vertical-to-vertical jump; dust and catkin felt fill the
            gaps and the jump collapses.  The column also greys down and loses
            its aluminium cast.  A dark housing or a shadowed end plate is dark
            without ever having had fins to lose }
          Sco[X] := 0.58 * Min(1.0, Max(0.0, (0.55 - EdgeP[X]) / 0.55)) +
            0.42 * Min(1.0, Max(0.0, (Abs(EdgeP[X] - MedEdge) - 0.10) / 0.42));
        pmEfflor:
          { efflorescence is calcium carbonate bloomed out of the lining: it is
            brighter than the concrete it grew on, almost colourless, and powdery
            enough that its own edge is soft.  A wet patch and a lamp pool are
            bright too, and neither is salt }
          Sco[X] := 0.52 * Min(1.0, Max(0.0, (LumHiP[X] - MedHi - 0.05) / 0.24)) +
            0.26 * Min(1.0, Max(0.0, (0.34 - SatP[X]) / 0.28)) +
            0.22 * Min(1.0, Max(0.0, (MedEdge - EdgeP[X] + 0.02) / 0.11));
      else
        Sco[X] := 0.70 * GdP[X] + 0.30 * (LumP[X] * 0.5);
      end;

    { per-band adaptive cuts on the composed score }
    MedS := RsMedian(Sco);
    MadS := RsMad(Sco, MedS);
    { An Otsu cut always splits a distribution, so on a clean sheet it invents
      half a defect.  The four new domains therefore take a robust cut instead:
      the column has to sit 2.5 robust sigmas above the band's own median. }
    if RsRelMode(Mode) or (Mode in [pmMoss, pmTurf, pmLitter, pmSnow]) then
    begin
      Hi := Sco[0];
      Lo := Sco[0];
      for X := 1 to W - 1 do
      begin
        Hi := Max(Hi, Sco[X]);
        Lo := Min(Lo, Sco[X]);
      end;
      { a defect column must sit at least half as far above the band's median
        as the strongest column in that band; without this, Otsu splits a clean
        sheet and reports half of it as defective }
      Thr := Max(RsOtsu(Sco), MedS + 0.5 * (Hi - MedS));
    end
    else
      Thr := RsOtsu(Sco);

    for X := 0 to W - 1 do
    begin
      case Mode of
        pmParking:
          begin
            M1[X] := EdgeP[X] > 0.30;
            M2[X] := SatP[X] > 0.20;
            M3[X] := Sco[X] > Thr;
            M4[X] := Sco[X] > MedS + 0.6 * MadS;
          end;
        pmRust:
          begin
            M1[X] := RdP[X] < 0.10;
            M2[X] := EdgeP[X] < 0.34;
            M3[X] := Sco[X] > Thr;
            M4[X] := Sco[X] > MedS + 0.6 * MadS;
          end;
        pmCrop:
          begin
            { a seedling column; bare soil scores low no matter how bright }
            M1[X] := GdP[X] > 0.03;
            M2[X] := LumP[X] < 0.45;
            M3[X] := Sco[X] > Thr;
            M4[X] := Sco[X] > MedS + 0.6 * MadS;
          end;
        pmContainer:
          begin
            { a box with paint on it; the trap counts only pale, high-luma steel }
            M1[X] := SatP[X] > 0.28;
            M2[X] := LumP[X] > 0.70;
            M3[X] := Sco[X] > Thr;
            M4[X] := Sco[X] > MedS + 0.6 * MadS;
          end;
        pmPothole:
          begin
            { an intact strip of pavement holds its grey; the trap is brightness,
              and a wet pit plus a sunlit slab are both bright }
            M1[X] := SatP[X] < 0.20;
            M2[X] := LumP[X] > 0.40;
            M3[X] := Sco[X] > Thr;
            M4[X] := Sco[X] > MedS + 0.6 * MadS;
          end;
        pmMold:
          begin
            { a stained patch is darker than clean glaze; the band's own cut
              still has to stay inside the dark range, or a clean white wall
              would be split clean in half }
            M1[X] := LumP[X] < 0.55;
            M2[X] := M1[X];
            M3[X] := (Sco[X] > Thr) and (LumP[X] < 0.55);
            M4[X] := Sco[X] > MedS + 0.6 * MadS;
          end;
        pmSoiling:
          begin
            { dust is desaturated; the trap is brightness, and a cloud reflected
              in glass is bright while a dust film is not }
            M1[X] := SatP[X] < 0.30;
            M2[X] := LumP[X] > 0.70;
            M3[X] := Sco[X] > Thr;
            M4[X] := Sco[X] > MedS + 0.6 * MadS;
          end;
        pmBare:
          begin
            { exposed soil is warm; the trap is brightness, and a dry pale heap
              reads bright while a wet one does not }
            M1[X] := RdP[X] > 0.04;
            M2[X] := LumP[X] > 0.58;
            M3[X] := Sco[X] > Thr;
            M4[X] := Sco[X] > MedS + 0.6 * MadS;
          end;
        pmPeel:
          begin
            { the peeled column is desaturated and rimmed; the trap is brightness,
              because a sunlit wall and a chalk-white substrate are both bright }
            M1[X] := (SatP[X] < 0.20) and (EdgeP[X] > 0.08);
            M2[X] := LumP[X] > 0.62;
            M3[X] := Sco[X] > Thr;
            M4[X] := Sco[X] > MedS + 0.6 * MadS;
          end;
        pmCure:
          begin
            { an uncovered column is warm concrete showing through; the trap is
              the brightness rule, and a wet dark slab reads "covered" wrongly }
            M1[X] := (RdP[X] > 0.00) and (LumP[X] < 0.78);
            M2[X] := LumP[X] < 0.45;
            M3[X] := Sco[X] > Thr;
            M4[X] := Sco[X] > MedS + 0.6 * MadS;
          end;
        pmWeed:
          begin
            { a weed column is green-dominant }
            M1[X] := GdP[X] > 0.04;
            M2[X] := LumP[X] > 0.45;
            M3[X] := Sco[X] > Thr;
            M4[X] := Sco[X] > MedS + 0.6 * MadS;
          end;
        pmMud:
          begin
            { mud is warm earth over grey stone; the trap is brightness, because
              a dry pale dust band is bright and a wet one is not }
            M1[X] := RdP[X] > 0.04;
            M2[X] := LumP[X] > 0.55;
            M3[X] := Sco[X] > Thr;
            M4[X] := Sco[X] > MedS + 0.6 * MadS;
          end;
        pmHoney:
          begin
            { a void column sits below the poured face in luminance }
            M1[X] := LumP[X] < 0.52;
            M2[X] := Sco[X] > Thr;
            M3[X] := M1[X] or M2[X];
          end;
        pmMoss:
          begin
            { moss is green-dominant and darker than a sunlit tile }
            M1[X] := (GdP[X] > 0.03) and (LumP[X] < 0.62);
            M2[X] := Sco[X] > Thr;
          end;
        pmPond:
          begin
            { water sits below its own band's median and has no texture; the
              trap is luma alone, because a dark roofing membrane is dark too }
            M1[X] := (LumP[X] < MedLum - 0.12) and (EdgeP[X] < 0.12);
            M2[X] := LumP[X] < 0.38;
            M3[X] := Sco[X] > Thr;
          end;
        pmOil:
          begin
            { oil is below the floor's own median and pigmented; the trap is the
              brightness rule, and a wet neutral floor obeys it without oil }
            M1[X] := (LumP[X] < MedLum - 0.10) and (SatP[X] > 0.22);
            M2[X] := LumP[X] < 0.45;
            M3[X] := Sco[X] > Thr;
          end;
        pmStreak:
          begin
            { a streak is dark from the sill to the plinth, below the band's own
              tenth-percentile median }
            M1[X] := (LumLoP[X] < MedLo - 0.10) and (SatP[X] < 0.30);
            M2[X] := LumP[X] < 0.40;
            M3[X] := Sco[X] > Thr;
          end;
        pmBoard:
          begin
            { white or yellow chalk sits above the board's own median and is
              pale; the trap is luma alone, and a window reflection is bright }
            M1[X] := (LumHiP[X] > MedHi + 0.12) and (SatP[X] < 0.32);
            M2[X] := LumP[X] > 0.55;
            M3[X] := Sco[X] > Thr;
          end;
        pmRug:
          begin
            { a stain is below the pile's own median and pigmented }
            M1[X] := (LumP[X] < MedLum - 0.10) and (SatP[X] > 0.12);
            M2[X] := LumP[X] < 0.45;
            M3[X] := Sco[X] > Thr;
          end;
        pmGrease:
          begin
            { a greasy column is darker than the band's own low percentile and
              warmer than the glaze; the trap is brightness alone }
            M1[X] := (LumLoP[X] < MedLo - 0.08) and (RdP[X] > 0.01);
            M2[X] := LumP[X] < 0.45;
            M3[X] := Sco[X] > Thr;
          end;
        pmDoodle:
          begin
            { a crayon mark is a saturated column on a low-chroma wall; the trap
              counts dark columns, and a shadow is dark but grey }
            M1[X] := SatP[X] > 0.35;
            M2[X] := LumP[X] < 0.55;
            M3[X] := Sco[X] > Thr;
          end;
        pmWhite:
          begin
            { ink is below the panel's own low percentile; the trap is brightness
              and a dim room drops the whole panel without any ink on it }
            M1[X] := LumLoP[X] < MedLo - 0.10;
            M2[X] := LumP[X] < 0.40;
            M3[X] := Sco[X] > Thr;
          end;
        pmLumber:
          begin
            { blue stain is a cool layer over warm pine; it darkens the board
              only a little, so the luma gate must stay loose or pale stained
              boards read clean }
            M1[X] := (RdP[X] < 0.02) and (LumP[X] < 0.78);
            M2[X] := LumP[X] < 0.50;
            M3[X] := Sco[X] > Thr;
          end;
        pmAlgae:
          begin
            { an algae column is green-dominant and pigmented; a blue sky
              reflection is bright but has no green dominance }
            M1[X] := (GdP[X] > 0.05) and (SatP[X] > 0.30);
            M2[X] := LumP[X] > 0.45;
            M3[X] := Sco[X] > Thr;
          end;
        pmLeaf:
          begin
            { a spot column lost its green and picked up red; a moist highlight
              is bright without either change }
            M1[X] := (RdP[X] > 0.02) and (GdP[X] < 0.08);
            M2[X] := LumP[X] < 0.62;
            M3[X] := Sco[X] > Thr;
          end;
        pmMudCoat:
          begin
            { mud is warm and pigmented over paint; a wet panel darkens evenly
              without gaining chroma }
            M1[X] := (RdP[X] > 0.02) and (SatP[X] > 0.10);
            M2[X] := LumP[X] < 0.62;
            M3[X] := Sco[X] > Thr;
          end;
        pmCloth:
          begin
            { a mildew speck sits below the fabric's own tenth percentile; the
              trap is luma alone, and a shadowed fold is dark without specks }
            M1[X] := LumLoP[X] < MedLo - 0.08;
            M2[X] := LumP[X] < 0.45;
            M3[X] := Sco[X] > Thr;
          end;
        pmTurf:
          begin
            { a dry column has red at or above green and reads brighter than the
              mown turf; a shadowed column is dark but green still leads }
            M1[X] := (RdP[X] > GdP[X] + 0.04) and (LumP[X] > 0.44);
            M2[X] := LumP[X] > 0.55;
            M3[X] := Sco[X] > Thr;
          end;
        pmLitter:
          begin
            { leaves are pigmented; damp asphalt is neutral and only changes
              brightness }
            M1[X] := (SatP[X] > 0.38) and (RdP[X] > GdP[X] + 0.12);
            M2[X] := LumP[X] < 0.45;
            M3[X] := Sco[X] > Thr;
          end;
        pmCeiling:
          begin
            { a stain column is warmer than the slab's own median and sits a
              little below it; a downlight is bright and neutral }
            M1[X] := (SatP[X] > 0.075) and (RdP[X] > GdP[X]);
            M2[X] := LumP[X] < 0.62;
            M3[X] := Sco[X] > Thr;
          end;
        pmSnow:
          begin
            { snow is bright and colourless; a wet patch is dark and colourless
              as well, so the bright gate carries the read }
            M1[X] := (LumHiP[X] > 0.82) and (SatP[X] < 0.09);
            M2[X] := LumP[X] > 0.68;
            M3[X] := Sco[X] > Thr;
          end;
        pmFoxing:
          begin
            { a mould bloom sits below the paper's own low percentile; a fold
              shadow runs the full height of the page, a bloom does not }
            M1[X] := LumLoP[X] < MedLo - 0.04;
            M2[X] := LumP[X] < 0.72;
            M3[X] := Sco[X] > Thr;
          end;
        pmBallast:
          begin
            { sound ballast is broken stone: the column keeps an edge and stays
              low-chroma.  Stated sleeper top and subgrade soil are smooth, a
              weedy crib is smooth, a compacted oil-black bed is smooth and
              saturated.  The trap is brightness alone }
            M1[X] := (EdgeP[X] > 0.026) and (SatP[X] < 0.50) and (RdP[X] < 0.75);
            M2[X] := LumP[X] > 0.45;
            { the vote is the neutral cue held to the band's own upper half, so
              it stays stricter than R1 without flipping to the R2 error }
            M3[X] := Sco[X] > MedS + 0.20 * (Hi - MedS);
          end;
        pmTread:
          begin
            { a column that crosses a groove keeps a wide top-to-bottom range;
              a worn tyre drops the groove depth and the range closes up.  The
              trap is plain brightness: a new tyre in shade is darker than a
              bald one in sun }
            M1[X] := (LumHiP[X] - LumLoP[X] > 0.16) and (SatP[X] < 0.32) and
              (EdgeP[X] < 0.30);
            M2[X] := LumP[X] > 0.62;
            M3[X] := Sco[X] > Thr;
          end;
        pmMarking:
          begin
            { intact paint is a bright band lifted off the asphalt: the column
              keeps a wide range and a top above the lane's own tone.  A grey
              lane in the rain is bright and flat; the trap is brightness alone }
            M1[X] := (LumHiP[X] - LumLoP[X] > 0.30) and (LumHiP[X] - MedLum > 0.20);
            M2[X] := LumP[X] > 0.50;
            M3[X] := Sco[X] > MedS + 0.20 * (Hi - MedS);
          end;
        pmBlade:
          begin
            { erosion is defect-driven: a broken-out leading edge is stained
              (yellow-grey laminate, not white gelcoat) and pits sit under the
              band's own low percentile.  The trap is brightness alone, and a
              clean blade shot against cloud is the dark one }
            M1[X] := (SatP[X] > 0.28) or (LumP[X] < 0.22);
            { the trap reports any column that dips under the band's own low
              percentile, so shade, a bolt shadow and a genuine pit all count }
            M2[X] := LumLoP[X] < MedLo;
            M3[X] := Sco[X] > MedS + 0.35 * (Hi - MedS);
          end;
        pmRubber:
          begin
            { rubber is defect-driven: the column drops under the band's own
              mid tone and stays colourless.  The trap is plain darkness, and a
              panel in shade is dark without a tyre ever touching it }
            M1[X] := (LumHiP[X] < MedHi - 0.04) and (SatP[X] < 0.40);
            { the trap takes any dark column, which also catches the painted
              centre line, a joint and the shaded edge }
            M2[X] := LumP[X] < MedLum;
            M3[X] := Sco[X] > MedS + 0.20 * (Hi - MedS);
          end;
        pmGrain:
          begin
            { mould on stored grain is a green-white bloom over a golden heap:
              the column turns green-dominant, or it goes pale and desaturated
              and rises above the band's own mid tone.  The trap is brightness,
              and a white sample bag or a lamp glint is bright with no bloom }
            M1[X] := (GdP[X] > -0.12) and (SatP[X] < 0.50);
            { the trap calls any bright column mouldy, so it also flags the
              steel scoop, a paper label and the sunlit crest of the heap }
            M2[X] := LumP[X] > MedLum + 0.05;
            M3[X] := Sco[X] > MedS + 0.20 * (Hi - MedS);
          end;
        pmFinDust:
          begin
            { a fouled coil loses the fin-to-fin jump that a clean coil has and
              its column greys down at the same time.  The trap is darkness, and
              a shadowed end plate, the fan shroud and a wet corner are all dark
              without any felt in the gaps }
            M1[X] := (EdgeP[X] < 0.42) or (Abs(EdgeP[X] - MedEdge) > 0.42);
            { the trap takes any column under the band's mid tone, which also
              catches the finned shadow side of a perfectly clean coil }
            M2[X] := LumP[X] < MedLum;
            M3[X] := Sco[X] > MedS + 0.10 * (Hi - MedS);
          end;
        pmEfflor:
          begin
            { salt bloom is brighter than its own lining, nearly colourless and
              soft-edged.  The trap is brightness alone: a lamp pool and a wet
              patch are bright and neither one is salt }
            M1[X] := (LumHiP[X] > MedHi + 0.08) and (SatP[X] < 0.24);
            M2[X] := LumP[X] > MedLum + 0.05;
            M3[X] := Sco[X] > MedS + 0.20 * (Hi - MedS);
          end;
      else
        begin
          { a square metre of green mesh; sky, brick and ground score zero }
          M1[X] := GdP[X] > 0.03;
          M2[X] := LumP[X] > 0.55;
          M3[X] := Sco[X] > Thr;
          M4[X] := Sco[X] > MedS + 0.6 * MadS;
        end;
      end;
      M5[X] := M1[X] or (M3[X] and M4[X]);
      Bad5[X] := not M5[X];
    end;

    { a photograph that is one flat surface (all panels, all bars) leaves Otsu
      nothing to cut on; fall back to the horizontal rule there }
    Hi := Sco[0];
    Lo := Sco[0];
    for X := 1 to W - 1 do
    begin
      Hi := Max(Hi, Sco[X]);
      Lo := Min(Lo, Sco[X]);
    end;
    if (Hi - Lo) < 0.05 then
      for X := 0 to W - 1 do
        M5[X] := Sco[X] >= MedS * 0.9
    else if ((Hi - Lo) < 0.12) and RsRelMode(Mode) then
      { a band with almost no spread carries no defect to find.  On the
        frame-relative domains the Otsu cut would otherwise split a clean sheet
        in half and report half the wall as defective, which is exactly the
        error that makes a folder of mixed photographs unusable. }
      for X := 0 to W - 1 do
      begin
        M3[X] := False;
        M4[X] := False;
      end;

    { A domain that only needs two or three routes leaves the unused slots
      alone; Fill is always "good fraction", so a defect-driven domain inverts
      the cue masks here rather than in every scene. }
    case Mode of
      pmMold:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmSoiling:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M5, W);
          for X := 0 to W - 1 do
            BadL[X] := M5[X];
        end;
      pmBare:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          P.Fill[4][Bd] := 1.0 - CoverFrac(M5, W);
          for X := 0 to W - 1 do
            BadL[X] := M5[X];
        end;
      pmPeel:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmCure:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmWeed:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmMud:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmHoney:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmMoss:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          for X := 0 to W - 1 do
            BadL[X] := M2[X];
        end;
      pmPond:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmOil:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmStreak:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmBoard:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmRug:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmGrease:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmDoodle:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmWhite:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmLumber:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmAlgae:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmLeaf:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmMudCoat:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmCloth:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmTurf:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmLitter:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmCeiling:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmSnow:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      pmFoxing:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
      { blade erosion and asphalt segregation are defect-driven masks, so the
        good fraction is the complement; ballast, tread and marking are read as
        good-column masks and take the default branch }
      pmBlade, pmRubber, pmGrain, pmFinDust, pmEfflor:
        begin
          P.Fill[1][Bd] := 1.0 - CoverFrac(M1, W);
          P.Fill[2][Bd] := 1.0 - CoverFrac(M2, W);
          P.Fill[3][Bd] := 1.0 - CoverFrac(M3, W);
          for X := 0 to W - 1 do
            BadL[X] := M3[X];
        end;
    else
      begin
        P.Fill[1][Bd] := CoverFrac(M1, W);
        P.Fill[2][Bd] := CoverFrac(M2, W);
        P.Fill[3][Bd] := CoverFrac(M3, W);
        P.Fill[4][Bd] := CoverFrac(M4, W);
        P.Fill[5][Bd] := CoverFrac(M5, W);
        for X := 0 to W - 1 do
          BadL[X] := Bad5[X];
      end;
    end;
    MakeSpans(P, Bd, BadL, W);
  end;
end;

function RsGapOf(const P: TRsPhoto; const Route: Integer): Double;
var
  Bd, N: Integer;
  Sum: Double;
begin
  Result := 0;
  N := 0;
  Sum := 0;
  for Bd := 0 to P.Bands - 1 do
  begin
    Sum := Sum + (1.0 - P.Fill[Route][Bd]);
    Inc(N);
  end;
  if N = 0 then
    Exit(1.0);
  Result := Sum / N;
end;

function RsWorstBand(const D: TRsData; const Route, Photo: Integer): Integer;
var
  Bd, W: Integer;
  Low: Double;
begin
  Result := 0;
  Low := 2.0;
  for Bd := 0 to D.Photos[Photo].Bands - 1 do
    if D.Photos[Photo].Fill[Route][Bd] < Low then
    begin
      Low := D.Photos[Photo].Fill[Route][Bd];
      Result := Bd;
    end;
end;

procedure CoreMakeData(out D: TRsData; const BaseDir: string; const Mode: TRsMode;
  const Info: array of TRsPhotoInfo);
var
  I, N, QcN: Integer;
  S: string;
  T0: TTimeTick;
  GapSum: Double;
begin
  T0 := GetTimeTick;
  GMode := Mode;
  D := Default(TRsData);
  D.Routes := RsRouteCountFor(Mode);
  N := 0;
  QcN := 0;
  for I := 0 to RsPhotos - 1 do
  begin
    D.Rasters[I] := nil;
    if (I < Length(Info)) and (Info[I].FileName <> '') then
    begin
      D.Rasters[I] := NewRaster;
      S := JpegPath(BaseDir, Info[I].FileName);
      if FileExists(S) then
        D.Rasters[I].LoadFromFile(S);
    end;
    LoadPhoto(D.Photos[I], D.Rasters[I], Mode);
    if D.Photos[I].QC <> qcOk then
      Inc(QcN);
    { LoadPhoto starts from a blank record, so the audit metadata goes in
      afterwards }
    if I < Length(Info) then
    begin
      D.Photos[I].Key := Info[I].Key;
      D.Photos[I].Title := Info[I].Title;
      D.Photos[I].GapGrade := Info[I].GapGrade;
      D.Photos[I].RowMargin := Info[I].RowMargin;
    end;
    Inc(N, D.Photos[I].Bands);
  end;
  GapSum := 0;
  for I := 0 to RsPhotos - 1 do
    GapSum := GapSum + RsGapOf(D.Photos[I], D.Routes);
  D.Summary := Format
    ('%d photos, %d bands, mean gap %.0f%%, qc_reject %d, read in %d ms',
    [RsPhotos, N, GapSum / RsPhotos * 100, QcN, GetTimeTick - T0]);
end;

procedure RsFreeData(var D: TRsData);
var
  I: Integer;
begin
  for I := 0 to RsPhotos - 1 do
    if D.Rasters[I] <> nil then
    begin
      DisposeObject(D.Rasters[I]);
      D.Rasters[I] := nil;
    end;
end;

function RsMakeFit(const D: TRsData; const Route: Integer): TRsFit;
var
  I, Bd: Integer;
  GapP, GapT, SumFill, Worst: Double;
  WorstBd, WorstPhoto: Integer;
  Hit: Integer;
  FillSum, Cnt: Integer;
begin
  Result := Default(TRsFit);
  Result.GapMae := 0;
  Result.GradeMae := 0;
  Result.LostTrue := 0;
  Result.LostPred := 0;
  Result.Rows := 0;
  Result.FillMean := 0;
  Result.OverCalls := 0;
  Result.UnderCalls := 0;
  Result.ReviewPhotos := 0;
  Worst := 2.0;
  WorstBd := 0;
  WorstPhoto := 0;
  Hit := 0;
  FillSum := 0;
  Cnt := 0;
  for I := 0 to RsPhotos - 1 do
  begin
    if not D.Photos[I].Ok then
      Continue;
    GapP := RsGapOf(D.Photos[I], Route);
    GapT := RsAnchor(D.Photos[I].GapGrade);
    Result.GapMae := Result.GapMae + Abs(GapP - GapT) * 100;
    if Abs(GapP - GapT) <= 0.24 then
      Inc(Hit);
    Result.GradeMae := Result.GradeMae + Abs(RsGrade(GapP) - D.Photos[I].GapGrade);
    Result.LostTrue := Result.LostTrue + GapT * D.Photos[I].RowMargin *
      D.Photos[I].Bands;
    Result.LostPred := Result.LostPred + GapP * D.Photos[I].RowMargin *
      D.Photos[I].Bands;
    if GapP < GapT - 0.02 then
      Inc(Result.OverCalls);
    if GapP > GapT + 0.02 then
      Inc(Result.UnderCalls);
    if Abs(RsGrade(GapP) - D.Photos[I].GapGrade) >= 1 then
      Inc(Result.ReviewPhotos);
    for Bd := 0 to D.Photos[I].Bands - 1 do
    begin
      SumFill := D.Photos[I].Fill[Route][Bd];
      FillSum := FillSum + Round(SumFill * 100);
      Inc(Cnt);
      Result.Rows := Result.Rows + 1;
      if SumFill < Worst then
      begin
        Worst := SumFill;
        WorstBd := Bd;
        WorstPhoto := I;
      end;
    end;
  end;
  if (Cnt > 0) then
    Result.FillMean := FillSum / (Cnt * 100.0);
  Result.GapMae := Result.GapMae / RsPhotos;
  Result.GradeMae := Result.GradeMae / RsPhotos;
  if Hit > 0 then
    Result.WorstHit := Hit / RsPhotos
  else
    Result.WorstHit := 0;
  Result.CostRel := Abs(Result.LostPred - Result.LostTrue) /
    Max(1.0, Result.LostTrue);
  Result.Score := 0.40 * (1.0 - Min(1.0, Result.GapMae / 100)) +
    0.30 * (1.0 - Result.GradeMae / 4) +
    0.15 * Result.WorstHit +
    0.15 * (1.0 - Min(1.0, Result.CostRel));
end;

end.

























