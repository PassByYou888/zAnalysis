unit _189_Learn_ImageRetrieval_Logic;

{$MODE DELPHI}{$H+}

{ ------------------------------------------------------------------------------
  SIFT + KDTree image retrieval.

  Each gallery image is represented by its SIFT keypoint descriptors.  The
  demo uses two complementary retrieval paths:

  1. A KDTree over every gallery descriptor casts one vote per query
     descriptor.  This is the production-style candidate lookup: it is cheap,
     does not require pairwise image matching, and is easy to extend with an
     inverted index.
  2. The winning image is verified with the library's one-to-one SIFT matcher.
     The number of surviving Lowe-ratio pairs is reported as "inliers" so a
     vote count alone is never presented as proof of a correct match.

  The synthetic cards deliberately contain different geometric symbols (ring,
  bars, cross, frame, stairs, checker).  Query cards are rotated, scaled and
  brightened versions of the gallery cards, so the test exercises descriptor
  invariance rather than memorising identical pixels.
  ------------------------------------------------------------------------------ }

interface

uses
  LearnDemo.Canvas,
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.Learn.SIFT, Z.Learn.KDTree,
  Z.Learn.Type_LIB;

const
  IMAGE_CARD_SIZE = 80;
  IMAGE_FEATURE_DIM = 128;
  IMAGE_TOP_K = 3;

type
  TIntArray = array of Integer;

  TGalleryItem = record
    Id: Integer;
    ClassId: Integer;
    Name: string;
    Image: TMRaster;
    Feature: TFeature;
  end;

  TGalleryArray = array of TGalleryItem;

  TQueryItem = record
    Id: Integer;
    ClassId: Integer;
    Name: string;
    AngleDeg: Double;
    Scale: Double;
    Brightness: Double;
    Image: TMRaster;
    Feature: TFeature;
    PredictedId: Integer;
    PredictedClass: Integer;
    KdVotes: Integer;
    KdRatio: Double;
    Inliers: Integer;
    Correct: Boolean;
    TopK: array of Integer;
  end;

  TQueryArray = array of TQueryItem;

  TRetrievalResult = record
    GalleryCount: Integer;
    QueryCount: Integer;
    RecallAt1: Double;
    RecallAt3: Double;
    KdRecallAt1: Double;
    MeanInliers: Double;
    MeanKdRatio: Double;
    GalleryBuildMs: Integer;
    SearchMs: Integer;
    Summary: string;
  end;

function ImageClassName(const ClassId: Integer): string;
function GenerateGallery(const Count, Seed: Integer;
  out Gallery: TGalleryArray): Boolean;
function GenerateQueries(const Gallery: TGalleryArray; const Seed: Integer;
  out Queries: TQueryArray): Boolean;
function RunRetrieval(const Gallery: TGalleryArray;
  var Queries: TQueryArray; out Result_: TRetrievalResult): Boolean;
function BuildRetrievalChart(const Gallery: TGalleryArray;
  const Queries: TQueryArray; const Result_: TRetrievalResult;
  const Width, Height: Integer): TLearnCanvas;
procedure ReleaseGallery(var Gallery: TGalleryArray);
procedure ReleaseQueries(var Queries: TQueryArray);
{ Builds the synthetic gallery, runs the retrieval benchmark and renders the
  page.  Gallery and query images are released here. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;

implementation

type
  TByteMap = array of array of Byte;

const
  CLASS_NAMES: array [0 .. 5] of string =
    ('Ring', 'Bars', 'Cross', 'Frame', 'Stairs', 'Checker');

function ImageClassName(const ClassId: Integer): string;
begin
  if (ClassId >= 0) and (ClassId < Length(CLASS_NAMES)) then
      Result := CLASS_NAMES[ClassId]
  else
      Result := 'Unknown';
end;

function ClampByte(const Value: Double): Byte;
begin
  if Value <= 0 then
      Result := 0
  else if Value >= 255 then
      Result := 255
  else
      Result := Byte(Round(Value));
end;

procedure FillCircle(var Map: TByteMap; const CX, CY, Radius: Integer;
  const Value: Byte);
var
  X, Y: Integer;
begin
  for Y := Max(0, CY - Radius) to Min(High(Map), CY + Radius) do
    for X := Max(0, CX - Radius) to Min(High(Map[0]), CX + Radius) do
      if Sqr(X - CX) + Sqr(Y - CY) <= Sqr(Radius) then
          Map[Y, X] := Value;
end;

procedure FillRectangle(var Map: TByteMap; const X0, Y0, X1, Y1: Integer;
  const Value: Byte);
var
  X, Y: Integer;
begin
  for Y := Max(0, Y0) to Min(High(Map), Y1) do
    for X := Max(0, X0) to Min(High(Map[0]), X1) do
        Map[Y, X] := Value;
end;

procedure DrawThickLine(var Map: TByteMap; const X0, Y0, X1, Y1,
  Radius: Integer; const Value: Byte);
var
  I, Steps, X, Y: Integer;
  T: Double;
begin
  Steps := Max(Abs(X1 - X0), Abs(Y1 - Y0));
  if Steps = 0 then
    begin
      FillCircle(Map, X0, Y0, Radius, Value);
      Exit;
    end;
  for I := 0 to Steps do
    begin
      T := I / Steps;
      X := Round(X0 + (X1 - X0) * T);
      Y := Round(Y0 + (Y1 - Y0) * T);
      FillCircle(Map, X, Y, Radius, Value);
    end;
end;

function MakeCard(const Size, ClassId, Seed: Integer): TByteMap;
var
  X, Y, I: Integer;
  V: Double;
begin
  SetLength(Result, Size, Size);
  RandSeed := Seed;

  { A low-frequency background prevents the card from being a flat binary
    image; SIFT needs measurable gradients, not just isolated hard edges. }
  for Y := 0 to Size - 1 do
    for X := 0 to Size - 1 do
      begin
        V := 42 + 10 * Sin((X + Y) * 0.080) + 7 * Cos((X - Y) * 0.120);
        Result[Y, X] := ClampByte(V);
      end;

  case ClassId of
    0:
      begin
        DrawThickLine(Result, Size div 2, 10, Size div 2, Size - 10, 3, 220);
        for I := 0 to 31 do
            FillCircle(Result,
              Size div 2 + Round(28 * Cos(I * 2 * Pi / 32)),
              Size div 2 + Round(28 * Sin(I * 2 * Pi / 32)), 4, 205);
        FillCircle(Result, Size - 15, 15, 6, 235);
      end;
    1:
      begin
        FillRectangle(Result, 10, 17, Size - 11, 23, 225);
        FillRectangle(Result, 10, Size div 2 - 3, Size - 11, Size div 2 + 3, 225);
        FillRectangle(Result, 10, Size - 24, Size - 11, Size - 18, 225);
        FillCircle(Result, Size div 2, Size div 2, 10, 245);
      end;
    2:
      begin
        DrawThickLine(Result, 11, 11, Size - 12, Size - 12, 4, 225);
        DrawThickLine(Result, Size - 12, 11, 11, Size - 12, 4, 225);
        FillCircle(Result, Size div 2, Size div 2, 8, 245);
      end;
    3:
      begin
        FillRectangle(Result, 12, 12, Size - 13, 17, 225);
        FillRectangle(Result, 12, Size - 18, Size - 13, Size - 13, 225);
        FillRectangle(Result, 12, 12, 17, Size - 13, 225);
        FillRectangle(Result, Size - 18, 12, Size - 13, Size - 13, 225);
        FillCircle(Result, Size div 2, Size div 2, 13, 245);
        FillCircle(Result, Size div 2, Size div 2, 5, 45);
      end;
    4:
      begin
        FillRectangle(Result, 10, 60, Size - 11, 67, 225);
        FillRectangle(Result, 10, 46, 35, 53, 225);
        FillRectangle(Result, 35, 32, 55, 39, 225);
        FillRectangle(Result, 55, 18, Size - 11, 25, 225);
        FillCircle(Result, Size - 19, Size - 18, 7, 245);
      end;
  else
    begin
      FillRectangle(Result, 12, 12, 36, 36, 225);
      FillRectangle(Result, 44, 12, 68, 36, 40);
      FillRectangle(Result, 12, 44, 36, 68, 40);
      FillRectangle(Result, 44, 44, 68, 68, 225);
      FillCircle(Result, Size div 2, Size div 2, 9, 150);
    end;
  end;

  { Deterministic speckles add local keypoints without changing the class
    identity; the query transform carries them along with the symbol. }
  for I := 0 to 9 do
      FillCircle(Result, 5 + Random(Size - 10), 5 + Random(Size - 10),
        1 + Random(2), 170);
end;

function MapToRaster(const Map: TByteMap): TMRaster;
var
  X, Y: Integer;
  V: Byte;
begin
  Result := NewRaster();
  Result.SetSize(Length(Map[0]), Length(Map));
  for Y := 0 to High(Map) do
    for X := 0 to High(Map[0]) do
      begin
        V := Map[Y, X];
        Result.Pixel[X, Y] := RasterColor(V, V, V, 255);
      end;
end;

function SampleBilinear(const Map: TByteMap; const X, Y: Double): Byte;
var
  X0, Y0, X1, Y1: Integer;
  FX, FY, A, B: Double;
begin
  X0 := Floor(X);
  Y0 := Floor(Y);
  X1 := X0 + 1;
  Y1 := Y0 + 1;
  FX := X - X0;
  FY := Y - Y0;
  X0 := EnsureRange(X0, 0, High(Map[0]));
  X1 := EnsureRange(X1, 0, High(Map[0]));
  Y0 := EnsureRange(Y0, 0, High(Map));
  Y1 := EnsureRange(Y1, 0, High(Map));
  A := Map[Y0, X0] * (1 - FX) + Map[Y0, X1] * FX;
  B := Map[Y1, X0] * (1 - FX) + Map[Y1, X1] * FX;
  Result := ClampByte(A * (1 - FY) + B * FY);
end;

function TransformCard(const Source: TByteMap; const AngleDeg, Scale,
  Brightness: Double): TByteMap;
var
  Width, Height, X, Y: Integer;
  CX, CY, DX, DY, SX, SY, CA, SA: Double;
begin
  Height := Length(Source);
  Width := Length(Source[0]);
  SetLength(Result, Height, Width);
  CX := (Width - 1) / 2;
  CY := (Height - 1) / 2;
  CA := Cos(AngleDeg * Pi / 180);
  SA := Sin(AngleDeg * Pi / 180);

  { Inverse mapping: for every destination pixel, find the source sample.
    This avoids holes that a forward scatter would leave after rotation. }
  for Y := 0 to Height - 1 do
    for X := 0 to Width - 1 do
      begin
        DX := (X - CX) / Scale;
        DY := (Y - CY) / Scale;
        SX := CX + DX * CA + DY * SA;
        SY := CY - DX * SA + DY * CA;
        Result[Y, X] := ClampByte(SampleBilinear(Source, SX, SY) + Brightness);
      end;
end;

function GenerateGallery(const Count, Seed: Integer;
  out Gallery: TGalleryArray): Boolean;
var
  I: Integer;
  Map: TByteMap;
begin
  Result := False;
  SetLength(Gallery, 0);
  if (Count < 1) or (Count > Length(CLASS_NAMES)) then
      Exit;

  SetLength(Gallery, Count);
  try
    for I := 0 to Count - 1 do
      begin
        Map := MakeCard(IMAGE_CARD_SIZE, I, Seed + I * 37);
        Gallery[I].Id := I;
        Gallery[I].ClassId := I;
        Gallery[I].Name := ImageClassName(I);
        Gallery[I].Image := MapToRaster(Map);
        Gallery[I].Feature := TFeature.CreateWithRaster(Gallery[I].Image);
        SetLength(Map, 0, 0);
      end;
    Result := True;
  except
    ReleaseGallery(Gallery);
    raise;
  end;
end;

function GenerateQueries(const Gallery: TGalleryArray; const Seed: Integer;
  out Queries: TQueryArray): Boolean;
var
  I: Integer;
  BaseMap, QueryMap: TByteMap;
begin
  Result := False;
  SetLength(Queries, 0);
  if Length(Gallery) = 0 then
      Exit;

  SetLength(Queries, Length(Gallery));
  try
    for I := 0 to Length(Gallery) - 1 do
      begin
        BaseMap := MakeCard(IMAGE_CARD_SIZE, Gallery[I].ClassId, Seed + I * 37);
        Queries[I].AngleDeg := 10 + 7 * I;
        Queries[I].Scale := 0.92 + 0.03 * I;
        Queries[I].Brightness := 6 + (I mod 3) * 2;
        QueryMap := TransformCard(BaseMap, Queries[I].AngleDeg,
          Queries[I].Scale, Queries[I].Brightness);
        Queries[I].Id := I;
        Queries[I].ClassId := Gallery[I].ClassId;
        Queries[I].Name := Gallery[I].Name;
        Queries[I].Image := MapToRaster(QueryMap);
        Queries[I].Feature := TFeature.CreateWithRaster(Queries[I].Image);
        Queries[I].PredictedId := -1;
        Queries[I].PredictedClass := -1;
        Queries[I].KdVotes := 0;
        Queries[I].KdRatio := 0;
        Queries[I].Inliers := 0;
        Queries[I].Correct := False;
        SetLength(Queries[I].TopK, 0);
        SetLength(BaseMap, 0, 0);
        SetLength(QueryMap, 0, 0);
      end;
    Result := True;
  except
    ReleaseQueries(Queries);
    raise;
  end;
end;

function BuildDescriptorTree(const Gallery: TGalleryArray;
  out Tree: TKDTree; out DataList: TKDTreeDataList): Boolean;
var
  I, K, D: Integer;
  V: TKDTree_Vec;
begin
  Result := False;
  Tree := nil;
  DataList := nil;
  if Length(Gallery) = 0 then
      Exit;

  DataList := TKDTreeDataList.Create;
  Tree := TKDTree.Create(IMAGE_FEATURE_DIM);
  try
    for I := 0 to Length(Gallery) - 1 do
      for K := 0 to Gallery[I].Feature.Count - 1 do
        begin
          { A fresh vector per descriptor is intentional: TKDTreeDataList keeps
            the dynamic array, and reusing one buffer would rely on
            copy-on-write behaviour that is easy to break later. }
          SetLength(V, IMAGE_FEATURE_DIM);
          for D := 0 to IMAGE_FEATURE_DIM - 1 do
              V[D] := Gallery[I].Feature[K]^.descriptor[D];
          DataList.Add(V, IntToStr(I));
        end;
    DataList.Build(Tree);
    Result := Tree.Count > 0;
  except
    DisposeObject(Tree);
    DisposeObject(DataList);
    Tree := nil;
    DataList := nil;
    raise;
  end;
end;

procedure SortTopK(const Votes: array of Integer; const Count: Integer;
  var Top: TIntArray);
var
  I, J, T: Integer;
begin
  SetLength(Top, Count);
  for I := 0 to Count - 1 do
      Top[I] := I;
  for I := 0 to Count - 2 do
    for J := I + 1 to Count - 1 do
      if (Votes[Top[J]] > Votes[Top[I]]) or
        ((Votes[Top[J]] = Votes[Top[I]]) and (Top[J] < Top[I])) then
        begin
          T := Top[I];
          Top[I] := Top[J];
          Top[J] := T;
        end;
end;

function RunRetrieval(const Gallery: TGalleryArray;
  var Queries: TQueryArray; out Result_: TRetrievalResult): Boolean;
var
  Tree: TKDTree;
  DataList: TKDTreeDataList;
  Votes: array of Integer;
  Top: TIntArray;
  Node: PKDTree_Node;
  V: TKDTree_Vec;
  MI: TArrayMatchInfo;
  I, K, D, TopCount, Hit1, Hit3, TotalInliers: Integer;
  StartTick: TTimeTick;
  GalleryCount: Integer;
begin
  Result := False;
  Result_ := Default(TRetrievalResult);
  if Length(Gallery) = 0 then
      Exit;
  if Length(Queries) = 0 then
      Exit;

  GalleryCount := Length(Gallery);
  if not BuildDescriptorTree(Gallery, Tree, DataList) then
      Exit;
  try
    Result_.GalleryCount := GalleryCount;
    Result_.QueryCount := Length(Queries);
    StartTick := GetTimeTick;
    Hit1 := 0;
    Hit3 := 0;
    TotalInliers := 0;
    Result_.MeanKdRatio := 0;
    SetLength(Votes, GalleryCount);

    for I := 0 to Length(Queries) - 1 do
      begin
        FillChar(Votes[0], GalleryCount * SizeOf(Integer), 0);
        for K := 0 to Queries[I].Feature.Count - 1 do
          begin
            SetLength(V, IMAGE_FEATURE_DIM);
            for D := 0 to IMAGE_FEATURE_DIM - 1 do
                V[D] := Queries[I].Feature[K]^.descriptor[D];
            Node := Tree.Search(V);
            if Node <> nil then
                { The KD-tree token is the gallery id stored as text.  Delphi
                  converts TPascalString to string implicitly; FPC resolves the
                  operator to UnicodeString only, so the conversion is explicit
                  (and UTF-8 encoded) before StrToInt sees it. }
                Inc(Votes[StrToInt(UTF8Encode(Node^.Vec^.Token.Text))]);
          end;

        if GalleryCount < IMAGE_TOP_K then
            TopCount := GalleryCount
        else
            TopCount := IMAGE_TOP_K;
        SortTopK(Votes, GalleryCount, Top);

        { The top-1 vote count is the KDTree candidate score.  The SIFT
          one-to-one matcher below is a separate verification, not a second
          vote source, so a bad candidate cannot be rescued by the same tree. }
        Queries[I].PredictedId := Top[0];
        Queries[I].PredictedClass := Gallery[Top[0]].ClassId;
        Queries[I].KdVotes := Votes[Top[0]];
        if Queries[I].Feature.Count > 0 then
            Queries[I].KdRatio := Votes[Top[0]] / Queries[I].Feature.Count
        else
            Queries[I].KdRatio := 0;
        Queries[I].Correct := Queries[I].PredictedClass = Queries[I].ClassId;
        Result_.MeanKdRatio := Result_.MeanKdRatio + Queries[I].KdRatio;

        SetLength(Queries[I].TopK, TopCount);
        for K := 0 to TopCount - 1 do
            Queries[I].TopK[K] := Top[K];

        Queries[I].Inliers := MatchFeature(Queries[I].Feature,
          Gallery[Top[0]].Feature, MI);
        TotalInliers := TotalInliers + Queries[I].Inliers;

        if Queries[I].Correct then
            Inc(Hit1);
        for K := 0 to TopCount - 1 do
          if Gallery[Top[K]].ClassId = Queries[I].ClassId then
            begin
              Inc(Hit3);
              Break;
            end;
      end;

    Result_.RecallAt1 := Hit1 / Length(Queries);
    Result_.RecallAt3 := Hit3 / Length(Queries);
    Result_.KdRecallAt1 := Result_.RecallAt1;
    Result_.MeanInliers := TotalInliers / Length(Queries);
    Result_.MeanKdRatio := Result_.MeanKdRatio / Length(Queries);
    Result_.SearchMs := GetTimeTick - StartTick;
    Result_.Summary := Format(
      'gallery=%d  queries=%d  recall@1=%.1f%%  recall@3=%.1f%%  mean inliers=%.1f',
      [Result_.GalleryCount, Result_.QueryCount, Result_.RecallAt1 * 100,
      Result_.RecallAt3 * 100, Result_.MeanInliers]);
    Result := True;
  finally
    DisposeObject(Tree);
    DisposeObject(DataList);
  end;
end;

function BuildRetrievalChart(const Gallery: TGalleryArray;
  const Queries: TQueryArray; const Result_: TRetrievalResult;
  const Width, Height: Integer): TLearnCanvas;
const
  CARD_W = 292;
  CARD_H = 264;
  MARGIN_X = 24;
  TOP_Y = 92;
  IMG_SIZE = 144;
var
  I, Col, Row, X, Y: Integer;
  Border, TitleColor, Muted: TRasterColor;
  SrcRect, DestRect: TRectV2;
  LabelText: string;
begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, RasterColor(14, 18, 26, 255));
  Result.DrawText('SIFT + KDTree image retrieval', 20, 14, 22,
    RasterColor(235, 240, 250, 255));
  Result.DrawText(Result_.Summary, 20, 48, 13,
    RasterColor(180, 190, 210, 255));
  Result.DrawText('Green border = top-1 class correct. Inliers are Lowe-ratio matches.',
    20, 68, 12, RasterColor(130, 145, 170, 255));

  for I := 0 to Length(Queries) - 1 do
    begin
      Col := I mod 3;
      Row := I div 3;
      X := MARGIN_X + Col * (CARD_W + 12);
      Y := TOP_Y + Row * (CARD_H + 12);
      if Queries[I].Correct then
          Border := RasterColor(72, 214, 128, 255)
      else
          Border := RasterColor(255, 92, 92, 255);
      Result.FillRect(X, Y, X + CARD_W, Y + CARD_H,
        RasterColor(22, 28, 40, 255));
      { DrawRect expects TRect/TRectV2, not four integer coordinates; four
        thin FillRect calls keep this portable across the raster API versions. }
      Result.FillRect(X, Y, X + CARD_W, Y + 2, Border);
      Result.FillRect(X, Y + CARD_H - 2, X + CARD_W, Y + CARD_H, Border);
      Result.FillRect(X, Y, X + 2, Y + CARD_H, Border);
      Result.FillRect(X + CARD_W - 2, Y, X + CARD_W, Y + CARD_H, Border);

      SrcRect := RectV2(0, 0, Queries[I].Image.Width, Queries[I].Image.Height);
      DestRect := RectV2(X + 14, Y + 14, X + 14 + IMG_SIZE,
        Y + 14 + IMG_SIZE);
      { ProjectionTo is the raster-level scale/blit used by the renderer;
        unlike Draw, it takes an explicit destination rectangle and therefore
        fills the whole card image area without transparent margins. }
      Result.DrawRaster(Queries[I].Image, SrcRect, DestRect, True, 1.0);
      Result.FillRect(X + 14, Y + 14, X + 14 + IMG_SIZE, Y + 16,
        RasterColor(70, 80, 98, 255));
      Result.FillRect(X + 14, Y + 14 + IMG_SIZE - 2, X + 14 + IMG_SIZE,
        Y + 14 + IMG_SIZE, RasterColor(70, 80, 98, 255));
      Result.FillRect(X + 14, Y + 14, X + 16, Y + 14 + IMG_SIZE,
        RasterColor(70, 80, 98, 255));
      Result.FillRect(X + 14 + IMG_SIZE - 2, Y + 14, X + 14 + IMG_SIZE,
        Y + 14 + IMG_SIZE, RasterColor(70, 80, 98, 255));

      TitleColor := RasterColor(235, 240, 250, 255);
      Muted := RasterColor(168, 180, 200, 255);
      Result.DrawText(Format('Q%d  %s', [Queries[I].Id, Queries[I].Name]),
        X + IMG_SIZE + 26, Y + 14, 13, TitleColor);
      Result.DrawText(Format('top1: %s', [ImageClassName(Queries[I].PredictedClass)]),
        X + IMG_SIZE + 26, Y + 42, 12, Muted);
      Result.DrawText(Format('inliers: %d', [Queries[I].Inliers]),
        X + IMG_SIZE + 26, Y + 66, 12, Muted);
      Result.DrawText(Format('KD votes: %d', [Queries[I].KdVotes]),
        X + IMG_SIZE + 26, Y + 90, 12, Muted);
      Result.DrawText(Format('KD ratio: %.1f%%', [Queries[I].KdRatio * 100]),
        X + IMG_SIZE + 26, Y + 114, 12, Muted);

      if Queries[I].Correct then
          LabelText := 'MATCH'
      else
          LabelText := 'RETRIEVAL ERROR';
      Result.DrawText(LabelText, X + IMG_SIZE + 26, Y + 142, 12, Border);

      if Length(Queries[I].TopK) >= 3 then
          Result.DrawText(Format('top3: %s / %s / %s', [
            ImageClassName(Gallery[Queries[I].TopK[0]].ClassId),
            ImageClassName(Gallery[Queries[I].TopK[1]].ClassId),
            ImageClassName(Gallery[Queries[I].TopK[2]].ClassId)]),
            X + 14, Y + IMG_SIZE + 24, 11, Muted)
      else if Length(Queries[I].TopK) > 0 then
          Result.DrawText(Format('top1: %s', [
            ImageClassName(Gallery[Queries[I].TopK[0]].ClassId)]),
            X + 14, Y + IMG_SIZE + 24, 11, Muted);
      Result.DrawText(Format('angle=%.1f  scale=%.2f', [Queries[I].AngleDeg,
        Queries[I].Scale]), X + 14, Y + IMG_SIZE + 44, 11, Muted);
    end;
end;

procedure ReleaseGallery(var Gallery: TGalleryArray);
var
  I: Integer;
begin
  for I := 0 to Length(Gallery) - 1 do
    begin
      DisposeObject(Gallery[I].Feature);
      DisposeObject(Gallery[I].Image);
    end;
  SetLength(Gallery, 0);
end;

procedure ReleaseQueries(var Queries: TQueryArray);
var
  I: Integer;
begin
  for I := 0 to Length(Queries) - 1 do
    begin
      DisposeObject(Queries[I].Feature);
      DisposeObject(Queries[I].Image);
    end;
  SetLength(Queries, 0);
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Gallery: TGalleryArray;
  Queries: TQueryArray;
  R: TRetrievalResult;
  OK: Boolean;
  BuildStart: TTimeTick;
begin
  Result := nil;
  BuildStart := GetTimeTick;
  OK := GenerateGallery(6, 20261124, Gallery);
  if OK then
      OK := GenerateQueries(Gallery, 20261124, Queries);
  if OK then
      OK := RunRetrieval(Gallery, Queries, R);
  try
    if not OK then
        Exit;
    R.GalleryBuildMs := Integer(GetTimeTick - BuildStart) - R.SearchMs;
    Result := BuildRetrievalChart(Gallery, Queries, R, Width, Height);
  finally
    ReleaseQueries(Queries);
    ReleaseGallery(Gallery);
  end;
end;

function RunSelfTest: string;
var
  Gallery: TGalleryArray;
  Queries: TQueryArray;
  R: TRetrievalResult;
  SL: TStringList;
  OK: Boolean;
  Pass: Boolean;
  BuildStart: TTimeTick;
  I: Integer;
begin
  BuildStart := GetTimeTick;
  OK := GenerateGallery(6, 20261124, Gallery);
  if OK then
      OK := GenerateQueries(Gallery, 20261124, Queries);
  if OK then
      OK := RunRetrieval(Gallery, Queries, R);
  if OK then
      R.GalleryBuildMs := Integer(GetTimeTick - BuildStart) - R.SearchMs;

  { Synthetic data is expected to be near-perfect; anything below 0.8 means
    either the transform or the descriptor path regressed.  The threshold is
    deliberately higher than a trivial six-class baseline (0.167). }
  Pass := OK and (R.RecallAt1 >= 0.80) and (R.RecallAt3 >= 0.90) and
    (R.MeanInliers >= 40);

  SL := TStringList.Create;
  try
    SL.Add('IMAGE_RETRIEVAL_SELFTEST');
    SL.Add(Format('gallery=%d', [Length(Gallery)]));
    SL.Add(Format('queries=%d', [Length(Queries)]));
    SL.Add(Format('model_ok=%s', [BoolToStr(OK, True)]));
    if OK then
      begin
        SL.Add(Format('recall_at_1=%.4f', [R.RecallAt1]));
        SL.Add(Format('recall_at_3=%.4f', [R.RecallAt3]));
        SL.Add(Format('kd_recall_at_1=%.4f', [R.KdRecallAt1]));
        SL.Add(Format('mean_inliers=%.2f', [R.MeanInliers]));
        SL.Add(Format('mean_kd_ratio=%.4f', [R.MeanKdRatio]));
        SL.Add(Format('gallery_build_ms=%d', [R.GalleryBuildMs]));
        SL.Add(Format('search_ms=%d', [R.SearchMs]));
        for I := 0 to Length(Queries) - 1 do
            SL.Add(Format('query%d=%s/%s/inliers=%d/votes=%d', [
              Queries[I].Id, ImageClassName(Queries[I].ClassId),
              ImageClassName(Queries[I].PredictedClass),
              Queries[I].Inliers, Queries[I].KdVotes]));
      end;
    SL.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    SL.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := SL.Text;
  finally
    SL.Free;
    ReleaseQueries(Queries);
    ReleaseGallery(Gallery);
  end;
end;

end.

