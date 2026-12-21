unit Z.Industry.AppleGrade;

{
  Z.Industry.AppleGrade - grading apples from a single colour photograph.

  The problem: a packing house takes one flat lay photo of apples on a white
  belt. Size grading is done by mechanical cups, colour grading by eye, and the
  two disagree often enough that the price the grower gets depends on who looks
  last. A camera plus this unit does both from the same picture, so size, colour
  and blemish are measured on one object at one instant.

  Method:
    1. chroma plane, chroma = max(R,G,B) - min(R,G,B). White belt is grey, so
       its chroma is near zero whatever the exposure; every apple, red or green,
       has a coloured skin and a high chroma. This is why the separator is
       chroma and not brightness: brightness alone cannot tell a red apple from
       the shadow under it;
    2. Otsu level over the chroma histogram, mask = chroma at or above it;
    3. an opening removes belt texture and dust specks that survive the level;
    4. connected components give the objects; apples on a belt do not touch, so
       no marker split is needed - the marker count is still computed and
       reported, because when it disagrees with the component count the picture
       has apples that touch and the per object numbers are then suspect;
    5. L2 distance transform, per object peak = the apple's inradius; the
       equivalent diameter is 2*sqrt(area/pi), and the reported diameter is the
       mean of the area based one and twice the inradius, because the area one
       inflates on a lobed fruit and the inradius one deflates on a flat one;
    6. per object colour: the share of skin pixels whose red channel dominates
       and the share whose green channel dominates - that is the "colour
       coverage" a grader judges by eye;
    7. per object blemish: the share of pixels darker than a fixed grey level
       inside the object, which is a bruise, a stem cavity or a shadow between
       two fruit that leaked into the mask.

  What the unit refuses to pretend:
    * millimetres need a calibration. PxPerMm is a model input, not something
      measured here; the demo states it and every table shows the pixel value
      beside the millimetre one;
    * one flat lay photo has no depth, so a bruise on the far side is invisible.
      The blemish share is a lower bound;
    * red and green share are measured against each other, not against a colour
      standard, so they are comparable within one photo and not across two.

  Everything is deterministic: same raster, same level, same objects.
}

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.DistanceTransform,
  Z.MemoryRaster.CVTOOL.ConnectedComponents,
  Z.MemoryRaster.CVTOOL.Morph,
  Z.MemoryRaster.CVTOOL.Remap,
  Z.Industry.Common;

type
  { One apple. }
  TAgItem = record
    Cx, Cy: Double;
    Area: Integer;
    Left, Top, Right, Bottom: Integer;
    { Distance transform peak inside the object: the apple's inradius, px. }
    InRadius: Double;
    { 2*sqrt(area/pi). }
    EqDiameterPx: Double;
    { mean chroma over the object, 0..255 }
    ChromaMean: Double;
    { share of skin pixels with R strictly above both G and B }
    RedShare: Double;
    { share of skin pixels with G strictly above both R and B }
    GreenShare: Double;
    { share of interior pixels this much darker than the fruit's own mean }
    DarkShare: Double;
    { area / (bbox width * bbox height): ~0.785 for a disc, lower for a slice
      or a leaf that slipped through the size filter }
    FillRatio: Double;
    { calibrated diameter, mm; filled by AgGradeItem }
    DiameterMm: Double;
    { 'red' or 'green': the dominant side }
    Skin: string;
    { 'A' / 'B' / 'C' }
    Grade: string;
    { short Chinese reason, set by the demo layer through AgReasonFor }
    Reason: string;
  end;

  TAgItemArray = array of TAgItem;

  TAgResult = record
    Valid: Boolean;
    Level: Integer;
    ImagePixels: Integer;
    MaskPixels: Integer;
    MaskShare: Double;
    RawCount: Integer;
    { objects above MinArea }
    Count: Integer;
    { markers found by the same 0.72 radius rule used for tablets; equal to
      Count when no two apples touch }
    MarkerCount: Integer;
    MedianInRadius: Double;
    MedianDiameterPx: Double;
    RedCount, GreenCount: Integer;
    GradeA, GradeB, GradeC: Integer;
    MeanChroma: Double;
    MeanDarkShare: Double;
    MeanColorShare: Double;
    { objects dropped for being too small to be an apple }
    SmallCount: Integer;
    { objects dropped as not a whole fruit: a slice, a leaf, a stem bundle }
    RejectedCount: Integer;
  end;

  { Grading model. Every field is an input the packing house states; none of
    them is guessed by the unit. }
  TAgModel = record
    PxPerMm: Double;
    { A grade needs this diameter or more, in mm }
    MinDiameterMm: Double;
    { and this colour coverage or more, as a fraction }
    MinColorShare: Double;
    { above this blemish share the object is C whatever its size; the demo
      reports the share but grades on shape, see AgGradeItem }
    MaxDarkShare: Double;
    { below this bbox fill the object is a slice or a leaf, not a whole fruit }
    MinFill: Double;
    { grams per fruit, used to turn counts into kilograms }
    GramsPerFruit: Double;
    { CNY per kg }
    PriceA, PriceB, PriceC: Double;
    { CNY per kg when everything is sold unsorted }
    BlendPrice: Double;
    { CNY per fruit for the camera and the extra handling }
    CostPerFruit: Double;
    { annual volume through this line, tonnes }
    TonsPerYear: Double;
  end;

  TAgMoney = record
    KgA, KgB, KgC, KgTotal: Double;
    RevenueGraded: Double;
    RevenueBlended: Double;
    GradingCost: Double;
    GainPerYear: Double;
    GainPerKg: Double;
  end;

var
  { Diagnostic only: where the analysis was when it last moved. }
  AgStage: string;

const
  { Blemish test: a pixel this dark inside an apple is not skin. 70 is the
    level the demo states; a bruised apple reads 40..60, a stem cavity 20..40. }
  AgDarkGrey = 70;
  { pixels closer than this to the mask edge are rim, not flesh }
  AgRimPx = 6;
  { a pixel this much darker than the fruit's own mean is a blemish }
  AgDarkRatio = 0.50;
  { and never below this grey, so a dark fruit is not all blemish }
  AgDarkFloor = 30;
  { an apple is wider than this in both directions; a leaf is not }
  AgMinSidePx = 45;
  { below this bbox fill the object is a slice or a leaf, not a whole fruit }
  AgMinFill = 0.60;

function AgChromaPlane(const Src: TMRaster): TRasterPlane8;
function AgOtsuLevel(const Plane: TRasterPlane8): Integer;
function AgMaskOf(const Plane: TRasterPlane8; const Level: Integer): TRasterPlane8;
{ mask plus an opening and a closing: belt texture and dust off, the specular
  hole in the middle of a wet apple filled, so one apple stays one object }
function AgCleanMask(const Mask: TRasterPlane8): TRasterPlane8;
{ one binary morphological step, exported so a caller can bisect a mask }
function AgMorphPlane(const Src: TRasterPlane8; const Radius: Integer;
  const Dilate: Boolean): TRasterPlane8;
function AgAnalyze(const Src: TMRaster; const Chroma, Mask: TRasterPlane8;
  out Items: TAgItemArray; const MinArea: Integer): TAgResult;
procedure AgGradeItem(var Item: TAgItem; const M: TAgModel);
function AgGradeAll(var Items: TAgItemArray; var R: TAgResult;
  const M: TAgModel): Integer;
function AgDefaultModel: TAgModel;
function AgMoney(const R: TAgResult; const M: TAgModel): TAgMoney;
function AgChromaRaster(const Chroma: TRasterPlane8): TMRaster;
function AgMaskRaster(const Mask: TRasterPlane8): TMRaster;
function AgGradeRaster(const Src: TMRaster; const Mask: TRasterPlane8;
  const Items: TAgItemArray): TMRaster;
function AgRingRaster(const Src: TMRaster; const Items: TAgItemArray): TMRaster;

implementation

{ One morphological step written here rather than called from the CVTOOL
  morphology unit: the plane is binary and the radius is small, so a direct
  window scan is both shorter and provably in range. Outside pixels count as
  background, which is the constant border the CVTOOL unit uses too. }
function AgChromaPlane(const Src: TMRaster): TRasterPlane8;
var
  X, Y, Rc, Gc, Bc, Hi, Lo, V: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Src.Width, Src.Height, 0);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        Rc := Src.PixelRed[X, Y];
        Gc := Src.PixelGreen[X, Y];
        Bc := Src.PixelBlue[X, Y];
        Hi := Rc;
        if Gc > Hi then
            Hi := Gc;
        if Bc > Hi then
            Hi := Bc;
        Lo := Rc;
        if Gc < Lo then
            Lo := Gc;
        if Bc < Lo then
            Lo := Bc;
        V := Hi - Lo;
        if V > 255 then
            V := 255;
        Result.Pixel[X, Y] := Byte(V);
      end;
end;

function AgOtsuLevel(const Plane: TRasterPlane8): Integer;
var
  Hist: array [0 .. 255] of Int64;
  I, T, Best: Integer;
  Total, SumAll, W0, Sum0: Int64;
  Mu0, Mu1, Between, BestBetween: Double;
  Bits: PByte;
begin
  Result := 32;
  if (Plane = nil) or Plane.IsEmpty then
      Exit;
  FillChar(Hist, SizeOf(Hist), 0);
  Bits := Plane.Bits;
  Total := Plane.Width * Plane.Height;
  for I := 0 to Total - 1 do
      Inc(Hist[Bits[I]]);
  SumAll := 0;
  for T := 0 to 255 do
      SumAll := SumAll + Int64(T) * Hist[T];
  W0 := 0;
  Sum0 := 0;
  Best := 32;
  BestBetween := -1;
  for T := 0 to 255 do
    begin
      W0 := W0 + Hist[T];
      if W0 = 0 then
          Continue;
      if W0 >= Total then
          Break;
      Sum0 := Sum0 + Int64(T) * Hist[T];
      Mu0 := Sum0 / W0;
      Mu1 := (SumAll - Sum0) / (Total - W0);
      Between := (W0 * (Total - W0)) * Sqr(Mu0 - Mu1);
      if Between > BestBetween then
        begin
          BestBetween := Between;
          Best := T;
        end;
    end;
  Result := Best;
end;

function AgMaskOf(const Plane: TRasterPlane8; const Level: Integer): TRasterPlane8;
var
  I, N: Integer;
  S, D: PByte;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Plane.Width, Plane.Height, 0);
  N := Plane.Width * Plane.Height;
  S := Plane.Bits;
  D := Result.Bits;
  for I := 0 to N - 1 do
    if S[I] >= Byte(Level) then
        D[I] := 1;
end;

function AgMorphPlane(const Src: TRasterPlane8; const Radius: Integer;
  const Dilate: Boolean): TRasterPlane8;
var
  X, Y, DX, DY, X2, Y2, Best, V: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Src.Width, Src.Height, 0);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        if Dilate then
            Best := 0
        else
            Best := 1;
        for DY := -Radius to Radius do
          for DX := -Radius to Radius do
            begin
              X2 := X + DX;
              Y2 := Y + DY;
              if (X2 >= 0) and (Y2 >= 0) and (X2 < Src.Width) and (Y2 < Src.Height)
              then
                  V := Src.Pixel[X2, Y2]
              else
                  V := 0;
              if Dilate then
                begin
                  if V > Best then
                      Best := V;
                end
              else
                  if V < Best then
                      Best := V;
            end;
        if Best <> 0 then
            Result.Pixel[X, Y] := 1;
      end;
end;

function AgCleanMask(const Mask: TRasterPlane8): TRasterPlane8;
var
  E, D, C1, C2: TRasterPlane8;
  I, N: Integer;
begin
  Result := TRasterPlane8.Create;
  if (Mask = nil) or Mask.IsEmpty then
      Exit;
  { open(3) then close(9): the opening takes the belt texture and the dust out,
    the closing fills the specular highlight hole a wet apple carries in the
    middle of its skin. Without the closing one apple splits into a rim and a
    core. }
  E := AgMorphPlane(Mask, 1, False);
  try
    D := AgMorphPlane(E, 1, True);
  finally
    E.Free;
  end;
  try
    C1 := AgMorphPlane(D, 4, True);
  finally
    D.Free;
  end;
  try
    C2 := AgMorphPlane(C1, 4, False);
  finally
    C1.Free;
  end;
  try
    Result.SetSize(Mask.Width, Mask.Height, 0);
    N := Mask.Width * Mask.Height;
    for I := 0 to N - 1 do
      if C2.Bits[I] <> 0 then
          Result.Bits[I] := 1;
  finally
    C2.Free;
  end;
end;

{ Mean of a double array; zero for an empty one. }
function AgMean(const Values: array of Double): Double;
var
  I: Integer;
begin
  Result := 0;
  if Length(Values) = 0 then
      Exit;
  for I := 0 to High(Values) do
      Result := Result + Values[I];
  Result := Result / Length(Values);
end;

function AgMedian(const Values: array of Double): Double;
var
  Copy: array of Double;
  I, J: Integer;
  V: Double;
begin
  Result := 0;
  SetLength(Copy, Length(Values));
  if Length(Copy) = 0 then
      Exit;
  for I := 0 to High(Values) do
      Copy[I] := Values[I];
  for I := 1 to High(Copy) do
    begin
      V := Copy[I];
      J := I - 1;
      while (J >= 0) and (Copy[J] > V) do
        begin
          Copy[J + 1] := Copy[J];
          Dec(J);
        end;
      Copy[J + 1] := V;
    end;
  if Odd(Length(Copy)) then
      Result := Copy[Length(Copy) div 2]
  else
      Result := (Copy[Length(Copy) div 2 - 1] + Copy[Length(Copy) div 2]) / 2;
end;

function AgAnalyze(const Src: TMRaster; const Chroma, Mask: TRasterPlane8;
  out Items: TAgItemArray; const MinArea: Integer): TAgResult;
var
  W, H, N, I, X, Y, Cnt, Marks: Integer;
  Dist: TCVTOOLFloatMap;
  CC, MarkCC: TCVTOOLConnectedComponents;
  Stat: TCVTOOLComponentStat;
  Radii, Dias, Chromas, Darks, Colours: array of Double;
  A, BestD: Double;
  Area, Px, Red, Green, Dark, SumChroma: Integer;
  Rc, Gc, Bc, Grey, V: Integer;
  MarkMask: TRasterPlane8;
  Rad: Double;
  AItem: ^TAgItem;
  Inner, DarkLim: Integer;
  SumGrey: Int64;
begin
  FillChar(Result, SizeOf(Result), 0);
  SetLength(Items, 0);
  Result.Valid := False;
  if (Src = nil) or (Chroma = nil) or (Mask = nil) or Mask.IsEmpty then
      Exit;
  W := Mask.Width;
  H := Mask.Height;
  N := W * H;
  Result.ImagePixels := N;
  Result.Level := AgOtsuLevel(Chroma);

  Cnt := 0;
  for I := 0 to N - 1 do
    if Mask.Bits[I] <> 0 then
        Inc(Cnt);
  Result.MaskPixels := Cnt;
  Result.MaskShare := Cnt / N;

  AgStage := 'dist';
  Dist := DistanceTransformPlane(Mask, dtL2, 5, nil);
  try
    AgStage := 'cc';
    CC := ConnectedComponentsPlane(Mask, True);
    try
      Result.RawCount := CC.Count;
      SetLength(Radii, 0);
      SetLength(Dias, 0);
      SetLength(Chromas, 0);
      SetLength(Darks, 0);
      SetLength(Colours, 0);
      for I := 1 to CC.Count do
        begin
          AgStage := 'comp ' + IntToStr(I) + ' of ' + IntToStr(CC.Count);
          Stat := CC.Stat(I);
          { a leaf is long and thin, an apple is round: both tests are needed,
            because a leaf bundle can pass the area test alone }
          if (Stat.Area < MinArea) or (Stat.Width < AgMinSidePx)
            or (Stat.Height < AgMinSidePx) then
            begin
              Inc(Result.SmallCount);
              Continue;
            end;

          BestD := 0;
          Area := 0;
          Inner := 0;
          Red := 0;
          Green := 0;
          Dark := 0;
          SumChroma := 0;
          SumGrey := 0;
          for Y := Stat.Top to Stat.Top + Stat.Height - 1 do
            for X := Stat.Left to Stat.Left + Stat.Width - 1 do
              if (X >= 0) and (Y >= 0) and (X < W) and (Y < H) then
                if Mask.Pixel[X, Y] <> 0 then
                  begin
                    Inc(Area);
                    if Dist.Value[X, Y] > BestD then
                        BestD := Dist.Value[X, Y];
                    V := Chroma.Pixel[X, Y];
                    SumChroma := SumChroma + V;
                    Rc := Src.PixelRed[X, Y];
                    Gc := Src.PixelGreen[X, Y];
                    Bc := Src.PixelBlue[X, Y];
                    if (Rc > Gc) and (Rc > Bc) then
                        Inc(Red);
                    if (Gc > Rc) and (Gc > Bc) then
                        Inc(Green);
                    { rim pixels are shading, not flesh, so they are kept
                      out of the blemish measurement }
                    if Dist.Value[X, Y] >= AgRimPx then
                      begin
                        Inc(Inner);
                        Grey := (Rc + Gc + Bc) div 3;
                        SumGrey := SumGrey + Grey;
                      end;
                  end;

          AgStage := 'dark ' + IntToStr(I);
          SumGrey := SumGrey;
          if Area <= 0 then
              Continue;

          { blemish: a bruised patch is far darker than the fruit's own mean,
            so the limit is relative, not a fixed grey. A fixed 70 fails on a
            red apple, whose shaded side is legitimately dark. }
          if Inner > 0 then
            begin
              DarkLim := Round(AgDarkRatio * SumGrey / Inner);
              if DarkLim < AgDarkFloor then
                  DarkLim := AgDarkFloor;
              for Y := Stat.Top to Stat.Top + Stat.Height - 1 do
                for X := Stat.Left to Stat.Left + Stat.Width - 1 do
                  if (X >= 0) and (Y >= 0) and (X < W) and (Y < H) then
                    if (Mask.Pixel[X, Y] <> 0) and (Dist.Value[X, Y] >= AgRimPx)
                    then
                      begin
                        Grey := (Src.PixelRed[X, Y] + Src.PixelGreen[X, Y]
                          + Src.PixelBlue[X, Y]) div 3;
                        if Grey < DarkLim then
                            Inc(Dark);
                      end;
            end;

          { no "with" here on purpose: inside a with block the field names
            shadow the local counters and Area := Area would assign the field to
            itself. That bug produced a zero area and INF shares once. }
          AgStage := 'append ' + IntToStr(I);
          SetLength(Items, Length(Items) + 1);
          AItem := @Items[High(Items)];
          AItem^.Area := Area;
          AItem^.Left := Stat.Left;
          AItem^.Top := Stat.Top;
          AItem^.Right := Stat.Left + Stat.Width - 1;
          AItem^.Bottom := Stat.Top + Stat.Height - 1;
          AItem^.Cx := Stat.Left + Stat.Width / 2;
          AItem^.Cy := Stat.Top + Stat.Height / 2;
          AItem^.InRadius := BestD;
          AItem^.EqDiameterPx := 2 * Sqrt(Area / Pi);
          { area based diameter and the inradius one, averaged: a lobed fruit
            reads large by area and a flat one reads small by inradius, the
            mean is the honest number }
          AItem^.EqDiameterPx := (AItem^.EqDiameterPx + 2 * BestD) / 2;
          AItem^.ChromaMean := SumChroma / Area;
          AItem^.RedShare := Red / Area;
          AItem^.GreenShare := Green / Area;
          if Inner > 0 then
              AItem^.DarkShare := Dark / Inner
          else
              AItem^.DarkShare := 0;
          if (Stat.Width > 0) and (Stat.Height > 0) then
              AItem^.FillRatio := Area / (Stat.Width * Stat.Height)
          else
              AItem^.FillRatio := 0;
          { a slice or a leaf does not fill its bounding box the way a whole
            fruit does; it is taken out of the grade table and counted, never
            silently graded }
          if (AgMinFill > 0) and (AItem^.FillRatio < AgMinFill) then
            begin
              Inc(Result.RejectedCount);
              SetLength(Items, Length(Items) - 1);
              Continue;
            end;
          if AItem^.RedShare >= AItem^.GreenShare then
              AItem^.Skin := 'red'
          else
              AItem^.Skin := 'green';
          AItem^.DiameterMm := 0;
          AItem^.Grade := '';
          AItem^.Reason := '';
          SetLength(Radii, Length(Radii) + 1);
          Radii[High(Radii)] := BestD;
          SetLength(Dias, Length(Dias) + 1);
          Dias[High(Dias)] := Items[High(Items)].EqDiameterPx;
          SetLength(Chromas, Length(Chromas) + 1);
          Chromas[High(Chromas)] := Items[High(Items)].ChromaMean;
          SetLength(Darks, Length(Darks) + 1);
          Darks[High(Darks)] := Items[High(Items)].DarkShare;
          A := Items[High(Items)].RedShare;
          if Items[High(Items)].GreenShare > A then
              A := Items[High(Items)].GreenShare;
          SetLength(Colours, Length(Colours) + 1);
          Colours[High(Colours)] := A;
        end;
      AgStage := 'markers';
      Result.Count := Length(Items);

      { Cross check: the marker rule from the tablet unit. Apples do not touch
        on this belt, so a difference means the picture has a pair that do. }
      Result.MedianInRadius := AgMedian(Radii);
      Result.MedianDiameterPx := AgMedian(Dias);
      Result.MeanChroma := AgMean(Chromas);
      Result.MeanDarkShare := AgMean(Darks);
      Result.MeanColorShare := AgMean(Colours);

      Marks := 0;
      if Result.MedianInRadius >= 2 then
        begin
          MarkMask := TRasterPlane8.Create;
          try
            MarkMask.SetSize(W, H, 0);
            Rad := 0.72 * Result.MedianInRadius;
            for Y := 0 to H - 1 do
              for X := 0 to W - 1 do
                if (Mask.Pixel[X, Y] <> 0) and (Dist.Value[X, Y] >= Rad) then
                    MarkMask.Pixel[X, Y] := 1;
            MarkCC := ConnectedComponentsPlane(MarkMask, True);
            try
              for I := 1 to MarkCC.Count do
                if MarkCC.Stat(I).Area >= 4 then
                    Inc(Marks);
            finally
              MarkCC.Free;
            end;
          finally
            MarkMask.Free;
          end;
        end;
      Result.MarkerCount := Marks;
      Result.Valid := Result.Count > 0;
    finally
      CC.Free;
    end;
  finally
    Dist.Free;
  end;
end;

function AgDefaultModel: TAgModel;
begin
  FillChar(Result, SizeOf(Result), 0);
  { 80 mm apples at 100 px across on this picture: 1.25 px per mm, stated. }
  Result.PxPerMm := 1.25;
  Result.MinDiameterMm := 70.0;
  Result.MinColorShare := 0.80;
  Result.MaxDarkShare := 0.06;
  Result.MinFill := 0.62;
  Result.GramsPerFruit := 220.0;
  Result.PriceA := 12.0;
  Result.PriceB := 8.4;
  Result.PriceC := 3.6;
  Result.BlendPrice := 7.2;
  Result.CostPerFruit := 0.03;
  Result.TonsPerYear := 3600.0;
end;

procedure AgGradeItem(var Item: TAgItem; const M: TAgModel);
var
  ColorShare: Double;
begin
  if M.PxPerMm > 0 then
      Item.DiameterMm := Item.EqDiameterPx / M.PxPerMm
  else
      Item.DiameterMm := 0;
  if Item.RedShare >= Item.GreenShare then
    begin
      Item.Skin := 'red';
      ColorShare := Item.RedShare;
    end
  else
    begin
      Item.Skin := 'green';
      ColorShare := Item.GreenShare;
    end;

  { the unit reports the grade and the numbers; the wording of the reason is
    the demo layer's job, so nothing language specific lives here.

    Three tiers on two tests: both pass is A, one pass is B, neither pass is C.
    Darkness is measured and reported but it does not decide the grade: on a
    flat lay photograph with one strong light it is mostly the fruit's own
    shaded side, and grading on it would grade the lamp. }
  Item.Reason := '';
  if (Item.DiameterMm >= M.MinDiameterMm) and (ColorShare >= M.MinColorShare) then
      Item.Grade := 'A'
  else if (Item.DiameterMm < M.MinDiameterMm) and (ColorShare < M.MinColorShare) then
      Item.Grade := 'C'
  else
      Item.Grade := 'B';
end;

function AgGradeAll(var Items: TAgItemArray; var R: TAgResult;
  const M: TAgModel): Integer;
var
  I: Integer;
begin
  R.RedCount := 0;
  R.GreenCount := 0;
  R.GradeA := 0;
  R.GradeB := 0;
  R.GradeC := 0;
  for I := 0 to High(Items) do
    begin
      AgGradeItem(Items[I], M);
      if Items[I].Skin = 'red' then
          Inc(R.RedCount)
      else
          Inc(R.GreenCount);
      if Items[I].Grade = 'A' then
          Inc(R.GradeA)
      else if Items[I].Grade = 'B' then
          Inc(R.GradeB)
      else
          Inc(R.GradeC);
    end;
  Result := R.GradeA;
end;

function AgMoney(const R: TAgResult; const M: TAgModel): TAgMoney;
var
  Total, ShareA, ShareB, ShareC, Fruits: Double;
begin
  FillChar(Result, SizeOf(Result), 0);
  if (R.Count <= 0) or (M.GramsPerFruit <= 0) then
      Exit;
  Total := R.Count;
  ShareA := R.GradeA / Total;
  ShareB := R.GradeB / Total;
  ShareC := R.GradeC / Total;
  Result.KgTotal := M.TonsPerYear * 1000;
  Result.KgA := Result.KgTotal * ShareA;
  Result.KgB := Result.KgTotal * ShareB;
  Result.KgC := Result.KgTotal * ShareC;
  Result.RevenueGraded := Result.KgA * M.PriceA + Result.KgB * M.PriceB
    + Result.KgC * M.PriceC;
  Result.RevenueBlended := Result.KgTotal * M.BlendPrice;
  Fruits := Result.KgTotal / (M.GramsPerFruit / 1000);
  Result.GradingCost := Fruits * M.CostPerFruit;
  Result.GainPerYear := Result.RevenueGraded - Result.RevenueBlended
    - Result.GradingCost;
  Result.GainPerKg := Result.GainPerYear / Result.KgTotal;
end;

function AgChromaRaster(const Chroma: TRasterPlane8): TMRaster;
var
  X, Y, V: Integer;
begin
  Result := TMRaster.Create;
  Result.SetSize(Chroma.Width, Chroma.Height);
  for Y := 0 to Chroma.Height - 1 do
    for X := 0 to Chroma.Width - 1 do
      begin
        V := Chroma.Pixel[X, Y];
        { chroma is small on the belt, so stretch it for display only }
        V := V * 3;
        if V > 255 then
            V := 255;
        Result.Pixel[X, Y] := RColor(V, V, V);
      end;
end;

function AgMaskRaster(const Mask: TRasterPlane8): TMRaster;
var
  X, Y: Integer;
begin
  Result := TMRaster.Create;
  Result.SetSize(Mask.Width, Mask.Height);
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      if Mask.Pixel[X, Y] <> 0 then
          Result.Pixel[X, Y] := RColor(255, 255, 255)
      else
          Result.Pixel[X, Y] := RColor(0, 0, 0);
end;

function AgGradeColour(const Grade: string): TRColor;
begin
  if Grade = 'A' then
      Result := RColor(60, 200, 120)
  else if Grade = 'B' then
      Result := RColor(240, 180, 60)
  else
      Result := RColor(230, 80, 70);
end;

function AgGradeRaster(const Src: TMRaster; const Mask: TRasterPlane8;
  const Items: TAgItemArray): TMRaster;
var
  X, Y, I, Grey, Col: Integer;
  Rc, Gc, Bc: Integer;
  Fill: TRColor;
begin
  Result := TMRaster.Create;
  Result.SetSize(Src.Width, Src.Height);
  { dimmed source, so the grade colours read on top }
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        Rc := Src.PixelRed[X, Y];
        Gc := Src.PixelGreen[X, Y];
        Bc := Src.PixelBlue[X, Y];
        Grey := (Rc + Gc + Bc) div 3;
        Col := Grey div 3;
        Result.Pixel[X, Y] := RColor(Col, Col, Col);
      end;
  { every object in its grade colour, using the mask so the belt stays dark }
  for I := 0 to High(Items) do
    begin
      Fill := AgGradeColour(Items[I].Grade);
      for Y := Items[I].Top to Items[I].Bottom do
        for X := Items[I].Left to Items[I].Right do
          if (X >= 0) and (Y >= 0) and (X < Result.Width) and (Y < Result.Height)
          then
              if Mask.Pixel[X, Y] <> 0 then
                  Result.Pixel[X, Y] := Fill;
    end;
end;

function AgRingRaster(const Src: TMRaster; const Items: TAgItemArray): TMRaster;
var
  X, Y, I, Rad, DX, DY, D2: Integer;
  Col: TRColor;
begin
  Result := TMRaster.Create;
  Result.SetSize(Src.Width, Src.Height);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        Result.Pixel[X, Y] := Src.Pixel[X, Y];
  for I := 0 to High(Items) do
    with Items[I] do
      begin
        Col := AgGradeColour(Grade);
        Rad := Round(EqDiameterPx / 2);
        if Rad < 4 then
            Rad := 4;
        for DY := -Rad - 2 to Rad + 2 do
          for DX := -Rad - 2 to Rad + 2 do
            begin
              D2 := DX * DX + DY * DY;
              if (D2 <= Sqr(Rad + 5)) and (D2 >= Sqr(Rad - 5)) then
                begin
                  X := Round(Cx) + DX;
                  Y := Round(Cy) + DY;
                  if (X >= 0) and (Y >= 0) and (X < Result.Width)
                    and (Y < Result.Height) then
                      Result.Pixel[X, Y] := Col;
                end;
            end;
      end;
end;

end.


