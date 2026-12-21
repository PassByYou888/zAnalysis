{

  Z.Industry.DocDeskew - a scanned page that is not square on the bed.

  Archive scanning has one failure that shows up on every single page and that
  no OCR engine fixes afterwards: the sheet goes down a couple of degrees off,
  and every text line crosses the pixel grid at an angle.  A human straightens
  it by eye in the review tool, one sheet at a time; the OCR suffers when
  nobody does, because the line finder sees a ragged projection instead of
  clean rows.

  The measurement here is the classical one and it is exact:

    1  grey      - one luminance plane
    2  Otsu      - one level splits paper from everything else
    3  paper mask- the sheet is the bright side of that level
    4  ink mask  - every dark pixel that sits on the sheet is ink
    5  sweep     - rotate the ink by a candidate angle, project it onto rows,
                   and score the projection by how concentrated it becomes;
                   text lines only sharpen at the angle the paper really has
    6  rotate    - bilinear rotation by the winning angle
    7  crop      - keep the ink, drop the table
    8  lines     - row projection on the result: line count, line height,
                   margins, contrast, and whether the sheet has to be scanned
                   again
    9  money     - what the two seconds per sheet were costing

  Nothing is guessed: the angle comes from the pixels, and the model part
  (pages per year, seconds per sheet, rework price) prints its assumptions.

  Conventions: every angle is in degrees, positive turns the content
  counter-clockwise on screen.  Scores are the sum of the squared row counts.
}

unit Z.Industry.DocDeskew;

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.Geometry2D,
  Z.MemoryRaster, Z.MemoryRaster.CVTOOL.Base;

type
  TDdAnglePoint = record
    Angle: Double;
    Score: Double;
  end;

  TDdAngleArray = array of TDdAnglePoint;

  TDdLineStats = record
    Lines: Integer;
    MedianHeight: Double;
    MinHeight: Double;
    MaxHeight: Double;
    RowThreshold: Integer;
  end;

  TDdResult = record
    Valid: Boolean;
    Width, Height: Integer;
    GreyLevel: Integer;
    PaperLevel: Integer;
    PaperShare: Double;
    PageLeft, PageTop, PageRight, PageBottom: Integer;
    CoarseAngle, SkewAngle: Double;
    SharpZero, SharpBest: Double;
    CropLeft, CropTop, CropRight, CropBottom: Integer;
    CropWidth, CropHeight: Integer;
    InkShare: Double;
    ContrastLow, ContrastHigh: Double;
    MarginLeft, MarginRight, MarginTop, MarginBottom: Double;
    Lines: TDdLineStats;
    NeedsRescan: Boolean;
  end;

  TDdModel = record
    { the sheet must cover at least this much of the frame }
    MinPaperShare: Double;
    { angle search: coarse then fine }
    CoarseSpan: Double;
    CoarseStep: Double;
    FineSpan: Double;
    FineStep: Double;
    { the projection has to get at least this much sharper than at zero }
    MinSharpGain: Double;
    { white kept around the ink after cropping }
    MarginPadPx: Integer;
    { a row counts as a text row above this share of the crop width }
    RowShare: Double;
    { below this contrast the sheet is not worth OCR and goes back to the bed }
    MinContrast: Double;
    { residual angle that still bothers the OCR }
    MaxResidualAngle: Double;
  end;

  TDdMoney = record
    PagesPerYear: Double;
    SecondsPerPage: Double;
    YuanPerHour: Double;
    ReworkShare: Double;
    ReworkYuanPerPage: Double;
    AutoReworkShare: Double;
    SoftwareYuanPerPage: Double;
    LaborSaved: Double;
    ReworkSaved: Double;
    SoftwareCost: Double;
    GainPerYear: Double;
    GainPerPage: Double;
  end;

function DdGreyPlane(const Src: TMRaster): TRasterPlane8;
function DdOtsuLevel(const Plane: TRasterPlane8): Integer;
function DdPaperMask(const Grey: TRasterPlane8; Level: Integer): TRasterPlane8;
function DdInkMask(const Grey: TRasterPlane8; Level: Integer): TRasterPlane8;
function DdInkInside(const Grey: TRasterPlane8; Level: Integer;
  const Inside: TRasterPlane8): TRasterPlane8;
function DdOtsuAbove(const Plane: TRasterPlane8; FromLevel: Integer): Integer;
function DdInsideMask(const Paper: TRasterPlane8): TRasterPlane8;
function DdBBoxOf(const Mask: TRasterPlane8): TRectV2;
function DdDarkBoxIn(const Rot: TMRaster; Level: Integer;
  const Inside: TRasterPlane8): TRectV2;
function DdMaskShare(const Mask: TRasterPlane8): Double;
function DdBrightBox(const Mask: TRasterPlane8; out ABox: TRectV2): Boolean;
function DdProjectScore(const Ink: TRasterPlane8; AngleDeg: Double): Double;
function DdSweepAngle(const Ink: TRasterPlane8; AFrom, ATo, AStep: Double):
  TDdAngleArray;
function DdBestAngle(const Points: TDdAngleArray; out Best: Double;
  out Second: Double): Double;
function DdRotateRaster(const Src: TMRaster; AngleDeg: Double;
  BgColor: TRColor): TMRaster;
function DdDarkBox(const Rot: TMRaster; Level: Integer): TRectV2;
function DdCropRaster(const Src: TMRaster; const Box: TRectV2): TMRaster;
function DdMeasureCrop(const Crop: TMRaster; Level: Integer; RowShare: Double;
  out Lines: TDdLineStats; out InkShare, CLow, CHigh: Double): Boolean;
function DdDefaultModel: TDdModel;
function DdDefaultMoney: TDdMoney;
function DdMoneyOf(const Model: TDdMoney): TDdMoney;
function DdGainAt(const Model: TDdMoney; ReworkYuanPerPage: Double): Double;
function DdGreyRaster(const Grey: TRasterPlane8): TMRaster;
function DdMaskRaster(const Mask: TRasterPlane8; const OnColor: TRColor): TMRaster;
function DdInkRaster(const Grey: TRasterPlane8; Level: Integer): TMRaster;

const
  DdGreyScale = 255;

implementation

function DdGreyPlane(const Src: TMRaster): TRasterPlane8;
var
  X, Y, V: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Src.Width, Src.Height, 0);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        V := Round(0.299 * Src.PixelRed[X, Y] + 0.587 * Src.PixelGreen[X, Y]
          + 0.114 * Src.PixelBlue[X, Y]);
        if V < 0 then
            V := 0;
        if V > 255 then
            V := 255;
        Result.Pixel[X, Y] := V;
      end;
end;

function DdOtsuLevel(const Plane: TRasterPlane8): Integer;
var
  Hist: array [0 .. 255] of Int64;
  I, T, Best: Integer;
  Total, W0, W1: Int64;
  SumAll, Sum0, Sum1: Double;
  Mu0, Mu1, Between, MaxBetween: Double;
  V: Byte;
begin
  for I := 0 to 255 do
      Hist[I] := 0;
  Total := 0;
  SumAll := 0;
  for I := 0 to Plane.Width * Plane.Height - 1 do
    begin
      V := Plane.Bits[I];
      Inc(Hist[V]);
      Inc(Total);
      SumAll := SumAll + V;
    end;
  Best := 128;
  MaxBetween := -1;
  W0 := 0;
  Sum0 := 0;
  for T := 0 to 254 do
    begin
      Inc(W0, Hist[T]);
      Sum0 := Sum0 + T * Hist[T];
      W1 := Total - W0;
      if (W0 > 0) and (W1 > 0) then
        begin
          Mu0 := Sum0 / W0;
          Sum1 := SumAll - Sum0;
          Mu1 := Sum1 / W1;
          Between := W0 * W1 * Sqr(Mu0 - Mu1);
          if Between > MaxBetween then
            begin
              MaxBetween := Between;
              Best := T + 1;
            end;
        end;
    end;
  Result := Best;
end;

function DdPaperMask(const Grey: TRasterPlane8; Level: Integer): TRasterPlane8;
var
  I: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Grey.Width, Grey.Height, 0);
  for I := 0 to Grey.Width * Grey.Height - 1 do
    if Grey.Bits[I] > Level then
        Result.Bits[I] := 1;
end;

function DdInkMask(const Grey: TRasterPlane8; Level: Integer): TRasterPlane8;
var
  I: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Grey.Width, Grey.Height, 0);
  for I := 0 to Grey.Width * Grey.Height - 1 do
    if Grey.Bits[I] < Level then
        Result.Bits[I] := 1;
end;

function DdMaskShare(const Mask: TRasterPlane8): Double;
var
  I, C: Integer;
begin
  C := 0;
  for I := 0 to Mask.Width * Mask.Height - 1 do
    if Mask.Bits[I] <> 0 then
        Inc(C);
  if Mask.Width * Mask.Height = 0 then
      Result := 0
  else
      Result := C / (Mask.Width * Mask.Height);
end;

function DdBrightBox(const Mask: TRasterPlane8; out ABox: TRectV2): Boolean;
var
  X, Y, L, T, Rt, B: Integer;
begin
  L := MaxInt;
  T := MaxInt;
  Rt := -1;
  B := -1;
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      if Mask.Pixel[X, Y] <> 0 then
        begin
          if X < L then
              L := X;
          if X > Rt then
              Rt := X;
          if Y < T then
              T := Y;
          if Y > B then
              B := Y;
        end;
  Result := Rt >= L;
  if Result then
      ABox := MakeRectV2(L, T, Rt + 1, B + 1)
  else
      ABox := MakeRectV2(0, 0, 0, 0);
end;

{ The score of a rotation: sample the ink on that angle, project onto rows,
  and square the row counts.  Aligned text rows collect far more pixels per
  row than tilted ones, so the sum of squares peaks exactly at the paper's
  angle.  Sampling every other pixel keeps the sweep fast without moving the
  peak: the peak position comes from the geometry, not from the resolution. }

function DdProjectScore(const Ink: TRasterPlane8; AngleDeg: Double): Double;
var
  X, Y, SX, SY, CX, CY, U, V: Integer;
  Step: Integer;
  Rad, C, S, DX, DY, FU, FV: Double;
  Rows: array of Integer;
  Score: Double;
  Count: Integer;
begin
  Step := 2;
  CX := Ink.Width div 2;
  CY := Ink.Height div 2;
  SetLength(Rows, (Ink.Height div Step) + 2);
  for Y := 0 to High(Rows) do
      Rows[Y] := 0;
  Rad := AngleDeg * Pi / 180;
  C := Cos(Rad);
  S := Sin(Rad);
  for Y := 0 to (Ink.Height div Step) - 1 do
    begin
      SY := Y * Step;
      DY := SY - CY;
      for X := 0 to (Ink.Width div Step) - 1 do
        begin
          SX := X * Step;
          DX := SX - CX;
          FU := CX + DX * C + DY * S;
          FV := CY - DX * S + DY * C;
          U := Round(FU);
          V := Round(FV);
          if (U >= 0) and (V >= 0) and (U < Ink.Width) and (V < Ink.Height) then
            if Ink.Pixel[U, V] <> 0 then
                Inc(Rows[Y]);
        end;
    end;
  Score := 0;
  for Y := 0 to High(Rows) do
    begin
      Count := Rows[Y];
      Score := Score + Count * Count;
    end;
  Result := Score;
end;

function DdSweepAngle(const Ink: TRasterPlane8; AFrom, ATo, AStep: Double):
  TDdAngleArray;
var
  N, I: Integer;
  A: Double;
begin
  if AStep <= 0 then
      AStep := 0.5;
  N := Round((ATo - AFrom) / AStep) + 1;
  if N < 1 then
      N := 1;
  SetLength(Result, N);
  for I := 0 to N - 1 do
    begin
      A := AFrom + I * AStep;
      Result[I].Angle := A;
      Result[I].Score := DdProjectScore(Ink, A);
    end;
end;

function DdBestAngle(const Points: TDdAngleArray; out Best: Double;
  out Second: Double): Double;
var
  I: Integer;
  Hi1, Hi2: Double;
begin
  Best := 0;
  Second := 0;
  Hi1 := -1;
  Hi2 := -1;
  if Length(Points) = 0 then
    begin
      Result := 0;
      Exit;
    end;
  for I := 0 to High(Points) do
    if Points[I].Score > Hi1 then
      begin
        Hi1 := Points[I].Score;
        Best := Points[I].Angle;
      end;
  for I := 0 to High(Points) do
    if (Points[I].Angle <> Best) and (Points[I].Score > Hi2) then
      begin
        Hi2 := Points[I].Score;
        Second := Points[I].Angle;
      end;
  Result := Best;
end;

function DdRotateRaster(const Src: TMRaster; AngleDeg: Double;
  BgColor: TRColor): TMRaster;
var
  X, Y, W, H: Integer;
  CX, CY, U0, V0, U1, V1: Integer;
  Rad, C, S, DX, DY, FU, FV, TX, TY, W00, W01, W10, W11: Double;
  R00, G00, B00, R01, G01, B01, R10, G10, B10, R11, G11, B11: Integer;
  RR, GG, BB: Integer;
begin
  W := Src.Width;
  H := Src.Height;
  Result := NewRaster;
  Result.SetSize(W, H, BgColor);
  CX := W div 2;
  CY := H div 2;
  Rad := AngleDeg * Pi / 180;
  C := Cos(Rad);
  S := Sin(Rad);
  for Y := 0 to H - 1 do
    begin
      DY := Y - CY;
      for X := 0 to W - 1 do
        begin
          DX := X - CX;
          FU := CX + DX * C + DY * S;
          FV := CY - DX * S + DY * C;
          if (FU >= 0) and (FV >= 0) and (FU <= W - 1) and (FV <= H - 1) then
            begin
              U0 := Floor(FU);
              V0 := Floor(FV);
              U1 := U0 + 1;
              V1 := V0 + 1;
              if U1 > W - 1 then
                  U1 := W - 1;
              if V1 > H - 1 then
                  V1 := H - 1;
              TX := FU - U0;
              TY := FV - V0;
              W00 := (1 - TX) * (1 - TY);
              W01 := TX * (1 - TY);
              W10 := (1 - TX) * TY;
              W11 := TX * TY;
              R00 := Src.PixelRed[U0, V0];
              G00 := Src.PixelGreen[U0, V0];
              B00 := Src.PixelBlue[U0, V0];
              R01 := Src.PixelRed[U1, V0];
              G01 := Src.PixelGreen[U1, V0];
              B01 := Src.PixelBlue[U1, V0];
              R10 := Src.PixelRed[U0, V1];
              G10 := Src.PixelGreen[U0, V1];
              B10 := Src.PixelBlue[U0, V1];
              R11 := Src.PixelRed[U1, V1];
              G11 := Src.PixelGreen[U1, V1];
              B11 := Src.PixelBlue[U1, V1];
              RR := Round(R00 * W00 + R01 * W01 + R10 * W10 + R11 * W11);
              GG := Round(G00 * W00 + G01 * W01 + G10 * W10 + G11 * W11);
              BB := Round(B00 * W00 + B01 * W01 + B10 * W10 + B11 * W11);
              if RR < 0 then
                  RR := 0;
              if GG < 0 then
                  GG := 0;
              if BB < 0 then
                  BB := 0;
              Result.Pixel[X, Y] := RColor(RR, GG, BB);
            end;
        end;
    end;
end;

function DdDarkBox(const Rot: TMRaster; Level: Integer): TRectV2;
var
  X, Y, L, T, R, B, V: Integer;
begin
  L := MaxInt;
  T := MaxInt;
  R := -1;
  B := -1;
  for Y := 0 to Rot.Height - 1 do
    for X := 0 to Rot.Width - 1 do
      begin
        V := Round(0.299 * Rot.PixelRed[X, Y] + 0.587 * Rot.PixelGreen[X, Y]
          + 0.114 * Rot.PixelBlue[X, Y]);
        if V < Level then
          begin
            if X < L then
                L := X;
            if X > R then
                R := X;
            if Y < T then
                T := Y;
            if Y > B then
                B := Y;
          end;
      end;
  if R >= L then
      Result := MakeRectV2(L, T, R + 1, B + 1)
  else
      Result := MakeRectV2(0, 0, Rot.Width, Rot.Height);
end;

function DdCropRaster(const Src: TMRaster; const Box: TRectV2): TMRaster;
var
  X, Y, L, T, Rt, B, W2, H2: Integer;
begin
  L := Round(Box[0, 0]);
  T := Round(Box[0, 1]);
  Rt := Round(Box[1, 0]);
  B := Round(Box[1, 1]);
  if L < 0 then
      L := 0;
  if T < 0 then
      T := 0;
  if Rt > Src.Width then
      Rt := Src.Width;
  if B > Src.Height then
      B := Src.Height;
  W2 := Rt - L;
  H2 := B - T;
  if W2 < 2 then
      W2 := 2;
  if H2 < 2 then
      H2 := 2;
  Result := NewRaster;
  Result.SetSize(W2, H2, RColor(255, 255, 255));
  for Y := T to T + H2 - 1 do
    for X := L to L + W2 - 1 do
      if (X >= 0) and (Y >= 0) and (X < Src.Width) and (Y < Src.Height) then
          Result.Pixel[X - L, Y - T] := Src.Pixel[X, Y];
end;

{ Row projection on the cropped page: one row of text is a run of rows with
  ink above the threshold.  Line height is the median run height; the gaps
  between runs are the leading.  Contrast is the 5th to 95th percentile of
  grey, which is what the OCR has to work with. }

function DdMeasureCrop(const Crop: TMRaster; Level: Integer; RowShare: Double;
  out Lines: TDdLineStats; out InkShare, CLow, CHigh: Double): Boolean;
var
  X, Y, V, Thresh, Ink, Total, RunStart, Runs, I: Integer;
  RowCount: array of Integer;
  Heights: array of Integer;
  Hist: array [0 .. 255] of Int64;
  Cum, P5, P95: Int64;
  Sum: Int64;
begin
  SetLength(RowCount, Crop.Height);
  for I := 0 to Crop.Height - 1 do
      RowCount[I] := 0;
  for I := 0 to 255 do
      Hist[I] := 0;
  for Y := 0 to Crop.Height - 1 do
    for X := 0 to Crop.Width - 1 do
      begin
        V := Round(0.299 * Crop.PixelRed[X, Y] + 0.587 * Crop.PixelGreen[X, Y]
          + 0.114 * Crop.PixelBlue[X, Y]);
        if V < 0 then
            V := 0;
        if V > 255 then
            V := 255;
        Inc(Hist[V]);
        if V < Level then
            Inc(RowCount[Y]);
      end;
  Thresh := Round(RowShare * Crop.Width);
  if Thresh < 4 then
      Thresh := 4;
  SetLength(Heights, Crop.Height);
  Runs := 0;
  RunStart := -1;
  for Y := 0 to Crop.Height - 1 do
    if RowCount[Y] >= Thresh then
      begin
        if RunStart < 0 then
            RunStart := Y;
      end
    else if RunStart >= 0 then
      begin
        Heights[Runs] := Y - RunStart;
        Inc(Runs);
        RunStart := -1;
      end;
  if RunStart >= 0 then
    begin
      Heights[Runs] := Crop.Height - RunStart;
      Inc(Runs);
    end;
  Lines.Lines := Runs;
  Lines.RowThreshold := Thresh;
  Lines.MedianHeight := 0;
  Lines.MinHeight := 0;
  Lines.MaxHeight := 0;
  if Runs > 0 then
    begin
      SetLength(Heights, Runs);
      Sum := 0;
      for I := 0 to Runs - 1 do
          Sum := Sum + Heights[I];
      Lines.MinHeight := Heights[0];
      Lines.MaxHeight := Heights[0];
      for I := 0 to Runs - 1 do
        begin
          if Heights[I] < Lines.MinHeight then
              Lines.MinHeight := Heights[I];
          if Heights[I] > Lines.MaxHeight then
              Lines.MaxHeight := Heights[I];
        end;
      Lines.MedianHeight := Sum / Runs;
    end;
  Ink := 0;
  for Y := 0 to Crop.Height - 1 do
      Inc(Ink, RowCount[Y]);
  Total := Crop.Width * Crop.Height;
  if Total > 0 then
      InkShare := Ink / Total
  else
      InkShare := 0;
  Cum := 0;
  P5 := 0;
  P95 := 255;
  for I := 0 to 255 do
    begin
      Cum := Cum + Hist[I];
      if (P5 = 0) and (Cum >= Total div 20) then
          P5 := I;
      if Cum >= Total * 19 div 20 then
        begin
          P95 := I;
          Break;
        end;
    end;
  CLow := P5;
  CHigh := P95;
  Result := (Lines.Lines > 0) and (Total > 0);
end;

function DdDefaultModel: TDdModel;
begin
  Result.MinPaperShare := 0.25;
  Result.CoarseSpan := 6.0;
  Result.CoarseStep := 0.35;
  Result.FineSpan := 0.6;
  Result.FineStep := 0.05;
  Result.MinSharpGain := 1.25;
  Result.MarginPadPx := 24;
  Result.RowShare := 0.08;
  Result.MinContrast := 90;
  Result.MaxResidualAngle := 0.6;
end;

function DdDefaultMoney: TDdMoney;
begin
  Result.PagesPerYear := 8000000;
  Result.SecondsPerPage := 2.4;
  Result.YuanPerHour := 45;
  Result.ReworkShare := 0.060;
  Result.ReworkYuanPerPage := 0.35;
  Result.AutoReworkShare := 0.004;
  Result.SoftwareYuanPerPage := 0.003;
  Result := DdMoneyOf(Result);
end;

function DdMoneyOf(const Model: TDdMoney): TDdMoney;
var
  Hours: Double;
begin
  Result := Model;
  Hours := Result.PagesPerYear * Result.SecondsPerPage / 3600;
  Result.LaborSaved := Hours * Result.YuanPerHour;
  Result.ReworkSaved := (Result.ReworkShare - Result.AutoReworkShare)
    * Result.PagesPerYear * Result.ReworkYuanPerPage;
  Result.SoftwareCost := Result.PagesPerYear * Result.SoftwareYuanPerPage;
  Result.GainPerYear := Result.LaborSaved + Result.ReworkSaved - Result.SoftwareCost;
  if Result.PagesPerYear > 0 then
      Result.GainPerPage := Result.GainPerYear / Result.PagesPerYear
  else
      Result.GainPerPage := 0;
end;

{ the same account at a different price for one rework }
function DdGainAt(const Model: TDdMoney; ReworkYuanPerPage: Double): Double;
begin
  Result := Model.LaborSaved
    + (Model.ReworkShare - Model.AutoReworkShare) * Model.PagesPerYear
    * ReworkYuanPerPage - Model.SoftwareCost;
end;

{ A second Otsu on the bright side only.  One level splits ink from everything
  else; the table sits just above that level and the paper sits far above it,
  so a second Otsu on the upper part finds the paper and nothing else. }

function DdOtsuAbove(const Plane: TRasterPlane8; FromLevel: Integer): Integer;
var
  Hist: array [0 .. 255] of Int64;
  I, T, Best: Integer;
  Total, W0, W1: Int64;
  Sum0, Sum1, Mu0, Mu1, Between, MaxBetween: Double;
  V: Byte;
begin
  for I := 0 to 255 do
      Hist[I] := 0;
  Total := 0;
  for I := 0 to Plane.Width * Plane.Height - 1 do
    begin
      V := Plane.Bits[I];
      if V > FromLevel then
        begin
          Inc(Hist[V]);
          Inc(Total);
        end;
    end;
  if Total = 0 then
    begin
      Result := FromLevel;
      Exit;
    end;
  Best := FromLevel + 1;
  MaxBetween := -1;
  for T := FromLevel to 254 do
    begin
      W0 := 0;
      Sum0 := 0;
      for I := FromLevel to T do
        begin
          Inc(W0, Hist[I]);
          Sum0 := Sum0 + I * Hist[I];
        end;
      W1 := Total - W0;
      if (W0 > 0) and (W1 > 0) then
        begin
          Mu0 := Sum0 / W0;
          Sum1 := 0;
          for I := T + 1 to 255 do
              Sum1 := Sum1 + I * Hist[I];
          Mu1 := Sum1 / W1;
          Between := W0 * W1 * Sqr(Mu0 - Mu1);
          if Between > MaxBetween then
            begin
              MaxBetween := Between;
              Best := T + 1;
            end;
        end;
    end;
  Result := Best;
end;

{ The sheet is the bright island.  Everything that is not bright and still
  touches the frame border is the table; whatever the flood cannot reach is
  the sheet plus the ink written on it.  This is the difference between "the
  bright pixels" and "the page". }

function DdInsideMask(const Paper: TRasterPlane8): TRasterPlane8;
var
  Outside: TRasterPlane8;
  Queue: array of Integer;
  Head, Tail, I, X, Y, W, H: Integer;
  procedure Push(const P: Integer);
  begin
    if (P >= 0) and (P < W * H) then
      begin
        Queue[Tail] := P;
        Inc(Tail);
      end;
  end;
begin
  W := Paper.Width;
  H := Paper.Height;
  Outside := TRasterPlane8.Create;
  Outside.SetSize(W, H, 0);
  SetLength(Queue, W * H);
  Head := 0;
  Tail := 0;
  for X := 0 to W - 1 do
    begin
      if Paper.Pixel[X, 0] = 0 then
        begin
          Outside.Pixel[X, 0] := 1;
          Push(X);
        end;
      if Paper.Pixel[X, H - 1] = 0 then
        begin
          Outside.Pixel[X, H - 1] := 1;
          Push((H - 1) * W + X);
        end;
    end;
  for Y := 0 to H - 1 do
    begin
      if Paper.Pixel[0, Y] = 0 then
        begin
          Outside.Pixel[0, Y] := 1;
          Push(Y * W);
        end;
      if Paper.Pixel[W - 1, Y] = 0 then
        begin
          Outside.Pixel[W - 1, Y] := 1;
          Push(Y * W + W - 1);
        end;
    end;
  while Head < Tail do
    begin
      I := Queue[Head];
      Inc(Head);
      X := I mod W;
      Y := I div W;
      if (X > 0) and (Paper.Pixel[X - 1, Y] = 0)
        and (Outside.Pixel[X - 1, Y] = 0) then
        begin
          Outside.Pixel[X - 1, Y] := 1;
          Push(I - 1);
        end;
      if (X < W - 1) and (Paper.Pixel[X + 1, Y] = 0)
        and (Outside.Pixel[X + 1, Y] = 0) then
        begin
          Outside.Pixel[X + 1, Y] := 1;
          Push(I + 1);
        end;
      if (Y > 0) and (Paper.Pixel[X, Y - 1] = 0)
        and (Outside.Pixel[X, Y - 1] = 0) then
        begin
          Outside.Pixel[X, Y - 1] := 1;
          Push(I - W);
        end;
      if (Y < H - 1) and (Paper.Pixel[X, Y + 1] = 0)
        and (Outside.Pixel[X, Y + 1] = 0) then
        begin
          Outside.Pixel[X, Y + 1] := 1;
          Push(I + W);
        end;
    end;
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  for I := 0 to W * H - 1 do
    if Outside.Bits[I] = 0 then
        Result.Bits[I] := 1;
  DisposeObject(Outside);
end;

function DdInkInside(const Grey: TRasterPlane8; Level: Integer;
  const Inside: TRasterPlane8): TRasterPlane8;
var
  I: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Grey.Width, Grey.Height, 0);
  for I := 0 to Grey.Width * Grey.Height - 1 do
    if (Grey.Bits[I] < Level) and (Inside.Bits[I] <> 0) then
        Result.Bits[I] := 1;
end;

function DdBBoxOf(const Mask: TRasterPlane8): TRectV2;
var
  X, Y, L, T, R, B: Integer;
begin
  L := MaxInt;
  T := MaxInt;
  R := -1;
  B := -1;
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      if Mask.Pixel[X, Y] <> 0 then
        begin
          if X < L then
              L := X;
          if X > R then
              R := X;
          if Y < T then
              T := Y;
          if Y > B then
              B := Y;
        end;
  if R >= L then
      Result := MakeRectV2(L, T, R + 1, B + 1)
  else
      Result := MakeRectV2(0, 0, Mask.Width, Mask.Height);
end;

function DdDarkBoxIn(const Rot: TMRaster; Level: Integer;
  const Inside: TRasterPlane8): TRectV2;
var
  X, Y, L, T, R, B, V: Integer;
begin
  L := MaxInt;
  T := MaxInt;
  R := -1;
  B := -1;
  for Y := 0 to Rot.Height - 1 do
    for X := 0 to Rot.Width - 1 do
      if Inside.Pixel[X, Y] <> 0 then
        begin
          V := Round(0.299 * Rot.PixelRed[X, Y] + 0.587 * Rot.PixelGreen[X, Y]
            + 0.114 * Rot.PixelBlue[X, Y]);
          if V < Level then
            begin
              if X < L then
                  L := X;
              if X > R then
                  R := X;
              if Y < T then
                  T := Y;
              if Y > B then
                  B := Y;
            end;
        end;
  if R >= L then
      Result := MakeRectV2(L, T, R + 1, B + 1)
  else
      Result := MakeRectV2(0, 0, Rot.Width, Rot.Height);
end;

function DdGreyRaster(const Grey: TRasterPlane8): TMRaster;
var
  X, Y, V: Integer;
begin
  Result := NewRaster;
  Result.SetSize(Grey.Width, Grey.Height, RColor(0, 0, 0));
  for Y := 0 to Grey.Height - 1 do
    for X := 0 to Grey.Width - 1 do
      begin
        V := Grey.Pixel[X, Y];
        Result.Pixel[X, Y] := RColor(V, V, V);
      end;
end;

function DdMaskRaster(const Mask: TRasterPlane8; const OnColor: TRColor): TMRaster;
var
  X, Y: Integer;
begin
  Result := NewRaster;
  Result.SetSize(Mask.Width, Mask.Height, RColor(0, 0, 0));
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      if Mask.Pixel[X, Y] <> 0 then
          Result.Pixel[X, Y] := OnColor;
end;

function DdInkRaster(const Grey: TRasterPlane8; Level: Integer): TMRaster;
var
  X, Y, V: Integer;
begin
  Result := NewRaster;
  Result.SetSize(Grey.Width, Grey.Height, RColor(255, 255, 255));
  for Y := 0 to Grey.Height - 1 do
    for X := 0 to Grey.Width - 1 do
      begin
        V := Grey.Pixel[X, Y];
        if V < Level then
            Result.Pixel[X, Y] := RColor(20, 20, 20);
      end;
end;

end.
