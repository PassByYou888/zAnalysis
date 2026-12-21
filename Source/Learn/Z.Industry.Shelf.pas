unit Z.Industry.Shelf;

{ Industry demo 369: shelf availability from a camera frame, vision in, money out.

  A store does not count facings by hand every morning.  The phone photo of a
  shelf bay already holds the answer, but only if something turns pixels into
  numbers.  This unit synthesises the frame (a shelf of coloured product blocks
  with gaps where the SKU sold out), runs five slot level detectors on the
  actual pixels, and then turns "how many facings are on the shelf" into the
  business question: how much margin walked out of the door today, and which
  SKU does the replenisher fill first.

  Frame: 448 x 240, five shelf rows, eight SKUs per row, two facings per SKU.
  Thirty days.  Each SKU follows a replenishment cycle, so the last days of a
  cycle show one facing and then zero.

  Five routes:
    R1 fixed saturation threshold
    R2 Otsu threshold over the slot saturation distribution
    R3 hue template: does this slot carry its own SKU colour
    R4 vertical edge at the slot border
    R5 majority vote of R2 / R3 / R4

  Nothing in this unit touches FMX. }

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes, Z.Diagnostics,
  Z.Core, Z.Learn.Type_LIB, Z.Learn.SVM;

const
  ShelfDays = 30;
  ShelfRows = 5;
  ShelfSkusPerRow = 8;
  ShelfFacings = 2;
  ShelfSkus = ShelfRows * ShelfSkusPerRow;
  ShelfSlots = ShelfSkus * ShelfFacings;
  ShelfFrameW = 448;
  ShelfFrameH = 240;
  ShelfSlotW = ShelfFrameW div (ShelfSkusPerRow * ShelfFacings);
  ShelfSlotH = ShelfFrameH div ShelfRows;
  ShelfRoutes = 5;

type
  TShelfIntArray = array of Integer;
  TShelfDoubleArray = array of Double;

  TShelfData = record
    Days: Integer;
    Skus: Integer;
    TrueFacing: TShelfIntArray;   { [day * Skus + sku] }
    DailyUnits: TShelfIntArray;   { per SKU }
    Margin: TShelfDoubleArray;    { CNY per unit }
    PlanFacings: Integer;
    SlotSat: TShelfDoubleArray;   { [day * Slots + slot], 0..1 }
    SlotHue: TShelfDoubleArray;   { degrees, circular mean }
    SlotEdge: TShelfDoubleArray;  { mean |dV/dx| at the left border }
    SlotVal: TShelfDoubleArray;   { mean brightness, 0..1 }
    PackSat: TShelfDoubleArray;   { package saturation per SKU }
    PackVal: TShelfDoubleArray;   { package brightness per SKU }
    Frame: TShelfIntArray;        { last day RGB, 0xRRGGBB, W * H }
  end;

  TShelfFit = record
    Ok: Boolean;
    Route: Integer;
    FacingMae: Double;    { mean absolute error, facings per SKU-day }
    StockF1: Double;      { out of stock detection }
    CostRel: Double;      { lost margin error, share }
    Score: Double;
    Ms: Int64;
    PredFacing: TShelfIntArray;   { [day * Skus + sku] }
    Conf: array [0 .. 1, 0 .. 1] of Integer;
    PredOut: Integer;
    TrueOut: Integer;
    LostPred: Double;
    LostTrue: Double;
  end;

procedure ShelfMakeData(out D: TShelfData);
function ShelfMakeFit(const D: TShelfData; const Route: Integer): TShelfFit;
function ShelfRouteName(const Route: Integer): string;
function ShelfSkuName(const Sku: Integer): string;
function ShelfSkuHue(const Sku: Integer): Double;
function ShelfOtsu(const Values: TShelfDoubleArray): Double;

implementation

const
  ShelfSeed = 3691;

function ShelfRand(const Seed: Integer): Double;
var
  X: Cardinal;
begin
  X := Cardinal(Seed) * 2654435761 + 2246822519;
  X := X xor (X shr 13);
  X := X * 1274126177;
  X := X xor (X shr 16);
  Result := (X and $FFFFFF) / $1000000;
end;

function ShelfSkuHue(const Sku: Integer): Double;
begin
  { Spread the forty SKUs round the wheel, in 37 degree jumps that never repeat
    within a row. }
  Result := (Sku * 37 + 11) mod 360;
end;

function ShelfSkuName(const Sku: Integer): string;
const
  Cat: array [0 .. 4] of string = ('乳品', '饮料', '零食', '日化', '粮油');
begin
  Result := Cat[Sku div ShelfSkusPerRow] + '-' + IntToStr(Sku mod ShelfSkusPerRow + 1);
end;

procedure HsvToRgb(const H, S, V: Double; out R, G, B: Integer);
var
  C, X, M: Double;
  Hi, Mod_: Integer;
begin
  Hi := Trunc(H / 60) mod 6;
  C := V * S;
  X := C * (1 - Abs((H / 60) - 2 * Trunc(H / 120) - 1));
  M := V - C;
  case Hi of
    0: begin R := Round((C + M) * 255); G := Round((X + M) * 255); B := Round(M * 255); end;
    1: begin R := Round((X + M) * 255); G := Round((C + M) * 255); B := Round(M * 255); end;
    2: begin R := Round(M * 255); G := Round((C + M) * 255); B := Round((X + M) * 255); end;
    3: begin R := Round(M * 255); G := Round((X + M) * 255); B := Round((C + M) * 255); end;
    4: begin R := Round((X + M) * 255); G := Round(M * 255); B := Round((C + M) * 255); end;
  else begin R := Round((C + M) * 255); G := Round(M * 255); B := Round((X + M) * 255); end;
  end;
  Mod_ := 0;
end;

procedure RgbToHsv(const R, G, B: Integer; out H, S, V: Double);
var
  MX, MN, D, RR, GG, BB: Double;
begin
  RR := R / 255.0;
  GG := G / 255.0;
  BB := B / 255.0;
  MX := Max(RR, Max(GG, BB));
  MN := Min(RR, Min(GG, BB));
  V := MX;
  D := MX - MN;
  if MX <= 1E-6 then
  begin
    S := 0;
    H := 0;
    Exit;
  end;
  S := D / MX;
  if D < 1E-6 then
  begin
    H := 0;
    Exit;
  end;
  if MX = RR then
    H := 60 * ((GG - BB) / D)
  else if MX = GG then
    H := 60 * ((BB - RR) / D + 2)
  else
    H := 60 * ((RR - GG) / D + 4);
  if H < 0 then
    H := H + 360;
end;

{ One synthetic frame: shelf carcass, product blocks for every facing that is
  actually on the shelf, a light falloff to the right, per pixel noise, and a
  few dust specks.  Both the display and every detector read this raster. }
procedure ShelfRenderDay(const D: TShelfData; const Day: Integer;
  var Rgb: TShelfIntArray; out Sat, Hue, Edge, Val: TShelfDoubleArray);
var
  X, Y, I, Row, Pos_, Sku, FacingIdx, X0, Y0, R, G, B, W_: Integer;
  Light, N, HH, SS, VV, SumSat, SumVal, SumEdge, CD, SD: Double;
  Rgb0: TShelfIntArray;
  Present: Boolean;
begin
  SetLength(Rgb, ShelfFrameW * ShelfFrameH);
  SetLength(Sat, ShelfSlots);
  SetLength(Hue, ShelfSlots);
  SetLength(Edge, ShelfSlots);
  SetLength(Val, ShelfSlots);
  { Carcass: dark grey bay with five shelf boards. }
  for Y := 0 to ShelfFrameH - 1 do
  begin
    Light := 1.0 - 0.22 * (Y / ShelfFrameH);
    for X := 0 to ShelfFrameW - 1 do
    begin
      N := (ShelfRand(Day * 977 + Y * 31 + X) - 0.5) * 14;
      R := Round((52 + N) * Light);
      G := Round((54 + N) * Light);
      B := Round((58 + N) * Light);
      Rgb[Y * ShelfFrameW + X] := (R shl 16) or (G shl 8) or B;
    end;
  end;
  for Row := 0 to ShelfRows - 1 do
    for X := 0 to ShelfFrameW - 1 do
      for I := 0 to 2 do
        Rgb[(Row * ShelfSlotH + 2 + I) * ShelfFrameW + X] := $2A2C30;

  for Row := 0 to ShelfRows - 1 do
    for Pos_ := 0 to ShelfSkusPerRow * ShelfFacings - 1 do
    begin
      X0 := Pos_ * ShelfSlotW;
      Y0 := Row * ShelfSlotH;
      Sku := Row * ShelfSkusPerRow + Pos_ div ShelfFacings;
      FacingIdx := Pos_ mod ShelfFacings;
      Present := D.TrueFacing[Day * D.Skus + Sku] > FacingIdx;
      if Present then
      begin
        { Product block: its own hue, a vertical gradient, a printed band. }
        for Y := Y0 + 6 to Y0 + ShelfSlotH - 8 do
          for X := X0 + 1 to X0 + ShelfSlotW - 2 do
          begin
            HH := 0;
            Light := 1.0 - 0.30 * ((Y - Y0) / ShelfSlotH) -
              0.18 * (X / ShelfFrameW);
            N := (ShelfRand(Day * 313 + Y * 17 + X * 5) - 0.5) * 18;
            HsvToRgb(ShelfSkuHue(Sku) + (ShelfRand(Day + Sku) - 0.5) * 14,
              D.PackSat[Sku], D.PackVal[Sku] * Light, R, G, B);
            R := EnsureRange(R + Round(N), 0, 255);
            G := EnsureRange(G + Round(N), 0, 255);
            B := EnsureRange(B + Round(N), 0, 255);
            if (Y > Y0 + 20) and (Y < Y0 + 30) then
            begin
              { A pale label band across the middle of the pack. }
              R := Round(R * 0.55 + 200 * 0.45);
              G := Round(G * 0.55 + 200 * 0.45);
              B := Round(B * 0.55 + 205 * 0.45);
            end;
            Rgb[Y * ShelfFrameW + X] := (R shl 16) or (G shl 8) or B;
          end;
      end;
    end;

  { Dust specks. }
  for I := 0 to 24 do
  begin
    X := Round(ShelfRand(Day * 71 + I * 3) * (ShelfFrameW - 1));
    Y := Round(ShelfRand(Day * 89 + I * 7) * (ShelfFrameH - 1));
    Rgb[Y * ShelfFrameW + X] := $141618;
  end;

  { One frame in ten is over exposed - the phone metered on a white end cap.  Colours wash out and the edge softens further, so every route has a bad day. }
  if (Day mod 10) = 7 then
    for Y := 0 to ShelfFrameH - 1 do
      for X := 0 to ShelfFrameW - 1 do
      begin
        R := EnsureRange(Round(((Rgb[Y * ShelfFrameW + X] shr 16) and $FF) * 1.35), 0, 255);
        G := EnsureRange(Round(((Rgb[Y * ShelfFrameW + X] shr 8) and $FF) * 1.35), 0, 255);
        B := EnsureRange(Round((Rgb[Y * ShelfFrameW + X] and $FF) * 1.35), 0, 255);
        R := Round(R + (255 - R) * 0.22);
        G := Round(G + (255 - G) * 0.22);
        B := Round(B + (255 - B) * 0.22);
        Rgb[Y * ShelfFrameW + X] := (R shl 16) or (G shl 8) or B;
      end;

  { A phone photo is never pixel sharp: one horizontal three tap blur, which
    also softens the block edge that the edge route depends on. }
  Rgb0 := Copy(Rgb, 0, Length(Rgb));
  for Y := 0 to ShelfFrameH - 1 do
    for X := 1 to ShelfFrameW - 2 do
    begin
      R := ((Rgb0[Y * ShelfFrameW + X - 1] shr 16) and $FF) +
        ((Rgb0[Y * ShelfFrameW + X] shr 16) and $FF) +
        ((Rgb0[Y * ShelfFrameW + X + 1] shr 16) and $FF);
      G := ((Rgb0[Y * ShelfFrameW + X - 1] shr 8) and $FF) +
        ((Rgb0[Y * ShelfFrameW + X] shr 8) and $FF) +
        ((Rgb0[Y * ShelfFrameW + X + 1] shr 8) and $FF);
      B := (Rgb0[Y * ShelfFrameW + X - 1] and $FF) +
        (Rgb0[Y * ShelfFrameW + X] and $FF) +
        (Rgb0[Y * ShelfFrameW + X + 1] and $FF);
      R := R div 3;
      G := G div 3;
      B := B div 3;
      Rgb[Y * ShelfFrameW + X] := (R shl 16) or (G shl 8) or B;
    end;

  { Slot statistics: the numbers every detector is allowed to see. }
  for I := 0 to ShelfSlots - 1 do
  begin
    X0 := (I mod (ShelfSkusPerRow * ShelfFacings)) * ShelfSlotW;
    Y0 := (I div (ShelfSkusPerRow * ShelfFacings)) * ShelfSlotH;
    SumSat := 0;
    SumVal := 0;
    CD := 0;
    SD := 0;
    W_ := 0;
    for Y := Y0 + 8 to Y0 + ShelfSlotH - 10 do
      for X := X0 + 3 to X0 + ShelfSlotW - 4 do
      begin
        R := (Rgb[Y * ShelfFrameW + X] shr 16) and $FF;
        G := (Rgb[Y * ShelfFrameW + X] shr 8) and $FF;
        B := Rgb[Y * ShelfFrameW + X] and $FF;
        RgbToHsv(R, G, B, HH, SS, VV);
        SumSat := SumSat + SS;
        SumVal := SumVal + VV;
        if SS > 0.08 then
        begin
          CD := CD + Cos(DegToRad(HH)) * SS;
          SD := SD + Sin(DegToRad(HH)) * SS;
        end;
        Inc(W_);
      end;
    if W_ > 0 then
    begin
      Sat[I] := SumSat / W_;
      Val[I] := SumVal / W_;
    end
    else
    begin
      Sat[I] := 0;
      Val[I] := 0;
    end;
    Hue[I] := RadToDeg(ArcTan2(SD, CD));
    if Hue[I] < 0 then
      Hue[I] := Hue[I] + 360;
    SumEdge := 0;
    for Y := Y0 + 8 to Y0 + ShelfSlotH - 10 do
    begin
      R := (Rgb[Y * ShelfFrameW + X0] shr 16) and $FF;
      G := (Rgb[Y * ShelfFrameW + X0 + 1] shr 16) and $FF;
      SumEdge := SumEdge + Abs(R - G);
    end;
    Edge[I] := SumEdge / Max(1, ShelfSlotH - 18);
  end;
end;

procedure ShelfMakeData(out D: TShelfData);
var
  Day, Sku, I, Cycle, Phase_: Integer;
  Sat, Hue, Edge, Val: TShelfDoubleArray;
  Rgb: TShelfIntArray;
begin
  FillChar(D, SizeOf(D), 0);
  D.Days := ShelfDays;
  D.Skus := ShelfSkus;
  D.PlanFacings := ShelfFacings;
  SetLength(D.TrueFacing, ShelfDays * ShelfSkus);
  SetLength(D.DailyUnits, ShelfSkus);
  SetLength(D.Margin, ShelfSkus);
  SetLength(D.SlotSat, ShelfDays * ShelfSlots);
  SetLength(D.SlotHue, ShelfDays * ShelfSlots);
  SetLength(D.SlotEdge, ShelfDays * ShelfSlots);
  SetLength(D.SlotVal, ShelfDays * ShelfSlots);
  SetLength(D.PackSat, ShelfSkus);
  SetLength(D.PackVal, ShelfSkus);

  for Sku := 0 to ShelfSkus - 1 do
  begin
    D.DailyUnits[Sku] := 4 + (Sku * 3) mod 9;
    D.Margin[Sku] := 2.5 + (Sku mod 5) * 1.4;
    { Three package families: pale cartons, saturated bottles, dark boxes.  A
      saturation threshold tuned on bottles misses the cartons, which is why
      the fixed threshold route exists and why it fails on a real bay. }
    case Sku mod 3 of
      0: begin D.PackSat[Sku] := 0.22; D.PackVal[Sku] := 0.84; end;
      1: begin D.PackSat[Sku] := 0.62; D.PackVal[Sku] := 0.62; end;
    else begin D.PackSat[Sku] := 0.26 + (Sku mod 5) * 0.07;
      D.PackVal[Sku] := 0.40 + (Sku mod 3) * 0.10; end;
    end;
  end;

  { A replenishment cycle per SKU: two facings most of the cycle, one facing
    the day before the order arrives, zero on the last day.  Cycles differ in
    length so the thirty frames never show the same shelf twice. }
  for Sku := 0 to ShelfSkus - 1 do
  begin
    Cycle := 5 + (Sku mod 4);
    for Day := 0 to ShelfDays - 1 do
    begin
      Phase_ := Day mod Cycle;
      if Phase_ = Cycle - 1 then
        D.TrueFacing[Day * ShelfSkus + Sku] := 0
      else if Phase_ = Cycle - 2 then
        D.TrueFacing[Day * ShelfSkus + Sku] := 1
      else
        D.TrueFacing[Day * ShelfSkus + Sku] := 2;
    end;
  end;

  for Day := 0 to ShelfDays - 1 do
  begin
    ShelfRenderDay(D, Day, Rgb, Sat, Hue, Edge, Val);
    for I := 0 to ShelfSlots - 1 do
    begin
      D.SlotSat[Day * ShelfSlots + I] := Sat[I];
      D.SlotHue[Day * ShelfSlots + I] := Hue[I];
      D.SlotEdge[Day * ShelfSlots + I] := Edge[I];
      D.SlotVal[Day * ShelfSlots + I] := Val[I];
    end;
    if Day = ShelfDays - 1 then
      D.Frame := Rgb;
  end;
end;

{ Otsu threshold over a value list: maximise the between class variance. }
function ShelfOtsu(const Values: TShelfDoubleArray): Double;
const
  Bins = 24;
var
  I, B, T, Lo, Hi: Integer;
  Hist: array [0 .. Bins - 1] of Integer;
  V, MinV, MaxV: Double;
  W0, W1, MU0, MU1, Best, Between: Double;
  SumAll, SumB, N0, N1: Double;
begin
  MinV := 1E9;
  MaxV := -1E9;
  for I := 0 to High(Values) do
  begin
    if Values[I] < MinV then MinV := Values[I];
    if Values[I] > MaxV then MaxV := Values[I];
  end;
  if MaxV - MinV < 1E-6 then
    Exit(MinV);
  for B := 0 to Bins - 1 do
    Hist[B] := 0;
  for I := 0 to High(Values) do
  begin
    B := EnsureRange(Trunc((Values[I] - MinV) / (MaxV - MinV) * Bins), 0, Bins - 1);
    Inc(Hist[B]);
  end;
  SumAll := 0;
  for B := 0 to Bins - 1 do
    SumAll := SumAll + Hist[B] * (MinV + (B + 0.5) * (MaxV - MinV) / Bins);
  SumB := 0;
  N0 := 0;
  Best := 0;
  Between := -1;
  for T := 0 to Bins - 2 do
  begin
    N0 := N0 + Hist[T];
    SumB := SumB + Hist[T] * (MinV + (T + 0.5) * (MaxV - MinV) / Bins);
    N1 := Length(Values) - N0;
    if (N0 <= 0) or (N1 <= 0) then
      Continue;
    MU0 := SumB / N0;
    MU1 := (SumAll - SumB) / N1;
    V := N0 * N1 * (MU0 - MU1) * (MU0 - MU1);
    if V > Between then
    begin
      Between := V;
      Best := MinV + (T + 1) * (MaxV - MinV) / Bins;
    end;
  end;
  Result := Best;
end;

procedure ShelfEvaluate(const D: TShelfData; const Route: Integer;
  const SlotPresent: array of Boolean; var F: TShelfFit);
var
  Day, Sku, FacingIdx, Slot, Pred, True_: Integer;
  TP, FP, FN, SumAbs: Integer;
  LostP, LostT: Double;
begin
  SetLength(F.PredFacing, ShelfDays * ShelfSkus);
  for Day := 0 to ShelfDays - 1 do
    for Sku := 0 to ShelfSkus - 1 do
    begin
      Pred := 0;
      for FacingIdx := 0 to ShelfFacings - 1 do
      begin
        Slot := (Sku div ShelfSkusPerRow) * (ShelfSkusPerRow * ShelfFacings) +
          (Sku mod ShelfSkusPerRow) * ShelfFacings + FacingIdx;
        if SlotPresent[Day * ShelfSlots + Slot] then
          Inc(Pred);
      end;
      F.PredFacing[Day * ShelfSkus + Sku] := Pred;
    end;

  TP := 0; FP := 0; FN := 0; SumAbs := 0;
  LostP := 0; LostT := 0;
  for Day := 0 to ShelfDays - 1 do
    for Sku := 0 to ShelfSkus - 1 do
    begin
      Pred := F.PredFacing[Day * ShelfSkus + Sku];
      True_ := D.TrueFacing[Day * ShelfSkus + Sku];
      SumAbs := SumAbs + Abs(Pred - True_);
      if True_ = 0 then
      begin
        if Pred = 0 then Inc(TP) else Inc(FN);
      end
      else if Pred = 0 then
        Inc(FP);
      LostP := LostP + D.Margin[Sku] * D.DailyUnits[Sku] *
        (1.0 - Min(Pred, ShelfFacings) / ShelfFacings);
      LostT := LostT + D.Margin[Sku] * D.DailyUnits[Sku] *
        (1.0 - Min(True_, ShelfFacings) / ShelfFacings);
    end;
  F.FacingMae := SumAbs / (ShelfDays * ShelfSkus);
  if (TP + FP + FN) > 0 then
    F.StockF1 := 2.0 * TP / (2.0 * TP + FP + FN)
  else
    F.StockF1 := 1.0;
  F.PredOut := TP + FP;
  F.TrueOut := TP + FN;
  F.LostPred := LostP;
  F.LostTrue := LostT;
  if LostT > 1E-9 then
    F.CostRel := Abs(LostP - LostT) / LostT
  else
    F.CostRel := 0;
  F.Score := 0.5 * F.StockF1 + 0.3 * (1.0 - F.FacingMae / ShelfFacings) +
    0.2 * (1.0 - Min(1.0, F.CostRel));
  { Fill the 2 x 2 stockout confusion for the page. }
  F.Conf[0, 0] := TP;
  F.Conf[1, 0] := FN;
  F.Conf[0, 1] := FP;
  F.Conf[1, 1] := ShelfDays * ShelfSkus - TP - FP - FN;
end;

function ShelfMakeFit(const D: TShelfData; const Route: Integer): TShelfFit;
var
  Day, Slot, I, Sku: Integer;
  Present: array of Boolean;
  Thr, Sat, Hue, EdgeVal, SkuHue, DHue: Double;
  SatAll: TShelfDoubleArray;
  Count: Integer;
  Sw: TZStopwatch;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Route := Route;
  Sw := TZStopwatch.StartNew;
  SetLength(Present, ShelfDays * ShelfSlots);

  SetLength(SatAll, ShelfDays * ShelfSlots);
  for I := 0 to High(SatAll) do
    SatAll[I] := D.SlotSat[I];
  Thr := ShelfOtsu(SatAll);

  for Day := 0 to ShelfDays - 1 do
    for Slot := 0 to ShelfSlots - 1 do
    begin
      I := Day * ShelfSlots + Slot;
      Sat := D.SlotSat[I];
      Hue := D.SlotHue[I];
      EdgeVal := D.SlotEdge[I];
      Sku := (Slot div (ShelfSkusPerRow * ShelfFacings)) * ShelfSkusPerRow +
        (Slot mod (ShelfSkusPerRow * ShelfFacings)) div ShelfFacings;
      SkuHue := ShelfSkuHue(Sku);
      DHue := Abs(Hue - SkuHue);
      if DHue > 180 then
        DHue := 360 - DHue;
      case Route of
        1: Present[I] := Sat > 0.30;
        2: Present[I] := Sat > Thr;
        3: Present[I] := (DHue < 26) and (Sat > 0.20);
        4: Present[I] := (EdgeVal > 9.0) and (Sat > 0.12);
      else
        begin
          { Edge is a local test and survives pale packages and the light falloff, so it carries double weight in the vote. }
          Count := 0;
          if Sat > Thr then Inc(Count);
          if (DHue < 26) and (Sat > 0.20) then Inc(Count);
          if (EdgeVal > 9.0) and (Sat > 0.12) then Inc(Count, 2);
          Present[I] := Count >= 2;
        end;
      end;
    end;

  ShelfEvaluate(D, Route, Present, Result);
  Sw.Stop;
  Result.Ms := Sw.ElapsedMilliseconds;
  Result.Ok := True;
end;

function ShelfRouteName(const Route: Integer): string;
begin
  case Route of
    1: Result := 'R1 固定饱和度';
    2: Result := 'R2 Otsu 自适应';
    3: Result := 'R3 色相模板';
    4: Result := 'R4 边缘跳变';
    5: Result := 'R5 三路表决';
  else
    Result := '?';
  end;
end;

end.










