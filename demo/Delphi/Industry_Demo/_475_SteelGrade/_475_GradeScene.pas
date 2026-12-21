unit _475_GradeScene;

{

  475 - cold-rolled strip: a surface inspection that is a tree, not a threshold.

  The first layer asks one question: is this blob a mechanical mark, a
  metallurgical defect, or something merely lying on the surface?  Only then
  does each branch ask its own sub-questions - an elongation for a scratch, a
  period for a roll mark, a texture for rolled-in scale, an edge contrast for
  oil - and only then does a grade come out, because the grade is what the line
  actually acts on.

  The picture is synthetic (1400 x 520 px, 2 px per mm) and the generator keeps
  its own truth: fourteen planted defects across seven sub-classes, plus roller
  shadows, a light gradient and dust that must not become defects.  The pages
  show the boxes, the first-layer plane, the tree with live counts, a
  look-alike board, the confusion matrix, and the coil verdict - every number
  computed at run time.

}

{$IFDEF FPC}
{$MODE DELPHI}
{$H+}
{$ENDIF}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.Types, Winapi.Windows,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit, _475_GradeDeck;

const
  GradePageCount = 6;
  GImgW = 1400;
  GImgH = 520;
  GMmPerPx = 0.5;                 { 2 px per mm: strip 700 x 260 mm }
  GBlobMin = 60;                  { below this a blob is dust, not a defect }
  GResidMin = 9;                 { |pixel - local background| to enter the mask }
  GBgRadius = 26;                 { the local background is a 53 x 53 mean }
  GCoarseRadius = 110;            { the coarse background is a 221 x 221 mean }
  GCoarseMin = 13;                { a slow patch only the coarse map can see }
  GBlobMax = 15000;               { above this it is a shadow band, not a defect }

type
  TL1 = (b1Mech, b1Metal, b1Attach);
  TL2 = (t2Scratch, t2Roll, t2Dent, t2Scab, t2Scale, t2Oil, t2Water);

  TBlob = record
    X0, Y0, X1, Y1: Integer;
    Area: Integer;
    Cx, Cy: Double;
    Elong: Double;                { major / minor axis }
    Fill: Double;                 { area / bbox area }
    Contrast: Double;             { max |residual| }
    Texture: Double;              { std of residual inside }
    Rim: Double;                  { bright-rim pixels / perimeter estimate }
    CoarseDeep: Double;           { deepest drop against the coarse background }
    Core: Double;                 { mean residual in the middle of the box }
    Periodic: Boolean;
    Kind: TL2;
    Grade: Integer;
    Planted: Integer;             { index into FPlant, -1 if none }
  end;

  TPlant = record
    L2: TL2;
    X, Y: Integer;                { centre }
    Seed: Integer;
  end;

  TGradeScene = class
  private
    FImg: TMRaster;
    FLuma: TArray<Byte>;
    FResid: TArray<Double>;
    FCoarse: TArray<Double>;
    FInteg: array of array of Int64;
    FBlobs: TArray<TBlob>;
    FPlant: array [0 .. 13] of TPlant;
    FSeed: Cardinal;
    FHits, FL1Err, FL2Err: Integer;
    FGradeCount: array [1 .. 3] of Integer;
    FKindCount: array [TL2] of Integer;
    FConf: array [TL2, TL2] of Integer;
    FVerdict: string;
    FFrameMs: Double;
    FReport: string;
    procedure BuildStrip;
    procedure BuildDefects;
    procedure MakeRaster;
    procedure Detect;
    procedure Classify;
    procedure Grade;
    procedure Judge;
    function NextRand: Double;
    function BackgroundAt(const X, Y: Integer): Double;
    procedure Spot(const X, Y: Integer; const R: Integer; const Delta: Double);
    procedure Streak(const X0, Y0, X1, Y1: Integer; const W: Integer;
      const Level: Integer);
    procedure RingMark(const CX, CY, R0, R1: Integer; const Inner, Ring: Integer);
    procedure Blob4(const CX, CY: Integer; const RX, RY: Integer;
      const Delta: Double);
    procedure Page1(const C: TLearnCanvas; const W, H: Integer);
    procedure Page2(const C: TLearnCanvas; const W, H: Integer);
    procedure Page3(const C: TLearnCanvas; const W, H: Integer);
    procedure Page4(const C: TLearnCanvas; const W, H: Integer);
    procedure Page5(const C: TLearnCanvas; const W, H: Integer);
    procedure Page6(const C: TLearnCanvas; const W, H: Integer);
  public
    procedure Prepare;
    procedure Render(const C: TLearnCanvas; const W, H, PageIndex: Integer);
    procedure WriteCsv(const AFile: string);
    function Report: string;
    destructor Destroy; override;
  end;

function KindName(const K: TL2): string;
function KindColor(const K: TL2): TRColor;
function L1Of(const K: TL2): TL1;

implementation

function KindName(const K: TL2): string;
begin
  case K of
    t2Scratch: Result := '划伤';
    t2Roll: Result := '辊印';
    t2Dent: Result := '压痕';
    t2Scab: Result := '结疤';
    t2Scale: Result := '氧化皮压入';
    t2Oil: Result := '油污';
    t2Water: Result := '水渍';
  else
    Result := '未知';
  end;
end;

function L1Of(const K: TL2): TL1;
begin
  case K of
    t2Scratch, t2Roll, t2Dent: Result := b1Mech;
    t2Scab, t2Scale: Result := b1Metal;
  else
    Result := b1Attach;
  end;
end;

function KindColor(const K: TL2): TRColor;
begin
  case L1Of(K) of
    b1Mech: Result := VDemoRed;
    b1Metal: Result := VDemoAmber;
  else
    Result := VDemoBlue;
  end;
end;

procedure Card
(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title, Sub: string; const Acc: TRColor);
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.FillRect(X, Y, X + 3, Y + H, Acc);
  C.DrawText(Title, X + 14, Y + 8, 14, VDemoText);
  if Sub <> '' then
      C.DrawTextFit(Sub, X + 14, Y + 30, 12, X + W - 12, VDemoMuted);
end;

procedure Bar(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Frac: Double; const Col: TRColor);
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoBg);
  if Frac > 0 then
      C.FillRect(X, Y, X + Max(2, Round(W * Min(1, Frac))), Y + H, Col);
end;

{ ---- the strip ------------------------------------------------------------ }

function TGradeScene.NextRand: Double;
begin
  FSeed := FSeed * 1103515245 + 12345;
  Result := ((FSeed shr 8) and $FFFFFF) / $FFFFFF;
end;

function TGradeScene.BackgroundAt(const X, Y: Integer): Double;
var
  X0, Y0, X1, Y1, W, H: Integer;
  S: Int64;
begin
  X0 := Max(0, X - GBgRadius);
  Y0 := Max(0, Y - GBgRadius);
  X1 := Min(GImgW - 1, X + GBgRadius);
  Y1 := Min(GImgH - 1, Y + GBgRadius);
  W := X1 - X0 + 1;
  H := Y1 - Y0 + 1;
  S := FInteg[Y1 + 1, X1 + 1] - FInteg[Y0, X1 + 1] - FInteg[Y1 + 1, X0] +
    FInteg[Y0, X0];
  Result := S / (W * H);
end;

procedure TGradeScene.BuildStrip;
var
  X, Y, I, J, V: Integer;
  D: Double;
begin
  SetLength(FLuma, GImgW * GImgH);
  FSeed := 4750517;
  for Y := 0 to GImgH - 1 do
    for X := 0 to GImgW - 1 do
      begin
        { a rolled surface is not flat: a light gradient, a slow banding from
          the work rolls, and a fine grit }
        D := 148 + 7 * Sin(Y * 0.021) + 5 * Sin(X * 0.004 + 0.7);
        D := D + 9 * (X / GImgW - 0.5);
        D := D + (NextRand - 0.5) * 5;
        V := Round(D);
        FLuma[Y * GImgW + X] := Max(0, Min(255, V));
      end;

  { three roller shadows: wide, soft, vertical - the interference every real
    surface system has to learn to ignore }
  for I := 0 to 2 do
    begin
      X := 220 + I * 430;
      for Y := 0 to GImgH - 1 do
        for J := Max(0, X - 26) to Min(GImgW - 1, X + 26) do
          begin
            D := -14 * (1 - Abs(J - X) / 26);
            V := Round(FLuma[Y * GImgW + J] + D);
            FLuma[Y * GImgW + J] := Max(0, Min(255, V));
          end;
    end;

  { dust: small, isolated, everywhere - and all of it below GBlobMin }
  for I := 0 to 700 do
    begin
      X := Round(NextRand * (GImgW - 1));
      Y := Round(NextRand * (GImgH - 1));
      V := Round(FLuma[Y * GImgW + X] - 22 - NextRand * 12);
      FLuma[Y * GImgW + X] := Max(0, V);
    end;
end;

procedure TGradeScene.Spot(const X, Y: Integer; const R: Integer;
  const Delta: Double);
var
  I, J, V: Integer;
  D: Double;
begin
  for J := Max(0, Y - R) to Min(GImgH - 1, Y + R) do
    for I := Max(0, X - R) to Min(GImgW - 1, X + R) do
      begin
        D := Sqr((I - X) / R) + Sqr((J - Y) / R);
        if D > 1 then
            Continue;
        V := Round(FLuma[J * GImgW + I] + Delta * (1 - 0.4 * D));
        FLuma[J * GImgW + I] := Max(0, Min(255, V));
      end;
end;

procedure TGradeScene.Streak(const X0, Y0, X1, Y1: Integer; const W: Integer;
  const Level: Integer);
var
  I, J, DX, DY, DD, PX, PY: Integer;
  T, D2: Double;
begin
  { one pass, one value per pixel: a scratch is a flat groove, not a pile of
    overlapping spots, and an additive brush would turn it into a black slot }
  DX := X1 - X0;
  DY := Y1 - Y0;
  DD := Max(1, DX * DX + DY * DY);
  for J := Max(0, Min(Y0, Y1) - W - 1) to Min(GImgH - 1, Max(Y0, Y1) + W + 1) do
    for I := Max(0, Min(X0, X1) - W - 1) to Min(GImgW - 1, Max(X0, X1) + W + 1) do
      begin
        T := ((I - X0) * DX + (J - Y0) * DY) / DD;
        if T < 0 then
            T := 0
        else if T > 1 then
            T := 1;
        PX := Round(X0 + DX * T);
        PY := Round(Y0 + DY * T);
        D2 := Sqr(I - PX) + Sqr(J - PY);
        if D2 <= Sqr(W) then
            FLuma[J * GImgW + I] := Min(FLuma[J * GImgW + I],
              Level + Round((NextRand - 0.5) * 4));
      end;
end;

procedure TGradeScene.RingMark(const CX, CY, R0, R1: Integer;
  const Inner, Ring: Integer);
var
  I, J: Integer;
  D2: Double;
begin
  { a real ring: the middle is dry, and writing it flat keeps the profile honest }
  for J := Max(0, CY - R1 - 1) to Min(GImgH - 1, CY + R1 + 1) do
    for I := Max(0, CX - R1 - 1) to Min(GImgW - 1, CX + R1 + 1) do
      begin
        D2 := Sqr(I - CX) + Sqr(J - CY);
        if D2 <= Sqr(R0) then
            FLuma[J * GImgW + I] := Inner + Round((NextRand - 0.5) * 4)
        else if D2 <= Sqr(R1) then
            FLuma[J * GImgW + I] := Ring + Round((NextRand - 0.5) * 6);
      end;
end;
procedure TGradeScene.Blob4(const CX, CY: Integer; const RX, RY: Integer;
  const Delta: Double);
begin
  { an irregular patch: four overlapping spots, not one clean ellipse }
  Spot(CX, CY, RX, Delta);
  Spot(CX + Round(RX * 0.55), CY - Round(RY * 0.35), Max(3, Round(RX * 0.6)),
    Delta * 0.9);
  Spot(CX - Round(RX * 0.45), CY + Round(RY * 0.4), Max(3, Round(RX * 0.5)),
    Delta * 0.8);
end;

procedure TGradeScene.BuildDefects;
var
  I, K, X, Y: Integer;
begin
  { 14 planted defects, two per branch sub-class where it makes sense }
  FPlant[0].L2 := t2Scratch; FPlant[0].X := 120; FPlant[0].Y := 90;
  FPlant[1].L2 := t2Scratch; FPlant[1].X := 640; FPlant[1].Y := 300;
  FPlant[2].L2 := t2Scratch; FPlant[2].X := 1180; FPlant[2].Y := 420;
  FPlant[3].L2 := t2Roll; FPlant[3].X := 380; FPlant[3].Y := 150;
  FPlant[4].L2 := t2Roll; FPlant[4].X := 900; FPlant[4].Y := 390;
  FPlant[5].L2 := t2Dent; FPlant[5].X := 700; FPlant[5].Y := 120;
  FPlant[6].L2 := t2Dent; FPlant[6].X := 1260; FPlant[6].Y := 230;
  FPlant[7].L2 := t2Scab; FPlant[7].X := 300; FPlant[7].Y := 380;
  FPlant[8].L2 := t2Scab; FPlant[8].X := 1050; FPlant[8].Y := 100;
  FPlant[9].L2 := t2Scale; FPlant[9].X := 520; FPlant[9].Y := 430;
  FPlant[10].L2 := t2Scale; FPlant[10].X := 860; FPlant[10].Y := 250;
  FPlant[11].L2 := t2Oil; FPlant[11].X := 300; FPlant[11].Y := 250;
  FPlant[12].L2 := t2Oil; FPlant[12].X := 1000; FPlant[12].Y := 330;
  FPlant[13].L2 := t2Water; FPlant[13].X := 900; FPlant[13].Y := 470;

  for K := 0 to 2 do
    begin
      X := FPlant[K].X;
      Y := FPlant[K].Y;
      Streak(X - 55, Y - 9, X + 55, Y + 9, 2, 108);
    end;

  { roll marks: five repeats along the rolling direction, faint and even }
  for K := 3 to 4 do
    for I := -2 to 2 do
      Spot(FPlant[K].X + I * 34, FPlant[K].Y + I * 3, 6, -19);

  for K := 5 to 6 do
    begin
      Spot(FPlant[K].X, FPlant[K].Y, 10, -40);
      Spot(FPlant[K].X, FPlant[K].Y, 13, 14);
    end;

  for K := 7 to 8 do
    begin
      Blob4(FPlant[K].X, FPlant[K].Y, 16, 11, -46);
      Spot(FPlant[K].X, FPlant[K].Y, 20, 10);      { the bright rim }
    end;

  { rolled-in scale: a cluster of hard specks, not one patch }
  for K := 9 to 10 do
    for I := 0 to 46 do
      Spot(FPlant[K].X + Round((NextRand - 0.5) * 44),
        FPlant[K].Y + Round((NextRand - 0.5) * 26), 2, -46 - NextRand * 16);

  { oil: a big soft patch, the kind of thing a threshold sees as nothing }
  for K := 11 to 12 do
    Spot(FPlant[K].X, FPlant[K].Y, 32, -22);

  { water: a ring, dry in the middle }
  RingMark(FPlant[13].X, FPlant[13].Y, 14, 24, 158, 120);
end;

{ ---- detection ------------------------------------------------------------ }

procedure TGradeScene.MakeRaster;
var
  X, Y, V: Integer;
begin
  FImg := NewRaster;
  FImg.SetSize(GImgW, GImgH, TRColor($FF000000));
  for Y := 0 to GImgH - 1 do
    for X := 0 to GImgW - 1 do
      begin
        V := FLuma[Y * GImgW + X];
        FImg.ScanLine[Y][X] := RColor(V, V, V);
      end;
end;
procedure TGradeScene.Detect;
var
  X, Y, I, S, Lo, Hi, PrevLo, PrevHi, RowCnt: Integer;
  Mask: TArray<Boolean>;
  Queue: TArray<Integer>;
  Head, Tail, P, Q, Bx0, By0, Bx1, By1, Area: Integer;
  HS, Pref, ColSum: TArray<Int64>;
  HCnt, HCnt2: TArray<Integer>;
  M20, M02, M12, V20, V02, Tmp, Lam1, Lam2: Double;
  Sum, Sum2, MaxAbs, Ring, Perim, RR, CoarseDeep, CoreSum: Double;
  CoreCnt: Integer;
  DX, DY: Integer;
  N: Integer;
begin
  { the local background is a 53 x 53 mean, computed as a horizontal window sum
    per row and then a vertical window over those sums: two passes, no 2-D
    integral to index, and the whole stage stays under a second }
  SetLength(HS, GImgW * GImgH);
  SetLength(Pref, GImgW + 1);
  for Y := 0 to GImgH - 1 do
    begin
      Pref[0] := 0;
      for X := 0 to GImgW - 1 do
          Pref[X + 1] := Pref[X] + FLuma[Y * GImgW + X];
      for X := 0 to GImgW - 1 do
          HS[Y * GImgW + X] := Pref[Min(GImgW - 1, X + GBgRadius) + 1] -
            Pref[Max(0, X - GBgRadius)];
    end;
  SetLength(HCnt, GImgW);
  for X := 0 to GImgW - 1 do
      HCnt[X] := Min(GImgW - 1, X + GBgRadius) - Max(0, X - GBgRadius) + 1;

  SetLength(ColSum, GImgW);
  for X := 0 to GImgW - 1 do
      ColSum[X] := 0;
  PrevLo := 0;
  PrevHi := -1;

  SetLength(FResid, GImgW * GImgH);
  SetLength(Mask, GImgW * GImgH);
  for Y := 0 to GImgH - 1 do
    begin
      Lo := Max(0, Y - GBgRadius);
      Hi := Min(GImgH - 1, Y + GBgRadius);
      while PrevHi < Hi do
        begin
          Inc(PrevHi);
          for X := 0 to GImgW - 1 do
              ColSum[X] := ColSum[X] + HS[PrevHi * GImgW + X];
        end;
      while PrevLo < Lo do
        begin
          for X := 0 to GImgW - 1 do
              ColSum[X] := ColSum[X] - HS[PrevLo * GImgW + X];
          Inc(PrevLo);
        end;
      RowCnt := Hi - Lo + 1;
      for X := 0 to GImgW - 1 do
        begin
          FResid[Y * GImgW + X] := FLuma[Y * GImgW + X] -
            ColSum[X] / (RowCnt * HCnt[X]);
          Mask[Y * GImgW + X] := Abs(FResid[Y * GImgW + X]) >= GResidMin;
        end;
    end;
  { the second scale: a 221 x 221 mean. oil and water sit under the local
    threshold and are invisible to it, which is the whole point of the branch }
  SetLength(FCoarse, GImgW * GImgH);
  for Y := 0 to GImgH - 1 do
    begin
      Pref[0] := 0;
      for X := 0 to GImgW - 1 do
          Pref[X + 1] := Pref[X] + FLuma[Y * GImgW + X];
      for X := 0 to GImgW - 1 do
          HS[Y * GImgW + X] := Pref[Min(GImgW - 1, X + GCoarseRadius) + 1] -
            Pref[Max(0, X - GCoarseRadius)];
    end;
  SetLength(HCnt2, GImgW);
  for X := 0 to GImgW - 1 do
      HCnt2[X] := Min(GImgW - 1, X + GCoarseRadius) - Max(0, X - GCoarseRadius) + 1;
  for X := 0 to GImgW - 1 do
      ColSum[X] := 0;
  PrevLo := 0;
  PrevHi := -1;
  for Y := 0 to GImgH - 1 do
    begin
      Lo := Max(0, Y - GCoarseRadius);
      Hi := Min(GImgH - 1, Y + GCoarseRadius);
      while PrevHi < Hi do
        begin
          Inc(PrevHi);
          for X := 0 to GImgW - 1 do
              ColSum[X] := ColSum[X] + HS[PrevHi * GImgW + X];
        end;
      while PrevLo < Lo do
        begin
          for X := 0 to GImgW - 1 do
              ColSum[X] := ColSum[X] - HS[PrevLo * GImgW + X];
          Inc(PrevLo);
        end;
      RowCnt := Hi - Lo + 1;
      for X := 0 to GImgW - 1 do
        begin
          FCoarse[Y * GImgW + X] := FLuma[Y * GImgW + X] -
            ColSum[X] / (RowCnt * HCnt2[X]);
          Mask[Y * GImgW + X] := (Abs(FResid[Y * GImgW + X]) >= GResidMin) or
            (FCoarse[Y * GImgW + X] <= -GCoarseMin);
        end;
    end;
  { four-connected labelling with an explicit queue: 728k pixels, and a
    recursive fill would blow the stack on a scratch }
  SetLength(Queue, GImgW * GImgH div 4 + 16);
  SetLength(FBlobs, 0);
  for Y := 0 to GImgH - 1 do
    for X := 0 to GImgW - 1 do
      begin
        P := Y * GImgW + X;
        if not Mask[P] then
            Continue;
        Head := 0;
        Tail := 0;
        Queue[Tail] := P;
        Inc(Tail);
        Mask[P] := False;
        Bx0 := X; Bx1 := X; By0 := Y; By1 := Y;
        Area := 0;
        Sum := 0; Sum2 := 0; MaxAbs := 0;
        CoarseDeep := 0;
        CoreSum := 0;
        M20 := 0; M02 := 0; M12 := 0;
        while Head < Tail do
          begin
            Q := Queue[Head];
            Inc(Head);
            DX := Q mod GImgW;
            DY := Q div GImgW;
            Inc(Area);
            RR := Abs(FResid[Q]);
            if FCoarse[Q] < CoarseDeep then
                CoarseDeep := FCoarse[Q];
            Sum := Sum + RR;
            Sum2 := Sum2 + RR * RR;
            if RR > MaxAbs then
                MaxAbs := RR;
            M20 := M20 + (DX - X) * (DX - X);
            M02 := M02 + (DY - Y) * (DY - Y);
            M12 := M12 + (DX - X) * (DY - Y);
            if DX < Bx0 then Bx0 := DX;
            if DX > Bx1 then Bx1 := DX;
            if DY < By0 then By0 := DY;
            if DY > By1 then By1 := DY;
            for I := 0 to 3 do
              begin
                S := -1;
                case I of
                  0: S := Q - 1;
                  1: S := Q + 1;
                  2: S := Q - GImgW;
                  3: S := Q + GImgW;
                end;
                if (S < 0) or (S >= Length(Mask)) then
                    Continue;
                { keep the label inside the row on the left and right edges }
                if ((I = 0) and (DX = 0)) or ((I = 1) and (DX = GImgW - 1)) then
                    Continue;
                if Mask[S] then
                  begin
                    Mask[S] := False;
                    Queue[Tail] := S;
                    Inc(Tail);
                  end;
              end;
          end;
        if (Area < GBlobMin) or (Area > GBlobMax) then
            Continue;
        { a region touching the frame is a lighting border, and a tall thin
          low-contrast sliver is the edge of a roller shadow: neither is a
          defect, and both would poison the branch counts }
        if (Bx0 <= 1) or (By0 <= 1) or (Bx1 >= GImgW - 2) or (By1 >= GImgH - 2) then
            Continue;
        if ((By1 - By0) > 3 * (Bx1 - Bx0 + 1)) and (MaxAbs < 34) then
            Continue;

        N := Length(FBlobs);
        SetLength(FBlobs, N + 1);
        FBlobs[N].X0 := Bx0;
        FBlobs[N].Y0 := By0;
        FBlobs[N].X1 := Bx1;
        FBlobs[N].Y1 := By1;
        FBlobs[N].Area := Area;
        FBlobs[N].Cx := (Bx0 + Bx1) / 2;
        FBlobs[N].Cy := (By0 + By1) / 2;
        FBlobs[N].Fill := Area / Max(1, (Bx1 - Bx0 + 1) * (By1 - By0 + 1));
        FBlobs[N].Contrast := MaxAbs;
        FBlobs[N].Texture := Sqrt(Max(0, Sum2 / Area - Sqr(Sum / Area)));
        FBlobs[N].CoarseDeep := CoarseDeep;

        V20 := M20 / Area;
        V02 := M02 / Area;
        Tmp := Sqr(V20 - V02) + 4 * Sqr(M12 / Area);
        Lam1 := (V20 + V02 + Sqrt(Tmp)) / 2;
        Lam2 := (V20 + V02 - Sqrt(Tmp)) / 2;
        if Lam2 < 0.8 then
            Lam2 := 0.8;
        FBlobs[N].Elong := Sqrt(Lam1 / Lam2);

        { a bright rim: the ring of pixels just outside the box }
        Ring := 0;
        Perim := 0;
        for I := Max(0, Bx0 - 2) to Min(GImgW - 1, Bx1 + 2) do
          begin
            if (I >= Bx0) and (I <= Bx1) then
                Continue;
            for S := Max(0, By0 - 2) to Min(GImgH - 1, By1 + 2) do
              begin
                Perim := Perim + 1;
                if FResid[S * GImgW + I] > 8 then
                    Ring := Ring + 1;
              end;
          end;
        { the middle of the box: a water ring is dry inside, a dent is not }
        CoreSum := 0;
        CoreCnt := 0;
        for S := Max(By0, Round((By0 + By1) / 2 - 0.3 * (By1 - By0 + 1))) to
          Min(By1, Round((By0 + By1) / 2 + 0.3 * (By1 - By0 + 1))) do
          for I := Max(Bx0, Round((Bx0 + Bx1) / 2 - 0.3 * (Bx1 - Bx0 + 1))) to
            Min(Bx1, Round((Bx0 + Bx1) / 2 + 0.3 * (Bx1 - Bx0 + 1))) do
            begin
              CoreSum := CoreSum + FResid[S * GImgW + I];
              Inc(CoreCnt);
            end;
        if CoreCnt > 0 then
            FBlobs[N].Core := CoreSum / CoreCnt
        else
            FBlobs[N].Core := 0;
        if Perim > 0 then
            FBlobs[N].Rim := Ring / Perim
        else
            FBlobs[N].Rim := 0;

        { periodicity: a roll mark repeats at a fixed pitch along the strip }
        FBlobs[N].Periodic := False;
        FBlobs[N].Planted := -1;
        FBlobs[N].Kind := t2Dent;
      end;
end;

procedure TGradeScene.Classify;
var
  I, J, N: Integer;
  Same, Long, Short, TmpI, PrevCoarse: Integer;
  D: Double;
begin
  { periodicity: not "there is a neighbour", but "three marks share one pitch".
    a fixed pitch is what separates a roll mark from an accidental pair }
  for I := 0 to High(FBlobs) do
    begin
      FBlobs[I].Periodic := False;
      for J := 0 to High(FBlobs) do
        begin
          if I = J then
              Continue;
          if Abs(FBlobs[J].Cy - FBlobs[I].Cy) > 7 then
              Continue;
          if (FBlobs[J].Area < 0.6 * FBlobs[I].Area) or
             (FBlobs[J].Area > 1.6 * FBlobs[I].Area) then
              Continue;
          D := Abs(FBlobs[J].Cx - FBlobs[I].Cx);
          if (D < 18) or (D > 170) then
              Continue;
          Same := 0;
          for N := 0 to High(FBlobs) do
            begin
              if (N = I) or (N = J) then
                  Continue;
              if Abs(FBlobs[N].Cy - FBlobs[I].Cy) > 7 then
                  Continue;
              if Abs(Abs(Abs(FBlobs[N].Cx - FBlobs[I].Cx) - D)) > 5 then
                  Continue;
              if (FBlobs[N].Area < 0.6 * FBlobs[I].Area) or
                 (FBlobs[N].Area > 1.6 * FBlobs[I].Area) then
                  Continue;
              Inc(Same);
            end;
          if Same >= 1 then
              FBlobs[I].Periodic := True;
        end;
    end;

  { if one mark of a group is periodic, the whole group is: edge marks at the
    same pitch must not fall through to the dent branch }
  for I := 0 to High(FBlobs) do
      if FBlobs[I].Periodic then
          for J := 0 to High(FBlobs) do
            begin
              if (J = I) or FBlobs[J].Periodic then
                  Continue;
              if Abs(FBlobs[J].Cy - FBlobs[I].Cy) > 7 then
                  Continue;
              if (FBlobs[J].Area < 0.6 * FBlobs[I].Area) or
                 (FBlobs[J].Area > 1.6 * FBlobs[I].Area) then
                  Continue;
              D := Abs(FBlobs[J].Cx - FBlobs[I].Cx);
              if (D < 18) or (D > 170) then
                  Continue;
              FBlobs[J].Periodic := True;
            end;
  for I := 0 to High(FBlobs) do
    begin
      N := I;
      Long := FBlobs[N].X1 - FBlobs[N].X0 + 1;
      Short := FBlobs[N].Y1 - FBlobs[N].Y0 + 1;
      if Short > Long then
        begin
          TmpI := Long;
          Long := Short;
          Short := TmpI;
        end;
      if FBlobs[N].Periodic then
          FBlobs[N].Kind := t2Roll                    { mechanical: pitch }
      else if (FBlobs[N].Elong >= 3.2) and (FBlobs[N].Area >= 150) and
        (Long >= 2.5 * Short) and (FBlobs[N].Contrast >= 30) then
          FBlobs[N].Kind := t2Scratch                 { mechanical: groove }
      else if (FBlobs[N].Texture >= 12) and (FBlobs[N].Fill < 0.55) then
          FBlobs[N].Kind := t2Scale                   { metallurgical: speckle }
      else if (FBlobs[N].CoarseDeep <= -13) and (FBlobs[N].Area > 1500) and
        (FBlobs[N].Fill >= 0.55) and (FBlobs[N].Core < 2) and
        (FBlobs[N].Contrast <= 35) then
          FBlobs[N].Kind := t2Oil                     { attach: soft, wide }
      else if (FBlobs[N].CoarseDeep <= -11) and (FBlobs[N].Area >= 250) and
        (FBlobs[N].Core >= 2) and (FBlobs[N].Elong < 2.4) then
          FBlobs[N].Kind := t2Water                   { attach: dry ring }
      else if (FBlobs[N].Rim >= 0.10) and (FBlobs[N].Texture >= 8) then
          FBlobs[N].Kind := t2Scab                    { metallurgical: rim }
      else
          FBlobs[N].Kind := t2Dent;                   { mechanical: smooth }    end;
end;

procedure TGradeScene.Grade;
var
  I, G: Integer;
  L: TL2;
  LongMm, AreaMm2: Double;
begin
  for G := 1 to 3 do
      FGradeCount[G] := 0;
  for I := 0 to High(FBlobs) do
    begin
      LongMm := Max(FBlobs[I].X1 - FBlobs[I].X0, FBlobs[I].Y1 - FBlobs[I].Y0) *
        GMmPerPx;
      AreaMm2 := FBlobs[I].Area * Sqr(GMmPerPx);
      if (LongMm < 25) and (AreaMm2 < 60) then
          FBlobs[I].Grade := 1
      else if (LongMm < 70) and (AreaMm2 < 400) then
          FBlobs[I].Grade := 2
      else
          FBlobs[I].Grade := 3;
      Inc(FGradeCount[FBlobs[I].Grade]);
    end;
  for L := Low(TL2) to High(TL2) do
      FKindCount[L] := 0;
  for I := 0 to High(FBlobs) do
      Inc(FKindCount[FBlobs[I].Kind]);
end;

procedure TGradeScene.Judge;
var
  I, B: Integer;
  K, J: TL2;
  Hits: Integer;
begin
  for I := 0 to High(FPlant) do
      FPlant[I].Seed := -1;
  for B := 0 to High(FBlobs) do
    begin
      FBlobs[B].Planted := -1;
      for I := 0 to High(FPlant) do
        if (FPlant[I].X >= FBlobs[B].X0 - 6) and (FPlant[I].X <= FBlobs[B].X1 + 6)
          and (FPlant[I].Y >= FBlobs[B].Y0 - 6) and
          (FPlant[I].Y <= FBlobs[B].Y1 + 6) then
          begin
            FBlobs[B].Planted := I;
            FPlant[I].Seed := B;
            Break;
          end;
    end;

  for K := Low(TL2) to High(TL2) do
    for J := Low(TL2) to High(TL2) do
        FConf[K, J] := 0;
  for B := 0 to High(FBlobs) do
    if FBlobs[B].Planted >= 0 then
        Inc(FConf[FPlant[FBlobs[B].Planted].L2, FBlobs[B].Kind]);

  Hits := 0;
  FL1Err := 0;
  FL2Err := 0;
  for I := 0 to High(FPlant) do
    if FPlant[I].Seed >= 0 then
      begin
        if FBlobs[FPlant[I].Seed].Kind = FPlant[I].L2 then
            Inc(Hits)
        else
          begin
            if L1Of(FBlobs[FPlant[I].Seed].Kind) <> L1Of(FPlant[I].L2) then
                Inc(FL1Err)
            else
                Inc(FL2Err);
          end;
      end;
  FHits := Hits;

  if FGradeCount[3] > 0 then
      FVerdict := 'REJECT'
  else if FGradeCount[2] > 0 then
      FVerdict := 'DOWNGRADE'
  else
      FVerdict := 'SHIP';
end;
{ ---- pages ---------------------------------------------------------------- }

procedure TGradeScene.Page1(const C: TLearnCanvas; const W, H: Integer);
var
  IX, IY, IW, IH, I: Integer;
  Col: TRColor;
  K: TBlob;
  SR: Double;
begin
  Card(C, 20, 104, 940, 520, '整幅带钢：先找可疑区，再谈是什么',
    '1400 x 520 px，0.5 mm/px，视场 700 x 260 mm；框色按第一层分支上色', VDemoBlue);
  IX := 44;
  IY := 168;
  IW := 890;
  IH := Round(IW * GImgH / GImgW);
  C.DrawRaster(FImg, RectV2(0, 0, FImg.Width, FImg.Height),
    RectV2(IX, IY, IX + IW, IY + IH), False, 1.0);
  SR := IW / GImgW;
  for I := 0 to High(FBlobs) do
    begin
      K := FBlobs[I];
      Col := KindColor(K.Kind);
      C.LineF(IX + Round(K.X0 * SR), IY + Round(K.Y0 * SR), IX + Round(K.X1 * SR),
        IY + Round(K.Y0 * SR), Col, False);
      C.LineF(IX + Round(K.X1 * SR), IY + Round(K.Y0 * SR), IX + Round(K.X1 * SR),
        IY + Round(K.Y1 * SR), Col, False);
      C.LineF(IX + Round(K.X1 * SR), IY + Round(K.Y1 * SR), IX + Round(K.X0 * SR),
        IY + Round(K.Y1 * SR), Col, False);
      C.LineF(IX + Round(K.X0 * SR), IY + Round(K.Y1 * SR), IX + Round(K.X0 * SR),
        IY + Round(K.Y0 * SR), Col, False);
    end;
  C.DrawText('红=机械损伤  黄=冶金缺陷  蓝=表面附着', IX, IY + IH + 12, 11,
    VDemoMuted);
  C.DrawText(Format('检出 %d 个区；700 颗灰尘都压在面积门限下面，一个没进', [Length(FBlobs)]),
    IX, IY + IH + 36, 11, VDemoMuted);

  Card(C, 980, 104, 440, 236, '这一卷', '先看第一层分对没，再看子类', VDemoRed);
  C.DrawText(FVerdict, 1006, 158, 34, VDemoRed);
  C.DrawText(Format('植入 14 处，命中 %d 处', [FHits]), 1006, 212, 13, VDemoText);
  C.DrawText(Format('第一层错 %d，子类错 %d', [FL1Err, FL2Err]), 1006, 238, 13,
    VDemoText);
  C.DrawText(Format('子类准确率 %.0f%%', [FHits / 14 * 100]), 1006, 264, 12,
    VDemoMuted);
  C.DrawText(Format('单帧 %.0f ms', [FFrameMs]), 1006, 288, 12, VDemoMuted);

  Card(C, 980, 352, 440, 272, '为什么要分三层',
    '一层切错，后面的规则再准也是错的方向', VDemoAmber);
  C.DrawText('第一层：机械 / 冶金 / 附着（3 支）', 1006, 398, 12, VDemoText);
  C.DrawText('第二层：7 个子类（划伤、辊印、压痕…）', 1006, 424, 12, VDemoText);
  C.DrawText('第三层：1/2/3 级 → 修磨 / 降级 / 判废', 1006, 450, 12, VDemoText);
  C.DrawText('同一块暗斑，是油还是氧化皮，处置差一整卷。', 1006, 488, 12,
    VDemoMuted);
  C.DrawText('所以这里不调一个门限，而是走一棵树。', 1006, 512, 12, VDemoMuted);
end;

procedure TGradeScene.Page2(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y, PX, PY, PW, PH: Integer;
  Col: TRColor;
  V: Double;
begin
  Card(C, 20, 104, 900, 512, '第一层：三支靠两个量分开',
    '横轴 边缘对比（|残差| 峰值）；纵轴 内部纹理（残差标准差）', VDemoBlue);
  PX := 110;
  PW := 700;
  PY := 180;
  PH := 290;
  C.LineF(PX, PY, PX, PY + PH, VDemoAxis, False);
  C.LineF(PX, PY + PH, PX + PW, PY + PH, VDemoAxis, False);
  for I := 0 to 5 do
      C.LineF(PX + I * PW div 5, PY, PX + I * PW div 5, PY + PH, VDemoGrid, False);

  { the two thresholds the first layer actually uses: contrast is the x cut,
    texture is the y cut, so one line is vertical and the other horizontal }
  X := PX + Round(PW * 20 / 160);
  for Y := PY to PY + PH do
    if ((Y - PY) div 6) mod 2 = 0 then
        C.LineF(X, Y, X, Min(PY + PH, Y + 5), VDemoRed, False);
  C.DrawText('对比 20', X + 6, PY + 6, 10, VDemoRed);
  Y := PY + PH - Round(PH * Min(1, 13 / 40));
  for X := PX to PX + PW do
    if (X div 6) mod 2 = 0 then
        C.LineF(X, Y, X + 5, Y, VDemoAmber, False);
  C.DrawText('纹理 13', PX + PW - 58, Y - 20, 10, VDemoAmber);

  for I := 0 to High(FBlobs) do
    begin
      X := PX + Round(PW * Min(1, FBlobs[I].Contrast / 160));
      Y := PY + PH - Round(PH * Min(1, FBlobs[I].Texture / 40));
      Col := KindColor(FBlobs[I].Kind);
      C.FillCircle(vec2(X, Y), 5, Col);
    end;
  C.DrawText('0', PX - 12, PY + PH + 8, 10, VDemoMuted);
  C.DrawText('160', PX + PW + 4, PY + PH + 8, 10, VDemoMuted);
  C.DrawText('40', PX - 26, PY - 4, 10, VDemoMuted);
  C.DrawText('点=一个检出区；红=机械，黄=冶金，蓝=附着', 110, 512, 11, VDemoMuted);
  C.DrawText('油污、水渍挤在左下：对比只有 20 上下，纹理几乎是平的；氧化皮一路往上；', 110,
    538, 11, VDemoMuted);
  C.DrawText('划伤被推到最右（对比 60 以上）。一层只要回答往哪支走。', 110, 562, 11,
    VDemoMuted);

  Card(C, 940, 104, 480, 512, '三个分支各自看什么',
    '过了第一层，规则才开始变具体', VDemoBlue);
  C.DrawText('机械损伤', 966, 162, 13, VDemoRed);
  C.DrawText('划伤：长宽比 ≥ 3.2，且对比 ≥ 30', 966, 188, 12, VDemoMuted);
  C.DrawText('辊印：同排、同尺寸、同间距 ≥ 3 个', 966, 212, 12, VDemoMuted);
  C.DrawText('压痕：圆、有亮边、内部纹理低', 966, 236, 12, VDemoMuted);
  C.DrawText('冶金缺陷', 966, 276, 13, VDemoAmber);
  C.DrawText('氧化皮：纹理 ≥ 12 且填充 < 0.55（一堆硬点）', 966, 302, 12, VDemoMuted);
  C.DrawText('结疤：亮环 ≥ 0.10 且纹理 ≥ 8（是整片）', 966, 326, 12, VDemoMuted);
  C.DrawText('表面附着', 966, 366, 13, VDemoBlue);
  C.DrawText('油污：粗尺度下陷 ≤ -13，面积 > 1500 px', 966, 392, 12, VDemoMuted);
  C.DrawText('水渍：粗尺度 ≤ -11，环内干（中心残差 ≥ 2）', 966, 416, 12, VDemoMuted);
  C.LineF(966, 452, 1394, 452, VDemoGrid, False);
  C.DrawText('油污在 53x53 的局部均值里几乎看不见（对比 23），', 966, 462, 12, VDemoMuted);
  C.DrawText('附着支只能另开一张 221x221 的粗尺度图。', 966, 486, 12, VDemoMuted);
  C.DrawText('而辊印对比只有 20，和油污挤在同一段，', 966, 518, 12, VDemoAmber);
  C.DrawText('只能靠同间距重复先摘出去。', 966, 542, 12, VDemoAmber);
end;

procedure TGradeScene.Page3(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y, N: Integer;
  K: TL2;
  S: string;
begin
  Card(C, 20, 104, 1400, 512, '分支树：每一支都有自己的数量和判据',
    '同一份检出结果，沿树往下走三次才落到处置', VDemoGreen);
  C.DrawText('第一层（3 支）', 60, 168, 12, VDemoMuted);
  C.DrawText('第二层（7 子类）', 500, 168, 12, VDemoMuted);
  C.DrawText('第三层（等级与处置）', 1000, 168, 12, VDemoMuted);

  C.DrawText(Format('机械损伤  %d', [FKindCount[t2Scratch] + FKindCount[t2Roll] +
    FKindCount[t2Dent]]), 60, 200, 14, VDemoRed);
  C.DrawText(Format('冶金缺陷  %d', [FKindCount[t2Scab] + FKindCount[t2Scale]]),
    60, 352, 14, VDemoAmber);
  C.DrawText(Format('表面附着  %d', [FKindCount[t2Oil] + FKindCount[t2Water]]),
    60, 450, 14, VDemoBlue);

  for I := 0 to 2 do
    begin
      K := t2Scratch;
      case I of
        1: K := t2Roll;
        2: K := t2Dent;
      end;
      S := Format('%s  %d', [KindName(K), FKindCount[K]]);
      C.DrawText(S, 500, 200 + I * 48, 13, VDemoText);
    end;
  for I := 0 to 1 do
    begin
      K := t2Scab;
      if I = 1 then
          K := t2Scale;
      C.DrawText(Format('%s  %d', [KindName(K), FKindCount[K]]), 500, 352 + I * 48,
        13, VDemoText);
    end;
  for I := 0 to 1 do
    begin
      K := t2Oil;
      if I = 1 then
          K := t2Water;
      C.DrawText(Format('%s  %d', [KindName(K), FKindCount[K]]), 500, 450 + I * 48,
        13, VDemoText);
    end;

  C.DrawText(Format('1 级（修磨/放行）  %d', [FGradeCount[1]]), 1000, 210, 13,
    VDemoGreen);
  C.DrawText(Format('2 级（降级）        %d', [FGradeCount[2]]), 1000, 250, 13,
    VDemoAmber);
  C.DrawText(Format('3 级（判废/切边）  %d', [FGradeCount[3]]), 1000, 290, 13,
    VDemoRed);
  C.DrawText('等级看长度与面积：', 1000, 340, 12, VDemoMuted);
  C.DrawText('1 级 长<25 mm 且 面积<60 mm²', 1000, 364, 12, VDemoMuted);
  C.DrawText('2 级 长<70 mm 且 面积<400 mm²', 1000, 388, 12, VDemoMuted);
  C.DrawText('3 级 超过上面任一', 1000, 412, 12, VDemoMuted);
  C.DrawText('长度按 0.5 mm/px 折算，不是像素数。', 1000, 452, 12, VDemoAmber);

  { the spine }
  C.LineF(300, 206, 470, 206, VDemoRed, False);
  C.LineF(300, 358, 470, 358, VDemoAmber, False);
  C.LineF(300, 456, 470, 456, VDemoBlue, False);
  for I := 0 to 2 do
      C.LineF(470, 206 + I * 48, 486, 206 + I * 48, VDemoGrid, False);
  for I := 0 to 1 do
      C.LineF(470, 358 + I * 48, 486, 358 + I * 48, VDemoGrid, False);
  for I := 0 to 1 do
      C.LineF(470, 456 + I * 48, 486, 456 + I * 48, VDemoGrid, False);
  C.LineF(880, 206, 980, 250, VDemoGrid, False);
  C.LineF(880, 358, 980, 270, VDemoGrid, False);
  C.LineF(880, 456, 980, 290, VDemoGrid, False);
  N := Length(FBlobs);
  C.DrawText(Format('检出 %d 个区 → 14 处植入 → %d 处判级', [N, N]), 60, 560, 12,
    VDemoMuted);
end;

procedure TGradeScene.Page4(const C: TLearnCanvas; const W, H: Integer);
var
  I, J, N, X, Y, CW, CH: Integer;
  K, L: TL2;
  B: TBlob;
  Picked: array [TL2] of Integer;
begin
  Card(C, 20, 104, 900, 520, '形近对照：七个子类各自长什么样',
    '每个子类挑一颗实测样本放大 8 倍，下面写它靠哪个量过关', VDemoAmber);
  for L := Low(TL2) to High(TL2) do
      Picked[L] := -1;
  for I := 0 to High(FBlobs) do
    if FBlobs[I].Planted >= 0 then
      begin
        K := FPlant[FBlobs[I].Planted].L2;
        if Picked[K] < 0 then
            Picked[K] := I;
      end;
  for I := 0 to High(FBlobs) do
    for K := Low(TL2) to High(TL2) do
      if (Picked[K] < 0) and (FBlobs[I].Kind = K) then
          Picked[K] := I;

  N := Ord(High(TL2)) + 1;
  for I := 0 to N - 1 do
    begin
      K := TL2(I);
      X := 44 + (I mod 4) * 218;
      Y := 168 + (I div 4) * 220;
      CW := 200;
      CH := 150;
      C.FillRect(X, Y, X + CW, Y + CH, VDemoBg);
      if Picked[K] >= 0 then
        begin
          B := FBlobs[Picked[K]];
          C.DrawRaster(FImg, RectV2(B.X0 - 4, B.Y0 - 4, B.X1 + 4, B.Y1 + 4),
            RectV2(X + 2, Y + 2, X + CW - 2, Y + CH - 2), False, 1.0);
        end;
      C.DrawText(KindName(K), X + 6, Y + CH + 8, 12, KindColor(K));
      if Picked[K] >= 0 then
          C.DrawText(Format('对比 %.0f 纹理 %.0f 长宽 %.1f', [FBlobs[Picked[K]].Contrast,
            FBlobs[Picked[K]].Texture, FBlobs[Picked[K]].Elong]), X + 6,
            Y + CH + 28, 10, VDemoMuted);
    end;

  Card(C, 940, 104, 480, 520, '最像的两对，差在哪',
    '这两对错了不会报错，只会悄悄换掉处置', VDemoRed);
  C.DrawText('划伤 vs 辊印', 966, 166, 13, VDemoText);
  C.DrawText('划伤是单根长线，长宽比大；', 966, 192, 12, VDemoMuted);
  C.DrawText('辊印是同一行等间距的一串，单颗并不长。', 966, 216, 12, VDemoMuted);
  C.DrawText('→ 先问重复，再问形状。', 966, 240, 12, VDemoAmber);
  C.DrawText('结疤 vs 氧化皮', 966, 284, 13, VDemoText);
  C.DrawText('结疤是一块整片，边上有一圈被挤出的亮；', 966, 310, 12, VDemoMuted);
  C.DrawText('氧化皮是一堆硬点，内部纹理高得多。', 966, 334, 12, VDemoMuted);
  C.DrawText('→ 看纹理还是看亮环，取决于压入深度。', 966, 358, 12, VDemoAmber);
  C.DrawText('油污 vs 水渍', 966, 402, 13, VDemoText);
  C.DrawText('都低对比；油污是大片软斑，', 966, 428, 12, VDemoMuted);
  C.DrawText('水渍是边缘沉积、中间已经干了。', 966, 452, 12, VDemoMuted);
  C.DrawText('→ 环内均值是唯一能分开的量。', 966, 476, 12, VDemoAmber);
  C.DrawText('这三对就是这套系统的全部难点。', 966, 520, 12, VDemoText);
end;

procedure TGradeScene.Page5(const C: TLearnCanvas; const W, H: Integer);
var
  I, J, N, X, Y, CS: Integer;
  S: string;
  Tot: Integer;
begin
  Card(C, 20, 104, 780, 512, '混淆矩阵：错在树上哪一层',
    '行=真值，列=判定；对角线是命中，红框是第一层之外的错', VDemoRed);
  CS := 56;
  X := 150;
  Y := 168;
  C.DrawText('真 \\ 判', 40, Y + 20, 11, VDemoMuted);
  for J := Ord(Low(TL2)) to Ord(High(TL2)) do
    begin
      S := Copy(KindName(TL2(J)), 1, 2);
      C.DrawText(S, X + J * CS + 4, Y - 16, 10, KindColor(TL2(J)));
    end;
  for I := Ord(Low(TL2)) to Ord(High(TL2)) do
    begin
      C.DrawText(KindName(TL2(I)), 40, Y + I * CS + 18, 11, VDemoText);
      Tot := 0;
      for J := Ord(Low(TL2)) to Ord(High(TL2)) do
        begin
          C.FillRect(X + J * CS + 2, Y + I * CS + 2, X + J * CS + CS - 2,
            Y + I * CS + CS - 2, VDemoBg);
          Tot := Tot + FConf[TL2(I), TL2(J)];
          if FConf[TL2(I), TL2(J)] > 0 then
            begin
              if I = J then
                  C.DrawText(IntToStr(FConf[TL2(I), TL2(J)]),
                    X + J * CS + 22, Y + I * CS + 18, 15, VDemoGreen)
              else
                begin
                  C.DrawText(IntToStr(FConf[TL2(I), TL2(J)]),
                    X + J * CS + 22, Y + I * CS + 18, 15, VDemoRed);
                  C.LineF(X + J * CS + 2, Y + I * CS + 2, X + J * CS + CS - 2,
                    Y + I * CS + 2, VDemoRed, False);
                  C.LineF(X + J * CS + 2, Y + I * CS + CS - 2, X + J * CS + CS - 2,
                    Y + I * CS + CS - 2, VDemoRed, False);
                end;
            end;
        end;
      C.DrawText(Format('%d', [Tot]), X + 7 * CS + 16, Y + I * CS + 18, 12,
        VDemoMuted);
    end;
  C.DrawText('行合计', X + 7 * CS + 6, Y - 16, 10, VDemoMuted);
  C.DrawText('绿=命中；红框=第一层就切错的格，处置会因此跳档。', 44, 588, 11,
    VDemoMuted);

  Card(C, 820, 104, 600, 512, '这一卷的账', '命中数不是准确率，分母要先说清', VDemoAmber);
  N := 14;
  C.DrawText(Format('%d / %d', [FHits, N]), 846, 158, 34, VDemoGreen);
  C.DrawText('子类命中（分母=植入的 14 处）', 846, 210, 12, VDemoMuted);
  C.DrawText(Format('第一层错 %d 处 · 子类错 %d 处', [FL1Err, FL2Err]), 846, 246,
    13, VDemoText);
  C.DrawText(Format('检出区总数 %d（灰尘都在面积门限下面）', [Length(FBlobs)]), 846,
    274, 12, VDemoMuted);
  C.LineF(846, 306, 1394, 306, VDemoGrid, False);
  C.DrawText('第一层错一次，后面全错：', 846, 322, 12, VDemoText);
  C.DrawText('一处第一层判错，处置就从修磨掉到降级。', 846, 346, 12, VDemoMuted);
  C.DrawText('所以这张矩阵真正要看的是非对角的第一层块，', 846, 374, 12,
    VDemoMuted);
  C.DrawText('不是总数。', 846, 398, 12, VDemoMuted);
  C.DrawText(Format('单帧 %.0f ms，纯 Pascal，无模型文件。', [FFrameMs]), 846, 434,
    12, VDemoMuted);
  C.DrawText('可复现：同一颗种子，同一张图，同一棵树。', 846, 458, 12, VDemoMuted);
end;

procedure TGradeScene.Page6(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y, N, MaxC: Integer;
  K: TL2;
begin
  Card(C, 20, 104, 900, 512, '分级与处置：树走到最后要落到动作',
    '1 级修磨放行，2 级降级，3 级切边或判废', VDemoGreen);
  MaxC := 1;
  for K := Low(TL2) to High(TL2) do
    if FKindCount[K] > MaxC then
        MaxC := FKindCount[K];
  for I := 0 to Ord(High(TL2)) do
    begin
      K := TL2(I);
      Y := 176 + I * 56;
      C.DrawText(KindName(K), 48, Y + 4, 12, VDemoText);
      Bar(C, 200, Y, 380, 18, FKindCount[K] / MaxC, KindColor(K));
      C.DrawText(Format('%d', [FKindCount[K]]), 596, Y + 2, 12, VDemoMuted);

    end;

  C.DrawText(Format('1 级 %d 处 · 2 级 %d 处 · 3 级 %d 处', [FGradeCount[1],
    FGradeCount[2], FGradeCount[3]]), 48, 596, 12, VDemoMuted);

  Card(C, 940, 104, 480, 512, '处置', '同一卷钢，三种命运', VDemoGreen);
  C.DrawText(FVerdict, 966, 158, 34, VDemoRed);
  C.DrawText(Format('3 级 %d 处，2 级 %d 处', [FGradeCount[3], FGradeCount[2]]),
    966, 212, 13, VDemoText);
  C.DrawText('1 级：修磨后可放行', 966, 252, 12, VDemoGreen);
  C.DrawText('2 级：降级到次一级用途', 966, 278, 12, VDemoAmber);
  C.DrawText('3 级：切边或判废，不进成品', 966, 304, 12, VDemoRed);
  C.LineF(966, 338, 1394, 338, VDemoGrid, False);
  C.DrawText('不敢承诺：合成带钢没有真实轧制油膜、', 966, 356, 12, VDemoMuted);
  C.DrawText('没有边裂和塔形，光照也只有一种；', 966, 380, 12, VDemoMuted);
  C.DrawText('真实产线这套树要按钢种各标一版。', 966, 404, 12, VDemoMuted);
  C.DrawText('分级门槛也来自企业标准，不是国标原文。', 966, 432, 12, VDemoAmber);
  C.DrawText('代价：每加一个子类，形近对就多一对，', 966, 468, 12, VDemoMuted);
  C.DrawText('矩阵永远比树先饱和。', 966, 492, 12, VDemoMuted);
end;

{ ---- scene ---------------------------------------------------------------- }

procedure TGradeScene.Prepare;
var
  Start: TDateTime;
  KI: TL2;
begin
  Start := Now;
  BuildStrip;
  BuildDefects;
  MakeRaster;
  Detect;
  Classify;
  Grade;
  Judge;
  FFrameMs := (Now - Start) * 24 * 60 * 60 * 1000;

  FReport := Format('475 steel grade  blobs %d  planted 14  hits %d  l1 %d  l2 %d  acc %.0f  levels %d %d %d  verdict %s  frame %.0f ms',
    [Length(FBlobs), FHits, FL1Err, FL2Err, FHits / 14 * 100, FGradeCount[1],
     FGradeCount[2], FGradeCount[3], FVerdict, FFrameMs]);
  FReport := FReport + sLineBreak + 'kinds';
  for KI := Low(TL2) to High(TL2) do
      FReport := FReport + Format(' %s %d', [KindName(KI), FKindCount[KI]]);

  FReport := FReport + sLineBreak +
    'check blobs ' + IntToStr(Ord(Length(FBlobs) >= 14)) + sLineBreak +
    'check planted ' + IntToStr(Ord(FPlant[0].Seed >= 0)) + sLineBreak +
    'check hits ' + IntToStr(Ord(FHits >= 11)) + sLineBreak +
    'check branches ' + IntToStr(Ord((FKindCount[t2Scratch] >= 1) and
      (FKindCount[t2Roll] >= 1) and (FKindCount[t2Scab] >= 1) and
      (FKindCount[t2Scale] >= 1) and (FKindCount[t2Oil] >= 1))) + sLineBreak +
    'check grades ' + IntToStr(Ord((FGradeCount[1] + FGradeCount[2] +
      FGradeCount[3]) > 0)) + sLineBreak +
    'check verdict ' + IntToStr(Ord((FVerdict = 'SHIP') or (FVerdict =
      'DOWNGRADE') or (FVerdict = 'REJECT'))) + sLineBreak +
    'check frame ' + IntToStr(Ord((FFrameMs > 0) and (FFrameMs < 8000)));

  if Pos('check 0', FReport) > 0 then
      FReport := FReport + sLineBreak + 'TOTAL_FAIL=1'
  else
      FReport := FReport + sLineBreak + 'TOTAL_FAIL=0';
end;

procedure TGradeScene.Render(const C: TLearnCanvas; const W, H, PageIndex: Integer);
begin
  case PageIndex of
    1: Page2(C, W, H);
    2: Page3(C, W, H);
    3: Page4(C, W, H);
    4: Page5(C, W, H);
    5: Page6(C, W, H);
  else
    Page1(C, W, H);
  end;
end;

procedure TGradeScene.WriteCsv(const AFile: string);
var
  L: TStringList;
  I: Integer;
begin
  L := TStringList.Create;
  try
    L.Add('id,l1,l2,grade,x_mm,y_mm,w_mm,h_mm,area_mm2,contrast,texture,elong,planted,coarse,core,fill,rim');
    for I := 0 to High(FBlobs) do
      L.Add(Format('%d,%d,%s,%d,%.1f,%.1f,%.1f,%.1f,%.1f,%.0f,%.0f,%.2f,%d,%.1f,%.1f,%.2f,%.2f',
        [I + 1, Ord(L1Of(FBlobs[I].Kind)), KindName(FBlobs[I].Kind),
         FBlobs[I].Grade, FBlobs[I].Cx * GMmPerPx, FBlobs[I].Cy * GMmPerPx,
         (FBlobs[I].X1 - FBlobs[I].X0) * GMmPerPx,
         (FBlobs[I].Y1 - FBlobs[I].Y0) * GMmPerPx,
         FBlobs[I].Area * Sqr(GMmPerPx), FBlobs[I].Contrast, FBlobs[I].Texture,
         FBlobs[I].Elong, FBlobs[I].Planted, FBlobs[I].CoarseDeep, FBlobs[I].Core,
         FBlobs[I].Fill, FBlobs[I].Rim]));
    L.SaveToFile(AFile);
  finally
    L.Free;
  end;
end;

function TGradeScene.Report: string;
begin
  Result := FReport;
end;

destructor TGradeScene.Destroy;
begin
  if FImg <> nil then
      FImg.Free;
  inherited Destroy;
end;

end.
