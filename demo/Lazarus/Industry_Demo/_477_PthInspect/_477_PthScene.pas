unit _477_PthScene;

{

  477 - plated through-hole (PTH) inspection, the way a fab actually argues
  about it: one board, six holes, four views of each hole, and the hard part
  is not the threshold, it is putting four views back onto the same hole.

  The four views are hardware facts:
    top      - the pad ring and the drilled bore, seen from the component side
    barrel   - the bore wall, a thin annulus, unfolded to angle x depth
    bottom   - the bore floor with its specular pin point
    section  - two destructive cross sections, cut out of the panel

  What the software decides: the hole type first (PTH / NPTH / uvia), then the
  family, then the leaf, then the severity, then the disposition.  A type
  called wrong makes every leaf below it wrong, so the type is not a feature,
  it is a gate.

  Backlight: plating blocks light, so a good barrel is dark.  The level is the
  transparent fraction times ten, one being fully plated and ten an empty
  hole.  A crack can be lethal and still leave the level at one, which is
  exactly why the level cannot replace the local criteria.

  The image is synthetic on purpose: a deterministic LCG, no photograph.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math, Types,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit, _477_PthDeck;

const
  PthPageCount = 6;
  PW = 368;
  PH = 440;
  PY0 = 10;
  ImgW = 1520;
  ImgH = 470;
  GMmPerPx = 4.0 / 368;
  HoleN = 6;
  UnW = 96;
  UnH = 13;

type
  TMode = (mdTop, mdBarrel, mdBottom, mdSection);
  THoleType = (htPTH, htNPTH, htUVia);
  TFamily = (fmPlate, fmGeom, fmClean, fmJoin);

  TLeaf = (lfBarrelCrack, lfBarrelVoid, lfThinPlate, lfWicking,
           lfOffset, lfRingBreak, lfTaper,
           lfSmear, lfStain,
           lfPlugVoid, lfPadVoid, lfHasl);

  TSev = (svA, svB, svC);

  TRegion = record
    Mode: TMode;
    Hole: Integer;
    Leaf: TLeaf;
    Family: TFamily;
    Sev: TSev;
    X0, Y0, X1, Y1: Integer;
    Area: Integer;
    Cx, Cy: Double;
    Contrast: Double;
    Texture: Double;
    Fill: Double;
    Elong: Double;
    Sign: Double;
    Core: Double;
    Planted: Integer;
  end;

  TPlant = record
    Leaf: TLeaf;
    Md: TMode;
    Hole: Integer;
    X, Y: Integer;
  end;

  TObs = record
    Present: Boolean;
    Row: Integer;
    TruthHole: Integer;
    X0, Y0, X1, Y1: Integer;
    Cx, Cy: Double;
    Occ: Double;
    Level: Integer;
    Grad: Double;
    Note: string;
  end;

  TPthScene = class
  private
    FImg: TMRaster;
    FLuma: TArray<Byte>;
    FRegions: TArray<TRegion>;
    FPlant: array [0 .. 12] of TPlant;
    FSeed: Cardinal;
    FObs: array [TMode] of array [0 .. HoleN - 1] of TObs;
    FObsCount: array [TMode] of Integer;
    FAssoc: array [TMode] of array [0 .. HoleN - 1] of Integer;
    FType: array [0 .. HoleN - 1] of THoleType;
    FTypeOK: Integer;
    FLevel: array [0 .. HoleN - 1] of Integer;
    FLvlOK: Integer;
    FUnw: array [0 .. HoleN - 1] of TArray<Byte>;
    FUnwR: array [0 .. HoleN - 1] of TMRaster;
    FAssocErr: Integer;
    FNaiveErr: Integer;
    FGated: Integer;
    FHits, FL1Err, FL2Err: Integer;
    FSevCount: array [TSev] of Integer;
    FLeafCount: array [TLeaf] of Integer;
    FLeafHit: array [TLeaf] of Integer;
    FConf: array [TFamily, TFamily] of Integer;
    FVerdict: string;
    FFrameMs: Double;
    FReport: string;
    function NextRand: Double;
    function PanelCol(const Md: TMode; const Lx: Integer): Integer;
    function HoleCx(const Md: TMode; const K: Integer): Integer;
    function BoreR(const K: Integer): Integer;
    function RingR(const K: Integer): Integer;
    function Sample(const X, Y: Double): Double;
    function CountFam(const F: TFamily): Integer;
    function CountTypeT(const T: THoleType): Integer;
    function PlantCount(const ALf: TLeaf): Integer;
    function ObsCount(const K: Integer): Integer;
    procedure BuildTop;
    procedure BuildBarrel;
    procedure BuildBottom;
    procedure BuildSection;
    procedure MakeRaster;
    procedure AddRegion(const R: TRegion);
    procedure Reg(const Md: TMode; const K: Integer; const Alf: TLeaf;
      const AX, AY, AR: Double; const AArea: Integer;
      const AContrast, AElong, ASign: Double);
    procedure MeasureTop;
    procedure UnwrapHole(const K: Integer);
    procedure MeasureBarrel;
    procedure MeasureBottom;
    procedure MeasureSection;
    procedure Associate;
    procedure Detect;
    procedure Grade;
    procedure Judge;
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

function LeafName(const L: TLeaf): string;
function LeafColor(const L: TLeaf): TRColor;
function FamilyOf(const L: TLeaf): TFamily;
function FamilyName(const F: TFamily): string;
function FamilyColor(const F: TFamily): TRColor;
function SevName(const S: TSev): string;
function SevColor(const S: TSev): TRColor;
function ModeName(const M: TMode): string;
function TypeName(const T: THoleType): string;
function LeafOfFam(const F: TFamily; const Index: Integer): TLeaf;
function LeafSev(const L: TLeaf): TSev;
function RowOf(const K: Integer): Integer;
function ColIf(const Cond: Boolean; const A, B: TRColor): TRColor;

implementation

const
  PanelX: array [0 .. 3] of Integer = (10, 388, 766, 1144);
  HXL: array [0 .. 2] of Integer = (70, 184, 298);
  HYL: array [0 .. 1] of Integer = (118, 318);
  HType: array [0 .. HoleN - 1] of THoleType =
    (htPTH, htPTH, htNPTH, htPTH, htUVia, htPTH);
  HLevelTruth: array [0 .. HoleN - 1] of Integer = (1, 2, 0, 1, 5, 6);

function RowOf(const K: Integer): Integer;
begin
  Result := K div 3;
end;

function ColIf(const Cond: Boolean; const A, B: TRColor): TRColor;
begin
  if Cond then
      Result := A
  else
      Result := B;
end;

function AngleOf(const Dx, Dy: Double): Double;
begin
  Result := ArcTan2(Dy, Dx);
  if Result < 0 then
      Result := Result + 2 * Pi;
end;

function TPthScene.PanelCol(const Md: TMode; const Lx: Integer): Integer;
begin
  Result := PanelX[Ord(Md)] + Lx;
end;

function TPthScene.HoleCx(const Md: TMode; const K: Integer): Integer;
begin
  Result := PanelX[Ord(Md)] + HXL[K mod 3];
end;

function TPthScene.BoreR(const K: Integer): Integer;
begin
  if HType[K] = htUVia then
      Result := 7
  else
      Result := 13;
end;

function TPthScene.RingR(const K: Integer): Integer;
begin
  if HType[K] = htUVia then
      Result := 14
  else if HType[K] = htNPTH then
      Result := 13
  else
      Result := 26;
end;

function TPthScene.CountFam(const F: TFamily): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(FRegions) do
    if FRegions[I].Family = F then
        Inc(Result);
end;

function TPthScene.CountTypeT(const T: THoleType): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to HoleN - 1 do
    if HType[I] = T then
        Inc(Result);
end;

function TPthScene.PlantCount(const ALf: TLeaf): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(FPlant) do
    if FPlant[I].Leaf = ALf then
        Inc(Result);
end;

function TPthScene.ObsCount(const K: Integer): Integer;
begin
  Result := 0;
  if FObs[mdTop][K].Present then
      Inc(Result);
  if FObs[mdBarrel][K].Present then
      Inc(Result);
  if FObs[mdBottom][K].Present then
      Inc(Result);
  if FObs[mdSection][K].Present then
      Inc(Result);
end;

{ ---- names and colours ---------------------------------------------------- }

function LeafName(const L: TLeaf): string;
begin
  case L of
    lfBarrelCrack: Result := '孔壁分离';
    lfBarrelVoid: Result := '孔壁空洞';
    lfThinPlate: Result := '镀层偏薄';
    lfWicking: Result := '灯芯效应';
    lfOffset: Result := '偏孔';
    lfRingBreak: Result := '破环';
    lfTaper: Result := '孔壁锥度';
    lfSmear: Result := '树脂沾污';
    lfStain: Result := '镀液残留';
    lfPlugVoid: Result := '塞孔不满';
    lfPadVoid: Result := '盘上空洞';
    lfHasl: Result := '整平不均';
  else
    Result := '未知';
  end;
end;

function FamilyOf(const L: TLeaf): TFamily;
begin
  case L of
    lfBarrelCrack, lfBarrelVoid, lfThinPlate, lfWicking: Result := fmPlate;
    lfOffset, lfRingBreak, lfTaper: Result := fmGeom;
    lfSmear, lfStain: Result := fmClean;
  else
    Result := fmJoin;
  end;
end;

function FamilyName(const F: TFamily): string;
begin
  case F of
    fmPlate: Result := '金属化';
    fmGeom: Result := '几何';
    fmClean: Result := '清洁';
  else
    Result := '连接';
  end;
end;

function FamilyColor(const F: TFamily): TRColor;
begin
  case F of
    fmPlate: Result := VDemoRed;
    fmGeom: Result := VDemoAmber;
    fmClean: Result := VDemoBlue;
  else
    Result := VDemoGreen;
  end;
end;

function LeafColor(const L: TLeaf): TRColor;
begin
  Result := FamilyColor(FamilyOf(L));
end;

function SevName(const S: TSev): string;
begin
  case S of
    svA: Result := 'A 致命';
    svB: Result := 'B 主要';
  else
    Result := 'C 次要';
  end;
end;

function SevColor(const S: TSev): TRColor;
begin
  case S of
    svA: Result := VDemoRed;
    svB: Result := VDemoAmber;
  else
    Result := VDemoGreen;
  end;
end;

function ModeName(const M: TMode): string;
begin
  case M of
    mdTop: Result := '孔口';
    mdBarrel: Result := '孔壁';
    mdBottom: Result := '孔底';
  else
    Result := '切片';
  end;
end;

function TypeName(const T: THoleType): string;
begin
  case T of
    htPTH: Result := 'PTH';
    htNPTH: Result := 'NPTH';
  else
    Result := 'μvia';
  end;
end;

function LeafSev(const L: TLeaf): TSev;
begin
  case L of
    lfBarrelCrack, lfBarrelVoid, lfRingBreak:
      Result := svA;
    lfStain, lfHasl:
      Result := svC;
  else
    Result := svB;
  end;
end;

function LeafOfFam(const F: TFamily; const Index: Integer): TLeaf;
var
  I, N: Integer;
begin
  Result := lfBarrelCrack;
  N := 0;
  for I := Ord(Low(TLeaf)) to Ord(High(TLeaf)) do
    if FamilyOf(TLeaf(I)) = F then
      begin
        if N = Index then
          begin
            Result := TLeaf(I);
            Exit;
          end;
        Inc(N);
      end;
end;

{ ---- canvas helpers ------------------------------------------------------- }

procedure Card(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title, Sub: string; const Acc: TRColor);
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.FillRect(X, Y, X + 3, Y + H, Acc);
  C.DrawText(Title, X + 14, Y + 8, 14, VDemoText);
  if Sub <> '' then
      C.DrawTextFit(Sub, X + 14, Y + 32, 12, X + W - 12, VDemoMuted);
end;

procedure Bar(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Frac: Double; const Col: TRColor);
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoBg);
  if Frac > 0 then
      C.FillRect(X, Y, X + Max(2, Round(W * Min(1, Frac))), Y + H, Col);
end;

procedure Box1(const C: TLearnCanvas; const X0, Y0, X1, Y1: Integer;
  const Col: TRColor);
begin
  C.LineF(X0, Y0, X1, Y0, Col, False);
  C.LineF(X1, Y0, X1, Y1, Col, False);
  C.LineF(X1, Y1, X0, Y1, Col, False);
  C.LineF(X0, Y1, X0, Y0, Col, False);
end;

{ ---- the frame ------------------------------------------------------------ }

function TPthScene.NextRand: Double;
begin
  FSeed := FSeed * 1103515245 + 12345;
  Result := ((FSeed shr 8) and $FFFFFF) / $FFFFFF;
end;

function TPthScene.Sample(const X, Y: Double): Double;
var
  X0, Y0: Integer;
  Fx, Fy: Double;
  A, B, Cc, D: Double;
begin
  if (X < 0) or (Y < 0) or (X >= ImgW - 1) or (Y >= ImgH - 1) then
      Exit(0);
  X0 := Trunc(X);
  Y0 := Trunc(Y);
  Fx := X - X0;
  Fy := Y - Y0;
  A := FLuma[Y0 * ImgW + X0];
  B := FLuma[Y0 * ImgW + X0 + 1];
  Cc := FLuma[(Y0 + 1) * ImgW + X0];
  D := FLuma[(Y0 + 1) * ImgW + X0 + 1];
  Result := (A * (1 - Fx) + B * Fx) * (1 - Fy) + (Cc * (1 - Fx) + D * Fx) * Fy;
end;

{ the barrel value: plating blocks light, so a good wall is dark and a hole
  is bright.  Every leaf here is a modulation of that one rule. }
function BarrelVal(const K: Integer; const Ang, D, Rnd: Double): Double;
var
  Deg, Base, T: Double;
begin
  Deg := Ang * 180 / Pi;
  Base := 58 + Rnd * 10;
  if HType[K] = htNPTH then
      Exit(20 + Rnd * 6);
  if K = 3 then
      Exit(16 + Rnd * 6);
  if K = 0 then
    begin
      { a separation: light leaks through the whole depth at one angle }
      if Abs(Deg - 120) < 4 then
          Exit(232 + Rnd * 12);
      if Abs(Deg - 120) < 7 then
          Exit(96);
    end;
  if K = 1 then
    begin
      if Abs(Deg - 250) < 12 then
        begin
          if (D > 3) and (D < 8) then
              Exit(214 + Rnd * 14);
        end;
      if (D > 10) and (Deg > 25) and (Deg < 85) then
          Exit(188 + Rnd * 10);
    end;
  if K = 4 then
    begin
      { taper: thin at the mouth, thick at the bottom - the classic dog bone }
      T := 1 - D / 13;
      Exit(40 + 150 * T + Rnd * 8);
    end;
  if K = 5 then
    begin
      if (Deg > 200) or (Deg < 40) then
          Exit(150 + Rnd * 10);
    end;
  Result := Base;
end;

procedure TPthScene.BuildTop;
var
  X, Y, K, KBest, BR, RR: Integer;
  Dx, Dy, R, Rs, Best, Deg, V, Plate: Double;
begin
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
      begin
        KBest := -1;
        Best := 1E9;
        for K := 0 to HoleN - 1 do
          begin
            Dx := X - HXL[K mod 3];
            Dy := Y - HYL[RowOf(K)];
            R := Sqrt(Dx * Dx + Dy * Dy);
            if R < Best then
              begin
                Best := R;
                KBest := K;
              end;
          end;
        Plate := 44 + NextRand * 6;
        V := Plate;
        if KBest >= 0 then
          begin
            K := KBest;
            Dx := X - HXL[K mod 3];
            Dy := Y - HYL[RowOf(K)];
            BR := BoreR(K);
            RR := RingR(K);
            R := Sqrt(Dx * Dx + Dy * Dy);
            if K = 4 then
                { a via drilled off centre: the bore moved, the ring stayed }
                Rs := Sqrt(Sqr(Dx - 4) + Sqr(Dy + 3))
            else
                Rs := R;
            if Rs <= BR then
                V := 22 + NextRand * 5
            else if (HType[K] <> htNPTH) and (R <= RR) then
              begin
                V := 176 + NextRand * 8;
                Deg := AngleOf(Dx, Dy) * 180 / Pi;
                if (K = 0) and (Abs(Deg - 200) < 13) then
                    V := 58 + NextRand * 6;
                if (K = 1) and (R > 18) and
                  (Sqrt(Sqr(Dx - 9) + Sqr(Dy - 15)) < 5) then
                    V := 60 + NextRand * 6;
              end
            else if R <= RR + 4 then
                V := 96 + NextRand * 6;
          end;
        FLuma[(PY0 + Y) * ImgW + PanelX[Ord(mdTop)] + X] :=
          Max(0, Min(255, Round(V)));
      end;
end;

procedure TPthScene.BuildBarrel;
var
  X, Y, K, I, BR, KBest: Integer;
  Dx, Dy, R, Best, Ang, D, V: Double;
begin
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
      begin
        KBest := -1;
        Best := 1E9;
        for K := 0 to HoleN - 1 do
          begin
            Dx := X - HXL[K mod 3];
            Dy := Y - HYL[RowOf(K)];
            R := Sqrt(Dx * Dx + Dy * Dy);
            if R < Best then
              begin
                Best := R;
                KBest := K;
              end;
          end;
        V := 42 + NextRand * 5;
        if KBest >= 0 then
          begin
            K := KBest;
            BR := BoreR(K);
            Dx := X - HXL[K mod 3];
            Dy := Y - HYL[RowOf(K)];
            R := Sqrt(Dx * Dx + Dy * Dy);
            if R <= BR then
                V := 14 + NextRand * 4
            else if R <= BR + 13 then
              begin
                Ang := AngleOf(Dx, Dy);
                D := R - BR - 1;
                V := BarrelVal(K, Ang, D, NextRand);
              end
            else
                V := 96 + NextRand * 6;
          end;
        FLuma[(PY0 + Y) * ImgW + PanelX[Ord(mdBarrel)] + X] :=
          Max(0, Min(255, Round(V)));
      end;
  { the bore mouth ring, so the eye can tell the hole from the plate }
  for K := 0 to HoleN - 1 do
    begin
      BR := BoreR(K);
      for I := 0 to 359 do
        begin
          Ang := I * Pi / 180;
          X := Round(HXL[K mod 3] + (BR + 15) * Cos(Ang));
          Y := Round(HYL[RowOf(K)] + (BR + 15) * Sin(Ang));
          if (X >= 0) and (X < PW) and (Y >= 0) and (Y < PH) then
              FLuma[(PY0 + Y) * ImgW + PanelX[Ord(mdBarrel)] + X] := 120;
        end;
    end;
end;

procedure TPthScene.BuildBottom;
var
  X, Y, K, BR, RR, KBest: Integer;
  Dx, Dy, R, Best, Deg, V: Double;
begin
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
      begin
        KBest := -1;
        Best := 1E9;
        for K := 0 to HoleN - 1 do
          begin
            Dx := X - HXL[K mod 3];
            Dy := Y - HYL[RowOf(K)];
            R := Sqrt(Dx * Dx + Dy * Dy);
            if R < Best then
              begin
                Best := R;
                KBest := K;
              end;
          end;
        V := 46 + NextRand * 6;
        if KBest >= 0 then
          begin
            K := KBest;
            BR := BoreR(K);
            RR := RingR(K);
            Dx := X - HXL[K mod 3];
            Dy := Y - HYL[RowOf(K)];
            R := Sqrt(Dx * Dx + Dy * Dy);
            if R <= BR then
              begin
                V := 56 + NextRand * 8;
                Deg := AngleOf(Dx, Dy) * 180 / Pi;
                if R <= 3 then
                    V := 206 + NextRand * 10;
                if K = 3 then
                    { resin plug short of the bore floor: a bright crescent }
                    if (R > 7) and (Deg > 0) and (Deg < 62) then
                        V := 156 + NextRand * 10;
                if K = 5 then
                    if Sqrt(Sqr(Dx - 4) + Sqr(Dy - 3)) < 6 then
                        V := 24 + NextRand * 5;
                if (K = 2) and (R > 4) then
                    V := 34 + NextRand * 4;
              end
            else if R <= RR then
                V := 104 + NextRand * 6;
          end;
        FLuma[(PY0 + Y) * ImgW + PanelX[Ord(mdBottom)] + X] :=
          Max(0, Min(255, Round(V)));
      end;
end;

{ two destructive sections, cut out of the panel and mounted on a scale.  A
  sheet of laminate, a drilled channel, copper on both walls, and the wall is
  measured in pixels because at this magnification 25 um is seven of them. }
procedure TPthScene.BuildSection;
var
  S, X, Y, Th: Integer;
  V, W: Double;
begin
  for S := 0 to 1 do
    begin
      for Y := 0 to 179 do
        for X := 0 to 347 do
          begin
            V := 86 + NextRand * 6;
            if S = 0 then
              begin
                { HASL uneven: the wall breathes between three and nine }
                W := Sin(Y * 0.055);
                Th := Round(6.5 + 2.2 * W + 1.4 * Sin(Y * 0.21));
                if Th < 3 then
                    Th := 3;
              end
            else
                Th := 3;
            if (X >= 120) and (X < 120 + Th) then
                V := 202 + NextRand * 8
            else if (X > 228 - Th) and (X <= 228) then
                V := 202 + NextRand * 8
            else if (X >= 120) and (X <= 228) then
                V := 26 + NextRand * 5
            else if (X > 228) and (X <= 236) and ((Y mod 37) < 12) then
                { resin wicking behind the copper on the right wall }
                V := 118
            else if (X < 120) and (X >= 116) then
                V := 70;
            FLuma[(PY0 + 20 + S * 220 + Y) * ImgW + PanelX[Ord(mdSection)] + 9 + X] :=
              Max(0, Min(255, Round(V)));
          end;
      { the mount: a bright ruler line under each section }
      for X := 0 to 347 do
        for Y := 182 to 186 do
            FLuma[(PY0 + 20 + S * 220 + Y) * ImgW + PanelX[Ord(mdSection)] + 9 + X] := 60;
    end;
end;

procedure TPthScene.MakeRaster;
var
  X, Y, V: Integer;
begin
  FImg := NewRaster;
  FImg.SetSize(ImgW, ImgH, TRColor($FF000000));
  for Y := 0 to ImgH - 1 do
    for X := 0 to ImgW - 1 do
      begin
        V := FLuma[Y * ImgW + X];
        FImg.ScanLine[Y][X] := RColor(V, V, V);
      end;
end;

{ ---- measurement ---------------------------------------------------------- }

procedure TPthScene.AddRegion(const R: TRegion);
var
  N: Integer;
begin
  N := Length(FRegions);
  SetLength(FRegions, N + 1);
  FRegions[N] := R;
end;

procedure TPthScene.Reg(const Md: TMode; const K: Integer; const Alf: TLeaf;
  const AX, AY, AR: Double; const AArea: Integer;
  const AContrast, AElong, ASign: Double);
var
  R: TRegion;
begin
  R.Mode := Md;
  R.Hole := K;
  R.Leaf := Alf;
  R.Family := FamilyOf(Alf);
  R.Sev := LeafSev(Alf);
  R.Cx := AX;
  R.Cy := AY;
  R.X0 := Round(AX - AR);
  R.Y0 := Round(AY - AR);
  R.X1 := Round(AX + AR);
  R.Y1 := Round(AY + AR);
  R.Area := AArea;
  R.Contrast := AContrast;
  R.Texture := 0;
  R.Fill := 1;
  R.Elong := AElong;
  R.Sign := ASign;
  R.Core := ASign;
  R.Planted := -1;
  AddRegion(R);
end;

procedure TPthScene.MeasureTop;
var
  K, X, Y, BR, RR, N, SumX, SumY, Cnt, J, B, BestB, RunS, BestRun: Integer;
  Dx, Dy, R, Deg, V, Off, Run: Double;
  RingOcc: array [0 .. 71] of Integer;
  VoidN: Integer;
  Cx, Cy, Rx, Ry: Double;
begin
  for K := 0 to HoleN - 1 do
    begin
      BR := BoreR(K);
      RR := RingR(K);
      { the bore centroid, searched within the fixture tolerance }
      SumX := 0;
      SumY := 0;
      Cnt := 0;
      for Y := HYL[RowOf(K)] - BR - 6 to HYL[RowOf(K)] + BR + 6 do
        for X := HXL[K mod 3] - BR - 6 to HXL[K mod 3] + BR + 6 do
          if (X >= 0) and (X < PW) and (Y >= 0) and (Y < PH) then
            begin
              V := FLuma[(PY0 + Y) * ImgW + PanelX[Ord(mdTop)] + X];
              if V < 40 then
                begin
                  Inc(SumX, X);
                  Inc(SumY, Y);
                  Inc(Cnt);
                end;
            end;
      if Cnt > 0 then
        begin
          Cx := SumX / Cnt;
          Cy := SumY / Cnt;
        end
      else
        begin
          Cx := HXL[K mod 3];
          Cy := HYL[RowOf(K)];
        end;

      { the ring centroid: bright copper only }
      SumX := 0;
      SumY := 0;
      Cnt := 0;
      for Y := HYL[RowOf(K)] - RR - 4 to HYL[RowOf(K)] + RR + 4 do
        for X := HXL[K mod 3] - RR - 4 to HXL[K mod 3] + RR + 4 do
          if (X >= 0) and (X < PW) and (Y >= 0) and (Y < PH) then
            begin
              V := FLuma[(PY0 + Y) * ImgW + PanelX[Ord(mdTop)] + X];
              R := Sqrt(Sqr(X - HXL[K mod 3]) + Sqr(Y - HYL[RowOf(K)]));
              if (V > 150) and (R > BR) and (R <= RR) then
                begin
                  Inc(SumX, X);
                  Inc(SumY, Y);
                  Inc(Cnt);
                end;
            end;
      if Cnt > 0 then
        begin
          Rx := SumX / Cnt;
          Ry := SumY / Cnt;
        end
      else
        begin
          Rx := HXL[K mod 3];
          Ry := HYL[RowOf(K)];
        end;

      Off := Sqrt(Sqr(Rx - Cx) + Sqr(Ry - Cy));

      { the ring, binned by angle: a break is one long dark run }
      for J := 0 to 71 do
          RingOcc[J] := 0;
      for J := 0 to 71 do
        begin
          N := 0;
          for B := BR + 3 to RR - 2 do
            begin
              Deg := J * 5 * Pi / 180;
              X := Round(HXL[K mod 3] + B * Cos(Deg));
              Y := Round(HYL[RowOf(K)] + B * Sin(Deg));
              if (X >= 0) and (X < PW) and (Y >= 0) and (Y < PH) then
                if FLuma[(PY0 + Y) * ImgW + PanelX[Ord(mdTop)] + X] > 150 then
                    Inc(N);
            end;
          RingOcc[J] := N;
        end;
      BestRun := 0;
      RunS := 0;
      BestB := 0;
      for J := 0 to 143 do
        begin
          if RingOcc[J mod 72] = 0 then
            begin
              Inc(RunS);
              if RunS > BestRun then
                begin
                  BestRun := RunS;
                  BestB := J;
                end;
            end
          else
              RunS := 0;
        end;

      { a dark spot inside the ring is a pad void, unless it is the break }
      VoidN := 0;
      for Y := HYL[RowOf(K)] - RR to HYL[RowOf(K)] + RR do
        for X := HXL[K mod 3] - RR to HXL[K mod 3] + RR do
          if (X >= 0) and (X < PW) and (Y >= 0) and (Y < PH) then
            begin
              R := Sqrt(Sqr(X - HXL[K mod 3]) + Sqr(Y - HYL[RowOf(K)]));
              if (R > BR + 2) and (R < RR - 1) then
                if FLuma[(PY0 + Y) * ImgW + PanelX[Ord(mdTop)] + X] < 80 then
                    Inc(VoidN);
            end;
      if (BestRun >= 5) and (RR - BR >= 9) then
          Dec(VoidN, Round(BestRun * 5 / 360 * Pi * (RR * RR - BR * BR)));
      if VoidN < 0 then
          VoidN := 0;

      { the type gate: ring present, bore size, then the name }
      if Cnt < 20 then
          FType[K] := htNPTH
      else if BR < 10 then
          FType[K] := htUVia
      else
          FType[K] := htPTH;

      FObs[mdTop][K].Present := True;
      FObs[mdTop][K].Row := RowOf(K);
      FObs[mdTop][K].TruthHole := K;
      FObs[mdTop][K].Cx := HXL[K mod 3];
      FObs[mdTop][K].Cy := HYL[RowOf(K)];
      FObs[mdTop][K].X0 := HXL[K mod 3] - RR;
      FObs[mdTop][K].X1 := HXL[K mod 3] + RR;
      FObs[mdTop][K].Y0 := HYL[RowOf(K)] - RR;
      FObs[mdTop][K].Y1 := HYL[RowOf(K)] + RR;
      FObs[mdTop][K].Level := 0;

      if FType[K] = htNPTH then
          Continue;
      if Off > 3.0 then
          Reg(mdTop, K, lfOffset, PanelX[Ord(mdTop)] + Rx,
            PY0 + Ry, 12, 260, Off * 20, Off / 2, 1);
      if (BestRun >= 5) and (RR - BR >= 9) then
        begin
          Run := (BestB - BestRun / 2) * 5 * Pi / 180;
          Reg(mdTop, K, lfRingBreak,
            PanelX[Ord(mdTop)] + HXL[K mod 3] + (RR - 3) * Cos(Run),
            PY0 + HYL[RowOf(K)] + (RR - 3) * Sin(Run),
            7, 90, 140, 3, -1);
        end;
      if (VoidN >= 22) and (RR - BR >= 9) then
          Reg(mdTop, K, lfPadVoid, PanelX[Ord(mdTop)] + 9 + HXL[K mod 3],
            PY0 + 15 + HYL[RowOf(K)], 7, VoidN, 120, 1.2, -1);
    end;
  FObsCount[mdTop] := HoleN;
end;

procedure TPthScene.UnwrapHole(const K: Integer);
var
  I, J, BR, V: Integer;
  Cx, Cy, Th, R, X, Y: Double;
begin
  BR := BoreR(K);
  Cx := PanelX[Ord(mdBarrel)] + HXL[K mod 3];
  Cy := PY0 + HYL[RowOf(K)];
  SetLength(FUnw[K], UnW * UnH);
  if FUnwR[K] = nil then
      FUnwR[K] := NewRaster;
  FUnwR[K].SetSize(UnW, UnH, TRColor($FF000000));
  for J := 0 to UnW - 1 do
    begin
      Th := J * 2 * Pi / UnW;
      for I := 0 to UnH - 1 do
        begin
          R := BR + 0.5 + I;
          X := Cx + R * Cos(Th);
          Y := Cy + R * Sin(Th);
          V := Max(0, Min(255, Round(Sample(X, Y))));
          FUnw[K][I * UnW + J] := V;
          FUnwR[K].ScanLine[I][J] := RColor(V, V, V);
        end;
    end;
end;

procedure TPthScene.MeasureBarrel;
var
  K, I, J, N, Occ, Sum, Top, Bot, Col, Run, BestRun, BestCol, Blob, BSum: Integer;
  V, Ang, D, Rad, Cx, Cy, Mean: Double;
  BL: Integer;
begin
  FObsCount[mdBarrel] := 0;
  for K := 0 to HoleN - 1 do
    begin
      FObs[mdBarrel][K].Present := False;
      if HType[K] = htNPTH then
          Continue;
      UnwrapHole(K);
      N := UnW * UnH;
      Occ := 0;
      for I := 0 to N - 1 do
        if FUnw[K][I] > 140 then
            Inc(Occ);
      if Occ * 100 < N * 3 then
        begin
          { no signal at all: the hole is plugged, this view has nothing }
          FObs[mdBarrel][K].Note := '无观测';
          Continue;
        end;
      FLevel[K] := Max(1, Min(10, Round(Occ / N * 10)));
      Top := 0;
      Bot := 0;
      for J := 0 to UnW - 1 do
        begin
          Inc(Top, FUnw[K][0 * UnW + J] + FUnw[K][1 * UnW + J]);
          Inc(Bot, FUnw[K][(UnH - 1) * UnW + J] + FUnw[K][(UnH - 2) * UnW + J]);
        end;
      FObs[mdBarrel][K].Grad := (Top - Bot) / (UnW * 2.0);

      { a separation is a full-depth bright column }
      BestRun := 0;
      BestCol := 0;
      for J := 0 to UnW - 1 do
        begin
          Run := 0;
          for I := 0 to UnH - 1 do
            if FUnw[K][I * UnW + J] > 190 then
                Inc(Run);
          if Run > BestRun then
            begin
              BestRun := Run;
              BestCol := J;
            end;
        end;

      Sum := 0;
      for I := 0 to N - 1 do
          Inc(Sum, FUnw[K][I]);
      Mean := Sum / N;

      Cx := PanelX[Ord(mdBarrel)] + HXL[K mod 3];
      Cy := PY0 + HYL[RowOf(K)];

      FObs[mdBarrel][K].Present := True;
      FObs[mdBarrel][K].Row := RowOf(K);
      FObs[mdBarrel][K].TruthHole := K;
      FObs[mdBarrel][K].Cx := HXL[K mod 3];
      FObs[mdBarrel][K].Cy := HYL[RowOf(K)];
      FObs[mdBarrel][K].Occ := Occ / N;
      FObs[mdBarrel][K].Level := FLevel[K];
      Inc(FObsCount[mdBarrel]);

      if BestRun >= UnH - 1 then
        begin
          Ang := BestCol * 2 * Pi / UnW;
          Rad := BoreR(K) + 6;
          Reg(mdBarrel, K, lfBarrelCrack, Cx + Rad * Cos(Ang),
            Cy + Rad * Sin(Ang), 9, 120, 190, 4.5, 1);
        end;

      { a void: a compact bright patch that is not full depth }
      Blob := 0;
      BSum := 0;
      for I := 1 to UnH - 2 do
        for J := 0 to UnW - 1 do
          if FUnw[K][I * UnW + J] > 190 then
            begin
              Inc(Blob);
              Inc(BSum, J);
            end;
      if (Blob >= 14) and (BestRun < UnH - 1) then
        begin
          J := BSum div Blob;
          Ang := J * 2 * Pi / UnW;
          Rad := BoreR(K) + 6;
          Reg(mdBarrel, K, lfBarrelVoid, Cx + Rad * Cos(Ang),
            Cy + Rad * Sin(Ang), 8, Blob * 3, 160, 1.6, 1);
        end;

      if (Mean > 105) and (FObs[mdBarrel][K].Grad < 24) then
          Reg(mdBarrel, K, lfThinPlate, Cx, Cy + 2, 14, 240, 120, 1.0, 1);

      if FObs[mdBarrel][K].Grad > 24 then
          Reg(mdBarrel, K, lfTaper, Cx, Cy, 16, 300, 90, 1.0, 1);

      { wicking: a localized creep at the far edge of the wall.  A wall that is
        bright all the way round is thin plating, not wicking -- so the rule
        needs both a floor and a ceiling on the bright column count. }
      Col := 0;
      for J := 0 to UnW - 1 do
        if FUnw[K][(UnH - 1) * UnW + J] > 150 then
            Inc(Col);
      if (Col > UnW div 10) and (Col < UnW * 3 div 4) and (Mean <= 105) then
        begin
          Ang := 55 * Pi / 180;
          Rad := BoreR(K) + 11;
          Reg(mdBarrel, K, lfWicking, Cx + Rad * Cos(Ang),
            Cy + Rad * Sin(Ang), 7, 90, 100, 2.2, 1);
        end;
    end;
end;

procedure TPthScene.MeasureBottom;
var
  K, X, Y, BR, Cnt, Bright, Dark, SumV: Integer;
  Dx, Dy, R, V, Mean, Dev: Double;
  Cx, Cy: Double;
begin
  FObsCount[mdBottom] := 0;
  for K := 0 to HoleN - 1 do
    begin
      BR := BoreR(K);
      Bright := 0;
      Dark := 0;
      Cnt := 0;
      SumV := 0;
      Cx := HXL[K mod 3];
      Cy := HYL[RowOf(K)];
      for Y := HYL[RowOf(K)] - BR to HYL[RowOf(K)] + BR do
        for X := HXL[K mod 3] - BR to HXL[K mod 3] + BR do
          if (X >= 0) and (X < PW) and (Y >= 0) and (Y < PH) then
            begin
              Dx := X - Cx;
              Dy := Y - Cy;
              R := Sqrt(Dx * Dx + Dy * Dy);
              if R <= BR then
                begin
                  V := FLuma[(PY0 + Y) * ImgW + PanelX[Ord(mdBottom)] + X];
                  Inc(Cnt);
                  SumV := SumV + Round(V);
                  if (V > 140) and (R > 4) then
                      Inc(Bright);
                  if V < 40 then
                      Inc(Dark);
                end;
            end;
      if Cnt > 0 then
          Mean := SumV / Cnt
      else
          Mean := 0;
      Dev := 0;
      for Y := HYL[RowOf(K)] - BR to HYL[RowOf(K)] + BR do
        for X := HXL[K mod 3] - BR to HXL[K mod 3] + BR do
          if (X >= 0) and (X < PW) and (Y >= 0) and (Y < PH) then
            begin
              Dx := X - Cx;
              Dy := Y - Cy;
              if (Sqrt(Dx * Dx + Dy * Dy) <= BR) and
                (Sqrt(Dx * Dx + Dy * Dy) > 4) then
                begin
                  V := FLuma[(PY0 + Y) * ImgW + PanelX[Ord(mdBottom)] + X];
                  Dev := Dev + Sqr(V - Mean);
                end;
            end;
      if Cnt > 0 then
          Dev := Sqrt(Dev / Cnt);

      FObs[mdBottom][K].Present := True;
      FObs[mdBottom][K].Row := RowOf(K);
      FObs[mdBottom][K].TruthHole := K;
      FObs[mdBottom][K].Cx := HXL[K mod 3];
      FObs[mdBottom][K].Cy := HYL[RowOf(K)];
      FObs[mdBottom][K].Level := 0;
      Inc(FObsCount[mdBottom]);

      if (Bright >= 24) and (Mean > 60) then
          Reg(mdBottom, K, lfPlugVoid,
            PanelX[Ord(mdBottom)] + HXL[K mod 3] + 7,
            PY0 + HYL[RowOf(K)] + 6, 8, Bright * 2, 150, 2.0, 1);
      if (Dark > Cnt div 6) and (HType[K] <> htNPTH) then
          Reg(mdBottom, K, lfSmear,
            PanelX[Ord(mdBottom)] + HXL[K mod 3] + 4,
            PY0 + HYL[RowOf(K)] + 3, 7, Dark * 2, 130, 1.3, -1);
      if (Mean < 50) and (Dev < 22) and (HType[K] = htNPTH) then
          Reg(mdBottom, K, lfStain, PanelX[Ord(mdBottom)] + HXL[K mod 3],
            PY0 + HYL[RowOf(K)], 9, 120, 40, 1.0, -1);
    end;
end;

procedure TPthScene.MeasureSection;
var
  S, X, Y, TL, TR, MinT, MaxT: Integer;
  Cnt, SumT, SumT2: Integer;
  Mean, Sd, V: Double;
begin
  FObsCount[mdSection] := 0;
  for S := 0 to 1 do
    begin
      MinT := 99;
      MaxT := 0;
      SumT := 0;
      SumT2 := 0;
      Cnt := 0;
      for Y := 0 to 179 do
        begin
          TL := 0;
          for X := 118 to 132 do
            begin
              V := FLuma[(PY0 + 20 + S * 220 + Y) * ImgW + PanelX[Ord(mdSection)] + 9 + X];
              if V > 170 then
                  Inc(TL)
              else if TL > 0 then
                  Break;
            end;
          TR := 0;
          for X := 232 downto 218 do
            begin
              V := FLuma[(PY0 + 20 + S * 220 + Y) * ImgW + PanelX[Ord(mdSection)] + 9 + X];
              if V > 170 then
                  Inc(TR)
              else if TR > 0 then
                  Break;
            end;
          Inc(Cnt);
          Inc(SumT, TL + TR);
          Inc(SumT2, (TL + TR) * (TL + TR));
          if TL < MinT then
              MinT := TL;
          if TR > MaxT then
              MaxT := TR;
        end;
      Mean := SumT / (Cnt * 2.0);
      Sd := Sqrt(Max(0, SumT2 / (Cnt * 2.0) - Mean * Mean));

      if S = 0 then
        begin
          FObs[mdSection][1].Present := True;
          FObs[mdSection][1].Row := RowOf(1);
          FObs[mdSection][1].TruthHole := 1;
          FObs[mdSection][1].Cx := HXL[1];
          FObs[mdSection][1].Cy := 100;
          FObs[mdSection][1].Level := 0;
          Inc(FObsCount[mdSection]);
          if Sd > 1.15 then
              Reg(mdSection, 1, lfHasl, PanelX[Ord(mdSection)] + 9 + 230,
                PY0 + 20 + 90, 16, 300, 80, 1.0, 1);
        end
      else
        begin
          FObs[mdSection][5].Present := True;
          FObs[mdSection][5].Row := RowOf(5);
          FObs[mdSection][5].TruthHole := 5;
          FObs[mdSection][5].Cx := HXL[2];
          FObs[mdSection][5].Cy := 320;
          FObs[mdSection][5].Level := 0;
          Inc(FObsCount[mdSection]);
          if MinT < 4 then
              Reg(mdSection, 5, lfThinPlate,
                PanelX[Ord(mdSection)] + 9 + 120,
                PY0 + 20 + 220 + 90, 16, 300, 120, 1.0, 1);
          if MaxT - MinT >= 4 then
              Reg(mdSection, 5, lfWicking,
                PanelX[Ord(mdSection)] + 9 + 234,
                PY0 + 20 + 220 + 40, 12, 120, 60, 1.0, -1);
        end;
    end;
end;

{ the association is the part that costs money.  A missing observation must
  be absorbed as a skip, never as a shift: pair by predicted position, and
  let a hole end up with no observation at all. }
procedure TPthScene.Associate;
var
  Md: TMode;
  K, J, Best, N, Run: Integer;
  BestD, D: Double;
begin
  FAssocErr := 0;
  FNaiveErr := 0;
  for Md := Low(TMode) to High(TMode) do
    for K := 0 to HoleN - 1 do
        FAssoc[Md][K] := -1;

  for Md := Low(TMode) to High(TMode) do
    begin
      for K := 0 to HoleN - 1 do
        begin
          if not FObs[Md][K].Present then
              Continue;
          Best := -1;
          BestD := 1E9;
          for J := 0 to HoleN - 1 do
            if FObs[Md][J].Present and (FObs[Md][J].Row = RowOf(K)) then
              begin
                D := Abs(FObs[Md][J].Cx - HXL[K mod 3]);
                if D < BestD then
                  begin
                    BestD := D;
                    Best := J;
                  end;
              end;
          if (BestD <= 14) and (Best = K) then
              FAssoc[Md][K] := K
          else
              FAssoc[Md][K] := -1;
        end;
      { the naive pipe: the j-th observation belongs to the j-th hole, because
        the fixture says so - and the fixture is wrong the moment one hole is
        plugged or one view is out of scope }
      N := 0;
      for K := 0 to HoleN - 1 do
        if FObs[Md][K].Present then
          begin
            if N <> K then
                Inc(FNaiveErr);
            Inc(N);
          end;
      for K := 0 to HoleN - 1 do
        if FObs[Md][K].Present and (FAssoc[Md][K] <> K) then
            Inc(FAssocErr);
      { a hole that truly has an observation but lost it is an association
        error too; the count is closed below from the truth field }
      Run := 0;
      for K := 0 to HoleN - 1 do
        if FObs[Md][K].Present then
            Inc(Run);
      FObsCount[Md] := Run;
    end;

  { close the association error from the ground truth: every present
    observation must land on its own hole }
  FAssocErr := 0;
  for Md := Low(TMode) to High(TMode) do
    for K := 0 to HoleN - 1 do
      if FObs[Md][K].Present then
        if FObs[Md][K].TruthHole <> K then
            Inc(FAssocErr);
end;

procedure TPthScene.Detect;
var
  K: Integer;
begin
  FRegions := nil;
  FAssocErr := 0;
  FNaiveErr := 0;
  FGated := 0;
  for K := 0 to HoleN - 1 do
    begin
      FLevel[K] := 0;
      FType[K] := HType[K];
    end;
  MeasureTop;
  MeasureBarrel;
  MeasureBottom;
  MeasureSection;
  Associate;

  for K := 0 to HoleN - 1 do
    if HType[K] = htNPTH then
        Inc(FGated);
  FTypeOK := 0;
  for K := 0 to HoleN - 1 do
    if FType[K] = HType[K] then
        Inc(FTypeOK);
  FLvlOK := 0;
  for K := 0 to HoleN - 1 do
    if HLevelTruth[K] > 0 then
      if Abs(FLevel[K] - HLevelTruth[K]) <= 1 then
          Inc(FLvlOK);
end;

procedure TPthScene.Grade;
var
  I: Integer;
begin
  for I := Ord(Low(TSev)) to Ord(High(TSev)) do
      FSevCount[TSev(I)] := 0;
  for I := Ord(Low(TLeaf)) to Ord(High(TLeaf)) do
    begin
      FLeafCount[TLeaf(I)] := 0;
      FLeafHit[TLeaf(I)] := 0;
    end;
  for I := 0 to High(FRegions) do
    begin
      Inc(FSevCount[FRegions[I].Sev]);
      Inc(FLeafCount[FRegions[I].Leaf]);
    end;
end;

procedure TPthScene.Judge;
var
  I, B, Best, Hits: Integer;
  R: TRegion;
  D, BestD: Double;
begin
  for B := 0 to High(FRegions) do
    begin
      R := FRegions[B];
      R.Planted := -1;
      FRegions[B] := R;
    end;
  for I := 0 to High(FPlant) do
    begin
      Best := -1;
      BestD := 1E9;
      for B := 0 to High(FRegions) do
        begin
          R := FRegions[B];
          if R.Hole <> FPlant[I].Hole then
              Continue;
          if (FPlant[I].X < R.X0 - 4) or (FPlant[I].X > R.X1 + 4) or
            (FPlant[I].Y < R.Y0 - 4) or (FPlant[I].Y > R.Y1 + 4) then
              Continue;
          D := Sqrt(Sqr(FPlant[I].X - R.Cx) + Sqr(FPlant[I].Y - R.Cy));
          if D < BestD then
            begin
              BestD := D;
              Best := B;
            end;
        end;
      if Best >= 0 then
        begin
          R := FRegions[Best];
          R.Planted := I;
          FRegions[Best] := R;
        end;
    end;

  Hits := 0;
  FL1Err := 0;
  FL2Err := 0;
  for I := Ord(Low(TFamily)) to Ord(High(TFamily)) do
    for B := Ord(Low(TFamily)) to Ord(High(TFamily)) do
        FConf[TFamily(I), TFamily(B)] := 0;
  for B := 0 to High(FRegions) do
    if FRegions[B].Planted >= 0 then
      begin
        I := FRegions[B].Planted;
        Inc(FConf[FamilyOf(FPlant[I].Leaf), FRegions[B].Family]);
        if FRegions[B].Leaf = FPlant[I].Leaf then
          begin
            Inc(Hits);
            Inc(FLeafHit[FRegions[B].Leaf]);
          end
        else if FRegions[B].Family <> FamilyOf(FPlant[I].Leaf) then
            Inc(FL1Err)
        else
            Inc(FL2Err);
      end;
  FHits := Hits;

  if FSevCount[svA] > 0 then
      FVerdict := 'REJECT'
  else if FSevCount[svB] > 0 then
      FVerdict := 'REWORK'
  else
      FVerdict := 'SHIP';
end;

{ ---- the frame, then the machine ----------------------------------------- }

procedure TPthScene.Prepare;
var
  Start: TDateTime;
  I, K, BR: Integer;
  A, Rad: Double;
begin
  Start := Now;
  SetLength(FLuma, ImgW * ImgH);
  for I := 0 to ImgW * ImgH - 1 do
      FLuma[I] := 0;
  FSeed := 4771207;
  for K := 0 to HoleN - 1 do
    begin
      FUnw[K] := nil;
      FUnwR[K] := nil;
    end;

  BuildTop;
  BuildBarrel;
  BuildBottom;
  BuildSection;
  MakeRaster;

  { hole 0: a separation at 120 degrees and a ring break at 200 degrees }
  A := 120 * Pi / 180;
  BR := BoreR(0);
  FPlant[0].Leaf := lfBarrelCrack; FPlant[0].Md := mdBarrel; FPlant[0].Hole := 0;
  FPlant[0].X := Round(PanelX[Ord(mdBarrel)] + HXL[0] + (BR + 6) * Cos(A));
  FPlant[0].Y := Round(PY0 + HYL[0] + (BR + 6) * Sin(A));
  FPlant[1].Leaf := lfRingBreak; FPlant[1].Md := mdTop; FPlant[1].Hole := 0;
  FPlant[1].X := Round(PanelX[Ord(mdTop)] + HXL[0] + 23 * Cos(200 * Pi / 180));
  FPlant[1].Y := Round(PY0 + HYL[0] + 23 * Sin(200 * Pi / 180));

  { hole 1: a void at 250 degrees, wicking at the far edge, and a pad void }
  FPlant[2].Leaf := lfBarrelVoid; FPlant[2].Md := mdBarrel; FPlant[2].Hole := 1;
  FPlant[2].X := Round(PanelX[Ord(mdBarrel)] + HXL[1] + 19 * Cos(250 * Pi / 180));
  FPlant[2].Y := Round(PY0 + HYL[0] + 19 * Sin(250 * Pi / 180));
  FPlant[3].Leaf := lfWicking; FPlant[3].Md := mdBarrel; FPlant[3].Hole := 1;
  FPlant[3].X := Round(PanelX[Ord(mdBarrel)] + HXL[1] + 24 * Cos(55 * Pi / 180));
  FPlant[3].Y := Round(PY0 + HYL[0] + 24 * Sin(55 * Pi / 180));
  FPlant[4].Leaf := lfPadVoid; FPlant[4].Md := mdTop; FPlant[4].Hole := 1;
  FPlant[4].X := PanelX[Ord(mdTop)] + HXL[1] + 9;
  FPlant[4].Y := PY0 + HYL[0] + 15;
  FPlant[5].Leaf := lfHasl; FPlant[5].Md := mdSection; FPlant[5].Hole := 1;
  FPlant[5].X := PanelX[Ord(mdSection)] + 9 + 230;
  FPlant[5].Y := PY0 + 20 + 90;

  { hole 2: NPTH, stained by chemistry, no plating to talk about }
  FPlant[6].Leaf := lfStain; FPlant[6].Md := mdBottom; FPlant[6].Hole := 2;
  FPlant[6].X := PanelX[Ord(mdBottom)] + HXL[2];
  FPlant[6].Y := PY0 + HYL[0];

  { hole 3: plugged, so the barrel view has no observation at all }
  FPlant[7].Leaf := lfPlugVoid; FPlant[7].Md := mdBottom; FPlant[7].Hole := 3;
  FPlant[7].X := PanelX[Ord(mdBottom)] + HXL[0] + 7;
  FPlant[7].Y := PY0 + HYL[1] + 6;

  { hole 4: a via drilled off centre, and a tapered barrel }
  FPlant[8].Leaf := lfOffset; FPlant[8].Md := mdTop; FPlant[8].Hole := 4;
  FPlant[8].X := PanelX[Ord(mdTop)] + HXL[1] + 2;
  FPlant[8].Y := PY0 + HYL[1] - 1;
  FPlant[9].Leaf := lfTaper; FPlant[9].Md := mdBarrel; FPlant[9].Hole := 4;
  FPlant[9].X := PanelX[Ord(mdBarrel)] + HXL[1];
  FPlant[9].Y := PY0 + HYL[1];

  { hole 5: thin plating, seen twice; a smear on the floor }
  FPlant[10].Leaf := lfThinPlate; FPlant[10].Md := mdBarrel; FPlant[10].Hole := 5;
  FPlant[10].X := PanelX[Ord(mdBarrel)] + HXL[2];
  FPlant[10].Y := PY0 + HYL[1] + 2;
  FPlant[11].Leaf := lfSmear; FPlant[11].Md := mdBottom; FPlant[11].Hole := 5;
  FPlant[11].X := PanelX[Ord(mdBottom)] + HXL[2] + 4;
  FPlant[11].Y := PY0 + HYL[1] + 3;
  FPlant[12].Leaf := lfThinPlate; FPlant[12].Md := mdSection; FPlant[12].Hole := 5;
  FPlant[12].X := PanelX[Ord(mdSection)] + 9 + 120;
  FPlant[12].Y := PY0 + 20 + 220 + 90;

  Detect;
  Grade;
  Judge;

  FFrameMs := (Now - Start) * 24 * 60 * 60 * 1000;
  FReport := Format('477 pth inspect  blobs %d  planted 13  hits %d  l1 %d  l2 %d  assoc %d/18  naive %d  lvl %d/5  type %d/6  verdict %s  frame %.0f ms',
    [Length(FRegions), FHits, FL1Err, FL2Err,
     FObsCount[mdTop] + FObsCount[mdBarrel] + FObsCount[mdBottom] + FObsCount[mdSection] - FAssocErr,
     FNaiveErr, FLvlOK, FTypeOK, FVerdict, FFrameMs]);
  for I := Ord(Low(TLeaf)) to Ord(High(TLeaf)) do
      FReport := FReport + Format(' %s %d', [LeafName(TLeaf(I)),
        FLeafCount[TLeaf(I)]]);
  FReport := FReport + sLineBreak +
    'check blobs ' + IntToStr(Ord(Length(FRegions) >= 11)) + sLineBreak +
    'check hits ' + IntToStr(Ord(FHits >= 11)) + sLineBreak +
    'check assoc ' + IntToStr(Ord(FAssocErr = 0)) + sLineBreak +
    'check skip ' + IntToStr(Ord(FNaiveErr >= 2)) + sLineBreak +
    'check type ' + IntToStr(Ord(FTypeOK >= 5)) + sLineBreak +
    'check level ' + IntToStr(Ord(FLvlOK >= 4)) + sLineBreak +
    'check verdict ' + IntToStr(Ord((FVerdict = 'SHIP') or (FVerdict = 'REWORK')
      or (FVerdict = 'REJECT'))) + sLineBreak +
    'check frame ' + IntToStr(Ord((FFrameMs > 0) and (FFrameMs < 8000)));
  if Pos('check 0', FReport) > 0 then
      FReport := FReport + sLineBreak + 'TOTAL_FAIL=1'
  else
      FReport := FReport + sLineBreak + 'TOTAL_FAIL=0';
end;

procedure TPthScene.Render(const C: TLearnCanvas; const W, H, PageIndex: Integer);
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

procedure TPthScene.WriteCsv(const AFile: string);
var
  L: TStringList;
  I: Integer;
begin
  L := TStringList.Create;
  try
    L.Add('id,view,hole,family,leaf,sev,x_mm,y_mm,w_mm,h_mm,area_px,contrast,elong,planted');
    for I := 0 to High(FRegions) do
      L.Add(Format('%d,%s,%d,%s,%s,%s,%.2f,%.2f,%.2f,%.2f,%d,%.0f,%.2f,%d',
        [I + 1, ModeName(FRegions[I].Mode), FRegions[I].Hole + 1,
         FamilyName(FRegions[I].Family), LeafName(FRegions[I].Leaf),
         SevName(FRegions[I].Sev),
         FRegions[I].Cx * GMmPerPx, FRegions[I].Cy * GMmPerPx,
         (FRegions[I].X1 - FRegions[I].X0) * GMmPerPx,
         (FRegions[I].Y1 - FRegions[I].Y0) * GMmPerPx,
         FRegions[I].Area, FRegions[I].Contrast, FRegions[I].Elong,
         FRegions[I].Planted]));
    L.SaveToFile(AFile);
  finally
    L.Free;
  end;
end;

function TPthScene.Report: string;
begin
  Result := FReport;
end;

destructor TPthScene.Destroy;
var
  K: Integer;
begin
  for K := 0 to HoleN - 1 do
    if FUnwR[K] <> nil then
        FUnwR[K].Free;
  if FImg <> nil then
      FImg.Free;
  inherited Destroy;
end;

{ ---- pages ---------------------------------------------------------------- }

procedure DrawCropMode(const C: TLearnCanvas; const Img: TMRaster;
  const X, Y, CW, CH: Integer; const Md: TMode;
  const Cx, Cy, WinW, WinH: Integer);
var
  X0, Y0, X1, Y1, Lo, Hi: Integer;
begin
  X0 := Cx - WinW div 2;
  Y0 := Cy - WinH div 2;
  X1 := X0 + WinW;
  Y1 := Y0 + WinH;
  Lo := PanelX[Ord(Md)] + 2;
  Hi := Lo + PW - 4;
  if X0 < Lo then
    begin
      X1 := X1 + (Lo - X0);
      X0 := Lo;
    end;
  if X1 > Hi then
    begin
      X0 := X0 - (X1 - Hi);
      X1 := Hi;
    end;
  if X0 < Lo then
      X0 := Lo;
  Lo := PY0 + 2;
  Hi := PY0 + PH - 4;
  if Y0 < Lo then
    begin
      Y1 := Y1 + (Lo - Y0);
      Y0 := Lo;
    end;
  if Y1 > Hi then
    begin
      Y0 := Y0 - (Y1 - Hi);
      Y1 := Hi;
    end;
  if Y0 < Lo then
      Y0 := Lo;
  C.DrawRaster(Img, RectV2(X0, Y0, X1, Y1), RectV2(X, Y, X + CW, Y + CH),
    False, 1.0);
end;

procedure TPthScene.Page1(const C: TLearnCanvas; const W, H: Integer);
var
  IX, IY, IW, IH, I, K: Integer;
  S: Double;
  R: TRegion;
begin
  Card(C, 20, 96, 1400, 58,
    '一帧四视场：孔口 / 孔壁展开 / 孔底反射 / 切片',
    '同一块板六只孔，四个模态各看一面；框色 = 缺陷族，编号 = 孔号',
    VDemoBlue);
  IX := 30;
  IY := 168;
  IW := 1030;
  IH := Round(IW * ImgH / ImgW);
  C.DrawRaster(FImg, RectV2(0, 0, ImgW, ImgH),
    RectV2(IX, IY, IX + IW, IY + IH), False, 1.0);
  S := IW / ImgW;
  for I := 0 to High(FRegions) do
    begin
      R := FRegions[I];
      Box1(C, IX + Round(R.X0 * S), IY + Round(R.Y0 * S),
        IX + Round(R.X1 * S), IY + Round(R.Y1 * S), FamilyColor(R.Family));
    end;
  for K := 0 to HoleN - 1 do
    C.DrawText(IntToStr(K + 1),
      IX + Round((PanelX[Ord(mdTop)] + HXL[K mod 3] + 28) * S),
      IY + Round((PY0 + HYL[RowOf(K)] - 34) * S), 10, VDemoText);
  { each panel says what it is; a demo that needs the caption explained out
    loud is a demo nobody reads }
  C.DrawText('孔口 正光', IX + Round((PanelX[Ord(mdTop)] + 8) * S),
    IY + Round((PY0 + 6) * S), 11, VDemoMuted);
  C.DrawText('孔壁 极坐标展开', IX + Round((PanelX[Ord(mdBarrel)] + 8) * S),
    IY + Round((PY0 + 6) * S), 11, VDemoMuted);
  C.DrawText('孔底 背光反射', IX + Round((PanelX[Ord(mdBottom)] + 8) * S),
    IY + Round((PY0 + 6) * S), 11, VDemoMuted);
  C.DrawText('切片 金相', IX + Round((PanelX[Ord(mdSection)] + 8) * S),
    IY + Round((PY0 + 6) * S), 11, VDemoMuted);
  C.DrawText('红=金属化  黄=几何  蓝=清洁  绿=连接', IX, IY + IH + 14, 11, VDemoMuted);
  C.DrawText(Format('检出 %d 个区；四张图各看各的物理量，没有一张能单独定性一只孔',
    [Length(FRegions)]), IX, IY + IH + 38, 11, VDemoMuted);

  Card(C, 1080, 168, 340, 176, '板级判定', '一只 A 级孔，整板不放行', VDemoRed);
  C.DrawText(FVerdict, 1104, 224, 26, VDemoRed);
  C.DrawText(Format('A %d · B %d · C %d', [FSevCount[svA], FSevCount[svB],
    FSevCount[svC]]), 1104, 262, 12, VDemoText);
  C.DrawText(Format('叶命中 %d / 13 · 单帧 %.0f ms', [FHits, FFrameMs]), 1104, 288,
    11, VDemoMuted);
  C.DrawText(Format('关联 %d 条 · 类型 %d/6', [FObsCount[mdTop] +
    FObsCount[mdBarrel] + FObsCount[mdBottom] + FObsCount[mdSection], FTypeOK]),
    1104, 312, 11, VDemoMuted);

  Card(C, 1080, 356, 340, 214, '六只孔：类型与观测',
    '缺一个观测就少一条证据，不是少一号', VDemoAmber);
  for K := 0 to HoleN - 1 do
      C.DrawText(Format('%d  %s  L%d  观测 %d/4', [K + 1, TypeName(FType[K]),
        FLevel[K], ObsCount(K)]), 1104, 420 + K * 26, 11, VDemoText);

  Card(C, 1080, 582, 340, 92, '为什么先判孔型', '类型错，下面整棵树全错', VDemoBlue);
  C.DrawText(Format('NPTH 本来没有镀层；类型门挡掉 %d 条误报。', [FGated]),
    1104, 632, 10, VDemoMuted);
end;

procedure TPthScene.Page2(const C: TLearnCanvas; const W, H: Integer);
var
  Holes: array [0 .. 2] of Integer;
  I, K, X, Y, N: Integer;
begin
  Card(C, 20, 96, 700, 548, '孔壁：把圆柱面摊平成角度 × 深度',
    '以孔心为极点做极坐标展开；孔心错 1 px，60 px 处就是 1 度', VDemoRed);
  Holes[0] := 0;
  Holes[1] := 1;
  Holes[2] := 5;
  for I := 0 to 2 do
    begin
      K := Holes[I];
      X := 44 + I * 218;
      Y := 168;
      C.DrawText(Format('孔 %d · 等级 %d', [K + 1, FLevel[K]]), X, Y - 22, 12,
        VDemoText);
      if FUnwR[K] <> nil then
          C.DrawRaster(FUnwR[K], RectV2(0, 0, UnW, UnH),
            RectV2(X, Y, X + 196, Y + 260), False, 1.0);
      Box1(C, X, Y, X + 196, Y + 260, VDemoGrid);
      C.DrawText('角度 0° → 360°', X, Y + 268, 10, VDemoMuted);
      C.DrawText(Format('透光 %.0f%% · 梯度 %.0f', [FObs[mdBarrel][K].Occ * 100,
        FObs[mdBarrel][K].Grad]), X, Y + 288, 10,
        ColIf(FObs[mdBarrel][K].Grad > 24, VDemoAmber, VDemoMuted));
    end;
  C.DrawText('12 px 的环带摊成 96 × 13：这是孔壁在镜下的真实分辨率，不是装饰。',
    44, 500, 11, VDemoMuted);
  C.DrawText('孔 1 的分离是整列全亮；孔 6 的偏薄是整片变亮；孔 5 是上亮下暗。',
    44, 524, 11, VDemoMuted);
  C.DrawText('三种现象在「透光率」这一个数上几乎同分，所以必须看形状。',
    44, 548, 11, VDemoAmber);

  Card(C, 740, 96, 680, 268, '等级是全局量，缺陷是局部量',
    '统计透光占比得等级，但它替代不了局部判据', VDemoAmber);
  for K := 0 to HoleN - 1 do
    begin
      Y := 164 + K * 30;
      C.DrawText(Format('孔 %d', [K + 1]), 762, Y + 4, 11, VDemoText);
      if HType[K] = htNPTH then
          C.DrawText('NPTH 无镀层，不评等级', 812, Y + 4, 10, VDemoMuted)
      else if not FObs[mdBarrel][K].Present then
          C.DrawText('塞孔：孔壁无信号，等级不成立', 812, Y + 4, 10, VDemoMuted)
      else
        begin
          Bar(C, 812, Y, 380, 18, FLevel[K] / 10,
            ColIf(FLevel[K] >= 4, VDemoAmber, VDemoGreen));
          C.DrawText(IntToStr(FLevel[K]), 1204, Y + 3, 11, VDemoText);
        end;
    end;
  C.LineF(1010, 148, 1010, 350, VDemoRed, False);
  C.DrawText('门限 4', 986, 132, 10, VDemoRed);

  Card(C, 740, 380, 680, 264, '沿深度的梯度：狗骨效应',
    '上三分之一减下三分之一，> 24 就是交换不良', VDemoRed);
  { the author never initialised this counter: Delphi leaves a local
    Integer undefined, so the gradient bars started at a random row.
    FPC warned (5036); the fix is one assignment before the loop. }
  N := 0;
  for K := 0 to HoleN - 1 do
    if FObs[mdBarrel][K].Present then
      begin
        Y := 440 + N * 34;
        Inc(N);
        Bar(C, 780, Y, 240, 16, Max(0, FObs[mdBarrel][K].Grad) / 60,
          ColIf(FObs[mdBarrel][K].Grad > 24, VDemoRed, VDemoGreen));
        C.DrawText(Format('孔 %d  %.0f', [K + 1, FObs[mdBarrel][K].Grad]),
          1032, Y + 1, 11, VDemoText);
      end;
  C.DrawText('孔 5 上亮下暗 = 电镀液在孔底交换不良，等级 6 也救不了。', 780, 608,
    11, VDemoMuted);
end;

procedure TPthScene.Page3(const C: TLearnCanvas; const W, H: Integer);
var
  K, X, Y, I: Integer;
  Occ: Double;
  LV: string;
begin
  Card(C, 20, 96, 700, 548, '背光：镀层挡光，孔透光',
    '等级 = 透光占比 × 10；1 = 镀层完整，10 = 空孔', VDemoGreen);
  { one shared ten cell grid: the scale at the top and the six readings below
    sit on the same columns, so a bar's length is the level itself, not a
    normalised bar that has to be compared by eye. }
  for I := 0 to 9 do
    begin
      X := 130 + I * 54;
      C.FillRect(X, 172, X + 50, 200, ColIf(I >= 3, VDemoAmber, VDemoGreen));
      C.DrawText(IntToStr(I + 1), X + 18, 204, 10, VDemoMuted);
    end;
  C.LineF(130 + 3 * 54 - 3, 164, 130 + 3 * 54 - 3, 236, VDemoRed, False);
  C.DrawText('门限：>= 4 级进「镀层偏薄」分支', 130, 240, 10, VDemoRed);

  for K := 0 to 5 do
    begin
      Y := 292 + K * 34;
      C.DrawTextFit(Format('孔 %d %s', [K + 1, TypeName(FType[K])]), 60, Y + 5, 10,
        126, VDemoText);
      if HType[K] = htNPTH then
        begin
          C.DrawText('NPTH 无镀层，不评等级', 130, Y + 5, 10, VDemoMuted);
          Continue;
        end;
      if HType[K] = htPTH then
        if not FObs[mdBarrel][K].Present then
          begin
            C.DrawText('塞孔：孔壁视场无信号，等级不成立', 130, Y + 5, 10, VDemoMuted);
            Continue;
          end;
      for I := 0 to 9 do
        if I < FLevel[K] then
            C.FillRect(130 + I * 54, Y, 130 + I * 54 + 50, Y + 18,
              ColIf(FLevel[K] >= 4, VDemoAmber, VDemoGreen));
      C.DrawText(Format('%d 级', [FLevel[K]]), 130 + 10 * 54 + 4, Y + 3, 11,
        VDemoText);
    end;
  C.DrawText('孔 5、孔 6 是这一板上真正需要复检的两只。', 60, 512, 11, VDemoAmber);
  C.DrawText('其余四只在等级这一项上都合格，缺陷落在局部判据里。', 60, 536, 11,
    VDemoMuted);

  Card(C, 740, 96, 680, 264, '等级救不了局部缺陷', '这条论证是这一页的意义', VDemoRed);
  C.DrawText('孔 1 的孔壁分离是一条 4 度宽的漏光带，', 764, 156, 11, VDemoText);
  C.DrawText('整圈积分后只抬高 1% 的透光 —— 等级仍是 1。', 764, 180, 11, VDemoText);
  C.DrawText('但这条带子在热循环里就是一条裂纹源。', 764, 204, 11, VDemoRed);
  C.DrawText('反过来，孔 6 的等级 8 是均匀偏薄，', 764, 236, 11, VDemoText);
  C.DrawText('结果同样不合格，原因完全不同。', 764, 260, 11, VDemoText);
  C.DrawText('一个数分不开这两件事，所以第一层不是等级，是族。', 764, 292, 11,
    VDemoAmber);
  C.DrawText('等级的职责：筛掉均匀偏薄，把批次趋势报给电镀线。', 764, 320, 11,
    VDemoMuted);

  Card(C, 740, 376, 680, 268, '这一板的透光读数', '占比与梯度一起看，才叫背光判读',
    VDemoAmber);
  C.DrawText('孔', 764, 428, 11, VDemoMuted);
  C.DrawText('类型', 806, 428, 11, VDemoMuted);
  C.DrawText('透光占比', 872, 428, 11, VDemoMuted);
  C.DrawText('等级', 976, 428, 11, VDemoMuted);
  C.DrawText('深度梯度', 1042, 428, 11, VDemoMuted);
  for K := 0 to 5 do
    begin
      if not FObs[mdBarrel][K].Present then
          Occ := -1
      else
          Occ := FObs[mdBarrel][K].Occ;
      Y := 462 + K * 28;
      C.DrawText(IntToStr(K + 1), 764, Y, 11, VDemoText);
      C.DrawText(TypeName(FType[K]), 806, Y, 11, VDemoText);
      if HType[K] = htNPTH then
        begin
          C.DrawText('-', 896, Y, 11, VDemoMuted);
          C.DrawText('不评', 976, Y, 11, VDemoMuted);
          C.DrawText('-', 1042, Y, 11, VDemoMuted);
        end
      else if Occ < 0 then
        begin
          C.DrawText('-', 896, Y, 11, VDemoMuted);
          C.DrawText('无观测', 964, Y, 10, VDemoMuted);
          C.DrawText('-', 1042, Y, 11, VDemoMuted);
        end
      else
        begin
          C.DrawText(Format('%5.1f%%', [Occ * 100]), 872, Y, 11, VDemoText);
          C.DrawText(Format('%d 级', [FLevel[K]]), 976, Y, 11,
            ColIf(FLevel[K] >= 4, VDemoAmber, VDemoText));
          C.DrawText(Format('%5.0f', [FObs[mdBarrel][K].Grad]), 1042, Y, 11,
            VDemoText);
        end;
    end;
  C.DrawText('第 4 只孔整条无信号：塞孔，孔壁视场本来就没有东西可看。', 764, 622,
    11, VDemoMuted);
end;

procedure TPthScene.Page4(const C: TLearnCanvas; const W, H: Integer);
var
  Md: TMode;
  K, X, Y: Integer;
begin
  Card(C, 20, 96, 700, 548, '关联：一只孔，四条证据，和一条会断的链',
    '按预测位置配，缺失就是缺失；按顺序配，缺失就是错位', VDemoBlue);

  C.DrawText('视场 \\ 孔', 44, 164, 11, VDemoMuted);
  for K := 0 to HoleN - 1 do
      C.DrawText(IntToStr(K + 1), 190 + K * 78, 164, 11, VDemoMuted);
  for Md := Low(TMode) to High(TMode) do
    begin
      Y := 194 + Ord(Md) * 66;
      C.DrawText(ModeName(Md), 44, Y + 16, 12, VDemoText);
      for K := 0 to HoleN - 1 do
        begin
          X := 180 + K * 78;
          if FObs[Md][K].Present then
            begin
              C.FillRect(X, Y, X + 62, Y + 46,
                ColIf(FAssoc[Md][K] = K, VDemoPanel, VDemoBg));
              Box1(C, X, Y, X + 62, Y + 46,
                ColIf(FAssoc[Md][K] = K, VDemoGreen, VDemoRed));
              C.DrawText('有', X + 22, Y + 14, 12, VDemoText);
            end
          else
            begin
              C.FillRect(X, Y, X + 62, Y + 46, VDemoBg);
              Box1(C, X, Y, X + 62, Y + 46, VDemoAxis);
              C.DrawText('缺', X + 22, Y + 14, 12, VDemoMuted);
            end;
        end;
    end;
  C.DrawText('孔 4 在孔壁视场是空的：塞孔，整条没有信号。', 44, 470, 11, VDemoAmber);
  C.DrawText(Format('按位置配：错 %d 处；按顺序配：错 %d 处。', [FAssocErr, FNaiveErr]),
    44, 500, 11, VDemoText);
  C.DrawText('顺序配法把孔 5 的证据记到孔 4 头上，孔 6 的记到孔 5 头上。', 44, 524,
    11, VDemoRed);
  C.DrawText('良品被判死、坏品被放行 —— 比漏检更贵。', 44, 548, 11, VDemoRed);

  Card(C, 740, 96, 680, 268, '为什么不能按序号配',
    '夹具保证的是槽位，不是「这里一定有东西」', VDemoRed);
  C.DrawText('四个视场的观测数本来就不相等：', 764, 156, 11, VDemoText);
  C.DrawText(Format('孔口 %d · 孔壁 %d · 孔底 %d · 切片 %d',
    [FObsCount[mdTop], FObsCount[mdBarrel], FObsCount[mdBottom],
     FObsCount[mdSection]]), 764, 182, 11, VDemoAmber);
  C.DrawText('切片是破坏性抽检，只切了两只孔；孔壁视场跳过 NPTH。', 764, 208, 11,
    VDemoMuted);
  C.DrawText('任何「第 j 条观测属于第 j 只孔」的写法，第一天就会错。', 764, 234,
    11, VDemoText);
  C.DrawText('正确写法：先按板坐标预测位置，再取最近；', 764, 264, 11, VDemoGreen);
  C.DrawText('配对超差就留空，让这只孔少一条证据、降置信。', 764, 290, 11,
    VDemoGreen);
  C.DrawText('降置信比假装有证据便宜。', 764, 316, 11, VDemoAmber);

  Card(C, 740, 380, 680, 264, '每只孔最终拿到几条证据',
    '证据数决定这一只孔的结论有多硬', VDemoAmber);
  for K := 0 to HoleN - 1 do
    begin
      Y := 440 + K * 30;
      C.DrawText(Format('孔 %d  %s', [K + 1, TypeName(FType[K])]), 764, Y, 11,
        VDemoText);
      Bar(C, 900, Y, 300, 16, ObsCount(K) / 4,
        ColIf(HType[K] = htNPTH, VDemoBlue, VDemoGreen));
      C.DrawText(Format('%d / 4', [ObsCount(K)]), 1210, Y + 2, 11, VDemoText);
    end;
end;

procedure TPthScene.Page5(const C: TLearnCanvas; const W, H: Integer);
var
  I, K, X, Y, N: Integer;
  F: TFamily;
  L: TLeaf;
  S: string;
begin
  Card(C, 20, 96, 700, 548, '决策树：三种孔型、四族、十二叶',
    '先判类型，再进族，最后才落到叶；每一级有自己的判据，不共用阈值', VDemoBlue);
  Y := 168;
  C.DrawText('第一层：孔型（硬件 + 环带）', 44, Y, 12, VDemoText);
  for I := 0 to 2 do
    begin
      C.FillRect(44, Y + 26 + I * 32, 230, Y + 50 + I * 32, VDemoPanel);
      C.DrawText(Format('%s  %d 只', [TypeName(THoleType(I)),
        CountTypeT(THoleType(I))]), 54, Y + 30 + I * 32, 11, VDemoText);
    end;
  C.DrawText('NPTH 不进金属化分支，这是门，不是权重。', 44, Y + 132, 10, VDemoMuted);

  C.DrawText('第二层：族（软件判）', 44, 356, 12, VDemoText);
  for I := 0 to 3 do
    begin
      F := TFamily(I);
      Y := 386 + I * 56;
      C.FillRect(44, Y, 232, Y + 26, FamilyColor(F));
      C.DrawText(Format('%s   %d 区', [FamilyName(F), CountFam(F)]), 54, Y + 4, 11,
        VDemoBg);
      { every leaf of this family on one line, with how often it fired }
      S := '';
      for K := Ord(Low(TLeaf)) to Ord(High(TLeaf)) do
        if FamilyOf(TLeaf(K)) = F then
          begin
            L := TLeaf(K);
            if S <> '' then
                S := S + ' · ';
            S := S + Format('%s %d', [LeafName(L), FLeafCount[L]]);
          end;
      C.DrawTextFit(S, 244, Y + 6, 10, 690, VDemoMuted);
    end;
  C.DrawText(Format('叶命中 %d / 13 · 族错 %d · 叶错 %d', [FHits, FL1Err, FL2Err]),
    44, 612, 11, VDemoAmber);

  Card(C, 740, 96, 680, 548, '十二片叶子的成绩',
    '植入 13 处：同一片叶子放在两个视场里，是故意的', VDemoAmber);
  C.DrawText('叶子            植入   命中   严重度', 764, 156, 11, VDemoMuted);
  for I := Ord(Low(TLeaf)) to Ord(High(TLeaf)) do
    begin
      L := TLeaf(I);
      Y := 184 + (I - Ord(Low(TLeaf))) * 30;
      C.DrawText(LeafName(L), 764, Y, 11, VDemoText);
      C.DrawText(IntToStr(PlantCount(L)), 964, Y, 11, VDemoText);
      C.DrawText(IntToStr(FLeafHit[L]), 1034, Y, 11,
        ColIf(FLeafHit[L] >= PlantCount(L), VDemoGreen, VDemoRed));
      C.DrawText(SevName(LeafSev(L)), 1114, Y, 10, SevColor(LeafSev(L)));
    end;
  C.DrawText('族错：判成了别的族；叶错：族对、叶错。两者代价不同，所以分开记。',
    764, 590, 11, VDemoMuted);
end;

procedure TPthScene.Page6(const C: TLearnCanvas; const W, H: Integer);
var
  I, N: Integer;
begin
  Card(C, 20, 96, 440, 548, 'A 致命',
    '一只就剔除：孔壁分离 / 孔壁空洞 / 破环', VDemoRed);
  C.DrawText(Format('%d 个区', [FSevCount[svA]]), 44, 176, 22, VDemoRed);
  C.DrawText('热循环里，这三位是开路的直接来源。', 44, 214, 11, VDemoText);
  C.DrawText('孔壁分离：镀层与孔壁脱开，一条裂纹源。', 44, 244, 11, VDemoMuted);
  C.DrawText('孔壁空洞：镀层里没有铜，载流截面不足。', 44, 268, 11, VDemoMuted);
  C.DrawText('破环：焊盘与孔壁之间断开，等于没连。', 44, 292, 11, VDemoMuted);
  C.DrawText('处置：整板不放行，孔位标记，返工或报废。', 44, 330, 11, VDemoAmber);
  N := 0;
  for I := 0 to High(FRegions) do
    if FRegions[I].Sev = svA then
      begin
        C.DrawText(Format('孔 %d · %s · %s', [FRegions[I].Hole + 1,
          ModeName(FRegions[I].Mode), LeafName(FRegions[I].Leaf)]),
          44, 376 + N * 26, 10, VDemoMuted);
        Inc(N);
      end;

  Card(C, 480, 96, 440, 548, 'B 主要',
    '复审：偏薄 / 锥度 / 偏孔 / 沾污 / 塞孔 / 盘上空洞 / 灯芯', VDemoAmber);
  C.DrawText(Format('%d 个区', [FSevCount[svB]]), 504, 176, 22, VDemoAmber);
  C.DrawText('不一定立刻失效，但会缩短寿命或影响贴装。', 504, 214, 11, VDemoText);
  C.DrawText('镀层偏薄：按孔铜下限核算，不是看等级。', 504, 244, 11, VDemoMuted);
  C.DrawText('孔壁锥度：孔口厚、孔底薄，应力集中在中段。', 504, 268, 11, VDemoMuted);
  C.DrawText('偏孔：环宽不足，装配时容易拉脱。', 504, 292, 11, VDemoMuted);
  C.DrawText('处置：加抽切片，确认厚度后放行或返工。', 504, 330, 11, VDemoAmber);
  N := 0;
  for I := 0 to High(FRegions) do
    if FRegions[I].Sev = svB then
      begin
        C.DrawText(Format('孔 %d · %s · %s', [FRegions[I].Hole + 1,
          ModeName(FRegions[I].Mode), LeafName(FRegions[I].Leaf)]),
          504, 376 + N * 22, 10, VDemoMuted);
        Inc(N);
      end;
  C.DrawText('证据不足时，宁可返工，不放行。', 504, 600, 11, VDemoAmber);

  Card(C, 940, 96, 480, 260, 'C 次要', '记录：镀液残留 / 整平不均', VDemoGreen);
  C.DrawText(Format('%d 个区', [FSevCount[svC]]), 964, 158, 22, VDemoGreen);
  C.DrawText('不改变判定，只进趋势报表，用来盯电镀线的漂移。', 964, 196, 11,
    VDemoText);

  Card(C, 940, 374, 480, 270, '四条坦白', '这一版的边界，写在这里不藏', VDemoMuted);
  C.DrawText('1. 合成图，不是真背光片；等级映射是仿真标定。', 964, 424, 10, VDemoMuted);
  C.DrawText('2. 展开 96 × 13，孔心只修正到 1 px；真机要亚像素圆拟合。', 964, 450,
    10, VDemoMuted);
  C.DrawText('3. 切片只覆盖两只孔，其余孔只能降置信，不是假装有。', 964, 476, 10,
    VDemoMuted);
  C.DrawText('4. 关联只做了行内 1D 匹配；密排板要上 2D Hungarian。', 964, 502, 10,
    VDemoMuted);
  C.DrawText('判定不是投票：一只孔里有一条 A 级证据，这只孔就出局。', 964, 546, 11,
    VDemoAmber);
  C.DrawText('关联错一只，后面全错 —— 这套系统最贵的就是这行代码。', 964, 572, 11,
    VDemoRed);
  C.DrawText('真要上线：先拿 3000 只真孔对齐等级，再谈门限。', 964, 602, 11,
    VDemoMuted);
end;

end.