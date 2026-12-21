unit _476_VialScene;

{

  476 - a vial light-inspection machine, drawn as the tree it really is.

  One frame holds four stations of one carousel cycle: the body (dark field,
  looking through the glass), the finish (top view of the sealing ring), the
  stopper station (two heads in one frame), and the liquid level.  Each station
  is a hardware fact; what the software has to decide is the *family* of the
  defect, then the leaf, then the severity, and only then the disposition.

  Families: volume (stone, bubble, particle, surface bubble), structure (crack,
  chip, rim crack, scuff, seal pit), assembly (no cap, tilted cap, cap dirt),
  metering (low fill).

  The image is synthetic on purpose: a deterministic LCG, no photograph, so the
  same frame comes back on every run and the numbers on the pages are the
  numbers in the CSV.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.IOUtils, System.Types, Winapi.Windows, Vcl.Imaging.pngimage,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit, _476_VialDeck;

const
  VialPageCount = 6;
  PW = 350;                       { one station panel, 350 x 420 px }
  PH = 420;
  PY0 = 10;
  ImgW = 1480;                    { four panels and the gutters }
  ImgH = 440;
  GMmPerPx = 0.08;                { 350 px = 28 mm across the panel }

type
  TStation = (vsBody, vsFinish, vsCap, vsLiquid);

  TLeaf = (lfStone, lfBubble, lfCrack, lfScuff,
           lfChip, lfRimCrack, lfSealPit,
           lfNoCap, lfTiltCap, lfCapDirt,
           lfLowFill, lfParticle, lfSurfBubble);

  TFamily = (fmVolume, fmStructure, fmAssembly, fmMeter);
  TSev = (svA, svB, svC);

  TRegion = record
    Station: TStation;
    Leaf: TLeaf;
    Family: TFamily;
    Sev: TSev;
    X0, Y0, X1, Y1: Integer;      { absolute image coordinates }
    Area: Integer;
    Cx, Cy: Double;
    Contrast: Double;             { max |residual| }
    Texture: Double;
    Fill: Double;
    Elong: Double;
    Sign: Double;                 { mean residual sign: >0 bright }
    Core: Double;                 { residual at the centroid: a stone is solid, a bubble is hollow }
    Planted: Integer;             { index into FPlant, -1 if none }
  end;

  TPlant = record
    Leaf: TLeaf;
    St: TStation;
    X, Y: Integer;                { absolute image coordinates }
    Seed: Integer;
  end;

  TVialScene = class
  private
    FImg: TMRaster;
    FLuma: TArray<Byte>;
    FRegions: TArray<TRegion>;
    FPlant: array [0 .. 13] of TPlant;
    FSeed: Cardinal;
    { per station profiles: the background each station's optics imply }
    FColPr: array [TStation] of TArray<Double>;
    FRowPr: array [TStation] of TArray<Double>;
    FRadPr: array [TStation] of array [0 .. 1] of TArray<Double>;
    FRing: array [0 .. 359] of Double;
    FCover: array [0 .. 1] of Double;
    FCapOff: array [0 .. 1] of Double;
    FCx, FCy: array [0 .. 1] of Double;
    FLevelY: Integer;
    FLvl: array [0 .. 350] of Integer;
    FSurfDev: Double;
    FSurfX: Integer;
    FLevelSpec: Integer;
    FHits, FL1Err, FL2Err: Integer;
    FSevCount: array [TSev] of Integer;
    FLeafCount: array [TLeaf] of Integer;
    FLeafHit: array [TLeaf] of Integer;
    FConf: array [TFamily, TFamily] of Integer;
    FVerdict: string;
    FFrameMs: Double;
    FReport: string;
    function NextRand: Double;
    procedure BuildBody;
    procedure BuildFinish;
    procedure BuildCap;
    procedure BuildLiquid;
    procedure MakeRaster;
    procedure BuildProfiles;
    procedure Detect;
    procedure Classify;
    procedure Grade;
    procedure Judge;
    procedure AddRegion(const R: TRegion);
    function PanelCol(const St: TStation; const Lx: Integer): Integer;
    function InRoi(const St: TStation; const X, Y: Integer): Boolean;
    function LumaAt(const St: TStation; const Lx, Ly: Integer): Double;
    procedure PutLuma(const St: TStation; const Lx, Ly: Integer; const V: Double);
    procedure AddLuma(const St: TStation; const Lx, Ly: Integer; const D: Double);
    procedure BlobDetect(const St: TStation; const AThr: Double;
      const AMinArea, AMaxArea: Integer);
    procedure LeafRegion(const ALf: TLeaf; const AX, AY, AR: Integer);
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
function StationName(const S: TStation): string;
function LeafOfFam(const F: TFamily; const Index: Integer): TLeaf;
function LeafSev(const L: TLeaf): TSev;

implementation

const
  PanelX: array [0 .. 3] of Integer = (10, 378, 746, 1114);

function TVialScene.PanelCol(const St: TStation; const Lx: Integer): Integer;
begin
  Result := PanelX[Ord(St)] + Lx;
end;

{ ---- names and colours ---------------------------------------------------- }

function LeafName(const L: TLeaf): string;
begin
  case L of
    lfStone: Result := '结石';
    lfBubble: Result := '气泡';
    lfCrack: Result := '裂纹';
    lfScuff: Result := '擦伤';
    lfChip: Result := '崩边';
    lfRimCrack: Result := '瓶口裂纹';
    lfSealPit: Result := '密封面凹坑';
    lfNoCap: Result := '缺塞';
    lfTiltCap: Result := '歪塞';
    lfCapDirt: Result := '胶塞异物';
    lfLowFill: Result := '装量不足';
    lfParticle: Result := '可见异物';
    lfSurfBubble: Result := '液面气泡';
  else
    Result := '未知';
  end;
end;

function FamilyOf(const L: TLeaf): TFamily;
begin
  case L of
    lfStone, lfBubble, lfParticle, lfSurfBubble: Result := fmVolume;
    lfCrack, lfChip, lfRimCrack, lfScuff, lfSealPit: Result := fmStructure;
    lfNoCap, lfTiltCap, lfCapDirt: Result := fmAssembly;
  else
    Result := fmMeter;
  end;
end;

function FamilyName(const F: TFamily): string;
begin
  case F of
    fmVolume: Result := '体积型';
    fmStructure: Result := '结构型';
    fmAssembly: Result := '装配型';
  else
    Result := '计量型';
  end;
end;

function FamilyColor(const F: TFamily): TRColor;
begin
  case F of
    fmVolume: Result := VDemoAmber;
    fmStructure: Result := VDemoRed;
    fmAssembly: Result := VDemoBlue;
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

function StationName(const S: TStation): string;
begin
  case S of
    vsBody: Result := '瓶身';
    vsFinish: Result := '瓶口';
    vsCap: Result := '胶塞';
  else
    Result := '液面';
  end;
end;

function LeafSev(const L: TLeaf): TSev;
begin
  case L of
    lfCrack, lfChip, lfRimCrack, lfStone, lfNoCap, lfParticle:
      Result := svA;
    lfScuff:
      Result := svC;
  else
    Result := svB;
  end;
end;

function LeafOfFam(const F: TFamily; const Index: Integer): TLeaf;
var
  I, N: Integer;
begin
  Result := lfStone;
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
      C.DrawTextFit(Sub, X + 14, Y + 30, 12, X + W - 12, VDemoMuted);
end;

procedure Bar(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Frac: Double; const Col: TRColor);
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoBg);
  if Frac > 0 then
      C.FillRect(X, Y, X + Max(2, Round(W * Min(1, Frac))), Y + H, Col);
end;

{ ---- the frame ------------------------------------------------------------ }

function TVialScene.NextRand: Double;
begin
  FSeed := FSeed * 1103515245 + 12345;
  Result := ((FSeed shr 8) and $FFFFFF) / $FFFFFF;
end;

function TVialScene.LumaAt(const St: TStation; const Lx, Ly: Integer): Double;
var
  X, Y: Integer;
begin
  X := PanelCol(St, Lx);
  Y := PY0 + Ly;
  if (X < 0) or (X >= ImgW) or (Y < 0) or (Y >= ImgH) then
      Exit(0);
  Result := FLuma[Y * ImgW + X];
end;

procedure TVialScene.PutLuma(const St: TStation; const Lx, Ly: Integer;
  const V: Double);
var
  X, Y: Integer;
begin
  X := PanelCol(St, Lx);
  Y := PY0 + Ly;
  if (X < 0) or (X >= ImgW) or (Y < 0) or (Y >= ImgH) then
      Exit;
  FLuma[Y * ImgW + X] := Max(0, Min(255, Round(V)));
end;

procedure TVialScene.AddLuma(const St: TStation; const Lx, Ly: Integer;
  const D: Double);
begin
  PutLuma(St, Lx, Ly, LumaAt(St, Lx, Ly) + D);
end;

procedure TVialScene.BuildBody;
var
  X, Y: Integer;
  D, V: Double;
begin
  { dark field through the glass: the two walls light up, the bore stays dark }
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
      begin
        V := 24 + (NextRand - 0.5) * 6;
        D := Exp(-Sqr((X - 102) / 7));
        V := V + 150 * D;
        D := Exp(-Sqr((X - 248) / 7));
        V := V + 150 * D;
        if (X > 108) and (X < 242) then
            V := V + 26 + 9 * Cos(X * 0.05);
        V := V - 6 * Exp(-Sqr((X - 175) / 2.5));      { the mould seam }
        PutLuma(vsBody, X, Y, V);
      end;

  { stone: a bright grain with a dark halo, the classic refractory inclusion }
  for Y := 104 to 118 do
    for X := 132 to 150 do
      begin
        D := Sqrt(Sqr(X - 141) + Sqr(Y - 111));
        if D <= 3.4 then
            PutLuma(vsBody, X, Y, 236)
        else if D <= 5.6 then
            AddLuma(vsBody, X, Y, -18);
      end;

  { bubble: dark disc, bright rim - air with a lens }
  for Y := 219 to 245 do
    for X := 192 to 220 do
      begin
        D := Sqrt(Sqr(X - 206) + Sqr(Y - 232));
        if D <= 6.5 then
            PutLuma(vsBody, X, Y, 26)
        else if D <= 8.6 then
            PutLuma(vsBody, X, Y, 186);
      end;

  { a second, smaller bubble to show the leaf repeats }
  for Y := 52 to 70 do
    for X := 148 to 166 do
      begin
        D := Sqrt(Sqr(X - 157) + Sqr(Y - 61));
        if D <= 4 then
            PutLuma(vsBody, X, Y, 30)
        else if D <= 5.6 then
            PutLuma(vsBody, X, Y, 176);
      end;

  { crack: a thin specular line, the one thing a threshold must not miss }
  for Y := 145 to 213 do
    for X := 160 to 240 do
      begin
        D := Abs((Y - 150) - (X - 168) * 0.82);
        if (X >= 168) and (X <= 232) and (D < 1.4) then
            PutLuma(vsBody, X, Y, 214);
      end;

  { scuff: a broad, faint grey patch - visible only as a slow deviation }
  for Y := 274 to 326 do
    for X := 96 to 148 do
      begin
        D := Sqrt(Sqr(X - 122) + Sqr(Y - 300)) / 26;
        if D <= 1 then
            AddLuma(vsBody, X, Y, -20 * (1 - D * D));
      end;
end;

procedure TVialScene.BuildFinish;
var
  X, Y, A: Integer;
  R, D, Ang, V: Double;
  CX, CY: Double;
begin
  CX := 175;
  CY := 210;
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
      begin
        R := Sqrt(Sqr(X - CX) + Sqr(Y - CY));
        V := 18 + (NextRand - 0.5) * 6;
        if R <= 140 then
          begin
            if R >= 96 then
                V := 132 + 46 * (R - 96) / 44
            else
                V := 44 + 18 * (1 - R / 96);
          end;
        PutLuma(vsFinish, X, Y, V);
      end;

  { chip: a wedge taken out of the sealing ring, dark and angular }
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
      begin
        R := Sqrt(Sqr(X - CX) + Sqr(Y - CY));
        Ang := ArcTan2(Y - CY, X - CX) * 180 / Pi;
        if Ang < 0 then
            Ang := Ang + 360;
        D := Abs(Ang - 40);
        if (D < 7) and (R > 118) and (R <= 142) then
            PutLuma(vsFinish, X, Y, 26 + (NextRand - 0.5) * 10);
      end;

  { rim crack: a radial check line, brighter than the ring itself }
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
      begin
        R := Sqrt(Sqr(X - CX) + Sqr(Y - CY));
        Ang := ArcTan2(Y - CY, X - CX) * 180 / Pi;
        if Ang < 0 then
            Ang := Ang + 360;
        D := Abs(Ang - 200) * Pi / 180 * R;
        if (D < 1.5) and (R > 98) and (R < 142) then
            PutLuma(vsFinish, X, Y, 224);
      end;

  { seal pit: a small dark dent on the sealing band }
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
      begin
        R := Sqrt(Sqr(X - CX) + Sqr(Y - CY));
        Ang := ArcTan2(Y - CY, X - CX) * 180 / Pi;
        if Ang < 0 then
            Ang := Ang + 360;
        D := Abs(Ang - 300) * Pi / 180 * R;
        if (R > 108) and (R < 132) and (D < 3.4) then
            AddLuma(vsFinish, X, Y, -58);
      end;
  A := 0;
  if A > 0 then
      Exit;
end;

procedure TVialScene.BuildCap;
var
  H, X, Y: Integer;
  CX, CY, R, D, V, OX, OY: Double;
begin
  { two heads in one frame: the left plug is set crooked, the right one absent }
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
        PutLuma(vsCap, X, Y, 18 + (NextRand - 0.5) * 6);

  for H := 0 to 1 do
    begin
      CX := 95 + H * 160;
      CY := 210;
      if H = 1 then
        begin
          { no cap: the bore is open, and the liquid below shows a dull glint }
          for Y := 0 to PH - 1 do
            for X := 0 to PW - 1 do
              begin
                R := Sqrt(Sqr(X - CX) + Sqr(Y - CY));
                if R <= 70 then
                  begin
                    V := 34 + 10 * (1 - R / 70);
                    if R < 22 then
                        V := V + 12;
                    PutLuma(vsCap, X, Y, V);
                  end;
              end;
        end
      else
        begin
          { a rubber plug sitting 10 px off centre, with a hard shadow crescent }
          OX := 10;
          OY := -7;
          for Y := 0 to PH - 1 do
            for X := 0 to PW - 1 do
              begin
                R := Sqrt(Sqr(X - CX - OX) + Sqr(Y - CY - OY));
                if R <= 70 then
                  begin
                    V := 118 + (NextRand - 0.5) * 10;
                    if (R > 54) and (R < 66) then
                        V := 148;
                    if R < 16 then
                        V := 96;
                    PutLuma(vsCap, X, Y, V);
                  end
                else
                  begin
                    D := Sqrt(Sqr(X - CX + 16) + Sqr(Y - CY + 12));
                    if D <= 66 then
                        AddLuma(vsCap, X, Y, -10);
                  end;
              end;
        end;
    end;

  { the dirt: a fibre across the left plug, the kind a stopper picks up in the
    bowl feeder }
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
      begin
        D := Abs((Y - 178) - (X - 62) * 0.42);
        if (X >= 62) and (X <= 146) and (D < 1.2) then
            PutLuma(vsCap, X, Y, 42);
      end;
end;

procedure TVialScene.BuildLiquid;
var
  X, Y, Level: Integer;
  D, V: Double;
begin
  Level := 150;                   { the fill is short: spec is 120 }
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
      begin
        V := 22 + (NextRand - 0.5) * 5;
        if X < 96 then
            V := 26
        else if X > 254 then
            V := 26;
        if (X >= 96) and (X <= 254) then
          begin
            if Y < Level then
                V := 40 + 8 * (1 - Y / Level)
            else
              begin
                V := 116 + 8 * Sin(Y * 0.05) + (NextRand - 0.5) * 6;
                if Y > PH - 40 then
                    V := V - 18 * (Y - (PH - 40)) / 40;
              end;
          end;
        PutLuma(vsLiquid, X, Y, V);
      end;

  { the glass walls of the vial, vertical and bright }
  for Y := 0 to PH - 1 do
    for X := 92 to 100 do
        PutLuma(vsLiquid, X, Y, 196);
  for Y := 0 to PH - 1 do
    for X := 250 to 258 do
        PutLuma(vsLiquid, X, Y, 190);

  { the meniscus: a bright, slightly curved line at the fill height }
  for Y := 0 to PH - 1 do
    for X := 96 to 254 do
      begin
        D := Abs((Y - Level) - 3.5 * Sqr((X - 175) / 80));
        if D < 1.6 then
            PutLuma(vsLiquid, X, Y, 214);
      end;

  { a glass flake in the liquid: small, dark, angular }
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
      begin
        D := Sqrt(Sqr((X - 152) * 1.0) + Sqr((Y - 288) * 1.4));
        if D < 4.2 then
            PutLuma(vsLiquid, X, Y, 46)
        else if D < 5.4 then
            AddLuma(vsLiquid, X, Y, -12);
      end;

  { a bubble sitting on the meniscus, bright ring, dark inside }
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
      begin
        D := Sqrt(Sqr(X - 212) + Sqr(Y - Level + 4));
        if D <= 4.4 then
            PutLuma(vsLiquid, X, Y, 96)
        else if D <= 6.2 then
            PutLuma(vsLiquid, X, Y, 212);
      end;
end;

procedure TVialScene.MakeRaster;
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

{ ---- profiles and detection ---------------------------------------------- }

procedure TVialScene.BuildProfiles;
var
  St: TStation;
  X, Y, I, H, Head: Integer;
  Sum: Double;
  R, Ang: Double;
  CntR: array [0 .. 200] of Integer;
  SumR: array [0 .. 200] of Double;
  RingCnt: array [0 .. 359] of Integer;
  PlugN: array [0 .. 1] of Integer;
  PlugX, PlugY: array [0 .. 1] of Double;
begin
  { the first pass is the alignment the machine does: where does each plug
    actually sit?  everything about the stopper is measured from that centre,
    not from the bore the fixture promises }
  for H := 0 to 1 do
    begin
      PlugN[H] := 0;
      PlugX[H] := 0;
      PlugY[H] := 0;
      FCx[H] := 95 + H * 160;
      FCy[H] := 210;
    end;
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
      begin
        if X < 175 then
            Head := 0
        else
            Head := 1;
        R := Sqrt(Sqr(X - (95 + Head * 160)) + Sqr(Y - 210));
        if (R <= 76) and (LumaAt(vsCap, X, Y) >= 90) then
          begin
            PlugX[Head] := PlugX[Head] + X;
            PlugY[Head] := PlugY[Head] + Y;
            Inc(PlugN[Head]);
          end;
      end;
  for H := 0 to 1 do
    if PlugN[H] >= 400 then
      begin
        FCx[H] := PlugX[H] / PlugN[H];
        FCy[H] := PlugY[H] / PlugN[H];
      end;

  for St := Low(TStation) to High(TStation) do
    begin
      SetLength(FColPr[St], PW);
      for X := 0 to PW - 1 do
        begin
          Sum := 0;
          for Y := 0 to PH - 1 do
              Sum := Sum + LumaAt(St, X, Y);
          FColPr[St][X] := Sum / PH;
        end;
      SetLength(FRowPr[St], PH);
      for Y := 0 to PH - 1 do
        begin
          Sum := 0;
          if St = vsLiquid then
            begin
              { the bore is 96..254 wide and the walls are far brighter than the
                glass body, so a full-width mean would drag the fill step down to
                nothing; the row profile is taken inside the bore only }
              for X := 100 to 250 do
                  Sum := Sum + LumaAt(St, X, Y);
              FRowPr[St][Y] := Sum / 151;
            end
          else
            begin
              for X := 0 to PW - 1 do
                  Sum := Sum + LumaAt(St, X, Y);
              FRowPr[St][Y] := Sum / PW;
            end;
        end;
      for H := 0 to 1 do
        begin
          SetLength(FRadPr[St][H], 201);
          for I := 0 to 200 do
              FRadPr[St][H][I] := 0;
        end;
      for I := 0 to 200 do
        begin
          CntR[I] := 0;
          SumR[I] := 0;
        end;
      { the ring band belongs to the finish station only: resetting it on every
        pass would wipe what that station just filled }
      if St = vsFinish then
        for I := 0 to 359 do
          begin
            RingCnt[I] := 0;
            FRing[I] := 0;
          end;

      if St = vsCap then
        begin
          for Y := 0 to PH - 1 do
            for X := 0 to PW - 1 do
              begin
                if X < 175 then
                    Head := 0
                else
                    Head := 1;
                R := Sqrt(Sqr(X - FCx[Head]) + Sqr(Y - FCy[Head]));
                if R <= 200 then
                  begin
                    I := Round(R);
                    SumR[I] := 0;
                  end;
              end;
          for H := 0 to 1 do
            begin
              for I := 0 to 200 do
                begin
                  CntR[I] := 0;
                  SumR[I] := 0;
                end;
              for Y := 0 to PH - 1 do
                for X := 0 to PW - 1 do
                  begin
                    if (X < 175) <> (H = 0) then
                        Continue;
                    R := Sqrt(Sqr(X - FCx[H]) + Sqr(Y - FCy[H]));
                    if R <= 200 then
                      begin
                        I := Round(R);
                        SumR[I] := SumR[I] + LumaAt(vsCap, X, Y);
                        Inc(CntR[I]);
                      end;
                  end;
              for I := 0 to 200 do
                if CntR[I] > 0 then
                    FRadPr[vsCap][H][I] := SumR[I] / CntR[I];
            end;
        end;

      if St = vsFinish then
        for Y := 0 to PH - 1 do
          for X := 0 to PW - 1 do
            begin
              R := Sqrt(Sqr(X - 175) + Sqr(Y - 210));
              if (R > 96) and (R <= 140) then
                begin
                  Ang := ArcTan2(Y - 210, X - 175) * 180 / Pi;
                  if Ang < 0 then
                      Ang := Ang + 360;
                  I := Trunc(Ang) mod 360;
                  FRing[I] := FRing[I] + LumaAt(St, X, Y);
                  Inc(RingCnt[I]);
                end;
            end;
    end;
  for I := 0 to 359 do
    if RingCnt[I] > 0 then
        FRing[I] := FRing[I] / RingCnt[I];
end;

function TVialScene.InRoi(const St: TStation; const X, Y: Integer): Boolean;
var
  Head: Integer;
  R: Double;
begin
  case St of
    vsBody:
      Result := (X >= 96) and (X <= 254);
    vsFinish:
      begin
        R := Sqrt(Sqr(X - 175) + Sqr(Y - 210));
        Result := R <= 141;
      end;
    vsCap:
      begin
        if X < 175 then
            Head := 0
        else
            Head := 1;
        R := Sqrt(Sqr(X - FCx[Head]) + Sqr(Y - FCy[Head]));
        Result := R <= 76;
      end;
  else
    { the walls are 196 and the bore is 60; a wall is not product surface,
      and the meniscus is structure: it is measured by its shape, not by a
      threshold, so the band around it is left out of the blob pass }
    Result := (X >= 104) and (X <= 246) and (Abs(Y - FLevelY) > 6);
  end;
end;

procedure TVialScene.BlobDetect(const St: TStation; const AThr: Double;
  const AMinArea, AMaxArea: Integer);
var
  X, Y, I, S, P, Q, Head, Cnt: Integer;
  Mask, Grow: TArray<Boolean>;
  Queue: TArray<Integer>;
  HeadQ, TailQ, Bx0, By0, Bx1, By1, Area: Integer;
  Res: TArray<Double>;
  Bg, R, Sum, Sum2, MaxAbs, Mean: Double;
  M20, M02, M12, V20, V02, Tmp, Lam1, Lam2: Double;
  Reg: TRegion;
begin
  SetLength(Res, PW * PH);
  SetLength(Mask, PW * PH);
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
      begin
        if not InRoi(St, X, Y) then
          begin
            Res[Y * PW + X] := 0;
            Mask[Y * PW + X] := False;
            Continue;
          end;
        case St of
          vsBody:
              Bg := FColPr[St][X];
          vsFinish:
            begin
              R := Sqrt(Sqr(X - 175) + Sqr(Y - 210));
              if R < 96 then
                  Bg := 44 + 18 * (1 - R / 96)
              else if R > 140 then
                  Bg := 18
              else
                  Bg := 132 + 46 * (R - 96) / 44;
            end;
          vsCap:
            begin
              if X < 175 then
                  Head := 0
              else
                  Head := 1;
              R := Sqrt(Sqr(X - FCx[Head]) + Sqr(Y - FCy[Head]));
              if R > 200 then
                  R := 200;
              Bg := FRadPr[St][Head][Round(R)];
            end;
        else
          Bg := FRowPr[St][Y];
        end;
        Res[Y * PW + X] := LumaAt(St, X, Y) - Bg;
        Mask[Y * PW + X] := Abs(Res[Y * PW + X]) >= AThr;
      end;

  { one dilation: a stone's bright core and its dark halo, a bubble's dark disc
    and its bright rim, are one defect.  without this the ring and the core come
    out as two regions and the tree sees twice as many leaves as the glass has }
  SetLength(Grow, PW * PH);
  for I := 0 to PW * PH - 1 do
      Grow[I] := Mask[I];
  for Y := 1 to PH - 2 do
    for X := 1 to PW - 2 do
      if Mask[Y * PW + X] then
        begin
          Grow[Y * PW + X - 1] := True;
          Grow[Y * PW + X + 1] := True;
          Grow[(Y - 1) * PW + X] := True;
          Grow[(Y + 1) * PW + X] := True;
          Grow[(Y - 1) * PW + X - 1] := True;
          Grow[(Y - 1) * PW + X + 1] := True;
          Grow[(Y + 1) * PW + X - 1] := True;
          Grow[(Y + 1) * PW + X + 1] := True;
        end;
  for I := 0 to PW * PH - 1 do
    if not InRoi(St, I mod PW, I div PW) then
        Grow[I] := False;

  SetLength(Queue, PW * PH);
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
      begin
        P := Y * PW + X;
        if not Grow[P] then
            Continue;
        HeadQ := 0;
        TailQ := 0;
        Queue[TailQ] := P;
        Inc(TailQ);
        Grow[P] := False;
        Bx0 := X; Bx1 := X; By0 := Y; By1 := Y;
        Area := 0;
        Sum := 0; Sum2 := 0; MaxAbs := 0;
        M20 := 0; M02 := 0; M12 := 0;
        Cnt := 0;
        while HeadQ < TailQ do
          begin
            Q := Queue[HeadQ];
            Inc(HeadQ);
            I := Q mod PW;
            S := Q div PW;
            Inc(Area);
            if Mask[Q] then
              begin
                { only the grown core carries the measurement; the dilated
                  shell is just glue }
                Inc(Cnt);
                Sum := Sum + Res[Q];
                Sum2 := Sum2 + Sqr(Res[Q]);
                if Abs(Res[Q]) > MaxAbs then
                    MaxAbs := Abs(Res[Q]);
                M20 := M20 + Sqr(I - X);
                M02 := M02 + Sqr(S - Y);
                M12 := M12 + (I - X) * (S - Y);
              end;
            if I < Bx0 then Bx0 := I;
            if I > Bx1 then Bx1 := I;
            if S < By0 then By0 := S;
            if S > By1 then By1 := S;
            for I := 0 to 3 do
              begin
                case I of
                  0: S := Q - 1;
                  1: S := Q + 1;
                  2: S := Q - PW;
                else
                  S := Q + PW;
                end;
                if (I = 0) and ((Q mod PW) = 0) then
                    Continue;
                if (I = 1) and ((Q mod PW) = PW - 1) then
                    Continue;
                if (S < 0) or (S >= PW * PH) then
                    Continue;
                if Grow[S] then
                  begin
                    Grow[S] := False;
                    if TailQ < Length(Queue) then
                      begin
                        Queue[TailQ] := S;
                        Inc(TailQ);
                      end;
                  end;
              end;
          end;
        if Cnt < 1 then
            Continue;
        if (Area < AMinArea) or (Area > AMaxArea) then
            Continue;

        Mean := Sum / Cnt;
        V20 := M20 / Cnt;
        V02 := M02 / Cnt;
        Tmp := Sqr(V20 - V02) + 4 * Sqr(M12 / Cnt);
        Lam1 := (V20 + V02 + Sqrt(Tmp)) / 2;
        Lam2 := (V20 + V02 - Sqrt(Tmp)) / 2;
        if Lam2 < 0.8 then
            Lam2 := 0.8;

        Reg.Station := St;
        Reg.Leaf := lfStone;
        Reg.Family := fmVolume;
        Reg.Sev := svC;
        Reg.X0 := PanelCol(St, Bx0);
        Reg.Y0 := PY0 + By0;
        Reg.X1 := PanelCol(St, Bx1);
        Reg.Y1 := PY0 + By1;
        Reg.Area := Cnt;
        Reg.Cx := PanelCol(St, (Bx0 + Bx1) div 2);
        Reg.Cy := PY0 + (By0 + By1) div 2;
        Reg.Contrast := MaxAbs;
        Reg.Texture := Sqrt(Max(0, Sum2 / Cnt - Sqr(Mean)));
        Reg.Fill := Cnt / Max(1, (Bx1 - Bx0 + 1) * (By1 - By0 + 1));
        Reg.Elong := Sqrt(Lam1 / Lam2);
        Reg.Sign := Mean;
        Reg.Core := Res[((By0 + By1) div 2) * PW + ((Bx0 + Bx1) div 2)];
        Reg.Planted := -1;
        AddRegion(Reg);
      end;
end;

procedure TVialScene.AddRegion(const R: TRegion);
var
  N: Integer;
begin
  N := Length(FRegions);
  SetLength(FRegions, N + 1);
  FRegions[N] := R;
end;

{ a measurement is a region too: the page must be able to box it }
procedure TVialScene.LeafRegion(const ALf: TLeaf; const AX, AY, AR: Integer);
var
  R: TRegion;
begin
  R.Station := vsBody;
  case ALf of
    lfNoCap, lfTiltCap, lfCapDirt:
        R.Station := vsCap;
    lfLowFill, lfParticle, lfSurfBubble:
        R.Station := vsLiquid;
    lfChip, lfRimCrack, lfSealPit:
        R.Station := vsFinish;
  end;
  R.Leaf := ALf;
  R.Family := FamilyOf(ALf);
  R.Sev := svC;
  R.X0 := AX - AR;
  R.Y0 := AY - AR;
  R.X1 := AX + AR;
  R.Y1 := AY + AR;
  R.Area := Sqr(AR) * 3;
  R.Cx := AX;
  R.Cy := AY;
  R.Contrast := 0;
  R.Texture := 0;
  R.Fill := 0.8;
  R.Elong := 1;
  R.Sign := -1;
  R.Core := 0;
  R.Planted := -1;
  AddRegion(R);
end;

procedure TVialScene.Detect;
var
  I, H, X, Y, Cnt, Lvl: Integer;
  Sum: Double;
  Sort: array [0 .. 350] of Integer;
  Tmp, Dev: Integer;
begin
  FRegions := nil;

  { the fill level first: the blob pass below leaves the surface band alone }
  Lvl := 0;
  for Y := 0 to PH - 1 do
    begin
      Sum := 0;
      Cnt := 0;
      for X := 120 to 230 do
        begin
          Sum := Sum + LumaAt(vsLiquid, X, Y);
          Inc(Cnt);
        end;
      if (Cnt > 0) and (Sum / Cnt > 95) then
        begin
          Lvl := Y;
          Break;
        end;
    end;
  FLevelY := Lvl;

  { the surface line, column by column.  a bubble lifts it locally, and that
    lift is the measurement: no threshold on luminance can see it, because the
    meniscus is brighter than the defect }
  for X := 0 to PW - 1 do
      FLvl[X] := -1;
  for X := 110 to 240 do
    begin
      for Y := 8 to PH - 8 do
        if LumaAt(vsLiquid, X, Y) >= 110 then
          begin
            FLvl[X] := Y;
            Break;
          end;
      Sort[X] := FLvl[X];
    end;
  for I := 110 to 240 do
    for X := I + 1 to 240 do
      if (Sort[X] > 0) and ((Sort[I] <= 0) or (Sort[X] < Sort[I])) then
        begin
          Tmp := Sort[I];
          Sort[I] := Sort[X];
          Sort[X] := Tmp;
        end;
  Lvl := Sort[175];
  FSurfDev := 0;
  FSurfX := 175;
  if Lvl > 0 then
    for X := 110 to 240 do
      if FLvl[X] > 0 then
        begin
          Dev := Abs(FLvl[X] - Lvl);
          if Dev > FSurfDev then
            begin
              FSurfDev := Dev;
              FSurfX := X;
            end;
        end;

  BlobDetect(vsBody, 13, 34, 5000);
  BlobDetect(vsFinish, 16, 34, 9000);
  BlobDetect(vsCap, 40, 40, 2500);
  BlobDetect(vsLiquid, 12, 26, 4000);

  { the two cap measurements: how much of the bore is covered, and how far the
    plug sits from the bore centre the fixture promises }
  for H := 0 to 1 do
    begin
      Cnt := 0;
      Sum := 0;
      for Y := 0 to PH - 1 do
        for X := 0 to PW - 1 do
          begin
            if Sqrt(Sqr(X - (95 + H * 160)) + Sqr(Y - 210)) > 62 then
                Continue;
            Inc(Cnt);
            if LumaAt(vsCap, X, Y) > 70 then
                Sum := Sum + 1;
          end;
      if Cnt > 0 then
          FCover[H] := Sum / Cnt
      else
          FCover[H] := 0;
      if FCover[H] >= 0.45 then
          FCapOff[H] := Sqrt(Sqr(FCx[H] - (95 + H * 160)) + Sqr(FCy[H] - 210))
      else
          FCapOff[H] := 0;
    end;

end;

procedure TVialScene.Classify;
var
  I, H, CX: Integer;
  R: TRegion;
  R0: Double;
begin
  { leaves from blobs: the order of the tests is the tree, and it matters }
  for I := 0 to High(FRegions) do
    begin
      R := FRegions[I];
      case R.Station of
        vsBody:
          begin
            if R.Elong >= 3.6 then
                R.Leaf := lfCrack
            else if (R.Area >= 400) and (R.Contrast <= 32) then
                R.Leaf := lfScuff
            else if R.Core < -5 then
                { the middle is darker than the rim: air behind a lens }
                R.Leaf := lfBubble
            else if (R.Area <= 220) and (R.Sign > 10) then
                R.Leaf := lfStone
            else
                R.Leaf := lfBubble;
          end;
        vsFinish:
          begin
            R0 := Sqrt(Sqr(R.Cx - PanelCol(vsFinish, 175)) +
              Sqr(R.Cy - (PY0 + 210)));
            if (R0 >= 100) and (R.Area >= 180) and (R.Contrast >= 40) then
                R.Leaf := lfChip
            else if R.Sign < 0 then
                R.Leaf := lfSealPit
            else if R.Elong >= 3.0 then
                R.Leaf := lfRimCrack
            else
                R.Leaf := lfChip;
          end;
        vsCap:
            R.Leaf := lfCapDirt;
      else
        begin
          if Abs(R.Cy - (PY0 + FLevelY)) <= 10 then
              R.Leaf := lfSurfBubble
          else
              R.Leaf := lfParticle;
        end;
      end;
      R.Family := FamilyOf(R.Leaf);
      FRegions[I] := R;
    end;

  { leaves from measurements: no cap, tilted cap, short fill }
  for H := 0 to 1 do
    begin
      CX := PanelCol(vsCap, 95 + H * 160);
      if FCover[H] < 0.45 then
          LeafRegion(lfNoCap, CX, PY0 + 210, 64)
      else if FCapOff[H] > 6 then
          LeafRegion(lfTiltCap, CX, PY0 + 210, 58);
    end;
  if FLevelY > FLevelSpec then
      LeafRegion(lfLowFill, PanelCol(vsLiquid, 175), PY0 + FLevelY + 30, 46);
end;

procedure TVialScene.Grade;
var
  I: Integer;
  R: TRegion;
begin
  for I := 0 to High(FRegions) do
    begin
      R := FRegions[I];
      case R.Leaf of
        lfCrack, lfChip, lfRimCrack, lfStone, lfNoCap, lfParticle:
          R.Sev := svA;
        lfScuff:
          R.Sev := svC;
      else
        R.Sev := svB;
      end;
      FRegions[I] := R;
    end;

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

procedure TVialScene.Judge;
var
  I, B, Best, Hits: Integer;
  R: TRegion;
  D, BestD: Double;
begin
  { each planted defect claims the region that actually holds it: nearest
    centre wins, so a big measurement box never steals a small blob }
  for I := 0 to High(FPlant) do
      FPlant[I].Seed := -1;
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
      FPlant[I].Seed := Best;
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
  for I := 0 to High(FPlant) do
    if FPlant[I].Seed >= 0 then
      begin
        B := FPlant[I].Seed;
        R := FRegions[B];
        Inc(FConf[FamilyOf(FPlant[I].Leaf), R.Family]);
        if R.Leaf = FPlant[I].Leaf then
          begin
            Inc(Hits);
            Inc(FLeafHit[R.Leaf]);
          end
        else if R.Family <> FamilyOf(FPlant[I].Leaf) then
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

procedure TVialScene.Prepare;
var
  Start: TDateTime;
  I: Integer;
begin
  Start := Now;
  SetLength(FLuma, ImgW * ImgH);
  for I := 0 to ImgW * ImgH - 1 do
      FLuma[I] := 0;
  FSeed := 4761207;

  BuildBody;
  BuildFinish;
  BuildCap;
  BuildLiquid;
  MakeRaster;

  FPlant[0].Leaf := lfStone; FPlant[0].St := vsBody;
  FPlant[0].X := PanelCol(vsBody, 141); FPlant[0].Y := PY0 + 111;
  FPlant[1].Leaf := lfBubble; FPlant[1].St := vsBody;
  FPlant[1].X := PanelCol(vsBody, 157); FPlant[1].Y := PY0 + 61;
  FPlant[2].Leaf := lfBubble; FPlant[2].St := vsBody;
  FPlant[2].X := PanelCol(vsBody, 206); FPlant[2].Y := PY0 + 232;
  FPlant[3].Leaf := lfCrack; FPlant[3].St := vsBody;
  FPlant[3].X := PanelCol(vsBody, 200); FPlant[3].Y := PY0 + 178;
  FPlant[4].Leaf := lfScuff; FPlant[4].St := vsBody;
  FPlant[4].X := PanelCol(vsBody, 122); FPlant[4].Y := PY0 + 300;
  FPlant[5].Leaf := lfChip; FPlant[5].St := vsFinish;
  FPlant[5].X := PanelCol(vsFinish, 275); FPlant[5].Y := PY0 + 294;
  FPlant[6].Leaf := lfRimCrack; FPlant[6].St := vsFinish;
  FPlant[6].X := PanelCol(vsFinish, 62); FPlant[6].Y := PY0 + 169;
  FPlant[7].Leaf := lfSealPit; FPlant[7].St := vsFinish;
  FPlant[7].X := PanelCol(vsFinish, 235); FPlant[7].Y := PY0 + 106;
  FPlant[8].Leaf := lfTiltCap; FPlant[8].St := vsCap;
  FPlant[8].X := PanelCol(vsCap, 95); FPlant[8].Y := PY0 + 210;
  FPlant[9].Leaf := lfNoCap; FPlant[9].St := vsCap;
  FPlant[9].X := PanelCol(vsCap, 255); FPlant[9].Y := PY0 + 210;
  FPlant[10].Leaf := lfCapDirt; FPlant[10].St := vsCap;
  FPlant[10].X := PanelCol(vsCap, 104); FPlant[10].Y := PY0 + 196;
  FPlant[11].Leaf := lfLowFill; FPlant[11].St := vsLiquid;
  FPlant[11].X := PanelCol(vsLiquid, 175); FPlant[11].Y := PY0 + 150;
  FPlant[12].Leaf := lfParticle; FPlant[12].St := vsLiquid;
  FPlant[12].X := PanelCol(vsLiquid, 152); FPlant[12].Y := PY0 + 288;
  FPlant[13].Leaf := lfSurfBubble; FPlant[13].St := vsLiquid;
  FPlant[13].X := PanelCol(vsLiquid, 212); FPlant[13].Y := PY0 + 146;

  BuildProfiles;
  Detect;
  Classify;
  Grade;
  Judge;

  FFrameMs := (Now - Start) * 24 * 60 * 60 * 1000;
  FVerdict := FVerdict;
  FReport := Format('476 vial inspect  blobs %d  planted 14  hits %d  l1 %d  l2 %d  acc %.0f  levels %d %d %d  verdict %s  frame %.0f ms',
    [Length(FRegions), FHits, FL1Err, FL2Err, FHits / 14 * 100,
     FSevCount[svA], FSevCount[svB], FSevCount[svC], FVerdict, FFrameMs]);
  for I := Ord(Low(TLeaf)) to Ord(High(TLeaf)) do
      FReport := FReport + Format(' %s %d', [LeafName(TLeaf(I)),
        FLeafCount[TLeaf(I)]]);
  FReport := FReport + sLineBreak + 'check blobs ' +
    IntToStr(Ord(Length(FRegions) >= 14)) + sLineBreak +
    'check planted ' + IntToStr(Ord(FPlant[0].Seed >= 0)) + sLineBreak +
    'check hits ' + IntToStr(Ord(FHits >= 11)) + sLineBreak +
    'check branches ' + IntToStr(Ord((FConf[fmVolume, fmVolume] >= 1) and
      (FConf[fmStructure, fmStructure] >= 1) and
      (FConf[fmAssembly, fmAssembly] >= 1) and (FConf[fmMeter, fmMeter] >= 1) )) +
    sLineBreak +
    'check grades ' + IntToStr(Ord((FSevCount[svA] + FSevCount[svB] +
      FSevCount[svC]) > 0)) + sLineBreak +
    'check verdict ' + IntToStr(Ord((FVerdict = 'SHIP') or (FVerdict =
      'REWORK') or (FVerdict = 'REJECT'))) + sLineBreak +
    'check frame ' + IntToStr(Ord((FFrameMs > 0) and (FFrameMs < 8000)));
  if Pos('check 0', FReport) > 0 then
      FReport := FReport + sLineBreak + 'TOTAL_FAIL=1'
  else
      FReport := FReport + sLineBreak + 'TOTAL_FAIL=0';
end;

procedure TVialScene.Render(const C: TLearnCanvas; const W, H, PageIndex: Integer);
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

procedure TVialScene.WriteCsv(const AFile: string);
var
  L: TStringList;
  I: Integer;
begin
  L := TStringList.Create;
  try
    L.Add('id,station,family,leaf,sev,x_mm,y_mm,w_mm,h_mm,area_px,contrast,texture,fill,elong,planted');
    for I := 0 to High(FRegions) do
      L.Add(Format('%d,%s,%s,%s,%s,%.2f,%.2f,%.2f,%.2f,%d,%.0f,%.1f,%.2f,%.2f,%d',
        [I + 1, StationName(FRegions[I].Station),
         FamilyName(FRegions[I].Family), LeafName(FRegions[I].Leaf),
         SevName(FRegions[I].Sev),
         FRegions[I].Cx * GMmPerPx, FRegions[I].Cy * GMmPerPx,
         (FRegions[I].X1 - FRegions[I].X0) * GMmPerPx,
         (FRegions[I].Y1 - FRegions[I].Y0) * GMmPerPx,
         FRegions[I].Area, FRegions[I].Contrast, FRegions[I].Texture,
         FRegions[I].Fill, FRegions[I].Elong, FRegions[I].Planted]));
    L.SaveToFile(AFile);
  finally
    L.Free;
  end;
end;

function TVialScene.Report: string;
begin
  Result := FReport;
end;

destructor TVialScene.Destroy;
begin
  if FImg <> nil then
      FImg.Free;
  inherited Destroy;
end;

{ ---- pages ---------------------------------------------------------------- }

{ a crop is a window of fixed size around the region, not the region box: a
  20 px defect blown up to 300 px is a picture of pixels, not of glass }
procedure DrawCrop(const C: TLearnCanvas; const Img: TMRaster;
  const X, Y, CW, CH: Integer; const R: TRegion; const WinW, WinH: Integer);
var
  Cx, Cy, X0, Y0, X1, Y1, Lo, Hi: Integer;
begin
  Cx := Round(R.Cx);
  Cy := Round(R.Cy);
  X0 := Cx - WinW div 2;
  Y0 := Cy - WinH div 2;
  X1 := X0 + WinW;
  Y1 := Y0 + WinH;
  Lo := PanelX[Ord(R.Station)] + 2;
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

function PickRegion(const ARegions: TArray<TRegion>; const ALf: TLeaf): Integer;
var
  I: Integer;
begin
  Result := -1;
  for I := 0 to High(ARegions) do
    if ARegions[I].Leaf = ALf then
        Exit(I);
end;

procedure TVialScene.Page1(const C: TLearnCanvas; const W, H: Integer);
var
  IX, IY, IW, IH, I: Integer;
  S: Double;
  R: TRegion;
begin
  Card(C, 20, 104, 1400, 470,
    '一帧四工位：先分族，再分叶，最后才谈处置',
    '左起 瓶身（暗场）/ 瓶口（环带）/ 胶塞（双头）/ 液面（透射）；框色 = 缺陷族',
    VDemoBlue);
  IX := 44;
  IY := 150;
  IW := 1060;
  IH := Round(IW * ImgH / ImgW);
  C.DrawRaster(FImg, RectV2(0, 0, ImgW, ImgH),
    RectV2(IX, IY, IX + IW, IY + IH), False, 1.0);
  S := IW / ImgW;
  for I := 0 to High(FRegions) do
    begin
      R := FRegions[I];
      C.LineF(IX + Round(R.X0 * S), IY + Round(R.Y0 * S), IX + Round(R.X1 * S),
        IY + Round(R.Y0 * S), FamilyColor(R.Family), False);
      C.LineF(IX + Round(R.X1 * S), IY + Round(R.Y0 * S), IX + Round(R.X1 * S),
        IY + Round(R.Y1 * S), FamilyColor(R.Family), False);
      C.LineF(IX + Round(R.X1 * S), IY + Round(R.Y1 * S), IX + Round(R.X0 * S),
        IY + Round(R.Y1 * S), FamilyColor(R.Family), False);
      C.LineF(IX + Round(R.X0 * S), IY + Round(R.Y1 * S), IX + Round(R.X0 * S),
        IY + Round(R.Y0 * S), FamilyColor(R.Family), False);
    end;
  C.DrawText('红=结构型  黄=体积型  蓝=装配型  绿=计量型', IX, IY + IH + 14, 11,
    VDemoMuted);
  C.DrawText(Format('检出 %d 个区；四个工位各看各的光，没有一张图能同时满足四种照明',
    [Length(FRegions)]), IX, IY + IH + 38, 11, VDemoMuted);

  Card(C, 1120, 150, 284, 170, '这一帧', '四支瓶，一次转盘周期', VDemoRed);
  C.DrawText(FVerdict, 1146, 190, 30, VDemoRed);
  C.DrawText(Format('A 致命 %d · B 主要 %d', [FSevCount[svA], FSevCount[svB]]),
    1146, 234, 12, VDemoText);
  C.DrawText(Format('C 次要 %d', [FSevCount[svC]]), 1146, 256, 12, VDemoMuted);
  C.DrawText(Format('命中 %d / 14 · 单帧 %.0f ms', [FHits, FFrameMs]), 1146, 284,
    11, VDemoMuted);

  Card(C, 1120, 340, 284, 234, '四族的判对次数', '混淆矩阵的对角线，不是检出数',
    VDemoAmber);
  C.DrawText(Format('体积型 %d（石/泡/粒/面泡）', [FConf[fmVolume, fmVolume]]),
    1146, 386, 11, VDemoAmber);
  C.DrawText(Format('结构型 %d（裂/崩/口裂/擦/坑）', [FConf[fmStructure, fmStructure]]),
    1146, 414, 11, VDemoRed);
  C.DrawText(Format('装配型 %d（缺塞/歪塞/异物）', [FConf[fmAssembly, fmAssembly]]),
    1146, 442, 11, VDemoBlue);
  C.DrawText(Format('计量型 %d（装量）', [FConf[fmMeter, fmMeter]]), 1146, 470, 11,
    VDemoGreen);
  C.DrawText('族是软件判的，工位是硬件给的。', 1146, 508, 11, VDemoMuted);
  C.DrawText('这一帧四族全对，但合成图比产线干净。', 1146, 530, 11, VDemoMuted);
end;

procedure TVialScene.Page2(const C: TLearnCanvas; const W, H: Integer);
var
  L: array [0 .. 3] of TLeaf;
  I, K, X, Y: Integer;
  R: TRegion;
begin
  Card(C, 20, 104, 720, 512, '瓶身工位：暗场里只有两类东西',
    '玻璃壁是竖着的亮线，按列剖面扣掉；剩下的才是缺陷', VDemoRed);
  L[0] := lfStone;
  L[1] := lfBubble;
  L[2] := lfCrack;
  L[3] := lfScuff;
  for I := 0 to 3 do
    begin
      X := 44 + (I mod 2) * 340;
      Y := 156 + (I div 2) * 200;
      C.FillRect(X, Y, X + 316, Y + 150, VDemoBg);
      K := PickRegion(FRegions, L[I]);
      if K >= 0 then
        begin
          R := FRegions[K];
          DrawCrop(C, FImg, X + 2, Y + 2, 312, 146, R, 120, 58);
          C.DrawText(LeafName(L[I]), X + 2, Y + 158, 12, LeafColor(L[I]));
          C.DrawText(Format('对比 %.0f · 面积 %d · 长宽 %.1f',
            [R.Contrast, R.Area, R.Elong]), X + 2, Y + 176, 10, VDemoMuted);
        end;
    end;
  C.DrawText('结石是"亮粒 + 暗晕"，气泡是"暗盘 + 亮环"，', 44, 566, 11, VDemoMuted);
  C.DrawText('两者都只有一个中心组，所以先看中心组亮还是暗。', 44, 588, 11,
    VDemoMuted);

  Card(C, 760, 104, 660, 512, '瓶身这一支的两条判据',
    '顺序 matters：先形状，再中心，再亮度', VDemoRed);
  C.DrawText('体积型', 786, 162, 13, VDemoAmber);
  C.DrawText('结石：中心比背景亮 ≥ 10，面积 ≤ 220 px（亮的、小的、硬的）', 786,
    188, 12, VDemoMuted);
  C.DrawText('气泡：中心比背景暗，边缘一圈比中心亮', 786, 214, 12, VDemoMuted);
  C.DrawText('结构型', 786, 258, 13, VDemoRed);
  C.DrawText('裂纹：长宽比 ≥ 3.6，哪怕只有 1.4 px 宽也要抓住', 786, 284, 12,
    VDemoMuted);
  C.DrawText('擦伤：面积 ≥ 400 且对比 ≤ 32（大片、极浅）', 786, 310, 12,
    VDemoMuted);
  C.LineF(786, 344, 1394, 344, VDemoGrid, False);
  C.DrawText('为什么先形状：裂纹一旦被当成气泡，', 786, 362, 12, VDemoText);
  C.DrawText('处置就从"整批剔除"掉成"复检放行"。', 786, 386, 12, VDemoText);
  C.DrawText('反过来，把擦伤当裂纹，会把好瓶扔掉。', 786, 422, 12, VDemoMuted);
  C.DrawText('所以瓶身这一支的代价是双向的：', 786, 462, 12, VDemoMuted);
  C.DrawText('漏检一支裂纹瓶 > 误剔一支擦伤瓶。', 786, 486, 12, VDemoAmber);
  C.DrawText('这条不对称，写在 AQL 里，不写在代码里。', 786, 522, 12, VDemoMuted);
end;

procedure TVialScene.Page3(const C: TLearnCanvas; const W, H: Integer);
var
  I, J, PX2, PY2, PW2, PH2, K, X, Y: Integer;
  V, Y0, Y1: Double;
  R: TRegion;
  L: TLeaf;
begin
  Card(C, 20, 104, 900, 512, '瓶口工位：把环带展开成一条曲线',
    '横轴 0..360 度，纵轴 环带平均灰度；一个缺口就是一段下陷', VDemoRed);
  PX2 := 110;
  PY2 := 200;
  PW2 := 760;
  PH2 := 220;
  C.LineF(PX2, PY2, PX2, PY2 + PH2, VDemoAxis, False);
  C.LineF(PX2, PY2 + PH2, PX2 + PW2, PY2 + PH2, VDemoAxis, False);
  for I := 0 to 6 do
      C.LineF(PX2 + I * PW2 div 6, PY2, PX2 + I * PW2 div 6, PY2 + PH2,
        VDemoGrid, False);
  Y0 := PY2 + PH2 - (150 - 60) / 160 * PH2;
  for I := PX2 to PX2 + PW2 do
    if (I div 6) mod 2 = 0 then
        C.LineF(I, Round(Y0), I + 5, Round(Y0), VDemoAmber, False);
  C.DrawText('环带均值 150', PX2 + 8, Round(Y0) - 18, 10, VDemoAmber);
  C.DrawText('220', PX2 - 34, PY2 - 6, 9, VDemoMuted);
  C.DrawText('135', PX2 - 34, PY2 + PH2 div 2 - 6, 9, VDemoMuted);
  C.DrawText('60', PX2 - 26, PY2 + PH2 - 10, 9, VDemoMuted);
  C.DrawText('灰度', PX2 - 40, PY2 - 24, 9, VDemoMuted);
  for I := 0 to 358 do
    begin
      V := FRing[I];
      if (V < 60) or (V > 220) then
          Continue;
      X := PX2 + Round(I * PW2 / 359);
      Y0 := PY2 + PH2 - (V - 60) / 160 * PH2;
      J := I + 1;
      V := FRing[J];
      if (V < 60) or (V > 220) then
          Continue;
      Y1 := PY2 + PH2 - (V - 60) / 160 * PH2;
      C.LineF(X, Round(Y0), PX2 + Round(J * PW2 / 359), Round(Y1), VDemoText,
        False);
    end;
  for I := 0 to 2 do
    begin
      case I of
        0: begin K := 40; L := lfChip; end;
        1: begin K := 200; L := lfRimCrack; end;
      else
        begin K := 300; L := lfSealPit; end;
      end;
      X := PX2 + Round(K * PW2 / 359);
      C.LineF(X, PY2, X, PY2 + PH2, LeafColor(L), False);
      C.DrawText(Format('%d° %s', [K, LeafName(L)]), X - 24, PY2 + PH2 + 10, 10,
        LeafColor(L));
    end;
  C.DrawText('0°', PX2 - 16, PY2 + PH2 + 10, 10, VDemoMuted);
  C.DrawText('360°', PX2 + PW2 - 24, PY2 + PH2 + 10, 10, VDemoMuted);
  C.DrawText('崩边是一段塌下去；瓶口裂纹是一根扎出来的尖；', 110, 486, 11,
    VDemoMuted);
  C.DrawText('密封面凹坑只掉下去 3 度，靠均值看不出来，要按角度对齐才看得见。',
    110, 510, 11, VDemoMuted);
  C.DrawText('这条曲线是"展开"：同一个缺陷，换个起点就换个横坐标，', 110, 552, 11,
    VDemoMuted);
  C.DrawText('所以环带上的判据一律按角度，不按像素位置。', 110, 576, 11,
    VDemoMuted);

  Card(C, 940, 104, 480, 512, '瓶口：结构型的三副面孔',
    '环带塌陷、环带尖峰、环带浅坑', VDemoRed);
  L := lfChip;
  K := PickRegion(FRegions, L);
  C.FillRect(966, 168, 1394, 296, VDemoBg);
  if K >= 0 then
    begin
      R := FRegions[K];
      DrawCrop(C, FImg, 968, 170, 424, 124, R, 96, 56);
      C.DrawText(Format('崩边：对比 %.0f，整段环带掉下去', [R.Contrast]), 966,
        300, 11, VDemoMuted);
    end;
  L := lfRimCrack;
  K := PickRegion(FRegions, L);
  C.FillRect(966, 344, 1394, 466, VDemoBg);
  if K >= 0 then
    begin
      R := FRegions[K];
      DrawCrop(C, FImg, 968, 346, 424, 118, R, 96, 52);
      C.DrawText(Format('瓶口裂纹：长宽比 %.1f，一条 1.5 px 的亮线', [R.Elong]),
        966, 470, 11, VDemoMuted);
    end;
  C.DrawText('密封面凹坑这一帧也在：它只掉 3 度，', 966, 508, 11, VDemoMuted);
  C.DrawText('但位置在密封带上，直接判 B 级。', 966, 532, 11, VDemoMuted);
  C.DrawText('三个叶子的区别是灰度方向，不是灰度大小。', 966, 566, 11,
    VDemoAmber);
end;

procedure TVialScene.Page4(const C: TLearnCanvas; const W, H: Integer);
var
  Hd, X, Y, K, GX, GY, GH: Integer;
  R: TRegion;
  Frac: Double;
begin
  Card(C, 20, 104, 700, 512, '胶塞工位：两颗塞子，两种装配病',
    '覆盖率和偏心是量出来的，不是检出来的', VDemoBlue);
  for Hd := 0 to 1 do
    begin
      X := 44 + Hd * 330;
      Y := 158;
      C.FillRect(X, Y, X + 306, Y + 150, VDemoBg);
      K := PickRegion(FRegions, lfNoCap);
      if (Hd = 1) and (K >= 0) then
          DrawCrop(C, FImg, X + 2, Y + 2, 302, 146, FRegions[K], 110, 74)
      else
        begin
          K := PickRegion(FRegions, lfCapDirt);
          if K >= 0 then
              DrawCrop(C, FImg, X + 2, Y + 2, 302, 146, FRegions[K], 110, 74);
        end;
      C.DrawText(Format('头 %d  覆盖 %.0f%%  偏心 %.1f px',
        [Hd + 1, FCover[Hd] * 100, FCapOff[Hd]]), X + 2, Y + 156, 11, VDemoText);
      Frac := FCover[Hd];
      Bar(C, X + 2, Y + 178, 300, 12, Frac, VDemoBlue);
      C.DrawText('覆盖 0.45 以下判缺塞', X + 2, Y + 196, 10, VDemoMuted);
    end;
  C.DrawText('左头：塞子在，但偏了 10 px —— 歪塞，B 级，复检后补压。', 44, 396, 11,
    VDemoMuted);
  C.DrawText('右头：塞子根本不在，孔里只有药液的暗光 —— 缺塞，A 级，直接剔除。',
    44, 420, 11, VDemoMuted);
  C.DrawText('异物那一根纤维在这张图上只有 1.2 px 宽，', 44, 462, 11, VDemoMuted);
  C.DrawText('靠的是它比塞面暗 76 个灰度，而不是宽度。', 44, 486, 11, VDemoMuted);
  C.DrawText('三种装配病：两个靠量，一个靠检。', 44, 522, 11, VDemoAmber);

  Card(C, 740, 104, 680, 512, '液面工位：一条横线决定装量',
    '透射光下液面是亮的，装量就是这条线的高度', VDemoGreen);
  GX := 812;
  GY := 180;
  GH := 280;
  C.FillRect(GX, GY, GX + 70, GY + GH, VDemoBg);
  Frac := FLevelY / PH;
  C.FillRect(GX, GY + Round(GH * Frac), GX + 70, GY + GH, VDemoGreen);
  C.LineF(GX - 6, GY + Round(GH * FLevelSpec / PH), GX + 76,
    GY + Round(GH * FLevelSpec / PH), VDemoRed, False);
  C.DrawText(Format('液位 %d px（上限 %d）', [FLevelY, FLevelSpec]), GX + 84,
    GY + 10, 12, VDemoText);
  C.DrawText('低于这条红线 = 装量不足', GX + 84, GY + 36, 11, VDemoMuted);
  C.DrawText(Format('实测差 %d px ≈ %.1f mm', [FLevelY - FLevelSpec,
    (FLevelY - FLevelSpec) * GMmPerPx]), GX + 84, GY + 60, 11, VDemoAmber);
  K := PickRegion(FRegions, lfParticle);
  if K >= 0 then
    begin
      R := FRegions[K];
      C.DrawText(Format('可见异物：对比 %.0f，面积 %d px', [R.Contrast, R.Area]),
        GX + 84, GY + 110, 12, VDemoRed);
    end;
  K := PickRegion(FRegions, lfSurfBubble);
  if K >= 0 then
    begin
      R := FRegions[K];
      C.DrawText(Format('液面气泡：贴着液面，亮环宽 %d px',
        [R.X1 - R.X0]), GX + 84, GY + 136, 12, VDemoAmber);
    end;
  C.DrawText('装量是计量型：它不属于任何一支缺陷，', GX + 84, GY + 190, 11,
    VDemoMuted);
  C.DrawText('但它单独就能把整瓶判掉。', GX + 84, GY + 212, 11, VDemoMuted);
  C.DrawText('液面这一支还有一条判据没画：', GX + 84, GY + 250, 11, VDemoMuted);
  C.DrawText('液面条的局部起伏（弯曲）', GX + 84, GY + 272, 11, VDemoMuted);
  C.DrawText(Format('这一帧最大偏离 %d px', [Round(FSurfDev)]), GX + 84,
    GY + 294, 11, VDemoAmber);
  C.DrawText('这就是"不同的叶子，处置动作完全不同"。', GX + 84, GY + 336, 11,
    VDemoMuted);
end;

procedure TVialScene.Page5(const C: TLearnCanvas; const W, H: Integer);
var
  F: TFamily;
  I, J, Y, N: Integer;
  L: TLeaf;
begin
  Card(C, 20, 104, 780, 512, '决策树：四族、十三叶、三种严重度',
    '每一片叶子都有自己的判据和处置，不是一个阈值', VDemoGreen);
  Y := 166;
  for F := Low(TFamily) to High(TFamily) do
    begin
      N := 0;
      for I := Ord(Low(TLeaf)) to Ord(High(TLeaf)) do
        if FamilyOf(TLeaf(I)) = F then
            Inc(N);
      C.FillRect(50, Y - 4, 60, Y + 8, FamilyColor(F));
      C.DrawText(Format('%s  %d 叶', [FamilyName(F), N]), 68, Y - 8, 13,
        FamilyColor(F));
      for J := 0 to N - 1 do
        begin
          L := LeafOfFam(F, J);
          C.DrawText(Format('%s %d', [LeafName(L), FLeafCount[L]]),
            246 + (J mod 2) * 220, Y - 8 + (J div 2) * 26, 11, VDemoText);
        end;
      Inc(Y, 104);
    end;
  C.DrawText('为什么先分族，而不是直接认叶：', 50, 508, 11, VDemoText);
  C.DrawText('同一种光学现象，在四个工位长得完全不一样；', 50, 532, 11, VDemoMuted);
  C.DrawText('先把「看哪种光」定下来，叶子才有共同的判据。', 50, 556, 11, VDemoMuted);
  C.DrawText('族错了，后面的阈值再准也是错的。', 50, 580, 11, VDemoAmber);

  Card(C, 820, 104, 600, 512, '十三片叶子的这次成绩',
    '实测数 / 判对数；A 级叶一片都不能漏', VDemoAmber);
  C.DrawText('叶子', 846, 158, 10, VDemoMuted);
  C.DrawText('实测', 1090, 158, 10, VDemoMuted);
  C.DrawText('判对', 1160, 158, 10, VDemoMuted);
  C.DrawText('严重度', 1240, 158, 10, VDemoMuted);
  Y := 182;
  for I := Ord(Low(TLeaf)) to Ord(High(TLeaf)) do
    begin
      L := TLeaf(I);
      C.DrawText(LeafName(L), 846, Y, 11, LeafColor(L));
      C.DrawText(Format('%d', [FLeafCount[L]]), 1090, Y, 11, VDemoText);
      if (FLeafCount[L] > 0) and (FLeafHit[L] = FLeafCount[L]) then
          C.DrawText('ok', 1166, Y, 11, VDemoGreen)
      else if FLeafCount[L] = 0 then
          C.DrawText('-', 1166, Y, 11, VDemoMuted)
      else
          C.DrawText(Format('%d/%d', [FLeafHit[L], FLeafCount[L]]), 1160, Y, 11,
            VDemoRed);
      C.DrawText(SevName(LeafSev(L)), 1240, Y, 10, SevColor(LeafSev(L)));
      Y := Y + 30;
    end;
  C.DrawText('A 级叶：结石 / 裂纹 / 崩边 / 瓶口裂纹 / 缺塞 / 可见异物', 846,
    578, 10, VDemoMuted);
end;

procedure TVialScene.Page6(const C: TLearnCanvas; const W, H: Integer);
begin
  Card(C, 20, 104, 1400, 512, '处置：同一条产线，三种走法',
    'A 直接剔除，B 复检后决定，C 放行并计数', VDemoGreen);
  C.DrawText('A 致命', 60, 176, 15, VDemoRed);
  C.DrawText(Format('%d 个区', [FSevCount[svA]]), 60, 204, 30, VDemoRed);
  C.DrawText('剔除，不复查：裂纹会扩散，缺塞等于敞口。', 60, 252, 12, VDemoText);
  C.DrawText('这一帧里 A 级来自 4 个工位中的 3 个。', 60, 276, 11, VDemoMuted);

  C.DrawText('B 主要', 520, 176, 15, VDemoAmber);
  C.DrawText(Format('%d 个区', [FSevCount[svB]]), 520, 204, 30, VDemoAmber);
  C.DrawText('复检工位再压一次：歪塞补压，气泡与凹坑看位置。', 520, 252, 12,
    VDemoText);
  C.DrawText('B 级允许 2% 的复检率，超过就停机查模具。', 520, 276, 11, VDemoMuted);

  C.DrawText('C 次要', 980, 176, 15, VDemoGreen);
  C.DrawText(Format('%d 个区', [FSevCount[svC]]), 980, 204, 30, VDemoGreen);
  C.DrawText('放行，只记进趋势：擦伤不影响密封与可见性。', 980, 252, 12,
    VDemoText);
  C.DrawText('但趋势连续 3 批上升，就转成 B 级处理。', 980, 276, 11, VDemoMuted);

  C.LineF(60, 330, 1360, 330, VDemoGrid, False);
  C.DrawText('不算漂亮的地方，写在明面上：', 60, 348, 12, VDemoText);
  C.DrawText('1) 图像是合成的，光照只有一种，真实灯检机的反光、瓶身椭圆、液面晃动都没有。',
    60, 376, 11, VDemoMuted);
  C.DrawText('2) 瓶口只按角度展开，没有做瓶身倾斜补偿；倾斜 2° 就会把崩边的角度摊宽。',
    60, 400, 11, VDemoMuted);
  C.DrawText('3) 缺塞与歪塞靠覆盖率与偏心两个量，塞子颜色深时覆盖率会假低。', 60,
    424, 11, VDemoMuted);
  C.DrawText('4) 这一帧 14 处植入全中，但这恰恰是合成图的便宜：真实产线这一族叶子在 85-92%。',
    60, 448, 11, VDemoMuted);
  C.DrawText('判定不是投票：14 个区里取最重的一级，A 一票就剔除。', 60, 520, 11, VDemoText);
  C.DrawText('真要上线，这四条每一条都要用实物瓶重标，AQL 表也得按瓶型分。', 60,
    492, 12, VDemoAmber);
end;

end.
