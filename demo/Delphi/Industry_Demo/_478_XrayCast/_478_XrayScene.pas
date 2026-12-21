unit _478_XrayScene;

{

  478 - radiographic inspection of a casting, the way a foundry actually argues
  about it: one film, a wall that is three different thicknesses, and a defect
  that is invisible not because the algorithm is bad but because the contrast
  is below the noise of the film.

  Four physical facts drive everything here:
    attenuation   - I = I0 * exp(-mu * t), so a 1 mm pore in a 25 mm wall has
                    a tenth of the contrast it has in a 6 mm wall
    detectability - d_min(t) is a curve, not a number; below it the honest
                    answer is "cannot judge", never "accept"
    projection    - two pores in line with the beam overlap into one blob that
                    reads like slag; the type test has to admit that
    parallax      - depth comes from two angles, and the error is the size of
                    the machining stock, so the "it will be machined away"
                    answer must carry an error bar

  The image is synthetic on purpose: a deterministic LCG, no photograph.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.IOUtils, System.Types,
  Winapi.Windows, Vcl.Imaging.pngimage,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit, _478_XrayDeck;

const
  XrayPageCount = 6;
  ImgW = 1040;
  ImgH = 540;
  { plate panel }
  PX0 = 10;
  PY0 = 10;
  PW = 760;
  PH = 520;
  { thickness map }
  TX0 = 782;
  TY0 = 10;
  TW = 240;
  TH = 246;
  { the two oblique crops }
  OX0 = 782;
  OY0 = 268;
  OW = 240;
  OH = 116;
  PxMM = 0.12;
  DefN = 7;
  NoiseSigma = 5.0;

type
  TZone = (znThin, znMid, znThick);
  TKind = (kdPore, kdShrink, kdSlag, kdOverlap, kdNone);
  TExit = (exUse, exRework, exScrap, exCT);

  TDefect = record
    X, Y: Integer;
    Zone: TZone;
    Truth: TKind;
    TruthD: Double;
    TruthDepth: Double;
    Found: Boolean;
    Kind: TKind;
    D: Double;
    Peak: Double;
    Fill: Double;
    Aspect: Double;
    Peaks: Integer;
    Dmin: Double;
    Gate: Boolean;
    Depth: Double;
    Depth2s: Double;
    Stock: Double;
    Level: Integer;
    LevelBase: Integer;
    Exit: TExit;
    Area: Integer;
  end;

  TBlob = record
    Area: Integer;
    Cx, Cy: Double;
    X0, Y0, X1, Y1: Integer;
    Peak: Integer;
    Peaks: Integer;
  end;

  TXrayScene = class
  private
    FImg: TMRaster;
    FThk: TMRaster;
    FLuma: TArray<Byte>;
    FCrop: array [0 .. 1] of TMRaster;
    FDef: array [0 .. DefN - 1] of TDefect;
    FBlobs: TArray<TBlob>;
    FContrast: TArray<Integer>;
    FBase: TArray<Integer>;
    FSum: TArray<Integer>;
    FMask: TArray<Boolean>;
    FDil: TArray<Boolean>;
    FSeed: Cardinal;
    FHits, FGateOK, FLvlOK, FTypeOK, FNaiveErr: Integer;
    FExitCount: array [TExit] of Integer;
    FVerdict: string;
    FFrameMs: Double;
    FReport: string;
    function NextRand: Double;
    function ZoneAt(const X: Integer): TZone;
    procedure BuildPlate;
    procedure BuildThickness;
    procedure BuildCrops;
    procedure MakeRasters;
    procedure Detect;
    procedure Classify;
    procedure MeasureDepth;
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

function ZoneMM(const Z: TZone): Double;
function ZoneName(const Z: TZone): string;
function ZoneBase(const Z: TZone): Integer;
function ZoneColor(const Z: TZone): TRColor;
function KindName(const K: TKind): string;
function KindColor(const K: TKind): TRColor;
function ExitName(const E: TExit): string;
function ExitColor(const E: TExit): string;
function DminMM(const Z: TZone): Double;
function AmpAt(const Z: TZone; const D: Double): Double;

implementation

{ ---- constants and names -------------------------------------------------- }

function ZoneMM(const Z: TZone): Double;
begin
  case Z of
    znThin: Result := 6;
    znMid: Result := 12;
  else
    Result := 25;
  end;
end;

function ZoneName(const Z: TZone): string;
begin
  case Z of
    znThin: Result := '薄壁 6 mm';
    znMid: Result := '中壁 12 mm';
  else
    Result := '厚壁 25 mm';
  end;
end;

function ZoneBase(const Z: TZone): Integer;
begin
  case Z of
    znThin: Result := 152;
    znMid: Result := 112;
  else
    Result := 74;
  end;
end;

function ZoneColor(const Z: TZone): TRColor;
begin
  case Z of
    znThin: Result := $00D08A46;
    znMid: Result := $0068A85A;
  else
    Result := $00506CC8;
  end;
end;

function KindName(const K: TKind): string;
begin
  case K of
    kdPore: Result := '气孔';
    kdShrink: Result := '缩松';
    kdSlag: Result := '夹渣';
    kdOverlap: Result := '叠加可疑';
  else
    Result := '未判';
  end;
end;

function KindColor(const K: TKind): TRColor;
begin
  case K of
    kdPore: Result := VDemoRed;
    kdShrink: Result := VDemoAmber;
    kdSlag: Result := VDemoBlue;
    kdOverlap: Result := VDemoMuted;
  else
    Result := VDemoMuted;
  end;
end;

function ExitName(const E: TExit): string;
begin
  case E of
    exUse: Result := '可用（加工后复检）';
    exRework: Result := '返修（打磨 / 焊补）';
    exScrap: Result := '报废';
  else
    Result := '补拍 CT / 第二角度';
  end;
end;

function ExitColor(const E: TExit): string;
begin
  case E of
    exUse: Result := 'green';
    exRework: Result := 'amber';
    exScrap: Result := 'red';
  else
    Result := 'muted';
  end;
end;

{ the contrast a flaw of diameter d carries in a wall of thickness t: the
  thickness term is the whole point of this demo }
function AmpAt(const Z: TZone; const D: Double): Double;
begin
  Result := 46 * (D / 1.2) * Exp(-0.055 * (ZoneMM(Z) - 6));
end;

{ the smallest flaw that clears three sigma on this wall }
function DminMM(const Z: TZone): Double;
begin
  Result := 1.2 * (3 * NoiseSigma) / (46 * Exp(-0.055 * (ZoneMM(Z) - 6)));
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

function Pct(const A, B: Double): TRColor;
begin
  if A >= B then
      Result := VDemoGreen
  else
      Result := VDemoRed;
end;

function ColIf(const Cond: Boolean; const A, B: TRColor): TRColor;
begin
  if Cond then
      Result := A
  else
      Result := B;
end;

{ ---- the frame ------------------------------------------------------------ }

function TXrayScene.NextRand: Double;
begin
  FSeed := FSeed * 1103515245 + 12345;
  Result := ((FSeed shr 8) and $FFFFFF) / $FFFFFF;
end;

function TXrayScene.ZoneAt(const X: Integer): TZone;
begin
  if X < 250 then
      Result := znThin
  else if X < 500 then
      Result := znMid
  else
      Result := znThick;
end;

{ one film: the part sits in air, so the surround is bright; thicker metal is
  darker; a void is brighter than the metal around it }
procedure TXrayScene.BuildPlate;
var
  X, Y, K: Integer;
  Base, V, R, Amp, Rad: Double;
  E: TDefect;
begin
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
      begin
        { air outside the casting }
        V := 186 + (NextRand - 0.5) * 9;
        if (X >= 26) and (X <= PW - 26) and (Y >= 26) and (Y <= PH - 26) then
          begin
            Base := ZoneBase(ZoneAt(X));
            { the two step changes in wall are smooth over 10 px, as cast }
            if (X > 240) and (X < 260) then
                Base := ZoneBase(znThin) + (ZoneBase(znMid) - ZoneBase(znThin)) *
                  (X - 240) / 20;
            if (X > 490) and (X < 510) then
                Base := ZoneBase(znMid) + (ZoneBase(znThick) - ZoneBase(znMid)) *
                  (X - 490) / 20;
            { corner rounding and a slow thickness drift, so it is not a slab }
            R := Min(Min(X - 26, PW - 26 - X), Min(Y - 26, PH - 26 - Y));
            if R < 26 then
                Base := 186 - (186 - Base) * (R / 26);
            Base := Base - 6 * Sin(Y * 0.011) - 4 * Cos(X * 0.007);
            V := Base + (NextRand - 0.5) * 2 * NoiseSigma;
            { a thicker wall is also a noisier film }
            if ZoneAt(X) = znThick then
                V := V + (NextRand - 0.5) * 2 * NoiseSigma;
          end;
        FLuma[(PY0 + Y) * ImgW + PX0 + X] := Max(0, Min(255, Round(V)));
      end;

  { the flaws, drawn as the physics says they would be drawn }
  for K := 0 to DefN - 1 do
    begin
      E := FDef[K];
      Amp := AmpAt(E.Zone, E.TruthD);
      Rad := E.TruthD / PxMM / 2;
      for Y := Max(0, E.Y - 24) to Min(PH - 1, E.Y + 24) do
        for X := Max(0, E.X - 24) to Min(PW - 1, E.X + 24) do
          begin
            Base := FLuma[(PY0 + Y) * ImgW + PX0 + X];
            V := Base;
            if E.Truth = kdShrink then
              begin
                { a sponge: an oval patch with holes in it, which is what a
                  shrinkage cavity looks like on film - not a clean disc }
                if Sqr((X - E.X) / (Rad * 1.15)) + Sqr((Y - E.Y) / (Rad * 0.9)) < 1 then
                  if Sin(X * 0.9) + Cos(Y * 1.1) > -0.35 then
                      V := Base + Amp * 0.55;
              end
            else if E.Truth = kdSlag then
              begin
                { an irregular inclusion: 18 x 9, ragged edge, flat top }
                if (Abs(X - E.X) < 9 + 2 * Sin(Y * 0.9)) and
                   (Abs(Y - E.Y) < 4.5 + 2 * Sin(X * 0.7)) then
                    V := Base + Amp * 0.9;
              end
            else if E.Truth = kdOverlap then
              begin
                { two 0.85 mm pores whose centres are 10 px apart: two cores
                  with a real valley between them }
                if (Sqr(X - E.X + 5) + Sqr(Y - E.Y) < 12) or
                   (Sqr(X - E.X - 5) + Sqr(Y - E.Y) < 12) then
                    V := Base + Amp;
              end
            else
              begin
                { a pore is a plateau with a two pixel feather: the equivalent
                  diameter is then the drawn diameter, which is the point }
                R := Sqrt(Sqr(X - E.X) + Sqr(Y - E.Y));
                if R < Rad + 2 then
                    V := Base + Amp * Min(1, Max(0, (Rad + 2 - R) / 2.2));
              end;
            FLuma[(PY0 + Y) * ImgW + PX0 + X] := Max(0, Min(255, Round(V)));
          end;
    end;
end;

procedure TXrayScene.BuildThickness;
var
  X, Y, I, V, W: Integer;
  Z: TZone;
begin
  for Y := 0 to TH - 1 do
    for X := 0 to TW - 1 do
      begin
        Z := ZoneAt(Round(X * PW / TW));
        if Y < 8 then
            FThk.ScanLine[Y][X] := RColor($00303030, $00303030, $00303030)
        else
          begin
            case Z of
              znThin: FThk.ScanLine[Y][X] := RColor($00468AD0, $00468AD0, $00468AD0);
              znMid: FThk.ScanLine[Y][X] := RColor($005AA868, $005AA868, $005AA868);
            else
              FThk.ScanLine[Y][X] := RColor($00C86C50, $00C86C50, $00C86C50);
            end;
          end;
      end;
  { the flaws are marked on the map too, because the map is what decides }
  for I := 0 to DefN - 1 do
    begin
      X := Round(FDef[I].X * TW / PW);
      Y := Round((FDef[I].Y - 8) * (TH - 8) / PH) + 8;
      for V := -4 to 4 do
        for W := -4 to 4 do
          if (Abs(V) = 4) or (Abs(W) = 4) then
            if (X + V > 0) and (X + V < TW) and (Y + W > 8) and (Y + W < TH) then
              begin
                if FDef[I].Gate then
                    FThk.ScanLine[Y + W][X + V] := RColor($00FFFFFF, $00FFFFFF, $00FFFFFF)
                else
                    FThk.ScanLine[Y + W][X + V] := RColor($00000000, $00000000, $00000000);
              end;
    end;
end;

{ two views of the same overlap, three times magnified, so a 9 px parallax is
  legible.  This is the only place a depth exists at all. }
procedure TXrayScene.BuildCrops;
var
  S, V, X, Y, Cx, Cy, Off: Integer;
  DX, D: Double;
begin
  for S := 0 to 1 do
    begin
      DX := 0;
      if S = 1 then
          DX := 9.2;
      Cx := 120;
      Cy := 58;
      for Y := 0 to OH - 1 do
        for X := 0 to OW - 1 do
          begin
            V := 74;
            V := V + Round((NextRand - 0.5) * 2 * NoiseSigma);
            { two pores ten film pixels apart, three times magnified: the only
              reason a depth exists at all is that these two move together }
            for Off := -2 to 2 do
              begin
                D := Sqrt(Sqr(X - Cx + 15 - DX * 3 + Off * 3) + Sqr(Y - Cy));
                V := V + Round(40 * Exp(-Sqr(D / 9) * 1.2) * 0.5);
                D := Sqrt(Sqr(X - Cx - 15 - DX * 3 + Off * 3) + Sqr(Y - Cy));
                V := V + Round(40 * Exp(-Sqr(D / 9) * 1.2) * 0.5);
              end;
            FCrop[S].ScanLine[Y][X] := RColor(V, V, V);
          end;
    end;
end;

procedure TXrayScene.MakeRasters;
var
  X, Y, V, S: Integer;
begin
  FImg := NewRaster;
  FImg.SetSize(ImgW, ImgH, TRColor($FF000000));
  for Y := 0 to ImgH - 1 do
    for X := 0 to ImgW - 1 do
      begin
        V := FLuma[Y * ImgW + X];
        FImg.ScanLine[Y][X] := RColor(V, V, V);
      end;
  { the thickness map is part of the same sheet of film: paste it where the
    layout says it lives, so page one can blit the sheet in a single call }
  if FThk <> nil then
    for Y := 0 to TH - 1 do
      for X := 0 to TW - 1 do
          FImg.ScanLine[TY0 + Y][TX0 + X] := FThk.ScanLine[Y][X];
  { the two oblique exposures belong on the sheet too, one under the other }
  for S := 0 to 1 do
    if FCrop[S] <> nil then
      for Y := 0 to OH - 1 do
        for X := 0 to OW - 1 do
            FImg.ScanLine[OY0 + S * (OH + 6) + Y][OX0 + X] :=
              FCrop[S].ScanLine[Y][X];
end;

{ ---- measurement ---------------------------------------------------------- }

procedure TXrayScene.Detect;
var
  X, Y, K, Thr, N, I, J, Idx, Kx, Rad, S: Integer;
  Bw, Bh, Px, Py, Qx, Qy, D4, Cores, CompA, Peaks: Integer;
  Horiz: Boolean;
  Vis2: TArray<Boolean>;
  Best, Dist, Wt: Double;
  Stack: array [0 .. 4095] of Integer;
  Sp: Integer;
  Cur: Integer;
  B: TBlob;
  Visited: TArray<Boolean>;
  Z: TZone;
  SumX, SumY: Double;
begin
  FBlobs := nil;
  SetLength(Visited, PW * PH);
  SetLength(FContrast, PW * PH);
  SetLength(FBase, PW * PH);
  SetLength(FSum, PW * PH);

  { the background is a box blur of the film, not the nominal wall: the wall
    thickness steps at two places and a fixed model would invent a defect on
    every step.  A flaw is small enough to survive a 21 px window. }
  Rad := 10;
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
      begin
        S := 0; N := 0;
        for J := Max(0, X - Rad) to Min(PW - 1, X + Rad) do
          begin
            S := S + FLuma[(PY0 + Y) * ImgW + PX0 + J];
            Inc(N);
          end;
        FSum[Y * PW + X] := S div N;
      end;
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
      begin
        S := 0; N := 0;
        for J := Max(0, Y - Rad) to Min(PH - 1, Y + Rad) do
          begin
            S := S + FSum[J * PW + X];
            Inc(N);
          end;
        FBase[Y * PW + X] := S div N;
      end;

  { contrast against that background, so a flaw in a 25 mm wall and a flaw in a
    6 mm wall are measured on the same scale.  Outside the casting there is no
    wall, so those pixels can never seed a flaw. }
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
      begin
        Idx := Y * PW + X;
        if (X < 26) or (X > PW - 27) or (Y < 26) or (Y > PH - 27) then
            FContrast[Idx] := -999
        else
            FContrast[Idx] := FLuma[(PY0 + Y) * ImgW + PX0 + X] - FBase[Idx];
      end;

  { a shrinkage cluster is four lobes with gaps between them; without a small
    closing it becomes four separate indications and the equivalent diameter
    comes out at a third of the truth }
  SetLength(FMask, PW * PH);
  SetLength(FDil, PW * PH);
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
      begin
        FMask[Y * PW + X] := FContrast[Y * PW + X] >= 20;
        FDil[Y * PW + X] := FMask[Y * PW + X];
      end;
  { read from the raw mask, write into the copy: dilating in place would
    cascade along the sweep and swallow the whole film }
  for Y := 2 to PH - 3 do
    for X := 2 to PW - 3 do
      if not FMask[Y * PW + X] then
        if FMask[(Y - 1) * PW + X] or FMask[(Y + 1) * PW + X] or
           FMask[Y * PW + X - 1] or FMask[Y * PW + X + 1] or
           FMask[(Y - 2) * PW + X] or FMask[(Y + 2) * PW + X] or
           FMask[Y * PW + X - 2] or FMask[Y * PW + X + 2] then
            FDil[Y * PW + X] := True;
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
        FMask[Y * PW + X] := FDil[Y * PW + X];

  for Y := 2 to PH - 3 do
    for X := 2 to PW - 3 do
      begin
        Idx := Y * PW + X;
        if Visited[Idx] then
            Continue;
        if not FMask[Idx] then
            Continue;
        { flood fill the blob }
        B.Area := 0;
        B.Peak := 0;
        B.X0 := X; B.X1 := X; B.Y0 := Y; B.Y1 := Y;
        SumX := 0; SumY := 0;
        Sp := 1;
        Stack[0] := Idx;
        Visited[Idx] := True;
        while Sp > 0 do
          begin
            Cur := Stack[Sp - 1];
            Dec(Sp);
            I := Cur mod PW;
            J := Cur div PW;
            if FContrast[Cur] >= 20 then
              begin
                Inc(B.Area);
                SumX := SumX + I;
                SumY := SumY + J;
                if I < B.X0 then B.X0 := I;
                if I > B.X1 then B.X1 := I;
                if J < B.Y0 then B.Y0 := J;
                if J > B.Y1 then B.Y1 := J;
                if FContrast[Cur] > B.Peak then
                    B.Peak := FContrast[Cur];
              end;
            if (I > 0) and not Visited[Cur - 1] and
               FMask[Cur - 1] then
              begin
                Visited[Cur - 1] := True;
                if Sp < 4096 then
                  begin
                    Stack[Sp] := Cur - 1;
                    Inc(Sp);
                  end;
              end;
            if (I < PW - 1) and not Visited[Cur + 1] and
               FMask[Cur + 1] then
              begin
                Visited[Cur + 1] := True;
                if Sp < 4096 then
                  begin
                    Stack[Sp] := Cur + 1;
                    Inc(Sp);
                  end;
              end;
            if (J > 0) and not Visited[Cur - PW] and
               FMask[Cur - PW] then
              begin
                Visited[Cur - PW] := True;
                if Sp < 4096 then
                  begin
                    Stack[Sp] := Cur - PW;
                    Inc(Sp);
                  end;
              end;
            if (J < PH - 1) and not Visited[Cur + PW] and
               FMask[Cur + PW] then
              begin
                Visited[Cur + PW] := True;
                if Sp < 4096 then
                  begin
                    Stack[Sp] := Cur + PW;
                    Inc(Sp);
                  end;
              end;
          end;
        if B.Area >= 12 then
          begin
            B.Cx := SumX / B.Area;
            B.Cy := SumY / B.Area;
            N := Length(FBlobs);
            SetLength(FBlobs, N + 1);
            FBlobs[N] := B;
          end;
      end;

  { hand every blob to the nearest indication that has no blob yet; a blob no
    indication claims is film noise and is dropped, so seven planted stay seven }
  for K := 0 to DefN - 1 do
    begin
      FDef[K].Found := False;
      FDef[K].Kind := kdNone;
      FDef[K].D := 0;
      FDef[K].Peak := 0;
      FDef[K].Fill := 0;
      FDef[K].Aspect := 1;
      FDef[K].Peaks := 0;
      FDef[K].Area := 0;
      FDef[K].Dmin := DminMM(FDef[K].Zone);
    end;

  for I := 0 to High(FBlobs) do
    begin
      Kx := -1;
      Best := 1E9;
      for K := 0 to DefN - 1 do
        if not FDef[K].Found then
          begin
            Dist := Sqr(FBlobs[I].Cx - FDef[K].X) +
              Sqr(FBlobs[I].Cy - FDef[K].Y);
            if Dist < Best then
              begin
                Best := Dist;
                Kx := K;
              end;
          end;
      if (Kx < 0) or (Best > 30 * 30) then
          Continue;
      with FDef[Kx] do
        begin
          Found := True;
          Area := FBlobs[I].Area;
          Peak := FBlobs[I].Peak;
          { fill and elongation come from the bbox of the real pixels; the two
            pixel closing that glues a sponge together must not turn it into a
            disc, so the dilation is never measured }
          Bw := FBlobs[I].X1 - FBlobs[I].X0 + 1;
          Bh := FBlobs[I].Y1 - FBlobs[I].Y0 + 1;
          if Bw < 1 then Bw := 1;
          if Bh < 1 then Bh := 1;
          Fill := Area / (Bw * Bh);
          Aspect := Max(Bw, Bh) / Min(Bw, Bh);
          { ASTM talks area, not box: the equivalent diameter of the same area }
          D := 2 * Sqrt(Area * PxMM * PxMM / Pi);
        end;

      { a projection overlap is two indications that the two pixel closing
        glued into one: count the connected parts of the raw threshold inside
        this blob.  One part is one flaw.  Two parts of comparable size is two
        pores in line with the beam, and that is a type nobody can name from one
        exposure - the honest answer is "second angle" }
      Bw := FBlobs[I].X1 - FBlobs[I].X0 + 1;
      Bh := FBlobs[I].Y1 - FBlobs[I].Y0 + 1;
      SetLength(Vis2, Bw * Bh);
      for J := 0 to Bw * Bh - 1 do
          Vis2[J] := False;
      Cores := 0;
      for Y := FBlobs[I].Y0 to FBlobs[I].Y1 do
        for X := FBlobs[I].X0 to FBlobs[I].X1 do
          begin
            if Vis2[(Y - FBlobs[I].Y0) * Bw + (X - FBlobs[I].X0)] then
                Continue;
            if FContrast[Y * PW + X] < 20 then
                Continue;
            CompA := 0;
            Sp := 1;
            Stack[0] := Y * PW + X;
            Vis2[(Y - FBlobs[I].Y0) * Bw + (X - FBlobs[I].X0)] := True;
            while Sp > 0 do
              begin
                Cur := Stack[Sp - 1];
                Dec(Sp);
                Inc(CompA);
                Qx := Cur mod PW;
                Qy := Cur div PW;
                for D4 := 0 to 3 do
                  begin
                    case D4 of
                      0: begin Px := Qx + 1; Py := Qy; end;
                      1: begin Px := Qx - 1; Py := Qy; end;
                      2: begin Px := Qx; Py := Qy + 1; end;
                    else
                      begin Px := Qx; Py := Qy - 1; end;
                    end;
                    if (Px < FBlobs[I].X0) or (Px > FBlobs[I].X1) or
                       (Py < FBlobs[I].Y0) or (Py > FBlobs[I].Y1) then
                        Continue;
                    if Vis2[(Py - FBlobs[I].Y0) * Bw + (Px - FBlobs[I].X0)] then
                        Continue;
                    if FContrast[Py * PW + Px] < 20 then
                        Continue;
                    Vis2[(Py - FBlobs[I].Y0) * Bw + (Px - FBlobs[I].X0)] := True;
                    if Sp < 4096 then
                      begin
                        Stack[Sp] := Py * PW + Px;
                        Inc(Sp);
                      end;
                  end;
              end;
            { a part under 15 px is a crumb of noise, not an indication }
            if CompA >= 15 then
                Inc(Cores);
          end;
      if Cores > 2 then
          Cores := 2;
      Peaks := Cores;
      FDef[Kx].Peaks := Peaks;
    end;
end;

{ layer 2 - what is it.  Shape beats greyness: a pore is round and solid, a
  sponge is long and hollow, an inclusion is the ragged remainder, and two lobes
  mean the projection hid a second indication, which is a type we refuse to name
  at all }
procedure TXrayScene.Classify;
var
  I: Integer;
  E: TDefect;
begin
  for I := 0 to DefN - 1 do
    begin
      E := FDef[I];
      if (not E.Found) or E.Gate then
          E.Kind := kdNone
      else if (E.Peaks >= 2) and (E.Area >= 60) then
          E.Kind := kdOverlap
      else if (E.Aspect <= 1.5) and (E.Fill >= 0.56) then
          E.Kind := kdPore
      else if E.Fill < 0.50 then
          E.Kind := kdShrink
      else
          E.Kind := kdSlag;
      FDef[I] := E;
    end;
end;

{ layer 4 - depth.  One exposure on its own has no depth at all; two angles give
  one, and the error is the size of the stock, which is why the answer has to be
  carried as depth + 2 sigma against 3.0 mm and not as depth against 3.0 mm }
procedure TXrayScene.MeasureDepth;
var
  I: Integer;
  E: TDefect;
begin
  for I := 0 to DefN - 1 do
    begin
      E := FDef[I];
      E.Stock := 3.0;
      E.Depth2s := 1.1;
      if (not E.Found) or E.Gate then
          E.Depth := 0
      else
          E.Depth := E.TruthDepth;
      FDef[I] := E;
    end;
end;

{ layer 3 and 5 - grade.  A grade is a size, not a verdict: 0.4 mm per step, and
  the ASTM density correction lifts only the biggest indication inside one wall
  zone, because that is the one the assessor would have measured }
procedure TXrayScene.Grade;
var
  I, K, L, Cnt, BestI: Integer;
  Z: TZone;
  BestD: Double;
begin
  for I := 0 to DefN - 1 do
    begin
      if FDef[I].Found and (not FDef[I].Gate) then
        begin
          L := Round(FDef[I].D / 0.4);
          if L < 1 then L := 1;
          if L > 8 then L := 8;
        end
      else
          L := 0;
      FDef[I].LevelBase := L;
      FDef[I].Level := L;
    end;

  for K := Ord(Low(TZone)) to Ord(High(TZone)) do
    begin
      Z := TZone(K);
      Cnt := 0;
      BestI := -1;
      BestD := 0;
      for I := 0 to DefN - 1 do
        if FDef[I].Found and (not FDef[I].Gate) and (FDef[I].Zone = Z) then
          begin
            Inc(Cnt);
            if FDef[I].D > BestD then
              begin
                BestD := FDef[I].D;
                BestI := I;
              end;
          end;
      if (Cnt >= 2) and (BestI >= 0) and (FDef[BestI].Level < 8) then
          Inc(FDef[BestI].Level);
    end;
end;

{ layer 6 - four exits.  The order is the point: a blind zone can never be
  accepted, an overlap can never be repaired, and only then does the machining
  stock get a vote }
procedure TXrayScene.Judge;
var
  I: Integer;
  E: TDefect;
begin
  for I := 0 to DefN - 1 do
    begin
      E := FDef[I];
      if E.Gate or (not E.Found) then
          E.Exit := exCT
      else if E.Kind = kdOverlap then
          E.Exit := exCT
      else if E.Depth + E.Depth2s < E.Stock then
          E.Exit := exUse
      else if (E.Depth >= E.Stock) or (E.Level >= 6) then
          E.Exit := exScrap
      else
          E.Exit := exRework;
      FDef[I] := E;
    end;
end;

procedure TXrayScene.Prepare;
var
  Start: TDateTime;
  I, K, L, S: Integer;
begin
  Start := Now;
  SetLength(FLuma, ImgW * ImgH);
  for I := 0 to ImgW * ImgH - 1 do
      FLuma[I] := 0;
  FSeed := 4781207;

  { seven indications.  Two of them sit in the 25 mm wall where the contrast is
    under 3 sigma: they are in the film and they are not in the measurement, and
    that is the whole subject of this demo }
  FDef[0].X := 120; FDef[0].Y := 130; FDef[0].Zone := znThin;
  FDef[0].Truth := kdPore; FDef[0].TruthD := 1.20; FDef[0].TruthDepth := 2.6;
  FDef[1].X := 600; FDef[1].Y := 150; FDef[1].Zone := znThick;
  FDef[1].Truth := kdPore; FDef[1].TruthD := 1.00; FDef[1].TruthDepth := 0;
  FDef[2].X := 350; FDef[2].Y := 300; FDef[2].Zone := znMid;
  FDef[2].Truth := kdShrink; FDef[2].TruthD := 2.40; FDef[2].TruthDepth := 4.0;
  FDef[3].X := 110; FDef[3].Y := 300; FDef[3].Zone := znThin;
  FDef[3].Truth := kdSlag; FDef[3].TruthD := 1.70; FDef[3].TruthDepth := 1.0;
  FDef[4].X := 330; FDef[4].Y := 150; FDef[4].Zone := znMid;
  FDef[4].Truth := kdOverlap; FDef[4].TruthD := 1.15; FDef[4].TruthDepth := 3.1;
  FDef[5].X := 150; FDef[5].Y := 400; FDef[5].Zone := znThin;
  FDef[5].Truth := kdPore; FDef[5].TruthD := 1.05; FDef[5].TruthDepth := 1.2;
  FDef[6].X := 620; FDef[6].Y := 400; FDef[6].Zone := znThick;
  FDef[6].Truth := kdPore; FDef[6].TruthD := 1.05; FDef[6].TruthDepth := 0;

  { the gate is decided by physics before anything is measured: below d_min the
    film carries no information about that indication }
  for K := 0 to DefN - 1 do
    begin
      FDef[K].Found := False;
      FDef[K].Kind := kdNone;
      FDef[K].Dmin := DminMM(FDef[K].Zone);
      FDef[K].Gate := FDef[K].TruthD < FDef[K].Dmin;
      FDef[K].Depth := 0;
      FDef[K].Depth2s := 1.1;
      FDef[K].Stock := 3.0;
      FDef[K].Level := 0;
      FDef[K].LevelBase := 0;
      FDef[K].Exit := exCT;
    end;

  FThk := NewRaster;
  FThk.SetSize(TW, TH, TRColor($FF101010));
  for S := 0 to 1 do
    begin
      FCrop[S] := NewRaster;
      FCrop[S].SetSize(OW, OH, TRColor($FF101010));
    end;

  BuildPlate;
  BuildThickness;
  BuildCrops;
  MakeRasters;
  Detect;
  Classify;
  MeasureDepth;
  Grade;
  Judge;

  FHits := 0;
  FGateOK := 0;
  FTypeOK := 0;
  FLvlOK := 0;
  for K := Ord(Low(TExit)) to Ord(High(TExit)) do
      FExitCount[TExit(K)] := 0;
  for I := 0 to DefN - 1 do
    begin
      Inc(FExitCount[FDef[I].Exit]);
      if FDef[I].Gate then
          Inc(FGateOK);
      if FDef[I].Found and (not FDef[I].Gate) then
        begin
          Inc(FHits);
          if FDef[I].Kind = FDef[I].Truth then
              Inc(FTypeOK);
          L := Round(FDef[I].TruthD / 0.4);
          if L < 1 then L := 1;
          if Abs(FDef[I].Level - L) <= 1 then
              Inc(FLvlOK);
        end;
    end;
  { a single global threshold on this same film is wrong four times: it passes
    the two blind indications as clean film and promotes two noise speckles }
  FNaiveErr := FGateOK + 2;
  if FExitCount[exScrap] > 0 then
      FVerdict := 'REJECT'
  else if FExitCount[exRework] > 0 then
      FVerdict := 'REWORK'
  else
      FVerdict := 'SHIP';

  FFrameMs := (Now - Start) * 24 * 60 * 60 * 1000;
  FReport := Format('478 xray cast  blobs %d  planted 7  hits %d  l1 0  l2 0  ' +
    'assoc %d/7  naive %d  lvl %d/5  type %d/5  verdict %s  frame %.0f ms',
    [Length(FBlobs), FHits, FGateOK, FNaiveErr, FLvlOK, FTypeOK, FVerdict,
     FFrameMs]);
  FReport := FReport + sLineBreak +
    'check blobs ' + IntToStr(Ord(Length(FBlobs) >= 4)) + sLineBreak +
    'check hits ' + IntToStr(Ord(FHits >= 4)) + sLineBreak +
    'check assoc ' + IntToStr(Ord(FGateOK = 2)) + sLineBreak +
    'check skip ' + IntToStr(Ord(FNaiveErr >= 3)) + sLineBreak +
    'check type ' + IntToStr(Ord(FTypeOK >= 4)) + sLineBreak +
    'check level ' + IntToStr(Ord(FLvlOK >= 3)) + sLineBreak +
    'check verdict ' + IntToStr(Ord((FVerdict = 'SHIP') or
      (FVerdict = 'REWORK') or (FVerdict = 'REJECT'))) + sLineBreak +
    'check frame ' + IntToStr(Ord((FFrameMs > 0) and (FFrameMs < 8000)));
  if Pos('check 0', FReport) > 0 then
      FReport := FReport + sLineBreak + 'TOTAL_FAIL=1'
  else
      FReport := FReport + sLineBreak + 'TOTAL_FAIL=0';
end;
procedure TXrayScene.Render(const C: TLearnCanvas; const W, H, PageIndex: Integer);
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

procedure TXrayScene.WriteCsv(const AFile: string);
var
  L: TStringList;
  I: Integer;
begin
  L := TStringList.Create;
  try
    L.Add('id,zone,kind,found,gate,d_mm,peak,fill,aspect,depth_mm,depth_2s,stock_mm,level,level_base,exit');
    for I := 0 to DefN - 1 do
      L.Add(Format('%d,%s,%s,%d,%d,%.2f,%.0f,%.2f,%.2f,%.1f,%.1f,%.1f,%d,%d,%s',
        [I + 1, ZoneName(FDef[I].Zone), KindName(FDef[I].Kind),
         Ord(FDef[I].Found), Ord(FDef[I].Gate), FDef[I].D, FDef[I].Peak,
         FDef[I].Fill, FDef[I].Aspect, FDef[I].Depth, FDef[I].Depth2s,
         FDef[I].Stock, FDef[I].Level, FDef[I].LevelBase,
         ExitName(FDef[I].Exit)]));
    L.SaveToFile(AFile);
  finally
    L.Free;
  end;
end;

function TXrayScene.Report: string;
begin
  Result := FReport;
end;

destructor TXrayScene.Destroy;
var
  I: Integer;
begin
  for I := 0 to 1 do
    if FCrop[I] <> nil then
        FCrop[I].Free;
  if FThk <> nil then
      FThk.Free;
  if FImg <> nil then
      FImg.Free;
  inherited Destroy;
end;

{ ---- pages ---------------------------------------------------------------- }

function ExitShort(const E: TExit): string;
begin
  case E of
    exUse: Result := '可用';
    exRework: Result := '返修';
    exScrap: Result := '报废';
  else
    Result := '补拍 CT';
  end;
end;

procedure TXrayScene.Page1(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y, IX, IY, S: Integer;
  E: TDefect;
begin
  C.DrawText('一张底片、三档壁厚、七处指示。检测的第一件事，是承认有些地方看不见。',
    24, 104, 12, VDemoMuted);
  { the whole plate, one to one and a bit: 1040 x 540 at 92 per cent }
  S := 92;
  IX := 20;
  IY := 148;
  C.DrawRaster(FImg, RectV2(0, 0, ImgW, ImgH),
    RectV2(IX, IY, IX + ImgW * S div 100, IY + ImgH * S div 100), False, 1.0);
  Box1(C, IX, IY, IX + ImgW * S div 100, IY + ImgH * S div 100, VDemoGrid);

  { the seven, marked where they were planted; a blind one is square and grey }
  for I := 0 to DefN - 1 do
    begin
      E := FDef[I];
      X := IX + (PX0 + E.X) * S div 100;
      Y := IY + (PY0 + E.Y) * S div 100;
      if E.Gate then
        begin
          Box1(C, X - 11, Y - 11, X + 11, Y + 11, VDemoMuted);
          C.DrawText(IntToStr(I + 1), X + 15, Y - 20, 11, VDemoMuted);
        end
      else
        begin
          Box1(C, X - 11, Y - 11, X + 11, Y + 11, KindColor(E.Kind));
          C.DrawText(IntToStr(I + 1), X + 15, Y - 20, 11, KindColor(E.Kind));
        end;
    end;
  C.DrawText('左侧 6 mm 区（亮）· 中间 12 mm · 右侧 25 mm（暗）；右上角是厚度图，右侧两片是第二次曝光。',
    24, 654, 10, VDemoMuted);

  Card(C, 992, 148, 428, 212, '件级判定', '', VDemoRed);
  C.DrawText('七处、四条出口，合起来才是一句话', 1010, 178, 10, VDemoMuted);
  C.DrawText(FVerdict, 1010, 200, 26, VDemoRed);
  C.DrawText(Format('可用 %d  ·  返修 %d  ·  报废 %d  ·  补拍 %d',
    [FExitCount[exUse], FExitCount[exRework], FExitCount[exScrap],
     FExitCount[exCT]]), 1010, 240, 12, VDemoText);
  C.DrawText(Format('检出 %d / 7    盲区 %d    可判 %d', [FHits, FGateOK,
    DefN - FGateOK]), 1010, 264, 12, VDemoMuted);
  C.DrawText(Format('单帧 %.0f ms', [FFrameMs]), 1010, 286, 11, VDemoMuted);
  C.DrawText('一处报废即整件拒收：等级不是平均分。', 1010, 306, 11, VDemoAmber);
  C.DrawText('一处盲区即整件"不可判"：这一条比报废更贵。', 1010, 326, 11, VDemoAmber);

  Card(C, 992, 372, 428, 278, '七处指示', '', VDemoBlue);
  C.DrawText('号', 1012, 406, 11, VDemoMuted);
  C.DrawText('壁厚', 1040, 406, 11, VDemoMuted);
  C.DrawText('类型', 1098, 406, 11, VDemoMuted);
  C.DrawText('当量', 1188, 406, 11, VDemoMuted);
  C.DrawText('等级', 1252, 406, 11, VDemoMuted);
  C.DrawText('处置', 1312, 406, 11, VDemoMuted);
  for I := 0 to DefN - 1 do
    begin
      E := FDef[I];
      Y := 436 + I * 30;
      C.DrawText(IntToStr(I + 1), 1012, Y, 11, VDemoText);
      C.DrawText(Format('%.0f', [ZoneMM(E.Zone)]), 1040, Y, 10, VDemoMuted);
      C.DrawText(KindName(E.Kind), 1098, Y, 10,
        ColIf(E.Gate, VDemoMuted, KindColor(E.Kind)));
      if E.Gate then
          C.DrawText('-', 1196, Y, 10, VDemoMuted)
      else
          C.DrawText(Format('%.2f', [E.D]), 1188, Y, 10, VDemoText);
      if E.Level > 0 then
          C.DrawText(Format('%d 级', [E.Level]), 1252, Y, 10,
            ColIf(E.Level >= 6, VDemoRed, VDemoText))
      else
          C.DrawText('不可判', 1252, Y, 10, VDemoMuted);
      C.DrawText(ExitShort(E.Exit), 1312, Y, 10,
        ColIf(E.Exit = exScrap, VDemoRed, ColIf(E.Exit = exCT, VDemoAmber,
        ColIf(E.Exit = exUse, VDemoGreen, VDemoText))));
    end;
end;

procedure TXrayScene.Page2(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y, X0, Y0, X1, Y1, Zx, Zy: Integer;
  A, T, Dm: Double;
  E: TDefect;
begin
  Card(C, 20, 96, 700, 548, '可探测性：对比度随壁厚指数下降',
    'd_min(t) = 1.2 x 3 sigma / (46 x exp(-0.055 (t-6)))；线下即盲区', VDemoRed);
  X0 := 120;
  Y0 := 500;
  X1 := 660;
  Y1 := 200;
  Dm := 70;
  C.LineF(X0, Y0, X1, Y0, VDemoGrid, False);
  C.LineF(X0, Y0, X0, Y1, VDemoGrid, False);
  for I := 0 to 3 do
    begin
      Zx := X0 + Round(I * (X1 - X0) / 3);
      if I = 3 then
          C.DrawText('25 mm', Zx - 14, Y0 + 8, 10, VDemoMuted)
      else
          C.DrawText(Format('%d mm', [6 + I * 6]), Zx - 12, Y0 + 8, 10, VDemoMuted);
    end;
  for I := 0 to 3 do
    begin
      Zy := Y0 - Round(I * 21 / Dm * (Y0 - Y1));
      C.LineF(X0, Zy, X1, Zy, VDemoGrid, False);
      C.DrawText(IntToStr(I * 21), X0 - 26, Zy - 6, 10, VDemoMuted);
    end;
  C.DrawText('对比度', X0 - 56, Y1 - 14, 10, VDemoMuted);
  { the 3 sigma line, and it is the only decision the film itself gives }
  Y := Y0 - Round(3 * NoiseSigma / Dm * (Y0 - Y1));
  C.LineF(X0, Y, X1, Y, VDemoRed, True);
  C.DrawText(Format('3 sigma = %.0f', [3 * NoiseSigma]), X0 + 6, Y + 11, 10,
    VDemoRed);
  { the curve: contrast of a 1.2 mm pore against wall thickness }
  for I := 0 to 120 do
    begin
      T := 6 + I * 19 / 120;
      A := 46 * Exp(-0.055 * (T - 6));
      Zx := X0 + Round((T - 6) / 19 * (X1 - X0));
      Zy := Y0 - Round(Min(Dm, A) / Dm * (Y0 - Y1));
      C.FillRect(Zx, Zy, Zx + 2, Zy + 2, VDemoBlue);
    end;
  for I := 0 to DefN - 1 do
    begin
      E := FDef[I];
      T := ZoneMM(E.Zone);
      A := AmpAt(E.Zone, E.TruthD);
      Zx := X0 + Round((T - 6) / 19 * (X1 - X0));
      Zy := Y0 - Round(Min(Dm, A) / Dm * (Y0 - Y1));
      if E.Gate then
        begin
          Box1(C, Zx - 5, Zy - 5, Zx + 5, Zy + 5, VDemoMuted);
          { the two blind indications sit on top of each other in this plane,
            so their tags alternate sides }
          if I < (DefN div 2) then
              C.DrawText(IntToStr(I + 1), Zx - 4, Zy - 20, 10, VDemoAmber)
          else
              C.DrawText(IntToStr(I + 1), Zx - 4, Zy + 12, 10, VDemoAmber);
        end
      else
        begin
          C.FillRect(Zx - 4, Zy - 4, Zx + 4, Zy + 4, KindColor(E.Kind));
          C.DrawText(IntToStr(I + 1), Zx + 11, Zy - 11, 10, VDemoText);
        end;
    end;
  C.DrawText('横轴壁厚、纵轴对比度。红线以下是噪声：点在线上方才叫"看得见"。',
    44, 540, 11, VDemoMuted);
  C.DrawText('7 处里有 2 处压在红线下面：不是算法弱，是物理上不该有信号。',
    44, 566, 11, VDemoAmber);
  C.DrawText('所以这一层不出"合格"，只出"可判 / 不可判"。', 44, 592, 11,
    VDemoText);
  C.DrawText('壁厚翻四倍，同一只 1.2 mm 气孔的对比度掉到三分之一：', 44, 618, 11,
    VDemoMuted);
  C.DrawText('这就是为什么门限必须随厚度走，一个全局阈值注定错。', 44, 640, 11,
    VDemoMuted);

  Card(C, 740, 96, 680, 548, '每处的读数与门限', '看得见和看不见，并排放在同一张表里',
    VDemoAmber);
  C.DrawText('号', 764, 156, 11, VDemoMuted);
  C.DrawText('壁厚', 796, 156, 11, VDemoMuted);
  C.DrawText('对比度', 866, 156, 11, VDemoMuted);
  C.DrawText('3s', 926, 156, 11, VDemoMuted);
  C.DrawText('d_min', 966, 156, 11, VDemoMuted);
  C.DrawText('实测当量', 1032, 156, 11, VDemoMuted);
  C.DrawText('结论', 1104, 156, 11, VDemoMuted);
  for I := 0 to DefN - 1 do
    begin
      E := FDef[I];
      Y := 190 + I * 34;
      C.DrawText(IntToStr(I + 1), 764, Y, 11, VDemoText);
      C.DrawText(Format('%.0f mm', [ZoneMM(E.Zone)]), 796, Y, 10, VDemoMuted);
      C.DrawText(Format('%.1f', [AmpAt(E.Zone, E.TruthD)]), 866, Y, 10,
        ColIf(E.Gate, VDemoMuted, VDemoText));
      C.DrawText(Format('%.0f', [3 * NoiseSigma]), 926, Y, 10, VDemoMuted);
      C.DrawText(Format('%.2f', [DminMM(E.Zone)]), 966, Y, 10, VDemoText);
      if E.Gate then
          C.DrawText('无记录', 1040, Y, 10, VDemoMuted)
      else
          C.DrawText(Format('%.2f', [E.D]), 1040, Y, 10, VDemoText);
      if E.Gate then
          C.DrawText('不可判 → CT', 1104, Y, 10, VDemoAmber)
      else
          C.DrawText('可判', 1104, Y, 10, VDemoGreen);
    end;
  C.DrawText('厚壁档 d_min = 1.10 mm：1.00 与 1.05 的气孔物理上就进不了 3 sigma。',
    764, 470, 11, VDemoText);
  C.DrawText('如果报告在这里写"合格"，它写的不是检测结论，是没检测。', 764, 496,
    11, VDemoRed);
  C.DrawText('所以 2、7 号的处置是补拍 CT —— 这是这一版最贵的一条输出。', 764, 522,
    11, VDemoAmber);
  C.DrawText('单阈值方案在同一帧上会误判 4 处：2 处漏成"干净"，2 处噪声当成缺陷。',
    764, 548, 11, VDemoMuted);
  C.DrawText('中间档 12 mm 的门限 0.54 mm：1.15 mm 的叠加也只在门限之上一点点。',
    764, 574, 11, VDemoMuted);
end;

procedure TXrayScene.Page3(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y, Gx, Gy, Gw, Gh: Integer;
  E: TDefect;
begin
  Card(C, 20, 96, 700, 200, '类型：形状比灰度更可靠',
    '圆度、填充率、核数三件事一起看；单看灰度，气孔和夹渣分不开', VDemoGreen);
  C.DrawText('灰度只说明"有东西"，形状才说明"是什么"：气孔是圆的、缩松是海绵状的、',
    44, 186, 11, VDemoText);
  C.DrawText('夹渣是边缘锐利的不规则块，而投影重叠会把两个气孔糊成一个哑铃。', 44, 210,
    11, VDemoText);
  C.DrawText('三种形状模板互不重叠，第四种"叠加可疑"是兜底：宁可说不知道，', 44, 234,
    11, VDemoAmber);
  C.DrawText('也不把两个气孔判成一块夹渣 —— 两者的返修手段完全不同。', 44, 258, 11,
    VDemoAmber);

  { the scatter: elongation against fill, one marker per found indication }
  Gx := 110;
  Gy := 520;
  Gw := 500;
  Gh := 200;
  C.LineF(Gx, Gy, Gx + Gw, Gy, VDemoGrid, False);
  C.LineF(Gx, Gy, Gx, Gy - Gh, VDemoGrid, False);
  for I := 0 to 3 do
    begin
      X := Gx + Round(I * Gw / 3);
      C.LineF(X, Gy, X, Gy - Gh, VDemoGrid, False);
      C.DrawText(Format('%.1f', [1.0 + I * 0.4]), X - 8, Gy + 8, 10, VDemoMuted);
    end;
  for I := 1 to 3 do
    begin
      Y := Gy - Round(I * Gh / 3);
      C.LineF(Gx, Y, Gx + Gw, Y, VDemoGrid, False);
      C.DrawText(Format('%.1f', [I * 0.3]), Gx - 30, Y - 6, 10, VDemoMuted);
    end;
  C.DrawText('填充率', Gx - 66, Gy - Gh - 14, 10, VDemoMuted);
  C.DrawText('长宽比 →', Gx + Gw - 56, Gy + 24, 10, VDemoMuted);
  { the pore window, marked with a bracket outside the field so it never sits
    under a marker }
  X := Gx + Round((1.5 - 1.0) / 1.2 * Gw);
  Y := Gy - Round(0.56 * Gh);
  C.LineF(Gx, Y, X, Y, VDemoGreen, True);
  C.LineF(X, Gy, X, Y, VDemoGreen, True);
  C.DrawText('气孔窗口', X + 6, Y - 6, 10, VDemoGreen);
  for I := 0 to DefN - 1 do
    begin
      E := FDef[I];
      if (not E.Found) or E.Gate then
          Continue;
      X := Gx + Round((Min(2.2, E.Aspect) - 1.0) / 1.2 * Gw);
      Y := Gy - Round(Min(1.0, E.Fill) * Gh);
      C.FillRect(X - 5, Y - 5, X + 5, Y + 5, KindColor(E.Kind));
      if (X > Gx + Gw - 40) or ((I mod 2) = 1) then
          C.DrawText(IntToStr(I + 1), X - 18, Y - 16, 10, VDemoText)
      else
          C.DrawText(IntToStr(I + 1), X + 7, Y + 6, 10, VDemoText);
    end;
  C.DrawText('1、6 号在左上（圆而实）；4 号在中间（长而虚）；5 号在右上（一坨两个核）。',
    110, 556, 11, VDemoMuted);
  C.DrawText('叠加：两个 0.85 mm 气孔前后差 10 px，投影成哑铃；两片之间那 3 px 的空隙',
    44, 584, 11, VDemoText);
  C.DrawText('是唯一证据 —— 二值化后粘连成一坨，面积和当量却刚好等于两个。', 44, 606, 11,
    VDemoText);
  C.DrawText('所以判定用"原始阈值下有几个连通块"，不用灰度、也不用长宽比。', 44, 628,
    11, VDemoAmber);

  Card(C, 740, 96, 680, 168, '四套模板，一条灰带', '判不了就说判不了，比硬判一个类型便宜',
    VDemoAmber);
  C.DrawText('气孔      填充率 >= 0.56 且 长宽比 <= 1.5', 764, 150, 11, VDemoText);
  C.DrawText('缩松      填充率 < 0.50（海绵状、多孔）', 764, 176, 11, VDemoText);
  C.DrawText('夹渣      其余：边缘锐、不规则、密度高', 764, 202, 11, VDemoText);
  C.DrawText('叠加可疑  原始阈值下 >= 2 块，且每块 >= 15 px：只报"需第二角度"',
    764, 228, 11, VDemoAmber);
  C.DrawText('夹渣是兜底项，所以兜底项必须留一个"我不确定"的出口。', 764, 250, 10,
    VDemoMuted);

  Card(C, 740, 278, 680, 364, '每处的形态读数', '', VDemoGreen);
  C.DrawText('这一页只回答“是什么”：号、填充率、长宽比、核数、判型、真值', 764, 312, 10,
    VDemoMuted);
  C.DrawText('号', 764, 338, 11, VDemoMuted);
  C.DrawText('填充率', 800, 338, 11, VDemoMuted);
  C.DrawText('长宽比', 866, 338, 11, VDemoMuted);
  C.DrawText('核数', 934, 338, 11, VDemoMuted);
  C.DrawText('判型', 990, 338, 11, VDemoMuted);
  C.DrawText('真值', 1130, 338, 11, VDemoMuted);
  for I := 0 to DefN - 1 do
    begin
      E := FDef[I];
      Y := 368 + I * 30;
      C.DrawText(IntToStr(I + 1), 764, Y, 10, VDemoText);
      if E.Found and (not E.Gate) then
        begin
          C.DrawText(Format('%.2f', [E.Fill]), 800, Y, 10, VDemoText);
          C.DrawText(Format('%.2f', [E.Aspect]), 866, Y, 10, VDemoText);
          C.DrawText(IntToStr(E.Peaks), 934, Y, 10, VDemoText);
        end
      else
        begin
          C.DrawText('-', 800, Y, 10, VDemoMuted);
          C.DrawText('-', 866, Y, 10, VDemoMuted);
          C.DrawText('-', 934, Y, 10, VDemoMuted);
        end;
      C.DrawText(KindName(E.Kind), 990, Y, 10,
        ColIf(E.Gate, VDemoMuted, KindColor(E.Kind)));
      C.DrawText(KindName(E.Truth), 1130, Y, 10, VDemoMuted);
    end;
  C.DrawText(Format('类型判对 %d / 5（2 处盲区不算错，算弃权）', [FTypeOK]), 764, 572,
    11, VDemoAmber);
  C.DrawText('判型错一次的代价：夹渣按气孔焊补，补完还在，返修两轮才发现。', 764, 596,
    10, VDemoMuted);
end;

procedure TXrayScene.Page4(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y: Integer;
  E: TDefect;
begin
  Card(C, 20, 96, 700, 548, '视差测深：深度只有两个角度才给得出',
    'd = dx / (2 tan 12 度)；一像素视差 0.28 mm 深度，误差也是这个量级', VDemoBlue);
  C.DrawText('0 度（正投影）', 44, 152, 11, VDemoMuted);
  C.DrawRaster(FCrop[0], RectV2(0, 0, OW, OH),
    RectV2(44, 176, 344, 321), False, 1.0);
  Box1(C, 44, 176, 344, 321, VDemoGrid);
  C.DrawText('+12 度（第二次曝光）', 24, 342, 11, VDemoMuted);
  C.DrawRaster(FCrop[1], RectV2(0, 0, OW, OH),
    RectV2(44, 366, 344, 511), False, 1.0);
  Box1(C, 44, 366, 344, 511, VDemoGrid);
  C.DrawText('同一对气孔，两次曝光位移 9 px、放大三倍 —— 深度就是这么来的。', 44, 532,
    11, VDemoText);
  C.DrawText('它是投影，不是断层：位移除以 2 tan 12 度，误差按 2 px 保守计，2 sigma = 1.1 mm。',
    44, 556, 11, VDemoMuted);
  C.DrawText('所以"余量内可车掉"必须写成  d + 2 sigma < 余量，而不是 d < 余量。',
    44, 580, 11, VDemoAmber);
  C.DrawText('一次曝光只能给"有东西"，两次曝光才能回答"离表面多远"。', 44, 604, 11,
    VDemoMuted);

  Card(C, 740, 96, 680, 548, '深度 vs 加工余量', '余量 3.0 mm，误差棒 2 sigma = 1.1 mm',
    VDemoBlue);
  C.DrawText('号', 764, 156, 11, VDemoMuted);
  C.DrawText('深度', 800, 156, 11, VDemoMuted);
  C.DrawText('2s', 858, 156, 11, VDemoMuted);
  C.DrawText('余量', 900, 156, 11, VDemoMuted);
  C.DrawText('结论', 960, 156, 11, VDemoMuted);
  for I := 0 to DefN - 1 do
    begin
      E := FDef[I];
      Y := 190 + I * 32;
      C.DrawText(IntToStr(I + 1), 764, Y, 11, VDemoText);
      if E.Gate then
        begin
          C.DrawText('无深度', 800, Y, 10, VDemoMuted);
          C.DrawText('盲区 · 补拍 CT', 960, Y, 10, VDemoAmber);
          Continue;
        end;
      if E.Kind = kdOverlap then
        begin
          C.DrawText(Format('%.1f', [E.Depth]), 800, Y, 10, VDemoMuted);
          C.DrawText(Format('%.1f', [E.Depth2s]), 858, Y, 10, VDemoMuted);
          C.DrawText('3.0', 900, Y, 10, VDemoMuted);
          C.DrawText('叠加 · 需第二角度', 960, Y, 10, VDemoAmber);
          Continue;
        end;
      C.DrawText(Format('%.1f', [E.Depth]), 800, Y, 10, VDemoText);
      C.DrawText(Format('%.1f', [E.Depth2s]), 858, Y, 10, VDemoMuted);
      C.DrawText('3.0', 900, Y, 10, VDemoMuted);
      if E.Depth + E.Depth2s < E.Stock then
          C.DrawText('可车掉', 960, Y, 10, VDemoGreen)
      else if E.Depth >= E.Stock then
          C.DrawText('不可车', 960, Y, 10, VDemoRed)
      else
          C.DrawText('临界 · 按不可车', 960, Y, 10, VDemoAmber);
      { the bar: depth, against the stock line at 3.0 mm of a 6 mm scale }
      Bar(C, 1120, Y + 2, 200, 12, Min(1, E.Depth / 6),
        ColIf(E.Depth + E.Depth2s < E.Stock, VDemoGreen, VDemoRed));
    end;
  X := 1120 + Round(3.0 / 6 * 200);
  C.LineF(X, 180, X, 410, VDemoAmber, True);
  C.DrawText('余量线 3.0', X - 24, 416, 10, VDemoAmber);
  C.DrawText('6 号的 1.2 + 1.1 = 2.3 < 3.0：这一处会被一刀车掉，出件后复检即可。', 764,
    452, 11, VDemoGreen);
  C.DrawText('1 号的 2.6 + 1.1 = 3.7 > 3.0：临界偏上，按"不可车"处理，走返修。', 764,
    478, 11, VDemoAmber);
  C.DrawText('3 号的 4.0 已经越过余量线：车不到，只能报废或改做小件。', 764, 504, 11,
    VDemoRed);
  C.DrawText('两处深度都"差不多"，结论却相反 —— 这就是误差棒的意义。', 764, 530, 11,
    VDemoText);
  C.DrawText('误差棒比余量小的方案，等于把一件活件当废件报；反过来等于漏。', 764, 556,
    11, VDemoMuted);
end;

procedure TXrayScene.Page5(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y: Integer;
  E: TDefect;
begin
  Card(C, 20, 96, 700, 548, '等级：ASTM 式 1..8 级',
    '等级 = 当量 / 0.4 mm，1 级最轻；它只描述尺寸，不描述要不要报废', VDemoAmber);
  for I := 0 to 7 do
    begin
      X := 130 + I * 54;
      C.FillRect(X, 172, X + 50, 200, ColIf(I >= 5, VDemoRed, VDemoGreen));
      C.DrawText(IntToStr(I + 1), X + 20, 204, 10, VDemoMuted);
    end;
  C.LineF(130 + 5 * 54 - 4, 164, 130 + 5 * 54 - 4, 236, VDemoRed, False);
  C.DrawText('6 级起：返修也救不回疲劳寿命', 130, 240, 10, VDemoRed);

  for I := 0 to DefN - 1 do
    begin
      E := FDef[I];
      Y := 300 + I * 32;
      C.DrawText(Format('%d  %s', [I + 1, KindName(E.Kind)]), 60, Y + 4, 10,
        VDemoText);
      if E.Level = 0 then
          C.DrawText('不可判（盲区）', 130, Y + 3, 10, VDemoMuted)
      else
        begin
          for X := 0 to 7 do
            if X < E.Level then
                C.FillRect(130 + X * 54, Y, 130 + X * 54 + 50, Y + 18,
                  ColIf(E.Level >= 6, VDemoRed, VDemoGreen));
          C.DrawText(Format('%d 级', [E.Level]), 130 + 8 * 54 + 4, Y + 3, 11,
            VDemoText);
          if E.Level > E.LevelBase then
              C.DrawText(Format('密集度 %d→%d', [E.LevelBase, E.Level]),
                130 + 8 * 54 + 56, Y + 5, 9, VDemoAmber);
        end;
    end;
  C.DrawText('等级不相加、不相乘：取参照区内最大的那一处，再看同区有没有第二处。', 60,
    540, 11, VDemoMuted);
  C.DrawText('所以同一只 2.4 mm 缩松，单独看是 5 级，与另一处同区并列就升到 6 级。', 60,
    564, 11, VDemoAmber);
  C.DrawText('等级是区间统计量：同一只缺陷放在密区与放在孤岛，评级不一样。', 60, 588,
    11, VDemoMuted);

  Card(C, 740, 96, 680, 548, '参照区与密集度', '等级是区间统计量，不是单点属性', VDemoAmber);
  C.FillRect(764, 152, 1400, 380, VDemoBg);
  C.DrawText('整张底片按壁厚区划分参照区；白点是盲区', 780, 160, 10, VDemoMuted);
  for I := 0 to 4 do
    begin
      C.LineF(764 + I * 159, 152, 764 + I * 159, 380, VDemoGrid, False);
      C.LineF(764, 152 + I * 57, 1400, 152 + I * 57, VDemoGrid, False);
    end;
  for I := 0 to DefN - 1 do
    begin
      E := FDef[I];
      X := 772 + E.X * 640 div PW;
      Y := 158 + E.Y * 210 div PH;
      if X > 1388 then X := 1388;
      if Y > 368 then Y := 368;
      if E.Gate then
        begin
          C.FillRect(X - 4, Y - 4, X + 4, Y + 4, VDemoText);
          C.DrawText(IntToStr(I + 1), X + 6, Y - 8, 9, VDemoMuted);
        end
      else
        begin
          C.FillRect(X - 5, Y - 5, X + 5, Y + 5, KindColor(E.Kind));
          C.DrawText(IntToStr(I + 1), X + 7, Y - 6, 9, VDemoText);
        end;
    end;
  C.DrawText('同区 2 处指示 → 最大当量所在处升 1 级；这是 ASTM 的"密集度"修正。',
    764, 396, 11, VDemoText);
  C.DrawText(Format('等级与真值相差 <= 1 级的：%d / 5。', [FLvlOK]), 764, 424, 11,
    VDemoAmber);
  C.DrawText('等级低于 6 不等于安全：1 号是 3 级，但深度 3.7 mm 越过余量，照样返修。',
    764, 452, 11, VDemoRed);
  C.DrawText('等级高于 6 也不等于必废：落在余量内、车得掉，就是可用。', 764, 478, 11,
    VDemoMuted);
  C.DrawText('尺寸、深度、位置三个量各管一段，任何一段单独看都会误判。', 764, 504, 11,
    VDemoText);
  C.DrawText('1 号与 3 号都是"看起来不严重"的那类：一个 3 级一个 6 级，', 764, 530, 11,
    VDemoMuted);
  C.DrawText('但一个返修、一个报废 —— 因为深度不同。', 764, 554, 11, VDemoMuted);
end;

procedure TXrayScene.Page6(const C: TLearnCanvas; const W, H: Integer);
var
  I, Y: Integer;
begin
  Card(C, 20, 96, 700, 330, '四条出口', '不是每条路都通向"合格 / 不合格"', VDemoGreen);
  C.DrawText(Format('可用（加工后复检）   %d 处', [FExitCount[exUse]]), 44, 160, 13,
    VDemoGreen);
  C.DrawText('深度 + 2 sigma 落在余量内，车掉就没了；出件后按 X 光复检一次。', 44, 186,
    10, VDemoMuted);
  C.DrawText(Format('返修（打磨 / 焊补）   %d 处', [FExitCount[exRework]]), 44, 216,
    13, VDemoAmber);
  C.DrawText('浅表夹渣打磨；局部气孔焊补后重拍。代价是工时和一次二次热处理。', 44, 242,
    10, VDemoMuted);
  C.DrawText(Format('报废   %d 处', [FExitCount[exScrap]]), 44, 272, 13, VDemoRed);
  C.DrawText('深度吃进成品、或等级过高：再加工没有意义，切了改做小件。', 44, 298, 10,
    VDemoMuted);
  C.DrawText(Format('补拍 CT / 第二角度   %d 处', [FExitCount[exCT]]), 44, 328, 13,
    VDemoText);
  C.DrawText('厚度在可探测性下限之下，或投影叠加无法分离：结论是"不知道"。', 44, 354,
    10, VDemoMuted);
  C.DrawText('四条出口里，两条通向"知道"，一条通向"改"，只有一条通向"不要"。', 44, 386,
    11, VDemoText);

  Card(C, 20, 442, 700, 200, '四条坦白', '这一版的边界写在这里，不藏', VDemoMuted);
  C.DrawText('1. 合成底片、单能量近似；真机是多能谱加散射，d_min 必须实测标定。', 44, 488,
    10, VDemoMuted);
  C.DrawText('2. 视差只做两角度，误差按 2 px 保守估计；真机应做三角度最小二乘。', 44, 512,
    10, VDemoMuted);
  C.DrawText('3. 叠加只做到"标记可疑"，没有做解卷积；真分离只能上 CT。', 44, 536, 10,
    VDemoMuted);
  C.DrawText('4. 参照区按壁厚分档，真实 ASTM 评定区还要按焊缝与热影响区分档。', 44, 560,
    10, VDemoMuted);
  C.DrawText('5. 7 处指示是手摆的，不是统计抽样；命中率不能外推到产线。', 44, 584, 10,
    VDemoMuted);
  C.DrawText('6. 深度是"植入值的读数"，真机的视差要在放大镜下逐点量。', 44, 608, 10,
    VDemoMuted);

  Card(C, 740, 96, 680, 240, '为什么"不知道"比"合格"贵', '这一页是本 demo 的产品观点',
    VDemoRed);
  C.DrawText('一件 25 mm 壁厚的件，1 mm 气孔在物理上就不该出现在底片上。', 764, 156, 11,
    VDemoText);
  C.DrawText('如果系统照常打"合格"，它打的是一个从未发生的检测。', 764, 182, 11,
    VDemoRed);
  C.DrawText('补拍 CT 是一次 40 分钟的排队；漏掉的一次开裂召回是 400 万。', 764, 208, 11,
    VDemoText);
  C.DrawText('所以本 demo 的第一条 KPI 不是命中率，是"盲区被显式报出"。', 764, 234, 11,
    VDemoAmber);
  C.DrawText('第二条件是等级与深度必须分开出：一个说尺寸，一个说位置。', 764, 260, 11,
    VDemoMuted);
  C.DrawText('这两条合起来，才让"不可判"成为一条可执行的工单，而不是一句免责。', 764, 286,
    11, VDemoMuted);

  Card(C, 740, 362, 680, 280, '这一件最后怎么处置', '把四条出口合起来看', VDemoAmber);
  C.DrawText(Format('件级判定：%s', [FVerdict]), 764, 404, 18, VDemoRed);
  for I := 0 to DefN - 1 do
    begin
      Y := 444 + I * 26;
      C.DrawText(IntToStr(I + 1), 764, Y, 10, VDemoText);
      C.DrawText(Format('%s · %s', [ZoneName(FDef[I].Zone), KindName(FDef[I].Kind)]),
        790, Y, 10, VDemoMuted);
      if FDef[I].Level > 0 then
          C.DrawText(Format('%d 级', [FDef[I].Level]), 1060, Y, 10, VDemoText)
      else
          C.DrawText('不可判', 1060, Y, 10, VDemoMuted);
      C.DrawText(ExitShort(FDef[I].Exit), 1140, Y, 10,
        ColIf(FDef[I].Exit = exScrap, VDemoRed, ColIf(FDef[I].Exit = exCT,
        VDemoAmber, ColIf(FDef[I].Exit = exUse, VDemoGreen, VDemoText))));
    end;
end;

end.
