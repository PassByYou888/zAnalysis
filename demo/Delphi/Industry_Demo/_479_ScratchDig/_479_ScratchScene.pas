unit _479_ScratchScene;

{

  479 - a coated optic under two dark-field lamps, graded the way the spec sheet
  actually grades it: a scratch number and a dig number, two different limits
  for the clear aperture and for the rim, and a total length budget per zone.

  Four facts drive everything here, and the first one is the whole demo:

    the number is not a size    - a 3 um scratch with a broken edge scatters more
                                  than a 20 um smooth one.  The number is an
                                  equivalent visual strength, so it has to be
                                  measured as flux per unit length, and the width
                                  is thrown away on purpose.
    one lamp misses half        - brightness falls as 0.25 + 0.75 |sin theta|, so a
                                  scratch parallel to the light reads a quarter of
                                  its number.  An 80 parallel to the lamp reads 20.
                                  That is not an error, it is an accept.
    two specs, one part         - the clear aperture is 60-40, the rim is 80-60,
                                  and a scratch can cross the boundary; the number
                                  is judged by the stricter zone it touches.
    the budget is additive      - three 30s of 2.5 mm beat one 40 of 4 mm, and a
                                  single scratch broken by a dull spot must be
                                  stitched back before either is counted.

  The image is synthetic on purpose: a deterministic LCG, no photograph.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.Types,
  Winapi.Windows, Vcl.Imaging.pngimage,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit, _479_ScratchDeck;

const
  ScratchPageCount = 6;
  { the optic fills the frame: 800 px over 60 mm }
  ScrImg = 800;
  PxMM = 0.075;
  ScrCx = 400;
  ScrCy = 400;
  RLens = 400;
  RAperture = 360;
  RClear = 180;
  RSlim = 160;
  DefN = 8;
  NoiseSigma = 1.6;
  TilePx = 40;
  TileN = ScrImg div TilePx;
  CumLimit = 6.75;

type
  TKind = (kdScratch, kdPit, kdChip, kdCoat, kdNone);
  TZone = (znCenter, znEdge, znOutside);
  TExit = (exPass, exDown, exRework, exScrap, exCT);

  TDefect = record
    X, Y: Double;
    Ang: Double;
    TruthKind: TKind;
    TruthNo: Integer;
    TruthLen: Double;
    TruthR: Double;
    Broken: Boolean;
  end;

  TBlob = record
    Img: Integer;
    Area: Integer;
    Cx, Cy: Double;
    Peak: Double;
    Len, Minor, Ang: Double;
    Flux: Double;
    Kind: TKind;
    No: Integer;
    F: Double;
    Weak: Boolean;
    Used: Boolean;
  end;

  TInd = record
    X, Y: Double;
    Kind: TKind;
    No: Integer;
    LenMM: Double;
    S0, S1: Integer;
    Vis0, Vis1: Boolean;
    Weak0, Weak1: Boolean;
    Zone: TZone;
    Exit: TExit;
    Found: Boolean;
    Lift: Boolean;
    PlantId: Integer;
  end;

  TScratchScene = class
  private
    FRas: array [0 .. 1] of TMRaster;
    FLuma: array [0 .. 1] of TArray<Byte>;
    FBg: array of Double;
    FMask: array of Boolean;
    FStack: array of Integer;
    FDef: array [0 .. DefN - 1] of TDefect;
    FBlob: TArray<TBlob>;
    FInd: TArray<TInd>;
    FSeed: Cardinal;
    FHits, FMerge, FOneWay, FZoneOK, FSpecOK: Integer;
    FExitCount: array [TExit] of Integer;
    FCenterCum, FEdgeCum: Double;
    FVerdict: string;
    FFrameMs: Double;
    FReport: string;
    function NextRand: Double;
    procedure BuildDefects;
    procedure BuildFace(const Idx: Integer);
    procedure StampRidge(const Idx: Integer; const Bx, By, Ang: Double;
      const T0, T1, Amp: Double);
    procedure BuildBgMap(const Idx: Integer);
    procedure DetectImg(const Idx: Integer);
    procedure MergeSegments;
    procedure MergeAcross;
    procedure Judge;
    procedure PrepareRasters;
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

function KindName(const K: TKind): string;
function KindColor(const K: TKind): TRColor;
function ZoneName(const Z: TZone): string;
function ZoneColor(const Z: TZone): TRColor;
function ExitName(const E: TExit): string;
function ExitShortName(const E: TExit): string;
function ExitColor(const E: TExit): TRColor;
function IllumFactor(const AngDeg, LightDeg: Double): Double;
function AmpFor(const No: Integer): Double;

implementation

var
  LightAng: array [0 .. 1] of Double = (0, 90);



{ ---- names ---------------------------------------------------------------- }

function KindName(const K: TKind): string;
begin
  case K of
    kdScratch: Result := '划痕';
    kdPit: Result := '麻点';
    kdChip: Result := '崩边';
    kdCoat: Result := '镀膜点';
  else
    Result := '未判';
  end;
end;

function KindColor(const K: TKind): TRColor;
begin
  case K of
    kdScratch: Result := VDemoRed;
    kdPit: Result := VDemoAmber;
    kdChip: Result := VDemoBlue;
    kdCoat: Result := VDemoMuted;
  else
    Result := VDemoMuted;
  end;
end;

function ZoneName(const Z: TZone): string;
begin
  case Z of
    znCenter: Result := '中心';
    znEdge: Result := '边缘';
  else
    Result := '孔径外';
  end;
end;

function ZoneColor(const Z: TZone): TRColor;
begin
  case Z of
    znCenter: Result := VDemoAmber;
    znEdge: Result := VDemoBlue;
  else
    Result := VDemoMuted;
  end;
end;

function ExitName(const E: TExit): string;
begin
  case E of
    exPass: Result := '合格';
    exDown: Result := '降级改口径';
    exRework: Result := '返修（抛光）';
    exScrap: Result := '报废';
  else
    Result := '补拍另一向';
  end;
end;

function ExitShortName(const E: TExit): string;
begin
  case E of
    exPass: Result := '合格';
    exDown: Result := '降级';
    exRework: Result := '返修';
    exScrap: Result := '报废';
  else
    Result := '补拍';
  end;
end;

function ExitColor(const E: TExit): TRColor;
begin
  case E of
    exPass: Result := VDemoGreen;
    exDown: Result := VDemoBlue;
    exRework: Result := VDemoAmber;
    exScrap: Result := VDemoRed;
  else
    Result := VDemoMuted;
  end;
end;

{ the number of a scratch is an equivalent visual strength, but the image is
  still physical: a scratch parallel to the lamp scatters a quarter as much }
function IllumFactor(const AngDeg, LightDeg: Double): Double;
begin
  Result := 0.25 + 0.75 * Abs(Sin((AngDeg - LightDeg) * Pi / 180));
end;

{ flux per pixel of length for a ridge stamped three pixels wide at 0.55 / 1 /
  0.55, so one unit of number needs this much amplitude }
function AmpFor(const No: Integer): Double;
begin
  Result := No * 2.6 / 2.1;
end;

{ ---- canvas helpers ------------------------------------------------------- }

procedure Card(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title, Sub: string; const Acc: TRColor);
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.FillRect(X, Y, X + 3, Y + H, Acc);
  C.DrawText(Title, X + 14, Y + 8, 14, VDemoText);
  if Sub <> '' then
      C.DrawTextFit(Sub, X + 14, Y + 32, 11, X + W - 12, VDemoMuted);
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

procedure Ring(const C: TLearnCanvas; const Cx, Cy, R: Integer;
  const Col: TRColor; const Dash: Boolean);
var
  K, N: Integer;
  A0, A1: Double;
begin
  N := 72;
  for K := 0 to N - 1 do
    begin
      A0 := K * 2 * Pi / N;
      A1 := (K + 1) * 2 * Pi / N;
      C.LineF(Cx + Round(R * Cos(A0)), Cy + Round(R * Sin(A0)),
        Cx + Round(R * Cos(A1)), Cy + Round(R * Sin(A1)), Col, Dash);
    end;
end;

function ColIf(const Cond: Boolean; const A, B: TRColor): TRColor;
begin
  if Cond then
      Result := A
  else
      Result := B;
end;

{ ---- the frame ------------------------------------------------------------ }

function TScratchScene.NextRand: Double;
begin
  FSeed := FSeed * 1103515245 + 12345;
  Result := ((FSeed shr 8) and $FFFFFF) / $FFFFFF;
end;

procedure TScratchScene.BuildDefects;
var
  P: array [0 .. DefN - 1] of TDefect;
  I: Integer;
begin
  FillChar(P, SizeOf(P), 0);

  { 1 - centre, 45 deg, true 40, 4.6 mm, drawn as two segments with a dull
        spot between them: the stitch test has to put it back together }
  P[0].X := 300; P[0].Y := 300; P[0].Ang := 45;
  P[0].TruthKind := kdScratch; P[0].TruthNo := 40; P[0].TruthLen := 4.6;
  P[0].Broken := True;

  { 2 - centre, parallel to lamp 0, true 80, 2.6 mm.  In lamp 0 it reads 20 }
  P[1].X := 430; P[1].Y := 330; P[1].Ang := 0;
  P[1].TruthKind := kdScratch; P[1].TruthNo := 80; P[1].TruthLen := 2.6;

  { 3 - rim, vertical, true 60, 5.0 mm: legal on the rim, illegal in centre }
  P[2].X := 700; P[2].Y := 440; P[2].Ang := 90;
  P[2].TruthKind := kdScratch; P[2].TruthNo := 60; P[2].TruthLen := 5.0;

  { 4 - centre, dig 60 at r = 165 px: over the 40, but a 24 mm aperture
        would cut it out, so the honest exit is downgrade, not scrap }
  P[3].X := 317; P[3].Y := 543;
  P[3].TruthKind := kdPit; P[3].TruthNo := 60; P[3].TruthR := 4.0;

  { 5 - rim, dig 60: the rim spec is 60, so this one passes }
  P[4].X := 612; P[4].Y := 188;
  P[4].TruthKind := kdPit; P[4].TruthNo := 60; P[4].TruthR := 4.0;

  { 6 and 7 - two digs of 40, 8 mm apart in the clear aperture.  Each is on
        the line; two of them in one zone is not. }
  P[5].X := 430; P[5].Y := 420;
  P[5].TruthKind := kdPit; P[5].TruthNo := 40; P[5].TruthR := 2.7;
  P[6].X := 537; P[6].Y := 420;
  P[6].TruthKind := kdPit; P[6].TruthNo := 40; P[6].TruthR := 2.7;

  { 8 - a chip straddling the aperture circle at the 200 deg position: it eats
        the chamfer, it must be reported, and it must not be graded.  The bore
        wall past RAperture + 6 is masked out of the image search, so the chip
        has to sit on the circle itself to be seen at all - which is also how a
        real chip looks }
  P[7].X := 64; P[7].Y := 278;
  P[7].TruthKind := kdChip;

  for I := 0 to DefN - 1 do
      FDef[I] := P[I];
end;

procedure TScratchScene.StampRidge(const Idx: Integer; const Bx, By, Ang: Double;
  const T0, T1, Amp: Double);
var
  T, R: Integer;
  Px, Py, Cx, Cy, V: Double;
  W: array [-1 .. 1] of Double;
begin
  W[-1] := 0.55;
  W[0] := 1.0;
  W[1] := 0.55;
  T := Round(T0);
  while T <= Round(T1) do
    begin
      Px := Bx + T * Cos(Ang);
      Py := By + T * Sin(Ang);
      for R := -1 to 1 do
        begin
          Cx := Px - R * Sin(Ang);
          Cy := Py + R * Cos(Ang);
          if (Cx >= 0) and (Cx <= ScrImg - 1) and (Cy >= 0) and
             (Cy <= ScrImg - 1) then
            begin
              V := FLuma[Idx][Round(Cy) * ScrImg + Round(Cx)] + Amp * W[R];
              FLuma[Idx][Round(Cy) * ScrImg + Round(Cx)] :=
                Min(255, Round(V));
            end;
        end;
      Inc(T);
    end;
end;

procedure TScratchScene.BuildFace(const Idx: Integer);
var
  Ix, Iy, K: Integer;
  R, V, Base, AmpEff, A0, A1, A: Double;
  Dx, Dy, Fx, Fy: Double;
begin
  FSeed := $1234567 + Cardinal(Idx) * 7919;
  SetLength(FLuma[Idx], ScrImg * ScrImg);

  { the face: dark, with the slow rise a curved surface gives a dark field }
  for Iy := 0 to ScrImg - 1 do
    for Ix := 0 to ScrImg - 1 do
      begin
        Dx := Ix - ScrCx;
        Dy := Iy - ScrCy;
        R := Sqrt(Dx * Dx + Dy * Dy);
        if R > RLens then
            Base := 2 + (NextRand - 0.5) * 2 * NoiseSigma
        else
          begin
            Base := 20 + 12 * Exp(-Sqr(R / RLens) * 1.7);
            Base := Base + 0.9 * Sin(R * 0.045 + 1.2);
            Base := Base + (NextRand - 0.5) * 2 * NoiseSigma;
          end;
        FLuma[Idx][Iy * ScrImg + Ix] := Max(0, Min(255, Round(Base)));
      end;

  { the flaws, drawn as this lamp would draw them }
  for K := 0 to DefN - 1 do
    begin
      Fx := FDef[K].X;
      Fy := FDef[K].Y;
      if FDef[K].TruthKind = kdPit then
        begin
          for Iy := Max(0, Round(Fy - FDef[K].TruthR - 3)) to
            Min(ScrImg - 1, Round(Fy + FDef[K].TruthR + 3)) do
            for Ix := Max(0, Round(Fx - FDef[K].TruthR - 3)) to
              Min(ScrImg - 1, Round(Fx + FDef[K].TruthR + 3)) do
              if Sqr(Ix - Fx) + Sqr(Iy - Fy) <= Sqr(FDef[K].TruthR) then
                begin
                  V := FLuma[Idx][Iy * ScrImg + Ix] + 78;
                  FLuma[Idx][Iy * ScrImg + Ix] := Min(255, Round(V));
                end;
        end
      else if FDef[K].TruthKind = kdScratch then
        begin
          AmpEff := AmpFor(FDef[K].TruthNo) *
            IllumFactor(FDef[K].Ang, LightAng[Idx]);
          A0 := -FDef[K].TruthLen / PxMM / 2;
          A1 := FDef[K].TruthLen / PxMM / 2;
          A := FDef[K].Ang * Pi / 180;
          if FDef[K].Broken then
            begin
              { two pieces with a four pixel gap: the dull spot where the
                grind skipped, which the stitcher has to see through }
              StampRidge(Idx, Fx, Fy, A, A0, -2.6, AmpEff);
              StampRidge(Idx, Fx, Fy, A, 2.6, A1, AmpEff);
              StampRidge(Idx, Fx, Fy, A, -2.6, 2.6, AmpEff * 0.15);
            end
          else
              StampRidge(Idx, Fx, Fy, A, A0, A1, AmpEff);
        end
      else if FDef[K].TruthKind = kdChip then
        begin
          for Iy := Max(0, Round(Fy - 14)) to Min(ScrImg - 1, Round(Fy + 14)) do
            for Ix := Max(0, Round(Fx - 14)) to
              Min(ScrImg - 1, Round(Fx + 14)) do
              begin
                Dx := Ix - Fx;
                Dy := Iy - Fy;
                if (Sqr(Dx / 13) + Sqr(Dy / 9) < 1) and
                   (Sin(Dy * 0.9) + Cos(Dx * 0.7) > -0.9) then
                  begin
                    V := FLuma[Idx][Iy * ScrImg + Ix] + 64;
                    FLuma[Idx][Iy * ScrImg + Ix] := Min(255, Round(V));
                  end;
              end;
        end;
    end;
end;

{ ---- measurement ---------------------------------------------------------- }

{ the background under a thin scratch is the local face level, and the face is
  a gradient: one global constant would read the rim twice the centre.  A
  40 px tile at the 40th percentile, bilinearly interpolated, is fast and blind
  to anything narrower than a tile. }
procedure TScratchScene.BuildBgMap(const Idx: Integer);
var
  Tx, Ty, Ix, Iy, I, Acc, Need, Cut: Integer;
  H: array [0 .. 255] of Integer;
  Tile: array [0 .. TileN * TileN - 1] of Double;
  U, V, Fx, Fy: Double;
  X0, Y0, X1, Y1: Integer;
begin
  for Ty := 0 to TileN - 1 do
    for Tx := 0 to TileN - 1 do
      begin
        FillChar(H, SizeOf(H), 0);
        for Iy := Ty * TilePx to Ty * TilePx + TilePx - 1 do
          for Ix := Tx * TilePx to Tx * TilePx + TilePx - 1 do
              Inc(H[FLuma[Idx][Iy * ScrImg + Ix]]);
        Need := TilePx * TilePx * 40 div 100;
        Acc := 0;
        Cut := 0;
        for I := 0 to 255 do
          begin
            Acc := Acc + H[I];
            if Acc >= Need then
              begin
                Cut := I;
                Break;
              end;
          end;
        Tile[Ty * TileN + Tx] := Cut;
      end;

  SetLength(FBg, ScrImg * ScrImg);
  for Iy := 0 to ScrImg - 1 do
    for Ix := 0 to ScrImg - 1 do
      begin
        U := (Ix + 0.5) / TilePx - 0.5;
        V := (Iy + 0.5) / TilePx - 0.5;
        if U < 0 then U := 0;
        if V < 0 then V := 0;
        if U > TileN - 1 then U := TileN - 1;
        if V > TileN - 1 then V := TileN - 1;
        X0 := Trunc(U);
        Y0 := Trunc(V);
        X1 := Min(TileN - 1, X0 + 1);
        Y1 := Min(TileN - 1, Y0 + 1);
        Fx := U - X0;
        Fy := V - Y0;
        FBg[Iy * ScrImg + Ix] :=
          Tile[Y0 * TileN + X0] * (1 - Fx) * (1 - Fy) +
          Tile[Y0 * TileN + X1] * Fx * (1 - Fy) +
          Tile[Y1 * TileN + X0] * (1 - Fx) * Fy +
          Tile[Y1 * TileN + X1] * Fx * Fy;
      end;
end;

procedure TScratchScene.DetectImg(const Idx: Integer);
var
  Ix, Iy, I, N, Sp, K, L, A: Integer;
  Sx, Sy, Sxx, Syy, Sxy, Mx, My, Res, Dx, Dy: Double;
  Lam1, Lam2, Peak, Sum, Big, SmallV: Double;
  B: TBlob;
begin
  BuildBgMap(Idx);
  SetLength(FMask, ScrImg * ScrImg);
  for Iy := 0 to ScrImg - 1 do
    for Ix := 0 to ScrImg - 1 do
      begin
        Res := FLuma[Idx][Iy * ScrImg + Ix] - FBg[Iy * ScrImg + Ix];
        { the bore wall past the aperture is the barrel, not glass: nothing
          there is measurable, and the hard step at the bore would otherwise
          come back as a ring of fake chips }
        Dx := Ix - ScrCx;
        Dy := Iy - ScrCy;
        FMask[Iy * ScrImg + Ix] :=
          (Res >= 12) and (Sqrt(Dx * Dx + Dy * Dy) <= RAperture + 6);
      end;

  SetLength(FStack, ScrImg * ScrImg);
  for Iy := 0 to ScrImg - 1 do
    for Ix := 0 to ScrImg - 1 do
      if FMask[Iy * ScrImg + Ix] then
        begin
          Sp := 0;
          FStack[0] := Iy * ScrImg + Ix;
          FMask[Iy * ScrImg + Ix] := False;
          N := 0;
          Sum := 0;
          Peak := 0;
          Sx := 0;
          Sy := 0;
          Sxx := 0;
          Syy := 0;
          Sxy := 0;
          while Sp >= 0 do
            begin
              I := FStack[Sp];
              Dec(Sp);
              Res := FLuma[Idx][I] - FBg[I];
              Inc(N);
              Sum := Sum + Res;
              if Res > Peak then
                  Peak := Res;
              Dx := I mod ScrImg;
              Dy := I div ScrImg;
              Sx := Sx + Dx;
              Sy := Sy + Dy;
              Sxx := Sxx + Dx * Dx;
              Syy := Syy + Dy * Dy;
              Sxy := Sxy + Dx * Dy;
              for K := -1 to 1 do
                for L := -1 to 1 do
                  begin
                    if (I mod ScrImg + K < 0) or (I mod ScrImg + K >= ScrImg) or
                       (I div ScrImg + L < 0) or (I div ScrImg + L >= ScrImg) then
                        Continue;
                    A := (I div ScrImg + L) * ScrImg + (I mod ScrImg + K);
                    if FMask[A] then
                      begin
                        FMask[A] := False;
                        Inc(Sp);
                        FStack[Sp] := A;
                      end;
                  end;
            end;
          if N >= 8 then
            begin
              Mx := Sx / N;
              My := Sy / N;
              Sxx := Sxx / N - Mx * Mx;
              Syy := Syy / N - My * My;
              Sxy := Sxy / N - Mx * My;
              { principal axes from the second moments: for a uniform line of
                length L the major variance is L^2 / 12 }
              Lam1 := (Sxx + Syy) / 2 + Sqrt(Sqr((Sxx - Syy) / 2) + Sqr(Sxy));
              Lam2 := (Sxx + Syy) / 2 - Sqrt(Sqr((Sxx - Syy) / 2) + Sqr(Sxy));
              if Lam1 < 0.01 then Lam1 := 0.01;
              if Lam2 < 0.01 then Lam2 := 0.01;
              Big := 2 * Sqrt(3 * Lam1);
              SmallV := 2 * Sqrt(3 * Lam2);
              B.Img := Idx;
              B.Area := N;
              B.Cx := Mx;
              B.Cy := My;
              B.Peak := Peak;
              B.Len := Big;
              B.Minor := SmallV;
              B.Ang := 0.5 * ArcTan2(2 * Sxy, Sxx - Syy) * 180 / Pi;
              B.Flux := Sum;
              B.Used := False;
              B.Weak := False;
              B.Kind := kdNone;
              B.No := 0;
              B.F := 0;
              Dx := Mx - ScrCx;
              Dy := My - ScrCy;
              Res := Sqrt(Dx * Dx + Dy * Dy);
              if Res >= RAperture - 16 then
                  B.Kind := kdChip
              else if Big / SmallV >= 2.5 then
                  B.Kind := kdScratch
              else if Peak < 30 then
                  B.Kind := kdCoat
              else
                  B.Kind := kdPit;
              if B.Kind = kdScratch then
                begin
                  B.F := Sum / Max(1.0, Big);
                  B.Weak := IllumFactor(B.Ang, LightAng[Idx]) < 0.68;
                  if B.Weak then
                      B.No := Round(B.F / 2.6)
                  else
                      B.No := Round(B.F / (2.6 * IllumFactor(B.Ang,
                        LightAng[Idx])));
                end
              else if B.Kind = kdPit then
                begin
                  B.F := Sum / Max(1.0, Big);
                  B.No := Round(2 * Sqrt(N / Pi) * PxMM * 100);
                end
              else
                  B.F := Sum / Max(1.0, Big);
              SetLength(FBlob, Length(FBlob) + 1);
              FBlob[Length(FBlob) - 1] := B;
            end;
        end;
end;

{ one scratch comes back as two blobs when the grind skipped; the spec counts
  it as one, so stitch before anything is counted or measured }
procedure TScratchScene.MergeSegments;
var
  I, J: Integer;
  E1x, E1y, E2x, E2y, D, Da, Db, L1, L2, A1, A2: Double;
  Function EndDist(const Ax, Ay, Bx, By, Ang, Len: Double): Double;
  var
    P1x, P1y, P2x, P2y: Double;
  begin
    P1x := Bx - Cos(Ang) * Len / 2;
    P1y := By - Sin(Ang) * Len / 2;
    P2x := Bx + Cos(Ang) * Len / 2;
    P2y := By + Sin(Ang) * Len / 2;
    Result := Min(Sqrt(Sqr(Ax - P1x) + Sqr(Ay - P1y)),
      Sqrt(Sqr(Ax - P2x) + Sqr(Ay - P2y)));
  end;
begin
  FMerge := 0;
  for I := 0 to Length(FBlob) - 1 do
    for J := I + 1 to Length(FBlob) - 1 do
      if (FBlob[I].Kind = kdScratch) and (FBlob[J].Kind = kdScratch) and
         (FBlob[I].Img = FBlob[J].Img) and (not FBlob[J].Used) and
         (not FBlob[I].Used) then
        begin
          A1 := FBlob[I].Ang * Pi / 180;
          A2 := FBlob[J].Ang * Pi / 180;
          E1x := FBlob[I].Cx - Cos(A1) * FBlob[I].Len / 2;
          E1y := FBlob[I].Cy - Sin(A1) * FBlob[I].Len / 2;
          E2x := FBlob[I].Cx + Cos(A1) * FBlob[I].Len / 2;
          E2y := FBlob[I].Cy + Sin(A1) * FBlob[I].Len / 2;
          D := Min(EndDist(E1x, E1y, FBlob[J].Cx, FBlob[J].Cy, A2,
            FBlob[J].Len), EndDist(E2x, E2y, FBlob[J].Cx, FBlob[J].Cy, A2,
            FBlob[J].Len));
          Da := Abs(FBlob[I].Ang - FBlob[J].Ang);
          if Da > 90 then
              Da := Abs(Da - 180);
          if (D <= 12) and (Da <= 15) then
            begin
              L1 := FBlob[I].Len;
              L2 := FBlob[J].Len;
              FBlob[I].Cx := (FBlob[I].Cx * L1 + FBlob[J].Cx * L2) / (L1 + L2);
              FBlob[I].Cy := (FBlob[I].Cy * L1 + FBlob[J].Cy * L2) / (L1 + L2);
              FBlob[I].Len := L1 + L2 + D;
              FBlob[I].Flux := FBlob[I].Flux + FBlob[J].Flux;
              FBlob[I].Area := FBlob[I].Area + FBlob[J].Area;
              { the gap carries no flux, so the per unit length flux must be
                divided by the two seen parts only - dividing by the stitched
                length would lose 12 per cent of the number }
              FBlob[I].F := FBlob[I].Flux / Max(1.0, L1 + L2);
              Db := IllumFactor(FBlob[I].Ang, LightAng[FBlob[I].Img]);
              if Db >= 0.68 then
                  FBlob[I].No := Round(FBlob[I].F / (2.6 * Db))
              else
                  FBlob[I].No := Round(FBlob[I].F / 2.6);
              FBlob[J].Used := True;
              Inc(FMerge);
            end;
        end;
end;

procedure TScratchScene.MergeAcross;
var
  I, J, N, Best, BestD, Dd: Integer;
  D: Double;
  T: TInd;
begin
  SetLength(FInd, 0);
  for I := 0 to Length(FBlob) - 1 do
    if not FBlob[I].Used then
      begin
        FillChar(T, SizeOf(T), 0);
        T.X := FBlob[I].Cx;
        T.Y := FBlob[I].Cy;
        T.Kind := FBlob[I].Kind;
        T.No := FBlob[I].No;
        if FBlob[I].Img = 0 then
          begin
            T.Vis0 := True;
            T.Weak0 := FBlob[I].Weak;
            T.S0 := FBlob[I].No;
          end
        else
          begin
            T.Vis1 := True;
            T.Weak1 := FBlob[I].Weak;
            T.S1 := FBlob[I].No;
          end;
        { the same notch, seen by the other lamp: one indication, not two }
        Best := -1;
        BestD := 14;
        for J := 0 to Length(FBlob) - 1 do
          if (not FBlob[J].Used) and (J <> I) and
             (FBlob[J].Img <> FBlob[I].Img) and
             (FBlob[J].Kind = FBlob[I].Kind) then
            begin
              D := Sqrt(Sqr(FBlob[J].Cx - FBlob[I].Cx) +
                Sqr(FBlob[J].Cy - FBlob[I].Cy));
              if D < BestD then
                begin
                  BestD := Round(D);
                  Best := J;
                end;
            end;
        if Best >= 0 then
          begin
            FBlob[Best].Used := True;
            if FBlob[Best].Img = 0 then
              begin
                T.Vis0 := True;
                T.Weak0 := FBlob[Best].Weak;
                T.S0 := FBlob[Best].No;
              end
            else
              begin
                T.Vis1 := True;
                T.Weak1 := FBlob[Best].Weak;
                T.S1 := FBlob[Best].No;
              end;
            { the number comes from the lamp that can see it, never from an
              average of a strong and a crushed reading }
            if T.Weak0 and not T.Weak1 then
                T.No := T.S1
            else if T.Weak1 and not T.Weak0 then
                T.No := T.S0
            else
                T.No := Max(T.S0, T.S1);
          end;
        if T.Kind <> kdPit then
            T.LenMM := FBlob[I].Len * PxMM;
        D := Sqrt(Sqr(T.X - ScrCx) + Sqr(T.Y - ScrCy));
        { a chip is a boundary event: it eats the chamfer, so it lives near the
          aperture circle whatever its shape, and it is counted but not graded }
        if T.Kind = kdChip then
            T.Zone := znOutside
        else if D <= RClear then
            T.Zone := znCenter
        else
            T.Zone := znEdge;
        SetLength(FInd, Length(FInd) + 1);
        FInd[Length(FInd) - 1] := T;
      end;

  { match the plants to the indications: nearest centroid within 20 px }
  for I := 0 to DefN - 1 do
    begin
      Best := -1;
      BestD := 20;
      for J := 0 to Length(FInd) - 1 do
        begin
          Dd := Round(Sqrt(Sqr(FInd[J].X - FDef[I].X) +
            Sqr(FInd[J].Y - FDef[I].Y)));
          if Dd < BestD then
            begin
              BestD := Dd;
              Best := J;
            end;
        end;
      if Best >= 0 then
        begin
          FInd[Best].Found := True;
          FInd[Best].PlantId := I;
        end;
    end;

  { number the indications by planted id: a page that says "2 号" and a table
    whose second row is 2 号 have to be the same defect }
  for I := 0 to Length(FInd) - 1 do
    if not FInd[I].Found then
        FInd[I].PlantId := 99 + I;
  for I := 1 to Length(FInd) - 1 do
    begin
      J := I;
      while (J > 0) and (FInd[J].PlantId < FInd[J - 1].PlantId) do
        begin
          T := FInd[J];
          FInd[J] := FInd[J - 1];
          FInd[J - 1] := T;
          Dec(J);
        end;
    end;

  FHits := 0;
  for I := 0 to Length(FInd) - 1 do
    if FInd[I].Found then
        Inc(FHits);

  { what a single lamp would have said: this is the number the demo is about }
  FOneWay := 0;
  for I := 0 to Length(FInd) - 1 do
    if FInd[I].Found and (FInd[I].Kind = kdScratch) then
      begin
        N := FInd[I].S0;
        if FInd[I].Zone = znCenter then
          begin
            if (N <= 60) and (FInd[I].No > 60) then
                Inc(FOneWay);
          end
        else if (N <= 80) and (FInd[I].No > 80) then
            Inc(FOneWay);
      end;

  { zone and number against the truth }
  FZoneOK := 0;
  FSpecOK := 0;
  for I := 0 to DefN - 1 do
    begin
      Best := -1;
      BestD := 20;
      for J := 0 to Length(FInd) - 1 do
        begin
          Dd := Round(Sqrt(Sqr(FInd[J].X - FDef[I].X) +
            Sqr(FInd[J].Y - FDef[I].Y)));
          if Dd < BestD then
            begin
              BestD := Dd;
              Best := J;
            end;
        end;
      if Best >= 0 then
        begin
          if FDef[I].TruthKind = kdChip then
            begin
              if FInd[Best].Zone = znOutside then
                  Inc(FZoneOK);
            end
          else if Sqr(FDef[I].X - ScrCx) + Sqr(FDef[I].Y - ScrCy) <=
            Sqr(RClear) then
            begin
              if FInd[Best].Zone = znCenter then
                  Inc(FZoneOK);
              if Abs(FInd[Best].No - FDef[I].TruthNo) <= 1 then
                  Inc(FSpecOK);
            end
          else
            begin
              if FInd[Best].Zone = znEdge then
                  Inc(FZoneOK);
              if Abs(FInd[Best].No - FDef[I].TruthNo) <= 1 then
                  Inc(FSpecOK);
            end;
        end;
    end;
end;

procedure TScratchScene.Judge;
var
  I, J, Cnt, K: Integer;
  LimS, LimD, D: Double;
begin
  FCenterCum := 0;
  FEdgeCum := 0;
  for I := 0 to Length(FInd) - 1 do
    if (FInd[I].Kind = kdScratch) and FInd[I].Found then
      begin
        if FInd[I].Zone = znCenter then
            FCenterCum := FCenterCum + FInd[I].LenMM
        else if FInd[I].Zone = znEdge then
            FEdgeCum := FEdgeCum + FInd[I].LenMM;
      end;

  { two digs of the same number in one zone count as one of the next number }
  for I := 0 to Length(FInd) - 1 do
    if (FInd[I].Kind = kdPit) and FInd[I].Found then
      begin
        Cnt := 0;
        for J := 0 to Length(FInd) - 1 do
          if (FInd[J].Kind = kdPit) and FInd[J].Found and
             (FInd[J].Zone = FInd[I].Zone) and
             (Abs(FInd[J].No - FInd[I].No) <= 2) then
              Inc(Cnt);
        FInd[I].Lift := Cnt >= 2;
      end;

  for I := 0 to Length(FInd) - 1 do
    begin
      if not FInd[I].Found then
        begin
          FInd[I].Exit := exCT;
          Continue;
        end;
      D := Sqrt(Sqr(FInd[I].X - ScrCx) + Sqr(FInd[I].Y - ScrCy));
      if FInd[I].Zone = znOutside then
          FInd[I].Exit := exPass
      else if FInd[I].Kind = kdScratch then
        begin
          if FInd[I].Zone = znCenter then
              LimS := 60
          else
              LimS := 80;
          if FInd[I].No > LimS then
              FInd[I].Exit := exScrap
          else if (FInd[I].Zone = znCenter) and (FCenterCum > CumLimit) then
              FInd[I].Exit := exRework
          else
              FInd[I].Exit := exPass;
        end
      else if FInd[I].Kind = kdPit then
        begin
          if FInd[I].Zone = znCenter then
              LimD := 40
          else
              LimD := 60;
          if FInd[I].Lift then
              FInd[I].Exit := exRework
          else if FInd[I].No > LimD then
            begin
              { a dig a smaller aperture would cut away is not scrap }
              if (FInd[I].Zone = znCenter) and (D > RSlim) then
                  FInd[I].Exit := exDown
              else if FInd[I].No <= LimD + 20 then
                  FInd[I].Exit := exRework
              else
                  FInd[I].Exit := exScrap;
            end
          else
              FInd[I].Exit := exPass;
        end
      else
          FInd[I].Exit := exPass;
    end;

  for K := Ord(Low(TExit)) to Ord(High(TExit)) do
      FExitCount[TExit(K)] := 0;
  for I := 0 to Length(FInd) - 1 do
      Inc(FExitCount[FInd[I].Exit]);

  if FExitCount[exScrap] > 0 then
      FVerdict := 'REJECT'
  else if FExitCount[exRework] > 0 then
      FVerdict := 'REWORK'
  else if FExitCount[exDown] > 0 then
      FVerdict := 'DOWNGRADE'
  else
      FVerdict := 'SHIP';
end;

procedure TScratchScene.PrepareRasters;
var
  Ix, Iy, I, V: Integer;
begin
  for I := 0 to 1 do
    begin
      FRas[I] := NewRaster;
      FRas[I].SetSize(ScrImg, ScrImg, TRColor($FF000000));
      for Iy := 0 to ScrImg - 1 do
        for Ix := 0 to ScrImg - 1 do
          begin
            V := FLuma[I][Iy * ScrImg + Ix];
            { a lens is a disc: outside it there is nothing to look at }
            if Sqr(Ix - ScrCx) + Sqr(Iy - ScrCy) > Sqr(RLens) then
                FRas[I].ScanLine[Iy][Ix] := RColor(2, 2, 3)
            else
                FRas[I].ScanLine[Iy][Ix] := RColor(V, V, V);
          end;
    end;
end;

procedure TScratchScene.Prepare;
var
  Start: TDateTime;
begin
  Start := Now;
  BuildDefects;
  BuildFace(0);
  BuildFace(1);

  SetLength(FBlob, 0);
  DetectImg(0);
  DetectImg(1);
  MergeSegments;
  MergeAcross;
  Judge;
  PrepareRasters;

  FFrameMs := (Now - Start) * 24 * 60 * 60 * 1000;
  FReport := Format('479 scratch dig  blobs %d  planted 8  hits %d  merged %d  ' +
    'oneway %d  zone %d/8  spec %d/7  verdict %s  frame %.0f ms',
    [Length(FInd), FHits, FMerge, FOneWay, FZoneOK, FSpecOK, FVerdict,
     FFrameMs]);
  FReport := FReport + sLineBreak +
    'check blobs ' + IntToStr(Ord(Length(FBlob) >= 8)) + sLineBreak +
    'check hits ' + IntToStr(Ord(FHits >= 7)) + sLineBreak +
    'check merge ' + IntToStr(Ord(FMerge >= 1)) + sLineBreak +
    'check oneway ' + IntToStr(Ord(FOneWay >= 1)) + sLineBreak +
    'check zone ' + IntToStr(Ord(FZoneOK >= 8)) + sLineBreak +
    'check spec ' + IntToStr(Ord(FSpecOK >= 7)) + sLineBreak +
    'check verdict ' + IntToStr(Ord((FVerdict = 'SHIP') or
      (FVerdict = 'REWORK') or (FVerdict = 'REJECT') or
      (FVerdict = 'DOWNGRADE'))) + sLineBreak +
    'check frame ' + IntToStr(Ord((FFrameMs > 0) and (FFrameMs < 8000)));
  if Pos('check 0', FReport) > 0 then
      FReport := FReport + sLineBreak + 'TOTAL_FAIL=1'
  else
      FReport := FReport + sLineBreak + 'TOTAL_FAIL=0';
end;

procedure TScratchScene.Render(const C: TLearnCanvas; const W, H,
  PageIndex: Integer);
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

procedure TScratchScene.WriteCsv(const AFile: string);
var
  L: TStringList;
  I: Integer;
  Run: Double;
  S: string;
begin
  L := TStringList.Create;
  try
    L.Add('id,kind,no,zone,len_mm,s_lamp0,s_lamp1,vis0,vis1,weak0,weak1,' +
      'cum_center_mm,exit');
    { the ledger column has to be read row by row: by the second row the
      centre already carries 7.37 mm, and that is the whole argument of the
      demo - a single scratch of 40 is legal, two of them are not }
    Run := 0;
    for I := 0 to Length(FInd) - 1 do
      begin
        if (FInd[I].Kind = kdScratch) and (FInd[I].Zone = znCenter) then
            Run := Run + FInd[I].LenMM;
        if FInd[I].Kind = kdChip then
            S := ExitName(FInd[I].Exit) + '（只报不计）'
        else
            S := ExitName(FInd[I].Exit);
        L.Add(Format('%d,%s,%d,%s,%.2f,%d,%d,%d,%d,%d,%d,%.2f,%s',
          [I + 1, KindName(FInd[I].Kind), FInd[I].No, ZoneName(FInd[I].Zone),
           FInd[I].LenMM, FInd[I].S0, FInd[I].S1, Ord(FInd[I].Vis0),
           Ord(FInd[I].Vis1), Ord(FInd[I].Weak0), Ord(FInd[I].Weak1),
           Run, S]));
      end;
    L.SaveToFile(AFile);
  finally
    L.Free;
  end;
end;

function TScratchScene.Report: string;
begin
  Result := FReport;
end;

destructor TScratchScene.Destroy;
var
  I: Integer;
begin
  for I := 0 to 1 do
    if FRas[I] <> nil then
        FRas[I].Free;
  inherited Destroy;
end;

{ ---- pages ---------------------------------------------------------------- }

procedure TScratchScene.Page1(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y, Ix, Iy, S: Integer;
  Why: string;
begin
  DeckHeader(C, W, 1, ScratchPageCount, '总览',
    '479  镜片划痕与麻点：两盏灯、两套规格、一份长度账',
    '中心 60-40 · 边缘 80-60 · 累计 6.75 mm',
    '同一片镜片，两盏灯看到的不是同一件事。', VDemoAmber);

  C.DrawText('左列是 0° 灯、右列是 90° 灯；上排整片 60 mm，下排是 2 号那一段的 3 倍。',
    24, 104, 11, VDemoMuted);

  S := 240;
  Ix := 24;
  Iy := 140;
  C.DrawRaster(FRas[0], RectV2(0, 0, ScrImg, ScrImg),
    RectV2(Ix, Iy, Ix + S, Iy + S), False, 1.0);
  Box1(C, Ix, Iy, Ix + S, Iy + S, VDemoGrid);
  C.DrawText('0° 灯 · 整片', Ix + 6, Iy + 6, 10, VDemoAmber);

  C.DrawRaster(FRas[1], RectV2(0, 0, ScrImg, ScrImg),
    RectV2(Ix + 258, Iy, Ix + 258 + S, Iy + S), False, 1.0);
  Box1(C, Ix + 258, Iy, Ix + 258 + S, Iy + S, VDemoGrid);
  C.DrawText('90° 灯 · 整片', Ix + 264, Iy + 6, 10, VDemoAmber);

  C.DrawRaster(FRas[0], RectV2(378, 296, 478, 396),
    RectV2(Ix, 400, Ix + S, 400 + S), False, 1.0);
  Box1(C, Ix, 400, Ix + S, 400 + S, VDemoGrid);
  C.DrawText('0° 灯 · 3 倍：只读到 20 号', Ix + 6, 406, 10, VDemoMuted);

  C.DrawRaster(FRas[1], RectV2(378, 296, 478, 396),
    RectV2(Ix + 258, 400, Ix + 258 + S, 400 + S), False, 1.0);
  Box1(C, Ix + 258, 400, Ix + 258 + S, 400 + S, VDemoGrid);
  C.DrawText('90° 灯 · 3 倍：读到 80 号', Ix + 264, 406, 10, VDemoRed);

  { marks on both whole views }
  for I := 0 to DefN - 1 do
    begin
      X := Ix + Round(FDef[I].X * S / ScrImg);
      Y := Iy + Round(FDef[I].Y * S / ScrImg);
      Box1(C, X - 7, Y - 7, X + 7, Y + 7, KindColor(FDef[I].TruthKind));
      C.DrawText(IntToStr(I + 1), X + 9, Y - 16, 10, KindColor(FDef[I].TruthKind));
      X := Ix + 258 + Round(FDef[I].X * S / ScrImg);
      Box1(C, X - 7, Y - 7, X + 7, Y + 7, KindColor(FDef[I].TruthKind));
    end;
  C.DrawText('框是植入位置；两块整片是同一件，只是灯换了方向。', 24, 660, 10,
    VDemoMuted);

  Card(C, 552, 96, 548, 216, '件级判定', '八处指示、五条出口，合起来才是一句话',
    VDemoRed);
  C.DrawText(FVerdict, 570, 148, 26, VDemoRed);
  C.DrawText(Format('中心区划痕累计 %.1f / 6.75 mm　检出 %d / 8　单向会放行 %d 处',
    [FCenterCum, FHits, FOneWay]), 570, 188, 11, VDemoText);
  C.DrawText(Format('单帧 %.0f ms（两向各一遍）', [FFrameMs]), 570, 210, 11,
    VDemoMuted);
  C.DrawText('2 号是这一件的核心：80 号水平划痕，0° 灯下只读到 20 号。', 570, 240, 11,
    VDemoAmber);
  C.DrawText('只装一盏灯，它会被放行——这不是精度问题，是符号错了。', 570, 262, 11,
    VDemoAmber);

  { the five exits as a standing board: the piece verdict is one sentence, but
    the shop floor needs the split behind it }
  Card(C, 1116, 96, 300, 216, '五条出口', '', VDemoMuted);
  for I := 0 to 4 do
    begin
      Y := 150 + I * 30;
      C.DrawText(ExitName(TExit(I)), 1134, Y, 11, ExitColor(TExit(I)));
      C.DrawText(IntToStr(FExitCount[TExit(I)]), 1350, Y, 11, VDemoText);
    end;
  C.DrawText('崩边落在合格里，只报不计。', 1134, 292, 9, VDemoMuted);

  Card(C, 552, 324, 864, 340, '八处指示', '', VDemoBlue);
  C.DrawText('号', 570, 366, 11, VDemoMuted);
  C.DrawText('类型', 610, 366, 11, VDemoMuted);
  C.DrawText('区域', 682, 366, 11, VDemoMuted);
  C.DrawText('号值', 758, 366, 11, VDemoMuted);
  C.DrawText('0° / 90°', 826, 366, 11, VDemoMuted);
  C.DrawText('长度', 936, 366, 11, VDemoMuted);
  C.DrawText('处置', 1010, 366, 11, VDemoMuted);
  C.DrawText('为什么', 1104, 366, 11, VDemoMuted);
  for I := 0 to Length(FInd) - 1 do
    begin
      Y := 398 + I * 30;
      C.DrawText(IntToStr(I + 1), 570, Y, 11, VDemoText);
      C.DrawText(KindName(FInd[I].Kind), 610, Y, 10, KindColor(FInd[I].Kind));
      C.DrawText(ZoneName(FInd[I].Zone), 682, Y, 10, VDemoText);
      if FInd[I].Kind = kdChip then
        begin
          C.DrawText('-', 764, Y, 10, VDemoMuted);
          C.DrawText('-', 826, Y, 10, VDemoMuted);
        end
      else
        begin
          C.DrawText(IntToStr(FInd[I].No), 764, Y, 10, VDemoAmber);
          C.DrawText(Format('%d / %d', [FInd[I].S0, FInd[I].S1]), 826, Y, 10,
            VDemoMuted);
        end;
      if FInd[I].Kind = kdScratch then
          C.DrawText(Format('%.1f mm', [FInd[I].LenMM]), 936, Y, 10, VDemoMuted)
      else
          C.DrawText('-', 936, Y, 10, VDemoMuted);
      C.DrawText(ExitShortName(FInd[I].Exit), 1010, Y, 10,
        ExitColor(FInd[I].Exit));
      { the reason has to be on the row: a table of verdicts without a why is
        exactly the black box this demo is arguing against }
      if FInd[I].Kind = kdChip then
          Why := '孔径边上，只报不计'
      else if FInd[I].Kind = kdScratch then
        begin
          if FInd[I].Weak0 then
              Why := Format('0° 只读到 %d 号', [FInd[I].S0])
          else if FInd[I].Weak1 then
              Why := Format('90° 只读到 %d 号', [FInd[I].S1])
          else
              Why := Format('两盏灯同读 %d 号', [FInd[I].No]);
        end
      else if FInd[I].Lift then
          Why := Format('同区第二个 %d 号', [FInd[I].No])
      else if FInd[I].Exit = exDown then
          Why := '缩到 Φ24 就看不见'
      else
          Why := '边缘限 60';
      C.DrawText(Why, 1104, Y, 10, VDemoMuted);
    end;
end;

procedure TScratchScene.Page2(const C: TLearnCanvas; const W, H: Integer);
var
  X0, Y0, X1, Y1, I, Px, Py, Zx, Zy: Integer;
  F, S: Double;
  Why2: string;
begin
  DeckHeader(C, W, 2, ScratchPageCount, '号的来源',
    '划痕号不是宽度：是单位长度散射通量',
    'S = F / 2.6 · 亚像素宽度与散射系数不可分离',
    '所以宽度被主动丢掉——这是设计，不是妥协。', VDemoAmber);

  Card(C, 24, 96, 700, 548, '两条定标曲线',
    '灰的是「量宽度再查表」，亮的是本演示用的通量', VDemoAmber);
  X0 := 96; Y0 := 176; X1 := 656; Y1 := 512;

  C.LineF(X0, Y1, X1, Y1, VDemoGrid, False);
  C.LineF(X0, Y0, X0, Y1, VDemoGrid, False);
  for I := 0 to 4 do
    begin
      Zx := X0 + Round(I * (X1 - X0) / 4);
      Zy := Y1 - Round(I * (Y1 - Y0) / 4);
      C.LineF(Zx, Y1, Zx, Y1 + 5, VDemoGrid, False);
      C.LineF(X0 - 5, Zy, X0, Zy, VDemoGrid, False);
      C.DrawText(IntToStr(I * 63), Zx - 8, Y1 + 8, 10, VDemoMuted);
      C.DrawText(IntToStr(I * 25), X0 - 30, Zy - 6, 10, VDemoMuted);
    end;
  C.DrawText('单位长度通量 F →', X1 - 118, Y1 - 18, 10, VDemoMuted);
  C.DrawText('号', X0 - 44, Y0 - 18, 10, VDemoMuted);

  { the wrong curve: number inferred from drawn width, which saturates }
  for I := 0 to 160 do
    begin
      F := I * 252 / 160;
      S := 46 * (1 - Exp(-F / 34));
      Zx := X0 + Round(F / 252 * (X1 - X0));
      Zy := Y1 - Round(Min(1.0, S / 100) * (Y1 - Y0));
      C.FillRect(Zx, Zy, Zx + 2, Zy + 2, VDemoGrid);
    end;
  { the right one: S = F / 2.6 }
  for I := 0 to 160 do
    begin
      F := I * 252 / 160;
      S := F / 2.6;
      Zx := X0 + Round(F / 252 * (X1 - X0));
      Zy := Y1 - Round(Min(1.0, S / 100) * (Y1 - Y0));
      C.FillRect(Zx, Zy, Zx + 2, Zy + 2, VDemoGreen);
    end;

  for I := 0 to Length(FInd) - 1 do
    if (FInd[I].Kind = kdScratch) and FInd[I].Found then
      begin
        F := 2.6 * FInd[I].No;
        Zx := X0 + Round(Min(252.0, F) / 252 * (X1 - X0));
        Zy := Y1 - Round(Min(100, FInd[I].No) / 100.0 * (Y1 - Y0));
        C.FillRect(Zx - 4, Zy - 4, Zx + 4, Zy + 4, KindColor(FInd[I].Kind));
        C.DrawText(IntToStr(I + 1), Zx + 9, Zy - 8, 10, VDemoText);
        if Abs(FInd[I].S0 - FInd[I].S1) > 10 then
            C.DrawText(Format('%d→%d', [FInd[I].S0, FInd[I].S1]), Zx + 9, Zy + 8,
              9, VDemoRed);
      end;

  C.DrawText('横轴通量、纵轴号。亮线是 S = F / 2.6。', 48, 566, 11, VDemoMuted);
  C.DrawText('灰线是「量出宽度再查表」：40 号以上系统性偏低，', 48, 590, 11, VDemoAmber);
  C.DrawText('因为宽而浅的划痕被它读成细划痕。', 48, 614, 11, VDemoAmber);

  Card(C, 748, 96, 668, 250, '为什么不能用宽度', '同一个号，可以有很多宽度', VDemoRed);
  C.DrawText('一条 3 µm 宽、边缘崩碎的划痕，散射强过一条 20 µm', 766, 148, 11, VDemoText);
  C.DrawText('宽的光滑划痕。规格书写「视觉等效」，正因为如此。', 766, 170, 11, VDemoText);
  C.DrawText('像素把宽度与散射系数乘在一起：', 766, 200, 11, VDemoMuted);
  C.DrawText('g − bg = k · w · ρ　，w 与 ρ 不可分离。', 766, 226, 12, VDemoAmber);
  C.DrawText('所以只保留沿长度的积分，再除以长度。', 766, 254, 11, VDemoMuted);
  C.DrawText('代价：背景必须逐点估计，否则号随曲率漂两倍。', 766, 284, 11, VDemoMuted);
  C.DrawText('本演示：40 px 小块取 40 分位，再双线性插值。', 766, 306, 11, VDemoMuted);

  Card(C, 748, 358, 668, 286, '八处的读数', '', VDemoBlue);
  C.DrawText('号', 766, 400, 11, VDemoMuted);
  C.DrawText('类型', 806, 400, 11, VDemoMuted);
  C.DrawText('F', 880, 400, 11, VDemoMuted);
  C.DrawText('0° 灯', 940, 400, 11, VDemoMuted);
  C.DrawText('90° 灯', 1012, 400, 11, VDemoMuted);
  C.DrawText('采信', 1092, 400, 11, VDemoMuted);
  C.DrawText('这一行在说什么', 1166, 400, 11, VDemoMuted);
  for I := 0 to Length(FInd) - 1 do
    begin
      Py := 430 + I * 26;
      C.DrawText(IntToStr(I + 1), 766, Py, 10, VDemoText);
      C.DrawText(KindName(FInd[I].Kind), 806, Py, 10, KindColor(FInd[I].Kind));
      if FInd[I].Kind = kdScratch then
          C.DrawText(Format('%.0f', [2.6 * FInd[I].No]), 880, Py, 10, VDemoMuted)
      else
          C.DrawText('-', 880, Py, 10, VDemoMuted);
      C.DrawText(IntToStr(FInd[I].S0), 940, Py, 10,
        ColIf(FInd[I].Weak0, VDemoMuted, VDemoText));
      C.DrawText(IntToStr(FInd[I].S1), 1012, Py, 10,
        ColIf(FInd[I].Weak1, VDemoMuted, VDemoText));
      if FInd[I].Kind = kdChip then
          C.DrawText('-', 1092, Py, 10, VDemoMuted)
      else
          C.DrawText(IntToStr(FInd[I].No), 1092, Py, 10, VDemoAmber);
      if FInd[I].Weak0 then
          C.DrawText('弱', 966, Py, 9, VDemoMuted);
      if FInd[I].Weak1 then
          C.DrawText('弱', 1038, Py, 9, VDemoMuted);
      if FInd[I].Kind = kdChip then
          Why2 := '崩边没有号，只有位置'
      else if FInd[I].Kind = kdPit then
        begin
          if FInd[I].Lift then
              Why2 := '同区第二个，升一档'
          else
              Why2 := '号是面积，不随灯变';
        end
      else if FInd[I].Weak0 or FInd[I].Weak1 then
          Why2 := '一向通量，一向只剩影子'
      else
          Why2 := '两向都够，号取大的那个';
      C.DrawText(Why2, 1166, Py, 10, VDemoMuted);
    end;
  C.DrawText('弱 = 该向因子 < 0.68，读数已被压扁，只作存在性证据。', 766, 630, 9,
    VDemoMuted);
end;

procedure TScratchScene.Page3(const C: TLearnCanvas; const W, H: Integer);
var
  I, X0, X1, Y, Zx, Zy, N2, LimI: Integer;
begin
  DeckHeader(C, W, 3, ScratchPageCount, '两条尺',
    '划痕看 S、麻点看 D，两个限，两套区',
    '中心 60-40 · 边缘 80-60',
    '号一样，区不同，结论相反。', VDemoAmber);

  Card(C, 24, 96, 700, 548, '两条独立的尺', '尺上的刻度是限，不是建议', VDemoAmber);
  X0 := 88;
  X1 := 636;

  { the scratch ruler }
  Y := 200;
  C.DrawText('划痕号 S', 88, 146, 11, VDemoText);
  C.DrawText('上排中心 · 下排边缘', 190, 146, 9, VDemoMuted);
  C.LineF(X0, Y, X1, Y, VDemoGrid, False);
  for I := 0 to 4 do
    begin
      Zx := X0 + Round(I * (X1 - X0) / 4);
      C.LineF(Zx, Y, Zx, Y + 5, VDemoGrid, False);
      C.DrawText(IntToStr(I * 25), Zx - 8, Y + 8, 10, VDemoMuted);
    end;
  Zx := X0 + Round(60 / 100 * (X1 - X0));
  C.LineF(Zx, 150, Zx, 320, VDemoAmber, True);
  C.DrawText('中心限 60', Zx + 4, 150, 10, VDemoAmber);
  Zx := X0 + Round(80 / 100 * (X1 - X0));
  C.LineF(Zx, 150, Zx, 320, VDemoBlue, True);
  C.DrawText('边缘限 80', Zx + 4, 168, 10, VDemoBlue);

  for I := 0 to Length(FInd) - 1 do
    if FInd[I].Kind = kdScratch then
      begin
        Zx := X0 + Round(Min(100, FInd[I].No) / 100.0 * (X1 - X0));
        if FInd[I].Zone = znCenter then
            Zy := Y - 22
        else
            Zy := Y + 18;
        C.FillRect(Zx - 4, Zy - 4, Zx + 4, Zy + 4,
          ColIf(FInd[I].Zone = znCenter, VDemoAmber, VDemoBlue));
        C.DrawText(IntToStr(I + 1), Zx + 7, Zy - 6, 10, VDemoText);
      end;
  C.DrawText('上排中心、下排边缘；2 号站在 80 上，中心限只有 60。', 88, 296, 10,
    VDemoMuted);

  { the dig ruler }
  Y := 424;
  C.DrawText('麻点号 D', 88, 366, 11, VDemoText);
  C.DrawText('上排中心 · 下排边缘', 190, 366, 9, VDemoMuted);
  C.LineF(X0, Y, X1, Y, VDemoGrid, False);
  for I := 0 to 4 do
    begin
      Zx := X0 + Round(I * (X1 - X0) / 4);
      C.LineF(Zx, Y, Zx, Y + 5, VDemoGrid, False);
      C.DrawText(IntToStr(I * 20), Zx - 8, Y + 8, 10, VDemoMuted);
    end;
  Zx := X0 + Round(40 / 80.0 * (X1 - X0));
  C.LineF(Zx, 372, Zx, 540, VDemoAmber, True);
  C.DrawText('中心限 40', Zx + 4, 372, 10, VDemoAmber);
  Zx := X0 + Round(60 / 80.0 * (X1 - X0));
  C.LineF(Zx, 372, Zx, 540, VDemoBlue, True);
  C.DrawText('边缘限 60', Zx + 4, 390, 10, VDemoBlue);

  for I := 0 to Length(FInd) - 1 do
    if (FInd[I].Kind = kdPit) or (FInd[I].Kind = kdCoat) then
      begin
        Zx := X0 + Round(Min(80, FInd[I].No) / 80.0 * (X1 - X0));
        if FInd[I].Zone = znCenter then
            Zy := Y - 22
        else
            Zy := Y + 18;
        C.FillRect(Zx - 4, Zy - 4, Zx + 4, Zy + 4,
          ColIf(FInd[I].Zone = znCenter, VDemoAmber, VDemoBlue));
        C.DrawText(IntToStr(I + 1), Zx + 7, Zy - 6, 10, VDemoText);
      end;
  C.DrawText('两只 40 号在中心并列，各自贴线，合起来就超了（密度修正）。', 88, 516, 10,
    VDemoMuted);

  C.DrawText('划痕与麻点是两条独立的尺，不能互相折算；窗口是两个限的交集。', 48, 588, 11,
    VDemoText);

  Card(C, 748, 96, 668, 250, '两套规格差在哪', '同一只 60 号：边缘合格，中心报废', VDemoRed);
  C.DrawText('中心区（Φ27 以内）：划痕 60、麻点 40。', 766, 148, 11, VDemoText);
  C.DrawText('边缘区（Φ27..Φ54）：划痕 80、麻点 60。', 766, 172, 11, VDemoText);
  C.DrawText('所以区域判定必须先做：号一样，结论相反。', 766, 200, 11, VDemoAmber);
  C.DrawText('3 号在边缘是 60 号——挪到中心就是报废。', 766, 226, 11, VDemoMuted);
  C.DrawText('跨区的划痕按更严那一侧判号，长度按像素拆两段。', 766, 254, 11, VDemoMuted);

  Card(C, 748, 358, 668, 286, '八处落位', '', VDemoBlue);
  C.DrawText('号', 766, 400, 11, VDemoMuted);
  C.DrawText('类型', 806, 400, 11, VDemoMuted);
  C.DrawText('区域', 880, 400, 11, VDemoMuted);
  C.DrawText('这区两个限', 956, 400, 11, VDemoMuted);
  C.DrawText('号值', 1052, 400, 11, VDemoMuted);
  C.DrawText('离限', 1108, 400, 11, VDemoMuted);
  C.DrawText('结论', 1196, 400, 11, VDemoMuted);
  for I := 0 to Length(FInd) - 1 do
    begin
      Zy := 430 + I * 26;
      C.DrawText(IntToStr(I + 1), 766, Zy, 10, VDemoText);
      C.DrawText(KindName(FInd[I].Kind), 806, Zy, 10, KindColor(FInd[I].Kind));
      C.DrawText(ZoneName(FInd[I].Zone), 880, Zy, 10, VDemoText);
      if FInd[I].Zone = znCenter then
          C.DrawText('S 60 · D 40', 956, Zy, 10, VDemoAmber)
      else if FInd[I].Zone = znEdge then
          C.DrawText('S 80 · D 60', 956, Zy, 10, VDemoBlue)
      else
          C.DrawText('不判', 956, Zy, 10, VDemoMuted);
      C.DrawText(IntToStr(FInd[I].No), 1058, Zy, 10, VDemoText);
      { how far from the limit, signed: the point of the page is that the same
        60 is legal on the rim and scrap in the middle }
      if FInd[I].Zone = znOutside then
          C.DrawText('-', 1108, Zy, 10, VDemoMuted)
      else
        begin
          if FInd[I].Kind = kdPit then
            begin
              if FInd[I].Zone = znCenter then
                  LimI := 40
              else
                  LimI := 60;
            end
          else
            begin
              if FInd[I].Zone = znCenter then
                  LimI := 60
              else
                  LimI := 80;
            end;
          N2 := FInd[I].No - LimI;
          if N2 > 0 then
              C.DrawText('+' + IntToStr(N2), 1108, Zy, 10, VDemoRed)
          else
              C.DrawText(IntToStr(N2), 1108, Zy, 10, VDemoGreen);
        end;
      C.DrawText(ExitShortName(FInd[I].Exit), 1196, Zy, 10,
        ExitColor(FInd[I].Exit));
      if FInd[I].Lift then
          C.DrawText('密度', 1280, Zy, 9, VDemoAmber);
    end;
end;

procedure TScratchScene.Page4(const C: TLearnCanvas; const W, H: Integer);
var
  I, Px, Py, Cx, Cy, R: Integer;
begin
  DeckHeader(C, W, 4, ScratchPageCount, '区域与累计',
    '长度是账本：一条 40 号不超标，两条加起来超',
    '中心区长度上限 6.75 mm（1/4 直径）',
    '这是「取最大号」最容易被罚的地方。', VDemoAmber);

  Card(C, 24, 96, 620, 548, '俯视：区与位置', '同心圆是规格边界，不是装饰', VDemoBlue);
  Cx := 292;
  Cy := 324;
  R := 182;
  Ring(C, Cx, Cy, R, VDemoGrid, False);
  Ring(C, Cx, Cy, Round(R * RAperture / RLens), VDemoBlue, True);
  Ring(C, Cx, Cy, Round(R * RClear / RLens), VDemoAmber, True);
  Ring(C, Cx, Cy, Round(R * RSlim / RLens), VDemoMuted, True);
  { 24 and 27 differ by 8 px at this scale: pointing labels at them is a lie,
    so the rings are named once in a legend beside the drawing }
  C.DrawText('规格边界', Cx + R + 22, 216, 11, VDemoText);
  C.DrawText('Φ54 通光', Cx + R + 22, 246, 10, VDemoBlue);
  C.DrawText('边缘 80 / 麻点 60', Cx + R + 22, 264, 9, VDemoMuted);
  C.DrawText('Φ27 中心', Cx + R + 22, 296, 10, VDemoAmber);
  C.DrawText('划痕 60 / 麻点 40', Cx + R + 22, 314, 9, VDemoMuted);
  C.DrawText('Φ24 降级口', Cx + R + 22, 346, 10, VDemoMuted);
  C.DrawText('切到它，4 号就不在件上', Cx + R + 22, 364, 9, VDemoMuted);
  C.DrawText('灰圈 = 镜片轮廓 60 mm', Cx + R + 22, 400, 9, VDemoGrid);

  for I := 0 to DefN - 1 do
    begin
      Px := Cx + Round((FDef[I].X - ScrCx) * R / RLens);
      Py := Cy + Round((FDef[I].Y - ScrCy) * R / RLens);
      C.FillRect(Px - 5, Py - 5, Px + 5, Py + 5, KindColor(FDef[I].TruthKind));
      C.DrawText(IntToStr(I + 1), Px + 8, Py - 14, 10, VDemoText);
    end;

  C.DrawText(Format('1 号 %.1f mm 与 2 号 %.1f mm 同在中心区：累计 %.2f > 6.75。',
    [FInd[0].LenMM, FInd[1].LenMM, FCenterCum]), 48, 552, 11, VDemoText);
  C.DrawText('1 号单看合格（40 < 60）；2 号本来就报废（80 > 60）。', 48, 576, 11,
    VDemoAmber);
  C.DrawText('2 号把账推过线，1 号被这笔账拖成返修——这就是累计的意义。', 48, 600, 11,
    VDemoMuted);

  Card(C, 664, 96, 752, 236, '长度账', '按区分账，跨区按像素拆', VDemoAmber);
  C.DrawText('中心区', 682, 148, 11, VDemoText);
  Bar(C, 760, 146, 380, 16, FCenterCum / 10, ColIf(FCenterCum > CumLimit,
    VDemoRed, VDemoGreen));
  C.DrawText(Format('%.1f / 6.75 mm', [FCenterCum]), 1150, 148, 11,
    ColIf(FCenterCum > CumLimit, VDemoRed, VDemoGreen));
  C.DrawText('边缘区', 682, 190, 11, VDemoText);
  Bar(C, 760, 188, 380, 16, FEdgeCum / 12, VDemoGreen);
  C.DrawText(Format('%.1f / 10.0 mm', [FEdgeCum]), 1150, 190, 11, VDemoGreen);
  C.DrawText('三条 30 号各 2.5 mm 合计 7.5 mm，比一条 40 号 4 mm 更该拒。', 682, 232,
    11, VDemoAmber);
  C.DrawText('「取最大号」会放过它：每一条都不超 60。', 682, 256, 11, VDemoMuted);
  C.DrawText('反过来，一条划痕被磨点断成两截，不缝合就少算 2 mm。', 682, 280, 11,
    VDemoMuted);

  Card(C, 664, 348, 752, 296, '缝合：一条划痕不能算成两条',
    '端点 ≤ 12 px、走向差 ≤ 15°、同一盏灯', VDemoRed);
  C.DrawText('1 号被画成两段：2.2 mm + 2.4 mm，中间 4 px 磨点。', 682, 400, 11,
    VDemoText);
  C.DrawText('不缝合时：条数 +1、长度少算、号因分母变小而虚高。', 682, 424, 11,
    VDemoText);
  C.DrawText(Format('本次缝合 %d 次（两盏灯各一次）。', [FMerge]), 682, 452, 11,
    VDemoAmber);
  C.DrawText('缝完的 1 号：4.6 mm、40 号，单条合格，进累计。', 682, 476, 11,
    VDemoMuted);
  C.DrawText('跨灯不缝：两盏灯看到的是同一处的两个证据，走取大。', 682, 506, 11,
    VDemoMuted);
  C.DrawText('缝与并是两件事：混在一起会把 2 号和 3 号并成一处。', 682, 530, 11,
    VDemoMuted);
  C.DrawText('所以先按灯分开，再按几何缝，最后按位置跨灯合并。', 682, 556, 11,
    VDemoMuted);

end;

procedure TScratchScene.Page5(const C: TLearnCanvas; const W, H: Integer);
var
  I, X0, Y0, S, Px, Py, Qx, Qy, N0, N1, Kq: Integer;
  QCnt: array [0 .. 3] of Integer;
begin
  for I := 0 to 3 do
      QCnt[I] := 0;
  DeckHeader(C, W, 5, ScratchPageCount, '两盏灯',
    '一个方向看得见，不算看见',
    'A(θ) = 0.25 + 0.75 |sin θ|　θ 是走向与光向的夹角',
    '平行光的划痕，号会掉到四分之一。', VDemoRed);

  Card(C, 24, 96, 700, 548, '2×2：两盏灯各自看见没有',
    '右下角那个象限是空的，那是好事', VDemoRed);
  X0 := 150;
  Y0 := 200;
  S := 280;
  C.LineF(X0, Y0 + S, X0 + S, Y0 + S, VDemoGrid, False);
  C.LineF(X0, Y0, X0, Y0 + S, VDemoGrid, False);
  C.LineF(X0 + S, Y0, X0 + S, Y0 + S, VDemoGrid, False);
  C.LineF(X0, Y0, X0 + S, Y0, VDemoGrid, False);
  C.LineF(X0 + S div 2, Y0, X0 + S div 2, Y0 + S, VDemoGrid, False);
  C.LineF(X0, Y0 + S div 2, X0 + S, Y0 + S div 2, VDemoGrid, False);
  C.DrawText('90° 读数可信 ↑', X0 + 4, Y0 - 24, 10, VDemoAmber);
  C.DrawText('0° 压扁 ←', X0 - 78, Y0 + S - 6, 10, VDemoMuted);
  C.DrawText('0° 可信 →', X0 + S + 10, Y0 + S - 6, 10, VDemoAmber);
  C.DrawText('只有 90° 可信', X0 + 6, Y0 + 6, 10, VDemoRed);
  C.DrawText('两向都可信', X0 + S div 2 + 6, Y0 + 6, 10, VDemoMuted);
  C.DrawText('两向都压扁 → 补拍', X0 + 6, Y0 + S div 2 + 6, 10, VDemoMuted);
  C.DrawText('只有 0° 可信', X0 + S div 2 + 6, Y0 + S div 2 + 6, 10, VDemoMuted);

  N0 := 0;
  N1 := 0;
  for I := 0 to Length(FInd) - 1 do
    if FInd[I].Kind <> kdChip then
      begin
        Qx := Ord(not FInd[I].Weak0);
        Qy := Ord(not FInd[I].Weak1);
        if Qx = 0 then Inc(N0);
        if Qy = 0 then Inc(N1);
        { a fixed two-column lattice inside each quadrant: the same settle as a
          scatter, but the numbers never land on each other }
        Kq := Qy * 2 + Qx;
        Inc(QCnt[Kq]);
        Px := X0 + 26 + Qx * (S div 2) + ((QCnt[Kq] - 1) mod 2) * 42;
        Py := Y0 + (1 - Qy) * (S div 2) + 42 + ((QCnt[Kq] - 1) div 2) * 34;
        C.FillRect(Px - 5, Py - 5, Px + 5, Py + 5,
          ColIf(FInd[I].Zone = znCenter, VDemoAmber, VDemoBlue));
        C.DrawText(IntToStr(I + 1), Px + 8, Py - 14, 10, VDemoText);
      end;

  { a legend, because eight squares with numbers mean nothing on their own }
  C.DrawText('图例', X0 + S + 24, Y0 - 2, 11, VDemoText);
  C.FillRect(X0 + S + 26, Y0 + 26, X0 + S + 36, Y0 + 36, VDemoAmber);
  C.DrawText('中心区', X0 + S + 44, Y0 + 24, 10, VDemoMuted);
  C.FillRect(X0 + S + 26, Y0 + 52, X0 + S + 36, Y0 + 62, VDemoBlue);
  C.DrawText('边缘区', X0 + S + 44, Y0 + 50, 10, VDemoMuted);
  C.DrawText('数字是行号，', X0 + S + 22, Y0 + 90, 10, VDemoMuted);
  C.DrawText('与表一致。', X0 + S + 22, Y0 + 112, 10, VDemoMuted);
  C.DrawText('崩边没有号，', X0 + S + 22, Y0 + 152, 10, VDemoMuted);
  C.DrawText('不进这张图。', X0 + S + 22, Y0 + 174, 10, VDemoMuted);

  C.DrawText('横轴 0° 灯、纵轴 90° 灯；格子说的是读数可不可信，不是看不看得见。', 48, 504, 11,
    VDemoMuted);
  C.DrawText('两向都可信的，号取大；只有一向可信的，另一向的读数只证明存在。', 48, 528, 11,
    VDemoAmber);
  C.DrawText('2 号落在「只有 90° 可信」，3 号落在「只有 0° 可信」：各有一列读的是压扁值。',
    48, 552, 11, VDemoText);
  C.DrawText('「两向都压扁」那一格是空的：本次没有一处连压扁值都读不出来。', 48, 576, 11,
    VDemoMuted);

  Card(C, 744, 96, 672, 246, '因子表', '同一个 80 号，角度不同读数不同', VDemoAmber);
  C.DrawText('夹角 0°', 762, 148, 11, VDemoText);
  C.DrawText('因子 0.25 → 读数 20', 852, 148, 11, VDemoRed);
  C.DrawText('夹角 30°', 762, 176, 11, VDemoText);
  C.DrawText('因子 0.63 → 读数 50', 852, 176, 11, VDemoAmber);
  C.DrawText('夹角 60°', 762, 204, 11, VDemoText);
  C.DrawText('因子 0.90 → 读数 72', 852, 204, 11, VDemoGreen);
  C.DrawText('夹角 90°', 762, 232, 11, VDemoText);
  C.DrawText('因子 1.00 → 读数 80', 852, 232, 11, VDemoGreen);
  C.DrawText('0.68 是分界：低于它，方向修正会同时把噪声放大 1.5 倍，', 762, 266, 10,
    VDemoMuted);
  C.DrawText('读数不再可信，只能当「这处存在」的证据。', 762, 286, 10, VDemoMuted);

  Card(C, 744, 354, 672, 290, '单向会怎样', '', VDemoRed);
  C.DrawText(Format('只开 0° 灯：%d 处会被放行。', [FOneWay]), 762, 400, 12, VDemoRed);
  C.DrawText('2 号：真值 80，0° 只读到 20，中心限 60 → 会被判「合格」。', 762, 426, 11,
    VDemoText);
  C.DrawText('3 号：真值 60，0° 读到 60，边缘限 80 → 合格，但这是碰巧。', 762, 450,
    11, VDemoMuted);
  C.DrawText('1 号：45°，两灯因子都是 0.78，两向一致，不受影响。', 762, 474, 11,
    VDemoMuted);
  C.DrawText('结论：不是精度差一点，是报废被读成合格。', 762, 502, 11, VDemoAmber);
  C.DrawText('所以缺一向时只出一条出口：补拍。', 762, 530, 11, VDemoText);
  C.DrawText(Format('两向都可信 %d 处，只有一向可信 %d 处。', [FHits - 1 - N0 - N1, N0 + N1]),
    762, 558, 10, VDemoMuted);
end;

procedure TScratchScene.Page6(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y: Integer;
begin
  DeckHeader(C, W, 6, ScratchPageCount, '出口',
    '五条出口，没有一条叫「大概没问题」',
    '合格 / 降级改口径 / 返修抛光 / 报废 / 补拍',
    '最后一条的存在，是这个系统诚实的地方。', VDemoAmber);

  Card(C, 24, 100, 268, 320, '合格', '两条都达标，累计也在预算内', VDemoGreen);
  C.DrawText(Format('%d 处', [FExitCount[exPass]]), 44, 150, 22, VDemoGreen);
  C.DrawTextFit('3 号 · 边缘 60 号，限 80', 44, 196, 11, 280, VDemoText);
  C.DrawTextFit('5 号 · 边缘麻点 60，限 60', 44, 220, 11, 280, VDemoText);
  C.DrawTextFit('8 号 · 崩边，只报不计', 44, 244, 11, 280, VDemoText);
  C.DrawTextFit('「不计」也要报：不报等于没看见。', 44, 300, 10, 280, VDemoMuted);
  C.DrawTextFit('号在限内，账也没超。', 44, 344, 10, 280, VDemoGreen);

  Card(C, 304, 100, 268, 320, '降级改口径', '切小一号，缺陷就不在零件上', VDemoBlue);
  C.DrawText(Format('%d 处', [FExitCount[exDown]]), 324, 150, 22, VDemoBlue);
  C.DrawTextFit('4 号 · 中心麻点 60，r=12.4', 324, 196, 11, 560, VDemoText);
  C.DrawTextFit('缩到 Φ24（r=12）整颗切掉', 324, 220, 11, 560, VDemoText);
  C.DrawTextFit('现场最常走的一条路：', 324, 268, 11, 560, VDemoAmber);
  C.DrawTextFit('不返修、不报废，改规格交付。', 324, 292, 11, 560, VDemoAmber);
  C.DrawTextFit('麻烦在「位置」，不是件本身不行。', 324, 344, 10, 560, VDemoBlue);

  Card(C, 584, 100, 268, 320, '返修（抛光）', '浅的、局部的，抛得掉', VDemoAmber);
  C.DrawText(Format('%d 处', [FExitCount[exRework]]), 604, 150, 22, VDemoAmber);
  C.DrawTextFit('1 号 · 单条 40 合格，被账拖下水', 604, 196, 11, 840, VDemoText);
  C.DrawTextFit('6、7 号 · 各 40，单只贴线', 604, 220, 11, 840, VDemoText);
  C.DrawTextFit('同区两只 → 升档 60，超中心限', 604, 244, 11, 840, VDemoText);
  C.DrawTextFit('抛光只承诺号能降，不承诺降多少。', 604, 300, 10, 840, VDemoMuted);
  C.DrawTextFit('号超了，但玻璃还在。', 604, 344, 10, 840, VDemoAmber);

  Card(C, 864, 100, 268, 320, '报废', '过了限，且没有更便宜的路', VDemoRed);
  C.DrawText(Format('%d 处', [FExitCount[exScrap]]), 884, 150, 22, VDemoRed);
  C.DrawTextFit('2 号 · 中心 80 号，限 60', 884, 196, 11, 1120, VDemoText);
  C.DrawTextFit('它在 0° 灯下只有 20——', 884, 220, 11, 1120, VDemoText);
  C.DrawTextFit('所以「报废」这两个字，', 884, 268, 11, 1120, VDemoRed);
  C.DrawTextFit('是第二盏灯挣来的。', 884, 292, 11, 1120, VDemoRed);
  C.DrawTextFit('返修与降级都救不回来时才走。', 884, 344, 10, 1120, VDemoRed);

  Card(C, 1144, 100, 272, 320, '补拍', '缺一向时唯一诚实的出口', VDemoMuted);
  C.DrawText(Format('%d 处', [FExitCount[exCT]]), 1164, 150, 22, VDemoMuted);
  C.DrawTextFit('本次两向齐全，所以是 0', 1164, 196, 11, 1404, VDemoText);
  C.DrawTextFit('但这条出口必须留着：', 1164, 220, 11, 1404, VDemoText);
  C.DrawTextFit('掉一盏灯、某向信噪比不够，', 1164, 244, 11, 1404, VDemoAmber);
  C.DrawTextFit('整片出「不可判 · 需补拍」，', 1164, 268, 11, 1404, VDemoAmber);
  C.DrawTextFit('而不是拿单向数据凑一个合格。', 1164, 292, 11, 1404, VDemoAmber);
  C.DrawTextFit('代价是往返，收益是不说谎。', 1164, 344, 10, 1404, VDemoMuted);

  Card(C, 24, 436, 700, 208, '四条坦白', '', VDemoAmber);
  C.DrawTextFit('1. 号是视觉等效量，不是物理尺寸；2.6 的系数换设备要重标。', 44, 470, 11,
    700, VDemoText);
  C.DrawTextFit('2. 深度测不了：能不能抛掉，只看号与类型，不给保证。', 44, 496, 11,
    700, VDemoText);
  C.DrawTextFit('3. 崩边只判存在与否，不判深度与延伸。', 44, 522, 11, 700, VDemoText);
  C.DrawTextFit('4. 只做两向暗场：镀膜点与麻点靠亮度、圆度分，真产线要上偏振。', 44, 548,
    11, 700, VDemoText);

  Card(C, 744, 436, 672, 208, '这一件最后怎么处置', '', VDemoBlue);
  C.DrawText('号', 762, 468, 10, VDemoMuted);
  C.DrawText('区', 792, 468, 10, VDemoMuted);
  C.DrawText('号值', 866, 468, 10, VDemoMuted);
  C.DrawText('出口', 916, 468, 10, VDemoMuted);
  C.DrawText('号', 1092, 468, 10, VDemoMuted);
  C.DrawText('区', 1122, 468, 10, VDemoMuted);
  C.DrawText('号值', 1196, 468, 10, VDemoMuted);
  C.DrawText('出口', 1246, 468, 10, VDemoMuted);
  for I := 0 to Length(FInd) - 1 do
    begin
      X := 762 + (I div 4) * 330;
      Y := 496 + (I mod 4) * 26;
      C.DrawText(IntToStr(I + 1), X, Y, 10, VDemoText);
      C.DrawText(ZoneName(FInd[I].Zone), X + 30, Y, 10, VDemoText);
      C.DrawText(IntToStr(FInd[I].No), X + 104, Y, 10, VDemoAmber);
      C.DrawText(ExitShortName(FInd[I].Exit), X + 154, Y, 10,
        ExitColor(FInd[I].Exit));
    end;
  C.DrawText(Format('件级判定：%s', [FVerdict]), 762, 606, 12, VDemoRed);
end;

end.
