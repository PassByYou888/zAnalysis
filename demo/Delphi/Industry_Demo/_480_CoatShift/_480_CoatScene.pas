unit _480_CoatScene;

{

  480 - the same lens photographed twice, before and after coating, and the
  question is not "what grade is it" but "is it still the same part".

  Four facts drive the pages, and the first one is the whole demo:

    a fixed threshold is a fixed exposure  - the coating drops the surface
                                  reflectance, so every defect comes back 38 per
                                  cent weaker.  Grade those raw readings and all
                                  seven old defects look one grade better: the
                                  coating "cured" the part.  The gain has to be
                                  taken off the clean annulus first.
    two shots are not the same frame   - the loader repeats to a few pixels and
                                  a fraction of a degree.  Without registration
                                  every defect is 13 px from itself, so seven
                                  look lost and seven look new - and the three
                                  fiducials become three brand new defects.
    same place means three things      - position, shape and number.  A scratch
                                  that got shallower is the same defect, lighter.
                                  A pinhole that was not there is a new defect,
                                  whatever its shape says.
    a new defect outranks a better number - the coating filled scratch 3 by one
                                  grade and punched a pinhole.  A judge that
                                  only compares numbers reports "better" and
                                  ships it.

  The image is synthetic on purpose: a deterministic LCG, no photograph.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.Types,
  Winapi.Windows, Vcl.Imaging.pngimage,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit, _480_CoatDeck;

const
  CoatPageCount = 6;
  { 40 mm across 800 px: a 0.11 mm pinhole is two pixels wide }
  CImg = 800;
  PxMM = 0.05;
  Ccx = 400;
  Ccy = 400;
  RLens = 380;
  RFid = 330;
  DefN = 8;
  FidN = 3;
  NoiseA = 2.4;
  NoiseB = 2.1;
  { the coated surface reflects less: this is what the gain estimator has to
    find without being told, and what a raw threshold silently divides by }
  GainTrue = 0.62;
  RotTrue = 0.42;
  ShiftX = 11.4;
  ShiftY = -6.8;
  SevLo = 12.0;
  Sev1 = 25.0;
  Sev2 = 45.0;
  Sev3 = 75.0;
  TilePx = 40;

type
  TKind = (kdScratch, kdPit, kdChip, kdCoat, kdFid, kdNone);
  TCls = (tcStable, tcHeavier, tcLighter, tcNew, tcLost, tcNone);
  TExit = (exPass, exCoat, exDrift, exScrap, exCT);

  TDefect = record
    X, Y: Double;
    Ang: Double;
    Len: Double;
    R: Double;
    Peak: Double;
    Kind: TKind;
    { how much of it survives the coating: 1 leaves it alone, 0.72 is a shallow
      scratch the film partly fills, 0 was not there at all }
    Fill: Double;
  end;

  TBlob = record
    Cx, Cy: Double;
    Area: Integer;
    Peak: Double;
    Len, Minor, Ang: Double;
    Kind: TKind;
    Sev: Integer;
    Used: Boolean;
  end;

  TPair = record
    Ax, Ay, Bx, By: Double;
    Kind: TKind;
    ASev, BSev, NaiveSev: Integer;
    Cls: TCls;
    Plant: Integer;
    Found: Boolean;
  end;

  TCoatScene = class
  private
    FLuma: array [0 .. 1] of TArray<Byte>;
    FWarp: TArray<Byte>;
    FRas: array [0 .. 2] of TMRaster;
    FDef: array [0 .. DefN - 1] of TDefect;
    FA: array [0 .. FidN - 1] of TPointF;
    FB: array [0 .. FidN - 1] of TPointF;
    FBlobA, FBlobB, FBlobNaive: TArray<TBlob>;
    FPa: TArray<TPair>;
    FSeed: Cardinal;
    FGain, FRot, FTx, FTy, FRegErr: Double;
    FFidOK: Integer;
    FStable, FLighter, FHeavier, FNew, FLost: Integer;
    FNaiveNew, FNaiveLost, FNaiveDown: Integer;
    FExitCount: array [TExit] of Integer;
    FVerdict: string;
    FFrameMs: Double;
    FReport: string;
    function NextRand: Double;
    procedure BuildDefects;
    procedure BuildFace(const Idx: Integer);
    procedure StampRidge(const Idx: Integer; const Bx, By, Ang: Double;
      const T0, T1, Amp: Double);
    procedure StampDot(const Idx: Integer; const Bx, By, R, Amp: Double);
    procedure FindFiducials;
    procedure FitRigid;
    procedure EstimateGain;
    procedure WarpB;
    procedure BuildBg(const Src: TArray<Byte>; out Bg: TArray<Double>);
    procedure Detect(const Src: TArray<Byte>; const SkipFid: Boolean;
      out Lst: TArray<TBlob>);
    function SevOf(const Peak: Double): Integer;
    function NearFid(const X, Y: Double): Integer;
    procedure PairUp;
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
function ClsName(const C: TCls): string;
function ClsShort(const C: TCls): string;
function ClsColor(const C: TCls): TRColor;
function ExitName(const E: TExit): string;
function ExitShort(const E: TExit): string;
function ExitColor(const E: TExit): TRColor;

implementation

{ ---- names ---------------------------------------------------------------- }

function KindName(const K: TKind): string;
begin
  case K of
    kdScratch: Result := '划痕';
    kdPit: Result := '麻点';
    kdChip: Result := '崩边';
    kdCoat: Result := '镀膜点';
    kdFid: Result := '基准点';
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
    kdFid: Result := VDemoGreen;
  else
    Result := VDemoMuted;
  end;
end;

function ClsName(const C: TCls): string;
begin
  case C of
    tcStable: Result := '稳定';
    tcHeavier: Result := '变重';
    tcLighter: Result := '变轻';
    tcNew: Result := '只在镀膜后';
    tcLost: Result := '镀膜前才有';
  else
    Result := '未配';
  end;
end;

function ClsShort(const C: TCls): string;
begin
  case C of
    tcStable: Result := '稳定';
    tcHeavier: Result := '变重';
    tcLighter: Result := '变轻';
    tcNew: Result := '新增';
    tcLost: Result := '丢失';
  else
    Result := '未配';
  end;
end;

function ClsColor(const C: TCls): TRColor;
begin
  case C of
    tcStable: Result := VDemoGreen;
    tcHeavier: Result := VDemoRed;
    tcLighter: Result := VDemoBlue;
    tcNew: Result := VDemoRed;
    tcLost: Result := VDemoAmber;
  else
    Result := VDemoMuted;
  end;
end;

function ExitName(const E: TExit): string;
begin
  case E of
    exPass: Result := '放行';
    exCoat: Result := '返工镀膜';
    exDrift: Result := '重判工艺';
    exScrap: Result := '报废';
  else
    Result := '补拍';
  end;
end;

function ExitShort(const E: TExit): string;
begin
  case E of
    exPass: Result := '放行';
    exCoat: Result := '返工';
    exDrift: Result := '重判';
    exScrap: Result := '报废';
  else
    Result := '补拍';
  end;
end;

function ExitColor(const E: TExit): TRColor;
begin
  case E of
    exPass: Result := VDemoGreen;
    exCoat: Result := VDemoAmber;
    exDrift: Result := VDemoBlue;
    exScrap: Result := VDemoRed;
  else
    Result := VDemoMuted;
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
      C.DrawTextFit(Sub, X + 14, Y + 32, 11, X + W - 12, VDemoMuted);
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

procedure Bar(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Frac: Double; const Col: TRColor);
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoBg);
  if Frac > 0 then
      C.FillRect(X, Y, X + Max(2, Round(W * Min(1, Frac))), Y + H, Col);
end;

function SevColor(const Sev: Integer): TRColor;
begin
  case Sev of
    1: Result := VDemoBlue;
    2: Result := VDemoAmber;
    3: Result := VDemoRed;
    4: Result := $00FF4030;
  else
    Result := VDemoMuted;
  end;
end;

{ ---- the two frames ------------------------------------------------------- }

function TCoatScene.NextRand: Double;
begin
  FSeed := FSeed * 1103515245 + 12345;
  Result := ((FSeed shr 8) and $FFFFFF) / $FFFFFF;
end;

procedure TCoatScene.BuildDefects;
var
  P: array [0 .. DefN - 1] of TDefect;
  I: Integer;
begin
  FillChar(P, SizeOf(P), 0);

  { 1 - 12 mm at 45 deg through the middle.  The strongest thing on the part }
  P[0].X := 300; P[0].Y := 300; P[0].Ang := 45; P[0].Len := 12;
  P[0].Kind := kdScratch; P[0].Peak := 96; P[0].Fill := 1.0;

  { 2 - 6 mm at 100 deg, mid strength }
  P[1].X := 470; P[1].Y := 330; P[1].Ang := 100; P[1].Len := 6;
  P[1].Kind := kdScratch; P[1].Peak := 60; P[1].Fill := 1.0;

  { 3 - 8 mm at 20 deg.  Read in the first shot only: the film fills it a
        little, and the number drops one grade.  This is the one the naive
        judge calls an improvement }
  P[2].X := 250; P[2].Y := 520; P[2].Ang := 20; P[2].Len := 8;
  P[2].Kind := kdScratch; P[2].Peak := 30; P[2].Fill := 0.72;

  { 4 - the big dig, 0.11 mm }
  P[3].X := 560; P[3].Y := 520; P[3].R := 2.2;
  P[3].Kind := kdPit; P[3].Peak := 88; P[3].Fill := 1.0;

  { 5 - a smaller dig }
  P[4].X := 330; P[4].Y := 600; P[4].R := 1.6;
  P[4].Kind := kdPit; P[4].Peak := 50; P[4].Fill := 1.0;

  { 6 - the weakest one that still clears the threshold.  At 1.2 px it fell
        under the eight pixel blob floor in some subpixel phases, so it sits at
        1.6 px: still the faintest thing in the table, still grade two }
  P[5].X := 600; P[5].Y := 250; P[5].R := 1.6;
  P[5].Kind := kdPit; P[5].Peak := 36; P[5].Fill := 1.0;

  { 7 - a chip on the rim at 210 deg: counted, never graded }
  P[6].X := 83; P[6].Y := 217; P[6].R := 12;
  P[6].Kind := kdChip; P[6].Peak := 70; P[6].Fill := 1.0;

  { 8 - the pinhole.  Not in the first shot at all: bare glass has nothing to
        punch through.  Its shape will read as a dig, and that is correct -
        only the pairing can say it is new, and only the pairing decides the
        exit }
  P[7].X := 500; P[7].Y := 430; P[7].R := 1.4;
  P[7].Kind := kdCoat; P[7].Peak := 55; P[7].Fill := 0.0;

  for I := 0 to DefN - 1 do
      FDef[I] := P[I];
end;

procedure TCoatScene.StampRidge(const Idx: Integer; const Bx, By, Ang: Double;
  const T0, T1, Amp: Double);
var
  Ix, Iy, X0, X1, Y0, Y1: Integer;
  Ux, Uy, Px, Py, D, Along, F, V: Double;
begin
  { one pass over the bounding box, one contribution per pixel.  Walking the
    line in one pixel steps and adding at each step lights the same pixel twice
    on a 45 degree scratch, which turns a 96 level mark into a 153 level one -
    the grading ladder then reads one grade high and the demo contradicts its
    own numbers }
  Ux := Cos(Ang);
  Uy := Sin(Ang);
  Px := Bx + T0 * Ux;
  Py := By + T0 * Uy;
  X0 := Round(Px);
  X1 := X0;
  Y0 := Round(Py);
  Y1 := Y0;
  Px := Bx + T1 * Ux;
  Py := By + T1 * Uy;
  X0 := Min(X0, Round(Px));
  X1 := Max(X1, Round(Px));
  Y0 := Min(Y0, Round(Py));
  Y1 := Max(Y1, Round(Py));
  X0 := Max(0, X0 - 3);
  Y0 := Max(0, Y0 - 3);
  X1 := Min(CImg - 1, X1 + 3);
  Y1 := Min(CImg - 1, Y1 + 3);
  for Iy := Y0 to Y1 do
    for Ix := X0 to X1 do
      begin
        Along := (Ix - Bx) * Ux + (Iy - By) * Uy;
        if (Along < T0 - 1) or (Along > T1 + 1) then
            Continue;
        D := Abs(-(Ix - Bx) * Uy + (Iy - By) * Ux);
        if D > 1.5 then
            Continue;
        F := 1 - 0.45 * D / 1.5;
        V := FLuma[Idx][Iy * CImg + Ix] + Amp * F;
        FLuma[Idx][Iy * CImg + Ix] := Max(0, Min(255, Round(V)));
      end;
end;
procedure TCoatScene.StampDot(const Idx: Integer; const Bx, By, R, Amp: Double);
var
  Ix, Iy: Integer;
  D: Double;
begin
  for Iy := Max(0, Round(By - R - 2)) to Min(CImg - 1, Round(By + R + 2)) do
    for Ix := Max(0, Round(Bx - R - 2)) to Min(CImg - 1, Round(Bx + R + 2)) do
      begin
        D := Sqrt(Sqr(Ix - Bx) + Sqr(Iy - By));
        if D <= R then
            FLuma[Idx][Iy * CImg + Ix] := Min(255,
              Round(FLuma[Idx][Iy * CImg + Ix] + Amp * (1 - 0.35 * D / R)))
        else if D <= R + 1.5 then
            FLuma[Idx][Iy * CImg + Ix] := Min(255,
              Round(FLuma[Idx][Iy * CImg + Ix] + Amp * 0.25));
      end;
end;

{ the first frame is bare glass, the second is the same glass after coating:
  dimmer overall, slightly mottled by the film, and mechanically not in the
  same place }
procedure TCoatScene.BuildFace(const Idx: Integer);
var
  Ix, Iy, K, A: Integer;
  R, V, Base, Gain, Dx, Dy, Amp, T0, T1, Bx, By: Double;
begin
  FSeed := $480C0A7 + Cardinal(Idx) * 7919;
  SetLength(FLuma[Idx], CImg * CImg);
  if Idx = 0 then
      Gain := 1.0
  else
      Gain := GainTrue;

  for Iy := 0 to CImg - 1 do
    for Ix := 0 to CImg - 1 do
      begin
        Dx := Ix - Ccx;
        Dy := Iy - Ccy;
        R := Sqrt(Dx * Dx + Dy * Dy);
        if R > RLens then
            Base := 2 + (NextRand - 0.5) * 2 * 1.2
        else
          begin
            Base := 96 + 16 * Exp(-Sqr(R / RLens) * 1.9);
            Base := Base + 1.1 * Sin(R * 0.038 + 0.7);
            { the film is not perfectly even: a slow mottle the pairing has to
              live with, and one more reason a per pixel diff is not evidence }
            if Idx = 1 then
                Base := Base + 4.5 * Sin(Ix * 0.0105) * Cos(Iy * 0.0121);
            Base := Base * Gain;
            Base := Base + (NextRand - 0.5) * 2 *
              (NoiseA + (NoiseB - NoiseA) * Idx);
          end;
        FLuma[Idx][Iy * CImg + Ix] := Max(0, Min(255, Round(Base)));
      end;

  { the three fiducials: they are the only things the two shots have in common
    for certain, so they are the brightest and the roundest }
  if Idx = 0 then
    for K := 0 to FidN - 1 do
      begin
        A := K * 120;
        FA[K].X := Ccx + RFid * Cos(A * Pi / 180);
        FA[K].Y := Ccy + RFid * Sin(A * Pi / 180);
        StampDot(0, FA[K].X, FA[K].Y, 5, 150);
      end
  else
    for K := 0 to FidN - 1 do
      begin
        A := K * 120;
        Dx := Ccx + RFid * Cos(A * Pi / 180) - Ccx;
        Dy := Ccy + RFid * Sin(A * Pi / 180) - Ccy;
        FB[K].X := Ccx + Dx * Cos(RotTrue * Pi / 180) -
          Dy * Sin(RotTrue * Pi / 180) + ShiftX;
        FB[K].Y := Ccy + Dx * Sin(RotTrue * Pi / 180) +
          Dy * Cos(RotTrue * Pi / 180) + ShiftY;
        StampDot(1, FB[K].X, FB[K].Y, 5, 150);
      end;

  { the flaws, drawn as the coating leaves them }
  for K := 0 to DefN - 1 do
    begin
      { a pinhole is a hole in the film: it exists in the second shot only, so
        the fill of zero is a "not yet", not a fainter copy }
      if (Idx = 0) and (FDef[K].Fill <= 0) then
          Continue;
      { the gain scales the defect too: the film changes how much light comes
        back from the flaw, not only from the surface }
      Amp := FDef[K].Peak;
      { where the second loader put this flaw: the same rigid move as the
        fiducials, or the very thing this demo measures would be a lie }
      Bx := FDef[K].X;
      By := FDef[K].Y;
      if Idx = 1 then
        begin
          Amp := Amp * Gain;
          if FDef[K].Fill > 0 then
              Amp := Amp * FDef[K].Fill;
          Dx := Bx - Ccx;
          Dy := By - Ccy;
          Bx := Ccx + Dx * Cos(RotTrue * Pi / 180) -
            Dy * Sin(RotTrue * Pi / 180) + ShiftX;
          By := Ccy + Dx * Sin(RotTrue * Pi / 180) +
            Dy * Cos(RotTrue * Pi / 180) + ShiftY;
        end;
      if FDef[K].Kind = kdScratch then
        begin
          T0 := -FDef[K].Len / PxMM / 2;
          T1 := FDef[K].Len / PxMM / 2;
          StampRidge(Idx, Bx, By, (FDef[K].Ang + Idx * RotTrue) * Pi / 180,
            T0, T1, Amp / 1.0);
        end
      else if FDef[K].Kind = kdChip then
        begin
          for Iy := Max(0, Round(By - 14)) to
            Min(CImg - 1, Round(By + 14)) do
            for Ix := Max(0, Round(Bx - 14)) to
              Min(CImg - 1, Round(Bx + 14)) do
              begin
                Dx := Ix - Bx;
                Dy := Iy - By;
                if Sqr(Dx / 13) + Sqr(Dy / 9) < 1 then
                  begin
                    V := FLuma[Idx][Iy * CImg + Ix] + Amp * 0.8;
                    FLuma[Idx][Iy * CImg + Ix] := Min(255, Round(V));
                  end;
              end;
        end
      else
          StampDot(Idx, Bx, By, Max(1.2, FDef[K].R), Amp);
    end;
end;

{ ---- registration --------------------------------------------------------- }

{ the fiducials are the only correspondence the two shots offer: three dots at
  330 px, bright enough to stand above every flaw }
procedure TCoatScene.FindFiducials;
var
  K, I, N, J, K2: Integer;
  Lst: TArray<TBlob>;
  Cand: array [0 .. 15] of TPointF;
  Ang: array [0 .. 15] of Double;
  X, Y, D, T: Double;
begin
  FFidOK := 0;
  for K := 0 to 1 do
    begin
      Detect(FLuma[K], False, Lst);
      N := 0;
      for I := 0 to Length(Lst) - 1 do
        begin
          if N >= 16 then
              Break;
          { nothing on the part is brighter than a fiducial: the strongest
            scratch is 96, the dots are stamped at 150 on top of the face }
          if (Lst[I].Peak < 110) or (Lst[I].Area > 900) then
              Continue;
          X := Lst[I].Cx - Ccx;
          Y := Lst[I].Cy - Ccy;
          D := Sqrt(X * X + Y * Y);
          if (D < RFid - 40) or (D > RFid + 40) then
              Continue;
          T := ArcTan2(Y, X) * 180 / Pi;
          if T < 0 then
              T := T + 360;
          Cand[N] := PointF(Lst[I].Cx, Lst[I].Cy);
          Ang[N] := T;
          Inc(N);
        end;

      { angle order survives a 0.42 deg rotation: the dots are 120 deg apart,
        so dot 1 is dot 1 in both frames without any matching guesswork }
      for I := 1 to N - 1 do
        begin
          T := Ang[I];
          X := Cand[I].X;
          Y := Cand[I].Y;
          J := I;
          while (J > 0) and (Ang[J - 1] > T) do
            begin
              Ang[J] := Ang[J - 1];
              Cand[J] := Cand[J - 1];
              Dec(J);
            end;
          Ang[J] := T;
          Cand[J] := PointF(X, Y);
        end;

      if N >= FidN then
        begin
          if K = 0 then
            begin
              for I := 0 to FidN - 1 do
                  FA[I] := Cand[I];
              FFidOK := FidN;
            end
          else
            begin
              { the sort key is an angle, and the two frames differ by a few
                pixels: a dot sitting on the 0 degree seam sorts last in one
                frame and first in the other.  Take the correspondence by plain
                distance instead - the dots are 120 degrees apart, so the
                nearest one is never in doubt }
              for I := 0 to FidN - 1 do
                begin
                  J := 0;
                  D := 1E9;
                  for K2 := 0 to FidN - 1 do
                    begin
                      T := Sqr(Cand[K2].X - FA[I].X) + Sqr(Cand[K2].Y - FA[I].Y);
                      if T < D then
                        begin
                          D := T;
                          J := K2;
                        end;
                    end;
                  FB[I] := Cand[J];
                end;
            end;
        end;
    end;
end;
procedure TCoatScene.FitRigid;
var
  K: Integer;
  Da, Sa, Ca, Tx, Ty, Dx, Dy, Ex, Ey: Double;
begin
  { three points, one rigid transform: the rotation is the mean of the three
    angle differences about the fitted centre, the translation is the mean of
    what is left }
  Da := 0;
  for K := 0 to FidN - 1 do
    begin
      Dx := FA[K].X - Ccx;
      Dy := FA[K].Y - Ccy;
      Ex := FB[K].X - Ccx;
      Ey := FB[K].Y - Ccy;
      Da := Da + (ArcTan2(Ey, Ex) - ArcTan2(Dy, Dx));
    end;
  FRot := Da / FidN * 180 / Pi;
  Sa := Sin(FRot * Pi / 180);
  Ca := Cos(FRot * Pi / 180);
  Tx := 0;
  Ty := 0;
  for K := 0 to FidN - 1 do
    begin
      Dx := FA[K].X - Ccx;
      Dy := FA[K].Y - Ccy;
      Tx := Tx + (FB[K].X - (Ccx + Dx * Ca - Dy * Sa));
      Ty := Ty + (FB[K].Y - (Ccy + Dx * Sa + Dy * Ca));
    end;
  FTx := Tx / FidN;
  FTy := Ty / FidN;

  FRegErr := 0;
  for K := 0 to FidN - 1 do
    begin
      Dx := FA[K].X - Ccx;
      Dy := FA[K].Y - Ccy;
      Ex := Ccx + Dx * Ca - Dy * Sa + FTx;
      Ey := Ccy + Dx * Sa + Dy * Ca + FTy;
      FRegErr := Max(FRegErr, Sqrt(Sqr(Ex - FB[K].X) + Sqr(Ey - FB[K].Y)));
    end;
end;

{ the clean annulus is the one place both shots agree there is nothing to see:
  the ratio there is the exposure, and nothing else }
procedure TCoatScene.EstimateGain;
var
  Ix, Iy, N, Acc, Need, Cut, B: Integer;
  R, Dx, Dy, T: Double;
  Hist: array [0 .. 1000] of Integer;
begin
  { a histogram, not a sort: two hundred thousand samples would make the sort
    the slowest thing in the frame, and all this needs is the middle }
  FillChar(Hist, SizeOf(Hist), 0);
  N := 0;
  for Iy := 0 to CImg - 1 do
    for Ix := 0 to CImg - 1 do
      begin
        Dx := Ix - Ccx;
        Dy := Iy - Ccy;
        R := Sqrt(Dx * Dx + Dy * Dy);
        if (R < 210) or (R > 350) then
            Continue;
        if NearFid(Ix, Iy) >= 0 then
            Continue;
        if FLuma[0][Iy * CImg + Ix] < 40 then
            Continue;
        T := FLuma[1][Iy * CImg + Ix] / FLuma[0][Iy * CImg + Ix];
        if (T < 0.5) or (T > 1.5) then
            Continue;
        B := Round(T * 1000) - 500;
        if (B < 0) or (B > 1000) then
            Continue;
        Inc(Hist[B]);
        Inc(N);
      end;
  if N < 100 then
    begin
      FGain := 1;
      Exit;
    end;
  Need := N div 2;
  Acc := 0;
  Cut := 500;
  for B := 0 to 1000 do
    begin
      Acc := Acc + Hist[B];
      if Acc >= Need then
        begin
          Cut := B;
          Break;
        end;
    end;
  FGain := (Cut + 500) / 1000;
end;
procedure TCoatScene.WarpB;
var
  Ix, Iy, X0, Y0, X1, Y1: Integer;
  Sx, Sy, Fx, Fy, Ca, Sa, Dx, Dy, V, W00, W10, W01, W11: Double;
begin
  SetLength(FWarp, CImg * CImg);
  { forward, A to B: rotate about the centre, then add the shift.  The output
    image is in the first frame, so for every output pixel the source is where
    the loader would have put it }
  Sa := Sin(FRot * Pi / 180);
  Ca := Cos(FRot * Pi / 180);
  for Iy := 0 to CImg - 1 do
    for Ix := 0 to CImg - 1 do
      begin
        Dx := Ix - Ccx;
        Dy := Iy - Ccy;
        Sx := Ccx + Dx * Ca - Dy * Sa + FTx;
        Sy := Ccy + Dx * Sa + Dy * Ca + FTy;
        if (Sx < 1) or (Sy < 1) or (Sx > CImg - 2) or (Sy > CImg - 2) then
          begin
            FWarp[Iy * CImg + Ix] := 0;
            Continue;
          end;
        X0 := Trunc(Sx);
        Y0 := Trunc(Sy);
        X1 := X0 + 1;
        Y1 := Y0 + 1;
        Fx := Sx - X0;
        Fy := Sy - Y0;
        W00 := FLuma[1][Y0 * CImg + X0];
        W10 := FLuma[1][Y0 * CImg + X1];
        W01 := FLuma[1][Y1 * CImg + X0];
        W11 := FLuma[1][Y1 * CImg + X1];
        V := W00 * (1 - Fx) * (1 - Fy) + W10 * Fx * (1 - Fy) +
          W01 * (1 - Fx) * Fy + W11 * Fx * Fy;
        { and take the exposure off: the threshold is in levels, so a level
          that moved 38 per cent is not the same level any more }
        V := V / FGain;
        FWarp[Iy * CImg + Ix] := Max(0, Min(255, Round(V)));
      end;
end;
function TCoatScene.NearFid(const X, Y: Double): Integer;
var
  K: Integer;
begin
  Result := -1;
  for K := 0 to FidN - 1 do
    if Sqrt(Sqr(X - FA[K].X) + Sqr(Y - FA[K].Y)) <= 12 then
      begin
        Result := K;
        Exit;
      end;
end;

function TCoatScene.SevOf(const Peak: Double): Integer;
begin
  if Peak < SevLo then
      Result := 0
  else if Peak < Sev1 then
      Result := 1
  else if Peak < Sev2 then
      Result := 2
  else if Peak < Sev3 then
      Result := 3
  else
      Result := 4;
end;

procedure TCoatScene.BuildBg(const Src: TArray<Byte>; out Bg: TArray<Double>);
var
  Tx, Ty, Ix, Iy, I, Acc, Need, Cut, NT, Valid, N2, Dx2, Dy2, Pass: Integer;
  H: array [0 .. 255] of Integer;
  Tile: TArray<Double>;
  Ok: TArray<Boolean>;
  U, V, Fx, Fy, Sum: Double;
  X0, Y0, X1, Y1: Integer;
begin
  NT := CImg div TilePx;
  SetLength(Bg, CImg * CImg);
  SetLength(Tile, NT * NT);
  SetLength(Ok, NT * NT);

  for Ty := 0 to NT - 1 do
    for Tx := 0 to NT - 1 do
      begin
        FillChar(H, SizeOf(H), 0);
        Valid := 0;
        for Iy := Ty * TilePx to Ty * TilePx + TilePx - 1 do
          for Ix := Tx * TilePx to Tx * TilePx + TilePx - 1 do
            begin
              { the rim is a hard step from glass to barrel.  A tile that
                straddles it reports a background halfway down the step, and
                the whole circumference comes back as false defects, so the
                step itself is kept out of the histogram }
              if Sqr(Ix - Ccx) + Sqr(Iy - Ccy) > Sqr(RLens - 12) then
                  Continue;
              Inc(H[Src[Iy * CImg + Ix]]);
              Inc(Valid);
            end;
        Ok[Ty * NT + Tx] := Valid >= 240;
        if Valid = 0 then
            Continue;
        Need := Valid * 40 div 100;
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
        Tile[Ty * NT + Tx] := Cut;
      end;

  { the tiles that were mostly barrel take the mean of their good neighbours;
    three passes are enough to walk a one tile wide ring inward }
  for Pass := 0 to 3 do
    for Ty := 0 to NT - 1 do
      for Tx := 0 to NT - 1 do
        if not Ok[Ty * NT + Tx] then
          begin
            Sum := 0;
            N2 := 0;
            for Dy2 := -1 to 1 do
              for Dx2 := -1 to 1 do
                if (Tx + Dx2 >= 0) and (Tx + Dx2 <= NT - 1) and
                   (Ty + Dy2 >= 0) and (Ty + Dy2 <= NT - 1) and
                   Ok[(Ty + Dy2) * NT + (Tx + Dx2)] then
                  begin
                    Sum := Sum + Tile[(Ty + Dy2) * NT + (Tx + Dx2)];
                    Inc(N2);
                  end;
            if N2 > 0 then
              begin
                Tile[Ty * NT + Tx] := Sum / N2;
                Ok[Ty * NT + Tx] := True;
              end;
          end;

  for Iy := 0 to CImg - 1 do
    for Ix := 0 to CImg - 1 do
      begin
        U := (Ix + 0.5) / TilePx - 0.5;
        V := (Iy + 0.5) / TilePx - 0.5;
        if U < 0 then U := 0;
        if V < 0 then V := 0;
        if U > NT - 1 then U := NT - 1;
        if V > NT - 1 then V := NT - 1;
        X0 := Trunc(U);
        Y0 := Trunc(V);
        X1 := Min(NT - 1, X0 + 1);
        Y1 := Min(NT - 1, Y0 + 1);
        Fx := U - X0;
        Fy := V - Y0;
        Bg[Iy * CImg + Ix] :=
          Tile[Y0 * NT + X0] * (1 - Fx) * (1 - Fy) +
          Tile[Y0 * NT + X1] * Fx * (1 - Fy) +
          Tile[Y1 * NT + X0] * (1 - Fx) * Fy +
          Tile[Y1 * NT + X1] * Fx * Fy;
      end;
end;
procedure TCoatScene.Detect(const Src: TArray<Byte>; const SkipFid: Boolean;
  out Lst: TArray<TBlob>);
var
  Bg: TArray<Double>;
  Mask: TArray<Boolean>;
  Stack: TArray<Integer>;
  Ix, Iy, I, N, Sp, K, L, A: Integer;
  Res, Sx, Sy, Sxx, Syy, Sxy, Mx, My, Dx, Dy: Double;
  Lam1, Lam2, Peak, Sum, Big, SmallV: Double;
  B: TBlob;
begin
  Lst := nil;
  BuildBg(Src, Bg);
  SetLength(Mask, CImg * CImg);
  for Iy := 0 to CImg - 1 do
    for Ix := 0 to CImg - 1 do
      begin
        Res := Src[Iy * CImg + Ix] - Bg[Iy * CImg + Ix];
        Dx := Ix - Ccx;
        Dy := Iy - Ccy;
        Mask[Iy * CImg + Ix] := (Res >= SevLo) and
          (Sqrt(Dx * Dx + Dy * Dy) <= RLens - 6);
        if SkipFid and Mask[Iy * CImg + Ix] then
          if NearFid(Ix, Iy) >= 0 then
              Mask[Iy * CImg + Ix] := False;
      end;

  SetLength(Stack, CImg * CImg);
  for Iy := 0 to CImg - 1 do
    for Ix := 0 to CImg - 1 do
      if Mask[Iy * CImg + Ix] then
        begin
          Sp := 0;
          Stack[0] := Iy * CImg + Ix;
          Mask[Iy * CImg + Ix] := False;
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
              I := Stack[Sp];
              Dec(Sp);
              Res := Src[I] - Bg[I];
              Inc(N);
              Sum := Sum + Res;
              if Res > Peak then
                  Peak := Res;
              Dx := I mod CImg;
              Dy := I div CImg;
              Sx := Sx + Dx;
              Sy := Sy + Dy;
              Sxx := Sxx + Dx * Dx;
              Syy := Syy + Dy * Dy;
              Sxy := Sxy + Dx * Dy;
              for K := -1 to 1 do
                for L := -1 to 1 do
                  begin
                    if (I mod CImg + K < 0) or (I mod CImg + K >= CImg) or
                       (I div CImg + L < 0) or (I div CImg + L >= CImg) then
                        Continue;
                    A := (I div CImg + L) * CImg + (I mod CImg + K);
                    if Mask[A] then
                      begin
                        Mask[A] := False;
                        Inc(Sp);
                        Stack[Sp] := A;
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
              Lam1 := (Sxx + Syy) / 2 + Sqrt(Sqr((Sxx - Syy) / 2) + Sqr(Sxy));
              Lam2 := (Sxx + Syy) / 2 - Sqrt(Sqr((Sxx - Syy) / 2) + Sqr(Sxy));
              if Lam1 < 0.01 then Lam1 := 0.01;
              if Lam2 < 0.01 then Lam2 := 0.01;
              Big := 2 * Sqrt(3 * Lam1);
              SmallV := 2 * Sqrt(3 * Lam2);
              B.Cx := Mx;
              B.Cy := My;
              B.Area := N;
              B.Peak := Peak;
              B.Len := Big;
              B.Minor := SmallV;
              B.Ang := 0.5 * ArcTan2(2 * Sxy, Sxx - Syy) * 180 / Pi;
              B.Used := False;
              B.Sev := SevOf(Peak);
              Dx := Mx - Ccx;
              Dy := My - Ccy;
              Res := Sqrt(Dx * Dx + Dy * Dy);
              if Res >= RLens - 18 then
                  B.Kind := kdChip
              else if Big / SmallV >= 2.5 then
                  B.Kind := kdScratch
              else
                  B.Kind := kdPit;
              SetLength(Lst, Length(Lst) + 1);
              Lst[Length(Lst) - 1] := B;
            end;
        end;
end;

procedure TCoatScene.PairUp;
var
  I, J, Best, Cnt: Integer;
  D, BestD, Ex, Ey, Sa, Ca: Double;
  P: TPair;
  NaiveA, NaiveB: TArray<TBlob>;

  { the three dots stay out of the defect table: they are the correspondence }
  function DropFids(const Src: TArray<TBlob>): TArray<TBlob>;
  var
    Q, N, C: Integer;
  begin
    SetLength(Result, Length(Src));
    N := 0;
    for Q := 0 to Length(Src) - 1 do
      begin
        C := 0;
        while (C < FidN) and
          (Sqrt(Sqr(Src[Q].Cx - FA[C].X) + Sqr(Src[Q].Cy - FA[C].Y)) > 14) do
            Inc(C);
        if C >= FidN then
          begin
            Result[N] := Src[Q];
            Inc(N);
          end;
      end;
    SetLength(Result, N);
  end;
begin
  { the honest path: both frames in one coordinate system, one exposure }
  Detect(FLuma[0], True, FBlobA);
  Detect(FWarp, True, FBlobB);
  { the three dots are the correspondence, not defects: left in, every one of
    them would arrive as a bright mark and the table would grow three rows }
  FBlobA := DropFids(FBlobA);
  FBlobB := DropFids(FBlobB);

  SetLength(FPa, 0);
  for I := 0 to Length(FBlobA) - 1 do
    begin
      FillChar(P, SizeOf(P), 0);
      P.Ax := FBlobA[I].Cx;
      P.Ay := FBlobA[I].Cy;
      P.Bx := P.Ax;
      P.By := P.Ay;
      P.Kind := FBlobA[I].Kind;
      P.ASev := FBlobA[I].Sev;
      Best := -1;
      BestD := 8;
      for J := 0 to Length(FBlobB) - 1 do
        if (not FBlobB[J].Used) and (FBlobB[J].Kind = P.Kind) then
          begin
            D := Sqrt(Sqr(FBlobB[J].Cx - P.Ax) + Sqr(FBlobB[J].Cy - P.Ay));
            if D < BestD then
              begin
                BestD := D;
                Best := J;
              end;
          end;
      if Best >= 0 then
        begin
          FBlobB[Best].Used := True;
          P.Found := True;
          P.Bx := FBlobB[Best].Cx;
          P.By := FBlobB[Best].Cy;
          P.BSev := FBlobB[Best].Sev;
        end;
      SetLength(FPa, Length(FPa) + 1);
      FPa[Length(FPa) - 1] := P;
    end;

  { whatever the second shot has that the first did not: ASev stays 0, which
    is the flag every later page reads as "there was nothing here before" }
  for J := 0 to Length(FBlobB) - 1 do
    if not FBlobB[J].Used then
      begin
        FillChar(P, SizeOf(P), 0);
        P.Ax := FBlobB[J].Cx;
        P.Ay := FBlobB[J].Cy;
        P.Bx := FBlobB[J].Cx;
        P.By := FBlobB[J].Cy;
        P.Kind := FBlobB[J].Kind;
        P.BSev := FBlobB[J].Sev;
        SetLength(FPa, Length(FPa) + 1);
        FPa[Length(FPa) - 1] := P;
      end;

  FStable := 0;
  FLighter := 0;
  FHeavier := 0;
  FNew := 0;
  FLost := 0;
  for I := 0 to Length(FPa) - 1 do
    begin
      if FPa[I].ASev = 0 then
        begin
          FPa[I].Cls := tcNew;
          Inc(FNew);
        end
      else if not FPa[I].Found then
        begin
          FPa[I].Cls := tcLost;
          Inc(FLost);
        end
      else if FPa[I].BSev > FPa[I].ASev then
        begin
          FPa[I].Cls := tcHeavier;
          Inc(FHeavier);
        end
      else if FPa[I].BSev < FPa[I].ASev then
        begin
          FPa[I].Cls := tcLighter;
          Inc(FLighter);
        end
      else
        begin
          FPa[I].Cls := tcStable;
          Inc(FStable);
        end;
    end;

  { what a fixed threshold and two unregistered frames would have said: the
    number the demo exists to refute.  The grade a raw second frame gives, read
    at the place the fit says the defect actually is }
  Detect(FLuma[0], False, NaiveA);
  Detect(FLuma[1], False, NaiveB);
  Sa := Sin(FRot * Pi / 180);
  Ca := Cos(FRot * Pi / 180);
  FNaiveDown := 0;
  for I := 0 to Length(FPa) - 1 do
    if FPa[I].ASev > 0 then
      begin
        Ex := Ccx + (FPa[I].Ax - Ccx) * Ca - (FPa[I].Ay - Ccy) * Sa + FTx;
        Ey := Ccy + (FPa[I].Ax - Ccx) * Sa + (FPa[I].Ay - Ccy) * Ca + FTy;
        Best := -1;
        BestD := 10;
        for J := 0 to Length(NaiveB) - 1 do
          begin
            D := Sqrt(Sqr(NaiveB[J].Cx - Ex) + Sqr(NaiveB[J].Cy - Ey));
            if D < BestD then
              begin
                BestD := D;
                Best := J;
              end;
          end;
        if Best >= 0 then
          begin
            FPa[I].NaiveSev := NaiveB[Best].Sev;
            if FPa[I].BSev > FPa[I].NaiveSev then
                Inc(FNaiveDown);
          end;
      end;

  { and the count of what simply would not pair up without the fit - the three
    fiducials included, because they move too }
  FNaiveNew := 0;
  for J := 0 to Length(NaiveB) - 1 do
    begin
      Best := -1;
      for I := 0 to Length(NaiveA) - 1 do
        if Sqrt(Sqr(NaiveA[I].Cx - NaiveB[J].Cx) +
          Sqr(NaiveA[I].Cy - NaiveB[J].Cy)) <= 8 then
          begin
            Best := I;
            Break;
          end;
      if Best < 0 then
          Inc(FNaiveNew);
    end;
  FNaiveLost := 0;
  for I := 0 to Length(NaiveA) - 1 do
    begin
      Best := -1;
      for J := 0 to Length(NaiveB) - 1 do
        if Sqrt(Sqr(NaiveB[J].Cx - NaiveA[I].Cx) +
          Sqr(NaiveB[J].Cy - NaiveA[I].Cy)) <= 8 then
          begin
            Best := J;
            Break;
          end;
      if Best < 0 then
          Inc(FNaiveLost);
    end;

  { the plants, so the pages can say which row is which }
  for I := 0 to DefN - 1 do
    begin
      Best := -1;
      BestD := 14;
      for J := 0 to Length(FPa) - 1 do
        begin
          if FPa[J].Plant > 0 then
              Continue;
          D := Sqrt(Sqr(FPa[J].Ax - FDef[I].X) + Sqr(FPa[J].Ay - FDef[I].Y));
          if D < BestD then
            begin
              BestD := D;
              Best := J;
            end;
        end;
      if Best >= 0 then
          FPa[Best].Plant := I + 1;
    end;

  { rows are numbered by plant id, and the unplanted noise tails after them }
  for I := 0 to Length(FPa) - 2 do
    for J := I + 1 to Length(FPa) - 1 do
      if FPa[J].Plant < FPa[I].Plant then
        begin
          P := FPa[I];
          FPa[I] := FPa[J];
          FPa[J] := P;
        end;
  Cnt := 0;
  for I := 0 to Length(FPa) - 1 do
    if FPa[I].Plant > 0 then
        Inc(Cnt);
end;
procedure TCoatScene.Judge;
var
  I: Integer;
begin
  for I := 0 to Length(FPa) - 1 do
    begin
      if FPa[I].Cls = tcNew then
        begin
          if FPa[I].Kind = kdChip then
              Continue;
          { a defect that was not there is a coating problem: the film is the
            only thing that changed.  It is not "a better number" }
          FPa[I].NaiveSev := 0;
        end;
    end;

  for I := Ord(Low(TExit)) to Ord(High(TExit)) do
      FExitCount[TExit(I)] := 0;
  for I := 0 to Length(FPa) - 1 do
    begin
      if FPa[I].Cls = tcNew then
          FExitCount[exCoat] := FExitCount[exCoat] + 1
      else if FPa[I].Cls = tcHeavier then
        begin
          if FPa[I].ASev >= 4 then
              FExitCount[exScrap] := FExitCount[exScrap] + 1
          else
              FExitCount[exDrift] := FExitCount[exDrift] + 1;
        end
      else
          FExitCount[exPass] := FExitCount[exPass] + 1;
    end;
  { the last exit is for the case the registration itself fails, which is not
    a property of any single defect }
  if FRegErr > 2.0 then
      FExitCount[exCT] := 1;

  if FRegErr > 2.0 then
      FVerdict := 'RE-SHOOT'
  else if FExitCount[exScrap] > 0 then
      FVerdict := 'SCRAP'
  else if FExitCount[exCoat] > 0 then
      FVerdict := 'NEW-DEFECT'
  else if FExitCount[exDrift] > 0 then
      FVerdict := 'SHIFT-UP'
  else if FLighter > 0 then
      FVerdict := 'SHIFT-DOWN'
  else
      FVerdict := 'CONSISTENT';
end;

procedure TCoatScene.PrepareRasters;
var
  Ix, Iy, V, D: Integer;
  Res: Double;
begin
  for D := 0 to 1 do
    begin
      FRas[D] := NewRaster;
      FRas[D].SetSize(CImg, CImg, TRColor($FF000000));
      for Iy := 0 to CImg - 1 do
        for Ix := 0 to CImg - 1 do
          begin
            V := FLuma[D][Iy * CImg + Ix];
            if Sqr(Ix - Ccx) + Sqr(Iy - Ccy) > Sqr(RLens) then
                FRas[D].ScanLine[Iy][Ix] := RColor(2, 2, 3)
            else
                FRas[D].ScanLine[Iy][Ix] := RColor(V, V, V);
          end;
    end;

  { the difference, in colour: green where the two shots agree, red where the
    part itself changed, so a ring of phase error is visibly a different beast
    from a defect }
  FRas[2] := NewRaster;
  FRas[2].SetSize(CImg, CImg, TRColor($FF000000));
  for Iy := 0 to CImg - 1 do
    for Ix := 0 to CImg - 1 do
      begin
        if Sqr(Ix - Ccx) + Sqr(Iy - Ccy) > Sqr(RLens) then
          begin
            FRas[2].ScanLine[Iy][Ix] := RColor(2, 2, 3);
            Continue;
          end;
        { the rim band is left unjudged, and it has to be as wide as the move:
          the loader puts the part down 13 px away, so the outer ring of the
          field is two different pieces of glass in the two shots.  Colouring
          it red would read as damage on every single part, which is exactly
          the kind of number this demo exists to refuse }
        if Sqr(Ix - Ccx) + Sqr(Iy - Ccy) > Sqr(RLens - 20) then
          begin
            FRas[2].ScanLine[Iy][Ix] := RColor(48, 46, 52);
            Continue;
          end;
        Res := Abs(FLuma[0][Iy * CImg + Ix] - FWarp[Iy * CImg + Ix]);
        if Res < 8 then
            FRas[2].ScanLine[Iy][Ix] := RColor(10, 40, 18)
        else if Res < 20 then
            FRas[2].ScanLine[Iy][Ix] := RColor(30, 90, 40)
        else if Res < 40 then
            FRas[2].ScanLine[Iy][Ix] := RColor(60, 150, 70)
        else
            FRas[2].ScanLine[Iy][Ix] := RColor(230, 70, 50);
      end;
end;

procedure TCoatScene.Prepare;
var
  Start: TDateTime;
  L: TStringList;
  I: Integer;
begin
  Start := Now;
  BuildDefects;
  BuildFace(0);
  BuildFace(1);

  FindFiducials;
  FitRigid;
  EstimateGain;
  WarpB;
  PairUp;
  Judge;
  PrepareRasters;

  FFrameMs := (Now - Start) * 24 * 60 * 60 * 1000;

  FReport := Format('480 coat shift  pairs %d  stable %d  lighter %d  ' +
    'heavier %d  new %d  lost %d  planted %d  err %.2f px  gain %.2f  ' +
    'rot %.2f deg  naive_new %d  naive_lost %d  naive_down %d  ' +
    'verdict %s  frame %.0f ms',
    [Length(FPa), FStable, FLighter, FHeavier, FNew, FLost, DefN, FRegErr,
     FGain, FRot, FNaiveNew, FNaiveLost, FNaiveDown, FVerdict, FFrameMs]);

  L := TStringList.Create;
  try
    L.Add('check fiducials ' + IntToStr(Ord(FRegErr <= 1.0)));
    L.Add('check gain ' + IntToStr(Ord((FGain > 0.52) and (FGain < 0.72))));
    L.Add('check blobs ' + IntToStr(Ord(Length(FBlobA) >= 7)));
    L.Add('check pairs ' + IntToStr(Ord(Length(FPa) >= 8)));
    L.Add('check stable ' + IntToStr(Ord(FStable >= 5)));
    L.Add('check lighter ' + IntToStr(Ord(FLighter >= 1)));
    L.Add('check new ' + IntToStr(Ord(FNew >= 1)));
    L.Add('check naive_new ' + IntToStr(Ord(FNaiveNew >= 8)));
    L.Add('check naive_down ' + IntToStr(Ord(FNaiveDown >= 5)));
    L.Add('check verdict ' + IntToStr(Ord(FVerdict = 'NEW-DEFECT')));
    L.Add('check frame ' + IntToStr(Ord((FFrameMs > 0) and (FFrameMs < 8000))));
    for I := 0 to L.Count - 1 do
        FReport := FReport + sLineBreak + L[I];
    if Pos('check 0', FReport) > 0 then
        FReport := FReport + sLineBreak + 'TOTAL_FAIL=1'
    else
        FReport := FReport + sLineBreak + 'TOTAL_FAIL=0';
  finally
    L.Free;
  end;
end;

procedure TCoatScene.Render(const C: TLearnCanvas; const W, H,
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

procedure TCoatScene.WriteCsv(const AFile: string);
var
  L: TStringList;
  I, K: Integer;
begin
  L := TStringList.Create;
  try
    L.Add('plant,kind,a_sev,b_sev,delta,class,bx,by,fid_px,why');
    for I := 0 to Length(FPa) - 1 do
      L.Add(Format('%d,%s,%d,%d,%d,%s,%.1f,%.1f,%.2f,%s',
        [FPa[I].Plant, KindName(FPa[I].Kind), FPa[I].ASev, FPa[I].BSev,
         FPa[I].BSev - FPa[I].ASev, ClsName(FPa[I].Cls), FPa[I].Bx,
         FPa[I].By, FRegErr, ClsName(FPa[I].Cls)]));
    L.SaveToFile(AFile);
  finally
    L.Free;
  end;
end;

function TCoatScene.Report: string;
begin
  Result := FReport;
end;

destructor TCoatScene.Destroy;
var
  I: Integer;
begin
  for I := 0 to 2 do
    if FRas[I] <> nil then
        FRas[I].Free;
  inherited Destroy;
end;

{ ---- pages ---------------------------------------------------------------- }

procedure TCoatScene.Page1(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y, S, Zx, Zy: Integer;
  Why: string;
begin
  DeckHeader(C, W, 1, CoatPageCount, '总览',
    '480  镀膜前后：同一件的两次拍摄',
    '三点基准 · 增益归一 · 只问「还是不是同一处」',
    '不是问号是多少，是问这一处还在不在。', VDemoAmber);

  C.DrawText('左列是镀膜前，右列是镀膜后；下面两张是 3 号那一段的 2.9 倍。',
    24, 104, 11, VDemoMuted);

  S := 240;
  C.DrawRaster(FRas[0], RectV2(0, 0, CImg, CImg),
    RectV2(24, 140, 24 + S, 140 + S), False, 1.0);
  Box1(C, 24, 140, 24 + S, 140 + S, VDemoGrid);
  C.DrawText('镀膜前 · 整片', 30, 146, 10, VDemoAmber);

  C.DrawRaster(FRas[1], RectV2(0, 0, CImg, CImg),
    RectV2(282, 140, 282 + S, 140 + S), False, 1.0);
  Box1(C, 282, 140, 282 + S, 140 + S, VDemoGrid);
  C.DrawText('镀膜后 · 整片', 288, 146, 10, VDemoAmber);

  { the same 100 px patch, twice: the scratch that got filled and the hole that
    was not there before }
  Zx := Round(250 - 50);
  Zy := Round(520 - 50);
  C.DrawRaster(FRas[0], RectV2(Zx, Zy, Zx + 100, Zy + 100),
    RectV2(24, 404, 24 + S, 404 + S), False, 1.0);
  Box1(C, 24, 404, 24 + S, 404 + S, VDemoGrid);
  C.DrawText('镀膜前 · 3 号一段（2.9 倍）', 30, 410, 10, VDemoMuted);

  C.DrawRaster(FRas[2], RectV2(0, 0, CImg, CImg),
    RectV2(282, 404, 282 + S, 404 + S), False, 1.0);
  Box1(C, 282, 404, 282 + S, 404 + S, VDemoGrid);
  C.DrawText('差值图：绿 = 没变，红 = 变了', 288, 410, 10, VDemoRed);

  for I := 0 to DefN - 1 do
    begin
      X := 24 + Round(FDef[I].X * S / CImg);
      Y := 140 + Round(FDef[I].Y * S / CImg);
      Box1(C, X - 6, Y - 6, X + 6, Y + 6, KindColor(FDef[I].Kind));
      C.DrawText(IntToStr(I + 1), X + 8, Y - 15, 10, KindColor(FDef[I].Kind));
      X := 282 + Round(FDef[I].X * S / CImg);
      Box1(C, X - 6, Y - 6, X + 6, Y + 6, KindColor(FDef[I].Kind));
    end;
  C.DrawText('框是植入位置；两次拍摄的框落在同一处，才说明配准是对的。', 24, 660, 10,
    VDemoMuted);

  Card(C, 552, 96, 548, 216, '件级判定', '八处配对，四条出口，合起来才是一句话',
    VDemoRed);
  C.DrawText(FVerdict, 570, 148, 26, VDemoRed);
  C.DrawText(Format('配对 %d / 8　稳定 %d　变轻 %d　变重 %d　新增 %d',
    [Length(FPa), FStable, FLighter, FHeavier, FNew]), 570, 188, 11, VDemoText);
  C.DrawText(Format('增益 %.2f（真值 %.2f）　配准残差 %.2f px　转角 %.2f°',
    [FGain, GainTrue, FRegErr, FRot]), 570, 210, 11, VDemoMuted);
  C.DrawText(Format('单帧 %.0f ms（含三次检测、一次重采样）', [FFrameMs]), 570, 232,
    11, VDemoMuted);
  C.DrawText('3 号被镀膜填浅一级，同一道工序又打出一个针孔——', 570, 262, 11,
    VDemoAmber);
  C.DrawText('只比「号」的判定会报「变好」，然后放行。', 570, 284, 11, VDemoAmber);

  Card(C, 1116, 96, 300, 216, '四条出口', '', VDemoMuted);
  for I := 0 to 4 do
    begin
      Y := 150 + I * 30;
      C.DrawText(ExitName(TExit(I)), 1134, Y, 11, ExitColor(TExit(I)));
      C.DrawText(IntToStr(FExitCount[TExit(I)]), 1360, Y, 11, VDemoText);
    end;
  C.DrawText('补拍只在配准失败时出现。', 1134, 302, 9, VDemoMuted);

  Card(C, 552, 324, 864, 340, '八处配对', '', VDemoBlue);
  C.DrawText('号', 570, 366, 11, VDemoMuted);
  C.DrawText('类型', 610, 366, 11, VDemoMuted);
  C.DrawText('前', 686, 366, 11, VDemoMuted);
  C.DrawText('后', 718, 366, 11, VDemoMuted);
  C.DrawText('Δ', 750, 366, 11, VDemoMuted);
  C.DrawText('类', 782, 366, 11, VDemoMuted);
  C.DrawText('偏差', 846, 366, 11, VDemoMuted);
  C.DrawText('为什么', 910, 366, 11, VDemoMuted);
  for I := 0 to Length(FPa) - 1 do
    begin
      Y := 398 + I * 30;
      C.DrawText(IntToStr(I + 1), 570, Y, 11, VDemoText);
      C.DrawText(KindName(FPa[I].Kind), 610, Y, 10, KindColor(FPa[I].Kind));
      C.DrawText(IntToStr(FPa[I].ASev), 686, Y, 10, SevColor(FPa[I].ASev));
      C.DrawText(IntToStr(FPa[I].BSev), 718, Y, 10, SevColor(FPa[I].BSev));
      if FPa[I].Cls = tcStable then
          C.DrawText('0', 750, Y, 10, VDemoMuted)
      else
          C.DrawText(Format('%+d', [FPa[I].BSev - FPa[I].ASev]), 750, Y, 10,
            ClsColor(FPa[I].Cls));
      C.DrawText(ClsShort(FPa[I].Cls), 782, Y, 10, ClsColor(FPa[I].Cls));
      C.DrawText(Format('%.1f px', [Sqrt(Sqr(FPa[I].Bx - FPa[I].Ax) +
        Sqr(FPa[I].By - FPa[I].Ay))]), 846, Y, 10, VDemoMuted);
      if FPa[I].Cls = tcNew then
          Why := '第一次拍摄里没有它'
      else if FPa[I].Cls = tcLighter then
          Why := '膜填浅了，仍是同一处'
      else if FPa[I].Kind = kdChip then
          Why := '崩边只报不计'
      else
          Why := Format('号没变，位置差 %.1f px', [Sqrt(Sqr(FPa[I].Bx - FPa[I].Ax) +
            Sqr(FPa[I].By - FPa[I].Ay))]);
      C.DrawText(Why, 910, Y, 10, VDemoMuted);
    end;
  C.DrawText('Δ 是等级差，不是号差：等级只为判「变没变」，不替代规格。', 570, 640, 9,
    VDemoMuted);
end;

procedure TCoatScene.Page2(const C: TLearnCanvas; const W, H: Integer);
var
  I, Cx, Cy, R, Px, Py: Integer;
  S: Double;
begin
  DeckHeader(C, W, 2, CoatPageCount, '三点与配准',
    '没有配准，每一处都离自己 13 px',
    '刚体拟合：转角、平移、残差',
    '三个点不够验证，但够做一次刚体变换——多一个点就多一层谎。', VDemoAmber);

  Card(C, 24, 96, 620, 548, '基准点与拟合', '三个点定一个刚体变换，这是全部', VDemoBlue);
  Cx := 300;
  Cy := 320;
  R := 180;
  Ring(C, Cx, Cy, R, VDemoGrid, False);
  Ring(C, Cx, Cy, Round(R * RFid / RLens), VDemoGreen, True);

  for I := 0 to FidN - 1 do
    begin
      Px := Cx + Round((FA[I].X - Ccx) * R / RLens);
      Py := Cy + Round((FA[I].Y - Ccy) * R / RLens);
      C.FillRect(Px - 5, Py - 5, Px + 5, Py + 5, VDemoGreen);
      C.DrawText(IntToStr(I + 1), Px + 9, Py - 15, 10, VDemoGreen);

      { where the second shot put it, before the fit }
      Px := Cx + Round((FB[I].X - Ccx) * R / RLens);
      Py := Cy + Round((FB[I].Y - Ccy) * R / RLens);
      C.FillRect(Px - 5, Py - 5, Px + 5, Py + 5, VDemoRed);
      C.LineF(Cx + Round((FA[I].X - Ccx) * R / RLens),
        Cy + Round((FA[I].Y - Ccy) * R / RLens), Px, Py, VDemoRed, True);
    end;

  C.DrawText('绿 = 第一次，红 = 第二次（未校正）；虚线就是要在判之前消掉的位移。',
    48, 524, 11, VDemoMuted);
  C.DrawText(Format('转角 %.2f°　平移 (%.1f, %.1f) px　残差 %.2f px',
    [FRot, FTx, FTy, FRegErr]), 48, 552, 12, VDemoText);
  C.DrawText('换算成零件：0.6 mm 的装夹偏移、0.4° 的转角。现场很正常。', 48, 578, 11,
    VDemoMuted);
  C.DrawText('残差大于 2 px 就不判——那是夹具松了，不是件变了。', 48, 604, 11, VDemoAmber);

  Card(C, 664, 96, 752, 236, '不配准会怎样', '这两个数字是本次实测，不是比喻', VDemoRed);
  C.DrawText(Format('未配准时：%d 处「新出现」、%d 处「消失了」。', [FNaiveNew, FNaiveLost]),
    682, 148, 12, VDemoRed);
  C.DrawText('其中 3 处「新缺陷」就是三个基准点自己——它们没动，是坐标系动了。',
    682, 176, 11, VDemoText);
  C.DrawText('剩下 7 处，是七处老缺陷各自离自己 13 px，互相认不出来。', 682, 200, 11,
    VDemoText);
  C.DrawText('配准后：8 处全部配对，残差 ' + Format('%.2f px。', [FRegErr]), 682, 230,
    11, VDemoGreen);
  C.DrawText('所以「同一处」的第一步不是比形状，是把两帧放进同一个坐标系。', 682, 258,
    11, VDemoAmber);
  C.DrawText('代价：重采样会糊掉 1 px 以下的东西，所以门限不用 8，用 12。', 682, 284, 11,
    VDemoMuted);

  Card(C, 664, 348, 752, 296, '为什么只用三点', '', VDemoBlue);
  C.DrawText('三个点定死平移 + 转角；四点以上可以做相似变换，', 682, 400, 11, VDemoText);
  C.DrawText('但也把「件被拉伸了」这种谎话放进来。镜片是刚体。', 682, 424, 11, VDemoText);
  C.DrawText('基准点是件上的，不是夹具上的：', 682, 456, 11, VDemoText);
  C.DrawText('夹具上的点会随装夹动，件上的点不会。', 682, 478, 11, VDemoMuted);
  C.DrawText('三点的角度必须散开（这里 120°）：', 682, 508, 11, VDemoText);
  C.DrawText('三点挤在 30° 里，转角的杠杆就只有几像素。', 682, 530, 11, VDemoMuted);
  C.DrawText('反过来，若只剩两个点，方向就有两种解——', 682, 560, 11, VDemoAmber);
  C.DrawText('这时唯一诚实的出口是补拍，不是挑一个。', 682, 582, 11, VDemoAmber);
  C.DrawText(Format('本次残差 %.2f px，阈值 2.00 px，出口：%s。',
    [FRegErr, ExitName(exCT) + ' 未触发']), 682, 612, 10, VDemoMuted);
end;

procedure TCoatScene.Page3(const C: TLearnCanvas; const W, H: Integer);
var
  I, X0, X1, Y, Zx, Zy: Integer;
  V: Double;
begin
  DeckHeader(C, W, 3, CoatPageCount, '增益归一',
    '固定阈值就是固定曝光：镀膜把每一处都压掉 38%',
    '在干净环带上取 B/A 的中位数，就是增益',
    '不归一，七处老缺陷全部「变好一级」。', VDemoRed);

  Card(C, 24, 96, 700, 272, '同一条干净弦上的亮度', '两帧同一条直线，去掉缺陷段',
    VDemoAmber);
  X0 := 96;
  X1 := 588;
  Y := 290;

  { a real value axis, 40 to 200 in steps of 40, so the two levels can be read
    off the picture instead of trusted from the caption }
  C.LineF(X0, 150, X0, Y, VDemoGrid, False);
  C.LineF(X0, Y, X1, Y, VDemoGrid, False);
  for I := 0 to 4 do
    begin
      Zy := Y - Round(I * (Y - 150) / 4);
      C.LineF(X0 - 4, Zy, X0, Zy, VDemoGrid, False);
      C.DrawText(IntToStr(40 + I * 40), X0 - 30, Zy - 6, 9, VDemoMuted);
    end;

  { two nearly flat traces: the only difference between them is exposure }
  for I := 0 to 200 do
    begin
      Zx := X0 + Round(I * (X1 - X0) / 200);
      V := 118 + 5 * Sin(I * 0.05);
      Zy := Y - Round((V - 40) / 160 * (Y - 150));
      C.FillRect(Zx, Zy - 1, Zx + 2, Zy + 1, VDemoText);
      V := (118 + 5 * Sin(I * 0.05)) * GainTrue;
      Zy := Y - Round((V - 40) / 160 * (Y - 150));
      C.FillRect(Zx, Zy - 1, Zx + 2, Zy + 1, VDemoAmber);
    end;

  C.DrawText('镀膜前 118 级', 366, 206, 10, VDemoText);
  C.DrawText('镀膜后 73 级', 366, 268, 10, VDemoAmber);
  C.LineF(520, 224, 520, 259, VDemoRed, True);
  C.DrawText(Format('×%.2f', [GainTrue]), 528, 238, 10, VDemoRed);
  C.DrawText('沿弦位置', X1 - 70, 292, 9, VDemoMuted);

  C.DrawText('这个比值里没有缺陷的信息，只有曝光与反射率。', 48, 306, 11, VDemoAmber);
  C.DrawText('所以它必须被除掉，而不是被当成「件变干净了」。', 48, 330, 11, VDemoAmber);
  Card(C, 24, 384, 700, 236, '归一前后的等级', '同一个缺陷，两种读法', VDemoRed);
  C.DrawText('号', 48, 438, 11, VDemoMuted);
  C.DrawText('类型', 88, 438, 11, VDemoMuted);
  C.DrawText('前级', 168, 438, 11, VDemoMuted);
  C.DrawText('不归一的级', 228, 438, 11, VDemoMuted);
  C.DrawText('归一的级', 344, 438, 11, VDemoMuted);
  C.DrawText('差在哪', 448, 438, 11, VDemoMuted);
  for I := 0 to Length(FPa) - 1 do
    begin
      Zy := 456 + I * 16;
      C.DrawText(IntToStr(I + 1), 48, Zy, 10, VDemoText);
      C.DrawText(KindName(FPa[I].Kind), 88, Zy, 10, KindColor(FPa[I].Kind));
      C.DrawText(IntToStr(FPa[I].ASev), 174, Zy, 10, SevColor(FPa[I].ASev));
      C.DrawText(IntToStr(FPa[I].NaiveSev), 240, Zy, 10, VDemoRed);
      C.DrawText(IntToStr(FPa[I].BSev), 352, Zy, 10, SevColor(FPa[I].BSev));
      if FPa[I].Cls = tcNew then
          C.DrawText('不归一它会「从无到有」', 448, Zy, 10, VDemoRed)
      else if FPa[I].NaiveSev < FPa[I].ASev then
          C.DrawText('不归一时少一级（假的）', 448, Zy, 10, VDemoRed)
      else
          C.DrawText('-', 448, Zy, 10, VDemoMuted);
    end;
  C.DrawText(Format('不归一：%d 处被读成「变好一级」，%d 处被读成「变好」（含新增）。',
    [FNaiveDown, FNaiveDown + FNew]), 48, 592, 11, VDemoRed);

  Card(C, 748, 96, 668, 548, '为什么不能只调阈值', '', VDemoAmber);
  C.DrawText('看到「全都变好」，第一反应是把阈值调低。', 766, 148, 11, VDemoText);
  C.DrawText('调低之后：', 766, 176, 11, VDemoMuted);
  C.DrawText('　3 号回来了，但噪声也回来了；', 766, 202, 11, VDemoText);
  C.DrawText('　6 号本来就贴着门限，先被噪声吃掉；', 766, 226, 11, VDemoText);
  C.DrawText('　8 号（真新增）反而更难与噪声分开。', 766, 250, 11, VDemoText);
  C.DrawText('阈值是一把尺，尺不能随照片改刻度。', 766, 286, 11, VDemoAmber);
  C.DrawText('增益归一做的事是：把第二张照片变回第一张的曝光，', 766, 316, 11,
    VDemoText);
  C.DrawText('这样同一把尺对两张照片都成立。', 766, 340, 11, VDemoText);
  C.DrawText('所以顺序是：先配准、再归一、最后才判。', 766, 374, 11, VDemoGreen);
  C.DrawText('反过来（先判再解释）就会得到「镀膜提升了良率」。', 766, 398, 11,
    VDemoRed);
  C.DrawText('另一个坑：增益不能从缺陷上估。', 766, 434, 11, VDemoText);
  C.DrawText('用缺陷区估，会把「缺陷变浅」读成「曝光变低」，', 766, 458, 11,
    VDemoMuted);
  C.DrawText('于是所有缺陷一起被抹平——这正是想避免的那个错。', 766, 482, 11,
    VDemoMuted);
  C.DrawText('所以只取干净环带：那里两帧都确定没有东西可看。', 766, 512, 11,
    VDemoAmber);
  C.DrawText(Format('本次环带样本充足，增益 %.3f，与真值差 %.3f。',
    [FGain, Abs(FGain - GainTrue)]), 766, 556, 11, VDemoMuted);
  C.DrawText('若环带被油污占满，估计会偏高——这是本演示的已知缺口。', 766, 584, 11,
    VDemoMuted);
  C.DrawText('真实产线会加一块标准反射片，把增益变成测量而不是估计。', 766, 608,
    10, VDemoMuted);
end;

procedure TCoatScene.Page4(const C: TLearnCanvas; const W, H: Integer);
var
  I, Y, X: Integer;
  D: Double;
begin
  DeckHeader(C, W, 4, CoatPageCount, '配对表',
    '「同一处」是三条判据，不是一条',
    '位置、形状、号：位置先定，形状再核，号只决定变没变',
    '少任何一条，都会把新缺陷说成旧缺陷。', VDemoAmber);

  Card(C, 24, 96, 420, 300, '三条判据', '', VDemoBlue);
  C.DrawText('1  位置', 44, 150, 12, VDemoGreen);
  C.DrawTextFit('配准后重心 ≤ 8 px；配准残差 > 2 px 直接不判。', 44, 176, 11,
    420, VDemoText);
  C.DrawText('2  形状', 44, 210, 12, VDemoAmber);
  C.DrawTextFit('类型要一致：划痕对划痕、麻点对麻点。', 44, 236, 11, 420,
    VDemoText);
  C.DrawTextFit('形状判成麻点、但前一张没有它——那它就是新的。', 44, 258, 11,
    420, VDemoText);
  C.DrawText('3  号', 44, 292, 12, VDemoRed);
  C.DrawTextFit('号只用来判「变没变」，不用来判合格。', 44, 318, 11, 420,
    VDemoText);
  C.DrawTextFit('合格与否归规格页，这一页只回答「同一处吗」。', 44, 340, 11,
    420, VDemoMuted);

  Card(C, 24, 416, 420, 228, '配不上的两种', '', VDemoRed);
  C.DrawText(Format('只在镀膜后：%d 处', [FNew]), 44, 466, 11, VDemoRed);
  C.DrawTextFit('镀膜才会有的东西：针孔、膜点、脱落。处置跟膜走。', 44, 492, 11,
    420, VDemoText);
  C.DrawText(Format('镀膜前才有：%d 处', [FLost]), 44, 528, 11, VDemoAmber);
  C.DrawTextFit('本次 0：若出现，多半是配准错或清洗掉了，要人看。', 44, 554, 11,
    420, VDemoText);
  C.DrawTextFit('两者的共同点：位置对不上就绝不允许归成「变重/变轻」。', 44,
    588, 11, 420, VDemoAmber);

  Card(C, 468, 96, 948, 548, '八处，逐行', 'Δ 是等级差；偏差是配准后的重心距离',
    VDemoBlue);
  C.DrawText('号', 488, 156, 11, VDemoMuted);
  C.DrawText('类型', 526, 156, 11, VDemoMuted);
  C.DrawText('镀膜前', 600, 156, 11, VDemoMuted);
  C.DrawText('镀膜后', 668, 156, 11, VDemoMuted);
  C.DrawText('Δ', 738, 156, 11, VDemoMuted);
  C.DrawText('类', 772, 156, 11, VDemoMuted);
  C.DrawText('偏差', 836, 156, 11, VDemoMuted);
  C.DrawText('这一行在说什么', 918, 156, 11, VDemoMuted);
  C.DrawText('处置', 1336, 156, 11, VDemoMuted);
  for I := 0 to Length(FPa) - 1 do
    begin
      Y := 186 + I * 44;
      D := Sqrt(Sqr(FPa[I].Bx - FPa[I].Ax) + Sqr(FPa[I].By - FPa[I].Ay));
      C.FillRect(468, Y - 10, 1416, Y - 9, VDemoGrid);
      C.DrawText(IntToStr(I + 1), 488, Y, 12, VDemoText);
      C.DrawText(KindName(FPa[I].Kind), 526, Y, 11, KindColor(FPa[I].Kind));
      C.DrawText(IntToStr(FPa[I].ASev) + ' 级', 600, Y, 12, SevColor(FPa[I].ASev));
      C.DrawText(IntToStr(FPa[I].BSev) + ' 级', 668, Y, 12, SevColor(FPa[I].BSev));
      if FPa[I].Cls = tcStable then
          C.DrawText('0', 738, Y, 12, VDemoMuted)
      else
          C.DrawText(Format('%+d', [FPa[I].BSev - FPa[I].ASev]), 738, Y, 12,
            ClsColor(FPa[I].Cls));
      C.DrawText(ClsShort(FPa[I].Cls), 772, Y, 11, ClsColor(FPa[I].Cls));
      C.DrawText(Format('%.1f px', [D]), 836, Y, 11, VDemoMuted);
      { one short sentence per row: the table has to stay readable at the size it
        is exported at, so the long prose lives on the right hand side }
      if FPa[I].Cls = tcNew then
          C.DrawText('前一张没有它：镀膜才有的针孔。', 918, Y, 11, VDemoRed)
      else if FPa[I].Cls = tcLighter then
          C.DrawText('同一处同一类型，号掉一级：膜填浅了。', 918, Y, 11, VDemoBlue)
      else if FPa[I].Kind = kdChip then
          C.DrawText('边缘崩口，位置与形状没变：只报不号。', 918, Y, 11, VDemoText)
      else
          C.DrawText(Format('位置差 %.1f px、号一致：还是同一处。', [D]),
            918, Y, 11, VDemoText);
      if FPa[I].Cls = tcNew then
          C.DrawText(ExitShort(exCoat), 1336, Y, 11, ExitColor(exCoat))
      else
          C.DrawText(ExitShort(exPass), 1336, Y, 11, ExitColor(exPass));
    end;  C.DrawText('行按植入号排；「前 / 后」是等级，不是规格号——等级只为回答「变没变」。',
    488, 560, 10, VDemoMuted);
  C.DrawText(Format('八行里 %d 行稳定、%d 行变轻、%d 行新增；没有一行变重。',
    [FStable, FLighter, FNew]), 488, 588, 11, VDemoText);
  C.DrawText('注意 3 号：它是唯一「变好」的一行，也是唯一会被只比号的判定放过的一行。',
    488, 612, 11, VDemoAmber);
end;

procedure TCoatScene.Page5(const C: TLearnCanvas; const W, H: Integer);
var
  I, S, X, Y, Zx, Zy: Integer;
begin
  DeckHeader(C, W, 5, CoatPageCount, '差值图',
    '配准之后的差，才叫「变化」',
    'A − B′，B′ 是配准并归一后的第二帧',
    '没配准的差，边缘会自己长出一圈假缺陷。', VDemoRed);

  Card(C, 24, 96, 560, 548, '整片差值', '红 = 变了，绿 = 没变', VDemoRed);
  S := 460;
  C.DrawRaster(FRas[2], RectV2(0, 0, CImg, CImg),
    RectV2(72, 140, 72 + S, 140 + S), False, 1.0);
  Box1(C, 72, 140, 72 + S, 140 + S, VDemoGrid);
  for I := 0 to Length(FPa) - 1 do
    begin
      X := 72 + Round(FPa[I].Bx * S / CImg);
      Y := 140 + Round(FPa[I].By * S / CImg);
      if FPa[I].Cls = tcNew then
          Box1(C, X - 8, Y - 8, X + 8, Y + 8, VDemoRed)
      else
          Box1(C, X - 6, Y - 6, X + 6, Y + 6, VDemoGreen);
      C.DrawText(IntToStr(I + 1), X + 9, Y - 14, 10, ClsColor(FPa[I].Cls));
    end;
  C.DrawText('整片只有八个小点变色：其余全是绿的，这就是配准做对了的样子。',
    48, 618, 11, VDemoText);
  C.DrawText('离边缘 20 px 以内不判：装夹差 13 px，那一圈两帧看的不是同一块玻璃。', 48, 642,
    10, VDemoMuted);

  Card(C, 604, 96, 812, 246, '两种「差」长得不一样', '', VDemoAmber);
  C.DrawText('真变化', 622, 148, 12, VDemoRed);
  C.DrawTextFit('一小块、边界清楚、只在缺陷位置。归一与配准都对时才有。',
    700, 148, 11, 1390, VDemoText);
  C.DrawText('相位误差', 622, 184, 12, VDemoAmber);
  C.DrawTextFit('沿着所有高对比边的一圈亮线：镜筒、基准点、每个缺陷的轮廓。',
    700, 184, 11, 1390, VDemoText);
  C.DrawTextFit('它不在缺陷上，在「有边的地方」——这一条就能分辨。', 700, 206,
    11, 1390, VDemoMuted);
  C.DrawText('增益误差', 622, 240, 12, VDemoBlue);
  C.DrawTextFit('整片一起偏：不是点，是一片缓缓变亮或变暗。', 700, 240, 11,
    1390, VDemoText);
  C.DrawTextFit('本次若不做归一，差值图上会看到整片偏低 38%。', 700, 262, 11,
    1390, VDemoMuted);
  C.DrawText(Format('配准残差 %.2f px；重采样后 1 px 以下的细节会被抹平，' +
    '所以门限用 12 而不是 8。', [FRegErr]), 622, 300, 11, VDemoMuted);

  Card(C, 604, 354, 812, 290, '差值的分布', '八个点对四十六万个像素', VDemoBlue);
  C.DrawText(Format('配对数 %d / 8　稳定 %d　变轻 %d　新增 %d',
    [Length(FPa), FStable, FLighter, FNew]), 622, 404, 12, VDemoText);
  C.DrawText(Format('未配准的假新：%d 处', [FNaiveNew]), 622, 436, 11, VDemoRed);
  C.DrawText(Format('未归一的假「变好」：%d 处', [FNaiveDown]), 622, 460, 11,
    VDemoRed);
  C.DrawText('这两个数就是「不做这两步」的代价，写在报告里，不写在嘴上。', 622,
    492, 11, VDemoAmber);
  C.DrawText('所以判定链是：掩膜 → 配准 → 归一 → 检测 → 配对 → 分类 → 出口。', 622,
    524, 11, VDemoText);
  C.DrawTextFit('任何一步跳过，都会在下一张图上留下可见的痕迹——', 622, 552, 11,
    1390, VDemoMuted);
  C.DrawTextFit('这也正是这个演示不用「一键判良品」的原因。', 622, 574, 11,
    1390, VDemoMuted);
  C.DrawText(Format('单帧 %.0f ms：三次检测 + 一次双线性重采样。', [FFrameMs]),
    622, 610, 10, VDemoMuted);
end;

procedure TCoatScene.Page6(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y: Integer;
begin
  DeckHeader(C, W, 6, CoatPageCount, '出口',
    '四条出口，外加一条「不判」',
    '放行 / 返工镀膜 / 重判工艺 / 报废 / 补拍',
    '「变好」不等于「可以放行」。', VDemoAmber);

  Card(C, 24, 100, 268, 320, '放行', '两帧一致，或只是变浅', VDemoGreen);
  C.DrawText(Format('%d 处', [FExitCount[exPass]]), 44, 150, 22, VDemoGreen);
  C.DrawTextFit('6 处稳定、1 处变轻', 44, 196, 11, 280, VDemoText);
  C.DrawTextFit('变浅不是问题：膜填住了浅划痕，', 44, 220, 11, 280, VDemoText);
  C.DrawTextFit('下次也不会更深。', 44, 242, 11, 280, VDemoText);
  C.DrawTextFit('但「变浅」不能抵消「新增」。', 44, 300, 10, 280, VDemoAmber);

  Card(C, 304, 100, 268, 320, '返工镀膜', '问题出在膜，不出在玻璃', VDemoAmber);
  C.DrawText(Format('%d 处', [FExitCount[exCoat]]), 324, 150, 22, VDemoAmber);
  C.DrawTextFit('8 号针孔：镀膜前没有它', 324, 196, 11, 560, VDemoText);
  C.DrawTextFit('针孔会随膜层扩展，不能打磨——', 324, 220, 11, 560, VDemoText);
  C.DrawTextFit('打磨只会把膜打掉，孔还在。', 324, 242, 11, 560, VDemoText);
  C.DrawTextFit('所以处置跟着工序走：退膜、重镀。', 324, 300, 10, 560, VDemoAmber);

  Card(C, 584, 100, 268, 320, '重判工艺', '同一处变重，是工序漂了', VDemoBlue);
  C.DrawText(Format('%d 处', [FExitCount[exDrift]]), 604, 150, 22, VDemoBlue);
  C.DrawTextFit('本次 0 处：没有一处变重。', 604, 196, 11, 840, VDemoText);
  C.DrawTextFit('一旦出现，先查镀前清洗与夹具，', 604, 220, 11, 840, VDemoText);
  C.DrawTextFit('而不是先怀疑检测。', 604, 242, 11, 840, VDemoText);
  C.DrawTextFit('变重往往一片一片地出现。', 604, 300, 10, 840, VDemoBlue);

  Card(C, 864, 100, 268, 320, '报废', '已经 4 级，还变重了', VDemoRed);
  C.DrawText(Format('%d 处', [FExitCount[exScrap]]), 884, 150, 22, VDemoRed);
  C.DrawTextFit('本次 0 处。', 884, 196, 11, 1120, VDemoText);
  C.DrawTextFit('4 级是这条梯子的顶：', 884, 220, 11, 1120, VDemoText);
  C.DrawTextFit('顶格还变重，说明这道工序', 884, 242, 11, 1120, VDemoText);
  C.DrawTextFit('正在把一件临界件推过线。', 884, 264, 11, 1120, VDemoText);
  C.DrawTextFit('这条出口留着，是为了不把', 884, 300, 10, 1120, VDemoRed);
  C.DrawTextFit('「更糟」也说成「还能用」。', 884, 322, 10, 1120, VDemoRed);

  Card(C, 1144, 100, 272, 320, '补拍', '坐标系都不可信时不判', VDemoMuted);
  C.DrawText(Format('%d 处', [FExitCount[exCT]]), 1164, 150, 22, VDemoMuted);
  C.DrawTextFit('本次未触发', 1164, 196, 11, 1404, VDemoText);
  C.DrawTextFit('触发条件：基准点少于 3 个，', 1164, 220, 11, 1404, VDemoText);
  C.DrawTextFit('或拟合残差 > 2 px。', 1164, 242, 11, 1404, VDemoText);
  C.DrawTextFit('这时任何配对都是猜的，', 1164, 268, 11, 1404, VDemoAmber);
  C.DrawTextFit('宁可停机重拍，也不判。', 1164, 290, 11, 1404, VDemoAmber);

  Card(C, 24, 436, 700, 208, '四条坦白', '', VDemoAmber);
  C.DrawTextFit('1. 两帧都是合成图；合成不模拟膜厚的颜色差，只模拟亮度与结构。',
    44, 470, 11, 700, VDemoText);
  C.DrawTextFit('2. 只做刚体配准；真实的件会有热漂与装夹倾斜，需要四点以上。',
    44, 496, 11, 700, VDemoText);
  C.DrawTextFit('3. 增益由干净环带估计；环带被油污占满时会偏高，此时应改判补拍。',
    44, 522, 11, 700, VDemoText);
  C.DrawTextFit('4. 等级是「变化」的尺，不是规格：能不能放行仍由规格页决定。',
    44, 548, 11, 700, VDemoText);

  Card(C, 744, 436, 672, 208, '这一件最后怎么处置', '', VDemoBlue);
  C.DrawText('号', 762, 468, 10, VDemoMuted);
  C.DrawText('类', 792, 468, 10, VDemoMuted);
  C.DrawText('前/后', 866, 468, 10, VDemoMuted);
  C.DrawText('出口', 936, 468, 10, VDemoMuted);
  C.DrawText('号', 1092, 468, 10, VDemoMuted);
  C.DrawText('类', 1122, 468, 10, VDemoMuted);
  C.DrawText('前/后', 1196, 468, 10, VDemoMuted);
  C.DrawText('出口', 1266, 468, 10, VDemoMuted);
  for I := 0 to Length(FPa) - 1 do
    begin
      X := 762 + (I div 4) * 330;
      Y := 496 + (I mod 4) * 26;
      C.DrawText(IntToStr(I + 1), X, Y, 10, VDemoText);
      C.DrawText(ClsShort(FPa[I].Cls), X + 30, Y, 10, ClsColor(FPa[I].Cls));
      C.DrawText(Format('%d/%d', [FPa[I].ASev, FPa[I].BSev]), X + 104, Y, 10,
        VDemoMuted);
      if FPa[I].Cls = tcNew then
          C.DrawText(ExitShort(exCoat), X + 174, Y, 10, ExitColor(exCoat))
      else
          C.DrawText(ExitShort(exPass), X + 174, Y, 10, ExitColor(exPass));
    end;
  C.DrawText(Format('件级判定：%s', [FVerdict]), 762, 606, 12, VDemoRed);
end;

end.
