unit Z.Industry.GearContact;

{------------------------------------------------------------------------------
  Z.Industry.GearContact  --  read a gear tooth "contact pattern" off a photo.

  What the shop does today: paint the flank with red lead (红丹粉), run the pair
  in under light load, look at where the paint is rubbed and where it has
  transferred, and decide whether the mesh sits high or low, towards the toe or
  the heel, or whether it is diagonal.  Then shims move, or the pair is rejected.
  Two experienced fitters routinely disagree, no number is written down, and the
  photo goes into a folder nobody reads again.

  The measurement is small enough to be exact once the flank is unrolled:

    u  along the face width, in millimetres, toe on the left
    v  along the profile, in millimetres, tip at the top, root at the bottom

  A pattern is then an area in (u, v): its share of the nominal contact zone,
  its centroid offset from the flank centre, its equivalent ellipse, and the
  load split across the nine cells of a 3 x 3 grid.  Every one of those is a
  moment, not a judgement, so it can be recomputed by anyone from the photo.

  What this unit does NOT do, and says so: it does not unroll the photo.  It
  expects the flank already rectified to (u, v) - the way a gear measuring
  centre presents a flank.  A phone photo taken at an angle is a different
  problem, and page four of the demo is about exactly that failure.

  Conventions: +u to the right, +v downwards, millimetres in the report,
  luminance 0..255, pixel space in the masks.
------------------------------------------------------------------------------}

{$IFDEF FPC}
{$MODE DELPHI}
{$ENDIF}

interface

uses
  SysUtils, Math, Classes, Types,
  Z.Core, Z.MemoryRaster, Z.Learn.Patch;

type
  TGearGeom = record
    FaceWidthMm: Double;      { width of the flank shown, u }
    ProfileMm: Double;        { height of the flank shown, v }
    { the contact zone the drawing asks for, as fractions of the flank }
    NomU0, NomU1: Double;
    NomV0, NomV1: Double;
  end;

  { a print as the renderer would place it, millimetres from the flank centre }
  TGearPatch = record
    CU, CV: Double;
    RU, RV: Double;
    Cover: Double;            { 0..1 transfer strength }
    Ang: Double;              { ellipse orientation, degrees }
    Rag: Double;              { edge raggedness }
    Blotch: Double;           { texture amplitude }
  end;

  TGearVerdict = (gvOk, gvHigh, gvLow, gvToe, gvHeel, gvDiagonal, gvSmall, gvNone, gvUnsure);

  TGearContactReport = record
    Ok: Boolean;
    Why: string;
    Gate: Double;             { the chromatic threshold Otsu chose }
    Separate: Double;         { how far the two classes are apart, in sigmas }
    ContactShare: Double;     { fraction of the nominal zone in contact }
    FlankShare: Double;       { fraction of the whole flank }
    CU, CV: Double;           { centroid, mm from flank centre }
    RU, RV: Double;           { equivalent ellipse semi axes, mm }
    AngleDeg: Double;
    SpanU, SpanV: Double;     { 5..95 percent extent, mm }
    LoadTip, LoadMidV, LoadRoot: Double;   { along the profile }
    LoadToe, LoadMidU, LoadHeel: Double;   { along the face width }
    Grid: TArray<Double>;     { 3 x 3, row major, row 0 = tip }
    AreaPx: Integer;
    Verdict: TGearVerdict;
    VerdictText: string;
    Confidence: Double;       { 0..1 }
    Warnings: TArray<string>;
  end;

function GearGeomDefault(const FaceWidthMm, ProfileMm: Double): TGearGeom;

{ analyse one rectified flank photo }
function GearContactAnalyze(const Img: TMRaster; const Geom: TGearGeom;
  const LocalNorm: Boolean): TGearContactReport;

{ render a believable photo of a painted flank with a print on it.  Not texture
  for its own sake: the bench needs truth, and truth needs a forward model that
  shares no code with the measurement }
function GearContactRender(const Geom: TGearGeom; const Patch: TGearPatch;
  const W, H, Seed: Integer): TMRaster;

{ A phone photo is never square to the flank.  Four corner points of the flank
  in image space, in the order tip-toe, tip-heel, root-heel, root-toe, define
  the homography that unrolls it.  Without this a 10 degree roll is worth
  whole millimetres of centroid - see section 4 of the bench. }
function GearHomography(const From_, To_: TArray<TPointF>): TArray<Double>;
function GearApplyH(const H: TArray<Double>; const X, Y: Double;
  out OX, OY: Double): Boolean;
function GearRectify(const Img: TMRaster; const Corners: TArray<TPointF>;
  const W, H: Integer): TMRaster;

function GearVerdictText(const V: TGearVerdict): string;
function GearVerdictIsFault(const V: TGearVerdict): Boolean;

implementation

{ Delphi's System.Types exports a PointF() constructor; fpc's Types unit defines
  the TPointF record but no such function, so the four unit-square corners had
  no way to be written.  A local helper keeps the call sites unchanged. }
function GearPtF(const X, Y: Single): TPointF;
begin
  Result.X := X;
  Result.Y := Y;
end;

function GearGeomDefault(const FaceWidthMm, ProfileMm: Double): TGearGeom;
begin
  Result := Default(TGearGeom);
  Result.FaceWidthMm := FaceWidthMm;
  Result.ProfileMm := ProfileMm;
  { the drawing asks for roughly the middle 70 percent of the face and the
    middle 60 percent of the profile, which is what a well set mesh shows }
  Result.NomU0 := 0.15;
  Result.NomU1 := 0.85;
  Result.NomV0 := 0.20;
  Result.NomV1 := 0.80;
end;

function GearVerdictText(const V: TGearVerdict): string;
begin
  case V of
    gvOk: Result := '合格：居中';
    gvHigh: Result := '偏齿顶：垫片内收 / 查齿顶倒角';
    gvLow: Result := '偏齿根：垫片外放 / 查根切';
    gvToe: Result := '偏齿端（toe）：轴向挪位';
    gvHeel: Result := '偏另一端（heel）：轴向反挪';
    gvDiagonal: Result := '对角接触：轴线不平行，先查箱体';
    gvSmall: Result := '接触面太小：载荷不够或齿面修形过量';
    gvNone: Result := '无接触：没加载或装配错';
    else Result := '判不出：光照或涂料不足';
  end;
end;

function GearVerdictIsFault(const V: TGearVerdict): Boolean;
begin
  Result := V in [gvHigh, gvLow, gvToe, gvHeel, gvDiagonal, gvSmall, gvNone, gvUnsure];
end;

{ ---------------------------------------------------------------- renderer -- }

function SmoothStep(const E0, E1, X: Double): Double;
var
  T: Double;
begin
  if E0 = E1 then
    begin
      if X < E0 then
          Result := 0
      else
          Result := 1;
      Exit;
    end;
  T := EnsureRange((X - E0) / (E1 - E0), 0, 1);
  Result := T * T * (3 - 2 * T);
end;

{ cheap deterministic value noise: same seed, same picture, no tables }
function VNoise(const X, Y, Seed: Integer): Double;
var
  N: Int64;
begin
  N := (Int64(X) * 374761393 + Int64(Y) * 668265263 + Int64(Seed) * 1274126177) and $7FFFFFFF;
  N := ((N xor (N shr 13)) * 1274126177) and $7FFFFFFF;
  Result := ((N xor (N shr 16)) and $FFFF) / 65535;
end;

procedure BlurRasterLight(const R: TMRaster);
var
  X, Y, N, W, H, I, J: Integer;
  S: array[0..2] of Integer;
  Ch: array[0..2] of TArray<Byte>;
begin
  W := R.Width;
  H := R.Height;
  { keep the three planes apart: the packed word is 0x00RRGGBB, so a shift based
    decomposition here silently swaps red and blue and the print turns blue }
  for N := 0 to 2 do
      SetLength(Ch[N], W * H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        Ch[0][Y * W + X] := R.PixelRed[X, Y];
        Ch[1][Y * W + X] := R.PixelGreen[X, Y];
        Ch[2][Y * W + X] := R.PixelBlue[X, Y];
      end;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        for N := 0 to 2 do
            S[N] := Integer(Ch[N][Y * W + X]) * 10;
        for J := Max(0, Y - 1) to Min(H - 1, Y + 1) do
          for I := Max(0, X - 1) to Min(W - 1, X + 1) do
            for N := 0 to 2 do
                S[N] := S[N] + Ch[N][J * W + I];
        R.PixelRed[X, Y] := S[0] div 19;
        R.PixelGreen[X, Y] := S[1] div 19;
        R.PixelBlue[X, Y] := S[2] div 19;
      end;
end;

function GearContactRender(const Geom: TGearGeom; const Patch: TGearPatch;
  const W, H, Seed: Integer): TMRaster;
var
  X, Y: Integer;
  U, V, PxMm, PyMm: Double;
  L, Grain, Streak, Spec, Vig, C, D, Edge, Lead, Bl, A: Double;
  MetalR, MetalG, MetalB, R, G, B: Double;
  RU, RV, CU, CV, Ang, Ca, Sa, DU, DV: Double;
begin
  Result := TMRaster.Create;
  { opaque: a source alpha of 0 makes every blit invisible, which is exactly
    what the first run of the demo showed - a black rectangle where the photo
    should be }
  Result.SetSize(W, H, TRColor($FF000000));
  PxMm := Geom.FaceWidthMm / W;
  PyMm := Geom.ProfileMm / H;
  RU := Max(0.05, Patch.RU);
  RV := Max(0.05, Patch.RV);
  CU := Patch.CU;
  CV := Patch.CV;
  Ang := Patch.Ang * Pi / 180;
  Ca := Cos(Ang);
  Sa := Sin(Ang);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        U := (X - W / 2) * PxMm;
        V := (Y - H / 2) * PyMm;
        { metal: a lamp from the upper left, a machining direction across the
          face, and a broad specular band where the flank turns towards it }
        L := 0.58 + 0.30 * (1 - (X / W) * 0.55 - (Y / H) * 0.45);
        Grain := VNoise(X, Y, Seed);
        Streak := 0.5 + 0.5 * Sin(Y * 0.55 + 3 * VNoise(X div 2, Y, Seed + 7));
        L := L * (0.94 + 0.08 * Grain) * (0.97 + 0.05 * Streak);
        Spec := Exp(-Sqr((X / W * 0.7 + Y / H * 0.5 - 0.55) * 6));
        L := L + 0.26 * Spec * (0.7 + 0.6 * Grain);
        { root fillet in shadow, tip chamfer catching a highlight }
        if V > Geom.ProfileMm * 0.42 then
            L := L * (0.78 + 0.12 * (V - Geom.ProfileMm * 0.42) /
              Max(0.1, Geom.ProfileMm * 0.08));
        if V < -Geom.ProfileMm * 0.44 then
            L := L * 1.10;
        Vig := Sqr((X - W / 2) / (W / 2)) + Sqr((Y - H / 2) / (H / 2));
        L := L * (1 - 0.20 * Vig);
        L := EnsureRange(L, 0.05, 1.5);
        { steel is neutral.  The warmth in a shop photo comes from the lamp, and
          a chromaticity measure cancels it;  painting the metal warm here would
          hand the measurement a background it should not have }
        MetalR := L * 226;
        MetalG := L * 229;
        MetalB := L * 233;
        { the print: an ellipse with a ragged edge, broken up by how the paint
          sat on the flank.  Coverage falls off over the last millimetre, which
          is what makes the boundary look rubbed rather than drawn }
        DU := U - CU;
        DV := V - CV;
        D := Sqrt(Sqr((DU * Ca + DV * Sa) / RU) + Sqr((-DU * Sa + DV * Ca) / RV));
        Edge := 0.09 + Patch.Rag * (VNoise(X div 3, Y div 3, Seed + 11) - 0.5);
        C := SmoothStep(1.0 + Edge, 1.0 - 0.18 + Edge, D);
        Bl := 0.70 + 0.60 * VNoise(X div 2, Y div 2, Seed + 23);
        C := C * Patch.Cover * (0.55 + 0.45 * Bl);
        A := EnsureRange(C, 0, 1);
        R := MetalR;
        G := MetalG;
        B := MetalB;
        if A > 0.002 then
          begin
            { red lead as it photographs: dark, warm, and much weaker in green
              than in red.  It is matte, so it also takes the specular down }
            Lead := L * 0.80;
            R := MetalR * (1 - A) + Lead * 250 * A;
            G := MetalG * (1 - A) + Lead * 118 * A;
            B := MetalB * (1 - A) + Lead * 96 * A;
          end;
        Result.PixelRed[X, Y] := EnsureRange(Round(R), 0, 255);
        Result.PixelGreen[X, Y] := EnsureRange(Round(G), 0, 255);
        Result.PixelBlue[X, Y] := EnsureRange(Round(B), 0, 255);
      end;
  { one light blur, so the grain reads as a sensor's grain }
  BlurRasterLight(Result);
end;

{ --------------------------------------------------------------- rectify --- }

{ the 8 coefficients of s = (a x + b y + c) / (g x + h y + 1), t likewise.
  Solving the 8 x 8 system by pivoted elimination is short enough to keep here
  and avoids assuming anything about how a geometry unit orders its rows }
function GearHomography(const From_, To_: TArray<TPointF>): TArray<Double>;
var
  A: array[0..7, 0..8] of Double;
  I, J, K, Piv: Integer;
  F: Double;
begin
  SetLength(Result, 8);
  if (Length(From_) <> 4) or (Length(To_) <> 4) then
      Exit;
  for I := 0 to 3 do
    begin
      A[I * 2, 0] := From_[I].x;
      A[I * 2, 1] := From_[I].y;
      A[I * 2, 2] := 1;
      A[I * 2, 3] := 0;
      A[I * 2, 4] := 0;
      A[I * 2, 5] := 0;
      A[I * 2, 6] := -From_[I].x * To_[I].x;
      A[I * 2, 7] := -From_[I].y * To_[I].x;
      A[I * 2, 8] := To_[I].x;
      A[I * 2 + 1, 0] := 0;
      A[I * 2 + 1, 1] := 0;
      A[I * 2 + 1, 2] := 0;
      A[I * 2 + 1, 3] := From_[I].x;
      A[I * 2 + 1, 4] := From_[I].y;
      A[I * 2 + 1, 5] := 1;
      A[I * 2 + 1, 6] := -From_[I].x * To_[I].y;
      A[I * 2 + 1, 7] := -From_[I].y * To_[I].y;
      A[I * 2 + 1, 8] := To_[I].y;
    end;
  for I := 0 to 7 do
    begin
      Piv := I;
      for K := I + 1 to 7 do
          if Abs(A[K, I]) > Abs(A[Piv, I]) then
              Piv := K;
      if Abs(A[Piv, I]) < 1E-12 then
          Exit;
      if Piv <> I then
        for J := 0 to 8 do
          begin
            F := A[I, J];
            A[I, J] := A[Piv, J];
            A[Piv, J] := F;
          end;
      F := A[I, I];
      for J := I to 8 do
          A[I, J] := A[I, J] / F;
      for K := 0 to 7 do
          if K <> I then
            begin
              F := A[K, I];
              if F <> 0 then
                for J := I to 8 do
                    A[K, J] := A[K, J] - F * A[I, J];
            end;
    end;
  for I := 0 to 7 do
      Result[I] := A[I, 8];
end;

function GearApplyH(const H: TArray<Double>; const X, Y: Double;
  out OX, OY: Double): Boolean;
var
  Den: Double;
begin
  Result := False;
  OX := X;
  OY := Y;
  if Length(H) <> 8 then
      Exit;
  Den := H[6] * X + H[7] * Y + 1;
  if Abs(Den) < 1E-9 then
      Exit;
  OX := (H[0] * X + H[1] * Y + H[2]) / Den;
  OY := (H[3] * X + H[4] * Y + H[5]) / Den;
  Result := True;
end;

function GearRectify(const Img: TMRaster; const Corners: TArray<TPointF>;
  const W, H: Integer): TMRaster;
var
  Hm: TArray<Double>;
  Unit_: TArray<TPointF>;
  X, Y, I, J: Integer;
  S, T, Den, Fx, Fy, W0, W1, W2, W3: Double;
  X0, Y0, X1, Y1: Integer;
begin
  Result := TMRaster.Create;
  { opaque: a source alpha of 0 makes every blit invisible, which is exactly
    what the first run of the demo showed - a black rectangle where the photo
    should be }
  Result.SetSize(W, H, TRColor($FF000000));
  SetLength(Unit_, 4);
  Unit_[0] := GearPtF(0, 0);
  Unit_[1] := GearPtF(1, 0);
  Unit_[2] := GearPtF(1, 1);
  Unit_[3] := GearPtF(0, 1);
  Hm := GearHomography(Unit_, Corners);
  if Length(Hm) <> 8 then
      Exit;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        S := (X + 0.5) / W;
        T := (Y + 0.5) / H;
        Den := Hm[6] * S + Hm[7] * T + 1;
        if Abs(Den) < 1E-9 then
            Continue;
        Fx := (Hm[0] * S + Hm[1] * T + Hm[2]) / Den;
        Fy := (Hm[3] * S + Hm[4] * T + Hm[5]) / Den;
        X0 := Floor(Fx);
        Y0 := Floor(Fy);
        if (X0 < 0) or (Y0 < 0) or (X0 >= Img.Width - 1) or
          (Y0 >= Img.Height - 1) then
            Continue;
        X1 := X0 + 1;
        Y1 := Y0 + 1;
        S := Fx - X0;
        T := Fy - Y0;
        for I := 0 to 2 do
          begin
            if I = 0 then
                begin
                  W0 := Img.PixelRed[X0, Y0];
                  W1 := Img.PixelRed[X1, Y0];
                  W2 := Img.PixelRed[X0, Y1];
                  W3 := Img.PixelRed[X1, Y1];
                end
            else if I = 1 then
                begin
                  W0 := Img.PixelGreen[X0, Y0];
                  W1 := Img.PixelGreen[X1, Y0];
                  W2 := Img.PixelGreen[X0, Y1];
                  W3 := Img.PixelGreen[X1, Y1];
                end
            else
                begin
                  W0 := Img.PixelBlue[X0, Y0];
                  W1 := Img.PixelBlue[X1, Y0];
                  W2 := Img.PixelBlue[X0, Y1];
                  W3 := Img.PixelBlue[X1, Y1];
                end;
            Fx := (W0 * (1 - S) + W1 * S) * (1 - T) +
              (W2 * (1 - S) + W3 * S) * T;
            J := EnsureRange(Round(Fx), 0, 255);
            if I = 0 then
                Result.PixelRed[X, Y] := J
            else if I = 1 then
                Result.PixelGreen[X, Y] := J
            else
                Result.PixelBlue[X, Y] := J;
          end;
      end;
end;


{ ---------------------------------------------------------------- analysis -- }

function GearContactAnalyze(const Img: TMRaster; const Geom: TGearGeom;
  const LocalNorm: Boolean): TGearContactReport;
var
  Chroma, Norm, Luma, Den: TPatchPlane;
  Mask: TPatchMask;
  Mom: TPatchMoments;
  W, H, I, X, Y, Border: Integer;
  PxMm, PyMm, Lo, Hi, Gate, AbsMin, InMean, OutMean, InVar, Sep: Double;
  NomArea, OnArea: Double;
  Share: TArray<Double>;
begin
  Result := Default(TGearContactReport);
  Result.Ok := False;
  Result.Verdict := gvUnsure;
  Result.VerdictText := GearVerdictText(gvUnsure);
  W := Img.Width;
  H := Img.Height;
  if (W < 64) or (H < 64) then
    begin
      Result.Why := 'image smaller than 64 px: not a flank photo';
      Exit;
    end;
  if (Geom.FaceWidthMm <= 0) or (Geom.ProfileMm <= 0) then
    begin
      Result.Why := 'geometry has no size';
      Exit;
    end;
  PxMm := Geom.FaceWidthMm / W;
  PyMm := Geom.ProfileMm / H;

  { The measure is chromaticity, not brightness: (R - max(G,B)) over the local
    grey level.  Dividing by a local mean of the *chroma* would flatten a large
    print into the background - the first version did exactly that and every
    pattern came back as a few ragged hundred pixels.  Dividing by the local
    *luma* keeps the illumination out and the paint in. }
  Chroma := PatchChromaRed(Img);
  if LocalNorm then
    begin
      Luma := PatchLuma(Img);
      Den := PatchBoxMean(Luma, Max(6, W div 10));
      Norm := PatchDivide(Chroma, Den);
    end
  else
      Norm := Chroma;

  { the threshold comes from the data, inside a band that ignores the darkest
    third and the brightest half percent: the first is noise, the second is a
    specular spot that would drag Otsu up }
  Lo := PatchPercentile(Norm, 0.35);
  Hi := PatchPercentile(Norm, 0.995);
  Gate := PatchOtsu(Norm, Lo, Hi);
  Result.Gate := Gate;
  Mask := PatchThreshold(Norm, Gate);
  { A ratio measure is scale free, which is a trap: a photo with almost no
    paint on it still has the same *ratio* as a photo with a lot, so the gate
    passes both.  The floor below is what tells a faint print from a strong one,
    and it is read off this photo, not fixed in the build.  Without it a 5 %
    smeared flank came back as a 20 % contact. }
  AbsMin := Max(8, 0.40 * PatchPercentile(Chroma, 0.995));
  for I := 0 to High(Mask.On_) do
      if Mask.On_[I] and (Chroma.V[I] < AbsMin) then
          Mask.On_[I] := False;
  Border := Max(2, W div 200);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
        if (X < Border) or (Y < Border) or (X >= W - Border) or
          (Y >= H - Border) then
            Mask.On_[Y * W + X] := False;
  PatchOpen(Mask, Max(1, W div 320));
  PatchKeepBig(Mask, Max(24, W * H div 900));
  OnArea := PatchCount(Mask);
  if OnArea < 12 then
    begin
      Result.Ok := True;
      Result.Verdict := gvNone;
      Result.VerdictText := GearVerdictText(gvNone);
      Result.Confidence := 0.5;
      SetLength(Result.Warnings, 1);
      Result.Warnings[0] := '没有一个连通的红斑：要么没涂、要么没加载、要么阈值选错';
      Exit;
    end;

  { how well the two classes separate, in sigmas.  This is the honest statement
    of "is this photo good enough to judge", and it drives Confidence }
  InMean := 0;
  OutMean := 0;
  InVar := 0;
  for I := 0 to High(Norm.V) do
    if Mask.On_[I] then
        InMean := InMean + Norm.V[I]
    else
        OutMean := OutMean + Norm.V[I];
  InMean := InMean / Max(1, OnArea);
  OutMean := OutMean / Max(1, Length(Norm.V) - OnArea);
  for I := 0 to High(Norm.V) do
    if Mask.On_[I] then
        InVar := InVar + Sqr(Norm.V[I] - InMean)
    else
        InVar := InVar + Sqr(Norm.V[I] - OutMean);
  InVar := Sqrt(InVar / Max(1, Length(Norm.V)));
  if InVar < 1E-6 then
      Sep := 0
  else
      Sep := Abs(InMean - OutMean) / InVar;
  Result.Separate := Sep;

  Mom := PatchMoments(Mask);
  Result.AreaPx := Mom.Area;
  Result.CU := (Mom.Cx - W / 2) * PxMm;
  Result.CV := (Mom.Cy - H / 2) * PyMm;
  Result.RU := Mom.Major * PxMm;
  Result.RV := Mom.Minor * PyMm;
  Result.AngleDeg := Mom.AngleDeg;

  NomArea := Abs((Geom.NomU1 - Geom.NomU0) * Geom.FaceWidthMm) *
    Abs((Geom.NomV1 - Geom.NomV0) * Geom.ProfileMm);
  if NomArea < 1E-6 then
    begin
      Result.Why := 'nominal contact zone has no area';
      Exit;
    end;
  Result.ContactShare := (OnArea * PxMm * PyMm) / NomArea;
  Result.FlankShare := OnArea / (W * H);

  { 3 x 3 grid over the nominal zone: row 0 is the tip }
  PatchGridShare(Mask,
    Round(Geom.NomU0 * W), Round(Geom.NomV0 * H),
    Round(Geom.NomU1 * W), Round(Geom.NomV1 * H), 3, 3, Share);
  if Length(Share) = 9 then
    begin
      Result.Grid := Share;
      Result.LoadTip := (Share[0] + Share[1] + Share[2]) / 3;
      Result.LoadMidV := (Share[3] + Share[4] + Share[5]) / 3;
      Result.LoadRoot := (Share[6] + Share[7] + Share[8]) / 3;
      Result.LoadToe := (Share[0] + Share[3] + Share[6]) / 3;
      Result.LoadMidU := (Share[1] + Share[4] + Share[7]) / 3;
      Result.LoadHeel := (Share[2] + Share[5] + Share[8]) / 3;
    end;

  Result.SpanU := PatchSpan95(Mask, True) * PxMm;
  Result.SpanV := PatchSpan95(Mask, False) * PyMm;

  { verdict: area first, then where the centroid sits, then the shape }
  SetLength(Result.Warnings, 0);
  if Result.ContactShare < 0.015 then
      Result.Verdict := gvNone
  else if Result.ContactShare < 0.10 then
      Result.Verdict := gvSmall
  else if (Mom.Minor > 0.01) and (Mom.Major / Mom.Minor > 1.9) and
    (Abs(Result.AngleDeg) > 18) and (Abs(Result.AngleDeg) < 72) then
      Result.Verdict := gvDiagonal
  else if Result.CV < -Geom.ProfileMm * 0.12 then
      Result.Verdict := gvHigh
  else if Result.CV > Geom.ProfileMm * 0.12 then
      Result.Verdict := gvLow
  else if Result.CU < -Geom.FaceWidthMm * 0.10 then
      Result.Verdict := gvToe
  else if Result.CU > Geom.FaceWidthMm * 0.10 then
      Result.Verdict := gvHeel
  else
      Result.Verdict := gvOk;
  Result.VerdictText := GearVerdictText(Result.Verdict);
  Result.Confidence := EnsureRange(Sep / 3.2, 0, 1) * EnsureRange(OnArea / 400, 0.2, 1);
  if Sep < 1.6 then
    begin
      Result.Confidence := Min(Result.Confidence, 0.35);
      SetLength(Result.Warnings, Length(Result.Warnings) + 1);
      Result.Warnings[High(Result.Warnings)] :=
        Format('两类分不开（%.1f sigma）：换一张有直射光的照片', [Sep]);
    end;
  if Result.FlankShare > 0.55 then
    begin
      SetLength(Result.Warnings, Length(Result.Warnings) + 1);
      Result.Warnings[High(Result.Warnings)] :=
        '红斑占了大半幅面：涂料太厚或没擦掉，接触区判不准';
    end;
  if Result.ContactShare > 1.4 then
    begin
      SetLength(Result.Warnings, Length(Result.Warnings) + 1);
      Result.Warnings[High(Result.Warnings)] :=
        '红斑超出名义接触区：多半是整面涂了粉，需要重涂';
    end;
  Result.Ok := True;
end;

end.
