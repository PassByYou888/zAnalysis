unit _259_Geometry2DVectorLabScene;

{
  Render_Demo 259 - Vector and Shape Lab: the scene.

  Ported from S:\Render_Demo\_259_Geometry2DVectorLab\_259_Geometry2DVectorLabFrm.pas
  (TDemoGeometry2DVectorLab).

  Three live canvases, one per Z.Geometry2D operation family:

    A  Vec2Add / Vec2Sub      the parallelogram rule, plus a Vec2Lerp walk
    B  Vec2DotProduct         projection parameter, foot of the perpendicular,
                              Vec2Norm / Vec2Length difference, right angle mark
    C  Vec2Rotation / Mirror  a triangle rotated about the centre of its own
                              bounding box, mirrored across x = 1.25, and a
                              rectangle mirrored through the TRectV2 overload

  Departures from the source, each forced by a measured defect:

  1. The source pinned the three columns to 1600 px and shifted the origin of
     panel C left by 40 px at a fixed 85 px/unit.  The mirrored shapes then end
     at x = 3.4 units, which lands outside the arena: the source clipped them.
     Here every panel derives its scale and origin from the bounding box of
     everything it has to draw, so nothing is cut at any page width.
  2. Note text was 11 pt; body text must be 12 pt or more, so all notes are
     raised to 12 pt and the readout strings shortened to still fit the column.

  Live parameters: B ANGLE, B LENGTH, TURN.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoGeometry2DVectorLab = class(TDemoScene)
  private
    FDrawMs: Double;
    FBeta: Single;
    procedure DrawAddPanel(D: TDrawEngine; const R: TDERect; const Ctx: TDemoContext);
    procedure DrawDotPanel(D: TDrawEngine; const R: TDERect; const Ctx: TDemoContext);
    procedure DrawTransformPanel(D: TDrawEngine; const R: TDERect; const Ctx: TDemoContext);
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewVectorLabScene: TDemoScene;

implementation

const
  { The fixed operand: only b moves, which keeps the dot product readable. }
  LAB_AX = 0.55;
  LAB_AY = 0.30;
  NOTE_COLOR = 0.62;

function LabA: TVec2;
begin
  Result := Vec2(LAB_AX, LAB_AY);
end;

function LabB(AngleDeg, Len: Single): TVec2;
begin
  Result := Vec2(Cos(DegToRad(AngleDeg)) * Len, Sin(DegToRad(AngleDeg)) * Len);
end;

{ Model space is y-up, the canvas is y-down, so y is negated here and nowhere
  else: every helper below works in screen space afterwards. }
function LabToScreen(const V, Origin: TVec2; Scale: Single): TVec2;
begin
  Result := Vec2(Origin[0] + V[0] * Scale, Origin[1] - V[1] * Scale);
end;

{ Display angle in degrees, counter clockwise from +x.  Deliberately not
  Vec2Angle: that one reports the angle of the opposite vector, which is right
  for rotating a point around an axis but misleading in a readout. }
function LabAngleOf(const V: TVec2): Single;
begin
  Result := RadToDeg(ArcTan2(V[1], V[0]));
end;

procedure LabArrow(D: TDrawEngine; const A, B: TVec2; Color: TDEColor;
  Width: Single);
var
  Dir: TVec2;
  Angle, HeadLen: Single;
begin
  D.DrawLine(A, B, Color, Width);
  Dir := Vec2Sub(B, A);
  if Vec2Length(Dir) < 0.5 then
      Exit;
  Dir := Vec2Normalize(Dir);
  Angle := ArcTan2(Dir[1], Dir[0]);
  HeadLen := 8 + Width * 4;
  D.DrawLine(B, Vec2(B[0] - HeadLen * Cos(Angle - 0.42),
    B[1] - HeadLen * Sin(Angle - 0.42)), Color, Width);
  D.DrawLine(B, Vec2(B[0] - HeadLen * Cos(Angle + 0.42),
    B[1] - HeadLen * Sin(Angle + 0.42)), Color, Width);
end;

{ The engine has no dash style; a dashed segment is drawn as short solid
  pieces.  Keeping it out of the draw path would make the construction lines
  read as real edges. }
procedure LabDashed(D: TDrawEngine; const A, B: TVec2; Color: TDEColor;
  Dash: Single);
var
  Dir: TVec2;
  Len, Pos, Seg: Single;
begin
  Len := Vec2Length(Vec2Sub(B, A));
  if Len < 0.5 then
      Exit;
  Dir := Vec2Div(Vec2Sub(B, A), Len);
  Pos := 0;
  while Pos < Len do
    begin
      Seg := Min(Dash, Len - Pos);
      D.DrawLine(Vec2(A[0] + Dir[0] * Pos, A[1] + Dir[1] * Pos),
        Vec2(A[0] + Dir[0] * (Pos + Seg), A[1] + Dir[1] * (Pos + Seg)), Color, 1);
      Pos := Pos + Seg + Dash;
    end;
end;

procedure LabArc(D: TDrawEngine; const O: TVec2; Radius: Single;
  StartDeg, EndDeg: Single; Color: TDEColor);
var
  I: Integer;
  Step, P1, P2: Single;
  A, B: TVec2;
begin
  Step := (EndDeg - StartDeg) / 40;
  for I := 0 to 39 do
    begin
      P1 := StartDeg + Step * I;
      P2 := StartDeg + Step * (I + 1);
      A := Vec2(O[0] + Radius * Cos(DegToRad(P1)), O[1] - Radius * Sin(DegToRad(P1)));
      B := Vec2(O[0] + Radius * Cos(DegToRad(P2)), O[1] - Radius * Sin(DegToRad(P2)));
      D.DrawLine(A, B, Color, 1);
    end;
end;

procedure LabRightAngle(D: TDrawEngine; const Corner, ToA, ToB: TVec2;
  SizePx: Single; Color: TDEColor);
var
  U1, U2, P1, P2, P3: TVec2;
begin
  U1 := Vec2Normalize(Vec2Sub(ToA, Corner));
  U2 := Vec2Normalize(Vec2Sub(ToB, Corner));
  P1 := Vec2(Corner[0] + U1[0] * SizePx, Corner[1] + U1[1] * SizePx);
  P3 := Vec2(Corner[0] + U2[0] * SizePx, Corner[1] + U2[1] * SizePx);
  P2 := Vec2(P1[0] + U2[0] * SizePx, P1[1] + U2[1] * SizePx);
  D.DrawLine(P1, P2, Color, 1);
  D.DrawLine(P2, P3, Color, 1);
end;

{ A model rectangle becomes a screen rectangle.  Because y is flipped the two
  corners have to be re-ordered, otherwise a mirror across a horizontal line
  would produce an inverted box that FillBox would silently clamp. }
function LabRect(const RM: TRectV2; const Origin: TVec2; Scale: Single): TDERect;
var
  P0, P1: TVec2;
begin
  P0 := LabToScreen(RM[0], Origin, Scale);
  P1 := LabToScreen(RM[1], Origin, Scale);
  Result := RectV2(Min(P0[0], P1[0]), Min(P0[1], P1[1]),
    Max(P0[0], P1[0]), Max(P0[1], P1[1]));
end;

constructor TDemoGeometry2DVectorLab.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := 'geom2d_vector_lab';
  Meta.Title := 'Vector and Shape Lab';
  Meta.Subtitle := 'vec2 arithmetic, dot product, projection, rotation and mirror';
  Meta.Description := 'One live canvas per Z.Geometry2D operation family.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'B ANGLE', 0.0, 360.0, 145.0, ' deg');
  SetLiveParamSpec(1, 'B LENGTH', 0.30, 1.55, 1.05, ' u');
  SetLiveParamSpec(2, 'TURN', 0.0, 360.0, 75.0, ' deg');
end;

procedure TDemoGeometry2DVectorLab.DrawAddPanel(D: TDrawEngine; const R: TDERect;
  const Ctx: TDemoContext);
var
  Arena: TDERect;
  O, PA, PB, PAB, PSUB, P: TVec2;
  A, B, Lp: TVec2;
  Poly: TArrayVec2;
  I: Integer;
  T, Scale, AW, AH, Extent: Single;
begin
  Panel(D, R, C(0.045, 0.058, 0.080, 1.0), C(0.18, 0.26, 0.36, 0.70), 1);
  D.DrawText('A / ADD - SUB', 15, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 18,
    R[0, 1] + 32), InkColor, False);
  D.DrawText('a + b is one diagonal, a - b the other', 12,
    RectV2(R[0, 0] + 18, R[0, 1] + 36, R[1, 0] - 18, R[0, 1] + 54), C(0.55, 0.65, 0.76, 1.0), False);

  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 66, R[1, 0] - 16, R[1, 1] - 104);
  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);
  DrawGrid(D, Arena, 25, C(0.095, 0.130, 0.180, 1));

  A := LabA;
  B := LabB(Ctx.LiveParam[0], Ctx.LiveParam[1]);

  { Scale from the worst case this panel can draw, so the longest setting of
    b still leaves the parallelogram inside the arena. }
  AW := Arena[1, 0] - Arena[0, 0];
  AH := Arena[1, 1] - Arena[0, 1];
  { Fit what this frame actually draws rather than the worst case, so a short b
    does not leave the arena half empty. }
  Extent := Max(Vec2Length(Vec2Add(A, B)), Vec2Length(Vec2Sub(A, B))) + 0.35;
  Scale := Min((AW * 0.5 - 22) / Extent, (AH * 0.5 - 22) / Extent);
  if Scale > 150 then Scale := 150;
  O := Vec2((Arena[0, 0] + Arena[1, 0]) * 0.5, (Arena[0, 1] + Arena[1, 1]) * 0.5);

  D.DrawLine(Vec2(Arena[0, 0], O[1]), Vec2(Arena[1, 0], O[1]), C(0.22, 0.29, 0.37, 1), 1);
  D.DrawLine(Vec2(O[0], Arena[0, 1]), Vec2(O[0], Arena[1, 1]), C(0.22, 0.29, 0.37, 1), 1);

  PA := LabToScreen(A, O, Scale);
  PB := LabToScreen(B, O, Scale);
  PAB := LabToScreen(Vec2Add(A, B), O, Scale);
  PSUB := LabToScreen(Vec2Sub(A, B), O, Scale);

  { The parallelogram is filled first so every arrow stays readable on top. }
  SetLength(Poly, 4);
  Poly[0] := O;
  Poly[1] := PA;
  Poly[2] := PAB;
  Poly[3] := PB;
  D.FillPolygon(Poly, C(0.20, 0.62, 0.80, 0.10));
  LabDashed(D, PA, PAB, C(0.40, 0.48, 0.58, 0.9), 7);
  LabDashed(D, PB, PAB, C(0.40, 0.48, 0.58, 0.9), 7);

  LabArrow(D, O, PA, GreenColor, 2);
  LabArrow(D, O, PB, AccentColor, 2);
  LabArrow(D, O, PAB, AmberColor, 3);
  LabArrow(D, O, PSUB, PinkColor, 2);

  D.FillEllipse(O, 4, InkColor);
  D.DrawText('a', 13, InkColor, Vec2(PA[0] + 8, PA[1] - 18));
  D.DrawText('b', 13, InkColor, Vec2(PB[0] + 8, PB[1] - 18));
  D.DrawText('a+b', 13, AmberColor, Vec2(PAB[0] + 8, PAB[1] - 18));
  D.DrawText('a-b', 13, PinkColor, Vec2(PSUB[0] + 8, PSUB[1] - 18));

  { Vec2Lerp walking from a to b: the dots move with the clock, so an
    unattended capture can prove the frame is not static. }
  for I := 0 to 13 do
    begin
      T := Frac(Ctx.Time * 0.22 + I / 14);
      Lp := Vec2Lerp(A, B, T);
      P := LabToScreen(Lp, O, Scale);
      D.FillEllipse(P, 3.2, C(0.90, 0.95, 1.0, 0.85 * (1 - T)));
    end;

  D.DrawText(Format('a = (%.2f, %.2f)  len = %.3f', [A[0], A[1], Vec2Length(A)]), 12,
    RectV2(R[0, 0] + 18, R[1, 1] - 92, R[1, 0] - 18, R[1, 1] - 74), GreenColor, False);
  D.DrawText(Format('b = (%.2f, %.2f)  len = %.3f', [B[0], B[1], Vec2Length(B)]), 12,
    RectV2(R[0, 0] + 18, R[1, 1] - 70, R[1, 0] - 18, R[1, 1] - 52), AccentColor, False);
  D.DrawText(Format('a+b = (%.2f, %.2f)   a-b = (%.2f, %.2f)',
    [A[0] + B[0], A[1] + B[1], A[0] - B[0], A[1] - B[1]]), 12,
    RectV2(R[0, 0] + 18, R[1, 1] - 48, R[1, 0] - 18, R[1, 1] - 30), C(0.62, 0.72, 0.82, 1.0), False);
end;

procedure TDemoGeometry2DVectorLab.DrawDotPanel(D: TDrawEngine; const R: TDERect;
  const Ctx: TDemoContext);
var
  Arena: TDERect;
  O, PA, PB, PFoot, PNorm: TVec2;
  A, B, Foot, UnitB: TVec2;
  Dot, Squared, ProjT, AngA, AngB, CosTheta: Single;
  Scale, AW, AH, Extent: Single;
  FootNote: string;
begin
  Panel(D, R, C(0.045, 0.058, 0.080, 1.0), C(0.18, 0.26, 0.36, 0.70), 1);
  D.DrawText('B / DOT - PROJECTION', 15, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 18,
    R[0, 1] + 32), InkColor, False);
  D.DrawText('dot = lenA*lenB*cos t;  t = dot / lenA^2', 12,
    RectV2(R[0, 0] + 18, R[0, 1] + 36, R[1, 0] - 18, R[0, 1] + 54),
    C(0.55, 0.65, 0.76, 1.0), False);

  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 66, R[1, 0] - 16, R[1, 1] - 104);
  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);
  DrawGrid(D, Arena, 25, C(0.095, 0.130, 0.180, 1));

  A := LabA;
  B := LabB(Ctx.LiveParam[0], Ctx.LiveParam[1]);

  AW := Arena[1, 0] - Arena[0, 0];
  AH := Arena[1, 1] - Arena[0, 1];
  Extent := 1.95;
  Scale := Min((AW * 0.5 - 22) / Extent, (AH * 0.5 - 22) / Extent);
  if Scale > 130 then Scale := 130;
  O := Vec2((Arena[0, 0] + Arena[1, 0]) * 0.5, (Arena[0, 1] + Arena[1, 1]) * 0.5);

  D.DrawLine(Vec2(Arena[0, 0], O[1]), Vec2(Arena[1, 0], O[1]), C(0.22, 0.29, 0.37, 1), 1);
  D.DrawLine(Vec2(O[0], Arena[0, 1]), Vec2(O[0], Arena[1, 1]), C(0.22, 0.29, 0.37, 1), 1);

  { Vec2Norm returns the squared length, Vec2Length the length.  The projection
    parameter needs the squared one; both are printed so the difference shows. }
  Dot := Vec2DotProduct(A, B);
  Squared := Vec2Norm(A);
  if Squared > 0.0001 then
      ProjT := Dot / Squared
  else
      ProjT := 0;
  Foot := Vec2Mul(A, ProjT);
  UnitB := Vec2Normalize(B);

  PA := LabToScreen(A, O, Scale);
  PB := LabToScreen(B, O, Scale);
  PFoot := LabToScreen(Foot, O, Scale);
  { Drawn at a fixed 0.55 unit: at the true unit length it would sit on top of b
    whenever b happens to be close to one unit long, which is the common case. }
  PNorm := LabToScreen(Vec2Mul(UnitB, 0.55), O, Scale);

  AngA := LabAngleOf(A);
  AngB := LabAngleOf(B);
  CosTheta := Cos(DegToRad(AngB - AngA));

  LabArc(D, O, Min(78, Scale * 0.62), AngA, AngB, C(0.62, 0.45, 1.0, 0.9));
  LabDashed(D, PB, PFoot, C(0.62, 0.45, 1.0, 0.85), 8);
  LabDashed(D, O, PNorm, C(0.62, 0.45, 1.0, 0.55), 6);

  LabArrow(D, O, PA, GreenColor, 2);
  LabArrow(D, O, PB, AccentColor, 2);
  LabArrow(D, O, PFoot, VioletColor, 2);

  D.FillEllipse(PFoot, 4.5, VioletColor);
  D.FillEllipse(PNorm, 3.5, C(0.62, 0.45, 1.0, 0.75));
  LabRightAngle(D, PFoot, O, PB, 13, C(0.62, 0.45, 1.0, 0.8));

  D.DrawText(Format('%.1f deg', [AngB - AngA]), 12, C(0.72, 0.60, 1.0, 1.0),
    Vec2(O[0] + 96, O[1] - 30));
  D.DrawText('foot', 12, VioletColor, Vec2(PFoot[0] + 8, PFoot[1] + 6));
  D.DrawText('b unit', 12, C(0.62, 0.45, 1.0, 0.9), Vec2(PNorm[0] - 52, PNorm[1] + 6));

  D.DrawText(Format('dot(a,b) = %.3f   cos(t) = %.3f', [Dot, CosTheta]), 12,
    RectV2(R[0, 0] + 18, R[1, 1] - 92, R[1, 0] - 18, R[1, 1] - 74), InkColor, False);
  D.DrawText(Format('len(a) = %.3f  len2(a) = %.3f  t = %.3f',
    [Vec2Length(A), Squared, ProjT]), 12,
    RectV2(R[0, 0] + 18, R[1, 1] - 70, R[1, 0] - 18, R[1, 1] - 52), GreenColor, False);
  if ProjT < 0 then
      FootNote := 't < 0: the foot sits on the opposite ray'
  else
      FootNote := 't > 0: the foot sits on the ray of a';
  D.DrawText(FootNote, 12,
    RectV2(R[0, 0] + 18, R[1, 1] - 48, R[1, 0] - 18, R[1, 1] - 30),
    C(0.55, 0.65, 0.76, 1.0), False);
end;

procedure TDemoGeometry2DVectorLab.DrawTransformPanel(D: TDrawEngine; const R: TDERect;
  const Ctx: TDemoContext);
var
  Arena: TDERect;
  O, Pivot: TVec2;
  Note: string;
  Tri, Rot, Mir: TTriangle;
  Rect_, RectMir: TRectV2;
  Line: TLineV2;
  Delta, Scale, AW, AH, MinX, MinY, MaxX, MaxY, TW, TH: Single;
  Poly: TArrayVec2;
  Src: array [0..2] of TVec2;
  I: Integer;

  procedure Take(V: TVec2);
  begin
    MinX := Min(MinX, V[0]);
    MinY := Min(MinY, V[1]);
    MaxX := Max(MaxX, V[0]);
    MaxY := Max(MaxY, V[1]);
  end;

begin
  Panel(D, R, C(0.045, 0.058, 0.080, 1.0), C(0.18, 0.26, 0.36, 0.70), 1);
  D.DrawText('C / ROTATE - MIRROR', 15, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 18,
    R[0, 1] + 32), InkColor, False);
  D.DrawText('Vec2Rotation(bbox, delta, pt);  Mirror(pt, line)', 12,
    RectV2(R[0, 0] + 18, R[0, 1] + 36, R[1, 0] - 18, R[0, 1] + 54),
    C(0.55, 0.65, 0.76, 1.0), False);

  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 66, R[1, 0] - 16, R[1, 1] - 104);
  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);
  DrawGrid(D, Arena, 25, C(0.095, 0.130, 0.180, 1));

  Delta := Ctx.LiveParam[2];
  FBeta := Delta;

  Tri[0] := Vec2(-0.90, 0.55);
  Tri[1] := Vec2(0.70, 0.20);
  Tri[2] := Vec2(-0.10, -0.85);

  { Rotation pivots around the centre of the triangle's own bounding box, which
    is what the TRectV2 overload of Vec2Rotation takes. }
  Rect_[0] := Vec2(Min(Tri[0, 0], Min(Tri[1, 0], Tri[2, 0])),
    Min(Tri[0, 1], Min(Tri[1, 1], Tri[2, 1])));
  Rect_[1] := Vec2(Max(Tri[0, 0], Max(Tri[1, 0], Tri[2, 0])),
    Max(Tri[0, 1], Max(Tri[1, 1], Tri[2, 1])));

  for I := 0 to 2 do
      Rot[I] := Vec2Rotation(Rect_, Delta, Tri[I]);

  { A vertical mirror line at x = 1.25; TLineV2 is two points. }
  Line[0] := Vec2(1.25, -1.60);
  Line[1] := Vec2(1.25, 1.60);
  Mir := Mirror(Tri, Line);

  { Mirroring a rectangle exercises the TRectV2 overload, which had to be
    corrected because it mirrored one corner twice. }
  Rect_ := RectV2(0.20, -1.05, 1.00, -0.35);
  RectMir := Mirror(Rect_, Line);

  { Fit everything this panel draws - source, rotated, mirrored, the mirrored
    rectangle and the mirror line - so nothing is cut off at any page width. }
  MinX := 1E9; MinY := 1E9; MaxX := -1E9; MaxY := -1E9;
  for I := 0 to 2 do
    begin
      Take(Tri[I]);
      Take(Rot[I]);
      Take(Mir[I]);
    end;
  Take(RectMir[0]);
  Take(RectMir[1]);
  Take(Line[0]);
  Take(Line[1]);

  AW := Arena[1, 0] - Arena[0, 0];
  AH := Arena[1, 1] - Arena[0, 1];
  TW := Max(0.2, MaxX - MinX);
  TH := Max(0.2, MaxY - MinY);
  Scale := Min((AW - 48) / TW, (AH - 40) / TH);
  if Scale > 110 then Scale := 110;
  O := Vec2(Arena[0, 0] + AW * 0.5 - (MinX + MaxX) * 0.5 * Scale,
    Arena[0, 1] + AH * 0.5 + (MinY + MaxY) * 0.5 * Scale);

  D.DrawLine(Vec2(Arena[0, 0], O[1]), Vec2(Arena[1, 0], O[1]), C(0.22, 0.29, 0.37, 1), 1);
  D.DrawLine(Vec2(O[0], Arena[0, 1]), Vec2(O[0], Arena[1, 1]), C(0.22, 0.29, 0.37, 1), 1);

  Pivot := LabToScreen(RectCentre(Rect_), O, Scale);
  for I := 0 to 2 do
      Src[I] := LabToScreen(Tri[I], O, Scale);

  SetLength(Poly, 3);
  for I := 0 to 2 do
      Poly[I] := Src[I];
  D.FillPolygon(Poly, C(0.55, 0.40, 0.95, 0.22));
  D.DrawPolygon(Poly, VioletColor, 2);

  SetLength(Poly, 3);
  for I := 0 to 2 do
      Poly[I] := LabToScreen(Rot[I], O, Scale);
  { Outline only: a filled copy would hide the source triangle underneath, and
    comparing the two shapes is the point of the panel. }
  D.DrawPolygon(Poly, AmberColor, 2);
  for I := 0 to 2 do
      D.FillEllipse(Poly[I], 3.5, AmberColor);

  SetLength(Poly, 3);
  for I := 0 to 2 do
      Poly[I] := LabToScreen(Mir[I], O, Scale);
  D.FillPolygon(Poly, C(1.0, 0.36, 0.56, 0.18));
  D.DrawPolygon(Poly, PinkColor, 2);

  D.FillBox(LabRect(RectMir, O, Scale), C(1.0, 0.36, 0.56, 0.12));
  D.DrawBox(LabRect(RectMir, O, Scale), PinkColor, 1);

  LabDashed(D, LabToScreen(Line[0], O, Scale), LabToScreen(Line[1], O, Scale),
    C(0.55, 0.62, 0.72, 0.9), 9);

  D.FillEllipse(Pivot, 4, C(0.62, 0.45, 1.0, 0.9));
  D.DrawText('pivot', 12, C(0.62, 0.45, 1.0, 0.9), Vec2(Pivot[0] - 12, Pivot[1] - 34));
  for I := 0 to 2 do
      D.FillEllipse(Src[I], 3, VioletColor);


  D.DrawText(Format('delta = %.1f deg   centre = (%.2f, %.2f)',
    [Delta, RectCentre(Rect_)[0], RectCentre(Rect_)[1]]), 12,
    RectV2(R[0, 0] + 18, R[1, 1] - 92, R[1, 0] - 18, R[1, 1] - 74), AmberColor, False);
  D.DrawText(Format('centroid = (%.2f, %.2f)',
    [(Tri[0, 0] + Tri[1, 0] + Tri[2, 0]) / 3,
    (Tri[0, 1] + Tri[1, 1] + Tri[2, 1]) / 3]), 12,
    RectV2(R[0, 0] + 18, R[1, 1] - 70, R[1, 0] - 18, R[1, 1] - 52),
    C(0.62, 0.72, 0.82, 1.0), False);
  { Narrow columns cannot hold the full sentence; the short form keeps the same
    fact without crossing the panel edge. }
  if R[1, 0] - R[0, 0] >= 400 then
      Note := 'delta > 0 is clockwise;  amber rot / pink mirror'
  else
      Note := 'delta > 0 clockwise; amber / pink';
  D.DrawText(Note, 12,
    RectV2(R[0, 0] + 18, R[1, 1] - 48, R[1, 0] - 18, R[1, 1] - 30),
    C(0.55, 0.65, 0.76, 1.0), False);
end;

procedure TDemoGeometry2DVectorLab.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Wd, ColW, Gap: Single;
  RA, RB, RC: TDERect;
  Watch: Double;
begin
  Watch := PerfMs;
  D.ResetCamera;
  DrawHeader(D, Ctx, 'GEOMETRY2D / 01', 'Vector and Shape Lab',
    'Vec2Add / Vec2Sub / Vec2DotProduct / Vec2Rotation / Mirror');

  Wd := Ctx.Width - 124;
  Gap := 16;
  ColW := (Wd - 2 * Gap) / 3;
  RA := RectV2(62, 222, 62 + ColW, Ctx.Height - 92);
  RB := RectV2(RA[1, 0] + Gap, 222, RA[1, 0] + Gap + ColW, Ctx.Height - 92);
  RC := RectV2(RB[1, 0] + Gap, 222, Ctx.Width - 62, Ctx.Height - 92);

  DrawAddPanel(D, RA, Ctx);
  DrawDotPanel(D, RB, Ctx);
  DrawTransformPanel(D, RC, Ctx);

  DrawFooter(D, Ctx, 'LIVE VECTORS: b angle / b length / turn');

  FDrawMs := PerfMs - Watch;
end;

procedure TDemoGeometry2DVectorLab.Report(const ALog: TStrings);
begin
  ALog.Add(Format('vectorlab: turn=%.1f panels=3 queue_ms=%.2f', [FBeta, FDrawMs]));
end;

function NewVectorLabScene: TDemoScene;
begin
  Result := TDemoGeometry2DVectorLab.Create;
end;

end.
