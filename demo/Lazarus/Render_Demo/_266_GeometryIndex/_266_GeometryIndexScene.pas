unit _266_GeometryIndexScene;

{
  Render_Demo 266 - Geometry Suite Index: the scene.

  Ported from S:\Render_Demo\_266_GeometryIndex (TDemoGeometryIndex).

  A contact sheet, not a lab: five tiles, one per geometry demo, each carrying
  the number, the project name, the unit it exercises and two short lines about
  what it proves.  The sixth cell is the legend.

  Port notes:

    * the source laid the page out at fixed 1600 x 900 coordinates.  The host
      here renders into the live canvas minus the 320 px sidebar, so every
      rectangle is derived from Ctx.Width / Ctx.Height instead.
    * the source declared GLYPH SPIN and never read it - the slider was dead.
      Here it turns the accent strokes inside every glyph, so the parameter does
      something and the automated captures differ per frame.
    * the source tile names ran past the glyph box at 18 pt because the FMX
      label clipped.  Z.DrawEngine does not clip, so the tile names are short
      forms and the full titles live in each lab's own header.

  Live parameter: GLYPH SPIN.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.Geometry.Low, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Lab;

type
  TDemoGeometryIndex = class(TDemoScene)
  private
    FDrawMs: Double;
    FSpin: Single;
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewGeometryIndexScene: TDemoScene;

implementation

constructor TDemoGeometryIndex.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := 'geometry_index';
  Meta.Title := 'Geometry Suite Index';
  Meta.Subtitle := 'five labs over four Z units';
  Meta.Description :=
    'Contact sheet of the geometry demos: what each lab shows and which unit it exercises.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'GLYPH SPIN', 0.0, 360.0, 0.0, ' deg');
end;

{ Rotates P around O.  Decorative accents only, never data. }
function SpinPt(const P, O: TDEVec; Angle: Single): TDEVec;
var
  S, Cc, Dx, Dy: Single;
begin
  S := Sin(Angle);
  Cc := Cos(Angle);
  Dx := P[0] - O[0];
  Dy := P[1] - O[1];
  Result := Vec2(O[0] + Dx * Cc - Dy * S, O[1] + Dx * S + Dy * Cc);
end;

procedure DrawGlyph(D: TDrawEngine; const R: TDERect; Kind: Integer;
  Spin: Single);
var
  O, P, Q: TDEVec;
  I, K: Integer;
  A, Rad, Xc, Yc, Zc, Ang, Kx, Ky: Single;
  Poly: TArrayVec2;
  Buf: array [0 .. 7] of TDEVec;
begin
  Panel(D, R, C(0.045, 0.062, 0.088, 1), C(0.16, 0.22, 0.30, 0.8), 1);
  O := Vec2((R[0, 0] + R[1, 0]) * 0.5, (R[0, 1] + R[1, 1]) * 0.5);
  Ang := DegToRad(Spin);

  { Glyph sizes are a fraction of the tile, so one routine serves a 96 px and a
    164 px box. }
  Kx := (R[1, 0] - R[0, 0]) / 164;
  Ky := (R[1, 1] - R[0, 1]) / 180;

  case Kind of
    0:
      begin
        { Two vectors and their sum: the picture of the 259 lab. }
        P := SpinPt(Vec2(O[0] + 52 * Kx, O[1] - 26 * Ky), O, Ang);
        Q := SpinPt(Vec2(O[0] + 22 * Kx, O[1] - 72 * Ky), O, Ang);
        LabArrowSmall(D, O, P, GreenColor, 2);
        LabArrowSmall(D, O, SpinPt(Vec2(O[0] - 30 * Kx, O[1] - 46 * Ky), O, Ang),
          AccentColor, 2);
        LabArrowSmall(D, O, Q, AmberColor, 2);
        D.DrawLine(P, Q, C(0.40, 0.48, 0.58, 0.7), 1);
      end;
    1:
      begin
        { A star outline with a few interior chords hinting at the mesh. }
        SetLength(Poly, 10);
        for I := 0 to 9 do
          begin
            A := I / 10 * 2 * PI + PI * 0.5 + Ang;
            if Odd(I) then
                Rad := 34
            else
                Rad := 72;
            Poly[I] := Vec2(O[0] + Cos(A) * Rad * Kx, O[1] - Sin(A) * Rad * Ky);
          end;
        D.DrawArrayLine(Poly, True, C(0.62, 0.45, 1.0, 0.95), 2);
        D.DrawLine(Poly[1], Poly[3], C(0.35, 0.55, 0.75, 0.55), 1);
        D.DrawLine(Poly[3], Poly[5], C(0.35, 0.55, 0.75, 0.55), 1);
        D.DrawLine(Poly[5], Poly[7], C(0.35, 0.55, 0.75, 0.55), 1);
      end;
    2:
      begin
        { Wire cube under the same isometric rule the labs use.  Bit 0 is x,
          bit 1 is y, bit 2 is z, so an edge joins two corners that differ in
          exactly one bit. }
        for I := 0 to 7 do
          begin
            Xc := ((I and 1) * 2 - 1) * 30 * Kx;
            Yc := (((I shr 1) and 1) * 2 - 1) * 30 * Ky;
            Zc := (((I shr 2) and 1) * 2 - 1) * 30 * Kx;
            Buf[I] := Vec2(O[0] + (Xc - Zc) * LAB_COS30,
              O[1] - ((Xc + Zc) * 0.5 - Yc));
          end;
        for I := 0 to 7 do
          for K := 0 to 2 do
            if (I and (1 shl K)) = 0 then
              begin
                if K = 1 then
                    D.DrawLine(Buf[I], Buf[I or (1 shl K)], AccentColor, 2)
                else
                    D.DrawLine(Buf[I], Buf[I or (1 shl K)],
                      C(0.40, 0.72, 0.95, 0.65), 1);
              end;
      end;
    4:
      begin
        { Axis aligned box with two probe dots: the picture of the 264 lab. }
        for I := 0 to 7 do
          begin
            Xc := ((I and 1) * 52 - 26) * Kx;
            Yc := (((I shr 1) and 1) * 44 - 22) * Ky;
            Zc := (((I shr 2) and 1) * 34 - 17) * Kx;
            Buf[I] := Vec2(O[0] + (Xc - Zc) * LAB_COS30,
              O[1] - ((Xc + Zc) * 0.5 - Yc));
          end;
        for I := 0 to 7 do
          for K := 0 to 2 do
            if (I and (1 shl K)) = 0 then
                D.DrawLine(Buf[I], Buf[I or (1 shl K)],
                  C(0.40, 0.72, 0.95, 0.80), 1);
        D.FillEllipse(SpinPt(Vec2(O[0] + 6 * Kx, O[1] + 4 * Ky), O, Ang), 4,
          C(0.30, 0.90, 0.55, 1));
        D.FillEllipse(SpinPt(Vec2(O[0] + 44 * Kx, O[1] - 30 * Ky), O, Ang), 4,
          C(0.90, 0.40, 0.35, 1));
      end;
  else
    begin
      { Horizon ring plus forward and up axes: the picture of the 263 lab. }
      SetLength(Poly, 36);
      for I := 0 to 35 do
        begin
          A := I / 36 * 2 * PI;
          Poly[I] := Vec2(O[0] + Cos(A) * 66 * Kx, O[1] - Sin(A) * 24 * Ky);
        end;
      D.DrawArrayLine(Poly, True, C(0.30, 0.40, 0.50, 0.9), 1);
      LabArrowSmall(D, O, SpinPt(Vec2(O[0], O[1] - 56 * Ky), O, Ang),
        AmberColor, 2);
      LabArrowSmall(D, O, SpinPt(Vec2(O[0] + 42 * Kx, O[1] + 28 * Ky), O, Ang),
        GreenColor, 2);
      D.DrawLine(SpinPt(Vec2(O[0] - 56 * Kx, O[1] + 8 * Ky), O, Ang),
        SpinPt(Vec2(O[0] + 56 * Kx, O[1] + 8 * Ky), O, Ang),
        C(0.55, 0.62, 0.72, 0.8), 1);
    end;
  end;
end;

procedure DrawTile(D: TDrawEngine; const R: TDERect; const Num, Name, Unit_,
  Line1, Line2: string; Glyph: Integer; Spin: Single);
var
  G: TDERect;
  GW, Tw: Single;
begin
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);

  { Right column: a square glyph.  Left column: every string, always given the
    room that is left, because DrawText does not clip. }
  GW := Min(120, (R[1, 0] - R[0, 0]) * 0.34);
  G := RectV2(R[1, 0] - 18 - GW, R[0, 1] + 26, R[1, 0] - 18, R[0, 1] + 26 + GW);
  DrawGlyph(D, G, Glyph, Spin);
  Tw := G[0, 0] - R[0, 0] - 34;

  TextAt(D, R[0, 0] + 18, R[0, 1] + 14, 110, Num, 22,
    C(0.30, 0.42, 0.55, 1.0));
  TextAt(D, R[0, 0] + 18, R[0, 1] + 54, Tw, Name, 15, InkColor);
  Tag(D, R[0, 0] + 18, R[0, 1] + 84, Tw, Unit_, AccentColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 122, Tw, Line1, 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 152, Tw, Line2, 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 24, R[1, 0] - R[0, 0] - 36,
    'run the exe from ../Binary', 11, C(0.42, 0.52, 0.62, 1.0));
end;

procedure DrawLegend(D: TDrawEngine; const R: TDERect);
const
  UNIT_LINE: array [0 .. 3] of string =
    ('Z.Geometry2D  /  259 260', 'Z.Geometry.Low  /  262',
     'Z.Geometry.Rotation  /  263', 'Z.Geometry3D  /  264');
var
  Tw, Step, Y: Single;
  I: Integer;
begin
  Tw := R[1, 0] - R[0, 0] - 36;
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 14, Tw, 'THE SUITE', 15, InkColor);

  { Row spacing follows the cell height, so all four units stay on the sheet at
    any window size instead of running into the footer lines. }
  Step := (R[1, 1] - R[0, 1] - 136) / 4;
  if Step > 36 then
      Step := 36;
  if Step < 22 then
      Step := 22;
  Y := R[0, 1] + 50;
  for I := 0 to 3 do
    begin
      TextAt(D, R[0, 0] + 18, Y, Tw, UNIT_LINE[I], 12, AccentColor);
      Y := Y + Step;
    end;

  TextAt(D, R[0, 0] + 18, R[1, 1] - 54, Tw,
    'each lab: lpi + lpr + lfm + pas', 11, C(0.42, 0.52, 0.62, 1.0));
  TextAt(D, R[0, 0] + 18, R[1, 1] - 40, Tw,
    'exe in ../Binary, units in ../Temp/lib', 11,
    C(0.42, 0.52, 0.62, 1.0));
end;

procedure TDemoGeometryIndex.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Left, Right, Top, Bottom, Gap, CW, RH: Single;
  T: array [0 .. 5] of TDERect;
  Watch: Double;
  I: Integer;
begin
  Watch := PerfMs;
  D.ResetCamera;
  FSpin := Ctx.LiveParam[0];

  DrawHeader(D, Ctx, 'GEOMETRY SUITE  /  06', 'Geometry Suite Index',
    'five live labs over four Z units');

  { 3 x 2 grid derived from the live canvas, so the sheet survives any window
    the host hands us. }
  Left := 62;
  Right := Ctx.Width - 62;
  Top := 222;
  Bottom := Ctx.Height - 92;
  Gap := 16;
  CW := (Right - Left - 2 * Gap) / 3;
  RH := (Bottom - Top - Gap) / 2;
  for I := 0 to 5 do
    T[I] := RectV2(Left + (I mod 3) * (CW + Gap),
      Top + (I div 3) * (RH + Gap),
      Left + (I mod 3) * (CW + Gap) + CW,
      Top + (I div 3) * (RH + Gap) + RH);

  DrawTile(D, T[0], '259', 'Vector and Shape', 'Z.Geometry2D',
    'vec2 add and dot', 'mirror across a line', 0, FSpin);
  DrawTile(D, T[1], '260', 'Polygon and Packing', 'Z.Geometry2D',
    'ConvexHull over a cloud', 'Delaunay, concave outline', 1, FSpin);
  DrawTile(D, T[2], '262', 'Affine Vector', 'Z.Geometry.Low',
    'rotation matrix on a cube', 'cross product and slerp', 2, FSpin);
  DrawTile(D, T[3], '263', 'Pitch Turn Roll', 'Z.Geometry.Rotation',
    'SetPitch, SetTurn, SetRoll', 'other axes must read zero', 3, FSpin);
  DrawTile(D, T[4], '264', 'Matrix and Box', 'Z.Geometry3D',
    'chain, lerp, swept AABB', 'PointIn inside and out', 4, FSpin);
  DrawLegend(D, T[5]);

  DrawFooter(D, Ctx,
    'RUN: --auto writes <exe>_frame_NN.png   /   --ui-shot saves <exe>_screen.png');
  FDrawMs := PerfMs - Watch;
end;

procedure TDemoGeometryIndex.Report(const ALog: TStrings);
begin
  ALog.Add(Format('geometryindex: spin=%.1f tiles=5 glyphs=6 queue_ms=%.2f',
    [FSpin, FDrawMs]));
end;

function NewGeometryIndexScene: TDemoScene;
begin
  Result := TDemoGeometryIndex.Create;
end;

end.
