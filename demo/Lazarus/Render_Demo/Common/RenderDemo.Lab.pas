unit RenderDemo.Lab;

{
  Shared helpers for the geometry demos (_260, _262, _263, _264, _266).

  The Delphi sources each carried their own copy of these six functions; they are
  identical apart from the projection constant, so the ports share one unit.  No
  state, no ownership: everything here is a pure function of its arguments.

  LabIso is the isometric flattening used by every 3D panel:
    screen_x = ox + (x - z) * cos30 * scale
    screen_y = oy - ((x + z) * 0.5 - y) * scale
  which keeps y as the screen up axis while x and z lean left and right.

  LabHash is the deterministic 0..1 hash the source demos use for point clouds.
  It is sin based on purpose: no state, no dependency on the RTL random
  generator, and identical on every machine, so screenshots are reproducible.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.Geometry.Low, Z.DrawEngine;

const
  LAB_COS30 = 0.8660254;

type
  TLabVec3 = Z.Geometry.Low.TAffineVector;

function LabV(X, Y, Z: Single): TLabVec3;

function LabHash(I: Integer; Salt: Single): Single;

function LabIso(const V: TLabVec3; const O: TDEVec; Scale: Single): TDEVec;

function LabToScreen(const V: TVec2; const O: TDEVec; Scale: Single): TDEVec;

{ Maps a model rect into screen space.  FlipY is for model space (y up); set it
  to False for data that is already y-down, such as TRectPacking output. }
function LabRect(const RM: TRectV2; const O: TDEVec; Scale: Single;
  FlipY: Boolean): TDERect;

procedure LabArrow(D: TDrawEngine; const A, B: TDEVec; Color: TDEColor;
  Width: Single);

procedure LabArrowSmall(D: TDrawEngine; const A, B: TDEVec; Color: TDEColor;
  Width: Single);

function LabBool(Value: Boolean): string;

function LabStyleName(S: TRectPacking_Style): string;

implementation

function LabV(X, Y, Z: Single): TLabVec3;
begin
  Result[0] := X;
  Result[1] := Y;
  Result[2] := Z;
end;

function LabHash(I: Integer; Salt: Single): Single;
begin
  Result := Frac(Abs(Sin(I * 12.9898 + Salt * 78.233) * 43758.5453));
end;

function LabIso(const V: TLabVec3; const O: TDEVec; Scale: Single): TDEVec;
begin
  Result := Vec2(O[0] + (V[0] - V[2]) * LAB_COS30 * Scale,
    O[1] - ((V[0] + V[2]) * 0.5 - V[1]) * Scale);
end;

function LabToScreen(const V: TVec2; const O: TDEVec; Scale: Single): TDEVec;
begin
  Result := Vec2(O[0] + V[0] * Scale, O[1] - V[1] * Scale);
end;

function LabRect(const RM: TRectV2; const O: TDEVec; Scale: Single;
  FlipY: Boolean): TDERect;
var
  P0, P1: TDEVec;
begin
  if FlipY then
    begin
      P0 := LabToScreen(RM[0], O, Scale);
      P1 := LabToScreen(RM[1], O, Scale);
    end
  else
    begin
      P0 := Vec2(O[0] + RM[0, 0] * Scale, O[1] + RM[0, 1] * Scale);
      P1 := Vec2(O[0] + RM[1, 0] * Scale, O[1] + RM[1, 1] * Scale);
    end;
  Result[0] := Vec2(Min(P0[0], P1[0]), Min(P0[1], P1[1]));
  Result[1] := Vec2(Max(P0[0], P1[0]), Max(P0[1], P1[1]));
end;

procedure LabArrow(D: TDrawEngine; const A, B: TDEVec; Color: TDEColor;
  Width: Single);
var
  Dir: TVec2;
  Angle, HeadLen: Single;
  H1, H2: TDEVec;
begin
  D.DrawLine(A, B, Color, Width);
  Dir := Vec2Sub(B, A);
  if Vec2Length(Dir) < 0.5 then
      Exit;
  Dir := Vec2Normalize(Dir);
  Angle := ArcTan2(Dir[1], Dir[0]);
  HeadLen := 8 + Width * 4;
  H1 := Vec2(B[0] - HeadLen * Cos(Angle - 0.42), B[1] - HeadLen * Sin(Angle - 0.42));
  H2 := Vec2(B[0] - HeadLen * Cos(Angle + 0.42), B[1] - HeadLen * Sin(Angle + 0.42));
  D.DrawLine(B, H1, Color, Width);
  D.DrawLine(B, H2, Color, Width);
end;

procedure LabArrowSmall(D: TDrawEngine; const A, B: TDEVec; Color: TDEColor;
  Width: Single);
var
  Dir: TVec2;
  Angle, HeadLen: Single;
  H1, H2: TDEVec;
begin
  D.DrawLine(A, B, Color, Width);
  Dir := Vec2Sub(B, A);
  if Vec2Length(Dir) < 0.5 then
      Exit;
  Dir := Vec2Normalize(Dir);
  Angle := ArcTan2(Dir[1], Dir[0]);
  HeadLen := 5 + Width * 2.5;
  H1 := Vec2(B[0] - HeadLen * Cos(Angle - 0.45), B[1] - HeadLen * Sin(Angle - 0.45));
  H2 := Vec2(B[0] - HeadLen * Cos(Angle + 0.45), B[1] - HeadLen * Sin(Angle + 0.45));
  D.DrawLine(B, H1, Color, Width);
  D.DrawLine(B, H2, Color, Width);
end;

function LabBool(Value: Boolean): string;
begin
  if Value then
      Result := 'true'
  else
      Result := 'false';
end;

function LabStyleName(S: TRectPacking_Style): string;
begin
  case S of
    rsDynamic: Result := 'rsDynamic';
    rsL2R: Result := 'rsL2R';
    rsL2R_Sorted: Result := 'rsL2R_Sorted';
    rsT2B: Result := 'rsT2B';
    rsT2B_Sorted: Result := 'rsT2B_Sorted';
    rsOptimized: Result := 'rsOptimized';
  else
    Result := '?';
  end;
end;

end.
