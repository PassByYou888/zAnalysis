unit _246_HexMosaicScene;

{
  Render_Demo 246 - Hex Mosaic: the scene.

  Ported from S:\Render_Demo\_246_HexMosaic\_246_HexMosaicFrm.pas
  (TDemoHexMosaic).

  A honeycomb of 16 x 24 flat-top hexagons.  Each cell is drawn as a dark rim
  hexagon, a slightly smaller fill hexagon, two translucent bevel facets and one
  specular edge line; every value comes from Hash01 of the cell coordinates, so
  the mosaic is deterministic and a captured frame is reproducible.

  Cell colour follows three bands of the hash: plain slate (most cells), teal
  glass and amber glass.  A cell above 0.94 also gets an emissive dot.

  Live parameters: CELL, GLOW, PULSE.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

type
  TDemoHexMosaic = class(TDemoScene)
  private
    FLiveCell, FLiveGlow, FLivePulse, FLiveT: Single;
    FDrawMs: Double;
    procedure DrawBackdrop(D: TDrawEngine);
    function HexPoints(CX, CY, Radius: Single): TArrayVec2;
    procedure DrawCell(D: TDrawEngine; CX, CY, Radius: Single; Col, Row: Integer);
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewHexMosaicScene: TDemoScene;

implementation

const
  HEX_R = 45.0;
  SQRT3 = 1.7320508;
  HEX_STEP_X = SQRT3 * HEX_R;
  HEX_STEP_Y = 1.5 * HEX_R;
  { Rows -1 .. 14 and columns -1 .. 22: the border ring is drawn on purpose so a
    cell scaled by CELL leaves no gap at the page edge. }
  ROW_LO = -1;
  ROW_HI = 14;
  COL_LO = -1;
  COL_HI = 22;

function EDC(const AC: TRGB; AAlpha: Single): TDEColor;
begin
  Result := C(AC.R / 255.0, AC.G / 255.0, AC.B / 255.0, AAlpha);
end;

constructor TDemoHexMosaic.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '30_hex_mosaic';
  Meta.Title := 'Hex Mosaic';
  Meta.Subtitle := 'A honeycomb of tinted glass tiles with bevel highlights';
  Meta.Description := 'Deterministic hex cells, dark rims and a few emissive accents.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'CELL', 0.70, 1.40, 1.0, ' x');
  SetLiveParamSpec(1, 'GLOW', 0.50, 1.50, 1.0, ' x');
  SetLiveParamSpec(2, 'PULSE', 0.0, 2.0, 1.0, ' x');
end;

procedure TDemoHexMosaic.DrawBackdrop(D: TDrawEngine);
const
  BANDS = 179;
var
  I: Integer;
  T: Single;
  Col: TRGB;
begin
  { A fine vertical ramp: 179 one-to-five-pixel bands.  A coarse ramp would show
    its steps through the gaps between cells. }
  for I := 0 to BANDS - 1 do
    begin
      T := I / 179.0;
      Col := Ramp(T, [RGB(3, 6, 12), RGB(5, 10, 20), RGB(8, 18, 30),
        RGB(14, 26, 38)]);
      D.FillBox(RectV2(0, I * DEMO_HEIGHT div BANDS,
        DEMO_WIDTH, (I + 1) * DEMO_HEIGHT div BANDS + 1), EDC(Col, 1.0));
    end;

  { A broad cool glow behind the mosaic; a single ellipse avoids ring banding. }
  D.FillEllipse(RectV2(430, 190, 1170, 760), EDC(RGB(34, 82, 104), 0.05));
  for I := 0 to 7 do
    D.DrawLine(Vec2(-100 + I * 70, 900), Vec2(620 + I * 70, -40),
      EDC(RGB(110, 180, 200), 0.022), 50);
end;

function TDemoHexMosaic.HexPoints(CX, CY, Radius: Single): TArrayVec2;
var
  I: Integer;
  A: Single;
begin
  SetLength(Result, 6);
  for I := 0 to 5 do
    begin
      A := I * Pi / 3.0;
      Result[I] := Vec2(CX + Cos(A) * Radius, CY + Sin(A) * Radius);
    end;
end;

procedure TDemoHexMosaic.DrawCell(D: TDrawEngine; CX, CY, Radius: Single;
  Col, Row: Integer);
var
  H, Dist, T, Wave: Single;
  Outer, Inner, Bevel: TArrayVec2;
  Fill, Rim, Accent, Hi: TRGB;
begin
  H := Hash01(Col, Row, 13001);
  Dist := Sqrt(Sqr((CX - DEMO_WIDTH * 0.52) / DEMO_WIDTH) +
    Sqr((CY - DEMO_HEIGHT * 0.48) / DEMO_HEIGHT));
  T := Clamp01(1.0 - Dist * 1.6);
  Wave := 0.5 + 0.5 * Sin(FLiveT * 1.4 * FLivePulse + Col * 0.42 + Row * 0.31);

  if H > 0.88 then
    begin
      Fill := Ramp(H, [RGB(116, 82, 54), RGB(206, 138, 66), RGB(255, 208, 120)]);
      Accent := RGB(255, 210, 130);
      Rim := RGB(47, 30, 22);
      Hi := RGB(255, 242, 190);
    end
  else if H > 0.70 then
    begin
      Fill := Ramp(H, [RGB(34, 96, 108), RGB(50, 148, 148), RGB(156, 224, 206)]);
      Accent := RGB(88, 220, 210);
      Rim := RGB(14, 38, 44);
      Hi := RGB(214, 255, 244);
    end
  else
    begin
      Fill := Ramp(H, [RGB(26, 36, 54), RGB(44, 58, 82), RGB(74, 78, 98)]);
      Accent := RGB(140, 160, 184);
      Rim := RGB(7, 10, 18);
      Hi := RGB(194, 210, 226);
    end;

  { Centre cells are lifted, the border sinks: (0.22 + T * 0.56) keeps the outer
    ring dark enough that the mosaic reads as a lit panel, not a flat sheet. }
  Fill := MixRGB(RGB(8, 12, 20), Fill, (0.22 + T * 0.56) * FLiveGlow);
  Fill := MixRGB(Fill, Accent, T * 0.18 * FLiveGlow * (0.65 + 0.35 * Wave));

  Outer := HexPoints(CX, CY, Radius);
  D.FillPolygon(Outer, EDC(Rim, 1.0));

  { A 1.8 px inset is the rim thickness: the dark ring between two cells is then
    3.6 px, which is what separates them at page scale. }
  Inner := HexPoints(CX, CY, Radius - 1.8);
  D.FillPolygon(Inner, EDC(Fill, 1.0));

  { Two translucent facets suggest a beveled glass face. }
  SetLength(Bevel, 4);
  Bevel[0] := Vec2(CX, CY);
  Bevel[1] := Vec2(CX + Cos(4.0 * Pi / 3.0) * (Radius - 1.8),
                    CY + Sin(4.0 * Pi / 3.0) * (Radius - 1.8));
  Bevel[2] := Vec2(CX + Cos(5.0 * Pi / 3.0) * (Radius - 1.8),
                    CY + Sin(5.0 * Pi / 3.0) * (Radius - 1.8));
  Bevel[3] := Vec2(CX + Cos(0.0) * (Radius - 1.8),
                    CY + Sin(0.0) * (Radius - 1.8));
  D.FillPolygon(Bevel, EDC(Hi, (0.055 + T * 0.07) * FLiveGlow));

  SetLength(Bevel, 3);
  Bevel[0] := Vec2(CX, CY);
  Bevel[1] := Vec2(CX + Cos(Pi / 3.0) * (Radius - 2.0),
                    CY + Sin(Pi / 3.0) * (Radius - 2.0));
  Bevel[2] := Vec2(CX + Cos(2.0 * Pi / 3.0) * (Radius - 2.0),
                    CY + Sin(2.0 * Pi / 3.0) * (Radius - 2.0));
  D.FillPolygon(Bevel, EDC(RGB(3, 6, 10), 0.10));

  { The top-left edge gets a thin specular line. }
  D.DrawLine(Vec2(CX + Cos(4.0 * Pi / 3.0) * (Radius - 1.2),
    CY + Sin(4.0 * Pi / 3.0) * (Radius - 1.2)),
    Vec2(CX + Cos(5.0 * Pi / 3.0) * (Radius - 1.2),
      CY + Sin(5.0 * Pi / 3.0) * (Radius - 1.2)),
    EDC(Hi, (0.22 + T * 0.18) * FLiveGlow), 1);

  if H > 0.94 then
    D.FillEllipse(RectV2(CX - 3, CY - 3, CX + 3, CY + 3),
      EDC(Accent, 0.72 * FLiveGlow * (0.75 + 0.25 * Wave)));
end;

procedure TDemoHexMosaic.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Row, Col: Integer;
  CX, CY, Radius: Single;
  Watch: Double;
begin
  Watch := PerfMs;
  FLiveCell := Ctx.LiveParam[0];
  FLiveGlow := Ctx.LiveParam[1];
  FLivePulse := Ctx.LiveParam[2];
  FLiveT := Ctx.Time;

  Radius := HEX_R * FLiveCell;
  DrawBackdrop(D);

  { Odd rows are offset by half a step in x: that is what makes the packing a
    honeycomb instead of a grid of separate hexagons. }
  for Row := ROW_LO to ROW_HI do
    for Col := COL_LO to COL_HI do
      begin
        CX := -16 + (Col + Row mod 2 * 0.5) * HEX_STEP_X * FLiveCell;
        CY := -18 + Row * HEX_STEP_Y * FLiveCell;
        DrawCell(D, CX, CY, Radius, Col, Row);
      end;

  FDrawMs := PerfMs - Watch;

  EffectChrome(D, Ctx, '30', 'Hex Mosaic',
    'A honeycomb of tinted glass tiles with bevel highlights',
    Format('LIVE MOSAIC: cell / glow / pulse  /  %d CELLS  /  GEOMETRY %.1f ms  /  OUTPUT: ' + CanvasLabelLower,
    [(ROW_HI - ROW_LO + 1) * (COL_HI - COL_LO + 1), FDrawMs]));
end;

procedure TDemoHexMosaic.Report(const ALog: TStrings);
begin
  ALog.Add(Format('hexmosaic: cells=%d cell=%.2f glow=%.2f geometry_ms=%.1f',
    [(ROW_HI - ROW_LO + 1) * (COL_HI - COL_LO + 1), FLiveCell, FLiveGlow, FDrawMs]));
end;

function NewHexMosaicScene: TDemoScene;
begin
  Result := TDemoHexMosaic.Create;
end;

end.
