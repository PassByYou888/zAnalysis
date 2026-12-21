unit _239_TunnelScene;

{
  Render_Demo 239 - Hyperspace tunnel: the scene.

  Ported from S:\Render_Demo\_239_Tunnel\_239_TunnelFrm.pas (TDemoTunnel).

  A full-screen polar field: radius drives depth, depth drives a ring pattern
  and an fBm warp, and the angle drives 24 panels.  The seams between panels and
  between rings are wider than one texel by construction - the source computed
  PanelEdge and RingEdge from the texel footprint, and those two formulas are
  kept verbatim below because dropping them turns the seams into dotted lines
  the moment the grid changes.

  Live parameters: TWIST, FLOW, RINGS.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

type
  TDemoTunnel = class(TDemoScene)
  private
    FTexture: TColorGrid;
    FBuildMs: Double;
    FLiveT, FLiveTwist, FLiveFlow, FLiveRings: Single;
    procedure BuildTexture(const Ctx: TDemoContext);
    procedure FillRows(ARowLo, ARowHi: Integer);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewTunnelScene: TDemoScene;

implementation

const
  TEX_W = 480;
  TEX_H = 270;
  LANES = 8;

constructor TDemoTunnel.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '23_tunnel';
  Meta.Title := 'Hyperspace Tunnel';
  Meta.Subtitle := 'Polar depth, concentric rings and angular panels';
  Meta.Description := 'A full-screen tunnel built from a warped polar field.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'TWIST', 0.0, 2.0, 0.8, ' x');
  SetLiveParamSpec(1, 'FLOW', 0.0, 2.0, 1.0, ' x');
  SetLiveParamSpec(2, 'RINGS', 1.0, 8.0, 3.8, '');
end;

destructor TDemoTunnel.Destroy;
begin
  FTexture.Free;
  inherited Destroy;
end;

procedure TDemoTunnel.BuildTexture(const Ctx: TDemoContext);
var
  Watch: Double;
begin
  Watch := PerfMs;
  FLiveT := Ctx.Time;
  FLiveTwist := Ctx.LiveParam[0] * 0.55;
  FLiveFlow := Ctx.LiveParam[1];
  FLiveRings := Ctx.LiveParam[2];

  if FTexture = nil then
      FTexture := TColorGrid.Create;
  FTexture.SetSize(TEX_W, TEX_H, RColor(2, 3, 10, 255));

  RunRowBlocks(FillRows, TEX_H, LANES);
  FBuildMs := PerfMs - Watch;
end;

procedure TDemoTunnel.FillRows(ARowLo, ARowHi: Integer);
var
  X, Y: Integer;
  U, V, R, A, Depth, Warp, Ring, Panel, Stripe, Glow, T: Single;
  PanelEdge, RingEdge: Single;
  Col, Grid: TRGB;
  Dst: PRColor;
begin
  for Y := ARowLo to ARowHi do
    begin
      Dst := FTexture.RowPtr(Y);
      V := (Y - TEX_H * 0.5) / (TEX_H * 0.5);
      for X := 0 to TEX_W - 1 do
        begin
          U := (X - TEX_W * 0.5) / (TEX_H * 0.5);
          R := Sqrt(U * U + V * V);
          if R < 0.015 then
              A := 0.0
          else
              A := ArcTan2(V, U) + FLiveTwist * R;

          { Depth runs to infinity at the centre; 0.11 keeps the core finite
            and gives the rings something to converge on. }
          Depth := 1.0 / (R + 0.11) + FLiveT * FLiveFlow * 0.65;
          Warp := Fbm2D(A * 2.4 + 2.0 + FLiveT * 0.25,
            Depth * 0.75 + FLiveT * 0.18, 4, 4603);
          Ring := Frac(Depth * FLiveRings + Warp * 0.40);

          { Frac keeps the sign of its input: normalise the angle to 0..1 first,
            otherwise the whole negative-angle half becomes one panel seam. }
          T := A / (2 * Pi) + 0.5;
          if T < 0 then
              T := T + 1.0;
          Panel := Frac(T * 24.0);
          Stripe := 0.5 + 0.5 * Sin(A * 9.0 + Depth * 3.6 + Warp * 7.0);

          { Seam widths follow the texel footprint, not a fixed fraction.  One
            sector covers 2*pi/24 of the circle and a texel covers
            1/(R * TEX_H/2) radians, so the panel coordinate moves by
            24/(pi*R*TEX_H/2) per texel; the ring coordinate follows the same
            radius argument through depth = 1/(R+0.11).  Both keep a floor so a
            coarse grid still draws the lines it always drew. }
          PanelEdge := Max(0.009, 24.0 / (Pi * Max(R, 0.06) * (TEX_H * 0.5)) * 0.55);
          RingEdge := Max(0.014, FLiveRings / Sqr(R + 0.11) / (TEX_H * 0.5) * 0.55);

          T := Clamp01(0.5 + 0.5 * Sin(A * 3.0 + Depth * 1.8 + FLiveT * 0.7));
          Col := Ramp(T, [RGB(10, 34, 76), RGB(18, 92, 120), RGB(84, 52, 132),
            RGB(220, 72, 144), RGB(255, 176, 86)]);

          { Seams stay darker than the surface, which is what reads as depth. }
          Grid := RGB(3, 8, 18);
          if (Panel < PanelEdge) or (Ring < RingEdge) then
              Col := MixRGB(Col, Grid, 0.58)
          else
            begin
              Col := MixRGB(Col, RGB(255, 245, 210), Stripe * 0.10);
              Col := MixRGB(Col, RGB(4, 10, 24), (1.0 - Stripe) * 0.16);
            end;

          { The far end of the tunnel is a hot cyan-white source. }
          Glow := Clamp01(1.0 - R * 4.6);
          Col := MixRGB(Col, RGB(220, 250, 255), Glow * 0.72);

          { Slight darkening at the outer edge makes the frame feel deep. }
          Col := MixRGB(Col, RGB(2, 4, 10), Clamp01((R - 0.72) * 1.6) * 0.38);

          Dst^ := RGBColor(Col, 255);
          Inc(Dst);
        end;
    end;
end;

procedure TDemoTunnel.Render(D: TDrawEngine; const Ctx: TDemoContext);
begin
  BuildTexture(Ctx);
  DrawColorGrid(D, FTexture);
  EffectChrome(D, Ctx, '23', 'Hyperspace Tunnel',
    'Polar depth, concentric rings and angular panels',
    Format('LIVE TUNNEL: twist / flow / rings  /  GRID: %d x %d  /  BUILD %.1f ms  /  OUTPUT: ' + CanvasLabelLower,
    [TEX_W, TEX_H, FBuildMs]));
end;

procedure TDemoTunnel.Report(const ALog: TStrings);
begin
  ALog.Add(Format('tunnel: grid=%dx%d rings=%.2f build_ms=%.1f',
    [TEX_W, TEX_H, FLiveRings, FBuildMs]));
end;

function NewTunnelScene: TDemoScene;
begin
  Result := TDemoTunnel.Create;
end;

end.
