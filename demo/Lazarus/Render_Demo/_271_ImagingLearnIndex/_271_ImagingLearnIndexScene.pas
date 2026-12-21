unit _271_ImagingLearnIndexScene;

{
  Render_Demo 271 - Imaging and Learning Index: the scene.

  Ported from S:\Render_Demo\_271_ImagingLearnIndex\_271_ImagingLearnIndexFrm.pas
  (TDemoImagingLearnIndex).

  A contact sheet for the second imaging / learning batch: four tiles (267 codec,
  268 clustering, 269 SVM, 270 filter pipeline), each with a hand drawn glyph,
  the unit it exercises and one line on what it shows, plus a legend that states
  the unit coverage and the run contract every project in the suite follows.

  Differences from the source, all in layout only:
    * tile and legend geometry is derived from Ctx.Width, so the 1280 px window
      view is as legible as the 1600 px page;
    * the text column width follows the glyph width, so a long lab name can
      never run under the glyph;
    * the glyph is scaled to its box instead of using fixed pixel offsets.

  Live: ACCENT (rotation of the travelling dot, in degrees).
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoImagingLearnIndex = class(TDemoScene)
  private
    procedure DrawTile(D: TDrawEngine; const R: TDERect; const Num, Name,
      Unit_, Line1, Line2: string; Glyph: Integer);
    procedure DrawGlyph(D: TDrawEngine; const R: TDERect; Kind: Integer);
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
  end;

function NewImagingLearnIndexScene: TDemoScene;

implementation

constructor TDemoImagingLearnIndex.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '47_imaging_learn_index';
  Meta.Title := 'Imaging and Learning Index';
  Meta.Subtitle := 'four labs over Z.MemoryRaster, Z.Learn.DBSCAN and Z.Learn.SVM';
  Meta.Description := 'Contact sheet for the second batch: what each lab shows, which unit it exercises, how to run it.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'ACCENT', 0.0, 360.0, 0.0, ' deg');
end;

function LabHash(A, B: Integer): Double;
var
  H: Int64;
begin
  H := (Int64(A) * 73856093) xor (Int64(B) * 19349663);
  H := (H xor (H shr 13)) * 1274126177;
  H := H xor (H shr 16);
  Result := (H and $FFFFFF) / $1000000;
end;

procedure TDemoImagingLearnIndex.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  T1, T2, T3, T4, Lg: TDERect;
  Phase, Pulse, TileW, Gap, Row1T, Row1B, Row2T, Row2B: Single;
  RightX: Single;
begin
  Phase := Ctx.LiveParam[0] * PI / 180;

  DrawHeader(D, Ctx, 'BATCH TWO  /  05', 'Imaging and Learning Index',
    'four labs, one project each: lpi + lpr + scene unit, exe in ../Binary');

  { A travelling accent dot under the header: it keeps the three automated
    captures distinct and proves the frame clock is live. }
  Pulse := Sin(Ctx.Time * 0.9 + Phase);
  RightX := Ctx.Width - 112;
  D.DrawLine(Vec2(RightX - 96, 132), Vec2(RightX, 132), C(0.20, 0.28, 0.38, 0.9), 1);
  D.FillEllipse(Vec2(RightX - 48 + 22 * Pulse, 132), 5, AccentColor);

  Gap := 12;
  TileW := (Ctx.Width - 62 - 62 - 2 * Gap) / 3;
  Row1T := 222;
  Row1B := Min(502, Row1T + 280);
  Row2T := Row1B + 26;
  Row2B := Ctx.Height - 92;

  T1 := RectV2(62, Row1T, 62 + TileW, Row1B);
  T2 := RectV2(T1[1, 0] + Gap, Row1T, T1[1, 0] + Gap + TileW, Row1B);
  T3 := RectV2(T2[1, 0] + Gap, Row1T, T2[1, 0] + Gap + TileW, Row1B);
  T4 := RectV2(62, Row2T, 62 + TileW, Row2B);
  Lg := RectV2(T4[1, 0] + Gap, Row2T, Ctx.Width - 62, Row2B);

  DrawTile(D, T1, '267', 'Image Codec Lab', 'Z.MemoryRaster',
    'PNG trip, JPEG sweep', 'quality steps, PSNR error', 0);
  DrawTile(D, T2, '268', 'Spatial Cluster Lab', 'Z.Learn.DBSCAN',
    'DBSCAN cloud, hull', 'per cluster, centroids', 1);
  DrawTile(D, T3, '269', 'SVM Classifier Lab', 'Z.Learn.SVM',
    'three class RBF model,', 'decision map, sweep', 2);
  DrawTile(D, T4, '270', 'Filter Pipeline Lab', 'Z.MemoryRaster',
    'Gaussian, Sobel, mask,', 'dither, PSNR stages', 3);

  { The legend fills the two remaining cells: unit coverage on the left, the
    layout contract every project in this suite follows on the right. }
  Panel(D, Lg, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, Lg[0, 0] + 24, Lg[0, 1] + 18, 200, 'THE BATCH', 16, InkColor);
  { Two fixed columns instead of padded spaces: the numbers line up in every
    font, which a self-spacing string cannot promise. }
  TextAt(D, Lg[0, 0] + 24, Lg[0, 1] + 58, 96, '267  codec', 11, AccentColor);
  TextAt(D, Lg[0, 0] + 128, Lg[0, 1] + 58, Lg[1, 0] - Lg[0, 0] - 150,
    'PNG round trip, JPEG sweep', 11, MutedColor);
  TextAt(D, Lg[0, 0] + 24, Lg[0, 1] + 82, 96, '268  cluster', 11, AccentColor);
  TextAt(D, Lg[0, 0] + 128, Lg[0, 1] + 82, Lg[1, 0] - Lg[0, 0] - 150,
    'DBSCAN, hulls, centroids', 11, MutedColor);
  TextAt(D, Lg[0, 0] + 24, Lg[0, 1] + 106, 96, '269  svm', 11, AccentColor);
  TextAt(D, Lg[0, 0] + 128, Lg[0, 1] + 106, Lg[1, 0] - Lg[0, 0] - 150,
    'train, predict, sweep gamma', 11, MutedColor);
  TextAt(D, Lg[0, 0] + 24, Lg[0, 1] + 130, 96, '270  filter', 11, AccentColor);
  TextAt(D, Lg[0, 0] + 128, Lg[0, 1] + 130, Lg[1, 0] - Lg[0, 0] - 150,
    'blur, sobel, mask, dither', 11, MutedColor);

  TextAt(D, Lg[0, 0] + 24, Lg[0, 1] + 172, 470,
    'every lab is a live scene: sliders change the algorithm, the numbers', 11,
    C(0.42, 0.52, 0.62, 1.0));
  TextAt(D, Lg[0, 0] + 24, Lg[0, 1] + 196, 470,
    'recompute, and the picture follows. no data is baked in.', 11,
    C(0.42, 0.52, 0.62, 1.0));

  RightX := Lg[0, 0] + (Lg[1, 0] - Lg[0, 0]) * 0.54;
  TextAt(D, RightX, Lg[0, 1] + 18, Lg[1, 0] - RightX - 20, 'RUN AND VERIFY', 16,
    InkColor);
  TextAt(D, RightX, Lg[0, 1] + 58, Lg[1, 0] - RightX - 20,
    '<exe> --auto  writes _frame_00..02.png', 11, MutedColor);
  TextAt(D, RightX, Lg[0, 1] + 82, Lg[1, 0] - RightX - 20,
    'the same run appends status to _run.log', 11, MutedColor);
  TextAt(D, RightX, Lg[0, 1] + 122, Lg[1, 0] - RightX - 20,
    'interactive: drag the sliders, watch metrics', 11, MutedColor);
  TextAt(D, RightX, Lg[0, 1] + 146, Lg[1, 0] - RightX - 20,
    '--p0 and --p1 set the two live parameters', 11, MutedColor);

  DrawFooter(D, Ctx,
    'BATCH TWO: 267 codec   /   268 clustering   /   269 svm   /   270 filters');
end;

procedure TDemoImagingLearnIndex.DrawTile(D: TDrawEngine; const R: TDERect;
  const Num, Name, Unit_, Line1, Line2: string; Glyph: Integer);
var
  G: TDERect;
  GlyW, GlyH, TextW: Single;
begin
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);

  { Glyph on the right, text column on the left: the text width is what the
    glyph leaves, so a long lab name never runs under the picture. }
  GlyW := Min(164, (R[1, 0] - R[0, 0]) * 0.40);
  GlyH := Min(180, (R[1, 1] - R[0, 1]) * 0.62);
  G := RectV2(R[1, 0] - 20 - GlyW, R[0, 1] + 26, R[1, 0] - 20, R[0, 1] + 26 + GlyH);
  TextW := G[0, 0] - (R[0, 0] + 20) - 14;

  DrawGlyph(D, G, Glyph);

  TextAt(D, R[0, 0] + 20, R[0, 1] + 16, 120, Num, 26, C(0.30, 0.42, 0.55, 1.0));
  TextAt(D, R[0, 0] + 20, R[0, 1] + 58, TextW, Name, 16, InkColor);
  Tag(D, R[0, 0] + 20, R[0, 1] + 90, Min(TextW, 132), Unit_, AccentColor);
  TextAt(D, R[0, 0] + 20, R[0, 1] + 126, TextW, Line1, 11, MutedColor);
  TextAt(D, R[0, 0] + 20, R[0, 1] + 150, TextW, Line2, 11, MutedColor);
  TextAt(D, R[0, 0] + 20, R[1, 1] - 34, TextW + GlyW, 'open the project, then press F9',
    11, C(0.42, 0.52, 0.62, 1.0));
end;

{ Four hand drawn glyphs, one per lab.  Every coordinate is written in a 170 x
  150 design box and multiplied by K, so the glyph keeps its proportions in the
  narrow window and in the wide page. }
procedure TDemoImagingLearnIndex.DrawGlyph(D: TDrawEngine; const R: TDERect;
  Kind: Integer);
var
  O: TDEVec;
  I, J: Integer;
  Buf: TArrayVec2;
  Rad, A, K: Single;
  Col: TDEColor;

  function Pt(X, Y: Single): TDEVec;
  begin
    Result := Vec2(O[0] + X * K, O[1] + Y * K);
  end;

  function Box(X1, Y1, X2, Y2: Single): TDERect;
  begin
    Result := RectV2(O[0] + X1 * K, O[1] + Y1 * K, O[0] + X2 * K, O[1] + Y2 * K);
  end;

begin
  Panel(D, R, C(0.045, 0.062, 0.088, 1), C(0.16, 0.22, 0.30, 0.8), 1);
  O := Vec2((R[0, 0] + R[1, 0]) * 0.5, (R[0, 1] + R[1, 1]) * 0.5);
  K := Min((R[1, 0] - R[0, 0]) / 180, (R[1, 1] - R[0, 1]) / 160);

  case Kind of
    0:
      begin
        { Codec: a tile grid next to its re-encoded ghost, one cell boxed as the
          block that costs the most. }
        for I := 0 to 5 do
          for J := 0 to 5 do
            begin
              Col := C(0.30 + 0.10 * I, 0.45 + 0.05 * J, 0.70, 0.55);
              D.FillBox(Box(-72 + I * 11, -34 + J * 11, -62 + I * 11, -24 + J * 11),
                Col);
            end;
        for I := 0 to 5 do
          for J := 0 to 5 do
            begin
              Col := C(0.34 + 0.09 * I, 0.49 + 0.04 * J, 0.72, 0.55);
              D.FillBox(Box(8 + I * 11, -34 + J * 11, 18 + I * 11, -24 + J * 11), Col);
            end;
        D.DrawBox(Box(8 + 2 * 11, -34 + 2 * 11, 8 + 3 * 11, -34 + 3 * 11),
          C(0.98, 0.55, 0.45, 0.95), 2);
      end;
    1:
      begin
        { Clustering: a hash cloud, two drawn clusters, and the centroid link. }
        for I := 0 to 41 do
          begin
            Rad := 16 + 26 * LabHash(I, 3);
            A := LabHash(I, 7) * 2 * PI;
            D.FillEllipse(Pt(Cos(A) * Rad - 26, Sin(A) * Rad), 2.4 * K,
              C(0.35, 0.78, 0.95, 0.95));
          end;
        for I := 0 to 27 do
          begin
            Rad := 14 + 22 * LabHash(I, 11);
            A := LabHash(I, 13) * 2 * PI;
            D.FillEllipse(Pt(Cos(A) * Rad + 42, Sin(A) * Rad - 20), 2.4 * K,
              C(0.98, 0.66, 0.28, 0.95));
          end;
        D.DrawEllipse(Pt(-24, 0), 34 * K, C(0.40, 0.80, 0.95, 0.7), 2);
        D.DrawEllipse(Pt(42, -18), 30 * K, C(0.98, 0.66, 0.28, 0.7), 2);
        D.DrawLine(Pt(-24, 0), Pt(42, -18), C(0.55, 0.85, 0.95, 0.5), 1);
      end;
    2:
      begin
        { Classifier: tinted grid, two sample rings and a decision frontier. }
        for I := 0 to 7 do
          for J := 0 to 7 do
            begin
              if (I + J) mod 3 = 0 then
                  Col := C(0.32, 0.62, 0.95, 0.30)
              else if (I + J) mod 3 = 1 then
                  Col := C(0.95, 0.62, 0.30, 0.30)
              else
                  Col := C(0.45, 0.88, 0.55, 0.30);
              D.FillBox(Box(-72 + I * 18, -60 + J * 16, -55 + I * 18, -45 + J * 16),
                Col);
            end;
        for I := 0 to 22 do
          begin
            A := LabHash(I, 21) * 2 * PI;
            Rad := 10 + 20 * LabHash(I, 23);
            D.FillEllipse(Pt(22 + Cos(A) * Rad, -18 + Sin(A) * Rad), 2.2 * K,
              C(0.35, 0.78, 0.95, 1.0));
          end;
        for I := 0 to 22 do
          begin
            A := LabHash(I, 31) * 2 * PI;
            Rad := 24 + 26 * LabHash(I, 37);
            D.FillEllipse(Pt(22 + Cos(A) * Rad, -18 + Sin(A) * Rad), 2.2 * K,
              C(0.55, 0.90, 0.50, 1.0));
          end;
      end;
    3:
      begin
        { Filters: colour bars, a blurred clone, and the gradient between. }
        for I := 0 to 4 do
            D.FillBox(Box(-70 + I * 15, -56, -56 + I * 15, 12),
              C(0.30 + 0.15 * I, 0.55 + 0.06 * I, 0.85 - 0.08 * I, 0.9));
        D.FillEllipse(Pt(4, -22), 22 * K, C(0.85, 0.85, 0.90, 0.75));
        D.FillEllipse(Pt(4, -22), 12 * K, C(0.55, 0.55, 0.62, 0.85));
        SetLength(Buf, 9);
        for I := 0 to 8 do
            Buf[I] := Pt(34 + I * 8, -22 - Abs(4 - I) * 6);
        D.DrawArrayLine(Buf, False, C(0.40, 0.85, 0.60, 0.9), 2);
      end;
  end;
end;

function NewImagingLearnIndexScene: TDemoScene;
begin
  Result := TDemoImagingLearnIndex.Create;
end;

end.
