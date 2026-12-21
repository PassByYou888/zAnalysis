unit _210_Learn_PCAImageCompression_Logic;

{$MODE DELPHI}{$H+}

{ ------------------------------------------------------------------------------
  Demo 210: PCA image reconstruction.

  A 96 x 96 synthetic target is split into 8 x 8 patches with stride 4.  Each
  patch becomes one row of a 529 x 64 data matrix.  PCABuildBasis returns the
  eigen-spectrum and principal directions; the demo reconstructs the whole image
  from the first K components and compares it with the source.

  Patches overlap, so overlapping reconstructions are averaged before RMSE is
  measured.  The chart keeps the eigenvalue spectrum and cumulative energy.
  ------------------------------------------------------------------------------ }

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.Learn.Type_LIB, Z.Learn,
  LearnDemo.Canvas, LearnDemo.Kit;

type
  TMatrixD = array of array of Double;

  TPcaLab = class
  public
    Original, Recon4, Recon16, Recon48: TMRaster;
    Info, NPatches, NVars: Integer;
    S2: TLVec;
    RMSE4, RMSE16, RMSE48: Double;
    Energy16: Double;
    ModelOK: Boolean;
    constructor Create;
    destructor Destroy; override;
  end;

function BuildPcaLab: TPcaLab;
procedure RenderPcaLab(const Lab: TPcaLab;
  const C: TLearnCanvas; const Width, Height: Integer);
function BuildPcaReport(const Lab: TPcaLab): string;

implementation

const
  IMG_SIZE = 96;
  PATCH_SIZE = 8;
  PATCH_STRIDE = 4;
  PATCH_GRID = 23;
  NVARS = PATCH_SIZE * PATCH_SIZE;
  K_SMALL = 4;
  K_MID = 16;
  K_LARGE = 48;

function Clamp01(const V: Double): Double;
begin
  if V < 0 then
      Result := 0
  else if V > 1 then
      Result := 1
  else
      Result := V;
end;

function SegmentDistance(const PX, PY, X1, Y1, X2, Y2: Double): Double;
var
  DX, DY, T: Double;
begin
  DX := X2 - X1;
  DY := Y2 - Y1;
  if (Abs(DX) < 1E-9) and (Abs(DY) < 1E-9) then
      Exit(Sqrt(Sqr(PX - X1) + Sqr(PY - Y1)));
  T := ((PX - X1) * DX + (PY - Y1) * DY) / (Sqr(DX) + Sqr(DY));
  T := Max(0, Min(1, T));
  Result := Sqrt(Sqr(PX - (X1 + T * DX)) + Sqr(PY - (Y1 + T * DY)));
end;

function SourceValue(const X, Y: Double): Double;
var
  R, V: Double;
begin
  { Dark gradient with a faint grid. }
  V := 0.025 + 0.035 * (Y / (IMG_SIZE - 1)) + 0.012 * (1 - X / (IMG_SIZE - 1));
  if (Round(X) mod 12 = 0) or (Round(Y) mod 12 = 0) then
      V := V + 0.025;
  V := V + 0.008 * Sin(X / 4.0) * Cos(Y / 5.0);

  { A dim ring gives the basis a circular edge to learn. }
  R := Sqrt(Sqr(X - 48) + Sqr(Y - 48));
  if Abs(R - 38) <= 1.8 then
      V := 0.62;

  { A bright Z is the recognizable structure. }
  if SegmentDistance(X, Y, 21, 22, 75, 22) <= 2.4 then
      V := 0.97
  else if SegmentDistance(X, Y, 21, 74, 75, 74) <= 2.4 then
      V := 0.97
  else if SegmentDistance(X, Y, 73, 25, 23, 70) <= 2.4 then
      V := 0.97;
  Result := Clamp01(V);
end;

function NewGrayRaster(const Values: TMatrixD): TMRaster;
var
  X, Y, G: Integer;
begin
  Result := NewRaster();
  Result.SetSize(IMG_SIZE, IMG_SIZE, RasterColor(8, 10, 14, 255));
  for Y := 0 to IMG_SIZE - 1 do
    for X := 0 to IMG_SIZE - 1 do
      begin
        G := Round(Clamp01(Values[Y, X]) * 255);
        Result.FastPixel[X, Y] := RasterColor(G, G, G, 255);
      end;
end;

function BuildSourceValues: TMatrixD;
var
  X, Y: Integer;
begin
  SetLength(Result, IMG_SIZE, IMG_SIZE);
  for Y := 0 to IMG_SIZE - 1 do
    for X := 0 to IMG_SIZE - 1 do
        Result[Y, X] := SourceValue(X, Y);
end;

function BuildPatchMatrix(out NPoints: Integer): TLMatrix;
var
  I, J, PX, PY, VX, VY: Integer;
  BaseX, BaseY: Integer;
begin
  NPoints := PATCH_GRID * PATCH_GRID;
  SetLength(Result, NPoints);
  I := 0;
  for PY := 0 to PATCH_GRID - 1 do
    for PX := 0 to PATCH_GRID - 1 do
      begin
        SetLength(Result[I], NVARS);
        BaseX := PX * PATCH_STRIDE;
        BaseY := PY * PATCH_STRIDE;
        for J := 0 to NVARS - 1 do
          begin
            VX := J mod PATCH_SIZE;
            VY := J div PATCH_SIZE;
            Result[I, J] := SourceValue(BaseX + VX, BaseY + VY);
          end;
        Inc(I);
      end;
end;

function ReconstructImage(const X: TLMatrix; const NPoints, K: Integer;
  const Mean: TLVec; const V: TLMatrix; out RMSE: Double): TMRaster;
var
  Accum: TMatrixD;
  Counts: array of array of Integer;
  Scores: TLVec;
  I, J, C, PX, PY, VX, VY, GX, GY, BaseX, BaseY: Integer;
  Val, Diff, SumSq: Double;
begin
  SetLength(Accum, IMG_SIZE, IMG_SIZE);
  SetLength(Counts, IMG_SIZE, IMG_SIZE);
  for GY := 0 to IMG_SIZE - 1 do
    for GX := 0 to IMG_SIZE - 1 do
      begin
        Accum[GY, GX] := 0;
        Counts[GY, GX] := 0;
      end;

  SetLength(Scores, K);
  I := 0;
  for PY := 0 to PATCH_GRID - 1 do
    for PX := 0 to PATCH_GRID - 1 do
      begin
        for C := 0 to K - 1 do
          begin
            Val := 0;
            for J := 0 to NVARS - 1 do
                Val := Val + (X[I, J] - Mean[J]) * V[J, C];
            Scores[C] := Val;
          end;

        BaseX := PX * PATCH_STRIDE;
        BaseY := PY * PATCH_STRIDE;
        for J := 0 to NVARS - 1 do
          begin
            Val := Mean[J];
            for C := 0 to K - 1 do
                Val := Val + Scores[C] * V[J, C];
            VX := J mod PATCH_SIZE;
            VY := J div PATCH_SIZE;
            GX := BaseX + VX;
            GY := BaseY + VY;
            Accum[GY, GX] := Accum[GY, GX] + Val;
            Inc(Counts[GY, GX]);
          end;
        Inc(I);
      end;

  SumSq := 0;
  for GY := 0 to IMG_SIZE - 1 do
    for GX := 0 to IMG_SIZE - 1 do
      begin
        if Counts[GY, GX] > 0 then
            Val := Accum[GY, GX] / Counts[GY, GX]
        else
            Val := 0;
        Diff := Clamp01(Val) - SourceValue(GX, GY);
        SumSq := SumSq + Sqr(Diff);
      end;
  RMSE := Sqrt(SumSq / Sqr(IMG_SIZE));

  Result := NewRaster();
  Result.SetSize(IMG_SIZE, IMG_SIZE, RasterColor(8, 10, 14, 255));
  for GY := 0 to IMG_SIZE - 1 do
    for GX := 0 to IMG_SIZE - 1 do
      begin
        if Counts[GY, GX] > 0 then
            Val := Accum[GY, GX] / Counts[GY, GX]
        else
            Val := 0;
        J := Round(Clamp01(Val) * 255);
        Result.FastPixel[GX, GY] := RasterColor(J, J, J, 255);
      end;
end;

constructor TPcaLab.Create;
begin
  inherited Create;
  Info := -1;
  ModelOK := False;
end;

destructor TPcaLab.Destroy;
begin
  if Assigned(Original) then DisposeObject(Original);
  if Assigned(Recon4) then DisposeObject(Recon4);
  if Assigned(Recon16) then DisposeObject(Recon16);
  if Assigned(Recon48) then DisposeObject(Recon48);
  inherited;
end;

function BuildPcaLab: TPcaLab;
var
  X, V: TLMatrix;
  Mean: TLVec;
  I, J, K: Integer;
  TotalEnergy, Energy: Double;
begin
  Result := TPcaLab.Create;
  try
    Result.NVars := NVARS;
    X := BuildPatchMatrix(Result.NPatches);
    Result.Original := NewGrayRaster(BuildSourceValues);

    SetLength(Result.S2, 0);
    SetLength(V, 0, 0);
    PCABuildBasis(X, Result.NPatches, NVARS, Result.Info, Result.S2, V);
    Result.ModelOK := Result.Info = 1;

    SetLength(Mean, NVARS);
    for J := 0 to NVARS - 1 do
      begin
        Mean[J] := 0;
        for I := 0 to Result.NPatches - 1 do
            Mean[J] := Mean[J] + X[I, J];
        Mean[J] := Mean[J] / Result.NPatches;
      end;

    if Result.ModelOK then
      begin
        Result.Recon4 := ReconstructImage(X, Result.NPatches, K_SMALL,
          Mean, V, Result.RMSE4);
        Result.Recon16 := ReconstructImage(X, Result.NPatches, K_MID,
          Mean, V, Result.RMSE16);
        Result.Recon48 := ReconstructImage(X, Result.NPatches, K_LARGE,
          Mean, V, Result.RMSE48);
      end
    else
      begin
        Result.Recon4 := NewRaster();
        Result.Recon4.SetSize(IMG_SIZE, IMG_SIZE, RasterColor(8, 10, 14, 255));
        Result.Recon16 := NewRaster();
        Result.Recon16.SetSize(IMG_SIZE, IMG_SIZE, RasterColor(8, 10, 14, 255));
        Result.Recon48 := NewRaster();
        Result.Recon48.SetSize(IMG_SIZE, IMG_SIZE, RasterColor(8, 10, 14, 255));
        Result.RMSE4 := 999;
        Result.RMSE16 := 999;
        Result.RMSE48 := 999;
      end;

    TotalEnergy := 0;
    for K := 0 to Length(Result.S2) - 1 do
        TotalEnergy := TotalEnergy + Max(0, Result.S2[K]);
    Energy := 0;
    for K := 0 to Min(K_MID, Length(Result.S2)) - 1 do
        Energy := Energy + Max(0, Result.S2[K]);
    if TotalEnergy > 0 then
        Result.Energy16 := Energy / TotalEnergy
    else
        Result.Energy16 := 0;

    Result.ModelOK := Result.ModelOK and (Result.RMSE16 < Result.RMSE4) and
      (Result.RMSE48 < Result.RMSE16) and (Result.RMSE16 < 0.25) and
      (Result.Energy16 > 0.5);
  except
    Result.Free;
    raise;
  end;
end;

procedure DrawImagePanel(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title, Note, Footer: string; const Image: TMRaster;
  const Accent: TRColor);
const
  { 180 px thumbnails left only a 6 px gap under the 9 pt note line and the
    accent underline cut through the descenders; 174 px buys a clean gap while
    the footer and the panel height stay untouched. }
  PANEL_IMAGE = 174;
var
  IX, IY: Integer;
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.LineF(X, Y, X + W, Y, VDemoAxis, False);
  C.LineF(X, Y + H, X + W, Y + H, VDemoAxis, False);
  C.LineF(X, Y, X, Y + H, VDemoAxis, False);
  C.LineF(X + W, Y, X + W, Y + H, VDemoAxis, False);
  C.DrawText(Title, X + 10, Y + 8, 11, VDemoText);
  C.DrawText(Note, X + 10, Y + 27, 9, VDemoMuted);
  IX := X + (W - PANEL_IMAGE) div 2;
  IY := Y + 52;
  if Assigned(Image) then
      C.DrawRaster(Image, RectV2(0, 0, Image.Width, Image.Height),
        RectV2(IX, IY, IX + PANEL_IMAGE, IY + PANEL_IMAGE), True, 1.0);
  C.LineF(IX - 1, IY - 1, IX + PANEL_IMAGE + 1, IY - 1, Accent, False);
  C.LineF(IX - 1, IY + PANEL_IMAGE + 1, IX + PANEL_IMAGE + 1,
    IY + PANEL_IMAGE + 1, Accent, False);
  C.DrawText(Footer, X + 10, Y + 234, 9, VDemoMuted);
end;

procedure RenderPcaLab(const Lab: TPcaLab;
  const C: TLearnCanvas; const Width, Height: Integer);
var
  ChartX, ChartY, ChartW, ChartH, I, PX, PY: Integer;
  MaxS, TotalS, Cum, BarH: Double;
  PXf, PYf: Double;
begin
  C.SetSize(Width, Height, VDemoBg);
  DrawVDemoHeader(C, 'PCA image reconstruction - how many components are enough?',
    '96 x 96 image | 8 x 8 patches, stride 4 | 529 samples',
    'PCABuildBasis from Z.Learn; overlapping patch reconstructions are averaged.',
    VDemoAmber);

  DrawImagePanel(C, 24, 94, 210, 250, 'ORIGINAL', '96 x 96 synthetic target',
    'reference', Lab.Original, VDemoGreen);
  DrawImagePanel(C, 247, 94, 210, 250, 'K = 4', '6.3% of 64 components',
    Format('RMSE %.4f', [Lab.RMSE4]), Lab.Recon4, VDemoBlue);
  DrawImagePanel(C, 470, 94, 210, 250, 'K = 16', '25% of 64 components',
    Format('RMSE %.4f', [Lab.RMSE16]), Lab.Recon16, VDemoBlue);
  DrawImagePanel(C, 693, 94, 210, 250, 'K = 48', '75% of 64 components',
    Format('RMSE %.4f', [Lab.RMSE48]), Lab.Recon48, VDemoBlue);

  C.FillRect(24, 360, 916, 480, VDemoPanel);
  C.LineF(24, 360, 916, 360, VDemoAxis, False);
  C.LineF(24, 480, 916, 480, VDemoAxis, False);
  C.LineF(24, 360, 24, 480, VDemoAxis, False);
  C.LineF(916, 360, 916, 480, VDemoAxis, False);
  C.DrawText('EIGENVALUE SPECTRUM', 38, 368, 12, VDemoText);
  C.DrawText('normalized variance per component (blue) and cumulative energy (amber)',
    38, 385, 9, VDemoMuted);

  { The cumulative curve saturates at 1.0 and therefore draws a flat amber line
    along the very top of the plot box; with ChartY = 404 that line ran into the
    9 pt subtitle.  The plot keeps its baseline at 466 but starts 8 px lower, so
    the saturated tail stays clear of the caption. }
  ChartX := 66;
  ChartY := 412;
  ChartW := 824;
  ChartH := 54;
  C.LineF(ChartX, ChartY + ChartH, ChartX + ChartW, ChartY + ChartH,
    VDemoAxis, False);
  C.LineF(ChartX, ChartY, ChartX, ChartY + ChartH, VDemoAxis, False);

  MaxS := 1E-12;
  TotalS := 0;
  for I := 0 to Length(Lab.S2) - 1 do
    begin
      MaxS := Max(MaxS, Lab.S2[I]);
      TotalS := TotalS + Max(0, Lab.S2[I]);
    end;
  for I := 0 to Length(Lab.S2) - 1 do
    begin
      PX := ChartX + Round(ChartW * I / Max(Length(Lab.S2) - 1, 1));
      BarH := ChartH * Max(0, Lab.S2[I]) / MaxS;
      if BarH < 1 then
          BarH := 1;
      C.FillRect(PX, ChartY + ChartH - BarH, PX + 10,
        ChartY + ChartH, VDemoBlue);
    end;

  Cum := 0;
  PY := ChartY + ChartH;
  for I := 0 to Length(Lab.S2) - 1 do
    begin
      Cum := Cum + Max(0, Lab.S2[I]);
      PX := ChartX + Round(ChartW * I / Max(Length(Lab.S2) - 1, 1));
      PYf := ChartY + ChartH - ChartH * Cum / Max(TotalS, 1E-12);
      if I = 0 then
          C.LineF(PX, PYf, PX, PYf, VDemoAmber, False)
      else
        begin
          PXf := ChartX + ChartW * (I - 1) / Max(Length(Lab.S2) - 1, 1);
          PYf := ChartY + ChartH - ChartH * (Cum - Max(0, Lab.S2[I])) /
            Max(TotalS, 1E-12);
          C.LineF(PXf, PYf, PX, ChartY + ChartH - ChartH * Cum /
            Max(TotalS, 1E-12), VDemoAmber, False);
        end;
    end;

  PX := ChartX + Round(ChartW * (K_MID - 1) / Max(Length(Lab.S2) - 1, 1));
  C.LineF(PX, ChartY, PX, ChartY + ChartH, VDemoGreen, False);
  C.DrawText('K=16', PX - 11, ChartY + 3, 8, VDemoGreen);
  C.DrawText('1', ChartX - 3, ChartY + ChartH + 3, 8, VDemoMuted);
  C.DrawText('64', ChartX + ChartW - 10, ChartY + ChartH + 3, 8, VDemoMuted);

  DrawVKpiRow(C, 24, 496, 892, 70,
    ['PATCHES', 'VARIABLES', 'RMSE @ K=16', 'ENERGY @ K=16'],
    [Format('%d', [Lab.NPatches]), Format('%d', [Lab.NVars]),
     Format('%.4f', [Lab.RMSE16]), Format('%.1f%%', [Lab.Energy16 * 100])],
    ['8 x 8, stride 4', 'per patch', 'reconstruction', 'captured variance'],
    VDemoGreen);

  DrawVFooter(C,
    'Low K keeps the mean patch and a few edges; high K preserves the Z and ring. RMSE is measured in grayscale units.');
end;

function BuildPcaReport(const Lab: TPcaLab): string;
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('PCA_IMAGE_RECONSTRUCTION_SELFTEST');
    Lines.Add(Format('patches=%d vars=%d', [Lab.NPatches, Lab.NVars]));
    Lines.Add(Format('info=%d', [Lab.Info]));
    if Length(Lab.S2) >= 2 then
      Lines.Add(Format('s2_1=%.6f s2_2=%.6f', [Lab.S2[0], Lab.S2[1]]))
    else
      Lines.Add('s2_1=0.000000 s2_2=0.000000');
    Lines.Add(Format('energy_k16=%.6f', [Lab.Energy16]));
    Lines.Add(Format('rmse_k4=%.6f', [Lab.RMSE4]));
    Lines.Add(Format('rmse_k16=%.6f', [Lab.RMSE16]));
    Lines.Add(Format('rmse_k48=%.6f', [Lab.RMSE48]));
    if Lab.ModelOK then
        Lines.Add('TOTAL_FAIL=0')
    else
        Lines.Add('TOTAL_FAIL=1');
    Result := Lines.Text;
  finally
      Lines.Free;
  end;
end;

end.
