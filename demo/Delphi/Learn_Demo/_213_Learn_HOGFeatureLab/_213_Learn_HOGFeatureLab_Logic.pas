unit _213_Learn_HOGFeatureLab_Logic;

{ ------------------------------------------------------------------------------
  Demo 213: HOG feature lab.

  A synthetic 96x96 image contains a disc, a rectangle and a diagonal bar.
  Z.MemoryRaster.Histogram THOG computes the cell histograms; the demo shows the
  source, the library's orientation viewer and the global 18-bin orientation
  profile side by side.  No classifier is involved: this demo is about the
  descriptor itself.
  ------------------------------------------------------------------------------ }

interface

uses
  System.SysUtils, System.Classes, System.Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.Learn.Type_LIB, Z.Learn,
  Z.MemoryRaster.Histogram, LearnDemo.Canvas, LearnDemo.Kit;

type
  THOGModel = record
    Source, Viewer: TMRaster;
    CellsX, CellsY, OriDim: Integer;
    FeatureRows, FeatureCols: Integer;
    GlobalHist: TLVec;
    DominantBin: Integer;
    DominantAngle: Double;
    Energy, HistSum: Double;
    ModelOK: Boolean;
  end;

function BuildHOGModel(out Model: THOGModel): Boolean;
procedure RenderHOGFeatureLab(const Model: THOGModel; const C: TLearnCanvas;
  const Width, Height: Integer);
function BuildHOGReport(const Model: THOGModel): string;
procedure FreeHOGModel(var Model: THOGModel);

implementation

const
  IMG_SIZE = 96;
  CELL_SIZE = 8;
  ORI_HALF = 9;
  ORI_FULL = 18;
  LEFT_X = 20;
  LEFT_Y = 100;
  PANEL_W = 292;
  PANEL_H = 340;
  MID_X = 324;
  RIGHT_X = 628;
  RIGHT_Y = 100;
  RIGHT_W = 292;
  RIGHT_H = 340;
  BAR_X = 660;
  BAR_Y = 168;
  BAR_W = 228;
  BAR_H = 220;

procedure MakeSyntheticImage(const Img: TMRaster);
var
  X, Y: Integer;
  D: Double;
begin
  Img.SetSize(IMG_SIZE, IMG_SIZE);
  for Y := 0 to IMG_SIZE - 1 do
    for X := 0 to IMG_SIZE - 1 do
      begin
        Img.Pixel[X, Y] := RasterColor(28, 32, 38, 255);
        { Soft-edged disc at (30, 58). }
        D := Sqrt(Sqr(X - 30) + Sqr(Y - 58));
        if D < 15 then
            Img.Pixel[X, Y] := RasterColor(218, 222, 228, 255)
        else if D < 18 then
            Img.Pixel[X, Y] := RasterColor(150, 156, 164, 255);
        { Rectangle at 55..82, 16..44. }
        if (X >= 55) and (X <= 82) and (Y >= 16) and (Y <= 44) then
            Img.Pixel[X, Y] := RasterColor(196, 200, 206, 255);
        { Diagonal bar from (16, 20) to (78, 82). }
        D := Abs((Y - 20) - (X - 16));
        if (D < 5) and (X >= 16) and (X <= 78) and (Y >= 20) and (Y <= 82) then
            Img.Pixel[X, Y] := RasterColor(230, 232, 236, 255);
      end;
end;

function BuildHOGModel(out Model: THOGModel): Boolean;
var
  Tab: THOGTable;
  HOG: THOG;
  M: TLMatrix;
  X, Y, K: Integer;
  MaxBin: Double;
begin
  Result := False;
  FillChar(Model, SizeOf(Model), 0);
  Model.Source := NewRaster;
  Model.Viewer := NewRaster;
  MakeSyntheticImage(Model.Source);
  Model.Viewer.SetSize(IMG_SIZE, IMG_SIZE);
  Model.Viewer.FillRect(0, 0, IMG_SIZE, IMG_SIZE, RasterColor(10, 14, 22, 255));

  Tab := THOGTable.Create(ORI_HALF, ORI_FULL, CELL_SIZE);
  try
    HOG := THOG.Create(Tab, Model.Source);
    try
      Model.CellsX := HOG.SizeX;
      Model.CellsY := HOG.SizeY;
      Model.OriDim := HOG.OriDim;
      HOG.BuildFeatureMatrix(M);
      Model.FeatureRows := Length(M);
      if Model.FeatureRows > 0 then
          Model.FeatureCols := Length(M[0]);
      HOG.BuildViewer(Model.Viewer);

      Model.GlobalHist := LVec(ORI_FULL);
      for Y := 0 to HOG.SizeY - 1 do
        for X := 0 to HOG.SizeX - 1 do
          for K := 0 to ORI_FULL - 1 do
            Model.GlobalHist[K] := Model.GlobalHist[K] + HOG.ori[Y, X].binF[K];
      Model.HistSum := 0;
      for K := 0 to ORI_FULL - 1 do
          Model.HistSum := Model.HistSum + Model.GlobalHist[K];

      Model.DominantBin := 0;
      MaxBin := -1;
      for K := 0 to ORI_FULL - 1 do
        if Model.GlobalHist[K] > MaxBin then
          begin
            MaxBin := Model.GlobalHist[K];
            Model.DominantBin := K;
          end;
      Model.DominantAngle := Model.DominantBin * 180 / ORI_FULL;
      Model.Energy := 0;
      for Y := 0 to Model.FeatureRows - 1 do
        for X := 0 to Model.FeatureCols - 1 do
          Model.Energy := Model.Energy + Sqr(M[Y, X]);

      Model.ModelOK := (Model.CellsX = 14) and (Model.CellsY = 14) and
        (Model.OriDim = 31) and (Model.FeatureCols = Model.CellsX * Model.OriDim) and
        (MaxBin > 0);
      Result := Model.ModelOK;
    finally
      HOG.Free;
    end;
  finally
    Tab.Free;
  end;
end;

procedure FreeHOGModel(var Model: THOGModel);
begin
  if Model.Source <> nil then
      FreeAndNil(Model.Source);
  if Model.Viewer <> nil then
      FreeAndNil(Model.Viewer);
  Model.ModelOK := False;
end;

procedure DrawRasterBox(const C: TLearnCanvas; const Img: TMRaster;
  const X, Y, W, H: Integer; const Title, Subtitle: string);
begin
  C.FillRect(X, Y, X + PANEL_W, Y + PANEL_H, VDemoPanel);
  C.DrawText(Title, X + 12, Y + 8, 10, VDemoText);
  C.DrawText(Subtitle, X + 12, Y + 24, 8, VDemoMuted);
  C.FillRect(X + 10, Y + 43, X + W - 10, Y + H - 12, RasterColor(8, 11, 18, 255));
  C.DrawRaster(Img, RectV2(0, 0, Img.Width, Img.Height),
    RectV2(X + 10, Y + 43, X + W - 10, Y + H - 12), True, 1.0);
end;

procedure RenderHOGFeatureLab(const Model: THOGModel; const C: TLearnCanvas;
  const Width, Height: Integer);
var
  I, CX, CY, BW, BH: Integer;
  V, MaxV: Double;
begin
  C.SetSize(Width, Height, VDemoBg);
  DrawVDemoHeader(C, 'HOG feature lab - gradients become a descriptor',
    Format('cells=%dx%d  orientation bins=%d  feature dims=%d',
      [Model.CellsX, Model.CellsY, ORI_FULL, Model.FeatureCols]),
    'Z.MemoryRaster.Histogram / THOG on a synthetic shape image.',
    VDemoBlue);

  if not Model.ModelOK then
    begin
      C.DrawText('HOG model failed to build.', 24, 120, 14, VDemoRed);
      DrawVFooter(C, 'HOG feature lab: model build failed.');
      Exit;
    end;

  DrawRasterBox(C, Model.Source, LEFT_X, LEFT_Y, PANEL_W, PANEL_H,
    'SOURCE IMAGE', 'disc + rectangle + diagonal bar');
  DrawRasterBox(C, Model.Viewer, MID_X, LEFT_Y, PANEL_W, PANEL_H,
    'THOG VIEWER', 'library orientation glyph per cell');

  C.FillRect(RIGHT_X, RIGHT_Y, RIGHT_X + RIGHT_W, RIGHT_Y + RIGHT_H, VDemoPanel);
  C.DrawText('GLOBAL ORIENTATION PROFILE', RIGHT_X + 12, RIGHT_Y + 8, 10, VDemoText);
  C.DrawText('sum of all cell binF values', RIGHT_X + 12, RIGHT_Y + 24, 8, VDemoMuted);
  DrawVPlotGrid(C, BAR_X, BAR_Y, BAR_W, BAR_H, 4, 4);

  MaxV := 0;
  for I := 0 to ORI_FULL - 1 do
      MaxV := Max(MaxV, Model.GlobalHist[I]);
  if MaxV <= 0 then
      MaxV := 1;
  BW := Max(1, BAR_W div ORI_FULL - 2);
  BH := BAR_H;
  for I := 0 to ORI_FULL - 1 do
    begin
      V := Model.GlobalHist[I] / MaxV;
      CX := BAR_X + Round(I / ORI_FULL * BAR_W) + 1;
      CY := BAR_Y + BAR_H - Round(V * (BH - 4));
      if I = Model.DominantBin then
          C.FillRect(CX, CY, CX + BW, BAR_Y + BAR_H, VDemoAmber)
      else
          C.FillRect(CX, CY, CX + BW, BAR_Y + BAR_H, VDemoBlue);
    end;
  C.DrawText('0 deg', BAR_X, BAR_Y + BAR_H + 6, 8, VDemoMuted);
  C.DrawText('180 deg', BAR_X + BAR_W - 36, BAR_Y + BAR_H + 6, 8, VDemoMuted);
  C.DrawText(Format('dominant %.1f deg', [Model.DominantAngle]),
    RIGHT_X + 12, RIGHT_Y + 42, 8, VDemoAmber);
  C.DrawText(Format('orientation mass %.1f', [Model.HistSum]),
    RIGHT_X + 12, RIGHT_Y + 58, 8, VDemoMuted);

  DrawVKpiRow(C, 20, 492, 900, 88,
    ['CELL GRID', 'ORIENTATION BINS', 'FEATURE COLUMNS', 'ORIENTATION MASS'],
    [Format('%dx%d', [Model.CellsX, Model.CellsY]), IntToStr(ORI_FULL),
     IntToStr(Model.FeatureCols), Format('%.0f', [Model.HistSum])],
    ['8 px cells + border', 'full + half bins', 'cells x 31', 'sum of binF weights'],
    VDemoBlue);
  C.DrawText('cell grid discards absolute position; only local gradients survive.',
    20, 590, 8, VDemoMuted);
  DrawVFooter(C, 'HOG feature lab: gradient orientation histograms per cell.');
end;

function BuildHOGReport(const Model: THOGModel): string;
var
  Lines: TStringList;
  FailCount, I: Integer;
  HistSum: Double;
begin
  Lines := TStringList.Create;
  try
    FailCount := 0;
    if not Model.ModelOK then
        Inc(FailCount);
    if (Model.CellsX <> 14) or (Model.CellsY <> 14) then
        Inc(FailCount);
    if Model.OriDim <> 31 then
        Inc(FailCount);
    if Model.FeatureCols <> Model.CellsX * Model.OriDim then
        Inc(FailCount);
    HistSum := 0;
    for I := 0 to High(Model.GlobalHist) do
        HistSum := HistSum + Model.GlobalHist[I];
    if HistSum <= 0 then
        Inc(FailCount);

    Lines.Add('HOG_FEATURE_LAB_SELFTEST');
    Lines.Add(Format('image=%dx%d', [IMG_SIZE, IMG_SIZE]));
    Lines.Add(Format('cells=%dx%d', [Model.CellsX, Model.CellsY]));
    Lines.Add(Format('cell_size=%d', [CELL_SIZE]));
    Lines.Add(Format('ori_dim=%d', [Model.OriDim]));
    Lines.Add(Format('feature_rows=%d', [Model.FeatureRows]));
    Lines.Add(Format('feature_cols=%d', [Model.FeatureCols]));
    Lines.Add(Format('orientation_mass=%.6f', [HistSum]));
    Lines.Add(Format('dominant_bin=%d', [Model.DominantBin]));
    Lines.Add(Format('dominant_angle=%.3f', [Model.DominantAngle]));
    Lines.Add(Format('feature_energy=%.9e', [Model.Energy]));
    Lines.Add(Format('TOTAL_FAIL=%d', [FailCount]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.
</content>
</path>
