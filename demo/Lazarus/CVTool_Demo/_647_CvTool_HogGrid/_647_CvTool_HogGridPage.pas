unit _647_CvTool_HogGridPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  HOG has three numbers that fully describe its shape: cell size, block size
  with stride, and bin count. The descriptor length is a product of those, so
  this page checks the arithmetic against the measured vector and then looks
  at what the knobs do to the single invariant HOG guarantees: every block is
  unit length after the L2-Hys pass. }


{
  Ported from S:\CVTool_Demo\_647_CvTool_HogGrid\CV647Page.pas.  What changed:
    * the unit name carries the demo prefix, as every file in the ported tree
      must (folder / .lpi / .lpr / page unit all share one name);
    * System.* RTL prefixes -> plain FPC unit names;
    * the FPC_DELPHI_MODE define is gone: it belongs to the library sources,
      which pull it in through Z.Define.inc, not to a demo page.
  Algorithms, knobs, captions and metrics are unchanged unless noted below.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math, Types,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  CvToolDemo.Kit, CvToolDemo.Page,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.HOG;

type
  TCV647Page = class(TCVPage)
  private
    FStride: Integer;
    FBins: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

{ Factory consumed by the form: the surface takes ownership of the instance. }
function CreatePage: TCVPage;

implementation

var
  { Live values the card helpers read. }
  G647Stride: Integer;
  G647Bins: Integer;

procedure TCV647Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'STRIDE') then
    begin
      FStride := EnsureRange(StrToIntDef(V, 3), 1, 6);
      G647Stride := FStride;
    end
  else if SameText(Name, 'BINS') then
    begin
      FBins := EnsureRange(StrToIntDef(V, 18), 8, 24);
      G647Bins := FBins;
    end;
end;

const
  Plate = 128;
  CropX0 = 150;
  CropY0 = 120;

{ ---- helpers ------------------------------------------------------------ }

procedure ClearPatch(const Dst: TMRaster);
var
  X, Y: Integer;
begin
  for Y := 0 to Dst.Height - 1 do
    for X := 0 to Dst.Width - 1 do
        Dst.Pixel[X, Y] := CvBgDeep;
end;

procedure Frame(const Dst: TMRaster; const X0, Y0, W, H: Integer);
var
  X, Y: Integer;
begin
  for X := X0 - 1 to X0 + W do
    begin
      Dst.Pixel[X, Y0 - 1] := CvBorder;
      Dst.Pixel[X, Y0 + H] := CvBorder;
    end;
  for Y := Y0 to Y0 + H - 1 do
    begin
      Dst.Pixel[X0 - 1, Y] := CvBorder;
      Dst.Pixel[X0 + W, Y] := CvBorder;
    end;
end;

procedure BlitPlane(const Dst: TMRaster; const Src: TRasterPlane8;
  const X0, Y0, W, H: Integer);
var
  X, Y, PX, PY, V: Integer;
begin
  for Y := 0 to H - 1 do
    begin
      PY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          PX := X * Src.Width div W;
          V := Src.Pixel[PX, PY];
          Dst.Pixel[X0 + X, Y0 + Y] := RColor(V, V, V);
        end;
    end;
end;

{ Thin grid over a region: one line per cell, so the reader sees which pixels
  share a histogram. }
procedure GridOverlay(const Dst: TMRaster; const X0, Y0, W, H, Cells: Integer;
  const Colour: TRColor);
var
  I, X, Y: Integer;
begin
  for I := 0 to Cells do
    begin
      X := X0 + I * W div Cells;
      for Y := Y0 to Y0 + H - 1 do
          Dst.Pixel[X, Y] := Colour;
      Y := Y0 + I * H div Cells;
      for X := X0 to X0 + W - 1 do
          Dst.Pixel[X, Y] := Colour;
    end;
  Frame(Dst, X0, Y0, W, H);
end;

procedure BarPlot(const Dst: TMRaster; const Values: array of Double;
  const Names: array of string; const Cols: array of TRColor;
  const Base, Height, FirstX, StepX, BarW: Integer; const Digits: Integer);
var
  I, HH, X, Y, X1, Y1: Integer;
  MaxV: Double;
begin
  MaxV := 0;
  for I := 0 to High(Values) do
    if Values[I] > MaxV then
        MaxV := Values[I];
  if MaxV <= 0 then
      MaxV := 1;
  for X := FirstX - 5 to FirstX + High(Values) * StepX + BarW + 5 do
      Dst.Pixel[X, Base + 1] := CvGrid;
  for I := 0 to High(Values) do
    begin
      HH := Round(Values[I] * (Height - 1) / MaxV);
      if HH < 1 then
          HH := 1;
      X1 := FirstX + I * StepX;
      Y1 := Base - HH;
      for Y := Y1 to Base do
        for X := X1 to X1 + BarW - 1 do
          if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
              Dst.Pixel[X, Y] := Cols[I];
      Dst.DrawText(Names[I], X1, Base + 7, 9, CvMuted);
      if Digits >= 0 then
          Dst.DrawText(CvFmtFloat(Values[I], Digits), X1, Base + 19, 9, CvDim);
    end;
end;

{ Sum of squares of one block window inside the descriptor. }
function BlockNorm(const D: TCVTOOLHOGDescriptor; const BlocksX, BlockSize,
  Bins, BX, BY: Integer): Double;
var
  CX, CY, B, I: Integer;
  S: Double;
begin
  S := 0;
  for CY := 0 to BlockSize - 1 do
    for CX := 0 to BlockSize - 1 do
      begin
        I := ((BY * BlocksX + BX) * BlockSize * BlockSize + CY * BlockSize + CX) * Bins;
        for B := 0 to Bins - 1 do
            S := S + Sqr(D[I + B]);
      end;
  Result := Sqrt(S);
end;

{ ---- card 1: grid arithmetic -------------------------------------------- }

procedure BuildGridCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster);
var
  Cells: array[0..2] of Integer;
  Len: array[0..2] of Integer;
  D: TCVTOOLHOGDescriptor;
  I, J: Integer;
begin
  Cells[0] := 4; Cells[1] := 8; Cells[2] := 16;
  for I := 0 to 2 do
    begin
      D := HOGDescriptorPlane(Plane, Cells[I], 2, 1, 9);
      Len[I] := Length(D);
      Page.AddMetric('LEN_CELL' + IntToStr(Cells[I]), IntToStr(Len[I]));
      Page.AddMetric('FORMULA_CELL' + IntToStr(Cells[I]),
        IntToStr(HOGDescriptorLength(Plate, Plate, Cells[I], 2, 1, 9)));
      D := nil;
    end;

  ClearPatch(Patch);
  BlitPlane(Patch, Plane, 8, 24, 84, 84);
  GridOverlay(Patch, 8, 24, 84, 84, 4, CvAlpha(CvAccentCyan, 170));
  Patch.DrawText('cell 4', 8, 8, 9, CvMuted);
  BlitPlane(Patch, Plane, 124, 24, 84, 84);
  GridOverlay(Patch, 124, 24, 84, 84, 8, CvAlpha(CvAccentGreen, 170));
  Patch.DrawText('cell 8', 124, 8, 9, CvMuted);
  BlitPlane(Patch, Plane, 240, 24, 84, 84);
  GridOverlay(Patch, 240, 24, 84, 84, 16, CvAlpha(CvAccent, 170));
  Patch.DrawText('cell 16', 240, 8, 9, CvMuted);
  Patch.DrawText('length ' + CvFmtInt(Len[0]) + ' / ' + CvFmtInt(Len[1]) + ' / ' +
    CvFmtInt(Len[2]), 3, 118, 9, CvAccentCyan);
  Patch.DrawText('128 px plate, block 2, stride 1, 9 bins', 3, 132, 9, CvDim);
  Page.AddCard('Cell size sets the vector length',
    'Cells are 128/cell wide and blocks are 2x2 cells, so the length is ' +
    'blocks x 4 cells x 9 bins. Half the cell size is four times the vector.',
    CvFmtInt(Len[1]) + ' at cell 8', Patch, CvAccentBlue);
end;

{ ---- card 2: block stride ----------------------------------------------- }

procedure BuildStrideCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster);
var
  Strides: array[0..2] of Integer;
  Lens: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  D: TCVTOOLHOGDescriptor;
  I: Integer;
begin
  Strides[0] := 1; Strides[1] := 2; Strides[2] := G647Stride;
  Cols[0] := CvAccentGreen; Cols[1] := CvAccentCyan; Cols[2] := CvAccentRose;
  for I := 0 to 2 do
    begin
      D := HOGDescriptorPlane(Plane, 8, 2, Strides[I], 9);
      Lens[I] := Length(D);
      Names[I] := IntToStr(Strides[I]);
      Page.AddMetric('LEN_STRIDE' + IntToStr(Strides[I]), IntToStr(Length(D)));
      D := nil;
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Lens, Names, Cols, 82, 58, 60, 80, 56, 0);
  Patch.DrawText('cell 8, block 2, stride 1 / 2 / ' + IntToStr(Strides[2]), 3, 126, 9,
    CvDim);
  Patch.DrawText('blocks overlap less as the stride grows', 3, 138, 9, CvAccentCyan);
  Page.AddCard('Stride is the overlap dial',
    'With cell 8 there are 16 cells per side; block 2 gives (16-2)/stride + 1 ' +
    'blocks, so the vector shrinks by the same factor the overlap does.',
    CvFmtFloat(Lens[2], 0) + ' at stride ' + IntToStr(Strides[2]), Patch, CvAccentCyan);
  Page.AddCardParam(Page.CardCount - 1, 'STRIDE', IntToStr(G647Stride));
end;

{ ---- card 3: bins ------------------------------------------------------- }

procedure BuildBinsCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster);
var
  BinsArr: array[0..2] of Integer;
  Len: array[0..2] of Integer;
  Cols: array[0..8] of TRColor;
  D: TCVTOOLHOGDescriptor;
  I, B: Integer;
  CellHist: array[0..8] of Double;
  HistNames: array[0..8] of string;
begin
  BinsArr[0] := 6; BinsArr[1] := 9; BinsArr[2] := G647Bins;
  for I := 0 to 2 do
    begin
      D := HOGDescriptorPlane(Plane, 8, 2, 1, BinsArr[I]);
      Len[I] := Length(D);
      Page.AddMetric('LEN_BINS' + IntToStr(BinsArr[I]), IntToStr(Len[I]));
      if I = 1 then
        begin
          { First block, first cell: the shape of one nine bin histogram. }
          for B := 0 to 8 do
            begin
              CellHist[B] := D[B];
              HistNames[B] := IntToStr(B);
              Cols[B] := CvAccentCyan;
            end;
          Cols[4] := CvAccent;
        end;
      D := nil;
    end;

  ClearPatch(Patch);
  BarPlot(Patch, CellHist, HistNames, Cols, 68, 38, 20, 34, 24, -1);
  Patch.DrawText('one cell histogram, 9 bins, block 1 cell (0,0)', 3, 102, 9, CvDim);
  Patch.DrawText('length ' + CvFmtInt(Len[0]) + ' / ' + CvFmtInt(Len[1]) + ' / ' +
    CvFmtInt(Len[2]) + ' at 6 / 9 / 18 bins', 3, 118, 9, CvAccentCyan);
  Page.AddCard('Bins only multiply the tail of the vector',
    'Every cell holds one bin per orientation, so doubling the bins doubles ' +
    'the vector and leaves the gradient energy it encodes untouched.',
    CvFmtInt(Len[2]) + ' at ' + IntToStr(BinsArr[2]) + ' bins', Patch, CvAccentViolet);
  Page.AddCardParam(Page.CardCount - 1, 'BINS', IntToStr(G647Bins));
end;
{ ---- card 4: block norms ------------------------------------------------ }

procedure BuildNormCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster);
var
  D: TCVTOOLHOGDescriptor;
  BX, BY, BlocksX, BlocksY: Integer;
  CellsX, CellsY, OldX, GridMismatch: Integer;
  Norm, MinN, MaxN: Double;
  Values: array[0..1] of Double;
  Names: array[0..1] of string;
  Cols: array[0..1] of TRColor;
begin
  D := HOGDescriptorPlane(Plane, 8, 2, 1, 9);
  { BlocksX/BlocksY come from the library grid helper; the old hand formula is
    kept only to prove they agree (see GRID_MISMATCH below). }
  if HOGGrid(Plate, Plate, 8, 2, 1, 9, CellsX, CellsY, BlocksX, BlocksY) then
    else
      begin
        BlocksX := 0;
        BlocksY := 0;
      end;
  OldX := (Plate div 8 - 2) div 1 + 1;
  GridMismatch := 0;
  if BlocksX <> OldX then
      Inc(GridMismatch);
  if CellsX <> Plate div 8 then
      Inc(GridMismatch);
  MinN := 1E9; MaxN := 0;
  for BY := 0 to BlocksY - 1 do
    for BX := 0 to BlocksX - 1 do
      begin
        Norm := BlockNorm(D, BlocksX, 2, 9, BX, BY);
        if Norm < MinN then
            MinN := Norm;
        if Norm > MaxN then
            MaxN := Norm;
      end;
  Page.AddMetric('BLOCKS', IntToStr(BlocksX * BlocksY));
  Page.AddMetric('GRID_MISMATCH', IntToStr(GridMismatch));
  Page.AddMetric('NORM_MIN', CvFmtFloat(MinN, 6));
  Page.AddMetric('NORM_MAX', CvFmtFloat(MaxN, 6));
  Page.AddMetric('LEN', IntToStr(Length(D)));

  Values[0] := MinN; Values[1] := MaxN;
  Names[0] := 'min'; Names[1] := 'max';
  Cols[0] := CvAccentCyan; Cols[1] := CvAccentGreen;
  ClearPatch(Patch);
  BarPlot(Patch, Values, Names, Cols, 82, 58, 96, 96, 56, 4);
  Patch.DrawText('L2 norm of every 2 x 2 block, 225 blocks', 3, 126, 9, CvDim);
  Patch.DrawText('L2-Hys renormalises each block to unit length', 3, 138, 9,
    CvAccentCyan);
  Page.AddCard('Every block is unit length, on purpose',
    'The L2-Hys pass divides each block by its own norm, so illumination ' +
    'drops out and only the orientation shape survives.',
    CvFmtFloat(MinN, 4) + ' / ' + CvFmtFloat(MaxN, 4), Patch, CvAccentGreen);
  D := nil;
end;

{ ---- card 5: the L2-Hys clamp ------------------------------------------- }

procedure BuildClampCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster);
var
  Ths: array[0..2] of Double;
  Peak: array[0..2] of Double;
  Mean: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  D: TCVTOOLHOGDescriptor;
  I, J: Integer;
  Sum: Double;
begin
  Ths[0] := 0.05; Ths[1] := 0.2; Ths[2] := 1.0;
  Cols[0] := CvAccentRose; Cols[1] := CvAccentCyan; Cols[2] := CvAccentGreen;
  for I := 0 to 2 do
    begin
      D := HOGDescriptorPlane(Plane, 8, 2, 1, 9, Ths[I]);
      Peak[I] := 0; Sum := 0;
      for J := 0 to Length(D) - 1 do
        begin
          Sum := Sum + D[J];
          if D[J] > Peak[I] then
              Peak[I] := D[J];
        end;
      if Length(D) > 0 then
          Mean[I] := Sum / Length(D)
      else
          Mean[I] := 0;
      Names[I] := CvFmtFloat(Ths[I], 2);
      Page.AddMetric('CLAMP' + IntToStr(Round(Ths[I] * 100)) + '_MAX', CvFmtFloat(Peak[I], 4));
      Page.AddMetric('CLAMP' + IntToStr(Round(Ths[I] * 100)) + '_MEAN', CvFmtFloat(Mean[I], 5));
      D := nil;
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Peak, Names, Cols, 82, 58, 46, 90, 58, 4);
  Patch.DrawText('largest single bin at clamp 0.05 / 0.2 / 1.0', 3, 126, 9, CvDim);
  Patch.DrawText('a looser clamp lets one orientation dominate', 3, 138, 9,
    CvAccentCyan);
  Page.AddCard('The clamp decides how loud one direction may be',
    'L2-Hys clips bins above threshold times the block norm before ' +
    'renormalising, so a tight clamp flattens every histogram.',
    'max ' + CvFmtFloat(Peak[0], 3) + ' to ' + CvFmtFloat(Peak[2], 3), Patch,
    CvAccentRose);
end;
{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Cells: array[0..2] of Integer;
  Ms: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  D: TCVTOOLHOGDescriptor;
  I, J: Integer;
begin
  Cells[0] := 4; Cells[1] := 8; Cells[2] := 16;
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentGreen; Cols[2] := CvAccentRose;
  for I := 0 to 2 do
    begin
      { One descriptor sits at the stopwatch resolution, so ten are timed. }
      Perf.Start;
      for J := 1 to 10 do
          D := HOGDescriptorPlane(Plane, Cells[I], 2, 1, 9);
      Perf.Stop('cell' + IntToStr(Cells[I]), 'hog');
      Ms[I] := Perf.ByName('cell' + IntToStr(Cells[I])).Milliseconds / 10;
      Names[I] := IntToStr(Cells[I]);
      Page.AddMetric('COST_CELL' + IntToStr(Cells[I]) + '_MS', CvFmtFloat(Ms[I], 2));
      D := nil;
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Ms, Names, Cols, 82, 58, 46, 90, 58, 1);
  Patch.DrawText('ms per descriptor on the 128 px plate', 3, 126, 9, CvDim);
  Patch.DrawText('the gradient pass per pixel dominates, blocks do not', 3, 138, 9,
    CvAccentCyan);
  Page.AddCard('Cost is the gradient pass, not the block count',
    'The gradient pass runs once per pixel whatever the cell size; what ' +
    'changes is how many blocks are normalised, and that never shows at ' +
    'this size.',
    CvFmtFloat(Ms[0], 2) + ' to ' + CvFmtFloat(Ms[2], 2) + ' ms', Patch, CvAccentRose);
end;

procedure TCV647Page.Build;
var
  Patch: TMRaster;
  Photo: TMRaster;
  Full, Plane: TRasterPlane8;
  Perf: TCvPerfLog;
  X, Y: Integer;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  Patch := nil;
  Photo := nil;
  Full := nil;
  Plane := nil;
  Perf := TCvPerfLog.Create;
  try
    Photo := CvLoadImage('cvtool_lena.png');
    Full := TRasterPlane8.Create;
    Full.BuildFromRaster(Photo, gmLuma);
    Plane := TRasterPlane8.Create;
    Plane.SetSize(Plate, Plate, 0);
    for Y := 0 to Plate - 1 do
      for X := 0 to Plate - 1 do
          Plane.Pixel[X, Y] := Full.Pixel[CropX0 + X, CropY0 + Y];

    NewPatch; BuildGridCard(Self, Plane, Patch);
    NewPatch; BuildStrideCard(Self, Plane, Patch);
    NewPatch; BuildBinsCard(Self, Plane, Patch);
    NewPatch; BuildNormCard(Self, Plane, Patch);
    NewPatch; BuildClampCard(Self, Plane, Patch);
    NewPatch; BuildCostCard(Self, Plane, Patch, Perf);

    AddNote('HOGDescriptorPlane(Src, CellSize, BlockSize, BlockStride, Bins, L2HysThreshold) returns a single array.');
    AddNote('The plate is a 128 px crop of cvtool_lena.png at (150, 120); all arithmetic cards reuse it.');
    AddNote('Cells are Src div CellSize; the remainder of the plate is ignored by the grid.');
  finally
    Perf.Free;
    if Plane <> nil then Plane.Free;
    if Full <> nil then Full.Free;
    if Photo <> nil then Photo.Free;
  end;
end;

constructor TCV647Page.Create;
begin
  inherited Create('_647_CvTool_HogGrid', 'HOG: cell, block stride, bins',
    'Grid arithmetic, block overlap, bin count and the L2-Hys clamp, checked against the vector that comes back.');
  FStride := 3;
  FBins := 18;
  G647Stride := 3;
  G647Bins := 18;
end;

function CreatePage: TCVPage;
begin
  Result := TCV647Page.Create;
end;

end.
