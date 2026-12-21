{ ****************************************************************************** }
{ * fast Histogram of Oriented Gradient                                        * }
{ ****************************************************************************** }

unit Z.MemoryRaster.Histogram;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses Z.Core, Z.MemoryRaster, Z.Geometry2D, Z.Learn.Type_LIB;

{
  THOG.ComputeHistogram accumulates every pixel into shared orientation bins.
  The Parallel branch runs DoFor_Weight concurrently without atomic updates or
  per-thread histograms, so LAdd races and silently loses bin mass.  Keep this
  unit serial until the accumulation is implemented as a local-histogram
  reduction; the RGB gradient pass itself is cheap at HOG image sizes.
}
{$IFDEF Parallel}
  {$UNDEF Parallel}
{$ENDIF}

type
  THOGTable = class(TCore_Object_Intermediate)
  private type
    TItpRec = record
      d: array [0 .. 3] of array [0 .. 1] of TLInt;
      w: array [0 .. 3] of TLInt;
    end;

    PItpRec = ^TItpRec;

    TItpRecArray = array of array of TItpRec;
    PItpRecArray = ^TItpRecArray;
  private
    nOriH, nOriF, cSiz, oriF, oriH: TLInt;
    oriHMatrix: TLIMatrix;
    oriFMatrix: TLIMatrix;
    magMatrix: TLMatrix;
    itpMatrix: TItpRecArray;
  public
    constructor Create(const numOriHalf, numOriFull, cellSize: TLInt);
    destructor Destroy; override;
    function ItpWeightSum(const cellY, cellX: TLInt): TLInt;
    function ItpDestSum: Int64;
    function MagSum: Double;
  end;

  THOG = class(TCore_Object_Intermediate)
  public type
    THRec = record
      binH, binF, feat: TLVec;
      nOriH, nOriF, dim: TLInt;
      normH: TLFloat;
    end;

    PHRec = ^THRec;
    THRecArray = array of array of THRec;
    PHRecArray = ^THRecArray;
  private
    nCX, nCY, cSiz, hSizX, hSizY, width, height: TLInt;
    dx, dy: TLIMatrix;
    procedure initialHist(const imgWidth, imgHeight, numOriHalf, numOriFull, cellSize: TLInt);
    procedure ComputeRGB_Diff(img: TMRaster; const M: PLMatrix);
    procedure ComputeHistogram(const AntiLight: Boolean; const oriH, oriF: PLIMatrix; const M: PLMatrix; const itp: THOGTable.PItpRecArray);
  public
    ori: THRecArray;
    OriDim: TLInt;
    // Invariant exposed for regression checks: total weighted mass before
    // feature normalization.  It must equal the sum of all binF values.
    BinMassAfterWeight: Double;
    constructor Create(Table: THOGTable; img: TMRaster);
    constructor CreateAntiLight(Table: THOGTable; img: TMRaster);
    destructor Destroy; override;

    property SizeX: TLInt read hSizX;
    property SizeY: TLInt read hSizY;
    function DxAbsSum: Double;
    function GradientHash: Double;

    procedure BuildFeatureMatrix(var M: TLMatrix);
    procedure BuildViewer(output: TMRaster);
  end;

procedure TestHOG(Test_performace: Boolean; inputfile, viewfile: string);

implementation

uses Math, Z.Status, Z.Learn;

const
  NUM_DIFF = 511;
  NUM_DIFF_DIV2 = 255;

constructor THOGTable.Create(const numOriHalf, numOriFull, cellSize: TLInt);
  function arcTanXY(const x, y: TLFloat): TLInt;
  begin
    Result := Trunc(ArcTan2(y, x) / pi * 180 + 360);
  end;

var
  intervalFull, intervalHalf: TLFloat;
  y, x: TLInt;
  nearWeightX, farWeightX, nearWeightY, farWeightY: TLInt;
  R: TItpRec;
begin
  // Validate before building any lookup table: a zero cell size or a
  // non-positive orientation count would divide by zero below.
  if (cellSize <= 0) or (numOriHalf <= 0) or (numOriFull <= 0) then
      RaiseInfo('invalid HOG table parameters: cell=%d half=%d full=%d', [cellSize, numOriHalf, numOriFull]);

  inherited Create;
  nOriH := numOriHalf;
  nOriF := numOriFull;
  cSiz := cellSize;
  oriF := 360;
  oriH := 180;

  SetLength(oriFMatrix, NUM_DIFF, NUM_DIFF);
  SetLength(oriHMatrix, NUM_DIFF, NUM_DIFF);
  SetLength(magMatrix, NUM_DIFF, NUM_DIFF);
  // The interpolation table is indexed by the in-cell pixel offset 0..cSiz-1.
  // A destination cell is offset or offset+1, so the destination axis needs
  // one extra slot (0..cSiz).
  SetLength(itpMatrix, cSiz + 1, cSiz + 1);

  intervalFull := oriF / nOriF;
  intervalHalf := oriH / nOriH;
  for y := -NUM_DIFF_DIV2 to NUM_DIFF_DIV2 do
    for x := -NUM_DIFF_DIV2 to NUM_DIFF_DIV2 do
      begin
        oriFMatrix[y + NUM_DIFF_DIV2, x + NUM_DIFF_DIV2] := Trunc(arcTanXY(x, y) mod oriF / intervalFull);
        oriHMatrix[y + NUM_DIFF_DIV2, x + NUM_DIFF_DIV2] := Trunc(arcTanXY(x, y) mod oriH / intervalHalf);
        magMatrix[y + NUM_DIFF_DIV2, x + NUM_DIFF_DIV2] := Sqrt(x * x + y * y);
      end;

  // ComputeHistogram indexes this table with the 0..cSiz-1 in-cell pixel
  // offset, not with a signed offset around zero.  Building it from
  // -cSiz div 2..cSiz div 2 made every lookup one or more cells wrong (and
  // the -1 destinations could write outside ori).  Use the direct 0..cSiz-1
  // bilinear split here: near/far weights always sum to cSiz.
  for y := 0 to cSiz - 1 do
    for x := 0 to cSiz - 1 do
      begin
        nearWeightX := cSiz - x;
        farWeightX := x;
        nearWeightY := cSiz - y;
        farWeightY := y;
        R.d[0, 0] := 0;
        R.d[0, 1] := 0;
        R.w[0] := nearWeightX * nearWeightY;
        R.d[1, 0] := 0;
        R.d[1, 1] := 1;
        R.w[1] := nearWeightX * farWeightY;
        R.d[2, 0] := 1;
        R.d[2, 1] := 0;
        R.w[2] := farWeightX * nearWeightY;
        R.d[3, 0] := 1;
        R.d[3, 1] := 1;
        R.w[3] := farWeightX * farWeightY;
        itpMatrix[y, x] := R;
      end;

end;

destructor THOGTable.Destroy;
begin
  SetLength(oriFMatrix, 0, 0);
  SetLength(oriHMatrix, 0, 0);
  SetLength(magMatrix, 0, 0);
  SetLength(itpMatrix, 0, 0);
  inherited Destroy;
end;

procedure THOG.initialHist(const imgWidth, imgHeight, numOriHalf, numOriFull, cellSize: TLInt);
var
  y, x, k: TLInt;
  P: PHRec;
begin
  if (imgWidth mod cellSize <> 0) or (imgHeight mod cellSize <> 0) then
    begin
      RaiseInfo('image size is not N*cSiz');
      Exit;
    end;
  cSiz := cellSize;
  nCX := imgWidth div cSiz;
  nCY := imgHeight div cSiz;
  hSizX := nCX + 2;
  hSizY := nCY + 2;
  width := imgWidth;
  height := imgHeight;
  OriDim := 4 + (numOriFull + numOriHalf);

  SetLength(ori, hSizY, hSizX);

  for y := 0 to hSizY - 1 do
    for x := 0 to hSizX - 1 do
      begin
        P := @ori[y, x];
        FillChar(P^, SizeOf(THRec), 0);
        SetLength(ori[y, x].binF, numOriFull);
        SetLength(ori[y, x].binH, numOriHalf);
        // SetLength does not promise zeroed scalar storage.  HOG accumulates
        // into every cell, including the one-cell interpolation border, and
        // BuildFeatureMatrix also reads those border cells; stale heap bytes
        // would make otherwise deterministic feature vectors vary by run.
        if numOriFull > 0 then
            for k := 0 to numOriFull - 1 do
                ori[y, x].binF[k] := 0;
        if numOriHalf > 0 then
            for k := 0 to numOriHalf - 1 do
                ori[y, x].binH[k] := 0;
        ori[y, x].dim := OriDim;
        SetLength(ori[y, x].feat, ori[y, x].dim);
        for k := 0 to ori[y, x].dim - 1 do
            ori[y, x].feat[k] := 0;

        ori[y, x].nOriF := numOriFull;
        ori[y, x].nOriH := numOriHalf;
        ori[y, x].normH := 0;
      end;

  SetLength(dx, height, width);
  SetLength(dy, height, width);
end;

procedure THOG.ComputeRGB_Diff(img: TMRaster; const M: PLMatrix);
{$IFDEF Parallel}
{$IFDEF FPC}
  procedure Nested_ParallelFor(pass: Integer);
  var
    x, xDiffs, yDiffs, xLeft, xRight, yUp, yDown: TLInt;
    magni: TLFloat;
    pcl, pcr, pct, pcb: TRasterColorEntry;
  begin
    // Clamp the neighbours instead of reading img[-1] / img[width]: the
    // central difference at the border must stay inside the raster.
    yUp := Max(pass - 1, 0);
    yDown := Min(pass + 1, height - 1);
    for x := 0 to width - 1 do
      begin
        xLeft := Max(x - 1, 0);
        xRight := Min(x + 1, width - 1);
        pcl.BGRA := img[xLeft, pass];
        pcr.BGRA := img[xRight, pass];
        pct.BGRA := img[x, yUp];
        pcb.BGRA := img[x, yDown];

        dx[pass, x] := pcl.r - pcr.r;
        dy[pass, x] := pct.r - pcb.r;
        magni := M^[dy[pass, x] + NUM_DIFF_DIV2, dx[pass, x] + NUM_DIFF_DIV2];

        xDiffs := pcl.g - pcr.g;
        yDiffs := pct.g - pcb.g;
        if magni < M^[yDiffs + NUM_DIFF_DIV2, xDiffs + NUM_DIFF_DIV2] then
          begin
            dx[pass, x] := xDiffs;
            dy[pass, x] := yDiffs;
            // Keep the running magnitude in sync, otherwise the blue channel
            // is compared against a stale (red) magnitude.
            magni := M^[yDiffs + NUM_DIFF_DIV2, xDiffs + NUM_DIFF_DIV2];
          end;

        xDiffs := pcl.b - pcr.b;
        yDiffs := pct.b - pcb.b;
        if magni < M^[yDiffs + NUM_DIFF_DIV2, xDiffs + NUM_DIFF_DIV2] then
          begin
            dx[pass, x] := xDiffs;
            dy[pass, x] := yDiffs;
          end;
      end;
  end;
{$ENDIF FPC}
{$ELSE Parallel}
  procedure DoFor;
  var
    pass, x, xDiffs, yDiffs, xLeft, xRight, yUp, yDown: TLInt;
    magni: TLFloat;
    pcl, pcr, pct, pcb: TRasterColorEntry;
  begin
    for pass := 0 to height - 1 do
      begin
        yUp := Max(pass - 1, 0);
        yDown := Min(pass + 1, height - 1);
        for x := 0 to width - 1 do
          begin
            xLeft := Max(x - 1, 0);
            xRight := Min(x + 1, width - 1);
            pcl.BGRA := img[xLeft, pass];
            pcr.BGRA := img[xRight, pass];
            pct.BGRA := img[x, yUp];
            pcb.BGRA := img[x, yDown];

            dx[pass, x] := pcl.r - pcr.r;
            dy[pass, x] := pct.r - pcb.r;
            magni := M^[dy[pass, x] + NUM_DIFF_DIV2, dx[pass, x] + NUM_DIFF_DIV2];

            xDiffs := pcl.g - pcr.g;
            yDiffs := pct.g - pcb.g;
            if magni < M^[yDiffs + NUM_DIFF_DIV2, xDiffs + NUM_DIFF_DIV2] then
              begin
                dx[pass, x] := xDiffs;
                dy[pass, x] := yDiffs;
                magni := M^[yDiffs + NUM_DIFF_DIV2, xDiffs + NUM_DIFF_DIV2];
              end;

            xDiffs := pcl.b - pcr.b;
            yDiffs := pct.b - pcb.b;
            if magni < M^[yDiffs + NUM_DIFF_DIV2, xDiffs + NUM_DIFF_DIV2] then
              begin
                dx[pass, x] := xDiffs;
                dy[pass, x] := yDiffs;
              end;
          end;
      end;
  end;
{$ENDIF Parallel}


begin
{$IFDEF Parallel}
{$IFDEF FPC}
  FPCParallelFor(Nested_ParallelFor, 0, height - 1);
{$ELSE FPC}
  DelphiParallelFor(0, height - 1, procedure(pass: Integer)
    var
      x, xDiffs, yDiffs, xLeft, xRight, yUp, yDown: TLInt;
      magni: TLFloat;
      pcl, pcr, pct, pcb: TRasterColorEntry;
    begin
      yUp := Max(pass - 1, 0);
      yDown := Min(pass + 1, height - 1);
      for x := 0 to width - 1 do
        begin
          xLeft := Max(x - 1, 0);
          xRight := Min(x + 1, width - 1);
          pcl.BGRA := img[xLeft, pass];
          pcr.BGRA := img[xRight, pass];
          pct.BGRA := img[x, yUp];
          pcb.BGRA := img[x, yDown];

          dx[pass, x] := pcl.r - pcr.r;
          dy[pass, x] := pct.r - pcb.r;
          magni := M^[dy[pass, x] + NUM_DIFF_DIV2, dx[pass, x] + NUM_DIFF_DIV2];

          xDiffs := pcl.g - pcr.g;
          yDiffs := pct.g - pcb.g;
          if magni < M^[yDiffs + NUM_DIFF_DIV2, xDiffs + NUM_DIFF_DIV2] then
            begin
              dx[pass, x] := xDiffs;
              dy[pass, x] := yDiffs;
              magni := M^[yDiffs + NUM_DIFF_DIV2, xDiffs + NUM_DIFF_DIV2];
            end;

          xDiffs := pcl.b - pcr.b;
          yDiffs := pct.b - pcb.b;
          if magni < M^[yDiffs + NUM_DIFF_DIV2, xDiffs + NUM_DIFF_DIV2] then
            begin
              dx[pass, x] := xDiffs;
              dy[pass, x] := yDiffs;
            end;
        end;
    end);
{$ENDIF FPC}
{$ELSE Parallel}
  DoFor;
{$ENDIF Parallel}
end;

procedure THOG.ComputeHistogram(const AntiLight: Boolean; const oriH, oriF: PLIMatrix; const M: PLMatrix; const itp: THOGTable.PItpRecArray);
var
  setoff: TLInt;
  y, x, k: TLInt;
  // Total interpolation weight of one pixel: the four cell weights sum to
  // cSiz*cSiz, so this is the divisor that turns a weight into a fraction.
  cellArea: TLFloat;

{$IFDEF Parallel}
{$IFDEF FPC}
  procedure Nested_ParallelFor_Weight(y: Integer);
  var
    x, n: TLInt;
    xDiff, yDiff, oriIdxFull, oriIdxHalf: TLInt;
    cellCoorX, cellCoorY, cellY, cellX, dstCellCoorX, dstCellCoorY, Weight: TLInt;
    weightedBinValue: TLFloat;
  begin
    for x := 0 to width - 1 do
      begin
        xDiff := dx[y, x];
        yDiff := dy[y, x];
        oriIdxFull := oriF^[yDiff + NUM_DIFF_DIV2, xDiff + NUM_DIFF_DIV2];
        oriIdxHalf := oriH^[yDiff + NUM_DIFF_DIV2, xDiff + NUM_DIFF_DIV2];
        cellCoorY := y div cSiz + 1;
        cellCoorX := x div cSiz + 1;
        cellY := y - (cellCoorY - 1) * cSiz;
        cellX := x - (cellCoorX - 1) * cSiz;

        for n := 0 to 3 do
          begin
            dstCellCoorY := cellCoorY + itp^[cellY, cellX].d[n, 1];
            dstCellCoorX := cellCoorX + itp^[cellY, cellX].d[n, 0];
            Weight := itp^[cellY, cellX].w[n];
            weightedBinValue := M^[yDiff + NUM_DIFF_DIV2, xDiff + NUM_DIFF_DIV2] * Weight / cellArea;
            LAdd(ori[dstCellCoorY, dstCellCoorX].binF[oriIdxFull], weightedBinValue);
            LAdd(ori[dstCellCoorY, dstCellCoorX].binH[oriIdxHalf], weightedBinValue);
          end;
      end;
  end;
  procedure Nested_ParallelFor_normH(cellY: Integer);
  var
    cellX, n: TLInt;
    HP: PHRec;
  begin
    for cellX := 0 to hSizX - 1 do
      begin
        HP := @ori[cellY, cellX];
        for n := 0 to HP^.nOriH - 1 do
            LAdd(HP^.normH, HP^.binH[n] * HP^.binH[n]);
      end;
  end;
  procedure Nested_ParallelFor_Ori(cellY: Integer);
  var
    cellX, n: TLInt;
    HP: PHRec;
    NW, ns: array [0 .. 3] of TLFloat;
    Sum: TLFloat;
  begin
    for cellX := 1 to nCX do
      begin
        HP := @ori[cellY, cellX];

        NW[0] := Z.Learn.AP_Sqr(HP^.normH + ori[cellY - 1, cellX].normH + ori[cellY, cellX - 1].normH + ori[cellY - 1, cellX - 1].normH);
        NW[1] := Z.Learn.AP_Sqr(HP^.normH + ori[cellY + 1, cellX].normH + ori[cellY, cellX - 1].normH + ori[cellY + 1, cellX - 1].normH);
        NW[2] := Z.Learn.AP_Sqr(HP^.normH + ori[cellY + 1, cellX].normH + ori[cellY, cellX + 1].normH + ori[cellY + 1, cellX + 1].normH);
        NW[3] := Z.Learn.AP_Sqr(HP^.normH + ori[cellY - 1, cellX].normH + ori[cellY, cellX + 1].normH + ori[cellY - 1, cellX + 1].normH);

        for n := 0 to HP^.nOriH - 1 do
          begin
            ns[0] := LSafeDivF(HP^.binH[n], NW[0]);
            ns[1] := LSafeDivF(HP^.binH[n], NW[1]);
            ns[2] := LSafeDivF(HP^.binH[n], NW[2]);
            ns[3] := LSafeDivF(HP^.binH[n], NW[3]);
            HP^.feat[n] := ns[0] + ns[1] + ns[2] + ns[3];
            LAdd(HP^.feat[setoff + 0], ns[0]);
            LAdd(HP^.feat[setoff + 1], ns[1]);
            LAdd(HP^.feat[setoff + 2], ns[2]);
            LAdd(HP^.feat[setoff + 3], ns[3]);
          end;

        for n := 0 to HP^.nOriF - 1 do
          begin
            ns[0] := LSafeDivF(HP^.binF[n], NW[0]);
            ns[1] := LSafeDivF(HP^.binF[n], NW[1]);
            ns[2] := LSafeDivF(HP^.binF[n], NW[2]);
            ns[3] := LSafeDivF(HP^.binF[n], NW[3]);
            HP^.feat[HP^.nOriH + n] := ns[0] + ns[1] + ns[2] + ns[3];
            LAdd(HP^.feat[setoff + 0], ns[0]);
            LAdd(HP^.feat[setoff + 1], ns[1]);
            LAdd(HP^.feat[setoff + 2], ns[2]);
            LAdd(HP^.feat[setoff + 3], ns[3]);
          end;

        if AntiLight then
          begin
            Sum := 0;
            for n := 0 to length(HP^.feat) - 1 do
                LAdd(Sum, HP^.feat[n]);
            for n := 0 to length(HP^.feat) - 1 do
                HP^.feat[n] := Z.Learn.AP_Sqr(LSafeDivF(HP^.feat[n], Sum));
          end;
      end;
  end;
{$ENDIF FPC}
{$ELSE Parallel}
  procedure DoFor_Weight;
  var
    y, x, n: TLInt;
    xDiff, yDiff, oriIdxFull, oriIdxHalf: TLInt;
    cellCoorX, cellCoorY, cellY, cellX, dstCellCoorX, dstCellCoorY, Weight: TLInt;
    weightedBinValue: TLFloat;
  begin
    for y := 0 to height - 1 do
      for x := 0 to width - 1 do
        begin
          xDiff := dx[y, x];
          yDiff := dy[y, x];
          oriIdxFull := oriF^[yDiff + NUM_DIFF_DIV2, xDiff + NUM_DIFF_DIV2];
          oriIdxHalf := oriH^[yDiff + NUM_DIFF_DIV2, xDiff + NUM_DIFF_DIV2];
          cellCoorY := y div cSiz + 1;
          cellCoorX := x div cSiz + 1;
          cellY := y - (cellCoorY - 1) * cSiz;
          cellX := x - (cellCoorX - 1) * cSiz;

          for n := 0 to 3 do
            begin
              dstCellCoorY := cellCoorY + itp^[cellY, cellX].d[n, 1];
              dstCellCoorX := cellCoorX + itp^[cellY, cellX].d[n, 0];
              Weight := itp^[cellY, cellX].w[n];
              weightedBinValue := M^[yDiff + NUM_DIFF_DIV2, xDiff + NUM_DIFF_DIV2] * Weight / cellArea;
              LAdd(ori[dstCellCoorY, dstCellCoorX].binF[oriIdxFull], weightedBinValue);
              LAdd(ori[dstCellCoorY, dstCellCoorX].binH[oriIdxHalf], weightedBinValue);
            end;
        end;
  end;
  procedure DoFor_normH;
  var
    cellY, cellX, n: TLInt;
    HP: PHRec;
  begin
    for cellY := 0 to hSizY - 1 do
      for cellX := 0 to hSizX - 1 do
        begin
          HP := @ori[cellY, cellX];
          for n := 0 to HP^.nOriH - 1 do
              LAdd(HP^.normH, HP^.binH[n] * HP^.binH[n]);
        end;
  end;
  procedure DoFor_Ori;
  var
    cellY, cellX, n: TLInt;
    HP: PHRec;
    NW, ns: array [0 .. 3] of TLFloat;
    Sum: TLFloat;
  begin
    for cellY := 1 to nCY do
      for cellX := 1 to nCX do
        begin
          HP := @ori[cellY, cellX];

          NW[0] := Z.Learn.AP_Sqr(HP^.normH + ori[cellY - 1, cellX].normH + ori[cellY, cellX - 1].normH + ori[cellY - 1, cellX - 1].normH);
          NW[1] := Z.Learn.AP_Sqr(HP^.normH + ori[cellY + 1, cellX].normH + ori[cellY, cellX - 1].normH + ori[cellY + 1, cellX - 1].normH);
          NW[2] := Z.Learn.AP_Sqr(HP^.normH + ori[cellY + 1, cellX].normH + ori[cellY, cellX + 1].normH + ori[cellY + 1, cellX + 1].normH);
          NW[3] := Z.Learn.AP_Sqr(HP^.normH + ori[cellY - 1, cellX].normH + ori[cellY, cellX + 1].normH + ori[cellY - 1, cellX + 1].normH);

          for n := 0 to HP^.nOriH - 1 do
            begin
              ns[0] := LSafeDivF(HP^.binH[n], NW[0]);
              ns[1] := LSafeDivF(HP^.binH[n], NW[1]);
              ns[2] := LSafeDivF(HP^.binH[n], NW[2]);
              ns[3] := LSafeDivF(HP^.binH[n], NW[3]);
              HP^.feat[n] := ns[0] + ns[1] + ns[2] + ns[3];
              LAdd(HP^.feat[setoff + 0], ns[0]);
              LAdd(HP^.feat[setoff + 1], ns[1]);
              LAdd(HP^.feat[setoff + 2], ns[2]);
              LAdd(HP^.feat[setoff + 3], ns[3]);
            end;

          for n := 0 to HP^.nOriF - 1 do
            begin
              ns[0] := LSafeDivF(HP^.binF[n], NW[0]);
              ns[1] := LSafeDivF(HP^.binF[n], NW[1]);
              ns[2] := LSafeDivF(HP^.binF[n], NW[2]);
              ns[3] := LSafeDivF(HP^.binF[n], NW[3]);
              HP^.feat[HP^.nOriH + n] := ns[0] + ns[1] + ns[2] + ns[3];
              LAdd(HP^.feat[setoff + 0], ns[0]);
              LAdd(HP^.feat[setoff + 1], ns[1]);
              LAdd(HP^.feat[setoff + 2], ns[2]);
              LAdd(HP^.feat[setoff + 3], ns[3]);
            end;

          if AntiLight then
            begin
              Sum := 0;
              for n := 0 to length(HP^.feat) - 1 do
                  LAdd(Sum, HP^.feat[n]);
              for n := 0 to length(HP^.feat) - 1 do
                  HP^.feat[n] := Z.Learn.AP_Sqr(LSafeDivF(HP^.feat[n], Sum));
            end;
        end;
  end;
{$ENDIF Parallel}


begin
  setoff := ori[0, 0].nOriH + ori[0, 0].nOriF;
  cellArea := cSiz * cSiz;

{$IFDEF Parallel}
{$IFDEF FPC}
  FPCParallelFor(Nested_ParallelFor_Weight, 0, height - 1);
  FPCParallelFor(Nested_ParallelFor_normH, 0, hSizY - 1);
  FPCParallelFor(Nested_ParallelFor_Ori, 1, nCY);
{$ELSE FPC}
  DelphiParallelFor(0, height - 1, procedure(y: Integer)
    var
      x, n: TLInt;
      xDiff, yDiff, oriIdxFull, oriIdxHalf: TLInt;
      cellCoorX, cellCoorY, cellY, cellX, dstCellCoorX, dstCellCoorY, Weight: TLInt;
      weightedBinValue: TLFloat;
    begin
      for x := 0 to width - 1 do
        begin
          xDiff := dx[y, x];
          yDiff := dy[y, x];
          oriIdxFull := oriF^[yDiff + NUM_DIFF_DIV2, xDiff + NUM_DIFF_DIV2];
          oriIdxHalf := oriH^[yDiff + NUM_DIFF_DIV2, xDiff + NUM_DIFF_DIV2];
          cellCoorY := y div cSiz + 1;
          cellCoorX := x div cSiz + 1;
          cellY := y - (cellCoorY - 1) * cSiz;
          cellX := x - (cellCoorX - 1) * cSiz;

          for n := 0 to 3 do
            begin
              dstCellCoorY := cellCoorY + itp^[cellY, cellX].d[n, 1];
              dstCellCoorX := cellCoorX + itp^[cellY, cellX].d[n, 0];
              Weight := itp^[cellY, cellX].w[n];
              weightedBinValue := M^[yDiff + NUM_DIFF_DIV2, xDiff + NUM_DIFF_DIV2] * Weight / cellArea;
              LAdd(ori[dstCellCoorY, dstCellCoorX].binF[oriIdxFull], weightedBinValue);
              LAdd(ori[dstCellCoorY, dstCellCoorX].binH[oriIdxHalf], weightedBinValue);
            end;
        end;
    end);
  DelphiParallelFor(0, hSizY - 1, procedure(cellY: Integer)
    var
      cellX, n: TLInt;
      HP: PHRec;
    begin
      for cellX := 0 to hSizX - 1 do
        begin
          HP := @ori[cellY, cellX];
          for n := 0 to HP^.nOriH - 1 do
              LAdd(HP^.normH, HP^.binH[n] * HP^.binH[n]);
        end;
    end);
  DelphiParallelFor(1, nCY, procedure(cellY: Integer)
    var
      cellX, n: TLInt;
      HP: PHRec;
      NW, ns: array [0 .. 3] of TLFloat;
      Sum: TLFloat;
    begin
      for cellX := 1 to nCX do
        begin
          HP := @ori[cellY, cellX];

          NW[0] := Z.Learn.AP_Sqr(HP^.normH + ori[cellY - 1, cellX].normH + ori[cellY, cellX - 1].normH + ori[cellY - 1, cellX - 1].normH);
          NW[1] := Z.Learn.AP_Sqr(HP^.normH + ori[cellY + 1, cellX].normH + ori[cellY, cellX - 1].normH + ori[cellY + 1, cellX - 1].normH);
          NW[2] := Z.Learn.AP_Sqr(HP^.normH + ori[cellY + 1, cellX].normH + ori[cellY, cellX + 1].normH + ori[cellY + 1, cellX + 1].normH);
          NW[3] := Z.Learn.AP_Sqr(HP^.normH + ori[cellY - 1, cellX].normH + ori[cellY, cellX + 1].normH + ori[cellY - 1, cellX + 1].normH);

          for n := 0 to HP^.nOriH - 1 do
            begin
              ns[0] := LSafeDivF(HP^.binH[n], NW[0]);
              ns[1] := LSafeDivF(HP^.binH[n], NW[1]);
              ns[2] := LSafeDivF(HP^.binH[n], NW[2]);
              ns[3] := LSafeDivF(HP^.binH[n], NW[3]);
              HP^.feat[n] := ns[0] + ns[1] + ns[2] + ns[3];
              LAdd(HP^.feat[setoff + 0], ns[0]);
              LAdd(HP^.feat[setoff + 1], ns[1]);
              LAdd(HP^.feat[setoff + 2], ns[2]);
              LAdd(HP^.feat[setoff + 3], ns[3]);
            end;

          for n := 0 to HP^.nOriF - 1 do
            begin
              ns[0] := LSafeDivF(HP^.binF[n], NW[0]);
              ns[1] := LSafeDivF(HP^.binF[n], NW[1]);
              ns[2] := LSafeDivF(HP^.binF[n], NW[2]);
              ns[3] := LSafeDivF(HP^.binF[n], NW[3]);
              HP^.feat[HP^.nOriH + n] := ns[0] + ns[1] + ns[2] + ns[3];
              LAdd(HP^.feat[setoff + 0], ns[0]);
              LAdd(HP^.feat[setoff + 1], ns[1]);
              LAdd(HP^.feat[setoff + 2], ns[2]);
              LAdd(HP^.feat[setoff + 3], ns[3]);
            end;

          if AntiLight then
            begin
              Sum := 0;
              for n := 0 to length(HP^.feat) - 1 do
                  LAdd(Sum, HP^.feat[n]);
              for n := 0 to length(HP^.feat) - 1 do
                  HP^.feat[n] := Z.Learn.AP_Sqr(LSafeDivF(HP^.feat[n], Sum));
            end;
        end;
    end);
{$ENDIF FPC}
{$ELSE Parallel}
  DoFor_Weight;
  BinMassAfterWeight := 0;
  for y := 0 to hSizY - 1 do
    for x := 0 to hSizX - 1 do
      for k := 0 to ori[y, x].nOriF - 1 do
          BinMassAfterWeight := BinMassAfterWeight + ori[y, x].binF[k];
  DoFor_normH;
  DoFor_Ori;
{$ENDIF Parallel}
end;

constructor THOG.Create(Table: THOGTable; img: TMRaster);
begin
  inherited Create;
  initialHist(
  img.width - img.width mod Table.cSiz,
    img.height - img.height mod Table.cSiz,
    Table.nOriH, Table.nOriF, Table.cSiz);
  ComputeRGB_Diff(img, @Table.magMatrix);
  ComputeHistogram(False, @Table.oriHMatrix, @Table.oriFMatrix, @Table.magMatrix, @Table.itpMatrix);
end;

constructor THOG.CreateAntiLight(Table: THOGTable; img: TMRaster);
begin
  inherited Create;
  initialHist(
  img.width - img.width mod Table.cSiz,
    img.height - img.height mod Table.cSiz,
    Table.nOriH, Table.nOriF, Table.cSiz);
  ComputeRGB_Diff(img, @Table.magMatrix);
  ComputeHistogram(True, @Table.oriHMatrix, @Table.oriFMatrix, @Table.magMatrix, @Table.itpMatrix);
end;

destructor THOG.Destroy;
var
  y, x: TLInt;
  HP: PHRec;
begin
  for y := 0 to length(ori) - 1 do
    for x := 0 to length(ori[y]) - 1 do
      begin
        HP := @ori[y, x];
        SetLength(HP^.binH, 0);
        SetLength(HP^.binF, 0);
        SetLength(HP^.feat, 0);
      end;
  SetLength(ori, 0, 0);
  SetLength(dx, 0, 0);
  SetLength(dy, 0, 0);
  inherited Destroy;
end;

function THOGTable.ItpWeightSum(const cellY, cellX: TLInt): TLInt;
var
  n: TLInt;
begin
  Result := 0;
  for n := 0 to 3 do
      Result := Result + itpMatrix[cellY, cellX].w[n];
end;

function THOGTable.ItpDestSum: Int64;
var
  y, x, n: TLInt;
begin
  Result := 0;
  for y := 0 to cSiz - 1 do
    for x := 0 to cSiz - 1 do
      for n := 0 to 3 do
          Result := Result + itpMatrix[y, x].d[n, 0] + 2 * itpMatrix[y, x].d[n, 1];
end;

function THOGTable.MagSum: Double;
var
  y, x: TLInt;
begin
  Result := 0;
  for y := 0 to NUM_DIFF - 1 do
    for x := 0 to NUM_DIFF - 1 do
        Result := Result + magMatrix[y, x];
end;

function THOG.DxAbsSum: Double;
var
  y, x: TLInt;
begin
  Result := 0;
  for y := 0 to height - 1 do
    for x := 0 to width - 1 do
        Result := Result + Abs(dx[y, x]) + Abs(dy[y, x]);
end;

function THOG.GradientHash: Double;
var
  y, x: TLInt;
begin
  Result := 0;
  for y := 0 to height - 1 do
    for x := 0 to width - 1 do
        Result := Result + (dx[y, x] + dy[y, x]) * (y * width + x + 1);
end;

procedure THOG.BuildFeatureMatrix(var M: TLMatrix);var
  i, j, n: TLInt;
  p: PHRec;
begin
  SetLength(M, hSizY, hSizX * OriDim);
  for j := 0 to length(ori) - 1 do
    for i := 0 to length(ori[j]) - 1 do
      begin
        p := @ori[j, i];
        for n := 0 to OriDim - 1 do
            // Each cell owns a contiguous block of OriDim columns; the old
            // index i+n wrote every cell into the same first columns.
            M[j, i * OriDim + n] := p^.feat[n];
      end;
end;

procedure THOG.BuildViewer(output: TMRaster);
var
  cp, p, EP: TVec2;
  numOri: TLInt;
  pixValue: TLInt;
  cellY, cellX, n: TLInt;
  maxBinValue, angle: TLFloat;
  radius: TLInt;
begin
  maxBinValue := 0;
  for cellY := 1 to nCY do
    for cellX := 1 to nCX do
      begin
        numOri := ori[cellY, cellX].nOriF;
        for n := 0 to numOri - 1 do
            if ori[cellY, cellX].binF[n] > maxBinValue then
                maxBinValue := ori[cellY, cellX].binF[n];
      end;

  // A completely flat image has no gradient, so there is nothing to draw.
  if maxBinValue <= 0 then
      Exit;

  radius := cSiz div 2;
  for cellY := 1 to nCY do
    begin
      // Center of the cell in image coordinates.
      cp[1] := (cellY - 1) * cSiz + radius;
      for cellX := 1 to nCX do
        begin
          numOri := ori[cellY, cellX].nOriF;
          cp[0] := (cellX - 1) * cSiz + radius;
          for n := 0 to numOri - 1 do
            begin
              pixValue := LClamp(Trunc(ori[cellY, cellX].binF[n] / maxBinValue * 255), 0, $FF);
              // Draw every non-empty bin; the segment length encodes the
              // normalised bin magnitude.  The old code drew only bins that
              // were not the current maximum.
              if pixValue > 0 then
                begin
                  angle := n * (360 / numOri);
                  p := PointRotation(cp, radius, angle);
                  EP := PointLerpTo(cp, p, pixValue / 255 * radius);
                  output.LineF(cp, EP, RasterColor(pixValue, pixValue, pixValue, pixValue), True);
                end;
            end;
        end;
    end;
end;

procedure TestHOG(Test_performace: Boolean; inputfile, viewfile: string);
var
  tab: THOGTable;
  HOG: THOG;
  img: TMRaster;
  i: TLInt;
  t: TTimeTick;
  M: TLMatrix;
begin
  img := NewRasterFromFile(inputfile);

  tab := THOGTable.Create(18, 36, 16);

  if Test_performace then
    begin
      t := GetTimeTick;
      for i := 1 to 100 do
        begin
          HOG := THOG.CreateAntiLight(tab, img);
          DisposeObject(HOG);
        end;
      DoStatus('%dms', [GetTimeTick - t]);
    end;

  HOG := THOG.CreateAntiLight(tab, img);
  HOG.BuildViewer(img);
  img.SaveToFile(viewfile);
  DisposeObject(tab);
  DisposeObject(HOG);
  DisposeObject(img);
end;

end.
