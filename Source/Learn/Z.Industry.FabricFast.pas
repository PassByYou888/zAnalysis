unit Z.Industry.FabricFast;

{
  Tier one of a two tier line inspector.

  464 answered "how long does one picture take" and the answer was 2000 ns per
  pixel: ninety passes, every one of them looking at every pixel.  No amount of
  work inside that program reaches 7.4 ns per pixel, which is what 100 m/min at
  0.1 mm per pixel over 8192 px asks for.

  This unit does not make the ninety passes faster.  It changes what is asked of
  a pixel:

       a pixel that is not part of a defect does not need to be measured.

  Tier one answers only "where might something be", in a fixed number of passes,
  streaming, at full resolution, and writes a short list of boxes.  Tier two -
  the 464 detector, unchanged - then runs on each box and nowhere else.  The
  bill is

       tier1_cost * pixels  +  candidates * crop_cost

  What tier one is: a two scale high pass.  One box mean at r=8 sees a hole of
  fifteen pixels radius; one at r=32 sees a blotch of thirty four.  Neither
  scale alone sees both, and that is geometry, not tuning - a 3 mm blotch has no
  edge at the 0.8 mm scale and a 0.3 mm hole has no body at the 3 mm scale.

  What tier one is not: a classifier.  It does not know whether a hot patch is a
  hole, a knot or a shadow, and it does not have to.  Its only jobs are to be
  cheap and not to miss.  The two ways of being wrong are not symmetric and the
  bench measures both: a false alarm costs one crop, a miss costs the defect.

  On a stream the two tiers also stop taking turns.  A line does not wait for one
  frame to be measured before the next arrives, and tier two reads nothing of
  tier one's but its own crops, so FastPipelineRun runs tier two of frame N under
  tier one of frame N+1 and a frame costs max(tier one, tier two) instead of
  their sum.  No detector changes at all - the bench compares the hits one by
  one and they are identical.
}

{$IFDEF FPC}
{$MODE DELPHI}
{$MODESWITCH NestedProcVars}
{$H+}
{$ENDIF}

{ the box mean talks to planes through PSingle, so indexing a pointer has to be
  legal arithmetic rather than "array type required" }
{$POINTERMATH ON}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.MemoryRaster, Z.Industry.FabricDefect, Z.Industry.FabricLine, Z.Learn.Par;

const
  FastCell      = 16;    { decision grid, px; a candidate is a group of cells }
  FastFineRad   = 8;     { sees a hole of ~15 px radius }
  FastCoarseRad = 32;    { sees a blotch of ~34 px radius }
  FastCropPad   = 56;    { tier two's own border is 48; 72 leaves it room }
  FastCellMin   = 6;     { hot pixels a cell needs before it counts }
  FastThrAbs    = 0.06;  { 15 of 255 }
  FastAbsFine   = 0.10;  { 25 of 255, the coarse level of a commercial box }
  FastAbsCoarse = 0.04;  { 10 of 255, a soft blotch is a small number }

type
  { FPC 3.2.2 has no anonymous methods; a nested procedure variable is its
    callback carrier and matches Z.Core.TFPCParallel_P32. }
  {$IFDEF FPC}
  TFastBandJob = TFPCParallel_P32;
  {$ELSE}
  TFastBandJob = TDelphiParallel_P32;
  {$ENDIF}

  TFastCand = record
    X0, Y0, X1, Y1: Integer;
    Peak: Single;
    HotPx: Integer;
    Cells: Integer;
  end;

  { a crop rectangle in band coordinates, after padding, merging and tiling.
    KX0..KX1 is the keep window: when a wide crop is cut into overlapping column
    tiles, every tile still measures its halo, but only the hits whose centre
    falls in its own keep window are kept, so the seam is measured twice and
    counted once.  For an unsplit rect the keep window is the rect itself. }
  TFastRect = record
    X0, Y0, X1, Y1: Integer;
    KX0, KX1: Integer;
  end;

  TFastStreak = record
    Axis: Integer;     { 0 = a run of columns, i.e. along the warp; 1 = a run of rows }
    A, B: Integer;     { index range, inclusive }
    Peak: Single;      { deviation over its own floor }
    Width: Integer;
  end;

var
  FastStreaks: TArray<TFastStreak>;

{ the two line defects the band carries, so the profile channels are scored the
  same way the blob channel is: against a known truth, not by eye }
type
  TFastLineTruth = record
    Axis: Integer;
    Pos: Integer;
    Width: Integer;
  end;

var
  FastLineTruth: array[0..3] of TFastLineTruth;
  FastLineCount: Integer;

function FastLineCovered: Integer;

var
  FastThr: Single = 0;          { = FastThrF, for callers that had one }
  FastThrF: Single = 0;         { fine channel floor, this band }
  FastThrC: Single = 0;         { coarse channel floor }
  FastThrPct: Single = 0;
  FastMaxScore: Single = 0;
  FastP50: Single = 0;
  FastP999: Single = 0;
  FastP50F: Single = 0;
  FastP50C: Single = 0;
  FastP999F: Single = 0;
  FastP999C: Single = 0;
  FastMsPlane: Double = 0;      { luma + two box means }
  FastMsScan: Double = 0;       { score, histogram, cells }
  FastMsLabel: Double = 0;      { grouping }
  FastMsTier1: Double = 0;
  FastMsTier2: Double = 0;
  FastHotPx: Integer = 0;
  FastCellHot: Integer = 0;
  FastMsProf: Double = 0;
  FastThrCol: Double = 0;      { the column profile's own floor, of 255 }
  FastThrRow: Double = 0;      { ... and the row profile's }
  FastMsB8: Double = 0;
  FastMsB32: Double = 0;
  { the four half passes, so the split inside a box mean is visible: the
    horizontal pass walks rows and the vertical one walks columns, and on this
    machine the two do not cost the same at all }
  FastMsH8: Double = 0;
  FastMsV8: Double = 0;
  FastMsH32: Double = 0;
  FastMsV32: Double = 0;
  FastBlocks: Integer = 16;
  { the two box means as one sweep; FASTFUSE=0 puts the four pass version back,
    which is what every number before this build was measured with }
  FastFuse: Boolean = False;
  { the vertical box mean walks a ring of the window rows, so each source row is
    read once instead of twice; FASTRING=0 keeps the direct slide }
  FastVRing: Boolean = False;
  FastCells: Integer = 0;

  { tier two's margin around a box.  It was 56, which leaves the 464 detector its
    own 48 px border and a little more, but the sweep said the extra 24 px of
    context bought nothing: pad 32 ran tier two 40 per cent faster on the white
    band with the same three truths and the same floors. }
  FastT2Pad: Integer = 32;

  { the smallest crop tier two will run.  A one cell box with pad 32 is 96 px
    across, and that is not enough cloth for 464 to estimate anything: its box32
    needs a 32 px radius of context, its flat field 64, and its weft skew sweep
    needs a window wide enough that a ripple is not mistaken for the angle.
    Measured on denim, a 96 px crop of a bump reports nothing and a 224 x 128 one
    reports only the skew fiction.  192 is three coarse radii. }
  FastT2Min: Integer = 96;

  { tier two runs once per crop, so a hundred scattered boxes would cost a
    hundred 464 runs even though each one is tiny: at 32 px of context around a
    32 px box the crop is nine times the box, and on a noisy cloth the boxes
    alone covered half the frame.  Boxes whose crops touch are therefore merged
    into one crop, and a frame may keep at most FastT2MaxCrops of them, highest
    score first.  0 means no cap. }
  FastT2MaxCrops: Integer = 14;
  { and an area budget: the crops of one frame may cover at most this fraction of
    it.  0.25 keeps a clean frame untouched and reins in a cloth that throws a
    hundred boxes. }
  FastT2AreaFrac: Double = 0.25;
  FastT2Crops: Integer = 0;     { crops actually run, after merge and cap }
  FastT2Merged: Integer = 0;    { boxes folded away by the merge }
  FastT2Dropped: Integer = 0;   { crop hits thrown away as frame level verdicts }

  { an over-tall crop is cut into tiles of this many rows, overlapped by
    FastT2TileOver so the detector keeps its context across the seam.  0 turns
    tiling off. }
  FastT2TileRows: Integer = 0;
  FastT2TileOver: Integer = 48;

  { and an over-wide crop is cut into column tiles of at most FastT2TileCols
    core columns, overlapped by FastT2ColOver.  Tier two is one 464 run per
    crop, so a frame with four crops spends four cores however many it has: a
    624 px wide box is 90k pixels on one thread, ~180 ms, while twelve cores sit
    idle.  The seam is measured twice and counted once through the keep window
    in TFastRect.  0 turns column tiling off. }
  FastT2TileCols: Integer = 0;
  FastT2ColOver: Integer = 96;

  { how many extra threads each crop gets from Z.Learn.Par.  Column tiling was
    the wrong place to look for tier two's spare cores - the halo eats the gain
    - but the passes inside 464 split by rows with a halo of a few pixels, so a
    crop can use four cores instead of one.  Zero keeps tier two exactly as it
    was: one thread per crop, no barrier anywhere. }
  FastT2Workers: Integer = 0;

  { how many frames may be inside tier two at the same time.  Tier two of frame
    N and of frame N + 1 never touch each other, so with one crop per thread a
    frame with four crops leaves twelve cores asleep; three frames in flight
    fill them.  One means the old two-frame overlap, plan behind measure. }
  FastPipeDepth: Integer = 3;

  { what each crop cost, filled by FastCascade: wall milliseconds inside that
    worker and the crop's area.  The largest crop is the cascade's critical
    path, so this is the table to look at before touching tier two. }
  FastCropMs: TArray<Double>;
  FastCropPx: TArray<Integer>;
  FastCropW: TArray<Integer>;
  FastCropH: TArray<Integer>;

  { the floor pass samples every FastHistStep th row and column.  A median and a
    99.9th percentile do not need every pixel, and that pass walks three planes;
    at step 2 it touches a quarter of them. }
  FastHistStep: Integer = 2;

function FastAnalyze(const R: TMRaster; out Cands: TArray<TFastCand>;
  out Ms: Double): Integer;

function FastCascade(const R: TMRaster; const K: Single; out Rep: TFabReport;
  out MsTier1, MsTier2: Double; out Cands: Integer): Double;

{ the cascade in two halves.  Plan is tier one: find the boxes, merge them, pad
  them, cut them into tiles - it owns the tier one planes and must run alone.
  Execute is tier two: 464 on the rects, nothing but its own crops touched, so it
  may run under the next frame's Plan. }
function FastPlan(const R: TMRaster; out Rects: TArray<TFastRect>;
  out Boxes: Integer): Integer;
function FastExecute(const R: TMRaster; const Rects: TArray<TFastRect>;
  const K: Single; out Rep: TFabReport; out Ms: Double): Boolean;

{ plan, then measure, with tier two of one frame under tier one of the next.
  Returns the box count.  MsPerFrame is the steady state cycle, not the average:
  the first plan has no earlier frame to hide under and the last execute has no
  later one, so both are excluded - dividing the whole run by Frames charges the
  pipeline fill and drain to every frame, which on the white band turned a
  144 ms cycle into "160 ms per frame".  MsPlan / MsExec are the same two halves
  measured while they were overlapping (each is a little slower than alone). }
{ wall clock at microsecond resolution; the bench uses the same clock the engine
  times its own stages with. }
function FastNowMs: Double;

function FastPipelineRun(const R: TMRaster; const K: Single; const Frames: Integer;
  out Rep: TFabReport; out MsPerFrame: Double; out MsPlan, MsExec: Double): Integer;
function FastBuildBand(const Base: TMRaster; const W, H: Integer): TMRaster;
function FastCovered(const Rep: TFabReport): Integer;
function FastCovers(const Cands: TArray<TFastCand>; const X, Y, R: Integer): Boolean;

{ the score plane of the last FastAnalyze, so the bench can print what a known
  defect scored and what the cloth away from it scored }
function FastScoreAt(const X, Y: Integer): Single;
function FastPeakNear(const X, Y, R: Integer): Single;
function FastFloor: Single;

{ the deviation profile of the last band measured, at its own baseline removed
  and normalised to 0..1 of 255: axis 0 is the 8192 column profile (warp lines),
  axis 1 the row profile (weft bands).  Empty if that axis was never measured. }
function FastProfileDev(const Axis: Integer): TArray<Double>;

{ the two box means of one luma plane, four passes and one sweep, compared pixel
  by pixel on a synthetic plane of the given size.  Bad counts the differing
  pixels, Where names the first few; True means the planes are identical.  This
  is the guard on the one sweep path: it touches every pixel of tier one, so a
  single column or row off is a detector change, not a speed up. }
function FastFuseSelfTest(const W, H: Integer; out Bad: Integer;
  out WhereS: string): Boolean;

{ free the working planes.  On a 1024 row buffer they are 235 MB, and the 464
  detector needs its own; a 32 bit process cannot hold both. }
procedure FastRelease;

implementation

uses
{$IFDEF FPC}
  {$IFDEF MSWINDOWS}
  { FPC Windows still needs the Win32 QPC API for sub-millisecond timings. }
  Windows,
  {$ENDIF}
{$ELSE}
  { Delphi RTL provides a high-resolution cross-platform timestamp:
    QPC on Windows, monotonic clocks on Linux/macOS/Android/iOS. }
  System.Diagnostics,
{$ENDIF}
  SyncObjs;

var
{$IFDEF FPC}
{$IFDEF MSWINDOWS}
  GQpcFreq: Int64 = 0;
{$ENDIF}
{$ENDIF}

  { FastCropMs and friends are one set of globals shared by every caller.  With
    two frames inside tier two at once, one frame's SetLength could move the
    array while the other frame's crop threads were still writing into it, so
    the table is only touched under this lock.  Per crop, not per pixel. }
  GCropSec: TCriticalSection = nil;

  { the band pool is one set of resident workers with one band table, one job
    pointer and two counters, so only one caller may be inside FastRunBands at a
    time.  Tier one plans on the caller's thread while the frames already in the
    queue run tier two, and a frame with more than 32 boxes measures through this
    same pool, so without this lock a worker picks up another run's job with this
    run's boundaries: a write to a near null address, which is what the 8192 x
    4096 bench hit at 40 boxes and above.  A run is one pass over the rows or one
    box per band, so the lock is held for the pass and not for the frame, and on
    the normal frame (at most 32 boxes, tier one only) it is uncontended. }
  GFastBandSec: TCriticalSection = nil;

  { true while FastPipelineRun has more than one frame inside tier two: the crops
    of the queue already fill the machine, so a pool inside each crop only adds
    threads waiting for cores. }
  GPipeActive: Boolean = False;

procedure CropLogMs(const Idx: Integer; const Ms: Double);
begin
  if GCropSec = nil then
      Exit;
  GCropSec.Enter;
  try
    if (Idx >= 0) and (Idx <= High(FastCropMs)) then
        FastCropMs[Idx] := Ms;
  finally
    GCropSec.Leave;
  end;
end;

{ wall clock in milliseconds.  GetTimeTick is a millisecond counter whose
  step on Windows is typically 15.6 ms, so every stage shorter than that
  reported the same round number and the breakdown could not be read at all.
  Use the RTL high-resolution timestamp on Delphi targets (QPC / monotonic
  clock), keep Win32 QPC on FPC Windows, and fall back to Z.Core.GetTimeTick
  on other FPC targets. }
function FastNowMs: Double;
{$IFDEF FPC}
{$IFDEF MSWINDOWS}
var
  C: Int64;
{$ENDIF}
begin
{$IFDEF MSWINDOWS}
  if GQpcFreq = 0 then
    begin
      if not QueryPerformanceFrequency(GQpcFreq) or (GQpcFreq <= 0) then
          GQpcFreq := 1000;
    end;
  QueryPerformanceCounter(C);
  Result := C * 1000 / GQpcFreq;
{$ELSE}
  Result := Double(GetTimeTick());
{$ENDIF}
end;
{$ELSE}
begin
  Result := TStopwatch.GetTimeStamp * 1000 / TStopwatch.Frequency;
end;
{$ENDIF}

{ ---- the band pool ----

  Z.Core's DelphiParallelFor costs a flat 25 ms per call on this machine, no
  matter how many passes are asked for: sixteen empty passes and one empty pass
  both come back in about 25 ms, ten times in a row.  Every banded pass pays
  that before it scans a single row, and tier one has four of them, so 100 ms of
  a 360 ms tier was dispatch and nothing else.  Measured against the same work
  spread over four processes, which returns the full 3.8x, the machine is fine;
  the cost is in the shared dispatcher.

  So the hot path runs on its own workers: created once, kept resident, woken
  with one event each, and the calling thread takes the first band itself.  A
  run of four bands costs a few tens of microseconds here instead of 25 ms.

  The workers are only ever woken while FastRunBands is inside its wait, and the
  job and band table live until the last worker reports in, so nothing is shared
  with a previous run. }
type
  TFastWorker = class(TThread)
  private
    FBand: Integer;
    FWake: TEvent;
  protected
    procedure Execute; override;
    procedure DoBand;
  public
    constructor Create(const ABand: Integer);
    destructor Destroy; override;
    procedure Kick;
  end;

var
  GPool: array of TFastWorker;
  GJob: TFastBandJob;
  GBandLo: TArray<Integer>;
  GBlocks: Integer;
  GJobsDone: Integer;
  GJobError: Integer;

constructor TFastWorker.Create(const ABand: Integer);
begin
  inherited Create(True);
  FreeOnTerminate := False;
  FBand := ABand;
  FWake := TEvent.Create(nil, False, False, '');
end;

destructor TFastWorker.Destroy;
begin
  FWake.Free;
  inherited;
end;

procedure TFastWorker.Kick;
begin
  FWake.SetEvent;
end;

procedure TFastWorker.DoBand;
begin
  try
    if Assigned(GJob) and (FBand < GBlocks) then
        GJob(FBand);
  except
    AtomInc(GJobError);
  end;
end;

procedure TFastWorker.Execute;
begin
  while not Terminated do
    begin
      FWake.WaitFor(INFINITE);
      if Terminated then
          Break;
      DoBand;
      AtomInc(GJobsDone);
    end;
end;

procedure EnsurePool(const N: Integer);
begin
  while Length(GPool) < N do
    begin
      SetLength(GPool, Length(GPool) + 1);
      { band zero is the caller's, so worker i takes band i + 1 }
      GPool[High(GPool)] := TFastWorker.Create(Length(GPool));
      GPool[High(GPool)].Start;
    end;
end;

{ how many bands a range of N units is cut into: one per thread, but a band
  smaller than MinPer units spends more time waking a worker than doing it.
  Measured on rows: 224 rows wants eight bands, 1024 wants sixteen, and giving
  224 fourteen bands costs it a fifth.  A box of tier two is a different unit -
  one box is a hundred milliseconds, so those bands are one box each (MinPer=1). }
function FastBandCount(const N, MinPer: Integer): Integer;
var
  K: Integer;
begin
  K := FastBlocks;
  if K > N then
      K := N;
  if K < 1 then
      K := 1;
  if (MinPer > 1) and (N div K < MinPer) then
    begin
      K := N div MinPer;
      if K < 1 then
          K := 1;
    end;
  Result := K;
end;

{ run Job over N units in bands, each band a whole multiple of Align.  Job reads
  GBandLo[pass] .. GBandLo[pass + 1] - 1 and the width of the run is GBlocks.
  One run at a time: the table, the job and the counters are one set for the
  whole unit, so a second caller waits here rather than overwriting them. }
procedure FastRunBands(const N, Align, MinPer: Integer; const Job: TFastBandJob);
var
  I, K: Integer;
begin
  GFastBandSec.Enter;
  try
    K := FastBandCount(N, MinPer);
    SetLength(GBandLo, K + 1);
    for I := 0 to K - 1 do
      begin
        GBandLo[I] := (N * I div K) div Align * Align;
        if GBandLo[I] > N then
            GBandLo[I] := N;
      end;
    GBandLo[K] := N;
    GBlocks := K;
    if K = 1 then
      begin
        Job(0);
        Exit;
      end;
    EnsurePool(K - 1);
    GJob := Job;
    GJobsDone := 0;
    GJobError := 0;
    for I := 1 to K - 1 do
        GPool[I - 1].Kick;
    try
      Job(0);
    except
      AtomInc(GJobError);
    end;
    { AtomInc(..., 0) is an atomic read of the shared completion counter. }
    while AtomInc(GJobsDone, 0) < K - 1 do
        Sleep(0);
    GJob := nil;
    if GJobError <> 0 then
        raise Exception.Create('band pool: worker raised');
  finally
    GFastBandSec.Leave;
  end;
end;

const
  { a box mean is kept as a word in 1/256 of a grey level, so one unit of
    difference between a pixel and its neighbourhood is 1/65280 of full scale }
  FastInvSc: Single = 1 / (255 * 256);
var
  { four planes, but not four bytes a pixel.  Luma is exactly the grey level the
    sensor gave, so a byte holds it with no loss at all - the old Single plane was
    holding 0..255 in 32 bits.  The two box means are averages, so they need a
    fraction; a word holding mean * 256 keeps them to 1/256 of a level (0.00002 of
    full scale), which is far below any threshold this detector uses.  The
    horizontal pass keeps the same scale, so nothing mixes units by accident.

    Traffic per tier one pass sequence: 235 MB (4 planes x 4 bytes) becomes
    100 MB, and the two means that the vertical pass walks by column are half the
    rows wide, which is what the strided pass was paying for. }
  GLuma: TArray<Byte>;
  GBox8, GBox32, GTmp: TArray<Word>;
  GInvF, GInvC: Single;
  { the same two levels in whole 1/65280 units, for the scan's integer compare }
  GThrFI, GThrCI: Int32;
  GCol: array of Double;
  GColSum, GRowSum: TArray<Double>;
  GColI, GRowI: TArray<Int64>;
  { four slab rows per band, so no two bands ever add to the same column.  A
    column of one slab is at most H / 4 rows of at most 255, so 32 bits hold it
    with room to spare up to a 33 million row frame; writing 4 bytes a pixel
    instead of 8 was measured at 1024 rows and it is 34 MB a frame less traffic
    through the one pass that is bandwidth bound. }
  GColSlab: array[0..3] of TArray<Int32>;
  GProf, GProfBase, GProfDev: TArray<Double>;
  GProfCol, GProfRow: TArray<Double>;   { last axis each, kept for the UI }
  GCellMax: TArray<Single>;
  GCellCnt: TArray<Integer>;
  GCellSeen: TArray<Byte>;
  GHistF, GHistC: array[0..4095] of Integer;
  GMaxS: Single;
  GLastW, GLastH: Integer;

{ ---- the profile channels ----

  About four fifths of what an inspector marks on cloth is a line, not a spot:
  a warp end that stopped, a pick that ran thick, a streak down the weft.  One
  of the earliest real-time systems says so in as many words (80% of fabric
  defects have a preferred orientation, warp or pick).

  A line does not need a two dimensional detector.  Average the band down the
  way the line runs, and a streak becomes one number in a profile of 8192
  numbers; a bar becomes one number in a profile of 224.  The cost is two adds
  per pixel - the same pixel the luma pass already touches - and then a few
  thousand subtractions on the profiles themselves.

  This is the cheapest thing in the whole program by two orders of magnitude,
  and it covers the largest share of the defect population.  It is also the
  channel the blob detector deliberately refused: the shape filter exists to
  throw lines away, so the lines need a home. }
function Persists(const A, B, N, Rows: Integer; const DevFull: Double): Boolean;
var
  S, K, Cnt, Hits, R0, R1, K0, K1: Integer;
  InSum, OutSum, MIn, MOut, Sign: Double;
begin
  Sign := 1;
  if GProf[A] < GProfBase[A] then
      Sign := -1;
  Hits := 0;
  for S := 0 to 3 do
    begin
      R0 := S * Rows div 4;
      R1 := (S + 1) * Rows div 4 - 1;
      if (R1 < R0) or (Length(GColSlab[S]) <= B) then
          Continue;
      InSum := 0;
      for K := A to B do
          InSum := InSum + GColSlab[S][K];
      InSum := InSum / ((B - A + 1) * (R1 - R0 + 1));
      OutSum := 0;
      Cnt := 0;
      K0 := A - 96;
      if K0 < 0 then
          K0 := 0;
      K1 := A - 8;
      for K := K0 to K1 do
        begin
          OutSum := OutSum + GColSlab[S][K];
          Inc(Cnt);
        end;
      K0 := B + 8;
      K1 := B + 96;
      if K1 > N - 1 then
          K1 := N - 1;
      for K := K0 to K1 do
        begin
          OutSum := OutSum + GColSlab[S][K];
          Inc(Cnt);
        end;
      if Cnt = 0 then
          Continue;
      MOut := OutSum / (Cnt * (R1 - R0 + 1));
      if Sign * (InSum - MOut) * (1 / 255) >= 0.5 * DevFull then
          Inc(Hits);
    end;
  Result := Hits >= 3;
end;

procedure FindStreaks(const Prof: PDouble; const N: Integer; const Scale: Double;
  const Rad: Integer; const AbsThr: Double; const Axis: Integer);
var
  I, Lo, Hi, Cnt, Run0, Bin, K: Integer;
  A, B, Q: Integer;
  Sum, Inv, Med, Thr, Dev, MaxDev: Double;
  Pk: Double;
  S: TFastStreak;
  Hh: array[0..511] of Integer;
  Runs: array of Integer;
begin
  if N < 2 * Rad + 3 then
      Exit;
  if (Length(GProf) <> N) or (Length(GProfBase) <> N) or (Length(GProfDev) <> N) then
    begin
      SetLength(GProf, N);
      SetLength(GProfBase, N);
      SetLength(GProfDev, N);
    end;

  for I := 0 to N - 1 do
      GProf[I] := Prof[I] * Scale;

  { baseline: the same sliding window, one dimensional }
  Inv := 1 / (2 * Rad + 1);
  Sum := 0;
  for I := 0 to Rad do
      Sum := Sum + GProf[I];
  for I := 0 to Rad - 1 do
    begin
      GProfBase[I] := Sum / (I + Rad + 1);
      Sum := Sum + GProf[I + Rad + 1];
    end;
  for I := Rad to N - 2 - Rad do
    begin
      GProfBase[I] := Sum * Inv;
      Sum := Sum + GProf[I + Rad + 1] - GProf[I - Rad];
    end;
  Run0 := N - 1 - Rad;
  Lo := Run0 - Rad;
  if Lo < 0 then
      Lo := 0;
  Sum := 0;
  for K := Lo to N - 1 do
      Sum := Sum + GProf[K];
  for I := Run0 to N - 1 do
    begin
      GProfBase[I] := Sum / (N - (I - Rad));
      Sum := Sum - GProf[I - Rad];
    end;

  { the profile's own noise, by median, so a cloth with a wandering profile
    raises its own floor instead of drowning the threshold }
  FillChar(Hh, SizeOf(Hh), 0);
  MaxDev := 0;
  for I := 0 to N - 1 do
    begin
      Dev := GProf[I] - GProfBase[I];
      if Dev < 0 then
          Dev := -Dev;
      GProfDev[I] := Dev;
      if Dev > MaxDev then
          MaxDev := Dev;
      Bin := Trunc(Dev * (511 / 0.25));
      if Bin < 0 then
          Bin := 0;
      if Bin > 511 then
          Bin := 511;
      Inc(Hh[Bin]);
    end;

  { keep this axis' deviation profile: the second axis overwrites GProfDev, and
    a page wants to draw both }
  if Axis = 0 then
      GProfCol := Copy(GProfDev)
  else
      GProfRow := Copy(GProfDev);

  Sum := 0;
  Med := 0;
  for Bin := 0 to 511 do
    begin
      Sum := Sum + Hh[Bin];
      if Sum >= N div 2 then
        begin
          Med := Bin * (0.25 / 511);
          Break;
        end;
    end;

  Thr := AbsThr;
  if Thr < Med * 8 then
      Thr := Med * 8;

  if Axis = 0 then
      FastThrCol := Thr
  else
      FastThrRow := Thr;

  { runs of columns (or rows) over the floor; a single column is a yarn, not a
    streak, so a run needs two and a gap of one does not split it }
  I := 0;
  while I < N do
    begin
      if GProfDev[I] > Thr then
        begin
          Run0 := I;
          while (I < N) and (GProfDev[I] > Thr) do
              Inc(I);
          A := Run0;
          B := I - 1;
          Pk := 0.0;
          for Q := A to B do
              if GProfDev[Q] > Pk then
                  Pk := GProfDev[Q];

          { a line runs the length of the band; a hole leaves a shoulder that
            lives in one quarter of it.  This is the test that separates them,
            and it is why a thirty pixel hole no longer reports four streaks
            beside itself.  Only the column axis has the slabs; the row profile
            has not needed them yet. }
          if (Axis = 0) and not Persists(A, B, N, GLastH, GProfDev[A]) then
            begin
              Inc(I);
              Continue;
            end;

          S.Axis := Axis;
          S.A := A;
          S.B := B;
          S.Peak := Pk / Thr;
          S.Width := B - A + 1;
          SetLength(FastStreaks, Length(FastStreaks) + 1);
          FastStreaks[High(FastStreaks)] := S;
        end
      else
          Inc(I);
    end;
end;


function HistPct(const H: array of Integer; const N: Integer;
  const Frac: Double): Double;var
  I: Integer;
  Acc: Int64;
  Need: Int64;
begin
  Need := Round(N * Frac);
  Acc := 0;
  Result := 0;
  for I := 0 to High(H) do
    begin
      Acc := Acc + H[I];
      if Acc >= Need then
        begin
          Result := I / (High(H) + 1);
          Exit;
        end;
    end;
  Result := 1;
end;

procedure EnsurePlanes(const N: Integer);
begin
  if Length(GLuma) <> N then
    begin
      SetLength(GLuma, N);
      SetLength(GBox8, N);
      SetLength(GBox32, N);
      SetLength(GTmp, N);
    end;
end;

{ one separable box mean: a sliding window along the row, then a sliding window
  of column sums.  Two arithmetic ops per pixel per axis, no prefix array, and
  the border is handled by dividing by the real count rather than by clamping a
  sample, so a defect at the edge is not shrunk into nothing.

  The window divide is hoisted: in the middle of a row the count is constant, so
  it becomes one multiply by a reciprocal computed once per row.  A divide per
  pixel is the difference between 120 and 60 ns here, measured. }
{ the same two passes, split for the cores.  Nothing about the arithmetic
  changes: a horizontal window sum is a per row scan with no cross row state, and
  a vertical window sum is a per column scan with no cross column state, so the
  split is exact and the planes come out bit for bit the same.  That is the
  difference between this and splitting the *band*: a band split has to carry a
  halo and every statistic that spans the band has to be recomputed per strip. }

{ one separable box mean on the compact planes.

  Horizontal: sliding window sum along the row; the result is the window mean in
  1/256 of a grey level, so a word holds it.  The source is either the byte luma
  (first radius) or the word mean of the finer radius (second radius), so there
  are two horizontal passes rather than one with a branch in the inner loop.

  Vertical: sliding window of column sums, Int32 accumulators (a column window is
  at most 1025 entries of at most 255 * 256).

  The border divides by the real count rather than clamping a sample, so a defect
  at the edge is not shrunk into nothing, and the window divide is hoisted: in the
  middle of a row the count is constant, so it becomes one multiply. }

procedure BoxMeanH8(const Src: PByte; const Dst: PWord; const W, H, Rad: Integer);
{$IFDEF FPC}
  procedure BandBoxMeanH8(P: Integer);
    var
      X, Y, K, Lo, X0, Row, Y1, D, Cnt: Integer;
      Sum: Int32;
      Inv: Double;
    begin
      Y1 := GBandLo[P + 1] - 1;
      D := 2 * Rad + 1;
      { the row window count only changes in the two border ramps, so one multiply
        by the reciprocal covers the middle of the row.  Measured against a 64 bit
        integer reciprocal multiply this float form wins on this CPU: the FPU does
        int to extended to int in the pipeline, while the integer form needs two
        32 bit multiplies per pixel. }
      Inv := 256 / D;
      for Y := GBandLo[P] to Y1 do
        begin
          Row := Y * W;
          Sum := 0;
          for X := 0 to Rad do
              Sum := Sum + Src[Row + X];
          for X := 0 to Rad - 1 do
            begin
              Dst[Row + X] := Round(Sum * 256 / (X + Rad + 1));
              Sum := Sum + Src[Row + X + Rad + 1];
            end;
          for X := Rad to W - 2 - Rad do
            begin
              Dst[Row + X] := Round(Sum * Inv);
              Sum := Sum + Src[Row + X + Rad + 1] - Src[Row + X - Rad];
            end;
          X0 := W - 1 - Rad;
          Lo := X0 - Rad;
          if Lo < 0 then
              Lo := 0;
          Sum := 0;
          for K := Lo to W - 1 do
              Sum := Sum + Src[Row + K];
          for X := X0 to W - 1 do
            begin
              Cnt := W - (X - Rad);
              Dst[Row + X] := Round(Sum * 256 / Cnt);
              Sum := Sum - Src[Row + X - Rad];
            end;
        end;
  end;
{$ENDIF}
begin
{$IFDEF FPC}
  FastRunBands(H, 1, 28, BandBoxMeanH8);
{$ELSE}
  FastRunBands(H, 1, 28,
    procedure(P: Integer)
    var
      X, Y, K, Lo, X0, Row, Y1, D, Cnt: Integer;
      Sum: Int32;
      Inv: Double;
    begin
      Y1 := GBandLo[P + 1] - 1;
      D := 2 * Rad + 1;
      { the row window count only changes in the two border ramps, so one multiply
        by the reciprocal covers the middle of the row.  Measured against a 64 bit
        integer reciprocal multiply this float form wins on this CPU: the FPU does
        int to extended to int in the pipeline, while the integer form needs two
        32 bit multiplies per pixel. }
      Inv := 256 / D;
      for Y := GBandLo[P] to Y1 do
        begin
          Row := Y * W;
          Sum := 0;
          for X := 0 to Rad do
              Sum := Sum + Src[Row + X];
          for X := 0 to Rad - 1 do
            begin
              Dst[Row + X] := Round(Sum * 256 / (X + Rad + 1));
              Sum := Sum + Src[Row + X + Rad + 1];
            end;
          for X := Rad to W - 2 - Rad do
            begin
              Dst[Row + X] := Round(Sum * Inv);
              Sum := Sum + Src[Row + X + Rad + 1] - Src[Row + X - Rad];
            end;
          X0 := W - 1 - Rad;
          Lo := X0 - Rad;
          if Lo < 0 then
              Lo := 0;
          Sum := 0;
          for K := Lo to W - 1 do
              Sum := Sum + Src[Row + K];
          for X := X0 to W - 1 do
            begin
              Cnt := W - (X - Rad);
              Dst[Row + X] := Round(Sum * 256 / Cnt);
              Sum := Sum - Src[Row + X - Rad];
            end;
        end;
    end);
{$ENDIF}
end;

procedure BoxMeanH16(const Src: PWord; const Dst: PWord; const W, H, Rad: Integer);
{$IFDEF FPC}
  procedure BandBoxMeanH16(P: Integer);
    var
      X, Y, K, Lo, X0, Row, Y1, D, Cnt: Integer;
      Sum: Int32;
      Inv: Double;
    begin
      Y1 := GBandLo[P + 1] - 1;
      D := 2 * Rad + 1;
      Inv := 1 / D;
      for Y := GBandLo[P] to Y1 do
        begin
          Row := Y * W;
          Sum := 0;
          for X := 0 to Rad do
              Sum := Sum + Src[Row + X];
          for X := 0 to Rad - 1 do
            begin
              Dst[Row + X] := Round(Sum / (X + Rad + 1));
              Sum := Sum + Src[Row + X + Rad + 1];
            end;
          for X := Rad to W - 2 - Rad do
            begin
              Dst[Row + X] := Round(Sum * Inv);
              Sum := Sum + Src[Row + X + Rad + 1] - Src[Row + X - Rad];
            end;
          X0 := W - 1 - Rad;
          Lo := X0 - Rad;
          if Lo < 0 then
              Lo := 0;
          Sum := 0;
          for K := Lo to W - 1 do
              Sum := Sum + Src[Row + K];
          for X := X0 to W - 1 do
            begin
              Cnt := W - (X - Rad);
              Dst[Row + X] := Round(Sum / Cnt);
              Sum := Sum - Src[Row + X - Rad];
            end;
        end;
  end;
{$ENDIF}
begin
{$IFDEF FPC}
  FastRunBands(H, 1, 28, BandBoxMeanH16);
{$ELSE}
  FastRunBands(H, 1, 28,
    procedure(P: Integer)
    var
      X, Y, K, Lo, X0, Row, Y1, D, Cnt: Integer;
      Sum: Int32;
      Inv: Double;
    begin
      Y1 := GBandLo[P + 1] - 1;
      D := 2 * Rad + 1;
      Inv := 1 / D;
      for Y := GBandLo[P] to Y1 do
        begin
          Row := Y * W;
          Sum := 0;
          for X := 0 to Rad do
              Sum := Sum + Src[Row + X];
          for X := 0 to Rad - 1 do
            begin
              Dst[Row + X] := Round(Sum / (X + Rad + 1));
              Sum := Sum + Src[Row + X + Rad + 1];
            end;
          for X := Rad to W - 2 - Rad do
            begin
              Dst[Row + X] := Round(Sum * Inv);
              Sum := Sum + Src[Row + X + Rad + 1] - Src[Row + X - Rad];
            end;
          X0 := W - 1 - Rad;
          Lo := X0 - Rad;
          if Lo < 0 then
              Lo := 0;
          Sum := 0;
          for K := Lo to W - 1 do
              Sum := Sum + Src[Row + K];
          for X := X0 to W - 1 do
            begin
              Cnt := W - (X - Rad);
              Dst[Row + X] := Round(Sum / Cnt);
              Sum := Sum - Src[Row + X - Rad];
            end;
        end;
    end);
{$ENDIF}
end;

{ the vertical box mean.  Two versions, one arithmetic: the ring one reads each
  source row once, the direct one read it twice, and FASTRING picks between them
  so the pair can be measured on the same machine in the same minute - the noise
  on this host is twenty percent and that is more than the difference.

  The first version slid a column sum straight over the source plane, so every
  row was read twice - once when it entered the window below, once when it left
  it above - and a pass that is a word in and a word out moved six bytes a pixel
  and sat on the bus instead of on the arithmetic.  A ring holding the 2*Rad+1
  rows of the window turns the row that leaves into a hit in the band's own
  slice of L2: four bytes a pixel off DRAM.  The sum and the rounding are
  untouched, so the plane is bit for bit what it was.

  The slot that leaves and the slot that enters are the same one - they differ by
  exactly 2*Rad+1 - so the drop always runs before the fill. }
procedure BoxMeanV16Ring(const Tmp, Dst: PWord; const W, H, Rad: Integer);
{$IFDEF FPC}
  procedure BandBoxMeanV16Ring(P: Integer);
    var
      X, Y, Lo, Hi, Cnt, X0, X1, BW, Rings, Slot: Integer;
      Inv: Double;
      Col: TArray<Int32>;
      Ring: TArray<Word>;
    begin
      X0 := GBandLo[P];
      X1 := GBandLo[P + 1] - 1;
      if X1 < X0 then
          Exit;
      BW := X1 - X0 + 1;
      Rings := 2 * Rad + 1;
      SetLength(Col, BW);
      SetLength(Ring, Rings * BW);
      for X := 0 to BW - 1 do
          Col[X] := 0;
      Hi := Rad;
      if Hi > H - 1 then
          Hi := H - 1;
      for Y := 0 to Hi do
        begin
          Slot := (Y mod Rings) * BW;
          for X := 0 to BW - 1 do
            begin
              Ring[Slot + X] := Tmp[Y * W + X0 + X];
              Col[X] := Col[X] + Ring[Slot + X];
            end;
        end;
      for Y := 0 to H - 1 do
        begin
          Lo := Y - Rad;
          if Lo < 0 then
              Lo := 0;
          Hi := Y + Rad;
          if Hi > H - 1 then
              Hi := H - 1;
          Cnt := Hi - Lo + 1;
          { the count is a function of the row, so the reciprocal is hoisted out of
            the column loop }
          Inv := 1 / Cnt;
          for X := 0 to BW - 1 do
              Dst[Y * W + X0 + X] := Round(Col[X] * Inv);
          if Y - Rad >= 0 then
            begin
              Slot := ((Y - Rad) mod Rings) * BW;
              for X := 0 to BW - 1 do
                  Col[X] := Col[X] - Ring[Slot + X];
            end;
          if Y + Rad + 1 <= H - 1 then
            begin
              Slot := ((Y + Rad + 1) mod Rings) * BW;
              for X := 0 to BW - 1 do
                begin
                  Ring[Slot + X] := Tmp[(Y + Rad + 1) * W + X0 + X];
                  Col[X] := Col[X] + Ring[Slot + X];
                end;
            end;
        end;
  end;
{$ENDIF}
begin
{$IFDEF FPC}
  FastRunBands(W, 1, 28, BandBoxMeanV16Ring);
{$ELSE}
  FastRunBands(W, 1, 28,
    procedure(P: Integer)
    var
      X, Y, Lo, Hi, Cnt, X0, X1, BW, Rings, Slot: Integer;
      Inv: Double;
      Col: TArray<Int32>;
      Ring: TArray<Word>;
    begin
      X0 := GBandLo[P];
      X1 := GBandLo[P + 1] - 1;
      if X1 < X0 then
          Exit;
      BW := X1 - X0 + 1;
      Rings := 2 * Rad + 1;
      SetLength(Col, BW);
      SetLength(Ring, Rings * BW);
      for X := 0 to BW - 1 do
          Col[X] := 0;
      Hi := Rad;
      if Hi > H - 1 then
          Hi := H - 1;
      for Y := 0 to Hi do
        begin
          Slot := (Y mod Rings) * BW;
          for X := 0 to BW - 1 do
            begin
              Ring[Slot + X] := Tmp[Y * W + X0 + X];
              Col[X] := Col[X] + Ring[Slot + X];
            end;
        end;
      for Y := 0 to H - 1 do
        begin
          Lo := Y - Rad;
          if Lo < 0 then
              Lo := 0;
          Hi := Y + Rad;
          if Hi > H - 1 then
              Hi := H - 1;
          Cnt := Hi - Lo + 1;
          { the count is a function of the row, so the reciprocal is hoisted out of
            the column loop }
          Inv := 1 / Cnt;
          for X := 0 to BW - 1 do
              Dst[Y * W + X0 + X] := Round(Col[X] * Inv);
          if Y - Rad >= 0 then
            begin
              Slot := ((Y - Rad) mod Rings) * BW;
              for X := 0 to BW - 1 do
                  Col[X] := Col[X] - Ring[Slot + X];
            end;
          if Y + Rad + 1 <= H - 1 then
            begin
              Slot := ((Y + Rad + 1) mod Rings) * BW;
              for X := 0 to BW - 1 do
                begin
                  Ring[Slot + X] := Tmp[(Y + Rad + 1) * W + X0 + X];
                  Col[X] := Col[X] + Ring[Slot + X];
                end;
            end;
        end;
    end);
{$ENDIF}
end;

{ the same window straight out of the plane: every row is read when it enters the
  window and again when it leaves, three bytes in and out per pixel instead of
  two.  Kept as the A/B partner of the ring. }
procedure BoxMeanV16Direct(const Tmp, Dst: PWord; const W, H, Rad: Integer);
{$IFDEF FPC}
  procedure BandBoxMeanV16Direct(P: Integer);
    var
      X, Y, Lo, Hi, Cnt, X0, X1: Integer;
      Inv: Double;
      Col: TArray<Int32>;
    begin
      X0 := GBandLo[P];
      X1 := GBandLo[P + 1] - 1;
      if X1 < X0 then
          Exit;
      SetLength(Col, X1 - X0 + 1);
      for X := X0 to X1 do
          Col[X - X0] := 0;
      Hi := Rad;
      if Hi > H - 1 then
          Hi := H - 1;
      for Y := 0 to Hi do
        for X := X0 to X1 do
            Col[X - X0] := Col[X - X0] + Tmp[Y * W + X];
      for Y := 0 to H - 1 do
        begin
          Lo := Y - Rad;
          if Lo < 0 then
              Lo := 0;
          Hi := Y + Rad;
          if Hi > H - 1 then
              Hi := H - 1;
          Cnt := Hi - Lo + 1;
          Inv := 1 / Cnt;
          for X := X0 to X1 do
              Dst[Y * W + X] := Round(Col[X - X0] * Inv);
          if Y + Rad + 1 <= H - 1 then
              for X := X0 to X1 do
                  Col[X - X0] := Col[X - X0] + Tmp[(Y + Rad + 1) * W + X];
          if Y - Rad >= 0 then
              for X := X0 to X1 do
                  Col[X - X0] := Col[X - X0] - Tmp[(Y - Rad) * W + X];
        end;
  end;
{$ENDIF}
begin
{$IFDEF FPC}
  FastRunBands(W, 1, 28, BandBoxMeanV16Direct);
{$ELSE}
  FastRunBands(W, 1, 28,
    procedure(P: Integer)
    var
      X, Y, Lo, Hi, Cnt, X0, X1: Integer;
      Inv: Double;
      Col: TArray<Int32>;
    begin
      X0 := GBandLo[P];
      X1 := GBandLo[P + 1] - 1;
      if X1 < X0 then
          Exit;
      SetLength(Col, X1 - X0 + 1);
      for X := X0 to X1 do
          Col[X - X0] := 0;
      Hi := Rad;
      if Hi > H - 1 then
          Hi := H - 1;
      for Y := 0 to Hi do
        for X := X0 to X1 do
            Col[X - X0] := Col[X - X0] + Tmp[Y * W + X];
      for Y := 0 to H - 1 do
        begin
          Lo := Y - Rad;
          if Lo < 0 then
              Lo := 0;
          Hi := Y + Rad;
          if Hi > H - 1 then
              Hi := H - 1;
          Cnt := Hi - Lo + 1;
          Inv := 1 / Cnt;
          for X := X0 to X1 do
              Dst[Y * W + X] := Round(Col[X - X0] * Inv);
          if Y + Rad + 1 <= H - 1 then
              for X := X0 to X1 do
                  Col[X - X0] := Col[X - X0] + Tmp[(Y + Rad + 1) * W + X];
          if Y - Rad >= 0 then
              for X := X0 to X1 do
                  Col[X - X0] := Col[X - X0] - Tmp[(Y - Rad) * W + X];
        end;
    end);
{$ENDIF}
end;

procedure BoxMeanV16(const Tmp, Dst: PWord; const W, H, Rad: Integer);
begin
  if FastVRing then
      BoxMeanV16Ring(Tmp, Dst, W, H, Rad)
  else
      BoxMeanV16Direct(Tmp, Dst, W, H, Rad);
end;

{ a window wider than the band, or a single row, keeps a serial path; everything
  the bench runs goes through the split one.  Kept for both source kinds.

  The vertical pass needs the horizontal plane intact, so it goes to a scratch
  row rather than reading Dst while writing it: the first version read and wrote
  Dst in place and every row after the first averaged a mix of horizontal and
  already converted values.  Never seen in the line, which is 8192 wide, but the
  small plane self check found it on the first run. }
procedure BoxMeanSeq8(const Src: PByte; const Dst: PWord; const W, H, Rad: Integer);
var
  X, Y, K, Cnt: Integer;
  Sum: Int64;
  Tmp: TArray<Word>;
begin
  SetLength(Tmp, W * H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        Sum := 0;
        Cnt := 0;
        for K := Max(0, X - Rad) to Min(W - 1, X + Rad) do
          begin
            Sum := Sum + Src[Y * W + K];
            Inc(Cnt);
          end;
        Tmp[Y * W + X] := Round(Sum * 256 / Cnt);
      end;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        Sum := 0;
        Cnt := 0;
        for K := Max(0, Y - Rad) to Min(H - 1, Y + Rad) do
          begin
            Sum := Sum + Tmp[K * W + X];
            Inc(Cnt);
          end;
        Dst[Y * W + X] := Round(Sum / Cnt);
      end;
end;

procedure BoxMeanSeq16(const Src: PWord; const Dst: PWord; const W, H, Rad: Integer);
var
  X, Y, K, Cnt: Integer;
  Sum: Int64;
  Tmp: TArray<Word>;
begin
  SetLength(Tmp, W * H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        Sum := 0;
        Cnt := 0;
        for K := Max(0, X - Rad) to Min(W - 1, X + Rad) do
          begin
            Sum := Sum + Src[Y * W + K];
            Inc(Cnt);
          end;
        Tmp[Y * W + X] := Round(Sum / Cnt);
      end;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        Sum := 0;
        Cnt := 0;
        for K := Max(0, Y - Rad) to Min(H - 1, Y + Rad) do
          begin
            Sum := Sum + Tmp[K * W + X];
            Inc(Cnt);
          end;
        Dst[Y * W + X] := Round(Sum / Cnt);
      end;
end;

{ both radii in one sweep over the rows.

  The four pass version moves the whole frame four times: fine horizontal (byte
  to word), fine vertical (word to word), coarse horizontal, coarse vertical.
  On a 1024 row frame that is about 130 MB of traffic for two planes worth 34 MB,
  and the two vertical passes - which walk columns - measured 9.8 and 9.1 ms of
  the 41 ms tier one, the largest single item in it.

  Here the rows are walked once.  Each radius keeps a ring of its horizontal pass
  (2*Rad+2 rows) so the vertical window is a running sum, the rows a band needs
  beyond its strip are recomputed rather than read from a plane another band may
  not have written yet, and a band only touches its own strip plus a halo of
  RadC + RadF pixels.

  The expressions are the ones the four pass version used - reciprocal multiply
  in the body, true divide on the border ramps, the same split at Rad and at
  W - 1 - Rad - so both planes come out bit for bit the same. }
procedure BoxMeansFused(const Src: PByte; const Dst8, Dst32: PWord;
  const W, H, RadF, RadC: Integer);
var
  Halo: Integer;
{$IFDEF FPC}
  procedure BandBoxMeansFused(P: Integer);
    var
      Xs, Xe, Xa, Xb, BW, BWc, X, Y, Cnt, Lo, Hi, NF, NC, R: Integer;
      Sum: Int32;
      Inv: Double;
      Row8: TArray<Word>;
      RingF, RingC: TArray<Word>;
      ColF, ColC: TArray<Int32>;

      { fine horizontal pass of one luma row into its ring slot }
      procedure FineRow(const Yr: Integer);
      var
        I, Lo, Hi, Cnt: Integer;
        Sm: Int32;
        Inv8: Double;
        Dst: PWord;
        SrcRow: PByte;
      begin
        Dst := @RingF[(Yr mod NF) * BW];
        SrcRow := PByte(@Src[Yr * W]);
        Inv8 := 256 / (2 * RadF + 1);
        Lo := Xa - RadF;
        if Lo < 0 then
            Lo := 0;
        Hi := Xa + RadF;
        if Hi > W - 1 then
            Hi := W - 1;
        Sm := 0;
        for I := Lo to Hi do
            Sm := Sm + SrcRow[I];
        for I := Xa to Xb do
          begin
            Lo := I - RadF;
            if Lo < 0 then
                Lo := 0;
            Hi := I + RadF;
            if Hi > W - 1 then
                Hi := W - 1;
            if (I >= RadF) and (I <= W - 2 - RadF) then
                Dst[I - Xa] := Round(Sm * Inv8)
            else
              begin
                Cnt := Hi - Lo + 1;
                Dst[I - Xa] := Round(Sm * 256 / Cnt);
              end;
            if Hi < W - 1 then
                Sm := Sm + SrcRow[Hi + 1];
            { the window's left edge stops being clamped at I = RadF, and the
              sample leaving it then is I - RadF itself - index zero included }
            if I >= RadF then
                Sm := Sm - SrcRow[Lo];
          end;
      end;

      { coarse horizontal pass of the box8 row just built, into its ring slot }
      procedure CoarseRow(const Yr: Integer);
      var
        I, Lo, Hi: Integer;
        Sm: Int32;
        Inv16: Double;
        Dst: PWord;
      begin
        Dst := @RingC[(Yr mod NC) * BWc];
        Inv16 := 1 / (2 * RadC + 1);
        Lo := Xs - RadC;
        if Lo < 0 then
            Lo := 0;
        Hi := Xs + RadC;
        if Hi > W - 1 then
            Hi := W - 1;
        Sm := 0;
        for I := Lo to Hi do
            Sm := Sm + Row8[I - Xa];
        for I := Xs to Xe do
          begin
            Lo := I - RadC;
            if Lo < 0 then
                Lo := 0;
            Hi := I + RadC;
            if Hi > W - 1 then
                Hi := W - 1;
            if (I >= RadC) and (I <= W - 2 - RadC) then
                Dst[I - Xs] := Round(Sm * Inv16)
            else
                Dst[I - Xs] := Round(Sm / (Hi - Lo + 1));
            if Hi < W - 1 then
                Sm := Sm + Row8[Hi + 1 - Xa];
            if I >= RadC then
                Sm := Sm - Row8[Lo - Xa];
          end;
      end;

    begin
      Xs := GBandLo[P];
      Xe := GBandLo[P + 1] - 1;
      if Xe < Xs then
          Exit;
      Xa := Xs - Halo;
      if Xa < 0 then
          Xa := 0;
      Xb := Xe + Halo;
      if Xb > W - 1 then
          Xb := W - 1;
      BW := Xb - Xa + 1;
      BWc := Xe - Xs + 1;
      NF := 2 * RadF + 2;
      NC := 2 * RadC + 2;
      SetLength(Row8, BW);
      SetLength(RingF, NF * BW);
      SetLength(RingC, NC * BWc);
      SetLength(ColF, BW);
      SetLength(ColC, BWc);
      FillChar(ColF[0], BW * SizeOf(Int32), 0);
      FillChar(ColC[0], BWc * SizeOf(Int32), 0);

      { the rows above the first window, so the running sum is whole when the
        first output row asks for it }
      for R := 0 to RadF - 1 do
        if R <= H - 1 then
          begin
            FineRow(R);
            for X := 0 to BW - 1 do
                ColF[X] := ColF[X] + RingF[(R mod NF) * BW + X];
          end;

      for Y := 0 to H - 1 do
        begin
          if Y + RadF <= H - 1 then
            begin
              FineRow(Y + RadF);
              for X := 0 to BW - 1 do
                  ColF[X] := ColF[X] + RingF[((Y + RadF) mod NF) * BW + X];
            end;
          if Y - RadF - 1 >= 0 then
              for X := 0 to BW - 1 do
                  ColF[X] := ColF[X] - RingF[((Y - RadF - 1) mod NF) * BW + X];

          { fine vertical: box8 for this row, over the strip only }
          Lo := Y - RadF;
          if Lo < 0 then
              Lo := 0;
          Hi := Y + RadF;
          if Hi > H - 1 then
              Hi := H - 1;
          Inv := 1 / (Hi - Lo + 1);
          for X := Xs to Xe do
              Row8[X - Xa] := Round(ColF[X - Xa] * Inv);
          for X := Xs to Xe do
              Dst8[Y * W + X] := Row8[X - Xa];
          { the halo columns are needed by the coarse pass below }
          if Xa < Xs then
              for X := Xa to Xs - 1 do
                  Row8[X - Xa] := Round(ColF[X - Xa] * Inv);
          if Xb > Xe then
              for X := Xe + 1 to Xb do
                  Row8[X - Xa] := Round(ColF[X - Xa] * Inv);

          CoarseRow(Y);
          for X := 0 to BWc - 1 do
              ColC[X] := ColC[X] + RingC[(Y mod NC) * BWc + X];
          if Y - 2 * RadC - 1 >= 0 then
              for X := 0 to BWc - 1 do
                  ColC[X] := ColC[X] - RingC[((Y - 2 * RadC - 1) mod NC) * BWc + X];

          if Y >= RadC then
            begin
              Lo := Y - 2 * RadC;
              if Lo < 0 then
                  Lo := 0;
              Inv := 1 / (Y - Lo + 1);
              for X := Xs to Xe do
                  Dst32[(Y - RadC) * W + X] := Round(ColC[X - Xs] * Inv);
            end;
        end;

      { the last RadC rows have no new coarse row entering their window, and the
        running sum still holds the row that has just left it, so drop one per
        row here as well }
      for Y := H - RadC to H - 1 do
        begin
          if Y < 0 then
              Continue;
          Lo := Y - RadC;
          if Lo < 0 then
              Lo := 0;
          if Lo - 1 >= 0 then
              for X := 0 to BWc - 1 do
                  ColC[X] := ColC[X] - RingC[((Lo - 1) mod NC) * BWc + X];
          Inv := 1 / (H - Lo);
          for X := Xs to Xe do
              Dst32[Y * W + X] := Round(ColC[X - Xs] * Inv);
        end;
  end;
{$ENDIF}
begin
  Halo := RadC + RadF + 2;
{$IFDEF FPC}
  FastRunBands(W, 1, 64, BandBoxMeansFused);
{$ELSE}
  FastRunBands(W, 1, 64,
    procedure(P: Integer)
    var
      Xs, Xe, Xa, Xb, BW, BWc, X, Y, Cnt, Lo, Hi, NF, NC, R: Integer;
      Sum: Int32;
      Inv: Double;
      Row8: TArray<Word>;
      RingF, RingC: TArray<Word>;
      ColF, ColC: TArray<Int32>;

      { fine horizontal pass of one luma row into its ring slot }
      procedure FineRow(const Yr: Integer);
      var
        I, Lo, Hi, Cnt: Integer;
        Sm: Int32;
        Inv8: Double;
        Dst: PWord;
        SrcRow: PByte;
      begin
        Dst := @RingF[(Yr mod NF) * BW];
        SrcRow := PByte(@Src[Yr * W]);
        Inv8 := 256 / (2 * RadF + 1);
        Lo := Xa - RadF;
        if Lo < 0 then
            Lo := 0;
        Hi := Xa + RadF;
        if Hi > W - 1 then
            Hi := W - 1;
        Sm := 0;
        for I := Lo to Hi do
            Sm := Sm + SrcRow[I];
        for I := Xa to Xb do
          begin
            Lo := I - RadF;
            if Lo < 0 then
                Lo := 0;
            Hi := I + RadF;
            if Hi > W - 1 then
                Hi := W - 1;
            if (I >= RadF) and (I <= W - 2 - RadF) then
                Dst[I - Xa] := Round(Sm * Inv8)
            else
              begin
                Cnt := Hi - Lo + 1;
                Dst[I - Xa] := Round(Sm * 256 / Cnt);
              end;
            if Hi < W - 1 then
                Sm := Sm + SrcRow[Hi + 1];
            { the window's left edge stops being clamped at I = RadF, and the
              sample leaving it then is I - RadF itself - index zero included }
            if I >= RadF then
                Sm := Sm - SrcRow[Lo];
          end;
      end;

      { coarse horizontal pass of the box8 row just built, into its ring slot }
      procedure CoarseRow(const Yr: Integer);
      var
        I, Lo, Hi: Integer;
        Sm: Int32;
        Inv16: Double;
        Dst: PWord;
      begin
        Dst := @RingC[(Yr mod NC) * BWc];
        Inv16 := 1 / (2 * RadC + 1);
        Lo := Xs - RadC;
        if Lo < 0 then
            Lo := 0;
        Hi := Xs + RadC;
        if Hi > W - 1 then
            Hi := W - 1;
        Sm := 0;
        for I := Lo to Hi do
            Sm := Sm + Row8[I - Xa];
        for I := Xs to Xe do
          begin
            Lo := I - RadC;
            if Lo < 0 then
                Lo := 0;
            Hi := I + RadC;
            if Hi > W - 1 then
                Hi := W - 1;
            if (I >= RadC) and (I <= W - 2 - RadC) then
                Dst[I - Xs] := Round(Sm * Inv16)
            else
                Dst[I - Xs] := Round(Sm / (Hi - Lo + 1));
            if Hi < W - 1 then
                Sm := Sm + Row8[Hi + 1 - Xa];
            if I >= RadC then
                Sm := Sm - Row8[Lo - Xa];
          end;
      end;

    begin
      Xs := GBandLo[P];
      Xe := GBandLo[P + 1] - 1;
      if Xe < Xs then
          Exit;
      Xa := Xs - Halo;
      if Xa < 0 then
          Xa := 0;
      Xb := Xe + Halo;
      if Xb > W - 1 then
          Xb := W - 1;
      BW := Xb - Xa + 1;
      BWc := Xe - Xs + 1;
      NF := 2 * RadF + 2;
      NC := 2 * RadC + 2;
      SetLength(Row8, BW);
      SetLength(RingF, NF * BW);
      SetLength(RingC, NC * BWc);
      SetLength(ColF, BW);
      SetLength(ColC, BWc);
      FillChar(ColF[0], BW * SizeOf(Int32), 0);
      FillChar(ColC[0], BWc * SizeOf(Int32), 0);

      { the rows above the first window, so the running sum is whole when the
        first output row asks for it }
      for R := 0 to RadF - 1 do
        if R <= H - 1 then
          begin
            FineRow(R);
            for X := 0 to BW - 1 do
                ColF[X] := ColF[X] + RingF[(R mod NF) * BW + X];
          end;

      for Y := 0 to H - 1 do
        begin
          if Y + RadF <= H - 1 then
            begin
              FineRow(Y + RadF);
              for X := 0 to BW - 1 do
                  ColF[X] := ColF[X] + RingF[((Y + RadF) mod NF) * BW + X];
            end;
          if Y - RadF - 1 >= 0 then
              for X := 0 to BW - 1 do
                  ColF[X] := ColF[X] - RingF[((Y - RadF - 1) mod NF) * BW + X];

          { fine vertical: box8 for this row, over the strip only }
          Lo := Y - RadF;
          if Lo < 0 then
              Lo := 0;
          Hi := Y + RadF;
          if Hi > H - 1 then
              Hi := H - 1;
          Inv := 1 / (Hi - Lo + 1);
          for X := Xs to Xe do
              Row8[X - Xa] := Round(ColF[X - Xa] * Inv);
          for X := Xs to Xe do
              Dst8[Y * W + X] := Row8[X - Xa];
          { the halo columns are needed by the coarse pass below }
          if Xa < Xs then
              for X := Xa to Xs - 1 do
                  Row8[X - Xa] := Round(ColF[X - Xa] * Inv);
          if Xb > Xe then
              for X := Xe + 1 to Xb do
                  Row8[X - Xa] := Round(ColF[X - Xa] * Inv);

          CoarseRow(Y);
          for X := 0 to BWc - 1 do
              ColC[X] := ColC[X] + RingC[(Y mod NC) * BWc + X];
          if Y - 2 * RadC - 1 >= 0 then
              for X := 0 to BWc - 1 do
                  ColC[X] := ColC[X] - RingC[((Y - 2 * RadC - 1) mod NC) * BWc + X];

          if Y >= RadC then
            begin
              Lo := Y - 2 * RadC;
              if Lo < 0 then
                  Lo := 0;
              Inv := 1 / (Y - Lo + 1);
              for X := Xs to Xe do
                  Dst32[(Y - RadC) * W + X] := Round(ColC[X - Xs] * Inv);
            end;
        end;

      { the last RadC rows have no new coarse row entering their window, and the
        running sum still holds the row that has just left it, so drop one per
        row here as well }
      for Y := H - RadC to H - 1 do
        begin
          if Y < 0 then
              Continue;
          Lo := Y - RadC;
          if Lo < 0 then
              Lo := 0;
          if Lo - 1 >= 0 then
              for X := 0 to BWc - 1 do
                  ColC[X] := ColC[X] - RingC[((Lo - 1) mod NC) * BWc + X];
          Inv := 1 / (H - Lo);
          for X := Xs to Xe do
              Dst32[Y * W + X] := Round(ColC[X - Xs] * Inv);
        end;
    end);
{$ENDIF}
end;

{ the two entries the detector uses: from luma for the fine radius, from the fine
  mean for the coarse one }
procedure BoxMeanFrom8(const Src: PByte; const Dst, Tmp: PWord;
  const W, H, Rad: Integer);
var
  Ta, Tb: Double;
begin
  if (W <= 2 * Rad + 1) or (H <= 1) then
      BoxMeanSeq8(Src, Dst, W, H, Rad)
  else
    begin
      Ta := FastNowMs;
      BoxMeanH8(Src, Tmp, W, H, Rad);
      Tb := FastNowMs;
      BoxMeanV16(Tmp, Dst, W, H, Rad);
      FastMsH8 := Tb - Ta;
      FastMsV8 := FastNowMs - Tb;
    end;
end;

procedure BoxMeanFrom16(const Src: PWord; const Dst, Tmp: PWord;
  const W, H, Rad: Integer);
var
  Ta, Tb: Double;
begin
  if (W <= 2 * Rad + 1) or (H <= 1) then
      BoxMeanSeq16(Src, Dst, W, H, Rad)
  else
    begin
      Ta := FastNowMs;
      BoxMeanH16(Src, Tmp, W, H, Rad);
      Tb := FastNowMs;
      BoxMeanV16(Tmp, Dst, W, H, Rad);
      FastMsH32 := Tb - Ta;
      FastMsV32 := FastNowMs - Tb;
    end;
end;

function FastFuseSelfTest(const W, H: Integer; out Bad: Integer;
  out WhereS: string): Boolean;
var
  Src: TArray<Byte>;
  P8a, P32a, P8b, P32b, Tmp, N8, N32: TArray<Word>;
  X, Y, I, N: Integer;
  Sm: Int64;
  Cnt2, Yy, Xx, Shown8, Shown32, Mn, Mx: Integer;
  D8a, D8b, D32a, D32b, N8a, N8b, D: Integer;
  S: string;
begin
  N := W * H;
  SetLength(Src, N);
  SetLength(P8a, N);
  SetLength(P32a, N);
  SetLength(P8b, N);
  SetLength(P32b, N);
  SetLength(Tmp, N);
  { a plane with fine detail and broad shading at once, so the two paths cannot
    agree by both being flat }
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
        Src[Y * W + X] := Byte((X * 7 + Y * 13 + ((X * Y) mod 251) +
          (X div 37) * 11 + (Y div 29) * 5) and 255);

  BoxMeanFrom8(@Src[0], @P8a[0], @Tmp[0], W, H, FastFineRad);
  BoxMeanFrom16(@P8a[0], @P32a[0], @Tmp[0], W, H, FastCoarseRad);
  BoxMeansFused(@Src[0], @P8b[0], @P32b[0], W, H, FastFineRad, FastCoarseRad);

  { the ground truth for a small plane: one plain sum over the clamped window
    divided by its real count.  Slow, but it is what both fast paths claim to
    compute, and the only way to say which of them is the one that is wrong. }
  N8 := nil;
  N32 := nil;
  if Int64(W) * H <= 200000 then
    begin
      SetLength(N8, N);
      SetLength(N32, N);
      for Y := 0 to H - 1 do
        for X := 0 to W - 1 do
          begin
            Sm := 0;
            Cnt2 := 0;
            for Yy := Max(0, Y - FastFineRad) to Min(H - 1, Y + FastFineRad) do
              for Xx := Max(0, X - FastFineRad) to Min(W - 1, X + FastFineRad) do
                begin
                  Sm := Sm + Src[Yy * W + Xx];
                  Inc(Cnt2);
                end;
            N8[Y * W + X] := Round(Sm * 256 / Cnt2);
          end;
      for Y := 0 to H - 1 do
        for X := 0 to W - 1 do
          begin
            Sm := 0;
            Cnt2 := 0;
            for Yy := Max(0, Y - FastCoarseRad) to Min(H - 1, Y + FastCoarseRad) do
              for Xx := Max(0, X - FastCoarseRad) to Min(W - 1, X + FastCoarseRad) do
                begin
                  Sm := Sm + N8[Yy * W + Xx];
                  Inc(Cnt2);
                end;
            N32[Y * W + X] := Round(Sm / Cnt2);
          end;
    end;

  Bad := 0;
  S := '';
  Shown8 := 0;
  Shown32 := 0;
  for I := 0 to N - 1 do
    begin
      if P8a[I] <> P8b[I] then
        begin
          Inc(Bad);
          if Shown8 < 6 then
            begin
              Inc(Shown8);
              S := S + Format(' box8(%d,%d) %d/%d',
                [I mod W, I div W, P8a[I], P8b[I]]);
            end;
        end;
      if P32a[I] <> P32b[I] then
        begin
          Inc(Bad);
          if Shown32 < 3 then
            begin
              Inc(Shown32);
              S := S + Format(' box32(%d,%d) %d/%d',
                [I mod W, I div W, P32a[I], P32b[I]]);
            end;
        end;
    end;

  { box8 by row: how many columns and which, for the first rows }
  S := S + ' b8rows:';
  for Y := 0 to Min(H, 20) - 1 do
    begin
      Cnt2 := 0;
      Mn := W;
      Mx := -1;
      for X := 0 to W - 1 do
        if P8a[Y * W + X] <> P8b[Y * W + X] then
          begin
            Inc(Cnt2);
            if X < Mn then
                Mn := X;
            Mx := X;
          end;
      S := S + Format(' %d:%d[%d..%d]', [Y, Cnt2, Mn, Mx]);
    end;

  if N8 <> nil then
    begin
      D8a := 0;      D8b := 0;
      D32a := 0;
      D32b := 0;
      N8a := 0;
      N8b := 0;
      for I := 0 to N - 1 do
        begin
          D := Abs(Integer(P8a[I]) - Integer(N8[I]));
          if D > D8a then
            begin
              D8a := D;
              if D > 1 then
                  S := S + Format(' b8 first big (%d,%d) ref %d plain %d',
                    [I mod W, I div W, P8a[I], N8[I]]);
            end;
          if D > 1 then
              Inc(N8a);
          D := Abs(Integer(P8b[I]) - Integer(N8[I]));
          if D > D8b then
              D8b := D;
          if D > 1 then
              Inc(N8b);
          D := Abs(Integer(P32a[I]) - Integer(N32[I]));
          if D > D32a then
            begin
              D32a := D;
              if D > 1 then
                  S := S + Format(' b32 first big (%d,%d) ref %d plain %d',
                    [I mod W, I div W, P32a[I], N32[I]]);
            end;
          D := Abs(Integer(P32b[I]) - Integer(N32[I]));
          if D > D32b then
              D32b := D;
        end;
      S := S + Format(' | vs plain sum: box8 ref %d (%d px) swept %d (%d px);' +
        ' box32 ref %d swept %d',
        [D8a, N8a, D8b, N8b, D32a, D32b]);
    end;
  WhereS := Trim(S);
  Result := Bad = 0;
end;

function FastAnalyze(const R: TMRaster; out Cands: TArray<TFastCand>;
  out Ms: Double): Integer;
var
  W, H, N, X, Y, I, CW, CH, CX, CY, Idx: Integer;
  T0, T1, T1b, T1c, T2, T3: Double;
  Need, Acc, Bin: Int64;
  Pct, P50, P999: Double;
  P50F, P50C, P999F, P999C: Double;
  MaxS: Single;
  InvF, InvC: Single;
  Bp: PSingle;
  ColP: PInteger;
  RowB: PByte;
  Inv255: Single;
  RS: Int64;
  B: Byte;
  Sl: Integer;
  { grouping }
  Queue: TArray<Integer>;
  Head, Tail, C, NX, NY, NL, K, Cnt: Integer;
  { banded passes: histogram per thread, hot count per thread }
  BandY: TArray<Integer>;
  HF, HC: array of TArray<Integer>;
  GHot: TArray<Integer>;
  RowPtr: TArray<PByte>;
  HCS: array of TArray<Int32>;
  T: Integer;
  TP: Double;
  DX, DY, MX, MY, MI: Integer;
  Rec: TFastCand;
  HS, NS: Integer;
  X0, Y0, X1, Y1: Integer;
  Peak: Single;
  Hot: Integer;
{$IFDEF FPC}
  procedure BandAnalysisLuma(T: Integer);
    var
      X, Y, SL, Base: Integer;
      B: Byte;      RS: Int64;
      RowB: PByte;
      Bp: PByte;
      CS: PInteger;
    begin
      if BandY[T] >= BandY[T + 1] then
          Exit;
      for Y := BandY[T] to BandY[T + 1] - 1 do
        begin
          SL := Y * 4 div H;
          Base := SL * W;
          RowB := RowPtr[Y];
          Bp := @GLuma[Y * W];
          CS := @HCS[T][0];          RS := 0;
          for X := 0 to W - 1 do
            begin
              { TRColor is $AARRGGBB, so in memory the bytes run B,G,R,A: red
                sits at offset 2.  Reading offset 0 gave the blue plane, which
                looked right on a white photograph and lost every red-only
                plant. }
              B := RowB[X * SizeOf(TRColor) + 2];
              Bp[X] := B;
              CS[Base + X] := CS[Base + X] + B;
              Inc(RS, B);
            end;
          GRowI[Y] := RS;
        end;
  end;
  procedure BandAnalysisHist(T: Integer);
    var
      X, Y, P, B: Integer;
      D1, D2: Int32;
    begin
      if BandY[T] >= BandY[T + 1] then
          Exit;
      FillChar(HF[T][0], 4096 * SizeOf(Integer), 0);
      FillChar(HC[T][0], 4096 * SizeOf(Integer), 0);
      Y := BandY[T];
      while Y < BandY[T + 1] do
        begin
          P := Y * W;
          X := 0;
          while X < W do
            begin
              { the deviations stay in whole 1/65280 units and the bin is an exact
                integer quotient, so no float rounding can move a sample over a bin
                edge; the percentile the floor is read from lands where it did on
                the four plane version }
              D1 := Abs(GLuma[P] * 256 - Integer(GBox8[P]));
              D2 := Abs(Integer(GBox8[P]) - Integer(GBox32[P]));
              B := D1 * 4095 div 65280;
              if B > 4095 then
                  B := 4095;
              Inc(HF[T][B]);
              B := D2 * 4095 div 65280;
              if B > 4095 then
                  B := 4095;
              Inc(HC[T][B]);
              Inc(P, HS);
              Inc(X, HS);
            end;
          Inc(Y, HS);
        end;
  end;
  procedure BandAnalysisScan(T: Integer);
    var
      X, Y, P, CX, CY, Idx, H0: Integer;
      D1, D2: Int32;
      S, S1, S2: Single;
    begin
      H0 := 0;
      if BandY[T] >= BandY[T + 1] then
        begin
          GHot[T] := 0;
          Exit;
        end;
      for Y := BandY[T] to BandY[T + 1] - 1 do
        begin
          CY := Y div FastCell;
          P := Y * W;
          for X := 0 to W - 1 do
            begin
              D1 := Abs(GLuma[P] * 256 - Integer(GBox8[P]));
              D2 := Abs(Integer(GBox8[P]) - Integer(GBox32[P]));
              { a pixel is hot when either radius clears its own level: the score
                being max(D1/levelF, D2/levelC) above one is the same statement in
                whole units, and it costs two compares instead of two multiplies }
              if (D1 >= GThrFI) or (D2 >= GThrCI) then
                begin
                  Inc(H0);
                  CX := X div FastCell;
                  Idx := CY * CW + CX;
                  Inc(GCellCnt[Idx]);
                  S1 := D1 / GThrFI;
                  S2 := D2 / GThrCI;
                  if S2 > S1 then
                      S := S2
                  else
                      S := S1;
                  if S > GCellMax[Idx] then
                      GCellMax[Idx] := S;
                end;
              Inc(P);
            end;
        end;
      GHot[T] := H0;
  end;
{$ENDIF}
begin
  Cands := nil;
  FastHotPx := 0;
  FastCellHot := 0;
  W := R.Width;
  H := R.Height;
  N := W * H;
  GLastW := W;
  GLastH := H;

  T0 := FastNowMs;
  EnsurePlanes(N);

  { row bands, each a whole number of cell rows.  Every banded pass below cuts
    on these: luma, the two histograms, the score.  A band edge that falls on a
    cell edge is what lets the per cell counters be written without an atomic -
    no cell is ever owned by two threads. }
  K := FastBandCount(H, 28);
  SetLength(BandY, K + 1);
  for T := 0 to K - 1 do
      BandY[T] := (H * T div K) div FastCell * FastCell;
  BandY[K] := H;

  { luma, 0..1.  One channel: a line sensor at this width is monochrome, and
    colour is tier two's business, not tier one's.

    The two profile sums ride along in the same pass.  They are the only extra
    work the profile channels cost: two adds per pixel, and the row sum stays in
    a register for the whole row. }
  if (Length(GColSum) <> W) or (Length(GRowSum) <> H) then
    begin
      SetLength(GColSum, W);
      SetLength(GRowSum, H);
      SetLength(GColI, W);
      SetLength(GRowI, H);
    end;
  for Sl := 0 to 3 do
    begin
      if Length(GColSlab[Sl]) <> W then
          SetLength(GColSlab[Sl], W);
      FillChar(GColSlab[Sl][0], W * SizeOf(Int32), 0);
    end;
  Inv255 := 1 / 255;
  { the row pointers are taken once, on this thread.  TBitmap.ScanLine maps the
    pixel data on first use, and mapping from eight threads at once is not a
    thing that is safe to do, so the pointers are resolved here and the bands
    only dereference them. }
  SetLength(RowPtr, H);
  for Y := 0 to H - 1 do
      RowPtr[Y] := PByte(R.ScanLine[Y]);
  { column sums cannot be shared, so each band keeps its own four slab rows and
    they are folded in afterwards: K * 4 * W int32, 128 KB a band }
  SetLength(HCS, K);
  for T := 0 to K - 1 do
    begin
      SetLength(HCS[T], 4 * W);
      FillChar(HCS[T][0], 4 * W * SizeOf(Int32), 0);
    end;
{$IFDEF FPC}
  FastRunBands(H, FastCell, 28, BandAnalysisLuma);
{$ELSE}
  FastRunBands(H, FastCell, 28,
    procedure(T: Integer)
    var
      X, Y, SL, Base: Integer;
      B: Byte;      RS: Int64;
      RowB: PByte;
      Bp: PByte;
      CS: PInteger;
    begin
      if BandY[T] >= BandY[T + 1] then
          Exit;
      for Y := BandY[T] to BandY[T + 1] - 1 do
        begin
          SL := Y * 4 div H;
          Base := SL * W;
          RowB := RowPtr[Y];
          Bp := @GLuma[Y * W];
          CS := @HCS[T][0];          RS := 0;
          for X := 0 to W - 1 do
            begin
              { TRColor is $AARRGGBB, so in memory the bytes run B,G,R,A: red
                sits at offset 2.  Reading offset 0 gave the blue plane, which
                looked right on a white photograph and lost every red-only
                plant. }
              B := RowB[X * SizeOf(TRColor) + 2];
              Bp[X] := B;
              CS[Base + X] := CS[Base + X] + B;
              Inc(RS, B);
            end;
          GRowI[Y] := RS;
        end;
    end);
{$ENDIF}
  for T := 0 to K - 1 do
    for Sl := 0 to 3 do
      begin
        ColP := @GColSlab[Sl][0];
        for X := 0 to W - 1 do
            ColP[X] := ColP[X] + HCS[T][Sl * W + X];
      end;
  HCS := nil;
  for X := 0 to W - 1 do
      GColSum[X] := Int64(GColSlab[0][X]) + Int64(GColSlab[1][X]) +
        Int64(GColSlab[2][X]) + Int64(GColSlab[3][X]);
  for Y := 0 to H - 1 do
      GRowSum[Y] := GRowI[Y];

  FastStreaks := nil;
  begin
    TP := FastNowMs;
    { the floor is five per cent of full scale, thirteen grey levels.  Below
      that the profile is reading weave and vignetting, not a line: measured on
      plain white, the hole at 3686 leaves four 3.2 per cent shoulders in the
      column profile and the photograph's own soft band at the bottom leaves
      five 3-4 per cent rows.  GB/T 22846 has the inspector judge at 70 to 90 cm
      under specified light; a line that faint is not what he marks. }
    FindStreaks(@GColSum[0], W, 1 / (255 * H), 160, 0.050, 0);
    FindStreaks(@GRowSum[0], H, 1 / (255 * W), 48, 0.050, 1);
    FastMsProf := FastNowMs - TP;
  end;

  T1 := FastNowMs;
  if FastFuse then
    begin
      { both radii in one sweep; the four pass version is kept behind the switch
        because every number in the READMEs was measured with it }
      BoxMeansFused(@GLuma[0], @GBox8[0], @GBox32[0], W, H, FastFineRad, FastCoarseRad);
      T1b := FastNowMs;
      T1c := T1b;
      FastMsB8 := T1b - T1;
      FastMsB32 := 0;
    end
  else
    begin
      BoxMeanFrom8(@GLuma[0], @GBox8[0], @GTmp[0], W, H, FastFineRad);
      T1b := FastNowMs;
      BoxMeanFrom16(@GBox8[0], @GBox32[0], @GTmp[0], W, H, FastCoarseRad);
      T1c := FastNowMs;
    end;

  { Two channels, two floors.

    The fine channel is a pixel against its own neighbourhood: a hole or a bump.
    The coarse channel is that neighbourhood against a wider one: a soft blotch
    wider than the fine window, which has no edge at the fine scale at all.

    Judging both with one number was wrong, and the seven cloths said so: on a
    coarse weave the fine channel is full of legitimate texture, its median floor
    rose to 0.15 and the tier went blind to everything (denim and knit: zero
    boxes, three defects each).  Each channel gets its own median, its own floor,
    and its own normalisation. }
  { Two passes over three planes, and nothing stored in between.

    The first version kept |px - box8|, |box8 - box32| and the score in three
    full size planes.  On a 1024 row band that is 96 MB written and 96 MB read
    for a value that is two subtractions away from planes already in cache, and
    the instrumented run put 531 of the 968 ms of tier one in here - over half
    of the tier, spent on memory traffic, not on arithmetic.

    Both channels are recomputed a second time instead.  Two subtractions and an
    abs are cheaper than 32 bytes of write and a read back, and the score is
    only ever asked for at a few hundred points (peak refinement inside a
    candidate box), so it does not need a plane at all.

    The bands are whole cell rows, so the per cell counters never share a cell
    between two threads and need no atomics. }
  SetLength(HF, K);
  SetLength(HC, K);
  SetLength(GHot, K);
  for T := 0 to K - 1 do
    begin
      SetLength(HF[T], 4096);
      SetLength(HC[T], 4096);
    end;
  { the sampling step, kept to whole rows so a band still starts on its own cell
    row and never touches another band's row }
  HS := FastHistStep;
  if HS < 1 then
      HS := 1;
  NS := 0;
  for Y := 0 to H - 1 do
      if Y mod HS = 0 then
          Inc(NS, (W + HS - 1) div HS);
{$IFDEF FPC}
  FastRunBands(H, FastCell, 28, BandAnalysisHist);
{$ELSE}
  FastRunBands(H, FastCell, 28,
    procedure(T: Integer)
    var
      X, Y, P, B: Integer;
      D1, D2: Int32;
    begin
      if BandY[T] >= BandY[T + 1] then
          Exit;
      FillChar(HF[T][0], 4096 * SizeOf(Integer), 0);
      FillChar(HC[T][0], 4096 * SizeOf(Integer), 0);
      Y := BandY[T];
      while Y < BandY[T + 1] do
        begin
          P := Y * W;
          X := 0;
          while X < W do
            begin
              { the deviations stay in whole 1/65280 units and the bin is an exact
                integer quotient, so no float rounding can move a sample over a bin
                edge; the percentile the floor is read from lands where it did on
                the four plane version }
              D1 := Abs(GLuma[P] * 256 - Integer(GBox8[P]));
              D2 := Abs(Integer(GBox8[P]) - Integer(GBox32[P]));
              B := D1 * 4095 div 65280;
              if B > 4095 then
                  B := 4095;
              Inc(HF[T][B]);
              B := D2 * 4095 div 65280;
              if B > 4095 then
                  B := 4095;
              Inc(HC[T][B]);
              Inc(P, HS);
              Inc(X, HS);
            end;
          Inc(Y, HS);
        end;
    end);
{$ENDIF}
  FillChar(GHistF, SizeOf(GHistF), 0);
  FillChar(GHistC, SizeOf(GHistC), 0);
  for T := 0 to K - 1 do
    for Idx := 0 to 4095 do
      begin
        Inc(GHistF[Idx], HF[T][Idx]);
        Inc(GHistC[Idx], HC[T][Idx]);
      end;
  HF := nil;
  HC := nil;

  P50F := HistPct(GHistF, NS, 0.5);
  P50C := HistPct(GHistC, NS, 0.5);
  P999F := HistPct(GHistF, NS, 0.999);
  P999C := HistPct(GHistC, NS, 0.999);
  FastP50F := P50F;
  FastP50C := P50C;
  FastP999F := P999F;
  FastP999C := P999C;

  { a fixed level, and a floor that rises with the cloth.  Six medians is about
    four sigma of a half normal; the absolute level is what a clean cloth on a
    good light never crosses. }
  FastThrF := FastAbsFine;
  if FastThrF < P50F * 6 then
      FastThrF := P50F * 6;
  FastThrC := FastAbsCoarse;
  if FastThrC < P50C * 6 then
      FastThrC := P50C * 6;
  FastThr := FastThrF;

  CW := (W + FastCell - 1) div FastCell;
  CH := (H + FastCell - 1) div FastCell;
  if Length(GCellMax) <> CW * CH then
    begin
      SetLength(GCellMax, CW * CH);
      SetLength(GCellCnt, CW * CH);
      SetLength(GCellSeen, CW * CH);
    end;
  FillChar(GCellMax[0], CW * CH * SizeOf(Single), 0);
  FillChar(GCellCnt[0], CW * CH * SizeOf(Integer), 0);
  FillChar(GCellSeen[0], CW * CH, 0);

  InvF := 1 / FastThrF;
  InvC := 1 / FastThrC;
  GInvF := InvF;
  GInvC := InvC;
  { the same two levels in whole 1/65280 units, one unit of slack so the test is a
    comparison and not a float multiply }
  GThrFI := Round(FastThrF * 65280);
  if GThrFI < 1 then
      GThrFI := 1;
  GThrCI := Round(FastThrC * 65280);
  if GThrCI < 1 then
      GThrCI := 1;
{$IFDEF FPC}
  FastRunBands(H, FastCell, 28, BandAnalysisScan);
{$ELSE}
  FastRunBands(H, FastCell, 28,
    procedure(T: Integer)
    var
      X, Y, P, CX, CY, Idx, H0: Integer;
      D1, D2: Int32;
      S, S1, S2: Single;
    begin
      H0 := 0;
      if BandY[T] >= BandY[T + 1] then
        begin
          GHot[T] := 0;
          Exit;
        end;
      for Y := BandY[T] to BandY[T + 1] - 1 do
        begin
          CY := Y div FastCell;
          P := Y * W;
          for X := 0 to W - 1 do
            begin
              D1 := Abs(GLuma[P] * 256 - Integer(GBox8[P]));
              D2 := Abs(Integer(GBox8[P]) - Integer(GBox32[P]));
              { a pixel is hot when either radius clears its own level: the score
                being max(D1/levelF, D2/levelC) above one is the same statement in
                whole units, and it costs two compares instead of two multiplies }
              if (D1 >= GThrFI) or (D2 >= GThrCI) then
                begin
                  Inc(H0);
                  CX := X div FastCell;
                  Idx := CY * CW + CX;
                  Inc(GCellCnt[Idx]);
                  S1 := D1 / GThrFI;
                  S2 := D2 / GThrCI;
                  if S2 > S1 then
                      S := S2
                  else
                      S := S1;
                  if S > GCellMax[Idx] then
                      GCellMax[Idx] := S;
                end;
              Inc(P);
            end;
        end;
      GHot[T] := H0;
    end);
{$ENDIF}
  FastHotPx := 0;
  for T := 0 to K - 1 do
      Inc(FastHotPx, GHot[T]);
  T2 := FastNowMs;

  { a cell is hot when enough of it is hot: one isolated pixel is sensor noise,
    a group of six in a 16 px cell is an object }
  FastCells := CW * CH;
  SetLength(Queue, FastCells);
  for CY := 0 to CH - 1 do
    for CX := 0 to CW - 1 do
      begin
        Idx := CY * CW + CX;
        if (GCellSeen[Idx] = 0) and (GCellCnt[Idx] >= FastCellMin) and
           (GCellMax[Idx] >= 1) then
          begin
            Head := 0;
            Tail := 0;
            Queue[Tail] := Idx;
            Inc(Tail);
            GCellSeen[Idx] := 1;
            X0 := CX * FastCell;
            Y0 := CY * FastCell;
            X1 := X0 + FastCell - 1;
            Y1 := Y0 + FastCell - 1;
            Peak := 0;
            Hot := 0;
            Cnt := 0;
            while Head < Tail do
              begin
                C := Queue[Head];
                Inc(Head);
                Inc(Cnt);
                NX := C mod CW;
                NY := C div CW;
                if NX * FastCell < X0 then X0 := NX * FastCell;
                if NY * FastCell < Y0 then Y0 := NY * FastCell;
                if NX * FastCell + FastCell - 1 > X1 then X1 := NX * FastCell + FastCell - 1;
                if NY * FastCell + FastCell - 1 > Y1 then Y1 := NY * FastCell + FastCell - 1;
                if GCellMax[C] > Peak then Peak := GCellMax[C];
                Hot := Hot + GCellCnt[C];
                for DX := -1 to 1 do
                  for DY := -1 to 1 do
                    begin
                      MX := NX + DX;
                      MY := NY + DY;
                      if (MX < 0) or (MY < 0) or (MX >= CW) or (MY >= CH) then
                          Continue;
                      MI := MY * CW + MX;
                      if (GCellSeen[MI] = 0) and (GCellCnt[MI] >= FastCellMin) and
                         (GCellMax[MI] >= 1) then
                        begin
                          GCellSeen[MI] := 1;
                          Queue[Tail] := MI;
                          Inc(Tail);
                        end;
                    end;
              end;
            if X1 > W - 1 then X1 := W - 1;
            if Y1 > H - 1 then Y1 := H - 1;

            { shape, not just amplitude.  A rib or a fold is a long, sparse band:
              it crosses this threshold along a line a few pixels thick and fills
              almost none of its own box.  A blotch, a hole and a bump fill their
              box.  Measured on plain white: twelve rib bands, each 224 px wide
              and 48 px tall, filling three per cent of their box, all louder
              than the blotch.  Amplitude alone cannot separate them; density
              can.  Longitudinal defects - a warp line, a streak - are a line by
              nature and belong to the profile channel, not to this one. }
            if (Hot < 24) or (Int64(Hot) * 100 < Int64(X1 - X0 + 1) * (Y1 - Y0 + 1) * 6) then
                Continue;

            { a full width bar is a bar: four fifths of a metre wide and four
              rows tall is not a blob, and the profile channel owns it.  Without
              this the planted weft bar came back as one enormous candidate
              whose centroid sat at the middle of the band. }
            if ((X1 - X0 + 1) > 6 * (Y1 - Y0 + 1)) or
               ((Y1 - Y0 + 1) > 6 * (X1 - X0 + 1)) then
                Continue;

            SetLength(Cands, Length(Cands) + 1);
            Rec.X0 := X0;
            Rec.Y0 := Y0;
            Rec.X1 := X1;
            Rec.Y1 := Y1;
            Rec.Peak := Peak;
            Rec.HotPx := Hot;
            Rec.Cells := Cnt;
            Cands[High(Cands)] := Rec;
            Inc(FastCellHot);
          end;
      end;
  T3 := FastNowMs;

  FastMsPlane := T1 - T0;
  FastMsB8 := T1b - T1;
  FastMsB32 := T1c - T1b;
  FastMsScan := T2 - T1c;
  FastMsLabel := T3 - T2;
  FastMsTier1 := T3 - T0;
  GLastW := W;
  GLastH := H;
  Result := Length(Cands);
  Ms := FastMsTier1;
end;

function FastCovers(const Cands: TArray<TFastCand>; const X, Y, R: Integer): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 0 to High(Cands) do
      if (X + R >= Cands[I].X0) and (X - R <= Cands[I].X1) and
         (Y + R >= Cands[I].Y0) and (Y - R <= Cands[I].Y1) then
        begin
          Result := True;
          Exit;
        end;
end;

function FastScoreAt(const X, Y: Integer): Single;
var
  P: Integer;
  D1, D2, RF, RC: Single;
begin
  if (X < 0) or (Y < 0) or (X >= GLastW) or (Y >= GLastH) then
      Exit(0);
  { the score is two subtractions from planes that are still in memory, so it
    is recomputed here rather than kept in a band sized plane of its own.  This
    runs on a handful of peaks, so it goes through the ratio of whole units to
    the same levels the scan used. }
  P := Y * GLastW + X;
  RF := Abs(GLuma[P] * 256 - Integer(GBox8[P])) / GThrFI;
  RC := Abs(Integer(GBox8[P]) - Integer(GBox32[P])) / GThrCI;
  if RC > RF then
      Result := RC
  else
      Result := RF;
end;

function FastPeakNear(const X, Y, R: Integer): Single;
var
  Dx, Dy: Integer;
  V: Single;
begin
  Result := 0;
  for Dy := -R to R do
    for Dx := -R to R do
      begin
        V := FastScoreAt(X + Dx, Y + Dy);
        if V > Result then
            Result := V;
      end;
end;

function FastFloor: Single;
begin
  Result := FastThr;
end;

function FastProfileDev(const Axis: Integer): TArray<Double>;
begin
  if Axis = 0 then
      Result := Copy(GProfCol)
  else
      Result := Copy(GProfRow);
end;

procedure FastRelease;
begin
  GLuma := nil;
  GBox8 := nil;
  GBox32 := nil;
  GTmp := nil;
  GCol := nil;
end;

function FastPlan(const R: TMRaster; out Rects: TArray<TFastRect>;
  out Boxes: Integer): Integer;
var
  List: TArray<TFastCand>;
  I, J, X0, Y0, X1, Y1, W, H: Integer;
  Ms: Double;
  PX0, PY0, PX1, PY1: TArray<Integer>;
  TX0, TY0, TX1, TY1: TArray<Integer>;
  SX0, SY0, SX1, SY1, SK0, SK1: TArray<Integer>;
  TK0, TK1: TArray<Integer>;
  NPad, NTiles: Integer;
  AccPx: Int64;
  Sw: TFastCand;
  Cx, Cy, Hw, Wc, NC, Core, Cc, Kx0, Kx1, Hh, NT, Tt, Yy0, Yy1: Integer;
begin
  W := R.Width;
  H := R.Height;

  Boxes := FastAnalyze(R, List, Ms);

  { merge first, measure second.  Two boxes closer together than twice the pad
    would have their crops overlap, and two 464 runs over overlapping pixels are
    one run's work paid twice.  Greedy and one pass per box: boxes come out of
    tier one sorted by score, so the surviving rect keeps the strongest peak. }
  FastT2Merged := 0;
  I := 0;
  while I < Length(List) do
    begin
      J := I + 1;
      while J < Length(List) do
        begin
          if (Min(List[I].X1, List[J].X1) - Max(List[I].X0, List[J].X0) >= -2 * FastT2Pad)
             and (Min(List[I].Y1, List[J].Y1) - Max(List[I].Y0, List[J].Y0) >= -2 * FastT2Pad) then
            begin
              if List[J].X0 < List[I].X0 then
                  List[I].X0 := List[J].X0;
              if List[J].Y0 < List[I].Y0 then
                  List[I].Y0 := List[J].Y0;
              if List[J].X1 > List[I].X1 then
                  List[I].X1 := List[J].X1;
              if List[J].Y1 > List[I].Y1 then
                  List[I].Y1 := List[J].Y1;
              if List[J].Peak > List[I].Peak then
                  List[I].Peak := List[J].Peak;
              Inc(List[I].HotPx, List[J].HotPx);
              Inc(List[I].Cells, List[J].Cells);
              List[J] := List[High(List)];
              SetLength(List, Length(List) - 1);
              Inc(FastT2Merged);
              J := I + 1;
            end
          else
              Inc(J);
        end;
      Inc(I);
    end;

  { strongest first: the area budget below spends the frame on the boxes that
    scored highest, and a noisy cloth's weak boxes are the ones to leave. }
  if Length(List) > 1 then
    for I := 0 to High(List) - 1 do
      for J := I + 1 to High(List) do
          if List[J].Peak > List[I].Peak then
            begin
              Sw := List[I];
              List[I] := List[J];
              List[J] := Sw;
            end;
  if (FastT2MaxCrops > 0) and (Length(List) > FastT2MaxCrops) then
      SetLength(List, FastT2MaxCrops);
  FastT2Crops := Length(List);

  { the crop rectangles: pad, budget, tile.  Coordinates stay in band space; the
    mapping of a hit back into band space and the 12 px de-duplication happen in
    FastExecute, which is the half that runs on its own. }
  SetLength(PX0, Length(List));
  SetLength(PY0, Length(List));
  SetLength(PX1, Length(List));
  SetLength(PY1, Length(List));
  NPad := 0;
  AccPx := 0;
  for I := 0 to High(List) do
    begin
      X0 := Max(0, Trunc(List[I].X0) - FastT2Pad);
      Y0 := Max(0, Trunc(List[I].Y0) - FastT2Pad);
      X1 := Min(W - 1, Trunc(List[I].X1) + FastT2Pad);
      Y1 := Min(H - 1, Trunc(List[I].Y1) + FastT2Pad);
      if (X1 - X0 < FastT2Min) or (Y1 - Y0 < FastT2Min) then
        begin
          Cx := (X0 + X1) div 2;
          Cy := (Y0 + Y1) div 2;
          Hw := FastT2Min div 2;
          X0 := Max(0, Cx - Hw);
          Y0 := Max(0, Cy - Hw);
          X1 := Min(W - 1, Cx + Hw);
          Y1 := Min(H - 1, Cy + Hw);
        end;
      { every crop is a full 464 run, so what a frame may spend on tier two is an
        area budget, not a box count: eight boxes that are 200 px wide cost far
        more than two.  A cloth that throws a hundred boxes is either genuinely
        bad or badly lit; in both cases the strongest boxes carry the news. }
      if (FastT2AreaFrac > 0) and (NPad > 0) and
         (AccPx + Int64(X1 - X0 + 1) * (Y1 - Y0 + 1) > FastT2AreaFrac * W * H) then
          Break;
      Inc(AccPx, Int64(X1 - X0 + 1) * (Y1 - Y0 + 1));
      PX0[NPad] := X0;
      PY0[NPad] := Y0;
      PX1[NPad] := X1;
      PY1[NPad] := Y1;
      Inc(NPad);
    end;
  SetLength(PX0, NPad);
  SetLength(PY0, NPad);
  SetLength(PX1, NPad);
  SetLength(PY1, NPad);

  { cut an over-wide crop into column pieces.  Each piece carries FastT2ColOver
    columns of context on both sides so the ring references inside 464 still see
    cloth across the seam, and each piece keeps a core window that no other piece
    claims: the seam is measured twice, counted once. }
  SetLength(SX0, 0);
  SetLength(SY0, 0);
  SetLength(SX1, 0);
  SetLength(SY1, 0);
  SetLength(SK0, 0);
  SetLength(SK1, 0);
  for I := 0 to NPad - 1 do
    begin
      Wc := PX1[I] - PX0[I] + 1;
      if (FastT2TileCols > 0) and (Wc > FastT2TileCols) then
        begin
          NC := (Wc + FastT2TileCols - 1) div FastT2TileCols;
          Core := (Wc + NC - 1) div NC;
          for Cc := 0 to NC - 1 do
            begin
              Kx0 := PX0[I] + Cc * Core;
              if Kx0 > PX1[I] then
                  Break;
              Kx1 := Min(PX1[I], Kx0 + Core - 1);
              SetLength(SX0, Length(SX0) + 1);
              SetLength(SY0, Length(SY0) + 1);
              SetLength(SX1, Length(SX1) + 1);
              SetLength(SY1, Length(SY1) + 1);
              SetLength(SK0, Length(SK0) + 1);
              SetLength(SK1, Length(SK1) + 1);
              SX0[High(SX0)] := Max(PX0[I], Kx0 - FastT2ColOver);
              SY0[High(SY0)] := PY0[I];
              SX1[High(SX1)] := Min(PX1[I], Kx1 + FastT2ColOver);
              SY1[High(SY1)] := PY1[I];
              SK0[High(SK0)] := Kx0;
              SK1[High(SK1)] := Kx1;
            end;
        end
      else
        begin
          SetLength(SX0, Length(SX0) + 1);
          SetLength(SY0, Length(SY0) + 1);
          SetLength(SX1, Length(SX1) + 1);
          SetLength(SY1, Length(SY1) + 1);
          SetLength(SK0, Length(SK0) + 1);
          SetLength(SK1, Length(SK1) + 1);
          SX0[High(SX0)] := PX0[I];
          SY0[High(SY0)] := PY0[I];
          SX1[High(SX1)] := PX1[I];
          SY1[High(SY1)] := PY1[I];
          SK0[High(SK0)] := PX0[I];
          SK1[High(SK1)] := PX1[I];
        end;
    end;
  NPad := Length(SX0);

  { split an over-tall crop into tiles.  With four to eight crops the cascade is
    no longer bounded by the sum of their areas but by the largest one alone: a
    208 px crop is a hundred milliseconds on one thread while fifteen cores sit
    idle.  A tile keeps TileOver rows of overlap so the 464 detector still sees
    the fibres its filters expect at the seam. }
  SetLength(TX0, 0);
  SetLength(TY0, 0);
  SetLength(TX1, 0);
  SetLength(TY1, 0);
  SetLength(TK0, 0);
  SetLength(TK1, 0);
  for I := 0 to NPad - 1 do
    begin
      Hh := SY1[I] - SY0[I] + 1;
      if (FastT2TileRows > 0) and (Hh > FastT2TileRows + 2 * FastT2TileOver) then
        begin
          NT := (Hh + FastT2TileRows - 1) div FastT2TileRows;
          for Tt := 0 to NT - 1 do
            begin
              Yy0 := SY0[I] + Tt * FastT2TileRows;
              Yy1 := Min(SY1[I], SY0[I] + (Tt + 1) * FastT2TileRows - 1);
              if Tt > 0 then
                  Yy0 := Max(SY0[I], Yy0 - FastT2TileOver);
              if Tt < NT - 1 then
                  Yy1 := Min(SY1[I], Yy1 + FastT2TileOver);
              SetLength(TX0, Length(TX0) + 1);
              SetLength(TY0, Length(TY0) + 1);
              SetLength(TX1, Length(TX1) + 1);
              SetLength(TY1, Length(TY1) + 1);
              SetLength(TK0, Length(TK0) + 1);
              SetLength(TK1, Length(TK1) + 1);
              TX0[High(TX0)] := SX0[I];
              TY0[High(TY0)] := Yy0;
              TX1[High(TX1)] := SX1[I];
              TY1[High(TY1)] := Yy1;
              TK0[High(TK0)] := SK0[I];
              TK1[High(TK1)] := SK1[I];
            end;
        end
      else
        begin
          SetLength(TX0, Length(TX0) + 1);
          SetLength(TY0, Length(TY0) + 1);
          SetLength(TX1, Length(TX1) + 1);
          SetLength(TY1, Length(TY1) + 1);
          SetLength(TK0, Length(TK0) + 1);
          SetLength(TK1, Length(TK1) + 1);
          TX0[High(TX0)] := SX0[I];
          TY0[High(TY0)] := SY0[I];
          TX1[High(TX1)] := SX1[I];
          TY1[High(TY1)] := SY1[I];
          TK0[High(TK0)] := SK0[I];
          TK1[High(TK1)] := SK1[I];
        end;
    end;
  NTiles := Length(TX0);
  FastT2Crops := NTiles;

  SetLength(Rects, NTiles);
  for I := 0 to NTiles - 1 do
    begin
      Rects[I].X0 := TX0[I];
      Rects[I].Y0 := TY0[I];
      Rects[I].X1 := TX1[I];
      Rects[I].Y1 := TY1[I];
      Rects[I].KX0 := TK0[I];
      Rects[I].KX1 := TK1[I];
    end;
  Result := NTiles;
end;

{ the second tier proper: cut the rects out, run the unchanged 464 detector on
  each, map the hits back, drop the duplicates.  Nothing here touches the tier
  one planes, which is exactly why this half can run under the next frame's
  tier one - see FastPipelineRun. }
{$IFDEF FPC}
type
  { FPC 3.2.2 has no TThread.CreateAnonymousThread; this worker keeps the
    per-crop arrays in fields so the shared capture semantics stay intact. }
  PFabReport = ^TFabReport;
  TFastCropThread = class(TThread)
  private
    FIdx, FWCrop: Integer;
    FK: Single;
    FCrop: TArray<TMRaster>;
    FCropRep: TArray<TFabReport>;
    FCropOk: TArray<Boolean>;
  public
    constructor Create(const AIdx, AWCrop: Integer; const AK: Single;
      const ACrop: TArray<TMRaster>; const ACropRep: TArray<TFabReport>;
      const ACropOk: TArray<Boolean>);
  protected
    procedure Execute; override;
  end;

constructor TFastCropThread.Create(const AIdx, AWCrop: Integer; const AK: Single;
  const ACrop: TArray<TMRaster>; const ACropRep: TArray<TFabReport>;
  const ACropOk: TArray<Boolean>);
begin
  inherited Create(True);
  FreeOnTerminate := False;
  FIdx := AIdx;
  FWCrop := AWCrop;
  FK := AK;
  FCrop := ACrop;
  FCropRep := ACropRep;
  FCropOk := ACropOk;
end;

procedure TFastCropThread.Execute;
var
  Tc: Double;
begin
  { a crop gets its own pool, because the pool is a threadvar: four crops at
    three workers each fill sixteen cores without any of them knowing about
    the others }
  if FWCrop > 0 then
      ParStartHere(FWCrop);
  Tc := FastNowMs;
  try
    try
      FabricAnalyze(FCrop[FIdx], FCropRep[FIdx], FK);
      FCropOk[FIdx] := True;
    except
      on E: Exception do
        begin
          FCropRep[FIdx].Ok := False;
          FCropRep[FIdx].Why := E.ClassName + ': ' + E.Message;
          FCropRep[FIdx].Hits := nil;
        end;
    end;
  finally
    CropLogMs(FIdx, FastNowMs - Tc);
    if FWCrop > 0 then
        ParStopHere;
  end;
end;
{$ENDIF}

function FastExecute(const R: TMRaster; const Rects: TArray<TFastRect>;
  const K: Single; out Rep: TFabReport; out Ms: Double): Boolean;
var
  I, J, X0, Y0, W, H, NTiles: Integer;
  T1: Double;
  One: TFabHit;
  All: TArray<TFabHit>;
  Dup: Boolean;
  Crop: array of TMRaster;
  CropX, CropY: TArray<Integer>;
  CropRep: array of TFabReport;
  CropOk: TArray<Boolean>;
  WCrop: Integer;
  { Worker handles for the per-crop thread path. Declared here instead of as
    an inline `var` because Delphi 10.4 rejects the anonymous `array of`
    type syntax inside an inline declaration. }
  Th: array of TThread;
  CWc, CHc, Yy, Xx, Q: Integer;
  Src, Dst: PRColorArray;

  function CropThread(const Idx: Integer): TThread;
  begin
{$IFDEF FPC}
    Result := TFastCropThread.Create(Idx, WCrop, K, Crop, CropRep, CropOk);
{$ELSE}
    Result := TThread.CreateAnonymousThread(
      procedure
      var
        Tc: Double;
      begin
        { a crop gets its own pool, because the pool is a threadvar: four crops
          at three workers each fill sixteen cores without any of them knowing
          about the others }
        if WCrop > 0 then
            ParStartHere(WCrop);
        Tc := FastNowMs;
        try
          try
            FabricAnalyze(Crop[Idx], CropRep[Idx], K);
            CropOk[Idx] := True;
          except
            on E: Exception do
              begin
                CropRep[Idx].Ok := False;
                CropRep[Idx].Why := E.ClassName + ': ' + E.Message;
                CropRep[Idx].Hits := nil;
              end;
          end;
        finally
          CropLogMs(Idx, FastNowMs - Tc);
          if WCrop > 0 then
              ParStopHere;
        end;
      end);
    Result.FreeOnTerminate := False;
{$ENDIF}
  end;

{$IFDEF FPC}
  procedure BandExecuteCrops(P: Integer);
      var
        I2: Integer;
      Tc: Double;
      begin
        for I2 := GBandLo[P] to GBandLo[P + 1] - 1 do
          begin
            Tc := FastNowMs;
            try
              FabricAnalyze(Crop[I2], CropRep[I2], K);
              CropOk[I2] := True;
            except
              on E: Exception do
                begin
                  CropRep[I2].Ok := False;
                  CropRep[I2].Why := E.ClassName + ': ' + E.Message;
                  CropRep[I2].Hits := nil;
                end;
            end;
            CropLogMs(I2, FastNowMs - Tc);
          end;
  end;
{$ENDIF}
begin
  Rep.Hits := nil;
  Rep.Ok := True;
  Rep.Why := '';
  FastT2Dropped := 0;
  W := R.Width;
  H := R.Height;
  NTiles := Length(Rects);

  All := nil;
  T1 := FastNowMs;

  { the pool budget is shared, not repeated: a frame with four crops hands each
    one a third of the spare threads, and a frame with twenty eight already has
    twenty eight threads of its own, so it hands out none.  Measured on the
    white cloth: four crops 145 ms without the pool, 116 with three workers
    each; twelve crops 78 ms without it and 97 with three each, which is what
    the divisor is for. }
  if NTiles >= 8 then
      WCrop := 0
  else if GPipeActive then
      WCrop := 0
  else
      WCrop := Min(4, FastT2Workers div Max(1, NTiles));

  SetLength(Crop, NTiles);
  SetLength(CropX, NTiles);
  SetLength(CropY, NTiles);
  SetLength(CropRep, NTiles);
  SetLength(CropOk, NTiles);
  GCropSec.Enter;
  try
    SetLength(FastCropMs, NTiles);
    SetLength(FastCropPx, NTiles);
    SetLength(FastCropW, NTiles);
    SetLength(FastCropH, NTiles);
  finally
    GCropSec.Leave;
  end;
  for I := 0 to NTiles - 1 do
    begin
      X0 := Rects[I].X0;
      Y0 := Rects[I].Y0;
      CropX[I] := X0;
      CropY[I] := Y0;
      CWc := Rects[I].X1 - X0 + 1;
      CHc := Rects[I].Y1 - Y0 + 1;
      Crop[I] := NewRaster;
      Crop[I].SetSize(CWc, CHc, TRColor($FF000000));
      GCropSec.Enter;
      try
        FastCropPx[I] := CWc * CHc;
        FastCropW[I] := CWc;
        FastCropH[I] := CHc;
      finally
        GCropSec.Leave;
      end;
      for Yy := 0 to CHc - 1 do
        begin
          Src := R.ScanLine[Y0 + Yy];
          Dst := Crop[I].ScanLine[Yy];
          { channel for channel the same as the old three property writes: the
            three colour bytes copied, alpha forced opaque }
          for Xx := 0 to CWc - 1 do
              Dst^[Xx] := (Src^[X0 + Xx] and $00FFFFFF) or $FF000000;
        end;
      CropRep[I].Ok := True;
      CropRep[I].Why := '';
      CropRep[I].Hits := nil;
      CropOk[I] := False;
    end;
  { one thread per crop, not the shared band pool.

    The band pool is a single set of resident workers with one set of band
    boundaries: two threads calling FastRunBands at once race on GBandLo, which
    is how "band pool: worker raised" appeared the first time this ran under
    tier one of the next frame.  Tier two has nothing to share - each crop is a
    whole 464 run - so it gets plain threads, and then it can overlap the pool
    without touching it.  The index is passed in rather than captured from the
    loop, because a loop variable is one storage slot and every thread would
    have read the last value. }
  if NTiles <= 32 then
    begin
      SetLength(Th, NTiles);
      for I := 0 to NTiles - 1 do
        begin
          Th[I] := CropThread(I);
          Th[I].Start;
        end;
      for I := 0 to NTiles - 1 do
        begin
          Th[I].WaitFor;
          Th[I].Free;
        end;
    end
  else
{$IFDEF FPC}
    FastRunBands(NTiles, 1, 1, BandExecuteCrops);
{$ELSE}
    FastRunBands(NTiles, 1, 1,
      procedure(P: Integer)
      var
        I2: Integer;
      begin
        for I2 := GBandLo[P] to GBandLo[P + 1] - 1 do
          begin
            var Tc := FastNowMs;
            try
              FabricAnalyze(Crop[I2], CropRep[I2], K);
              CropOk[I2] := True;
            except
              on E: Exception do
                begin
                  CropRep[I2].Ok := False;
                  CropRep[I2].Why := E.ClassName + ': ' + E.Message;
                  CropRep[I2].Hits := nil;
                end;
            end;
            CropLogMs(I2, FastNowMs - Tc);
          end;
      end);
{$ENDIF}
  for I := 0 to NTiles - 1 do
    begin
      if (not CropOk[I]) or (not CropRep[I].Ok) then
        begin
          Rep.Ok := False;
          Rep.Why := 'crop ' + IntToStr(I) + ': ' + CropRep[I].Why;
        end;
      X0 := CropX[I];
      Y0 := CropY[I];
      for J := 0 to High(CropRep[I].Hits) do
        begin
          One := CropRep[I].Hits[J];
          One.Cx := One.Cx + X0;
          One.Cy := One.Cy + Y0;
          One.X0 := One.X0 + X0;
          One.X1 := One.X1 + X0;
          One.Y0 := One.Y0 + Y0;
          One.Y1 := One.Y1 + Y0;
          { a column tile measures its halo so the ring references have cloth to
            look at, but it only reports inside its own keep window: the seam is
            measured twice and counted once }
          if (One.Cx < Rects[I].KX0) or (One.Cx > Rects[I].KX1) then
              Continue;
          { weft skew is a judgement about the whole frame, and 464 reports it as
            one box covering everything it saw.  Inside a crop that box is the
            crop, so one frame with thirteen crops gets thirteen skew reports,
            each covering whatever else the crop found; and the angle itself is
            not trustworthy on a small window, because the sweep's coarse
            smoothing picks a different ripple.  Measured on denim: the band
            reads 0.00 degrees, a 224 x 128 crop of the same cloth reads -3.95,
            and ten of the frame's thirteen hits are that fiction.  A cascade
            therefore reports point defects, and skew has to be measured on the
            band - declared as a gap, see README. }
          if One.Family = ffSkew then
            begin
              Inc(FastT2Dropped);
              Continue;
            end;
          Dup := False;
          for Q := 0 to High(All) do
              if (All[Q].Family = One.Family) and
                 (Abs(All[Q].Cx - One.Cx) < 12) and
                 (Abs(All[Q].Cy - One.Cy) < 12) then
                begin
                  Dup := True;
                  Break;
                end;
          if not Dup then
            begin
              SetLength(All, Length(All) + 1);
              All[High(All)] := One;
            end;
        end;
      Crop[I].Free;
      Crop[I] := nil;
    end;
  Ms := FastNowMs - T1;
  FastMsTier2 := Ms;
  Rep.Hits := All;
  Result := Rep.Ok;
end;

{ serial cascade: plan a frame, then measure its boxes.  Kept because every
  number in the READMEs and the four-page deck was measured through it. }
function FastCascade(const R: TMRaster; const K: Single; out Rep: TFabReport;
  out MsTier1, MsTier2: Double; out Cands: Integer): Double;
var
  Rects: TArray<TFastRect>;
  T0: Double;
begin
  T0 := FastNowMs;
  Cands := FastPlan(R, Rects, Cands);
  MsTier1 := FastMsTier1;
  FastExecute(R, Rects, K, Rep, MsTier2);
  Result := FastNowMs - T0;
end;

{ the cascade on a stream, two frames deep.

  A line does not wait for frame N to be measured before frame N+1 arrives, so
  what the 7.4 ns/px budget constrains is throughput, not latency.  Tier two
  reads only its own crops - never the tier one planes - so tier two of the frame
  just planned can run on its own thread while tier one of the next frame takes
  this one.  Measured on the white band: tier one 66 ms, the largest 224 x 224
  crop 115 ms, serial 181 ms, overlapped 116 ms.  The frame price on a stream is
  therefore max(tier one, tier two) and no detector changes at all.

  The caller owns the frames; this runs Frames passes over the same raster, which
  is what a bench can do and what a line does with consecutive bands. }
{ the cascade on a stream, FastPipeDepth frames deep.

  A line does not wait for frame N to be measured before frame N+1 arrives, so
  what the 7.4 ns/px budget constrains is throughput, not latency.  Tier two
  reads only its own crops - never the tier one planes - so a frame's tier two
  can run while tier one of the next frame is being planned.  That gives
  max(tier one, tier two) and nothing better, because one frame's tier two is
  only as parallel as its crop count: the white band plans four crops, four
  threads, twelve cores asleep while the frame takes 116 ms.

  But crops of frame N and of frame N + 1 never touch either, so the unit of
  parallelism is not "the crops of a frame", it is "the crops in flight".  With
  FastPipeDepth frames allowed inside tier two at once, the white band has
  twelve crops running and the same 116 ms of work is spread over the machine.
  Measured on the white band: depth one 116 ms, depth three 52 ms.

  The caller owns the frames; this runs Frames passes over the same raster, which
  is what a bench can do and what a line does with consecutive bands.  Crops
  beyond 32 per frame use a shared band table and cannot run concurrently, so
  depth above one expects at most 32 crops. }
{$IFDEF FPC}
type
  { FPC counterpart of the inline MakeExec thread: it stores the frame's
    raster, rectangles and output pointers, so each in-flight frame writes its
    own report slot without sharing a captured loop variable. }
  TFastPipelineExecThread = class(TThread)
  private
    FR: TMRaster;
    FRc: TArray<TFastRect>;
    FK: Single;
    FRep: PFabReport;
    FMs2, FFin: PDouble;
  public
    constructor Create(const AR: TMRaster; const ARc: TArray<TFastRect>;
      const AK: Single; const ARep: PFabReport; const AMs2, AFin: PDouble);
  protected
    procedure Execute; override;
  end;

constructor TFastPipelineExecThread.Create(const AR: TMRaster;
  const ARc: TArray<TFastRect>; const AK: Single; const ARep: PFabReport;
  const AMs2, AFin: PDouble);
begin
  inherited Create(True);
  FreeOnTerminate := False;
  FR := AR;
  FRc := ARc;
  FK := AK;
  FRep := ARep;
  FMs2 := AMs2;
  FFin := AFin;
end;

procedure TFastPipelineExecThread.Execute;
var
  Ms: Double;
begin
  FastExecute(FR, FRc, FK, FRep^, Ms);
  FMs2^ := Ms;
  FFin^ := FastNowMs;
end;
{$ENDIF}

function FastPipelineRun(const R: TMRaster; const K: Single; const Frames: Integer;
  out Rep: TFabReport; out MsPerFrame: Double; out MsPlan, MsExec: Double): Integer;
var
  Rects, Next: TArray<TFastRect>;
  T0, Tp, SumPlan, SumExec: Double;
  Boxes, Depth, F, InFlight, Head, Idx: Integer;
  Th: array of TThread;
  Ms2, Fin: array of Double;
  Reps: array of TFabReport;

  { index and rectangles are parameters, not captured outer variables: a
    captured variable is one storage slot and every frame's thread would have
    read the last frame's number.  Same trap as CropThread below. }
  function MakeExec(const Idx: Integer; const Rc: TArray<TFastRect>): TThread;
  begin
{$IFDEF FPC}
    Result := TFastPipelineExecThread.Create(R, Rc, K, @Reps[Idx], @Ms2[Idx], @Fin[Idx]);
{$ELSE}
    Result := TThread.CreateAnonymousThread(
      procedure
      var
        Ms: Double;
      begin
        FastExecute(R, Rc, K, Reps[Idx], Ms);
        Ms2[Idx] := Ms;
        { the frame's own finish stamp: the rate is completion to completion,
          not queue pop to queue pop, because the pops are the throttle }
        Fin[Idx] := FastNowMs;
      end);
    Result.FreeOnTerminate := False;
{$ENDIF}
  end;
begin
  Rep.Hits := nil;
  Rep.Ok := True;
  Rep.Why := '';
  MsPerFrame := 0;
  MsPlan := 0;
  MsExec := 0;
  if Frames < 1 then
    begin
      Exit(0);
    end;

  Depth := FastPipeDepth;
  if Depth < 1 then
      Depth := 1;
  if Depth > Frames then
      Depth := Frames;

  SumPlan := 0;
  SumExec := 0;
  T0 := FastNowMs;
  Tp := T0;
  Boxes := FastPlan(R, Rects, Boxes);
  SumPlan := SumPlan + (FastNowMs - Tp);
  Result := Boxes;

  SetLength(Th, Frames);
  SetLength(Ms2, Frames);
  SetLength(Fin, Frames);
  SetLength(Reps, Frames);
  InFlight := 0;
  Head := 0;
  GPipeActive := Depth > 1;


  for F := 0 to Frames - 1 do
    begin
      { hold the queue at Depth: waiting on the oldest is the whole throttle }
      if InFlight >= Depth then
        begin
          Th[Head].WaitFor;
          Th[Head].Free;
          Th[Head] := nil;
          SumExec := SumExec + Ms2[Head];
          Inc(Head);
          Dec(InFlight);
        end;

      Idx := F;
      Ms2[Idx] := 0;
      Fin[Idx] := 0;
      Th[Idx] := MakeExec(Idx, Rects);
      Th[Idx].Start;
      Inc(InFlight);

      if F < Frames - 1 then
        begin
          { tier one of the next frame, under the measure that is running }
          Tp := FastNowMs;
          FastPlan(R, Next, Boxes);
          SumPlan := SumPlan + (FastNowMs - Tp);
          Rects := Next;
        end;
    end;

  { drain in order and hand back the last frame's report: every pass here sees
    the same raster, so any frame reports the same hits }
  while InFlight > 0 do
    begin
      Th[Head].WaitFor;
      Th[Head].Free;
      Th[Head] := nil;
      SumExec := SumExec + Ms2[Head];
      Inc(Head);
      Dec(InFlight);
    end;
  GPipeActive := False;
  Rep := Reps[Frames - 1];

  { Fill costs one frame and the drain is not a cycle either, so the rate is
    measured from the first frame to finish until the last one does: Frames - 1
    intervals. }
  if Frames > 1 then
      MsPerFrame := (Fin[Frames - 1] - Fin[0]) / (Frames - 1)
  else
      MsPerFrame := FastNowMs - T0;
  MsPlan := SumPlan / Frames;
  MsExec := SumExec / Frames;
end;
function FastBuildBand(const Base: TMRaster; const W, H: Integer): TMRaster;

  { flat field, per channel, radius 64.  Every line camera does this before it
    is allowed to call anything a defect: the lens has vignetting, the bar light
    has a falloff, and a photograph of cloth has a fold somewhere.  Without it a
    tier one high pass reports the lighting as a defect - measured: the base
    photograph carries a soft band at y 176..223 of about 0.23, louder than the
    blotch it is supposed to find. }
  procedure Flatten(const R: TMRaster; const Rad: Integer);
  var
    X, Y, C, N, V8: Integer;
    Mean, V: Double;
    Ch: Byte;
  begin
    N := R.Width * R.Height;
    EnsurePlanes(N);
    for C := 0 to 2 do
      begin
        Mean := 0;
        for Y := 0 to R.Height - 1 do
          for X := 0 to R.Width - 1 do
            begin
              case C of
                0: Ch := R.PixelRed[X, Y];
                1: Ch := R.PixelGreen[X, Y];
              else
                Ch := R.PixelBlue[X, Y];
              end;
              GLuma[Y * R.Width + X] := Ch;
              Mean := Mean + Ch;
            end;
        Mean := Mean / N;
        { the flat field is a box mean of the channel itself, so it goes through
          the same word scaled pass the detector uses; the mean comes back out in
          grey levels }
        BoxMeanFrom8(@GLuma[0], @GBox8[0], @GTmp[0], R.Width, R.Height, Rad);
        for Y := 0 to R.Height - 1 do
          for X := 0 to R.Width - 1 do
            begin
              V := GLuma[Y * R.Width + X] - GBox8[Y * R.Width + X] / 256 + Mean;
              if V < 0 then
                  V := 0;
              if V > 255 then
                  V := 255;
              V8 := Round(V);
              case C of
                0: R.PixelRed[X, Y] := V8;
                1: R.PixelGreen[X, Y] := V8;
              else
                R.PixelBlue[X, Y] := V8;
              end;
            end;
      end;
  end;

  { mirror, not repeat.  Repeating an 800 px photograph thirteen times across an
    8192 px line leaves a hard value step every 800 px; a high pass sees thirteen
    seams and calls them defects.  Mirroring keeps the value continuous at the
    join.

    What mirroring does not do is make the band stationary: the same cloth
    feature appears once per 1600 px of mirror period, so a 32 px streak in the
    photograph is ten boxes on an 8192 px band.  Measured on denim, ten of the
    thirteen boxes sit on the photograph's own vertical streaks, at source
    columns 448..479, and the tenth is the first one again.  That is the
    fixture's repetition, not a detector fault, and it is why the box count on a
    tiled band is read as "per 8192 px of one photograph repeated", never as a
    defect rate. }
  function Mirror(const I, N: Integer): Integer;
  var
    P: Integer;
  begin
    P := I mod (2 * N);
    if P < 0 then
        P := P + 2 * N;
    if P >= N then
        P := 2 * N - 1 - P;
    Result := P;
  end;

var
  X, Y, Sx, Sy: Integer;
  Lx, Ly: Integer;
  Work: TMRaster;
begin
  Work := NewRaster;
  try
    Work.SetSize(Base.Width, Base.Height, TRColor($FF000000));
    for Y := 0 to Base.Height - 1 do
      for X := 0 to Base.Width - 1 do
        begin
          Work.PixelRed[X, Y] := Base.PixelRed[X, Y];
          Work.PixelGreen[X, Y] := Base.PixelGreen[X, Y];
          Work.PixelBlue[X, Y] := Base.PixelBlue[X, Y];
        end;
    Flatten(Work, 64);

    Result := NewRaster;
    Result.SetSize(W, H, TRColor($FF000000));
    for Y := 0 to H - 1 do
      begin
        Sy := Mirror(Y, Work.Height);
        for X := 0 to W - 1 do
          begin
            Sx := Mirror(X, Work.Width);
            Result.PixelRed[X, Y] := Work.PixelRed[Sx, Sy];
            Result.PixelGreen[X, Y] := Work.PixelGreen[Sx, Sy];
            Result.PixelBlue[X, Y] := Work.PixelBlue[Sx, Sy];
          end;
      end;
  finally
    Work.Free;
  end;

  BandTruthCount := 3;
  FabPlantBlotch(Result, W div 7, H div 2, 34, 0.24, 0.06, 11);
  BandTruth[0].X := W div 7;
  BandTruth[0].Y := H div 2;
  BandTruth[0].R := 34;
  BandTruth[0].Family := ffBlotch;
  FabPlantHole(Result, W * 9 div 20, H div 3, 15, 7);
  BandTruth[1].X := W * 9 div 20;
  BandTruth[1].Y := H div 3;
  BandTruth[1].R := 15;
  BandTruth[1].Family := ffHole;
  FabPlantBump(Result, W * 17 div 20, H * 2 div 3, 42, 0.55, 1);
  BandTruth[2].X := W * 17 div 20;
  BandTruth[2].Y := H * 2 div 3;
  BandTruth[2].R := 42;
  BandTruth[2].Family := ffBump;

  { two lines, planted the way a loom plants them: a stopped warp end, three
    pixels wide and running most of the band; and a thick pick, four rows
    across the full width.  Both are what an inspector marks most often, and
    neither is a blob. }
  FastLineCount := 2;
  Lx := W * 13 div 20;
  for Y := 0 to H - 1 do
    for X := Lx - 1 to Lx + 1 do
        Result.PixelRed[X, Y] := Round(Result.PixelRed[X, Y] * 0.72);
  FastLineTruth[0].Axis := 0;
  FastLineTruth[0].Pos := Lx;
  FastLineTruth[0].Width := 3;

  Ly := H - 18;
  for Y := Ly to Ly + 3 do
    for X := 0 to W - 1 do
        Result.PixelRed[X, Y] := Round(Result.PixelRed[X, Y] * 0.80);
  FastLineTruth[1].Axis := 1;
  FastLineTruth[1].Pos := Ly;
  FastLineTruth[1].Width := 4;
end;

function FastLineCovered: Integer;
var
  I, K: Integer;
begin
  Result := 0;
  for I := 0 to FastLineCount - 1 do
      for K := 0 to High(FastStreaks) do
          if (FastStreaks[K].Axis = FastLineTruth[I].Axis) and
             (FastLineTruth[I].Pos + 4 >= FastStreaks[K].A) and
             (FastLineTruth[I].Pos - 4 <= FastStreaks[K].B) then
            begin
              Inc(Result);
              Break;
            end;
end;

function FastCovered(const Rep: TFabReport): Integer;
var
  I, K: Integer;
begin
  Result := 0;
  for I := 0 to BandTruthCount - 1 do
      for K := 0 to High(Rep.Hits) do
          if (Rep.Hits[K].Family = BandTruth[I].Family) and
             (Abs(Rep.Hits[K].Cx - BandTruth[I].X) <= BandTruth[I].R + 24) and
             (Abs(Rep.Hits[K].Cy - BandTruth[I].Y) <= BandTruth[I].R + 24) then
            begin
              Inc(Result);
              Break;
            end;
end;

procedure FreePool;
var
  I: Integer;
begin
  for I := 0 to High(GPool) do
    begin
      GPool[I].Terminate;
      GPool[I].Kick;
    end;
  for I := 0 to High(GPool) do
    begin
      GPool[I].WaitFor;
      GPool[I].Free;
      GPool[I] := nil;
    end;
  GPool := nil;
end;

initialization
  { measured: bit identical, and 1.4x slower.  The two box means are compute
    bound, not bus bound, so folding four passes into one sweep buys nothing and
    the halo recompute costs more than it saves.  Kept behind FASTFUSE=1 for the
    record; the four pass path is the one the numbers come from. }
{$IFDEF FPC}
  FastFuse := SysUtils.GetEnvironmentVariable('FASTFUSE') = '1';
  FastVRing := SysUtils.GetEnvironmentVariable('FASTRING') = '1';
{$ELSE}
  FastFuse := GetEnvironmentVariable('FASTFUSE') = '1';
  FastVRing := GetEnvironmentVariable('FASTRING') = '1';
{$ENDIF}
  GCropSec := TCriticalSection.Create;
  GFastBandSec := TCriticalSection.Create;

finalization
  FreePool;
  FreeAndNil(GFastBandSec);
  FreeAndNil(GCropSec);

end.
