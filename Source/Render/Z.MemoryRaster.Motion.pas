{ ****************************************************************************** }
{ * Z.MemoryRaster.Motion                                                    * }
{ * Block based motion analysis, motion estimation/compensation and a         * }
{ * skip / inter / intra block codec for TMRaster frame sequences.            * }
{ ****************************************************************************** }
{
  POSITION IN THE LIBRARY
  -------------------------------------------------------------------------
  This unit is the motion layer of the Z raster library.  It only works on
  TMRaster instances and on byte planes: no window, no thread scheduling of
  its own, no file access.  Two consumers exist:

    TMotion          analysis.  Reduces a frame to a block grid of averaged
                     luma, compares two grids into a TMorphologyBinaryzation
                     "changed blocks" mask, paints grid/mask back into a
                     raster, estimates motion vectors between two frames,
                     compensates motion, draws the vector field for
                     inspection and reports a scene change score.

    TMotionDataPool  storage.  Codes one frame at a time into a self
                     describing bitstream and keeps only what changed.  The
                     pool owns the reconstructed reference frame, therefore
                     the caller does not have to keep "the previous frame"
                     around (the legacy implementation required exactly that
                     and produced uninitialised memory when it was missing).

  BUGS OF THE LEGACY IMPLEMENTATION, ALL FIXED HERE
  -------------------------------------------------------------------------
    1. ComputeMotionBlock read ScanLine[Y] inside the row loop instead of
       ScanLine[j]: every row of a block accumulated the first row.  Block
       means were wrong for every non uniform block.
    2. The same routine divided by BlockSize^2 for edge blocks whose area is
       clipped, and quantised luma to 16 levels (Trunc(g / 15.9375) * f),
       which destroyed the small differences motion detection depends on.
    3. Reset divided by BlockSize without a guard (division by zero).
    4. ExtractBlock passed the 0..255 mean into RColorF(), which expects
       0..1 floats, so every block was painted white.
    5. SaveToStream never wrote the "motion" magic that CanLoad expected,
       so CanLoad could never succeed.
    6. PatchRaster called raster.SetSize() - which does not clear memory -
       and then pasted only the stored blocks, leaving heap garbage in every
       untouched area.
    7. Blocks were stored whole and pasted at their own position: a moving
       object was stored twice (old and new place), no motion vector existed,
       and the codec could not exploit prediction at all.
    8. Block positions and counts were stored in Word, which overflows for
       large frames with small blocks.
    9. BuildDiffData called FPCParallelFor(0, Length(XYCoord) - 1) with -1
       when nothing changed.
   10. PatchRaster allocated one TMRaster plus one compressed stream per
       block, per frame.
   11. The reconstruction depended on the reference state of the caller's
       raster, so a saved P frame could not be decoded on its own and
       mismatch was never detected.

  WHAT IS BORROWED FROM H.264 / H.265
  -------------------------------------------------------------------------
    * Luma plane motion estimation with an SAD cost, exactly like H.264 /
      H.265 inter prediction works on the Y plane only.
    * Motion vector predictors: H.264 median predictor (left, top, top-right)
      plus a temporally co-located seed, in the spirit of H.265 AMVP.
    * Hierarchical search: a coarse square scan of the whole window with step
      4 (the H.265 TZSearch idea), then a halving point refinement
      (step 2 then 1, re-centred after every accepted move), then half and
      quarter sample rings.  Early termination on a zero cost, and - only
      when the caller allows it - on "good enough to skip".  msmExhaustive
      replaces all of it with a full window search, the accuracy mode.
    * Quarter sample motion vectors and H.264 shaped separable luma
      interpolation: 6 tap kernel [-1,5,-20,20,-5,1]/32 for half samples,
      bilinear averaging for quarter samples.
    * Chroma prediction at 1/8 chroma sample resolution with bilinear
      filtering and a luma vector scaled by 1/2, following the H.264 4:2:0
      rules.
    * Skip mode: a block whose prediction is good enough costs one byte, or
      is folded into a skip run (the H.264 skip_run idea).
    * Intra escape: when the residual leaves the signed 8 bit range (or when
      prediction is pointless) the block is coded standalone, so the
      reconstruction of that block is exact and drift cannot accumulate.
    * Reference frame signature (a decoded picture hash): a P frame decoded
      against the wrong reference fails loudly instead of producing silent
      garbage.
    * Key frame / P frame structure plus a scene change helper that tells the
      caller when a new key frame should be inserted.

  DELIBERATE SIMPLIFICATIONS (documented, not hidden)
  -------------------------------------------------------------------------
    * P frames only: one reference, no B frames, no multi reference list.
    * No in-loop deblocking filter.  The estimator supports 8x8 partitions
      for analysis, the codec codes one motion vector per block.
    * Chroma is coded at 4:2:0 with signed 8 bit residuals, luma at full
      resolution.  Residuals are not entropy coded beyond one zlib pass per
      frame.
    * The interpolator is H.264 shaped but not bit exact: half samples use
      the 6 tap kernel, quarter samples use the bilinear averaging of the
      standard, intermediate rounding is ours.
    * Intra blocks store the raw planes, there is no directional intra
      prediction.

  BITSTREAM, VERSION 2 (little endian)
  -------------------------------------------------------------------------
    off  size  field
      0     4  magic 'Z','M','R','M'
      4     1  version
      5     1  flags: bit0 key frame, bit1 reference embedded
      6     1  codec: 0 luma only, 1 YUV420, 2 YUV420 + zlib payload
      7     1  block size
      8     2  block grid width
     10     2  block grid height
     12     4  frame width
     16     4  frame height
     20     8  reference plane signature (0 for a key frame)
     28     4  embedded reference size in bytes (0 when absent)
     32     4  stored payload size in bytes
     36   ...  embedded reference (Y plane, U plane, V plane; zlib for codec 2)
        ...   payload (zlib when codec 2)

    The payload is a sequence of block records in raster order:
      0x00                        skip: motion vector = predictor, no data
      0x01  i16 i16 u32 bytes...  inter: MV delta, then Y (and U, V) residual
      0x02  u32 bytes...          intra: Y, U, V samples of the block
      0xFF  u16 count             skip run of <count> blocks

    Residual samples are stored as (signed residual + 128).  Blocks whose
    residual cannot be represented in that range are coded intra instead.

  DEFECTS THIS REWRITE ITSELF HAD, FOUND BY ITS OWN TEST SUITE
  -------------------------------------------------------------------------
  Kept here on purpose: each of them was invisible in a "does it run" check
  and only showed up as a wrong number in a measurement.  They are the reason
  the suite asserts bit exact reconstruction and costs, not just success.

    A. The inverse colour matrix used 113/32 for the blue coefficient, i.e.
       the value that belongs to the 1.772 factor when divided by 64.  Red and
       green round tripped fine, blue was off by up to 43 levels, and every
       PSNR in the codec tests was 17..19 dB.  Correct coefficient: 57/32.
    B. The search evaluated the predictor first and skipped the whole coarse
       scan when its cost was under the skip threshold.  For the codec that is
       a legitimate speed up, for the analysis estimator it meant "returns
       whatever the predictor was".  Now EarlyExit controls it and analysis
       mode runs the scan.
    C. The refinement window was a fixed +-2 box around the coarse best.  On a
       spiky cost surface (an exact translation of a smooth image costs 0 only
       at the exact offset) the coarse best can be three samples away, so the
       box could not reach the minimum.  Replaced by the halving refinement.
    D. The self check of a coded block was read from an uninitialised local
       Boolean, so the encoder reported dozens of impossible mismatches.  The
       check now starts exact=True and is split into luma and chroma.
    E. LoadFromStream copied the stream's reference signature over the pool's
       own one, so the strict reference check compared the header against
       itself and could never fire.  The pool's signature now only ever
       describes the reference it really holds.
    F. With an embedded reference the decoder adopted it and only then checked
       the signature - again a comparison that could not fail.  It now checks
       the reference it already holds before replacing it, and separately
       verifies that the decoded reference bytes hash to what the encoder
       wrote.
}

unit Z.MemoryRaster.Motion;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses Z.Core,
{$IFDEF FPC}
  Z.FPC.GenericList,
{$ENDIF FPC}
  Z.PascalStrings,
  Z.MemoryStream,
  Z.UnicodeMixedLib,
  Z.Geometry2D,
  Z.MemoryRaster,
  Z.DrawEngine;

const
  { Bitstream magic, written and compared byte by byte. }
  MOTION_STREAM_MAGIC: array [0 .. 3] of Byte = (Ord('Z'), Ord('M'), Ord('R'), Ord('M'));
  MOTION_STREAM_VERSION = 2;
  { Fixed header size, see the bitstream layout above. }
  MOTION_HEADER_SIZE = 36;

  { Block record markers inside the payload. }
  MOTION_BLOCK_SKIP = $00;
  MOTION_BLOCK_INTER = $01;
  MOTION_BLOCK_INTRA = $02;
  MOTION_BLOCK_SKIP_RUN = $FF;

  { Header flag bits. }
  MOTION_FLAG_KEY_FRAME = $01;
  MOTION_FLAG_REFERENCE = $02;

  { Motion vectors are quarter luma samples (H.264), chroma eighth samples. }
  MOTION_MV_SCALE = 4;
  MOTION_CHROMA_SCALE = 8;

  { H.264 half sample luma kernel: DC gain 32, linear phase preserving. }
  MOTION_TAP6: array [0 .. 5] of Integer = (1, -5, 20, 20, -5, 1);

type
  { Motion vector precision the estimator may use. }
  TMVUnit = (mvuFullPel, mvuHalfPel, mvuQuarterPel);

  { Search strategy.
      msmFast        H.265 TZSearch style coarse scan plus a halving point
                     refinement; cheap and good enough for coding, where a
                     block that is slightly off only costs a few residual bits
      msmExhaustive  evaluates every integer position of the window; the
                     accuracy mode, H.264 full search / x264 --me esa }
  TMotionSearchMode = (msmFast, msmExhaustive);

  { Block partitioning used by the analysis estimator.
      mop16x16  one vector per block (what the codec always uses)
      mop8x8    four independent vectors, H.264 P_8x8 style; needs a block
                size >= 16, each sub block is BlockSize / 2 wide }
  TMotionPartition = (mop16x16, mop8x8);

  { Payload coding mode of TMotionDataPool. }
  TMotionCodecMode = (mcmLumaOnly,   { luma residual only, chroma predicted }
    mcmYUV420,                       { Y full, U/V half resolution, raw }
    mcmYUV420Z);                     { as mcmYUV420 with zlib payload }

  { Reconstruction mode of one coded block. }
  TMotionBlockMode = (mobmSkip, mobmInter, mobmIntra);

  { Legacy storage selector, kept for source compatibility:
      meGrayscale  -> mcmLumaOnly
      meColor255   -> mcmYUV420
      meYUV422     -> mcmYUV420
      meOptiYUV422 -> mcmYUV420Z }
  TMotionEncrypt = (meColor255, meGrayscale, meYUV422, meOptiYUV422);

  { One motion vector.  X/Y are displacements in quarter luma samples, SAD is
    the matching cost measured at the final position. }
  TMotionVector = record
  public
    X, Y: Integer;
    SAD: Int64;
    Valid: Boolean;
    procedure Clear;
    function IsZero: Boolean;
    function PixelX: Integer;
    function PixelY: Integer;
  end;

  PMotionVector = ^TMotionVector;
  TMotionVectorArray = array of TMotionVector;

  { One 8 bit plane.  Luma planes hold Y at frame resolution, chroma planes
    hold U or V at half resolution.  All sampling is edge clamped, which is
    the equivalent of the padded reference frame a real codec keeps. }
  TMotionPlane = class(TCore_Object_Intermediate)
  private
    FBits: PByteBuffer;
    FWidth, FHeight: Integer;
  public
    constructor Create;
    destructor Destroy; override;
    procedure SetSize(W, H: Integer);
    procedure SetSizeAndClear(W, H: Integer);
    procedure Clear;
    procedure SwapData(dest: TMotionPlane);
    procedure BuildLuma(raster: TRaster);
    procedure Assign(Source: TMotionPlane);
    function GetClamped(X, Y: Integer): Byte; {$IFDEF INLINE_ASM}inline;{$ENDIF INLINE_ASM}
    function Interp_H(X, Y, Phase: Integer): Integer;
    function Interp_V2(X, Y, PhaseH: Integer): Integer;
    function Sample(X, Y, FX, FY: Integer): Integer;
    function SampleEighth(X, Y, MVX, MVY: Integer): Integer;
    function Signature: UInt64;
    function MemorySize: Int64;
    property Width: Integer read FWidth;
    property Height: Integer read FHeight;
    property Bits: PByteBuffer read FBits;
  end;

  { Block grid of motion vectors.  SubCount is 1 (mop16x16) or 4 (mop8x8);
    sub block order is top-left, top-right, bottom-left, bottom-right.  The
    field doubles as the temporal predictor map of the codec, therefore
    Predictor() depends on the field content only. }
  TMotionVectorField = class(TCore_Object_Intermediate)
  private
    FBlockWidth, FBlockHeight, FBlockSize, FSubCount: Integer;
    FPartition: TMotionPartition;
    FBits: TMotionVectorArray;
    function IndexOf(bx, by, sub: Integer): Integer; {$IFDEF INLINE_ASM}inline;{$ENDIF INLINE_ASM}
  public
    constructor Create;
    procedure Reset(BlockWidth_, BlockHeight_, BlockSize_: Integer; Partition_: TMotionPartition);
    procedure Clear;
    procedure Assign(Source: TMotionVectorField);
    function InRange(bx, by: Integer): Boolean;
    function GetVector(bx, by: Integer): TMotionVector;
    procedure SetVector(bx, by: Integer; const v: TMotionVector);
    function GetSubVector(bx, by, sub: Integer): TMotionVector;
    procedure SetSubVector(bx, by, sub: Integer; const v: TMotionVector);
    procedure GetSubOrigin(sub: Integer; out ox, oy, sbs: Integer);
    function Predictor(bx, by: Integer): TMotionVector;
    function ValidCount: Integer;
    function MemorySize: Int64;
    property BlockWidth: Integer read FBlockWidth;
    property BlockHeight: Integer read FBlockHeight;
    property BlockSize: Integer read FBlockSize;
    property SubCount: Integer read FSubCount;
    property Partition: TMotionPartition read FPartition;
    property Vector[bx, by: Integer]: TMotionVector read GetVector write SetVector; default;
  end;

  { Aggregated result of one estimation pass. }
  TMotionStats = record
    SubBlockCount, SkipCount, InvalidCount: Integer;
    TotalSAD: Int64;
    procedure Reset;
    function MeanSAD: Double;
  end;

  { Block geometry, estimator configuration and the legacy block grid
    analysis helpers.  Every estimation entry point uses temporal predictors
    only (previous frame vector map), so each block is independent and the
    result is bit identical no matter how the rows are scheduled. }
  TMotion = class(TCore_Object_Intermediate)
  private
    FWidth, FHeight: Integer;
    FPixelWidth, FPixelHeight: Integer;
    FBlockSize: Byte;
    FLocalParallel: Boolean;
    FSearchRange: Byte;
    FMVUnit: TMVUnit;
    FPartition: TMotionPartition;
    FUsePredictors: Boolean;
    FSubPelRefine: Boolean;
    FSkipSADPerPixel: TGeoFloat;
    FEarlyExit: Boolean;
    FSearchMode: TMotionSearchMode;
    FLastStats: TMotionStats;
    FScratchRef, FScratchCur: TMotionPlane;
    function GetScratchRef: TMotionPlane;
    function GetScratchCur: TMotionPlane;
    procedure Estimate_Row(RefPlane, CurPlane: TMotionPlane;
      PrevField, Field: TMotionVectorField; const by: Integer);
  public
    constructor Create;
    destructor Destroy; override;

    { Legacy entry point: Width_/Height_ are pixel sizes, BlockSize_ is the
      square block edge, the grid is ceil(size / BlockSize). }
    procedure Reset(const Width_, Height_: Integer; const BlockSize_: Byte);

    { ---- legacy block grid analysis, semantics kept, bugs fixed ---- }
    function ComputeMotionBlock(raster: TRaster; X, Y: Integer): TMorphomaticsValue;
    procedure BuildBlockRaster(raster: TRaster; buff: TMorphomatics); overload;
    function BuildBlockRaster(raster: TRaster): TMorphomatics; overload;
    procedure ExtractBlock(BlockBuff_: TMorphomatics; Output: TRaster);
    procedure ComputeMotionDiff(refBlock, currentBlock: TMorphomatics;
      Convolution: Integer; DiffFact: TMorphomaticsValue;
      MotionDiff: TMorphologyBinaryzation);
    procedure ExtractMotionDiff(MotionDiff: TMorphologyBinaryzation;
      Color: TRColor; Output: TRaster);

    { ---- luma plane and motion estimation ---- }
    procedure BuildLuma(raster: TRaster; Plane: TMotionPlane);
    function SkipThreshold(w, h: Integer): Int64;
    function SearchBlock(RefPlane, CurPlane: TMotionPlane;
      bx, by, w, h: Integer; const PMV, SeedMV: TMotionVector;
      out Best: TMotionVector): Boolean;
    function EstimateLuma(RefPlane, CurPlane: TMotionPlane;
      PrevField, Field: TMotionVectorField; Partition_: TMotionPartition): Boolean;
    function EstimateMotion(RefRaster, CurRaster: TRaster;
      PrevField, Field: TMotionVectorField): Boolean;
    function EstimateCoding(RefRaster, CurRaster: TRaster;
      PrevField, Field: TMotionVectorField): Boolean;

    { ---- diagnostics ---- }
    procedure DrawMotionField(Field: TMotionVectorField; Output: TRaster;
      Color: TRColor; Scale: TGeoFloat; DrawGrid: Boolean);
    function SceneChangeScore(RefRaster, CurRaster: TRaster): TGeoFloat;
    function IsSceneChanged(RefRaster, CurRaster: TRaster; Threshold: TGeoFloat): Boolean;

    property Width: Integer read FWidth;
    property Height: Integer read FHeight;
    property PixelWidth: Integer read FPixelWidth;
    property PixelHeight: Integer read FPixelHeight;
    property BlockSize: Byte read FBlockSize;
    property LocalParallel: Boolean read FLocalParallel write FLocalParallel;
    { Integer pel search radius around the predictor, 0 disables the search. }
    property SearchRange: Byte read FSearchRange write FSearchRange;
    property MVUnit: TMVUnit read FMVUnit write FMVUnit;
    property Partition: TMotionPartition read FPartition write FPartition;
    property UsePredictors: Boolean read FUsePredictors write FUsePredictors;
    property SubPelRefine: Boolean read FSubPelRefine write FSubPelRefine;
    { Mean absolute luma error per pixel that a skipped block may keep. }
    property SkipSADPerPixel: TGeoFloat read FSkipSADPerPixel write FSkipSADPerPixel;
    { Stop searching as soon as the cost is low enough for the block to be
      skipped.  Keep it on for coding (it saves most of the work), turn it off
      when the caller wants the most accurate vector instead. }
    property EarlyExit: Boolean read FEarlyExit write FEarlyExit;
    { Fast heuristic search (default) or exhaustive window search. }
    property SearchMode: TMotionSearchMode read FSearchMode write FSearchMode;
    property LastStats: TMotionStats read FLastStats;
  end;

  { Statistics of the last coded frame.  SSE is measured in the YUV domain
    (Y at full weight, U and V one weight per subsampled sample).
    MismatchBlocks counts coded blocks whose reconstruction is not exact; it
    must stay zero, because a coded block carries the full residual (a block
    whose residual does not fit the signed range is coded as intra instead).
    Only skipped blocks are allowed to differ, which is exactly what SSE
    measures. }
  TMotionPoolStats = record
    KeyFrame, AutoKeyFrame, HintIgnored: Boolean;
    BlockCount, SkipCount, InterCount, IntraCount: Integer;
    PayloadSize, StreamSize, ReferenceSize: Int64;
    SSE: Int64;
    MismatchBlocks, MismatchLuma, MismatchChroma: Integer;
    procedure Reset;
  end;

  { Legacy per block record, kept so that old code declaring PMotionData still
    compiles.  TMotionDataPool no longer stores such records: blocks live
    inside the frame bitstream. }
  TMotionData = record
    X, Y: Word;
    mFormat: TRasterSaveFormat;
    mStream: TMS64;
  end;

  PMotionData = ^TMotionData;
  TMotionDataPool_Decl = TGenericsList<PMotionData>;

  { Parsed bitstream header, exposed for diagnostics. }
  TMotionFrameHeader = record
    Version, Flags, Codec, BlockSize: Byte;
    GridWidth, GridHeight: Integer;
    FrameWidth, FrameHeight: Integer;
    ReferenceSignature: UInt64;
    ReferenceSize, PayloadSize: Integer;
    KeyFrame, ReferenceEmbedded: Boolean;
  end;

  { One frame block codec (P frame style) for TMRaster sequences.

      encode: pool.BuildDiffData(KeyFrame, MotionDiff, Motion, frame)
      decode: pool.PatchRaster(outFrame)

    The pool owns the previous reconstructed frame, so PatchRaster does not
    depend on the content of the raster passed by the caller, and a second
    PatchRaster reuses the decoded planes instead of decoding twice.

    A P frame needs a reference.  When the pool has none the frame is
    promoted to a key frame (AutoKeyFrameOnMissingReference) instead of
    failing, and Stats.AutoKeyFrame reports it. }
  TMotionDataPool = class(TCore_Object_Intermediate)
  private
    FLocalParallel: Boolean;
    FCodec: TMotionCodecMode;
    FIncludeReference: Boolean;
    FStrictReferenceCheck: Boolean;
    FAutoKeyFrameOnMissingReference: Boolean;

    FEncoded: TMS64;        { complete bitstream of the current frame }
    FPayload: TMS64;        { raw (uncompressed) block records }
    FPayloadStored: TMS64;  { stored form of FPayload, maybe compressed }
    FRefRaw: TMS64;         { raw serialized reference planes }
    FRefStored: TMS64;      { stored form of FRefRaw, maybe compressed }

    FRefY, FRefU, FRefV: TMotionPlane;     { reference frame }
    FNextY, FNextU, FNextV: TMotionPlane;  { frame being built }
    FSrcY, FSrcU, FSrcV: TMotionPlane;     { encoder source planes }
    FPredY, FPredU, FPredV: TMotionPlane;  { per block prediction scratch }

    FEstField: TMotionVectorField;         { estimator result of this frame }
    FPrevMV, FCurMV: TMotionVectorField;   { temporal predictor state }

    FFrameWidth, FFrameHeight, FBlockSize: Integer;
    FGridW, FGridH: Integer;
    FKeyFrame, FDecoded: Boolean;
    FRefValid: Boolean;
    FRefSignature: UInt64;
    FStats: TMotionPoolStats;
    FCodedMask: array of Boolean;
    FBlockBuf: array of Byte;

    function GetEncrypt: TMotionEncrypt;
    procedure SetEncrypt(const Value: TMotionEncrypt);
    function GetStreamSize: Int64;

    procedure Prepare_Planes;
    procedure Build_Source_Planes(raster: TRaster);
    procedure Build_Reference_Bytes;
    procedure Load_Reference_Bytes;
    function Predictor_Of(bx, by: Integer): TMotionVector;
    function Block_SAD_To_Source(bx, by, w, h: Integer; const MV: TMotionVector): Int64;
    procedure Write_Block_Record(Mode: TMotionBlockMode; const MV, PMV: TMotionVector;
      const Size: Integer);
    function Code_Intra(bx, by, w, h: Integer; const PMV: TMotionVector): TMotionBlockMode;
    function Code_Inter(bx, by, w, h: Integer; const PMV, MV: TMotionVector): TMotionBlockMode;
    procedure Apply_Block(bx, by, w, h: Integer; Mode: TMotionBlockMode;
      const MV: TMotionVector; data: PByteBuffer; const dataLen: Integer);
    procedure Accumulate_SSE(bx, by, w, h: Integer; CheckChroma: Boolean;
      var LumaExact, ChromaExact: Boolean);
    procedure Note_Block(bx, by, w, h: Integer; Coded, CheckChroma: Boolean);
    procedure Flush_Skip_Run(var Run: Integer);
    function Parse_Header(stream: TMS64; out Hdr: TMotionFrameHeader): Boolean;
    procedure Read_Stored_Payload(const Offset, Size: Integer);
    procedure Decode_Frame;
    procedure Mark_Coded(bx, by: Integer);
  public
    constructor Create;
    destructor Destroy; override;

    class function CanLoad(stream: TMS64): Boolean;
    { Append the current frame at the stream position. }
    procedure SaveToStream(stream: TMS64);
    { Read one frame starting at the current stream position; the position is
      left right after the frame, so several frames can share one stream. }
    procedure LoadFromStream(stream: TMS64);
    { Drop the current frame, keep the codec reference (frame chain intact). }
    procedure Clean;
    { Drop the current frame and the reference / temporal predictor state. }
    procedure ResetCodec;

    procedure BuildDiffData(KeyFrame_: Boolean; MotionDiff: TMorphologyBinaryzation;
      Motion: TMotion; raster: TRaster);
    procedure PatchRaster(raster: TRaster; drawState_: Boolean;
      StateColor_: TRColor; stateRaster_: TRaster); overload;
    procedure PatchRaster(raster: TRaster); overload;
    function Header: TMotionFrameHeader;

    property LocalParallel: Boolean read FLocalParallel write FLocalParallel;
    { Legacy selector mapped onto Codec, see TMotionEncrypt. }
    property Encrypt: TMotionEncrypt read GetEncrypt write SetEncrypt;
    property Codec: TMotionCodecMode read FCodec write FCodec;
    { Embed the reference planes into the bitstream so that a P frame can be
      decoded without its key frame.  Off by default: a normal key/P chain
      does not need it. }
    property IncludeReference: Boolean read FIncludeReference write FIncludeReference;
    { Refuse to decode a P frame whose stored reference signature does not
      match the pool reference.  Keep it on unless you know better. }
    property StrictReferenceCheck: Boolean read FStrictReferenceCheck write FStrictReferenceCheck;
    { Promote a P frame that has no reference to a key frame instead of
      raising. }
    property AutoKeyFrameOnMissingReference: Boolean read FAutoKeyFrameOnMissingReference
      write FAutoKeyFrameOnMissingReference;

    property FrameWidth: Integer read FFrameWidth;
    property FrameHeight: Integer read FFrameHeight;
    property BlockSize: Integer read FBlockSize;
    property KeyFrame: Boolean read FKeyFrame;
    property Decoded: Boolean read FDecoded;
    property ReferenceValid: Boolean read FRefValid;
    property ReferenceSignature: UInt64 read FRefSignature;
    property StreamSize: Int64 read GetStreamSize;
    property Stats: TMotionPoolStats read FStats;
    { Motion vectors of the last encoded frame (estimator result). }
    property MotionField: TMotionVectorField read FEstField;
  end;

function Motion_Reference_Signature(Y, U, V: TMotionPlane): UInt64;
procedure Motion_YUV420_To_Raster(PlaneY, PlaneU, PlaneV: TMotionPlane; raster: TRaster);
{ Public form of the colour transform the codec uses, exposed so that the
  invertibility of the pair can be tested directly. }
procedure Motion_Color_To_YUV(const C: TRColor; out Luma, Cb, Cr: Byte);
function Motion_YUV_To_Color(const Luma, Cb, Cr: Byte): TRColor;

implementation

{ ****************************************************************************** }
{ * numeric helpers                                                            * }
{ ****************************************************************************** }

function Motion_Clamp_Byte(const v: Integer): Byte; {$IFDEF INLINE_ASM}inline;{$ENDIF INLINE_ASM}
begin
  if v < 0 then
      Result := 0
  else if v > 255 then
      Result := 255
  else
      Result := v;
end;

{ Floor division that also works for negative values: Pascal "div" truncates
  towards zero, which would break the fractional phase extraction. }
function Motion_Floor_Div(const v, d: Integer): Integer; {$IFDEF INLINE_ASM}inline;{$ENDIF INLINE_ASM}
begin
  if v >= 0 then
      Result := v div d
  else
      Result := -(((-v) + d - 1) div d);
end;

function Motion_Round_Div(const v, d: Integer): Integer; {$IFDEF INLINE_ASM}inline;{$ENDIF INLINE_ASM}
begin
  if v >= 0 then
      Result := (v + (d div 2)) div d
  else
      Result := -(((-v) + (d div 2)) div d);
end;

function Motion_Median3(const a, b, c: Integer): Integer;
var
  mn, mx: Integer;
begin
  mn := a;
  if b < mn then
      mn := b;
  if c < mn then
      mn := c;
  mx := a;
  if b > mx then
      mx := b;
  if c > mx then
      mx := c;
  Result := a + b + c - mn - mx;
end;

function Motion_Min(const a, b: Integer): Integer; {$IFDEF INLINE_ASM}inline;{$ENDIF INLINE_ASM}
begin
  if a < b then
      Result := a
  else
      Result := b;
end;

{ BT.601 style full range luma, used by the analysis grid and by the codec. }
function Motion_RGB_To_Y(const C: TRColor): Byte;
var
  e: TRColorEntry;
begin
  e := TRColorEntry(C);
  Result := Motion_Clamp_Byte((77 * Integer(e.R) + 150 * Integer(e.G) + 29 * Integer(e.B) + 128) div 256);
end;

procedure Motion_RGB_To_UV(const C: TRColor; var U, V: Integer);
var
  e: TRColorEntry;
  r, g, b: Integer;
begin
  e := TRColorEntry(C);
  r := e.R;
  g := e.G;
  b := e.B;
  U := Motion_Clamp_Byte(((-43 * r - 85 * g + 128 * b + 128) div 256) + 128);
  V := Motion_Clamp_Byte(((128 * r - 107 * g - 21 * b + 128) div 256) + 128);
end;

procedure Motion_YUV_To_RGB(const Y, U, V: Integer; var R, G, B: Byte);
var
  c, d, e: Integer;
begin
  c := Y;
  d := U - 128;
  e := V - 128;
  { BT.601 inverse, scaled by 32: 1.402, 0.344, 0.714 and 1.772 }
  R := Motion_Clamp_Byte(c + Motion_Round_Div(45 * e, 32));
  G := Motion_Clamp_Byte(c - Motion_Round_Div(11 * d + 23 * e, 32));
  B := Motion_Clamp_Byte(c + Motion_Round_Div(57 * d, 32));
end;

function Motion_Plane_Hash(Plane: TMotionPlane): UInt64;
const
  FNV_OFFSET: UInt64 = 14695981039346656037;
  FNV_PRIME: UInt64 = 1099511628211;
var
  i, n: Integer;
begin
  Result := FNV_OFFSET;
  if (Plane = nil) or (Plane.Bits = nil) then
    begin
      Result := (Result xor 1) * FNV_PRIME;
      Exit;
    end;
  n := Plane.Width * Plane.Height;
  for i := 0 to n - 1 do
      Result := (Result xor UInt64(Plane.Bits^[i])) * FNV_PRIME;
  { mix the geometry in so differently shaped planes cannot collide }
  Result := (Result xor UInt64(Plane.Width)) * FNV_PRIME;
  Result := (Result xor UInt64(Plane.Height)) * FNV_PRIME;
end;

{ Signature of the reference picture (Y, U and V combined).  A P frame stores
  it and the decoder verifies its own reference against it. }
function Motion_Reference_Signature(Y, U, V: TMotionPlane): UInt64;
begin
  Result := Motion_Plane_Hash(Y) xor (Motion_Plane_Hash(U) * 3) xor (Motion_Plane_Hash(V) * 7);
end;

{ Public form of the exact colour transform used by the codec.  Exposing the
  pair lets a caller (and the test suite) verify that the forward and inverse
  transforms agree, which is what keeps the decoder colours faithful. }
procedure Motion_Color_To_YUV(const C: TRColor; out Luma, Cb, Cr: Byte);
var
  u, v: Integer;
begin
  Luma := Motion_RGB_To_Y(C);
  Motion_RGB_To_UV(C, u, v);
  Cb := Byte(u);
  Cr := Byte(v);
end;

function Motion_YUV_To_Color(const Luma, Cb, Cr: Byte): TRColor;
var
  r, g, b: Byte;
begin
  Motion_YUV_To_RGB(Integer(Luma), Integer(Cb), Integer(Cr), r, g, b);
  Result := RColor(r, g, b, 255);
end;

{ The only place that turns a motion vector into predicted samples.  The
  encoder calls it to build its reconstruction, the decoder calls it to build
  the output, so the two sides cannot drift apart. }
procedure Motion_Compensate_Block(RefY, RefU, RefV: TMotionPlane;
  const bx, by, w, h: Integer; const MV: TMotionVector;
  DestY, DestU, DestV: PByteBuffer; const StrideY, StrideU: Integer);
var
  ix, iy, fx, fy, i, j, cw, ch: Integer;
begin
  ix := Motion_Floor_Div(MV.X, MOTION_MV_SCALE);
  fx := MV.X - ix * MOTION_MV_SCALE;
  iy := Motion_Floor_Div(MV.Y, MOTION_MV_SCALE);
  fy := MV.Y - iy * MOTION_MV_SCALE;

  if (fx = 0) and (fy = 0) then
    begin
      for j := 0 to h - 1 do
        for i := 0 to w - 1 do
            DestY^[j * StrideY + i] := RefY.GetClamped(bx + i + ix, by + j + iy);
    end
  else
    begin
      for j := 0 to h - 1 do
        for i := 0 to w - 1 do
            DestY^[j * StrideY + i] := Byte(RefY.Sample(bx + i + ix, by + j + iy, fx, fy));
    end;

  if (RefU <> nil) and (RefV <> nil) and (DestU <> nil) and (DestV <> nil) then
    begin
      cw := (w + 1) div 2;
      ch := (h + 1) div 2;
      for j := 0 to ch - 1 do
        for i := 0 to cw - 1 do
          begin
            DestU^[j * StrideU + i] := Byte(RefU.SampleEighth((bx div 2) + i, (by div 2) + j, MV.X, MV.Y));
            DestV^[j * StrideU + i] := Byte(RefV.SampleEighth((bx div 2) + i, (by div 2) + j, MV.X, MV.Y));
          end;
    end;
end;

{ Full frame YUV 4:2:0 to RGB with bilinear chroma upsampling. }
procedure Motion_YUV420_To_Raster(PlaneY, PlaneU, PlaneV: TMotionPlane; raster: TRaster);
var
  x, y, cx, cy, fx, fy, luma, cu, cv: Integer;
  rb, gb, bb: Byte;
  row: PRColorArray;
begin
  if (PlaneY = nil) or (PlaneU = nil) or (PlaneV = nil) or (raster = nil) then
      Exit;
  if (PlaneY.Width <= 0) or (PlaneY.Height <= 0) then
      Exit;
  raster.SetSize(PlaneY.Width, PlaneY.Height, RColor(0, 0, 0, 255));
  raster.ReadyBits;
  for y := 0 to PlaneY.Height - 1 do
    begin
      row := raster.ScanLine[y];
      cy := y shr 1;
      fy := y and 1;
      for x := 0 to PlaneY.Width - 1 do
        begin
          cx := x shr 1;
          fx := x and 1;
          cu := (PlaneU.GetClamped(cx, cy) * (2 - fx) * (2 - fy) + PlaneU.GetClamped(cx + 1, cy) * fx * (2 - fy)
            + PlaneU.GetClamped(cx, cy + 1) * (2 - fx) * fy + PlaneU.GetClamped(cx + 1, cy + 1) * fx * fy + 2) div 4;
          cv := (PlaneV.GetClamped(cx, cy) * (2 - fx) * (2 - fy) + PlaneV.GetClamped(cx + 1, cy) * fx * (2 - fy)
            + PlaneV.GetClamped(cx, cy + 1) * (2 - fx) * fy + PlaneV.GetClamped(cx + 1, cy + 1) * fx * fy + 2) div 4;
          luma := PlaneY.GetClamped(x, y);
          Motion_YUV_To_RGB(luma, cu, cv, rb, gb, bb);
          row^[x] := RColor(rb, gb, bb, 255);
        end;
    end;
end;

{ ****************************************************************************** }
{ * TMotionVector                                                              * }
{ ****************************************************************************** }

procedure TMotionVector.Clear;
begin
  X := 0;
  Y := 0;
  SAD := 0;
  Valid := False;
end;

function TMotionVector.IsZero: Boolean;
begin
  Result := (X = 0) and (Y = 0);
end;

function TMotionVector.PixelX: Integer;
begin
  Result := Motion_Floor_Div(X, MOTION_MV_SCALE);
end;

function TMotionVector.PixelY: Integer;
begin
  Result := Motion_Floor_Div(Y, MOTION_MV_SCALE);
end;

{ ****************************************************************************** }
{ * TMotionPlane                                                               * }
{ ****************************************************************************** }

constructor TMotionPlane.Create;
begin
  inherited Create;
  FBits := nil;
  FWidth := 0;
  FHeight := 0;
end;

destructor TMotionPlane.Destroy;
begin
  SetSize(0, 0);
  inherited Destroy;
end;

procedure TMotionPlane.SetSize(W, H: Integer);
begin
  if W < 0 then
      W := 0;
  if H < 0 then
      H := 0;
  if (W = FWidth) and (H = FHeight) and (FBits <> nil) then
      Exit;
  if (W = FWidth) and (H = FHeight) and (Int64(W) * H = 0) then
      Exit;
  if FBits <> nil then
    begin
      System.FreeMemory(FBits);
      FBits := nil;
    end;
  FWidth := W;
  FHeight := H;
  if Int64(W) * H > 0 then
      FBits := System.GetMemory(Int64(W) * H);
end;

procedure TMotionPlane.SetSizeAndClear(W, H: Integer);
begin
  SetSize(W, H);
  Clear;
end;

procedure TMotionPlane.Clear;
begin
  if (FBits <> nil) and (FWidth * FHeight > 0) then
      FillPtrByte(FBits, Int64(FWidth) * FHeight, 0);
end;

procedure TMotionPlane.SwapData(dest: TMotionPlane);
var
  p: PByteBuffer;
  w, h: Integer;
begin
  if dest = nil then
      Exit;
  p := FBits;
  FBits := dest.FBits;
  dest.FBits := p;
  w := FWidth;
  FWidth := dest.FWidth;
  dest.FWidth := w;
  h := FHeight;
  FHeight := dest.FHeight;
  dest.FHeight := h;
end;

procedure TMotionPlane.BuildLuma(raster: TRaster);
var
  x, y: Integer;
  row: PRColorArray;
  dst: PByteBuffer;
begin
  if raster = nil then
      Exit;
  SetSize(raster.Width, raster.Height);
  if (FWidth <= 0) or (FHeight <= 0) then
      Exit;
  raster.ReadyBits;
  for y := 0 to FHeight - 1 do
    begin
      row := raster.ScanLine[y];
      dst := PByteBuffer(@FBits^[Int64(y) * FWidth]);
      for x := 0 to FWidth - 1 do
          dst^[x] := Motion_RGB_To_Y(row^[x]);
    end;
end;

procedure TMotionPlane.Assign(Source: TMotionPlane);
begin
  if Source = nil then
    begin
      SetSize(0, 0);
      Exit;
    end;
  SetSize(Source.Width, Source.Height);
  if (FBits <> nil) and (Source.Bits <> nil) then
      CopyPtr(Source.Bits, FBits, Int64(FWidth) * FHeight);
end;

function TMotionPlane.GetClamped(X, Y: Integer): Byte;
begin
  if (FWidth <= 0) or (FHeight <= 0) then
    begin
      Result := 0;
      Exit;
    end;
  if X < 0 then
      X := 0
  else if X >= FWidth then
      X := FWidth - 1;
  if Y < 0 then
      Y := 0
  else if Y >= FHeight then
      Y := FHeight - 1;
  Result := FBits^[Int64(Y) * FWidth + X];
end;

{ Horizontal interpolation of row Y at the given quarter phase.  Phase 2 is
  the H.264 half sample position (6 tap kernel), phases 1 and 3 are the
  quarter samples obtained by averaging the full and the half sample. }
function TMotionPlane.Interp_H(X, Y, Phase: Integer): Integer;
var
  sum, k: Integer;
begin
  case Phase of
    0: Result := GetClamped(X, Y);
    2:
      begin
        sum := 0;
        for k := 0 to 5 do
            inc(sum, MOTION_TAP6[k] * Integer(GetClamped(X - 2 + k, Y)));
        Result := Motion_Clamp_Byte(Motion_Round_Div(sum, 32));
      end;
    1: Result := (GetClamped(X, Y) + Interp_H(X, Y, 2) + 1) div 2;
  else
    Result := (Interp_H(X, Y, 2) + GetClamped(X + 1, Y) + 1) div 2;
  end;
end;

{ Vertical 6 tap pass over an already horizontally interpolated column. }
function TMotionPlane.Interp_V2(X, Y, PhaseH: Integer): Integer;
var
  sum, k: Integer;
begin
  sum := 0;
  for k := 0 to 5 do
      inc(sum, MOTION_TAP6[k] * Interp_H(X, Y - 2 + k, PhaseH));
  Result := Motion_Clamp_Byte(Motion_Round_Div(sum, 32));
end;

{ Quarter sample luma sample at (X, Y) displaced by (FX, FY) quarter samples. }
function TMotionPlane.Sample(X, Y, FX, FY: Integer): Integer;
begin
  case FY of
    0: Result := Interp_H(X, Y, FX);
    2: Result := Interp_V2(X, Y, FX);
    1: Result := (Interp_H(X, Y, FX) + Interp_V2(X, Y, FX) + 1) div 2;
  else
    Result := (Interp_V2(X, Y, FX) + Interp_H(X, Y + 1, FX) + 1) div 2;
  end;
end;

{ Bilinear chroma sample displaced by MVX / 8, MVY / 8 of a chroma sample.
  H.264 uses an eighth sample chroma grid because the luma vector is quarter
  sample and chroma has half the resolution. }
function TMotionPlane.SampleEighth(X, Y, MVX, MVY: Integer): Integer;
var
  ix, iy, fx, fy, a, b, c, d: Integer;
begin
  ix := Motion_Floor_Div(MVX, MOTION_CHROMA_SCALE);
  fx := MVX - ix * MOTION_CHROMA_SCALE;
  iy := Motion_Floor_Div(MVY, MOTION_CHROMA_SCALE);
  fy := MVY - iy * MOTION_CHROMA_SCALE;
  if (fx = 0) and (fy = 0) then
    begin
      Result := GetClamped(X + ix, Y + iy);
      Exit;
    end;
  a := GetClamped(X + ix, Y + iy);
  b := GetClamped(X + ix + 1, Y + iy);
  c := GetClamped(X + ix, Y + iy + 1);
  d := GetClamped(X + ix + 1, Y + iy + 1);
  Result := (a * (MOTION_CHROMA_SCALE - fx) * (MOTION_CHROMA_SCALE - fy)
    + b * fx * (MOTION_CHROMA_SCALE - fy)
    + c * (MOTION_CHROMA_SCALE - fx) * fy
    + d * fx * fy + 32) div 64;
end;

function TMotionPlane.Signature: UInt64;
begin
  Result := Motion_Plane_Hash(Self);
end;

function TMotionPlane.MemorySize: Int64;
begin
  Result := Int64(FWidth) * FHeight;
end;

{ ****************************************************************************** }
{ * TMotionVectorField                                                         * }
{ ****************************************************************************** }

constructor TMotionVectorField.Create;
begin
  inherited Create;
  FBlockWidth := 0;
  FBlockHeight := 0;
  FBlockSize := 16;
  FSubCount := 1;
  FPartition := mop16x16;
  SetLength(FBits, 0);
end;

function TMotionVectorField.IndexOf(bx, by, sub: Integer): Integer;
begin
  Result := (by * FBlockWidth + bx) * FSubCount + sub;
end;

procedure TMotionVectorField.Reset(BlockWidth_, BlockHeight_, BlockSize_: Integer;
  Partition_: TMotionPartition);
var
  n: Integer;
begin
  if BlockWidth_ < 0 then
      BlockWidth_ := 0;
  if BlockHeight_ < 0 then
      BlockHeight_ := 0;
  if BlockSize_ < 1 then
      BlockSize_ := 1;
  FPartition := Partition_;
  if Partition_ = mop8x8 then
      FSubCount := 4
  else
      FSubCount := 1;
  FBlockWidth := BlockWidth_;
  FBlockHeight := BlockHeight_;
  FBlockSize := BlockSize_;
  n := FBlockWidth * FBlockHeight * FSubCount;
  SetLength(FBits, n);
  if n > 0 then
      FillChar(FBits[0], Int64(n) * SizeOf(TMotionVector), 0);
end;

procedure TMotionVectorField.Clear;
var
  n: Integer;
begin
  n := Length(FBits);
  if n > 0 then
      FillChar(FBits[0], Int64(n) * SizeOf(TMotionVector), 0);
end;

procedure TMotionVectorField.Assign(Source: TMotionVectorField);
var
  n: Integer;
begin
  if Source = nil then
    begin
      Reset(0, 0, FBlockSize, mop16x16);
      Exit;
    end;
  Reset(Source.BlockWidth, Source.BlockHeight, Source.BlockSize, Source.Partition);
  n := Length(FBits);
  if (n > 0) and (n = Length(Source.FBits)) then
      Move(Source.FBits[0], FBits[0], Int64(n) * SizeOf(TMotionVector));
end;

function TMotionVectorField.InRange(bx, by: Integer): Boolean;
begin
  Result := (bx >= 0) and (by >= 0) and (bx < FBlockWidth) and (by < FBlockHeight);
end;

function TMotionVectorField.GetVector(bx, by: Integer): TMotionVector;
begin
  if InRange(bx, by) then
      Result := FBits[IndexOf(bx, by, 0)]
  else
      Result.Clear;
end;

procedure TMotionVectorField.SetVector(bx, by: Integer; const v: TMotionVector);
begin
  if InRange(bx, by) then
      FBits[IndexOf(bx, by, 0)] := v;
end;

function TMotionVectorField.GetSubVector(bx, by, sub: Integer): TMotionVector;
begin
  if InRange(bx, by) and (sub >= 0) and (sub < FSubCount) then
      Result := FBits[IndexOf(bx, by, sub)]
  else
      Result.Clear;
end;

procedure TMotionVectorField.SetSubVector(bx, by, sub: Integer; const v: TMotionVector);
begin
  if InRange(bx, by) and (sub >= 0) and (sub < FSubCount) then
      FBits[IndexOf(bx, by, sub)] := v;
end;

procedure TMotionVectorField.GetSubOrigin(sub: Integer; out ox, oy, sbs: Integer);
begin
  sbs := FBlockSize div 2;
  case sub of
    1:
      begin
        ox := sbs;
        oy := 0;
      end;
    2:
      begin
        ox := 0;
        oy := sbs;
      end;
    3:
      begin
        ox := sbs;
        oy := sbs;
      end;
  else
    begin
      ox := 0;
      oy := 0;
    end;
  end;
end;

{ H.264 median predictor over the previous frame vector map: left, top and
  top-right; missing neighbours count as a zero vector.  Only the field
  content is used, so the predictor is identical for the encoder and for the
  decoder and independent of the block execution order. }
function TMotionVectorField.Predictor(bx, by: Integer): TMotionVector;
var
  a, b, c: TMotionVector;
begin
  a.Clear;
  b.Clear;
  c.Clear;
  if InRange(bx - 1, by) then
      a := GetVector(bx - 1, by);
  if InRange(bx, by - 1) then
      b := GetVector(bx, by - 1);
  if InRange(bx + 1, by - 1) then
      c := GetVector(bx + 1, by - 1);
  Result.X := Motion_Median3(a.X, b.X, c.X);
  Result.Y := Motion_Median3(a.Y, b.Y, c.Y);
  Result.SAD := 0;
  Result.Valid := True;
end;

function TMotionVectorField.ValidCount: Integer;
var
  i: Integer;
begin
  Result := 0;
  for i := 0 to Length(FBits) - 1 do
    if FBits[i].Valid then
        inc(Result);
end;

function TMotionVectorField.MemorySize: Int64;
begin
  Result := Length(FBits) * SizeOf(TMotionVector);
end;

{ ****************************************************************************** }
{ * TMotionStats                                                               * }
{ ****************************************************************************** }

procedure TMotionStats.Reset;
begin
  SubBlockCount := 0;
  SkipCount := 0;
  InvalidCount := 0;
  TotalSAD := 0;
end;

function TMotionStats.MeanSAD: Double;
begin
  if SubBlockCount > 0 then
      Result := TotalSAD / SubBlockCount
  else
      Result := 0;
end;

{ ****************************************************************************** }
{ * TMotion                                                                    * }
{ ****************************************************************************** }

constructor TMotion.Create;
begin
  inherited Create;
  FWidth := 1;
  FHeight := 1;
  FBlockSize := 16;
  FLocalParallel := False;
  FSearchRange := 16;
  FMVUnit := mvuQuarterPel;
  FPartition := mop16x16;
  FUsePredictors := True;
  FSubPelRefine := True;
  FSkipSADPerPixel := 2.0;
  FEarlyExit := True;
  FSearchMode := msmFast;
  FLastStats.Reset;
  FScratchRef := nil;
  FScratchCur := nil;
  Reset(64, 64, 16);
end;

destructor TMotion.Destroy;
begin
  DisposeObject(FScratchRef);
  DisposeObject(FScratchCur);
  inherited Destroy;
end;

procedure TMotion.Reset(const Width_, Height_: Integer; const BlockSize_: Byte);
begin
  { the legacy code divided by BlockSize_ without a guard }
  if BlockSize_ < 1 then
      raise Core_Exception.Create('TMotion.Reset: BlockSize must be >= 1');
  FPixelWidth := Width_;
  if FPixelWidth < 0 then
      FPixelWidth := 0;
  FPixelHeight := Height_;
  if FPixelHeight < 0 then
      FPixelHeight := 0;
  FBlockSize := BlockSize_;
  FWidth := FPixelWidth div FBlockSize;
  if FPixelWidth mod FBlockSize > 0 then
      inc(FWidth);
  FHeight := FPixelHeight div FBlockSize;
  if FPixelHeight mod FBlockSize > 0 then
      inc(FHeight);
  if FWidth < 1 then
      FWidth := 1;
  if FHeight < 1 then
      FHeight := 1;
end;

function TMotion.SkipThreshold(w, h: Integer): Int64;
begin
  Result := Round(FSkipSADPerPixel * (Int64(w) * h));
  if Result < 1 then
      Result := 1;
end;

function TMotion.ComputeMotionBlock(raster: TRaster; X, Y: Integer): TMorphomaticsValue;
var
  x1, y1, x2, y2, i, j, n, sum_: Integer;
  row: PRColorArray;
begin
  Result := 0;
  if (raster = nil) or (raster.Width <= 0) or (raster.Height <= 0) then
      Exit;
  raster.ReadyBits;
  x1 := umlClamp(X, 0, raster.Width - 1);
  x2 := umlClamp(X + FBlockSize - 1, 0, raster.Width - 1);
  y1 := umlClamp(Y, 0, raster.Height - 1);
  y2 := umlClamp(Y + FBlockSize - 1, 0, raster.Height - 1);
  n := 0;
  sum_ := 0;
  for j := y1 to y2 do
    begin
      { the legacy implementation read ScanLine[Y] here instead of ScanLine[j] }
      row := raster.ScanLine[j];
      for i := x1 to x2 do
        begin
          inc(sum_, RColor2Gray(row^[i]));
          inc(n);
        end;
    end;
  if n > 0 then
      Result := sum_ / n;
end;

procedure TMotion.BuildBlockRaster(raster: TRaster; buff: TMorphomatics);
{$IFDEF Parallel}
{$IFDEF FPC}
  procedure Nested_ParallelFor(pass: Integer);
  var
    i: Integer;
  begin
    for i := 0 to FWidth - 1 do
        buff[i, pass] := ComputeMotionBlock(raster, i * FBlockSize, pass * FBlockSize);
  end;
{$ENDIF FPC}
{$ELSE Parallel}
  procedure DoFor;
  var
    pass, i: Integer;
  begin
    for pass := 0 to FHeight - 1 do
      for i := 0 to FWidth - 1 do
          buff[i, pass] := ComputeMotionBlock(raster, i * FBlockSize, pass * FBlockSize);
  end;
{$ENDIF Parallel}

begin
  if (raster = nil) or (buff = nil) then
      Exit;
  if (buff.Width <> FWidth) or (buff.Height <> FHeight) then
      buff.SetSize(FWidth, FHeight, 0);

{$IFDEF Parallel}
{$IFDEF FPC}
  FPCParallelFor(FLocalParallel, Nested_ParallelFor, 0, FHeight - 1);
{$ELSE FPC}
  DelphiParallelFor(FLocalParallel, 0, FHeight - 1, procedure(pass: Integer)
    var
      i: Integer;
    begin
      for i := 0 to FWidth - 1 do
          buff[i, pass] := ComputeMotionBlock(raster, i * FBlockSize, pass * FBlockSize);
    end);
{$ENDIF FPC}
{$ELSE Parallel}
  DoFor;
{$ENDIF Parallel}
end;

function TMotion.BuildBlockRaster(raster: TRaster): TMorphomatics;
begin
  Result := TMorphomatics.Create;
  Result.SetSize(FWidth, FHeight, 0);
  BuildBlockRaster(raster, Result);
end;

procedure TMotion.ExtractBlock(BlockBuff_: TMorphomatics; Output: TRaster);
{$IFDEF Parallel}
{$IFDEF FPC}
  procedure Nested_ParallelFor(pass: Integer);
  var
    i, g, x1, x2, y1, y2: Integer;
  begin
    y1 := pass * FBlockSize;
    y2 := y1 + FBlockSize;
    for i := 0 to FWidth - 1 do
      begin
        g := umlClamp(Round(BlockBuff_[i, pass]), 0, 255);
        x1 := i * FBlockSize;
        x2 := x1 + FBlockSize;
        Output.FillRect(x1, y1, x2, y2, RColor(g, g, g, 255));
      end;
  end;
{$ENDIF FPC}
{$ELSE Parallel}
  procedure DoFor;
  var
    pass, i, g, x1, x2, y1, y2: Integer;
  begin
    for pass := 0 to FHeight - 1 do
      begin
        y1 := pass * FBlockSize;
        y2 := y1 + FBlockSize;
        for i := 0 to FWidth - 1 do
          begin
            g := umlClamp(Round(BlockBuff_[i, pass]), 0, 255);
            x1 := i * FBlockSize;
            x2 := x1 + FBlockSize;
            Output.FillRect(x1, y1, x2, y2, RColor(g, g, g, 255));
          end;
      end;
  end;
{$ENDIF Parallel}

begin
  if (BlockBuff_ = nil) or (Output = nil) then
      Exit;
  if (BlockBuff_.Width <> FWidth) or (BlockBuff_.Height <> FHeight) then
      raise Core_Exception.Create('TMotion.ExtractBlock: block grid size mismatch');
  Output.ReadyBits;
{$IFDEF Parallel}
{$IFDEF FPC}
  FPCParallelFor(FLocalParallel, Nested_ParallelFor, 0, FHeight - 1);
{$ELSE FPC}
  DelphiParallelFor(FLocalParallel, 0, FHeight - 1, procedure(pass: Integer)
    var
      i, g, x1, x2, y1, y2: Integer;
    begin
      y1 := pass * FBlockSize;
      y2 := y1 + FBlockSize;
      for i := 0 to FWidth - 1 do
        begin
          g := umlClamp(Round(BlockBuff_[i, pass]), 0, 255);
          x1 := i * FBlockSize;
          x2 := x1 + FBlockSize;
          Output.FillRect(x1, y1, x2, y2, RColor(g, g, g, 255));
        end;
    end);
{$ENDIF FPC}
{$ELSE Parallel}
  DoFor;
{$ENDIF Parallel}
end;

procedure TMotion.ComputeMotionDiff(refBlock, currentBlock: TMorphomatics;
  Convolution: Integer; DiffFact: TMorphomaticsValue; MotionDiff: TMorphologyBinaryzation);
var
  i, j: Integer;
begin
  if (refBlock = nil) or (currentBlock = nil) or (MotionDiff = nil) then
      Exit;
  if (refBlock.Width <> currentBlock.Width) or (refBlock.Height <> currentBlock.Height) then
      raise Core_Exception.Create('TMotion.ComputeMotionDiff: block grids do not match');
  MotionDiff.SetSize(refBlock.Width, refBlock.Height);
  for j := 0 to refBlock.Height - 1 do
    for i := 0 to refBlock.Width - 1 do
        MotionDiff[i, j] := Abs(currentBlock[i, j] - refBlock[i, j]) > DiffFact;
  { Convolution is the kernel diameter in blocks (its legacy meaning); the
    mask grows by (Convolution - 1) div 2 blocks in every direction. }
  if Convolution > 1 then
      MotionDiff.Dilatation(Convolution, Convolution);
end;

procedure TMotion.ExtractMotionDiff(MotionDiff: TMorphologyBinaryzation;
  Color: TRColor; Output: TRaster);
{$IFDEF Parallel}
{$IFDEF FPC}
  procedure Nested_ParallelFor(pass: Integer);
  var
    i, x1, x2, y1, y2: Integer;
  begin
    y1 := pass * FBlockSize;
    y2 := y1 + FBlockSize;
    for i := 0 to FWidth - 1 do
      if MotionDiff[i, pass] then
        begin
          x1 := i * FBlockSize;
          x2 := x1 + FBlockSize;
          Output.FillRect(x1, y1, x2, y2, Color);
        end;
  end;
{$ENDIF FPC}
{$ELSE Parallel}
  procedure DoFor;
  var
    pass, i, x1, x2, y1, y2: Integer;
  begin
    for pass := 0 to FHeight - 1 do
      begin
        y1 := pass * FBlockSize;
        y2 := y1 + FBlockSize;
        for i := 0 to FWidth - 1 do
          if MotionDiff[i, pass] then
            begin
              x1 := i * FBlockSize;
              x2 := x1 + FBlockSize;
              Output.FillRect(x1, y1, x2, y2, Color);
            end;
      end;
  end;
{$ENDIF Parallel}

begin
  if (MotionDiff = nil) or (Output = nil) then
      Exit;
  if (MotionDiff.Width <> FWidth) or (MotionDiff.Height <> FHeight) then
      raise Core_Exception.Create('TMotion.ExtractMotionDiff: mask size does not match the block grid');
  Output.ReadyBits;
{$IFDEF Parallel}
{$IFDEF FPC}
  FPCParallelFor(FLocalParallel, Nested_ParallelFor, 0, FHeight - 1);
{$ELSE FPC}
  DelphiParallelFor(FLocalParallel, 0, FHeight - 1, procedure(pass: Integer)
    var
      i, x1, x2, y1, y2: Integer;
    begin
      y1 := pass * FBlockSize;
      y2 := y1 + FBlockSize;
      for i := 0 to FWidth - 1 do
        if MotionDiff[i, pass] then
          begin
            x1 := i * FBlockSize;
            x2 := x1 + FBlockSize;
            Output.FillRect(x1, y1, x2, y2, Color);
          end;
    end);
{$ENDIF FPC}
{$ELSE Parallel}
  DoFor;
{$ENDIF Parallel}
end;

procedure TMotion.BuildLuma(raster: TRaster; Plane: TMotionPlane);
begin
  if Plane <> nil then
      Plane.BuildLuma(raster);
end;

function TMotion.GetScratchRef: TMotionPlane;
begin
  if FScratchRef = nil then
      FScratchRef := TMotionPlane.Create;
  Result := FScratchRef;
end;

function TMotion.GetScratchCur: TMotionPlane;
begin
  if FScratchCur = nil then
      FScratchCur := TMotionPlane.Create;
  Result := FScratchCur;
end;

{ SAD of one block of CurPlane against RefPlane displaced by (mvx, mvy)
  quarter samples.  When the accumulated cost passes Limit the scan stops and
  False is returned: this is the early termination the search relies on. }
function TMotion_Block_SAD(RefPlane, CurPlane: TMotionPlane;
  const bx, by, w, h, mvx, mvy: Integer; const Limit: Int64; out SAD: Int64): Boolean;
var
  ix, iy, fx, fy, i, j, v: Integer;
  sad_: Int64;
  cur_row: PByteBuffer;
begin
  Result := False;
  SAD := 0;
  if (RefPlane = nil) or (CurPlane = nil) or (w <= 0) or (h <= 0) then
      Exit;
  ix := Motion_Floor_Div(mvx, MOTION_MV_SCALE);
  fx := mvx - ix * MOTION_MV_SCALE;
  iy := Motion_Floor_Div(mvy, MOTION_MV_SCALE);
  fy := mvy - iy * MOTION_MV_SCALE;
  sad_ := 0;
  for j := 0 to h - 1 do
    begin
      cur_row := PByteBuffer(@CurPlane.Bits^[Int64(by + j) * CurPlane.Width]);
      if (fx = 0) and (fy = 0) then
        begin
          for i := 0 to w - 1 do
            begin
              inc(sad_, Abs(Integer(RefPlane.GetClamped(bx + i + ix, by + j + iy)) - Integer(cur_row^[bx + i])));
              if sad_ > Limit then
                begin
                  SAD := sad_;
                  Exit;
                end;
            end;
        end
      else
        begin
          for i := 0 to w - 1 do
            begin
              v := RefPlane.Sample(bx + i + ix, by + j + iy, fx, fy);
              inc(sad_, Abs(v - Integer(cur_row^[bx + i])));
              if sad_ > Limit then
                begin
                  SAD := sad_;
                  Exit;
                end;
            end;
        end;
    end;
  SAD := sad_;
  Result := True;
end;

function TMotion.SearchBlock(RefPlane, CurPlane: TMotionPlane;
  bx, by, w, h: Integer; const PMV, SeedMV: TMotionVector;
  out Best: TMotionVector): Boolean;
var
  seeds: array [0 .. 2] of TMotionVector;
  i, k, cx, cy, nx, ny, dx, dy, step: Integer;
  win_x, win_y, area, dup: Integer;
  skip_thr, best_sad, sad: Int64;
  perfect, moved: Boolean;
  qx, qy: Integer;
  seed_x, seed_y: Integer;
begin
  Result := False;
  Best.Clear;
  area := w * h;
  if (RefPlane = nil) or (CurPlane = nil) or (area <= 0) then
      Exit;

  skip_thr := SkipThreshold(w, h);
  win_x := Motion_Floor_Div(PMV.X, MOTION_MV_SCALE);
  win_y := Motion_Floor_Div(PMV.Y, MOTION_MV_SCALE);

  { candidate list: median predictor (when used), temporal seed, zero vector }
  k := 0;
  if FUsePredictors then
    begin
      seeds[k] := PMV;
      inc(k);
    end;
  seeds[k] := SeedMV;
  inc(k);
  seeds[k].Clear;
  inc(k);

  best_sad := High(Int64);
  cx := win_x;
  cy := win_y;
  for i := 0 to k - 1 do
    begin
      seed_x := Motion_Floor_Div(seeds[i].X, MOTION_MV_SCALE);
      seed_y := Motion_Floor_Div(seeds[i].Y, MOTION_MV_SCALE);
      dup := -1;
      if i > 0 then
        for nx := 0 to i - 1 do
          if (Motion_Floor_Div(seeds[nx].X, MOTION_MV_SCALE) = seed_x) and
            (Motion_Floor_Div(seeds[nx].Y, MOTION_MV_SCALE) = seed_y) then
            begin
              dup := nx;
              break;
            end;
      if dup >= 0 then
          continue;
      if TMotion_Block_SAD(RefPlane, CurPlane, bx, by, w, h, seed_x * MOTION_MV_SCALE,
        seed_y * MOTION_MV_SCALE, best_sad - 1, sad) then
        if sad < best_sad then
          begin
            best_sad := sad;
            cx := seed_x;
            cy := seed_y;
          end;
    end;

  if best_sad = High(Int64) then
    begin
      { every candidate was cut by the limit: measure the predictor position
        unconditionally so a valid vector is always returned }
      TMotion_Block_SAD(RefPlane, CurPlane, bx, by, w, h, win_x * MOTION_MV_SCALE,
        win_y * MOTION_MV_SCALE, High(Int64), best_sad);
      cx := win_x;
      cy := win_y;
    end;

  { Stage 1, H.265 TZSearch style coarse scan: walk the whole AMVP window with
    a step of 4 integer samples.  A single ring around the predictor is not
    enough, because a pure hill climb cannot leave a wrong basin on content
    whose SAD surface is not smooth. }
  if (FSearchRange > 0) and ((not FEarlyExit) or (best_sad > skip_thr)) then
    begin
      if FSearchMode = msmExhaustive then
        begin
          { Exhaustive integer search over the whole window.  This is the
            reference quality mode, used when the caller wants the true minimum
            instead of a cheap one (H.264 full search / x264 --me esa). }
          dy := -FSearchRange;
          while (dy <= FSearchRange) and (best_sad > 0) do
            begin
              dx := -FSearchRange;
              while (dx <= FSearchRange) and (best_sad > 0) do
                begin
                  nx := win_x + dx;
                  ny := win_y + dy;
                  if TMotion_Block_SAD(RefPlane, CurPlane, bx, by, w, h,
                    nx * MOTION_MV_SCALE, ny * MOTION_MV_SCALE, best_sad - 1, sad) then
                    if sad < best_sad then
                      begin
                        best_sad := sad;
                        cx := nx;
                        cy := ny;
                      end;
                  inc(dx);
                end;
              inc(dy);
            end;
        end
      else
        begin
          step := 4;
          if step > FSearchRange then
              step := 1;
          perfect := False;
      dy := -FSearchRange;
      while (dy <= FSearchRange) and (not perfect) do
        begin
          dx := -FSearchRange;
          while (dx <= FSearchRange) and (not perfect) do
            begin
              nx := win_x + dx;
              ny := win_y + dy;
              if TMotion_Block_SAD(RefPlane, CurPlane, bx, by, w, h,
                nx * MOTION_MV_SCALE, ny * MOTION_MV_SCALE, best_sad - 1, sad) then
                if sad < best_sad then
                  begin
                    best_sad := sad;
                    cx := nx;
                    cy := ny;
                    if best_sad = 0 then
                        perfect := True;
                  end;
              if FEarlyExit and (not perfect) and (best_sad <= skip_thr) then
                  perfect := True;
              inc(dx, step);
            end;
          inc(dy, step);
        end;

      { Stage 2, H.265 point refinement: halve the step and re-centre whenever a
        neighbour improves.  A single +-2 box is not enough in practice: the
        coarse best is chosen by cost, so on a spiky SAD surface it can easily
        be a lattice point three samples away from the true offset, and the
        refinement has to be able to walk towards it.  Every accepted move
        strictly lowers the cost, so the loop terminates. }
      if best_sad > 0 then
        begin
          step := 2;
          if step > FSearchRange then
              step := 1;
          while (step >= 1) and (best_sad > 0) do
            begin
              moved := False;
              dy := -step;
              while (dy <= step) and (best_sad > 0) do
                begin
                  dx := -step;
                  while (dx <= step) and (best_sad > 0) do
                    begin
                      if (dx <> 0) or (dy <> 0) then
                        begin
                          nx := cx + dx;
                          ny := cy + dy;
                          if (Abs(nx - win_x) <= FSearchRange) and (Abs(ny - win_y) <= FSearchRange) then
                            if TMotion_Block_SAD(RefPlane, CurPlane, bx, by, w, h,
                              nx * MOTION_MV_SCALE, ny * MOTION_MV_SCALE, best_sad - 1, sad) then
                              if sad < best_sad then
                                begin
                                  best_sad := sad;
                                  cx := nx;
                                  cy := ny;
                                  moved := True;
                                end;
                        end;
                      inc(dx, step);
                    end;
                  inc(dy, step);
                end;
              if not moved then
                  step := step div 2;
            end;
        end;
        end;      { back to the fast search branch }
    end;

  qx := cx * MOTION_MV_SCALE;
  qy := cy * MOTION_MV_SCALE;

  { sub sample refinement: half sample ring first, quarter sample ring next }
  if (FMVUnit <> mvuFullPel) and FSubPelRefine and (best_sad > 0) then
    begin
      for i := 0 to 7 do
        begin
          case i of
            0:
              begin
                dx := -2;
                dy := 0;
              end;
            1:
              begin
                dx := 2;
                dy := 0;
              end;
            2:
              begin
                dx := 0;
                dy := -2;
              end;
            3:
              begin
                dx := 0;
                dy := 2;
              end;
            4:
              begin
                dx := -2;
                dy := -2;
              end;
            5:
              begin
                dx := 2;
                dy := -2;
              end;
            6:
              begin
                dx := -2;
                dy := 2;
              end;
          else
            begin
              dx := 2;
              dy := 2;
            end;
          end;
          if TMotion_Block_SAD(RefPlane, CurPlane, bx, by, w, h, qx + dx, qy + dy, best_sad - 1, sad) then
            if sad < best_sad then
              begin
                best_sad := sad;
                qx := qx + dx;
                qy := qy + dy;
              end;
        end;

      if FMVUnit = mvuQuarterPel then
        for i := 0 to 7 do
          begin
            case i of
              0:
                begin
                  dx := -1;
                  dy := 0;
                end;
              1:
                begin
                  dx := 1;
                  dy := 0;
                end;
              2:
                begin
                  dx := 0;
                  dy := -1;
                end;
              3:
                begin
                  dx := 0;
                  dy := 1;
                end;
              4:
                begin
                  dx := -1;
                  dy := -1;
                end;
              5:
                begin
                  dx := 1;
                  dy := -1;
                end;
              6:
                begin
                  dx := -1;
                  dy := 1;
                end;
            else
              begin
                dx := 1;
                dy := 1;
              end;
            end;
            if TMotion_Block_SAD(RefPlane, CurPlane, bx, by, w, h, qx + dx, qy + dy, best_sad - 1, sad) then
              if sad < best_sad then
                begin
                  best_sad := sad;
                  qx := qx + dx;
                  qy := qy + dy;
                end;
          end;
    end;

  Best.X := qx;
  Best.Y := qy;
  Best.SAD := best_sad;
  Best.Valid := True;
  Result := True;
end;

procedure TMotion.Estimate_Row(RefPlane, CurPlane: TMotionPlane;
  PrevField, Field: TMotionVectorField; const by: Integer);
var
  bx, sub, ox, oy, sbs, w, h, rx, ry, rw, rh: Integer;
  pmv, seed, best: TMotionVector;
begin
  for bx := 0 to Field.BlockWidth - 1 do
    begin
      w := Motion_Min(Field.BlockSize, CurPlane.Width - bx * Field.BlockSize);
      h := Motion_Min(Field.BlockSize, CurPlane.Height - by * Field.BlockSize);

      pmv.Clear;
      seed.Clear;
      if FUsePredictors and (PrevField <> nil) and
        (PrevField.BlockWidth = Field.BlockWidth) and (PrevField.BlockHeight = Field.BlockHeight) then
        begin
          pmv := PrevField.Predictor(bx, by);
          seed := PrevField.GetVector(bx, by);
        end;

      if Field.SubCount = 1 then
        begin
          if SearchBlock(RefPlane, CurPlane, bx * Field.BlockSize, by * Field.BlockSize,
            w, h, pmv, seed, best) then
              Field.SetVector(bx, by, best);
        end
      else
        for sub := 0 to Field.SubCount - 1 do
          begin
            Field.GetSubOrigin(sub, ox, oy, sbs);
            rx := bx * Field.BlockSize + ox;
            ry := by * Field.BlockSize + oy;
            rw := Motion_Min(sbs, CurPlane.Width - rx);
            rh := Motion_Min(sbs, CurPlane.Height - ry);
            if (rw > 0) and (rh > 0) then
              begin
                seed.Clear;
                if FUsePredictors and (PrevField <> nil) and (PrevField.SubCount = Field.SubCount) then
                    seed := PrevField.GetSubVector(bx, by, sub);
                if SearchBlock(RefPlane, CurPlane, rx, ry, rw, rh, pmv, seed, best) then
                    Field.SetSubVector(bx, by, sub, best);
              end;
          end;
    end;
end;

function TMotion.EstimateLuma(RefPlane, CurPlane: TMotionPlane;
  PrevField, Field: TMotionVectorField; Partition_: TMotionPartition): Boolean;
var
  gw, gh, sub_count, i, n, w, h: Integer;
  v: TMotionVector;
  thr: Int64;
{$IFDEF Parallel}
{$IFDEF FPC}
  procedure Nested_ParallelFor(pass: Integer);
  begin
    Estimate_Row(RefPlane, CurPlane, PrevField, Field, pass);
  end;
{$ENDIF FPC}
{$ELSE Parallel}
  procedure DoFor;
  var
    pass: Integer;
  begin
    for pass := 0 to gh - 1 do
        Estimate_Row(RefPlane, CurPlane, PrevField, Field, pass);
  end;
{$ENDIF Parallel}

begin
  Result := False;
  if (RefPlane = nil) or (CurPlane = nil) or (Field = nil) then
      Exit;
  if (RefPlane.Width <> CurPlane.Width) or (RefPlane.Height <> CurPlane.Height) then
      Exit;
  if (CurPlane.Width <= 0) or (CurPlane.Height <= 0) then
      Exit;

  gw := (CurPlane.Width + FBlockSize - 1) div FBlockSize;
  gh := (CurPlane.Height + FBlockSize - 1) div FBlockSize;
  if Partition_ = mop8x8 then
      sub_count := 4
  else
      sub_count := 1;
  Field.Reset(gw, gh, FBlockSize, Partition_);

{$IFDEF Parallel}
{$IFDEF FPC}
  FPCParallelFor(FLocalParallel, Nested_ParallelFor, 0, gh - 1);
{$ELSE FPC}
  DelphiParallelFor(FLocalParallel, 0, gh - 1, procedure(pass: Integer)
    begin
      Estimate_Row(RefPlane, CurPlane, PrevField, Field, pass);
    end);
{$ENDIF FPC}
{$ELSE Parallel}
  DoFor;
{$ENDIF Parallel}

  { aggregate the statistics serially so the numbers never depend on the
    thread scheduling }
  FLastStats.Reset;
  for i := 0 to gw * gh - 1 do
    begin
      w := Motion_Min(FBlockSize, CurPlane.Width - (i mod gw) * FBlockSize);
      h := Motion_Min(FBlockSize, CurPlane.Height - (i div gw) * FBlockSize);
      if (w <= 0) or (h <= 0) then
          continue;
      thr := SkipThreshold(w, h);
      for n := 0 to sub_count - 1 do
        begin
          v := Field.FBits[i * sub_count + n];
          if not v.Valid then
              inc(FLastStats.InvalidCount)
          else
            begin
              inc(FLastStats.SubBlockCount);
              inc(FLastStats.TotalSAD, v.SAD);
              if v.SAD <= thr then
                  inc(FLastStats.SkipCount);
            end;
        end;
    end;
  Result := True;
end;

function TMotion.EstimateMotion(RefRaster, CurRaster: TRaster;
  PrevField, Field: TMotionVectorField): Boolean;
begin
  Result := False;
  if (RefRaster = nil) or (CurRaster = nil) then
      Exit;
  if (RefRaster.Width <> CurRaster.Width) or (RefRaster.Height <> CurRaster.Height) then
      Exit;
  GetScratchRef.BuildLuma(RefRaster);
  GetScratchCur.BuildLuma(CurRaster);
  Result := EstimateLuma(FScratchRef, FScratchCur, PrevField, Field, FPartition);
end;

function TMotion.EstimateCoding(RefRaster, CurRaster: TRaster;
  PrevField, Field: TMotionVectorField): Boolean;
begin
  Result := False;
  if (RefRaster = nil) or (CurRaster = nil) then
      Exit;
  if (RefRaster.Width <> CurRaster.Width) or (RefRaster.Height <> CurRaster.Height) then
      Exit;
  GetScratchRef.BuildLuma(RefRaster);
  GetScratchCur.BuildLuma(CurRaster);
  Result := EstimateLuma(FScratchRef, FScratchCur, PrevField, Field, mop16x16);
end;

procedure TMotion.DrawMotionField(Field: TMotionVectorField; Output: TRaster;
  Color: TRColor; Scale: TGeoFloat; DrawGrid: Boolean);
var
  bx, by, sub, ox, oy, sbs, step: Integer;
  cx, cy, ex, ey: TGeoFloat;
  v: TMotionVector;
begin
  if (Field = nil) or (Output = nil) then
      Exit;
  Output.ReadyBits;
  if DrawGrid then
    begin
      for bx := 0 to Field.BlockWidth do
          Output.Line(bx * Field.BlockSize, 0, bx * Field.BlockSize, Output.Height - 1, Color, False);
      for by := 0 to Field.BlockHeight do
          Output.Line(0, by * Field.BlockSize, Output.Width - 1, by * Field.BlockSize, Color, False);
    end;
  if Scale <= 0 then
      Scale := 1;
  step := Field.BlockSize;
  for by := 0 to Field.BlockHeight - 1 do
    for bx := 0 to Field.BlockWidth - 1 do
      for sub := 0 to Field.SubCount - 1 do
        begin
          v := Field.GetSubVector(bx, by, sub);
          if (not v.Valid) or v.IsZero then
              continue;
          if Field.SubCount > 1 then
            begin
              Field.GetSubOrigin(sub, ox, oy, sbs);
              cx := bx * step + ox + sbs / 2;
              cy := by * step + oy + sbs / 2;
            end
          else
            begin
              cx := bx * step + step / 2;
              cy := by * step + step / 2;
            end;
          ex := cx + (v.X / MOTION_MV_SCALE) * Scale;
          ey := cy + (v.Y / MOTION_MV_SCALE) * Scale;
          Output.LineF(Vec2(cx, cy), Vec2(ex, ey), Color, False);
          Output.FillCircle(Vec2(cx, cy), 1.0, Color);
        end;
end;

function TMotion.SceneChangeScore(RefRaster, CurRaster: TRaster): TGeoFloat;
var
  x, y, step, n: Integer;
  sum_: Int64;
  a, b: Byte;
  rowA, rowB: PRColorArray;
begin
  Result := 0;
  if (RefRaster = nil) or (CurRaster = nil) then
      Exit;
  if (RefRaster.Width <> CurRaster.Width) or (RefRaster.Height <> CurRaster.Height) then
    begin
      Result := 1;
      Exit;
    end;
  RefRaster.ReadyBits;
  CurRaster.ReadyBits;
  step := FBlockSize;
  if step < 1 then
      step := 1;
  sum_ := 0;
  n := 0;
  y := 0;
  while y < CurRaster.Height do
    begin
      rowA := RefRaster.ScanLine[y];
      rowB := CurRaster.ScanLine[y];
      x := 0;
      while x < CurRaster.Width do
        begin
          a := RColor2Gray(rowA^[x]);
          b := RColor2Gray(rowB^[x]);
          inc(sum_, Abs(Integer(a) - Integer(b)));
          inc(n);
          inc(x, step);
        end;
      inc(y, step);
    end;
  if n > 0 then
      Result := sum_ / (n * 255);
end;

function TMotion.IsSceneChanged(RefRaster, CurRaster: TRaster; Threshold: TGeoFloat): Boolean;
begin
  Result := SceneChangeScore(RefRaster, CurRaster) >= Threshold;
end;

{ ****************************************************************************** }
{ * TMotionPoolStats                                                           * }
{ ****************************************************************************** }

procedure TMotionPoolStats.Reset;
begin
  KeyFrame := False;
  AutoKeyFrame := False;
  HintIgnored := False;
  BlockCount := 0;
  SkipCount := 0;
  InterCount := 0;
  IntraCount := 0;
  PayloadSize := 0;
  StreamSize := 0;
  ReferenceSize := 0;
  SSE := 0;
  MismatchBlocks := 0;
  MismatchLuma := 0;
  MismatchChroma := 0;
end;

{ ****************************************************************************** }
{ * TMotionDataPool                                                            * }
{ ****************************************************************************** }

constructor TMotionDataPool.Create;
begin
  inherited Create;
  FLocalParallel := False;
  FCodec := mcmYUV420Z;
  FIncludeReference := False;
  FStrictReferenceCheck := True;
  FAutoKeyFrameOnMissingReference := True;

  FEncoded := TMS64.Create;
  FPayload := TMS64.Create;
  FPayloadStored := TMS64.Create;
  FRefRaw := TMS64.Create;
  FRefStored := TMS64.Create;

  FRefY := TMotionPlane.Create;
  FRefU := TMotionPlane.Create;
  FRefV := TMotionPlane.Create;
  FNextY := TMotionPlane.Create;
  FNextU := TMotionPlane.Create;
  FNextV := TMotionPlane.Create;
  FSrcY := TMotionPlane.Create;
  FSrcU := TMotionPlane.Create;
  FSrcV := TMotionPlane.Create;
  FPredY := TMotionPlane.Create;
  FPredU := TMotionPlane.Create;
  FPredV := TMotionPlane.Create;

  FEstField := TMotionVectorField.Create;
  FPrevMV := TMotionVectorField.Create;
  FCurMV := TMotionVectorField.Create;

  FFrameWidth := 0;
  FFrameHeight := 0;
  FBlockSize := 16;
  FGridW := 0;
  FGridH := 0;
  FKeyFrame := False;
  FDecoded := False;
  FRefValid := False;
  FRefSignature := 0;
  FStats.Reset;
  SetLength(FCodedMask, 0);
  SetLength(FBlockBuf, 0);
end;

destructor TMotionDataPool.Destroy;
begin
  Clean;
  DisposeObject(FEncoded);
  DisposeObject(FPayload);
  DisposeObject(FPayloadStored);
  DisposeObject(FRefRaw);
  DisposeObject(FRefStored);
  DisposeObject(FRefY);
  DisposeObject(FRefU);
  DisposeObject(FRefV);
  DisposeObject(FNextY);
  DisposeObject(FNextU);
  DisposeObject(FNextV);
  DisposeObject(FSrcY);
  DisposeObject(FSrcU);
  DisposeObject(FSrcV);
  DisposeObject(FPredY);
  DisposeObject(FPredU);
  DisposeObject(FPredV);
  DisposeObject(FEstField);
  DisposeObject(FPrevMV);
  DisposeObject(FCurMV);
  inherited Destroy;
end;

function TMotionDataPool.GetStreamSize: Int64;
begin
  Result := FEncoded.Size;
end;

function TMotionDataPool.GetEncrypt: TMotionEncrypt;
begin
  case FCodec of
    mcmLumaOnly:
        Result := meGrayscale;
    mcmYUV420:
        Result := meColor255;
  else
    Result := meOptiYUV422;
  end;
end;

procedure TMotionDataPool.SetEncrypt(const Value: TMotionEncrypt);
begin
  case Value of
    meGrayscale:
        FCodec := mcmLumaOnly;
    meColor255, meYUV422:
        FCodec := mcmYUV420;
  else
    FCodec := mcmYUV420Z;
  end;
end;

procedure TMotionDataPool.Clean;
begin
  FEncoded.Size := 0;
  FEncoded.Position := 0;
  FPayload.Size := 0;
  FPayload.Position := 0;
  FPayloadStored.Size := 0;
  FPayloadStored.Position := 0;
  FRefRaw.Size := 0;
  FRefRaw.Position := 0;
  FRefStored.Size := 0;
  FRefStored.Position := 0;
  FDecoded := False;
  FKeyFrame := False;
  FStats.Reset;
  SetLength(FCodedMask, 0);
end;

procedure TMotionDataPool.ResetCodec;
begin
  Clean;
  FRefY.SetSize(0, 0);
  FRefU.SetSize(0, 0);
  FRefV.SetSize(0, 0);
  FNextY.SetSize(0, 0);
  FNextU.SetSize(0, 0);
  FNextV.SetSize(0, 0);
  FPrevMV.Reset(0, 0, 16, mop16x16);
  FCurMV.Reset(0, 0, 16, mop16x16);
  FEstField.Reset(0, 0, 16, mop16x16);
  FRefValid := False;
  FRefSignature := 0;
  FFrameWidth := 0;
  FFrameHeight := 0;
  FGridW := 0;
  FGridH := 0;
end;

class function TMotionDataPool.CanLoad(stream: TMS64): Boolean;
var
  bak: Int64;
  buff: array [0 .. 3] of Byte;
begin
  Result := False;
  if stream = nil then
      Exit;
  if stream.Size < MOTION_HEADER_SIZE then
      Exit;
  bak := stream.Position;
  try
    stream.Position := 0;
    stream.ReadPtr(@buff[0], 4);
    Result := (buff[0] = MOTION_STREAM_MAGIC[0]) and (buff[1] = MOTION_STREAM_MAGIC[1]) and
      (buff[2] = MOTION_STREAM_MAGIC[2]) and (buff[3] = MOTION_STREAM_MAGIC[3]);
    if Result then
      begin
        stream.Position := 4;
        Result := stream.ReadUInt8 <= MOTION_STREAM_VERSION;
      end;
  finally
    stream.Position := bak;
  end;
end;

procedure TMotionDataPool.SaveToStream(stream: TMS64);
begin
  if stream = nil then
      Exit;
  if FEncoded.Size <= 0 then
      raise Core_Exception.Create('TMotionDataPool.SaveToStream: no frame has been coded yet');
  stream.WritePtr(FEncoded.Memory, FEncoded.Size);
end;

function TMotionDataPool.Parse_Header(stream: TMS64; out Hdr: TMotionFrameHeader): Boolean;
var
  magic: array [0 .. 3] of Byte;
  gw, gh: Word;
  fw, fh: Cardinal;
  ref_size, pay_size: Cardinal;
  start: Int64;
begin
  Result := False;
  FillChar(Hdr, SizeOf(Hdr), 0);
  if stream = nil then
      Exit;
  { the frame starts at the current stream position, which lets several frames
    share one stream; the position is left right after the header }
  start := stream.Position;
  if start < 0 then
      Exit;
  if stream.Size - start < MOTION_HEADER_SIZE then
      Exit;
  stream.ReadPtr(@magic[0], 4);
  if (magic[0] <> MOTION_STREAM_MAGIC[0]) or (magic[1] <> MOTION_STREAM_MAGIC[1]) or
    (magic[2] <> MOTION_STREAM_MAGIC[2]) or (magic[3] <> MOTION_STREAM_MAGIC[3]) then
      Exit;
  Hdr.Version := stream.ReadUInt8;
  if Hdr.Version > MOTION_STREAM_VERSION then
      Exit;
  Hdr.Flags := stream.ReadUInt8;
  Hdr.Codec := stream.ReadUInt8;
  Hdr.BlockSize := stream.ReadUInt8;
  gw := stream.ReadUInt16;
  gh := stream.ReadUInt16;
  fw := stream.ReadUInt32;
  fh := stream.ReadUInt32;
  Hdr.ReferenceSignature := stream.ReadUInt64;
  ref_size := stream.ReadUInt32;
  pay_size := stream.ReadUInt32;
  Hdr.ReferenceSize := ref_size;
  Hdr.PayloadSize := pay_size;
  Hdr.GridWidth := gw;
  Hdr.GridHeight := gh;
  Hdr.FrameWidth := fw;
  Hdr.FrameHeight := fh;

  if Hdr.Codec > Ord(High(TMotionCodecMode)) then
      Exit;
  if (Hdr.BlockSize < 2) or (fw = 0) or (fh = 0) then
      Exit;
  if gw <> ((Integer(fw) + Hdr.BlockSize - 1) div Hdr.BlockSize) then
      Exit;
  if gh <> ((Integer(fh) + Hdr.BlockSize - 1) div Hdr.BlockSize) then
      Exit;
  if Int64(ref_size) + Int64(pay_size) + MOTION_HEADER_SIZE > stream.Size - start then
      Exit;

  Hdr.KeyFrame := (Hdr.Flags and MOTION_FLAG_KEY_FRAME) <> 0;
  Hdr.ReferenceEmbedded := (Hdr.Flags and MOTION_FLAG_REFERENCE) <> 0;
  if Hdr.KeyFrame then
      Hdr.ReferenceSize := 0;
  Result := True;
end;

procedure TMotionDataPool.LoadFromStream(stream: TMS64);
var
  n, start: Int64;
  Hdr: TMotionFrameHeader;
begin
  if stream = nil then
      Exit;
  start := stream.Position;
  { Parse_Header consumed the header of the frame at the current position; the
    whole frame, header included, must be copied from that position, because
    Decode_Frame re-parses it and addresses its payload with absolute offsets. }
  if not Parse_Header(stream, Hdr) then
      raise Core_Exception.Create('TMotionDataPool.LoadFromStream: invalid or truncated motion frame');
  Clean;
  n := MOTION_HEADER_SIZE + Int64(Hdr.ReferenceSize) + Int64(Hdr.PayloadSize);
  FEncoded.Size := n;
  FEncoded.Position := 0;
  stream.Position := start;
  FEncoded.CopyFrom(stream, n);
  FEncoded.Position := 0;

  FFrameWidth := Hdr.FrameWidth;
  FFrameHeight := Hdr.FrameHeight;
  FBlockSize := Hdr.BlockSize;
  FGridW := Hdr.GridWidth;
  FGridH := Hdr.GridHeight;
  FCodec := TMotionCodecMode(Hdr.Codec);
  FKeyFrame := Hdr.KeyFrame;
  { Deliberately *not* copying Hdr.ReferenceSignature into FRefSignature: that
    field describes the reference this pool actually holds.  Overwriting it here
    would make the strict reference check compare the header against itself, so
    a frame decoded against the wrong reference would silently succeed. }
  FStats.Reset;
  FStats.KeyFrame := Hdr.KeyFrame;
  FStats.ReferenceSize := Hdr.ReferenceSize;
  FStats.PayloadSize := Hdr.PayloadSize;
  FStats.StreamSize := n;
  FStats.BlockCount := FGridW * FGridH;
  FDecoded := False;
end;

function TMotionDataPool.Header: TMotionFrameHeader;
begin
  FillChar(Result, SizeOf(Result), 0);
  if FEncoded.Size <= 0 then
      Exit;
  FEncoded.Position := 0;
  if not Parse_Header(FEncoded, Result) then
      FillChar(Result, SizeOf(Result), 0);
end;

procedure TMotionDataPool.Prepare_Planes;
var
  cw, ch: Integer;
begin
  cw := (FFrameWidth + 1) div 2;
  ch := (FFrameHeight + 1) div 2;
  FNextY.SetSizeAndClear(FFrameWidth, FFrameHeight);
  FNextU.SetSizeAndClear(cw, ch);
  FNextV.SetSizeAndClear(cw, ch);
  FSrcY.SetSize(FFrameWidth, FFrameHeight);
  FSrcU.SetSize(cw, ch);
  FSrcV.SetSize(cw, ch);
  FPredY.SetSize(FBlockSize, FBlockSize);
  FPredU.SetSize((FBlockSize + 1) div 2, (FBlockSize + 1) div 2);
  FPredV.SetSize((FBlockSize + 1) div 2, (FBlockSize + 1) div 2);
  if Length(FBlockBuf) < FBlockSize * FBlockSize * 2 + 8 then
      SetLength(FBlockBuf, FBlockSize * FBlockSize * 2 + 8);
  if Length(FCodedMask) <> FGridW * FGridH then
    begin
      SetLength(FCodedMask, FGridW * FGridH);
      if FGridW * FGridH > 0 then
          FillChar(FCodedMask[0], FGridW * FGridH * SizeOf(Boolean), 0);
    end
  else if FGridW * FGridH > 0 then
      FillChar(FCodedMask[0], FGridW * FGridH * SizeOf(Boolean), 0);
end;

procedure TMotionDataPool.Build_Source_Planes(raster: TRaster);
var
  x, y, cx, cy, dx, dy, cw, ch, sum_u, sum_v, cnt, u, v: Integer;
  row: PRColorArray;
  dst: PByteBuffer;
begin
  raster.ReadyBits;
  for y := 0 to FFrameHeight - 1 do
    begin
      row := raster.ScanLine[y];
      dst := PByteBuffer(@FSrcY.Bits^[Int64(y) * FFrameWidth]);
      for x := 0 to FFrameWidth - 1 do
          dst^[x] := Motion_RGB_To_Y(row^[x]);
    end;

  cw := (FFrameWidth + 1) div 2;
  ch := (FFrameHeight + 1) div 2;
  for cy := 0 to ch - 1 do
    for cx := 0 to cw - 1 do
      begin
        sum_u := 0;
        sum_v := 0;
        cnt := 0;
        for dy := 0 to 1 do
          begin
            y := cy * 2 + dy;
            if y < FFrameHeight then
              begin
                row := raster.ScanLine[y];
                for dx := 0 to 1 do
                  begin
                    x := cx * 2 + dx;
                    if x < FFrameWidth then
                      begin
                        Motion_RGB_To_UV(row^[x], u, v);
                        inc(sum_u, u);
                        inc(sum_v, v);
                        inc(cnt);
                      end;
                  end;
              end;
          end;
        if cnt > 0 then
          begin
            FSrcU.Bits^[Int64(cy) * cw + cx] := sum_u div cnt;
            FSrcV.Bits^[Int64(cy) * cw + cx] := sum_v div cnt;
          end;
      end;
end;

procedure TMotionDataPool.Build_Reference_Bytes;
begin
  FRefRaw.Size := 0;
  FRefRaw.Position := 0;
  if FRefY.MemorySize > 0 then
      FRefRaw.WritePtr(FRefY.Bits, FRefY.MemorySize);
  if FRefU.MemorySize > 0 then
      FRefRaw.WritePtr(FRefU.Bits, FRefU.MemorySize);
  if FRefV.MemorySize > 0 then
      FRefRaw.WritePtr(FRefV.Bits, FRefV.MemorySize);
  FRefStored.Size := 0;
  FRefStored.Position := 0;
  if FRefRaw.Size <= 0 then
      Exit;
  FRefRaw.Position := 0;
  if FCodec = mcmYUV420Z then
    begin
      if not CompressStream(FRefRaw, FRefStored) then
          raise Core_Exception.Create('TMotionDataPool: reference compression failed');
    end
  else
      FRefStored.CopyFrom(FRefRaw, FRefRaw.Size);
  FRefStored.Position := 0;
  FRefRaw.Position := 0;
end;

procedure TMotionDataPool.Load_Reference_Bytes;
var
  n1, n2, need: Int64;
begin
  n1 := Int64(FFrameWidth) * FFrameHeight;
  n2 := Int64((FFrameWidth + 1) div 2) * ((FFrameHeight + 1) div 2);
  need := n1 + n2 + n2;
  if FRefRaw.Size <> need then
      raise Core_Exception.Create('TMotionDataPool: embedded reference has the wrong size');
  FRefY.SetSize(FFrameWidth, FFrameHeight);
  FRefU.SetSize((FFrameWidth + 1) div 2, (FFrameHeight + 1) div 2);
  FRefV.SetSize((FFrameWidth + 1) div 2, (FFrameHeight + 1) div 2);
  FRefRaw.Position := 0;
  FRefRaw.ReadPtr(FRefY.Bits, n1);
  FRefRaw.ReadPtr(FRefU.Bits, n2);
  FRefRaw.ReadPtr(FRefV.Bits, n2);
  FRefValid := True;
  FRefSignature := Motion_Reference_Signature(FRefY, FRefU, FRefV);
end;

function TMotionDataPool.Predictor_Of(bx, by: Integer): TMotionVector;
begin
  if (FPrevMV.BlockWidth = FGridW) and (FPrevMV.BlockHeight = FGridH) then
      Result := FPrevMV.Predictor(bx, by)
  else
      Result.Clear;
end;

function TMotionDataPool.Block_SAD_To_Source(bx, by, w, h: Integer;
  const MV: TMotionVector): Int64;
begin
  if not TMotion_Block_SAD(FRefY, FSrcY, bx, by, w, h, MV.X, MV.Y, High(Int64), Result) then
      Result := High(Int64);
end;

procedure TMotionDataPool.Mark_Coded(bx, by: Integer);
begin
  if (bx >= 0) and (by >= 0) and (by * FGridW + bx < Length(FCodedMask)) then
      FCodedMask[by * FGridW + bx] := True;
end;

procedure TMotionDataPool.Write_Block_Record(Mode: TMotionBlockMode;
  const MV, PMV: TMotionVector; const Size: Integer);
begin
  case Mode of
    mobmSkip:
        FPayload.WriteUInt8(MOTION_BLOCK_SKIP);
    mobmInter:
      begin
        FPayload.WriteUInt8(MOTION_BLOCK_INTER);
        FPayload.WriteInt16(SmallInt(MV.X - PMV.X));
        FPayload.WriteInt16(SmallInt(MV.Y - PMV.Y));
        FPayload.WriteUInt32(Cardinal(Size));
        if Size > 0 then
            FPayload.WritePtr(@FBlockBuf[0], Size);
      end;
    mobmIntra:
      begin
        FPayload.WriteUInt8(MOTION_BLOCK_INTRA);
        FPayload.WriteUInt32(Cardinal(Size));
        if Size > 0 then
            FPayload.WritePtr(@FBlockBuf[0], Size);
      end;
  end;
end;

{ Copy the current source block (Y, U and V) into FBlockBuf, emit an intra
  record and reconstruct it.  Intra is also the escape path of the encoder. }
function TMotionDataPool.Code_Intra(bx, by, w, h: Integer;
  const PMV: TMotionVector): TMotionBlockMode;
var
  j, cw, ch, cwW, p: Integer;
begin
  cw := (w + 1) div 2;
  ch := (h + 1) div 2;
  cwW := (FFrameWidth + 1) div 2;
  p := 0;
  for j := 0 to h - 1 do
    begin
      Move(FSrcY.Bits^[Int64(by + j) * FFrameWidth + bx], FBlockBuf[p], w);
      inc(p, w);
    end;
  for j := 0 to ch - 1 do
    begin
      Move(FSrcU.Bits^[Int64((by div 2) + j) * cwW + (bx div 2)], FBlockBuf[p], cw);
      inc(p, cw);
    end;
  for j := 0 to ch - 1 do
    begin
      Move(FSrcV.Bits^[Int64((by div 2) + j) * cwW + (bx div 2)], FBlockBuf[p], cw);
      inc(p, cw);
    end;
  Write_Block_Record(mobmIntra, PMV, PMV, p);
  Apply_Block(bx, by, w, h, mobmIntra, PMV, @FBlockBuf[0], p);
  FCurMV.SetVector(bx div FBlockSize, by div FBlockSize, PMV);
  inc(FStats.IntraCount);
  Mark_Coded(bx div FBlockSize, by div FBlockSize);
  Result := mobmIntra;
end;

{ Build the prediction for the given vector, code the residual.  Returns
  mobmInter on success, mobmIntra when the residual does not fit the signed
  8 bit range (the caller must then fall back to Code_Intra). }
function TMotionDataPool.Code_Inter(bx, by, w, h: Integer;
  const PMV, MV: TMotionVector): TMotionBlockMode;
var
  i, j, cw, ch, cwW, sb, cb, p, r: Integer;
  fits: Boolean;
begin
  cw := (w + 1) div 2;
  ch := (h + 1) div 2;
  cwW := (FFrameWidth + 1) div 2;
  sb := FBlockSize;
  cb := (FBlockSize + 1) div 2;

  Motion_Compensate_Block(FRefY, FRefU, FRefV, bx, by, w, h, MV, FPredY.Bits, FPredU.Bits,
    FPredV.Bits, sb, cb);

  fits := True;
  p := 0;
  for j := 0 to h - 1 do
    for i := 0 to w - 1 do
      begin
        r := Integer(FSrcY.Bits^[Int64(by + j) * FFrameWidth + bx + i]) - Integer(FPredY.Bits^[j * sb + i]);
        if (r < -127) or (r > 127) then
            fits := False;
        FBlockBuf[p] := Byte(Motion_Clamp_Byte(r + 128));
        inc(p);
      end;

  if FCodec <> mcmLumaOnly then
    for j := 0 to ch - 1 do
      for i := 0 to cw - 1 do
        begin
          r := Integer(FSrcU.Bits^[Int64((by div 2) + j) * cwW + (bx div 2) + i]) -
            Integer(FPredU.Bits^[j * cb + i]);
          if (r < -127) or (r > 127) then
              fits := False;
          FBlockBuf[p] := Byte(Motion_Clamp_Byte(r + 128));
          inc(p);
          r := Integer(FSrcV.Bits^[Int64((by div 2) + j) * cwW + (bx div 2) + i]) -
            Integer(FPredV.Bits^[j * cb + i]);
          if (r < -127) or (r > 127) then
              fits := False;
          FBlockBuf[p] := Byte(Motion_Clamp_Byte(r + 128));
          inc(p);
        end;

  if not fits then
    begin
      Result := mobmIntra;
      Exit;
    end;

  Write_Block_Record(mobmInter, MV, PMV, p);
  Apply_Block(bx, by, w, h, mobmInter, MV, @FBlockBuf[0], p);
  FCurMV.SetVector(bx div FBlockSize, by div FBlockSize, MV);
  inc(FStats.InterCount);
  Mark_Coded(bx div FBlockSize, by div FBlockSize);
  Result := mobmInter;
end;

{ The single reconstruction path shared by the encoder and the decoder. }
procedure TMotionDataPool.Apply_Block(bx, by, w, h: Integer; Mode: TMotionBlockMode;
  const MV: TMotionVector; data: PByteBuffer; const dataLen: Integer);
var
  i, j, cw, ch, cwW, sb, cb, p, r, v, need: Integer;
  chroma_res: Boolean;
begin
  cw := (w + 1) div 2;
  ch := (h + 1) div 2;
  cwW := (FFrameWidth + 1) div 2;
  sb := FBlockSize;
  cb := (FBlockSize + 1) div 2;

  if Mode = mobmIntra then
    begin
      need := w * h + cw * ch * 2;
      if dataLen <> need then
          raise Core_Exception.Create('TMotionDataPool: intra block payload size mismatch');
      p := 0;
      for j := 0 to h - 1 do
        begin
          Move(data[p], FNextY.Bits^[Int64(by + j) * FFrameWidth + bx], w);
          inc(p, w);
        end;
      for j := 0 to ch - 1 do
        begin
          Move(data[p], FNextU.Bits^[Int64((by div 2) + j) * cwW + (bx div 2)], cw);
          inc(p, cw);
        end;
      for j := 0 to ch - 1 do
        begin
          Move(data[p], FNextV.Bits^[Int64((by div 2) + j) * cwW + (bx div 2)], cw);
          inc(p, cw);
        end;
      Exit;
    end;

  if Mode = mobmSkip then
      need := 0
  else if FCodec = mcmLumaOnly then
      need := w * h
  else
      need := w * h + cw * ch * 2;
  if dataLen <> need then
      raise Core_Exception.Create('TMotionDataPool: inter block payload size mismatch');
  { a luma only block carries no chroma residual: the chroma of the block is
    the prediction only, exactly like an inter block that only codes luma. }
  chroma_res := (dataLen > 0) and (FCodec <> mcmLumaOnly);

  Motion_Compensate_Block(FRefY, FRefU, FRefV, bx, by, w, h, MV, FPredY.Bits, FPredU.Bits,
    FPredV.Bits, sb, cb);

  p := 0;
  for j := 0 to h - 1 do
    for i := 0 to w - 1 do
      begin
        v := Integer(FPredY.Bits^[j * sb + i]);
        if dataLen > 0 then
          begin
            inc(v, Integer(data[p]) - 128);
            inc(p);
          end;
        FNextY.Bits^[Int64(by + j) * FFrameWidth + bx + i] := Motion_Clamp_Byte(v);
      end;

  for j := 0 to ch - 1 do
    for i := 0 to cw - 1 do
      begin
        v := Integer(FPredU.Bits^[j * cb + i]);
        if chroma_res then
          begin
            inc(v, Integer(data[p]) - 128);
            inc(p);
          end;
        FNextU.Bits^[Int64((by div 2) + j) * cwW + (bx div 2) + i] := Motion_Clamp_Byte(v);

        v := Integer(FPredV.Bits^[j * cb + i]);
        if chroma_res then
          begin
            inc(v, Integer(data[p]) - 128);
            inc(p);
          end;
        FNextV.Bits^[Int64((by div 2) + j) * cwW + (bx div 2) + i] := Motion_Clamp_Byte(v);
      end;
end;

{ Measure the error of one block against the source and report, separately for
  luma and chroma, whether it is bit exact.  Every coded block must come out
  exact, so these flags are the assertion the encoder makes on itself; they are
  the cheapest guard against a prediction path that silently diverges from the
  reconstruction path. }
procedure TMotionDataPool.Accumulate_SSE(bx, by, w, h: Integer; CheckChroma: Boolean;
  var LumaExact, ChromaExact: Boolean);
var
  i, j, cw, ch, cwW, r: Integer;
begin
  for j := 0 to h - 1 do
    for i := 0 to w - 1 do
      begin
        r := Integer(FSrcY.Bits^[Int64(by + j) * FFrameWidth + bx + i]) -
          Integer(FNextY.Bits^[Int64(by + j) * FFrameWidth + bx + i]);
        if r <> 0 then
            LumaExact := False;
        inc(FStats.SSE, Int64(r) * r);
      end;
  if CheckChroma then
    begin
      cw := (w + 1) div 2;
      ch := (h + 1) div 2;
      cwW := (FFrameWidth + 1) div 2;
      for j := 0 to ch - 1 do
        for i := 0 to cw - 1 do
          begin
            r := Integer(FSrcU.Bits^[Int64((by div 2) + j) * cwW + (bx div 2) + i]) -
              Integer(FNextU.Bits^[Int64((by div 2) + j) * cwW + (bx div 2) + i]);
            if r <> 0 then
                ChromaExact := False;
            inc(FStats.SSE, Int64(r) * r);
            r := Integer(FSrcV.Bits^[Int64((by div 2) + j) * cwW + (bx div 2) + i]) -
              Integer(FNextV.Bits^[Int64((by div 2) + j) * cwW + (bx div 2) + i]);
            if r <> 0 then
                ChromaExact := False;
            inc(FStats.SSE, Int64(r) * r);
          end;
    end;
end;

{ Accumulate the error of one block and, for a coded block, record whether the
  reconstruction is exact.  Skipped blocks are expected to differ, so they only
  feed SSE; a coded block that differs is a coder defect and is counted. }
procedure TMotionDataPool.Note_Block(bx, by, w, h: Integer; Coded, CheckChroma: Boolean);
var
  luma_ok, chroma_ok: Boolean;
begin
  luma_ok := True;
  chroma_ok := True;
  Accumulate_SSE(bx, by, w, h, CheckChroma, luma_ok, chroma_ok);
  if not Coded then
      Exit;
  if not (luma_ok and chroma_ok) then
      inc(FStats.MismatchBlocks);
  if not luma_ok then
      inc(FStats.MismatchLuma);
  if not chroma_ok then
      inc(FStats.MismatchChroma);
end;

procedure TMotionDataPool.Flush_Skip_Run(var Run: Integer);
begin
  if Run = 1 then
      FPayload.WriteUInt8(MOTION_BLOCK_SKIP)
  else if Run > 1 then
    begin
      FPayload.WriteUInt8(MOTION_BLOCK_SKIP_RUN);
      FPayload.WriteUInt16(Word(Run));
    end;
  Run := 0;
end;

procedure TMotionDataPool.BuildDiffData(KeyFrame_: Boolean; MotionDiff: TMorphologyBinaryzation;
  Motion: TMotion; raster: TRaster);
var
  key: Boolean;
  gw, gh, bs, bx, by, w, h, ox, oy, run, i: Integer;
  pmv, seed, best: TMotionVector;
  skip_thr, sad_p: Int64;
  forced, hint_ok, found: Boolean;
  mode: TMotionBlockMode;
  Hdr: TMotionFrameHeader;
begin
  if raster = nil then
      raise Core_Exception.Create('TMotionDataPool.BuildDiffData: raster is nil');
  if (raster.Width <= 0) or (raster.Height <= 0) then
      raise Core_Exception.Create('TMotionDataPool.BuildDiffData: raster is empty');
  if Motion = nil then
      raise Core_Exception.Create('TMotionDataPool.BuildDiffData: motion analyser is nil');

  bs := Motion.BlockSize;
  if bs < 2 then
      raise Core_Exception.Create('TMotionDataPool.BuildDiffData: block size must be >= 2');
  if (FCodec <> mcmLumaOnly) and Odd(bs) then
      raise Core_Exception.Create('TMotionDataPool.BuildDiffData: 4:2:0 coding needs an even block size');

  key := KeyFrame_;
  if (not key) and (not FRefValid) then
    begin
      if FAutoKeyFrameOnMissingReference then
          key := True
      else
          raise Core_Exception.Create('TMotionDataPool.BuildDiffData: a P frame needs a reference frame');
    end;

  Clean;
  FKeyFrame := key;
  FFrameWidth := raster.Width;
  FFrameHeight := raster.Height;
  FBlockSize := bs;
  FGridW := (FFrameWidth + bs - 1) div bs;
  FGridH := (FFrameHeight + bs - 1) div bs;
  if FGridW > $FFFF then
      raise Core_Exception.Create('TMotionDataPool.BuildDiffData: block grid too wide for the bitstream');

  FStats.Reset;
  FStats.KeyFrame := key;
  FStats.AutoKeyFrame := (not KeyFrame_) and key;
  FStats.BlockCount := FGridW * FGridH;

  Prepare_Planes;
  Build_Source_Planes(raster);

  FEstField.Reset(FGridW, FGridH, bs, mop16x16);
  FCurMV.Reset(FGridW, FGridH, bs, mop16x16);

  hint_ok := False;
  if (not key) and (MotionDiff <> nil) then
    begin
      if (MotionDiff.Width = FGridW) and (MotionDiff.Height = FGridH) then
          hint_ok := True
      else
          FStats.HintIgnored := True;
    end;

  FPayload.Size := 0;
  FPayload.Position := 0;
  run := 0;
  gw := FGridW;
  gh := FGridH;

  for by := 0 to gh - 1 do
    for bx := 0 to gw - 1 do
      begin
        ox := bx * bs;
        oy := by * bs;
        w := Motion_Min(bs, FFrameWidth - ox);
        h := Motion_Min(bs, FFrameHeight - oy);
        if (w <= 0) or (h <= 0) then
            continue;

        pmv := Predictor_Of(bx, by);

        if key then
          begin
            FEstField.SetVector(bx, by, pmv);
            Code_Intra(ox, oy, w, h, pmv);
            Note_Block(ox, oy, w, h, True, True);
          end
        else
          begin
            forced := hint_ok and MotionDiff[bx, by];
            skip_thr := Motion.SkipThreshold(w, h);
            sad_p := Block_SAD_To_Source(ox, oy, w, h, pmv);

            if (not forced) and (sad_p <= skip_thr) then
              begin
                { skip: the vector *is* the predictor, so nothing is coded }
                inc(run);
                if run >= 65000 then
                    Flush_Skip_Run(run);
                FEstField.SetVector(bx, by, pmv);
                FCurMV.SetVector(bx, by, pmv);
                Apply_Block(ox, oy, w, h, mobmSkip, pmv, nil, 0);
                inc(FStats.SkipCount);
                Note_Block(ox, oy, w, h, False, False);
              end
            else
              begin
                Flush_Skip_Run(run);
                seed.Clear;
                if FPrevMV.InRange(bx, by) then
                    seed := FPrevMV.GetVector(bx, by);
                found := Motion.SearchBlock(FRefY, FSrcY, ox, oy, w, h, pmv, seed, best);
                if found then
                    FEstField.SetVector(bx, by, best)
                else
                    FEstField.SetVector(bx, by, pmv);

                if not found then
                  begin
                    Code_Intra(ox, oy, w, h, pmv);
                    Note_Block(ox, oy, w, h, True, True);
                  end
                else
                  begin
                    mode := Code_Inter(ox, oy, w, h, pmv, best);
                    if mode = mobmIntra then
                      begin
                        { the residual did not fit: intra escape }
                        Code_Intra(ox, oy, w, h, pmv);
                        Note_Block(ox, oy, w, h, True, True);
                      end
                    else
                        { a luma only P block legitimately keeps the old chroma }
                        Note_Block(ox, oy, w, h, True, FCodec <> mcmLumaOnly);
                  end;
              end;
          end;
      end;
  Flush_Skip_Run(run);

  { serialize: header, optional embedded reference, payload }
  FPayloadStored.Size := 0;
  FPayloadStored.Position := 0;
  FPayload.Position := 0;
  if FCodec = mcmYUV420Z then
    begin
      if not CompressStream(FPayload, FPayloadStored) then
          raise Core_Exception.Create('TMotionDataPool: payload compression failed');
    end
  else
      FPayloadStored.CopyFrom(FPayload, FPayload.Size);
  FPayload.Position := 0;
  FStats.PayloadSize := FPayloadStored.Size;

  FStats.ReferenceSize := 0;
  FRefStored.Size := 0;
  FRefStored.Position := 0;
  if (not key) and FIncludeReference then
    begin
      Build_Reference_Bytes;
      FStats.ReferenceSize := FRefStored.Size;
    end;

  FillChar(Hdr, SizeOf(Hdr), 0);
  Hdr.Version := MOTION_STREAM_VERSION;
  Hdr.Flags := 0;
  if key then
      Hdr.Flags := Hdr.Flags or MOTION_FLAG_KEY_FRAME;
  if FStats.ReferenceSize > 0 then
      Hdr.Flags := Hdr.Flags or MOTION_FLAG_REFERENCE;
  Hdr.Codec := Ord(FCodec);
  Hdr.BlockSize := Byte(bs);
  Hdr.GridWidth := FGridW;
  Hdr.GridHeight := FGridH;
  Hdr.FrameWidth := FFrameWidth;
  Hdr.FrameHeight := FFrameHeight;
  if key then
      Hdr.ReferenceSignature := 0
  else
      Hdr.ReferenceSignature := Motion_Reference_Signature(FRefY, FRefU, FRefV);
  Hdr.ReferenceSize := FStats.ReferenceSize;
  Hdr.PayloadSize := FStats.PayloadSize;

  FEncoded.Size := 0;
  FEncoded.Position := 0;
  FEncoded.WritePtr(@MOTION_STREAM_MAGIC[0], 4);
  FEncoded.WriteUInt8(Hdr.Version);
  FEncoded.WriteUInt8(Hdr.Flags);
  FEncoded.WriteUInt8(Hdr.Codec);
  FEncoded.WriteUInt8(Hdr.BlockSize);
  FEncoded.WriteUInt16(Word(Hdr.GridWidth));
  FEncoded.WriteUInt16(Word(Hdr.GridHeight));
  FEncoded.WriteUInt32(Cardinal(Hdr.FrameWidth));
  FEncoded.WriteUInt32(Cardinal(Hdr.FrameHeight));
  FEncoded.WriteUInt64(Hdr.ReferenceSignature);
  FEncoded.WriteUInt32(Cardinal(Hdr.ReferenceSize));
  FEncoded.WriteUInt32(Cardinal(Hdr.PayloadSize));
  if Hdr.ReferenceSize > 0 then
    begin
      FRefStored.Position := 0;
      FEncoded.WritePtr(FRefStored.Memory, FRefStored.Size);
    end;
  if Hdr.PayloadSize > 0 then
    begin
      FPayloadStored.Position := 0;
      FEncoded.WritePtr(FPayloadStored.Memory, FPayloadStored.Size);
    end;
  FEncoded.Position := 0;
  FStats.StreamSize := FEncoded.Size;

  { the reconstruction becomes the new reference, the previous reference
    becomes the scratch planes of the next frame }
  FRefY.SwapData(FNextY);
  FRefU.SwapData(FNextU);
  FRefV.SwapData(FNextV);

  FRefSignature := Motion_Reference_Signature(FRefY, FRefU, FRefV);
  FRefValid := True;
  FPrevMV.Assign(FCurMV);
  FDecoded := True;
  { the mask of coded blocks was filled while encoding; a second PatchRaster
    must not decode again, it will reuse the planes }
end;

procedure TMotionDataPool.Read_Stored_Payload(const Offset, Size: Integer);
begin
  FPayloadStored.Size := 0;
  FPayloadStored.Position := 0;
  FPayload.Size := 0;
  FPayload.Position := 0;
  if Size <= 0 then
      Exit;
  if Int64(Offset) + Size > FEncoded.Size then
      raise Core_Exception.Create('TMotionDataPool: payload outside the bitstream');
  FEncoded.Position := Offset;
  FPayloadStored.Size := Size;
  FPayloadStored.Position := 0;
  FPayloadStored.CopyFrom(FEncoded, Size);
  if FCodec = mcmYUV420Z then
    begin
      FPayloadStored.Position := 0;
      if not DecompressStream(FPayloadStored, FPayload) then
          raise Core_Exception.Create('TMotionDataPool: payload decompression failed');
    end
  else
    begin
      { the stored form was just filled, so its position points past the data:
        rewind before reading it back }
      FPayloadStored.Position := 0;
      FPayload.CopyFrom(FPayloadStored, Size);
    end;
  FPayload.Position := 0;
end;

procedure TMotionDataPool.Decode_Frame;
var
  Hdr: TMotionFrameHeader;
  bx, by, ox, oy, w, h, idx, total, k, cnt, len, mvd_x, mvd_y: Integer;
  pmv, mv: TMotionVector;
  bmode: Byte;
  data: PByteBuffer;
begin
  if FEncoded.Size <= 0 then
      raise Core_Exception.Create('TMotionDataPool.Decode_Frame: no frame data');
  FEncoded.Position := 0;
  if not Parse_Header(FEncoded, Hdr) then
      raise Core_Exception.Create('TMotionDataPool.Decode_Frame: header rejected');

  FFrameWidth := Hdr.FrameWidth;
  FFrameHeight := Hdr.FrameHeight;
  FBlockSize := Hdr.BlockSize;
  FGridW := Hdr.GridWidth;
  FGridH := Hdr.GridHeight;
  FCodec := TMotionCodecMode(Hdr.Codec);
  FKeyFrame := Hdr.KeyFrame;
  FStats.Reset;
  FStats.KeyFrame := Hdr.KeyFrame;
  FStats.BlockCount := FGridW * FGridH;
  FStats.ReferenceSize := Hdr.ReferenceSize;
  FStats.PayloadSize := Hdr.PayloadSize;
  FStats.StreamSize := FEncoded.Size;

  { resolve the reference frame }
  if Hdr.ReferenceEmbedded then
    begin
      if Hdr.ReferenceSize <= 0 then
          raise Core_Exception.Create('TMotionDataPool.Decode_Frame: reference flag without data');
      { A decoder that already holds a reference must not be switched to another
        reference base silently: the frame would be reconstructed against the
        wrong predictor state and still look successful.  Compare signatures
        before the embedded reference replaces the current one.  A fresh decoder
        (no reference yet) simply adopts the embedded frame. }
      if FStrictReferenceCheck and FRefValid and (Hdr.ReferenceSignature <> 0) and
        (FRefSignature <> Hdr.ReferenceSignature) then
          raise Core_Exception.Create('TMotionDataPool.Decode_Frame: embedded reference does not match the decoder reference');
      FEncoded.Position := MOTION_HEADER_SIZE;
      FRefStored.Size := Hdr.ReferenceSize;
      FRefStored.Position := 0;
      FRefStored.CopyFrom(FEncoded, Hdr.ReferenceSize);
      FRefRaw.Size := 0;
      FRefRaw.Position := 0;
      if FCodec = mcmYUV420Z then
        begin
          FRefStored.Position := 0;
          if not DecompressStream(FRefStored, FRefRaw) then
              raise Core_Exception.Create('TMotionDataPool.Decode_Frame: reference decompression failed');
        end
      else
        begin
          FRefStored.Position := 0;
          FRefRaw.CopyFrom(FRefStored, Hdr.ReferenceSize);
        end;
      FRefRaw.Position := 0;
      Load_Reference_Bytes;
      { the bytes actually decoded must hash to what the encoder wrote: this is
        the corruption check, not the context check above }
      if FStrictReferenceCheck and (Hdr.ReferenceSignature <> 0) and
        (Hdr.ReferenceSignature <> FRefSignature) then
          raise Core_Exception.Create('TMotionDataPool.Decode_Frame: embedded reference is corrupt');
    end
  else if not Hdr.KeyFrame then
    begin
      if not FRefValid then
          raise Core_Exception.Create('TMotionDataPool.Decode_Frame: P frame without a reference frame');
      if (FRefY.Width <> FFrameWidth) or (FRefY.Height <> FFrameHeight) then
          raise Core_Exception.Create('TMotionDataPool.Decode_Frame: reference frame geometry mismatch');
      if FStrictReferenceCheck and (FRefSignature <> Hdr.ReferenceSignature) then
          raise Core_Exception.Create('TMotionDataPool.Decode_Frame: reference signature mismatch');
    end;

  Prepare_Planes;
  FCurMV.Reset(FGridW, FGridH, FBlockSize, mop16x16);
  Read_Stored_Payload(MOTION_HEADER_SIZE + Hdr.ReferenceSize, Hdr.PayloadSize);

  total := FGridW * FGridH;
  idx := 0;
  while idx < total do
    begin
      bx := idx mod FGridW;
      by := idx div FGridW;
      ox := bx * FBlockSize;
      oy := by * FBlockSize;
      w := Motion_Min(FBlockSize, FFrameWidth - ox);
      h := Motion_Min(FBlockSize, FFrameHeight - oy);
      pmv := Predictor_Of(bx, by);
      mv := pmv;

      if FPayload.Position >= FPayload.Size then
          raise Core_Exception.Create('TMotionDataPool.Decode_Frame: payload truncated');

      bmode := FPayload.ReadUInt8;
      case bmode of
        MOTION_BLOCK_SKIP:
          begin
            { a skip block advances the temporal state exactly like the encoder
              does, otherwise the predictor chain of the next block diverges }
            FCurMV.SetVector(bx, by, mv);
            Apply_Block(ox, oy, w, h, mobmSkip, mv, nil, 0);
            inc(FStats.SkipCount);
            inc(idx);
          end;
        MOTION_BLOCK_SKIP_RUN:
          begin
            cnt := FPayload.ReadUInt16;
            if (cnt < 2) or (idx + cnt > total) then
                raise Core_Exception.Create('TMotionDataPool.Decode_Frame: bad skip run');
            for k := 1 to cnt do
              begin
                bx := idx mod FGridW;
                by := idx div FGridW;
                ox := bx * FBlockSize;
                oy := by * FBlockSize;
                w := Motion_Min(FBlockSize, FFrameWidth - ox);
                h := Motion_Min(FBlockSize, FFrameHeight - oy);
                pmv := Predictor_Of(bx, by);
                FCurMV.SetVector(bx, by, pmv);
                Apply_Block(ox, oy, w, h, mobmSkip, pmv, nil, 0);
                inc(FStats.SkipCount);
                inc(idx);
              end;
          end;
        MOTION_BLOCK_INTER, MOTION_BLOCK_INTRA:
          begin
            if bmode = MOTION_BLOCK_INTER then
              begin
                mvd_x := FPayload.ReadInt16;
                mvd_y := FPayload.ReadInt16;
                mv.X := pmv.X + mvd_x;
                mv.Y := pmv.Y + mvd_y;
                mv.Valid := True;
              end;
            len := FPayload.ReadUInt32;
            if (len < 0) or (FPayload.Position + len > FPayload.Size) then
                raise Core_Exception.Create('TMotionDataPool.Decode_Frame: block payload truncated');
            if len = 0 then
                data := nil
            else
                data := FPayload.PosAsPtr;
            if bmode = MOTION_BLOCK_INTER then
              begin
                Apply_Block(ox, oy, w, h, mobmInter, mv, data, len);
                inc(FStats.InterCount);
                FCurMV.SetVector(bx, by, mv);
                Mark_Coded(bx, by);
              end
            else
              begin
                Apply_Block(ox, oy, w, h, mobmIntra, pmv, data, len);
                inc(FStats.IntraCount);
                FCurMV.SetVector(bx, by, pmv);
                Mark_Coded(bx, by);
              end;
            FPayload.Position := FPayload.Position + len;
            inc(idx);
          end;
      else
        raise Core_Exception.Create('TMotionDataPool.Decode_Frame: unknown block mode in payload');
      end;
    end;

  FRefY.SwapData(FNextY);
  FRefU.SwapData(FNextU);
  FRefV.SwapData(FNextV);
  FRefSignature := Motion_Reference_Signature(FRefY, FRefU, FRefV);
  FRefValid := True;
  FPrevMV.Assign(FCurMV);
  FDecoded := True;
end;

procedure TMotionDataPool.PatchRaster(raster: TRaster; drawState_: Boolean;
  StateColor_: TRColor; stateRaster_: TRaster);
var
  bx, by, ox, oy, w, h: Integer;
begin
  if raster = nil then
      Exit;
  if FEncoded.Size <= 0 then
      raise Core_Exception.Create('TMotionDataPool.PatchRaster: no frame has been coded or loaded');
  if not FDecoded then
      Decode_Frame;

  Motion_YUV420_To_Raster(FRefY, FRefU, FRefV, raster);

  if drawState_ and (stateRaster_ <> nil) then
    begin
      stateRaster_.SetSize(FFrameWidth, FFrameHeight, RColor(0, 0, 0, 0));
      for by := 0 to FGridH - 1 do
        for bx := 0 to FGridW - 1 do
          if (by * FGridW + bx < Length(FCodedMask)) and FCodedMask[by * FGridW + bx] then
            begin
              ox := bx * FBlockSize;
              oy := by * FBlockSize;
              w := Motion_Min(FBlockSize, FFrameWidth - ox);
              h := Motion_Min(FBlockSize, FFrameHeight - oy);
              stateRaster_.FillRect(ox, oy, ox + w, oy + h, StateColor_);
            end;
    end;
end;

procedure TMotionDataPool.PatchRaster(raster: TRaster);
begin
  PatchRaster(raster, False, RColor(0, 0, 0, 0), nil);
end;

end.
