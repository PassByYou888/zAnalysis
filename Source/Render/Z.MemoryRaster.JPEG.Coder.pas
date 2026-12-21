{ ****************************************************************************** }
{ * memory Rasterization JPEG support                                          * }
{ ****************************************************************************** }

unit Z.MemoryRaster.JPEG.Coder;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{$R-}

interface

uses
  SysUtils,
  Z.Core, Z.MemoryStream, Z.PascalStrings,
  Z.MemoryRaster.JPEG.Type_LIB,
  Z.MemoryRaster.JPEG.Marker,
  Z.MemoryRaster.JPEG.MapIterator,
  Z.MemoryRaster.JPEG.DICT,
  Z.MemoryRaster.JPEG.BitStream,
  Z.MemoryRaster.JPEG.ColorTransforms,
  Z.MemoryRaster.JPEG.Huffman;

type
  // Generic coder class.
  TJpegCoder = class(TJPEG_Persistent)
  protected
    FInfo: TJpegInfo;
    FMethod: TJpegDCTCodingMethod;
    FHasCoefficients: Boolean;
    FHasSamples: Boolean;
    FScale: TJpegScale;
    FTileMode: Boolean;
  public
    constructor Create(Owner_: TJPEG_Base_Object; Info_: TJpegInfo); virtual;
    procedure Clear; virtual;
    procedure Initialize(Scale_: TJpegScale); virtual;
    procedure Encode(S: TMS64; Iteration: Cardinal); virtual; abstract;
    procedure Decode(S: TMS64; Iteration: Cardinal); virtual; abstract;
    procedure DecodeBlock(S: TMS64; XStart, YStart, XCount, YCount: Integer); virtual; abstract;
    procedure Finalize; virtual;
    procedure ForwardDCT; virtual; abstract;
    procedure InverseDCT; virtual; abstract;

    procedure SamplesFromImage(Image_: TMapIterator; Transform_: TColorTransform); virtual; abstract;
    procedure SamplesToImage(Image_: TMapIterator; Transform_: TColorTransform); virtual; abstract;

    function CreateDHTMarker: TDHTMarker; virtual;
    property Method: TJpegDCTCodingMethod read FMethod write FMethod;
    property HasCoefficients: Boolean read FHasCoefficients write FHasCoefficients;
    property HasSamples: Boolean read FHasSamples write FHasSamples;
    property Scale: TJpegScale read FScale;
    property TileMode: Boolean read FTileMode write FTileMode;
  end;

  // Common ancestor for blockbased jpeg codecs.
  TJpegBlockCoder = class(TJpegCoder)
  private
    FMaps: TBlockMapList;
    FBuffer: array of Byte;
    FBufferCellStride: Integer;
    FBufferScanStride: Integer;
  protected
    FBlockStride: Integer;
    procedure CorrectBlockStride;
    function BlockstrideForScale(Scale_: TJpegScale): Integer; virtual;
    procedure GetBlockstrideParams(BlockStride_: Integer; var BlockWidth_, McuWidth_, McuHeight_: Integer);
    procedure McuRowFromBuffer(McuY: Integer; BlockWidth_: Integer);
    procedure McuRowToBuffer(McuY: Integer; BlockWidth_: Integer);
    procedure SetupMaps(SpecialSize: Boolean; HorzMcuCount_, VertMcuCount_: Integer);
  public
    constructor Create(Owner_: TJPEG_Base_Object; Info_: TJpegInfo); override;
    destructor Destroy; override;
    procedure Clear; override;
    procedure SamplesFromImage(Image_: TMapIterator; Transform_: TColorTransform); override;
    procedure SamplesToImage(Image_: TMapIterator; Transform_: TColorTransform); override;
    procedure ForwardDCT; override;
    procedure InverseDCT; override;
    property Maps: TBlockMapList read FMaps;
    property BlockStride: Integer read FBlockStride;
  end;

  // Jpeg Baseline coder.
  TJpegBaselineCoder = class(TJpegBlockCoder)
  protected
    FDCCoders: TEntropyCoderList;
    FACCoders: TEntropyCoderList;
    FMcu: array of TMcuBlock;
    FMcuBlockCount: Integer;
    FBitReader: TBitReader;
    FBitWriter: TBitWriter;
    FMcuIndex: Integer;
    FHorzMcuCount, FVertMcuCount: Integer;
    FRstIndex: Integer;
    FZigZag: PZigZagArray;
    FIsDryRun: Boolean;
    FTiles: TJpegTileList;
    procedure DoMcuBlockCount;
    procedure InitializeDecoderTables; virtual;
    procedure InitializeEncoderTables; virtual;
    procedure DecodeMcu(McuX_, McuY_: Integer; Skip: Boolean); virtual;
    procedure EncodeMcu(McuX_, McuY_: Integer); virtual;
    procedure ResetDecoder;
    procedure ResetEncoder;
    procedure HandleEndOfStreamError(S: TMS64); virtual;
    procedure HandleRestartInterval(S: TMS64; Warn: Boolean); virtual;
    procedure HandleHitMarkerError(S: TMS64); virtual;
    function HandleDNLMarker(McuY_: Integer; S: TMS64): Boolean; virtual;
    procedure ResizeVerticalMcu(NewVertMcuCount: Integer); virtual;
  public
    constructor Create(Owner_: TJPEG_Base_Object; Info_: TJpegInfo); override;
    destructor Destroy; override;
    procedure Clear; override;
    procedure Initialize(Scale_: TJpegScale); override;
    procedure Decode(S: TMS64; Iteration: Cardinal); override;
    procedure DecodeBlock(S: TMS64; XStart, YStart, XCount, YCount: Integer); override;
    procedure Encode(S: TMS64; Iteration: Cardinal); override;
    procedure EncodeStripStart(S: TMS64);
    procedure EncodeStrip(S: TMS64);
    procedure EncodeStripClose;
    function CreateDHTMarker: TDHTMarker; override;
  end;

  TJpegProgressiveCoder = class(TJpegBaselineCoder)
  private
    FEOBRun: Integer;
    FIsDCBand: Boolean;
    FIsFirst: Boolean;
  protected
    procedure DecodeMcu(McuX_, McuY_: Integer; Skip: Boolean); override;
    procedure InitializeDecoderTables; override;
    function BlockstrideForScale(Scale_: TJpegScale): Integer; override;
    procedure HandleRestartInterval(S: TMS64; Warn: Boolean); override;
  public
    procedure Decode(S: TMS64; Iteration: Cardinal); override;
    procedure Finalize; override;
  end;

  // Same as baseline coder
  TJpegExtendedCoder = class(TJpegBaselineCoder)
  end;

implementation

uses
  Math;

{ TJpegCoder }

procedure TJpegCoder.Clear;
begin
  FHasCoefficients := False;
  FHasSamples := False;
  FScale := jsFull;
end;

constructor TJpegCoder.Create(Owner_: TJPEG_Base_Object; Info_: TJpegInfo);
begin
  inherited Create;
  FOwner := Owner_;
  FInfo := Info_;
end;

function TJpegCoder.CreateDHTMarker: TDHTMarker;
begin
  Result := nil;
end;

procedure TJpegCoder.Finalize;
begin
  // default does nothing
end;

procedure TJpegCoder.Initialize(Scale_: TJpegScale);
begin
  FScale := Scale_;
end;

{ TJpegBlockCoder }

function TJpegBlockCoder.BlockstrideForScale(Scale_: TJpegScale): Integer;
begin
  case Scale_ of
    jsFull: Result := 64;
    jsDiv2: Result := 16;
    jsDiv4: Result := 4;
    jsDiv8: Result := 1;
    else
      Result := 0;
  end;
end;

procedure TJpegBlockCoder.Clear;
begin
  inherited;
  // TBigList iteration: Next() moves to the following node first and only then
  // reports whether more elements remain, so the repeat form is mandatory here
  // (while-do would silently skip the first element).  Repeat_() raises on an
  // empty list, hence the explicit guard.
  if FMaps.Num > 0 then
    with FMaps.Repeat_ do
      repeat
        Queue^.Data.ClearCoefBackup;
      until not Next;
end;

procedure TJpegBlockCoder.CorrectBlockStride;
var
  NewSize: Integer;
begin
  if (FBlockStride = 64) and (FScale <> jsFull) then
  begin
    case FScale of
      jsDiv2: NewSize := 4;
      jsDiv4: NewSize := 2;
      jsDiv8: NewSize := 1;
      else NewSize := 8;
    end;
    if FMaps.Num > 0 then
      with FMaps.Repeat_ do
        repeat
          Queue^.Data.ReduceBlockSize(NewSize);
        until not Next;
    FBlockStride := NewSize * NewSize;
  end;
end;

constructor TJpegBlockCoder.Create(Owner_: TJPEG_Base_Object; Info_: TJpegInfo);
begin
  inherited;
  FMaps := TBlockMapList.Create(True);
end;

destructor TJpegBlockCoder.Destroy;
begin
  DisposeObject(FMaps);
  FMaps := nil;
  inherited;
end;

procedure TJpegBlockCoder.ForwardDCT;
var
  i: Integer;
  FDCT: TJpegFDCT;
begin
  FDCT := TJpegFDCT.Create;
  try
    for i := 0 to FInfo.FFrameCount - 1 do
    begin
      FDCT.Map := FMaps[i];
      FDCT.PerformFDCT(FInfo.FQuantizationTables[FInfo.FFrames[i].FQTable]);
    end;
  finally
    FDCT.Free;
  end;
end;

procedure TJpegBlockCoder.GetBlockstrideParams(BlockStride_: Integer; var BlockWidth_, McuWidth_, McuHeight_: Integer);
begin
  case BlockStride_ of
    64: begin BlockWidth_ := 8; McuWidth_ := FInfo.FMcuWidth; McuHeight_ := FInfo.FMcuHeight; end;
    16: begin BlockWidth_ := 4; McuWidth_ := FInfo.FMcuWidth div 2; McuHeight_ := FInfo.FMcuHeight div 2; end;
    4:  begin BlockWidth_ := 2; McuWidth_ := FInfo.FMcuWidth div 4; McuHeight_ := FInfo.FMcuHeight div 4; end;
    1:  begin BlockWidth_ := 1; McuWidth_ := FInfo.FMcuWidth div 8; McuHeight_ := FInfo.FMcuHeight div 8; end;
    else begin BlockWidth_ := 0; McuWidth_ := 0; McuHeight_ := 0; end;
  end;
end;

procedure TJpegBlockCoder.InverseDCT;
var
  i: Integer;
  IDCT: TJpegIDCT;
begin
  IDCT := TJpegIDCT.Create;
  try
    IDCT.Method := FMethod;
    for i := 0 to FInfo.FFrameCount - 1 do
    begin
      IDCT.Map := FMaps[i];
      IDCT.BuildQuantTableFrom(FInfo.FQuantizationTables[FInfo.FFrames[i].FQTable]);
      IDCT.PerformIDCT;
    end;
  finally
    IDCT.Free;
  end;
end;

procedure TJpegBlockCoder.McuRowFromBuffer(McuY: Integer; BlockWidth_: Integer);
var
  i, j, row, col, xblock, yblock, yi, m, V: Integer;
  XRepeat, YRepeat, XYArea: Integer;
  PixBlockStride: Integer;
  Map: TJpegBlockMap;
  Frame: TFrameComponent;
  PFirst, PScan, PBlock, PPixel, PCopy, PValue: PByte;
begin
  PFirst := @FBuffer[0];
  for m := 0 to FInfo.FFrameCount - 1 do
  begin
    Map := FMaps[m];
    Frame := FInfo.FFrames[m];
    PScan := PFirst;
    XRepeat := FInfo.FHorzSamplingMax div Frame.FHorzSampling;
    YRepeat := FInfo.FVertSamplingMax div Frame.FVertSampling;
    XYArea := XRepeat * YRepeat;
    PixBlockStride := BlockWidth_ * XRepeat * FBufferCellStride;

    for yi := 0 to Frame.FVertSampling - 1 do
    begin
      yblock := McuY * Frame.FVertSampling + yi;
      PBlock := PScan;

      for xblock := 0 to Map.HorzBlockCount - 1 do
      begin
        PValue := Map.GetSamplePointer(xblock, yblock);
        PPixel := PBlock;

        if (XRepeat = 1) and (YRepeat = 1) then
        begin
          // Optimized no subsampling
          for row := 0 to BlockWidth_ - 1 do
          begin
            for col := 0 to BlockWidth_ - 1 do
            begin
              PValue^ := PPixel^;
              inc(PPixel, FBufferCellStride);
              inc(PValue);
            end;
            inc(PPixel, FBufferScanStride - PixBlockStride);
          end;
        end
        else
        begin
          // Subsampling with averaging
          for row := 0 to BlockWidth_ - 1 do
          begin
            for col := 0 to BlockWidth_ - 1 do
            begin
              V := 0;
              for i := 0 to XRepeat - 1 do
              begin
                PCopy := PPixel;
                for j := 0 to YRepeat - 1 do
                begin
                  inc(V, PCopy^);
                  inc(PCopy, FBufferScanStride);
                end;
                inc(PPixel, FBufferCellStride);
              end;
              PValue^ := V div XYArea;
              inc(PValue);
            end;
            inc(PPixel, FBufferScanStride * YRepeat - PixBlockStride);
          end;
        end;

        inc(PBlock, PixBlockStride);
      end;
      inc(PScan, FBufferScanStride * BlockWidth_ * YRepeat);
    end;
    inc(PFirst);
  end;
end;

procedure TJpegBlockCoder.McuRowToBuffer(McuY: Integer; BlockWidth_: Integer);
var
  i, j, row, col, xblock, yblock, yi, m: Integer;
  XRepeat, YRepeat: Integer;
  PixBlockStride: Integer;
  Map: TJpegBlockMap;
  Frame: TFrameComponent;
  PFirst, PScan, PBlock, PPixel, PCopy, PValue: PByte;
begin
  PFirst := @FBuffer[0];
  for m := 0 to FInfo.FFrameCount - 1 do
  begin
    Map := FMaps[m];
    Frame := FInfo.FFrames[m];
    PScan := PFirst;
    XRepeat := FInfo.FHorzSamplingMax div Frame.FHorzSampling;
    YRepeat := FInfo.FVertSamplingMax div Frame.FVertSampling;
    PixBlockStride := BlockWidth_ * XRepeat * FBufferCellStride;

    for yi := 0 to Frame.FVertSampling - 1 do
    begin
      yblock := McuY * Frame.FVertSampling + yi;
      PBlock := PScan;

      for xblock := 0 to Map.HorzBlockCount - 1 do
      begin
        PValue := Map.GetSamplePointer(xblock, yblock);
        PPixel := PBlock;

        if (XRepeat = 1) and (YRepeat = 1) then
        begin
          // Optimized no subsampling
          for row := 0 to BlockWidth_ - 1 do
          begin
            for col := 0 to BlockWidth_ - 1 do
            begin
              PPixel^ := PValue^;
              inc(PPixel, FBufferCellStride);
              inc(PValue);
            end;
            inc(PPixel, FBufferScanStride - PixBlockStride);
          end;
        end
        else
        begin
          // Subsampling with repetition
          for row := 0 to BlockWidth_ - 1 do
          begin
            for col := 0 to BlockWidth_ - 1 do
            begin
              for i := 0 to XRepeat - 1 do
              begin
                PCopy := PPixel;
                for j := 0 to YRepeat - 1 do
                begin
                  PCopy^ := PValue^;
                  inc(PCopy, FBufferScanStride);
                end;
                inc(PPixel, FBufferCellStride);
              end;
              inc(PValue);
            end;
            inc(PPixel, FBufferScanStride * YRepeat - PixBlockStride);
          end;
        end;

        inc(PBlock, PixBlockStride);
      end;
      inc(PScan, FBufferScanStride * BlockWidth_ * YRepeat);
    end;
    inc(PFirst);
  end;
end;

procedure TJpegBlockCoder.SamplesFromImage(Image_: TMapIterator; Transform_: TColorTransform);
var
  x, y, yi, BufPos, HorzCount: Integer;
  BlockWidth, McuWidth, McuHeight: Integer;
  SrcStride, DstStride: Integer;
  PCell, PBuff, PImage: PByte;
begin
  GetBlockstrideParams(FBlockStride, BlockWidth, McuWidth, McuHeight);

  HorzCount := FInfo.FHorzMcuCount * McuWidth;
  FBufferCellStride := FInfo.FFrameCount;
  FBufferScanStride := HorzCount * FBufferCellStride;

  Image_.Method := imColByCol;
  PImage := Image_.First;

  if not assigned(PImage) or (Image_.CellStride < FBufferCellStride) then
    exit;

  SetLength(FBuffer, FBufferScanStride * McuHeight);

  // The transform owns both cell strides, the buffer is always tightly packed
  // with FBufferCellStride bytes per cell.  A whole scanline can therefore be
  // converted in one call whenever the source map stride matches the transform
  // source stride and the buffer stride matches its destination stride.  The
  // previous test compared the source stride against the *buffer* stride, which
  // is never true for a 32bit image feeding a 3 component buffer, so every
  // pixel was pushed through a separate virtual Transform() call.
  SrcStride := Transform_.SrcCellStride;
  DstStride := Transform_.DstCellStride;

  y := 0;
  while assigned(PImage) and (y < FInfo.FVertMcuCount) do
  begin
    BufPos := 0;
    yi := 0;
    while assigned(PImage) and (yi < McuHeight) do
    begin
      if (Image_.CellStride = SrcStride) and (FBufferCellStride = DstStride) then
        Transform_.Transform(PImage, @FBuffer[BufPos], Image_.Width)
      else
      begin
        x := 0;
        PCell := PImage;
        PBuff := @FBuffer[BufPos];
        while x < Image_.Width do
        begin
          Transform_.Transform(PCell, PBuff, 1);
          inc(PBuff, FBufferCellStride);
          inc(PCell, Image_.CellStride);
          inc(x);
        end;
      end;
      PImage := Image_.Next;
      inc(BufPos, FBufferScanStride);
      inc(yi);
    end;
    McuRowFromBuffer(y, BlockWidth);
    inc(y);
  end;
end;

procedure TJpegBlockCoder.SamplesToImage(Image_: TMapIterator; Transform_: TColorTransform);
var
  x, y, yi, BufPos, HorzCount: Integer;
  BlockWidth, McuWidth, McuHeight: Integer;
  SrcStride, DstStride: Integer;
  PCell, PBuff, PImage: PByte;
begin
  GetBlockstrideParams(FBlockStride, BlockWidth, McuWidth, McuHeight);

  if FTileMode then
    HorzCount := FInfo.FTileWidth
  else
    HorzCount := FInfo.FHorzMcuCount * McuWidth;

  FBufferCellStride := FInfo.FFrameCount;
  FBufferScanStride := HorzCount * FBufferCellStride;

  Image_.Method := imColByCol;
  PImage := Image_.First;

  if not assigned(PImage) or (Image_.CellStride < Transform_.DstCellStride) then
    exit;

  SetLength(FBuffer, FBufferScanStride * McuHeight);

  // See SamplesFromImage: a scanline can be written straight from the staging
  // buffer because the buffer is tightly packed with FBufferCellStride and the
  // transform knows how many bytes it reads per cell.  Comparing the map stride
  // with the buffer stride instead forced the per pixel fallback below on every
  // 32bit target, which made this the slowest stage of a decode.
  SrcStride := Transform_.SrcCellStride;
  DstStride := Transform_.DstCellStride;

  y := 0;
  while assigned(PImage) and (y < FInfo.FVertMcuCount) do
  begin
    McuRowToBuffer(y, BlockWidth);

    BufPos := 0;
    yi := 0;
    while assigned(PImage) and (yi < McuHeight) do
    begin
      if (Image_.CellStride = DstStride) and (FBufferCellStride = SrcStride) then
        Transform_.Transform(@FBuffer[BufPos], PImage, Image_.Width)
      else
      begin
        x := 0;
        PCell := PImage;
        PBuff := @FBuffer[BufPos];
        while x < Image_.Width do
        begin
          Transform_.Transform(PBuff, PCell, 1);
          inc(PBuff, FBufferCellStride);
          inc(PCell, Image_.CellStride);
          inc(x);
        end;
      end;
      PImage := Image_.Next;
      inc(BufPos, FBufferScanStride);
      inc(yi);
    end;
    inc(y);
  end;
end;

procedure TJpegBlockCoder.SetupMaps(SpecialSize: Boolean; HorzMcuCount_, VertMcuCount_: Integer);
var
  i, HorzSampling, VertSampling: Integer;
begin
  FInfo.FHorzSamplingMax := 0;
  FInfo.FVertSamplingMax := 0;
  for i := 0 to FInfo.FFrameCount - 1 do
  begin
    HorzSampling := FInfo.FFrames[i].FHorzSampling;
    if HorzSampling >= FInfo.FHorzSamplingMax then
      FInfo.FHorzSamplingMax := HorzSampling;
    VertSampling := FInfo.FFrames[i].FVertSampling;
    if VertSampling >= FInfo.FVertSamplingMax then
      FInfo.FVertSamplingMax := VertSampling;
  end;

  FInfo.FMcuWidth := FInfo.FHorzSamplingMax * 8;
  FInfo.FMcuHeight := FInfo.FVertSamplingMax * 8;

  FInfo.FHorzMcuCount := (FInfo.FWidth + FInfo.FMcuWidth - 1) div FInfo.FMcuWidth;
  FInfo.FVertMcuCount := (FInfo.FHeight + FInfo.FMcuHeight - 1) div FInfo.FMcuHeight;

  if SpecialSize then
  begin
    for i := 0 to FInfo.FFrameCount - 1 do
      FMaps[i].SetSize(HorzMcuCount_, VertMcuCount_, FInfo.FFrames[i], FBlockStride);
  end
  else
  begin
    for i := 0 to FInfo.FFrameCount - 1 do
      FMaps[i].SetSize(FInfo.FHorzMcuCount, FInfo.FVertMcuCount, FInfo.FFrames[i], FBlockStride);
  end;
end;

{ TJpegBaselineCoder }

procedure TJpegBaselineCoder.Clear;
begin
  inherited;
  FDCCoders.Clear;
  FACCoders.Clear;
  FTiles.Clear;
end;

constructor TJpegBaselineCoder.Create(Owner_: TJPEG_Base_Object; Info_: TJpegInfo);
begin
  inherited;
  FDCCoders := TEntropyCoderList.Create(True);
  FACCoders := TEntropyCoderList.Create(True);
  FTiles := TJpegTileList.Create(True);
end;

function TJpegBaselineCoder.CreateDHTMarker: TDHTMarker;
var
  i: Integer;
  C: T8bitHuffmanEncoder;
  O: TObject;
  Item: PDHTMarkerInfo;
  ItemCount: Integer;
begin
  Result := TDHTMarker.Create(FInfo, mkDHT);
  ItemCount := 0;

  // The huffman table destination id (Th) is the slot index, so it is counted
  // separately from the node walk: slots may be nil and are skipped.
  i := 0;
  if FDCCoders.Num > 0 then
    with FDCCoders.Repeat_ do
      repeat
        O := Queue^.Data;
        C := O as T8bitHuffmanEncoder;
        if C is T8bitHuffmanEncoder then
        begin
          SetLength(Result.FMarkerInfo, ItemCount + 1);
          Item := @Result.FMarkerInfo[ItemCount];
          Item^.Tc := 0;
          Item^.Th := i;
          inc(ItemCount);
          C.OptimiseHuffmanFromHistogram(Item^);
        end;
        inc(i);
      until not Next;

  i := 0;
  if FACCoders.Num > 0 then
    with FACCoders.Repeat_ do
      repeat
        O := Queue^.Data;
        C := O as T8bitHuffmanEncoder;
        if C is T8bitHuffmanEncoder then
        begin
          SetLength(Result.FMarkerInfo, ItemCount + 1);
          Item := @Result.FMarkerInfo[ItemCount];
          Item^.Tc := 1;
          Item^.Th := i;
          inc(ItemCount);
          C.OptimiseHuffmanFromHistogram(Item^);
        end;
        inc(i);
      until not Next;
  if ItemCount = 0 then
  begin
    DisposeObject(Result);
    Result := nil;
  end;
end;

procedure TJpegBaselineCoder.Decode(S: TMS64; Iteration: Cardinal);
var
  Tile: TJpegTile;
  i: Integer;
  O: TObject;
  McuX, McuY: Integer;
  CountTotal, CountCodes, CountBits: Int64;
begin
  DoMcuBlockCount;
  InitializeDecoderTables;

  FBitReader := TMemoryBitReader.Create(S);
  try
    FTiles.Clear;
    FMcuIndex := 0;
    FRstIndex := 0;
    McuX := 0;
    McuY := 0;

    repeat
      if (McuX = 0) and FInfo.FWaitForDNL then
      begin
        if McuY >= FVertMcuCount then
          ResizeVerticalMcu(McuY + 16);
      end;

      if FTileMode and (McuX mod 8 = 0) then
      begin
        Tile := TJpegTile.Create;
        Tile.FMcuIndex := FMcuIndex;
        Tile.FStreamPos := FBitReader.StreamPos;
        Tile.FBits := FBitReader.Bits;
        Tile.FBitsLeft := FBitReader.BitsLeft;
        SetLength(Tile.FPredictors, FInfo.FScans.Num);
        i := 0;
        if FInfo.FScans.Num > 0 then
          with FInfo.FScans.Repeat_ do
            repeat
              Tile.FPredictors[i] := Queue^.Data.FPredictor;
              inc(i);
            until not Next;
        FTiles.Add(Tile);
      end;

      DecodeMcu(McuX, McuY, FTileMode);
      inc(FMcuIndex);
      inc(McuX);
      if McuX = FHorzMcuCount then
      begin
        McuX := 0;
        inc(McuY);
        if FInfo.FWaitForDNL then
          if HandleDNLMarker(McuY, S) then
            Break;
      end;

      if FBitReader.HitEndOfStream then
        HandleEndOfStreamError(S);

      if (FInfo.FRestartInterval > 0) and (FMcuIndex mod FInfo.FRestartInterval = 0) then
        HandleRestartInterval(S, True);

      if FBitReader.HitMarkerNoBitsLeft then
      begin
        HandleHitMarkerError(S);
        McuX := FMcuIndex mod FHorzMcuCount;
        McuY := FMcuIndex div FHorzMcuCount;
      end;

    until not FInfo.FWaitForDNL and (McuY = FVertMcuCount);

    if FTileMode then
    begin
      Tile := TJpegTile.Create;
      Tile.FMcuIndex := FMcuIndex;
      FTiles.Add(Tile);
    end;

    ResetDecoder;

    CountCodes := 0; CountBits := 0;
    if FDCCoders.Num > 0 then
      with FDCCoders.Repeat_ do
        repeat
          O := Queue^.Data;
          if O is TDCBaselineHuffmanDecoder then
          begin
            inc(CountCodes, TDCBaselineHuffmanDecoder(O).FCountCodes);
            inc(CountBits, TDCBaselineHuffmanDecoder(O).FCountBits);
          end;
        until not Next;
    if FACCoders.Num > 0 then
      with FACCoders.Repeat_ do
        repeat
          O := Queue^.Data;
          if O is TACBaselineHuffmanDecoder then
          begin
            inc(CountCodes, TACBaselineHuffmanDecoder(O).FCountCodes);
            inc(CountBits, TACBaselineHuffmanDecoder(O).FCountBits);
          end;
        until not Next;

    CountTotal := CountCodes + CountBits;
    if CountTotal = 0 then CountTotal := 1;

  finally
    DisposeObject(FBitReader);
    FBitReader := nil;
    FHasCoefficients := True;
    FHasSamples := False;
  end;
end;

procedure TJpegBaselineCoder.DecodeBlock(S: TMS64; XStart, YStart, XCount, YCount: Integer);
var
  x, y, i, Idx, McuIdx: Integer;
  Tile: TJpegTile;
begin
  SetupMaps(True, XCount, YCount);

  FBitReader := TMemoryBitReader.Create(S);
  try
    for y := 0 to YCount - 1 do
    begin
      if y + YStart >= FVertMcuCount then Break;
      FMcuIndex := (y + YStart) * FHorzMcuCount + XStart;

      Idx := FTiles.IndexByMcuIndex(FMcuIndex);
      if Idx = FTiles.Count then exit;
      if FTiles[Idx].FMcuIndex > FMcuIndex then dec(Idx);

      Tile := FTiles[Idx];
      FBitReader.StreamPos := Tile.FStreamPos;
      FBitReader.Bits := Tile.FBits;
      FBitReader.BitsLeft := Tile.FBitsLeft;
      for i := 0 to length(Tile.FPredictors) - 1 do
        FInfo.FScans[i].FPredictor := Tile.FPredictors[i];

      McuIdx := Tile.FMcuIndex;
      while McuIdx < FMcuIndex do
      begin
        DecodeMcu(0, 0, True);
        inc(McuIdx);
        if (FInfo.FRestartInterval > 0) and (McuIdx mod FInfo.FRestartInterval = 0) then
          HandleRestartInterval(S, False);
      end;

      for x := 0 to XCount - 1 do
      begin
        if x + XStart >= FHorzMcuCount then Break;
        DecodeMcu(x, y, False);
        inc(FMcuIndex);
        if (FInfo.FRestartInterval > 0) and (FMcuIndex mod FInfo.FRestartInterval = 0) then
          HandleRestartInterval(S, False);
      end;
    end;
  finally
    DisposeObject(FBitReader);
    FBitReader := nil;
    FHasCoefficients := True;
    FHasSamples := False;
  end;
end;

procedure TJpegBaselineCoder.DecodeMcu(McuX_, McuY_: Integer; Skip: Boolean);
var
  i: Integer;
  McuBlock: PMCUBlock;
  Dummy: TCoefBlock;
begin
  for i := 0 to FMcuBlockCount - 1 do
  begin
    McuBlock := @FMcu[i];
    if Skip then
      McuBlock^.Values := @Dummy[0]
    else
      McuBlock^.Values := McuBlock^.Map.GetCoefPointerMCU(McuX_, McuY_, McuBlock^.BlockIdx);

    TDCBaselineHuffmanDecoder(McuBlock^.DC).DecodeMcuBlock(McuBlock^, FBitReader);
    if (FScale = jsDiv8) or Skip then
      TACBaselineHuffmanDecoder(McuBlock^.AC).DecodeMcuBlockSkip(FBitReader)
    else
      TACBaselineHuffmanDecoder(McuBlock^.AC).DecodeMcuBlock(McuBlock^, FBitReader, FZigZag);

    if FBitReader.HitEndOfStream then exit;
  end;
end;

destructor TJpegBaselineCoder.Destroy;
begin
  DisposeObject(FDCCoders);
  DisposeObject(FACCoders);
  DisposeObject(FTiles);
  inherited;
end;

procedure TJpegBaselineCoder.DoMcuBlockCount;
var
  HSize, VSize: Integer;
  i: Integer;
  Frame: TFrameComponent;
begin
  if FInfo.FScanCount = 1 then
  begin
    FMcuBlockCount := 1;
    Frame := FInfo.FFrames[FInfo.FScans[0].FComponent];
    HSize := 8 * FInfo.FHorzSamplingMax div Frame.FHorzSampling;
    VSize := 8 * FInfo.FVertSamplingMax div Frame.FVertSampling;
    FHorzMcuCount := (FInfo.FWidth + HSize - 1) div HSize;
    FVertMcuCount := (FInfo.FHeight + VSize - 1) div VSize;
  end
  else
  begin
    FHorzMcuCount := FInfo.FHorzMcuCount;
    FVertMcuCount := FInfo.FVertMcuCount;
    FMcuBlockCount := 0;
    for i := 0 to FInfo.FScanCount - 1 do
      inc(FMcuBlockCount, Maps[FInfo.FScans[i].FComponent].McuBlockCount(FInfo.FScanCount));
  end;
  SetLength(FMcu, FMcuBlockCount);
end;

procedure TJpegBaselineCoder.Encode(S: TMS64; Iteration: Cardinal);
var
  B: Byte;
  McuX, McuY: Integer;
begin
  FIsDryRun := (S = nil);
  DoMcuBlockCount;
  InitializeEncoderTables;

  if FIsDryRun then
    FBitWriter := TDryRunBitWriter.Create(S)
  else
    FBitWriter := TBitWriter.Create(S);

  try
    FMcuIndex := 0;
    FRstIndex := 0;
    McuX := 0;
    McuY := 0;

    repeat
      EncodeMcu(McuX, McuY);
      inc(FMcuIndex);
      inc(McuX);
      if McuX = FHorzMcuCount then
      begin
        McuX := 0;
        inc(McuY);
      end;
      if McuY = FVertMcuCount then Break;

      if (FInfo.FRestartInterval > 0) and (FMcuIndex mod FInfo.FRestartInterval = 0) then
      begin
        ResetEncoder;
        if not FIsDryRun then
        begin
          B := $FF;
          S.Write(B, 1);
          B := (FRstIndex mod 8) + mkRST0;
          S.Write(B, 1);
        end;
        inc(FRstIndex);
      end;
    until (McuY = FVertMcuCount);

    ResetEncoder;
  finally
    DisposeObject(FBitWriter);
    FBitWriter := nil;
  end;
end;

procedure TJpegBaselineCoder.EncodeMcu(McuX_, McuY_: Integer);
var
  i: Integer;
  McuBlock: PMCUBlock;
  DC: TDCBaselineHuffmanEncoder;
  AC: TACBaselineHuffmanEncoder;
begin
  for i := 0 to FMcuBlockCount - 1 do
  begin
    McuBlock := @FMcu[i];
    McuBlock^.Values := McuBlock^.Map.GetCoefPointerMCU(McuX_, McuY_, McuBlock^.BlockIdx);

    DC := TDCBaselineHuffmanEncoder(McuBlock^.DC);
    AC := TACBaselineHuffmanEncoder(McuBlock^.AC);

    if FIsDryRun then
      TDryRunBitWriter(FBitWriter).Histogram := DC.Histogram;
    DC.EncodeMcuBlock(McuBlock^, FBitWriter);
    if FIsDryRun then
      TDryRunBitWriter(FBitWriter).Histogram := AC.Histogram;
    AC.EncodeMcuBlock(McuBlock^, FBitWriter);
  end;
end;

procedure TJpegBaselineCoder.EncodeStrip(S: TMS64);
var
  McuX: Integer;
  B: Byte;
begin
  McuX := 0;
  repeat
    EncodeMcu(McuX, 0);
    inc(FMcuIndex);
    inc(McuX);
    if McuX = FHorzMcuCount then Break;

    if (FInfo.FRestartInterval > 0) and (FMcuIndex mod FInfo.FRestartInterval = 0) then
    begin
      ResetEncoder;
      B := $FF;
      S.Write(B, 1);
      B := (FRstIndex mod 8) + mkRST0;
      S.Write(B, 1);
      inc(FRstIndex);
    end;
  until False;
end;

procedure TJpegBaselineCoder.EncodeStripClose;
begin
  ResetEncoder;
  DisposeObject(FBitWriter);
  FBitWriter := nil;
end;

procedure TJpegBaselineCoder.EncodeStripStart(S: TMS64);
begin
  SetupMaps(True, FInfo.FHorzMcuCount, 1);
  DoMcuBlockCount;
  InitializeEncoderTables;
  FBitWriter := TBitWriter.Create(S);
  FMcuIndex := 0;
  FRstIndex := 0;
end;

function TJpegBaselineCoder.HandleDNLMarker(McuY_: Integer; S: TMS64): Boolean;
var
  ReadBytes: Integer;
  B, Tag: Byte;
begin
  Result := False;
  if FBitReader.HitMarker then
  begin
    ResetDecoder;
    ReadBytes := S.Read(B, 1);
    if (ReadBytes <> 1) or (B <> $FF) then exit;
    S.Read(Tag, 1);
    if Tag <> mkDNL then exit;
    FInfo.FWaitForDNL := False;
    ResizeVerticalMcu(McuY_);
    Result := True;
  end;
end;

procedure TJpegBaselineCoder.HandleEndOfStreamError(S: TMS64);
begin
  if FBitReader.HitMarkerNoBitsLeft then
  begin
  end;
  ResetDecoder;
end;

procedure TJpegBaselineCoder.HandleHitMarkerError(S: TMS64);
begin
  case FBitReader.MarkerTag of
    mkRST0 .. mkRST7:
    begin
      inc(FRstIndex);
      FMcuIndex := FRstIndex * FInfo.FRestartInterval;
      ResetDecoder;
      S.Seek(2, TSeekOrigin.soCurrent);
      FBitReader.Reload;
    end;
  end;
end;

procedure TJpegBaselineCoder.HandleRestartInterval(S: TMS64; Warn: Boolean);
var
  SuperfluousCount, ReadBytes: Integer;
  B, Tag: Byte;
begin
  ResetDecoder;
  SuperfluousCount := 0;
  repeat
    ReadBytes := S.Read(B, 1);
    if B = $FF then
    begin
      S.Read(Tag, 1);
      case Tag of
        mkRST0 .. mkRST7:
        begin
          if Warn and ((Tag - mkRST0) <> (FRstIndex mod 8)) then
          begin
          end;
          Break;
        end;
        mkEOI:
        begin
          S.Seek(-2, TSeekOrigin.soCurrent);
          Break;
        end;
        else
          if Warn then
          begin
          end;
          Break;
      end;
    end;
    if ReadBytes > 0 then inc(SuperfluousCount);
  until ReadBytes = 0;
  if SuperfluousCount > 0 then
  begin
  end;
  inc(FRstIndex);
  FBitReader.Reload;
end;

procedure TJpegBaselineCoder.Initialize(Scale_: TJpegScale);
begin
  inherited;
  FBlockStride := BlockstrideForScale(Scale);
  if FTileMode then
    SetupMaps(True, 0, 0)
  else
    SetupMaps(False, 0, 0);
end;

procedure TJpegBaselineCoder.InitializeDecoderTables;
var
  i, j, Idx: Integer;
  Scan: TScanComponent;
  DC: TDCBaselineHuffmanDecoder;
  AC: TACBaselineHuffmanDecoder;
begin
  case BlockStride of
    64: FZigZag := @cJpegInverseZigZag8x8;
    16: FZigZag := @cJpegInverseZigZag4x4;
    4:  FZigZag := @cJpegInverseZigZag2x2;
    1:  FZigZag := @cJpegInverseZigZag1x1;
  end;

  FDCCoders.Clear;
  FACCoders.Clear;
  Idx := 0;

  for i := 0 to FInfo.FScanCount - 1 do
  begin
    Scan := FInfo.FScans[i];
    if not assigned(FDCCoders[Scan.FDCTable]) and (FInfo.FDCHuffmanTables[Scan.FDCTable].Count > 0) then
    begin
      DC := TDCBaselineHuffmanDecoder.CreateDebug(FOwner);
      FDCCoders[Scan.FDCTable] := DC;
      DC.GenerateLookupTables(FInfo.FDCHuffmanTables[Scan.FDCTable]);
    end;
    if not assigned(FACCoders[Scan.FACTable]) and (FInfo.FACHuffmanTables[Scan.FACTable].Count > 0) then
    begin
      AC := TACBaselineHuffmanDecoder.CreateDebug(FOwner);
      FACCoders[Scan.FACTable] := AC;
      AC.GenerateLookupTables(FInfo.FACHuffmanTables[Scan.FACTable]);
    end;

    for j := 0 to Maps[Scan.FComponent].McuBlockCount(FInfo.FScanCount) - 1 do
    begin
      FMcu[Idx].DCTable := Scan.FDCTable;
      FMcu[Idx].ACTable := Scan.FACTable;
      FMcu[Idx].PPred := @Scan.FPredictor;
      FMcu[Idx].BlockIdx := j;
      FMcu[Idx].MapIdx := Scan.FComponent;
      // Resolve the containers once per scan instead of per block.
      FMcu[Idx].Map := Maps[Scan.FComponent];
      FMcu[Idx].DC := FDCCoders[Scan.FDCTable];
      FMcu[Idx].AC := FACCoders[Scan.FACTable];
      inc(Idx);
    end;
  end;
end;

procedure TJpegBaselineCoder.InitializeEncoderTables;
var
  i, j, Idx: Integer;
  Scan: TScanComponent;
  DC: TDCBaselineHuffmanEncoder;
  AC: TACBaselineHuffmanEncoder;
begin
  FDCCoders.Clear;
  FACCoders.Clear;
  Idx := 0;

  for i := 0 to FInfo.FScanCount - 1 do
  begin
    Scan := FInfo.FScans[i];
    if (not assigned(FDCCoders[Scan.FDCTable])) and ((FInfo.FDCHuffmanTables[Scan.FDCTable].Count > 0) or FIsDryRun) then
    begin
      DC := TDCBaselineHuffmanEncoder.CreateDebug(FOwner);
      FDCCoders[Scan.FDCTable] := DC;
      DC.GenerateCodeTable(FInfo.FDCHuffmanTables[Scan.FDCTable]);
    end;
    if (not assigned(FACCoders[Scan.FACTable])) and ((FInfo.FACHuffmanTables[Scan.FACTable].Count > 0) or FIsDryRun) then
    begin
      AC := TACBaselineHuffmanEncoder.CreateDebug(FOwner);
      FACCoders[Scan.FACTable] := AC;
      AC.GenerateCodeTable(FInfo.FACHuffmanTables[Scan.FACTable]);
    end;

    for j := 0 to Maps[Scan.FComponent].McuBlockCount(FInfo.FScanCount) - 1 do
    begin
      FMcu[Idx].DCTable := Scan.FDCTable;
      FMcu[Idx].ACTable := Scan.FACTable;
      FMcu[Idx].PPred := @Scan.FPredictor;
      FMcu[Idx].BlockIdx := j;
      FMcu[Idx].MapIdx := Scan.FComponent;
      // Resolve the containers once per scan instead of per block.
      FMcu[Idx].Map := Maps[Scan.FComponent];
      FMcu[Idx].DC := FDCCoders[Scan.FDCTable];
      FMcu[Idx].AC := FACCoders[Scan.FACTable];
      inc(Idx);
    end;
  end;
end;

procedure TJpegBaselineCoder.ResetDecoder;
var
  i: Integer;
begin
  FBitReader.Reset;
  for i := 0 to FInfo.FScanCount - 1 do
    FInfo.FScans[i].FPredictor := 0;
end;

procedure TJpegBaselineCoder.ResetEncoder;
var
  i: Integer;
begin
  if assigned(FBitWriter) then
    FBitWriter.Restart;
  for i := 0 to FInfo.FScanCount - 1 do
    FInfo.FScans[i].FPredictor := 0;
end;

procedure TJpegBaselineCoder.ResizeVerticalMcu(NewVertMcuCount: Integer);
var
  i: Integer;
  HorzBlockCount, VertBlockCount: Integer;
begin
  FVertMcuCount := NewVertMcuCount;
  FInfo.FVertMcuCount := NewVertMcuCount;

  for i := 0 to FInfo.FFrameCount - 1 do
  begin
    HorzBlockCount := FInfo.FHorzMcuCount * FInfo.FFrames[i].FHorzSampling;
    VertBlockCount := FInfo.FVertMcuCount * FInfo.FFrames[i].FVertSampling;
    Maps[i].Resize(HorzBlockCount, VertBlockCount);
  end;
end;

{ TJpegProgressiveCoder }

function TJpegProgressiveCoder.BlockstrideForScale(Scale_: TJpegScale): Integer;
begin
  Result := 64;
end;

procedure TJpegProgressiveCoder.Decode(S: TMS64; Iteration: Cardinal);
begin
  FIsDCBand := FInfo.FSpectralStart = 0;
  FIsFirst := FInfo.FApproxHigh = 0;
  FEOBRun := 0;

  if FTileMode then
    raise Exception.Create(sCannotUseTileMode);

  inherited Decode(S, Iteration);
end;

procedure TJpegProgressiveCoder.DecodeMcu(McuX_, McuY_: Integer; Skip: Boolean);
var
  i: Integer;
  McuBlock: PMCUBlock;
begin
  for i := 0 to FMcuBlockCount - 1 do
  begin
    McuBlock := @FMcu[i];

    if FInfo.FScanCount > 1 then
      McuBlock^.Values := McuBlock^.Map.GetCoefPointerMCU(McuX_, McuY_, McuBlock^.BlockIdx)
    else
      McuBlock^.Values := McuBlock^.Map.GetCoefPointer(McuX_, McuY_);

    if FIsDCBand and assigned(McuBlock^.DC) then
    begin
      if FIsFirst then
        TDCProgressiveHuffmanDecoder(McuBlock^.DC).DecodeProgFirst(McuBlock^, FBitReader, FInfo.FApproxLow)
      else
        TDCProgressiveHuffmanDecoder(McuBlock^.DC).DecodeProgRefine(McuBlock^, FBitReader, FInfo.FApproxLow);
    end;

    if not FIsDCBand and assigned(McuBlock^.AC) then
    begin
      if FIsFirst then
        TACProgressiveHuffmanDecoder(McuBlock^.AC).DecodeProgFirst(McuBlock^, FBitReader, FEOBRun,
          FInfo.FSpectralStart, FInfo.FSpectralEnd, FInfo.FApproxLow)
      else
        TACProgressiveHuffmanDecoder(McuBlock^.AC).DecodeProgRefine(McuBlock^, FBitReader, FEOBRun,
          FInfo.FSpectralStart, FInfo.FSpectralEnd, FInfo.FApproxLow);
    end;

    if FBitReader.HitEndOfStream then exit;
  end;
end;

procedure TJpegProgressiveCoder.Finalize;
begin
  CorrectBlockStride;
end;

procedure TJpegProgressiveCoder.HandleRestartInterval(S: TMS64; Warn: Boolean);
begin
  inherited;
  FEOBRun := 0;
end;

procedure TJpegProgressiveCoder.InitializeDecoderTables;
var
  i, j, Idx: Integer;
  Scan: TScanComponent;
  DC: TDCProgressiveHuffmanDecoder;
  AC: TACProgressiveHuffmanDecoder;
begin
  FDCCoders.Clear;
  FACCoders.Clear;
  Idx := 0;

  for i := 0 to FInfo.FScanCount - 1 do
  begin
    Scan := FInfo.FScans[i];

    if FIsDCBand and not assigned(FDCCoders[Scan.FDCTable]) and (FInfo.FDCHuffmanTables[Scan.FDCTable].Count > 0) then
    begin
      DC := TDCProgressiveHuffmanDecoder.CreateDebug(FOwner);
      FDCCoders[Scan.FDCTable] := DC;
      DC.GenerateLookupTables(FInfo.FDCHuffmanTables[Scan.FDCTable]);
    end;

    if not FIsDCBand and not assigned(FACCoders[Scan.FACTable]) and (FInfo.FACHuffmanTables[Scan.FACTable].Count > 0) then
    begin
      AC := TACProgressiveHuffmanDecoder.CreateDebug(FOwner);
      FACCoders[Scan.FACTable] := AC;
      AC.GenerateLookupTables(FInfo.FACHuffmanTables[Scan.FACTable]);
    end;

    for j := 0 to Maps[Scan.FComponent].McuBlockCount(FInfo.FScanCount) - 1 do
    begin
      FMcu[Idx].DCTable := Scan.FDCTable;
      FMcu[Idx].ACTable := Scan.FACTable;
      FMcu[Idx].PPred := @Scan.FPredictor;
      FMcu[Idx].BlockIdx := j;
      FMcu[Idx].MapIdx := Scan.FComponent;
      // Resolve the containers once per scan instead of per block.
      FMcu[Idx].Map := Maps[Scan.FComponent];
      FMcu[Idx].DC := FDCCoders[Scan.FDCTable];
      FMcu[Idx].AC := FACCoders[Scan.FACTable];
      inc(Idx);
    end;
  end;
end;

end.
