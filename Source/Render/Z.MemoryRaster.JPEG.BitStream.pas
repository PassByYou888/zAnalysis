{ ****************************************************************************** }
{ * memory Rasterization JPEG support                                          * }
{ ****************************************************************************** }

unit Z.MemoryRaster.JPEG.BitStream;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{$R-}

interface

uses Z.Core, Z.PascalStrings, Z.UPascalStrings, Z.MemoryStream, Z.UnicodeMixedLib, Z.Status, Z.MemoryRaster.JPEG.Type_LIB;

type
  TBitReader = class(TJPEG_Persistent)
  private
    FBits: Cardinal;
    FBitsLeft: Integer;
    FStream: TMS64;
    FHitMarker: Boolean;
    FHitEndOfStream: Boolean;
    FMarkerTag: Byte;
  protected
    // The refill window lives in the base class on purpose: it makes the refill
    // a static (inlinable) call instead of a virtual dispatch per decoded
    // symbol, which was one of the two virtual calls that every Huffman code
    // used to cost.
    FNextInMem: PByte;
    FLastInMem: PByte;
    function GetStreamPos: Int64; virtual;
    procedure SetStreamPos(const Value: Int64); virtual;
  public
    ThisByte: PByte;
    NextByte: PByte;
    constructor Create(S: TMS64); virtual;
    // Reads Count bits (MSB first) and consumes them.  Kept non virtual and
    // inline so callers can fold it into their symbol loops.
    function GetBits(Count: Integer): Cardinal; inline;
    // Consumes Count bits, refilling the bit buffer as needed.
    procedure ConsumeBits(Count: Integer); inline;
    // Retained for source compatibility with code that dispatches on TBitReader.
    procedure RemoveBits(Count: Integer);
    procedure Reset; virtual;
    procedure Reload; virtual;
    function HasError: Boolean;
    function HitMarkerNoBitsLeft: Boolean;
    property HitEndOfStream: Boolean read FHitEndOfStream;
    property HitMarker: Boolean read FHitMarker;
    property MarkerTag: Byte read FMarkerTag;
    property Bits: Cardinal read FBits write FBits;
    property BitsLeft: Integer read FBitsLeft write FBitsLeft;
    property StreamPos: Int64 read GetStreamPos write SetStreamPos;
  end;

  { Bit reader directly from memory.  The actual implementation now lives in
    TBitReader; this class only exists to keep the historical type name and to
    own the pointer setup. }
  TMemoryBitReader = class(TBitReader)
  protected
    function GetStreamPos: Int64; override;
    procedure SetStreamPos(const Value: Int64); override;
  public
    constructor Create(S: TMS64); override;
    procedure Reset; override;
    procedure Reload; override;
  end;

  { Bit writer that saves to any stream. The writer has a buffer of approx. 8K to
    store the data locally until it fills up or Restart is called. }
  TBitWriter = class(TJPEG_Persistent)
  private
    FStored: Cardinal;
    FBitsStored: Integer;
    FStream: TMS64;
    FBuffer: array [0 .. 8191] of Byte;  // enlarged buffer
    FBufferPos: Integer;
    procedure FlushBuffer;
    // Emit is now inlined in PutBits
  public
    constructor Create(S: TMS64); virtual;
    function CountBits(Value_: Integer): Integer;
    procedure PutCode(Code_: PHuffmanCode); virtual;
    procedure PutCodeExtend(Code_: PHuffmanCode; Value_: Integer; BitCount_: Integer); virtual;
    procedure PutBits(Bits: Cardinal; Count: Integer); virtual;
    procedure Restart; virtual;
  end;

  TDryRunBitWriter = class(TBitWriter)
  private
    FHistogram: P8bitHuffmanHistogram;
  public
    procedure PutCode(Code_: PHuffmanCode); override;
    procedure PutCodeExtend(Code_: PHuffmanCode; Value_: Integer; BitCount_: Integer); override;
    procedure PutBits(Bits: Cardinal; Count: Integer); override;
    procedure Restart; override;
    property Histogram: P8bitHuffmanHistogram read FHistogram write FHistogram;
  end;

implementation

{ Precomputed table for CountBits: number of bits needed to represent value (abs) }
var
  CountBitsTable: array[0..255] of Byte;

procedure InitCountBitsTable;
var
  i, v: Integer;
begin
  for i := 0 to 255 do
  begin
    v := i;
    if v = 0 then CountBitsTable[i] := 0
    else
    begin
      CountBitsTable[i] := 0;
      while v > 0 do
      begin
        inc(CountBitsTable[i]);
        v := v shr 1;
      end;
    end;
  end;
end;

function TBitReader.GetStreamPos: Int64;
begin
  Result := FStream.Position;
end;

procedure TBitReader.SetStreamPos(const Value: Int64);
begin
  FStream.Position := Value;
end;

constructor TBitReader.Create(S: TMS64);
begin
  inherited Create;
  ThisByte := @FBits;
  inc(ThisByte, 3);
  NextByte := @FBits;
  inc(NextByte, 2);
  FNextInMem := nil;
  FLastInMem := nil;
  FStream := S;
end;

function TBitReader.GetBits(Count: Integer): Cardinal;
begin
  if Count > FBitsLeft then
    FHitEndOfStream := True;
  Result := FBits shr (32 - Count);
  ConsumeBits(Count);
end;

procedure TBitReader.ConsumeBits(Count: Integer);
var
  B: Byte;
begin
  FBits := FBits shl Count;
  dec(FBitsLeft, Count);

  // Keep at least 25 bits buffered so that the two tier Huffman lookup always
  // has the 8 + 8 bits it indexes with.
  while FBitsLeft <= 24 do
    begin
      if FNextInMem >= FLastInMem then
          Break;

      B := FNextInMem^;
      if B = $FF then
        begin
          if FHitMarker then
              Break;

          inc(FNextInMem);
          if FNextInMem >= FLastInMem then
              Break;

          if FNextInMem^ = $00 then
            begin
              // Stuffed zero byte: the entropy data really contains $FF.
              FBits := FBits + ($FF shl (24 - FBitsLeft));
              inc(FBitsLeft, 8);
              inc(FNextInMem);
              if FNextInMem >= FLastInMem then
                  Break;
              Continue;
            end
          else
            begin
              // A real marker follows: do not consume it, just remember it.
              FHitMarker := True;
              FMarkerTag := FNextInMem^;
              dec(FNextInMem);
              Break;
            end;
        end;

      // Normal byte
      FBits := FBits + (Cardinal(B) shl (24 - FBitsLeft));
      inc(FBitsLeft, 8);
      inc(FNextInMem);
    end;
end;

procedure TBitReader.RemoveBits(Count: Integer);
begin
  ConsumeBits(Count);
end;

procedure TBitReader.Reset;
begin
  FBits := 0;
  FBitsLeft := 0;
  FHitMarker := False;
  FHitEndOfStream := False;
  FMarkerTag := 0;
end;

procedure TBitReader.Reload;
begin
  RemoveBits(0);
end;

function TBitReader.HasError: Boolean;
begin
  Result := FHitMarker or FHitEndOfStream;
end;

function TBitReader.HitMarkerNoBitsLeft: Boolean;
begin
  Result := FHitMarker and (FBitsLeft <= 0);
end;

{ TMemoryBitReader }

function TMemoryBitReader.GetStreamPos: Int64;
begin
  Result := NativeUInt(FNextInMem) - NativeUInt(TMS64(FStream).Memory);
end;

procedure TMemoryBitReader.SetStreamPos(const Value: Int64);
begin
  FNextInMem := TMS64(FStream).Memory;
  inc(FNextInMem, Value);
end;

constructor TMemoryBitReader.Create(S: TMS64);
begin
  inherited Create(S);
  FNextInMem := TMS64(S).Memory;
  FLastInMem := FNextInMem;
  inc(FNextInMem, S.Position);
  inc(FLastInMem, S.Size);
  ConsumeBits(0);
end;

procedure TMemoryBitReader.Reset;
begin
  inherited;
  FStream.Position := NativeUInt(FNextInMem) - NativeUInt(TMS64(FStream).Memory);
end;

procedure TMemoryBitReader.Reload;
begin
  FNextInMem := TMS64(FStream).Memory;
  inc(FNextInMem, FStream.Position);
  ConsumeBits(0);
end;

{ TBitWriter }

constructor TBitWriter.Create(S: TMS64);
begin
  inherited Create;
  FStream := S;
  FBufferPos := 0;
  FStored := 0;
  FBitsStored := 0;
end;

procedure TBitWriter.FlushBuffer;
begin
  if FBufferPos > 0 then
  begin
    FStream.Write(FBuffer[0], FBufferPos);
    FBufferPos := 0;
  end;
end;

// Optimized CountBits using precomputed table (works for up to 65535, but Value_ can be larger)
// For larger values, we fallback to loop.
function TBitWriter.CountBits(Value_: Integer): Integer;
var
  v: Cardinal;
begin
  v := Abs(Value_);
  if v <= 255 then
    Result := CountBitsTable[v]
  else
  begin
    Result := 0;
    while v > 0 do
    begin
      inc(Result);
      v := v shr 1;
    end;
  end;
end;

procedure TBitWriter.PutCode(Code_: PHuffmanCode);
begin
  PutBits(Code_.Code, Code_.L);
end;

procedure TBitWriter.PutCodeExtend(Code_: PHuffmanCode; Value_, BitCount_: Integer);
begin
  PutCode(Code_);
  if BitCount_ = 0 then
    exit;
  if BitCount_ = 1 then
  begin
    if Value_ > 0 then
      PutBits(1, 1)
    else
      PutBits(0, 1);
    exit;
  end;
  if Value_ > 0 then
    PutBits(Value_, BitCount_)
  else
    PutBits(Value_ - cExtendOffset[BitCount_], BitCount_);
end;

procedure TBitWriter.PutBits(Bits: Cardinal; Count: Integer);
var
  B: Byte;
begin
  inc(FBitsStored, Count);
  FStored := FStored + (Bits shl (32 - FBitsStored));

  while FBitsStored >= 16 do
  begin
    // Emit high byte
    B := FStored shr 24;
    FBuffer[FBufferPos] := B;
    inc(FBufferPos);
    if B = $FF then
    begin
      FBuffer[FBufferPos] := 0;
      inc(FBufferPos);
    end;

    // Emit second byte
    B := (FStored shr 16) and $FF;
    FBuffer[FBufferPos] := B;
    inc(FBufferPos);
    if B = $FF then
    begin
      FBuffer[FBufferPos] := 0;
      inc(FBufferPos);
    end;

    FStored := FStored shl 16;
    dec(FBitsStored, 16);

    if FBufferPos >= 8190 then  // leave room for possible $00 insertion
      FlushBuffer;
  end;
end;

procedure TBitWriter.Restart;
begin
  if FBitsStored > 0 then
  begin
    while FBitsStored mod 8 <> 0 do
      PutBits(1, 1);
    if FBitsStored = 8 then
    begin
      // Emit the last byte directly
      FBuffer[FBufferPos] := FStored shr 24;
      inc(FBufferPos);
      if FBuffer[FBufferPos-1] = $FF then
      begin
        FBuffer[FBufferPos] := 0;
        inc(FBufferPos);
      end;
    end;
  end;
  FStored := 0;
  FBitsStored := 0;
  FlushBuffer;
end;

{ TDryRunBitWriter }

procedure TDryRunBitWriter.PutCode(Code_: PHuffmanCode);
begin
  inc(FHistogram^[Code_.v]);
end;

procedure TDryRunBitWriter.PutCodeExtend(Code_: PHuffmanCode; Value_, BitCount_: Integer);
begin
  PutCode(Code_);
end;

procedure TDryRunBitWriter.PutBits(Bits: Cardinal; Count: Integer);
begin
  // No-op for dry run
end;

procedure TDryRunBitWriter.Restart;
begin
  // No-op
end;

initialization
  InitCountBitsTable;

end.
