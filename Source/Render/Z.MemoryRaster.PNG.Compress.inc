{ Incremental zlib plumbing.

  The decoder never materialises the whole decompressed image: rows are pulled
  straight from the inflate state into the caller's row buffer. The encoder
  works the other way round: rows are pushed into the deflate state and the
  compressed bytes are appended to a TMS64 as they are produced. Both sides
  therefore keep peak memory close to the file plus the raster.

  FPC ships paszlib whose stream record is called z_stream, Delphi ships ZLib
  whose record is called TZStreamRec, and the two have the same layout for the
  fields used here. The alias below papers over the naming difference. }

{$IFDEF FPC}
type
  TZStreamRec = z_stream;
{$ENDIF FPC}

type
  /// <summary>Pull style zlib decompressor.</summary>
  /// <remarks>
  /// inflate() writes directly into the destination buffer, so no internal
  /// staging buffer and no extra copy is needed for the row path.
  /// </remarks>
  TPNG_Inflater = class(TCore_Object_Intermediate)
  private
    FZ: TZStreamRec;
    FStarted: Boolean;
    FEnded: Boolean;
    FError: Boolean;
    FTotalOut: Int64;
    FSourceSize: Int64;
  public
    constructor Create(Source: PByte; const SourceSize: Int64);
    destructor Destroy; override;
    /// <summary>Copies exactly Count bytes; False means truncated or corrupt input.</summary>
    function ReadBytes(var Buffer; Count: NativeInt): Boolean;
    property TotalOut: Int64 read FTotalOut;
    property Ended: Boolean read FEnded;
    property Error: Boolean read FError;
    property SourceSize: Int64 read FSourceSize;
  end;

const
  PNG_Deflate_ChunkSize = $8000;

type
  /// <summary>Push style zlib compressor.</summary>
  TPNG_Deflater = class(TCore_Object_Intermediate)
  private
    FZ: TZStreamRec;
    FStarted: Boolean;
    FFinished: Boolean;
    FOut: TMS64;
    FScratch: array [0 .. PNG_Deflate_ChunkSize - 1] of Byte;
  public
    constructor Create(Level: Integer);
    destructor Destroy; override;
    procedure Write(const Buffer; Count: NativeInt);
    /// <summary>Flushes the stream; Output is complete afterwards.</summary>
    procedure Finish;
    property Output: TMS64 read FOut;
  end;

constructor TPNG_Inflater.Create(Source: PByte; const SourceSize: Int64);
begin
  inherited Create;
  FSourceSize := SourceSize;
  FTotalOut := 0;
  FEnded := False;
  // avail_in is a 32bit field in both zlib flavours; refuse a stream that
  // cannot be described rather than silently feeding a truncated buffer.
  FError := ((Source = nil) and (SourceSize > 0)) or
    (SourceSize > Int64(High(Cardinal)));

  FillChar(FZ, SizeOf(FZ), 0);
  if not FError then
    begin
      FZ.next_in := Source;
      FZ.avail_in := Cardinal(SourceSize);
      FStarted := inflateInit(FZ) = Z_OK;
      if not FStarted then
          FError := True;
    end
  else
      FStarted := False;
end;

destructor TPNG_Inflater.Destroy;
begin
  if FStarted then
      inflateEnd(FZ);
  inherited Destroy;
end;

function TPNG_Inflater.ReadBytes(var Buffer; Count: NativeInt): Boolean;
var
  Dst: PByte;
  Left, Got: NativeInt;
  rc: Integer;
begin
  Result := False;
  if Count <= 0 then
      Exit(True);
  if FError or FEnded or (not FStarted) then
      Exit;

  Dst := @Buffer;
  Left := Count;
  while Left > 0 do
    begin
      FZ.next_out := Dst;
      FZ.avail_out := Cardinal(Left);
      rc := inflate(FZ, Z_NO_FLUSH);
      Got := Left - NativeInt(FZ.avail_out);
      Inc(Dst, Got);
      Dec(Left, Got);
      Inc(FTotalOut, Got);

      if rc = Z_STREAM_END then
        begin
          FEnded := True;
          // The caller asked for more bytes than the stream holds: this is a
          // truncated image, not a harmless short read.
          Exit(Left = 0);
        end;

      if rc <> Z_OK then
        begin
          FError := True;
          Exit;
        end;

      if Got = 0 then
        begin
          // No progress while the output buffer is still empty means the input
          // ended prematurely or the deflate data is damaged (Z_BUF_ERROR).
          FError := True;
          Exit;
        end;
    end;
  Result := True;
end;

constructor TPNG_Deflater.Create(Level: Integer);
begin
  inherited Create;
  // 64 KiB growth steps: the default 256 byte step would reallocate the
  // output buffer thousands of times for an uncompressed image.
  FOut := TMS64.CustomCreate(65536);
  FFinished := False;
  if Level < 0 then
      Level := 0;
  if Level > 9 then
      Level := 9;

  FillChar(FZ, SizeOf(FZ), 0);
  // Both zlib ports fall back to their built-in allocator when zalloc/zfree
  // are nil, so no explicit allocator hook is installed here.

  // memLevel 9 gives deflate a larger pending buffer, which means fewer
  // block flushes; Z_FILTERED tells it that the input is PNG filtered data,
  // where short matches are more common than in ordinary byte streams.
  FStarted := deflateInit2(FZ, Level, Z_DEFLATED, 15, 9, Z_FILTERED) = Z_OK;
  if not FStarted then
      raise EPngError.Create('PNG: zlib deflateInit failed');
end;

destructor TPNG_Deflater.Destroy;
begin
  if FStarted then
      deflateEnd(FZ);
  inherited Destroy;
end;

procedure TPNG_Deflater.Write(const Buffer; Count: NativeInt);
var
  Got: NativeInt;
  rc: Integer;
begin
  if Count <= 0 then
      Exit;
  if FFinished then
      raise EPngError.Create('PNG: write after deflate finish');

  FZ.next_in := @Buffer;
  FZ.avail_in := Cardinal(Count);

  while FZ.avail_in > 0 do
    begin
      FZ.next_out := @FScratch[0];
      FZ.avail_out := PNG_Deflate_ChunkSize;
      rc := deflate(FZ, Z_NO_FLUSH);
      if (rc <> Z_OK) and (rc <> Z_BUF_ERROR) then
          raise EPngError.Create('PNG: zlib deflate failed');
      Got := PNG_Deflate_ChunkSize - NativeInt(FZ.avail_out);
      if Got > 0 then
          FOut.Write64(FScratch[0], Got);
      if (Got = 0) and (rc = Z_BUF_ERROR) then
          raise EPngError.Create('PNG: zlib deflate stalled');
    end;
end;

procedure TPNG_Deflater.Finish;
var
  Got: NativeInt;
  rc: Integer;
begin
  if FFinished then
      Exit;
  FFinished := True;
  repeat
    FZ.next_out := @FScratch[0];
    FZ.avail_out := PNG_Deflate_ChunkSize;
    rc := deflate(FZ, Z_FINISH);
    if (rc <> Z_OK) and (rc <> Z_STREAM_END) and (rc <> Z_BUF_ERROR) then
        raise EPngError.Create('PNG: zlib deflate finish failed');
    Got := PNG_Deflate_ChunkSize - NativeInt(FZ.avail_out);
    if Got > 0 then
        FOut.Write64(FScratch[0], Got);
    // A Z_BUF_ERROR without any output would loop forever: fail instead.
    if (Got = 0) and (rc <> Z_STREAM_END) then
        raise EPngError.Create('PNG: zlib deflate finish stalled');
  until rc = Z_STREAM_END;
end;
