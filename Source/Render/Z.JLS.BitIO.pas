{
  Z.JLS.BitIO - entropy-coded bit stream reader/writer for JPEG-LS.

  JPEG-LS does not use the byte-stuffing of JPEG: ISO/IEC 14495-1, A.1 requires
  that after an 0xFF byte the following byte carries only seven payload bits and
  its most significant bit is forced to 0.  This guarantees that an 0xFF byte
  inside the entropy-coded data can never be confused with a marker prefix, and
  it is also how CharLS implements the rule.

  The writer keeps a 32-bit register that is left aligned; bytes are extracted
  from its top.  The reader mirrors the rule when it refills its bit cache.

  Both classes raise EJlsError when the stream is malformed or truncated, so the
  caller never has to deal with silently corrupted samples.
}
unit Z.JLS.BitIO;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Z.Core, Z.JLS.Global;

type
  {
    TJlsBitWriter - writes entropy-coded data with JPEG-LS bit stuffing.
    The instance must be attached to the stream that receives the scan data.
  }
  TJlsBitWriter = class(TCore_Object_Intermediate)
  private
    FStream: TCore_Stream;
    FBuffer: array of Byte;
    FBufferCount: Integer;
    FReg: Cardinal;          // left aligned bit register
    FFree: Integer;          // number of unused bits at the low end of FReg
    FLastWasFF: Boolean;     // the last emitted byte was 0xFF (next byte has 7 bits)
    FBytesWritten: Int64;
    FBitsWritten: Int64;     // number of symbol bits handed to PutBits/PutOnes/PutZeros
    FBitsEmitted: Int64;     // number of payload bits actually pushed into the bytes
    procedure EmitByte(B: Byte);
    procedure FlushRegister;
    procedure FlushPending;
    procedure FlushBuffer;
  public
    constructor Create(AStream: TCore_Stream);
    { Resets the accumulator.  Call once before the first symbol of a scan. }
    procedure StartScan;
    { Appends ACount bits (0..31) of AValue, most significant bit first. }
    procedure PutBits(AValue: Cardinal; ACount: Integer);
    { Appends ACount set bits. }
    procedure PutOnes(ACount: Integer);
    { Appends ACount cleared bits. }
    procedure PutZeros(ACount: Integer);
    { Pads the current byte and flushes everything, leaving the stream byte
      aligned so that a marker can be written. }
    procedure AlignForMarker;
    { Terminates a scan: pads the last byte, writes the mandatory stuffing byte
      when the last emitted byte was 0xFF and flushes the buffer. }
    procedure EndScan;
    { Flushes the accumulator and writes a two byte marker directly to the
      stream.  Used for the restart markers that are embedded in scan data. }
    procedure WriteMarker(AMarker: Word);
    procedure FlushToStream;
    { Ensures that the bytes produced so far really carry every symbol bit that
      was handed to the writer; raises EJlsError otherwise.  Called by EndScan
      and by AlignForMarker before the stream is byte aligned. }
    procedure CheckBitAccounting;
    property BytesWritten: Int64 read FBytesWritten;
    { Diagnostics only: number of symbol bits written since StartScan.
      Comparable with TJlsBitReader.BitsRead at line boundaries. }
    property BitsWritten: Int64 read FBitsWritten;
  end;

  {
    TJlsBitReader - reads entropy-coded data of one scan from a memory buffer.
    The buffer is the complete JPEG-LS file; AStart and ASize delimit the scan.

    The cache arithmetic is copied from CharLS (scan_decoder.hpp) on purpose:
    a 64 bit cache, data consumed from the most significant bit downwards, at
    most 56 bits kept pending, and an 0xFF byte contributes only seven valid
    bits.  Any other bookkeeping produces a stream that a reference decoder can
    read but this one cannot, which is exactly the kind of asymmetry that is
    impossible to notice without an external reference.
  }
  TJlsBitReader = class(TCore_Object_Intermediate)
  private
    FBuffer: PByte;
    FStart: Integer;
    FSize: Integer;
    FPos: Integer;           // offset (relative to FStart) of the next byte
    FCache: UInt64;          // left aligned bit cache (Delphi has no QWord type)
    FValid: Integer;         // number of valid bits at the top of FCache
    FBitsRead: Int64;        // diagnostics: symbol bits delivered to the caller
    procedure Fill;
    function IsMarkerAt(Offset: Integer): Boolean;
  public
    procedure Attach(ABuffer: PByte; AStart, ASize: Integer);
    function ReadBit: Integer;
    function ReadValue(ABitCount: Integer): Integer;
    function ReadUnaryCode: Integer;
    { Discards the remaining cached bits and positions the reader on the next
      marker prefix; padding bytes of the current scan are skipped. }
    procedure SkipPaddingAndGotoMarker;
    { Consumes a RSTn marker at the current position and re-arms the bit cache. }
    function ConsumeRestartMarker(AExpectedMarker: Integer): Boolean;
    function AtMarker: Boolean;
    function MarkerOffset: Integer;
    { Diagnostics only: number of symbol bits handed out since Attach.
      Comparable with TJlsBitWriter.BitsWritten at line boundaries. }
    property BitsRead: Int64 read FBitsRead;
  end;

implementation

const
  WRITER_BUFFER_SIZE = 4096;
  { Width of the read cache and the maximum number of bits kept pending in it.
    MAX_READABLE_CACHE_BITS leaves room for one complete byte, which is what
    CharLS does (cache_t_bit_count - 8). }
  READ_CACHE_BITS = 64;
  MAX_READABLE_CACHE_BITS = READ_CACHE_BITS - 8;

{ TJlsBitWriter }

constructor TJlsBitWriter.Create(AStream: TCore_Stream);
begin
  inherited Create;
  FStream := AStream;
  SetLength(FBuffer, WRITER_BUFFER_SIZE);
  FBufferCount := 0;
  FBytesWritten := 0;
  StartScan;
end;

procedure TJlsBitWriter.StartScan;
begin
  FReg := 0;
  FFree := 32;
  FLastWasFF := False;
  FBitsWritten := 0;
  FBitsEmitted := 0;
end;

procedure TJlsBitWriter.EmitByte(B: Byte);
begin
  if FBufferCount >= Length(FBuffer) then
      FlushBuffer;
  FBuffer[FBufferCount] := B;
  Inc(FBufferCount);

  { Payload bookkeeping: a byte that follows an 0xFF carries only seven payload
    bits, every other byte carries eight.  Keeping this sum lets EndScan verify
    that no symbol bit was lost or duplicated on the way into the stream. }
  if FLastWasFF then
      Inc(FBitsEmitted, 7)
  else
      Inc(FBitsEmitted, 8);
end;

{
  Verifies the writer's own invariant: the payload bits handed to it must be
  covered by the bytes it produced.  A mismatch means bits were dropped, which
  produces a stream that decodes to garbage far away from the defect - exactly
  the failure mode that is hardest to diagnose later.
}
procedure TJlsBitWriter.CheckBitAccounting;
var
  Pending: Int64;
begin
  { Pending bits still sit inside the register: they are not lost, they simply
    have not reached a byte yet.  A shortfall therefore means real data loss;
    a small surplus is the zero padding of the final partial byte (plus the
    mandatory stuffing byte when the last byte was 0xFF). }
  Pending := 32 - FFree;

  if FBitsEmitted + Pending < FBitsWritten then
      JlsError(Format('Bit stream writer lost symbol bits: %d written, %d emitted, %d pending',
        [FBitsWritten, FBitsEmitted, Pending]));

  if FBitsEmitted + Pending - FBitsWritten > 16 then
      JlsError(Format('Bit stream writer emitted excess padding: %d written, %d emitted, %d pending',
        [FBitsWritten, FBitsEmitted, Pending]));
end;

procedure TJlsBitWriter.FlushBuffer;
begin
  if FBufferCount > 0 then
    begin
      if FStream <> nil then
          FStream.WriteBuffer(FBuffer[0], FBufferCount);
      Inc(FBytesWritten, FBufferCount);
      FBufferCount := 0;
    end;
end;

{
  Drains the register completely.

  FlushRegister emits at most four bytes per call, which keeps the per call cost
  bounded but means a single call does NOT empty a register that still holds a
  full 32 bit backlog.  Every place that must end with no pending bits (end of
  scan, before a marker, end of stream) has to go through here; using
  FlushRegister alone silently drops the tail of the last symbol.
}
procedure TJlsBitWriter.FlushPending;
begin
  while FFree < 32 do
      FlushRegister;
end;

procedure TJlsBitWriter.FlushToStream;
begin
  FlushPending;
  FlushBuffer;
end;

{
  Writes complete bytes from the top of the register.

  When the previously emitted byte was 0xFF the next byte may only carry seven
  payload bits; it is emitted as (FReg shr 25), which places the seven bits in
  the low positions and keeps the most significant bit cleared.
}
procedure TJlsBitWriter.FlushRegister;
var
  i: Integer;
  B: Byte;
begin
  for i := 0 to 3 do
    begin
      if FFree >= 32 then
        begin
          FFree := 32;
          Break;
        end;

      if FLastWasFF then
        begin
          B := Byte(FReg shr 25);
          EmitByte(B);
          FReg := FReg shl 7;
          Inc(FFree, 7);
          FLastWasFF := False;
        end
      else
        begin
          B := Byte(FReg shr 24);
          EmitByte(B);
          FReg := FReg shl 8;
          Inc(FFree, 8);
          FLastWasFF := (B = $FF);
        end;
    end;
end;

procedure TJlsBitWriter.PutBits(AValue: Cardinal; ACount: Integer);
begin
  if ACount <= 0 then
      Exit;

  Inc(FBitsWritten, ACount);

  if ACount < 32 then
      AValue := AValue and ((Cardinal(1) shl ACount) - 1);

  Dec(FFree, ACount);
  if FFree < 0 then
    begin
      FReg := FReg or (AValue shr (-FFree));
      FlushRegister;

      { A second flush may be required when the seven-bit path was taken and not
        all bits could be written by the first pass. }
      if FFree < 0 then
        begin
          FReg := FReg or (AValue shr (-FFree));
          FlushRegister;
        end;
    end;

  FReg := FReg or (AValue shl FFree);

  { Invariant: every symbol bit is either already in a produced byte or still
    pending inside the 32 bit register.  More pending bits than that means a bit
    was overwritten instead of being emitted - a defect that would otherwise
    surface as a corrupt stream far away from here. }
  if FBitsWritten - FBitsEmitted > 32 then
      JlsError(Format('Bit stream writer overflow: %d symbol bits written, %d emitted',
        [FBitsWritten, FBitsEmitted]));
end;

procedure TJlsBitWriter.PutOnes(ACount: Integer);
var
  N: Integer;
begin
  N := ACount;
  while N >= 24 do
    begin
      PutBits($00FFFFFF, 24);
      Dec(N, 24);
    end;
  if N > 0 then
      PutBits((Cardinal(1) shl N) - 1, N);
end;

procedure TJlsBitWriter.PutZeros(ACount: Integer);
var
  N: Integer;
begin
  N := ACount;
  while N >= 24 do
    begin
      PutBits(0, 24);
      Dec(N, 24);
    end;
  if N > 0 then
      PutBits(0, N);
end;

procedure TJlsBitWriter.AlignForMarker;
begin
  { Pads the trailing partial byte with zero bits and pushes every pending bit
    into the stream; afterwards the stream is byte aligned. }
  FlushPending;
  CheckBitAccounting;

  if FLastWasFF then
    begin
      { The stream expects a seven-bit byte after the 0xFF; emit it as zeros. }
      PutBits(0, 7);
      FlushPending;
    end;

  FlushBuffer;
  StartScan;
end;

procedure TJlsBitWriter.EndScan;
begin
  { Drain the register completely first: the tail of the last symbol may still
    sit inside it (see FlushPending). }
  FlushPending;

  if FLastWasFF then
    begin
      { ISO/IEC 14495-1, A.1: an 0xFF must be followed by a byte whose most
        significant bit is 0.  Pad the pending seven-bit byte with zeros. }
      PutBits(0, (FFree - 1) mod 8);
      FlushPending;
    end;

  CheckBitAccounting;
  FlushBuffer;
  StartScan;
end;

procedure TJlsBitWriter.WriteMarker(AMarker: Word);
var
  M: array [0 .. 1] of Byte;
begin
  AlignForMarker;
  M[0] := Byte(AMarker shr 8);
  M[1] := Byte(AMarker and $FF);
  if FStream <> nil then
      FStream.WriteBuffer(M[0], 2);
  Inc(FBytesWritten, 2);
end;

{ TJlsBitReader }

procedure TJlsBitReader.Attach(ABuffer: PByte; AStart, ASize: Integer);
begin
  FBuffer := ABuffer;
  FStart := AStart;
  FSize := ASize;
  FPos := 0;
  FCache := 0;
  FValid := 0;
  FBitsRead := 0;
end;

function TJlsBitReader.IsMarkerAt(Offset: Integer): Boolean;
begin
  Result := False;
  if (Offset < 0) or (Offset >= FSize) then
      Exit;
  if FBuffer[FStart + Offset] <> $FF then
      Exit;
  if Offset + 1 >= FSize then
      Exit(True); { truncated stream: treat the trailing 0xFF as the end }
  Result := (FBuffer[FStart + Offset + 1] and $80) <> 0;
end;

{
  Refills the bit cache.  A new byte is inserted directly below the still valid
  bits and the valid bit count is advanced.  After an 0xFF byte only seven bits
  count, because ISO/IEC 14495-1 A.1 reserves the next bit for marker detection:
  the dropped bit is the least significant one of the 0xFF byte, which is always
  set, so nothing is lost.

  Filling stops at a marker prefix or at the end of the scan; a caller that
  still needs bits after that gets a hard error instead of silent garbage.
}
procedure TJlsBitReader.Fill;
var
  B: Byte;
begin
  repeat
    if FPos >= FSize then
      begin
        if FValid <= 0 then
            JlsError('Unexpected end of entropy-coded data');
        Exit;
      end;

    if IsMarkerAt(FPos) then
      begin
        if FValid <= 0 then
            JlsError('Unexpected end of entropy-coded data');
        Exit;
      end;

    B := FBuffer[FStart + FPos];
    FCache := FCache or (UInt64(B) shl (MAX_READABLE_CACHE_BITS - FValid));
    Inc(FValid, 8);
    Inc(FPos);

    if B = $FF then
        Dec(FValid);
  until FValid >= MAX_READABLE_CACHE_BITS;
end;

function TJlsBitReader.ReadBit: Integer;
begin
  if FValid <= 0 then
    begin
      Fill;
      if FValid <= 0 then
          JlsError('Unexpected end of entropy-coded data');
    end;

  Result := Integer(FCache shr (READ_CACHE_BITS - 1));
  FCache := FCache shl 1;
  Dec(FValid);
  Inc(FBitsRead);
end;

function TJlsBitReader.ReadValue(ABitCount: Integer): Integer;
begin
  if ABitCount <= 0 then
      Exit(0);

  if FValid < ABitCount then
    begin
      Fill;
      if FValid < ABitCount then
          JlsError('Unexpected end of entropy-coded data');
    end;

  if ABitCount >= 32 then
    begin
      Result := Integer(FCache shr (READ_CACHE_BITS - 32));
      FCache := 0;
      FValid := 0;
      Inc(FBitsRead, 32);
      Exit;
    end;

  Result := Integer(FCache shr (READ_CACHE_BITS - ABitCount));
  FCache := FCache shl ABitCount;
  Dec(FValid, ABitCount);
  Inc(FBitsRead, ABitCount);
end;

function TJlsBitReader.ReadUnaryCode: Integer;
begin
  Result := 0;
  while ReadBit = 0 do
      Inc(Result);
end;

function TJlsBitReader.AtMarker: Boolean;
begin
  if FValid > 0 then
      Exit(False);
  Result := IsMarkerAt(FPos);
end;

function TJlsBitReader.MarkerOffset: Integer;
begin
  Result := FStart + FPos;
end;

procedure TJlsBitReader.SkipPaddingAndGotoMarker;
begin
  { Remaining cached bits are padding of the finished scan. }
  FCache := 0;
  FValid := 0;

  while FPos < FSize do
    begin
      if IsMarkerAt(FPos) then
          Break;
      Inc(FPos);
    end;
end;

function TJlsBitReader.ConsumeRestartMarker(AExpectedMarker: Integer): Boolean;
var
  B: Byte;
begin
  Result := False;
  SkipPaddingAndGotoMarker;

  if FPos >= FSize then
      Exit;
  if FBuffer[FStart + FPos] <> $FF then
      Exit;

  Inc(FPos);
  { T.81, B.1.1.2: 0xFF fill bytes may precede the marker code. }
  while (FPos < FSize) and (FBuffer[FStart + FPos] = $FF) do
      Inc(FPos);
  if FPos >= FSize then
      Exit;

  B := FBuffer[FStart + FPos];
  Inc(FPos);
  { AExpectedMarker is the full 16 bit marker (0xFFDx); the byte just consumed
    is its marker code. }
  Result := B = Byte(AExpectedMarker and $FF);

  FCache := 0;
  FValid := 0;
end;

end.
