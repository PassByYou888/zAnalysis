{ Bit level readers.

  Two independent decoders live here:

  * TWebP_BitReader - the LSB first reader of the lossless bitstream (VP8L).
    Bits are consumed starting with the least significant bit of the first
    byte, little endian per 32 bit group, exactly as the specification requires.

  * TWebP_BoolDecoder - the arithmetic "boolean" decoder of VP8. Its state
    machine mirrors libwebp's VP8BitReader one to one (including the
    range-1 storage and the -8 initial bit count) so that every decision
    matches the reference implementation bit for bit. }

procedure WebP_BR_Init(var br: TWebP_BitReader; const Data: PByte;
  const Size: Integer);
begin
  FillChar(br, SizeOf(br), 0);
  br.Data := Data;
  br.Size := Size;
  br.BytePos := 0;
  br.Bits := 0;
  br.BitCount := 0;
  br.Eos := False;
end;

function WebP_BR_ReadBits(var br: TWebP_BitReader; const n: Integer): LongWord;
var
  mask: UInt64;
begin
  if (n <= 0) or br.Eos then
    begin
      { libwebp returns 0 and latches eos for clearly invalid reads. }
      if n > 24 then
          br.Eos := True;
      Result := 0;
      Exit;
    end;

  while br.BitCount < n do
    begin
      if br.BytePos < br.Size then
        begin
          br.Bits := br.Bits or (UInt64(br.Data[br.BytePos]) shl br.BitCount);
          Inc(br.BytePos);
        end
      else
        br.Eos := True;   { feed zeros so that the caller can detect the overrun }
      Inc(br.BitCount, 8);
    end;

  mask := (UInt64(1) shl n) - 1;
  Result := LongWord(br.Bits and mask);
  br.Bits := br.Bits shr n;
  Dec(br.BitCount, n);
end;

function WebP_BR_ReadBit(var br: TWebP_BitReader): Integer;
begin
  Result := Integer(WebP_BR_ReadBits(br, 1));
end;

{ Forward declaration, required because WebP_BD_Init calls it before its body
  appears below. The explicit "forward" keyword matters: without it FPC treats
  the following code as a nested routine and every later type declaration in
  this unit is rejected as a "local class definition". }
procedure WebP_BD_LoadNewBytes(var bd: TWebP_BoolDecoder); forward;

procedure WebP_BD_Init(var bd: TWebP_BoolDecoder; const Data: PByte;
  const Size: Integer);
begin
  FillChar(bd, SizeOf(bd), 0);
  bd.Data := Data;
  bd.Size := Size;
  bd.Pos := 0;
  bd.Range := 255 - 1;   { the reference stores range - 1 }
  bd.Value := 0;
  bd.Bits := -8;         { forces the first byte to be loaded }
  bd.Eof := False;
  WebP_BD_LoadNewBytes(bd);
end;

procedure WebP_BD_LoadNewBytes(var bd: TWebP_BoolDecoder);
begin
  if bd.Pos < bd.Size then
    begin
      Inc(bd.Bits, 8);
      bd.Value := UInt32((LongWord(bd.Data[bd.Pos]) or (bd.Value shl 8)));
      Inc(bd.Pos);
    end
  else if not bd.Eof then
    begin
      { First read past the end: append one zero byte, like libwebp. }
      bd.Value := bd.Value shl 8;
      Inc(bd.Bits, 8);
      bd.Eof := True;
    end
  else
    bd.Bits := 0;   { keeps the following shifts well defined }
end;

function WebP_BD_GetBit(var bd: TWebP_BoolDecoder; const prob: Integer): Integer;
var
  range, split, value: LongWord;
  shift: Integer;
begin
  if bd.Bits < 0 then
      WebP_BD_LoadNewBytes(bd);

  range := bd.Range;
  split := LongWord((UInt64(range) * UInt64(prob)) shr 8);
  value := bd.Value shr bd.Bits;
  if value > split then
    begin
      Result := 1;
      range := range - split;
      bd.Value := bd.Value - ((split + 1) shl bd.Bits);
    end
  else
    begin
      Result := 0;
      range := split + 1;
    end;

  shift := 7 - WebP_Log2Floor(range);
  range := range shl shift;
  Dec(bd.Bits, shift);
  bd.Range := range - 1;
end;

function WebP_BD_GetSignedBit(var bd: TWebP_BoolDecoder; const v: Integer): Integer;
{ Reads one equiprobable bit and returns +v or -v. This is the optimised
  variant used by the reference decoder for coefficient signs; the state
  update below keeps the range/value pair in the same scale as the generic
  path. }
var
  split: LongWord;
  value: LongWord;
  mask: LongWord;
  pos: Integer;
begin
  if bd.Bits < 0 then
      WebP_BD_LoadNewBytes(bd);

  { pos must be captured before the decrement: the reference implementation
    subtracts the coded half range shifted by the *old* bit position, and one
    bit of difference here desynchronises every following symbol. }
  pos := bd.Bits;
  split := bd.Range shr 1;
  value := bd.Value shr pos;
  if value > split then
      mask := LongWord(-1)
  else
      mask := 0;

  Dec(bd.Bits);
  bd.Range := (bd.Range + mask) or 1;
  bd.Value := bd.Value - (((split + 1) and mask) shl pos);

  if mask <> 0 then
      Result := -v
  else
      Result := v;
end;

function WebP_BD_GetValue(var bd: TWebP_BoolDecoder; const n: Integer): LongWord;
var
  i: Integer;
begin
  Result := 0;
  for i := n - 1 downto 0 do
      Result := Result or (LongWord(WebP_BD_GetBit(bd, $80)) shl i);
end;

function WebP_BD_GetSignedValue(var bd: TWebP_BoolDecoder;
  const n: Integer): Integer;
begin
  Result := Integer(WebP_BD_GetValue(bd, n));
  if WebP_BD_GetBit(bd, $80) <> 0 then
      Result := -Result;
end;
