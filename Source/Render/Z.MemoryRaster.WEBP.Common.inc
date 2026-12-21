{ Common definitions shared by every WebP decoder/encoder include file.

  The unit deliberately keeps all state on the stack / in local records: the
  codec is used from TMRaster.LoadFromStream, which may be called from any
  thread, and there is no global mutable state apart from the constant tables. }

const
  { Hard limits taken from the container specification. }
  WebP_Max_Canvas        = 16384;
  WebP_Max_Frame_Side    = 16384;

  { VP8L specific constants (RFC 9649). }
  VP8L_Magic_Byte        = $2F;
  VP8L_Image_Size_Bits   = 14;
  VP8L_Version_Bits      = 3;
  VP8L_Header_Size       = 5;

  { Transform identifiers of the lossless bitstream. }
  VP8L_Predictor_Transform  = 0;
  VP8L_Cross_Color_Transform = 1;
  VP8L_Subtract_Green_Transform = 2;
  VP8L_Color_Indexing_Transform = 3;

  { Huffman coding constants. }
  VP8L_Num_Literal_Codes   = 256;
  VP8L_Num_Length_Codes    = 24;
  VP8L_Num_Distance_Codes  = 40;
  VP8L_Num_Code_Length_Codes = 19;
  VP8L_Max_Cache_Bits      = 11;
  VP8L_Max_Code_Length     = 15;

  { Index of the five Huffman trees used for one meta code. }
  Huff_Green = 0;
  Huff_Red   = 1;
  Huff_Blue  = 2;
  Huff_Alpha = 3;
  Huff_Dist  = 4;
  Huff_Count = 5;

  Huff_Packed_Bits = 8;               { libwebp packs the four trees below this }

  { VP8 (lossy) constants. }
  VP8_MB_Size           = 16;
  VP8_Num_MB_Segments   = 4;
  VP8_Num_Types         = 4;          { 0: i16 AC, 1: i16 DC, 2: chroma, 3: i4x4 }
  VP8_Num_Bands         = 8;
  VP8_Num_Ctx           = 3;
  VP8_Num_Probas        = 11;
  VP8_Max_Parts         = 8;
  VP8_Ref_LF_Deltas     = 4;
  VP8_Mode_LF_Deltas    = 4;

  { Intra prediction modes, in the order used by the bitstream trees. }
  B_DC_PRED             = 0;
  B_TM_PRED             = 1;
  B_VE_PRED             = 2;
  B_HE_PRED             = 3;
  B_RD_PRED             = 4;
  B_VR_PRED             = 5;
  B_LD_PRED             = 6;
  B_VL_PRED             = 7;
  B_HD_PRED             = 8;
  B_HU_PRED             = 9;
  { Special DC variants used when the top / left / both neighbours are
    unavailable. They index the same 7 entry prediction tables as the four
    normal intra16 modes, hence 4/5/6 and not 10/11/12. }
  B_DC_PRED_NOTOP       = 4;
  B_DC_PRED_NOLEFT      = 5;
  B_DC_PRED_NOTOPLEFT   = 6;
  Num_B_DC_MODES        = 7;
  Num_BMODES            = 10;

type
  PWebPByte    = ^Byte;
  { PWebPColor is declared in the unit interface (the animation API exposes it). }
  PWebPInt16   = ^SmallInt;

  { Boolean result wrapper used by the internal routines: they never throw. }
  TWebP_Status = record
    Ok: Boolean;
    Msg: string;
  end;

  { LSB first bit reader used by VP8L and by the ALPH lossless payload. }
  TWebP_BitReader = record
    Data: PByte;
    Size: Integer;
    BytePos: Integer;
    Bits: UInt64;      { pending bits, bit 0 is the next bit to consume }
    BitCount: Integer;
    Eos: Boolean;      { one past the end of the buffer was fetched }
  end;

  { Mirror of libwebp's VP8BitReader, kept in 32 bit to preserve the exact
    wraparound semantics of the reference implementation. }
  TWebP_BoolDecoder = record
    Data: PByte;
    Size: Integer;
    Pos: Integer;
    Range: UInt32;     { stored range - 1, normalized to [127, 255] }
    Value: UInt32;     { bit accumulator }
    Bits: Integer;     { number of bits of Value that are still unread }
    Eof: Boolean;
  end;

  { One canonical Huffman code. A code with a single symbol consumes zero
    bits, exactly like the reference implementation. }
  TWebP_Huffman = record
    MaxLen: Integer;               { 0 => single symbol tree }
    Single: Word;
    Counts: array[0..VP8L_Max_Code_Length] of Integer;
    Symbols: array of Word;
  end;

  TWebP_HuffmanTrees = array[0..Huff_Count - 1] of TWebP_Huffman;

  { A decoded WebP canvas. Pixels use TRColor (byte order B,G,R,A).
    PWebPColor, TWebP_Anim_Frame, TWebP_AnimationFrame(s) and the animation
    entry points are declared in the unit interface. }
  TWebP_Image = record
    Width, Height: Integer;
    HasAlpha: Boolean;
    Pixels: PWebPColor;
  end;

{ ---------------------------------------------------------------------------
  Forward declarations of the shared helpers. They are resumed further down
  this file; the explicit "forward" keyword is mandatory here, otherwise FPC
  parses the following declaration block as being nested inside a routine and
  rejects every later class/record declaration ("local class definitions are
  not allowed").
  --------------------------------------------------------------------------- }

function WebP_Alloc(Size: Integer): Pointer; forward;
procedure WebP_Release(var p: Pointer); forward;
procedure WebP_Release_Color(var p: PWebPColor); forward;
{ WebP_Release_Byte is declared in the unit interface: the test harness needs
  it to release the YUV planes it obtains from WebP_Decode_VP8_YUV. }

{ ---------------------------------------------------------------------------
  Little endian helpers for the RIFF container.
  --------------------------------------------------------------------------- }

function WebP_Read_U24(const p: PByte): Integer; forward;
function WebP_Read_U16(const p: PByte): Integer; forward;
function WebP_Read_U32(const p: PByte): LongWord; forward;
procedure WebP_Write_U32(const p: PByte; const v: LongWord); forward;

{ ---------------------------------------------------------------------------
  Safe integer helpers.
  --------------------------------------------------------------------------- }

function WebP_Clip255(const v: Integer): Cardinal; forward;
function WebP_ClipRange(const v, lo, hi: Integer): Integer; forward;
function WebP_Log2Floor(const v: LongWord): Integer; forward;
function WebP_Is_Animated_Payload(const Data: PByte; const Size: Integer): Boolean; forward;

{ ---------------------------------------------------------------------------
  Structural decoding entry points (implemented by the format includes).
  --------------------------------------------------------------------------- }

{ Lossless still image, returns BGRA pixels ready for TMRaster. }
function WebP_Decode_VP8L(const Data: PByte; const Size: Integer;
  out Img: TWebP_Image; out ErrorMessage: string): Boolean; forward;

{ Lossy key frame; AlphaData may be nil. Alpha payload (without the ALPH
  chunk header byte) is applied on top of the reconstructed colours. }
function WebP_Decode_VP8(const Data: PByte; const Size: Integer;
  const AlphaData: PByte; const AlphaSize: Integer;
  out Img: TWebP_Image; out ErrorMessage: string): Boolean; forward;

{ Diagnostic YUV420 output of a bare VP8 key frame (no alpha handling).
  Declared in the unit interface (the tests consume the raw planes). }

{ Alpha plane decoding shared by the ALPH chunk path. }
function WebP_Decode_Alpha_Plane(const Payload: PByte; const PayloadSize: Integer;
  const Width, Height: Integer; out Plane: PByte; out ErrorMessage: string): Boolean; forward;

{ Encoder. }
function WebP_Encode_VP8L(const Pixels: PWebPColor; const Width, Height: Integer;
  const HasAlpha: Boolean; out Buffer: PByte; out BufferSize: Integer;
  out ErrorMessage: string): Boolean; forward;

function WebP_Enc_VP8L_Payload(const Pixels: PWebPColor; const Width, Height: Integer;
  const HasAlpha: Boolean; out Data: PByte; out Size: Integer;
  out ErrorMessage: string): Boolean; forward;

{ ---------------------------------------------------------------------------
  Implementation of the small helpers above.
  --------------------------------------------------------------------------- }

function WebP_Alloc(Size: Integer): Pointer;
begin
  Result := nil;
  if Size <= 0 then
      Exit;
  Result := System.GetMemory(Size);
  if Result <> nil then
      FillChar(Result^, Size, 0);
end;

procedure WebP_Release(var p: Pointer);
begin
  if p <> nil then
    begin
      System.FreeMemory(p);
      p := nil;
    end;
end;

procedure WebP_Release_Color(var p: PWebPColor);
begin
  if p <> nil then
    begin
      System.FreeMemory(Pointer(p));
      p := nil;
    end;
end;

procedure WebP_Release_Byte(var p: PByte);
begin
  if p <> nil then
    begin
      System.FreeMemory(Pointer(p));
      p := nil;
    end;
end;

function WebP_Read_U24(const p: PByte): Integer;
begin
  Result := Integer(p[0]) or (Integer(p[1]) shl 8) or (Integer(p[2]) shl 16);
end;

function WebP_Read_U16(const p: PByte): Integer;
begin
  Result := Integer(p[0]) or (Integer(p[1]) shl 8);
end;

function WebP_Read_U32(const p: PByte): LongWord;
begin
  Result := LongWord(p[0]) or (LongWord(p[1]) shl 8) or
            (LongWord(p[2]) shl 16) or (LongWord(p[3]) shl 24);
end;

procedure WebP_Write_U32(const p: PByte; const v: LongWord);
begin
  p[0] := Byte(v);
  p[1] := Byte(v shr 8);
  p[2] := Byte(v shr 16);
  p[3] := Byte(v shr 24);
end;

function WebP_Clip255(const v: Integer): Cardinal;
begin
  { Matches libwebp's Clip255: negative values become 0, >255 becomes 255. }
  if Cardinal(v) < 256 then
      Result := Cardinal(v)
  else
      Result := Cardinal(not LongWord(v) shr 24);
end;

function WebP_ClipRange(const v, lo, hi: Integer): Integer;
begin
  if v < lo then
      Result := lo
  else if v > hi then
      Result := hi
  else
      Result := v;
end;

function WebP_Log2Floor(const v: LongWord): Integer;
var
  n: LongWord;
begin
  Result := -1;
  n := v;
  while n <> 0 do
    begin
      Inc(Result);
      n := n shr 1;
    end;
  if Result < 0 then
      Result := 0;
end;

function WebP_Is_Animated_Payload(const Data: PByte; const Size: Integer): Boolean;
begin
  { A 'VP8X' chunk whose animation flag is set carries 'ANIM'/'ANMF' children. }
  Result := (Data <> nil) and (Size > 4) and
            (Data[0] = Ord('V')) and (Data[1] = Ord('P')) and
            (Data[2] = Ord('8')) and (Data[3] = Ord('X')) and
            ((Data[4] and $02) <> 0);
end;
