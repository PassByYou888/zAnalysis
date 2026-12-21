{ VP8L lossless decoder.

  The implementation follows the reference bitstream description:
    1. header (magic byte, canvas minus one, alpha flag, version)
    2. up to four transforms, each marked by a presence bit
    3. optional colour cache
    4. optional meta Huffman image and the Huffman codes themselves
    5. LZ77 coded pixel stream
    6. inverse transforms applied in reverse declaration order

  All buffers are ARGB words in memory order B,G,R,A, which is exactly the
  byte layout of TRColor, so no per pixel conversion is needed at the end. }

const
  kCodeLengthCodeOrder: array[0..18] of Integer = (
    17, 18, 0, 1, 2, 3, 4, 5, 16, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15);

  kCodeLengthExtraBits: array[0..2] of Integer = (2, 3, 7);
  kCodeLengthRepeatOffsets: array[0..2] of Integer = (3, 3, 11);

  { Distance plane code -> (yoffset << 4) | (8 - xoffset). }
  kCodeToPlane: array[0..119] of Byte = (
    24,   7,  23,  25,  40,   6,  39,  41,  22,  26,  38,  42,  56,   5,  55,  57,
    21,  27,  54,  58,  37,  43,  72,   4,  71,  73,  20,  28,  53,  59,  70,  74,
    36,  44,  88,  69,  75,  52,  60,   3,  87,  89,  19,  29,  86,  90,  35,  45,
    68,  76,  85,  91,  51,  61, 104,   2, 103, 105,  18,  30, 102, 106,  34,  46,
    84,  92,  67,  77, 101, 107,  50,  62, 120,   1, 119, 121,  83,  93,  17,  31,
   100, 108,  66,  78, 118, 122,  33,  47, 117, 123,  49,  63,  99, 109,  82,  94,
     0, 116, 124,  65,  79,  16,  32,  98, 110,  48, 115, 125,  81,  95,  64, 114,
   126,  97, 111,  80, 113, 127,  96, 112);

type
  TWebP_VP8L_Transform = record
    TransformType: Integer;
    Bits: Integer;
    DataXSize, DataYSize: Integer;
    Data: PWebPColor;
  end;

  { Delphi treats two anonymous 'array of Integer' declarations as distinct
    types, so the field and the local map must share one named type. }
  TWebP_VP8L_GroupMap = array of Integer;

  TWebP_VP8L_Decoder = class
  private
    FBr: TWebP_BitReader;
    FWidth, FHeight: Integer;
    FHasAlpha: Boolean;
    FTransforms: array[0..3] of TWebP_VP8L_Transform;
    FNumTransforms: Integer;
    FTransformsSeen: Cardinal;
    FColorCacheBits: Integer;
    FColorCache: PWebPColor;
    FColorCacheSize: Integer;
    FGroups: array of TWebP_HuffmanTrees;
    FGroupMap: TWebP_VP8L_GroupMap;
    FGroupMax: Integer;
    FHuffImage: PWebPColor;
    FHuffBits: Integer;
    FHuffXSize, FHuffYSize: Integer;
    FImage: PWebPColor;
    FError: string;
    procedure Reset;
    function SubSample(const size, bits: Integer): Integer;
    function ReadHuffmanCode(const AlphabetSize: Integer;
      out Huff: TWebP_Huffman): Boolean;
    function ReadHuffmanCodeLengths(const CodeLengthCodeLengths: PByte;
      const AlphabetSize: Integer; const Lengths: PByte): Boolean;
    function ReadHuffmanCodes(const XSize, YSize, ColorCacheBits: Integer;
      const AllowRecursion: Boolean): Boolean;
    function ReadTransform(var XSize: Integer; const YSize: Integer): Boolean;
    function DecodeImageStream(const XSize, YSize: Integer;
      const IsLevel0: Boolean; out Data: PWebPColor): Boolean;
    function DecodeImageData(const XSize, YSize: Integer;
      out Data: PWebPColor): Boolean;
    function ApplyInverseTransforms(const Src: PWebPColor;
      const CodedWidth: Integer; out Data: PWebPColor): Boolean;
    function ExpandColorMap(const NumColors, Bits: Integer;
      var Data: PWebPColor): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    function Decode(const Data: PByte; const Size: Integer): Boolean;
    { Decodes a bare image stream: everything after the 5 byte VP8L header.
      The ALPH chunk of a lossy file carries exactly such a stream, with the
      image size supplied out of band by the VP8 frame. }
    function Decode_Body(const Data: PByte; const Size, AWidth,
      AHeight: Integer): Boolean;
    property Error: string read FError;
    property Width: Integer read FWidth;
    property Height: Integer read FHeight;
    property HasAlpha: Boolean read FHasAlpha;
    { Ownership of Pixels is transferred to the caller. }
    property Pixels: PWebPColor read FImage write FImage;
  end;

constructor TWebP_VP8L_Decoder.Create;
begin
  inherited Create;
  Reset;
end;

destructor TWebP_VP8L_Decoder.Destroy;
begin
  Reset;
  inherited Destroy;
end;

procedure TWebP_VP8L_Decoder.Reset;
var
  i: Integer;
begin
  for i := 0 to High(FTransforms) do
    begin
      WebP_Release_Color(FTransforms[i].Data);
      FTransforms[i].TransformType := 0;
      FTransforms[i].Bits := 0;
      FTransforms[i].DataXSize := 0;
      FTransforms[i].DataYSize := 0;
    end;
  FNumTransforms := 0;
  FTransformsSeen := 0;
  FColorCacheBits := 0;
  WebP_Release_Color(FColorCache);
  FColorCacheSize := 0;
  SetLength(FGroups, 0);
  SetLength(FGroupMap, 0);
  FGroupMax := 0;
  WebP_Release_Color(FHuffImage);
  FHuffBits := 0;
  FHuffXSize := 0;
  FHuffYSize := 0;
  WebP_Release_Color(FImage);
end;

function TWebP_VP8L_Decoder.SubSample(const size, bits: Integer): Integer;
begin
  Result := (size + (1 shl bits) - 1) shr bits;
end;

{ Reads one Huffman code description, following the format exactly:
  either a "simple code" carrying one or two symbols, or a run length coded
  list of code lengths. }
function TWebP_VP8L_Decoder.ReadHuffmanCode(const AlphabetSize: Integer;
  out Huff: TWebP_Huffman): Boolean;
var
  lengths: PByte;
  code_length_code_lengths: array[0..VP8L_Num_Code_Length_Codes - 1] of Byte;
  i, num_codes, num_symbols, first_symbol_len_code, symbol: Integer;
begin
  Result := False;
  Huff.MaxLen := 0;
  Huff.Single := 0;
  lengths := WebP_Alloc(AlphabetSize);
  if lengths = nil then
    begin
      FError := 'Out of memory in ReadHuffmanCode';
      Exit;
    end;
  try
    FillChar(lengths^, AlphabetSize, 0);

    if WebP_BR_ReadBit(FBr) <> 0 then
      begin
        num_symbols := Integer(WebP_BR_ReadBits(FBr, 1)) + 1;
        first_symbol_len_code := WebP_BR_ReadBit(FBr);
        if first_symbol_len_code = 0 then
            symbol := Integer(WebP_BR_ReadBits(FBr, 1))
        else
            symbol := Integer(WebP_BR_ReadBits(FBr, 8));
        if symbol >= AlphabetSize then
          begin
            FError := 'Simple Huffman code symbol out of range';
            Exit;
          end;
        lengths[symbol] := 1;
        if num_symbols = 2 then
          begin
            symbol := Integer(WebP_BR_ReadBits(FBr, 8));
            if symbol >= AlphabetSize then
              begin
                FError := 'Simple Huffman code symbol out of range';
                Exit;
              end;
            lengths[symbol] := 1;
          end;
      end
    else
      begin
        FillChar(code_length_code_lengths, SizeOf(code_length_code_lengths), 0);
        num_codes := Integer(WebP_BR_ReadBits(FBr, 4)) + 4;
        for i := 0 to num_codes - 1 do
            code_length_code_lengths[kCodeLengthCodeOrder[i]] :=
              Byte(WebP_BR_ReadBits(FBr, 3));
        if not ReadHuffmanCodeLengths(PByte(@code_length_code_lengths),
          AlphabetSize, lengths) then
            Exit;
      end;

    if FBr.Eos then
      begin
        FError := 'Unexpected end of the lossless bitstream';
        Exit;
      end;

    if not WebP_Huff_Build(lengths, AlphabetSize, Huff, FError) then
        Exit;

    Result := True;
  finally
    WebP_Release_Byte(lengths);
  end;
end;

function TWebP_VP8L_Decoder.ReadHuffmanCodeLengths(
  const CodeLengthCodeLengths: PByte; const AlphabetSize: Integer;
  const Lengths: PByte): Boolean;
var
  code_len_huff: TWebP_Huffman;
  max_symbol, symbol, code_len, repeat_count, length_nbits, i: Integer;
  prev_code_len, value, slot, extra_bits, repeat_offset: Integer;
begin
  Result := False;
  if not WebP_Huff_Build(CodeLengthCodeLengths, VP8L_Num_Code_Length_Codes,
    code_len_huff, FError) then
      Exit;

  if WebP_BR_ReadBit(FBr) <> 0 then
    begin
      length_nbits := 2 + 2 * Integer(WebP_BR_ReadBits(FBr, 3));
      max_symbol := 2 + Integer(WebP_BR_ReadBits(FBr, length_nbits));
      if max_symbol > AlphabetSize then
        begin
          FError := 'Huffman length limit exceeds the alphabet';
          Exit;
        end;
    end
  else
      max_symbol := AlphabetSize;

  prev_code_len := 8;
  symbol := 0;
  while (symbol < AlphabetSize) and (max_symbol > 0) do
    begin
      Dec(max_symbol);
      code_len := WebP_Huff_Decode(FBr, code_len_huff);
      if FBr.Eos then
        begin
          FError := 'Unexpected end of Huffman code lengths';
          Exit;
        end;

      if code_len < 16 then
        begin
          Lengths[symbol] := Byte(code_len);
          Inc(symbol);
          if code_len <> 0 then
              prev_code_len := code_len;
        end
      else
        begin
          slot := code_len - 16;
          if slot > 2 then
            begin
              FError := 'Invalid code length repeat symbol';
              Exit;
            end;
          extra_bits := kCodeLengthExtraBits[slot];
          repeat_offset := kCodeLengthRepeatOffsets[slot];
          repeat_count := Integer(WebP_BR_ReadBits(FBr, extra_bits)) + repeat_offset;
          if symbol + repeat_count > AlphabetSize then
            begin
              FError := 'Code length repeat overruns the alphabet';
              Exit;
            end;
          if slot = 0 then
              value := prev_code_len
          else
              value := 0;
          for i := 0 to repeat_count - 1 do
            begin
              Lengths[symbol] := Byte(value);
              Inc(symbol);
            end;
        end;
    end;

  Result := True;
end;

function TWebP_VP8L_Decoder.ReadHuffmanCodes(const XSize, YSize,
  ColorCacheBits: Integer; const AllowRecursion: Boolean): Boolean;
var
  max_groups, i, j, grammar, alphabet_size, group, precision, hx, hy: Integer;
  huff_image: PWebPColor;
  map: TWebP_VP8L_GroupMap;
  temp_tree: TWebP_Huffman;
  used: Boolean;
  target: Integer;
begin
  Result := False;
  huff_image := nil;
  max_groups := 1;
  FHuffBits := 0;
  FHuffXSize := 0;
  FHuffYSize := 0;

  if AllowRecursion and (WebP_BR_ReadBit(FBr) <> 0) then
    begin
      precision := Integer(WebP_BR_ReadBits(FBr, 3)) + 2;
      hx := SubSample(XSize, precision);
      hy := SubSample(YSize, precision);
      if not DecodeImageStream(hx, hy, False, huff_image) then
          Exit;
      for i := 0 to hx * hy - 1 do
        begin
          group := (LongWord(huff_image[i]) shr 8) and $ffff;
          huff_image[i] := TRColor(group);
          if group + 1 > max_groups then
              max_groups := group + 1;
        end;
      FHuffBits := precision;
      FHuffXSize := hx;
      FHuffYSize := hy;
      FHuffImage := huff_image;
      huff_image := nil;   { ownership transferred }
    end;

  if FBr.Eos then
    begin
      FError := 'Unexpected end after the meta Huffman image';
      Exit;
    end;

  if (max_groups > 1000) or (max_groups > XSize * YSize) then
    begin
      { Compact the group ids into [0, num_groups) like the reference does. }
      SetLength(map, max_groups);
      for i := 0 to max_groups - 1 do
          map[i] := -1;
      group := 0;
      if FHuffImage <> nil then
        for i := 0 to FHuffXSize * FHuffYSize - 1 do
          begin
            target := Integer(FHuffImage[i]);
            if map[target] < 0 then
              begin
                map[target] := group;
                Inc(group);
              end;
            FHuffImage[i] := TRColor(map[target]);
          end;
      SetLength(FGroups, group);
      FGroupMax := max_groups;
      FGroupMap := map;
    end
  else
    begin
      SetLength(map, max_groups);
      for i := 0 to max_groups - 1 do
          map[i] := i;
      SetLength(FGroups, max_groups);
      FGroupMax := max_groups;
      FGroupMap := map;
    end;

  for i := 0 to FGroupMax - 1 do
    begin
      used := FGroupMap[i] >= 0;
      for j := 0 to Huff_Count - 1 do
        begin
          grammar := j;
          alphabet_size := VP8L_Num_Literal_Codes + VP8L_Num_Length_Codes;
          case grammar of
            Huff_Red, Huff_Blue, Huff_Alpha: alphabet_size := 256;
            Huff_Dist: alphabet_size := VP8L_Num_Distance_Codes;
          end;
          if (grammar = Huff_Green) and (ColorCacheBits > 0) then
              Inc(alphabet_size, 1 shl ColorCacheBits);

          if used then
            begin
              if not ReadHuffmanCode(alphabet_size, FGroups[FGroupMap[i]][j]) then
                begin
                  FError := Format('%s (tree %d, alphabet %d)', [FError, j,
                    alphabet_size]);
                  Exit;
                end;
            end
          else
            begin
              { Unused group: the codes are part of the stream and must be
                consumed, but they are not needed for decoding. }
              if not ReadHuffmanCode(alphabet_size, temp_tree) then
                  Exit;
            end;
        end;
    end;

  Result := True;
end;

function TWebP_VP8L_Decoder.ExpandColorMap(const NumColors, Bits: Integer;
  var Data: PWebPColor): Boolean;
var
  final_count, i: Integer;
  new_map: PWebPColor;
  src, dst: PByte;
begin
  Result := False;
  final_count := 1 shl (8 - Bits);
  new_map := WebP_Alloc(final_count * SizeOf(TRColor));
  if new_map = nil then
    begin
      FError := 'Out of memory in ExpandColorMap';
      Exit;
    end;

  new_map[0] := Data[0];
  src := PByte(Data);
  dst := PByte(new_map);
  i := 4;
  while i < 4 * NumColors do
    begin
      dst[i] := Byte(src[i] + dst[i - 4]);
      Inc(i);
    end;
  while i < 4 * final_count do
    begin
      dst[i] := 0;   { the reference fills the unused tail with opaque black }
      Inc(i);
    end;

  WebP_Release_Color(Data);
  Data := new_map;
  Result := True;
end;

function TWebP_VP8L_Decoder.ReadTransform(var XSize: Integer;
  const YSize: Integer): Boolean;
var
  transform_type, bits, num_colors: Integer;
  sub_w, sub_h: Integer;
  tdata: PWebPColor;
begin
  Result := False;
  transform_type := Integer(WebP_BR_ReadBits(FBr, 2));
  if (FTransformsSeen and (Cardinal(1) shl Cardinal(transform_type))) <> 0 then
    begin
      FError := 'Duplicate lossless transform';
      Exit;
    end;
  FTransformsSeen := FTransformsSeen or (Cardinal(1) shl Cardinal(transform_type));

  FTransforms[FNumTransforms].TransformType := transform_type;
  FTransforms[FNumTransforms].Data := nil;
  FTransforms[FNumTransforms].DataXSize := 0;
  FTransforms[FNumTransforms].DataYSize := 0;
  FTransforms[FNumTransforms].Bits := 0;

  tdata := nil;
  case transform_type of
    VP8L_Predictor_Transform, VP8L_Cross_Color_Transform:
      begin
        bits := Integer(WebP_BR_ReadBits(FBr, 3)) + 2;
        sub_w := SubSample(XSize, bits);
        sub_h := SubSample(YSize, bits);
        if not DecodeImageStream(sub_w, sub_h, False, tdata) then
            Exit;
        FTransforms[FNumTransforms].Bits := bits;
        FTransforms[FNumTransforms].DataXSize := sub_w;
        FTransforms[FNumTransforms].DataYSize := sub_h;
        FTransforms[FNumTransforms].Data := tdata;
      end;
    VP8L_Subtract_Green_Transform:
      begin
        { No payload. }
      end;
    VP8L_Color_Indexing_Transform:
      begin
        num_colors := Integer(WebP_BR_ReadBits(FBr, 8)) + 1;
        if num_colors > 16 then
            bits := 0
        else if num_colors > 4 then
            bits := 1
        else if num_colors > 2 then
            bits := 2
        else
            bits := 3;
        XSize := SubSample(XSize, bits);
        if not DecodeImageStream(num_colors, 1, False, tdata) then
            Exit;
        if not ExpandColorMap(num_colors, bits, tdata) then
          begin
            WebP_Release_Color(tdata);
            Exit;
          end;
        FTransforms[FNumTransforms].Bits := bits;
        FTransforms[FNumTransforms].DataXSize := num_colors;
        FTransforms[FNumTransforms].DataYSize := 1;
        FTransforms[FNumTransforms].Data := tdata;
      end
  else
    begin
      FError := 'Invalid lossless transform type';
      Exit;
    end;
  end;

  Inc(FNumTransforms);
  Result := True;
end;

{ ---------------------------------------------------------------------------
  ARGB helpers used by the inverse transforms. Every operation is byte wise.
  --------------------------------------------------------------------------- }

function WebP_AddPixels(const a, b: LongWord): LongWord;
begin
  Result := (((a and $ff00ff00) + (b and $ff00ff00)) and $ff00ff00) or
            (((a and $00ff00ff) + (b and $00ff00ff)) and $00ff00ff);
end;

function WebP_Average2(const a, b: LongWord): LongWord;
begin
  Result := ((((a xor b) and $fefefefe) shr 1) + (a and b));
end;

function WebP_Average3(const a, b, c: LongWord): LongWord;
begin
  Result := WebP_Average2(WebP_Average2(a, c), b);
end;

function WebP_Average4(const a, b, c, d: LongWord): LongWord;
begin
  Result := WebP_Average2(WebP_Average2(a, b), WebP_Average2(c, d));
end;

function WebP_ClipByte(const v: Integer): Integer;
begin
  { Mirrors libwebp's Clip255: negative wraps to 0, large values to 255. }
  if Cardinal(v) < 256 then
      Result := v
  else
      Result := Integer(Cardinal(not LongWord(v)) shr 24);
end;

function WebP_AddSubtractFull(const a, b, c: Integer): Integer;
begin
  Result := WebP_ClipByte(a + b - c);
end;

function WebP_Sar32(const v: Integer; const n: Integer): Integer;
begin
  { Arithmetic shift right with floor semantics, like C's >> on a signed int
    (Pascal's div truncates towards zero, which is not equivalent here). }
  if v >= 0 then
      Result := v shr n
  else
      Result := not ((not v) shr n);
end;

function WebP_ClampedAddSubtractFull(const c0, c1, c2: LongWord): LongWord;
var
  a, r, g, b: Integer;
begin
  a := WebP_AddSubtractFull(Integer(c0 shr 24), Integer(c1 shr 24), Integer(c2 shr 24));
  r := WebP_AddSubtractFull(Integer((c0 shr 16) and $ff), Integer((c1 shr 16) and $ff),
    Integer((c2 shr 16) and $ff));
  g := WebP_AddSubtractFull(Integer((c0 shr 8) and $ff), Integer((c1 shr 8) and $ff),
    Integer((c2 shr 8) and $ff));
  b := WebP_AddSubtractFull(Integer(c0 and $ff), Integer(c1 and $ff), Integer(c2 and $ff));
  Result := (LongWord(a) shl 24) or (LongWord(r) shl 16) or (LongWord(g) shl 8) or LongWord(b);
end;

function WebP_AddSubtractHalf(const a, b: Integer): Integer;
begin
  Result := WebP_ClipByte(a + (a - b) div 2);
end;

function WebP_ClampedAddSubtractHalf(const c0, c1, c2: LongWord): LongWord;
var
  ave: LongWord;
  a, r, g, b: Integer;
begin
  ave := WebP_Average2(c0, c1);
  a := WebP_AddSubtractHalf(Integer(ave shr 24), Integer(c2 shr 24));
  r := WebP_AddSubtractHalf(Integer((ave shr 16) and $ff), Integer((c2 shr 16) and $ff));
  g := WebP_AddSubtractHalf(Integer((ave shr 8) and $ff), Integer((c2 shr 8) and $ff));
  b := WebP_AddSubtractHalf(Integer(ave and $ff), Integer(c2 and $ff));
  Result := (LongWord(a) shl 24) or (LongWord(r) shl 16) or (LongWord(g) shl 8) or LongWord(b);
end;

function WebP_Sub3(const a, b, c: Integer): Integer;
var
  pb, pa: Integer;
begin
  pb := b - c;
  pa := a - c;
  if pb < 0 then pb := -pb;
  if pa < 0 then pa := -pa;
  Result := pb - pa;
end;

function WebP_SelectPixel(const a, b, c: LongWord): LongWord;
var
  pa_minus_pb: Integer;
begin
  pa_minus_pb := WebP_Sub3(Integer(a shr 24), Integer(b shr 24), Integer(c shr 24)) +
                 WebP_Sub3(Integer((a shr 16) and $ff), Integer((b shr 16) and $ff), Integer((c shr 16) and $ff)) +
                 WebP_Sub3(Integer((a shr 8) and $ff), Integer((b shr 8) and $ff), Integer((c shr 8) and $ff)) +
                 WebP_Sub3(Integer(a and $ff), Integer(b and $ff), Integer(c and $ff));
  if pa_minus_pb <= 0 then
      Result := a
  else
      Result := b;
end;

function WebP_Predictor_Pixel(const Mode: Integer; const Left, Top, TopLeft,
  TopRight: LongWord): LongWord;
begin
  case Mode of
    0: Result := $ff000000;
    1: Result := Left;
    2: Result := Top;
    3: Result := TopRight;
    4: Result := TopLeft;
    5: Result := WebP_Average3(Left, Top, TopRight);
    6: Result := WebP_Average2(Left, TopLeft);
    7: Result := WebP_Average2(Left, Top);
    8: Result := WebP_Average2(TopLeft, Top);
    9: Result := WebP_Average2(Top, TopRight);
    10: Result := WebP_Average4(Left, TopLeft, Top, TopRight);
    11: Result := WebP_SelectPixel(Top, Left, TopLeft);
    12: Result := WebP_ClampedAddSubtractFull(Left, Top, TopLeft);
  else
    Result := WebP_ClampedAddSubtractHalf(Left, Top, TopLeft);
  end;
end;

procedure WebP_Predictor_Inverse(const t: TWebP_VP8L_Transform;
  const InBuf, OutBuf: PWebPColor; const W, H: Integer);
var
  x, y, tile_size, mask, tiles_per_row, x_end, mode: Integer;
  pred_row: PWebPColor;
  base: Integer;
begin
  { First row: pixel 0 follows mode 0 (black), the rest follows mode 1 (left). }
  OutBuf[0] := WebP_AddPixels(LongWord(InBuf[0]), $ff000000);
  for x := 1 to W - 1 do
      OutBuf[x] := WebP_AddPixels(LongWord(InBuf[x]), LongWord(OutBuf[x - 1]));

  tile_size := 1 shl t.Bits;
  mask := tile_size - 1;
  tiles_per_row := (W + tile_size - 1) shr t.Bits;

  for y := 1 to H - 1 do
    begin
      pred_row := t.Data + (y shr t.Bits) * tiles_per_row;
      base := y * W;
      { First pixel of the row follows mode 2 (top). }
      OutBuf[base] := WebP_AddPixels(LongWord(InBuf[base]), LongWord(OutBuf[base - W]));
      x := 1;
      while x < W do
        begin
          mode := Integer((LongWord(pred_row[x shr t.Bits]) shr 8) and $f);
          x_end := (x and not mask) + tile_size;
          if x_end > W then
              x_end := W;
          while x < x_end do
            begin
              OutBuf[base + x] := WebP_AddPixels(LongWord(InBuf[base + x]),
                WebP_Predictor_Pixel(mode, LongWord(OutBuf[base + x - 1]),
                  LongWord(OutBuf[base - W + x]), LongWord(OutBuf[base - W + x - 1]),
                  LongWord(OutBuf[base - W + x + 1])));
              Inc(x);
            end;
        end;
    end;
end;

procedure WebP_SubtractGreen_Inverse(const InBuf, OutBuf: PWebPColor;
  const Count: Integer);
var
  i: Integer;
  argb, green, red_blue: LongWord;
begin
  for i := 0 to Count - 1 do
    begin
      argb := LongWord(InBuf[i]);
      green := (argb shr 8) and $ff;
      red_blue := (argb and $00ff00ff) + ((green shl 16) or green);
      OutBuf[i] := TRColor((argb and $ff00ff00) or (red_blue and $00ff00ff));
    end;
end;

procedure WebP_CrossColor_Inverse(const t: TWebP_VP8L_Transform;
  const InBuf, OutBuf: PWebPColor; const W, H: Integer);
var
  x, y, tile_size, mask, tiles_per_row, x_end: Integer;
  pred_row: PWebPColor;
  code: LongWord;
  green_to_red, green_to_blue, red_to_blue: Integer;
  pixel, new_red, new_blue, green: Integer;
begin
  tile_size := 1 shl t.Bits;
  mask := tile_size - 1;
  tiles_per_row := (W + tile_size - 1) shr t.Bits;

  for y := 0 to H - 1 do
    begin
      pred_row := t.Data + (y shr t.Bits) * tiles_per_row;
      x := 0;
      while x < W do
        begin
          code := LongWord(pred_row[x shr t.Bits]);
          { The multipliers are stored as signed bytes. }
          green_to_red := Integer(ShortInt(Byte(code and $ff)));
          green_to_blue := Integer(ShortInt(Byte((code shr 8) and $ff)));
          red_to_blue := Integer(ShortInt(Byte((code shr 16) and $ff)));

          x_end := (x and not mask) + tile_size;
          if x_end > W then
              x_end := W;
          while x < x_end do
            begin
              pixel := Integer(LongWord(InBuf[y * W + x]));
              green := Integer(ShortInt(Byte((pixel shr 8) and $ff)));
              new_red := ((pixel shr 16) and $ff) + WebP_Sar32(green_to_red * green, 5);
              new_red := new_red and $ff;
              new_blue := (pixel and $ff) + WebP_Sar32(green_to_blue * green, 5);
              new_blue := new_blue + WebP_Sar32(red_to_blue * Integer(ShortInt(Byte(new_red))), 5);
              new_blue := new_blue and $ff;
              OutBuf[y * W + x] := TRColor((LongWord(pixel) and $ff00ff00) or
                (LongWord(new_red) shl 16) or LongWord(new_blue));
              Inc(x);
            end;
        end;
    end;
end;

procedure WebP_ColorIndex_Inverse(const t: TWebP_VP8L_Transform;
  const InBuf, OutBuf: PWebPColor; const W, H: Integer);
var
  x, y, bits_per_pixel, pixels_per_byte, count_mask, bit_mask, index: Integer;
  { The byte currently being unpacked: "packed" itself is a reserved word. }
  packed_bits: LongWord;
  src: PWebPColor;
  color_map: PWebPColor;
begin
  bits_per_pixel := 8 shr t.Bits;
  pixels_per_byte := 1 shl t.Bits;
  count_mask := pixels_per_byte - 1;
  bit_mask := (1 shl bits_per_pixel) - 1;
  color_map := t.Data;
  { Every row starts at x = 0, which always refills the byte below; the
    initialiser only makes that obvious to the compiler. }
  packed_bits := 0;

  src := InBuf;
  for y := 0 to H - 1 do
    for x := 0 to W - 1 do
      begin
        if (x and count_mask) = 0 then
          begin
            packed_bits := (LongWord(src^) shr 8) and $ff;
            Inc(src);
          end;
        index := Integer(packed_bits and LongWord(bit_mask));
        OutBuf[y * W + x] := color_map[index];
        packed_bits := packed_bits shr bits_per_pixel;
      end;
end;

function WebP_Prefix_Value(var br: TWebP_BitReader; const Symbol: Integer): Integer;
var
  extra_bits: Integer;
begin
  if Symbol < 4 then
      Result := Symbol + 1
  else
    begin
      extra_bits := (Symbol - 2) shr 1;
      Result := ((2 + (Symbol and 1)) shl extra_bits) +
        Integer(WebP_BR_ReadBits(br, extra_bits)) + 1;
    end;
end;

function WebP_PlaneCode_To_Distance(const XSize, PlaneCode: Integer): Integer;
var
  dist_code, yoffset, xoffset, dist: Integer;
begin
  if PlaneCode > 120 then
      Result := PlaneCode - 120
  else
    begin
      if (PlaneCode < 1) or (PlaneCode > 120) then
        begin
          Result := 0;
          Exit;
        end;
      dist_code := kCodeToPlane[PlaneCode - 1];
      yoffset := dist_code shr 4;
      xoffset := 8 - (dist_code and $f);
      dist := yoffset * XSize + xoffset;
      if dist >= 1 then
          Result := dist
      else
          Result := 1;
    end;
end;

function WebP_ColorCache_Hash(const Pixel: LongWord; const Bits: Integer): Integer;
var
  h: LongWord;
begin
  h := LongWord((UInt64(Pixel) * UInt64($1e35a7bd)) and $ffffffff);
  Result := Integer(h shr (32 - Bits));
end;

function TWebP_VP8L_Decoder.DecodeImageData(const XSize, YSize: Integer;
  out Data: PWebPColor): Boolean;
var
  total, pos, x, y, group, code, i: Integer;
  length_symbol, length, dist_symbol, dist_code, dist, key, index: Integer;
  pixel, green, red, blue, alpha: LongWord;
  trees: ^TWebP_HuffmanTrees;
begin
  Result := False;
  Data := nil;
  total := XSize * YSize;
  Data := WebP_Alloc(total * SizeOf(TRColor));
  if Data = nil then
    begin
      FError := 'Out of memory while allocating the lossless image';
      Exit;
    end;

  pos := 0;
  x := 0;
  y := 0;
  while pos < total do
    begin
      group := 0;
      if FGroupMax > 1 then
        begin
          index := (y shr FHuffBits) * FHuffXSize + (x shr FHuffBits);
          if (index < 0) or (index >= FHuffXSize * FHuffYSize) then
            begin
              FError := 'Meta Huffman index out of range';
              Exit;
            end;
          group := FGroupMap[Integer(FHuffImage[index])];
        end;
      trees := @FGroups[group];

      code := WebP_Huff_Decode(FBr, trees^[Huff_Green]);
      if FBr.Eos then
        begin
          FError := 'Unexpected end of the lossless pixel stream';
          Exit;
        end;

      if code < VP8L_Num_Literal_Codes then
        begin
          green := LongWord(code);
          red := LongWord(WebP_Huff_Decode(FBr, trees^[Huff_Red]));
          blue := LongWord(WebP_Huff_Decode(FBr, trees^[Huff_Blue]));
          alpha := LongWord(WebP_Huff_Decode(FBr, trees^[Huff_Alpha]));
          if FBr.Eos then
            begin
              FError := 'Unexpected end while reading a literal';
              Exit;
            end;
          pixel := (alpha shl 24) or (red shl 16) or (green shl 8) or blue;
          Data[pos] := TRColor(pixel);
          if FColorCacheSize > 0 then
              FColorCache[WebP_ColorCache_Hash(pixel, FColorCacheBits)] := TRColor(pixel);
          Inc(pos);
          Inc(x);
          if x >= XSize then
            begin
              x := 0;
              Inc(y);
            end;
        end
      else if code < VP8L_Num_Literal_Codes + VP8L_Num_Length_Codes then
        begin
          length_symbol := code - VP8L_Num_Literal_Codes;
          length := WebP_Prefix_Value(FBr, length_symbol);
          dist_symbol := WebP_Huff_Decode(FBr, trees^[Huff_Dist]);
          if FBr.Eos then
            begin
              FError := 'Unexpected end while reading a back reference';
              Exit;
            end;
          dist_code := WebP_Prefix_Value(FBr, dist_symbol);
          dist := WebP_PlaneCode_To_Distance(XSize, dist_code);
          if (dist <= 0) or (pos < dist) or (total - pos < length) then
            begin
              FError := Format('Invalid back reference (pos=%d dist=%d len=%d)',
                [pos, dist, length]);
              Exit;
            end;
          if FColorCacheSize > 0 then
            for i := 0 to length - 1 do
              begin
                pixel := LongWord(Data[pos - dist]);
                Data[pos] := TRColor(pixel);
                FColorCache[WebP_ColorCache_Hash(pixel, FColorCacheBits)] := TRColor(pixel);
                Inc(pos);
              end
          else
            for i := 0 to length - 1 do
              begin
                Data[pos] := Data[pos - dist];
                Inc(pos);
              end;
          x := pos mod XSize;
          y := pos div XSize;
        end
      else
        begin
          key := code - (VP8L_Num_Literal_Codes + VP8L_Num_Length_Codes);
          if (FColorCacheSize <= 0) or (key >= FColorCacheSize) then
            begin
              FError := 'Invalid colour cache reference';
              Exit;
            end;
          Data[pos] := FColorCache[key];
          Inc(pos);
          Inc(x);
          if x >= XSize then
            begin
              x := 0;
              Inc(y);
            end;
        end;
    end;

  Result := True;
end;

function TWebP_VP8L_Decoder.ApplyInverseTransforms(const Src: PWebPColor;
  const CodedWidth: Integer; out Data: PWebPColor): Boolean;
var
  i: Integer;
  in_buf, out_buf: PWebPColor;
  t: TWebP_VP8L_Transform;
begin
  Result := False;
  in_buf := Src;
  for i := FNumTransforms - 1 downto 0 do
    begin
      t := FTransforms[i];
      out_buf := WebP_Alloc(FWidth * FHeight * SizeOf(TRColor));
      if out_buf = nil then
        begin
          if in_buf <> Src then
              WebP_Release_Color(in_buf);
          FError := 'Out of memory while applying lossless transforms';
          Exit;
        end;

      case t.TransformType of
        VP8L_Predictor_Transform:
          WebP_Predictor_Inverse(t, in_buf, out_buf, FWidth, FHeight);
        VP8L_Cross_Color_Transform:
          WebP_CrossColor_Inverse(t, in_buf, out_buf, FWidth, FHeight);
        VP8L_Subtract_Green_Transform:
          WebP_SubtractGreen_Inverse(in_buf, out_buf, FWidth * FHeight);
        VP8L_Color_Indexing_Transform:
          WebP_ColorIndex_Inverse(t, in_buf, out_buf, FWidth, FHeight);
      else
        begin
          WebP_Release_Color(out_buf);
          if in_buf <> Src then
              WebP_Release_Color(in_buf);
          FError := 'Unknown lossless transform';
          Exit;
        end;
      end;

      if in_buf <> Src then
          WebP_Release_Color(in_buf);
      in_buf := out_buf;
    end;

  if in_buf = Src then
    begin
      { Identity pipeline: hand out a copy so that the caller always owns
        a single, uniformly allocated buffer. }
      out_buf := WebP_Alloc(FWidth * FHeight * SizeOf(TRColor));
      if out_buf = nil then
        begin
          FError := 'Out of memory while copying the lossless image';
          Exit;
        end;
      Move(Src^, out_buf^, FWidth * FHeight * SizeOf(TRColor));
      in_buf := out_buf;
    end;

  Data := in_buf;
  Result := True;
end;

function TWebP_VP8L_Decoder.DecodeImageStream(const XSize, YSize: Integer;
  const IsLevel0: Boolean; out Data: PWebPColor): Boolean;
var
  transform_xsize, cache_bits, i: Integer;
  coded: PWebPColor;
  cache_bits_read: Integer;
begin
  Result := False;
  Data := nil;
  FError := '';

  if (XSize <= 0) or (YSize <= 0) or (XSize > WebP_Max_Canvas) or
     (YSize > WebP_Max_Canvas) then
    begin
      FError := Format('Invalid lossless image size %dx%d', [XSize, YSize]);
      Exit;
    end;

  transform_xsize := XSize;
  if IsLevel0 then
    begin
      FNumTransforms := 0;
      FTransformsSeen := 0;
      while WebP_BR_ReadBit(FBr) <> 0 do
        begin
          if FNumTransforms >= 4 then
            begin
              FError := 'Too many lossless transforms';
              Exit;
            end;
          if not ReadTransform(transform_xsize, YSize) then
              Exit;
          if FBr.Eos then
            begin
              FError := 'Unexpected end while reading transforms';
              Exit;
            end;
        end;
    end;

  { Colour cache. }
  cache_bits := 0;
  if WebP_BR_ReadBit(FBr) <> 0 then
    begin
      cache_bits_read := Integer(WebP_BR_ReadBits(FBr, 4));
      if (cache_bits_read < 1) or (cache_bits_read > VP8L_Max_Cache_Bits) then
        begin
          FError := Format('Invalid colour cache size %d', [cache_bits_read]);
          Exit;
        end;
      cache_bits := cache_bits_read;
    end;
  FColorCacheBits := cache_bits;
  FColorCacheSize := 0;
  if cache_bits > 0 then
    begin
      FColorCacheSize := 1 shl cache_bits;
      FColorCache := WebP_Alloc(FColorCacheSize * SizeOf(TRColor));
      if FColorCache = nil then
        begin
          FColorCacheSize := 0;
          FError := 'Out of memory while allocating the colour cache';
          Exit;
        end;
    end;

  if not ReadHuffmanCodes(transform_xsize, YSize, cache_bits, IsLevel0) then
      Exit;

  if not DecodeImageData(transform_xsize, YSize, coded) then
      Exit;

  { The cache belongs to this stream only. }
  WebP_Release_Color(FColorCache);
  FColorCacheSize := 0;

  if IsLevel0 then
    begin
      Result := ApplyInverseTransforms(coded, transform_xsize, Data);
      WebP_Release_Color(coded);
      if not Result then
          Data := nil;
    end
  else
    begin
      Data := coded;
      Result := True;
    end;

  if Result and FBr.Eos then
    begin
      WebP_Release_Color(Data);
      Data := nil;
      FError := 'Truncated lossless bitstream';
      Result := False;
    end;
end;

function TWebP_VP8L_Decoder.Decode(const Data: PByte; const Size: Integer): Boolean;
var
  bits_w, bits_h, alpha_flag, version: Integer;
begin
  Result := False;
  Reset;
  FError := '';

  if (Data = nil) or (Size < VP8L_Header_Size) then
    begin
      FError := 'Lossless chunk too small';
      Exit;
    end;

  WebP_BR_Init(FBr, Data, Size);
  if WebP_BR_ReadBits(FBr, 8) <> VP8L_Magic_Byte then
    begin
      FError := 'Bad VP8L signature byte';
      Exit;
    end;
  bits_w := Integer(WebP_BR_ReadBits(FBr, VP8L_Image_Size_Bits));
  bits_h := Integer(WebP_BR_ReadBits(FBr, VP8L_Image_Size_Bits));
  alpha_flag := WebP_BR_ReadBit(FBr);
  version := Integer(WebP_BR_ReadBits(FBr, VP8L_Version_Bits));
  if version <> 0 then
    begin
      FError := Format('Unsupported VP8L version %d', [version]);
      Exit;
    end;
  FWidth := bits_w + 1;
  FHeight := bits_h + 1;
  FHasAlpha := alpha_flag <> 0;

  if not DecodeImageStream(FWidth, FHeight, True, FImage) then
      Exit;

  Result := True;
end;

function TWebP_VP8L_Decoder.Decode_Body(const Data: PByte; const Size,
  AWidth, AHeight: Integer): Boolean;
begin
  Result := False;
  Reset;
  FError := '';

  if (Data = nil) or (Size <= 0) or (AWidth <= 0) or (AHeight <= 0) then
    begin
      FError := 'Lossless image stream is empty';
      Exit;
    end;

  WebP_BR_Init(FBr, Data, Size);
  FWidth := AWidth;
  FHeight := AHeight;
  FHasAlpha := False;

  if not DecodeImageStream(FWidth, FHeight, True, FImage) then
      Exit;
  Result := True;
end;

{ Public entry point: decodes a complete 'VP8L' chunk payload.
  The parameter is called Img, not Image: "Image" is a reserved word in FPC's
  default (Turbo) mode and keeping the name would break any project that
  compiles this unit without an explicit mode directive. }
function WebP_Decode_VP8L(const Data: PByte; const Size: Integer;
  out Img: TWebP_Image; out ErrorMessage: string): Boolean;
var
  dec: TWebP_VP8L_Decoder;
  pixels: PWebPColor;
begin
  Result := False;
  ErrorMessage := '';
  Img.Width := 0;
  Img.Height := 0;
  Img.HasAlpha := False;
  Img.Pixels := nil;

  dec := TWebP_VP8L_Decoder.Create;
  try
    if not dec.Decode(Data, Size) then
      begin
        ErrorMessage := 'VP8L: ' + dec.Error;
        Exit;
      end;
    pixels := dec.Pixels;
    dec.Pixels := nil;   { take ownership }
    Img.Width := dec.Width;
    Img.Height := dec.Height;
    Img.HasAlpha := dec.HasAlpha;
    Img.Pixels := pixels;
    Result := True;
  finally
    dec.Free;
  end;
end;
