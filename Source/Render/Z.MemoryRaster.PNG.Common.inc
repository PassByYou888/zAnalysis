{ Common types and byte level helpers shared by every PNG include file. }

type
  EPngError = class(Exception);

  /// <summary>Colour models defined by the PNG specification.</summary>
  /// <remarks>
  /// The numeric values are the ones stored in IHDR, which is why they are
  /// assigned explicitly: the specification skips 1 and 5, and a plain
  /// enumeration would silently shift every colour type.
  /// </remarks>
  TPNG_ColorType = (
    ctGrayscale = 0,
    ctTrueColor = 2,
    ctIndexedColor = 3,
    ctGrayscaleAlpha = 4,
    ctTrueColorAlpha = 6
    );

  /// <summary>Interlace method stored in IHDR.</summary>
  TPNG_Interlace = (imNone, imAdam7);

  /// <summary>Four ASCII bytes of a chunk name, stored big endian.</summary>
  TPNG_ChunkID = Cardinal;

  TPNG_RGB = packed record
    R, G, B: Byte;
  end;

  /// <summary>Decoded PLTE plus the alpha values carried by tRNS.</summary>
  /// <remarks>
  /// All 256 slots exist regardless of Count so that an out of range palette
  /// index coming from a malformed file can never read outside the record.
  /// Slots past Count stay black and opaque.
  /// </remarks>
  TPNG_Palette = record
    Count: Integer;
    RGB: array [0 .. 255] of TPNG_RGB;
    Alpha: array [0 .. 255] of Byte;
  end;

  /// <summary>How the tRNS chunk keys a transparent colour.</summary>
  TPNG_TransparencyKind = (tkNone, tkGrayKey, tkRGBKey, tkPalette);

  TPNG_Transparency = record
    Kind: TPNG_TransparencyKind;
    /// <summary>Sample value equal to this becomes transparent (grey images).</summary>
    GrayKey: Word;
    /// <summary>Sample values equal to this triple become transparent (RGB images).</summary>
    RedKey, GreenKey, BlueKey: Word;
  end;

  /// <summary>The five IHDR fields that drive every later decision.</summary>
  TPNG_Header = record
    Width, Height: Integer;
    BitDepth: Byte;
    ColorType: TPNG_ColorType;
    Interlace: TPNG_Interlace;
  end;

const
  PNG_Signature: array [0 .. 7] of Byte = ($89, $50, $4E, $47, $0D, $0A, $1A, $0A);

  /// <summary>Chunk identifiers, each is the four name bytes read big endian.</summary>
  PNG_ID_IHDR = $49484452; // 'IHDR'
  PNG_ID_PLTE = $504C5445; // 'PLTE'
  PNG_ID_IDAT = $49444154; // 'IDAT'
  PNG_ID_IEND = $49454E44; // 'IEND'
  PNG_ID_tRNS = $74524E53; // 'tRNS'
  PNG_ID_gAMA = $67414D41; // 'gAMA'
  PNG_ID_cHRM = $6348524D; // 'cHRM'
  PNG_ID_sRGB = $73524742; // 'sRGB'
  PNG_ID_iCCP = $69434350; // 'iCCP'
  PNG_ID_sBIT = $73424954; // 'sBIT'
  PNG_ID_bKGD = $624B4744; // 'bKGD'
  PNG_ID_hIST = $68495354; // 'hIST'
  PNG_ID_pHYs = $70485973; // 'pHYs'
  PNG_ID_sPLT = $73504C54; // 'sPLT'
  PNG_ID_tIME = $74494D45; // 'tIME'
  PNG_ID_iTXt = $69545874; // 'iTXt'
  PNG_ID_tEXt = $74455874; // 'tEXt'
  PNG_ID_zTXt = $7A545874; // 'zTXt'
  PNG_ID_oFFs = $6F464673; // 'oFFs'
  PNG_ID_pCAL = $7043414C; // 'pCAL'
  PNG_ID_sCAL = $7343414C; // 'sCAL'

  /// <summary>Adam7 pass geometry: start column/row and step per pass.</summary>
  PNG_Adam7_XStart: array [0 .. 6] of Byte = (0, 4, 0, 2, 0, 1, 0);
  PNG_Adam7_YStart: array [0 .. 6] of Byte = (0, 0, 4, 0, 2, 0, 1);
  PNG_Adam7_XStep: array [0 .. 6] of Byte = (8, 8, 4, 4, 2, 2, 1);
  PNG_Adam7_YStep: array [0 .. 6] of Byte = (8, 8, 8, 4, 4, 2, 2);

var
  /// <summary>|signed value| of every byte, i.e. Min(b, 256 - b).</summary>
  /// <remarks>
  /// The PNG filter cost heuristics work on signed byte differences, so the
  /// table is shared by the encoder's filter selector.
  /// </remarks>
  PNG_Abs_Table: array [0 .. 255] of Byte;

/// <summary>Number of samples per pixel for a colour type.</summary>
function PNG_Header_Channels(const H: TPNG_Header): Integer; inline;
begin
  case H.ColorType of
    ctGrayscale, ctIndexedColor: Result := 1;
    ctGrayscaleAlpha: Result := 2;
    ctTrueColor: Result := 3;
    ctTrueColorAlpha: Result := 4;
  else
    Result := 0;
  end;
end;

/// <summary>Bits per pixel, the unit used by the scanline size formula.</summary>
function PNG_Header_BitsPerPixel(const H: TPNG_Header): Integer; inline;
begin
  Result := PNG_Header_Channels(H) * Integer(H.BitDepth);
end;

/// <summary>Bytes in one scanline of PixelWidth pixels, without the filter byte.</summary>
/// <remarks>
/// Width is promoted to Int64 because a legal 2^31-1 pixel image would
/// otherwise overflow the 32bit multiplication for 16bit RGBA.
/// </remarks>
function PNG_Header_BytesPerRow(const H: TPNG_Header; PixelWidth: Integer): Int64; inline;
begin
  Result := (Int64(PixelWidth) * PNG_Header_BitsPerPixel(H) + 7) shr 3;
end;

/// <summary>Distance in bytes between a pixel and its left neighbour.</summary>
/// <remarks>
/// The filter predictor works on bytes; sub byte formats therefore use 1.
/// </remarks>
function PNG_Header_FilterBPP(const H: TPNG_Header): Integer; inline;
begin
  Result := (PNG_Header_BitsPerPixel(H) + 7) shr 3;
  if Result < 1 then
      Result := 1;
end;

/// <summary>True when the colour type and bit depth combination is legal.</summary>
function PNG_Header_IsValid(const H: TPNG_Header): Boolean;
begin
  Result := False;
  if (H.Width <= 0) or (H.Height <= 0) then
      Exit;
  case H.ColorType of
    ctGrayscale: Result := H.BitDepth in [1, 2, 4, 8, 16];
    ctTrueColor: Result := H.BitDepth in [8, 16];
    ctIndexedColor: Result := H.BitDepth in [1, 2, 4, 8];
    ctGrayscaleAlpha: Result := H.BitDepth in [8, 16];
    ctTrueColorAlpha: Result := H.BitDepth in [8, 16];
  end;
end;

/// <summary>Pixels of a pass that start at Start with the given step.</summary>
function PNG_Pass_Dimension(Total, Start, Step: Integer): Integer; inline;
begin
  if Total <= Start then
      Result := 0
  else
      Result := (Total - Start + Step - 1) div Step;
end;

/// <summary>Size of the decompressed image stream, filter bytes included.</summary>
function PNG_Header_ExpectedRawSize(const H: TPNG_Header): Int64;
var
  Pass, PassW, PassH: Integer;
  RowSize: Int64;
begin
  Result := 0;
  if H.Interlace = imAdam7 then
    begin
      for Pass := 0 to 6 do
        begin
          PassW := PNG_Pass_Dimension(H.Width, PNG_Adam7_XStart[Pass], PNG_Adam7_XStep[Pass]);
          PassH := PNG_Pass_Dimension(H.Height, PNG_Adam7_YStart[Pass], PNG_Adam7_YStep[Pass]);
          if (PassW > 0) and (PassH > 0) then
            begin
              RowSize := PNG_Header_BytesPerRow(H, PassW);
              Result := Result + (RowSize + 1) * PassH;
            end;
        end;
    end
  else
    begin
      RowSize := PNG_Header_BytesPerRow(H, H.Width);
      Result := (RowSize + 1) * H.Height;
    end;
end;

function PNG_BE16(P: PByte): Word; inline;
begin
  Result := (Word(P[0]) shl 8) or Word(P[1]);
end;

function PNG_BE32(P: PByte): Cardinal; inline;
begin
  Result := (Cardinal(P[0]) shl 24) or (Cardinal(P[1]) shl 16) or
    (Cardinal(P[2]) shl 8) or Cardinal(P[3]);
end;

procedure PNG_PutBE16(P: PByte; V: Word); inline;
begin
  P[0] := Byte(V shr 8);
  P[1] := Byte(V);
end;

procedure PNG_PutBE32(P: PByte; V: Cardinal); inline;
begin
  P[0] := Byte(V shr 24);
  P[1] := Byte(V shr 16);
  P[2] := Byte(V shr 8);
  P[3] := Byte(V);
end;

/// <summary>Readable form of a chunk id, used in diagnostics.</summary>
function PNG_ChunkID_Str(ID: TPNG_ChunkID): string;
begin
  Result := Char(Byte(ID shr 24)) + Char(Byte(ID shr 16)) +
    Char(Byte(ID shr 8)) + Char(Byte(ID));
end;

/// <summary>Ancillary chunks are the ones whose first name byte is lowercase.</summary>
/// <remarks>PNG reserves bit 5 of the first name byte for this flag.</remarks>
function PNG_ChunkID_IsAncillary(ID: TPNG_ChunkID): Boolean; inline;
begin
  Result := ((ID shr 24) and $20) <> 0;
end;

/// <summary>Raw chunk payload, kept in file order by TPNG_File.</summary>
type
  TPNG_Chunk = class(TCore_Object_Intermediate)
  public
    ID: TPNG_ChunkID;
    /// <summary>Payload bytes, nil for a zero length chunk such as IEND.</summary>
    Data: TMS64;
    constructor Create(AID: TPNG_ChunkID);
    destructor Destroy; override;
    procedure SetData(P: Pointer; Count: NativeInt);
    function DataSize: NativeInt;
    function NameStr: string;
  end;

/// <summary>Parsed PNG file: header, decoded critical metadata and raw chunks.</summary>
/// <remarks>
/// The IDAT payloads are concatenated into ImageData while parsing instead of
/// being kept per chunk, so a decoded image is held in memory only once in
/// compressed form.
/// </remarks>
type
  TPNG_File = class(TCore_Object_Intermediate)
  private
    FChunks: TList;
    FImageData: TMS64;
    FSawIHDR, FSawIDAT, FSawIEND, FSawPLTE, FSawTRNS: Boolean;
    function GetChunk(Index: Integer): TPNG_Chunk;
    function GetChunkCount: Integer;
    procedure ClearChunks;
  public
    Width, Height: Integer;
    BitDepth: Byte;
    ColorType: TPNG_ColorType;
    Interlace: TPNG_Interlace;

    Palette: TPNG_Palette;
    Transparency: TPNG_Transparency;

    HasGamma: Boolean;
    Gamma: Cardinal;
    HasSRGB: Boolean;
    SRGBIntent: Byte;

    constructor Create;
    destructor Destroy; override;

    procedure Clear;
    function Header: TPNG_Header;

    /// <summary>Parses a PNG stream; raises EPngError on malformed input.</summary>
    procedure LoadFromStream(Stream: TCore_Stream);
    /// <summary>Writes signature, all chunks and IEND.</summary>
    procedure SaveToStream(Stream: TCore_Stream);

    procedure AddChunk(AID: TPNG_ChunkID; P: Pointer; Count: NativeInt); overload;
    procedure AddChunk(AID: TPNG_ChunkID); overload;
    function FindChunk(AID: TPNG_ChunkID): TPNG_Chunk;
    function HasChunk(AID: TPNG_ChunkID): Boolean;
    function ChunkCount: Integer;

    procedure AppendImageData(P: Pointer; Count: NativeInt);

    property Chunks[Index: Integer]: TPNG_Chunk read GetChunk; default;
    property ImageData: TMS64 read FImageData;
  end;

// PNG_Init_Tables is defined in .Checksum.inc; nothing here needs it before
// that point, so no forward declaration is required.
