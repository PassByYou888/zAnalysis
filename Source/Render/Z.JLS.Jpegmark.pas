{
  Z.JLS.Jpegmark - JPEG-LS marker segments (ISO/IEC 14495-1, C.2).

  The writer side only emits what the codec needs:
    SOI, SOF55 (start of frame), LSE type 1 (preset coding parameters),
    DRI (restart interval), SOS (start of scan), RSTn and EOI.
  Mapping tables (LSE type 2/3) are not used by the codec and are skipped when
  reading.

  The reader side is a thin cursor over an in-memory JPEG-LS file: it locates
  marker prefixes and reads big-endian segment fields.  The entropy-coded scan
  data itself is handled by Z.JLS.BitIO.

  Legacy note: streams produced by the 2017 port started with 0xFF8D and ended
  with 0xFF9D instead of the standard 0xFFD8 / 0xFFD9.  The decoder accepts both
  forms so that old archives remain readable; the encoder always writes the
  standard markers.
}
unit Z.JLS.Jpegmark;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  Z.Core, Z.JLS.Global;

const
  JPEGLS_MARKER_SOI = $FFD8;  { start of image }
  JPEGLS_MARKER_EOI = $FFD9;  { end of image }
  JPEGLS_MARKER_SOI_LEGACY = $FF8D; { start of image, 2017 port }
  JPEGLS_MARKER_EOI_LEGACY = $FF9D; { end of image, 2017 port }
  JPEGLS_MARKER_SOS = $FFDA;  { start of scan }
  JPEGLS_MARKER_DNL = $FFDC;  { define number of lines }
  JPEGLS_MARKER_DRI = $FFDD;  { define restart interval }
  JPEGLS_MARKER_RSTm = $FFD0; { restart marker, FFD0-FFD7 }
  JPEGLS_MARKER_COM = $FFFE;  { comment }

  SOF_LS = $FFF7;             { start of JPEG-LS frame }
  LSE = $FFF8;                { JPEG-LS extension }
  LSE_PARAMS = 1;             { LSE payload: preset coding parameters }
  LSE_MAPTABLE = 2;           { LSE payload: mapping table specification }
  LSE_XMAPTABLE = 3;          { LSE payload: mapping table continuation }
  LSE_XY = 4;                 { LSE payload: oversize image dimensions }

type
  { Writes the marker segments of a JPEG-LS file to a stream. }
  TJlsJpegMark = class(TCore_Object_Intermediate)
  public
    class procedure WriteMarker(const Stream: TCore_Stream; Marker: Word);
    class procedure WriteUInt16(const Stream: TCore_Stream; Value: Word);
    class procedure WriteStartOfImage(const Stream: TCore_Stream);
    class procedure WriteStartOfFrame(const Stream: TCore_Stream;
      Width, Height, ComponentCount, BitsPerSample: Integer);
    class procedure WritePresetParameters(const Stream: TCore_Stream;
      MaxVal, T1, T2, T3, ResetValue: Integer);
    class procedure WriteRestartInterval(const Stream: TCore_Stream; Interval: Integer);
    class procedure WriteStartOfScan(const Stream: TCore_Stream;
      ComponentCount, FirstComponentIndex, NearLossless, InterleaveMode: Integer);
    class procedure WriteRestartMarker(const Stream: TCore_Stream; Counter: Integer);
    class procedure WriteEndOfImage(const Stream: TCore_Stream);
  end;

  { Cursor over an in-memory JPEG-LS file, used by Z.JLS.Decoder. }
  TJlsMarkerReader = class(TCore_Object_Intermediate)
  private
    FBuffer: PByte;
    FLength: Integer;
    FPos: Integer;
    function GetPosition: Integer;
    procedure SetPosition(const Value: Integer);
  public
    procedure Attach(ABuffer: PByte; ALength: Integer);
    { Advances to the next marker prefix and returns its full code (0xFFxx).
      Returns False when the end of the buffer is reached. }
    function NextMarker(out AMarker: Word): Boolean;
    function ReadUInt8: Integer;
    function ReadUInt16: Integer;
    function ReadUInt32: Cardinal;
    function PeekUInt16: Integer;
    procedure Skip(ACount: Integer);
    property Position: Integer read GetPosition write SetPosition;
    property Length: Integer read FLength;
  end;

implementation

{ TJlsJpegMark }

class procedure TJlsJpegMark.WriteMarker(const Stream: TCore_Stream; Marker: Word);
begin
  WriteUInt16(Stream, Marker);
end;

class procedure TJlsJpegMark.WriteUInt16(const Stream: TCore_Stream; Value: Word);
var
  B: array [0 .. 1] of Byte;
begin
  { Marker segments store 16 bit fields in big endian order (T.81, B.1.1.4). }
  B[0] := Byte(Value shr 8);
  B[1] := Byte(Value and $FF);
  Stream.WriteBuffer(B[0], 2);
end;

class procedure TJlsJpegMark.WriteStartOfImage(const Stream: TCore_Stream);
begin
  WriteMarker(Stream, JPEGLS_MARKER_SOI);
end;

class procedure TJlsJpegMark.WriteStartOfFrame(const Stream: TCore_Stream;
  Width, Height, ComponentCount, BitsPerSample: Integer);
var
  i: Integer;
  V: Word;
  B: Byte;
begin
  if (Width < 1) or (Width > 65535) or (Height < 1) or (Height > 65535) then
      JlsError('Frame dimensions must be in [1..65535]');
  if (ComponentCount < 1) or (ComponentCount > 255) then
      JlsError('Frame component count must be in [1..255]');
  if (BitsPerSample < JLS_MIN_BITS_PER_SAMPLE) or (BitsPerSample > JLS_MAX_BITS_PER_SAMPLE) then
      JlsError('Bits per sample must be in [2..16]');

  WriteMarker(Stream, SOF_LS);

  V := 8 + 3 * ComponentCount;
  WriteUInt16(Stream, V);

  B := BitsPerSample;
  Stream.WriteBuffer(B, 1);

  V := Height;
  WriteUInt16(Stream, V);
  V := Width;
  WriteUInt16(Stream, V);

  B := ComponentCount;
  Stream.WriteBuffer(B, 1);

  for i := 0 to ComponentCount - 1 do
    begin
      B := i + 1; { component identifier, 1-based }
      Stream.WriteBuffer(B, 1);
      B := $11;   { sampling factors 1x1: no subsampling in JPEG-LS baseline }
      Stream.WriteBuffer(B, 1);
      B := 0;     { Tq is unused by JPEG-LS }
      Stream.WriteBuffer(B, 1);
    end;
end;

class procedure TJlsJpegMark.WritePresetParameters(const Stream: TCore_Stream;
  MaxVal, T1, T2, T3, ResetValue: Integer);
var
  V: Word;
  Id: Integer;
begin
  WriteMarker(Stream, LSE);
  V := 13;
  WriteUInt16(Stream, V);

  Id := LSE_PARAMS;
  Stream.WriteBuffer(Id, 1);

  V := MaxVal;
  WriteUInt16(Stream, V);
  V := T1;
  WriteUInt16(Stream, V);
  V := T2;
  WriteUInt16(Stream, V);
  V := T3;
  WriteUInt16(Stream, V);
  V := ResetValue;
  WriteUInt16(Stream, V);
end;

class procedure TJlsJpegMark.WriteRestartInterval(const Stream: TCore_Stream; Interval: Integer);
var
  V: Word;
begin
  if Interval < 1 then
      Exit;
  WriteMarker(Stream, JPEGLS_MARKER_DRI);
  V := 4;
  WriteUInt16(Stream, V);
  V := Interval;
  WriteUInt16(Stream, V);
end;

class procedure TJlsJpegMark.WriteStartOfScan(const Stream: TCore_Stream;
  ComponentCount, FirstComponentIndex, NearLossless, InterleaveMode: Integer);
var
  i: Integer;
  V: Word;
  B: Byte;
begin
  if (FirstComponentIndex < 0) then
      JlsError('Scan first component index must not be negative');
  if (ComponentCount < 1) or (ComponentCount > JLS_MAX_COMPONENTS_IN_SCAN) then
      JlsError('Scan component count must be in [1..4]');
  if (NearLossless < 0) or (NearLossless > JLS_MAX_NEAR) then
      JlsError('NEAR must be in [0..255]');
  if (InterleaveMode < PLANE_INT) or (InterleaveMode > PIXEL_INT) then
      JlsError('ILV must be in [0..2]');

  WriteMarker(Stream, JPEGLS_MARKER_SOS);
  V := 6 + 2 * ComponentCount;
  WriteUInt16(Stream, V);

  B := ComponentCount;
  Stream.WriteBuffer(B, 1);
  for i := 0 to ComponentCount - 1 do
    begin
      { Component identifier of this scan, 1 based frame index. Non interleaved
        scans code exactly one component, so FirstComponentIndex selects it. }
      B := FirstComponentIndex + i + 1;
      Stream.WriteBuffer(B, 1);
      B := 0;     { Td/Ta are unused by JPEG-LS }
      Stream.WriteBuffer(B, 1);
    end;

  B := NearLossless;    { Ss = NEAR }
  Stream.WriteBuffer(B, 1);
  B := InterleaveMode;  { Se = ILV }
  Stream.WriteBuffer(B, 1);
  B := 0;               { Ah/Al = transformation }
  Stream.WriteBuffer(B, 1);
end;

class procedure TJlsJpegMark.WriteRestartMarker(const Stream: TCore_Stream; Counter: Integer);
var
  M: Word;
begin
  M := JPEGLS_MARKER_RSTm + Word(Counter and 7);
  WriteMarker(Stream, M);
end;

class procedure TJlsJpegMark.WriteEndOfImage(const Stream: TCore_Stream);
begin
  WriteMarker(Stream, JPEGLS_MARKER_EOI);
end;

{ TJlsMarkerReader }

procedure TJlsMarkerReader.Attach(ABuffer: PByte; ALength: Integer);
begin
  FBuffer := ABuffer;
  FLength := ALength;
  FPos := 0;
end;

function TJlsMarkerReader.GetPosition: Integer;
begin
  Result := FPos;
end;

procedure TJlsMarkerReader.SetPosition(const Value: Integer);
begin
  FPos := Value;
end;

function TJlsMarkerReader.NextMarker(out AMarker: Word): Boolean;
var
  Code: Byte;
begin
  Result := False;
  while FPos + 1 < FLength do
    begin
      if FBuffer[FPos] = $FF then
        begin
          Code := FBuffer[FPos + 1];
          { 0xFF00 is byte stuffing, 0xFFFF is a fill byte: neither is a marker. }
          if (Code <> $00) and (Code <> $FF) then
            begin
              AMarker := Word($FF00) or Word(Code);
              Inc(FPos, 2);
              Exit(True);
            end;
          if Code = $FF then
            begin
              Inc(FPos);
              Continue;
            end;
        end;
      Inc(FPos);
    end;
end;

function TJlsMarkerReader.ReadUInt8: Integer;
begin
  if FPos >= FLength then
      JlsError('Unexpected end of marker segment');
  Result := FBuffer[FPos];
  Inc(FPos);
end;

function TJlsMarkerReader.ReadUInt16: Integer;
begin
  Result := ReadUInt8 shl 8;
  Result := Result or ReadUInt8;
end;

function TJlsMarkerReader.PeekUInt16: Integer;
begin
  if FPos + 1 >= FLength then
      JlsError('Unexpected end of marker segment');
  Result := (Integer(FBuffer[FPos]) shl 8) or Integer(FBuffer[FPos + 1]);
end;

function TJlsMarkerReader.ReadUInt32: Cardinal;
begin
  Result := Cardinal(ReadUInt8) shl 24;
  Result := Result or (Cardinal(ReadUInt8) shl 16);
  Result := Result or (Cardinal(ReadUInt8) shl 8);
  Result := Result or Cardinal(ReadUInt8);
end;

procedure TJlsMarkerReader.Skip(ACount: Integer);
begin
  Inc(FPos, ACount);
  if FPos > FLength then
      FPos := FLength;
end;

end.
