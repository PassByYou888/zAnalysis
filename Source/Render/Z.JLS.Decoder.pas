{
  Z.JLS.Decoder - JPEG-LS file decoder (ISO/IEC 14495-1 baseline).

  The decoder parses a complete JPEG-LS file from InputStream and reconstructs
  a pixel-interleaved sample buffer into OutputStream:

      SOI, SOF55, [LSE], [DRI], SOS + entropy coded scan, EOI

  Supported input:
    * 1..4 frame components, 2..16 bits per sample, NEAR 0..255,
    * PLANE_INT (one scan per component), LINE_INT and PIXEL_INT scans,
    * restart markers (DRI/RSTn), LSE type 1 preset parameters,
    * the non standard 0xFF8D / 0xFF9D markers of the 2017 port (legacy files).

  LSE mapping tables (type 2/3) are not supported; such a file is rejected with
  a clear message instead of being decoded incorrectly.

  The decoded buffer is always pixel-interleaved and independent of the
  interleave mode of the file, see the layout contract in Z.JLS.Lossless.
}
unit Z.JLS.Decoder;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  Z.Core, Z.JLS.Global, Z.JLS.BaseCodec, Z.JLS.BitIO, Z.JLS.Jpegmark,
  Z.JLS.Lossless;

type
  TJLSDecoder = class(TJLSBaseCodec)
  private
    FData: TBytes;
    FDest: TBytes;
    FFrameComponents: Integer;
    FFrameMaxVal: Integer;
    FFrameThreshold1: Integer;
    FFrameThreshold2: Integer;
    FFrameThreshold3: Integer;
    FFrameReset: Integer;
    FFrameRestartInterval: Integer;
    FFramesSeen: Integer;
    FDecodedSamples: Int64;
    FComponentHits: array [0 .. MAX_COMPONENTS - 1] of Integer;
    function LoadSource: Boolean;
    function AllocateDestination: Boolean;
    procedure StoreDestination;
    procedure ResetFrameState;
    procedure ParseAndDecode;
    procedure DecodeOneScan(MarkerReader: TJlsMarkerReader; SegmentLength: Integer);
  public
    function Execute: Boolean; override;
  end;

implementation

uses
  SysUtils;

procedure TJLSDecoder.ResetFrameState;
var
  i: Integer;
begin
  FFrameComponents := 0;
  FFrameMaxVal := 0;
  FFrameThreshold1 := 0;
  FFrameThreshold2 := 0;
  FFrameThreshold3 := 0;
  FFrameReset := 0;
  FFrameRestartInterval := 0;
  FFramesSeen := 0;
  FDecodedSamples := 0;
  for i := 0 to MAX_COMPONENTS - 1 do
      FComponentHits[i] := 0;
end;

function TJLSDecoder.LoadSource: Boolean;
var
  BufSize: Int64;
begin
  Result := False;

  if InputStream = nil then
    begin
      ReportStatus('JPEG-LS decoder: InputStream is not assigned');
      Exit;
    end;
  if OutputStream = nil then
    begin
      ReportStatus('JPEG-LS decoder: OutputStream is not assigned');
      Exit;
    end;

  BufSize := InputStream.Size;
  if BufSize <= 0 then
    begin
      ReportStatus('JPEG-LS decoder: input stream is empty');
      Exit;
    end;
  if BufSize > 2147483000 then
    begin
      ReportStatus('JPEG-LS decoder: input stream is too large');
      Exit;
    end;

  SetLength(FData, BufSize);
  InputStream.Position := 0;
  InputStream.ReadBuffer(FData[0], BufSize);
  Result := True;
end;

function TJLSDecoder.AllocateDestination: Boolean;
var
  Needed: Int64;
begin
  Result := False;
  if (width < 1) or (height < 1) or (FFrameComponents < 1) then
      Exit;

  if bpp > 8 then
      Needed := Int64(width) * Int64(height) * Int64(FFrameComponents) * 2
  else
      Needed := Int64(width) * Int64(height) * Int64(FFrameComponents);

  if Needed > 2147483000 then
    begin
      ReportStatus('JPEG-LS decoder: image is too large');
      Exit;
    end;

  SetLength(FDest, Needed);
  FillChar(FDest[0], Needed, 0);
  Result := True;
end;

procedure TJLSDecoder.StoreDestination;
begin
  if Length(FDest) > 0 then
    begin
      OutputStream.Position := 0;
      OutputStream.WriteBuffer(FDest[0], Length(FDest));
    end;
end;

{
  Parses one SOS segment and decodes its scan.

  The marker reader is positioned just after the SOS header, i.e. on the first
  byte of the entropy coded data.  After the decode the bit reader is advanced
  to the next marker prefix and the marker reader is re-synchronized with it.
}
procedure TJLSDecoder.DecodeOneScan(MarkerReader: TJlsMarkerReader; SegmentLength: Integer);
var
  ScanComponents, i, ComponentId, FrameIndex, NearLossless, InterleaveMode: Integer;
  ScanParams: TJlsScanParams;
  Reader: TJlsBitReader;
  Codec: TJLSScanCodec;
  MaxVal, D1, D2, D3, D4: Integer;
  StartOffset, EntropyLength: Integer;
begin
  ScanComponents := MarkerReader.ReadUInt8;
  if (ScanComponents < 1) or (ScanComponents > JLS_MAX_COMPONENTS_IN_SCAN) then
      JlsError('Invalid component count in SOS');
  if SegmentLength <> 6 + 2 * ScanComponents then
      JlsError('Invalid SOS segment length');

  FillChar(ScanParams, SizeOf(ScanParams), 0);
  ScanParams.Width := width;
  ScanParams.Height := height;
  ScanParams.FrameComponentCount := FFrameComponents;
  ScanParams.ComponentCount := ScanComponents;
  ScanParams.BitsPerSample := bpp;
  { Reference semantics (CharLS 3.x): the entropy coded data is always produced
    and consumed with MAXVAL = 2^bits - 1.  The MAXVAL carried by an LSE preset
    parameters segment is a declaration about the sample range, not a coding
    parameter; honouring it here would desynchronise every stream written by the
    reference encoder.  FFrameMaxVal therefore stays the declared value used for
    the public properties only. }
  ScanParams.MaxVal := (1 shl bpp) - 1;

  for i := 0 to ScanComponents - 1 do
    begin
      ComponentId := MarkerReader.ReadUInt8;
      { Td/Ta is unused by JPEG-LS. }
      MarkerReader.Skip(1);
      if (ComponentId < 1) or (ComponentId > FFrameComponents) then
          JlsError('SOS references a component that is not in the frame');
      FrameIndex := ComponentId - 1;
      ScanParams.ComponentIndex[i] := FrameIndex;
      if FComponentHits[FrameIndex] <> 0 then
          JlsError('Component coded twice');
      FComponentHits[FrameIndex] := 1;
    end;

  NearLossless := MarkerReader.ReadUInt8;
  { ISO/IEC 14495-1 caps NEAR at MAXVAL/2 (also enforced by CharLS when it
    writes the parameters).  A larger value is not representable: the quantised
    bins would no longer tile the sample range, so the reconstructed image
    silently drifts.  Reject instead of decoding garbage. }
  if (NearLossless < 0) or (NearLossless > JlsComputeMaximumNearLossless(FFrameMaxVal)) then
      JlsError(Format('NEAR is out of range for this frame: %d > MAXVAL div 2', [NearLossless]));
  InterleaveMode := MarkerReader.ReadUInt8;
  if MarkerReader.ReadUInt8 <> 0 then
      JlsError('Unsupported JPEG-LS transformation');

  if (ScanComponents > 1) and (ScanComponents <> FFrameComponents) then
      JlsError('Interleaved scans must code all frame components');
  if InterleaveMode > PIXEL_INT then
      JlsError('Invalid interleave mode in SOS');
  { ISO/IEC 14495-1 requires ILV = 0 for a single component scan, and CharLS
    rejects anything else in check_interleave_mode().  Silently downgrading the
    field would accept a stream no conforming encoder may emit, so the value is
    validated instead of overwritten. }
  if ScanComponents = 1 then
    begin
      if InterleaveMode <> PLANE_INT then
          JlsError('A single component scan must use interleave mode none');
      InterleaveMode := PLANE_INT;
    end;

  ScanParams.NearLossless := NearLossless;
  ScanParams.InterleaveMode := InterleaveMode;
  ScanParams.RestartInterval := FFrameRestartInterval;

  MaxVal := FFrameMaxVal;
  JlsComputeDefaultParameters(MaxVal, NearLossless, D1, D2, D3, D4);
  if FFrameThreshold1 > 0 then
      D1 := FFrameThreshold1;
  if FFrameThreshold2 > 0 then
      D2 := FFrameThreshold2;
  if FFrameThreshold3 > 0 then
      D3 := FFrameThreshold3;
  if FFrameReset > 0 then
      D4 := FFrameReset;

  ScanParams.Threshold1 := D1;
  ScanParams.Threshold2 := D2;
  ScanParams.Threshold3 := D3;
  ScanParams.ResetValue := D4;

  { Remember the parameters of the last scan for the public properties. }
  _near := NearLossless;
  t1 := D1;
  t2 := D2;
  t3 := D3;
  Reset := D4;

  StartOffset := MarkerReader.Position;
  EntropyLength := MarkerReader.Length - StartOffset;
  if EntropyLength < 0 then
      JlsError('Truncated JPEG-LS file');

  Reader := TJlsBitReader.Create;
  try
    Reader.Attach(PByte(@FData[0]), StartOffset, EntropyLength);
    Codec := TJLSScanCodec.Create(ScanParams);
    try
      Codec.DecodeScan(PByte(@FDest[0]), Reader);
    finally
      DisposeObject(Codec);
    end;

    Reader.SkipPaddingAndGotoMarker;
    MarkerReader.Position := Reader.MarkerOffset;
  finally
    DisposeObject(Reader);
  end;

  Inc(FDecodedSamples, Int64(width) * Int64(height) * ScanComponents);
end;

procedure TJLSDecoder.ParseAndDecode;
var
  Marker: Word;
  MarkerReader: TJlsMarkerReader;
  SegmentLength, Precision, HeightValue, WidthValue, ComponentCount: Integer;
  i, LseType: Integer;
  MaxVal: Integer;
begin
  if Length(FData) < 2 then
      JlsError('Input is not a JPEG-LS stream');

  ResetFrameState;

  MarkerReader := TJlsMarkerReader.Create;
  try
    MarkerReader.Attach(PByte(@FData[0]), Length(FData));

    if not MarkerReader.NextMarker(Marker) then
        JlsError('No JPEG-LS marker found');
    if (Marker <> JPEGLS_MARKER_SOI) and (Marker <> JPEGLS_MARKER_SOI_LEGACY) then
        JlsError('Input is not a JPEG-LS stream (missing SOI)');

    while MarkerReader.NextMarker(Marker) do
      begin
        case Marker of
          SOF_LS:
            begin
              if FFramesSeen > 0 then
                  JlsError('Multiple frames are not supported');
              SegmentLength := MarkerReader.ReadUInt16;
              if SegmentLength < 11 then
                  JlsError('Invalid SOF55 segment length');

              Precision := MarkerReader.ReadUInt8;
              HeightValue := MarkerReader.ReadUInt16;
              WidthValue := MarkerReader.ReadUInt16;
              ComponentCount := MarkerReader.ReadUInt8;

              if SegmentLength <> 8 + 3 * ComponentCount then
                  JlsError('Invalid SOF55 segment length');
              if (Precision < JLS_MIN_BITS_PER_SAMPLE) or (Precision > JLS_MAX_BITS_PER_SAMPLE) then
                  JlsError('Invalid precision in SOF55');
              if (WidthValue < 1) or (HeightValue < 1) then
                  JlsError('Invalid frame size in SOF55');
              if (ComponentCount < 1) or (ComponentCount > JLS_MAX_COMPONENTS_IN_SCAN) then
                  JlsError('Unsupported component count in SOF55');

              for i := 0 to ComponentCount - 1 do
                begin
                  MarkerReader.ReadUInt8; { component identifier }
                  if MarkerReader.ReadUInt8 <> $11 then
                      JlsError('Component subsampling is not supported');
                  MarkerReader.ReadUInt8; { Tq, unused by JPEG-LS }
                end;

              FFrameComponents := ComponentCount;
              width := WidthValue;
              height := HeightValue;
              bpp := Precision;
              FFrameMaxVal := (1 shl Precision) - 1;
              Inc(FFramesSeen);

              if not AllocateDestination then
                  JlsError('Cannot allocate the destination buffer');
            end;

          LSE:
            begin
              SegmentLength := MarkerReader.ReadUInt16;
              if SegmentLength < 3 then
                  JlsError('Invalid LSE segment length');
              LseType := MarkerReader.ReadUInt8;
              case LseType of
                LSE_PARAMS:
                  begin
                    if SegmentLength <> 13 then
                        JlsError('Invalid LSE type 1 segment length');
                    MaxVal := MarkerReader.ReadUInt16;
                    FFrameThreshold1 := MarkerReader.ReadUInt16;
                    FFrameThreshold2 := MarkerReader.ReadUInt16;
                    FFrameThreshold3 := MarkerReader.ReadUInt16;
                    FFrameReset := MarkerReader.ReadUInt16;
                    if (MaxVal < 1) or (MaxVal > (1 shl bpp) - 1) then
                        JlsError('MAXVAL in LSE does not fit the frame precision');
                    FFrameMaxVal := MaxVal;
                  end;
                LSE_MAPTABLE, LSE_XMAPTABLE:
                    JlsError('JPEG-LS mapping tables are not supported');
                LSE_XY:
                    JlsError('JPEG-LS oversized dimensions are not supported');
              else
                MarkerReader.Skip(SegmentLength - 3);
              end;
            end;

          JPEGLS_MARKER_DRI:
            begin
              SegmentLength := MarkerReader.ReadUInt16;
              if SegmentLength <> 4 then
                  JlsError('Invalid DRI segment length');
              FFrameRestartInterval := MarkerReader.ReadUInt16;
            end;

          JPEGLS_MARKER_SOS:
            begin
              if FFramesSeen = 0 then
                  JlsError('SOS before SOF55');
              SegmentLength := MarkerReader.ReadUInt16;
              DecodeOneScan(MarkerReader, SegmentLength);
            end;

          JPEGLS_MARKER_EOI, JPEGLS_MARKER_EOI_LEGACY:
              Break;

          JPEGLS_MARKER_SOI, JPEGLS_MARKER_SOI_LEGACY:
              JlsError('Unexpected SOI inside the stream');

        else
          begin
            SegmentLength := MarkerReader.PeekUInt16;
            if SegmentLength < 2 then
                JlsError('Invalid marker segment length');
            MarkerReader.Skip(SegmentLength);
          end;
        end;
      end;
  finally
    DisposeObject(MarkerReader);
  end;

  if FFramesSeen = 0 then
      JlsError('No JPEG-LS frame found');
  if FDecodedSamples <> Int64(width) * Int64(height) * Int64(FFrameComponents) then
      JlsError('Image data is incomplete');
end;

function TJLSDecoder.Execute: Boolean;
var
  i: Integer;
begin
  Result := False;

  try
    if not LoadSource then
        Exit;

    ParseAndDecode;

    for i := 0 to FFrameComponents - 1 do
        if FComponentHits[i] = 0 then
            JlsError('Not all components were decoded');

    MaxVal := FFrameMaxVal;
    Components := FFrameComponents;

    StoreDestination;

    if EnableLog then
        ReportStatus('JPEG-LS: decoded %dx%d, %d component(s), %d bit, NEAR=%d',
          [width, height, Components, bpp, _near]);

    Result := True;
  except
    on E: Exception do
      begin
        ReportStatus('JPEG-LS decoder: %s', [E.Message]);
        Result := False;
      end;
  end;
end;

end.

