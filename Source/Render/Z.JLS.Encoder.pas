{
  Z.JLS.Encoder - JPEG-LS file encoder (ISO/IEC 14495-1 baseline).

  The encoder consumes a pixel-interleaved sample buffer from InputStream and
  writes a complete, standard conforming JPEG-LS file to OutputStream:

      SOI, SOF55, [LSE], [DRI], SOS + entropy coded scan, EOI

  LSE (preset coding parameters) is only emitted when at least one parameter
  differs from the defaults of the active MAXVAL/NEAR combination, so an 8 bit
  image with default settings produces a minimal, interoperable stream.

  Scan layout:
    * one component              -> one PLANE_INT scan
    * several components, PLANE  -> one PLANE_INT scan per component
    * several components, LINE   -> one LINE_INT scan with all components
    * several components, SAMPLE -> one PIXEL_INT scan with all components

  The input buffer layout never changes, only the coding order does, see the
  contract documented in Z.JLS.Lossless.
}
unit Z.JLS.Encoder;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  Z.Core, Z.JLS.Global, Z.JLS.BaseCodec, Z.JLS.BitIO, Z.JLS.Jpegmark,
  Z.JLS.Lossless;

type
  TJLSEncoder = class(TJLSBaseCodec)
  private
    FSource: TBytes;
    function LoadSource: Boolean;
    function ValidateParameters: Boolean;
    procedure BuildScanParams(AComponentIndex: Integer; AScanComponents: Integer;
      AInterleaveMode: Integer; out AParams: TJlsScanParams);
    procedure EncodeOneScan(AComponentIndex, AScanComponents, AInterleaveMode: Integer);
  public
    function Execute: Boolean; override;
  end;

implementation

uses
  SysUtils;

function TJLSEncoder.ValidateParameters: Boolean;
var
  MaxVal: Integer;
begin
  Result := False;

  if (width < 1) or (width > 65535) or (height < 1) or (height > 65535) then
    begin
      ReportStatus('JPEG-LS encoder: invalid image size %dx%d', [width, height]);
      Exit;
    end;

  if (bpp < JLS_MIN_BITS_PER_SAMPLE) or (bpp > JLS_MAX_BITS_PER_SAMPLE) then
    begin
      ReportStatus('JPEG-LS encoder: bits per sample %d is out of [2..16]', [bpp]);
      Exit;
    end;

  if (Components < 1) or (Components > JLS_MAX_COMPONENTS_IN_SCAN) then
    begin
      ReportStatus('JPEG-LS encoder: component count %d is out of [1..4]', [Components]);
      Exit;
    end;

  MaxVal := EffectiveMaxVal;
  if (MaxVal < 1) or (MaxVal > (1 shl bpp) - 1) then
    begin
      ReportStatus('JPEG-LS encoder: MAXVAL %d does not fit %d bits', [MaxVal, bpp]);
      Exit;
    end;

  if (_near < 0) or (_near > JlsComputeMaximumNearLossless(MaxVal)) then
    begin
      ReportStatus('JPEG-LS encoder: NEAR %d is out of range for MAXVAL %d', [_near, MaxVal]);
      Exit;
    end;

  { The thresholds and RESET that will be written into the LSE segment must be
    valid for the *declared* MAXVAL, because a decoder derives its own defaults
    from that value.  EffectiveThreshold* already resolves the defaults, so no
    second computation is needed here. }
  if (EffectiveThreshold1 < 1) or (EffectiveThreshold1 < _near + 1) or
     (EffectiveThreshold2 < EffectiveThreshold1) or
     (EffectiveThreshold3 < EffectiveThreshold2) or
     (EffectiveThreshold3 > MaxVal) then
    begin
      ReportStatus('JPEG-LS encoder: invalid thresholds %d/%d/%d',
        [EffectiveThreshold1, EffectiveThreshold2, EffectiveThreshold3]);
      Exit;
    end;

  if (EffectiveResetValue < MINRESET) or
     (EffectiveResetValue > JlsMax(255, MaxVal)) then
    begin
      ReportStatus('JPEG-LS encoder: RESET %d is out of range', [EffectiveResetValue]);
      Exit;
    end;

  if RestartInterval < 0 then
    begin
      ReportStatus('JPEG-LS encoder: restart interval must not be negative');
      Exit;
    end;

  { ISO/IEC 14495-1 restricts ILV to 0..2.  An unchecked value would be copied
    verbatim into the SOS header and yield a stream no conforming decoder accepts,
    so it is rejected here rather than written out.
    A single component scan must announce ILV = 0, but that is a property of the
    layout rather than of the request: Execute() normalises it in the scan loop,
    because the inherited default is LINE interleave and callers such as
    jpegls_compress() never set the field for grayscale data.  Rejecting the
    combination here would make the default configuration unusable. }
  if (InterleavedMode < PLANE_INT) or (InterleavedMode > PIXEL_INT) then
    begin
      ReportStatus('JPEG-LS encoder: unknown interleave mode %d (expected 0, 1 or 2)', [InterleavedMode]);
      Exit;
    end;

  if (Components = 1) and (InterleavedMode <> PLANE_INT) then
      ReportStatus('JPEG-LS encoder: interleave mode %d ignored, a single component scan uses none',
        [InterleavedMode]);

  Result := True;
end;

function TJLSEncoder.LoadSource: Boolean;
var
  Needed: Int64;
begin
  Result := False;

  if InputStream = nil then
    begin
      ReportStatus('JPEG-LS encoder: InputStream is not assigned');
      Exit;
    end;
  if OutputStream = nil then
    begin
      ReportStatus('JPEG-LS encoder: OutputStream is not assigned');
      Exit;
    end;

  if bpp > 8 then
      Needed := Int64(width) * Int64(height) * Int64(Components) * 2
  else
      Needed := Int64(width) * Int64(height) * Int64(Components);

  if Int64(InputStream.Size) < Needed then
    begin
      ReportStatus('JPEG-LS encoder: input buffer too small, %d bytes needed but only %d available',
        [Needed, InputStream.Size]);
      Exit;
    end;

  SetLength(FSource, Needed);
  InputStream.Position := 0;
  if Needed > 0 then
      InputStream.ReadBuffer(FSource[0], Needed);
  Result := True;
end;

procedure TJLSEncoder.BuildScanParams(AComponentIndex, AScanComponents: Integer;
  AInterleaveMode: Integer; out AParams: TJlsScanParams);
var
  i: Integer;
begin
  FillChar(AParams, SizeOf(AParams), 0);
  AParams.Width := width;
  AParams.Height := height;
  AParams.ComponentCount := AScanComponents;
  AParams.FrameComponentCount := Components;
  for i := 0 to AScanComponents - 1 do
      AParams.ComponentIndex[i] := AComponentIndex + i;
  AParams.BitsPerSample := bpp;
  { Reference semantics (CharLS 3.x, make_scan_codec.cpp): the scan coder works
    with MAXVAL = 2^bits - 1 regardless of the LSE preset parameters; only T1,
    T2, T3 and RESET are taken from the presets.  The declared MAXVAL still goes
    into the LSE segment so that a decoder can read it back, but changing it must
    not change the entropy coded data - a stream whose coding depends on the LSE
    value is rejected by the reference decoder. }
  AParams.MaxVal := (1 shl bpp) - 1;
  AParams.NearLossless := _near;
  AParams.Threshold1 := EffectiveThreshold1;
  AParams.Threshold2 := EffectiveThreshold2;
  AParams.Threshold3 := EffectiveThreshold3;
  AParams.ResetValue := EffectiveResetValue;
  AParams.InterleaveMode := AInterleaveMode;
  AParams.RestartInterval := RestartInterval;
end;

procedure TJLSEncoder.EncodeOneScan(AComponentIndex, AScanComponents, AInterleaveMode: Integer);
var
  ScanParams: TJlsScanParams;
  Writer: TJlsBitWriter;
  Codec: TJLSScanCodec;
begin
  BuildScanParams(AComponentIndex, AScanComponents, AInterleaveMode, ScanParams);

  TJlsJpegMark.WriteStartOfScan(OutputStream, AScanComponents, AComponentIndex, _near, AInterleaveMode);

  Writer := TJlsBitWriter.Create(OutputStream);
  try
    Codec := TJLSScanCodec.Create(ScanParams);
    try
      Codec.EncodeScan(PByte(@FSource[0]), Writer);
    finally
      DisposeObject(Codec);
    end;
    Writer.EndScan;
  finally
    DisposeObject(Writer);
  end;
end;

function TJLSEncoder.Execute: Boolean;
var
  MaxVal, D1, D2, D3, D4: Integer;
  NeedLse: Boolean;
  i: Integer;
begin
  Result := False;

  try
    if not ValidateParameters then
        Exit;
    if not LoadSource then
        Exit;

    if (width = 0) or (height = 0) then
        Exit;

    MaxVal := EffectiveMaxVal;
    JlsComputeDefaultParameters(MaxVal, _near, D1, D2, D3, D4);

    NeedLse := (MaxVal <> (1 shl bpp) - 1) or
               (EffectiveThreshold1 <> D1) or
               (EffectiveThreshold2 <> D2) or
               (EffectiveThreshold3 <> D3) or
               (EffectiveResetValue <> D4);

    TJlsJpegMark.WriteStartOfImage(OutputStream);
    TJlsJpegMark.WriteStartOfFrame(OutputStream, width, height, Components, bpp);
    if NeedLse then
        TJlsJpegMark.WritePresetParameters(OutputStream, MaxVal,
          EffectiveThreshold1, EffectiveThreshold2, EffectiveThreshold3,
          EffectiveResetValue);
    if RestartInterval > 0 then
        TJlsJpegMark.WriteRestartInterval(OutputStream, RestartInterval);

    { A scan with one component has to announce ILV = 0 (ISO/IEC 14495-1, also
      enforced by CharLS in check_interleave_mode()), whatever the caller asked
      for; the requested mode only describes how components would be mixed, and
      there is nothing to mix here.  This keeps jpegls_compress(), which leaves
      InterleavedMode at its LINE default for grayscale, conforming. }
    if Components = 1 then
        EncodeOneScan(0, 1, PLANE_INT)
    else if InterleavedMode = PLANE_INT then
      begin
        for i := 0 to Components - 1 do
            EncodeOneScan(i, 1, PLANE_INT);
      end
    else
        EncodeOneScan(0, Components, InterleavedMode);

    TJlsJpegMark.WriteEndOfImage(OutputStream);

    if EnableLog then
        ReportStatus('JPEG-LS: encoded %dx%d, %d component(s), %d bit, NEAR=%d',
          [width, height, Components, bpp, _near]);

    Result := True;
  except
    on E: Exception do
      begin
        ReportStatus('JPEG-LS encoder: %s', [E.Message]);
        Result := False;
      end;
  end;
end;

end.


