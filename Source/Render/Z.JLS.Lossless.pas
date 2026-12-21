{
  Z.JLS.Lossless - JPEG-LS scan encoder/decoder (lossless and near-lossless).

  One TJLSScanCodec instance handles exactly one scan.  Three coding modes share
  the same context model:

    * regular mode:     gradient based Golomb-Rice coding of prediction errors,
    * run mode:         coding of runs of identical (within NEAR) samples,
    * run interruption: coding of the first sample that breaks such a run.

  The implementation follows ISO/IEC 14495-1 (A.3 .. A.8) and was verified
  against the CharLS reference implementation.  Two details are easy to get
  wrong and are therefore called out explicitly:

    * the encoder must store the *reconstructed* sample in its line buffer, not
      the source sample: near-lossless prediction depends on the reconstruction,
    * the first sample of a line is predicted from the virtual sample
      current_line[0] = previous_line[1] and the virtual previous_line[width+1]
      = previous_line[width], exactly as the reference implementation does.

  Buffer layout contract (shared with Z.JLS.Encoder/Decoder and Z.MemoryRaster):
  samples are pixel-interleaved, row major, FrameComponentCount samples per
  pixel, 16 bit samples are native endian words.  The interleave mode changes
  only the order in which samples are coded, never the memory layout.

  Restart intervals: this codec counts the interval in coded lines (one line is
  one image row, or all components of one image row), which is also how CharLS
  handles the DRI segment.  ISO/IEC 14495-1 formally counts MCUs; the difference
  is only observable for multi component images with a non-zero restart
  interval, and both sides of this codec agree on the line based interpretation.
}
unit Z.JLS.Lossless;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{ The scan codec indexes integer/byte buffers through raw pointers
  (PInteger(ACurrent)[i]); Z.Define.inc switches pointer math off globally, so
  units that need it re-enable it here. }
{$POINTERMATH ON}

interface

uses
  Z.Core, Z.JLS.Global, Z.JLS.BitIO, Z.JLS.Jpegmark, Z.JLS.Melcode;

type
  { Complete description of one scan. }
  TJlsScanParams = record
    Width: Integer;
    Height: Integer;
    { Number of components coded by this scan (1 for PLANE_INT, 1..4 otherwise). }
    ComponentCount: Integer;
    { Number of components of the frame, i.e. the pixel stride of the buffer. }
    FrameComponentCount: Integer;
    { Frame component index (0 based) of every scan component. }
    ComponentIndex: array [0 .. JLS_MAX_COMPONENTS_IN_SCAN - 1] of Integer;
    BitsPerSample: Integer;
    MaxVal: Integer;
    NearLossless: Integer;
    Threshold1: Integer;
    Threshold2: Integer;
    Threshold3: Integer;
    ResetValue: Integer;
    { PLANE_INT, LINE_INT or PIXEL_INT. }
    InterleaveMode: Integer;
    { Restart interval in coded lines, 0 disables restart markers. }
    RestartInterval: Integer;
  end;

  TJlsRegularContext = record
    A: Integer;   { accumulated absolute errors }
    B: Integer;   { accumulated signed errors }
    C: Integer;   { error correction value }
    N: Integer;   { number of processed samples }
  end;

  TJlsRunContext = record
    RunInterruptionType: Integer; { 0 = |Ra-Rb| > NEAR, 1 = otherwise }
    A: Integer;
    N: Integer;
    NN: Integer;
  end;

  PJlsRegularContext = ^TJlsRegularContext;
  PJlsRunContext = ^TJlsRunContext;

  { Diagnostics: called once after every coded line (image row of one scan
    component).  AY is the row, AComponent the index inside the scan.  Both
    EncodeScan and DecodeScan report the same sequence, so a caller can compare
    the bit positions of the two sides line by line. }
  TJlsLineDoneEvent = procedure(AY, AComponent: Integer) of object;

  { Diagnostics: called after every sample position of a regular/run line with
    the number of the last consumed index (1 based) of the scan component. }
  TJlsSampleDoneEvent = procedure(AY, AComponent, AIndex: Integer) of object;

  { Diagnostics snapshot of the sample that was just coded.  Filled in by all
    four sample coding paths; reading it from a TJlsSampleDoneEvent handler
    shows exactly which decision the codec took and how many bits it cost. }
  TJlsDebugInfo = record
    RunMode: Boolean;
    ContextId: Integer;      // QS for regular mode, 0..2 for run interruption
    Sign: Integer;
    K: Integer;
    Predicted: Integer;
    SampleValue: Integer;    // encoder: source sample, decoder: reconstruction
    ErrorValue: Integer;
    MappedError: Integer;
    BitsStart: Int64;
    BitsEnd: Int64;
    RunLength: Integer;      // run mode only
  end;

  {
    TJLSScanCodec - encodes or decodes one JPEG-LS scan.
    The caller owns the bit writer / reader and is responsible for writing the
    SOS marker before EncodeScan and for parsing it before DecodeScan.
  }
  TJLSScanCodec = class(TCore_Object_Intermediate)
  private
    FParams: TJlsScanParams;
    FRange: Integer;
    FQbpp: Integer;
    FLimit: Integer;
    FBytesPerSample: Integer;
    FReg: array [0 .. CONTEXTS - 1] of TJlsRegularContext;
    FRun: array [0 .. EOR_CONTEXTS - 1] of TJlsRunContext;
    FRunIndex: array [0 .. JLS_MAX_COMPONENTS_IN_SCAN - 1] of Integer;
    FPreviousLine: TArray<Integer>;
    FCurrentLine: TArray<Integer>;
    FLineLength: Integer;
    FWriter: TJlsBitWriter;
    FReader: TJlsBitReader;
    FRestartCounter: Integer;
    FOnLineDone: TJlsLineDoneEvent;
    FOnSampleDone: TJlsSampleDoneEvent;
    FCurY: Integer;
    FCurC: Integer;
    FLastInfo: TJlsDebugInfo;

    procedure ResetState;
    procedure ClearLines;
    procedure SwapLines;
    function Quantize(ADi: Integer): Integer;
    function ContextId(AQ1, AQ2, AQ3: Integer): Integer;
    function CorrectPrediction(AValue: Integer): Integer;
    function PredictedValue(ARA, ARB, ARC: Integer): Integer;
    function QuantizedError(AError: Integer): Integer;
    function Reconstruct(APredicted, AError: Integer): Integer;
    function ComputeKReg(const AContext: TJlsRegularContext): Integer;
    function ComputeKRun(const AContext: TJlsRunContext): Integer;
    function ErrorCorrection(const AContext: TJlsRegularContext; AK: Integer): Integer;
    procedure UpdateRegContext(var AContext: TJlsRegularContext; AError: Integer);
    procedure UpdateRunContext(var AContext: TJlsRunContext; AError, AMappedError: Integer);
    function RunContextMap(const AContext: TJlsRunContext; AError, AK: Integer): Boolean;
    function RunContextError(const AContext: TJlsRunContext; ATemp, AK: Integer): Integer;
    procedure EncodeMappedValue(AK, AMappedValue, ALimit: Integer);
    function DecodeMappedValue(AK, ALimit: Integer): Integer;
    function EncodeRegular(AContextId, AValue, APredicted: Integer): Integer;
    function DecodeRegular(AContextId, APredicted: Integer): Integer;
    procedure EncodeRunPixels(ARunLength: Integer; AEndOfLine: Boolean; ASlot: Integer);
    function DecodeRunPixels(APixelCount, ASlot: Integer): Integer;
    function EncodeRunInterruptionPixel(AValue, ARA, ARB, ASlot: Integer): Integer;
    function EncodeRunInterruptionComponent(AValue, ARA, ARB: Integer): Integer;
    function DecodeRunInterruptionPixel(ARA, ARB, ASlot: Integer): Integer;
    function DecodeRunInterruptionComponent(ARA, ARB: Integer): Integer;
    procedure EncodeRunInterruptionError(AContextIndex: Integer; AError: Integer; ASlot: Integer);
    function DecodeRunInterruptionError(AContextIndex: Integer; ASlot: Integer): Integer;
    procedure IncRunIndex(ASlot: Integer);
    procedure DecRunIndex(ASlot: Integer);
    procedure EncodeSampleLine(APrevious, ACurrent: PInteger; ASlot: Integer);
    procedure DecodeSampleLine(APrevious, ACurrent: PInteger; ASlot: Integer);
    procedure EncodeTupleLine;
    procedure DecodeTupleLine;
    function EncodeRunMode(AIndex: Integer; APrevious, ACurrent: PInteger; ASlot: Integer): Integer;
    function DecodeRunMode(AIndex: Integer; APrevious, ACurrent: PInteger; ASlot: Integer): Integer;
    function EncodeRunModeTuple(AIndex: Integer): Integer;
    function DecodeRunModeTuple(AIndex: Integer): Integer;
    procedure LoadSourceLine(ASource: PByte; AY, AScanComponent: Integer);
    procedure PrepareDecodeLine(AScanComponent: Integer);
    procedure StoreDestLine(ADest: PByte; AY, AScanComponent: Integer);
    procedure SequenceRestartEncode(AY: Integer);
    procedure SequenceRestartDecode(AY: Integer);
    function RowByteOffset(AY: Integer): Int64;
    function ReadSourceSample(ASource: PByte; ARowOffset, AX, AComponent: Integer): Integer;
    procedure WriteDestSample(ADest: PByte; ARowOffset, AX, AComponent, AValue: Integer);
  public
    constructor Create(const AParams: TJlsScanParams); virtual;
    procedure EncodeScan(ASource: PByte; AWriter: TJlsBitWriter);
    procedure DecodeScan(ADest: PByte; AReader: TJlsBitReader);
    { Optional diagnostics callback, see TJlsLineDoneEvent. }
    property OnLineDone: TJlsLineDoneEvent read FOnLineDone write FOnLineDone;
    { Optional diagnostics callback, see TJlsSampleDoneEvent. }
    property OnSampleDone: TJlsSampleDoneEvent read FOnSampleDone write FOnSampleDone;
    { Diagnostics snapshot of the most recently coded sample. }
    property LastInfo: TJlsDebugInfo read FLastInfo;
  end;

implementation

{ TJLSScanCodec }

constructor TJLSScanCodec.Create(const AParams: TJlsScanParams);
begin
  inherited Create;
  FParams := AParams;

  if (FParams.Width < 1) or (FParams.Width > 65535) or
     (FParams.Height < 1) or (FParams.Height > 65535) then
      JlsError('Invalid image dimensions');
  if (FParams.ComponentCount < 1) or (FParams.ComponentCount > JLS_MAX_COMPONENTS_IN_SCAN) then
      JlsError('Invalid scan component count');
  if (FParams.FrameComponentCount < FParams.ComponentCount) or
     (FParams.FrameComponentCount > 255) then
      JlsError('Invalid frame component count');
  if (FParams.BitsPerSample < JLS_MIN_BITS_PER_SAMPLE) or
     (FParams.BitsPerSample > JLS_MAX_BITS_PER_SAMPLE) then
      JlsError('Invalid bits per sample');
  if (FParams.MaxVal < 1) or (FParams.MaxVal > (1 shl FParams.BitsPerSample) - 1) then
      JlsError('MAXVAL does not fit the declared precision');
  if (FParams.NearLossless < 0) or
     (FParams.NearLossless > JlsComputeMaximumNearLossless(FParams.MaxVal)) then
      JlsError('NEAR is out of range for the active MAXVAL');
  if (FParams.InterleaveMode < PLANE_INT) or (FParams.InterleaveMode > PIXEL_INT) then
      JlsError('Invalid interleave mode');
  if (FParams.InterleaveMode <> PLANE_INT) and
     (FParams.ComponentCount <> FParams.FrameComponentCount) then
      JlsError('Interleaved scans must code all frame components');

  FRange := JlsComputeRange(FParams.MaxVal, FParams.NearLossless);
  FQbpp := JlsLog2Ceil(FRange);
  FLimit := JlsComputeLimit(FParams.BitsPerSample);

  if FParams.BitsPerSample > 8 then
      FBytesPerSample := 2
  else
      FBytesPerSample := 1;

  FLineLength := FParams.Width + 2;
  SetLength(FPreviousLine, FLineLength * FParams.ComponentCount);
  SetLength(FCurrentLine, FLineLength * FParams.ComponentCount);

  ClearLines;
  ResetState;
end;

procedure TJLSScanCodec.ResetState;
var
  i: Integer;
begin
  for i := 0 to CONTEXTS - 1 do
    begin
      FReg[i].A := JlsInitializationValueForA(FRange);
      FReg[i].B := 0;
      FReg[i].C := 0;
      FReg[i].N := 1;
    end;

  for i := 0 to EOR_CONTEXTS - 1 do
    begin
      FRun[i].RunInterruptionType := i;
      FRun[i].A := JlsInitializationValueForA(FRange);
      FRun[i].N := 1;
      FRun[i].NN := 0;
    end;

  for i := 0 to JLS_MAX_COMPONENTS_IN_SCAN - 1 do
      FRunIndex[i] := 0;

  { FRestartCounter is deliberately NOT reset here: ResetState is also called
    after every restart marker, where the marker sequence must keep advancing
    (RST0, RST1, ... RST7, RST0, ...).  It is initialised once per scan in
    EncodeScan/DecodeScan.  Resetting it here made every marker RST0, which a
    symmetric self test cannot detect but which makes the reference decoder
    reject the stream with "missing expected restart marker". }
end;

procedure TJLSScanCodec.ClearLines;
begin
  if Length(FPreviousLine) > 0 then
      FillChar(FPreviousLine[0], Length(FPreviousLine) * SizeOf(Integer), 0);
  if Length(FCurrentLine) > 0 then
      FillChar(FCurrentLine[0], Length(FCurrentLine) * SizeOf(Integer), 0);
end;

procedure TJLSScanCodec.SwapLines;
var
  Tmp: TArray<Integer>;
begin
  Tmp := FPreviousLine;
  FPreviousLine := FCurrentLine;
  FCurrentLine := Tmp;
end;

function TJLSScanCodec.Quantize(ADi: Integer): Integer;
begin
  Result := JlsQuantizeGradient(ADi, FParams.Threshold1, FParams.Threshold2,
    FParams.Threshold3, FParams.NearLossless);
end;

function TJLSScanCodec.ContextId(AQ1, AQ2, AQ3: Integer): Integer;
begin
  Result := JlsComputeContextId(AQ1, AQ2, AQ3);
end;

function TJLSScanCodec.CorrectPrediction(AValue: Integer): Integer;
begin
  { ISO/IEC 14495-1, A.6.1: the prediction is clipped to [0 .. MAXVAL]. }
  if AValue < 0 then
      Result := 0
  else if AValue > FParams.MaxVal then
      Result := FParams.MaxVal
  else
      Result := AValue;
end;

function TJLSScanCodec.PredictedValue(ARA, ARB, ARC: Integer): Integer;
begin
  Result := JlsComputePredictedValue(ARA, ARB, ARC);
end;

{
  ISO/IEC 14495-1, A.5.2 code segment A.12 plus the modulo reduction of A.4.5.
  For NEAR > 0 the error is quantized first; the reduction keeps the result in
  [-(RANGE div 2) .. (RANGE+1) div 2 - 1].
}
function TJLSScanCodec.QuantizedError(AError: Integer): Integer;
begin
  if FParams.NearLossless > 0 then
    begin
      if AError > 0 then
          Result := (AError + FParams.NearLossless) div (2 * FParams.NearLossless + 1)
      else
          Result := -((FParams.NearLossless - AError) div (2 * FParams.NearLossless + 1));
    end
  else
      Result := AError;

  if Result < 0 then
      Inc(Result, FRange);
  if Result >= (FRange + 1) div 2 then
      Dec(Result, FRange);
end;

{
  ISO/IEC 14495-1, A.6.2: inverse quantization, modulo reconstruction and the
  final clip to [0 .. MAXVAL].
}
function TJLSScanCodec.Reconstruct(APredicted, AError: Integer): Integer;
var
  V: Integer;
begin
  V := APredicted + AError * (2 * FParams.NearLossless + 1);
  if V < -FParams.NearLossless then
      Inc(V, FRange * (2 * FParams.NearLossless + 1))
  else if V > FParams.MaxVal + FParams.NearLossless then
      Dec(V, FRange * (2 * FParams.NearLossless + 1));
  Result := CorrectPrediction(V);
end;

function TJLSScanCodec.ComputeKReg(const AContext: TJlsRegularContext): Integer;
begin
  Result := 0;
  { ISO/IEC 14495-1, A.5.2 code segment A.14. }
  while (Int64(AContext.N) shl Result) < AContext.A do
    begin
      Inc(Result);
      if Result > JLS_MAX_K then
          JlsError('Golomb parameter exceeds the implementation limit');
    end;
end;

function TJLSScanCodec.ComputeKRun(const AContext: TJlsRunContext): Integer;
var
  Temp, NTest: Integer;
begin
  { ISO/IEC 14495-1, A.7.2 code segment A.20. }
  Temp := AContext.A + (AContext.N shr 1) * AContext.RunInterruptionType;
  NTest := AContext.N;
  Result := 0;
  while NTest < Temp do
    begin
      NTest := NTest shl 1;
      Inc(Result);
      if Result > JLS_MAX_K then
          JlsError('Golomb parameter exceeds the implementation limit');
    end;
end;

function TJLSScanCodec.ErrorCorrection(const AContext: TJlsRegularContext; AK: Integer): Integer;
begin
  { ISO/IEC 14495-1, A.5.2 code segment A.15.  The correction only applies when
    the Golomb parameter is zero AND lossless coding is used: with NEAR > 0 the
    quantisation already removes the bias, so CharLS tests `k | near_lossless`
    before applying the correction.  Both encoder and decoder must agree, so the
    NEAR term is checked here instead of at the call sites. }
  if (AK <> 0) or (FParams.NearLossless <> 0) then
      Result := 0
  else
      Result := JlsBitWiseSign(2 * AContext.B + AContext.N - 1);
end;

procedure TJLSScanCodec.UpdateRegContext(var AContext: TJlsRegularContext; AError: Integer);
const
  { ISO/IEC 14495-1 corruption guard: the statistics cannot exceed this bound. }
  STAT_LIMIT = 65536 * 256;
var
  Temp: Integer;
begin
  { ISO/IEC 14495-1, A.5.2 code segment A.12 (variables update) and A.13 (bias). }
  Inc(AContext.A, Abs(AError));
  Inc(AContext.B, AError * (2 * FParams.NearLossless + 1));

  if (AContext.A >= STAT_LIMIT) or (Abs(AContext.B) >= STAT_LIMIT) then
      JlsError('Context statistics out of range');

  if AContext.N = FParams.ResetValue then
    begin
      AContext.A := shr_c(AContext.A, 1);
      AContext.B := shr_c(AContext.B, 1);
      AContext.N := AContext.N shr 1;
    end;

  Inc(AContext.N);

  { The three branches below are exclusive and must not be merged: when B is
    already non-positive but B + N is positive, neither correction runs. }
  Temp := AContext.B + AContext.N;
  if Temp <= 0 then
    begin
      Inc(AContext.B, AContext.N);
      if AContext.B <= -AContext.N then
          AContext.B := -AContext.N + 1;
      if AContext.C > MIN_C then
          Dec(AContext.C);
    end
  else if AContext.B > 0 then
    begin
      Dec(AContext.B, AContext.N);
      if AContext.B > 0 then
          AContext.B := 0;
      if AContext.C < MAX_C then
          Inc(AContext.C);
    end;
end;

procedure TJLSScanCodec.UpdateRunContext(var AContext: TJlsRunContext; AError, AMappedError: Integer);
begin
  { ISO/IEC 14495-1, A.7.2 code segment A.21. }
  if AError < 0 then
      Inc(AContext.NN);
  Inc(AContext.A, (AMappedError + 1 - AContext.RunInterruptionType) shr 1);

  if AContext.N = FParams.ResetValue then
    begin
      AContext.A := AContext.A shr 1;
      AContext.N := AContext.N shr 1;
      AContext.NN := AContext.NN shr 1;
    end;

  Inc(AContext.N);
end;

function TJLSScanCodec.RunContextMap(const AContext: TJlsRunContext; AError, AK: Integer): Boolean;
begin
  { ISO/IEC 14495-1, A.7.2 code segment A.22. }
  Result := False;
  if (AK = 0) and (AError > 0) and (2 * AContext.NN < AContext.N) then
      Result := True
  else if (AError < 0) and (2 * AContext.NN >= AContext.N) then
      Result := True
  else if (AError < 0) and (AK <> 0) then
      Result := True;
end;

function TJLSScanCodec.RunContextError(const AContext: TJlsRunContext; ATemp, AK: Integer): Integer;
var
  Map: Integer;
  AbsValue: Integer;
begin
  { ISO/IEC 14495-1, A.7.2 code segment A.19. }
  Map := ATemp and 1;
  AbsValue := (ATemp + Map) shr 1;
  if ((AK <> 0) or (2 * AContext.NN >= AContext.N)) = (Map <> 0) then
      Result := -AbsValue
  else
      Result := AbsValue;
end;

{
  ISO/IEC 14495-1, A.4.5 code segment A.6 with the escape of A.4.5 step 3.
  AMappedValue uses a Golomb-Rice code of parameter AK while the unary part stays
  below LIMIT - qbpp - 1; above that a fixed length escape is written.
}
procedure TJLSScanCodec.EncodeMappedValue(AK, AMappedValue, ALimit: Integer);
var
  HighBits, GLimit: Integer;
begin
  HighBits := AMappedValue shr AK;
  GLimit := ALimit - FQbpp - 1;

  if GLimit < 1 then
      JlsError('Invalid Golomb escape limit');

  if HighBits < GLimit then
    begin
      FWriter.PutZeros(HighBits);
      FWriter.PutBits(1, 1);
      if AK > 0 then
          FWriter.PutBits(Cardinal(AMappedValue) and ((Cardinal(1) shl AK) - 1), AK);
    end
  else
    begin
      FWriter.PutZeros(GLimit);
      FWriter.PutBits(1, 1);
      FWriter.PutBits(Cardinal(AMappedValue - 1) and ((Cardinal(1) shl FQbpp) - 1), FQbpp);
    end;
end;

function TJLSScanCodec.DecodeMappedValue(AK, ALimit: Integer): Integer;
var
  Unary: Integer;
begin
  if ALimit - FQbpp - 1 < 1 then
      JlsError('Invalid Golomb escape limit');

  Unary := FReader.ReadUnaryCode;
  if Unary < ALimit - FQbpp - 1 then
    begin
      if AK = 0 then
          Result := Unary
      else
          Result := (Unary shl AK) + FReader.ReadValue(AK);
    end
  else
      Result := FReader.ReadValue(FQbpp) + 1;
end;

{
  Regular mode encoding, ISO/IEC 14495-1, A.3.5 / A.4.5.
  Returns the reconstructed sample, which differs from AValue when NEAR > 0.
}
function TJLSScanCodec.EncodeRegular(AContextId, AValue, APredicted: Integer): Integer;
var
  Sign, K, Predicted, ErrorValue, MappedError: Integer;
  Context: PJlsRegularContext;
begin
  Sign := JlsBitWiseSign(AContextId);
  Context := @FReg[JlsApplySignForIndex(AContextId, Sign)];

  K := ComputeKReg(Context^);
  Predicted := CorrectPrediction(APredicted + JlsApplySign(Context^.C, Sign));

  ErrorValue := QuantizedError(JlsApplySign(AValue - Predicted, Sign));
  MappedError := JlsMapErrorValue(ErrorCorrection(Context^, K) xor ErrorValue);

  FLastInfo.RunMode := False;
  FLastInfo.ContextId := AContextId;
  FLastInfo.Sign := Sign;
  FLastInfo.K := K;
  FLastInfo.Predicted := Predicted;
  FLastInfo.SampleValue := AValue;
  FLastInfo.ErrorValue := ErrorValue;
  FLastInfo.MappedError := MappedError;
  FLastInfo.RunLength := 0;
  FLastInfo.BitsStart := FWriter.BitsWritten;

  EncodeMappedValue(K, MappedError, FLimit);
  UpdateRegContext(Context^, ErrorValue);

  FLastInfo.BitsEnd := FWriter.BitsWritten;

  Result := Reconstruct(Predicted, JlsApplySign(ErrorValue, Sign));
end;

function TJLSScanCodec.DecodeRegular(AContextId, APredicted: Integer): Integer;
var
  Sign, K, Predicted, MappedError, ErrorValue: Integer;
  Context: PJlsRegularContext;
begin
  Sign := JlsBitWiseSign(AContextId);
  Context := @FReg[JlsApplySignForIndex(AContextId, Sign)];

  K := ComputeKReg(Context^);
  Predicted := CorrectPrediction(APredicted + JlsApplySign(Context^.C, Sign));

  FLastInfo.RunMode := False;
  FLastInfo.ContextId := AContextId;
  FLastInfo.Sign := Sign;
  FLastInfo.K := K;
  FLastInfo.Predicted := Predicted;
  FLastInfo.RunLength := 0;
  FLastInfo.BitsStart := FReader.BitsRead;

  MappedError := DecodeMappedValue(K, FLimit);
  ErrorValue := JlsUnmapErrorValue(MappedError);
  if K = 0 then
      ErrorValue := ErrorValue xor ErrorCorrection(Context^, K);
  if Abs(ErrorValue) > 65535 then
      JlsError('Decoded prediction error is out of range');

  FLastInfo.BitsEnd := FReader.BitsRead;
  FLastInfo.ErrorValue := ErrorValue;
  FLastInfo.MappedError := MappedError;

  UpdateRegContext(Context^, ErrorValue);

  ErrorValue := JlsApplySign(ErrorValue, Sign);
  Result := Reconstruct(Predicted, ErrorValue);
  FLastInfo.SampleValue := Result;
end;

procedure TJLSScanCodec.IncRunIndex(ASlot: Integer);
begin
  if FRunIndex[ASlot] < JLS_RUN_INDEX_MAX then
      Inc(FRunIndex[ASlot]);
end;

procedure TJLSScanCodec.DecRunIndex(ASlot: Integer);
begin
  if FRunIndex[ASlot] > 0 then
      Dec(FRunIndex[ASlot]);
end;

{
  ISO/IEC 14495-1, A.7.1 code segment A.18: codes the length of a run.
  AEndOfLine selects the "run reaches the end of the line" form; otherwise the
  run is known to be terminated by a sample that differs by more than NEAR.
}
procedure TJLSScanCodec.EncodeRunPixels(ARunLength: Integer; AEndOfLine: Boolean; ASlot: Integer);
var
  J: Integer;
begin
  while ARunLength >= (1 shl JLS_J[FRunIndex[ASlot]]) do
    begin
      FWriter.PutBits(1, 1);
      Dec(ARunLength, 1 shl JLS_J[FRunIndex[ASlot]]);
      IncRunIndex(ASlot);
    end;

  J := JLS_J[FRunIndex[ASlot]];
  if AEndOfLine then
    begin
      if ARunLength <> 0 then
          FWriter.PutBits(1, 1);
    end
  else
      FWriter.PutBits(Cardinal(ARunLength), J + 1);
end;

function TJLSScanCodec.DecodeRunPixels(APixelCount, ASlot: Integer): Integer;
var
  Index, Count, J: Integer;
begin
  Index := 0;
  while FReader.ReadBit <> 0 do
    begin
      J := JLS_J[FRunIndex[ASlot]];
      Count := 1 shl J;
      if Count > APixelCount - Index then
          Count := APixelCount - Index;
      Inc(Index, Count);
      if Count = (1 shl J) then
          IncRunIndex(ASlot);
      if Index = APixelCount then
          Break;
    end;

  if Index <> APixelCount then
    begin
      J := JLS_J[FRunIndex[ASlot]];
      if J > 0 then
          Inc(Index, FReader.ReadValue(J));
    end;

  if Index > APixelCount then
      JlsError('Run length exceeds the coded line');

  Result := Index;
end;

procedure TJLSScanCodec.EncodeRunInterruptionError(AContextIndex: Integer; AError: Integer; ASlot: Integer);
var
  Context: PJlsRunContext;
  K, MappedError: Integer;
begin
  { ISO/IEC 14495-1, A.7.2 code segment A.21. }
  Context := @FRun[AContextIndex];
  K := ComputeKRun(Context^);
  MappedError := 2 * Abs(AError) - Context^.RunInterruptionType -
    Ord(RunContextMap(Context^, AError, K));

  EncodeMappedValue(K, MappedError, FLimit - JLS_J[FRunIndex[ASlot]] - 1);
  UpdateRunContext(Context^, AError, MappedError);
end;

function TJLSScanCodec.DecodeRunInterruptionError(AContextIndex: Integer; ASlot: Integer): Integer;
var
  Context: PJlsRunContext;
  K, MappedError, Temp: Integer;
begin
  { ISO/IEC 14495-1, A.7.2 code segments A.19 and A.21. }
  Context := @FRun[AContextIndex];
  K := ComputeKRun(Context^);
  MappedError := DecodeMappedValue(K, FLimit - JLS_J[FRunIndex[ASlot]] - 1);
  Temp := MappedError + Context^.RunInterruptionType;
  Result := RunContextError(Context^, Temp, K);
  UpdateRunContext(Context^, Result, MappedError);
end;

function TJLSScanCodec.EncodeRunInterruptionPixel(AValue, ARA, ARB, ASlot: Integer): Integer;
var
  Sign, ErrorValue: Integer;
begin
  if Abs(ARA - ARB) <= FParams.NearLossless then
    begin
      ErrorValue := QuantizedError(AValue - ARA);
      EncodeRunInterruptionError(1, ErrorValue, ASlot);
      Result := Reconstruct(ARA, ErrorValue);
    end
  else
    begin
      { The run is interrupted by a sample that is not close to Rb; the error is
        measured against Rb and normalized with the sign of (Rb - Ra). }
      Sign := JlsSign(ARB - ARA);
      ErrorValue := QuantizedError((AValue - ARB) * Sign);
      EncodeRunInterruptionError(0, ErrorValue, ASlot);
      Result := Reconstruct(ARB, ErrorValue * Sign);
    end;
end;

function TJLSScanCodec.EncodeRunInterruptionComponent(AValue, ARA, ARB: Integer): Integer;
var
  Sign, ErrorValue: Integer;
begin
  { Multi component scans always use run interruption context 0, see
    ISO/IEC 14495-1, A.7.2. }
  Sign := JlsSign(ARB - ARA);
  ErrorValue := QuantizedError((AValue - ARB) * Sign);
  EncodeRunInterruptionError(0, ErrorValue, 0);
  Result := Reconstruct(ARB, ErrorValue * Sign);
end;

function TJLSScanCodec.DecodeRunInterruptionPixel(ARA, ARB, ASlot: Integer): Integer;
var
  Sign, ErrorValue: Integer;
begin
  if Abs(ARA - ARB) <= FParams.NearLossless then
    begin
      ErrorValue := DecodeRunInterruptionError(1, ASlot);
      Result := Reconstruct(ARA, ErrorValue);
    end
  else
    begin
      Sign := JlsSign(ARB - ARA);
      ErrorValue := DecodeRunInterruptionError(0, ASlot);
      Result := Reconstruct(ARB, ErrorValue * Sign);
    end;
end;

function TJLSScanCodec.DecodeRunInterruptionComponent(ARA, ARB: Integer): Integer;
var
  Sign, ErrorValue: Integer;
begin
  Sign := JlsSign(ARB - ARA);
  ErrorValue := DecodeRunInterruptionError(0, 0);
  Result := Reconstruct(ARB, ErrorValue * Sign);
end;

{ ---------------------------------------------------------------------------
  Line level coding.  APrevious points to the virtual line of the previous row,
  ACurrent to the line that is being coded; index 0 and Width+1 are the virtual
  edge samples. }

procedure TJLSScanCodec.EncodeSampleLine(APrevious, ACurrent: PInteger; ASlot: Integer);
var
  Index, RA, RB, RC, RD, QS: Integer;
begin
  Index := 1;
  while Index <= FParams.Width do
    begin
      RA := ACurrent[Index - 1];
      RB := APrevious[Index];
      RC := APrevious[Index - 1];
      RD := APrevious[Index + 1];

      QS := ContextId(Quantize(RD - RB), Quantize(RB - RC), Quantize(RC - RA));
      if QS <> 0 then
        begin
          ACurrent[Index] := EncodeRegular(QS, ACurrent[Index], PredictedValue(RA, RB, RC));
          Inc(Index);
        end
      else
          Inc(Index, EncodeRunMode(Index, APrevious, ACurrent, ASlot));

      if Assigned(FOnSampleDone) then
          FOnSampleDone(FCurY, FCurC, Index - 1);
    end;
end;

procedure TJLSScanCodec.DecodeSampleLine(APrevious, ACurrent: PInteger; ASlot: Integer);
var
  Index, RA, RB, RC, RD, QS: Integer;
begin
  Index := 1;
  while Index <= FParams.Width do
    begin
      RA := ACurrent[Index - 1];
      RB := APrevious[Index];
      RC := APrevious[Index - 1];
      RD := APrevious[Index + 1];

      QS := ContextId(Quantize(RD - RB), Quantize(RB - RC), Quantize(RC - RA));
      if QS <> 0 then
        begin
          ACurrent[Index] := DecodeRegular(QS, PredictedValue(RA, RB, RC));
          Inc(Index);
        end
      else
          Inc(Index, DecodeRunMode(Index, APrevious, ACurrent, ASlot));

      if Assigned(FOnSampleDone) then
          FOnSampleDone(FCurY, FCurC, Index - 1);
    end;
end;

function TJLSScanCodec.EncodeRunMode(AIndex: Integer; APrevious, ACurrent: PInteger; ASlot: Integer): Integer;
var
  CountRemain, RA, RunLength: Integer;
begin
  CountRemain := FParams.Width - (AIndex - 1);
  RA := ACurrent[AIndex - 1];
  RunLength := 0;

  while RunLength < CountRemain do
    begin
      if Abs(ACurrent[AIndex + RunLength] - RA) > FParams.NearLossless then
          Break;
      ACurrent[AIndex + RunLength] := RA;
      Inc(RunLength);
    end;

  FLastInfo.RunMode := True;
  FLastInfo.ContextId := Ord(RunLength <> CountRemain);
  FLastInfo.Sign := 0;
  FLastInfo.K := ComputeKRun(FRun[0]);
  FLastInfo.Predicted := RA;
  FLastInfo.SampleValue := ACurrent[AIndex + RunLength];
  FLastInfo.RunLength := RunLength;
  FLastInfo.BitsStart := FWriter.BitsWritten;

  EncodeRunPixels(RunLength, RunLength = CountRemain, ASlot);

  if RunLength = CountRemain then
    begin
      FLastInfo.BitsEnd := FWriter.BitsWritten;
      Exit(RunLength);
    end;

  ACurrent[AIndex + RunLength] :=
    EncodeRunInterruptionPixel(ACurrent[AIndex + RunLength], RA, APrevious[AIndex + RunLength], ASlot);
  DecRunIndex(ASlot);
  FLastInfo.BitsEnd := FWriter.BitsWritten;
  Result := RunLength + 1;
end;

function TJLSScanCodec.DecodeRunMode(AIndex: Integer; APrevious, ACurrent: PInteger; ASlot: Integer): Integer;
var
  CountRemain, RA, RunLength, i: Integer;
begin
  CountRemain := FParams.Width - (AIndex - 1);
  RA := ACurrent[AIndex - 1];

  FLastInfo.RunMode := True;
  FLastInfo.Sign := 0;
  FLastInfo.K := ComputeKRun(FRun[0]);
  FLastInfo.Predicted := RA;
  FLastInfo.BitsStart := FReader.BitsRead;

  RunLength := DecodeRunPixels(CountRemain, ASlot);
  for i := 0 to RunLength - 1 do
      ACurrent[AIndex + i] := RA;

  FLastInfo.RunLength := RunLength;
  FLastInfo.ContextId := Ord(RunLength <> CountRemain);
  FLastInfo.SampleValue := ACurrent[AIndex];

  if RunLength = CountRemain then
    begin
      FLastInfo.BitsEnd := FReader.BitsRead;
      Exit(RunLength);
    end;

  ACurrent[AIndex + RunLength] :=
    DecodeRunInterruptionPixel(RA, APrevious[AIndex + RunLength], ASlot);
  DecRunIndex(ASlot);
  FLastInfo.BitsEnd := FReader.BitsRead;
  FLastInfo.SampleValue := ACurrent[AIndex + RunLength];
  Result := RunLength + 1;
end;

{ ---------------------------------------------------------------------------
  Sample interleaved (PIXEL_INT) coding: every position codes all components. }

function TJLSScanCodec.EncodeRunModeTuple(AIndex: Integer): Integer;
var
  CountRemain, RunLength, c, i: Integer;
  RA: array [0 .. JLS_MAX_COMPONENTS_IN_SCAN - 1] of Integer;
  IsNear: Boolean;
begin
  CountRemain := FParams.Width - (AIndex - 1);
  for c := 0 to FParams.ComponentCount - 1 do
      RA[c] := FCurrentLine[c * FLineLength + AIndex - 1];

  RunLength := 0;
  while RunLength < CountRemain do
    begin
      IsNear := True;
      for c := 0 to FParams.ComponentCount - 1 do
          if Abs(FCurrentLine[c * FLineLength + AIndex + RunLength] - RA[c]) > FParams.NearLossless then
            begin
              IsNear := False;
              Break;
            end;

      if not IsNear then
          Break;

      for c := 0 to FParams.ComponentCount - 1 do
          FCurrentLine[c * FLineLength + AIndex + RunLength] := RA[c];
      Inc(RunLength);
    end;

  EncodeRunPixels(RunLength, RunLength = CountRemain, 0);

  if RunLength = CountRemain then
      Exit(RunLength);

  for c := 0 to FParams.ComponentCount - 1 do
    begin
      i := c * FLineLength + AIndex + RunLength;
      FCurrentLine[i] := EncodeRunInterruptionComponent(FCurrentLine[i], RA[c], FPreviousLine[i]);
    end;

  DecRunIndex(0);
  Result := RunLength + 1;
end;

function TJLSScanCodec.DecodeRunModeTuple(AIndex: Integer): Integer;
var
  CountRemain, RunLength, c, i: Integer;
  RA: array [0 .. JLS_MAX_COMPONENTS_IN_SCAN - 1] of Integer;
begin
  CountRemain := FParams.Width - (AIndex - 1);
  for c := 0 to FParams.ComponentCount - 1 do
      RA[c] := FCurrentLine[c * FLineLength + AIndex - 1];

  RunLength := DecodeRunPixels(CountRemain, 0);
  for c := 0 to FParams.ComponentCount - 1 do
    for i := 0 to RunLength - 1 do
        FCurrentLine[c * FLineLength + AIndex + i] := RA[c];

  if RunLength = CountRemain then
      Exit(RunLength);

  for c := 0 to FParams.ComponentCount - 1 do
    begin
      i := c * FLineLength + AIndex + RunLength;
      FCurrentLine[i] := DecodeRunInterruptionComponent(RA[c], FPreviousLine[i]);
    end;

  DecRunIndex(0);
  Result := RunLength + 1;
end;

{
  Sample interleaved (PIXEL_INT) coding.

  When at least one component has a non-zero context id the whole pixel is coded
  in regular mode; a component whose own context id is zero is then coded in
  context 0, exactly like the reference implementation.
}
procedure TJLSScanCodec.EncodeTupleLine;
var
  Index, RA, RB, RC, RD, QS, c, Sum: Integer;
  Q: array [0 .. JLS_MAX_COMPONENTS_IN_SCAN - 1] of Integer;
begin
  Index := 1;
  while Index <= FParams.Width do
    begin
      Sum := 0;
      for c := 0 to FParams.ComponentCount - 1 do
        begin
          RA := FCurrentLine[c * FLineLength + Index - 1];
          RB := FPreviousLine[c * FLineLength + Index];
          RC := FPreviousLine[c * FLineLength + Index - 1];
          RD := FPreviousLine[c * FLineLength + Index + 1];
          Q[c] := ContextId(Quantize(RD - RB), Quantize(RB - RC), Quantize(RC - RA));
          Inc(Sum, Abs(Q[c]));
        end;

      if Sum = 0 then
          Inc(Index, EncodeRunModeTuple(Index))
      else
        begin
          for c := 0 to FParams.ComponentCount - 1 do
            begin
              RA := FCurrentLine[c * FLineLength + Index - 1];
              RB := FPreviousLine[c * FLineLength + Index];
              RC := FPreviousLine[c * FLineLength + Index - 1];
              FCurrentLine[c * FLineLength + Index] :=
                EncodeRegular(Q[c], FCurrentLine[c * FLineLength + Index],
                  PredictedValue(RA, RB, RC));
            end;
          Inc(Index);
        end;
    end;
end;

procedure TJLSScanCodec.DecodeTupleLine;
var
  Index, RA, RB, RC, RD, QS, c, Sum: Integer;
  Q: array [0 .. JLS_MAX_COMPONENTS_IN_SCAN - 1] of Integer;
begin
  Index := 1;
  while Index <= FParams.Width do
    begin
      Sum := 0;
      for c := 0 to FParams.ComponentCount - 1 do
        begin
          RA := FCurrentLine[c * FLineLength + Index - 1];
          RB := FPreviousLine[c * FLineLength + Index];
          RC := FPreviousLine[c * FLineLength + Index - 1];
          RD := FPreviousLine[c * FLineLength + Index + 1];
          Q[c] := ContextId(Quantize(RD - RB), Quantize(RB - RC), Quantize(RC - RA));
          Inc(Sum, Abs(Q[c]));
        end;

      if Sum = 0 then
          Inc(Index, DecodeRunModeTuple(Index))
      else
        begin
          for c := 0 to FParams.ComponentCount - 1 do
            begin
              RA := FCurrentLine[c * FLineLength + Index - 1];
              RB := FPreviousLine[c * FLineLength + Index];
              RC := FPreviousLine[c * FLineLength + Index - 1];
              FCurrentLine[c * FLineLength + Index] :=
                DecodeRegular(Q[c], PredictedValue(RA, RB, RC));
            end;
          Inc(Index);
        end;
    end;
end;

{ ---------------------------------------------------------------------------
  Buffer access }

function TJLSScanCodec.RowByteOffset(AY: Integer): Int64;
begin
  Result := Int64(AY) * Int64(FParams.Width) * Int64(FParams.FrameComponentCount) * FBytesPerSample;
end;

function TJLSScanCodec.ReadSourceSample(ASource: PByte; ARowOffset, AX, AComponent: Integer): Integer;
var
  Offset: Int64;
begin
  Offset := ARowOffset + Int64(AX * FParams.FrameComponentCount + AComponent) * FBytesPerSample;
  if FBytesPerSample = 1 then
      Result := PByte(NativeUInt(ASource) + NativeUInt(Offset))^
  else
      Result := PWord(NativeUInt(ASource) + NativeUInt(Offset))^;
end;

procedure TJLSScanCodec.WriteDestSample(ADest: PByte; ARowOffset, AX, AComponent, AValue: Integer);
var
  Offset: Int64;
begin
  Offset := ARowOffset + Int64(AX * FParams.FrameComponentCount + AComponent) * FBytesPerSample;
  if FBytesPerSample = 1 then
      PByte(NativeUInt(ADest) + NativeUInt(Offset))^ := Byte(AValue)
  else
      PWord(NativeUInt(ADest) + NativeUInt(Offset))^ := Word(AValue);
end;

procedure TJLSScanCodec.LoadSourceLine(ASource: PByte; AY, AScanComponent: Integer);
var
  RowOffset: Int64;
  x, c, FrameComponent: Integer;
begin
  c := AScanComponent;
  FrameComponent := FParams.ComponentIndex[c];
  RowOffset := RowByteOffset(AY);

  for x := 0 to FParams.Width - 1 do
      FCurrentLine[c * FLineLength + 1 + x] :=
        ReadSourceSample(ASource, RowOffset, x, FrameComponent);

  FCurrentLine[c * FLineLength] := FPreviousLine[c * FLineLength + 1];
  FPreviousLine[c * FLineLength + FParams.Width + 1] := FPreviousLine[c * FLineLength + FParams.Width];
end;

procedure TJLSScanCodec.PrepareDecodeLine(AScanComponent: Integer);
begin
  FCurrentLine[AScanComponent * FLineLength] := FPreviousLine[AScanComponent * FLineLength + 1];
  FPreviousLine[AScanComponent * FLineLength + FParams.Width + 1] :=
    FPreviousLine[AScanComponent * FLineLength + FParams.Width];
end;

procedure TJLSScanCodec.StoreDestLine(ADest: PByte; AY, AScanComponent: Integer);
var
  RowOffset: Int64;
  x, c, FrameComponent: Integer;
begin
  c := AScanComponent;
  FrameComponent := FParams.ComponentIndex[c];
  RowOffset := RowByteOffset(AY);

  for x := 0 to FParams.Width - 1 do
      WriteDestSample(ADest, RowOffset, x, FrameComponent, FCurrentLine[c * FLineLength + 1 + x]);
end;

{ ---------------------------------------------------------------------------
  Restart markers }

procedure TJLSScanCodec.SequenceRestartEncode(AY: Integer);
begin
  if (FParams.RestartInterval > 0) and (AY > 0) and
     ((AY mod FParams.RestartInterval) = 0) then
    begin
      FWriter.WriteMarker(JPEGLS_MARKER_RSTm + Word(FRestartCounter and 7));
      Inc(FRestartCounter);
      ResetState;
      ClearLines;
    end;
end;

procedure TJLSScanCodec.SequenceRestartDecode(AY: Integer);
begin
  if (FParams.RestartInterval > 0) and (AY > 0) and
     ((AY mod FParams.RestartInterval) = 0) then
    begin
      if not FReader.ConsumeRestartMarker(JPEGLS_MARKER_RSTm + Word(FRestartCounter and 7)) then
          JlsError('Restart marker missing or out of sequence');
      Inc(FRestartCounter);
      ResetState;
      ClearLines;
    end;
end;

{ ---------------------------------------------------------------------------
  Public scan interface }

procedure TJLSScanCodec.EncodeScan(ASource: PByte; AWriter: TJlsBitWriter);
var
  y, c, Slot: Integer;
begin
  FWriter := AWriter;
  ResetState;
  ClearLines;
  { The restart marker sequence starts at RST0 for every scan. }
  FRestartCounter := 0;

  for y := 0 to FParams.Height - 1 do
    begin
      SequenceRestartEncode(y);
      SwapLines;

      case FParams.InterleaveMode of
        PLANE_INT, LINE_INT:
          for c := 0 to FParams.ComponentCount - 1 do
            begin
              LoadSourceLine(ASource, y, c);
              if FParams.InterleaveMode = LINE_INT then
                  Slot := c
              else
                  Slot := 0;
              FCurY := y;
              FCurC := c;
              EncodeSampleLine(@FPreviousLine[c * FLineLength], @FCurrentLine[c * FLineLength], Slot);
              if Assigned(FOnLineDone) then
                  FOnLineDone(y, c);
            end;
      else
        begin
          for c := 0 to FParams.ComponentCount - 1 do
              LoadSourceLine(ASource, y, c);
          EncodeTupleLine;
          if Assigned(FOnLineDone) then
              FOnLineDone(y, 0);
        end;
      end;
    end;
end;

procedure TJLSScanCodec.DecodeScan(ADest: PByte; AReader: TJlsBitReader);
var
  y, c, Slot: Integer;
begin
  FReader := AReader;
  ResetState;
  ClearLines;
  { The restart marker sequence starts at RST0 for every scan. }
  FRestartCounter := 0;
  for y := 0 to FParams.Height - 1 do
    begin
      SequenceRestartDecode(y);
      SwapLines;

      case FParams.InterleaveMode of
        PLANE_INT, LINE_INT:
          for c := 0 to FParams.ComponentCount - 1 do
            begin
              PrepareDecodeLine(c);
              if FParams.InterleaveMode = LINE_INT then
                  Slot := c
              else
                  Slot := 0;
              FCurY := y;
              FCurC := c;
              DecodeSampleLine(@FPreviousLine[c * FLineLength], @FCurrentLine[c * FLineLength], Slot);
              StoreDestLine(ADest, y, c);
              if Assigned(FOnLineDone) then
                  FOnLineDone(y, c);
            end;
      else
        begin
          for c := 0 to FParams.ComponentCount - 1 do
              PrepareDecodeLine(c);
          DecodeTupleLine;
          for c := 0 to FParams.ComponentCount - 1 do
              StoreDestLine(ADest, y, c);
          if Assigned(FOnLineDone) then
              FOnLineDone(y, 0);
        end;
      end;
    end;
end;

end.
