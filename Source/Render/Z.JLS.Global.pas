{
  Z.JLS.Global - shared definitions for the JPEG-LS (ISO/IEC 14495-1) codec.

  The Z.JLS.* family implements the JPEG-LS baseline (lossless and near-lossless)
  codec used by Z.MemoryRaster.  This unit is the common denominator:

    * the public parameter records of the codec API,
    * legacy constants kept for source compatibility with the 2017 port,
    * the arithmetic helpers that implement the normative formulas of the standard
      (gradient quantization, MED prediction, context identification, error mapping,
      default coding parameters, ...).

  Every formula below was taken from ISO/IEC 14495-1 and cross-checked against the
  CharLS reference implementation shipped in X:\Render\charls.  Do not change a
  formula without re-running the interop tests in X:\Render\JLS\tests.

  Sample representation inside the codec is a plain 32-bit Integer holding a value
  in [0 .. MaximumSampleValue].  This keeps the arithmetic free of overflow and
  avoids the Word masking bugs of the original implementation.
}
unit Z.JLS.Global;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  // SysUtils is required for the Exception class: FPC declares Exception there,
  // not in the System unit (Delphi declares it in System). Without it the unit
  // fails to compile from scratch with "Identifier not found Exception".
  //
  // Only light weight units are referenced on purpose.  A JPeg-LS codec has no
  // business pulling in the geometry / parser / data engine layers: it keeps the
  // codec independent and, on FPC 3.2.2, it also avoids triggering the compiler
  // defect that appears when Z.Geometry2D is rebuilt as a dependency (see
  // X:\Render\JLS\tests\BUILD_NOTES.txt).
  SysUtils,
  Z.Core, Z.PascalStrings, Z.UPascalStrings;

const
  { ---------------------------------------------------------------------------
    Legacy constants of the 2017 port.  They are kept because third party code
    may reference them; the new implementation derives the same values through
    the helper functions declared below. }
  JPEGLSVERSION = 'V.2.3';
  MAX_COMPONENTS = 6;
  MAX_SCANS = MAX_COMPONENTS;
  First = 1;
  { Interleave modes as stored in the SOS marker (ISO/IEC 14495-1, C.2.3). }
  PLANE_INT = 0;
  LINE_INT = 1;
  PIXEL_INT = 2;
  DEFAULT_COLOR_MODE = LINE_INT;

  DEF_NEAR = 0;
  DEF_ALPHA = 255;
  BASIC_T1 = 3;
  BASIC_T2 = 7;
  BASIC_T3 = 21;
  CONTEXTS1 = (9 * 9 * 9);          { 729 raw triples }
  CONTEXTS = ((CONTEXTS1 + 1) div 2); { 365 regular mode contexts }
  EOR_CONTEXTS = 2;                  { 2 run interruption contexts }
  TOT_CONTEXTS = (CONTEXTS + EOR_CONTEXTS);
  EOR_0 = CONTEXTS;
  DEFAULT_RESET = 64;
  MINRESET = 3;
  MAX_C = 127;
  MIN_C = -128;

  { Implementation limits. }
  JLS_MAX_COMPONENTS_IN_SCAN = 4;   { ISO 10918-1, B.2.3 }
  JLS_MAX_BITS_PER_SAMPLE = 16;
  JLS_MIN_BITS_PER_SAMPLE = 2;
  JLS_MAX_NEAR = 255;
  JLS_MAX_K = 31;                   { theoretical Golomb parameter limit }

  plane_int_string = 'plane by plane';
  line_int_string = 'line intlv';
  pixel_int_string = 'sample intlv';

type
  Pixel = Word;
  ppixel = ^Pixel;
  Int = Integer;
  pint = ^Int;
  int64_t = Int64;
  uint32_t = Cardinal;

  TByteArray = array [0 .. MaxInt div SizeOf(Byte) - 1] of Byte;
  PByteArray = ^TByteArray;

  TWordArray = array [0 .. MaxInt div SizeOf(Word) - 1] of Word;
  pwordarray = ^TWordArray;

  IntArrayAccess = array [0 .. MaxInt div SizeOf(Int) - 1] of Int;
  ByteArrayAccess = array [0 .. MaxInt - 1] of Byte;

  PIntArrayAccess = ^IntArrayAccess;
  PByteArrayAccess = ^ByteArrayAccess;
  size_t = Cardinal;
  uint = Cardinal;
  short = SmallInt;
  long = longint;
  ulong = nativeUInt;
  TBytes = array of Byte;

  {
    TJlsCustomParameters - the JPEG-LS preset coding parameters as defined in
    ISO/IEC 14495-1, C.2.4.1.1.  A value of 0 means "use the default for the
    active MAXVAL/NEAR combination".
  }
  TJlsCustomParameters = record
    MaxVal: Integer;
    t1: Integer;
    t2: Integer;
    t3: Integer;
    Reset: Integer;
  end;

  PJlsParameters = ^TJlsParameters;

  {
    TJlsParameters - the public description of an image buffer.

    The layout of the sample buffer is fixed: pixel-interleaved, row-major,
    Components samples per pixel, native endian 16-bit samples when
    BitsPerSample > 8 and plain bytes otherwise.  The same layout is used for
    input of the encoder and output of the decoder regardless of the interleave
    mode that is stored inside the bit stream.
  }
  TJlsParameters = record
    width: Integer;
    height: Integer;
    BitsPerSample: Integer;
    Components: Integer;
    AllowedLossyError: Integer;
    Custom: TJlsCustomParameters;
  end;

  { Raised for every bit stream / parameter error detected by the codec. }
  EJlsError = class(Exception);

  { Raises EJlsError. Declared in the interface because Z.JLS.BitIO and the other
    codec units need it; it used to live only in the implementation, which made
    the whole Z.JLS.* family uncompilable from source. }
  procedure JlsError(const Msg: string);

  { Legacy helpers of the 2017 port, still part of the public surface. }
  procedure error(Msg: string);
  function safealloc(Size: size_t): Pointer;
  function safecalloc(numels, Size: size_t): Pointer;
  function IsTrue(AValue: Integer): Boolean;
  function Bool_c(AValue: Boolean): Integer;
  function ENDIAN8(x: Word): Byte;
  function ENDIAN16(x: Word): Word;
  function predict(rb, RA, RC: Word): Word;
  function shr_c(Value: Int64; ShiftBits: Integer): Int64; overload;
  function shr_c(Value: Cardinal; ShiftBits: Integer): Cardinal; overload;
  function shr_c(Value: Integer; ShiftBits: Integer): Integer; overload;
  function shr_c(Value: UInt64; ShiftBits: Integer): UInt64; overload;

  { Normative arithmetic of ISO/IEC 14495-1, shared by the whole codec. }
  function JlsClamp(Value, MinValue, MaxValue: Integer): Integer;
  function JlsMin(A, B: Integer): Integer;
  function JlsMax(A, B: Integer): Integer;
  function JlsLog2Ceil(N: Integer): Integer;
  function JlsComputeRange(MaxVal, NearLossless: Integer): Integer;
  function JlsComputeMaximumNearLossless(MaxVal: Integer): Integer;
  function JlsInitializationValueForA(Range: Integer): Integer;
  function JlsComputeLimit(BitsPerSample: Integer): Integer;
  procedure JlsComputeDefaultParameters(MaxVal, NearLossless: Integer;
    out Threshold1, Threshold2, Threshold3, ResetValue: Integer);
  function JlsQuantizeGradient(Di, Threshold1, Threshold2, Threshold3,
    NearLossless: Integer): Integer;
  function JlsComputePredictedValue(RA, RB, RC: Integer): Integer;
  function JlsComputeContextId(Q1, Q2, Q3: Integer): Integer;
  function JlsMapErrorValue(ErrorValue: Integer): Integer;
  function JlsUnmapErrorValue(MappedError: Integer): Integer;
  function JlsBitWiseSign(I: Integer): Integer;
  function JlsSign(I: Integer): Integer;
  function JlsApplySign(I, S: Integer): Integer;
  function JlsApplySignForIndex(I, S: Integer): Integer;

implementation

{ -----------------------------------------------------------------------------
  Legacy helpers.  Kept so that existing call sites keep compiling; the new
  implementation does not depend on them. }

procedure error(Msg: string);
begin
  RaiseInfo(Msg);
end;

function safealloc(Size: size_t): Pointer;
var
  Temp: Pointer;
begin
  Temp := AllocMem(Size);
  if (Temp = nil) then
      error('safealloc: out of memory');
  Result := Temp;
end;

function safecalloc(numels, Size: size_t): Pointer;
var
  Temp: Pointer;
begin
  Temp := AllocMem(numels * Size);
  if (Temp = nil) then
      error('safecalloc: out of memory');
  Result := Temp;
end;

function IsTrue(AValue: Integer): Boolean;
begin
  Result := AValue <> 0;
end;

function Bool_c(AValue: Boolean): Integer;
begin
  if AValue then
      Result := 1
  else
      Result := 0;
end;

function ENDIAN8(x: Word): Byte;
begin
  Result := x and $00FF;
end;

function ENDIAN16(x: Word): Word;
begin
  Result := x;
end;

{ MED predictor working on unsigned samples; equivalent to JlsComputePredictedValue. }
function predict(rb, RA, RC: Word): Word;
var
  MinX, MaxX: Word;
begin
  if rb > RA then
    begin
      MaxX := rb;
      MinX := RA;
    end
  else
    begin
      MaxX := RA;
      MinX := rb;
    end;

  if RC >= MaxX then
      Result := MinX
  else if RC <= MinX then
      Result := MaxX
  else
      Result := RA + rb - RC;
end;

function shr_c(Value: Int64; ShiftBits: Integer): Int64; overload;
begin
  if ShiftBits <= 0 then
      Result := Value
  else
      Result := Value shr ShiftBits;
end;

function shr_c(Value: Cardinal; ShiftBits: Integer): Cardinal; overload;
begin
  if ShiftBits <= 0 then
      Result := Value
  else
      Result := Value shr ShiftBits;
end;

function shr_c(Value: Integer; ShiftBits: Integer): Integer; overload;
begin
  { Pascal 'shr' on a signed value is a logical shift, this overload restores the
    arithmetic shift semantics of C. }
  if ShiftBits <= 0 then
      Result := Value
  else if ShiftBits >= 32 then
    begin
      if Value < 0 then
          Result := -1
      else
          Result := 0;
    end
  else
    begin
      Result := Value shr ShiftBits;
      if Value < 0 then
          Result := Result or (Integer(-1) shl (32 - ShiftBits));
    end;
end;

function shr_c(Value: UInt64; ShiftBits: Integer): UInt64; overload;
begin
  if ShiftBits <= 0 then
      Result := Value
  else
      Result := Value shr ShiftBits;
end;

{ -----------------------------------------------------------------------------
  Arithmetic helpers used by the new codec. }

function JlsClamp(Value, MinValue, MaxValue: Integer): Integer;
begin
  { Same semantic as clamp() of ISO/IEC 14495-1, Figure C.3: when the value is
    outside the valid window the lower bound wins. }
  if (Value > MaxValue) or (Value < MinValue) then
      Result := MinValue
  else
      Result := Value;
end;

function JlsMin(A, B: Integer): Integer;
begin
  if A < B then
      Result := A
  else
      Result := B;
end;

function JlsMax(A, B: Integer): Integer;
begin
  if A > B then
      Result := A
  else
      Result := B;
end;

function JlsLog2Ceil(N: Integer): Integer;
begin
  Result := 0;
  while N > (1 shl Result) do
      Inc(Result);
end;

{ ISO/IEC 14495-1, A.2.1: RANGE = (MAXVAL + 2*NEAR) / (2*NEAR + 1) + 1 }
function JlsComputeRange(MaxVal, NearLossless: Integer): Integer;
begin
  Result := (MaxVal + 2 * NearLossless) div (2 * NearLossless + 1) + 1;
end;

{ ISO/IEC 14495-1, C.2.3: NEAR must not exceed MIN(255, MAXVAL div 2). }
function JlsComputeMaximumNearLossless(MaxVal: Integer): Integer;
begin
  Result := JlsMin(JLS_MAX_NEAR, MaxVal div 2);
end;

{ ISO/IEC 14495-1, A.8 step 1.d and A.2.1: initial value of A[]. }
function JlsInitializationValueForA(Range: Integer): Integer;
begin
  Result := JlsMax(2, (Range + 32) div 64);
end;

{ ISO/IEC 14495-1, A.2.1: LIMIT = 2 * (bpp + MAX(8, bpp)). }
function JlsComputeLimit(BitsPerSample: Integer): Integer;
begin
  Result := 2 * (BitsPerSample + JlsMax(8, BitsPerSample));
end;

{
  Default coding parameters of ISO/IEC 14495-1, table C.3 (also C.2.4.1.1.1).
  MAXVAL < 128 uses the low-alphabet rules, larger alphabets scale the
  thresholds with LAMBDA = (MIN(MAXVAL, 4095) + 128) / 256.
}
procedure JlsComputeDefaultParameters(MaxVal, NearLossless: Integer;
  out Threshold1, Threshold2, Threshold3, ResetValue: Integer);
var
  Factor: Integer;
begin
  ResetValue := DEFAULT_RESET;

  if MaxVal >= 128 then
    begin
      Factor := (JlsMin(MaxVal, 4095) + 128) div 256;
      Threshold1 := JlsClamp(Factor * (BASIC_T1 - 2) + 2 + 3 * NearLossless, NearLossless + 1, MaxVal);
      Threshold2 := JlsClamp(Factor * (BASIC_T2 - 3) + 3 + 5 * NearLossless, Threshold1, MaxVal);
      Threshold3 := JlsClamp(Factor * (BASIC_T3 - 4) + 4 + 7 * NearLossless, Threshold2, MaxVal);
    end
  else
    begin
      Factor := 256 div (MaxVal + 1);
      Threshold1 := JlsClamp(JlsMax(2, BASIC_T1 div Factor + 3 * NearLossless), NearLossless + 1, MaxVal);
      Threshold2 := JlsClamp(JlsMax(3, BASIC_T2 div Factor + 5 * NearLossless), Threshold1, MaxVal);
      Threshold3 := JlsClamp(JlsMax(4, BASIC_T3 div Factor + 7 * NearLossless), Threshold2, MaxVal);
    end;
end;

{
  ISO/IEC 14495-1, A.3.3, code segment A.4.
  Quantizes a local gradient into one of the nine regions -4 .. +4.
}
function JlsQuantizeGradient(Di, Threshold1, Threshold2, Threshold3, NearLossless: Integer): Integer;
begin
  if Di <= -Threshold3 then
      Result := -4
  else if Di <= -Threshold2 then
      Result := -3
  else if Di <= -Threshold1 then
      Result := -2
  else if Di < -NearLossless then
      Result := -1
  else if Di <= NearLossless then
      Result := 0
  else if Di < Threshold1 then
      Result := 1
  else if Di < Threshold2 then
      Result := 2
  else if Di < Threshold3 then
      Result := 3
  else
      Result := 4;
end;

{ ISO/IEC 14495-1, A.5.1: median edge detector (MED) prediction. }
function JlsComputePredictedValue(RA, RB, RC: Integer): Integer;
var
  MinX, MaxX: Integer;
begin
  if RA < RB then
    begin
      MinX := RA;
      MaxX := RB;
    end
  else
    begin
      MinX := RB;
      MaxX := RA;
    end;

  if RC >= MaxX then
      Result := MinX
  else if RC <= MinX then
      Result := MaxX
  else
      Result := RA + RB - RC;
end;

{ ISO/IEC 14495-1, A.3.3: context index Q = (q1*9 + q2)*9 + q3, range -364..364. }
function JlsComputeContextId(Q1, Q2, Q3: Integer): Integer;
begin
  Result := (Q1 * 9 + Q2) * 9 + Q3;
end;

{
  ISO/IEC 14495-1, A.5.2 code segment A.11: map a signed prediction error to an
  unsigned value.  Positive errors map to 2*E, negative ones to -2*E-1.
}
function JlsMapErrorValue(ErrorValue: Integer): Integer;
begin
  if ErrorValue < 0 then
      Result := -2 * ErrorValue - 1
  else
      Result := 2 * ErrorValue;
end;

{ Inverse of JlsMapErrorValue. }
function JlsUnmapErrorValue(MappedError: Integer): Integer;
begin
  if (MappedError and 1) <> 0 then
      Result := -((MappedError + 1) div 2)
  else
      Result := MappedError div 2;
end;

{ Bit-wise sign: 0 for non-negative values, -1 for negative values. }
function JlsBitWiseSign(I: Integer): Integer;
begin
  if I < 0 then
      Result := -1
  else
      Result := 0;
end;

{ Arithmetic sign: +1 for non-negative values, -1 for negative values. }
function JlsSign(I: Integer): Integer;
begin
  if I < 0 then
      Result := -1
  else
      Result := 1;
end;

{ (S xor I) - S works for S in (0, -1); equivalent to I when S = 0 and -I when S = -1. }
function JlsApplySign(I, S: Integer): Integer;
begin
  Result := (S xor I) - S;
end;

{ Returns |I| when S is -1 (or 0), used to index the symmetric context array. }
function JlsApplySignForIndex(I, S: Integer): Integer;
begin
  Result := (S xor I) - S;
end;

procedure JlsError(const Msg: string);
begin
  raise EJlsError.Create(Msg);
end;

end.
