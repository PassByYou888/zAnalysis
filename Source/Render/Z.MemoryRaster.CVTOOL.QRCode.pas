{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : QR code decoder (quirc / OpenCV subset).             * }
{ *                                                                              * }
{ * Source of truth:                                                            * }
{ *   X:\Render\opencv\3rdparty\quirc\src\decode.c                               * }
{ *   X:\Render\opencv\3rdparty\quirc\src\version_db.c                           * }
{ *   X:\Render\opencv\modules\objdetect\src\qrcode.cpp                          * }
{ *                                                                              * }
{ * This unit ports the grid decoder first: format information, mask removal,    * }
{ * the reserved-cell map, Reed-Solomon block deinterleaving and correction, and * }
{ * the numeric/alphanumeric/byte/Kanji/ECI payload parser. A small axis aligned * }
{ * image front end is provided for clean, unrotated QR images. It estimates the * }
{ * module count from the dark bounding box and validates the three finder      * }
{ * patterns. Perspective correction, curved codes, multi-code detection and    * }
{ * the full OpenCV detector are deliberately outside this first port.          * }
{ *                                                                              * }
{ * Deviations from quirc:                                                       * }
{ *   - Pascal dynamic arrays replace the fixed C buffers; MAX_POLY remains 64.  * }
{ *   - Format information is corrected with the 32-word BCH table and Hamming   * }
{ *     distance <= 3 instead of the GF(2^4) Berlekamp-Massey path.              * }
{ *   - The result keeps raw payload bytes; Text is an ASCII rendering only.     * }
{ *   - The image front end supports one axis aligned code on a light background. * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.QRCode;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.MemoryRaster, Z.MemoryRaster.CVTOOL.Base;

type
  TCVTOOLQRByteArray = array of Byte;

  { Public ECC names follow the QR standard. The internal version table follows
    the quirc array order (M, L, H, Q), matching the format information bits. }
  TCVTOOLQRCodeECCLevel = (qrECCLevelLow, qrECCLevelMedium,
    qrECCLevelQuartile, qrECCLevelHigh);

  TCVTOOLQRCodeError = (qrOK, qrInvalidGrid, qrInvalidVersion,
    qrFormatError, qrDataECCError, qrPayloadError, qrImageNotFound,
    qrUnsupportedImage);

  { A sampled QR grid. Modules is row major, one byte per cell, 0 = light and
    1 = dark. Size must be 21 + 4 * (Version - 1). }
  TCVTOOLQRCode = record
    Size: Integer;
    Modules: TCVTOOLQRByteArray;
  end;

  TCVTOOLQRCodeResult = record
    Valid: Boolean;
    Text: string;
    TextUTF8: UTF8String;
    Payload: TCVTOOLQRByteArray;
    Version: Integer;
    Mask: Integer;
    ECCLevel: TCVTOOLQRCodeECCLevel;
    ErrorCode: TCVTOOLQRCodeError;
    ErrorMessage: string;
  end;

{ Decode an already sampled module grid. Returns True on success. On failure the
  result has Valid = False and ErrorCode/ErrorMessage set. }
function QRCodeDecodeGrid(const Code: TCVTOOLQRCode;
  out Res: TCVTOOLQRCodeResult): Boolean;

{ Decode one clean, axis aligned QR code in an 8-bit grayscale plane. The code
  may be surrounded by a light quiet zone; the dark bounding box is used as the
  code extent. Rotations in 90 degree steps and mirrored sampling are tried. }
function QRCodeDecodePlane(const Src: TRasterPlane8;
  out Res: TCVTOOLQRCodeResult): Boolean;

{ Allocate a square code record and fill every cell with zero. }
procedure QRCodeInit(var Code: TCVTOOLQRCode; const Size: Integer);

{ Set one cell; out-of-range coordinates are ignored. Value is normalised to
  Boolean (zero = light, nonzero = dark). }
procedure QRCodeSetModule(var Code: TCVTOOLQRCode;
  const X, Y: Integer; const Value: Byte);

implementation

const
  QR_MAX_VERSION = 40;
  QR_MAX_POLY = 64;

  QR_DATA_BYTES: array [1 .. QR_MAX_VERSION] of Integer = (
    26, 44, 70, 100, 134, 172, 196, 242, 292, 346, 404, 466, 532, 581, 655,
    733, 815, 901, 991, 1085, 1156, 1258, 1364, 1474, 1588, 1706, 1828, 1921,
    2051, 2185, 2323, 2465, 2611, 2761, 2876, 3034, 3196, 3362, 3532, 3706);

  QR_ECC_BS: array [1 .. QR_MAX_VERSION, 0 .. 3] of Integer = (
    (26, 26, 26, 26), (44, 44, 44, 44), (70, 70, 35, 35),
    (50, 100, 25, 50), (67, 134, 33, 33), (43, 86, 43, 43),
    (49, 98, 39, 32), (60, 121, 40, 40), (58, 146, 36, 36),
    (69, 86, 43, 43), (80, 101, 36, 50), (58, 116, 42, 46),
    (59, 133, 33, 44), (64, 145, 36, 36), (65, 109, 36, 54),
    (73, 122, 45, 43), (74, 135, 42, 50), (69, 150, 42, 50),
    (70, 141, 39, 47), (67, 135, 43, 54), (68, 144, 46, 50),
    (74, 139, 37, 54), (75, 151, 45, 54), (73, 147, 46, 54),
    (75, 132, 45, 54), (74, 142, 46, 50), (73, 152, 45, 53),
    (73, 147, 45, 54), (73, 146, 45, 53), (75, 145, 45, 54),
    (74, 145, 45, 54), (74, 145, 45, 54), (74, 145, 45, 54),
    (74, 145, 46, 54), (75, 151, 45, 54), (75, 151, 45, 54),
    (74, 152, 45, 54), (74, 152, 45, 54), (75, 147, 45, 54),
    (75, 148, 45, 54));

  QR_ECC_DW: array [1 .. QR_MAX_VERSION, 0 .. 3] of Integer = (
    (16, 19, 9, 13), (28, 34, 16, 22), (44, 55, 13, 17),
    (32, 80, 9, 24), (43, 108, 11, 15), (27, 68, 15, 19),
    (31, 78, 13, 14), (38, 97, 14, 18), (36, 116, 12, 16),
    (43, 68, 15, 19), (50, 81, 12, 22), (36, 92, 14, 20),
    (37, 107, 11, 20), (40, 115, 12, 16), (41, 87, 12, 24),
    (45, 98, 15, 19), (46, 107, 14, 22), (43, 120, 14, 22),
    (44, 113, 13, 21), (41, 107, 15, 24), (42, 116, 16, 22),
    (46, 111, 13, 24), (47, 121, 15, 24), (45, 117, 16, 24),
    (47, 106, 15, 24), (46, 114, 16, 22), (45, 122, 15, 23),
    (45, 117, 15, 24), (45, 116, 15, 23), (47, 115, 15, 24),
    (46, 115, 15, 24), (46, 115, 15, 24), (46, 115, 15, 24),
    (46, 115, 16, 24), (47, 121, 15, 24), (47, 121, 15, 24),
    (46, 122, 15, 24), (46, 122, 15, 24), (47, 117, 15, 24),
    (47, 118, 15, 24));

  QR_ECC_NS: array [1 .. QR_MAX_VERSION, 0 .. 3] of Integer = (
    (1, 1, 1, 1), (1, 1, 1, 1), (1, 1, 2, 2),
    (2, 1, 4, 2), (2, 1, 2, 2), (4, 2, 4, 4),
    (4, 2, 4, 2), (2, 2, 4, 4), (3, 2, 4, 4),
    (4, 2, 6, 6), (1, 4, 3, 4), (6, 2, 7, 4),
    (8, 4, 12, 8), (4, 3, 11, 11), (5, 5, 11, 5),
    (7, 5, 3, 15), (10, 1, 2, 1), (9, 5, 2, 17),
    (3, 3, 9, 17), (3, 3, 15, 15), (17, 4, 19, 17),
    (17, 2, 34, 7), (4, 4, 16, 11), (6, 6, 30, 11),
    (8, 8, 22, 7), (19, 10, 33, 28), (22, 8, 12, 8),
    (3, 3, 11, 4), (21, 7, 19, 1), (19, 5, 23, 15),
    (2, 13, 23, 42), (10, 17, 19, 10), (14, 17, 11, 29),
    (14, 13, 59, 44), (12, 12, 22, 39), (6, 6, 2, 46),
    (29, 17, 24, 49), (13, 4, 42, 48), (40, 20, 10, 43),
    (18, 19, 20, 34));

  QR_FORMAT_POLY = $537;

type
  TQRGaloisField = record
    P: Integer;
    Exp: array [0 .. 255] of Byte;
    Log: array [0 .. 255] of Byte;
  end;

  TQRPoly = array [0 .. QR_MAX_POLY - 1] of Byte;

  TQRRSParams = record
    Bs, Dw, Ns: Integer;
  end;

  TQRDataStream = record
    Data: TCVTOOLQRByteArray;
    DataBits: Integer;
    Ptr: Integer;
    Payload: TCVTOOLQRByteArray;
    DataType: Integer;
  end;

var
  QRGF256: TQRGaloisField;
  QRGF16: TQRGaloisField;

procedure InitGaloisFields;
var
  I, X: Integer;
begin
  FillChar(QRGF256, SizeOf(QRGF256), 0);
  QRGF256.P := 255;
  X := 1;
  for I := 0 to 254 do
    begin
      QRGF256.Exp[I] := X;
      QRGF256.Log[X] := I;
      X := X shl 1;
      if (X and $100) <> 0 then
          X := X xor $11D;
    end;
  QRGF256.Exp[255] := 1;
  QRGF256.Log[0] := 0;

  FillChar(QRGF16, SizeOf(QRGF16), 0);
  QRGF16.P := 15;
  X := 1;
  for I := 0 to 14 do
    begin
      QRGF16.Exp[I] := X;
      QRGF16.Log[X] := I;
      X := X shl 1;
      if (X and $10) <> 0 then
          X := X xor $13;
    end;
  QRGF16.Exp[15] := 1;
  QRGF16.Log[0] := 0;
end;

procedure QRCodeInit(var Code: TCVTOOLQRCode; const Size: Integer);
begin
  Code.Size := Size;
  SetLength(Code.Modules, Size * Size);
  if Length(Code.Modules) > 0 then
      FillChar(Code.Modules[0], Length(Code.Modules), 0);
end;

procedure QRCodeSetModule(var Code: TCVTOOLQRCode;
  const X, Y: Integer; const Value: Byte);
begin
  if (Code.Size <= 0) or (Length(Code.Modules) <> Code.Size * Code.Size) then
      Exit;
  if (X < 0) or (Y < 0) or (X >= Code.Size) or (Y >= Code.Size) then
      Exit;
  if Value <> 0 then
      Code.Modules[Y * Code.Size + X] := 1
  else
      Code.Modules[Y * Code.Size + X] := 0;
end;

function QRGridBit(const Code: TCVTOOLQRCode;
  const X, Y: Integer): Byte;
begin
  if (X < 0) or (Y < 0) or (X >= Code.Size) or (Y >= Code.Size) then
      Exit(0);
  Result := Code.Modules[Y * Code.Size + X] and 1;
end;

function QRAlignmentPositions(const Version: Integer;
  out Positions: array of Integer): Integer;
var
  Num, Step, I, Size: Integer;
begin
  Result := 0;
  if Version <= 1 then
      Exit;
  Num := Version div 7 + 2;
  if Version = 32 then
      Step := 26
  else
      Step := ((Version * 4 + Num * 2 + 1) div (Num * 2 - 2)) * 2;
  Size := Version * 4 + 17;
  Positions[0] := 6;
  for I := Num - 1 downto 1 do
      Positions[I] := Size - 7 - (Num - 1 - I) * Step;
  Result := Num;
end;

{ Reserved map reproduced from quirc's reserved_cell. i is the row and j the
  column, matching the C code. }
function QRReservedCell(const Version, I, J: Integer): Boolean;
var
  Size, Count, K, AI, AJ, Last: Integer;
  APat: array [0 .. 6] of Integer;
begin
  Size := Version * 4 + 17;
  if (I < 9) and (J < 9) then
      Exit(True);
  if (I + 8 >= Size) and (J < 9) then
      Exit(True);
  if (I < 9) and (J + 8 >= Size) then
      Exit(True);
  if (I = 6) or (J = 6) then
      Exit(True);
  if Version >= 7 then
    begin
      if (I < 6) and (J + 11 >= Size) then
          Exit(True);
      if (I + 11 >= Size) and (J < 6) then
          Exit(True);
    end;
  Count := QRAlignmentPositions(Version, APat);
  if Count > 0 then
    begin
      AI := -1;
      AJ := -1;
      Last := Count - 1;
      for K := 0 to Count - 1 do
        begin
          if Abs(APat[K] - I) < 3 then
              AI := K;
          if Abs(APat[K] - J) < 3 then
              AJ := K;
        end;
      if (AI >= 0) and (AJ >= 0) then
        begin
          if (AI > 0) and (AI < Last) then
              Exit(True);
          if (AJ > 0) and (AJ < Last) then
              Exit(True);
          if (AI = Last) and (AJ = Last) then
              Exit(True);
        end;
    end;
  Result := False;
end;

function QRMaskBit(const Mask, I, J: Integer): Byte;
var
  V: Integer;
begin
  case Mask of
    0: Result := Ord(((I + J) mod 2) = 0);
    1: Result := Ord((I mod 2) = 0);
    2: Result := Ord((J mod 3) = 0);
    3: Result := Ord(((I + J) mod 3) = 0);
    4: Result := Ord((((I div 2) + (J div 3)) mod 2) = 0);
    5:
      begin
        V := (I * J) mod 2 + (I * J) mod 3;
        Result := Ord(V = 0);
      end;
    6:
      begin
        V := ((I * J) mod 2 + (I * J) mod 3) mod 2;
        Result := Ord(V = 0);
      end;
    7:
      begin
        V := ((I * J) mod 3 + (I + J) mod 2) mod 2;
        Result := Ord(V = 0);
      end;
  else
    Result := 0;
  end;
end;

function QRFormatCodeword(const Data: Integer): Integer;
var
  V, I: Integer;
begin
  V := Data shl 10;
  for I := 14 downto 10 do
    if (V and (1 shl I)) <> 0 then
        V := V xor (QR_FORMAT_POLY shl (I - 10));
  Result := (Data shl 10) or (V and $3FF);
end;

function QRHamming15(const A, B: Integer): Integer;
var
  I, V: Integer;
begin
  Result := 0;
  V := A xor B;
  for I := 0 to 14 do
    if (V and (1 shl I)) <> 0 then
        Inc(Result);
end;

{ Returns format data bits 0..31, or -1 when no codeword is within 3 bits. }
function QRCorrectFormat(const Value: Integer; out ECCBits, Mask: Integer): Boolean;
var
  D, CW, Dist, Best, BestData: Integer;
begin
  Best := 99;
  BestData := -1;
  for D := 0 to 31 do
    begin
      CW := QRFormatCodeword(D);
      Dist := QRHamming15(Value, CW);
      if Dist < Best then
        begin
          Best := Dist;
          BestData := D;
        end;
    end;
  if (BestData < 0) or (Best > 3) then
    begin
      ECCBits := -1;
      Mask := -1;
      Exit(False);
    end;
  ECCBits := (BestData shr 3) and 3;
  Mask := BestData and 7;
  Result := True;
end;

function QRReadFormatRaw(const Code: TCVTOOLQRCode; const Which: Integer): Integer;
const
  XS: array [0 .. 14] of Integer =
    (8, 8, 8, 8, 8, 8, 8, 8, 7, 5, 4, 3, 2, 1, 0);
  YS: array [0 .. 14] of Integer =
    (0, 1, 2, 3, 4, 5, 7, 8, 8, 8, 8, 8, 8, 8, 8);
var
  I, V: Integer;
begin
  V := 0;
  if Which = 0 then
    begin
      for I := 14 downto 0 do
          V := (V shl 1) or QRGridBit(Code, XS[I], YS[I]);
    end
  else
    begin
      for I := 0 to 6 do
          V := (V shl 1) or QRGridBit(Code, 8, Code.Size - 1 - I);
      for I := 0 to 7 do
          V := (V shl 1) or QRGridBit(Code, Code.Size - 8 + I, 8);
    end;
  Result := V xor $5412;
end;

procedure QRReadBit(const Code: TCVTOOLQRCode; const Mask: Integer;
  var DS: TQRDataStream; const I, J: Integer);
var
  BitPos, BytePos, V: Integer;
begin
  BitPos := DS.DataBits and 7;
  BytePos := DS.DataBits shr 3;
  V := QRGridBit(Code, J, I);
  if QRMaskBit(Mask, I, J) <> 0 then
      V := V xor 1;
  if V <> 0 then
      DS.Data[BytePos] := DS.Data[BytePos] or (Byte($80 shr BitPos));
  Inc(DS.DataBits);
end;

procedure QRReadData(const Code: TCVTOOLQRCode; const Version, Mask: Integer;
  var DS: TQRDataStream);
var
  X, Y, Dir: Integer;
begin
  { One spare byte absorbs the QR remainder bits after the last codeword. }
  SetLength(DS.Data, QR_DATA_BYTES[Version] + 1);
  FillChar(DS.Data[0], Length(DS.Data), 0);
  DS.DataBits := 0;
  Y := Code.Size - 1;
  X := Code.Size - 1;
  Dir := -1;
  while X > 0 do
    begin
      if X = 6 then
          Dec(X);
      if not QRReservedCell(Version, Y, X) then
          QRReadBit(Code, Mask, DS, Y, X);
      if not QRReservedCell(Version, Y, X - 1) then
          QRReadBit(Code, Mask, DS, Y, X - 1);
      Inc(Y, Dir);
      if (Y < 0) or (Y >= Code.Size) then
        begin
          Dir := -Dir;
          Dec(X, 2);
          Inc(Y, Dir);
        end;
    end;
end;

function QRGFMul(const GF: TQRGaloisField; const A, B: Byte): Byte;
begin
  if (A = 0) or (B = 0) then
      Exit(0);
  Result := GF.Exp[(GF.Log[A] + GF.Log[B]) mod GF.P];
end;

procedure QRGPPolyAdd(var Dst: TQRPoly; const Src: TQRPoly;
  const C: Byte; const Shift: Integer; const GF: TQRGaloisField);
var
  I, P, LogC: Integer;
  V: Byte;
begin
  if C = 0 then
      Exit;
  LogC := GF.Log[C];
  for I := 0 to QR_MAX_POLY - 1 do
    begin
      P := I + Shift;
      if (P < 0) or (P >= QR_MAX_POLY) then
          Continue;
      V := Src[I];
      if V = 0 then
          Continue;
      Dst[P] := Dst[P] xor GF.Exp[(GF.Log[V] + LogC) mod GF.P];
    end;
end;

function QRGPPolyEval(const S: TQRPoly; const X: Byte;
  const GF: TQRGaloisField): Byte;
var
  I, LogX: Integer;
  C, Sum: Byte;
begin
  if X = 0 then
      Exit(S[0]);
  LogX := GF.Log[X];
  Sum := 0;
  for I := 0 to QR_MAX_POLY - 1 do
    begin
      C := S[I];
      if C = 0 then
          Continue;
      Sum := Sum xor GF.Exp[(GF.Log[C] + LogX * I) mod GF.P];
    end;
  Result := Sum;
end;

procedure QRBerlekampMassey(const S: TQRPoly; const N: Integer;
  const GF: TQRGaloisField; out Sigma: TQRPoly);
var
  C, B, T: TQRPoly;
  L, M, Nn, I, D, Mult: Integer;
  Bv: Byte;
begin
  FillChar(B, SizeOf(B), 0);
  FillChar(C, SizeOf(C), 0);
  FillChar(T, SizeOf(T), 0);
  B[0] := 1;
  C[0] := 1;
  L := 0;
  M := 1;
  Bv := 1;
  for Nn := 0 to N - 1 do
    begin
      D := S[Nn];
      for I := 1 to L do
        begin
          if (C[I] = 0) or (S[Nn - I] = 0) then
              Continue;
          D := D xor Integer(GF.Exp[(GF.Log[C[I]] + GF.Log[S[Nn - I]]) mod GF.P]);
        end;
      if D = 0 then
          Inc(M)
      else
        begin
          Mult := GF.Exp[(GF.P - GF.Log[Bv] + GF.Log[Byte(D)]) mod GF.P];
          if L * 2 <= Nn then
            begin
              T := C;
              QRGPPolyAdd(C, B, Byte(Mult), M, GF);
              B := T;
              L := Nn + 1 - L;
              Bv := Byte(D);
              M := 1;
            end
          else
            begin
              QRGPPolyAdd(C, B, Byte(Mult), M, GF);
              Inc(M);
            end;
        end;
    end;
  Sigma := C;
end;

function QRBlockSyndromes(const Data: TCVTOOLQRByteArray;
  const Bs, NPar: Integer; out S: TQRPoly): Boolean;
var
  I, J: Integer;
  C, Sum: Byte;
begin
  FillChar(S, SizeOf(S), 0);
  Result := False;
  for I := 0 to NPar - 1 do
    begin
      Sum := 0;
      for J := 0 to Bs - 1 do
        begin
          C := Data[Bs - J - 1];
          if C = 0 then
              Continue;
          Sum := Sum xor QRGF256.Exp[(QRGF256.Log[C] + I * J) mod 255];
        end;
      S[I] := Sum;
      if Sum <> 0 then
          Result := True;
    end;
end;

procedure QRElocPoly(out Omega: TQRPoly; const S, Sigma: TQRPoly;
  const NPar: Integer);
var
  I, J: Integer;
  A, B, LogA: Byte;
begin
  FillChar(Omega, SizeOf(Omega), 0);
  for I := 0 to NPar - 1 do
    begin
      A := Sigma[I];
      if A = 0 then
          Continue;
      LogA := QRGF256.Log[A];
      for J := 0 to QR_MAX_POLY - 2 do
        begin
          if I + J >= NPar then
              Break;
          B := S[J + 1];
          if B = 0 then
              Continue;
          Omega[I + J] := Omega[I + J] xor
            QRGF256.Exp[(LogA + QRGF256.Log[B]) mod 255];
        end;
    end;
end;

function QRCorrectBlock(var Data: TCVTOOLQRByteArray;
  const Bs, Dw: Integer): Boolean;
var
  NPar, I: Integer;
  S, Sigma, SigmaDeriv, Omega: TQRPoly;
  XInv, SdX, OmegaX, Error: Byte;
  Exp: Integer;
begin
  NPar := Bs - Dw;
  if (NPar <= 0) or (NPar >= QR_MAX_POLY) or (Bs > Length(Data)) then
      Exit(False);
  if not QRBlockSyndromes(Data, Bs, NPar, S) then
      Exit(True);
  QRBerlekampMassey(S, NPar, QRGF256, Sigma);
  FillChar(SigmaDeriv, SizeOf(SigmaDeriv), 0);
  I := 0;
  while I + 1 < QR_MAX_POLY do
    begin
      SigmaDeriv[I] := Sigma[I + 1];
      Inc(I, 2);
    end;
  QRElocPoly(Omega, S, Sigma, NPar - 1);
  for I := 0 to Bs - 1 do
    begin
      XInv := QRGF256.Exp[255 - I];
      if QRGPPolyEval(Sigma, XInv, QRGF256) = 0 then
        begin
          SdX := QRGPPolyEval(SigmaDeriv, XInv, QRGF256);
          OmegaX := QRGPPolyEval(Omega, XInv, QRGF256);
          if (SdX <> 0) and (OmegaX <> 0) then
            begin
              Exp := (255 - QRGF256.Log[SdX] + QRGF256.Log[OmegaX]) mod 255;
              Error := QRGF256.Exp[Exp];
              if Error <> 0 then
                  Data[Bs - I - 1] := Data[Bs - I - 1] xor Error;
            end;
        end;
    end;
  if QRBlockSyndromes(Data, Bs, NPar, S) then
      Exit(False);
  Result := True;
end;

function QRDeinterleaveECC(const Version, DBIndex: Integer;
  const Raw: TCVTOOLQRByteArray; out Data: TCVTOOLQRByteArray): Boolean;
var
  Small, Large: TQRRSParams;
  LbCount, Bc, EccOffset, DstOffset, I, J, NumEc: Integer;
  Blk: TCVTOOLQRByteArray;
begin
  Small.Bs := QR_ECC_BS[Version, DBIndex];
  Small.Dw := QR_ECC_DW[Version, DBIndex];
  Small.Ns := QR_ECC_NS[Version, DBIndex];
  Large.Bs := Small.Bs + 1;
  Large.Dw := Small.Dw + 1;
  Large.Ns := Small.Ns;
  LbCount := (QR_DATA_BYTES[Version] - Small.Bs * Small.Ns) div
    (Small.Bs + 1);
  Bc := LbCount + Small.Ns;
  EccOffset := Small.Dw * Bc + LbCount;
  SetLength(Data, QR_DATA_BYTES[Version]);
  DstOffset := 0;
  for I := 0 to Bc - 1 do
    begin
      if I < Small.Ns then
        begin
          NumEc := Small.Bs - Small.Dw;
          SetLength(Blk, Small.Bs);
        end
      else
        begin
          NumEc := Large.Bs - Large.Dw;
          SetLength(Blk, Large.Bs);
        end;
      FillChar(Blk[0], Length(Blk), 0);
      if I < Small.Ns then
        begin
          for J := 0 to Small.Dw - 1 do
              Blk[J] := Raw[J * Bc + I];
          for J := 0 to NumEc - 1 do
              Blk[Small.Dw + J] := Raw[EccOffset + J * Bc + I];
        end
      else
        begin
          for J := 0 to Large.Dw - 1 do
              Blk[J] := Raw[J * Bc + I];
          for J := 0 to NumEc - 1 do
              Blk[Large.Dw + J] := Raw[EccOffset + J * Bc + I];
        end;
      if I < Small.Ns then
        begin
          if not QRCorrectBlock(Blk, Small.Bs, Small.Dw) then
              Exit(False);
          for J := 0 to Small.Dw - 1 do
              Data[DstOffset + J] := Blk[J];
          Inc(DstOffset, Small.Dw);
        end
      else
        begin
          if not QRCorrectBlock(Blk, Large.Bs, Large.Dw) then
              Exit(False);
          for J := 0 to Large.Dw - 1 do
              Data[DstOffset + J] := Blk[J];
          Inc(DstOffset, Large.Dw);
        end;
    end;
  SetLength(Data, DstOffset);
  Result := True;
end;

function QRBitsRemaining(const DS: TQRDataStream): Integer;
begin
  Result := DS.DataBits - DS.Ptr;
end;

function QRTakeBits(var DS: TQRDataStream; const Len: Integer): Integer;
var
  B, BitPos: Byte;
  L: Integer;
begin
  Result := 0;
  L := Len;
  while (L > 0) and (DS.Ptr < DS.DataBits) do
    begin
      B := DS.Data[DS.Ptr shr 3];
      BitPos := DS.Ptr and 7;
      Result := Result shl 1;
      if (B shl BitPos) and $80 <> 0 then
          Result := Result or 1;
      Inc(DS.Ptr);
      Dec(L);
    end;
end;

procedure QRAppendPayload(var DS: TQRDataStream; const Value: Byte);
var
  N: Integer;
begin
  N := Length(DS.Payload);
  SetLength(DS.Payload, N + 1);
  DS.Payload[N] := Value;
end;

function QRNumericTuple(var DS: TQRDataStream;
  const Bits, Digits: Integer): Boolean;
var
  Tuple, I: Integer;
  Tmp: TCVTOOLQRByteArray;
begin
  if QRBitsRemaining(DS) < Bits then
      Exit(False);
  Tuple := QRTakeBits(DS, Bits);
  SetLength(Tmp, Digits);
  for I := Digits - 1 downto 0 do
    begin
      Tmp[I] := Byte(Tuple mod 10 + Ord('0'));
      Tuple := Tuple div 10;
    end;
  for I := 0 to Digits - 1 do
      QRAppendPayload(DS, Tmp[I]);
  Result := True;
end;

function QRDecodeNumeric(var DS: TQRDataStream; const Version: Integer): Boolean;
var
  Bits, Count: Integer;
begin
  if Version < 10 then
      Bits := 10
  else if Version < 27 then
      Bits := 12
  else
      Bits := 14;
  Count := QRTakeBits(DS, Bits);
  while Count >= 3 do
    begin
      if not QRNumericTuple(DS, 10, 3) then
          Exit(False);
      Dec(Count, 3);
    end;
  if Count >= 2 then
    begin
      if not QRNumericTuple(DS, 7, 2) then
          Exit(False);
      Dec(Count, 2);
    end;
  if Count > 0 then
    begin
      if not QRNumericTuple(DS, 4, 1) then
          Exit(False);
    end;
  Result := True;
end;

const
  QR_ALPHA_MAP = '0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ $%*+-./:';

function QRAlphaTuple(var DS: TQRDataStream;
  const Bits, Digits: Integer): Boolean;
var
  Tuple, I: Integer;
  Tmp: TCVTOOLQRByteArray;
begin
  if QRBitsRemaining(DS) < Bits then
      Exit(False);
  Tuple := QRTakeBits(DS, Bits);
  SetLength(Tmp, Digits);
  for I := Digits - 1 downto 0 do
    begin
      Tmp[I] := Byte(Ord(QR_ALPHA_MAP[Tuple mod 45 + 1]));
      Tuple := Tuple div 45;
    end;
  for I := 0 to Digits - 1 do
      QRAppendPayload(DS, Tmp[I]);
  Result := True;
end;

function QRDecodeAlpha(var DS: TQRDataStream; const Version: Integer): Boolean;
var
  Bits, Count: Integer;
begin
  if Version < 10 then
      Bits := 9
  else if Version < 27 then
      Bits := 11
  else
      Bits := 13;
  Count := QRTakeBits(DS, Bits);
  while Count >= 2 do
    begin
      if not QRAlphaTuple(DS, 11, 2) then
          Exit(False);
      Dec(Count, 2);
    end;
  if Count > 0 then
    begin
      if not QRAlphaTuple(DS, 6, 1) then
          Exit(False);
    end;
  Result := True;
end;

function QRDecodeByte(var DS: TQRDataStream; const Version: Integer): Boolean;
var
  Bits, Count, I: Integer;
begin
  if Version < 10 then
      Bits := 8
  else
      Bits := 16;
  Count := QRTakeBits(DS, Bits);
  if QRBitsRemaining(DS) < Count * 8 then
      Exit(False);
  for I := 0 to Count - 1 do
      QRAppendPayload(DS, Byte(QRTakeBits(DS, 8)));
  Result := True;
end;

function QRDecodeKanji(var DS: TQRDataStream; const Version: Integer): Boolean;
var
  Bits, Count, I, D, MsB, LsB, Intermediate, Sjw: Integer;
begin
  if Version < 10 then
      Bits := 8
  else if Version < 27 then
      Bits := 10
  else
      Bits := 12;
  Count := QRTakeBits(DS, Bits);
  if QRBitsRemaining(DS) < Count * 13 then
      Exit(False);
  for I := 0 to Count - 1 do
    begin
      D := QRTakeBits(DS, 13);
      MsB := D div $C0;
      LsB := D mod $C0;
      Intermediate := (MsB shl 8) or LsB;
      if Intermediate + $8140 <= $9FFC then
          Sjw := Intermediate + $8140
      else
          Sjw := Intermediate + $C140;
      QRAppendPayload(DS, Byte(Sjw shr 8));
      QRAppendPayload(DS, Byte(Sjw and $FF));
    end;
  Result := True;
end;

function QRDecodeECI(var DS: TQRDataStream): Boolean;
var
  B: Byte;
begin
  if QRBitsRemaining(DS) < 8 then
      Exit(False);
  B := Byte(QRTakeBits(DS, 8));
  if (B and $80) = 0 then
      Exit(True);
  if (B and $C0) = $80 then
    begin
      if QRBitsRemaining(DS) < 8 then
          Exit(False);
      QRTakeBits(DS, 8);
    end
  else if (B and $E0) = $C0 then
    begin
      if QRBitsRemaining(DS) < 16 then
          Exit(False);
      QRTakeBits(DS, 16);
    end;
  Result := True;
end;

function QRDecodePayload(const Version: Integer; const Data: TCVTOOLQRByteArray;
  out Payload: TCVTOOLQRByteArray): Boolean;
var
  DS: TQRDataStream;
  DataType: Integer;
begin
  SetLength(DS.Payload, 0);
  DS.Data := Data;
  DS.DataBits := Length(Data) * 8;
  DS.Ptr := 0;
  DS.DataType := 0;
  while QRBitsRemaining(DS) >= 4 do
    begin
      DataType := QRTakeBits(DS, 4);
      case DataType of
        1:
          if not QRDecodeNumeric(DS, Version) then
              Exit(False);
        2:
          if not QRDecodeAlpha(DS, Version) then
              Exit(False);
        4:
          if not QRDecodeByte(DS, Version) then
              Exit(False);
        8:
          if not QRDecodeKanji(DS, Version) then
              Exit(False);
        7:
          if not QRDecodeECI(DS) then
              Exit(False);
        0:
          Break;
      else
        Break;
      end;
      if (DataType in [1, 2, 4, 8]) and (DataType > DS.DataType) then
          DS.DataType := DataType;
    end;
  Payload := DS.Payload;
  Result := True;
end;

function QRErrorText(const E: TCVTOOLQRCodeError): string;
begin
  case E of
    qrOK: Result := 'ok';
    qrInvalidGrid: Result := 'invalid grid';
    qrInvalidVersion: Result := 'invalid version';
    qrFormatError: Result := 'format information error';
    qrDataECCError: Result := 'Reed-Solomon error correction failed';
    qrPayloadError: Result := 'payload parse error';
    qrImageNotFound: Result := 'no QR code found';
    qrUnsupportedImage: Result := 'unsupported image';
  else
    Result := 'unknown error';
  end;
end;

function QRCodeDecodeGrid(const Code: TCVTOOLQRCode;
  out Res: TCVTOOLQRCodeResult): Boolean;
var
  Version, Size, Which, RawFormat, ECCBits, Mask, DBIndex: Integer;
  FmtOK: Boolean;
  DS: TQRDataStream;
  Data: TCVTOOLQRByteArray;
begin
  Res.Valid := False;
  Res.Text := '';
  Res.TextUTF8 := '';
  SetLength(Res.Payload, 0);
  Res.Version := 0;
  Res.Mask := -1;
  Res.ECCLevel := qrECCLevelMedium;
  Res.ErrorCode := qrInvalidGrid;
  Res.ErrorMessage := QRErrorText(qrInvalidGrid);

  Size := Code.Size;
  if (Size < 21) or ((Size - 17) mod 4 <> 0) then
      Exit(False);
  Version := (Size - 17) div 4;
  if (Version < 1) or (Version > QR_MAX_VERSION) then
    begin
      Res.ErrorCode := qrInvalidVersion;
      Res.ErrorMessage := QRErrorText(qrInvalidVersion);
      Exit(False);
    end;
  if Length(Code.Modules) <> Size * Size then
      Exit(False);
  Res.Version := Version;

  FmtOK := False;
  Mask := -1;
  ECCBits := -1;
  for Which := 0 to 1 do
    begin
      RawFormat := QRReadFormatRaw(Code, Which);
      if QRCorrectFormat(RawFormat, ECCBits, Mask) then
        begin
          FmtOK := True;
          Break;
        end;
    end;
  if not FmtOK then
    begin
      Res.ErrorCode := qrFormatError;
      Res.ErrorMessage := QRErrorText(qrFormatError);
      Exit(False);
    end;
  case ECCBits of
    0: DBIndex := 0; { M }
    1: DBIndex := 1; { L }
    2: DBIndex := 2; { H }
    3: DBIndex := 3; { Q }
  else
    DBIndex := 0;
  end;
  case DBIndex of
    0: Res.ECCLevel := qrECCLevelMedium;
    1: Res.ECCLevel := qrECCLevelLow;
    2: Res.ECCLevel := qrECCLevelHigh;
    3: Res.ECCLevel := qrECCLevelQuartile;
  end;
  Res.Mask := Mask;

  FillChar(DS, SizeOf(DS), 0);
  QRReadData(Code, Version, Mask, DS);
  if (DS.DataBits < QR_DATA_BYTES[Version] * 8) or
    (DS.DataBits > QR_DATA_BYTES[Version] * 8 + 7) then
    begin
      Res.ErrorCode := qrPayloadError;
      Res.ErrorMessage := QRErrorText(qrPayloadError);
      Exit(False);
    end;
  if not QRDeinterleaveECC(Version, DBIndex, DS.Data, Data) then
    begin
      Res.ErrorCode := qrDataECCError;
      Res.ErrorMessage := QRErrorText(qrDataECCError);
      Exit(False);
    end;
  if not QRDecodePayload(Version, Data, Res.Payload) then
    begin
      Res.ErrorCode := qrPayloadError;
      Res.ErrorMessage := QRErrorText(qrPayloadError);
      Exit(False);
    end;

  { Text is a conservative ASCII rendering; TextUTF8 preserves the exact byte
    stream and can be used for Chinese and other UTF-8 payloads. }
  Res.Text := '';
  Res.TextUTF8 := '';
  for Which := 0 to Length(Res.Payload) - 1 do
    begin
      Res.TextUTF8 := Res.TextUTF8 + AnsiChar(Res.Payload[Which]);
      if (Res.Payload[Which] >= 32) and (Res.Payload[Which] <= 126) then
          Res.Text := Res.Text + Chr(Res.Payload[Which])
      else if Res.Payload[Which] = 9 then
          Res.Text := Res.Text + #9
      else if Res.Payload[Which] = 10 then
          Res.Text := Res.Text + #10
      else if Res.Payload[Which] = 13 then
          Res.Text := Res.Text + #13;
    end;
  Res.Valid := True;
  Res.ErrorCode := qrOK;
  Res.ErrorMessage := QRErrorText(qrOK);
  Result := True;
end;

{ ------------------------------ image front end ------------------------------ }

function QROtsuThreshold(const Src: TRasterPlane8): Byte;
var
  Hist: array [0 .. 255] of Int64;
  X, Y, T, BestT: Integer;
  Total, Sum, Wbg, Wfg, SumB: Int64;
  MuB, MuF, Variance, BestVariance: Double;
begin
  if (Src = nil) or Src.IsEmpty then
      Exit(128);
  FillChar(Hist, SizeOf(Hist), 0);
  Total := Src.Width * Src.Height;
  Sum := 0;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        Inc(Hist[Src.Pixel[X, Y]]);
        Inc(Sum, Src.Pixel[X, Y]);
      end;
  Wbg := 0;
  SumB := 0;
  BestVariance := -1;
  BestT := 127;
  for T := 0 to 255 do
    begin
      Inc(Wbg, Hist[T]);
      Inc(SumB, Hist[T] * T);
      Wfg := Total - Wbg;
      if (Wbg = 0) or (Wfg = 0) then
          Continue;
      MuB := SumB / Wbg;
      MuF := (Sum - SumB) / Wfg;
      Variance := Wbg * Wfg * (MuB - MuF) * (MuB - MuF);
      if Variance > BestVariance then
        begin
          BestVariance := Variance;
          BestT := T;
        end;
    end;
  Result := Byte(BestT);
end;

function QRBuildBinary(const Src: TRasterPlane8; out Bits: TCVTOOLQRByteArray;
  out W, H: Integer; out Threshold: Byte): Boolean;
var
  X, Y: Integer;
begin
  W := Src.Width;
  H := Src.Height;
  Threshold := QROtsuThreshold(Src);
  SetLength(Bits, W * H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      if Src.Pixel[X, Y] <= Threshold then
          Bits[Y * W + X] := 1
      else
          Bits[Y * W + X] := 0;
  Result := True;
end;

function QRFinderExpected(const R, C: Integer): Byte;
begin
  if (R = 0) or (R = 6) or (C = 0) or (C = 6) then
      Exit(1);
  if (R >= 2) and (R <= 4) and (C >= 2) and (C <= 4) then
      Exit(1);
  Result := 0;
end;

function QRScoreSample(const Bits: TCVTOOLQRByteArray; const W, H: Integer;
  const Left, Top, BBoxW, BBoxH, N: Integer): Integer;
var
  Corner, R, C, SX, SY, Matches, Total: Integer;
  CX, CY: array [0 .. 3] of Integer;
  B: Byte;
begin
  Result := 0;
  Total := 0;
  if (N < 21) or (BBoxW <= 0) or (BBoxH <= 0) then
      Exit(-1);
  { The finder pattern itself is 90 degree symmetric, so scoring all four
    corners makes the candidate search independent of the image rotation. A
    normal QR code has finders at three corners and one data corner. }
  CX[0] := 0;
  CY[0] := 0;
  CX[1] := N - 7;
  CY[1] := 0;
  CX[2] := 0;
  CY[2] := N - 7;
  CX[3] := N - 7;
  CY[3] := N - 7;
  Matches := 0;
  for Corner := 0 to 3 do
    for R := 0 to 6 do
      for C := 0 to 6 do
        begin
          SX := Left + ((2 * (CX[Corner] + C) + 1) * BBoxW) div (2 * N);
          SY := Top + ((2 * (CY[Corner] + R) + 1) * BBoxH) div (2 * N);
          B := 0;
          if (SX >= 0) and (SY >= 0) and (SX < W) and (SY < H) then
              B := Bits[SY * W + SX];
          Inc(Total);
          if B = QRFinderExpected(R, C) then
              Inc(Matches);
        end;
  if Total > 0 then
      Result := (Matches * 100) div Total;
end;

function QRSampleGrid(const Bits: TCVTOOLQRByteArray; const W, H: Integer;
  const Left, Top, BBoxW, BBoxH, N: Integer): TCVTOOLQRCode;
var
  R, C, SX, SY, DX, DY, Sum, Count, PX, PY: Integer;
begin
  QRCodeInit(Result, N);
  for R := 0 to N - 1 do
    for C := 0 to N - 1 do
      begin
        SX := Left + ((2 * C + 1) * BBoxW) div (2 * N);
        SY := Top + ((2 * R + 1) * BBoxH) div (2 * N);
        Sum := 0;
        Count := 0;
        for DY := -1 to 1 do
          for DX := -1 to 1 do
            begin
              PX := SX + DX;
              PY := SY + DY;
              if (PX >= 0) and (PY >= 0) and (PX < W) and (PY < H) then
                begin
                  Inc(Sum, Bits[PY * W + PX]);
                  Inc(Count);
                end;
            end;
        if (Count > 0) and (Sum * 2 >= Count) then
            Result.Modules[R * N + C] := 1;
      end;
end;

function QRRotateCode(const Code: TCVTOOLQRCode): TCVTOOLQRCode;
var
  X, Y, N: Integer;
begin
  N := Code.Size;
  QRCodeInit(Result, N);
  for Y := 0 to N - 1 do
    for X := 0 to N - 1 do
        Result.Modules[X * N + (N - 1 - Y)] := QRGridBit(Code, X, Y);
end;

function QRMirrorCode(const Code: TCVTOOLQRCode): TCVTOOLQRCode;
var
  X, Y, N: Integer;
begin
  N := Code.Size;
  QRCodeInit(Result, N);
  for Y := 0 to N - 1 do
    for X := 0 to N - 1 do
        Result.Modules[Y * N + (N - 1 - X)] := QRGridBit(Code, X, Y);
end;

function QRCodeDecodePlane(const Src: TRasterPlane8;
  out Res: TCVTOOLQRCodeResult): Boolean;
var
  Bits: TCVTOOLQRByteArray;
  W, H, X, Y, MinX, MinY, MaxX, MaxY, BBoxW, BBoxH: Integer;
  Version, N, Score, Pick, PickScore, Pass: Integer;
  Scores: array [1 .. QR_MAX_VERSION] of Integer;
  Tried: array [1 .. QR_MAX_VERSION] of Boolean;
  Threshold: Byte;
  Code, Rot, Mir: TCVTOOLQRCode;
  I: Integer;
begin
  Res.Valid := False;
  Res.Text := '';
  Res.TextUTF8 := '';
  SetLength(Res.Payload, 0);
  Res.Version := 0;
  Res.Mask := -1;
  Res.ECCLevel := qrECCLevelMedium;
  Res.ErrorCode := qrImageNotFound;
  Res.ErrorMessage := QRErrorText(qrImageNotFound);
  if (Src = nil) or Src.IsEmpty then
      Exit(False);

  QRBuildBinary(Src, Bits, W, H, Threshold);
  MinX := W;
  MinY := H;
  MaxX := -1;
  MaxY := -1;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      if Bits[Y * W + X] <> 0 then
        begin
          if X < MinX then MinX := X;
          if X > MaxX then MaxX := X;
          if Y < MinY then MinY := Y;
          if Y > MaxY then MaxY := Y;
        end;
  if MaxX < MinX then
    begin
      Res.ErrorCode := qrImageNotFound;
      Res.ErrorMessage := QRErrorText(qrImageNotFound);
      Exit(False);
    end;
  BBoxW := MaxX - MinX + 1;
  BBoxH := MaxY - MinY + 1;

  FillChar(Scores, SizeOf(Scores), 0);
  FillChar(Tried, SizeOf(Tried), 0);
  for Version := 1 to QR_MAX_VERSION do
    begin
      N := Version * 4 + 17;
      if (BBoxW >= N) and (BBoxH >= N) then
          Scores[Version] := QRScoreSample(Bits, W, H, MinX, MinY,
            BBoxW, BBoxH, N);
    end;

  { A wrong module count can occasionally score as high as the true one on a
    small clean image, so try every candidate in descending score order until
    one decodes. The finder score is a cheap prefilter, not a decision. }
  for Pass := 0 to QR_MAX_VERSION - 1 do
    begin
      Pick := -1;
      PickScore := -1;
      for Version := 1 to QR_MAX_VERSION do
        if (not Tried[Version]) and (Scores[Version] > PickScore) then
          begin
            Pick := Version;
            PickScore := Scores[Version];
          end;
      if (Pick < 0) or (PickScore < 55) then
          Break;
      Tried[Pick] := True;
      N := Pick * 4 + 17;
      Code := QRSampleGrid(Bits, W, H, MinX, MinY, BBoxW, BBoxH, N);
      Rot := Code;
      for I := 0 to 3 do
        begin
          if QRCodeDecodeGrid(Rot, Res) then
            begin
              Result := True;
              Exit;
            end;
          Mir := QRMirrorCode(Rot);
          if QRCodeDecodeGrid(Mir, Res) then
            begin
              Result := True;
              Exit;
            end;
          Rot := QRRotateCode(Rot);
        end;
    end;
  Res.ErrorCode := qrImageNotFound;
  Res.ErrorMessage := QRErrorText(qrImageNotFound);
  Result := False;
end;

initialization
  InitGaloisFields;

end.
