{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : EAN-13 / EAN-8 / UPC-A barcode decoding.           * }
{ *                                                                              * }
{ * Source of truth: modules/objdetect/src/barcode_decoder/upcean_decoder.cpp,    * }
{ * ean13_decoder.cpp, ean8_decoder.cpp, abs_decoder.cpp, common/utils.cpp.      * }
{ *                                                                              * }
{ * Scope of this unit                                                          * }
{ * The decoder works on a clean, approximately axis aligned barcode in an 8 bit * }
{ * grey plane. It binarises the whole plane with Otsu, samples fifteen rows,    * }
{ * scans each row in both directions, and votes over the valid EAN-13 / EAN-8   * }
{ * readings. This is the decode half of cv::barcode::BarcodeDetector; the       * }
{ * arbitrary angle detector, super resolution and multi code grouping are not   * }
{ * silently approximated here.                                                  * }
{ *                                                                              * }
{ * Why this is a separate unit                                                 * }
{ * The raster family had no linear barcode reader. The decode tables and the   * }
{ * guard pattern search are small and independent of the QR detector, so a     * }
{ * separate unit keeps both families readable.                                 * }
{ *                                                                              * }
{ * Pipeline reproduced                                                          * }
{ * 1. Otsu threshold the plane: pixels greater than the threshold are WHITE,    * }
{ *    the rest are BLACK.                                                       * }
{ * 2. For each sampled row, find the 1:1:1 black start guard with a quiet      * }
{ *    zone, decode six left digits, the 1:1:1:1:1 middle guard, six right      * }
{ *    digits and the 1:1:1 end guard. EAN-8 uses four digits on each side.     * }
{ * 3. Digit patterns are matched with the integer variance metric of           * }
{ *    abs_decoder.cpp (shift 8, max average 0x7A, max individual 0xB3).        * }
{ * 4. The first EAN-13 digit is recovered from the A/B parity of the left      * }
{ *    digits. The check digit validates the result.                           * }
{ * 5. Each valid row votes; the result with most votes wins. A leading zero    * }
{ *    EAN-13 result is reported as UPC-A, as upstream does.                    * }
{ *                                                                              * }
{ * Deviations, deliberate and visible in the output                            * }
{ * - Only the decode stage is ported. There is no detector for rotated,        * }
{ *   perspective distorted, blurred or multi barcode scenes. A caller that     * }
{ *   already has a crop can use this unit; a full camera pipeline needs the    * }
{ *   detector family later.                                                    * }
{ * - The Otsu threshold is computed once for the whole plane; upstream may     * }
{ *   binarise each cropped ROI. This is the same threshold rule but the        * }
{ *   threshold value can differ when the crop contains a different border.     * }
{ * - Rows are sampled with the upstream 15/17 bias when the plane is tall      * }
{ *   enough; for very short planes the step is clamped to one.                 * }
{ * - Votes are counted over the fifteen sampled rows, not over every row.      * }
{ * - Only EAN-13, EAN-8 and UPC-A are exposed. UPC-E and extensions are not    * }
{ *   decoded.                                                                  * }
{ * - The decoder tries the plane in four 90 degree orientations. An arbitrary    * }
{ *   angle, a perspective skew or a transposed crop is still rejected rather    * }
{ *   than guessed; only exact quarter turns are searched.                       * }
{ *                                                                              * }
{ * Determinism                                                                  * }
{ * - Integer counters, integer variance and a fixed row order. The only        * }
{ *   floating value is the reported confidence = votes / 15.                   * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Barcode;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base;

type
  TCVTOOLBarcodeFormat = (bfNone, bfEAN8, bfEAN13, bfUPCA);

  TByteArray = array of Byte;

  TCVTOOLBarcodeResult = record
    Text: String;
    Format: TCVTOOLBarcodeFormat;
    Valid: Boolean;
    Confidence: Single;
  end;

{ Decodes one binary scanline. Line bytes are 0 (black) or 255 (white). }
function DecodeBarcodeLine(const Line: array of Byte;
  out Text: String; out Format: TCVTOOLBarcodeFormat): Boolean;

{ Otsu binarisation, fifteen row samples, majority vote. }
function DecodeBarcodePlane(const Src: TRasterPlane8): TCVTOOLBarcodeResult;

implementation

const
  BAR_BLACK = 0;
  BAR_WHITE = 255;
  BAR_PATTERN_LENGTH = 4;
  BAR_MAX_AVG_VARIANCE = 122;        { 256 * 0.48 }
  BAR_MAX_INDIVIDUAL_VARIANCE = 179; { 256 * 0.70 }
  BAR_INTEGER_SHIFT = 8;

type
  TBarCounter = record
    Pattern: array[0..4] of Integer;
    Sum: Integer;
    Count: Integer;
  end;

  TBarVote = record
    Text: String;
    Format: TCVTOOLBarcodeFormat;
    Count: Integer;
  end;

const
  A_OR_C_PATTERNS: array[0..39] of Integer = (
    3, 2, 1, 1,  2, 2, 2, 1,  2, 1, 2, 2,  1, 4, 1, 1,  1, 1, 3, 2,
    1, 2, 3, 1,  1, 1, 1, 4,  1, 3, 1, 2,  1, 2, 1, 3,  3, 1, 1, 2);

  AB_PATTERNS: array[0..79] of Integer = (
    3, 2, 1, 1,  2, 2, 2, 1,  2, 1, 2, 2,  1, 4, 1, 1,  1, 1, 3, 2,
    1, 2, 3, 1,  1, 1, 1, 4,  1, 3, 1, 2,  1, 2, 1, 3,  3, 1, 1, 2,
    1, 1, 2, 3,  1, 2, 2, 2,  2, 2, 1, 2,  1, 1, 4, 1,  2, 3, 1, 1,
    1, 3, 2, 1,  4, 1, 1, 1,  2, 1, 3, 1,  3, 1, 2, 1,  2, 1, 1, 3);

  FIRST_CHAR_ARRAY: array[0..31] of Byte = (
    0, 0, 0, 0, 0, 0, 0, 6, 0, 0, 0, 9, 0, 8, 3, 0,
    0, 0, 0, 5, 0, 7, 2, 0, 0, 4, 1, 0, 0, 0, 0, 0);

procedure CounterInit(var C: TBarCounter; const Count: Integer);
var
  I: Integer;
begin
  for I := 0 to 4 do
      C.Pattern[I] := 0;
  C.Sum := 0;
  C.Count := Count;
end;

function PatternTotal(const Pattern: array of Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(Pattern) do
      Inc(Result, Pattern[I]);
end;

function PatternMatchAt(const C: TBarCounter; const Pattern: array of Integer;
  const Offset, PatternLength, MaxIndividual: Integer): Integer;
var
  I, Total, PatternLen, UnitBarWidth, MaxIndividualScaled: Integer;
  Cnt, ScaledPattern, Variance, TotalVariance: Integer;
begin
  Total := C.Sum;
  PatternLen := 0;
  for I := 0 to PatternLength - 1 do
      Inc(PatternLen, Pattern[Offset + I]);
  if (Total < PatternLen) or (PatternLen = 0) then
      Exit(255);

  UnitBarWidth := (Total shl BAR_INTEGER_SHIFT) div PatternLen;
  MaxIndividualScaled := (MaxIndividual * UnitBarWidth) shr BAR_INTEGER_SHIFT;
  TotalVariance := 0;
  for I := 0 to C.Count - 1 do
    begin
      Cnt := C.Pattern[I] shl BAR_INTEGER_SHIFT;
      ScaledPattern := Pattern[Offset + I] * UnitBarWidth;
      Variance := Abs(Cnt - ScaledPattern);
      if Variance > MaxIndividualScaled then
          Exit(255);
      Inc(TotalVariance, Variance);
    end;
  if Total = 0 then
      Result := 255
  else
      Result := TotalVariance div Total;
end;

function PatternMatch(const C: TBarCounter; const Pattern: array of Integer;
  const MaxIndividual: Integer): Integer;
begin
  Result := PatternMatchAt(C, Pattern, 0, Length(Pattern), MaxIndividual);
end;

procedure FillCounter(const Line: array of Byte; Start: Integer;
  var C: TBarCounter; const Count: Integer);
var
  Color, Pos: Integer;
  Len: Integer;
begin
  CounterInit(C, Count);
  Len := Length(Line);
  if (Start < 0) or (Start >= Len) then
      Exit;
  Color := Line[Start];
  Pos := 0;
  while Start < Len do
    begin
      if Line[Start] = Color then
        begin
          Inc(C.Pattern[Pos]);
          Inc(C.Sum);
        end
      else
        begin
          Inc(Pos);
          if Pos = Count then
              Break;
          C.Pattern[Pos] := 1;
          Inc(C.Sum);
          Color := 255 - Color;
        end;
      Inc(Start);
    end;
end;

function FindGuardPatterns(const Line: array of Byte; RowOffset: Integer;
  const WhiteFirst: Boolean; const Pattern: array of Integer;
  var C: TBarCounter; out Start, Stop: Integer): Boolean;
var
  Color, PatternLength, CounterPosition, PatternStart, X: Integer;
  Total: Integer;
begin
  PatternLength := Length(Pattern);
  Color := BAR_BLACK;
  if WhiteFirst then
      Color := BAR_WHITE;
  if RowOffset < 0 then
      RowOffset := 0;
  while (RowOffset < Length(Line)) and (Line[RowOffset] <> Color) do
      Inc(RowOffset);
  CounterInit(C, PatternLength);
  CounterPosition := 0;
  PatternStart := RowOffset;
  for X := RowOffset to High(Line) do
    begin
      if Line[X] = Color then
        begin
          Inc(C.Pattern[CounterPosition]);
          Inc(C.Sum);
        end
      else
        begin
          if CounterPosition = PatternLength - 1 then
            begin
              if PatternMatch(C, Pattern, BAR_MAX_INDIVIDUAL_VARIANCE) <
                BAR_MAX_AVG_VARIANCE then
                begin
                  Start := PatternStart;
                  Stop := X;
                  Exit(True);
                end;
              Inc(PatternStart, C.Pattern[0] + C.Pattern[1]);
              Dec(C.Sum, C.Pattern[0] + C.Pattern[1]);
              for Total := 0 to PatternLength - 3 do
                  C.Pattern[Total] := C.Pattern[Total + 2];
              C.Pattern[PatternLength - 2] := 0;
              C.Pattern[PatternLength - 1] := 0;
              Dec(CounterPosition);
            end
          else
              Inc(CounterPosition);
          C.Pattern[CounterPosition] := 1;
          Inc(C.Sum);
          Color := 255 - Color;
        end;
    end;
  Result := False;
end;

function FindStartGuardPatterns(const Line: array of Byte;
  out Start, Stop: Integer): Boolean;
var
  C: TBarCounter;
  Pattern: array[0..2] of Integer;
  NextStart, QuietStart, X: Integer;
  IsFind: Boolean;
begin
  Pattern[0] := 1;
  Pattern[1] := 1;
  Pattern[2] := 1;
  NextStart := 0;
  while True do
    begin
      if not FindGuardPatterns(Line, NextStart, False, Pattern, C, Start, Stop) then
          Exit(False);
      NextStart := Stop;
      QuietStart := Max(Start - (Stop - Start), 0);
      IsFind := QuietStart <> Start;
      if IsFind then
        for X := QuietStart to Start - 1 do
          if Line[X] = BAR_BLACK then
            begin
              IsFind := False;
              Break;
            end;
      if IsFind then
          Exit(True);
    end;
end;

function DecodeDigit(const Line: array of Byte; var C: TBarCounter;
  const RowOffset: Integer; const Patterns: array of Integer;
  const PatternCount: Integer; const PatternStride: Integer): Integer;
var
  I, Variance, BestVariance, BestMatch: Integer;
  Offset: Integer;
begin
  FillCounter(Line, RowOffset, C, BAR_PATTERN_LENGTH);
  BestMatch := -1;
  BestVariance := BAR_MAX_AVG_VARIANCE;
  for I := 0 to PatternCount - 1 do
    begin
      Offset := I * PatternStride;
      Variance := PatternMatchAt(C, Patterns, Offset, PatternStride,
        BAR_MAX_INDIVIDUAL_VARIANCE);
      if Variance < BestVariance then
        begin
          BestVariance := Variance;
          BestMatch := I;
        end;
    end;
  Result := BestMatch;
end;

function IsValidCheckDigit(const Text: String; const DigitNumber: Integer): Boolean;
var
  I, Sum, Digit: Integer;
begin
  if Length(Text) <> DigitNumber then
      Exit(False);
  Sum := 0;
  for I := 1 to DigitNumber - 1 do
    begin
      Digit := Ord(Text[I]) - Ord('0');
      if ((DigitNumber - I) mod 2) = 1 then
          Inc(Sum, Digit * 3)
      else
          Inc(Sum, Digit);
    end;
  Result := (Ord(Text[DigitNumber]) - Ord('0')) =
    ((10 - (Sum mod 10)) mod 10);
end;

function DecodeEAN13(const Line: array of Byte): String;
var
  C: TBarCounter;
  I, Best, Start, Stop, FirstCharBit: Integer;
  Digit: Char;
  Text: String;
  Middle: array[0..4] of Integer;
  EndPattern: array[0..2] of Integer;
begin
  Result := '';
  if Length(Line) < 95 then
      Exit;
  if not FindStartGuardPatterns(Line, Start, Stop) then
      Exit;
  Text := StringOfChar('0', 13);
  Start := Stop;
  FirstCharBit := 0;
  for I := 1 to 6 do
    begin
      if Start >= Length(Line) then
          Exit;
      Best := DecodeDigit(Line, C, Start, AB_PATTERNS, 20, 4);
      if Best < 0 then
          Exit;
      Text[I + 1] := Chr(Ord('0') + (Best mod 10));
      Start := C.Sum + Start;
      if Best >= 10 then
          Inc(FirstCharBit, 1 shl I);
    end;
  if (FirstCharBit shr 2) > 31 then
      Exit;
  Digit := Chr(Ord('0') + FIRST_CHAR_ARRAY[FirstCharBit shr 2]);
  Text[1] := Digit;
  for I := 0 to 4 do
      Middle[I] := 1;
  C.Count := 5;
  if not FindGuardPatterns(Line, Start, True, Middle, C, Start, Stop) then
      Exit;
  Start := Stop;
  for I := 0 to 5 do
    begin
      if Start >= Length(Line) then
          Exit;
      Best := DecodeDigit(Line, C, Start, A_OR_C_PATTERNS, 10, 4);
      if Best < 0 then
          Exit;
      Text[I + 8] := Chr(Ord('0') + Best);
      Start := C.Sum + Start;
    end;
  EndPattern[0] := 1;
  EndPattern[1] := 1;
  EndPattern[2] := 1;
  C.Count := 3;
  if not FindGuardPatterns(Line, Start, False, EndPattern, C, Start, Stop) then
      Exit;
  if not IsValidCheckDigit(Text, 13) then
      Exit;
  Result := Text;
end;

function DecodeEAN8(const Line: array of Byte): String;
var
  C: TBarCounter;
  I, Best, Start, Stop: Integer;
  Text: String;
  Middle: array[0..4] of Integer;
  EndPattern: array[0..2] of Integer;
begin
  Result := '';
  if Length(Line) < 70 then
      Exit;
  if not FindStartGuardPatterns(Line, Start, Stop) then
      Exit;
  Text := StringOfChar('0', 8);
  Start := Stop;
  for I := 0 to 3 do
    begin
      if Start >= Length(Line) then
          Exit;
      Best := DecodeDigit(Line, C, Start, A_OR_C_PATTERNS, 10, 4);
      if Best < 0 then
          Exit;
      Text[I + 1] := Chr(Ord('0') + Best);
      Start := C.Sum + Start;
    end;
  for I := 0 to 4 do
      Middle[I] := 1;
  C.Count := 5;
  if not FindGuardPatterns(Line, Start, True, Middle, C, Start, Stop) then
      Exit;
  Start := Stop;
  for I := 0 to 3 do
    begin
      if Start >= Length(Line) then
          Exit;
      Best := DecodeDigit(Line, C, Start, A_OR_C_PATTERNS, 10, 4);
      if Best < 0 then
          Exit;
      Text[I + 5] := Chr(Ord('0') + Best);
      Start := C.Sum + Start;
    end;
  EndPattern[0] := 1;
  EndPattern[1] := 1;
  EndPattern[2] := 1;
  C.Count := 3;
  if not FindGuardPatterns(Line, Start, False, EndPattern, C, Start, Stop) then
      Exit;
  if not IsValidCheckDigit(Text, 8) then
      Exit;
  Result := Text;
end;

function ReverseLine(const Line: array of Byte): TByteArray;
var
  I, Len: Integer;
begin
  Len := Length(Line);
  SetLength(Result, Len);
  for I := 0 to Len - 1 do
      Result[I] := Line[Len - 1 - I];
end;

function DecodeLine(const Line: array of Byte; out Text: String;
  out Format: TCVTOOLBarcodeFormat): Boolean;
var
  Rev: TByteArray;
begin
  Text := DecodeEAN13(Line);
  if Text <> '' then
    begin
      Format := bfEAN13;
      Exit(True);
    end;
  Text := DecodeEAN8(Line);
  if Text <> '' then
    begin
      Format := bfEAN8;
      Exit(True);
    end;
  Rev := ReverseLine(Line);
  Text := DecodeEAN13(Rev);
  if Text <> '' then
    begin
      Format := bfEAN13;
      Exit(True);
    end;
  Text := DecodeEAN8(Rev);
  if Text <> '' then
    begin
      Format := bfEAN8;
      Exit(True);
    end;
  Text := '';
  Format := bfNone;
  Result := False;
end;

function DecodeBarcodeLine(const Line: array of Byte;
  out Text: String; out Format: TCVTOOLBarcodeFormat): Boolean;
begin
  Result := DecodeLine(Line, Text, Format);
end;

function OtsuThreshold(const Src: TRasterPlane8): Integer;
var
  Hist: array[0..255] of Int64;
  I, J, Threshold: Integer;
  Total, Sum, SumB, WB, MaxVariance: Int64;
  WFB, Between: Double;
begin
  for I := 0 to 255 do
      Hist[I] := 0;
  for J := 0 to Src.Height - 1 do
    for I := 0 to Src.Width - 1 do
        Inc(Hist[Src.Pixel[I, J]]);
  Total := Int64(Src.Width) * Src.Height;
  Sum := 0;
  for I := 0 to 255 do
      Inc(Sum, Int64(I) * Hist[I]);
  SumB := 0;
  WB := 0;
  MaxVariance := 0;
  Threshold := 0;
  for I := 0 to 255 do
    begin
      Inc(WB, Hist[I]);
      if WB = 0 then
          Continue;
      Inc(SumB, Int64(I) * Hist[I]);
      WFB := Total - WB;
      if WFB = 0 then
          Break;
      Between := (Int64(SumB) / WB - (Sum - SumB) / WFB);
      Between := Between * Between * WB * WFB;
      if Between >= MaxVariance then
        begin
          MaxVariance := Trunc(Between);
          Threshold := I;
        end;
    end;
  Result := Threshold;
end;

function DecodeBarcodePlaneSingle(const Src: TRasterPlane8): TCVTOOLBarcodeResult;
var
  Line: array of Byte;
  Votes: array[0..14] of TBarVote;
  VoteCount, I, J, Row, Step, Threshold, Best: Integer;
  Text: String;
  Format: TCVTOOLBarcodeFormat;
  Ok: Boolean;
begin
  Result.Text := '';
  Result.Format := bfNone;
  Result.Valid := False;
  Result.Confidence := 0;
  if (Src = nil) or (Src.Width <= 40) or (Src.Height <= 40) then
      Exit;

  Threshold := OtsuThreshold(Src);
  for I := 0 to 14 do
    begin
      Votes[I].Text := '';
      Votes[I].Format := bfNone;
      Votes[I].Count := 0;
    end;
  VoteCount := 0;
  Step := Src.Height div 17;
  if Step < 1 then
      Step := 1;
  SetLength(Line, Src.Width);
  for I := 0 to 14 do
    begin
      Row := (I + 1) * Step;
      if Row >= Src.Height then
          Row := Src.Height - 1;
      for J := 0 to Src.Width - 1 do
        if Src.Pixel[J, Row] > Threshold then
            Line[J] := BAR_WHITE
        else
            Line[J] := BAR_BLACK;
      Ok := DecodeLine(Line, Text, Format);
      if not Ok then
          Continue;
      Best := -1;
      for J := 0 to VoteCount - 1 do
        if (Votes[J].Text = Text) and (Votes[J].Format = Format) then
          begin
            Best := J;
            Break;
          end;
      if Best < 0 then
        begin
          if VoteCount >= 15 then
              Continue;
          Best := VoteCount;
          Inc(VoteCount);
          Votes[Best].Text := Text;
          Votes[Best].Format := Format;
        end;
      Inc(Votes[Best].Count);
    end;

  if VoteCount = 0 then
      Exit;
  Best := 0;
  for I := 1 to VoteCount - 1 do
    if Votes[I].Count > Votes[Best].Count then
        Best := I;
  Result.Text := Votes[Best].Text;
  Result.Format := Votes[Best].Format;
  Result.Valid := True;
  Result.Confidence := Votes[Best].Count / 15;
  if (Result.Format = bfEAN13) and (Result.Text[1] = '0') then
    begin
      Result.Text := Copy(Result.Text, 2, 12);
      Result.Format := bfUPCA;
    end;
end;

function RotatePlaneQuarter(const Src: TRasterPlane8): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  if Src = nil then
      Exit;
  Result.SetSize(Src.Height, Src.Width, 0);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        Result.Pixel[Src.Height - 1 - Y, X] := Src.Pixel[X, Y];
end;

function DecodeBarcodePlane(const Src: TRasterPlane8): TCVTOOLBarcodeResult;
var
  Cur, Tmp: TRasterPlane8;
  R: TCVTOOLBarcodeResult;
  K: Integer;
begin
  Result.Text := '';
  Result.Format := bfNone;
  Result.Valid := False;
  Result.Confidence := 0;
  if Src = nil then
      Exit;
  Result := DecodeBarcodePlaneSingle(Src);
  if Result.Valid and (Result.Confidence >= 1.0) then
      Exit;
  Cur := Src;
  for K := 1 to 3 do
    begin
      Tmp := RotatePlaneQuarter(Cur);
      if Cur <> Src then
          DisposeObject(Cur);
      Cur := Tmp;
      R := DecodeBarcodePlaneSingle(Cur);
      if R.Valid and ((not Result.Valid) or (R.Confidence > Result.Confidence)) then
          Result := R;
    end;
  if Cur <> Src then
      DisposeObject(Cur);
end;

end.
