{ VP8 (lossy) encoder.

  The design is deliberately "simple profile": every macroblock is coded as a
  16x16 intra block (no 4x4 submodes), the in-loop filter is switched off
  (level 0), there is no segmentation, one token partition and no probability
  updates (all 1056 slots keep the default table).  That keeps the number of
  moving parts small enough that the output can be verified bit for bit, while
  still exercising the full VP8 syntax a decoder cares about.

  The one property the whole file is built around: the encoder reconstructs
  every macroblock with the *same* routines the decoder uses (WebP_VP8_Pred_*,
  WebP_VP8_DoTransform, WebP_VP8_DoUVTransform, WebP_VP8_Store).  Prediction
  therefore cannot drift away from the decoder's view of the frame, which is
  what makes a lossy stream self-consistent without needing a separate
  reference decoder.

  Scaling note (important, easy to get wrong): the forward 4x4 transform is the
  classic libvpx integer transform multiplied by two at the end.  The decoder's
  inverse (WebP_VP8_Store) divides by 8, so a flat residual of v must be coded
  as coefficient 8*v; the plain libvpx forward yields 4*v, hence the doubling.
  The Walsh-Hadamard pair divides by 8 for the same reason, matching the
  decoder's WebP_VP8_Transform_WHT. }

const
  VP8_Enc_MaxDim = 16383;

type
  { Bool coder, the exact inverse of TWebP_BoolDecoder.

    Invariant: bits of Low above `Count` are already determined; they get
    emitted one byte at a time whenever eight of them have accumulated.  A
    carry out of the low part is propagated into the bytes already written, so
    the buffer must stay addressable (which it does: it is a memory buffer, not
    a stream). }
  TWebP_BoolEncoder = record
    Buf: PByte;
    Cap: Integer;
    Pos: Integer;        { bytes emitted }
    Range: LongWord;     { current interval width, >= 1 }
    Low: Int64;          { interval base, low bits still undetermined }
    Count: Integer;      { bits shifted since the last byte went out }
    Overflow: Boolean;
  end;

procedure WebP_BE_Need(var E: TWebP_BoolEncoder; const Extra: Integer);
var
  newcap: Integer;
  grown: PByte;
begin
  if E.Pos + Extra <= E.Cap then
    Exit;
  newcap := E.Cap * 2 + Extra + 64;
  grown := PByte(WebP_Alloc(newcap));
  if grown = nil then
    begin
      E.Overflow := True;
      Exit;
    end;
  FillChar(grown^, newcap, 0);
  if (E.Buf <> nil) and (E.Pos > 0) then
      Move(E.Buf^, grown^, E.Pos);
  WebP_Release_Byte(E.Buf);
  E.Buf := grown;
  E.Cap := newcap;
end;

procedure WebP_BE_Init(var E: TWebP_BoolEncoder; const Capacity: Integer);
begin
  FillChar(E, SizeOf(E), 0);
  E.Cap := 0;
  E.Buf := nil;
  WebP_BE_Need(E, Capacity + 64);
  E.Range := 255;
  E.Low := 0;
  E.Count := 0;
  E.Pos := 0;
end;

procedure WebP_BE_Release(var E: TWebP_BoolEncoder);
begin
  WebP_Release_Byte(E.Buf);
  E.Cap := 0;
  E.Pos := 0;
end;

{ Appends one byte, propagating a carry into the bytes already written. }
procedure WebP_BE_Put_Raw(var E: TWebP_BoolEncoder; const Value: Byte;
  const Carry: Int64);
var
  i: Integer;
  sum: Int64;
  rest: Int64;
begin
  WebP_BE_Need(E, 1);
  if E.Overflow then
    Exit;
  rest := Carry;
  if rest <> 0 then
    begin
      i := E.Pos - 1;
      while (i >= 0) and (rest <> 0) do
        begin
          sum := Int64(E.Buf[i]) + rest;
          E.Buf[i] := Byte(sum and $FF);
          rest := sum shr 8;
          Dec(i);
        end;
    end;
  E.Buf[E.Pos] := Value;
  Inc(E.Pos);
end;

procedure WebP_BE_Flush(var E: TWebP_BoolEncoder);
var
  v: Int64;
begin
  v := E.Low shr 8;
  WebP_BE_Put_Raw(E, Byte(v and $FF), v shr 8);
  E.Low := E.Low and $FF;
  E.Count := 0;
end;

procedure WebP_BE_PutBit(var E: TWebP_BoolEncoder; const Bit, Prob: Integer);
var
  split: LongWord;
begin
  { split is the width of the "bit == 0" interval: 1 + ((range-1) * prob) >> 8,
    which is exactly what WebP_BD_GetBit compares against. }
  split := 1 + LongWord(((E.Range - 1) * LongWord(Prob)) shr 8);
  if Bit <> 0 then
    begin
      E.Low := E.Low + Int64(split);
      E.Range := E.Range - split;
    end
  else
      E.Range := split;
  while E.Range < 128 do
    begin
      E.Range := E.Range shl 1;
      E.Low := E.Low shl 1;
      Inc(E.Count);
      if E.Count = 8 then
          WebP_BE_Flush(E);
    end;
end;

procedure WebP_BE_PutValue(var E: TWebP_BoolEncoder; const Value: LongWord;
  const Bits: Integer);
var
  i: Integer;
begin
  for i := Bits - 1 downto 0 do
      WebP_BE_PutBit(E, Integer((Value shr i) and 1), $80);
end;

procedure WebP_BE_PutSignedValue(var E: TWebP_BoolEncoder; const Value,
  Bits: Integer);
begin
  if Value < 0 then
    begin
      WebP_BE_PutValue(E, LongWord(-Value), Bits);
      WebP_BE_PutBit(E, 1, $80);
    end
  else
    begin
      WebP_BE_PutValue(E, LongWord(Value), Bits);
      WebP_BE_PutBit(E, 0, $80);
    end;
end;

{ Closes the stream: the interval centre is emitted so that the trailing zero
  bits cannot push the coded point across a decision boundary. }
procedure WebP_BE_Finish(var E: TWebP_BoolEncoder);
var
  i: Integer;
begin
  E.Low := E.Low + Int64(E.Range shr 1);
  for i := 0 to 1 do
    begin
      while E.Count < 8 do
        begin
          E.Low := E.Low shl 1;
          Inc(E.Count);
        end;
      WebP_BE_Flush(E);
    end;
end;

{ Diagnostic dump of the converted YUV planes.  Writes the visible part of each
  plane with no padding, in the same layout as `ffmpeg -pix_fmt yuv420p`, so the
  two files can be diffed directly. }
procedure WebP_Enc_Dump_Yuv(const FileName: string; const YPlane, UPlane,
  VPlane: PByte; const YStride, UvStride, Width, Height: Integer);
var
  fs: TFileStream;
  y, x: Integer;
  ch: Byte;
begin
  fs := TFileStream.Create(FileName, fmCreate);
  try
    for y := 0 to Height - 1 do
        fs.Write(YPlane[y * YStride], Width);
    for y := 0 to (Height div 2) - 1 do
        fs.Write(UPlane[y * UvStride], Width div 2);
    for y := 0 to (Height div 2) - 1 do
        fs.Write(VPlane[y * UvStride], Width div 2);
  finally
    fs.Free;
  end;
end;

{ Round trip self test of the arithmetic coder pair.  The encoder writes a
  deterministic sequence of (bit, probability) decisions and this unit's own
  decoder has to hand back the same decisions.  The whole VP8 encoder rests on
  these two routines being exact inverses, so when the bitstream and the
  decoder disagree this is the first thing to check. }
function WebP_Test_Bool_Coder(out ErrorMessage: string): Boolean;
const
  Count = 512;
var
  E: TWebP_BoolEncoder;
  bd: TWebP_BoolDecoder;
  bits: array[0..Count - 1] of Integer;
  probs: array[0..Count - 1] of Integer;
  i, seed, got: Integer;
begin
  Result := False;
  ErrorMessage := '';
  seed := 12345;
  for i := 0 to Count - 1 do
    begin
      seed := (seed * 1103515245 + 12345) and $7FFFFFFF;
      bits[i] := (seed shr 20) and 1;
      { Sweep the whole legal probability range, extremes included: the header
        writes 1056 flags with probabilities near 255, where a sloppy
        renormalisation shows up first. }
      probs[i] := 1 + (i mod 255);
    end;

  WebP_BE_Init(E, 64);
  try
    for i := 0 to Count - 1 do
        WebP_BE_PutBit(E, bits[i], probs[i]);
    WebP_BE_Finish(E);
    if E.Overflow then
      begin
        ErrorMessage := 'the boolean encoder overflowed';
        Exit;
      end;

    WebP_BD_Init(bd, E.Buf, E.Pos);
    for i := 0 to Count - 1 do
      begin
        got := WebP_BD_GetBit(bd, probs[i]);
        if got <> bits[i] then
          begin
            ErrorMessage := Format(
              'boolean coder mismatch at decision %d: wrote %d, read %d',
              [i, bits[i], got]);
            Exit;
          end;
      end;
    Result := True;
  finally
    WebP_BE_Release(E);
  end;
end;

{ ------------------------------------------------------------------------- }
{ Forward transforms.                                                        }
{ ------------------------------------------------------------------------- }

{ 4 point forward butterfly shared by both passes.  in0..in3 are the source
  samples of one row/column, out0..out3 the frequency coefficients.  The
  doubling that matches WebP_VP8_Store / 8 is applied here. }
procedure WebP_VP8_FDCT1D(const in0, in1, in2, in3: Integer;
  out a0, a1, a2, a3: Integer);
var
  s0, s1, s2, s3, t0, t1, t2, t3: Integer;
begin
  s0 := (in0 + in3) * 8;
  s1 := (in1 + in2) * 8;
  s2 := (in1 - in2) * 8;
  s3 := (in0 - in3) * 8;
  t0 := s0 + s1;
  t1 := s0 - s1;
  t2 := (s2 * 2217 + s3 * 5352 + 14500) shr 12;
  t3 := (s3 * 2217 - s2 * 5352 + 7500) shr 12;
  { The extra shl 1 turns libvpx's 4*v (flat input v) into the 8*v the
    decoder's ">> 3" inverse expects.  The +3 keeps the rounding symmetric. }
  a0 := (t0 + t2 + 3) shl 1 shr 4;
  a1 := (t1 + t3 + 3) shl 1 shr 4;
  a2 := (t1 - t3 + 3) shl 1 shr 4;
  a3 := (t0 - t2 + 3) shl 1 shr 4;
end;

{ Forward 4x4 transform of a residual block.  residual is row major with the
  given stride, coefficients come out in the decoder's index convention
  (index = 4 * vertical frequency + horizontal frequency), which is what the
  zigzag table and the inverse transform expect.

  This mirrors libwebp's dsp/enc.c FTransform_C step by step.  The two passes
  are deliberately *not* the same butterfly: the first pass scales the sum and
  difference terms by 8 (rounding with 1812 / 937 at 9 bits), the second pass
  uses 7 at 4 bits and 12000 / 51000 at 16 bits, plus the `a3 != 0` correction.
  Sharing one routine between the passes cannot reproduce those constants and
  leaves a flat block with spurious AC energy. }
procedure WebP_VP8_FDCT4x4(const Residual: PSmallInt; const Stride: Integer;
  const Coeffs: PSmallInt);
var
  tmp: array[0..15] of Integer;
  i: Integer;
  d0, d1, d2, d3, a0, a1, a2, a3: Integer;
begin
  { pass 1: horizontal, one row at a time }
  for i := 0 to 3 do
    begin
      d0 := Integer(Residual[i * Stride + 0]);
      d1 := Integer(Residual[i * Stride + 1]);
      d2 := Integer(Residual[i * Stride + 2]);
      d3 := Integer(Residual[i * Stride + 3]);
      a0 := d0 + d3;
      a1 := d1 + d2;
      a2 := d1 - d2;
      a3 := d0 - d3;
      tmp[0 + i * 4] := (a0 + a1) * 8;
      tmp[1 + i * 4] := WebP_VP8_Asr(a2 * 2217 + a3 * 5352 + 1812, 9);
      tmp[2 + i * 4] := (a0 - a1) * 8;
      tmp[3 + i * 4] := WebP_VP8_Asr(a3 * 2217 - a2 * 5352 + 937, 9);
    end;
  { pass 2: vertical, one column at a time }
  for i := 0 to 3 do
    begin
      a0 := tmp[0 + i] + tmp[12 + i];
      a1 := tmp[4 + i] + tmp[8 + i];
      a2 := tmp[4 + i] - tmp[8 + i];
      a3 := tmp[0 + i] - tmp[12 + i];
      Coeffs[0 + i] := SmallInt(WebP_VP8_Asr(a0 + a1 + 7, 4));
      Coeffs[4 + i] := SmallInt(WebP_VP8_Asr(a2 * 2217 + a3 * 5352 + 12000, 16) +
        Ord(a3 <> 0));
      Coeffs[8 + i] := SmallInt(WebP_VP8_Asr(a0 - a1 + 7, 4));
      Coeffs[12 + i] := SmallInt(WebP_VP8_Asr(a3 * 2217 - a2 * 5352 + 51000, 16));
    end;
  for i := 0 to 15 do
      if Coeffs[i] > 2047 then
          Coeffs[i] := 2047
      else if Coeffs[i] < -2047 then
          Coeffs[i] := -2047;
end;

{ Forward Walsh-Hadamard of the 16 luma DC coefficients.  Verbatim copy of
  libwebp's dsp/enc.c FTransformWHT_C, including its >>1 output scaling: the
  decoder's Transform_WHT is the matching inverse (its >>3 turns a flat DC
  array back into the original block DC), so dividing by 8 here as well would
  understate every block DC by a factor of four.

  The block index inside a group is k, the group itself i: block b of the
  macroblock contributes Dc[i * 4 + k] with b = 4 * i + k. }
procedure WebP_VP8_FWHT(const Dc: PSmallInt; const Out16: PSmallInt);
var
  tmp: array[0..15] of Integer;
  i, a0, a1, a2, a3, b0, b1, b2, b3: Integer;
begin
  for i := 0 to 3 do
    begin
      a0 := Integer(Dc[i * 4 + 0]) + Integer(Dc[i * 4 + 2]);
      a1 := Integer(Dc[i * 4 + 1]) + Integer(Dc[i * 4 + 3]);
      a2 := Integer(Dc[i * 4 + 1]) - Integer(Dc[i * 4 + 3]);
      a3 := Integer(Dc[i * 4 + 0]) - Integer(Dc[i * 4 + 2]);
      tmp[0 + i * 4] := a0 + a1;
      tmp[1 + i * 4] := a3 + a2;
      tmp[2 + i * 4] := a3 - a2;
      tmp[3 + i * 4] := a0 - a1;
    end;
  for i := 0 to 3 do
    begin
      a0 := tmp[0 + i] + tmp[8 + i];
      a1 := tmp[4 + i] + tmp[12 + i];
      a2 := tmp[4 + i] - tmp[12 + i];
      a3 := tmp[0 + i] - tmp[8 + i];
      b0 := a0 + a1;
      b1 := a3 + a2;
      b2 := a3 - a2;
      b3 := a0 - a1;
      Out16[0 + i] := SmallInt(WebP_VP8_Asr(b0, 1));
      Out16[4 + i] := SmallInt(WebP_VP8_Asr(b1, 1));
      Out16[8 + i] := SmallInt(WebP_VP8_Asr(b2, 1));
      Out16[12 + i] := SmallInt(WebP_VP8_Asr(b3, 1));
    end;
end;

{ Quantises one coefficient.  Rounding is symmetric so that ±d/q behave the
  same, and the dequantised value the decoder will see is qc * dq. }
function WebP_VP8_Quant(const Coeff, Dq: Integer): Integer;
begin
  if Dq < 1 then
    begin
      Result := 0;
      Exit;
    end;
  if Coeff > 0 then
      Result := (Coeff + (Dq shr 1)) div Dq
  else if Coeff < 0 then
      Result := -((-Coeff + (Dq shr 1)) div Dq)
  else
      Result := 0;
end;

{ ------------------------------------------------------------------------- }
{ Token writing: the exact mirror of WebP_VP8_Get_Coeffs / Get_Large_Value.  }
{ ------------------------------------------------------------------------- }

procedure WebP_VP8_Write_Large_Value(var E: TWebP_BoolEncoder; var D: TWebP_VP8;
  const type_idx, band, ctx, Value: Integer);
var
  probs: PByte;
  cat, extra, i: Integer;
  tab: PByte;
begin
  probs := WebP_VP8_Prob_Row(D, type_idx, band, ctx);
  if Value = 2 then
    begin
      WebP_BE_PutBit(E, 0, probs[3]);
      WebP_BE_PutBit(E, 0, probs[4]);
      Exit;
    end;
  if (Value = 3) or (Value = 4) then
    begin
      WebP_BE_PutBit(E, 0, probs[3]);
      WebP_BE_PutBit(E, 1, probs[4]);
      WebP_BE_PutBit(E, Value - 3, probs[5]);
      Exit;
    end;
  if (Value = 5) or (Value = 6) then
    begin
      WebP_BE_PutBit(E, 1, probs[3]);
      WebP_BE_PutBit(E, 0, probs[6]);
      WebP_BE_PutBit(E, 0, probs[7]);
      WebP_BE_PutBit(E, Value - 5, 159);
      Exit;
    end;
  if (Value >= 7) and (Value <= 10) then
    begin
      WebP_BE_PutBit(E, 1, probs[3]);
      WebP_BE_PutBit(E, 0, probs[6]);
      WebP_BE_PutBit(E, 1, probs[7]);
      WebP_BE_PutBit(E, (Value - 7) shr 1, 165);
      WebP_BE_PutBit(E, (Value - 7) and 1, 145);
      Exit;
    end;

  { The four "categories": 11..18, 19..34, 35..66, 67..2114.  The two selector
    bits choose the category and the category table supplies the probability
    of every remaining bit, most significant first. }
  if Value <= 18 then
    begin
      cat := 0;
      extra := Value - 11;
      tab := @VP8_Cat3[0];
    end
  else if Value <= 34 then
    begin
      cat := 1;
      extra := Value - 19;
      tab := @VP8_Cat4[0];
    end
  else if Value <= 66 then
    begin
      cat := 2;
      extra := Value - 35;
      tab := @VP8_Cat5[0];
    end
  else
    begin
      cat := 3;
      extra := Value - 67;
      tab := @VP8_Cat6[0];
    end;

  WebP_BE_PutBit(E, 1, probs[3]);
  WebP_BE_PutBit(E, 1, probs[6]);
  WebP_BE_PutBit(E, cat shr 1, probs[8]);
  WebP_BE_PutBit(E, cat and 1, probs[9 + (cat shr 1)]);

  { The category table supplies one probability per remaining bit, most
    significant bit first, exactly like the decoder's while loop. }
  i := 0;
  while tab[i] <> 0 do
      Inc(i);
  while i > 0 do
    begin
      Dec(i);
      WebP_BE_PutBit(E, (extra shr i) and 1, tab[0]);
      Inc(tab);
    end;
end;

{ WebP_Enc_Trace is defined near the end of this include; the coefficient probe
  below needs it earlier, hence the local forward declaration. }
procedure WebP_Enc_Trace(const Msg: string); forward;

{ Writes one 4x4 coefficient block from its quantised values and returns the
  position just past the last non zero coefficient - the same value the
  decoder's Get_Coeffs hands back to Parse_Residuals, so the nz bookkeeping
  stays identical on both sides. }
function WebP_VP8_Write_Block(var E: TWebP_BoolEncoder; var D: TWebP_VP8;
  const type_idx, ctx, first: Integer; const Qc: PSmallInt): Integer;
var
  n, pctx, mag: Integer;
  probe: Integer;
  probs: PByte;
  has_more: Boolean;
begin
  pctx := ctx;
  probs := WebP_VP8_Prob_Row(D, type_idx, first, pctx);
  n := first;
  while n < 16 do
    begin
      has_more := False;
      for probe := n to 15 do
        if Qc[probe] <> 0 then
          begin
            has_more := True;
            Break;
          end;
      if not has_more then
        begin
          WebP_BE_PutBit(E, 0, probs[0]);
          Result := n;
          Exit;
        end;
      WebP_BE_PutBit(E, 1, probs[0]);

      while Qc[n] = 0 do
        begin
          WebP_BE_PutBit(E, 0, probs[1]);
          Inc(n);
          if n = 16 then
            begin
              Result := 16;
              Exit;
            end;
          pctx := 0;
          probs := WebP_VP8_Prob_Row(D, type_idx, n, 0);
        end;
      WebP_BE_PutBit(E, 1, probs[1]);

      mag := Integer(Qc[n]);
      if mag < 0 then
          mag := -mag;
      if mag = 1 then
        begin
          WebP_BE_PutBit(E, 0, probs[2]);
          pctx := 1;
        end
      else
        begin
          WebP_BE_PutBit(E, 1, probs[2]);
          WebP_VP8_Write_Large_Value(E, D, type_idx, n, pctx, mag);
          pctx := 2;
        end;
      WebP_BE_PutBit(E, Ord(Qc[n] < 0), 128);

      Inc(n);
      if n < 16 then
          probs := WebP_VP8_Prob_Row(D, type_idx, n, pctx);
    end;
  Result := 16;
end;

{ ------------------------------------------------------------------------- }
{ Prediction helpers.                                                        }
{ ------------------------------------------------------------------------- }

{ Rebuilds the border window around a block inside a scratch buffer so a
  candidate predictor can be evaluated without touching the real cache.
  Layout: sdst = Scratch + 40, so sdst[-BPS-1] = Scratch[7],
  sdst[-BPS + k] = Scratch[8 + k] and sdst[j * BPS - 1] = Scratch[39 + j * BPS]. }
procedure WebP_Enc_Fill_Scratch(const Cache: PByte; const Size: Integer;
  const Scratch: PByte);
var
  k, j, lay: Integer;
begin
  lay := VP8_BPS;
  for k := -1 to Size - 1 do
      Scratch[8 + k] := Cache[k - lay];
  for j := 0 to Size - 1 do
      Scratch[39 + j * lay] := Cache[j * lay - 1];
end;

procedure WebP_Enc_Predict_Scratch(const Cache: PByte; const Size: Integer;
  const Mode: Integer; const Chroma: Boolean; const Scratch: PByte);
var
  sdst: PByte;
begin
  WebP_Enc_Fill_Scratch(Cache, Size, Scratch);
  sdst := Scratch + 40;
  if Chroma then
      WebP_VP8_Pred_Chroma8(Mode, sdst)
  else
      WebP_VP8_Pred_Luma16(Mode, sdst);
end;

function WebP_Enc_Sad(const A, B: PByte; const StrideA, StrideB,
  Size: Integer): Int64;
var
  x, y, d, v: Integer;
begin
  Result := 0;
  for y := 0 to Size - 1 do
    for x := 0 to Size - 1 do
      begin
        v := Integer(A[y * StrideA + x]) - Integer(B[y * StrideB + x]);
        if v < 0 then
          d := -v
        else
          d := v;
        Inc(Result, d);
      end;
end;

{ ------------------------------------------------------------------------- }
{ Diagnostics.                                                               }
{ ------------------------------------------------------------------------- }

{ Stage log for the encoder, enabled by pointing WEBPENC at a file.  The
  encoder has no reference decoder to lean on while it is being brought up,
  so a crash has to be locatable from outside the debugger: every stage
  boundary appends one line and the last line is where it died.

  The file stays open for the whole run.  Re-opening it per message wore out
  the Windows handle table on long runs, and the resulting failure surfaced as
  an access violation inside the log call itself - never re-open a Text file
  hundreds of times inside one encode. }
var
  WebP_Enc_Trace_File: Text;
  WebP_Enc_Trace_Open: Boolean;

procedure WebP_Enc_Trace(const Msg: string);
var
  fn: string;
begin
  if not WebP_Enc_Trace_Open then
    begin
      fn := GetEnvironmentVariable('WEBPENC');
      if fn = '' then
          Exit;
      AssignFile(WebP_Enc_Trace_File, fn);
      Rewrite(WebP_Enc_Trace_File);
      WebP_Enc_Trace_Open := True;
    end;
  WriteLn(WebP_Enc_Trace_File, Msg);
  Flush(WebP_Enc_Trace_File);
end;

{ ------------------------------------------------------------------------- }
{ Frame encoder.                                                             }
{ ------------------------------------------------------------------------- }

{ Quality to base quantiser index.  libwebp's own curve is not linear, but for
  a single segment stream the mapping only decides how coarse the output is;
  the value 36 at quality 75 reproduces what the libwebp muxer wrote into the
  q75 fixture, which keeps the two encoders comparable. }
function WebP_Enc_Quality_To_Qi(const Quality: Integer): Integer;
begin
  Result := ((100 - Quality) * 36) div 25;
  if Result < 0 then
      Result := 0;
  if Result > 127 then
      Result := 127;
end;

{ 15 bit (14 bit value) dimension words used by the VP8 picture header. }
procedure WebP_Enc_Write_Dim(const P: PByte; const Value: Integer);
begin
  P[0] := Byte(Value and $FF);
  P[1] := Byte((Value shr 8) and $7F);
end;

{ Chroma reduction: average the 2x2 RGB block first, then apply the BT.601
  conversion libwebp's encoder uses (dsp/yuv.h, YUV_FIX = 16). }
procedure WebP_Enc_Rgb_To_Yuv(const Pixels: PWebPColor; const Width,
  Height, YStride: Integer; const YPlane: PByte; const UPlane: PByte;
  const VPlane: PByte);
var
  x, y, sx, sy, x2, y2, count: Integer;
  r, g, b, v: LongWord;
  sum_r, sum_g, sum_b: Integer;
  luma, chroma_u, chroma_v: Integer;
  yrow: PByte;
  urow, vrow: PByte;
begin
  for y := 0 to (Height + 1) div 2 - 1 do
    begin
      urow := UPlane + y * (YStride div 2);
      vrow := VPlane + y * (YStride div 2);
      for x := 0 to (Width + 1) div 2 - 1 do
        begin
          sum_r := 0;
          sum_g := 0;
          sum_b := 0;
          count := 0;
          for sy := 0 to 1 do
            for sx := 0 to 1 do
              begin
                x2 := x * 2 + sx;
                y2 := y * 2 + sy;
                if (x2 >= Width) or (y2 >= Height) then
                    Continue;
                v := LongWord(Pixels[y2 * Width + x2]);
                Inc(sum_r, Integer((v shr 16) and $FF));
                Inc(sum_g, Integer((v shr 8) and $FF));
                Inc(sum_b, Integer(v and $FF));
                Inc(count);
              end;
          if count = 0 then
              count := 1;
          r := LongWord(sum_r div count);
          g := LongWord(sum_g div count);
          b := LongWord(sum_b div count);
          { YUV_FIX is 16, so the rounding term is half a unit in the 16 bit
            fixed point scale - (1 shl 15), not 128.  Using 128 shl 16 here
            adds 128 whole luma steps and drives nearly the whole picture into
            the 255 clamp. }
          chroma_u := (-9719 * Integer(r) - 19081 * Integer(g) + 28800 * Integer(b) + (128 shl 16) + (1 shl 15)) shr 16;
          chroma_v := (28800 * Integer(r) - 24116 * Integer(g) - 4684 * Integer(b) + (128 shl 16) + (1 shl 15)) shr 16;
          if chroma_u < 0 then
              chroma_u := 0;
          if chroma_u > 255 then
              chroma_u := 255;
          if chroma_v < 0 then
              chroma_v := 0;
          if chroma_v > 255 then
              chroma_v := 255;
          urow[x] := Byte(chroma_u);
          vrow[x] := Byte(chroma_v);
        end;
    end;

  for y := 0 to Height - 1 do
    begin
      yrow := YPlane + y * YStride;
      for x := 0 to Width - 1 do
        begin
          v := LongWord(Pixels[y * Width + x]);
          r := (v shr 16) and $FF;
          g := (v shr 8) and $FF;
          b := v and $FF;
          { Same rounding mistake as above: 1 shl 15 is half a luma step at
            YUV_FIX = 16. }
          luma := (16839 * Integer(r) + 33059 * Integer(g) + 6420 * Integer(b) + (16 shl 16) + (1 shl 15)) shr 16;
          if luma < 0 then
              luma := 0;
          if luma > 255 then
              luma := 255;
          yrow[x] := Byte(luma);
        end;
    end;
end;

{ Writes the intra mode trees exactly as WebP_VP8_Parse_Intra_Mode reads them. }
procedure WebP_Enc_Write_Modes(var E: TWebP_BoolEncoder; const YMode,
  UVMode: Integer);
begin
  { is_i4x4.  The reader asks for this bit before anything else in every macro
    block and negates it (libwebp: is_i4x4_ = !VP8GetBit(br, 145)), so 1 means
    "16x16 luma", the only thing this encoder emits.  Getting the polarity
    wrong also shifts every following decision, which is why such a stream
    decodes as noise instead of a slightly wrong picture. }
  WebP_BE_PutBit(E, 1, 145);

  { luma 16x16.  The reader's hard coded tree is
      bit(156)=0 -> bit(163): 0 = DC, 1 = VE
      bit(156)=1 -> bit(128): 0 = HE, 1 = TM
    so the modes cannot simply be written as a branch on "YMode >= 2": TM lives
    under the same first bit as HE. }
  case YMode of
    0:  { DC }
      begin
        WebP_BE_PutBit(E, 0, 156);
        WebP_BE_PutBit(E, 0, 163);
      end;
    2:  { VE }
      begin
        WebP_BE_PutBit(E, 0, 156);
        WebP_BE_PutBit(E, 1, 163);
      end;
    3:  { HE }
      begin
        WebP_BE_PutBit(E, 1, 156);
        WebP_BE_PutBit(E, 0, 128);
      end;
  else { TM }
    begin
      WebP_BE_PutBit(E, 1, 156);
      WebP_BE_PutBit(E, 1, 128);
    end;
  end;
  { chroma: DC / VE / HE / TM on a three level tree }
  case UVMode of
    0: WebP_BE_PutBit(E, 0, 142);
    2:
      begin
        WebP_BE_PutBit(E, 1, 142);
        WebP_BE_PutBit(E, 0, 114);
      end;
  else
    begin
      WebP_BE_PutBit(E, 1, 142);
      WebP_BE_PutBit(E, 1, 114);
      WebP_BE_PutBit(E, Ord(UVMode = 1), 183);
    end;
  end;
end;

{ ------------------------------------------------------------------------- }
{ Container assembly.                                                        }
{ ------------------------------------------------------------------------- }

{ Wraps a finished VP8 key frame payload into the RIFF file WebP requires.
  An alpha channel travels as an uncompressed ALPH chunk (compression method
  0), so the file becomes VP8X + ALPH + VP8 and no second compressor is
  involved.

  This sits in a function of its own: the frame encoder is a very large
  routine, and keeping the byte layout and its size arithmetic away from it
  makes both halves readable and testable. }
function WebP_Enc_Container(const Payload: PByte; const PayloadSize: Int64;
  const Pixels: PWebPColor; const Width, Height: Integer;
  const HasAlpha: Boolean; out Buffer: PByte; out BufferSize: Integer;
  out ErrorMessage: string): Boolean;
var
  alpha_size, payload_len, need: Integer;
  pos, i: Integer;
begin
  Result := False;
  Buffer := nil;
  BufferSize := 0;
  ErrorMessage := '';

  { Every size here stays in 32 bit integers: the canvas limit is 16383
    square, so a frame plus its full alpha plane is far below 2 GB. }
  if (PayloadSize <= 0) or (PayloadSize > 1000000000) then
    begin
      ErrorMessage := 'The encoded frame is too large to wrap';
      Exit;
    end;
  payload_len := Integer(PayloadSize);

  alpha_size := 0;
  if HasAlpha then
      alpha_size := 1 + Width * Height;

  { Reserve some slack rather than reproducing the exact chunk layout twice:
    the real size is only known once pos has walked through the chunks, so the
    RIFF length word is patched at the end. }
  need := payload_len + 40;
  if HasAlpha then
      Inc(need, 18 + alpha_size + 9);

  Buffer := PByte(WebP_Alloc(need));
  if Buffer = nil then
    begin
      ErrorMessage := 'Out of memory for the container';
      Exit;
    end;

  Buffer[0] := Ord('R');
  Buffer[1] := Ord('I');
  Buffer[2] := Ord('F');
  Buffer[3] := Ord('F');
  WebP_Enc_Put_U32(Buffer + 4, 0);     { patched once the size is known }
  Buffer[8] := Ord('W');
  Buffer[9] := Ord('E');
  Buffer[10] := Ord('B');
  Buffer[11] := Ord('P');
  pos := 12;

  if HasAlpha then
    begin
      Buffer[pos + 0] := Ord('V');
      Buffer[pos + 1] := Ord('P');
      Buffer[pos + 2] := Ord('8');
      Buffer[pos + 3] := Ord('X');
      WebP_Enc_Put_U32(Buffer + pos + 4, 10);
      Buffer[pos + 8] := $10;         { alpha flag }
      Buffer[pos + 12] := Byte((Width - 1) and $FF);
      Buffer[pos + 13] := Byte(((Width - 1) shr 8) and $FF);
      Buffer[pos + 14] := Byte(((Width - 1) shr 16) and $FF);
      Buffer[pos + 15] := Byte((Height - 1) and $FF);
      Buffer[pos + 16] := Byte(((Height - 1) shr 8) and $FF);
      Buffer[pos + 17] := Byte(((Height - 1) shr 16) and $FF);
      Inc(pos, 8 + 10);

      Buffer[pos + 0] := Ord('A');
      Buffer[pos + 1] := Ord('L');
      Buffer[pos + 2] := Ord('P');
      Buffer[pos + 3] := Ord('H');
      WebP_Enc_Put_U32(Buffer + pos + 4, LongWord(alpha_size));
      Buffer[pos + 8] := $00;  { method 0: raw, no filter, no preprocessing }
      for i := 0 to alpha_size - 2 do
          Buffer[pos + 9 + i] := Byte(LongWord(Pixels[i]) shr 24);
      Inc(pos, 8 + alpha_size);
      if Odd(alpha_size) then
          Inc(pos);
    end;

  Buffer[pos + 0] := Ord('V');
  Buffer[pos + 1] := Ord('P');
  Buffer[pos + 2] := Ord('8');
  Buffer[pos + 3] := Ord(' ');
  WebP_Enc_Put_U32(Buffer + pos + 4, LongWord(payload_len));
  Move(Payload^, Buffer[pos + 8], payload_len);
  Inc(pos, 8 + payload_len);
  if Odd(payload_len) then
      Inc(pos);

  BufferSize := pos;
  WebP_Enc_Put_U32(Buffer + 4, LongWord(pos - 8));

  Result := True;
end;

function WebP_Encode_VP8(const Pixels: PWebPColor; const Width, Height,
  Quality: Integer; const HasAlpha: Boolean; out Buffer: PByte;
  out BufferSize: Integer; out ErrorMessage: string): Boolean;
var
  D: TWebP_VP8;
  E_hdr, E_tok: TWebP_BoolEncoder;
  ysrc, usrc, vsrc: PByte;
  ystride, uvstride, mb_w, mb_h, mb_x, mb_y: Integer;
  y_dst, u_dst, v_dst, top_yuv, top_yuv_next: PByte;
  block: ^TWebP_VP8_MBData;
  mb, left: PMb;
  scratch: PByte;
  srow: PByte;
  residual, raw, qc, y2raw, y2q, y2d, dcvals, dcbuf: array[0..383] of SmallInt;
  i, n, b, j, x, y, off, ctx, first: Integer;
  ac_type, tnz, lnz, l, nz, pred, best_mode, m, sad, uvmode_best: Integer;
  nmag, magsum: Integer;
  ch, by, bx: Integer;
  nz_coeffs, non_zero_y, non_zero_uv, out_t_nz, out_l_nz, bits: LongWord;
  dc_nz: Integer;
  src_y, src_u, src_v: PByte;
  qi: Integer;
  dq_y1_dc, dq_y1_ac, dq_y2_dc, dq_y2_ac, dq_uv_dc, dq_uv_ac: Integer;
  hdr_len, tok_len, total, sad_y_best, sad_uv_best: Int64;
  payload: PByte;
  q0: Integer;
  v2: Integer;
  { Token order view of one 4x4 block.  The coefficient arrays are kept in
    raster order (that is what the transforms and the reconstruction use), but
    VP8 codes them in zig-zag order, so every block needs this second view. }
  qtok: array[0..15] of SmallInt;
  ytok: array[0..15] of SmallInt;
begin
  Result := False;
  Buffer := nil;
  BufferSize := 0;
  ErrorMessage := '';

  { Every pointer and buffer owner below is released by the single finally
    block at the end of this function, so they must all start out nil/empty:
    an early Exit that skips their allocation would otherwise free garbage. }
  payload := nil;
  ysrc := nil;
  usrc := nil;
  vsrc := nil;
  scratch := nil;
  FillChar(D, SizeOf(D), 0);
  FillChar(E_hdr, SizeOf(E_hdr), 0);
  FillChar(E_tok, SizeOf(E_tok), 0);

  if (Width < 1) or (Height < 1) or (Width > VP8_Enc_MaxDim) or
    (Height > VP8_Enc_MaxDim) then
    begin
      ErrorMessage := 'Unsupported VP8 dimensions';
      Exit;
    end;
  if Pixels = nil then
    begin
      ErrorMessage := 'No pixel data';
      Exit;
    end;

  mb_w := (Width + 15) shr 4;
  mb_h := (Height + 15) shr 4;
  ystride := mb_w * 16;
  uvstride := ystride shr 1;

  ysrc := PByte(WebP_Alloc(ystride * mb_h * 16));
  usrc := PByte(WebP_Alloc(uvstride * mb_h * 8));
  vsrc := PByte(WebP_Alloc(uvstride * mb_h * 8));
  scratch := PByte(WebP_Alloc(32 * 20));
  if (ysrc = nil) or (usrc = nil) or (vsrc = nil) or (scratch = nil) then
    begin
      ErrorMessage := 'Out of memory while encoding';
      WebP_Release_Byte(ysrc);
      WebP_Release_Byte(usrc);
      WebP_Release_Byte(vsrc);
      WebP_Release_Byte(scratch);
      Exit;
    end;
  FillChar(ysrc[0], ystride * mb_h * 16, 128);
  FillChar(usrc[0], uvstride * mb_h * 8, 128);
  FillChar(vsrc[0], uvstride * mb_h * 8, 128);
  try
    WebP_Enc_Rgb_To_Yuv(Pixels, Width, Height, ystride, ysrc, usrc, vsrc);
    WebP_Enc_Trace('yuv done');
    { WEBPDUMP=<file> writes the converted planes out so the YUV conversion can
      be compared byte by byte against an external reference. }
    if GetEnvironmentVariable('WEBPDUMP') <> '' then
        WebP_Enc_Dump_Yuv(GetEnvironmentVariable('WEBPDUMP'), ysrc, usrc, vsrc,
          ystride, uvstride, Width, Height);

    FillChar(D, SizeOf(D), 0);
    D.MbW := mb_w;
    D.MbH := mb_h;
    SetLength(D.MbData, mb_w);
    SetLength(D.MbInfo, mb_w + 1);
    D.YuvT := PByte(WebP_Alloc(mb_w * 32));
    if D.YuvT = nil then
      begin
        ErrorMessage := 'Out of memory for the top row cache';
        Exit;
      end;
    FillChar(D.YuvT[0], mb_w * 32, 127);
    for i := 0 to 3 do
      for n := 0 to 7 do
        for j := 0 to 2 do
          for m := 0 to 10 do
              D.Bands[i, n, j, m] := VP8_CoeffsProba0[i, n, j, m];
    D.UseSkipProba := 0;
    D.SkipP := 0;
    D.UseSegment := 0;
    D.Level := 0;
    D.FilterType := 0;

    qi := WebP_Enc_Quality_To_Qi(Quality);
    dq_y1_dc := Integer(VP8_DcTable[qi]);
    dq_y1_ac := Integer(VP8_AcTable[qi]);
    dq_y2_dc := Integer(VP8_DcTable[qi]) * 2;
    dq_y2_ac := (Integer(VP8_AcTable[qi]) * 101581) shr 16;
    if dq_y2_ac < 8 then
        dq_y2_ac := 8;
    q0 := qi;
    if q0 > 117 then
        q0 := 117;
    dq_uv_dc := Integer(VP8_DcTable[q0]);
    dq_uv_ac := Integer(VP8_AcTable[qi]);
    D.Dqm[0].Y1[0] := dq_y1_dc;
    D.Dqm[0].Y1[1] := dq_y1_ac;
    D.Dqm[0].Y2[0] := dq_y2_dc;
    D.Dqm[0].Y2[1] := dq_y2_ac;
    D.Dqm[0].UV[0] := dq_uv_dc;
    D.Dqm[0].UV[1] := dq_uv_ac;
    D.Dqm[0].UVQuant := qi;

    { ---- header of the first partition ---- }
    WebP_BE_Init(E_hdr, 4096);
    WebP_BE_PutBit(E_hdr, 0, 128);        { colours space }
    WebP_BE_PutBit(E_hdr, 0, 128);        { clamping type }
    WebP_BE_PutBit(E_hdr, 0, 128);        { segmentation off }
    WebP_BE_PutBit(E_hdr, 0, 128);        { filter: simple }
    WebP_BE_PutValue(E_hdr, 0, 6);        { filter level 0 }
    WebP_BE_PutValue(E_hdr, 0, 3);        { sharpness }
    WebP_BE_PutBit(E_hdr, 0, 128);        { no loop filter deltas }
    WebP_BE_PutValue(E_hdr, 0, 2);        { one token partition }
    WebP_BE_PutValue(E_hdr, LongWord(qi), 7);
    for i := 1 to 5 do
        WebP_BE_PutBit(E_hdr, 0, 128);    { no quantiser deltas }
    WebP_BE_PutBit(E_hdr, 0, 128);        { no probability update }
    for i := 0 to 3 do
      for n := 0 to 7 do
        for j := 0 to 2 do
          for m := 0 to 10 do
              WebP_BE_PutBit(E_hdr, 0, VP8_CoeffsUpdateProba[i, n, j, m]);
    WebP_BE_PutBit(E_hdr, 0, 128);        { no skip probability }

    WebP_BE_Init(E_tok, 8192);
    WebP_Enc_Trace('headers done');

    { ---- macroblock loop ---- }
    for mb_y := 0 to mb_h - 1 do
      begin
        y_dst := @D.YuvB[VP8_Y_OFF];
        u_dst := @D.YuvB[VP8_U_OFF];
        v_dst := @D.YuvB[VP8_V_OFF];

        { Row borders, identical to WebP_VP8_Reconstruct_Row. }
        for j := 0 to 15 do
            y_dst[j * VP8_BPS - 1] := 129;
        for j := 0 to 7 do
          begin
            u_dst[j * VP8_BPS - 1] := 129;
            v_dst[j * VP8_BPS - 1] := 129;
          end;
        if mb_y > 0 then
          begin
            y_dst[-1 - VP8_BPS] := 129;
            u_dst[-1 - VP8_BPS] := 129;
            v_dst[-1 - VP8_BPS] := 129;
          end
        else
          begin
            FillChar((y_dst - VP8_BPS - 1)^, 16 + 4 + 1, 127);
            FillChar((u_dst - VP8_BPS - 1)^, 8 + 1, 127);
            FillChar((v_dst - VP8_BPS - 1)^, 8 + 1, 127);
          end;
        D.MbInfo[0].nz_ := 0;
        D.MbInfo[0].nz_dc_ := 0;
        D.MbX := 0;
        D.MbY := mb_y;

        for mb_x := 0 to mb_w - 1 do
          begin
            block := @D.MbData[mb_x];
            FillChar(block^, SizeOf(block^), 0);

            if mb_x > 0 then
              begin
                for j := -1 to 15 do
                    Move((y_dst + j * VP8_BPS + 12)^, (y_dst + j * VP8_BPS - 4)^, 4);
                for j := -1 to 7 do
                  begin
                    Move((u_dst + j * VP8_BPS + 4)^, (u_dst + j * VP8_BPS - 4)^, 4);
                    Move((v_dst + j * VP8_BPS + 4)^, (v_dst + j * VP8_BPS - 4)^, 4);
                  end;
              end;

            top_yuv := D.YuvT + mb_x * 32;
            top_yuv_next := top_yuv + 32;
            if mb_y > 0 then
              begin
                Move(top_yuv[0], (y_dst - VP8_BPS)^, 16);
                Move(top_yuv[16], (u_dst - VP8_BPS)^, 8);
                Move(top_yuv[24], (v_dst - VP8_BPS)^, 8);
              end;

            src_y := ysrc + (mb_y * 16) * ystride + mb_x * 16;
            src_u := usrc + (mb_y * 8) * uvstride + mb_x * 8;
            src_v := vsrc + (mb_y * 8) * uvstride + mb_x * 8;

            { ---- luma mode selection by SAD ---- }
            best_mode := 0;
            sad_y_best := -1;
            for m := 0 to 3 do
              begin
                pred := WebP_VP8_Check_Mode(mb_x, mb_y, m);
                WebP_Enc_Predict_Scratch(y_dst, 16, pred, False, scratch);
                sad := WebP_Enc_Sad(src_y, scratch + 40, ystride, VP8_BPS, 16);
                if (sad_y_best < 0) or (sad < sad_y_best) then
                  begin
                    sad_y_best := sad;
                    best_mode := m;
                  end;
              end;

            { ---- chroma mode: one mode shared by both planes ---- }
            uvmode_best := 0;
            sad_uv_best := -1;
            for m := 0 to 3 do
              begin
                pred := WebP_VP8_Check_Mode(mb_x, mb_y, m);
                WebP_Enc_Predict_Scratch(u_dst, 8, pred, True, scratch);
                sad := WebP_Enc_Sad(src_u, scratch + 40, uvstride, VP8_BPS, 8);
                WebP_Enc_Predict_Scratch(v_dst, 8, pred, True, scratch);
                sad := sad + WebP_Enc_Sad(src_v, scratch + 40, uvstride, VP8_BPS, 8);
                if (sad_uv_best < 0) or (sad < sad_uv_best) then
                  begin
                    sad_uv_best := sad;
                    uvmode_best := m;
                  end;
              end;

            if mb_y <= 1 then
                WebP_Enc_Trace(Format('mb %d,%d modes', [mb_x, mb_y]));
            block^.is_i4x4 := 0;
            block^.imodes[0] := Byte(best_mode);
            block^.uvmode := Byte(uvmode_best);
            block^.segment := 0;
            block^.skip := 0;
            WebP_Enc_Write_Modes(E_hdr, best_mode, uvmode_best);

            { ---- luma: prediction, forward transform, quantisation ---- }
            pred := WebP_VP8_Check_Mode(mb_x, mb_y, best_mode);
            WebP_VP8_Pred_Luma16(pred, y_dst);
            for b := 0 to 15 do
              begin
                off := VP8_Scan[b];
                srow := src_y + (off div VP8_BPS) * ystride + (off mod VP8_BPS);
                for y := 0 to 3 do
                  for x := 0 to 3 do
                      residual[y * 4 + x] := SmallInt(Integer(srow[y * ystride + x]) -
                        Integer(y_dst[off + y * VP8_BPS + x]));
                WebP_VP8_FDCT4x4(@residual[0], 4, @raw[0]);
                dcvals[b] := raw[0];
                for n := 1 to 15 do
                    qc[b * 16 + n] := SmallInt(WebP_VP8_Quant(Integer(raw[n]), dq_y1_ac));
                qc[b * 16 + 0] := 0;      { the DC travels in the Y2 block }
                block^.coeffs[b * 16 + 0] := 0;
                for n := 1 to 15 do
                    block^.coeffs[b * 16 + n] := SmallInt(Integer(qc[b * 16 + n]) * dq_y1_ac);
              end;

            { ---- Y2: Walsh-Hadamard of the 16 DCs ---- }
            WebP_VP8_FWHT(@dcvals[0], @y2raw[0]);
            for n := 0 to 15 do
              begin
                if n = 0 then
                    y2q[n] := SmallInt(WebP_VP8_Quant(Integer(y2raw[n]), dq_y2_dc))
                else
                    y2q[n] := SmallInt(WebP_VP8_Quant(Integer(y2raw[n]), dq_y2_ac));
                if n = 0 then
                    y2d[n] := SmallInt(Integer(y2q[n]) * dq_y2_dc)
                else
                    y2d[n] := SmallInt(Integer(y2q[n]) * dq_y2_ac);
              end;

            mb := @D.MbInfo[mb_x + 1];
            left := @D.MbInfo[0];
            ctx := Integer(mb^.nz_dc_) + Integer(left^.nz_dc_);
            if mb_y <= 1 then
                WebP_Enc_Trace(Format('mb %d,%d y2', [mb_x, mb_y]));
            for n := 0 to 15 do
                ytok[n] := y2q[Integer(VP8_Zigzag[n])];
            nz := WebP_VP8_Write_Block(E_tok, D, 1, ctx, 0, @ytok[0]);
            mb^.nz_dc_ := Byte(Ord(nz > 0));
            left^.nz_dc_ := mb^.nz_dc_;

            FillChar(dcbuf[0], SizeOf(dcbuf), 0);
            if nz > 1 then
                WebP_VP8_Transform_WHT(@y2d[0], @dcbuf[0])
            else
              begin
                v2 := WebP_VP8_Asr(Integer(y2d[0]) + 3, 3);
                for n := 0 to 15 do
                    dcbuf[n * 16] := SmallInt(v2);
              end;
            for n := 0 to 15 do
                block^.coeffs[n * 16 + 0] := dcbuf[n * 16];

            { ---- luma AC tokens ---- }
            non_zero_y := 0;
            out_t_nz := 0;
            out_l_nz := 0;
            tnz := mb^.nz_ and $0f;
            lnz := left^.nz_ and $0f;
            off := 0;
            for y := 0 to 3 do
              begin
                l := lnz and 1;
                nz_coeffs := 0;
                for x := 0 to 3 do
                  begin
                    ctx := l + (tnz and 1);
                    for n := 0 to 15 do
                        qtok[n] := qc[off + Integer(VP8_Zigzag[n])];
                    nz := WebP_VP8_Write_Block(E_tok, D, 0, ctx, 1, @qtok[0]);
                    if nz > 1 then
                        l := 1
                    else
                        l := 0;
                    tnz := (tnz shr 1) or (l shl 7);
                    if block^.coeffs[off] <> 0 then
                        nz_coeffs := WebP_VP8_NzCodeBits(nz_coeffs, nz, 1)
                    else
                        nz_coeffs := WebP_VP8_NzCodeBits(nz_coeffs, nz, 0);
                    Inc(off, 16);
                  end;
                tnz := tnz shr 4;
                lnz := (lnz shr 1) or (l shl 7);
                non_zero_y := (non_zero_y shl 8) or nz_coeffs;
              end;
            out_t_nz := LongWord(tnz);
            out_l_nz := LongWord(lnz shr 4);

            { ---- chroma: prediction, residual, transform, quantisation ----
              The 8x8 chroma plane is coded as four 4x4 blocks per component,
              laid out exactly where the token loop below expects them and in
              the order it walks them.  Skipping this step (which is what
              happened before) leaves the chroma tokens describing whatever the
              coefficient array happened to hold, so the decoder reproduces
              noise even though every token is syntactically valid. }
            pred := WebP_VP8_Check_Mode(mb_x, mb_y, block^.uvmode);
            WebP_VP8_Pred_Chroma8(pred, u_dst);
            WebP_VP8_Pred_Chroma8(pred, v_dst);
            for ch := 0 to 1 do
              begin
                if ch = 0 then
                    srow := src_u
                else
                    srow := src_v;
                for by := 0 to 1 do
                  for bx := 0 to 1 do
                    begin
                      off := (16 + ch * 4 + by * 2 + bx) * 16;
                      for y := 0 to 3 do
                        for x := 0 to 3 do
                          begin
                            if ch = 0 then
                                v2 := Integer(srow[(by * 4 + y) * uvstride + bx * 4 + x]) -
                                  Integer(u_dst[(by * 4 + y) * VP8_BPS + bx * 4 + x])
                            else
                                v2 := Integer(srow[(by * 4 + y) * uvstride + bx * 4 + x]) -
                                  Integer(v_dst[(by * 4 + y) * VP8_BPS + bx * 4 + x]);
                            residual[y * 4 + x] := SmallInt(v2);
                          end;
                      WebP_VP8_FDCT4x4(@residual[0], 4, @raw[0]);
                      for n := 0 to 15 do
                        begin
                          if n = 0 then
                            begin
                              qc[off + n] := SmallInt(WebP_VP8_Quant(Integer(raw[n]), dq_uv_dc));
                              block^.coeffs[off + n] := SmallInt(Integer(qc[off + n]) * dq_uv_dc);
                            end
                          else
                            begin
                              qc[off + n] := SmallInt(WebP_VP8_Quant(Integer(raw[n]), dq_uv_ac));
                              block^.coeffs[off + n] := SmallInt(Integer(qc[off + n]) * dq_uv_ac);
                            end;
                        end;
                    end;
              end;

            { ---- chroma tokens ---- }
            if mb_y <= 1 then
                WebP_Enc_Trace(Format('mb %d,%d chroma', [mb_x, mb_y]));
            off := 16 * 16;
            non_zero_uv := 0;
            for i := 0 to 1 do
              begin
                nz_coeffs := 0;
                tnz := (mb^.nz_ shr (4 + 2 * i)) and $ff;
                lnz := (left^.nz_ shr (4 + 2 * i)) and $ff;
                for y := 0 to 1 do
                  begin
                    l := lnz and 1;
                    for x := 0 to 1 do
                      begin
                        ctx := l + (tnz and 1);
                        for n := 0 to 15 do
                            qtok[n] := qc[off + Integer(VP8_Zigzag[n])];
                        nz := WebP_VP8_Write_Block(E_tok, D, 2, ctx, 0, @qtok[0]);
                        if nz > 0 then
                            l := 1
                        else
                            l := 0;
                        tnz := (tnz shr 1) or (l shl 3);
                        if block^.coeffs[off] <> 0 then
                            nz_coeffs := WebP_VP8_NzCodeBits(nz_coeffs, nz, 1)
                        else
                            nz_coeffs := WebP_VP8_NzCodeBits(nz_coeffs, nz, 0);
                        Inc(off, 16);
                      end;
                    tnz := tnz shr 2;
                    lnz := (lnz shr 1) or (l shl 5);
                  end;
                non_zero_uv := non_zero_uv or (nz_coeffs shl (4 * 2 * i));
                out_t_nz := out_t_nz or (LongWord(tnz shl 4) shl (2 * i));
                out_l_nz := out_l_nz or (LongWord(lnz and $f0) shl (2 * i));
              end;
            mb^.nz_ := Byte(out_t_nz);
            left^.nz_ := Byte(out_l_nz);

            block^.non_zero_y := non_zero_y;
            block^.non_zero_uv := non_zero_uv;
            block^.dither := 0;

            { ---- reconstruction, using the decoder's own routines ---- }
            if mb_y <= 1 then
                WebP_Enc_Trace(Format('mb %d,%d recon', [mb_x, mb_y]));
            bits := block^.non_zero_y;
            if bits <> 0 then
              for n := 0 to 15 do
                begin
                  WebP_VP8_DoTransform(bits, @block^.coeffs[n * 16], y_dst + VP8_Scan[n]);
                  bits := bits shl 2;
                end;

            { The chroma prediction was already built before the residuals were
              taken; DoUVTransform adds the dequantised residuals to it in place
              exactly like the decoder does. }
            WebP_VP8_DoUVTransform(block^.non_zero_uv, @block^.coeffs[16 * 16], u_dst);
            WebP_VP8_DoUVTransform(block^.non_zero_uv shr 8, @block^.coeffs[20 * 16], v_dst);

            if mb_y < mb_h - 1 then
              begin
                Move((y_dst + 15 * VP8_BPS)^, top_yuv[0], 16);
                Move((u_dst + 7 * VP8_BPS)^, top_yuv[16], 8);
                Move((v_dst + 7 * VP8_BPS)^, top_yuv[24], 8);
              end;

            Inc(D.MbX);
          end;
      end;

    WebP_BE_Finish(E_hdr);
    WebP_BE_Finish(E_tok);
    WebP_Enc_Trace(Format('mb loop done, hdr=%d tok=%d', [E_hdr.Pos, E_tok.Pos]));
    if E_hdr.Overflow or E_tok.Overflow then
      begin
        ErrorMessage := 'VP8 bitstream overflow';
        Exit;
      end;

    hdr_len := E_hdr.Pos;
    tok_len := E_tok.Pos;
    total := 10 + hdr_len + tok_len;
    if total > 2000000000 then
      begin
        ErrorMessage := 'Frame too large to encode';
        Exit;
      end;
    payload := PByte(WebP_Alloc(Integer(total)));
    if payload = nil then
      begin
        ErrorMessage := 'Out of memory for the frame';
        Exit;
      end;
    FillChar(payload^, Integer(total), 0);

    v2 := Integer((1 shl 4) or ((LongWord(hdr_len) shl 5) and $00FFFFFF));
    payload[0] := Byte(v2 and $FF);
    payload[1] := Byte((v2 shr 8) and $FF);
    payload[2] := Byte((v2 shr 16) and $FF);
    payload[3] := $9d;
    payload[4] := $01;
    payload[5] := $2a;
    WebP_Enc_Write_Dim(payload + 6, Width);
    WebP_Enc_Write_Dim(payload + 8, Height);
    Move(E_hdr.Buf^, payload[10], hdr_len);
    WebP_Enc_Trace('payload filled');
    Move(E_tok.Buf^, payload[10 + hdr_len], tok_len);
    WebP_Enc_Trace('token partition copied');

    { ---- container ---- }
    if not WebP_Enc_Container(payload, total, Pixels, Width, Height, HasAlpha,
      Buffer, BufferSize, ErrorMessage) then
        Exit;

    Result := True;
  finally
    WebP_Enc_Trace('fin: payload');
    WebP_Release_Byte(payload);
    if not Result then
        WebP_Release_Byte(Buffer);
    WebP_Enc_Trace('fin: ysrc');
    WebP_Release_Byte(ysrc);
    WebP_Enc_Trace('fin: usrc');
    WebP_Release_Byte(usrc);
    WebP_Enc_Trace('fin: vsrc');
    WebP_Release_Byte(vsrc);
    WebP_Enc_Trace('fin: scratch');
    WebP_Release_Byte(scratch);
    WebP_Enc_Trace('fin: yuvt');
    WebP_Release_Byte(D.YuvT);
    WebP_Enc_Trace('fin: mbdata');
    SetLength(D.MbData, 0);
    SetLength(D.MbInfo, 0);
    WebP_Enc_Trace('fin: be');
    WebP_BE_Release(E_hdr);
    WebP_Enc_Trace('fin: be tok');
    WebP_BE_Release(E_tok);
    WebP_Enc_Trace('fin: done');
  end;
end;
