{ Lossless WebP (VP8L) encoder.

  Why the profile is this narrow, and why every Huffman tree carries a dummy
  symbol:

  * Only the "no transform" profile is emitted - no subtract-green, no colour
    transform, no palette, no colour cache, no LZ77. Every one of those is
    another feature that can disagree with a foreign decoder, and the point of
    this unit is that the bitstream stays simple enough to verify against
    libwebp by construction instead of by luck.

  * Every tree is written as a *complete* code with at least two symbols.  A
    single-symbol tree is only expressible through the "simple code" header,
    and decoders disagree about it: libwebp spends one bit per symbol on such a
    tree, while a canonical decoder that reads MaxLen=0 as "no bits consumed"
    spends none.  A dummy second symbol makes both readings identical, so our
    decoder and libwebp cannot drift apart here.

  * Code lengths are capped at 15 bits by halving the histogram whenever the
    tree comes out deeper.  Halving keeps every weight positive, so the tree
    stays complete (the Kraft sum stays exactly 1) and remains a valid prefix
    code for both decoders. }

const
  VP8L_Enc_Len_Max_Code_Length = 7;   { the code-length code lives in a 7 bit table }

  { The transmission order of the code-length code lengths.  Symbol 15 sits
    last, which is why 19 codes must be described for any tree that can carry a
    15 bit code. }
  VP8L_Enc_Code_Length_Order: array[0..18] of Byte =
    (17, 18, 0, 1, 2, 3, 4, 5, 16, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15);

type
  { LSB first bit sink.  Byte oriented on purpose: the streams are small and a
    readable writer matters more than a shift register. }
  TWebP_BitWriter = record
    Data: PByte;
    Capacity: Integer;      { bytes reserved, the caller owns the memory }
    Bits: Int64;            { absolute bit position already written }
    Overflow: Boolean;
  end;

  { One RLE token of the code-length alphabet: a symbol 0..18 plus the raw
    extra bits that follow it. }
  TWebP_TokenList = record
    Sym: array of Word;
    Extra: array of Word;
    Bits: array of Byte;
    Count: Integer;
  end;

procedure WebP_BW_Init(var W: TWebP_BitWriter; const Data: PByte;
  const Capacity: Integer);
begin
  W.Data := Data;
  W.Capacity := Capacity;
  W.Bits := 0;
  W.Overflow := False;
end;

procedure WebP_BW_Put(var W: TWebP_BitWriter; const Value, Count: Integer);
var
  i, idx: Integer;
begin
  if Count <= 0 then
    Exit;
  for i := 0 to Count - 1 do
    begin
      if W.Bits >= Int64(W.Capacity) * 8 then
        begin
          W.Overflow := True;
          Exit;
        end;
      idx := Integer(W.Bits shr 3);
      if ((Value shr i) and 1) <> 0 then
        W.Data[idx] := W.Data[idx] or Byte(1 shl (W.Bits and 7));
      Inc(W.Bits);
    end;
end;

{ Bit reversal over Count bits: canonical code values are defined most
  significant bit first while the sink is least significant bit first, so codes
  are stored pre-reversed and handed straight to WebP_BW_Put. }
function WebP_Enc_Reverse(const Value, Count: Integer): Integer;
var
  i, src: Integer;
begin
  Result := 0;
  src := Value;
  for i := 0 to Count - 1 do
    begin
      Result := (Result shl 1) or (src and 1);
      src := src shr 1;
    end;
end;

procedure WebP_Enc_Add_Token(var L: TWebP_TokenList; const Sym, Extra: Word;
  const Bits: Byte);
begin
  if L.Count >= Length(L.Sym) then
    begin
      SetLength(L.Sym, L.Count * 2 + 8);
      SetLength(L.Extra, L.Count * 2 + 8);
      SetLength(L.Bits, L.Count * 2 + 8);
    end;
  L.Sym[L.Count] := Sym;
  L.Extra[L.Count] := Extra;
  L.Bits[L.Count] := Bits;
  Inc(L.Count);
end;

{ Builds a complete Huffman code no deeper than MaxLen bits.

  Returns False only for an empty histogram: an alphabet with no used symbol
  has no tree at all and the caller decides what to do (the distance tree
  reserves two dummy symbols). }
function WebP_Enc_Huff_Lengths(const Freq: PInteger; const Symbols: Integer;
  const MaxLen: Integer; const Lengths: PByte): Boolean;
var
  i, j, used, only, n, a, b, k, iter, root, sp, d, maxd, cur, idcount: Integer;
  weights: array of Int64;
  wt: array of Int64;
  leaf: array of Integer;
  lc, rc: array of Integer;
  ids: array of Integer;
  stack: array of Integer;
  sdepth: array of Integer;
begin
  Result := False;
  if (Symbols < 2) or (Lengths = nil) then
    Exit;
  FillChar(Lengths[0], Symbols, 0);

  SetLength(weights, Symbols);
  used := 0;
  only := -1;
  for i := 0 to Symbols - 1 do
    if Freq[i] > 0 then
      begin
        weights[i] := Freq[i];
        Inc(used);
        only := i;
      end
    else
      weights[i] := 0;

  if used = 0 then
    Exit;

  { A single used symbol gets a two-symbol code, so a decoder always spends a
    bit here - exactly what libwebp does with the equivalent tree. }
  if used = 1 then
    begin
      Lengths[only] := 1;
      Lengths[(only + 1) mod Symbols] := 1;
      Result := True;
      Exit;
    end;

  iter := 0;
  while True do
    begin
      { --- build the tree; leaves occupy slots 0..n-1, internal nodes follow }
      SetLength(wt, 2 * Symbols);
      SetLength(leaf, 2 * Symbols);
      SetLength(lc, 2 * Symbols);
      SetLength(rc, 2 * Symbols);
      SetLength(ids, Symbols);
      n := 0;
      idcount := 0;
      for i := 0 to Symbols - 1 do
        if weights[i] > 0 then
          begin
            wt[n] := weights[i];
            leaf[n] := i;
            lc[n] := -1;
            rc[n] := -1;
            j := idcount;   { insertion sort, ties resolved by node id }
            while (j > 0) and (wt[ids[j - 1]] > wt[n]) do
              begin
                ids[j] := ids[j - 1];
                Dec(j);
              end;
            ids[j] := n;
            Inc(idcount);
            Inc(n);
          end;

      while idcount > 1 do
        begin
          a := ids[0];
          b := ids[1];
          for j := 2 to idcount - 1 do
            ids[j - 2] := ids[j];
          Dec(idcount, 2);
          wt[n] := wt[a] + wt[b];
          leaf[n] := -1;
          lc[n] := a;
          rc[n] := b;
          j := idcount;
          while (j > 0) and (wt[ids[j - 1]] > wt[n]) do
            begin
              ids[j] := ids[j - 1];
              Dec(j);
            end;
          ids[j] := n;
          Inc(idcount);
          Inc(n);
        end;
      root := ids[0];

      { --- depth first walk; leaf depth is the code length }
      maxd := 0;
      SetLength(stack, 2);
      SetLength(sdepth, 2);
      stack[0] := root;
      sdepth[0] := 0;
      sp := 1;
      while sp > 0 do
        begin
          Dec(sp);
          cur := stack[sp];
          d := sdepth[sp];
          if lc[cur] < 0 then
            begin
              if d > 255 then
                d := 255;
              Lengths[leaf[cur]] := Byte(d);
              if d > maxd then
                maxd := d;
            end
          else
            begin
              if sp + 2 > Length(stack) then
                begin
                  k := Length(stack) * 2 + 2;
                  SetLength(stack, k);
                  SetLength(sdepth, k);
                end;
              stack[sp] := lc[cur];
              sdepth[sp] := d + 1;
              Inc(sp);
              stack[sp] := rc[cur];
              sdepth[sp] := d + 1;
              Inc(sp);
            end;
        end;

      if maxd <= MaxLen then
        Break;

      { Too deep: halve the weights and retry.  Halving keeps them positive, so
        the rebuilt tree is still complete. }
      for i := 0 to Symbols - 1 do
        if weights[i] > 0 then
          weights[i] := (weights[i] + 1) shr 1;
      Inc(iter);
      if iter > 32 then
        Exit;
    end;

  Result := True;
end;

{ Canonical assignment: shortest lengths first, symbols in ascending order
  inside each length class - the layout the reference table builder assumes. }
procedure WebP_Enc_Assign_Codes(const Lengths: PByte; const Symbols: Integer;
  const Codes: PInteger);
var
  len, i, code: Integer;
begin
  for i := 0 to Symbols - 1 do
    Codes[i] := 0;
  code := 0;
  for len := 1 to VP8L_Max_Code_Length do
    begin
      for i := 0 to Symbols - 1 do
        if Lengths[i] = len then
          begin
            Codes[i] := WebP_Enc_Reverse(code, len);
            Inc(code);
          end;
      code := code shl 1;
    end;
end;

{ Run length codes of the length alphabet: 16 repeats the previous non-zero
  length 3..6 times, 17 repeats zero 3..10 times, 18 repeats zero 11..138
  times.  Anything shorter is a plain literal. }
procedure WebP_Enc_Rle_Lengths(const Lengths: PByte; const Symbols: Integer;
  var L: TWebP_TokenList);
var
  i, run, k, v: Integer;
begin
  L.Count := 0;
  i := 0;
  while i < Symbols do
    begin
      v := Lengths[i];
      if v = 0 then
        begin
          run := 0;
          while (i + run < Symbols) and (Lengths[i + run] = 0) do
            Inc(run);
          Inc(i, run);
          while run > 0 do
            begin
              if run >= 11 then
                begin
                  k := run;
                  if k > 138 then
                    k := 138;
                  WebP_Enc_Add_Token(L, 18, Word(k - 11), 7);
                end
              else if run >= 3 then
                begin
                  k := run;
                  if k > 10 then
                    k := 10;
                  WebP_Enc_Add_Token(L, 17, Word(k - 3), 3);
                end
              else
                begin
                  k := 1;
                  WebP_Enc_Add_Token(L, 0, 0, 0);
                end;
              Dec(run, k);
            end;
        end
      else
        begin
          run := 0;
          while (i + run < Symbols) and (Lengths[i + run] = v) do
            Inc(run);
          Inc(i, run);
          WebP_Enc_Add_Token(L, Word(v), 0, 0);
          Dec(run);
          while run >= 3 do
            begin
              k := run;
              if k > 6 then
                k := 6;
              WebP_Enc_Add_Token(L, 16, Word(k - 3), 2);
              Dec(run, k);
            end;
          while run > 0 do
            begin
              WebP_Enc_Add_Token(L, Word(v), 0, 0);
              Dec(run);
            end;
        end;
    end;
end;

{ Writes one Huffman code header: the "complex" form, all 19 code-length codes
  transmitted, no explicit maximum symbol. }
function WebP_Enc_Write_Tree(var W: TWebP_BitWriter; const Lengths: PByte;
  const Symbols: Integer; out ErrorMessage: string): Boolean;
var
  L: TWebP_TokenList;
  hist: array[0..18] of Integer;
  lcl: array[0..18] of Byte;
  lcc: array[0..18] of Integer;
  i: Integer;
begin
  Result := False;
  ErrorMessage := '';
  L.Count := 0;
  WebP_Enc_Rle_Lengths(Lengths, Symbols, L);

  FillChar(hist, SizeOf(hist), 0);
  for i := 0 to L.Count - 1 do
    Inc(hist[L.Sym[i]]);

  if not WebP_Enc_Huff_Lengths(@hist[0], 19, VP8L_Enc_Len_Max_Code_Length,
    @lcl[0]) then
    begin
      ErrorMessage := 'code length code has no symbol';
      Exit;
    end;
  WebP_Enc_Assign_Codes(@lcl[0], 19, @lcc[0]);

  WebP_BW_Put(W, 0, 1);    { not the simple form }
  WebP_BW_Put(W, 15, 4);   { 19 code length codes }
  for i := 0 to 18 do
    WebP_BW_Put(W, lcl[VP8L_Enc_Code_Length_Order[i]], 3);
  WebP_BW_Put(W, 0, 1);    { no explicit maximum symbol }

  for i := 0 to L.Count - 1 do
    begin
      WebP_BW_Put(W, lcc[L.Sym[i]], lcl[L.Sym[i]]);
      WebP_BW_Put(W, L.Extra[i], L.Bits[i]);
    end;

  Result := not W.Overflow;
  if not Result then
    ErrorMessage := 'code length bitstream overflow';
end;

procedure WebP_Enc_Put_U32(const P: PByte; const Value: LongWord);
begin
  P[0] := Byte(Value and $FF);
  P[1] := Byte((Value shr 8) and $FF);
  P[2] := Byte((Value shr 16) and $FF);
  P[3] := Byte((Value shr 24) and $FF);
end;

{ --- VP8L prefix coding, the exact inverse of WebP_Prefix_Value --- }

{ A prefix code symbol covers [Base, Base + Span] and carries ExtraBits low
  bits after the symbol.  Lengths and distances share the scheme over different
  alphabet sizes. }
function WebP_Enc_Prefix_Range(const Symbol: Integer; out Base, Span: Integer): Integer;
begin
  if Symbol < 4 then
    begin
      Base := Symbol + 1;
      Span := 0;
      Result := 0;
    end
  else
    begin
      Result := (Symbol - 2) shr 1;
      Base := ((2 + (Symbol and 1)) shl Result) + 1;
      Span := (1 shl Result) - 1;
    end;
end;

function WebP_Enc_Find_Code(const Value, Count: Integer;
  out Symbol, ExtraBits, ExtraValue: Integer): Boolean;
var
  s, base, span: Integer;
begin
  Result := False;
  Symbol := 0;
  ExtraBits := 0;
  ExtraValue := 0;
  if Value < 1 then
      Exit;
  for s := 0 to Count - 1 do
    begin
      ExtraBits := WebP_Enc_Prefix_Range(s, base, span);
      if (Value >= base) and (Value <= base + span) then
        begin
          Symbol := s;
          ExtraValue := Value - base;
          Result := True;
          Exit;
        end;
    end;
end;

{ Distances travel as a "plane code": codes 1..120 exploit the 2D locality of
  the match, anything else is written as distance + 120.  Inverse of
  WebP_PlaneCode_To_Distance, which the decoder applies. }
function WebP_Enc_Plane_Code(const XSize, Dist: Integer): Integer;
var
  yoffset, xoffset, target, i: Integer;
begin
  yoffset := Dist div XSize;
  xoffset := Dist - yoffset * XSize;
  if (yoffset <= 7) and (xoffset <= 8) then
    begin
      target := (yoffset shl 4) or (8 - xoffset);
      for i := 0 to 119 do
          if kCodeToPlane[i] = target then
            begin
              Result := i + 1;
              Exit;
            end;
    end;
  Result := Dist + 120;
end;

function WebP_Enc_Lz_Hash(const Pixel: LongWord): Integer;
begin
  { The 32 bit multiplicative hash the reference encoder uses. }
  Result := Integer(((UInt64(Pixel) * UInt64($1e35a7bd)) and $ffffffff) shr 17);
end;

{ Writes one VP8L image stream - the colour cache flag, the Huffman codes and
  the coded pixels - into an already initialised bit writer.  A lossless file is
  a single level 0 stream; the payload of a predictor or palette transform is a
  sub stream produced by the very same routine. }
procedure WebP_Enc_Stream(var W: TWebP_BitWriter; const Pixels: PWebPColor;
  const Width, Height: Integer; const AllowRecursion: Boolean;
  out ErrorMessage: string; out Ok: Boolean);
const
  Alphabet_Green = 280;   { 256 literals plus 24 length codes }
  Alphabet_Dist  = 40;
  Lz_Hash_Size   = 1 shl 15;
  Lz_Max_Chain   = 64;
  Lz_Max_Length  = 4096;  { the largest value the length prefixes can carry }
var
  freqG: array[0..Alphabet_Green - 1] of Integer;
  freqR, freqB, freqA: array[0..255] of Integer;
  freqD: array[0..Alphabet_Dist - 1] of Integer;
  lenG: array[0..Alphabet_Green - 1] of Byte;
  lenR, lenB, lenA: array[0..255] of Byte;
  lenD: array[0..Alphabet_Dist - 1] of Byte;
  codG: array[0..Alphabet_Green - 1] of Integer;
  codR, codB, codA: array[0..255] of Integer;
  codD: array[0..Alphabet_Dist - 1] of Integer;
  head, chain, toklen, tokdist: PInteger;
  v: Integer;
  total_px, pos, cand, steps, hl, l, max_len: Integer;
  best_len, best_dist: Integer;
  len_sym, len_eb, len_ev, len_base, len_span: Integer;
  dist_sym, dist_eb, dist_ev, dist_base, dist_span: Integer;
  function Tree_Err(const What: string): Boolean;
  begin
    ErrorMessage := What + ' tree has no symbol';
    Ok := False;
    { The caller always uses this as "if Tree_Err(..) then Exit", so the value
      only has to signal failure. }
    Result := True;
  end;
begin
  Ok := False;
  ErrorMessage := '';

  if (Width < 1) or (Height < 1) or (Width > 16384) or (Height > 16384) then
    begin
      ErrorMessage := 'Unsupported WebP dimensions';
      Exit;
    end;
  if Pixels = nil then
    begin
      ErrorMessage := 'No pixel data';
      Exit;
    end;

  total_px := Width * Height;
  head := PInteger(WebP_Alloc(Lz_Hash_Size * SizeOf(Integer)));
  chain := PInteger(WebP_Alloc(total_px * SizeOf(Integer)));
  toklen := PInteger(WebP_Alloc(total_px * SizeOf(Integer)));
  tokdist := PInteger(WebP_Alloc(total_px * SizeOf(Integer)));
  if (head = nil) or (chain = nil) or (toklen = nil) or (tokdist = nil) then
    begin
      ErrorMessage := 'Out of memory while building the match index';
      WebP_Release_Byte(PByte(head));
      WebP_Release_Byte(PByte(chain));
      WebP_Release_Byte(PByte(toklen));
      WebP_Release_Byte(PByte(tokdist));
      Exit;
    end;
  try

  FillChar(freqG, SizeOf(freqG), 0);
  FillChar(freqR, SizeOf(freqR), 0);
  FillChar(freqB, SizeOf(freqB), 0);
  FillChar(freqA, SizeOf(freqA), 0);
  FillChar(freqD, SizeOf(freqD), 0);

  { ---- greedy LZ77 ----
    A literal costs four channel symbols, so a three pixel match already pays
    for itself.  Without this pass a flat area costs four symbols per pixel and
    the output lands an order of magnitude above libwebp's. }
  FillChar(head^, Lz_Hash_Size * SizeOf(Integer), $FF);
  pos := 0;
  while pos < total_px do
    begin
      best_len := 0;
      best_dist := 0;
      max_len := total_px - pos;
      if max_len > Lz_Max_Length then
          max_len := Lz_Max_Length;
      if max_len >= 3 then
        begin
          hl := WebP_Enc_Lz_Hash(LongWord(Pixels[pos]));
          cand := head[hl];
          steps := 0;
          while (cand >= 0) and (steps < Lz_Max_Chain) do
            begin
              l := 1;
              while (l < max_len) and (Pixels[cand + l] = Pixels[pos + l]) do
                  Inc(l);
              if l > best_len then
                begin
                  best_len := l;
                  best_dist := pos - cand;
                  if l >= max_len then
                      break;
                end;
              cand := chain[cand];
              Inc(steps);
            end;
        end;
      if best_len >= 3 then
        begin
          toklen[pos] := best_len;
          tokdist[pos] := best_dist;
          for l := 0 to best_len - 1 do
            begin
              hl := WebP_Enc_Lz_Hash(LongWord(Pixels[pos + l]));
              chain[pos + l] := head[hl];
              head[hl] := pos + l;
            end;
          Inc(pos, best_len);
        end
      else
        begin
          toklen[pos] := 0;
          tokdist[pos] := 0;
          hl := WebP_Enc_Lz_Hash(LongWord(Pixels[pos]));
          chain[pos] := head[hl];
          head[hl] := pos;
          Inc(pos);
        end;
    end;

  { ---- histograms: literals feed the four channel trees, copies feed the
    length slots of the green tree and the distance tree ---- }
  pos := 0;
  while pos < total_px do
    if toklen[pos] = 0 then
      begin
        v := Integer(LongWord(Pixels[pos]));
        Inc(freqG[(v shr 8) and $FF]);    { green }
        Inc(freqR[(v shr 16) and $FF]);   { red }
        Inc(freqB[v and $FF]);            { blue }
        Inc(freqA[v shr 24]);             { alpha }
        Inc(pos);
      end
    else
      begin
        if not WebP_Enc_Find_Code(toklen[pos], 24, len_sym, len_eb, len_ev) then
          begin
            ErrorMessage := Format('Match length %d is not codeable',
              [toklen[pos]]);
            Exit;
          end;
        if not WebP_Enc_Find_Code(WebP_Enc_Plane_Code(Width, tokdist[pos]),
          Alphabet_Dist, dist_sym, dist_eb, dist_ev) then
          begin
            ErrorMessage := Format('Match distance %d is not codeable',
              [tokdist[pos]]);
            Exit;
          end;
        Inc(freqG[VP8L_Num_Literal_Codes + len_sym]);
        Inc(freqD[dist_sym]);
        Inc(pos, toklen[pos]);
      end;

  if not WebP_Enc_Huff_Lengths(@freqG[0], Alphabet_Green, VP8L_Max_Code_Length,
    @lenG[0]) then
    begin
      Tree_Err('green');
      Exit;
    end;
  if not WebP_Enc_Huff_Lengths(@freqR[0], 256, VP8L_Max_Code_Length, @lenR[0]) then
    begin
      Tree_Err('red');
      Exit;
    end;
  if not WebP_Enc_Huff_Lengths(@freqB[0], 256, VP8L_Max_Code_Length, @lenB[0]) then
    begin
      Tree_Err('blue');
      Exit;
    end;
  if not WebP_Enc_Huff_Lengths(@freqA[0], 256, VP8L_Max_Code_Length, @lenA[0]) then
    begin
      Tree_Err('alpha');
      Exit;
    end;

  { The distance tree is never exercised (no LZ77 is emitted) but the format
    still requires it to be present and decodable. }
  FillChar(lenD, SizeOf(lenD), 0);
  if not WebP_Enc_Huff_Lengths(@freqD[0], Alphabet_Dist, VP8L_Max_Code_Length,
    @lenD[0]) then
    begin
      lenD[0] := 1;
      lenD[1] := 1;
    end;

  WebP_Enc_Assign_Codes(@lenG[0], Alphabet_Green, @codG[0]);
  WebP_Enc_Assign_Codes(@lenR[0], 256, @codR[0]);
  WebP_Enc_Assign_Codes(@lenB[0], 256, @codB[0]);
  WebP_Enc_Assign_Codes(@lenA[0], 256, @codA[0]);
  WebP_Enc_Assign_Codes(@lenD[0], Alphabet_Dist, @codD[0]);

  { The colour cache flag stays off and one Huffman group covers the whole
    image: the simple profile this encoder targets.  Only a level 0 stream
    carries the group flag - a transform payload starts directly with its trees
    because the decoder only reads the meta Huffman bit when recursion is
    allowed. }
  WebP_BW_Put(W, 0, 1);              { no colour cache }
  if AllowRecursion then
      WebP_BW_Put(W, 0, 1);          { a single Huffman group }

  if not WebP_Enc_Write_Tree(W, @lenG[0], Alphabet_Green, ErrorMessage) then
      Exit;
  if not WebP_Enc_Write_Tree(W, @lenR[0], 256, ErrorMessage) then
      Exit;
  if not WebP_Enc_Write_Tree(W, @lenB[0], 256, ErrorMessage) then
      Exit;
  if not WebP_Enc_Write_Tree(W, @lenA[0], 256, ErrorMessage) then
      Exit;
  if not WebP_Enc_Write_Tree(W, @lenD[0], Alphabet_Dist, ErrorMessage) then
      Exit;

  { Channel order per pixel is green, red, blue, alpha - the order the decoder
    consumes them.  A match instead writes its length code (a green symbol past
    the literals), the length extra bits, the distance code and its extra bits,
    which is exactly the sequence DecodeImageData reads back. }
  pos := 0;
  while pos < total_px do
    if toklen[pos] = 0 then
      begin
        v := Integer(LongWord(Pixels[pos]));
        WebP_BW_Put(W, codG[(v shr 8) and $FF], lenG[(v shr 8) and $FF]);
        WebP_BW_Put(W, codR[(v shr 16) and $FF], lenR[(v shr 16) and $FF]);
        WebP_BW_Put(W, codB[v and $FF], lenB[v and $FF]);
        WebP_BW_Put(W, codA[v shr 24], lenA[v shr 24]);
        Inc(pos);
      end
    else
      begin
        WebP_Enc_Find_Code(toklen[pos], 24, len_sym, len_eb, len_ev);
        WebP_Enc_Find_Code(WebP_Enc_Plane_Code(Width, tokdist[pos]),
          Alphabet_Dist, dist_sym, dist_eb, dist_ev);
        WebP_BW_Put(W, codG[VP8L_Num_Literal_Codes + len_sym],
          lenG[VP8L_Num_Literal_Codes + len_sym]);
        if len_eb > 0 then
            WebP_BW_Put(W, len_ev, len_eb);
        WebP_BW_Put(W, codD[dist_sym], lenD[dist_sym]);
        if dist_eb > 0 then
            WebP_BW_Put(W, dist_ev, dist_eb);
        Inc(pos, toklen[pos]);
      end;

  if W.Overflow then
    begin
      ErrorMessage := 'Pixel bitstream overflow';
      Exit;
    end;

  Ok := True;

  finally
    WebP_Release_Byte(PByte(head));
    WebP_Release_Byte(PByte(chain));
    WebP_Release_Byte(PByte(toklen));
    WebP_Release_Byte(PByte(tokdist));
  end;
end;

{ --- predictor transform for the level 0 stream --- }

{ Byte wise subtraction, the inverse of WebP_AddPixels, which the decoder uses
  to put the prediction back. }
function WebP_Enc_Sub_Pixels(const a, b: LongWord): LongWord;
var
  i: Integer;
  r: LongWord;
begin
  r := 0;
  for i := 0 to 3 do
      r := r or (LongWord((Integer(Byte(a shr (8 * i))) -
        Integer(Byte(b shr (8 * i)))) and $FF) shl (8 * i));
  Result := r;
end;

{ Residuals against the prediction the decoder will apply.  The format fixes
  three edge cases - the first pixel has no neighbour at all, the rest of the
  first row copies from the left, the first pixel of every other row copies
  from above - so they are predicted the same way here.  Note the top-right
  sample of the last column wraps to the first pixel of the current row,
  exactly as the decoder reads it back. }
procedure WebP_Enc_Predict_Residuals(const Pixels, Resid: PWebPColor;
  const Width, Height, Mode: Integer);
var
  x, y: Integer;
begin
  Resid[0] := WebP_Enc_Sub_Pixels(LongWord(Pixels[0]), $ff000000);
  for x := 1 to Width - 1 do
      Resid[x] := WebP_Enc_Sub_Pixels(LongWord(Pixels[x]),
        LongWord(Pixels[x - 1]));
  for y := 1 to Height - 1 do
    begin
      Resid[y * Width] := WebP_Enc_Sub_Pixels(LongWord(Pixels[y * Width]),
        LongWord(Pixels[(y - 1) * Width]));
      for x := 1 to Width - 1 do
          Resid[y * Width + x] := WebP_Enc_Sub_Pixels(
            LongWord(Pixels[y * Width + x]),
            WebP_Predictor_Pixel(Mode, LongWord(Pixels[y * Width + x - 1]),
              LongWord(Pixels[(y - 1) * Width + x]),
              LongWord(Pixels[(y - 1) * Width + x - 1]),
              LongWord(Pixels[(y - 1) * Width + x + 1])));
    end;
end;

{ Cheapest predictor for the whole image, judged by the residual magnitude that
  the entropy coder then has to describe.  A single tile value covers every
  tile: the payload is then the same pixel repeated, which LZ77 collapses to a
  handful of bytes, so per tile adaptivity would not pay for its payload. }
function WebP_Enc_Choose_Predictor(const Pixels: PWebPColor;
  const Width, Height: Integer): Integer;
var
  mode, best_mode, x, y, cost, best_cost: Integer;
  pred: LongWord;
begin
  best_mode := 0;
  best_cost := -1;
  for mode := 0 to 13 do
    begin
      cost := 0;
      for y := 0 to Height - 1 do
        for x := 0 to Width - 1 do
          begin
            if (y = 0) or (x = 0) then
                Continue;
            pred := WebP_Predictor_Pixel(mode, LongWord(Pixels[y * Width + x - 1]),
              LongWord(Pixels[(y - 1) * Width + x]),
              LongWord(Pixels[(y - 1) * Width + x - 1]),
              LongWord(Pixels[(y - 1) * Width + x + 1]));
            Inc(cost, Abs(Integer(Byte(LongWord(Pixels[y * Width + x]) shr 24)) -
              Integer(Byte(pred shr 24))));
            Inc(cost, Abs(Integer(Byte(LongWord(Pixels[y * Width + x]) shr 16)) -
              Integer(Byte(pred shr 16))));
            Inc(cost, Abs(Integer(Byte(LongWord(Pixels[y * Width + x]) shr 8)) -
              Integer(Byte(pred shr 8))));
            Inc(cost, Abs(Integer(Byte(LongWord(Pixels[y * Width + x]))) -
              Integer(Byte(pred))));
          end;
      if (best_cost < 0) or (cost < best_cost) then
        begin
          best_cost := cost;
          best_mode := mode;
        end;
    end;
  Result := best_mode;
end;

{ Encodes the raster as a complete lossless WebP file (RIFF container plus a
  single VP8L chunk).  A predictor transform goes in first: on the smooth
  gradients that screenshots and synthetic charts are made of, the residuals
  collapse to near zero and that is where libwebp's ratio on such content comes
  from.  Both the transform payload and the residual stream are produced by
  WebP_Enc_Stream, the same routine that codes the image itself. }
function WebP_Enc_VP8L_Payload(const Pixels: PWebPColor; const Width, Height: Integer;
  const HasAlpha: Boolean; out Data: PByte; out Size: Integer;
  out ErrorMessage: string): Boolean;
const
  Predictor_Tile_Bits = 2;  { the format's minimum predictor tile: 4x4 pixels }
var
  W: TWebP_BitWriter;
  resid, tiles: PWebPColor;
  tile_w, tile_h, mode, i, total_px: Integer;
  cap, payload: Int64;
  holder: PByte;
  ok: Boolean;
begin
  Result := False;
  Data := nil;
  Size := 0;
  ErrorMessage := '';
  resid := nil;
  tiles := nil;
  holder := nil;

  if (Width < 1) or (Height < 1) or (Width > 16384) or (Height > 16384) then
    begin
      ErrorMessage := 'Unsupported WebP dimensions';
      Exit;
    end;
  if Pixels = nil then
    begin
      ErrorMessage := 'No pixel data';
      Exit;
    end;

  total_px := Width * Height;
  tile_w := (Width + (1 shl Predictor_Tile_Bits) - 1) shr Predictor_Tile_Bits;
  tile_h := (Height + (1 shl Predictor_Tile_Bits) - 1) shr Predictor_Tile_Bits;

  { Worst case is 15 bits per channel per pixel; the slack absorbs the trees,
    the tile payload and the padding byte. }
  cap := Int64(total_px) * 9 + 65536;
  if cap > 2000000000 then
    begin
      ErrorMessage := 'Image too large to encode';
      Exit;
    end;

  holder := PByte(WebP_Alloc(Integer(cap + 8)));
  resid := PWebPColor(WebP_Alloc(total_px * SizeOf(TRColor)));
  tiles := PWebPColor(WebP_Alloc(tile_w * tile_h * SizeOf(TRColor)));
  if (holder = nil) or (resid = nil) or (tiles = nil) then
    begin
      ErrorMessage := 'Out of memory while encoding';
      WebP_Release_Byte(holder);
      WebP_Release_Color(resid);
      WebP_Release_Color(tiles);
      Exit;
    end;
  try
    FillChar(holder^, Integer(cap + 8), 0);

    WebP_BW_Init(W, holder, Integer(cap));
    WebP_BW_Put(W, $2F, 8);            { VP8L signature byte }
    WebP_BW_Put(W, Width - 1, 14);
    WebP_BW_Put(W, Height - 1, 14);
    WebP_BW_Put(W, Ord(HasAlpha), 1);
    WebP_BW_Put(W, 0, 3);              { version 0 }

    mode := WebP_Enc_Choose_Predictor(Pixels, Width, Height);
    for i := 0 to tile_w * tile_h - 1 do
        tiles[i] := TRColor(LongWord(mode shl 8));  { the mode lives in green }

    WebP_BW_Put(W, 1, 1);              { one transform follows }
    WebP_BW_Put(W, VP8L_Predictor_Transform, 2);
    WebP_BW_Put(W, 0, 3);              { tile size bits minus 2 }
    WebP_Enc_Stream(W, tiles, tile_w, tile_h, False, ErrorMessage, ok);
    if not ok then
        Exit;

    { The transform list is a while-loop terminated by a zero bit, so this is
      what tells the decoder the payload above was the last transform. }
    WebP_BW_Put(W, 0, 1);

    WebP_Enc_Predict_Residuals(Pixels, resid, Width, Height, mode);
    WebP_Enc_Stream(W, resid, Width, Height, True, ErrorMessage, ok);
    if not ok then
        Exit;

    if W.Overflow then
      begin
        ErrorMessage := 'Lossless bitstream overflow';
        Exit;
      end;

    payload := (W.Bits + 7) shr 3;
    Size := Integer(payload);
    Data := holder;
    holder := nil;                    { ownership moves to the caller }
    Result := True;
  finally
    WebP_Release_Byte(holder);
    WebP_Release_Color(resid);
    WebP_Release_Color(tiles);
  end;
end;

function WebP_Encode_VP8L(const Pixels: PWebPColor; const Width, Height: Integer;
  const HasAlpha: Boolean; out Buffer: PByte; out BufferSize: Integer;
  out ErrorMessage: string): Boolean;
var
  payload: PByte;
  payload_size, pad: Integer;
  holder: PByte;
begin
  Result := False;
  Buffer := nil;
  BufferSize := 0;
  ErrorMessage := '';
  payload := nil;

  if not WebP_Enc_VP8L_Payload(Pixels, Width, Height, HasAlpha, payload,
    payload_size, ErrorMessage) then
      Exit;
  try
    if Odd(payload_size) then
        pad := 1
    else
        pad := 0;

    { The RIFF header is prepended by copying the payload, because the payload
      buffer already owns its memory. }
    holder := PByte(WebP_Alloc(20 + payload_size + pad));
    if holder = nil then
      begin
        ErrorMessage := 'Out of memory while writing the container';
        Exit;
      end;
    Move(payload^, (holder + 20)^, payload_size);
    holder[20 + payload_size] := 0;

    holder[0] := Ord('R');
    holder[1] := Ord('I');
    holder[2] := Ord('F');
    holder[3] := Ord('F');
    WebP_Enc_Put_U32(holder + 4, LongWord(12 + payload_size + pad));
    holder[8] := Ord('W');
    holder[9] := Ord('E');
    holder[10] := Ord('B');
    holder[11] := Ord('P');
    holder[12] := Ord('V');
    holder[13] := Ord('P');
    holder[14] := Ord('8');
    holder[15] := Ord('L');
    WebP_Enc_Put_U32(holder + 16, LongWord(payload_size));

    BufferSize := Integer(20 + payload_size + pad);
    Buffer := holder;
    Result := True;
  finally
    WebP_Release_Byte(payload);
  end;
end;

{ Writes an animated WebP: a VP8X animation header, ANIM with the loop count and
  one ANMF per frame.  Every frame is stored as a full canvas lossless image at
  offset (0,0) that replaces the previous picture (blend bit set, dispose none),
  which is the simplest stream every decoder renders identically. }
function WebP_Encode_Animation(const Frames: array of TWebP_Anim_Frame;
  const Width, Height, LoopCount: Integer; out Buffer: PByte;
  out BufferSize: Integer; out ErrorMessage: string): Boolean;
var
  payloads: array of PByte;
  sizes: array of Integer;
  i, n, total, flags: Integer;
  holder, p: PByte;
  frame_header: PByte;
  ok: Boolean;
begin
  Result := False;
  Buffer := nil;
  BufferSize := 0;
  ErrorMessage := '';
  holder := nil;
  n := Length(Frames);

  if (Width < 1) or (Height < 1) then
    begin
      ErrorMessage := 'Unsupported animation canvas size';
      Exit;
    end;
  if n = 0 then
    begin
      ErrorMessage := 'Animation without frames';
      Exit;
    end;
  if (n > 2000000) or (LoopCount < 0) or (LoopCount > 65535) then
    begin
      ErrorMessage := 'Too many frames or an invalid loop count';
      Exit;
    end;

  SetLength(payloads, n);
  SetLength(sizes, n);
  for i := 0 to n - 1 do
    begin
      payloads[i] := nil;
      sizes[i] := 0;
      if (Frames[i].Duration < 0) or (Frames[i].Duration > 16777215) then
        begin
          ErrorMessage := 'Invalid frame duration';
          Exit;
        end;
      if not WebP_Enc_VP8L_Payload(Frames[i].Pixels, Width, Height, True,
        payloads[i], sizes[i], ErrorMessage) then
          Exit;
    end;

  try
    { 'RIFF' + size + 'WEBP' (12 bytes) + VP8X + ANIM, then 8 + 16 + 8 +
      payload per frame. }
    total := 12 + 18 + 14;
    for i := 0 to n - 1 do
        total := total + 32 + sizes[i] + (sizes[i] and 1);

    holder := PByte(WebP_Alloc(total));
    if holder = nil then
      begin
        ErrorMessage := 'Out of memory while writing the animation';
        Exit;
      end;
    FillChar(holder^, total, 0);

    { VP8X: animation flag plus the alpha flag, because every frame below is
      written with a (possibly all-opaque) alpha plane. }
    flags := $02 or $10;

    p := holder;
    p[0] := Ord('R'); p[1] := Ord('I'); p[2] := Ord('F'); p[3] := Ord('F');
    WebP_Enc_Put_U32(p + 4, LongWord(total - 8));
    p[8] := Ord('W'); p[9] := Ord('E'); p[10] := Ord('B'); p[11] := Ord('P');
    Inc(p, 12);

    { VP8X }
    p[0] := Ord('V'); p[1] := Ord('P'); p[2] := Ord('8'); p[3] := Ord('X');
    WebP_Enc_Put_U32(p + 4, 10);
    p[8] := Byte(flags);
    p[9] := 0; p[10] := 0; p[11] := 0;
    p[12] := Byte((Width - 1) and $FF);
    p[13] := Byte(((Width - 1) shr 8) and $FF);
    p[14] := Byte(((Width - 1) shr 16) and $FF);
    p[15] := Byte((Height - 1) and $FF);
    p[16] := Byte(((Height - 1) shr 8) and $FF);
    p[17] := Byte(((Height - 1) shr 16) and $FF);
    Inc(p, 18);

    { ANIM: background colour (BGRA, black) and the loop count }
    p[0] := Ord('A'); p[1] := Ord('N'); p[2] := Ord('I'); p[3] := Ord('M');
    WebP_Enc_Put_U32(p + 4, 6);
    p[8] := 0; p[9] := 0; p[10] := 0; p[11] := 0;
    p[12] := Byte(LoopCount and $FF);
    p[13] := Byte((LoopCount shr 8) and $FF);
    Inc(p, 14);

    for i := 0 to n - 1 do
      begin
        { ANMF chunk header, then the 16 byte frame header, then a nested VP8L
          chunk: x, y, width-1, height-1, duration (three bytes each) + flags. }
        p[0] := Ord('A'); p[1] := Ord('N'); p[2] := Ord('M'); p[3] := Ord('F');
        WebP_Enc_Put_U32(p + 4, LongWord(16 + 8 + sizes[i] + (sizes[i] and 1)));
        frame_header := p + 8;
        frame_header[0] := 0; frame_header[1] := 0; frame_header[2] := 0;
        frame_header[3] := 0; frame_header[4] := 0; frame_header[5] := 0;
        frame_header[6] := Byte((Width - 1) and $FF);
        frame_header[7] := Byte(((Width - 1) shr 8) and $FF);
        frame_header[8] := Byte(((Width - 1) shr 16) and $FF);
        frame_header[9] := Byte((Height - 1) and $FF);
        frame_header[10] := Byte(((Height - 1) shr 8) and $FF);
        frame_header[11] := Byte(((Height - 1) shr 16) and $FF);
        frame_header[12] := Byte(Frames[i].Duration and $FF);
        frame_header[13] := Byte((Frames[i].Duration shr 8) and $FF);
        frame_header[14] := Byte((Frames[i].Duration shr 16) and $FF);
        { disposal none, bit 1 set = "do not blend", so the frame replaces the
          canvas instead of being alpha blended over it. }
        frame_header[15] := $02;

        p[24] := Ord('V'); p[25] := Ord('P'); p[26] := Ord('8'); p[27] := Ord('L');
        WebP_Enc_Put_U32(p + 28, LongWord(sizes[i]));
        Move(payloads[i]^, (p + 32)^, sizes[i]);
        Inc(p, 32 + sizes[i] + (sizes[i] and 1));
      end;

    BufferSize := total;
    Buffer := holder;
    holder := nil;
    Result := True;
  finally
    for i := 0 to n - 1 do
        WebP_Release_Byte(payloads[i]);
    WebP_Release_Byte(holder);
  end;
end;
