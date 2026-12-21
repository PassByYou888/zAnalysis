{ Canonical Huffman support shared by VP8L and VP8.

  Both formats transmit code lengths and use canonical, least significant bit
  first codes. The builder below mirrors the reference "sorted by length, then
  by symbol" layout; decoding walks the code length by length (a few bits per
  symbol, which is fast enough for still images and keeps the code readable). }

function WebP_Huff_Build(const Lengths: PByte; const AlphabetSize: Integer;
  out Huff: TWebP_Huffman; out ErrorMessage: string): Boolean;
var
  i, len, symbols, kraft: Integer;
  offsets: array[0..VP8L_Max_Code_Length + 1] of Integer;
begin
  Result := False;
  ErrorMessage := '';

  Huff.MaxLen := 0;
  Huff.Single := 0;
  FillChar(Huff.Counts, SizeOf(Huff.Counts), 0);
  SetLength(Huff.Symbols, 0);

  symbols := 0;
  for i := 0 to AlphabetSize - 1 do
    begin
      len := Lengths[i];
      if len > VP8L_Max_Code_Length then
        begin
          ErrorMessage := Format('Huffman code length %d exceeds %d at symbol %d',
            [len, VP8L_Max_Code_Length, i]);
          Exit;
        end;
      if len > 0 then
        begin
          Inc(Huff.Counts[len]);
          Inc(symbols);
        end;
    end;

  if symbols = 0 then
    begin
      ErrorMessage := 'Huffman code with no symbol';
      Exit;
    end;

  if symbols = 1 then
    begin
      { A degenerate tree: the only symbol is implied, zero bits are consumed. }
      for i := 0 to AlphabetSize - 1 do
        if Lengths[i] > 0 then
          begin
            Huff.Single := Word(i);
            Break;
          end;
      Huff.MaxLen := 0;
      Result := True;
      Exit;
    end;

  { Refuse over-subscribed or incomplete trees. libwebp performs the same
    check through its node count, the Kraft sum is the equivalent test. }
  kraft := 0;
  for len := 1 to VP8L_Max_Code_Length do
      Inc(kraft, Huff.Counts[len] shl (VP8L_Max_Code_Length - len));
  if kraft <> (1 shl VP8L_Max_Code_Length) then
    begin
      ErrorMessage := 'Incomplete Huffman code tree';
      Exit;
    end;

  SetLength(Huff.Symbols, symbols);
  offsets[1] := 0;
  for len := 1 to VP8L_Max_Code_Length - 1 do
      offsets[len + 1] := offsets[len] + Huff.Counts[len];
  for i := 0 to AlphabetSize - 1 do
    begin
      len := Lengths[i];
      if len > 0 then
        begin
          { offsets[] is consumed as a running cursor, exactly like the
            reference implementation does. }
          Huff.Symbols[offsets[len]] := Word(i);
          Inc(offsets[len]);
        end;
    end;

  for len := VP8L_Max_Code_Length downto 1 do
    if Huff.Counts[len] > 0 then
      begin
        Huff.MaxLen := len;
        Break;
      end;

  Result := True;
end;

function WebP_Huff_Decode(var br: TWebP_BitReader;
  const Huff: TWebP_Huffman): Integer;
var
  code, first, index, len, c: Integer;
begin
  if Huff.MaxLen = 0 then
    begin
      Result := Huff.Single;
      Exit;
    end;

  code := 0;
  first := 0;
  index := 0;
  for len := 1 to Huff.MaxLen do
    begin
      code := code or WebP_BR_ReadBit(br);
      c := Huff.Counts[len];
      if (code - first) < c then
        begin
          Result := Huff.Symbols[index + (code - first)];
          Exit;
        end;
      Inc(index, c);
      Inc(first, c);
      first := first shl 1;
      code := code shl 1;
    end;

  { Unreachable for a complete tree; latches eos so the caller bails out. }
  br.Eos := True;
  Result := 0;
end;
