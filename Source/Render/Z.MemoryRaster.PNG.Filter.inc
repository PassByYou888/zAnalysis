{ Scanline filter primitives.

  Row buffers always start after the filter type byte, so Count is the number
  of payload bytes and Prev points at the previous row (zeroed for the first
  row of a pass). BPP is the byte distance between neighbouring pixels and is
  also the number of leading bytes whose left neighbour is zero.

  The encoder does not materialise five candidate rows: PNG_Filter_ComputeSums
  walks the row once and accumulates the cost of every filter, then only the
  winning filter is written out. }

/// <summary>Paeth predictor from the PNG specification.</summary>
function PNG_Paeth_Predictor(a, b, c: Integer): Integer; inline;
var
  p, pa, pb, pc: Integer;
begin
  p := a + b - c;
  pa := Abs(p - a);
  pb := Abs(p - b);
  pc := Abs(p - c);
  if (pa <= pb) and (pa <= pc) then
      Result := a
  else if pb <= pc then
      Result := b
  else
      Result := c;
end;

/// <summary>Reverses one scanline filter in place.</summary>
procedure PNG_Unfilter_Row(Filter: Byte; Row, Prev: PByte; Count, BPP: NativeInt);
var
  P, Q: PByte;
  i: NativeInt;
  a, b, c, Pred: Integer;
begin
  case Filter of
    0: ; // None: nothing to do
    1:
      begin
        // Sub: each byte depends on the reconstructed byte BPP to the left.
        P := Row + BPP;
        i := BPP;
        while i < Count do
          begin
            P^ := Byte(P^ + P[-BPP]);
            Inc(P);
            Inc(i);
          end;
      end;
    2:
      begin
        // Up: add the byte above.
        P := Row;
        Q := Prev;
        i := 0;
        while i < Count do
          begin
            P^ := Byte(P^ + Q^);
            Inc(P);
            Inc(Q);
            Inc(i);
          end;
      end;
    3:
      begin
        // Average: first BPP bytes only have the neighbour above.
        P := Row;
        Q := Prev;
        i := 0;
        while (i < BPP) and (i < Count) do
          begin
            P^ := Byte(P^ + (Q^ shr 1));
            Inc(P);
            Inc(Q);
            Inc(i);
          end;
        while i < Count do
          begin
            P^ := Byte(P^ + ((P[-BPP] + Q^) shr 1));
            Inc(P);
            Inc(Q);
            Inc(i);
          end;
      end;
    4:
      begin
        // Paeth: the first BPP bytes have a = c = 0, so the predictor is b.
        P := Row;
        Q := Prev;
        i := 0;
        while (i < BPP) and (i < Count) do
          begin
            P^ := Byte(P^ + Q^);
            Inc(P);
            Inc(Q);
            Inc(i);
          end;
        while i < Count do
          begin
            a := P[-BPP];
            b := Q^;
            c := Q[-BPP];
            Pred := PNG_Paeth_Predictor(a, b, c);
            P^ := Byte(P^ + Pred);
            Inc(P);
            Inc(Q);
            Inc(i);
          end;
      end;
  else
    raise EPngError.CreateFmt('PNG: invalid scanline filter type %d', [Filter]);
  end;
end;

/// <summary>Applies one scanline filter, writing the payload into Dst.</summary>
/// <remarks>Row and Prev are read only; Dst must not overlap either of them.</remarks>
procedure PNG_Filter_Row(Filter: Byte; Row, Prev, Dst: PByte; Count, BPP: NativeInt);
var
  P, Q, D: PByte;
  i: NativeInt;
  a, b, c: Integer;
begin
  case Filter of
    0:
      begin
        if Count > 0 then
            System.Move(Row^, Dst^, Count);
      end;
    1:
      begin
        // Sub
        if Count > 0 then
          begin
            // The leading BPP bytes have no left neighbour, so they are copied
            // verbatim; Count can be smaller than BPP for a very narrow row.
            System.Move(Row^, Dst^, Min(BPP, Count));
            D := Dst + BPP;
            P := Row + BPP;
            i := BPP;
            while i < Count do
              begin
                D^ := Byte(P^ - P[-BPP]);
                Inc(P);
                Inc(D);
                Inc(i);
              end;
          end;
      end;
    2:
      begin
        // Up
        P := Row;
        Q := Prev;
        D := Dst;
        i := 0;
        while i < Count do
          begin
            D^ := Byte(P^ - Q^);
            Inc(P);
            Inc(Q);
            Inc(D);
            Inc(i);
          end;
      end;
    3:
      begin
        // Average
        P := Row;
        Q := Prev;
        D := Dst;
        i := 0;
        while (i < BPP) and (i < Count) do
          begin
            D^ := Byte(P^ - (Q^ shr 1));
            Inc(P);
            Inc(Q);
            Inc(D);
            Inc(i);
          end;
        while i < Count do
          begin
            D^ := Byte(P^ - ((P[-BPP] + Q^) shr 1));
            Inc(P);
            Inc(Q);
            Inc(D);
            Inc(i);
          end;
      end;
    4:
      begin
        // Paeth
        P := Row;
        Q := Prev;
        D := Dst;
        i := 0;
        while (i < BPP) and (i < Count) do
          begin
            D^ := Byte(P^ - Q^); // a = c = 0 -> predictor b
            Inc(P);
            Inc(Q);
            Inc(D);
            Inc(i);
          end;
        while i < Count do
          begin
            a := P[-BPP];
            b := Q^;
            c := Q[-BPP];
            D^ := Byte(P^ - PNG_Paeth_Predictor(a, b, c));
            Inc(P);
            Inc(Q);
            Inc(D);
            Inc(i);
          end;
      end;
  else
    raise EPngError.CreateFmt('PNG: invalid scanline filter type %d', [Filter]);
  end;
end;

type
  /// <summary>Cost of every filter for one row, as defined by the PNG heuristics.</summary>
  TPNG_FilterSums = record
    None_, Sub_, Up_, Average_, Paeth_: Int64;
  end;

/// <summary>Sums the absolute signed values of all five filtered rows in one pass.</summary>
/// <remarks>
/// Cost is exactly the metric libpng uses: the sum of |signed byte| over the
/// filtered row. Computing it without building the rows removes four copies
/// and four passes per scanline.
/// </remarks>
procedure PNG_Filter_ComputeSums(Row, Prev: PByte; Count, BPP: NativeInt; var Sums: TPNG_FilterSums);
var
  i: NativeInt;
  Cur, Up, Left, UpLeft: PByte;
  x, a, b, c: Integer;
  s0, s1, s2, s3, s4: Int64;
begin
  s0 := 0;
  s1 := 0;
  s2 := 0;
  s3 := 0;
  s4 := 0;

  // Leading BPP bytes: the left and upper left neighbours are zero by
  // definition, so Sub reduces to the raw byte and Average halves Up.
  i := 0;
  while (i < BPP) and (i < Count) do
    begin
      x := Row[i];
      b := Prev[i];
      Inc(s0, PNG_Abs_Table[x]);
      Inc(s1, PNG_Abs_Table[x]);
      Inc(s2, PNG_Abs_Table[Byte(x - b)]);
      Inc(s4, PNG_Abs_Table[Byte(x - b)]);
      Inc(s3, PNG_Abs_Table[Byte(x - (b shr 1))]);
      Inc(i);
    end;

  // Walk four pointers instead of indexing: Row[i], Prev[i], Row[i - BPP] and
  // Prev[i - BPP] are all sequential, and the loop body then only updates
  // registers.
  Cur := Row + i;
  Up := Prev + i;
  Left := Row + i - BPP;
  UpLeft := Prev + i - BPP;
  while i < Count do
    begin
      x := Cur^;
      a := Left^;
      b := Up^;
      c := UpLeft^;
      Inc(s0, PNG_Abs_Table[x]);
      Inc(s1, PNG_Abs_Table[Byte(x - a)]);
      Inc(s2, PNG_Abs_Table[Byte(x - b)]);
      Inc(s3, PNG_Abs_Table[Byte(x - ((a + b) shr 1))]);
      Inc(s4, PNG_Abs_Table[Byte(x - PNG_Paeth_Predictor(a, b, c))]);
      Inc(Cur);
      Inc(Up);
      Inc(Left);
      Inc(UpLeft);
      Inc(i);
    end;

  Sums.None_ := s0;
  Sums.Sub_ := s1;
  Sums.Up_ := s2;
  Sums.Average_ := s3;
  Sums.Paeth_ := s4;
end;

/// <summary>Returns the filter with the lowest cost, ties resolved towards None.</summary>
function PNG_Filter_Select(const Sums: TPNG_FilterSums): Byte;
var
  Best: Int64;
begin
  Result := 0;
  Best := Sums.None_;
  if Sums.Sub_ < Best then
    begin
      Best := Sums.Sub_;
      Result := 1;
    end;
  if Sums.Up_ < Best then
    begin
      Best := Sums.Up_;
      Result := 2;
    end;
  if Sums.Average_ < Best then
    begin
      Best := Sums.Average_;
      Result := 3;
    end;
  if Sums.Paeth_ < Best then
    begin
      Best := Sums.Paeth_;
      Result := 4;
    end;
end;
