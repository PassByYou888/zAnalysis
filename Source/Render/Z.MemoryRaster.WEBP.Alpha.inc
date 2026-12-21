{ ALPH chunk decoding (alpha plane of a lossy WebP image).

  Payload layout: one header byte followed by the alpha samples.
    bits 0-1 : compression method (0 = raw, 1 = lossless VP8L)
    bits 2-3 : filter (0 none, 1 horizontal, 2 vertical, 3 gradient)
    bits 4-5 : pre processing (only meaningful to an encoder)
    bits 6-7 : reserved, must be zero

  The lossless payload is a regular VP8L image; the reference decoder reads the
  alpha value from the green byte of each reconstructed pixel, which is exactly
  what this implementation does as well. }

function WebP_Gradient_Predictor(const a, b, c: Integer): Integer;
var
  g: Integer;
begin
  g := a + b - c;
  if (g and not $ff) = 0 then
      Result := g
  else if g < 0 then
      Result := 0
  else
      Result := 255;
end;

procedure WebP_Unfilter_Alpha(const Plane: PByte; const Width, Height,
  Filter: Integer);
var
  x, y: Integer;
  pred, top, top_left, left: Integer;
  row, prev_row: PByte;
begin
  case Filter of
    0:
      Exit;
    1:   { horizontal }
      for y := 0 to Height - 1 do
        begin
          row := Plane + y * Width;
          if y = 0 then
              pred := 0
          else
              pred := (row - Width)[0];
          for x := 0 to Width - 1 do
            begin
              pred := (pred + row[x]) and $ff;
              row[x] := Byte(pred);
            end;
        end;
    2:   { vertical }
      for y := 0 to Height - 1 do
        begin
          row := Plane + y * Width;
          if y = 0 then
            begin
              pred := 0;
              for x := 0 to Width - 1 do
                begin
                  pred := (pred + row[x]) and $ff;
                  row[x] := Byte(pred);
                end;
            end
          else
            begin
              prev_row := row - Width;
              for x := 0 to Width - 1 do
                  row[x] := Byte((prev_row[x] + row[x]) and $ff);
            end;
        end;
    3:   { gradient }
      for y := 0 to Height - 1 do
        begin
          row := Plane + y * Width;
          if y = 0 then
            begin
              pred := 0;
              for x := 0 to Width - 1 do
                begin
                  pred := (pred + row[x]) and $ff;
                  row[x] := Byte(pred);
                end;
            end
          else
            begin
              prev_row := row - Width;
              top := prev_row[0];
              top_left := top;
              left := top;
              for x := 0 to Width - 1 do
                begin
                  top := prev_row[x];
                  left := (Integer(row[x]) + WebP_Gradient_Predictor(left, top,
                    top_left)) and $ff;
                  top_left := top;
                  row[x] := Byte(left);
                end;
            end;
        end;
  else
    ;   { unreachable, validated by the caller }
  end;
end;

function WebP_Decode_Alpha_Plane(const Payload: PByte;
  const PayloadSize: Integer; const Width, Height: Integer;
  out Plane: PByte; out ErrorMessage: string): Boolean;
var
  header, method, filter: Integer;
  data: PByte;
  data_size, i: Integer;
  dec: TWebP_VP8L_Decoder;
begin
  Result := False;
  ErrorMessage := '';
  Plane := nil;

  if (Payload = nil) or (PayloadSize < 1) then
    begin
      ErrorMessage := 'ALPH payload is empty';
      Exit;
    end;

  header := Payload[0];
  method := header and $03;
  filter := (header shr 2) and $03;
  if (header shr 6) <> 0 then
    begin
      ErrorMessage := 'ALPH reserved bits are set';
      Exit;
    end;

  data := Payload + 1;
  data_size := PayloadSize - 1;
  if (Width <= 0) or (Height <= 0) then
    begin
      ErrorMessage := 'Invalid alpha plane dimensions';
      Exit;
    end;

  if method = 0 then
    begin
      if data_size < Width * Height then
        begin
          ErrorMessage := Format('Raw alpha payload too small (%d < %d)',
            [data_size, Width * Height]);
          Exit;
        end;
      Plane := WebP_Alloc(Width * Height);
      if Plane = nil then
        begin
          ErrorMessage := 'Out of memory while allocating the alpha plane';
          Exit;
        end;
      Move(data^, Plane^, Width * Height);
    end
  else if method = 1 then
    begin
      { The payload is a bare VP8L image stream: no 5 byte "VP8L" header, the
        dimensions come from the enclosing VP8 frame.  The alpha sample is
        stored in the green byte of the reconstructed pixel. }
      dec := TWebP_VP8L_Decoder.Create;
      try
        if not dec.Decode_Body(data, data_size, Width, Height) then
          begin
            ErrorMessage := 'ALPH: ' + dec.Error;
            Exit;
          end;
        Plane := WebP_Alloc(Width * Height);
        if Plane = nil then
          begin
            ErrorMessage := 'Out of memory while allocating the alpha plane';
            Exit;
          end;
        for i := 0 to Width * Height - 1 do
            Plane[i] := Byte((LongWord(dec.Pixels[i]) shr 8) and $ff);
      finally
        dec.Free;
      end;
    end
  else
    begin
      ErrorMessage := Format('Unsupported alpha compression method %d', [method]);
      Exit;
    end;

  WebP_Unfilter_Alpha(Plane, Width, Height, filter);
  Result := True;
end;
