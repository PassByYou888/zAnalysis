{ Raster level glue: the only part of this unit that knows about TMRaster.

  The decoded pixel buffer is already stored as BGRA words in TRColor layout,
  so loading is a single block copy. Saving computes whether the image carries
  a non opaque alpha channel and lets the encoder pick the VP8X + ALPH layout. }

function WebP_Read_Whole_Stream(Stream: TCore_Stream; out Buffer: PByte;
  out Size: Integer): Boolean;
var
  start_pos, total: Int64;
begin
  Result := False;
  Buffer := nil;
  Size := 0;
  total := Stream.Size - Stream.Position;
  if total <= 0 then
      Exit;
  if total > Int64(WebP_Max_Canvas) * WebP_Max_Canvas * 4 + 65536 then
      Exit;
  start_pos := Stream.Position;
  Buffer := WebP_Alloc(Integer(total));
  if Buffer = nil then
      Exit;
  try
    if Stream.Read(Buffer^, Integer(total)) <> Integer(total) then
      begin
        WebP_Release_Byte(Buffer);
        Exit;
      end;
  except
    WebP_Release_Byte(Buffer);
    raise;
  end;
  Stream.Position := start_pos;
  Size := Integer(total);
  Result := True;
end;

function TryLoadRasterFromWebPEx(Raster: TMRaster; Stream: TCore_Stream;
  out ErrorMessage: string): Boolean;
var
  buffer: PByte;
  size: Integer;
  image: TWebP_Image;
begin
  Result := False;
  ErrorMessage := '';
  if (Raster = nil) or (Stream = nil) then
    begin
      ErrorMessage := 'Invalid raster or stream';
      Exit;
    end;

  if not WebP_Read_Whole_Stream(Stream, buffer, size) then
    begin
      ErrorMessage := 'Unable to read the WebP stream';
      Exit;
    end;
  try
    if not WebP_Decode_Image(buffer, size, image, ErrorMessage) then
        Exit;
    try
      Raster.SetSize(image.Width, image.Height, 0);
      if (Raster.Width <> image.Width) or (Raster.Height <> image.Height) then
        begin
          ErrorMessage := 'Unable to allocate the destination raster';
          Exit;
        end;
      Move(image.Pixels^, Raster.Bits^,
        Int64(image.Width) * image.Height * SizeOf(TRColor));
      Result := True;
    finally
      WebP_Release_Color(image.Pixels);
    end;
  finally
    WebP_Release_Byte(buffer);
  end;
end;

function TrySaveRasterToWebPLossyEx(Raster: TMRaster; Stream: TCore_Stream;
  const Quality: Integer; out ErrorMessage: string): Boolean;
var
  buffer: PByte;
  size: Integer;
  i, count: Integer;
  has_alpha: Boolean;
  pixels: PRColorArray;
begin
  Result := False;
  ErrorMessage := '';
  if (Raster = nil) or (Stream = nil) then
    begin
      ErrorMessage := 'Invalid raster or stream';
      Exit;
    end;
  if (Raster.Width <= 0) or (Raster.Height <= 0) then
    begin
      ErrorMessage := 'Empty raster';
      Exit;
    end;
  if (Raster.Width > WebP_Max_Canvas) or (Raster.Height > WebP_Max_Canvas) then
    begin
      ErrorMessage := Format('Raster %dx%d exceeds the WebP canvas limit',
        [Raster.Width, Raster.Height]);
      Exit;
    end;
  if (Quality < 0) or (Quality > 100) then
    begin
      ErrorMessage := 'Quality must be between 0 and 100';
      Exit;
    end;

  pixels := Raster.Bits;
  count := Raster.Width * Raster.Height;
  has_alpha := False;
  for i := 0 to count - 1 do
    if (LongWord(pixels^[i]) shr 24) <> 255 then
      begin
        has_alpha := True;
        Break;
      end;

  if not WebP_Encode_VP8(PWebPColor(pixels), Raster.Width, Raster.Height,
    Quality, has_alpha, buffer, size, ErrorMessage) then
      Exit;
  try
    Stream.Write(buffer^, size);
    Result := True;
  finally
    WebP_Release_Byte(buffer);
  end;
end;

function TrySaveRasterToWebPEx(Raster: TMRaster; Stream: TCore_Stream;
  out ErrorMessage: string): Boolean;
var
  buffer: PByte;
  size: Integer;
  i, count: Integer;
  has_alpha: Boolean;
  pixels: PRColorArray;
begin
  Result := False;
  ErrorMessage := '';
  if (Raster = nil) or (Stream = nil) then
    begin
      ErrorMessage := 'Invalid raster or stream';
      Exit;
    end;
  if (Raster.Width <= 0) or (Raster.Height <= 0) then
    begin
      ErrorMessage := 'Empty raster';
      Exit;
    end;
  if (Raster.Width > WebP_Max_Canvas) or (Raster.Height > WebP_Max_Canvas) then
    begin
      ErrorMessage := Format('Raster %dx%d exceeds the WebP canvas limit',
        [Raster.Width, Raster.Height]);
      Exit;
    end;

  pixels := Raster.Bits;
  count := Raster.Width * Raster.Height;
  has_alpha := False;
  { Note the extra dereference: PRColorArray is a pointer to an array type, so
    pixels[i] would advance by whole arrays; the pixel is pixels^[i]. }
  for i := 0 to count - 1 do
    if (LongWord(pixels^[i]) shr 24) <> 255 then
      begin
        has_alpha := True;
        Break;
      end;

  if not WebP_Encode_VP8L(PWebPColor(pixels), Raster.Width, Raster.Height,
    has_alpha, buffer, size, ErrorMessage) then
      Exit;
  try
    Stream.Write(buffer^, size);
    Result := True;
  finally
    WebP_Release_Byte(buffer);
  end;
end;
