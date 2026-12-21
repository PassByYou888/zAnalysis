{ TMRaster glue and the public entry points. }

function IsPNG(const Stream: TCore_Stream): Boolean;
var
  SavePos: Int64;
  Buf: array [0 .. 7] of Byte;
  i: Integer;
  Same: Boolean;
begin
  Result := False;
  if Stream = nil then
      Exit;
  SavePos := Stream.Position;
  try
    if Stream.Size - SavePos < 8 then
        Exit;
    if Stream.Read(Buf[0], 8) <> 8 then
        Exit;
    Same := True;
    for i := 0 to 7 do
      if Buf[i] <> PNG_Signature[i] then
        begin
          Same := False;
          Break;
        end;
    Result := Same;
  finally
      Stream.Position := SavePos;
  end;
end;

function TryLoadRasterFromPNGEx(Raster: TMRaster; Stream: TCore_Stream; out ErrorMessage: string): Boolean;
var
  PNG: TPNG_File;
  Decoder: TPNG_Decoder;
begin
  Result := False;
  ErrorMessage := '';
  if Raster = nil then
    begin
      ErrorMessage := 'PNG: nil destination raster';
      Exit;
    end;
  if Stream = nil then
    begin
      ErrorMessage := 'PNG: nil stream';
      Exit;
    end;

  PNG := TPNG_File.Create;
  try
    try
      PNG.LoadFromStream(Stream);
      Decoder := TPNG_Decoder.Create(PNG);
      try
        Decoder.DecodeToRaster(Raster);
      finally
          Decoder.Free;
      end;
      Result := True;
    except
      on E: Exception do
        begin
          ErrorMessage := E.Message;
          Raster.Reset;
        end;
    end;
  finally
      PNG.Free;
  end;
end;

function TryLoadRasterFromPNG(Raster: TMRaster; Stream: TCore_Stream): Boolean;
var
  Msg: string;
begin
  Result := TryLoadRasterFromPNGEx(Raster, Stream, Msg);
end;

procedure LoadRasterFromPNG(Raster: TMRaster; Stream: TCore_Stream);
var
  Msg: string;
begin
  // Compatibility wrapper: older callers rely on a malformed stream leaving
  // an empty raster rather than an exception.
  TryLoadRasterFromPNGEx(Raster, Stream, Msg);
end;

function TrySaveRasterToPNGEx(Raster: TMRaster; Stream: TCore_Stream;
  OutputFormat: TPNG_Output_Format; CompressionLevel: Byte; out ErrorMessage: string): Boolean;
var
  PNG: TPNG_File;
  Encoder: TPNG_Encoder;
begin
  Result := False;
  ErrorMessage := '';
  if Raster = nil then
    begin
      ErrorMessage := 'PNG: nil source raster';
      Exit;
    end;
  if Stream = nil then
    begin
      ErrorMessage := 'PNG: nil stream';
      Exit;
    end;

  PNG := TPNG_File.Create;
  try
    try
      Encoder := TPNG_Encoder.Create(Raster, OutputFormat, CompressionLevel, False);
      try
        Encoder.Encode(PNG);
      finally
          Encoder.Free;
      end;
      PNG.SaveToStream(Stream);
      Result := True;
    except
      on E: Exception do
          ErrorMessage := E.Message;
    end;
  finally
      PNG.Free;
  end;
end;

function TrySaveRasterToPNG(Raster: TMRaster; Stream: TCore_Stream): Boolean;
var
  Msg: string;
begin
  Result := TrySaveRasterToPNGEx(Raster, Stream, pofRGBA32, 9, Msg);
end;

procedure SaveRasterToPNGEx(Raster: TMRaster; Stream: TCore_Stream;
  OutputFormat: TPNG_Output_Format; CompressionLevel: Byte);
var
  Msg: string;
begin
  // The explicit variants honour the requested layout, including an RGBA
  // colour type for images whose alpha happens to be fully opaque.
  TrySaveRasterToPNGEx(Raster, Stream, OutputFormat, CompressionLevel, Msg);
end;

procedure SaveRasterToPNG(Raster: TMRaster; Stream: TCore_Stream);
var
  PNG: TPNG_File;
  Encoder: TPNG_Encoder;
  Msg: string;
begin
  if (Raster = nil) or (Stream = nil) then
      Exit;
  PNG := TPNG_File.Create;
  try
    try
      // Automatic layout: greyscale, indexed or truecolour with or without
      // alpha, whichever is lossless and smallest.
      Encoder := TPNG_Encoder.Create(Raster, pofRGBA32, 6, True);
      try
        Encoder.Encode(PNG);
      finally
          Encoder.Free;
      end;
      PNG.SaveToStream(Stream);
    except
      // Compatibility: saving never raises to the caller.
      on E: Exception do
          Msg := E.Message;
    end;
  finally
      PNG.Free;
  end;
end;
