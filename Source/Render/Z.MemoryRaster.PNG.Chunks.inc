{ PNG container: chunk parsing, ordering validation and serialisation. }

constructor TPNG_Chunk.Create(AID: TPNG_ChunkID);
begin
  inherited Create;
  ID := AID;
  Data := nil;
end;

destructor TPNG_Chunk.Destroy;
begin
  if Data <> nil then
      FreeAndNil(Data);
  inherited Destroy;
end;

procedure TPNG_Chunk.SetData(P: Pointer; Count: NativeInt);
begin
  if Data = nil then
      Data := TMS64.Create;
  Data.Clear;
  if (P <> nil) and (Count > 0) then
      Data.Write64(P^, Count);
end;

function TPNG_Chunk.DataSize: NativeInt;
begin
  if Data = nil then
      Result := 0
  else
      Result := Data.Size;
end;

function TPNG_Chunk.NameStr: string;
begin
  Result := PNG_ChunkID_Str(ID);
end;

constructor TPNG_File.Create;
begin
  inherited Create;
  FChunks := TList.Create;
  FImageData := TMS64.Create;
  Clear;
end;

destructor TPNG_File.Destroy;
begin
  ClearChunks;
  FreeAndNil(FImageData);
  FreeAndNil(FChunks);
  inherited Destroy;
end;

procedure TPNG_File.ClearChunks;
var
  i: Integer;
begin
  for i := FChunks.Count - 1 downto 0 do
    begin
      TPNG_Chunk(FChunks[i]).Free;
      FChunks.Delete(i);
    end;
end;

procedure TPNG_File.Clear;
var
  i: Integer;
begin
  ClearChunks;
  FImageData.Clear;
  Width := 0;
  Height := 0;
  BitDepth := 8;
  ColorType := ctTrueColor;
  Interlace := imNone;

  Palette.Count := 0;
  for i := 0 to 255 do
    begin
      Palette.RGB[i].R := 0;
      Palette.RGB[i].G := 0;
      Palette.RGB[i].B := 0;
      Palette.Alpha[i] := 255;
    end;

  Transparency.Kind := tkNone;
  Transparency.GrayKey := 0;
  Transparency.RedKey := 0;
  Transparency.GreenKey := 0;
  Transparency.BlueKey := 0;

  HasGamma := False;
  Gamma := 0;
  HasSRGB := False;
  SRGBIntent := 0;

  FSawIHDR := False;
  FSawIDAT := False;
  FSawIEND := False;
  FSawPLTE := False;
  FSawTRNS := False;
end;

function TPNG_File.Header: TPNG_Header;
begin
  Result.Width := Width;
  Result.Height := Height;
  Result.BitDepth := BitDepth;
  Result.ColorType := ColorType;
  Result.Interlace := Interlace;
end;

function TPNG_File.GetChunk(Index: Integer): TPNG_Chunk;
begin
  Result := TPNG_Chunk(FChunks[Index]);
end;

function TPNG_File.GetChunkCount: Integer;
begin
  Result := FChunks.Count;
end;

function TPNG_File.ChunkCount: Integer;
begin
  Result := FChunks.Count;
end;

function TPNG_File.FindChunk(AID: TPNG_ChunkID): TPNG_Chunk;
var
  i: Integer;
begin
  for i := 0 to FChunks.Count - 1 do
    if TPNG_Chunk(FChunks[i]).ID = AID then
        Exit(TPNG_Chunk(FChunks[i]));
  Result := nil;
end;

function TPNG_File.HasChunk(AID: TPNG_ChunkID): Boolean;
begin
  Result := FindChunk(AID) <> nil;
end;

procedure TPNG_File.AddChunk(AID: TPNG_ChunkID; P: Pointer; Count: NativeInt);
var
  C: TPNG_Chunk;
begin
  C := TPNG_Chunk.Create(AID);
  try
    C.SetData(P, Count);
    FChunks.Add(C);
  except
    C.Free;
    raise;
  end;
end;

procedure TPNG_File.AddChunk(AID: TPNG_ChunkID);
begin
  AddChunk(AID, nil, 0);
end;

procedure TPNG_File.AppendImageData(P: Pointer; Count: NativeInt);
begin
  if (P <> nil) and (Count > 0) then
      FImageData.Write64(P^, Count);
end;

procedure TPNG_File.LoadFromStream(Stream: TCore_Stream);
var
  NameBytes: array [0 .. 3] of Byte;
  LenBytes: array [0 .. 3] of Byte;
  Sig: array [0 .. 7] of Byte;
  Len: Cardinal;
  StoredCRC, Reg, CalcCRC: Cardinal;
  Payload: TBytes;
  PayloadCap: Integer;
  InIDATSequence: Boolean;
  i: Integer;
  Chunk: TPNG_Chunk;
begin
  if Stream = nil then
      raise EPngError.Create('PNG: nil stream');
  Clear;
  Payload := nil;
  PayloadCap := 0;
  InIDATSequence := False;

  if Stream.Size - Stream.Position < 8 then
      raise EPngError.Create('PNG: stream too short for the signature');
  if Stream.Read(Sig[0], 8) <> 8 then
      raise EPngError.Create('PNG: cannot read the signature');
  for i := 0 to 7 do
    if Sig[i] <> PNG_Signature[i] then
        raise EPngError.Create('PNG: bad signature');

  while True do
    begin
      if Stream.Size - Stream.Position < 12 then
          raise EPngError.Create('PNG: truncated chunk header');

      // Chunk layout is length, name, payload, crc. Reading the length first
      // is what keeps the payload bounds honest; the reverse order turns the
      // name into a bogus length.
      if Stream.Read(LenBytes[0], 4) <> 4 then
          raise EPngError.Create('PNG: truncated chunk length');
      if Stream.Read(NameBytes[0], 4) <> 4 then
          raise EPngError.Create('PNG: truncated chunk name');
      Len := PNG_BE32(@LenBytes[0]);

      if Int64(Len) + 4 > Stream.Size - Stream.Position then
          raise EPngError.CreateFmt('PNG: chunk %s exceeds the stream',
          [PNG_ChunkID_Str(PNG_BE32(@NameBytes[0]))]);

      if Len > 0 then
        begin
          if PayloadCap < Integer(Len) then
            begin
              PayloadCap := Integer(Len);
              SetLength(Payload, PayloadCap);
            end;
          if Stream.Read(Payload[0], Len) <> Integer(Len) then
              raise EPngError.Create('PNG: truncated chunk payload');
        end;

      if Stream.Read(LenBytes[0], 4) <> 4 then
          raise EPngError.Create('PNG: truncated chunk crc');
      StoredCRC := PNG_BE32(@LenBytes[0]);

      Reg := PNG_CRC32_Update($FFFFFFFF, @NameBytes[0], 4);
      if Len > 0 then
          Reg := PNG_CRC32_Update(Reg, @Payload[0], Len);
      CalcCRC := PNG_CRC32_Finish(Reg);
      if PNG_Verify_CRC and (CalcCRC <> StoredCRC) then
          raise EPngError.CreateFmt('PNG: crc mismatch in %s',
          [PNG_ChunkID_Str(PNG_BE32(@NameBytes[0]))]);

      // IHDR is required to be the very first chunk, even before any
      // ancillary metadata, because every other chunk is interpreted through
      // its fields.
      if (not FSawIHDR) and (PNG_BE32(@NameBytes[0]) <> PNG_ID_IHDR) then
          raise EPngError.Create('PNG: the first chunk must be IHDR');

      case PNG_BE32(@NameBytes[0]) of
        PNG_ID_IHDR:
          begin
            if FSawIHDR then
                raise EPngError.Create('PNG: duplicate IHDR');
            if Len <> 13 then
                raise EPngError.Create('PNG: IHDR must be 13 bytes');
            Width := Integer(PNG_BE32(@Payload[0]));
            Height := Integer(PNG_BE32(@Payload[4]));
            BitDepth := Payload[8];
            ColorType := TPNG_ColorType(Payload[9]);
            Interlace := TPNG_Interlace(Payload[12]);
            if Payload[10] <> 0 then
                raise EPngError.Create('PNG: unsupported compression method');
            if Payload[11] <> 0 then
                raise EPngError.Create('PNG: unsupported filter method');
            if Integer(Payload[12]) > 1 then
                raise EPngError.Create('PNG: unsupported interlace method');
            if (Width <= 0) or (Height <= 0) then
                raise EPngError.Create('PNG: zero image dimension');
            if not PNG_Header_IsValid(Header) then
                raise EPngError.Create('PNG: illegal colour type / bit depth');
            FSawIHDR := True;
          end;

        PNG_ID_PLTE:
          begin
            if not FSawIHDR then
                raise EPngError.Create('PNG: PLTE before IHDR');
            if FSawPLTE then
                raise EPngError.Create('PNG: duplicate PLTE');
            if FSawIDAT then
                raise EPngError.Create('PNG: PLTE after IDAT');
            if ColorType in [ctGrayscale, ctGrayscaleAlpha] then
                raise EPngError.Create('PNG: PLTE is not allowed for greyscale');
            if (Len = 0) or ((Len mod 3) <> 0) or (Len > 768) then
                raise EPngError.Create('PNG: bad PLTE length');
            if Integer(Len div 3) > (1 shl BitDepth) then
                raise EPngError.Create('PNG: PLTE has more entries than the bit depth allows');
            Palette.Count := Integer(Len div 3);
            for i := 0 to Palette.Count - 1 do
              begin
                Palette.RGB[i].R := Payload[i * 3 + 0];
                Palette.RGB[i].G := Payload[i * 3 + 1];
                Palette.RGB[i].B := Payload[i * 3 + 2];
                Palette.Alpha[i] := 255;
              end;
            FSawPLTE := True;
          end;

        PNG_ID_tRNS:
          begin
            if not FSawIHDR then
                raise EPngError.Create('PNG: tRNS before IHDR');
            if FSawTRNS then
                raise EPngError.Create('PNG: duplicate tRNS');
            if FSawIDAT then
                raise EPngError.Create('PNG: tRNS after IDAT');
            case ColorType of
              ctGrayscale:
                begin
                  if Len <> 2 then
                      raise EPngError.Create('PNG: greyscale tRNS must be 2 bytes');
                  Transparency.Kind := tkGrayKey;
                  Transparency.GrayKey := PNG_BE16(@Payload[0]);
                end;
              ctTrueColor:
                begin
                  if Len <> 6 then
                      raise EPngError.Create('PNG: truecolour tRNS must be 6 bytes');
                  Transparency.Kind := tkRGBKey;
                  Transparency.RedKey := PNG_BE16(@Payload[0]);
                  Transparency.GreenKey := PNG_BE16(@Payload[2]);
                  Transparency.BlueKey := PNG_BE16(@Payload[4]);
                end;
              ctIndexedColor:
                begin
                  if not FSawPLTE then
                      raise EPngError.Create('PNG: tRNS before PLTE');
                  if Integer(Len) > Palette.Count then
                      raise EPngError.Create('PNG: tRNS has more entries than PLTE');
                  for i := 0 to Integer(Len) - 1 do
                      Palette.Alpha[i] := Payload[i];
                  Transparency.Kind := tkPalette;
                end;
            else
              // tRNS is forbidden for the alpha colour types; ignore it rather
              // than rejecting files produced by sloppy encoders.
              ;
            end;
            FSawTRNS := True;
          end;

        PNG_ID_IDAT:
          begin
            if not FSawIHDR then
                raise EPngError.Create('PNG: IDAT before IHDR');
            if (ColorType = ctIndexedColor) and (not FSawPLTE) then
                raise EPngError.Create('PNG: indexed image without PLTE');
            if (not InIDATSequence) and FSawIDAT then
                raise EPngError.Create('PNG: IDAT chunks are not consecutive');
            InIDATSequence := True;
            FSawIDAT := True;
            if Len > 0 then
                AppendImageData(@Payload[0], Len);
          end;

        PNG_ID_gAMA:
          begin
            if Len <> 4 then
                raise EPngError.Create('PNG: gAMA must be 4 bytes');
            Gamma := PNG_BE32(@Payload[0]);
            HasGamma := True;
          end;

        PNG_ID_sRGB:
          begin
            if Len <> 1 then
                raise EPngError.Create('PNG: sRGB must be 1 byte');
            SRGBIntent := Payload[0];
            HasSRGB := True;
          end;

        PNG_ID_IEND:
          begin
            if Len <> 0 then
                raise EPngError.Create('PNG: IEND must be empty');
            FSawIEND := True;
            Break;
          end;

      else
        begin
          if not PNG_ChunkID_IsAncillary(PNG_BE32(@NameBytes[0])) then
              raise EPngError.CreateFmt('PNG: unknown critical chunk %s',
              [PNG_ChunkID_Str(PNG_BE32(@NameBytes[0]))]);
          // Ancillary chunks are preserved verbatim so a caller can inspect
          // text, ICC profiles, sBIT, pHYs and private chunks later on.
          Chunk := TPNG_Chunk.Create(PNG_BE32(@NameBytes[0]));
          try
            if Len > 0 then
                Chunk.SetData(@Payload[0], Len)
            else
                Chunk.SetData(nil, 0);
            FChunks.Add(Chunk);
          except
            Chunk.Free;
            raise;
          end;
        end;
      end;

      // Any chunk that is not IDAT ends the contiguous IDAT run, including the
      // metadata chunks handled above.
      if PNG_BE32(@NameBytes[0]) <> PNG_ID_IDAT then
          InIDATSequence := False;
    end;

  if not FSawIEND then
      raise EPngError.Create('PNG: missing IEND');
  if not FSawIDAT then
      raise EPngError.Create('PNG: missing IDAT');
end;

procedure TPNG_File.SaveToStream(Stream: TCore_Stream);
var
  NameBytes: array [0 .. 3] of Byte;
  LenBytes: array [0 .. 3] of Byte;
  i: Integer;
  C: TPNG_Chunk;
  P: PByte;
  Len: Integer;
  Reg, CRC: Cardinal;
begin
  if Stream = nil then
      raise EPngError.Create('PNG: nil stream');
  Stream.Write(PNG_Signature[0], 8);

  for i := 0 to FChunks.Count - 1 do
    begin
      C := TPNG_Chunk(FChunks[i]);
      Len := Integer(C.DataSize);
      PNG_PutBE32(@NameBytes[0], C.ID);
      PNG_PutBE32(@LenBytes[0], Cardinal(Len));
      Stream.Write(LenBytes[0], 4);
      Stream.Write(NameBytes[0], 4);
      if Len > 0 then
        begin
          P := C.Data.Memory;
          Stream.Write(P^, Len);
          Reg := PNG_CRC32_Update($FFFFFFFF, @NameBytes[0], 4);
          Reg := PNG_CRC32_Update(Reg, P, Len);
        end
      else
          Reg := PNG_CRC32_Update($FFFFFFFF, @NameBytes[0], 4);
      CRC := PNG_CRC32_Finish(Reg);
      PNG_PutBE32(@LenBytes[0], CRC);
      Stream.Write(LenBytes[0], 4);
    end;
end;
