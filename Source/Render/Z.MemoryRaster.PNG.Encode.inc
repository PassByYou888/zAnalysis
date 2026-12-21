{ PNG encoder.

  Encoding mirrors the decoder: one object covers every output layout, rows are
  converted from the raster, filtered and pushed into the zlib stream, and the
  compressed bytes become IDAT chunks without ever materialising the full
  uncompressed image.

  The encoder always writes 8bit samples because TMRaster is 8bit per channel;
  16bit files would only double the size without adding information. Indexed
  output is used when it is lossless and smaller, and its bit depth follows the
  number of distinct colours. }

const
  PNG_ColorHashSize = 1024;
  PNG_Encode_IDAT_Size = 262144;

type
  TPNG_Encoder = class(TCore_Object_Intermediate)
  private
    FRaster: TMRaster;
    FFormat: TPNG_Output_Format;
    FAuto: Boolean;
    FLevel: Integer;
    FHeader: TPNG_Header;
    FPalette: TPNG_Palette;
    FDeflater: TPNG_Deflater;

    FRawA, FRawB, FFilt: TBytes;
    FColorHash: array [0 .. PNG_ColorHashSize - 1] of Integer;
    FColorTable: array [0 .. 255] of TRColor;

    procedure ChooseFormat;
    function TryAddColor(C: TRColor): Boolean;
    function MapColor(C: TRColor): Byte;
    function ColorTableEqual(C: TRColor; Index: Integer): Boolean;

    procedure WriteGrayRow(y, x0, dx, Count: Integer);
    procedure WriteRGBRow(y, x0, dx, Count: Integer);
    procedure WriteRGBARow(y, x0, dx, Count: Integer);
    procedure WriteGrayAlphaRow(y, x0, dx, Count: Integer);
    procedure WritePaletteRow(y, x0, dx, Count: Integer);

    procedure StoreRow(y, x0, dx, Count: Integer);
    procedure EmitRow(RowBytes: Int64);
  public
    constructor Create(ARaster: TMRaster; AFormat: TPNG_Output_Format;
      ALevel: Integer; AAuto: Boolean);
    destructor Destroy; override;
    procedure Encode(Target: TPNG_File);
  end;

constructor TPNG_Encoder.Create(ARaster: TMRaster; AFormat: TPNG_Output_Format;
  ALevel: Integer; AAuto: Boolean);
begin
  inherited Create;
  FRaster := ARaster;
  FFormat := AFormat;
  FLevel := ALevel;
  FAuto := AAuto;
end;

destructor TPNG_Encoder.Destroy;
begin
  FRawA := nil;
  FRawB := nil;
  FFilt := nil;
  inherited Destroy;
end;

function TPNG_Encoder.ColorTableEqual(C: TRColor; Index: Integer): Boolean;
var
  A, B: TRColorEntry;
begin
  A.BGRA := C;
  B.BGRA := FColorTable[Index];
  Result := (A.B = B.B) and (A.G = B.G) and (A.R = B.R) and (A.A = B.A);
end;

function TPNG_Encoder.TryAddColor(C: TRColor): Boolean;
var
  E: TRColorEntry;
  h: Integer;
begin
  E.BGRA := C;
  h := ((E.R * 31 + E.G) * 31 + E.B) and (PNG_ColorHashSize - 1);
  while FColorHash[h] <> 0 do
    begin
      if ColorTableEqual(C, FColorHash[h] - 1) then
          Exit(True); // already known
      h := (h + 1) and (PNG_ColorHashSize - 1);
    end;
  // Capacity is 256 entries; 1024 buckets and linear probing keep the load
  // factor at most 1/4 so the probe chains stay very short.
  if FPalette.Count >= 256 then
      Exit(False);
  FColorTable[FPalette.Count] := C;
  FColorHash[h] := FPalette.Count + 1;
  Inc(FPalette.Count);
  Result := True;
end;

function TPNG_Encoder.MapColor(C: TRColor): Byte;
var
  E: TRColorEntry;
  h: Integer;
begin
  E.BGRA := C;
  h := ((E.R * 31 + E.G) * 31 + E.B) and (PNG_ColorHashSize - 1);
  while FColorHash[h] <> 0 do
    begin
      if ColorTableEqual(C, FColorHash[h] - 1) then
          Exit(Byte(FColorHash[h] - 1));
      h := (h + 1) and (PNG_ColorHashSize - 1);
    end;
  // ChooseFormat has already collected every colour of the image, so a miss
  // means the table and the scanning loop disagree: report it instead of
  // silently writing a wrong index.
  raise EPngError.Create('PNG: internal colour table inconsistency');
end;

procedure TPNG_Encoder.ChooseFormat;
var
  x, y, i: Integer;
  P: PRColor;
  E: TRColorEntry;
  AllOpaque, IsGray, MoreThan256: Boolean;
begin
  AllOpaque := True;
  IsGray := True;
  MoreThan256 := False;
  FPalette.Count := 0;
  FillChar(FColorHash, SizeOf(FColorHash), 0);

  for y := 0 to FRaster.Height - 1 do
    begin
      P := @FRaster.ScanLine[y]^[0];
      for x := 0 to FRaster.Width - 1 do
        begin
          E.BGRA := P^;
          if E.A <> 255 then
              AllOpaque := False;
          if (E.R <> E.G) or (E.R <> E.B) then
              IsGray := False;
          if (FFormat = pofRGBA32) and AllOpaque and (not MoreThan256) then
            if not TryAddColor(P^) then
                MoreThan256 := True;
          Inc(P);
        end;
    end;

  if FAuto then
    begin
      if IsGray then
        begin
          if AllOpaque then
              FHeader.ColorType := ctGrayscale
          else
              FHeader.ColorType := ctGrayscaleAlpha;
          FHeader.BitDepth := 8;
          Exit;
        end;

      if AllOpaque and (not MoreThan256) and (FPalette.Count > 0) then
        begin
          FHeader.ColorType := ctIndexedColor;
          if FPalette.Count <= 2 then
              FHeader.BitDepth := 1
          else if FPalette.Count <= 4 then
              FHeader.BitDepth := 2
          else if FPalette.Count <= 16 then
              FHeader.BitDepth := 4
          else
              FHeader.BitDepth := 8;
          for i := 0 to FPalette.Count - 1 do
            begin
              E.BGRA := FColorTable[i];
              FPalette.RGB[i].R := E.R;
              FPalette.RGB[i].G := E.G;
              FPalette.RGB[i].B := E.B;
              FPalette.Alpha[i] := 255;
            end;
          Exit;
        end;

      if AllOpaque then
          FHeader.ColorType := ctTrueColor
      else
          FHeader.ColorType := ctTrueColorAlpha;
      FHeader.BitDepth := 8;
      Exit;
    end;

  // Explicit requests are honoured exactly: pofRGBA32 always writes an alpha
  // colour type, even when the current content happens to be opaque.
  case FFormat of
    pofGrayscale:
      begin
        FHeader.ColorType := ctGrayscale;
        FHeader.BitDepth := 8;
      end;
    pofRGB24:
      begin
        FHeader.ColorType := ctTrueColor;
        FHeader.BitDepth := 8;
      end;
  else
    FHeader.ColorType := ctTrueColorAlpha;
    FHeader.BitDepth := 8;
  end;
end;

procedure TPNG_Encoder.WriteGrayRow(y, x0, dx, Count: Integer);
var
  P: PRColor;
  D: PByte;
  i, v: Integer;
  E: TRColorEntry;
begin
  P := @FRaster.ScanLine[y]^[x0];
  D := @FRawA[0];
  for i := 0 to Count - 1 do
    begin
      E.BGRA := P^;
      // ITU-R 601 luma; for an image that already is greyscale R = G = B and
      // the result equals the stored sample exactly.
      v := (E.R * 77 + E.G * 150 + E.B * 29) shr 8;
      D^ := Byte(v);
      Inc(D);
      Inc(P, dx);
    end;
end;

procedure TPNG_Encoder.WriteRGBRow(y, x0, dx, Count: Integer);
var
  P: PRColor;
  D: PByte;
  i: Integer;
  E: TRColorEntry;
begin
  P := @FRaster.ScanLine[y]^[x0];
  D := @FRawA[0];
  for i := 0 to Count - 1 do
    begin
      E.BGRA := P^;
      D[0] := E.R;
      D[1] := E.G;
      D[2] := E.B;
      Inc(D, 3);
      Inc(P, dx);
    end;
end;

procedure TPNG_Encoder.WriteRGBARow(y, x0, dx, Count: Integer);
var
  P: PRColor;
  D: PByte;
  i: Integer;
  E: TRColorEntry;
begin
  P := @FRaster.ScanLine[y]^[x0];
  D := @FRawA[0];
  for i := 0 to Count - 1 do
    begin
      E.BGRA := P^;
      D[0] := E.R;
      D[1] := E.G;
      D[2] := E.B;
      D[3] := E.A;
      Inc(D, 4);
      Inc(P, dx);
    end;
end;

procedure TPNG_Encoder.WriteGrayAlphaRow(y, x0, dx, Count: Integer);
var
  P: PRColor;
  D: PByte;
  i: Integer;
  E: TRColorEntry;
begin
  P := @FRaster.ScanLine[y]^[x0];
  D := @FRawA[0];
  for i := 0 to Count - 1 do
    begin
      E.BGRA := P^;
      D[0] := E.R;
      D[1] := E.A;
      Inc(D, 2);
      Inc(P, dx);
    end;
end;

procedure TPNG_Encoder.WritePaletteRow(y, x0, dx, Count: Integer);
var
  P: PRColor;
  D: PByte;
  i, BitPos, Shift: Integer;
  Idx: Byte;
  RowBytes: Int64;
begin
  P := @FRaster.ScanLine[y]^[x0];
  D := @FRawA[0];
  RowBytes := PNG_Header_BytesPerRow(FHeader, Count);
  FillChar(D^, RowBytes, 0); // padding bits must be deterministic
  if FHeader.BitDepth = 8 then
    begin
      for i := 0 to Count - 1 do
        begin
          D^ := MapColor(P^);
          Inc(D);
          Inc(P, dx);
        end;
      Exit;
    end;

  for i := 0 to Count - 1 do
    begin
      Idx := MapColor(P^);
      BitPos := i * FHeader.BitDepth;
      Shift := 8 - FHeader.BitDepth - (BitPos and 7);
      D[BitPos shr 3] := D[BitPos shr 3] or (Idx shl Shift);
      Inc(P, dx);
    end;
end;

procedure TPNG_Encoder.StoreRow(y, x0, dx, Count: Integer);
begin
  case FHeader.ColorType of
    ctGrayscale: WriteGrayRow(y, x0, dx, Count);
    ctTrueColor: WriteRGBRow(y, x0, dx, Count);
    ctIndexedColor: WritePaletteRow(y, x0, dx, Count);
    ctGrayscaleAlpha: WriteGrayAlphaRow(y, x0, dx, Count);
    ctTrueColorAlpha: WriteRGBARow(y, x0, dx, Count);
  else
    raise EPngError.Create('PNG: unsupported output colour type');
  end;
end;

procedure TPNG_Encoder.EmitRow(RowBytes: Int64);
var
  FilterType: Byte;
  Sums: TPNG_FilterSums;
  BPP: Integer;
  Tmp: TBytes;
begin
  BPP := PNG_Header_FilterBPP(FHeader);

  if PNG_Encode_Filter <= 4 then
      FilterType := PNG_Encode_Filter
  else
    begin
      PNG_Filter_ComputeSums(@FRawA[0], @FRawB[0], RowBytes, BPP, Sums);
      FilterType := PNG_Filter_Select(Sums);
    end;

  FFilt[0] := FilterType;
  PNG_Filter_Row(FilterType, @FRawA[0], @FRawB[0], @FFilt[1], RowBytes, BPP);
  FDeflater.Write(FFilt[0], RowBytes + 1);

  // The row just written becomes the predictor for the next one.
  Tmp := FRawA;
  FRawA := FRawB;
  FRawB := Tmp;
end;

procedure TPNG_Encoder.Encode(Target: TPNG_File);
var
  Deflater: TPNG_Deflater;
  Pass, PassW, PassH, x0, y0, dx, dy, Row: Integer;
  RowBytes, MaxRowBytes: Int64;
  i, PartLen: Integer;
  Hdr: array [0 .. 12] of Byte;
  Payload: PByte;
  CompressedSize: Int64;
begin
  if (FRaster = nil) or (FRaster.Width <= 0) or (FRaster.Height <= 0) then
      raise EPngError.Create('PNG: empty raster');

  FHeader.Width := FRaster.Width;
  FHeader.Height := FRaster.Height;
  FHeader.Interlace := imNone;
  if PNG_Encode_Interlace then
      FHeader.Interlace := imAdam7;

  ChooseFormat;

  MaxRowBytes := PNG_Header_BytesPerRow(FHeader, FHeader.Width);
  SetLength(FRawA, MaxRowBytes);
  SetLength(FRawB, MaxRowBytes);
  SetLength(FFilt, MaxRowBytes + 1);
  if (Length(FRawA) = 0) or (Length(FRawB) = 0) or (Length(FFilt) = 0) then
      raise EPngError.Create('PNG: row buffer allocation failed');

  Target.Clear;
  Target.Width := FHeader.Width;
  Target.Height := FHeader.Height;
  Target.BitDepth := FHeader.BitDepth;
  Target.ColorType := FHeader.ColorType;
  Target.Interlace := FHeader.Interlace;
  if FHeader.ColorType = ctIndexedColor then
      Target.Palette := FPalette;

  // IHDR
  PNG_PutBE32(@Hdr[0], Cardinal(FHeader.Width));
  PNG_PutBE32(@Hdr[4], Cardinal(FHeader.Height));
  Hdr[8] := FHeader.BitDepth;
  Hdr[9] := Byte(FHeader.ColorType);
  Hdr[10] := 0;
  Hdr[11] := 0;
  if FHeader.Interlace = imAdam7 then
      Hdr[12] := 1
  else
      Hdr[12] := 0;
  Target.AddChunk(PNG_ID_IHDR, @Hdr[0], 13);

  // PLTE for indexed output. Alpha is always opaque in the indexed layout,
  // therefore no tRNS chunk is needed.
  if FHeader.ColorType = ctIndexedColor then
    begin
      SetLength(FFilt, FPalette.Count * 3);
      for i := 0 to FPalette.Count - 1 do
        begin
          FFilt[i * 3 + 0] := FPalette.RGB[i].R;
          FFilt[i * 3 + 1] := FPalette.RGB[i].G;
          FFilt[i * 3 + 2] := FPalette.RGB[i].B;
        end;
      Target.AddChunk(PNG_ID_PLTE, @FFilt[0], FPalette.Count * 3);
      SetLength(FFilt, MaxRowBytes + 1);
    end;

  Deflater := TPNG_Deflater.Create(FLevel);
  FDeflater := Deflater;
  try
    if FHeader.Interlace = imAdam7 then
      begin
        for Pass := 0 to 6 do
          begin
            PassW := PNG_Pass_Dimension(FHeader.Width, PNG_Adam7_XStart[Pass], PNG_Adam7_XStep[Pass]);
            PassH := PNG_Pass_Dimension(FHeader.Height, PNG_Adam7_YStart[Pass], PNG_Adam7_YStep[Pass]);
            if (PassW = 0) or (PassH = 0) then
                Continue;

            RowBytes := PNG_Header_BytesPerRow(FHeader, PassW);
            x0 := PNG_Adam7_XStart[Pass];
            y0 := PNG_Adam7_YStart[Pass];
            dx := PNG_Adam7_XStep[Pass];
            dy := PNG_Adam7_YStep[Pass];

            FillChar(FRawB[0], RowBytes, 0);
            for Row := 0 to PassH - 1 do
              begin
                StoreRow(y0 + Row * dy, x0, dx, PassW);
                EmitRow(RowBytes);
              end;
          end;
      end
    else
      begin
        RowBytes := MaxRowBytes;
        FillChar(FRawB[0], RowBytes, 0);
        for Row := 0 to FHeader.Height - 1 do
          begin
            StoreRow(Row, 0, 1, FHeader.Width);
            EmitRow(RowBytes);
          end;
      end;

    Deflater.Finish;

    // Split the compressed stream into IDAT chunks of at most 256 KiB, the
    // same granularity libpng uses, so a reader can stream without a huge
    // single allocation.
    CompressedSize := Deflater.Output.Size;
    if CompressedSize <= 0 then
        raise EPngError.Create('PNG: empty compressed stream');
    Payload := PByte(Deflater.Output.Memory);
    i := 0;
    while i < CompressedSize do
      begin
        PartLen := Integer(Int64(PNG_Encode_IDAT_Size));
        if Int64(i) + PartLen > CompressedSize then
            PartLen := Integer(CompressedSize - i);
        Target.AddChunk(PNG_ID_IDAT, Payload + i, PartLen);
        Inc(i, PartLen);
      end;
  finally
      FDeflater := nil;
      Deflater.Free;
  end;

  Target.AddChunk(PNG_ID_IEND);
end;
