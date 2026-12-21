{ PNG decoder.

  One decoder object handles every colour type, bit depth and interlace mode.
  Rows are pulled from the zlib stream, unfiltered in place and converted
  straight into the destination raster row, so no intermediate full size image
  buffer is allocated.

  The Adam7 path reuses the same converters: pass rows are written with a
  destination stride, which avoids duplicating thirteen converters per
  interlace mode. }

type
  TPNG_Decoder = class(TCore_Object_Intermediate)
  private
    FFile: TPNG_File;
    FHeader: TPNG_Header;

    /// <summary>Sample to 8bit lookup; identity when gamma is neutral.</summary>
    FGamma: array [0 .. 255] of Byte;
    /// <summary>Exact expansion of sub byte grey samples (1/2/4 bit).</summary>
    FExpandGray: array [0 .. 15] of Byte;
    FSubMask: Integer;

    FPalR, FPalG, FPalB, FPalA: array [0 .. 255] of Byte;

    FHasGrayKey, FHasRGBKey: Boolean;
    FKeyGray: Word;
    FKeyR, FKeyG, FKeyB: Word;

    procedure BuildTables;

    procedure TransferGray(Src: PByte; Dst: PRColor; Count, Step: NativeInt);
    procedure TransferRGB(Src: PByte; Dst: PRColor; Count, Step: NativeInt);
    procedure TransferPalette(Src: PByte; Dst: PRColor; Count, Step: NativeInt);
    procedure TransferGrayAlpha(Src: PByte; Dst: PRColor; Count, Step: NativeInt);
    procedure TransferRGBA(Src: PByte; Dst: PRColor; Count, Step: NativeInt);

    procedure TransferRow(Src: PByte; Dst: PRColor; Count, Step: NativeInt);
  public
    constructor Create(AFile: TPNG_File);
    procedure DecodeToRaster(Raster: TMRaster);
  end;

constructor TPNG_Decoder.Create(AFile: TPNG_File);
begin
  inherited Create;
  FFile := AFile;
  FHeader := AFile.Header;
  BuildTables;
end;

procedure TPNG_Decoder.BuildTables;
var
  i, GrayMax, v: Integer;
  Exponent, Sample: Double;
begin
  if not PNG_Header_IsValid(FHeader) then
      raise EPngError.Create('PNG: invalid header');

  // Gamma table: gAMA 45455 (sRGB) is neutral in this library's convention,
  // which keeps previously produced files pixel identical.
  for i := 0 to 255 do
      FGamma[i] := Byte(i);
  if PNG_Apply_Gamma and FFile.HasGamma and (FFile.Gamma > 0) then
    begin
      // gAMA stores the display gamma as gamma*100000, and 45455 is the sRGB
      // value that this library has always treated as neutral. The ratio
      // therefore is the exponent to apply, and 1.0 means no change.
      Exponent := 45455.0 / FFile.Gamma;
      if (Exponent > 0.02) and (Exponent < 50) and (Abs(Exponent - 1.0) > 0.0001) then
        for i := 0 to 255 do
          begin
            Sample := Power(i / 255.0, Exponent) * 255.0;
            if Sample < 0 then
                Sample := 0;
            if Sample > 255 then
                Sample := 255;
            FGamma[i] := Byte(Round(Sample));
          end;
    end;

  // Exact sub byte expansion: 0, 255 / 0, 85, 170, 255 / 0, 17 .. 255.
  FSubMask := (1 shl FHeader.BitDepth) - 1;
  for i := 0 to 15 do
      FExpandGray[i] := 0;
  if FHeader.BitDepth < 8 then
    begin
      GrayMax := FSubMask;
      for v := 0 to GrayMax do
          FExpandGray[v] := Byte((v * 255) div GrayMax);
    end;

  // Palette copy. Slots past PLTE stay black and opaque so that an index
  // beyond the declared palette can never read stale memory.
  for i := 0 to 255 do
    begin
      FPalR[i] := 0;
      FPalG[i] := 0;
      FPalB[i] := 0;
      FPalA[i] := 255;
      if i < FFile.Palette.Count then
        begin
          FPalR[i] := FFile.Palette.RGB[i].R;
          FPalG[i] := FFile.Palette.RGB[i].G;
          FPalB[i] := FFile.Palette.RGB[i].B;
          FPalA[i] := FFile.Palette.Alpha[i];
        end;
    end;

  FHasGrayKey := FFile.Transparency.Kind = tkGrayKey;
  FKeyGray := FFile.Transparency.GrayKey;
  FHasRGBKey := FFile.Transparency.Kind = tkRGBKey;
  FKeyR := FFile.Transparency.RedKey;
  FKeyG := FFile.Transparency.GreenKey;
  FKeyB := FFile.Transparency.BlueKey;
end;

procedure TPNG_Decoder.TransferGray(Src: PByte; Dst: PRColor; Count, Step: NativeInt);
var
  i, BitPos, v: NativeInt;
  W: Word;
  B: Byte;
  C: TRColorEntry;
begin
  case FHeader.BitDepth of
    1, 2, 4:
      begin
        BitPos := 0;
        for i := 0 to Count - 1 do
          begin
            B := Src[BitPos shr 3];
            v := (B shr (8 - FHeader.BitDepth - (BitPos and 7))) and FSubMask;
            Inc(BitPos, FHeader.BitDepth);
            C.R := FGamma[FExpandGray[v]];
            C.G := C.R;
            C.B := C.R;
            if FHasGrayKey and (Word(v) = FKeyGray) then
                C.A := 0
            else
                C.A := 255;
            Dst^ := C.BGRA;
            Inc(Dst, Step);
          end;
      end;
    8:
      begin
        for i := 0 to Count - 1 do
          begin
            v := Src^;
            C.R := FGamma[v];
            C.G := C.R;
            C.B := C.R;
            if FHasGrayKey and (Word(v) = FKeyGray) then
                C.A := 0
            else
                C.A := 255;
            Dst^ := C.BGRA;
            Inc(Src);
            Inc(Dst, Step);
          end;
      end;
  else
    begin
      // 16bit: the high byte is the 8bit reduction, the full sample is
      // compared against the tRNS key.
      for i := 0 to Count - 1 do
        begin
          B := Src[0];
          W := PNG_BE16(Src);
          C.R := FGamma[B];
          C.G := C.R;
          C.B := C.R;
          if FHasGrayKey and (W = FKeyGray) then
              C.A := 0
          else
              C.A := 255;
          Dst^ := C.BGRA;
          Inc(Src, 2);
          Inc(Dst, Step);
        end;
    end;
  end;
end;

procedure TPNG_Decoder.TransferRGB(Src: PByte; Dst: PRColor; Count, Step: NativeInt);
var
  i: NativeInt;
  C: TRColorEntry;
  Keyed: Boolean;
begin
  if FHeader.BitDepth = 8 then
    begin
      for i := 0 to Count - 1 do
        begin
          C.R := FGamma[Src[0]];
          C.G := FGamma[Src[1]];
          C.B := FGamma[Src[2]];
          Keyed := FHasRGBKey and (Word(Src[0]) = FKeyR) and
            (Word(Src[1]) = FKeyG) and (Word(Src[2]) = FKeyB);
          if Keyed then
              C.A := 0
          else
              C.A := 255;
          Dst^ := C.BGRA;
          Inc(Src, 3);
          Inc(Dst, Step);
        end;
    end
  else
    begin
      for i := 0 to Count - 1 do
        begin
          C.R := FGamma[Src[0]];
          C.G := FGamma[Src[2]];
          C.B := FGamma[Src[4]];
          Keyed := FHasRGBKey and (PNG_BE16(Src) = FKeyR) and
            (PNG_BE16(Src + 2) = FKeyG) and (PNG_BE16(Src + 4) = FKeyB);
          if Keyed then
              C.A := 0
          else
              C.A := 255;
          Dst^ := C.BGRA;
          Inc(Src, 6);
          Inc(Dst, Step);
        end;
    end;
end;

procedure TPNG_Decoder.TransferPalette(Src: PByte; Dst: PRColor; Count, Step: NativeInt);
var
  i, BitPos, idx: NativeInt;
  B: Byte;
  C: TRColorEntry;
begin
  if FHeader.BitDepth = 8 then
    begin
      for i := 0 to Count - 1 do
        begin
          idx := Src^;
          C.R := FPalR[idx];
          C.G := FPalG[idx];
          C.B := FPalB[idx];
          C.A := FPalA[idx];
          Dst^ := C.BGRA;
          Inc(Src);
          Inc(Dst, Step);
        end;
    end
  else
    begin
      BitPos := 0;
      for i := 0 to Count - 1 do
        begin
          B := Src[BitPos shr 3];
          idx := (B shr (8 - FHeader.BitDepth - (BitPos and 7))) and FSubMask;
          Inc(BitPos, FHeader.BitDepth);
          C.R := FPalR[idx];
          C.G := FPalG[idx];
          C.B := FPalB[idx];
          C.A := FPalA[idx];
          Dst^ := C.BGRA;
          Inc(Dst, Step);
        end;
    end;
end;

procedure TPNG_Decoder.TransferGrayAlpha(Src: PByte; Dst: PRColor; Count, Step: NativeInt);
var
  i: NativeInt;
  C: TRColorEntry;
begin
  if FHeader.BitDepth = 8 then
    begin
      for i := 0 to Count - 1 do
        begin
          C.R := FGamma[Src[0]];
          C.G := C.R;
          C.B := C.R;
          C.A := Src[1];
          Dst^ := C.BGRA;
          Inc(Src, 2);
          Inc(Dst, Step);
        end;
    end
  else
    begin
      for i := 0 to Count - 1 do
        begin
          C.R := FGamma[Src[0]];
          C.G := C.R;
          C.B := C.R;
          C.A := Src[2];
          Dst^ := C.BGRA;
          Inc(Src, 4);
          Inc(Dst, Step);
        end;
    end;
end;

procedure TPNG_Decoder.TransferRGBA(Src: PByte; Dst: PRColor; Count, Step: NativeInt);
var
  i: NativeInt;
  C: TRColorEntry;
begin
  if FHeader.BitDepth = 8 then
    begin
      for i := 0 to Count - 1 do
        begin
          C.R := FGamma[Src[0]];
          C.G := FGamma[Src[1]];
          C.B := FGamma[Src[2]];
          C.A := Src[3];
          Dst^ := C.BGRA;
          Inc(Src, 4);
          Inc(Dst, Step);
        end;
    end
  else
    begin
      for i := 0 to Count - 1 do
        begin
          C.R := FGamma[Src[0]];
          C.G := FGamma[Src[2]];
          C.B := FGamma[Src[4]];
          C.A := Src[6];
          Dst^ := C.BGRA;
          Inc(Src, 8);
          Inc(Dst, Step);
        end;
    end;
end;

procedure TPNG_Decoder.TransferRow(Src: PByte; Dst: PRColor; Count, Step: NativeInt);
begin
  case FHeader.ColorType of
    ctGrayscale: TransferGray(Src, Dst, Count, Step);
    ctTrueColor: TransferRGB(Src, Dst, Count, Step);
    ctIndexedColor: TransferPalette(Src, Dst, Count, Step);
    ctGrayscaleAlpha: TransferGrayAlpha(Src, Dst, Count, Step);
    ctTrueColorAlpha: TransferRGBA(Src, Dst, Count, Step);
  end;
end;

procedure TPNG_Decoder.DecodeToRaster(Raster: TMRaster);
var
  Inflater: TPNG_Inflater;
  BufA, BufB: TBytes;
  Cur, Prev, Tmp: PByte;
  LineSize, RowBytes, MaxRowBytes: Int64;
  FilterType: Byte;
  Pass, PassW, PassH, x0, y0, dx, dy, Row: Integer;
begin
  if Raster = nil then
      raise EPngError.Create('PNG: nil destination raster');
  if not PNG_Header_IsValid(FHeader) then
      raise EPngError.Create('PNG: invalid header');

  if FFile.ImageData.Size <= 0 then
      raise EPngError.Create('PNG: no image data');

  // The decoder writes into a freshly sized raster; nothing from the old
  // content survives.
  Raster.SetSize(FHeader.Width, FHeader.Height);
  if (Raster.Width <> FHeader.Width) or (Raster.Height <> FHeader.Height) then
      raise EPngError.Create('PNG: destination raster could not be resized');

  // Two row buffers: one holds the row being decoded, the other the previous
  // row used by the Up/Average/Paeth predictors. Sizing by the full width is
  // enough for every Adam7 pass.
  MaxRowBytes := PNG_Header_BytesPerRow(FHeader, FHeader.Width);
  SetLength(BufA, NativeInt(MaxRowBytes) + 1);
  SetLength(BufB, NativeInt(MaxRowBytes) + 1);
  if (Length(BufA) = 0) or (Length(BufB) = 0) then
      raise EPngError.Create('PNG: row buffer allocation failed');

  Inflater := TPNG_Inflater.Create(PByte(FFile.ImageData.Memory), FFile.ImageData.Size);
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
            LineSize := RowBytes + 1;
            Cur := @BufA[0];
            Prev := @BufB[0];
            FillChar(Prev^, NativeInt(LineSize), 0);

            x0 := PNG_Adam7_XStart[Pass];
            y0 := PNG_Adam7_YStart[Pass];
            dx := PNG_Adam7_XStep[Pass];
            dy := PNG_Adam7_YStep[Pass];

            for Row := 0 to PassH - 1 do
              begin
                if not Inflater.ReadBytes(Cur^, NativeInt(LineSize)) then
                    raise EPngError.Create('PNG: truncated image data');
                FilterType := Cur^;
                PNG_Unfilter_Row(FilterType, Cur + 1, Prev + 1, RowBytes,
                  PNG_Header_FilterBPP(FHeader));
                TransferRow(Cur + 1, @Raster.ScanLine[y0 + Row * dy]^[x0], PassW, dx);
                Tmp := Cur;
                Cur := Prev;
                Prev := Tmp;
              end;
          end;
      end
    else
      begin
        RowBytes := MaxRowBytes;
        LineSize := RowBytes + 1;
        Cur := @BufA[0];
        Prev := @BufB[0];
        FillChar(Prev^, NativeInt(LineSize), 0);
        for Row := 0 to FHeader.Height - 1 do
          begin
            if not Inflater.ReadBytes(Cur^, NativeInt(LineSize)) then
                raise EPngError.Create('PNG: truncated image data');
            FilterType := Cur^;
            PNG_Unfilter_Row(FilterType, Cur + 1, Prev + 1, RowBytes,
              PNG_Header_FilterBPP(FHeader));
            TransferRow(Cur + 1, @Raster.ScanLine[Row]^[0], FHeader.Width, 1);
            Tmp := Cur;
            Cur := Prev;
            Prev := Tmp;
          end;
      end;

    if Inflater.Error then
        raise EPngError.Create('PNG: compressed image data is corrupt');
  finally
      Inflater.Free;
  end;
end;
