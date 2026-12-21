{ RIFF/WEBP container parsing.

  The container is a sequence of chunks:
     'RIFF' total_size 'WEBP'
     then chunks: fourcc, size, payload (padded to an even byte count).
  Supported layouts:
     VP8L                        still, lossless
     VP8  (optional ALPH before)  still, lossy, alpha optional
     VP8X (optional ALPH) VP8/VP8L   extended still image
     VP8X (optional ALPH) VP8/VP8L   extended still image
     VP8X ANIM ANMF...           animation, every ANMF frame is composited }

type
  TWebP_Chunk = record
    FourCC: LongWord;   { four ASCII characters packed little endian }
    Data: PByte;        { payload pointer }
    Size: Integer;      { payload size, padding excluded }
  end;

  { One composited animation frame, defined in Common.inc next to TWebP_Image. }

  TWebP_File = record
    VP8X: TWebP_Chunk;
    VP8: TWebP_Chunk;
    VP8L: TWebP_Chunk;
    ALPH: TWebP_Chunk;
    ANIM: TWebP_Chunk;
    ANMF: TWebP_Chunk;          { the first frame, kept for still decoders }
    Frames: array of TWebP_Chunk;  { every ANMF payload, in display order }
    CanvasWidth, CanvasHeight: Integer;
    FrameCount: Integer;
    LoopCount: Integer;
  end;

function WebP_FourCC(const s: string): LongWord;
begin
  Result := LongWord(Ord(s[1])) or (LongWord(Ord(s[2]) shl 8)) or
            (LongWord(Ord(s[3]) shl 16)) or (LongWord(Ord(s[4]) shl 24));
end;

procedure WebP_Zero_Chunk(out C: TWebP_Chunk);
begin
  C.FourCC := 0;
  C.Data := nil;
  C.Size := 0;
end;

function WebP_Parse_Chunks(const Data: PByte; const Size: Integer;
  var F: TWebP_File; out ErrorMessage: string): Boolean;
var
  p: PByte;
  remaining, chunk_size, padded, fourcc: Integer;
begin
  Result := False;
  ErrorMessage := '';
  p := Data;
  remaining := Size;

  while remaining >= 8 do
    begin
      fourcc := Integer(WebP_Read_U32(p + 4 - 4));
      chunk_size := Integer(WebP_Read_U32(p + 4));
      if chunk_size < 0 then
        begin
          ErrorMessage := 'Negative chunk size';
          Exit;
        end;
      Inc(p, 8);
      Dec(remaining, 8);
      if chunk_size > remaining then
        begin
          ErrorMessage := Format('Chunk %x overruns the file (%d > %d)',
            [fourcc, chunk_size, remaining]);
          Exit;
        end;

      { FourCC values are compared as little endian LongWords, i.e. the first
        character of the tag ends up in the lowest byte. }
      case fourcc of
        $20385056 { 'VP8 ' }: begin F.VP8.FourCC := LongWord(fourcc); F.VP8.Data := p;  F.VP8.Size := chunk_size; end;
        $4C385056 { 'VP8L' }: begin F.VP8L.FourCC := LongWord(fourcc); F.VP8L.Data := p; F.VP8L.Size := chunk_size; end;
        $48504C41 { 'ALPH' }: begin F.ALPH.FourCC := LongWord(fourcc); F.ALPH.Data := p; F.ALPH.Size := chunk_size; end;
        $58385056 { 'VP8X' }: begin F.VP8X.FourCC := LongWord(fourcc); F.VP8X.Data := p; F.VP8X.Size := chunk_size; end;
        $4D494E41 { 'ANIM' }: begin F.ANIM.FourCC := LongWord(fourcc); F.ANIM.Data := p; F.ANIM.Size := chunk_size; end;
        $464D4E41 { 'ANMF' }: begin
                                 if F.ANMF.Data = nil then
                                   begin
                                     F.ANMF.FourCC := LongWord(fourcc);
                                     F.ANMF.Data := p;
                                     F.ANMF.Size := chunk_size;
                                   end;
                                 { Every frame is collected so the animation
                                   decoder can replay the whole sequence. }
                                 SetLength(F.Frames, Length(F.Frames) + 1);
                                 F.Frames[Length(F.Frames) - 1].FourCC :=
                                   LongWord(fourcc);
                                 F.Frames[Length(F.Frames) - 1].Data := p;
                                 F.Frames[Length(F.Frames) - 1].Size := chunk_size;
                                 Inc(F.FrameCount);
                               end;
      end;

      { every chunk is padded to an even number of bytes }
      padded := chunk_size + (chunk_size and 1);
      Inc(p, padded);
      Dec(remaining, padded);
    end;

  Result := True;
end;

function WebP_Parse_File(const Data: PByte; const Size: Integer;
  out F: TWebP_File; out ErrorMessage: string): Boolean;
var
  riff_size: Integer;
  ok: Boolean;
  frame_start: PByte;
  frame_size: Integer;
begin
  Result := False;
  ErrorMessage := '';
  WebP_Zero_Chunk(F.VP8X);
  WebP_Zero_Chunk(F.VP8);
  WebP_Zero_Chunk(F.VP8L);
  WebP_Zero_Chunk(F.ALPH);
  WebP_Zero_Chunk(F.ANIM);
  WebP_Zero_Chunk(F.ANMF);
  F.CanvasWidth := 0;
  F.CanvasHeight := 0;
  F.FrameCount := 0;
  F.LoopCount := 0;
  SetLength(F.Frames, 0);

  if (Data = nil) or (Size < 12) then
    begin
      ErrorMessage := 'File smaller than a RIFF header';
      Exit;
    end;

  if (WebP_Read_U32(Data) <> WebP_FourCC('RIFF')) or
     (WebP_Read_U32(Data + 8) <> WebP_FourCC('WEBP')) then
    begin
      ErrorMessage := 'Not a RIFF/WEBP file';
      Exit;
    end;

  { riff_size counts everything after the size field, hence riff_size - 4
    bytes remain after the 'WEBP' fourcc. Clamp to the real file size so that
    truncated files are reported by the chunk walker instead of reading past
    the buffer. }
  riff_size := Integer(WebP_Read_U32(Data + 4));
  if (riff_size >= 4) and (riff_size - 4 < Size - 12) then
      ok := WebP_Parse_Chunks(Data + 12, riff_size - 4, F, ErrorMessage)
  else
      ok := WebP_Parse_Chunks(Data + 12, Size - 12, F, ErrorMessage);
  if not ok then
      Exit;

  if F.VP8X.Data <> nil then
    begin
      if F.VP8X.Size < 10 then
        begin
          ErrorMessage := 'VP8X chunk too small';
          Exit;
        end;
      F.CanvasWidth := WebP_Read_U24(F.VP8X.Data + 4) + 1;
      F.CanvasHeight := WebP_Read_U24(F.VP8X.Data + 7) + 1;
      if (F.CanvasWidth > WebP_Max_Canvas) or (F.CanvasHeight > WebP_Max_Canvas) then
        begin
          ErrorMessage := Format('Unsupported canvas %dx%d', [F.CanvasWidth, F.CanvasHeight]);
          Exit;
        end;
    end;

  { ANIM carries the background colour in 4 bytes and the loop count in the
    following 2, little endian. }
  if (F.ANIM.Data <> nil) and (F.ANIM.Size >= 6) then
      F.LoopCount := Integer(WebP_Read_U16(F.ANIM.Data + 4));

  if (F.VP8X.Data <> nil) and ((F.VP8X.Data[0] and $02) <> 0) and (F.ANMF.Data <> nil) then
    begin
      { Animation: the first frame lives in a nested chunk list which starts
        after the 16 byte ANMF frame header. }
      if F.ANMF.Size < 16 then
        begin
          ErrorMessage := 'ANMF chunk too small';
          Exit;
        end;
      frame_start := F.ANMF.Data + 16;
      frame_size := F.ANMF.Size - 16;
      if frame_size <= 0 then
        begin
          ErrorMessage := 'Empty ANMF frame';
          Exit;
        end;
      if not WebP_Parse_Chunks(frame_start, frame_size, F, ErrorMessage) then
          Exit;
    end;

  if (F.VP8.Data = nil) and (F.VP8L.Data = nil) then
    begin
      ErrorMessage := 'No VP8 or VP8L image chunk';
      Exit;
    end;

  Result := True;
end;

function WebP_Decode_Image(const Data: PByte; const Size: Integer;
  out Img: TWebP_Image; out ErrorMessage: string): Boolean;
var
  F: TWebP_File;
  frame: TWebP_Image;
  alpha_ok, placed: Boolean;
  x0, y0, i, w, h: Integer;
  canvas: PWebPColor;
  src: PWebPColor;
begin
  Result := False;
  ErrorMessage := '';
  Img.Width := 0;
  Img.Height := 0;
  Img.HasAlpha := False;
  Img.Pixels := nil;

  if not WebP_Parse_File(Data, Size, F, ErrorMessage) then
      Exit;

  if F.VP8L.Data <> nil then
      Result := WebP_Decode_VP8L(F.VP8L.Data, F.VP8L.Size, frame, ErrorMessage)
  else
      Result := WebP_Decode_VP8(F.VP8.Data, F.VP8.Size, F.ALPH.Data, F.ALPH.Size,
        frame, ErrorMessage);

  if not Result then
      Exit;

  { Place the frame on the canvas. A still image without offsets is identical
    to the canvas, which is the common case. }
  placed := True;
  if (F.VP8X.Data <> nil) and (F.ANMF.Data <> nil) then
    begin
      x0 := WebP_Read_U24(F.ANMF.Data + 0);
      y0 := WebP_Read_U24(F.ANMF.Data + 3);
    end
  else
    begin
      x0 := 0;
      y0 := 0;
    end;

  w := F.CanvasWidth;
  h := F.CanvasHeight;
  if (w <= 0) or (h <= 0) then
    begin
      w := frame.Width;
      h := frame.Height;
    end;

  if (x0 = 0) and (y0 = 0) and (frame.Width = w) and (frame.Height = h) then
    begin
      Img := frame;
      Exit(True);
    end;

  if (frame.Width + x0 > w) or (frame.Height + y0 > h) then
    begin
      WebP_Release_Color(frame.Pixels);
      ErrorMessage := Format('Frame %dx%d at (%d,%d) exceeds the canvas %dx%d',
        [frame.Width, frame.Height, x0, y0, w, h]);
      Exit;
    end;

  canvas := WebP_Alloc(w * h * SizeOf(TRColor));
  if canvas = nil then
    begin
      WebP_Release_Color(frame.Pixels);
      ErrorMessage := 'Out of memory while allocating the canvas';
      Exit;
    end;

  { Frames are composited over a transparent canvas (the reference decoder
    keeps the previous canvas for animations, but only the first frame is
    decoded here). }
  for i := 0 to frame.Height - 1 do
    begin
      src := PWebPColor(PByte(frame.Pixels) + Int64(i) * frame.Width * SizeOf(TRColor));
      Move(src^, PWebPColor(PByte(canvas) + (Int64(y0 + i) * w + x0) * SizeOf(TRColor))^,
        frame.Width * SizeOf(TRColor));
    end;

  WebP_Release_Color(frame.Pixels);
  Img.Width := w;
  Img.Height := h;
  Img.HasAlpha := frame.HasAlpha;
  Img.Pixels := canvas;
  Result := placed;
end;

{ ---------------------------------------------------------------------------
  Animation
  --------------------------------------------------------------------------- }

{ Straight alpha "source over destination", copied from libwebp's
  BlendPixelNonPremult so the composited canvas matches the reference decoder
  bit for bit.  A frame without an alpha channel arrives with alpha 255 and
  therefore replaces the destination, which is the case every encoder emits for
  opaque content. }
procedure WebP_Blend_Pixel(var Dst: TRColor; const Src: LongWord);
var
  sa, da, dfactor_a, blend_a: Integer;
  scale: LongWord;
  sr, sg, sb, dr, dg, db: LongWord;
begin
  sa := Integer((Src shr 24) and $FF);
  if sa = 0 then
      Exit;
  if sa = 255 then
    begin
      Dst := TRColor(Src);
      Exit;
    end;
  da := Integer((LongWord(Dst) shr 24) and $FF);
  { dst_factor_a = (dst_a * (255 - src_a)) / 255, approximated exactly like
    libwebp does with the 256 shift. }
  dfactor_a := (da * (256 - sa)) shr 8;
  blend_a := sa + dfactor_a;
  if blend_a = 0 then
      Exit;
  scale := LongWord((Int64(1) shl 24) div blend_a);

  sr := (Src shr 16) and $FF;
  sg := (Src shr 8) and $FF;
  sb := Src and $FF;
  dr := (LongWord(Dst) shr 16) and $FF;
  dg := (LongWord(Dst) shr 8) and $FF;
  db := LongWord(Dst) and $FF;
  { Int64 keeps the intermediate product inside libwebp's asserted 32 bit
    range without relying on wraparound. }
  Dst := TRColor((LongWord(blend_a) shl 24) or
                 (LongWord(UInt64(sr * LongWord(sa) + dr * LongWord(dfactor_a)) * scale shr 24) shl 16) or
                 (LongWord(UInt64(sg * LongWord(sa) + dg * LongWord(dfactor_a)) * scale shr 24) shl 8) or
                  LongWord(UInt64(sb * LongWord(sa) + db * LongWord(dfactor_a)) * scale shr 24));
end;

procedure WebP_Release_Animation(var Frames: TWebP_AnimationFrames);
var
  i: Integer;
begin
  for i := 0 to Length(Frames) - 1 do
      WebP_Release_Color(Frames[i].Pixels);
  SetLength(Frames, 0);
end;

{ Decodes every frame of an animation and returns each one as a full canvas
  snapshot, so the caller never has to replay disposal or blending.  A still
  image yields a single frame, which keeps one code path for both. }
function WebP_Decode_Animation(const Data: PByte; const Size: Integer;
  out Frames: TWebP_AnimationFrames; out LoopCount: Integer;
  out ErrorMessage: string): Boolean;
var
  F: TWebP_File;
  sub: TWebP_File;
  frame: TWebP_Image;
  canvas, prev, snap: PWebPColor;
  x0, y0, fw, fh, i, j, px, py, w, h: Integer;
  duration: Integer;
  blend, dispose: Boolean;
  src: PWebPColor;
  idx: Integer;
begin
  Result := False;
  SetLength(Frames, 0);
  LoopCount := 0;
  ErrorMessage := '';

  if not WebP_Parse_File(Data, Size, F, ErrorMessage) then
      Exit;

  if (F.VP8X.Data = nil) or ((F.VP8X.Data[0] and $02) = 0) or
     (Length(F.Frames) = 0) then
    begin
      { Not an animation: one frame with the still image. }
      if not WebP_Decode_Image(Data, Size, frame, ErrorMessage) then
          Exit;
      SetLength(Frames, 1);
      Frames[0].Duration := 0;
      Frames[0].HasAlpha := frame.HasAlpha;
      Frames[0].Pixels := frame.Pixels;
      LoopCount := 0;
      Result := True;
      Exit;
    end;

  w := F.CanvasWidth;
  h := F.CanvasHeight;
  if (w <= 0) or (h <= 0) then
    begin
      ErrorMessage := 'Animation without a canvas size';
      Exit;
    end;

  canvas := PWebPColor(WebP_Alloc(w * h * SizeOf(TRColor)));
  prev := PWebPColor(WebP_Alloc(w * h * SizeOf(TRColor)));
  if (canvas = nil) or (prev = nil) then
    begin
      WebP_Release_Color(canvas);
      WebP_Release_Color(prev);
      ErrorMessage := 'Out of memory while allocating the animation canvas';
      Exit;
    end;
  try
    for i := 0 to Length(F.Frames) - 1 do
      begin
        if F.Frames[i].Size < 16 then
          begin
            ErrorMessage := 'ANMF chunk too small';
            Exit;
          end;
        x0 := WebP_Read_U24(F.Frames[i].Data + 0);
        y0 := WebP_Read_U24(F.Frames[i].Data + 3);
        fw := WebP_Read_U24(F.Frames[i].Data + 6) + 1;
        fh := WebP_Read_U24(F.Frames[i].Data + 9) + 1;
        duration := WebP_Read_U24(F.Frames[i].Data + 12);
        { Bit 0 disposes to the background colour, bit 1 means "do not blend";
          the remaining six bits are reserved. }
        dispose := (F.Frames[i].Data[15] and 1) <> 0;
        blend := (F.Frames[i].Data[15] and 2) = 0;

        if (x0 + fw > w) or (y0 + fh > h) then
          begin
            ErrorMessage := Format('Frame %dx%d at (%d,%d) exceeds the canvas ' +
              '%dx%d', [fw, fh, x0, y0, w, h]);
            Exit;
          end;

        { The nested chunk list of this frame, parsed on its own so that each
          frame's VP8/VP8L/ALPH chunks stay separate. }
        WebP_Zero_Chunk(sub.VP8X);
        WebP_Zero_Chunk(sub.VP8);
        WebP_Zero_Chunk(sub.VP8L);
        WebP_Zero_Chunk(sub.ALPH);
        WebP_Zero_Chunk(sub.ANIM);
        WebP_Zero_Chunk(sub.ANMF);
        SetLength(sub.Frames, 0);
        sub.CanvasWidth := fw;
        sub.CanvasHeight := fh;
        sub.FrameCount := 0;
        sub.LoopCount := 0;
        if not WebP_Parse_Chunks(F.Frames[i].Data + 16, F.Frames[i].Size - 16,
          sub, ErrorMessage) then
            Exit;

        if sub.VP8L.Data <> nil then
          begin
            if not WebP_Decode_VP8L(sub.VP8L.Data, sub.VP8L.Size, frame,
              ErrorMessage) then
                Exit;
          end
        else if sub.VP8.Data <> nil then
          begin
            if not WebP_Decode_VP8(sub.VP8.Data, sub.VP8.Size, sub.ALPH.Data,
              sub.ALPH.Size, frame, ErrorMessage) then
                Exit;
          end
        else
          begin
            ErrorMessage := 'Frame without an image chunk';
            Exit;
          end;

        if (frame.Width < 1) or (frame.Height < 1) then
          begin
            WebP_Release_Color(frame.Pixels);
            ErrorMessage := 'Empty frame';
            Exit;
          end;

        if dispose then
            Move(canvas^, prev^, w * h * SizeOf(TRColor));

        for py := 0 to frame.Height - 1 do
          begin
            src := PWebPColor(PByte(frame.Pixels) +
              Int64(py) * frame.Width * SizeOf(TRColor));
            for px := 0 to frame.Width - 1 do
              begin
                idx := (y0 + py) * w + x0 + px;
                if blend then
                    WebP_Blend_Pixel(canvas[idx], LongWord(src[px]))
                else
                    canvas[idx] := src[px];
              end;
          end;
        WebP_Release_Color(frame.Pixels);

        { Snapshot after compositing: that is the picture the frame shows. }
        snap := PWebPColor(WebP_Alloc(w * h * SizeOf(TRColor)));
        if snap = nil then
          begin
            ErrorMessage := 'Out of memory while storing an animation frame';
            Exit;
          end;
        Move(canvas^, snap^, w * h * SizeOf(TRColor));
        j := Length(Frames);
        SetLength(Frames, j + 1);
        Frames[j].Duration := duration;
        Frames[j].HasAlpha := frame.HasAlpha;
        Frames[j].Pixels := snap;

        if dispose then
            Move(prev^, canvas^, w * h * SizeOf(TRColor));
      end;

    LoopCount := F.LoopCount;
    Result := Length(Frames) > 0;
  finally
    WebP_Release_Color(canvas);
    WebP_Release_Color(prev);
    if not Result then
        WebP_Release_Animation(Frames);
  end;
end;

function WebP_Probe_Stream(Stream: TCore_Stream; out Info: TWebP_Info;
  out ErrorMessage: string): Boolean;
var
  buf: PByte;
  size, savePos: Integer;
  F: TWebP_File;
  br: TWebP_BitReader;
  w, h, a: Integer;
  bits: LongWord;
begin
  Result := False;
  ErrorMessage := '';
  Info.Width := 0;
  Info.Height := 0;
  Info.HasAlpha := False;
  Info.Kind := wkUnknow;
  Info.FrameCount := 0;

  if Stream = nil then
    begin
      ErrorMessage := 'Nil stream';
      Exit;
    end;

  savePos := Stream.Position;
  buf := nil;
  try
    size := Stream.Size - Stream.Position;
    if size <= 0 then
      begin
        ErrorMessage := 'Empty stream';
        Exit;
      end;
    buf := WebP_Alloc(size);
    if buf = nil then
      begin
        ErrorMessage := 'Out of memory';
        Exit;
      end;
    Stream.ReadBuffer(buf^, size);
    Stream.Position := savePos;

    if (size < 12) or (WebP_Read_U32(buf) <> WebP_FourCC('RIFF')) or
       (WebP_Read_U32(buf + 8) <> WebP_FourCC('WEBP')) then
      begin
        ErrorMessage := 'Not a RIFF/WEBP stream';
        Exit;
      end;

    if not WebP_Parse_File(buf, size, F, ErrorMessage) then
        Exit;

    if F.VP8X.Data <> nil then
      begin
        Info.Width := F.CanvasWidth;
        Info.Height := F.CanvasHeight;
        Info.HasAlpha := (F.VP8X.Data[0] and $10) <> 0;
        if (F.VP8X.Data[0] and $02) <> 0 then
            Info.Kind := wkAnimation
        else if F.VP8L.Data <> nil then
            Info.Kind := wkLossless
        else
            Info.Kind := wkLossy;
        Info.FrameCount := F.FrameCount;
        if Info.FrameCount <= 0 then
            Info.FrameCount := 1;
      end
    else if F.VP8L.Data <> nil then
      begin
        WebP_BR_Init(br, F.VP8L.Data, F.VP8L.Size);
        if WebP_BR_ReadBits(br, 8) <> VP8L_Magic_Byte then
          begin
            ErrorMessage := 'Bad VP8L signature';
            Exit;
          end;
        w := WebP_BR_ReadBits(br, VP8L_Image_Size_Bits) + 1;
        h := WebP_BR_ReadBits(br, VP8L_Image_Size_Bits) + 1;
        a := WebP_BR_ReadBit(br);
        Info.Width := w;
        Info.Height := h;
        Info.HasAlpha := a <> 0;
        Info.Kind := wkLossless;
        Info.FrameCount := 1;
      end
    else
      begin
        if F.VP8.Size < 10 then
          begin
            ErrorMessage := 'VP8 chunk too small';
            Exit;
          end;
        bits := WebP_Read_U24(F.VP8.Data);
        if (bits and 1) <> 0 then
          begin
            ErrorMessage := 'VP8 frame is not a key frame';
            Exit;
          end;
        w := (Integer(F.VP8.Data[7]) shl 8 or Integer(F.VP8.Data[6])) and $3FFF;
        h := (Integer(F.VP8.Data[9]) shl 8 or Integer(F.VP8.Data[8])) and $3FFF;
        if (w = 0) or (h = 0) then
          begin
            ErrorMessage := 'Invalid VP8 dimensions';
            Exit;
          end;
        Info.Width := w;
        Info.Height := h;
        Info.HasAlpha := F.ALPH.Data <> nil;
        Info.Kind := wkLossy;
        Info.FrameCount := 1;
      end;

    Result := (Info.Width > 0) and (Info.Height > 0);
    if not Result and (ErrorMessage = '') then
        ErrorMessage := 'Invalid WebP dimensions';
  finally
    WebP_Release_Byte(buf);
    Stream.Position := savePos;
  end;
end;

function WebP_Is_Stream(Stream: TCore_Stream): Boolean;
var
  savePos: Int64;
  sig: array[0..11] of Byte;
begin
  Result := False;
  if Stream = nil then
      Exit;
  if Stream.Size - Stream.Position < 12 then
      Exit;
  savePos := Stream.Position;
  try
    if Stream.Read(sig[0], 12) = 12 then
        Result := (sig[0] = Ord('R')) and (sig[1] = Ord('I')) and
                  (sig[2] = Ord('F')) and (sig[3] = Ord('F')) and
                  (sig[8] = Ord('W')) and (sig[9] = Ord('E')) and
                  (sig[10] = Ord('B')) and (sig[11] = Ord('P'));
  finally
    Stream.Position := savePos;
  end;
end;
