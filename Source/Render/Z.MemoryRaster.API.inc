{ ****************************************************************************** }
{ * memory Rasterization API                                                   * }
{ ****************************************************************************** }

procedure Raster_Global_Parallel(parallel_: Boolean);
begin
  TMRaster.Parallel := parallel_;
  TRasterVertex.Parallel := parallel_;
  TMorphomatics.Parallel := parallel_;
  TMorphologyBinaryzation.Parallel := parallel_;
end;

function ClampInt(const Value, IMin, IMax: Integer): Integer;
begin
  if Value > IMax then
      Result := IMax
  else if Value < IMin then
      Result := IMin
  else
      Result := Value;
end;

function ClampByte3(const Value, IMin, IMax: Byte): Byte;
begin
  if Value > IMax then
      Result := IMax
  else if Value < IMin then
      Result := IMin
  else
      Result := Value;
end;

function ClampByte(const Value: Cardinal): Byte;
begin
  if Value > $FF then
      Result := $FF
  else
      Result := Value;
end;

function ClampByte(const Value: Integer): Byte;
begin
  if Value > $FF then
      Result := $FF
  else if Value < 0 then
      Result := 0
  else
      Result := Value;
end;

function ClampByte(const Value: UInt64): Byte;
begin
  if Value > $FF then
      Result := $FF
  else
      Result := Value;
end;

function ClampByte(const Value: Int64): Byte;
begin
  if Value > $FF then
      Result := $FF
  else if Value < 0 then
      Result := 0
  else
      Result := Value;
end;

function RoundAsByte(const Value: Double): Byte;
begin
  Result := ClampByte(Round(Value));
end;

function IntersectRect_(out Dst: TRect; const r1, r2: TRect): Boolean;
begin
  if r1.Left >= r2.Left then
      Dst.Left := r1.Left
  else
      Dst.Left := r2.Left;
  if r1.Right <= r2.Right then
      Dst.Right := r1.Right
  else
      Dst.Right := r2.Right;
  if r1.Top >= r2.Top then
      Dst.Top := r1.Top
  else
      Dst.Top := r2.Top;
  if r1.Bottom <= r2.Bottom then
      Dst.Bottom := r1.Bottom
  else
      Dst.Bottom := r2.Bottom;
  Result := (Dst.Right >= Dst.Left) and (Dst.Bottom >= Dst.Top);
  if not Result then
      Dst := ZERO_RECT;
end;

procedure OffsetRect_(var R: TRect; dx, dy: Integer);
begin
  inc(R.Left, dx);
  inc(R.Top, dy);
  inc(R.Right, dx);
  inc(R.Bottom, dy);
end;

function IsRectEmpty_(const R: TRect): Boolean;
begin
  Result := (R.Right <= R.Left) or (R.Bottom <= R.Top);
end;

procedure DisposeRasterArray(var arry: TMR_Array);
var
  i: Integer;
begin
  for i := 0 to length(arry) - 1 do
    begin
      DisposeObject(arry[i]);
      arry[i] := nil;
    end;
end;

procedure BlendBlock(Dst: TMRaster; dstRect: TRect; Src: TMRaster; Srcx, Srcy: Integer; CombineOp: TDrawMode);
var
  SrcP, DstP: PRColor;
  sp, DP: PRColor;
  mc: TRColor;
  W, i, Dsty: Integer;
  BL: TBlendLine;
  ble: TBlendLineEx;
begin
  { Internal routine }
  W := dstRect.Right - dstRect.Left;
  SrcP := Src.PixelPtr[Srcx, Srcy];
  DstP := Dst.PixelPtr[dstRect.Left, dstRect.Top];

  case CombineOp of
    dmOpaque:
      begin
        for Dsty := dstRect.Top to dstRect.Bottom - 1 do
          begin
            CopyRColor(SrcP^, DstP^, W);
            inc(SrcP, Src.width);
            inc(DstP, Dst.width);
          end;
      end;
    dmBlend:
      if Src.MasterAlpha >= $FF then
        begin
          if Src.CombineMode = cmBlend then
              BL := BlendLine
          else
              BL := MergeLine;
          for Dsty := dstRect.Top to dstRect.Bottom - 1 do
            begin
              BL(SrcP, DstP, W);
              inc(SrcP, Src.width);
              inc(DstP, Dst.width);
            end
        end
      else
        begin
          if Src.CombineMode = cmBlend then
              ble := BlendLineEx
          else
              ble := MergeLineEx;
          for Dsty := dstRect.Top to dstRect.Bottom - 1 do
            begin
              ble(SrcP, DstP, W, Src.MasterAlpha);
              inc(SrcP, Src.width);
              inc(DstP, Dst.width);
            end
        end;
    dmTransparent:
      begin
        mc := Src.OuterColor;
        for Dsty := dstRect.Top to dstRect.Bottom - 1 do
          begin
            sp := SrcP;
            DP := DstP;
            { TODO: Write an optimized routine for fast masked transfers. }
            for i := 0 to W - 1 do
              begin
                if mc <> sp^ then
                    DP^ := sp^;
                inc(sp);
                inc(DP);
              end;
            inc(SrcP, Src.width);
            inc(DstP, Dst.width);
          end;
      end;
  end;
end;

procedure BlockTransfer(Dst: TMRaster; Dstx: Integer; Dsty: Integer; DstClip: TRect; Src: TMRaster; SrcRect: TRect; CombineOp: TDrawMode);
var
  Srcx, Srcy: Integer;
begin
  if Dst.Empty or Src.Empty or ((CombineOp = dmBlend) and (Src.MasterAlpha = 0)) then
      Exit;

  Srcx := SrcRect.Left;
  Srcy := SrcRect.Top;

  IntersectRect_(DstClip, DstClip, Dst.BoundsRect);
  IntersectRect_(SrcRect, SrcRect, Src.BoundsRect);

  OffsetRect_(SrcRect, Dstx - Srcx, Dsty - Srcy);
  IntersectRect_(SrcRect, DstClip, SrcRect);
  if IsRectEmpty_(SrcRect) then
      Exit;

  DstClip := SrcRect;
  OffsetRect_(SrcRect, Srcx - Dstx, Srcy - Dsty);

  BlendBlock(Dst, DstClip, Src, SrcRect.Left, SrcRect.Top, CombineOp);
end;

procedure FillRasterColor(BitPtr: Pointer; Count: Cardinal; Value: TRasterColor);
var
  p: PRasterColor;
begin
  p := PRasterColor(BitPtr);
  while Count > 0 do
    begin
      p^ := Value;
      inc(p);
      dec(Count);
    end;
end;

procedure CopyRasterColor(const Source; var dest; Count: Cardinal);
begin
  CopyPtr(@Source, @dest, Count shl 2);
end;

function RandomRasterColor(rand: TRandom; const A_, min_, max_: Byte): TRColor;
begin
  Result := RColor(
    ClampByte(umlRandomRange(rand, min_, max_)),
    ClampByte(umlRandomRange(rand, min_, max_)),
    ClampByte(umlRandomRange(rand, min_, max_)),
    A_);
end;

function RandomRasterColor(const A_, min_, max_: Byte): TRColor;
begin
  Result := RColor(
    ClampByte(umlRandomRange(min_, max_)),
    ClampByte(umlRandomRange(min_, max_)),
    ClampByte(umlRandomRange(min_, max_)),
    A_);
end;

function RandomRasterColor(const A: Byte): TRColor;
begin
  Result := RColor(
    ClampByte(umlRandomRange(0, $FF)),
    ClampByte(umlRandomRange(0, $FF)),
    ClampByte(umlRandomRange(0, $FF)),
    A);
end;

function RandomRasterColor(): TRColor;
begin
  Result := RandomRasterColor($FF);
end;

function RandomRasterColorF(const minR, maxR, minG, maxG, minB, maxB, minA, maxA: TGeoFloat): TRColor;
begin
  Result := RColorF(
    umlRandomRangeS(minR, maxR),
    umlRandomRangeS(minG, maxG),
    umlRandomRangeS(minB, maxB),
    umlRandomRangeS(minA, maxA));
end;

function RandomRasterColorF(rand: TRandom; minR, maxR, minG, maxG, minB, maxB, minA, maxA: TGeoFloat): TRColor;
begin
  Result := RColorF(
    umlRandomRangeS(rand, minR, maxR),
    umlRandomRangeS(rand, minG, maxG),
    umlRandomRangeS(rand, minB, maxB),
    umlRandomRangeS(rand, minA, maxA));
end;

function RasterColor(const v: TVec4): TRColor;
begin
  TRColorEntry(Result).R := ClampByte(Round(v[0] * $FF));
  TRColorEntry(Result).G := ClampByte(Round(v[1] * $FF));
  TRColorEntry(Result).B := ClampByte(Round(v[2] * $FF));
  TRColorEntry(Result).A := ClampByte(Round(v[3] * $FF));
end;

function RasterColor(const R, G, B, A: Byte): TRasterColor;
begin
  TRasterColorEntry(Result).R := R;
  TRasterColorEntry(Result).G := G;
  TRasterColorEntry(Result).B := B;
  TRasterColorEntry(Result).A := A;
end;

function RasterColor(const R, G, B: Byte): TRasterColor;
begin
  TRasterColorEntry(Result).R := R;
  TRasterColorEntry(Result).G := G;
  TRasterColorEntry(Result).B := B;
  TRasterColorEntry(Result).A := $FF;
end;

function RasterColorInv(const C: TRasterColor): TRasterColor;
begin
  TRasterColorEntry(Result).R := $FF - TRasterColorEntry(C).R;
  TRasterColorEntry(Result).G := $FF - TRasterColorEntry(C).G;
  TRasterColorEntry(Result).B := $FF - TRasterColorEntry(C).B;
  TRasterColorEntry(Result).A := TRasterColorEntry(C).A;
end;

function RasterAlphaColor(const C: TRasterColor; const A: Byte): TRasterColor;
begin
  if TRasterColorEntry(C).A = 0 then
      Result := 0
  else if TRasterColorEntry(C).A = $FF then
      Result := C
  else
    begin
      TRasterColorEntry(Result).R := Trunc(TRasterColorEntry(C).R * (TRasterColorEntry(C).A / $FF));
      TRasterColorEntry(Result).G := Trunc(TRasterColorEntry(C).G * (TRasterColorEntry(C).A / $FF));
      TRasterColorEntry(Result).B := Trunc(TRasterColorEntry(C).B * (TRasterColorEntry(C).A / $FF));
      TRasterColorEntry(Result).A := TRasterColorEntry(C).A;
    end;
end;

function RasterAlphaColorF(const C: TRasterColor; const A: TGeoFloat): TRasterColor;
begin
  Result := RasterAlphaColor(C, ClampByte(Trunc(A * $FF)));
end;

function RasterColorF(const R, G, B, A: TGeoFloat): TRasterColor;
begin
  TRasterColorEntry(Result).R := ClampByte(Round(R * $FF));
  TRasterColorEntry(Result).G := ClampByte(Round(G * $FF));
  TRasterColorEntry(Result).B := ClampByte(Round(B * $FF));
  TRasterColorEntry(Result).A := ClampByte(Round(A * $FF));
end;

function RasterColorF(const R, G, B: TGeoFloat): TRasterColor;
begin
  Result := RasterColorF(R, G, B, 1.0);
end;

procedure RasterColor2F(const C: TRasterColor; var R, G, B, A: TGeoFloat);
begin
  R := TRasterColorEntry(C).R / $FF;
  G := TRasterColorEntry(C).G / $FF;
  B := TRasterColorEntry(C).B / $FF;
  A := TRasterColorEntry(C).A / $FF;
end;

procedure RasterColor2F(const C: TRasterColor; var R, G, B: TGeoFloat);
begin
  R := TRasterColorEntry(C).R / $FF;
  G := TRasterColorEntry(C).G / $FF;
  B := TRasterColorEntry(C).B / $FF;
end;

function RasterColor2Vec4(const C: TRasterColor): TVec4;
begin
  RasterColor2F(C, Result[0], Result[1], Result[2], Result[3]);
end;

function RasterColor2Vector4(const C: TRasterColor): TVector4;
begin
  RasterColor2F(C, Result.Buff[0], Result.Buff[1], Result.Buff[2], Result.Buff[3]);
end;

function RasterColor2Vec3(const C: TRasterColor): TVec3;
begin
  RasterColor2F(C, Result[0], Result[1], Result[2]);
end;

function RasterColor2Vector3(const C: TRasterColor): TVector3;
begin
  RasterColor2F(C, Result.Buff[0], Result.Buff[1], Result.Buff[2]);
end;

function RasterColor2FastGray(const C: TRasterColor): Byte;
const
  B_WT = 29;
  G_WT = 150;
  R_WT = 77;
begin
  with TRasterColorEntry(C) do
      Result := Integer(Integer(R) * R_WT + Integer(G) * G_WT + Integer(B) * B_WT) shr 8;
end;

function RasterColor2Gray(const C: TRasterColor): Byte;
begin
  with TRasterColorEntry(C) do
      Result := Round((R + G + B) / 3);
end;

function RasterColor2GrayS(const C: TRasterColor): TGeoFloat;
begin
  with TRasterColorEntry(C) do
      Result := (R + G + B) / 3 / $FF;
end;

function RasterColor2GrayD(const C: TRasterColor): Double;
begin
  with TRasterColorEntry(C) do
      Result := (R + G + B) / 3 / $FF;
end;

function SetRasterColorAlpha(const C: TRasterColor; const A: Byte): TRColor;
begin
  Result := C;
  TRasterColorEntry(Result).A := A;
end;

procedure FillRColor(BitPtr: Pointer; Count: Cardinal; Value: TRColor);
var
  p: PRColor;
begin
  p := PRColor(BitPtr);
  while Count > 0 do
    begin
      p^ := Value;
      inc(p);
      dec(Count);
    end;
end;

procedure CopyRColor(const Source; var dest; Count: Cardinal);
begin
  CopyPtr(@Source, @dest, Count shl 2);
end;

function RandomRColor(rand: TRandom; const A_, min_, max_: Byte): TRColor;
begin
  Result := RColor(
    ClampByte(umlRandomRange(rand, min_, max_)),
    ClampByte(umlRandomRange(rand, min_, max_)),
    ClampByte(umlRandomRange(rand, min_, max_)),
    A_);
end;

function RandomRColor(const A_, min_, max_: Byte): TRColor;
begin
  Result := RColor(
    ClampByte(umlRandomRange(min_, max_)),
    ClampByte(umlRandomRange(min_, max_)),
    ClampByte(umlRandomRange(min_, max_)),
    A_);
end;

function RandomRColor(const A: Byte): TRColor;
begin
  Result := RColor(
    ClampByte(umlRandomRange(0, $FF)),
    ClampByte(umlRandomRange(0, $FF)),
    ClampByte(umlRandomRange(0, $FF)),
    A);
end;

function RandomRColor(): TRColor;
begin
  Result := RandomRColor($FF);
end;

function RandomRColorF(const minR, maxR, minG, maxG, minB, maxB, minA, maxA: TGeoFloat): TRColor;
begin
  Result := RColorF(
    umlRandomRangeS(minR, maxR),
    umlRandomRangeS(minG, maxG),
    umlRandomRangeS(minB, maxB),
    umlRandomRangeS(minA, maxA));
end;

function RandomRColorF(rand: TRandom; minR, maxR, minG, maxG, minB, maxB, minA, maxA: TGeoFloat): TRColor;
begin
  Result := RColorF(
    umlRandomRangeS(rand, minR, maxR),
    umlRandomRangeS(rand, minG, maxG),
    umlRandomRangeS(rand, minB, maxB),
    umlRandomRangeS(rand, minA, maxA));
end;

function RColor(const s: U_String): TRColor;
var
  v, v1, v2, v3, v4: U_String;
  R, G, B, A: Byte;
begin
  v := umlTrimSpace(s);
  v1 := umlGetFirstStr(v, ', ');
  v := umlDeleteFirstStr(v, ', ');
  v2 := umlGetFirstStr(v, ', ');
  v := umlDeleteFirstStr(v, ', ');
  v3 := umlGetFirstStr(v, ', ');
  v := umlDeleteFirstStr(v, ', ');
  v4 := umlGetFirstStr(v, ', ');

  R := ClampByte(umlStrToInt(v1, 0));
  G := ClampByte(umlStrToInt(v2, 0));
  B := ClampByte(umlStrToInt(v3, 0));
  A := ClampByte(umlStrToInt(v4, $FF));
  Result := RColor(R, G, B, A);
end;

function RColor(const v: TVec4): TRColor;
begin
  TRColorEntry(Result).R := ClampByte(Round(v[0] * $FF));
  TRColorEntry(Result).G := ClampByte(Round(v[1] * $FF));
  TRColorEntry(Result).B := ClampByte(Round(v[2] * $FF));
  TRColorEntry(Result).A := ClampByte(Round(v[3] * $FF));
end;

function RColor(const R, G, B, A: Byte): TRColor;
begin
  TRColorEntry(Result).R := R;
  TRColorEntry(Result).G := G;
  TRColorEntry(Result).B := B;
  TRColorEntry(Result).A := A;
end;

function RColor(const R, G, B: Byte): TRColor;
begin
  TRColorEntry(Result).R := R;
  TRColorEntry(Result).G := G;
  TRColorEntry(Result).B := B;
  TRColorEntry(Result).A := $FF;
end;

function RColorInv(const C: TRColor): TRColor;
begin
  TRColorEntry(Result).R := $FF - TRColorEntry(C).R;
  TRColorEntry(Result).G := $FF - TRColorEntry(C).G;
  TRColorEntry(Result).B := $FF - TRColorEntry(C).B;
  TRColorEntry(Result).A := TRColorEntry(C).A;
end;

function RAlphaColor(const C: TRasterColor; const A: Byte): TRasterColor;
begin
  if TRasterColorEntry(C).A = 0 then
      Result := 0
  else if TRasterColorEntry(C).A = $FF then
      Result := C
  else
    begin
      TRasterColorEntry(Result).R := Trunc(TRasterColorEntry(C).R * (TRasterColorEntry(C).A / $FF));
      TRasterColorEntry(Result).G := Trunc(TRasterColorEntry(C).G * (TRasterColorEntry(C).A / $FF));
      TRasterColorEntry(Result).B := Trunc(TRasterColorEntry(C).B * (TRasterColorEntry(C).A / $FF));
      TRasterColorEntry(Result).A := TRasterColorEntry(C).A;
    end;
end;

function RAlphaColorF(const C: TRasterColor; const A: TGeoFloat): TRasterColor;
begin
  Result := RAlphaColor(C, ClampByte(Trunc(A * $FF)));
end;

function RColorF(const R, G, B, A: TGeoFloat): TRColor;
begin
  TRColorEntry(Result).R := ClampByte(Round(R * $FF));
  TRColorEntry(Result).G := ClampByte(Round(G * $FF));
  TRColorEntry(Result).B := ClampByte(Round(B * $FF));
  TRColorEntry(Result).A := ClampByte(Round(A * $FF));
end;

function RColorF(const R, G, B: TGeoFloat): TRColor;
begin
  Result := RColorF(R, G, B, 1.0);
end;

procedure RColor2F(const C: TRColor; var R, G, B, A: TGeoFloat);
begin
  R := TRColorEntry(C).R / $FF;
  G := TRColorEntry(C).G / $FF;
  B := TRColorEntry(C).B / $FF;
  A := TRColorEntry(C).A / $FF;
end;

procedure RColor2F(const C: TRColor; var R, G, B: TGeoFloat);
begin
  R := TRColorEntry(C).R / $FF;
  G := TRColorEntry(C).G / $FF;
  B := TRColorEntry(C).B / $FF;
end;

function RColor2Vec4(const C: TRColor): TVec4;
begin
  RColor2F(C, Result[0], Result[1], Result[2], Result[3]);
end;

function RColor2Vector4(const C: TRColor): TVector4;
begin
  RColor2F(C, Result.Buff[0], Result.Buff[1], Result.Buff[2], Result.Buff[3]);
end;

function RColor2Vec3(const C: TRColor): TVec3;
begin
  RColor2F(C, Result[0], Result[1], Result[2]);
end;

function RColor2Vector3(const C: TRColor): TVector3;
begin
  RColor2F(C, Result.Buff[0], Result.Buff[1], Result.Buff[2]);
end;

function RColor2FastGray(const C: TRasterColor): Byte;
const
  B_WT = 29;
  G_WT = 150;
  R_WT = 77;
begin
  with TRasterColorEntry(C) do
      Result := Integer(Integer(R) * R_WT + Integer(G) * G_WT + Integer(B) * B_WT) shr 8;
end;

function RColor2Gray(const C: TRColor): Byte;
begin
  with TRColorEntry(C) do
      Result := Round((R + G + B) / 3);
end;

function RColor2GrayS(const C: TRColor): TGeoFloat;
begin
  with TRColorEntry(C) do
      Result := (R + G + B) / 3 / $FF;
end;

function RColor2GrayD(const C: TRColor): Double;
begin
  with TRColorEntry(C) do
      Result := (R + G + B) / 3 / $FF;
end;

function SetRColorAlpha(const C: TRasterColor; const A: Byte): TRColor;
begin
  Result := C;
  TRasterColorEntry(Result).A := A;
end;

function RColorDistanceMax(c1, c2: TRColor): Byte;
var
  ce1: TRColorEntry absolute c1;
  ce2: TRColorEntry absolute c2;
begin
  Result := 0;
  if ce1.R > ce2.R then
      Result := umlMax(Result, ce1.R - ce2.R)
  else
      Result := umlMax(Result, ce2.R - ce1.R);

  if ce1.G > ce2.G then
      Result := umlMax(Result, ce1.G - ce2.G)
  else
      Result := umlMax(Result, ce2.G - ce1.G);

  if ce1.B > ce2.B then
      Result := umlMax(Result, ce1.B - ce2.B)
  else
      Result := umlMax(Result, ce2.B - ce1.B);
end;

function RColorDistanceSum(c1, c2: TRColor): Integer;
var
  ce1: TRColorEntry absolute c1;
  ce2: TRColorEntry absolute c2;
begin
  Result := 0;
  if ce1.R > ce2.R then
      inc(Result, ce1.R - ce2.R)
  else
      inc(Result, ce2.R - ce1.R);

  if ce1.G > ce2.G then
      inc(Result, ce1.G - ce2.G)
  else
      inc(Result, ce2.G - ce1.G);

  if ce1.B > ce2.B then
      inc(Result, ce1.B - ce2.B)
  else
      inc(Result, ce2.B - ce1.B);
end;

function RColorDistance(c1, c2: TRColor): TGeoFloat;
begin
  Result := RColor2Vector3(c1).Distance3D(RColor2Vector3(c2));
end;

function RColorDistanceByte(c1, c2: TRColor): Byte;
begin
  Result := RoundAsByte(RColorDistance(c1, c2) * $FF);
end;

function RColorGradient(C: TRColor; level: Byte): TRColor;
var
  F: TGeoFloat;
  G: Byte;
begin
  F := $FF / umlMax(level, 1);
  G := Round(Trunc(RColor2Gray(C) / F) * F);
  Result := RColor(G, G, G);
end;

function RColorGrayGradient(C: TRColor; level: Byte): Byte;
var
  F: TGeoFloat;
begin
  F := $FF / umlMax(level, 1);
  Result := ClampByte(Round(Trunc(RColor2Gray(C) / F) * F));
end;

function RGBA2BGRA(const sour: TRColor): TRColor;
begin
  TRColorEntry(Result).R := TRColorEntry(sour).B;
  TRColorEntry(Result).G := TRColorEntry(sour).G;
  TRColorEntry(Result).B := TRColorEntry(sour).R;
  TRColorEntry(Result).A := TRColorEntry(sour).A;
end;

function BGRA2RGBA(const sour: TRColor): TRColor;
begin
  TRColorEntry(Result).R := TRColorEntry(sour).B;
  TRColorEntry(Result).G := TRColorEntry(sour).G;
  TRColorEntry(Result).B := TRColorEntry(sour).R;
  TRColorEntry(Result).A := TRColorEntry(sour).A;
end;

function RGBA2RGB(const sour: TRColor): TRGB;
begin
  Result := PRGB(@sour)^;
end;

function RGBA2BGR(const sour: TRColor): TRGB;
begin
  Result := PRGB(@sour)^;
  TSwap<Byte>.Do_(Result[0], Result[2]);
end;

function RGB2BGR(const sour: TRGB): TRGB;
begin
  Result[0] := sour[2];
  Result[1] := sour[1];
  Result[2] := sour[0];
end;

function BGR2RGB(const sour: TRGB): TRGB;
begin
  Result[0] := sour[2];
  Result[1] := sour[1];
  Result[2] := sour[0];
end;

function RGB2RGBA(const sour: TRGB): TRColor;
begin
  PRGB(@Result)^ := sour;
  TRColorEntry(Result).A := $FF;
end;

procedure SwapBR(var sour: TRGB);
begin
  TSwap<Byte>.Do_(sour[0], sour[2]);
end;

procedure SwapBR(var sour: TRColor);
begin
  TSwap<Byte>.Do_(TRColorEntry(sour).R, TRColorEntry(sour).B);
end;

function MaxRGBComponent(sour: TRColor): Byte;
var
  C: TRColorEntry;
begin
  C.BGRA := sour;
  Result := Max(C.R, Max(C.G, C.B));
end;

function MaxRGBIndex(sour: TRColor): Byte;
var
  C: TRColorEntry;
begin
  C.BGRA := sour;
  if C.Buff[1] > C.Buff[0] then
    begin
      if C.Buff[2] > C.Buff[1] then
          Result := 2
      else
          Result := 1;
    end
  else
    begin
      if C.Buff[2] > C.Buff[0] then
          Result := 2
      else
          Result := 0;
    end;
end;

function MinRGBComponent(sour: TRColor): Byte;
var
  C: TRColorEntry;
begin
  C.BGRA := sour;
  Result := Min(C.R, Min(C.G, C.B));
end;

function MinRGBIndex(sour: TRColor): Byte;
var
  C: TRColorEntry;
begin
  C.BGRA := sour;
  if C.Buff[1] < C.Buff[0] then
    begin
      if C.Buff[2] < C.Buff[1] then
          Result := 2
      else
          Result := 1;
    end
  else
    begin
      if C.Buff[2] < C.Buff[0] then
          Result := 2
      else
          Result := 0;
    end;
end;

function RColorToApproximateMorph(Color, ApproximateColor_: TRColor): TMorphomaticsValue;
begin
  Result := (($FF * 3) - RColorDistanceSum(Color, ApproximateColor_)) / ($FF * 3);
end;

function RColorToMorph(Color: TRColor; MorphPix: TMorphologyPixel): TMorphomaticsValue;
var
  YIQ_: TYIQ;
  HSI_: THSI;
  CMYK_: TCMYK;
begin
  case MorphPix of
    mpGrayscale: Result := RColor2GrayD(Color);
    mpYIQ_Y:
      begin
        YIQ_.RGB := Color;
        Result := YIQ_.Y;
      end;
    mpYIQ_I:
      begin
        YIQ_.RGB := Color;
        Result := YIQ_.i;
      end;
    mpYIQ_Q:
      begin
        YIQ_.RGB := Color;
        Result := YIQ_.Q;
      end;
    mpHSI_H:
      begin
        HSI_.RGB := Color;
        Result := HSI_.H;
      end;
    mpHSI_S:
      begin
        HSI_.RGB := Color;
        Result := HSI_.s;
      end;
    mpHSI_I:
      begin
        HSI_.RGB := Color;
        Result := HSI_.i;
      end;
    mpCMYK_C:
      begin
        CMYK_.RGB := Color;
        Result := CMYK_.C;
      end;
    mpCMYK_M:
      begin
        CMYK_.RGB := Color;
        Result := CMYK_.M;
      end;
    mpCMYK_Y:
      begin
        CMYK_.RGB := Color;
        Result := CMYK_.Y;
      end;
    mpCMYK_K:
      begin
        CMYK_.RGB := Color;
        Result := CMYK_.K;
      end;
    mpR: Result := TRColorEntry(Color).R / $FF;
    mpG: Result := TRColorEntry(Color).G / $FF;
    mpB: Result := TRColorEntry(Color).B / $FF;
    mpA: Result := TRColorEntry(Color).A / $FF;
    mpApproximateBlack: Result := RColorToApproximateMorph(Color, RColor(0, 0, 0));
    mpApproximateWhite: Result := RColorToApproximateMorph(Color, RColor($FF, $FF, $FF));
    mpCyan: Result := RColorToApproximateMorph(Color, RColor(0, $FF, $FF));
    mpMagenta: Result := RColorToApproximateMorph(Color, RColor($FF, 0, $FF));
    mpYellow: Result := RColorToApproximateMorph(Color, RColor($FF, $FF, 0));
    else Result := 0;
  end;
end;

procedure MorphToRColor(MorphPix: TMorphologyPixel; Value: TMorphomaticsValue; var Color: TRColor);
var
  E: TRColorEntry;
  YIQ_: TYIQ;
  HSI_: THSI;
  CMYK_: TCMYK;
begin
  E.BGRA := Color;
  case MorphPix of
    mpGrayscale: E.BGRA := RColorF(Value, Value, Value, E.A / $FF);
    mpYIQ_Y:
      begin
        YIQ_.RGB := E.BGRA;
        YIQ_.Y := Value;
        E.BGRA := YIQ_.RGBA[E.A];
      end;
    mpYIQ_I:
      begin
        YIQ_.RGB := E.BGRA;
        YIQ_.i := Value;
        E.BGRA := YIQ_.RGBA[E.A];
      end;
    mpYIQ_Q:
      begin
        YIQ_.RGB := E.BGRA;
        YIQ_.Q := Value;
        E.BGRA := YIQ_.RGBA[E.A];
      end;
    mpHSI_H:
      begin
        HSI_.RGB := E.BGRA;
        HSI_.H := Value;
        E.BGRA := HSI_.RGBA[E.A];
      end;
    mpHSI_S:
      begin
        HSI_.RGB := E.BGRA;
        HSI_.s := Value;
        E.BGRA := HSI_.RGBA[E.A];
      end;
    mpHSI_I:
      begin
        HSI_.RGB := E.BGRA;
        HSI_.i := Value;
        E.BGRA := HSI_.RGBA[E.A];
      end;
    mpCMYK_C:
      begin
        CMYK_.RGB := E.BGRA;
        CMYK_.C := Value;
        E.BGRA := CMYK_.RGBA[E.A];
      end;
    mpCMYK_M:
      begin
        CMYK_.RGB := E.BGRA;
        CMYK_.M := Value;
        E.BGRA := CMYK_.RGBA[E.A];
      end;
    mpCMYK_Y:
      begin
        CMYK_.RGB := E.BGRA;
        CMYK_.Y := Value;
        E.BGRA := CMYK_.RGBA[E.A];
      end;
    mpCMYK_K:
      begin
        CMYK_.RGB := E.BGRA;
        CMYK_.K := Value;
        E.BGRA := CMYK_.RGBA[E.A];
      end;
    mpR: E.R := ClampByte(Round(Value * $FF));
    mpG: E.G := ClampByte(Round(Value * $FF));
    mpB: E.B := ClampByte(Round(Value * $FF));
    mpA: E.A := ClampByte(Round(Value * $FF));
    mpApproximateBlack: E.BGRA := RColorF(Value, Value, Value);
    mpApproximateWhite: E.BGRA := RColorF(Value, Value, Value);
    mpCyan: E.BGRA := RColorF(0, Value, Value);
    mpMagenta: E.BGRA := RColorF(Value, 0, Value);
    mpYellow: E.BGRA := RColorF(Value, Value, 0);
    else RaiseInfo('error');
  end;
  Color := E.BGRA;
end;

{$IFDEF OverflowCheck}{$Q-}{$ENDIF}
{$IFDEF RangeCheck}{$R-}{$ENDIF}


procedure FillColorTable(const RBits, GBits, BBits: Byte; const DestCount: Integer; dest: PRColorArray);
var
  i, TotalBits, MaxCount_: Integer;
begin
  TotalBits := RBits + GBits + BBits;
  MaxCount_ := umlMin(1 shl TotalBits, DestCount);
  FillPtr(@dest^[0], DestCount * SizeOf(TRColor), 0);

  for i := 0 to MaxCount_ - 1 do
      dest^[i] := RColor(
      ((i shr Max(0, GBits + BBits - 1)) and (1 shl RBits - 1)) * $FF div (1 shl RBits - 1),
      ((i shr Max(0, BBits - 1)) and (1 shl GBits - 1)) * $FF div (1 shl GBits - 1),
      ((i shr 0) and (1 shl BBits - 1)) * $FF div (1 shl BBits - 1)
      );
end;
{$IFDEF OverflowCheck}{$Q+}{$ENDIF}
{$IFDEF RangeCheck}{$R+}{$ENDIF}


function FindColorIndex(Color: TRColor; const DestCount: Integer; dest: PRColorArray): Integer;
var
  Col: TRColorEntry;
  i, MinDif, Dif: Integer;
begin
  Result := -1;
  Col.BGRA := Color;
  Col.A := $FF;

  // serach nearest
  MinDif := $03FC;
  for i := 0 to DestCount - 1 do
    with PRColorEntry(@dest^[i])^ do
      begin
        Dif := Abs(R - Col.R);
        if Dif > MinDif then
            Continue;
        Dif := Dif + Abs(G - Col.G);
        if Dif > MinDif then
            Continue;
        Dif := Dif + Abs(B - Col.B);
        if Dif > MinDif then
            Continue;
        if Dif < MinDif then
          begin
            MinDif := Dif;
            Result := i;
            if MinDif = 0 then
                Exit;
          end;
      end;
end;

function FindColor255Index(Color: TRColor): Integer;
begin
  Result := FindColorIndex(Color, $FF, @Color255);
end;

function FindColor65535Index(Color: TRColor): Integer;
begin
  Result := FindColorIndex(Color, $FFFF, @Color64K);
end;

function AggColor(const Value: TRColor): TAggColorRgba8;
begin
  Result.R := TRColorEntry(Value).R;
  Result.G := TRColorEntry(Value).G;
  Result.B := TRColorEntry(Value).B;
  Result.A := TRColorEntry(Value).A;
end;

function AggColor(const R, G, B: TGeoFloat; const A: TGeoFloat = 1.0): TAggColorRgba8;
begin
  Result := AggColor(RColorF(R, G, B, A));
end;

function AggColor(const Value: TAggColorRgba8): TRColor;
begin
  TRColorEntry(Result).R := Value.R;
  TRColorEntry(Result).G := Value.G;
  TRColorEntry(Result).B := Value.B;
  TRColorEntry(Result).A := Value.A;
end;

function ComputeSize(const MAX_Width, MAX_Height: Integer; var width, height: Integer): TGeoFloat;
var
  FW, FH: TGeoFloat;
begin
  FW := MAX_Width / width;
  FH := MAX_Height / height;

  if FW < FH then
      Result := FW
  else
      Result := FH;

  width := Trunc(width * Result);
  height := Trunc(height * Result);
end;

function Compute_Diff_Area(sour, dest: TMRaster; var Box: TRect): Boolean;
var
  X, Y, K: Integer;
begin
  Result := False;
  if (sour.width <> dest.width) or (sour.height <> dest.height) then
      Exit;
  sour.ReadyBits;
  dest.ReadyBits;
  Y := 0;
  X := 0;
  while Y < sour.height do
    begin
      while X < sour.width do
        begin
          K := X + Y * sour.width;
          if sour.FBits^[K] <> dest.FBits^[K] then
            begin
              if not Result then
                begin
                  Box.Left := X;
                  Box.Right := X;
                  Box.Top := Y;
                  Box.Bottom := Y;
                  Result := True;
                end
              else
                begin
                  if X < Box.Left then
                      Box.Left := X
                  else if X > Box.Right then
                      Box.Right := X;
                  if Y < Box.Top then
                      Box.Top := Y
                  else if Y > Box.Bottom then
                      Box.Bottom := Y;
                end;
            end;
          inc(X, 8);
        end;
      inc(Y, 8);
      X := 0;
    end;
  if Result then
    begin
      Box.Left := ClampInt(Box.Left - 8, 0, sour.width - 1);
      Box.Top := ClampInt(Box.Top - 8, 0, sour.height - 1);
      Box.Right := ClampInt(Box.Right + 8, 0, sour.width - 1);
      Box.Bottom := ClampInt(Box.Bottom + 8, 0, sour.height - 1);
    end;
end;

procedure Build_NULL_Diff_Data(dest: TMRaster; Output: TMS64);
var
  head: TDiff_Area_Head;
begin
  head.full := False;
  head.W := dest.width;
  head.H := dest.height;
  head.X1 := 0;
  head.Y1 := 0;
  head.X2 := 0;
  head.Y2 := 0;
  Output.Size := SizeOf(TDiff_Area_Head);
  Output.Position := 0;
  Output.WritePtr(@head, SizeOf(TDiff_Area_Head));
end;

function Build_Diff_Data(sour, dest: TMRaster; Output: TMS64): Boolean;
var
  R: TRect;
  head: TDiff_Area_Head;
  X, Y: Integer;
  p: PBGR;
begin
  if sour.IsEmpty or (sour.width <> dest.width) or (sour.height <> dest.height) then
    begin
      head.full := True;
      head.W := dest.width;
      head.H := dest.height;
      head.X1 := 0;
      head.Y1 := 0;
      head.X2 := dest.width;
      head.Y2 := dest.height;
      Output.Size := SizeOf(TDiff_Area_Head) + head.W * head.H * SizeOf(TBGR);
      Output.Position := 0;
      Output.WritePtr(@head, SizeOf(TDiff_Area_Head));
      p := Output.PosAsPtr;
      dest.ReadyBits;
      for Y := 0 to head.H - 1 do
        for X := 0 to head.W - 1 do
          begin
            p^ := PRColorEntry(@dest.FBits^[X + Y * head.W])^.BGR;
            inc(p);
          end;
      Result := True;
    end
  else if Compute_Diff_Area(sour, dest, R) then
    begin
      head.full := False;
      head.W := dest.width;
      head.H := dest.height;
      head.X1 := R.Left;
      head.Y1 := R.Top;
      head.X2 := R.Right;
      head.Y2 := R.Bottom;
      Output.Size := SizeOf(TDiff_Area_Head) + (head.X2 - head.X1 + 1) * (head.Y2 - head.Y1 + 1) * SizeOf(TBGR);
      Output.Position := 0;
      Output.WritePtr(@head, SizeOf(TDiff_Area_Head));
      p := Output.PosAsPtr;
      for Y := head.Y1 to head.Y2 do
        for X := head.X1 to head.X2 do
          begin
            p^ := PRColorEntry(@dest.FBits^[X + Y * head.W])^.BGR;
            inc(p);
          end;
      Result := True;
    end
  else
    begin
      Build_NULL_Diff_Data(dest, Output);
      Result := False;
    end;
end;

procedure Extract_Diff_Data(sour: TMS64; dest: TMRaster);
var
  head: TDiff_Area_Head;
  X, Y: Integer;
  p: PBGR;
begin
  sour.Position := 0;
  sour.ReadPtr(@head, SizeOf(TDiff_Area_Head));
  dest.SetSize(head.W, head.H);
  p := sour.PosAsPtr;
  if head.full then
    begin
      // full diff
      for Y := 0 to head.H - 1 do
        for X := 0 to head.W - 1 do
          begin
            with PRColorEntry(@dest.FBits^[X + Y * head.W])^ do
              begin
                BGR := p^;
                BGR_Alpha := $FF;
              end;
            inc(p);
          end;
    end
  else if (head.X2 > 0) and (head.Y2 > 0) then
    begin
      // area diff
      for Y := head.Y1 to head.Y2 do
        for X := head.X1 to head.X2 do
          begin
            with PRColorEntry(@dest.FBits^[X + Y * head.W])^ do
              begin
                BGR := p^;
                BGR_Alpha := $FF;
              end;
            inc(p);
          end;
    end
  else
    begin
      // no diff
    end;
end;

procedure FastBlur(Source, dest: TMRaster; radius: Double; const Bounds: TRect);
type
  TSumRecord = record
    B, G, R, A, Sum: Integer;
  end;
var
  LL, RR, TT, BB, xx, yy, i, j, X, Y, RadiusI, Passes: Integer;
  RecLeft, RecTop, RecRight, RecBottom: Integer;
  ImagePixel: PRColorEntry;
  SumRec: TSumRecord;
  ImgPixel: PRColorEntry;
  pixels: array of TRColorEntry;
begin
  if dest <> Source then
      dest.Assign(Source);

  if radius < 1 then
      Exit
  else if radius > 256 then
      radius := 256;

  RadiusI := Round(radius / Sqrt(-2 * ln(1 / $FF)));
  if RadiusI < 2 then
    begin
      Passes := Round(radius);
      RadiusI := 1;
    end
  else
      Passes := 3;

  RecLeft := Max(Bounds.Left, 0);
  RecTop := Max(Bounds.Top, 0);
  RecRight := Min(Bounds.Right, dest.width - 1);
  RecBottom := Min(Bounds.Bottom, dest.height - 1);

  SetLength(pixels, Max(dest.width, dest.height) + 1);

  // pre-multiply alphas ...
  for Y := RecTop to RecBottom do
    begin
      ImgPixel := PRColorEntry(dest.ScanLine[Y]);
      inc(ImgPixel, RecLeft);
      for X := RecLeft to RecRight do
        with ImgPixel^ do
          begin
            R := DivTable[R, A];
            G := DivTable[G, A];
            B := DivTable[B, A];
            inc(ImgPixel);
          end;
    end;

  for i := 1 to Passes do
    begin
      // horizontal pass...
      for Y := RecTop to RecBottom do
        begin
          ImagePixel := PRColorEntry(@dest.ScanLine[Y]^[RecLeft]);
          // fill the Pixels buffer with a copy of the row's pixels ...
          CopyRColor(ImagePixel^, pixels[RecLeft], RecRight - RecLeft + 1);

          SumRec.A := 0;
          SumRec.R := 0;
          SumRec.G := 0;
          SumRec.B := 0;
          SumRec.Sum := 0;

          LL := RecLeft;
          RR := RecLeft + RadiusI;
          if RR > RecRight then
              RR := RecRight;
          // update first in row ...
          for xx := LL to RR do
            with pixels[xx] do
              begin
                inc(SumRec.A, A);
                inc(SumRec.R, R);
                inc(SumRec.G, G);
                inc(SumRec.B, B);
                inc(SumRec.Sum);
              end;
          with ImagePixel^ do
            begin
              A := SumRec.A div SumRec.Sum;
              R := SumRec.R div SumRec.Sum;
              G := SumRec.G div SumRec.Sum;
              B := SumRec.B div SumRec.Sum;
            end;
          // update the remaining pixels in the row ...
          for X := RecLeft + 1 to RecRight do
            begin
              inc(ImagePixel);
              LL := X - RadiusI - 1;
              RR := X + RadiusI;
              if LL >= RecLeft then
                with pixels[LL] do
                  begin
                    dec(SumRec.A, A);
                    dec(SumRec.R, R);
                    dec(SumRec.G, G);
                    dec(SumRec.B, B);
                    dec(SumRec.Sum);
                  end;
              if RR <= RecRight then
                with pixels[RR] do
                  begin
                    inc(SumRec.A, A);
                    inc(SumRec.R, R);
                    inc(SumRec.G, G);
                    inc(SumRec.B, B);
                    inc(SumRec.Sum);
                  end;
              with ImagePixel^ do
                begin
                  A := SumRec.A div SumRec.Sum;
                  R := SumRec.R div SumRec.Sum;
                  G := SumRec.G div SumRec.Sum;
                  B := SumRec.B div SumRec.Sum;
                end;
            end;
        end;

      // vertical pass...
      for X := RecLeft to RecRight do
        begin
          ImagePixel := PRColorEntry(@dest.ScanLine[RecTop]^[X]);
          for j := RecTop to RecBottom do
            begin
              pixels[j] := ImagePixel^;
              inc(ImagePixel, dest.width);
            end;
          ImagePixel := PRColorEntry(@dest.ScanLine[RecTop]^[X]);

          TT := RecTop;
          BB := RecTop + RadiusI;
          if BB > RecBottom then
              BB := RecBottom;
          SumRec.A := 0;
          SumRec.R := 0;
          SumRec.G := 0;
          SumRec.B := 0;
          SumRec.Sum := 0;
          // update first in col ...
          for yy := TT to BB do
            with pixels[yy] do
              begin
                inc(SumRec.A, A);
                inc(SumRec.R, R);
                inc(SumRec.G, G);
                inc(SumRec.B, B);
                inc(SumRec.Sum);
              end;
          with ImagePixel^ do
            begin
              A := SumRec.A div SumRec.Sum;
              R := SumRec.R div SumRec.Sum;
              G := SumRec.G div SumRec.Sum;
              B := SumRec.B div SumRec.Sum;
            end;
          // update remainder in col ...
          for Y := RecTop + 1 to RecBottom do
            begin
              inc(ImagePixel, dest.width);
              TT := Y - RadiusI - 1;
              BB := Y + RadiusI;

              if TT >= RecTop then
                with pixels[TT] do
                  begin
                    dec(SumRec.A, A);
                    dec(SumRec.R, R);
                    dec(SumRec.G, G);
                    dec(SumRec.B, B);
                    dec(SumRec.Sum);
                  end;
              if BB <= RecBottom then
                with pixels[BB] do
                  begin
                    inc(SumRec.A, A);
                    inc(SumRec.R, R);
                    inc(SumRec.G, G);
                    inc(SumRec.B, B);
                    inc(SumRec.Sum);
                  end;
              with ImagePixel^ do
                begin
                  A := SumRec.A div SumRec.Sum;
                  R := SumRec.R div SumRec.Sum;
                  G := SumRec.G div SumRec.Sum;
                  B := SumRec.B div SumRec.Sum;
                end;
            end;
        end;
    end;

  // extract alphas ...
  for Y := RecTop to RecBottom do
    begin
      ImgPixel := PRColorEntry(@dest.ScanLine[Y]^[RecLeft]);
      for X := RecLeft to RecRight do
        begin
          ImgPixel^.R := RcTable[ImgPixel^.A, ImgPixel^.R];
          ImgPixel^.G := RcTable[ImgPixel^.A, ImgPixel^.G];
          ImgPixel^.B := RcTable[ImgPixel^.A, ImgPixel^.B];
          inc(ImgPixel);
        end;
    end;
end;

procedure FastBlur(Source: TMRaster; radius: Double; const Bounds: TRect);
begin
  FastBlur(Source, Source, radius, Bounds);
end;

procedure GaussianBlur(Source, dest: TMRaster; radius: Double; const Bounds: TRect);
const
  ChannelSize = 256;
  ChannelSizeMin1 = ChannelSize - 1;
type
  TSumRecInt64 = record
    B, G, R, A: Int64;
    Sum: Integer;
  end;
var
  Q, i, j, X, Y, ImageWidth, RowOffset, RadiusI: Integer;
  RecLeft, RecTop, RecRight, RecBottom: Integer;
  ImagePixels: PRColorEntryArray;
  RadiusSq, RadiusRevSq, KernelSize: Integer;
  SumRec: TSumRecInt64;
  PreMulArray: array of TRColorEntry;
  SumArray: array of TSumRecInt64;
  GaussLUT: array of array of Cardinal;
  SourPixel, DestPixel: PRColorEntry;
begin
  Source.ReadyBits();
  dest.ReadyBits();

  RadiusI := Round(radius);
  if RadiusI < 1 then
    begin
      if Source <> dest then
          dest.Assign(Source);
      Exit;
    end
  else if RadiusI > 128 then
      RadiusI := 128; // nb: performance degrades exponentially with >> Radius

  // initialize the look-up-table ...
  KernelSize := RadiusI * 2 + 1;
  SetLength(GaussLUT, KernelSize);
  for i := 0 to KernelSize - 1 do
      SetLength(GaussLUT[i], ChannelSize);
  for i := 1 to RadiusI do
    begin
      RadiusRevSq := Round((radius + 1 - i) * (radius + 1 - i));
      for j := 0 to ChannelSizeMin1 do
        begin
          GaussLUT[RadiusI - i][j] := RadiusRevSq * j;
          GaussLUT[RadiusI + i][j] := GaussLUT[RadiusI - i][j];
        end;
    end;
  RadiusSq := Round((radius + 1) * (radius + 1));
  for j := 0 to ChannelSizeMin1 do
      GaussLUT[RadiusI][j] := RadiusSq * j;

  ImageWidth := Source.width;
  SetLength(SumArray, ImageWidth * Source.height);

  ImagePixels := PRColorEntryArray(Source.FBits);
  RecLeft := Max(Bounds.Left, 0);
  RecTop := Max(Bounds.Top, 0);
  RecRight := Min(Bounds.Right, ImageWidth - 1);
  RecBottom := Min(Bounds.Bottom, Source.height - 1);

  RowOffset := RecTop * ImageWidth;
  SetLength(PreMulArray, Source.width);
  for Y := RecTop to RecBottom do
    begin
      // initialize PreMulArray for the row ...
      Q := (Y * ImageWidth) + RecLeft;
      for X := RecLeft to RecRight do
        with ImagePixels^[Q] do
          begin
            PreMulArray[X].A := A;
            PreMulArray[X].R := DivTable[R, A];
            PreMulArray[X].G := DivTable[G, A];
            PreMulArray[X].B := DivTable[B, A];
            inc(Q);
          end;

      for X := RecLeft to RecRight do
        begin
          SumRec.A := 0;
          SumRec.R := 0;
          SumRec.G := 0;
          SumRec.B := 0;
          SumRec.Sum := 0;

          i := Max(X - RadiusI, RecLeft);
          Q := i - (X - RadiusI);
          for i := i to Min(X + RadiusI, RecRight) do
            with PreMulArray[i] do
              begin
                inc(SumRec.A, GaussLUT[Q][A]);
                inc(SumRec.R, GaussLUT[Q][R]);
                inc(SumRec.G, GaussLUT[Q][G]);
                inc(SumRec.B, GaussLUT[Q][B]);
                inc(SumRec.Sum, GaussLUT[Q][1]);
                inc(Q);
              end;
          Q := RowOffset + X;
          SumArray[Q].A := SumRec.A div SumRec.Sum;
          SumArray[Q].R := SumRec.R div SumRec.Sum;
          SumArray[Q].G := SumRec.G div SumRec.Sum;
          SumArray[Q].B := SumRec.B div SumRec.Sum;
        end;
      inc(RowOffset, ImageWidth);
    end;

  if Source <> dest then
      dest.SetSize(Source.width, Source.height);

  RowOffset := RecTop * ImageWidth;
  for Y := RecTop to RecBottom do
    begin
      for X := RecLeft to RecRight do
        begin
          SumRec.A := 0;
          SumRec.R := 0;
          SumRec.G := 0;
          SumRec.B := 0;
          SumRec.Sum := 0;

          i := Max(Y - RadiusI, RecTop);
          Q := i - (Y - RadiusI);
          for i := i to Min(Y + RadiusI, RecBottom) do
            with SumArray[X + i * ImageWidth] do
              begin
                inc(SumRec.A, GaussLUT[Q][A]);
                inc(SumRec.R, GaussLUT[Q][R]);
                inc(SumRec.G, GaussLUT[Q][G]);
                inc(SumRec.B, GaussLUT[Q][B]);
                inc(SumRec.Sum, GaussLUT[Q][1]);
                inc(Q);
              end;

          SourPixel := @ImagePixels^[RowOffset + X];

          if Source <> dest then
              DestPixel := @PRColorEntryArray(dest.FBits)^[RowOffset + X]
          else
              DestPixel := SourPixel;

          DestPixel^.A := (SumRec.A div SumRec.Sum);
          DestPixel^.R := RcTable[DestPixel^.A, (SumRec.R div SumRec.Sum)];
          DestPixel^.G := RcTable[DestPixel^.A, (SumRec.G div SumRec.Sum)];
          DestPixel^.B := RcTable[DestPixel^.A, (SumRec.B div SumRec.Sum)];
        end;
      inc(RowOffset, ImageWidth);
    end;
end;

procedure GaussianBlur(Source: TMRaster; radius: Double; const Bounds: TRect);
begin
  GaussianBlur(Source, Source, radius, Bounds);
end;

procedure GrayscaleBlur(Source, dest: TMRaster; radius: Double; const Bounds: TRect);
const
  ChannelSize = 256; // ie 1 byte for each of A,R,G & B in TRColor
  ChannelSizeMin1 = ChannelSize - 1;
type
  TSumRecInt64 = record
    R, A: Int64;
    Sum: Integer;
  end;
var
  Q, i, j, X, Y, ImageWidth, RowOffset, RadiusI: Integer;
  RecLeft, RecTop, RecRight, RecBottom: Integer;
  ImagePixels: PRColorEntryArray;
  RadiusSq, RadiusRevSq, KernelSize: Integer;
  SumRec: TSumRecInt64;
  PreMulArray: array of TRColorEntry;
  SumArray: array of TSumRecInt64;
  GaussLUT: array of array of Cardinal;
  SourPixel, DestPixel: PRColorEntry;
begin
  Source.ReadyBits();
  dest.ReadyBits();

  RadiusI := Round(radius);
  if RadiusI < 1 then
    begin
      if Source <> dest then
          dest.Assign(Source);

      dest.Grayscale;
      Exit;
    end
  else if RadiusI > 128 then
      RadiusI := 128; // nb: performance degrades exponentially with >> Radius

  // initialize the look-up-table ...
  KernelSize := RadiusI * 2 + 1;
  SetLength(GaussLUT, KernelSize);
  for i := 0 to KernelSize - 1 do
      SetLength(GaussLUT[i], ChannelSize);
  for i := 1 to RadiusI do
    begin
      RadiusRevSq := Round((radius + 1 - i) * (radius + 1 - i));
      for j := 0 to ChannelSizeMin1 do
        begin
          GaussLUT[RadiusI - i][j] := RadiusRevSq * j;
          GaussLUT[RadiusI + i][j] := GaussLUT[RadiusI - i][j];
        end;
    end;
  RadiusSq := Round((radius + 1) * (radius + 1));
  for j := 0 to ChannelSizeMin1 do
      GaussLUT[RadiusI][j] := RadiusSq * j;

  ImageWidth := Source.width;
  SetLength(SumArray, ImageWidth * Source.height);

  ImagePixels := PRColorEntryArray(Source.FBits);
  RecLeft := Max(Bounds.Left, 0);
  RecTop := Max(Bounds.Top, 0);
  RecRight := Min(Bounds.Right, ImageWidth - 1);
  RecBottom := Min(Bounds.Bottom, Source.height - 1);

  RowOffset := RecTop * ImageWidth;
  SetLength(PreMulArray, Source.width);
  for Y := RecTop to RecBottom do
    begin
      // initialize PreMulArray for the row ...
      Q := (Y * ImageWidth) + RecLeft;
      for X := RecLeft to RecRight do
        with ImagePixels^[Q] do
          begin
            PreMulArray[X].A := A;
            PreMulArray[X].R := DivTable[RColor2Gray(BGRA), A];
            inc(Q);
          end;

      for X := RecLeft to RecRight do
        begin
          SumRec.A := 0;
          SumRec.R := 0;
          SumRec.Sum := 0;

          i := Max(X - RadiusI, RecLeft);
          Q := i - (X - RadiusI);
          for i := i to Min(X + RadiusI, RecRight) do
            with PreMulArray[i] do
              begin
                inc(SumRec.A, GaussLUT[Q][A]);
                inc(SumRec.R, GaussLUT[Q][R]);
                inc(SumRec.Sum, GaussLUT[Q][1]);
                inc(Q);
              end;
          Q := RowOffset + X;
          SumArray[Q].A := SumRec.A div SumRec.Sum;
          SumArray[Q].R := SumRec.R div SumRec.Sum;
        end;
      inc(RowOffset, ImageWidth);
    end;

  if Source <> dest then
      dest.SetSize(Source.width, Source.height);

  RowOffset := RecTop * ImageWidth;
  for Y := RecTop to RecBottom do
    begin
      for X := RecLeft to RecRight do
        begin
          SumRec.A := 0;
          SumRec.R := 0;
          SumRec.Sum := 0;

          i := Max(Y - RadiusI, RecTop);
          Q := i - (Y - RadiusI);
          for i := i to Min(Y + RadiusI, RecBottom) do
            with SumArray[X + i * ImageWidth] do
              begin
                inc(SumRec.A, GaussLUT[Q][A]);
                inc(SumRec.R, GaussLUT[Q][R]);
                inc(SumRec.Sum, GaussLUT[Q][1]);
                inc(Q);
              end;

          SourPixel := @ImagePixels^[RowOffset + X];

          if Source <> dest then
              DestPixel := @PRColorEntryArray(dest.FBits)^[RowOffset + X]
          else
              DestPixel := SourPixel;

          DestPixel^.A := (SumRec.A div SumRec.Sum);
          DestPixel^.R := RcTable[DestPixel^.A, (SumRec.R div SumRec.Sum)];
          DestPixel^.G := DestPixel^.R;
          DestPixel^.B := DestPixel^.G;
        end;
      inc(RowOffset, ImageWidth);
    end;
end;

procedure GrayscaleBlur(Source: TMRaster; radius: Double; const Bounds: TRect);
begin
  GrayscaleBlur(Source, Source, radius, Bounds);
end;

procedure Antialias32(const DestMR: TMRaster; AXOrigin, AYOrigin, AXFinal, AYFinal: Integer);
var
  LMemo, X, Y: Integer;
  A, R, G, B: Cardinal;
  A0, A1Prev, A1Next, a2: Cardinal;
  r0, R1Prev, R1Next, r2: Cardinal;
  G0, G1Prev, G1Next, g2: Cardinal;
  b0, B1Prev, B1Next, b2: Cardinal;
  P0, p1, p2: PRColorArray;
begin
  if AXFinal < AXOrigin then
    begin
      LMemo := AXOrigin;
      AXOrigin := AXFinal;
      AXFinal := LMemo;
    end;

  if AYFinal < AYOrigin then
    begin
      LMemo := AYOrigin;
      AYOrigin := AYFinal;
      AYFinal := LMemo;
    end;

  AXOrigin := Max(1, AXOrigin);
  AYOrigin := Max(1, AYOrigin);
  AXFinal := Min(DestMR.width - 2, AXFinal);
  AYFinal := Min(DestMR.height - 2, AYFinal);

  for Y := AYOrigin to AYFinal do
    begin
      P0 := DestMR.ScanLine[Y - 1];
      p1 := DestMR.ScanLine[Y];
      p2 := DestMR.ScanLine[Y + 1];

      for X := AXOrigin to AXFinal do
        begin
          // alpha component
          A0 := P0^[X] shr 24 and $FF;
          A1Prev := p1^[X - 1] shr 24 and $FF;
          A1Next := p1^[X + 1] shr 24 and $FF;
          a2 := p2^[X] shr 24 and $FF;

          // red component
          r0 := P0^[X] shr 16 and $FF;
          R1Prev := p1^[X - 1] shr 16 and $FF;
          R1Next := p1^[X + 1] shr 16 and $FF;
          r2 := p2^[X] shr 16 and $FF;

          // green component
          G0 := P0^[X] shr 8 and $FF;
          G1Prev := p1^[X - 1] shr 8 and $FF;
          G1Next := p1^[X + 1] shr 8 and $FF;
          g2 := p2^[X] shr 8 and $FF;

          // blue component
          b0 := P0^[X] and $FF;
          B1Prev := p1^[X - 1] and $FF;
          B1Next := p1^[X + 1] and $FF;
          b2 := p2^[X] and $FF;

          // composition
          A := (A0 + a2 + A1Prev + A1Next) shr 2;
          R := (r0 + r2 + R1Prev + R1Next) shr 2;
          G := (G0 + g2 + G1Prev + G1Next) shr 2;
          B := (b0 + b2 + B1Prev + B1Next) shr 2;

          p1^[X] := (A shl 24) or (R shl 16) or (G shl 8) or B;
        end;
    end;
end;

procedure Antialias32(const DestMR: TMRaster; const Amount_: Integer);
var
  i: Integer;
begin
  if Amount_ >= 1 then
    for i := 1 to Amount_ do
        Antialias32(DestMR, 0, 0, DestMR.width, DestMR.height);
end;

procedure Antialias32(const DestMR: TMRaster);
begin
  Antialias32(DestMR, 0, 0, DestMR.width, DestMR.height);
end;

procedure HistogramEqualize(const mr: TMRaster);
var
  LHistogram: array [0 .. $FF] of Cardinal;
  LMap: array [0 .. $FF] of Byte;
  i: Integer;
  LPixelCount: Integer;
  R, G, B: Byte;
  LSum: Cardinal;
  p: PRColor;
begin
  if (not Assigned(mr)) or (mr.width <= 0) or (mr.height <= 0) then
      Exit;
  for i := 0 to $FF do
      LHistogram[i] := 0;

  LPixelCount := mr.width * mr.height;

  // calculating histogram
  mr.ReadyBits();
  p := @mr.FBits^[0];

  for i := 1 to LPixelCount do
    begin
      R := p^ shr 16 and $FF;
      G := p^ shr 8 and $FF;
      B := p^ and $FF;

      LHistogram[R] := LHistogram[R] + 1;
      LHistogram[G] := LHistogram[G] + 1;
      LHistogram[B] := LHistogram[B] + 1;

      inc(p);
    end;

  // calculating the map
  LSum := 0;

  for i := 0 to $FF do
    begin
      LSum := LSum + LHistogram[i];
      LMap[i] := Round(LSum / (mr.width * mr.height * 3) * $FF);
    end;

  // doing map
  mr.ReadyBits();
  p := @mr.FBits^[0];

  for i := 1 to LPixelCount do
    begin
      R := p^ shr 16 and $FF;
      G := p^ shr 8 and $FF;
      B := p^ and $FF;

      R := LMap[R];
      G := LMap[G];
      B := LMap[B];

      p^ := (p^ and $FF000000) or (R shl 16) or (G shl 8) or B;

      inc(p);
    end;
end;

procedure HistogramEqualize(const mr1, mr2: TMRaster);
var
  LHistogram1: array [0 .. $FF] of Cardinal;
  LHistogram2: array [0 .. $FF] of Cardinal;
  LMap1: array [0 .. $FF] of Byte;
  LMap2: array [0 .. $FF] of Byte;
  i: Integer;
  LPixelCount: Integer;
  R, G, B: Byte;
  LSum1, LSum2: Cardinal;
  p: PRColor;
begin
  if (not Assigned(mr1)) or
    (mr1.width <= 0) or
    (mr1.height <= 0) then
    begin
      Exit;
    end;

  // calculating histogram
  for i := 0 to $FF do
    begin
      LHistogram1[i] := 0;
      LHistogram1[i] := 0;
      LHistogram1[i] := 0;

      LHistogram2[i] := 0;
      LHistogram2[i] := 0;
      LHistogram2[i] := 0;
    end;

  mr1.ReadyBits();
  p := @mr1.FBits^[0];
  LPixelCount := mr1.width * mr1.height;

  for i := 1 to LPixelCount do
    begin
      R := p^ shr 16 and $FF;
      G := p^ shr 8 and $FF;
      B := p^ and $FF;
      LHistogram1[R] := LHistogram1[R] + 1;
      LHistogram1[G] := LHistogram1[G] + 1;
      LHistogram1[B] := LHistogram1[B] + 1;
      inc(p);
    end;

  mr2.ReadyBits();
  p := @mr2.FBits^[0];
  LPixelCount := mr2.width * mr2.height;

  for i := 1 to LPixelCount do
    begin
      R := p^ shr 16 and $FF;
      G := p^ shr 8 and $FF;
      B := p^ and $FF;
      LHistogram2[R] := LHistogram2[R] + 1;
      LHistogram2[G] := LHistogram2[G] + 1;
      LHistogram2[B] := LHistogram2[B] + 1;
      inc(p);
    end;

  // calculating the map
  LSum1 := 0;
  LSum2 := 0;
  for i := 0 to $FF do
    begin
      LSum1 := LSum1 + LHistogram1[i];
      LMap1[i] := Round(LSum1 / (mr1.width * mr1.height * 3) * $FF);
      LSum2 := LSum2 + LHistogram1[i];
      LMap2[i] := Round(LSum2 / (mr2.width * mr2.height * 3) * $FF);
    end;

  // doing map
  mr1.ReadyBits();
  p := @mr1.FBits^[0];
  LPixelCount := mr1.width * mr1.height;
  for i := 1 to LPixelCount do
    begin
      R := p^ shr 16 and $FF;
      G := p^ shr 8 and $FF;
      B := p^ and $FF;
      R := umlMin(LMap1[R], LMap2[R]);
      G := umlMin(LMap1[G], LMap2[G]);
      B := umlMin(LMap1[B], LMap2[B]);
      p^ := (p^ and $FF000000) or (R shl 16) or (G shl 8) or B;
      inc(p);
    end;

  mr2.ReadyBits();
  p := @mr2.FBits^[0];
  LPixelCount := mr2.width * mr2.height;
  for i := 1 to LPixelCount do
    begin
      R := p^ shr 16 and $FF;
      G := p^ shr 8 and $FF;
      B := p^ and $FF;
      R := umlMin(LMap1[R], LMap2[R]);
      G := umlMin(LMap1[G], LMap2[G]);
      B := umlMin(LMap1[B], LMap2[B]);
      p^ := (p^ and $FF000000) or (R shl 16) or (G shl 8) or B;
      inc(p);
    end;
end;

procedure RemoveRedEyes(const mr: TMRaster);
var
  X, Y: Integer;
  W, H: Integer;
  pixptr: PRColorEntry;
  nrv, bluf, redq: TGeoFloat;
  powr, powb, powg: TGeoFloat;
begin
  W := mr.width;
  H := mr.height;

  for Y := 0 to (H - 1) do
    begin
      for X := 0 to (W - 1) do
        begin
          pixptr := PRColorEntry(mr.PixelPtr[X, Y]);
          nrv := pixptr^.G + pixptr^.B;

          if nrv < 1 then
              nrv := 1;

          if pixptr^.G > 1 then
              bluf := pixptr^.B / pixptr^.G
          else
              bluf := pixptr^.B;

          bluf := Max(0.5, Min(1.5, Sqrt(bluf)));
          redq := (pixptr^.R / nrv) * bluf;

          if redq > 0.7 then
            begin
              powr := 1.775 - (redq * 0.75 + 0.25);

              if powr < 0 then
                  powr := 0;

              powr := powr * powr;
              powb := 1 - (1 - powr) / 2;
              powg := 1 - (1 - powr) / 4;

              pixptr^.R := Round(powr * pixptr^.R);
              pixptr^.B := Round(powb * pixptr^.B);
              pixptr^.G := Round(powg * pixptr^.G);
            end;
        end;
    end;
end;

procedure Sepia32(const mr: TMRaster; const Depth: Byte);
var
  LDepth2, i: Integer;
  LPixel: PRColorEntry;
begin
  mr.ReadyBits();
  LDepth2 := Depth * 2;
  LPixel := @mr.FBits^[0];

  for i := 0 to (mr.width * mr.height - 1) do
    begin
      // blue component = gray scaled color
      LPixel^.B := (LPixel^.R + LPixel^.G + LPixel^.B) div 3;

      // set red component of sepia color
      LPixel^.R := Byte(LPixel^.B + LDepth2);

      if LPixel^.R < LDepth2 then
          LPixel^.R := $FF;

      // set green component of sepia color
      LPixel^.G := Byte(LPixel^.B + Depth);

      if LPixel^.G < Depth then
          LPixel^.G := $FF;

      inc(LPixel);
    end;
end;

procedure Sharpen(const DestMR: TMRaster; const SharpenMore: Boolean);
const
  MASK_MATRIX: array [0 .. 24] of Integer =
    (1, 1, 1, 1, 1,
    1, 0, 0, 0, 1,
    1, 0, 0, 0, 1,
    1, 0, 0, 0, 1,
    1, 1, 1, 1, 1);

  SHARPEN_MATRIX_1: array [0 .. 9] of Integer = (-1, -2, -1, -2, 28, -2, -1, -2, -1, 16);
  SHARPEN_MATRIX_2: array [0 .. 9] of Integer = (-2, -1, -2, -1, 28, -1, -2, -1, -2, 16);
  SHARPEN_MORE_MATRIX: array [0 .. 9] of Integer = (0, -1, 0, -1, 6, -1, 0, -1, 0, 2);

var
  LMRCopy: TMRaster;
  LSharpenTime: Integer;
  LLastMatrixNumber: Integer;
  i, X, Y, ix, iy, dx: Integer;
  LDiagonal: Integer;
  LDiagonalX: Integer;
  LDiagonalY: Integer;
  AA, RR, GG, BB: Integer;
  A, R, G, B: Byte;
  LMatrix: array [0 .. 24] of Integer;
  LOriginalRow: array of PRColorArray;
  LDestRow: array of PRColorArray;

  procedure LoadSharpenMatrix(AMatrix: array of Integer);
  var
    i, j: Integer;
  begin
    for j := 0 to 24 do
      begin
        LMatrix[j] := 0;
      end;

    i := 0;

    for j := 6 to 8 do
      begin
        LMatrix[j] := AMatrix[i];
        inc(i);
      end;

    for j := 11 to 13 do
      begin
        LMatrix[j] := AMatrix[i];
        inc(i);
      end;

    for j := 16 to 18 do
      begin
        LMatrix[j] := AMatrix[i];
        inc(i);
      end;

    LLastMatrixNumber := AMatrix[9];
  end;

begin
  LSharpenTime := 0;

  if SharpenMore then
      LoadSharpenMatrix(SHARPEN_MORE_MATRIX)
  else
    begin
      inc(LSharpenTime);

      if (LSharpenTime mod 2) = 0 then
        begin
          LoadSharpenMatrix(SHARPEN_MATRIX_1);
        end
      else
        begin
          LoadSharpenMatrix(SHARPEN_MATRIX_2);
        end;
    end;

  { scanlines arrays 3 octets (24 Bits) optimization bitmaps Maximum 2048
    lines get the access port of the dest and the original bitmap }
  SetLength(LOriginalRow, DestMR.height);
  SetLength(LDestRow, DestMR.height);

  LMRCopy := TMRaster.Create;
  try
    LMRCopy.Assign(DestMR);

    for i := 0 to (DestMR.height - 1) do
      begin
        LOriginalRow[i] := LMRCopy.ScanLine[i];
        LDestRow[i] := DestMR.ScanLine[i];
      end;

    if LLastMatrixNumber = 0 then
        LLastMatrixNumber := 1;

    dx := 0;
    for i := 0 to 24 do
      if (LMatrix[i] and MASK_MATRIX[i]) <> 0 then
          inc(dx);

    if dx = 0 then
        LDiagonal := 1
    else
        LDiagonal := 2;

    for Y := 0 to (DestMR.height - 1) do
      begin
        for X := 0 to (DestMR.width - 1) do
          begin
            AA := 0;
            RR := 0;
            GG := 0;
            BB := 0;

            for LDiagonalY := -LDiagonal to LDiagonal do
              begin
                for LDiagonalX := -LDiagonal to LDiagonal do
                  begin
                    iy := Y + LDiagonalY;
                    ix := X + LDiagonalX;

                    { The original routines in the following checking code was
                      if  (iy >= 1) ...
                      and (ix >= 1) ... }
                    if (iy >= 0) and
                      (ix >= 0) and
                      (iy <= (DestMR.height - 1)) and
                      (ix <= (DestMR.width - 1)) then
                      begin
                        A := LOriginalRow[iy]^[ix] shr 24 and $FF;
                        R := LOriginalRow[iy]^[ix] shr 16 and $FF;
                        G := LOriginalRow[iy]^[ix] shr 8 and $FF;
                        B := LOriginalRow[iy]^[ix] and $FF;
                      end
                    else
                      begin
                        A := LOriginalRow[Y]^[X] shr 24 and $FF;
                        R := LOriginalRow[Y]^[X] shr 16 and $FF;
                        G := LOriginalRow[Y]^[X] shr 8 and $FF;
                        B := LOriginalRow[Y]^[X] and $FF;
                      end;

                    i := 12 + LDiagonalY * 5 + LDiagonalX;
                    AA := AA + A * LMatrix[i];
                    RR := RR + R * LMatrix[i];
                    GG := GG + G * LMatrix[i];
                    BB := BB + B * LMatrix[i];
                  end;
              end;

            AA := AA div LLastMatrixNumber;
            RR := RR div LLastMatrixNumber;
            GG := GG div LLastMatrixNumber;
            BB := BB div LLastMatrixNumber;

            A := ClampInt(AA, 0, $FF);
            R := ClampInt(RR, 0, $FF);
            G := ClampInt(GG, 0, $FF);
            B := ClampInt(BB, 0, $FF);

            LDestRow[Y]^[X] := (A shl 24) or (R shl 16) or (G shl 8) or B;
          end;
      end;
  finally
    DisposeObject(LMRCopy);
    SetLength(LDestRow, 0);
    SetLength(LOriginalRow, 0);
  end;
end;

{$IFDEF RangeCheck}{$R-}{$ENDIF}
{$IFDEF OverflowCheck}{$Q-}{$ENDIF}


procedure AddColorNoise32(const Source: TMRaster; const Amount_: Integer);
var
  i, LAmount: Integer;
  RR, GG, BB, A, R, G, B: Cardinal;
  p: PRColor;
  rnd: TMT19937Random;
begin
  LAmount := Amount_;

  if LAmount < 0 then
    begin
      LAmount := 0;
    end;

  p := @Source.Bits^[0];
  rnd := TMT19937Random.Create;

  for i := 0 to (Source.width * Source.height - 1) do
    begin
      A := p^ and $FF000000;

      if A > 0 then
        begin
          RR := p^ shr 16 and $FF;
          GG := p^ shr 8 and $FF;
          BB := p^ and $FF;

          RR := RR + (rnd.Rand32(LAmount) - (LAmount shr 1));
          GG := GG + (rnd.Rand32(LAmount) - (LAmount shr 1));
          BB := BB + (rnd.Rand32(LAmount) - (LAmount shr 1));

          R := IfThen(RR > $FF, $FF, RR);
          G := IfThen(GG > $FF, $FF, RR);
          B := IfThen(BB > $FF, $FF, RR);
          p^ := A or (R shl 16) or (G shl 8) or B;
        end;

      inc(p);
    end;

  DisposeObject(rnd);
end;

procedure AddMonoNoise32(const Source: TMRaster; const Amount_: Integer);
var
  i, LDelta, LAmount: Integer;
  RR, GG, BB, A, R, G, B: Cardinal;
  p: PRColor;
  rnd: TMT19937Random;
begin
  LAmount := Amount_;

  if LAmount < 0 then
    begin
      LAmount := 0;
    end;

  p := @Source.Bits^[0];
  rnd := TMT19937Random.Create;

  for i := 0 to (Source.width * Source.height - 1) do
    begin
      A := p^ and $FF000000;

      if A > 0 then
        begin
          LDelta := rnd.Rand32(LAmount) - (LAmount shr 1);

          RR := p^ shr 16 and $FF;
          GG := p^ shr 8 and $FF;
          BB := p^ and $FF;

          RR := RR + LDelta;
          GG := GG + LDelta;
          BB := BB + LDelta;

          R := IfThen(RR > $FF, $FF, RR);
          G := IfThen(GG > $FF, $FF, RR);
          B := IfThen(BB > $FF, $FF, RR);
          p^ := A or (R shl 16) or (G shl 8) or B;
        end;

      inc(p);
    end;
  DisposeObject(rnd);
end;
{$IFDEF RangeCheck}{$R+}{$ENDIF}
{$IFDEF OverflowCheck}{$Q+}{$ENDIF}


procedure Diagonal(const Source, dest: TMRaster; const BackColor: TRColor; const Amount: Integer; const DiagDirection: TDiagonalDirection);
var
  LSourceRow, LDestRow: PRColorArray;
  i, j, LDelta, LHeight, LWidth: Integer;
  LSourceColumn, LDestColumn: Integer;
  LFactor: Extended;
begin
  LSourceColumn := 0;
  LDestColumn := 0;

  if (Amount >= 0) and (Amount <= 100) then
    begin
      LHeight := Source.height;
      LWidth := Source.width;

      dest.SetSize(LWidth, LHeight, BackColor);

      LFactor := LWidth / (LWidth + (Amount / 100) * LHeight);

      for j := 0 to (LHeight - 1) do
        begin
          LSourceRow := Source.ScanLine[j];
          LDestRow := dest.ScanLine[j];
          LDelta := Round(Amount / 100 * j);

          for i := 0 to (LWidth - 1) do
            begin
              case DiagDirection of
                ddLeftDiag:
                  begin
                    LSourceColumn := i;
                    LDestColumn := Round(LFactor * (i + LDelta));
                  end;

                ddRightDiag:
                  begin
                    LSourceColumn := (LWidth - 1 - i);
                    LDestColumn := Round(LWidth - 1 - LFactor * (i + LDelta));
                  end;
              end;

              LDestRow^[LDestColumn] := LSourceRow^[LSourceColumn];
            end;
        end;
    end;
end;

procedure CheckParams(Src, Dst: TMRaster; ResizeDst: Boolean = True);
const
  SEmptySource = 'The source is nil';
  SEmptyDestination = 'Destination is nil';
begin
  if not Assigned(Src) then
      RaiseInfo(SEmptySource);

  if not Assigned(Dst) then
      RaiseInfo(SEmptyDestination);

  if ResizeDst then
      Dst.SetSize(Src.width, Src.height);
end;

procedure GrayscaleToAlpha(Src: TMRaster);
var
  i: Integer;
  C: PRColorEntry;
begin
  Src.ReadyBits();
  for i := (Src.width * Src.height) - 1 downto 0 do
    begin
      C := @Src.FBits^[i];
      C^.A := RColor2Gray(C^.BGRA);
    end;
end;

procedure AlphaToGrayscale(Src: TMRaster);
var
  i: Integer;
  C: PRColorEntry;
begin
  Src.ReadyBits();
  for i := (Src.width * Src.height) - 1 downto 0 do
    begin
      C := @Src.FBits^[i];
      C^.R := C^.A;
      C^.G := C^.A;
      C^.B := C^.A;
    end;
end;

procedure IntensityToAlpha(Src: TMRaster);
var
  i: Integer;
  C: PRColorEntry;
  F: TGeoFloat;
begin
  Src.ReadyBits();
  for i := (Src.width * Src.height) - 1 downto 0 do
    begin
      C := @Src.FBits^[i];
      C^.A := ((C^.R * 61 + C^.G * 174 + C^.B * 21) shr 8);
    end;
end;

procedure ReversalAlpha(Src: TMRaster);
var
  i: Integer;
  C: PRColorEntry;
begin
  Src.ReadyBits();
  for i := (Src.width * Src.height) - 1 downto 0 do
    begin
      C := @Src.FBits^[i];
      C^.A := $FF - C^.A;
    end;
end;

procedure RGBToGrayscale(Src: TMRaster);
var
  i: Integer;
  C: PRColorEntry;
begin
  Src.ReadyBits();
  for i := (Src.width * Src.height) - 1 downto 0 do
    begin
      C := @Src.FBits^[i];
      C^.R := RColor2Gray(C^.BGRA);
      C^.G := C^.R;
      C^.B := C^.R;
    end;
end;

procedure FillBlackGrayBackgroundTexture(bk: TMRaster; block_size: Integer; bkColor, color1, color2: TRColor);
var
  i, j: Integer;
  fi, fj: Boolean;
begin
  bk.Clear(bkColor);
  fi := True;
  i := 0;
  while i < bk.width do
    begin
      fi := not fi;
      fj := fi;
      j := 0;
      while j < bk.height do
        begin
          bk.FillRect(i, j, i + block_size - 1, j + block_size - 1, if_(fj, color1, color2));
          fj := not fj;
          inc(j, block_size);
        end;
      inc(i, block_size);
    end;
end;

procedure FillBlackGrayBackgroundTexture(bk: TMRaster; block_size: Integer);
begin
  FillBlackGrayBackgroundTexture(bk, block_size, FBGB_bkColor, FBGB_color1, FBGB_color2);
end;

procedure ColorToTransparent(SrcColor: TRColor; Src, Dst: TMRaster);
var
  i, j: Integer;
  C: TRColorEntry;
begin
  CheckParams(Src, Dst);
  for i := 0 to Src.width - 1 do
    for j := 0 to Src.height - 1 do
      begin
        C.BGRA := Src[i, j];
        if C.BGRA = SrcColor then
            Dst[i, j] := RColor(0, 0, 0, 0)
        else
            Dst[i, j] := C.BGRA;
      end;
end;

function BuildSequenceFrame(bmp32List: TCore_ListForObj; Column: Integer; Transparent: Boolean): TSequenceMemoryRaster;
var
  C: TRColor;
  bmp: TMRaster;
  MaxWidth_, MaxHeight_: Integer;
  i: Integer;
  idx, X, Y: Integer;
  newbmp: TMRaster;
  rowNum: Integer;
begin
  if Column > bmp32List.Count then
      Column := bmp32List.Count;

  MaxWidth_ := 0;
  MaxHeight_ := 0;
  for i := 0 to bmp32List.Count - 1 do
    begin
      bmp := bmp32List[i] as TMRaster;
      if Transparent then
          bmp.ColorTransparent(bmp[0, 0]);

      if bmp.width > MaxWidth_ then
          MaxWidth_ := bmp.width;
      if bmp.height > MaxHeight_ then
          MaxHeight_ := bmp.height;
    end;

  Result := TSequenceMemoryRaster.Create;

  rowNum := bmp32List.Count div Column;
  if bmp32List.Count mod Column > 0 then
      inc(rowNum);

  if Transparent then
      C := RColor(0, 0, 0, 0)
  else
      C := RColor(0, 0, 0, $FF);

  Result.SetSize(MaxWidth_ * Column, MaxHeight_ * rowNum, C);

  idx := 0;
  X := 0;
  Y := 0;

  for i := 0 to bmp32List.Count - 1 do
    begin
      bmp := bmp32List[i] as TMRaster;
      if (bmp.width <> MaxWidth_) or (bmp.height <> MaxHeight_) then
        begin
          newbmp := TMRaster.Create;
          newbmp.ZoomFrom(bmp, MaxWidth_, MaxHeight_);
          BlockTransfer(Result, X, Y, Result.BoundsRect, newbmp, newbmp.BoundsRect, dmOpaque);
          DisposeObject(newbmp);
        end
      else
        begin
          BlockTransfer(Result, X, Y, Result.BoundsRect, bmp, bmp.BoundsRect, dmOpaque);
        end;

      if idx + 1 >= Column then
        begin
          idx := 0;
          X := 0;
          Y := Y + MaxHeight_;
        end
      else
        begin
          inc(idx);
          X := X + MaxWidth_;
        end;
    end;

  Result.Total := bmp32List.Count;
  Result.Column := Column;
end;

function GetSequenceFrameRect(bmp: TMRaster; Total, Column, index: Integer): TRect;
var
  rowIdx, colIdx: Integer;
  Row: Integer;
  Width_, Height_: Integer;
begin
  if Total <= 1 then
      Exit(bmp.BoundsRect);
  if Column > Total then
      Column := Total;

  if index > Total - 1 then
      index := Total - 1;
  if index < 0 then
      index := 0;

  colIdx := index mod Column;
  rowIdx := index div Column;
  Row := Total div Column;
  if Total mod Column > 0 then
      inc(Row);

  Width_ := bmp.width div Column;
  Height_ := bmp.height div Row;

  Result := Rect(colIdx * Width_, rowIdx * Height_, (colIdx + 1) * Width_, (rowIdx + 1) * Height_);
end;

procedure GetSequenceFrameOutput(bmp: TMRaster; Total, Column, index: Integer; Output: TMRaster);
var
  R: TRect;
  W, H: Integer;
begin
  R := GetSequenceFrameRect(bmp, Total, Column, index);
  W := R.Right - R.Left;
  H := R.Bottom - R.Top;
  Output.SetSize(W, H);
  BlockTransfer(Output, 0, 0, Output.BoundsRect, bmp, R, dmOpaque);
end;

function AnalysisColors(mr: TMRaster; ignoreColors: TRColors; MaxCount: Integer): TRColors;
var
  siz: Integer;
  p: PRColor;
begin
  Result := TRColors.Create;
  siz := mr.MemorySize;
  if siz <= 0 then
      Exit;

  p := @mr.Bits^[0];
  while siz > 0 do
    begin
      if ((ignoreColors = nil) or (ignoreColors.IndexOf(p^) < 0)) and (Result.IndexOf(p^) < 0) then
        begin
          Result.Add(p^);
          if Result.Count > MaxCount then
              break;
        end;
      inc(p);
      dec(siz, SizeOf(TRColor));
    end;
end;

function BlendReg(F, B: TRColor): TRColor;
var
  FX: TRColorEntry absolute F;
  BX: TRColorEntry absolute B;
  AF, AB: PByteArray;
  FA: Byte;
begin
  FA := FX.A;

  if FA = 0 then
    begin
      Result := B;
      Exit;
    end;

  if FA = $FF then
    begin
      Result := F;
      Exit;
    end;

  with BX do
    begin
      AF := @DivTable[FA];
      AB := @DivTable[not FA];
      R := AF^[FX.R] + AB^[R];
      G := AF^[FX.G] + AB^[G];
      B := AF^[FX.B] + AB^[B];
    end;
  Result := B;
end;

procedure BlendMem(F: TRColor; var B: TRColor);
var
  FX: TRColorEntry absolute F;
  BX: TRColorEntry absolute B;
  AF, AB: PByteArray;
  FA: Byte;
begin
  FA := FX.A;

  if FA = 0 then
      Exit;

  if FA = $FF then
    begin
      B := F;
      Exit;
    end;

  with BX do
    begin
      AF := @DivTable[FA];
      AB := @DivTable[not FA];
      R := AF^[FX.R] + AB^[R];
      G := AF^[FX.G] + AB^[G];
      B := AF^[FX.B] + AB^[B];
    end;
end;

function BlendRegEx(F, B, M: TRColor): TRColor;
var
  FX: TRColorEntry absolute F;
  BX: TRColorEntry absolute B;
  AF, AB: PByteArray;
begin
  AF := @DivTable[M];

  M := AF^[FX.A];

  if M = 0 then
    begin
      Result := B;
      Exit;
    end;

  if M = $FF then
    begin
      Result := F;
      Exit;
    end;

  with BX do
    begin
      AF := @DivTable[M];
      AB := @DivTable[$FF - M];
      R := AF^[FX.R] + AB^[R];
      G := AF^[FX.G] + AB^[G];
      B := AF^[FX.B] + AB^[B];
    end;
  Result := B;
end;

procedure BlendMemEx(const F: TRColor; var B: TRColor; M: TRColor);
var
  FX: TRColorEntry absolute F;
  BX: TRColorEntry absolute B;
  AF, AB: PByteArray;
begin
  AF := @DivTable[M];

  M := AF^[FX.A];

  if M = 0 then
    begin
      Exit;
    end;

  if M >= $FF then
    begin
      B := F;
      Exit;
    end;

  with BX do
    begin
      AF := @DivTable[M];
      AB := @DivTable[$FF - M];
      R := AF^[FX.R] + AB^[R];
      G := AF^[FX.G] + AB^[G];
      B := AF^[FX.B] + AB^[B];
    end;
end;

procedure BlendLine(Src, Dst: PRColor; Count: Integer);
begin
  while Count > 0 do
    begin
      BlendMem(Src^, Dst^);
      inc(Src);
      inc(Dst);
      dec(Count);
    end;
end;

procedure BlendLineEx(Src, Dst: PRColor; Count: Integer; M: TRColor);
begin
  while Count > 0 do
    begin
      BlendMemEx(Src^, Dst^, M);
      inc(Src);
      inc(Dst);
      dec(Count);
    end;
end;

function CombineReg(X, Y, W: TRColor): TRColor;
var
  XE: TRColorEntry absolute X;
  YE: TRColorEntry absolute Y;
  AF, AB: PByteArray;
begin
  if W = 0 then
    begin
      Result := Y;
      Exit;
    end;

  if W >= $FF then
    begin
      Result := X;
      Exit;
    end;

  with XE do
    begin
      AF := @DivTable[W];
      AB := @DivTable[$FF - W];
      R := AB^[YE.R] + AF^[R];
      G := AB^[YE.G] + AF^[G];
      B := AB^[YE.B] + AF^[B];
    end;
  Result := X;
end;

procedure CombineMem(X: TRColor; var Y: TRColor; W: TRColor);
var
  XE: TRColorEntry absolute X;
  YE: TRColorEntry absolute Y;
  AF, AB: PByteArray;
begin
  if W = 0 then
    begin
      Exit;
    end;

  if W >= $FF then
    begin
      Y := X;
      Exit;
    end;

  with XE do
    begin
      AF := @DivTable[W];
      AB := @DivTable[$FF - W];
      R := AB^[YE.R] + AF^[R];
      G := AB^[YE.G] + AF^[G];
      B := AB^[YE.B] + AF^[B];
    end;
  Y := X;
end;

procedure CombineLine(Src, Dst: PRColor; Count: Integer; W: TRColor);
begin
  while Count > 0 do
    begin
      CombineMem(Src^, Dst^, W);
      inc(Src);
      inc(Dst);
      dec(Count);
    end;
end;

function MergeReg(F, B: TRColor): TRColor;
var
  FA, BA, WA: TRColor;
  FW, BW: PByteArray;
  FX: TRColorEntry absolute F;
  BX: TRColorEntry absolute B;
  RX: TRColorEntry absolute Result;
begin
  FA := F shr 24;
  BA := B shr 24;
  if FA = $FF then
      Result := F
  else if FA = $0 then
      Result := B
  else if BA = $0 then
      Result := F
  else
    begin
      RX.A := DivTable[FA xor $FF, BA xor $FF] xor $FF;
      WA := RcTable[RX.A, FA];
      FW := @DivTable[WA];
      BW := @DivTable[WA xor $FF];
      RX.R := FW^[FX.R] + BW^[BX.R];
      RX.G := FW^[FX.G] + BW^[BX.G];
      RX.B := FW^[FX.B] + BW^[BX.B];
    end;
end;

function MergeRegEx(F, B, M: TRColor): TRColor;
begin
  Result := MergeReg(DivTable[M, F shr 24] shl 24 or F and $00FFFFFF, B);
end;

procedure MergeMem(F: TRColor; var B: TRColor);
begin
  B := MergeReg(F, B);
end;

procedure MergeMemEx(F: TRColor; var B: TRColor; M: TRColor);
begin
  B := MergeReg(DivTable[M, F shr 24] shl 24 or F and $00FFFFFF, B);
end;

procedure MergeLine(Src, Dst: PRColor; Count: Integer);
begin
  while Count > 0 do
    begin
      Dst^ := MergeReg(Src^, Dst^);
      inc(Src);
      inc(Dst);
      dec(Count);
    end;
end;

procedure MergeLineEx(Src, Dst: PRColor; Count: Integer; M: TRColor);
var
  PM: PByteArray absolute M;
begin
  PM := @DivTable[M];
  while Count > 0 do
    begin
      Dst^ := MergeReg((PM^[Src^ shr 24] shl 24) or (Src^ and $00FFFFFF), Dst^);
      inc(Src);
      inc(Dst);
      dec(Count);
    end;
end;

procedure jls_RasterToRaw3(ARaster: TMRaster; RawStream: TCore_Stream);
var
  i, j, n: Integer;
  Buf: array of Byte;
  pce: TRColorEntry;
begin
  SetLength(Buf, ARaster.width * 3);

  for i := 0 to ARaster.height - 1 do
    begin
      n := 0;
      for j := 0 to ARaster.width - 1 do
        begin
          pce := TRColorEntry(ARaster.Pixel[j, i]);
          Buf[n] := pce.R;
          Buf[n + 1] := pce.G;
          Buf[n + 2] := pce.B;
          inc(n, 3);
        end;
      RawStream.write(Buf[0], ARaster.width * 3)
    end;
  RawStream.Position := 0;
  SetLength(Buf, 0);
end;

procedure jls_RasterToRaw1(ARaster: TMRaster; RawStream: TCore_Stream);
var
  i, j: Integer;
  Buf: array of Byte;
begin
  SetLength(Buf, ARaster.width);

  for i := 0 to ARaster.height - 1 do
    begin
      for j := 0 to ARaster.width - 1 do
          Buf[j] := ARaster.PixelGray[j, i];
      RawStream.write(Buf[0], ARaster.width)
    end;
  RawStream.Position := 0;
  SetLength(Buf, 0);
end;

procedure jls_GrayRasterToRaw1(const ARaster: PByteRaster; RawStream: TCore_Stream);
var
  i, j: Integer;
begin
  for i := 0 to length(ARaster^) - 1 do
      RawStream.write(ARaster^[i][0], length(ARaster^[i]));
  RawStream.Position := 0;
end;

function EncodeJpegLSRasterToStream3(ARaster: TMRaster; const stream: TCore_Stream): Boolean;
var
  LInput: TMS64;
  Info: TJlsParameters;
begin
  LInput := TMS64.Create;
  LInput.Size := ARaster.width * ARaster.height * 3;
  LInput.Position := 0;
  FillPtrByte(@Info, SizeOf(Info), 0);

  try
    jls_RasterToRaw3(ARaster, LInput);
    Info.width := ARaster.width;
    Info.height := ARaster.height;
    Info.BitsPerSample := 8;
    Info.Components := 3;
    { Full 8 bit range: the raster holds all 256 levels, so MAXVAL must be 255.
      The thresholds below are the defaults for that range, which means no LSE
      segment is written and the stream stays byte compatible with the reference
      encoder.  The 3 component frames are coded line interleaved, matching the
      RGBRGB layout produced by jls_RasterToRaw3. }
    Info.Custom.MaxVal := 255;
    Info.Custom.t1 := 3;
    Info.Custom.t2 := 7;
    Info.Custom.t3 := 21;
    Info.Custom.Reset := 64;
    Info.AllowedLossyError := 0;

    Result := jpegls_compress(LInput, stream, @Info);
  finally
      LInput.Free;
  end;
end;

function EncodeJpegLSRasterToStream1(ARaster: TMRaster; const stream: TCore_Stream): Boolean;
var
  LInput: TMS64;
  Info: TJlsParameters;
begin
  LInput := TMS64.Create;
  FillPtrByte(@Info, SizeOf(Info), 0);

  try
    jls_RasterToRaw1(ARaster, LInput);
    Info.width := ARaster.width;
    Info.height := ARaster.height;
    Info.BitsPerSample := 8;
    Info.Components := 1;
    { Single component frames carry no colour, so MAXVAL is the plain 8 bit full
      range and the defaults are used for the thresholds (no LSE segment). }
    Info.Custom.MaxVal := 255;
    Info.Custom.t1 := 3;
    Info.Custom.t2 := 7;
    Info.Custom.t3 := 21;
    Info.Custom.Reset := 64;
    Info.AllowedLossyError := 0;

    Result := jpegls_compress(LInput, stream, @Info);
  finally
      LInput.Free;
  end;
end;

procedure jls_RawToRaster(const AStream: TMS64; var Info: TJlsParameters; const Output: TMRaster);
var
  j, i: Integer;
  Src: PByte;
  SrcWord: PWord;
  MaxSample: Integer;

  { Maps a decoded high bit depth sample onto the 8 bit raster.

    The 2017 port truncated a 10/12/15 bit Word to a Byte, which keeps only the
    low eight bits of a sample and turns a smooth ramp into banding; it also read
    16 bit grayscale as RGB565, which reinterprets the sample value as a packed
    colour.  Both are silent data corruption, so the sample is scaled by the
    declared maximum instead: the full dynamic range is preserved and the result
    is still a faithful preview of the image. }
  function SampleToByte(AValue: Word): Byte;
  begin
    if MaxSample <= 255 then
        Result := Byte(AValue)
    else
        Result := Byte((Int64(AValue) * 255 + (MaxSample div 2)) div MaxSample);
  end;

begin
  MaxSample := Info.Custom.MaxVal;
  if MaxSample <= 0 then
      MaxSample := (1 shl Info.BitsPerSample) - 1;
  if MaxSample < 1 then
      MaxSample := 255;

  case Info.Components of
    1: case Info.BitsPerSample of
        8:
          begin
            Output.SetSize(Info.width, Info.height);

            Src := AStream.Memory;
            for j := 0 to Output.height - 1 do
              for i := 0 to Info.width - 1 do
                begin
                  Output.PixelGray[i, j] := Src^;
                  inc(Src);
                end;
          end;
        10, 12, 15, 16:
          begin
            Output.SetSize(Info.width, Info.height);
            SrcWord := AStream.Memory;

            for j := 0 to Output.height - 1 do
              for i := 0 to Info.width - 1 do
                begin
                  Output.PixelGray[i, j] := SampleToByte(SrcWord^);
                  inc(SrcWord);
                end;
          end;
        else
          RaiseInfo('decode error');
      end;
    3:
      if Info.BitsPerSample = 8 then
        begin
          Output.SetSize(Info.width, Info.height);

          Src := AStream.Memory;
          for j := 0 to Output.height - 1 do
            for i := 0 to Info.width - 1 do
              begin
                with PRColorEntry(Output.PixelPtr[i, j])^ do
                begin
                  R := Src^; inc(Src);
                  G := Src^; inc(Src);
                  B := Src^; inc(Src);
                  A := $FF;
                end;
              end;
        end
      else
          RaiseInfo('decode error');
    4:
      if Info.BitsPerSample = 8 then
        begin
          { The codec handles four components natively, so an RGBA stream can be
            decoded instead of being rejected: alpha is preserved when present. }
          Output.SetSize(Info.width, Info.height);

          Src := AStream.Memory;
          for j := 0 to Output.height - 1 do
            for i := 0 to Info.width - 1 do
              begin
                with PRColorEntry(Output.PixelPtr[i, j])^ do
                begin
                  R := Src^; inc(Src);
                  G := Src^; inc(Src);
                  B := Src^; inc(Src);
                  A := Src^; inc(Src);
                end;
              end;
        end
      else
          RaiseInfo('decode error');
  end;
end;

function DecodeJpegLSRasterFromStream(const stream: TCore_Stream; ARaster: TMRaster): Boolean;
var
  LOutput: TMS64;
  Info: TJlsParameters;
begin
  LOutput := TMS64.Create;
  FillPtrByte(@Info, SizeOf(Info), 0);
  try
    Result := jpegls_decompress(stream, LOutput, @Info);

    if Result then
        jls_RawToRaster(LOutput, Info, ARaster);
  finally
      LOutput.Free;
  end;
end;

function EncodeJpegLSGrayRasterToStream(const ARaster: PByteRaster; const stream: TCore_Stream): Boolean;
var
  LInput: TMS64;
  Info: TJlsParameters;
begin
  LInput := TMS64.Create;
  FillPtrByte(@Info, SizeOf(Info), 0);

  try
    jls_GrayRasterToRaw1(ARaster, LInput);
    Info.width := length(ARaster^[0]);
    Info.height := length(ARaster^);
    Info.BitsPerSample := 8;
    Info.Components := 1;
    { A PByteRaster always holds 8 bit samples, so MAXVAL is 255 and the default
      thresholds apply. }
    Info.Custom.MaxVal := 255;
    Info.Custom.t1 := 3;
    Info.Custom.t2 := 7;
    Info.Custom.t3 := 21;
    Info.Custom.Reset := 64;
    Info.AllowedLossyError := 0;

    Result := jpegls_compress(LInput, stream, @Info);
  finally
      LInput.Free;
  end;
end;

function DecodeJpegLSGrayRasterFromStream(const stream: TCore_Stream; var ARaster: TByteRaster): Boolean;
var
  LOutput: TMS64;
  Info: TJlsParameters;
  j, i: Integer;
  Src: PByte;
begin
  Result := False;
  LOutput := TMS64.Create;
  FillPtrByte(@Info, SizeOf(Info), 0);
  try
    if jpegls_decompress(stream, LOutput, @Info) and (Info.Components = 1) and (Info.BitsPerSample = 8) then
      begin
        SetLength(ARaster, Info.height, Info.width);
        Src := LOutput.Memory;
        for j := 0 to Info.height - 1 do
          for i := 0 to Info.width - 1 do
            begin
              ARaster[j, i] := Src^;
              inc(Src);
            end;
        Result := True;
      end;
  finally
      LOutput.Free;
  end;
end;

type
  THoughLineProcessor = record
    AlphaStart, AlphaStep, MinDist: TGeoFloat;
    AlphaSteps, AccumulatorSize, AccumulatedCounts: Integer;
    HoughAccumulator: array of Integer;
    PageWidth, PageHeight: Integer;
    Box: TRect;

    // compute final angle for given angle step.
    function GetFinalAngle(StepIndex: Integer): TGeoFloat;
    // compute angle and distance parameters for all lines
    // going through point [X, Y].
    procedure computeLines(X, Y: Integer);
    // Chooses "best" lines (with the most votes) from the accumulator
    function GetBestLines(Count: Integer): THoughLineArry;
  end;

function THoughLineProcessor.GetFinalAngle(StepIndex: Integer): TGeoFloat;
begin
  Result := AlphaStart + StepIndex * AlphaStep;
end;

procedure THoughLineProcessor.computeLines(X, Y: Integer);
var
  d, Rads: TGeoFloat;
  i, DIndex, index: Integer;
  Sin_, Cos_: TGeoFloat;
begin
  for i := 0 to AlphaSteps - 1 do
    begin
      // Angle for current step in radians
      Rads := GetFinalAngle(i) * PI / 180;
      SinCos(Rads, Sin_, Cos_);
      // Parameter D(distance from origin) of the line y=tg(alpha)x + d
      d := Y * Cos_ - X * Sin_;
      // compute index into accumulator for current line
      DIndex := Abs(Trunc(d - MinDist));
      Index := DIndex * AlphaSteps + i;
      // Add one vote for current line
      HoughAccumulator[Index] := HoughAccumulator[Index] + 1;
    end;
end;

// Chooses "best" lines (with the most votes) from the accumulator
function THoughLineProcessor.GetBestLines(Count: Integer): THoughLineArry;
var
  i, j, DistIndex, AlphaIndex: Integer;
  Temp: THoughLine;
begin
  AccumulatedCounts := 0;
  SetLength(Result, Count);

  for i := 0 to AccumulatorSize - 1 do
    begin
      if HoughAccumulator[i] > Result[Count - 1].Count then
        begin
          // Current line has more votes than the last selected one,
          // let's put it the pot
          Result[Count - 1].Count := HoughAccumulator[i];
          Result[Count - 1].index := i;
          j := Count - 1;

          // Sort the lines based on number of votes
          while (j > 0) and (Result[j].Count > Result[j - 1].Count) do
            begin
              Temp := Result[j];
              Result[j] := Result[j - 1];
              Result[j - 1] := Temp;
              j := j - 1;
            end;
        end;

      AccumulatedCounts := AccumulatedCounts + HoughAccumulator[i];
    end;

  for i := 0 to Count - 1 do
    begin
      // Caculate line angle and distance according to index in the accumulator
      DistIndex := Result[i].index div AlphaSteps;
      AlphaIndex := Result[i].index - DistIndex * AlphaSteps;
      Result[i].alpha := GetFinalAngle(AlphaIndex);
      Result[i].Distance := DistIndex + MinDist;
    end;
end;

function BuildRasterHoughLine(const MaxAngle_, AlphaStep_: TGeoFloat; const BestLinesCount_: Integer; raster_: TMRaster): THoughLineArry;
var
  morph_: TMorphMath;
  binTmp: TMorphBin;
begin
  with raster_.FitScaleAsNew(1024, 1024) do
    begin
      morph_ := BuildMorphomatics(TMorphPixel.mpYIQ_Y);
      morph_.Invert;
      morph_.Sobel(False);
      binTmp := TMorphBin.Create;
      binTmp.SetSize(11, 3, True);
      morph_.Closing(binTmp);
      DisposeObject(binTmp);
      Result := BuildMorphHoughLine(MaxAngle_, AlphaStep_, 0.5, BestLinesCount_, morph_);
      DisposeObject(morph_);
      Free;
    end;
end;

function BuildMorphHoughLine(const MaxAngle_, AlphaStep_, Treshold_: TGeoFloat; const BestLinesCount_: Integer; morph_: TMorphMath): THoughLineArry;
var
  Processor: THoughLineProcessor;
  i, j: Integer;
begin
  with Processor do
    begin
      AlphaStep := AlphaStep_;
      Box := Rect(0, 0, morph_.width - 1, morph_.height - 1);
      PageWidth := Box.Right - Box.Left;
      PageHeight := Box.Bottom - Box.Top;
      if (Box.Bottom = morph_.height - 1) then
          dec(PageHeight);
      AlphaStart := -MaxAngle_;
      AlphaSteps := Ceil(2 * MaxAngle_ / AlphaStep);
      MinDist := -Max(PageWidth, PageHeight);
      AccumulatorSize := (2 * (PageWidth + PageHeight)) * AlphaSteps;
      SetLength(HoughAccumulator, AccumulatorSize);
      // computeulate Hough transform
      for j := 0 to PageHeight - 1 do
        for i := 0 to PageWidth - 1 do
          if (morph_[Box.Left + i, Box.Top + j] < Treshold_) and (morph_[Box.Left + i, Box.Top + j + 1] >= Treshold_) then
              computeLines(i, j);
      // Get the best lines with most votes
      Result := GetBestLines(BestLinesCount_);
      SetLength(HoughAccumulator, 0);
    end;
end;

function BuildBinHoughLine(const MaxAngle_, AlphaStep_: TGeoFloat; const BestLinesCount_: Integer; bin_: TMorphBin): THoughLineArry;
var
  Processor: THoughLineProcessor;
  i, j: Integer;
begin
  with Processor do
    begin
      AlphaStep := AlphaStep_;
      Box := Rect(0, 0, bin_.width - 1, bin_.height - 1);
      PageWidth := Box.Right - Box.Left;
      PageHeight := Box.Bottom - Box.Top;
      if (Box.Bottom = bin_.height - 1) then
          dec(PageHeight);
      AlphaStart := -MaxAngle_;
      AlphaSteps := Ceil(2 * MaxAngle_ / AlphaStep);
      MinDist := -Max(PageWidth, PageHeight);
      AccumulatorSize := (2 * (PageWidth + PageHeight)) * AlphaSteps;
      SetLength(HoughAccumulator, AccumulatorSize);
      // computeulate Hough transform
      for j := 0 to PageHeight - 1 do
        for i := 0 to PageWidth - 1 do
          if (bin_[Box.Left + i, Box.Top + j]) and (not bin_[Box.Left + i, Box.Top + j + 1]) then
              computeLines(i, j);
      // Get the best lines with most votes
      Result := GetBestLines(BestLinesCount_);
      SetLength(HoughAccumulator, 0);
    end;
end;

function DocumentRotationDetected_MaxMatched(var BestLines: THoughLineArry): TGeoFloat;
  function GetMaxCountLineIndex(): Integer;
  var
    i: Integer;
  begin
    Result := 0;
    for i := 0 to length(BestLines) - 1 do
      if BestLines[i].Count > BestLines[Result].Count then
          Result := i;
  end;

begin
  // max matched of the selected lines to get the rotation angle of the image
  Result := NormalizeDegAngle(BestLines[GetMaxCountLineIndex()].alpha);
end;

function DocumentRotationDetected_MaxDistance(var BestLines: THoughLineArry): TGeoFloat;
  function GetMaxDistLineIndex(): Integer;
  var
    i: Integer;
  begin
    Result := 0;
    for i := 0 to length(BestLines) - 1 do
      if BestLines[i].Distance > BestLines[Result].Distance then
          Result := i;
  end;

begin
  // max distance of the selected lines to get the rotation angle of the image
  Result := NormalizeDegAngle(BestLines[GetMaxDistLineIndex()].alpha);
end;

function DocumentRotationDetected_AVG(var BestLines: THoughLineArry): TGeoFloat;
var
  SumAngles: TGeoFloat;
  i: Integer;
begin
  // Average angles of the selected lines to get the rotation angle of the image
  SumAngles := 0;
  for i := 0 to length(BestLines) - 1 do
      SumAngles := SumAngles + BestLines[i].alpha;

  Result := NormalizeDegAngle(SumAngles / length(BestLines));
end;

var
  lookup_table_CCIR_601_1, lookup_table_ITU_BT_709: array [0 .. 3] of PInteger;


procedure Build_YV12_Lut;
const
  UV_CSPC_CCIR_601_1: array [0 .. 3] of Single = (1.4020, -0.3441, -0.7141, 1.7720); // CCIR 601-1
  UV_CSPC_ITU_BT_709: array [0 .. 3] of Single = (1.5701, -0.1870, -0.4664, 1.8556); // ITU.BT-709
var
  c, j: Integer;
  v: Single;
begin
  for c := 0 to 3 do
    begin
      lookup_table_CCIR_601_1[c] := GetMemory(256 * 4);
      lookup_table_ITU_BT_709[c] := GetMemory(256 * 4);
    end;

  for c := 0 to 255 do
    begin
      v := c - 128;
      for j := 0 to 3 do
        begin
          lookup_table_CCIR_601_1[j, c] := Round(v * UV_CSPC_CCIR_601_1[j]);
          lookup_table_ITU_BT_709[j, c] := Round(v * UV_CSPC_ITU_BT_709[j]);
        end;
    end;
end;

procedure Free_YV12_Lut;
var
  c: Integer;
begin
  for c := 0 to 3 do
    begin
      FreeMemory(lookup_table_CCIR_601_1[c]);
      lookup_table_CCIR_601_1[c] := nil;

      FreeMemory(lookup_table_ITU_BT_709[c]);
      lookup_table_ITU_BT_709[c] := nil;
    end;
end;

procedure YV12ToRaster(const luma_ptr, u_ptr, v_ptr: PByte; const w, h, stride, stride_cr: Integer; const dest: TMRaster; const forceITU_BT_709, lumaFull: Boolean);
// conversion works on 2x2 pixels at once, since they share chroma info
var
  nw, nh, y, x: Integer;
  p, pu, pv, t: PByte;
  d: Integer;              // dest index for topleft pixel
  r0, r1, r2, r4: Integer; // scaled yuv values for rgb calculation
  t0, t1, t2, t3: PInteger;
  row1, row2: PRasterColorEntry;

  function Clip(c: Integer): Byte; inline;
  begin
    if c > 255 then
        Result := 255
    else if c < 0 then
        Result := 0
    else
        Result := c;
  end;

begin
  nw := (w shr 1) * 2;
  nh := (h shr 1) * 2;
  dest.SetSize(nw, nh);

  if forceITU_BT_709 then
    begin
      t0 := lookup_table_ITU_BT_709[0];
      t1 := lookup_table_ITU_BT_709[1];
      t2 := lookup_table_ITU_BT_709[2];
      t3 := lookup_table_ITU_BT_709[3];
    end
  else
    begin
      t0 := lookup_table_CCIR_601_1[0];
      t1 := lookup_table_CCIR_601_1[1];
      t2 := lookup_table_CCIR_601_1[2];
      t3 := lookup_table_CCIR_601_1[3];
    end;

  p := luma_ptr;
  pu := u_ptr;
  pv := v_ptr;

  for y := 0 to dest.height shr 1 - 1 do
    begin
      row1 := PRasterColorEntry(dest.ScanLine[y * 2]);
      row2 := PRasterColorEntry(dest.ScanLine[y * 2 + 1]);

      for x := 0 to dest.width shr 1 - 1 do
        begin

          d := x * 2;
          r0 := t0[(pv + x)^];
          r1 := t1[(pu + x)^] + t2[(pv + x)^];
          r2 := t3[(pu + x)^];
          t := p + d;
          r4 := t^;
          if not lumaFull then
              r4 := Round((255 / 219) * (r4 - 16));
          row1[d].r := Clip(r4 + r0);
          row1[d].g := Clip(r4 + r1);
          row1[d].b := Clip(r4 + r2);
          row1[d].a := 255;

          r4 := (t + 1)^;
          if not lumaFull then
              r4 := Round((255 / 219) * (r4 - 16));
          row1[d + 1].r := Clip(r4 + r0);
          row1[d + 1].g := Clip(r4 + r1);
          row1[d + 1].b := Clip(r4 + r2);
          row1[d + 1].a := 255;
          r4 := (t + stride)^;
          if not lumaFull then
              r4 := Round((255 / 219) * (r4 - 16));
          row2[d].r := Clip(r4 + r0);
          row2[d].g := Clip(r4 + r1);
          row2[d].b := Clip(r4 + r2);
          row2[d].a := 255;

          r4 := (t + 1 + stride)^;
          if not lumaFull then
              r4 := Round((255 / 219) * (r4 - 16));
          row2[d + 1].r := Clip(r4 + r0);
          row2[d + 1].g := Clip(r4 + r1);
          row2[d + 1].b := Clip(r4 + r2);
          row2[d + 1].a := 255;
        end;

      inc(p, stride * 2);
      inc(pu, stride_cr);
      inc(pv, stride_cr);
    end;
end;

procedure RasterToYV12(const sour: TMRaster; const luma_ptr, u_ptr, v_ptr: PByte; const w, h, stride, stride_cr: Integer; const forceITU_BT_709, lumaFull: Boolean);
const
  // Inverse conversion coefficients for color spaces (standard values to ensure reversibility)
  // CCIR 601-1 (SD: Standard Definition)
  COEF_Y_CCIR601_0: Double = 0.256788;
  COEF_Y_CCIR601_1: Double = 0.504129;
  COEF_Y_CCIR601_2: Double = 0.097906;

  COEF_U_CCIR601_0: Double = -0.148223;
  COEF_U_CCIR601_1: Double = -0.290993;
  COEF_U_CCIR601_2: Double = 0.439216;

  COEF_V_CCIR601_0: Double = 0.439216;
  COEF_V_CCIR601_1: Double = -0.367788;
  COEF_V_CCIR601_2: Double = -0.071427;

  // ITU BT.709 (HD: High Definition, standard coefficients)
  COEF_Y_BT709_0: Double = 0.2126;
  COEF_Y_BT709_1: Double = 0.7152;
  COEF_Y_BT709_2: Double = 0.0722;

  COEF_U_BT709_0: Double = -0.1146;
  COEF_U_BT709_1: Double = -0.3854;
  COEF_U_BT709_2: Double = 0.5000;

  COEF_V_BT709_0: Double = 0.5000;
  COEF_V_BT709_1: Double = -0.4542;
  COEF_V_BT709_2: Double = -0.0458;

  // LumaFull inverse conversion: 0-255 -> 16-235
  LUMA_FULL_REV_COEF: Double = 219.0 / 255.0;
  LUMA_FULL_OFFSET: Integer = 16;

  // Video standard range limits
  Y_MIN: Integer = 16;
  Y_MAX: Integer = 235;
  UV_MIN: Integer = 16;
  UV_MAX: Integer = 240;

var
  nw, nh, y_idx, x_idx, i, j: Integer;
  // Color space coefficients (Delphi7 does not support direct dynamic array assignment, use individual variables)
  coef_Y0, coef_Y1, coef_Y2: Double;
  coef_U0, coef_U1, coef_U2: Double;
  coef_V0, coef_V1, coef_V2: Double;

  pY: PByte;
  pu, pv: PByte;
  // 2x2 block cumulative values (improve precision)
  sumU, sumV: Integer;
  y_val, u_val, v_val: Double;
  c: TRasterColorEntry;
  r, g, b: Integer;

  // Compatible high-precision clipping function (no inline to avoid Delphi7 compatibility issues)
  function ClipVideoRange(const val: Double; const min_val, max_val: Integer): Byte;
  begin
    if val < min_val then
        Result := min_val
    else if val > max_val then
        Result := max_val
    else
        Result := Round(val); // Round instead of Trunc to improve precision
  end;

begin
  // 1. Parameter validation (exception handling compatible with Delphi7/FPC)
  if (sour = nil) or (luma_ptr = nil) or (u_ptr = nil) or (v_ptr = nil) then
      RaiseInfo('RasterToYV12: Null pointer error');
  if (w <= 0) or (h <= 0) or (stride < w) or (stride_cr < (w div 2)) then
      RaiseInfo('RasterToYV12: Invalid size/stride');

  // 2. Align resolution to multiples of 2 (YV12 4:2:0 requires even numbers)
  nw := (w div 2) * 2;
  nh := (h div 2) * 2;

  // 3. Select color space coefficients (Delphi7 does not support direct dynamic array assignment, use individual variables)
  if forceITU_BT_709 then
    begin
      coef_Y0 := COEF_Y_BT709_0;
      coef_Y1 := COEF_Y_BT709_1;
      coef_Y2 := COEF_Y_BT709_2;

      coef_U0 := COEF_U_BT709_0;
      coef_U1 := COEF_U_BT709_1;
      coef_U2 := COEF_U_BT709_2;

      coef_V0 := COEF_V_BT709_0;
      coef_V1 := COEF_V_BT709_1;
      coef_V2 := COEF_V_BT709_2;
    end
  else
    begin
      coef_Y0 := COEF_Y_CCIR601_0;
      coef_Y1 := COEF_Y_CCIR601_1;
      coef_Y2 := COEF_Y_CCIR601_2;

      coef_U0 := COEF_U_CCIR601_0;
      coef_U1 := COEF_U_CCIR601_1;
      coef_U2 := COEF_U_CCIR601_2;

      coef_V0 := COEF_V_CCIR601_0;
      coef_V1 := COEF_V_CCIR601_1;
      coef_V2 := COEF_V_CCIR601_2;
    end;

  // 4. Initialize pixel pointers
  pY := luma_ptr;
  pu := u_ptr;
  pv := v_ptr;

  sour.ReadyBits;

  // 5. Process by 2x2 blocks (replace StepBy, manual stepping for Delphi7)
  y_idx := 0;
  while y_idx < nh do
    begin
      x_idx := 0;
      while x_idx < nw do
        begin
          // Initialize chroma cumulative values for 2x2 block
          sumU := 0;
          sumV := 0;

          // Traverse 4 pixels of 2x2 block (i=0/1 rows, j=0/1 columns)
          for i := 0 to 1 do
            begin
              for j := 0 to 1 do
                begin
                  // Boundary check (avoid out-of-bounds)
                  if (y_idx + i >= nh) or (x_idx + j >= nw) then
                      Continue;
                  c.BGRA := sour.DirectPixel[x_idx + j, y_idx + i];
                  r := c.r;
                  g := c.g;
                  b := c.b;

                  // Calculate Y value (luminance)
                  y_val := coef_Y0 * r + coef_Y1 * g + coef_Y2 * b;
                  if lumaFull then
                      y_val := (y_val * LUMA_FULL_REV_COEF) + LUMA_FULL_OFFSET
                  else
                      y_val := y_val + 16;
                  pY[(y_idx + i) * stride + (x_idx + j)] := ClipVideoRange(y_val, Y_MIN, Y_MAX);

                  // Calculate UV values (chrominance) and accumulate
                  u_val := coef_U0 * r + coef_U1 * g + coef_U2 * b + 128;
                  v_val := coef_V0 * r + coef_V1 * g + coef_V2 * b + 128;
                  sumU := sumU + Round(u_val);
                  sumV := sumV + Round(v_val);
                end;
            end;

          // 6. Chroma downsampling (2x2 block average, high precision)
          pu[(y_idx div 2) * stride_cr + (x_idx div 2)] := ClipVideoRange(sumU / 4, UV_MIN, UV_MAX);
          pv[(y_idx div 2) * stride_cr + (x_idx div 2)] := ClipVideoRange(sumV / 4, UV_MIN, UV_MAX);

          // X-axis step by 2 (replace StepBy 2)
          x_idx := x_idx + 2;
        end;

      // Y-axis step by 2 (replace StepBy 2)
      y_idx := y_idx + 2;
    end;

  // 7. Fill padding for non-even resolution (compatible with irregular sizes)

  if nw < w then
    for y_idx := 0 to h - 1 do
        pY[y_idx * stride + nw] := pY[y_idx * stride + nw - 1];

  if nh < h then
    begin

      CopyPtr(@pY[(nh - 1) * stride], @pY[nh * stride], nw);

      CopyPtr(@pu[((nh - 1) div 2) * stride_cr], @pu[(nh div 2) * stride_cr], nw div 2);
      CopyPtr(@pv[((nh - 1) div 2) * stride_cr], @pv[(nh div 2) * stride_cr], nw div 2);

      if nw < w then
        for y_idx := nh to h - 1 do
            pY[y_idx * stride + nw] := pY[y_idx * stride + nw - 1];
    end;
end;

procedure RasterToYV12_OLD(const sour: TMRaster; const luma_ptr, u_ptr, v_ptr: PByte; const w, h: Integer);
  function Clip(c: Integer): Byte; inline;
  begin
    Result := Byte(c);
    if c > 255 then
        Result := 255
    else if c < 0 then
        Result := 0;
  end;

var
  nw, nh, i, j: Integer;
  c: TRasterColorEntry;
  y, u, v, uu, vv, cv, nv, cu, nu: PByte;
  v01, v02, v11, v12, u01, u02, u11, u12: Byte;
begin
  nw := (w shr 1) * 2;
  nh := (h shr 1) * 2;

  y := luma_ptr;
  uu := GetMemory(nw * nh * 2);
  u := uu;
  vv := @(uu[nw * nh]);
  v := vv;

  sour.ReadyBits;
  for j := 0 to nh - 1 do
    for i := 0 to nw - 1 do
      begin
        c.BGRA := sour.DirectPixel[i, j];
        y^ := Clip(Trunc(0.256788 * c.r + 0.504129 * c.g + 0.097906 * c.b + 16));
        inc(y);
        u^ := Clip(Trunc(-0.148223 * c.r - 0.290993 * c.g + 0.439216 * c.b + 128));
        inc(u);
        v^ := Clip(Trunc(0.439216 * c.r - 0.367788 * c.g - 0.071427 * c.b + 128));
        inc(v);
      end;

  u := u_ptr;
  v := v_ptr;
  j := 0;
  while j < nh do
    begin
      cv := vv + j * nw;
      nv := vv + (j + 1) * nw;
      cu := uu + j * nw;
      nu := uu + (j + 1) * nw;

      i := 0;
      while i < nw do
        begin
          v01 := (cv + i)^;
          v02 := (cv + i + 1)^;
          v11 := (nv + i)^;
          v12 := (nv + i + 1)^;
          v^ := (v01 + v02 + v11 + v12) div 4;

          u01 := (cu + i)^;
          u02 := (cu + i + 1)^;
          u11 := (nu + i)^;
          u12 := (nu + i + 1)^;
          u^ := (u01 + u02 + u11 + u12) div 4;

          inc(v);
          inc(u);
          inc(i, 2);
        end;
      inc(j, 2);
    end;

  FreeMemory(uu);
end;

procedure YV12ToRasterization(sour: TCore_Stream; dest: TMRaster);
var
  head: TYV12Head;
  nStream: TMS64;
  needFree: Boolean;
  memsiz: NativeUInt;
  luma_ptr, u_ptr, v_ptr: PByte;
  Stride, stride_c: Integer;
begin
  if sour.read(head, SizeOf(head)) <> SizeOf(head) then
      Exit;

  if head.Version <> 10 then
      Exit;

  nStream := nil;
  if Boolean(head.Compessed) then
    begin
      nStream := TMS64.Create;
      DecompressStream(sour, nStream);
      luma_ptr := nStream.Memory;
      needFree := False;
    end
  else if sour is TMS64 then
    begin
      luma_ptr := TMS64(sour).PositionAsPtr;
      needFree := False;
    end
  else
    begin
      memsiz := head.width * head.height + (head.width * head.height) shr 1;
      luma_ptr := GetMemory(memsiz);
      sour.read(luma_ptr^, memsiz);
      needFree := True;
    end;

  u_ptr := luma_ptr;
  inc(u_ptr, head.width * head.height);
  v_ptr := u_ptr;
  inc(v_ptr, (head.width * head.height) shr 2);
  Stride := head.width;
  stride_c := head.width shr 1;
  YV12ToRaster(luma_ptr, u_ptr, v_ptr, head.width, head.height, Stride, stride_c, dest, False, False);

  if needFree then
      FreeMemory(luma_ptr);

  if Boolean(head.Compessed) then
      DisposeObject(nStream);
end;

procedure RasterizationToYV12(Compressed: Boolean; sour: TMRaster; dest: TCore_Stream);
var
  head: TYV12Head;
  memsiz: NativeUInt;
  luma_ptr, u_ptr, v_ptr: PByte;
  m64: TMS64;
begin
  head.Version := 10;
  head.Compessed := Byte(Compressed);
  head.width := (sour.width shr 1) * 2;
  head.height := (sour.height shr 1) * 2;

  memsiz := head.width * head.height + (head.width * head.height) shr 1;
  luma_ptr := GetMemory(memsiz);
  u_ptr := luma_ptr;
  inc(u_ptr, head.width * head.height);
  v_ptr := u_ptr;
  inc(v_ptr, (head.width * head.height) shr 2);
  RasterToYV12(sour, luma_ptr, u_ptr, v_ptr, head.width, head.height, head.width, head.width div 2, False, False);

  dest.write(head, SizeOf(head));
  if Boolean(head.Compessed) then
    begin
      m64 := TMS64.Create;
      m64.SetPointerWithProtectedMode(luma_ptr, memsiz);
      FastCompressStream(m64, dest);
      DisposeObject(m64);
    end
  else
    begin
      dest.write(luma_ptr^, memsiz);
    end;
  FreeMemory(luma_ptr);
end;

type
  TOriginSize = packed record
    width, height: Integer;
  end;

procedure HalfYUVToRasterization(sour: TCore_Stream; dest: TMRaster);
var
  oriSiz: TOriginSize;
begin
  if sour.read(oriSiz, SizeOf(oriSiz)) <> SizeOf(oriSiz) then
      Exit;
  YV12ToRasterization(sour, dest);
  dest.Zoom(oriSiz.width, oriSiz.height);
end;

procedure RasterizationToHalfYUV(Compressed: Boolean; sour: TMRaster; dest: TCore_Stream);
var
  oriSiz: TOriginSize;
  n: TMRaster;
begin
  oriSiz.width := sour.width;
  oriSiz.height := sour.height;
  dest.write(oriSiz, SizeOf(oriSiz));

  n := TMRaster.Create;
  n.ZoomFrom(sour, sour.width shr 1, sour.height shr 1);
  RasterizationToYV12(Compressed, n, dest);
  DisposeObject(n);
end;

procedure QuartYUVToRasterization(sour: TCore_Stream; dest: TMRaster);
var
  oriSiz: TOriginSize;
begin
  if sour.read(oriSiz, SizeOf(oriSiz)) <> SizeOf(oriSiz) then
      Exit;
  YV12ToRasterization(sour, dest);
  dest.Zoom(oriSiz.width, oriSiz.height);
end;

procedure RasterizationToQuartYUV(Compressed: Boolean; sour: TMRaster; dest: TCore_Stream);
var
  oriSiz: TOriginSize;
  n: TMRaster;
begin
  oriSiz.width := sour.width;
  oriSiz.height := sour.height;
  dest.write(oriSiz, SizeOf(oriSiz));

  n := TMRaster.Create;
  // smooth level 1
  n.ZoomFrom(sour, sour.width shr 1, sour.height shr 1);
  // smooth level 2
  n.Zoom(n.width shr 1, n.height shr 1);
  RasterizationToYV12(Compressed, n, dest);
  DisposeObject(n);
end;

procedure SaveByteRasterToStream(raster: TByteRaster; stream: TCore_Stream);
var
  i, W, H: Integer;
begin
  H := length(raster);
  if H > 0 then
      W := length(raster[0])
  else
      W := 0;
  stream.write(W, 4);
  stream.write(H, 4);
  for i := 0 to H - 1 do
      stream.write(raster[i, 0], W);
end;

procedure LoadByteRasterFromStream(var raster: TByteRaster; stream: TCore_Stream);
var
  i, W, H: Integer;
begin
  stream.read(W, 4);
  stream.read(H, 4);
  SetLength(raster, H, W);
  for i := 0 to H - 1 do
      stream.read(raster[i, 0], W);
end;

procedure SaveWordRasterToStream(raster: TWordRaster; stream: TCore_Stream);
var
  i, W, H: Integer;
begin
  H := length(raster);
  if H > 0 then
      W := length(raster[0])
  else
      W := 0;
  stream.write(W, 4);
  stream.write(H, 4);
  for i := 0 to H - 1 do
      stream.write(raster[i, 0], W * 2);
end;

procedure LoadWordRasterFromStream(var raster: TWordRaster; stream: TCore_Stream);
var
  i, W, H: Integer;
begin
  stream.read(W, 4);
  stream.read(H, 4);
  SetLength(raster, H, W);
  for i := 0 to H - 1 do
      stream.read(raster[i, 0], W * 2);
end;
