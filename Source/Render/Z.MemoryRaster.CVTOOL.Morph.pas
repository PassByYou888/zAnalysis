{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : erosion, dilation and the morphology transforms of   * }
{ * one 8 bit plane, with arbitrary structuring elements.                        * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/morph.dispatch.cpp                      * }
{ *   getStructuringElement (line 135), morphOp (line 935), erode (line 1004),   * }
{ *   dilate (line 1016), morphologyEx (line 1157);                              * }
{ * modules/imgproc/src/morph.simd.hpp                                           * }
{ *   MorphFilter (line 641), getMorphologyFilter (line 807);                    * }
{ * modules/imgproc/src/filterengine.hpp                                         * }
{ *   normalizeAnchor (line 361);                                                * }
{ * modules/core/src/copy.cpp                                                    * }
{ *   borderInterpolate (line 748).                                              * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ * - getStructuringElement builds a CV_8U mask. MORPH_RECT fills every cell,    * }
{ *   MORPH_CROSS fills the anchor row and the anchor column, MORPH_ELLIPSE      * }
{ *   computes per row dy = i - height/2 and a half width                        * }
{ *   dx = round(c * sqrt((r*r - dy*dy) / (r*r))) with r = height/2,             * }
{ *   c = width/2, then fills columns max(c - dx, 0) .. min(c + dx + 1, width).  * }
{ *   A 1 x 1 request is turned into a rectangle, exactly like upstream. Even    * }
{ *   sizes therefore produce the same asymmetric rows as upstream, because the  * }
{ *   anchor and the ellipse centre both use integer division.                   * }
{ * - The anchor defaults to (width/2, height/2) for -1, and anything outside    * }
{ *   the element raises EArgumentException, which is upstream's                 * }
{ *   CV_Assert(anchor.inside(...)).                                             * }
{ * - Dilation takes the maximum and erosion the minimum over the element taps   * }
{ *   placed at (x - anchorX + dx, y - anchorY + dy). With bmConstant an outside * }
{ *   tap contributes nothing, which is upstream's default border value:         * }
{ *   morphologyDefaultBorderValue() saturates to 255 for erosion and to 0 for   * }
{ *   dilation, so the min and max are unaffected. With the four other modes     * }
{ *   the tap is folded back into the plane by CVTOOLBorderIndex, matching       * }
{ *   BORDER_REPLICATE, BORDER_REFLECT, BORDER_REFLECT_101 and BORDER_WRAP.      * }
{ * - Iterations repeats the operation, and zero iterations copies the source,   * }
{ *   both as morphOp does. The rectangular fast path upstream uses for a full   * }
{ *   rectangle is an optimisation only: repeating the same min or max over a    * }
{ *   rectangle is identical to one pass with the expanded rectangle.            * }
{ * - morphologyEx follows the switch in the dispatcher: OPEN erodes then        * }
{ *   dilates, CLOSE dilates then erodes, GRADIENT is dilate minus erode,        * }
{ *   TOPHAT is source minus open, BLACKHAT is close minus source. The two       * }
{ *   subtractions saturate at zero, like cv::subtract on 8 bit data.            * }
{ *                                                                              * }
{ * Deviations, deliberate and visible in the output                             * }
{ * - 8 bit single channel only. The 16 bit and float paths, and the HITMISS     * }
{ *   operator, are not ported; the raster wrapper runs the same operation on    * }
{ *   R, G and B independently and copies alpha, like cv::erode on a colour      * }
{ *   image.                                                                     * }
{ * - An element with no member raises EArgumentException. Upstream would        * }
{ *   build a filter with zero taps and read the first tap pointer anyway,       * }
{ *   which is undefined behaviour rather than a defined result.                 * }
{ * - A negative iteration count raises EArgumentException.                      * }
{ *                                                                              * }
{ * Determinism                                                                  * }
{ * - The only floating point operation is the ellipse half width, which is a    * }
{ *   square root rounded once with ties to even. No accumulation is involved,   * }
{ *   so the three targets produce identical planes and the transcripts are      * }
{ *   compared character by character in morph_test.                             * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Morph;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base, Z.MemoryRaster.CVTOOL.Remap;

type
  TCVTOOLStructShape = (ssRect, ssCross, ssEllipse);

  TCVTOOLMorphOp = (moErode, moDilate, moOpen, moClose, moGradient,
    moTophat, moBlackhat);

  TCVTOOLByteArray = array of Byte;

  { A structuring element: Width by Height mask, 1 marks a member, and the
    anchor cell that is placed on the output pixel. }
  TCVTOOLStructElement = record
    Width: Integer;
    Height: Integer;
    AnchorX: Integer;
    AnchorY: Integer;
    Mask: TCVTOOLByteArray;
  end;

{ Element of the requested shape. Anchors below zero become width/2 and
  height/2; an anchor outside the element raises EArgumentException. }
function StructElement(const Shape: TCVTOOLStructShape; const Width,
  Height: Integer; const AnchorX, AnchorY: Integer): TCVTOOLStructElement;

function StructElementRect(const Width, Height: Integer;
  const AnchorX, AnchorY: Integer): TCVTOOLStructElement;

function StructElementCross(const Size, AnchorX, AnchorY: Integer):
  TCVTOOLStructElement;

function StructElementEllipse(const Width, Height: Integer;
  const AnchorX, AnchorY: Integer): TCVTOOLStructElement;

{ Element whose members are the non zero pixels of Mask, anchor at the centre. }
function StructElementFromPlane(const Mask: TRasterPlane8;
  const AnchorX, AnchorY: Integer): TCVTOOLStructElement;

function StructElementMemberCount(const Elem: TCVTOOLStructElement): Integer;

{ Erosion and dilation of Src into Dst, Dst resized to the source size. An
  empty source collapses Dst to 0x0. Border defaults to bmConstant, upstream's
  morphologyDefaultBorderValue, where outside taps do not vote. }
procedure ErodePlaneTo(const Src, Dst: TRasterPlane8;
  const Elem: TCVTOOLStructElement; const Iterations: Integer;
  const Border: TCVTOOLBorderMode);

function ErodePlane(const Src: TRasterPlane8;
  const Elem: TCVTOOLStructElement; const Iterations: Integer;
  const Border: TCVTOOLBorderMode): TRasterPlane8;

procedure DilatePlaneTo(const Src, Dst: TRasterPlane8;
  const Elem: TCVTOOLStructElement; const Iterations: Integer;
  const Border: TCVTOOLBorderMode);

function DilatePlane(const Src: TRasterPlane8;
  const Elem: TCVTOOLStructElement; const Iterations: Integer;
  const Border: TCVTOOLBorderMode): TRasterPlane8;

{ The seven morphologyEx operators. Src and Dst may be the same plane. }
procedure MorphologyExPlaneTo(const Src, Dst: TRasterPlane8;
  const Op: TCVTOOLMorphOp; const Elem: TCVTOOLStructElement;
  const Iterations: Integer; const Border: TCVTOOLBorderMode);

function MorphologyExPlane(const Src: TRasterPlane8; const Op: TCVTOOLMorphOp;
  const Elem: TCVTOOLStructElement; const Iterations: Integer;
  const Border: TCVTOOLBorderMode): TRasterPlane8;

{ Raster convenience overloads. The three colour channels are processed
  independently and alpha is copied. }
procedure MorphologyExRasterTo(const Src, Dst: TMRaster;
  const Op: TCVTOOLMorphOp; const Elem: TCVTOOLStructElement;
  const Iterations: Integer);

function MorphologyExRaster(const Src: TMRaster; const Op: TCVTOOLMorphOp;
  const Elem: TCVTOOLStructElement; const Iterations: Integer): TMRaster;

implementation

type
  TCVTOOLIntArray = array of Integer;

function RoundHalfEvenNonNeg(const X: Double): Integer;
var
  F, Frac: Double;
begin
  F := Floor(X);
  Frac := X - F;
  if Frac > 0.5 then
      Result := Trunc(F) + 1
  else if Frac < 0.5 then
      Result := Trunc(F)
  else if (Trunc(F) and 1) = 1 then
      Result := Trunc(F) + 1
  else
      Result := Trunc(F);
end;

function AnchorValue(const V, Size: Integer): Integer;
begin
  if V < 0 then
      Result := Size div 2
  else
      Result := V;
  if (Result < 0) or (Result >= Size) then
      raise EArgumentException.CreateFmt(
        'structuring element anchor %d is outside 0 .. %d', [Result, Size - 1]);
end;

function StructElement(const Shape: TCVTOOLStructShape; const Width,
  Height: Integer; const AnchorX, AnchorY: Integer): TCVTOOLStructElement;
var
  S: TCVTOOLStructShape;
  I, J, R, C, DY, DX, J1, J2: Integer;
  InvR2: Double;
begin
  if (Width <= 0) or (Height <= 0) then
      raise EArgumentException.CreateFmt(
        'structuring element size %d x %d is not positive', [Width, Height]);

  Result.Width := Width;
  Result.Height := Height;
  Result.AnchorX := AnchorValue(AnchorX, Width);
  Result.AnchorY := AnchorValue(AnchorY, Height);
  SetLength(Result.Mask, Width * Height);
  for I := 0 to Length(Result.Mask) - 1 do
      Result.Mask[I] := 0;

  S := Shape;
  if (Width = 1) and (Height = 1) then
      S := ssRect;

  if S = ssEllipse then
    begin
      R := Height div 2;
      C := Width div 2;
      if R > 0 then
          InvR2 := 1.0 / (R * R)
      else
          InvR2 := 0.0;
    end
  else
    begin
      R := 0;
      C := 0;
      InvR2 := 0.0;
    end;

  for I := 0 to Height - 1 do
    begin
      J1 := 0;
      J2 := 0;
      if (S = ssRect) or ((S = ssCross) and (I = Result.AnchorY)) then
        begin
          J1 := 0;
          J2 := Width;
        end
      else if S = ssCross then
        begin
          J1 := Result.AnchorX;
          J2 := J1 + 1;
        end
      else
        begin
          DY := I - R;
          if Abs(DY) <= R then
            begin
              DX := RoundHalfEvenNonNeg(C * Sqrt((R * R - DY * DY) * InvR2));
              J1 := C - DX;
              if J1 < 0 then
                  J1 := 0;
              J2 := C + DX + 1;
              if J2 > Width then
                  J2 := Width;
            end;
        end;
      for J := J1 to J2 - 1 do
          Result.Mask[I * Width + J] := 1;
    end;
end;

function StructElementRect(const Width, Height: Integer;
  const AnchorX, AnchorY: Integer): TCVTOOLStructElement;
begin
  Result := StructElement(ssRect, Width, Height, AnchorX, AnchorY);
end;

function StructElementCross(const Size, AnchorX, AnchorY: Integer):
  TCVTOOLStructElement;
begin
  Result := StructElement(ssCross, Size, Size, AnchorX, AnchorY);
end;

function StructElementEllipse(const Width, Height: Integer;
  const AnchorX, AnchorY: Integer): TCVTOOLStructElement;
begin
  Result := StructElement(ssEllipse, Width, Height, AnchorX, AnchorY);
end;

function StructElementFromPlane(const Mask: TRasterPlane8;
  const AnchorX, AnchorY: Integer): TCVTOOLStructElement;
var
  X, Y: Integer;
begin
  if (Mask = nil) or (Mask.Width <= 0) or (Mask.Height <= 0) then
      raise EArgumentException.Create('structuring element mask is empty');

  Result.Width := Mask.Width;
  Result.Height := Mask.Height;
  Result.AnchorX := AnchorValue(AnchorX, Mask.Width);
  Result.AnchorY := AnchorValue(AnchorY, Mask.Height);
  SetLength(Result.Mask, Mask.Width * Mask.Height);
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
        if Mask.Pixel[X, Y] <> 0 then
            Result.Mask[Y * Mask.Width + X] := 1
        else
            Result.Mask[Y * Mask.Width + X] := 0;
end;

function StructElementMemberCount(const Elem: TCVTOOLStructElement): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to Length(Elem.Mask) - 1 do
      if Elem.Mask[I] <> 0 then
          Inc(Result);
end;

procedure ValidateElement(const Elem: TCVTOOLStructElement);
begin
  if (Elem.Width <= 0) or (Elem.Height <= 0) then
      raise EArgumentException.CreateFmt(
        'structuring element size %d x %d is not positive',
        [Elem.Width, Elem.Height]);
  if Length(Elem.Mask) <> Elem.Width * Elem.Height then
      raise EArgumentException.CreateFmt(
        'structuring element mask length %d does not match %d x %d',
        [Length(Elem.Mask), Elem.Width, Elem.Height]);
  if (Elem.AnchorX < 0) or (Elem.AnchorX >= Elem.Width) or
    (Elem.AnchorY < 0) or (Elem.AnchorY >= Elem.Height) then
      raise EArgumentException.CreateFmt(
        'structuring element anchor %d,%d is outside the element',
        [Elem.AnchorX, Elem.AnchorY]);
  if StructElementMemberCount(Elem) = 0 then
      raise EArgumentException.Create(
        'structuring element has no member');
end;

procedure CollectTaps(const Elem: TCVTOOLStructElement;
  out TapsX, TapsY: TCVTOOLIntArray);
var
  X, Y, N: Integer;
begin
  SetLength(TapsX, StructElementMemberCount(Elem));
  SetLength(TapsY, Length(TapsX));
  N := 0;
  for Y := 0 to Elem.Height - 1 do
    for X := 0 to Elem.Width - 1 do
        if Elem.Mask[Y * Elem.Width + X] <> 0 then
          begin
            TapsX[N] := X;
            TapsY[N] := Y;
            Inc(N);
          end;
end;

procedure ApplyOne(const Src, Dst: TRasterPlane8;
  const TapsX, TapsY: TCVTOOLIntArray;
  const AnchorX, AnchorY: Integer; const Erode: Boolean;
  const Border: TCVTOOLBorderMode);
var
  W, H, X, Y, K, SX, SY: Integer;
  Best, V: Byte;
begin
  W := Src.Width;
  H := Src.Height;
  Dst.SetSize(W, H, 0);
  if (W <= 0) or (H <= 0) then
      Exit;

  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        if Erode then
            Best := 255
        else
            Best := 0;
        for K := 0 to Length(TapsX) - 1 do
          begin
            SX := X - AnchorX + TapsX[K];
            SY := Y - AnchorY + TapsY[K];
            if Border = bmConstant then
              begin
                if (SX < 0) or (SX >= W) or (SY < 0) or (SY >= H) then
                    Continue;
              end
            else
              begin
                SX := CVTOOLBorderIndex(SX, W, Border);
                SY := CVTOOLBorderIndex(SY, H, Border);
              end;
            V := Src.ScanLine[SY][SX];
            if Erode then
              begin
                if V < Best then
                    Best := V;
              end
            else
              begin
                if V > Best then
                    Best := V;
              end;
          end;
        Dst.ScanLine[Y][X] := Best;
      end;
end;

procedure MorphOnePlaneTo(const Src, Dst: TRasterPlane8;
  const Elem: TCVTOOLStructElement; const Erode: Boolean;
  const Iterations: Integer; const Border: TCVTOOLBorderMode);
var
  TapsX, TapsY: TCVTOOLIntArray;
  A, B, Cur, Tmp: TRasterPlane8;
  I: Integer;
begin
  if Iterations < 0 then
      raise EArgumentException.CreateFmt(
        'morphology iteration count %d is negative', [Iterations]);

  if Dst = nil then
      Exit;

  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;

  if Iterations = 0 then
    begin
      Dst.Assign(Src);
      Exit;
    end;

  ValidateElement(Elem);
  CollectTaps(Elem, TapsX, TapsY);

  if Src = Dst then
    begin
      Tmp := TRasterPlane8.Create;
      try
        MorphOnePlaneTo(Src, Tmp, Elem, Erode, Iterations, Border);
        Dst.Assign(Tmp);
      finally
        DisposeObject(Tmp);
      end;
      Exit;
    end;

  if Iterations = 1 then
    begin
      ApplyOne(Src, Dst, TapsX, TapsY, Elem.AnchorX, Elem.AnchorY, Erode,
        Border);
      Exit;
    end;

  A := TRasterPlane8.Create;
  B := TRasterPlane8.Create;
  try
    ApplyOne(Src, A, TapsX, TapsY, Elem.AnchorX, Elem.AnchorY, Erode, Border);
    Cur := A;
    for I := 2 to Iterations do
      begin
        if Cur = A then
          begin
            ApplyOne(A, B, TapsX, TapsY, Elem.AnchorX, Elem.AnchorY, Erode,
              Border);
            Cur := B;
          end
        else
          begin
            ApplyOne(B, A, TapsX, TapsY, Elem.AnchorX, Elem.AnchorY, Erode,
              Border);
            Cur := A;
          end;
      end;
    Dst.Assign(Cur);
  finally
    DisposeObject(A);
    DisposeObject(B);
  end;
end;

procedure ErodePlaneTo(const Src, Dst: TRasterPlane8;
  const Elem: TCVTOOLStructElement; const Iterations: Integer;
  const Border: TCVTOOLBorderMode);
begin
  MorphOnePlaneTo(Src, Dst, Elem, True, Iterations, Border);
end;

function ErodePlane(const Src: TRasterPlane8;
  const Elem: TCVTOOLStructElement; const Iterations: Integer;
  const Border: TCVTOOLBorderMode): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    ErodePlaneTo(Src, Result, Elem, Iterations, Border);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure DilatePlaneTo(const Src, Dst: TRasterPlane8;
  const Elem: TCVTOOLStructElement; const Iterations: Integer;
  const Border: TCVTOOLBorderMode);
begin
  MorphOnePlaneTo(Src, Dst, Elem, False, Iterations, Border);
end;

function DilatePlane(const Src: TRasterPlane8;
  const Elem: TCVTOOLStructElement; const Iterations: Integer;
  const Border: TCVTOOLBorderMode): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    DilatePlaneTo(Src, Result, Elem, Iterations, Border);
  except
    DisposeObject(Result);
    raise;
  end;
end;

function SatSub(const A, B: Byte): Byte;
begin
  if A <= B then
      Result := 0
  else
      Result := A - B;
end;

procedure MorphologyExPlaneTo(const Src, Dst: TRasterPlane8;
  const Op: TCVTOOLMorphOp; const Elem: TCVTOOLStructElement;
  const Iterations: Integer; const Border: TCVTOOLBorderMode);
var
  Work, TmpA, TmpB: TRasterPlane8;
  X, Y, W, H: Integer;
begin
  if Dst = nil then
      Exit;

  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;

  if Iterations < 0 then
      raise EArgumentException.CreateFmt(
        'morphology iteration count %d is negative', [Iterations]);
  ValidateElement(Elem);

  Work := TRasterPlane8.Create;
  try
    case Op of
      moErode:
          ErodePlaneTo(Src, Work, Elem, Iterations, Border);
      moDilate:
          DilatePlaneTo(Src, Work, Elem, Iterations, Border);
      moOpen:
          begin
            TmpA := TRasterPlane8.Create;
            try
              ErodePlaneTo(Src, TmpA, Elem, Iterations, Border);
              DilatePlaneTo(TmpA, Work, Elem, Iterations, Border);
            finally
              DisposeObject(TmpA);
            end;
          end;
      moClose:
          begin
            TmpA := TRasterPlane8.Create;
            try
              DilatePlaneTo(Src, TmpA, Elem, Iterations, Border);
              ErodePlaneTo(TmpA, Work, Elem, Iterations, Border);
            finally
              DisposeObject(TmpA);
            end;
          end;
      moGradient:
          begin
            TmpA := TRasterPlane8.Create;
            TmpB := TRasterPlane8.Create;
            try
              DilatePlaneTo(Src, TmpA, Elem, Iterations, Border);
              ErodePlaneTo(Src, TmpB, Elem, Iterations, Border);
              Work.SetSize(Src.Width, Src.Height, 0);
              W := Src.Width;
              H := Src.Height;
              for Y := 0 to H - 1 do
                for X := 0 to W - 1 do
                    Work.ScanLine[Y][X] :=
                      SatSub(TmpA.ScanLine[Y][X], TmpB.ScanLine[Y][X]);
            finally
              DisposeObject(TmpA);
              DisposeObject(TmpB);
            end;
          end;
      moTophat:
          begin
            TmpA := TRasterPlane8.Create;
            try
              ErodePlaneTo(Src, TmpA, Elem, Iterations, Border);
              DilatePlaneTo(TmpA, Work, Elem, Iterations, Border);
              W := Src.Width;
              H := Src.Height;
              for Y := 0 to H - 1 do
                for X := 0 to W - 1 do
                    Work.ScanLine[Y][X] :=
                      SatSub(Src.ScanLine[Y][X], Work.ScanLine[Y][X]);
            finally
              DisposeObject(TmpA);
            end;
          end;
      moBlackhat:
          begin
            TmpA := TRasterPlane8.Create;
            try
              DilatePlaneTo(Src, TmpA, Elem, Iterations, Border);
              ErodePlaneTo(TmpA, Work, Elem, Iterations, Border);
              W := Src.Width;
              H := Src.Height;
              for Y := 0 to H - 1 do
                for X := 0 to W - 1 do
                    Work.ScanLine[Y][X] :=
                      SatSub(Work.ScanLine[Y][X], Src.ScanLine[Y][X]);
            finally
              DisposeObject(TmpA);
            end;
          end;
    else
      raise EArgumentException.Create('unknown morphology operator');
    end;

    Dst.Assign(Work);
  finally
    DisposeObject(Work);
  end;
end;

function MorphologyExPlane(const Src: TRasterPlane8; const Op: TCVTOOLMorphOp;
  const Elem: TCVTOOLStructElement; const Iterations: Integer;
  const Border: TCVTOOLBorderMode): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    MorphologyExPlaneTo(Src, Result, Op, Elem, Iterations, Border);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure MorphologyExRasterTo(const Src, Dst: TMRaster;
  const Op: TCVTOOLMorphOp; const Elem: TCVTOOLStructElement;
  const Iterations: Integer);
var
  SrcPlane, PlaneR, PlaneG, PlaneB: TRasterPlane8;
  Tmp: TMRaster;
  X, Y: Integer;
begin
  if Dst = nil then
      Exit;

  if Src = Dst then
    begin
      Tmp := TMRaster.Create;
      try
        MorphologyExRasterTo(Src, Tmp, Op, Elem, Iterations);
        Dst.Assign(Tmp);
      finally
        DisposeObject(Tmp);
      end;
      Exit;
    end;

  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Dst.SetSize(0, 0, RColor(0, 0, 0, 0));
      Exit;
    end;

  SrcPlane := TRasterPlane8.Create;
  PlaneR := TRasterPlane8.Create;
  PlaneG := TRasterPlane8.Create;
  PlaneB := TRasterPlane8.Create;
  try
    SrcPlane.BuildFromChannel(Src, mpR);
    MorphologyExPlaneTo(SrcPlane, PlaneR, Op, Elem, Iterations, bmConstant);
    SrcPlane.BuildFromChannel(Src, mpG);
    MorphologyExPlaneTo(SrcPlane, PlaneG, Op, Elem, Iterations, bmConstant);
    SrcPlane.BuildFromChannel(Src, mpB);
    MorphologyExPlaneTo(SrcPlane, PlaneB, Op, Elem, Iterations, bmConstant);

    Dst.SetSize(Src.Width, Src.Height, RColor(0, 0, 0, 0));
    for Y := 0 to Dst.Height - 1 do
      for X := 0 to Dst.Width - 1 do
          Dst.Pixel[X, Y] := RColor(PlaneR.Pixel[X, Y], PlaneG.Pixel[X, Y],
            PlaneB.Pixel[X, Y], TRColorEntry(Src.Pixel[X, Y]).A);
  finally
    DisposeObject(SrcPlane);
    DisposeObject(PlaneR);
    DisposeObject(PlaneG);
    DisposeObject(PlaneB);
  end;
end;

function MorphologyExRaster(const Src: TMRaster; const Op: TCVTOOLMorphOp;
  const Elem: TCVTOOLStructElement; const Iterations: Integer): TMRaster;
begin
  Result := TMRaster.Create;
  try
    MorphologyExRasterTo(Src, Result, Op, Elem, Iterations);
  except
    DisposeObject(Result);
    raise;
  end;
end;

end.
