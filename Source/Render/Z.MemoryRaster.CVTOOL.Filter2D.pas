{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : arbitrary 2D filter kernels (filter2D).              * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/filter.dispatch.cpp and filter.simd.hpp,* }
{ * the 8-bit single-channel Filter2D path. The kernel is applied as correlation,* }
{ * not convolution: dst(x,y) = sum(K(kx,ky) * Src(x+kx-anchorX, y+ky-anchorY)). * }
{ *                                                                              * }
{ * Why this unit exists                                                         * }
{ * Blur, Gaussian and Deriv cover the common fixed kernels. Registration,       * }
{ * sharpening and small learned kernels need an arbitrary rectangular matrix,   * }
{ * which the library did not expose.                                            * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ * - Kernel is row-major Double data, Width/Height explicit. -1 anchor means    * }
{ *   the centre pixel, matching OpenCV Point(-1,-1).                            * }
{ * - Default border is reflect101, OpenCV BORDER_DEFAULT. All TCVTOOLBorderMode * }
{ *   values are accepted; bmConstant uses BorderValue.                          * }
{ * - The sum is accumulated in Double, Delta is added, then round-half-even     * }
{ *   and saturation to 0..255. Integer kernels on integer pixels are exact.     * }
{ * - Src and Dst may alias; an internal clone keeps reads stable.               * }
{ * - Raster wrappers apply the same kernel to R, G, B and A independently.      * }
{ *                                                                              * }
{ * Deviations, deliberate and visible in the output                             * }
{ * - Only 8-bit single-channel planes and the raster wrapper. No ddepth, no     * }
{ *   separable row/column optimisation, no fixed-point bit-exact kernel path.   * }
{ * - The kernel is correlation, not a flipped convolution. This matches         * }
{ *   filter2D; callers that need convolution must flip the kernel themselves.   * }
{ * - Dst size always equals Src size. There is no ROI or anchor offset.         * }
{ *                                                                              * }
{ * Determinism                                                                  * }
{ * - All arithmetic is local; no random state, no wall clock, no thread order.  * }
{ * - Border taps reuse CVTOOLBorderTap from Remap, so reflect/wrap edge pixels  * }
{ *   follow the same rules as warp and remap.                                   * }
{ *                                                                              * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Filter2D;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Remap;

type
  { Row-major 2D kernel. AnchorX/AnchorY are the kernel element that lands on
    the source pixel being written; -1 is resolved to the centre by
    CVTOOLMakeFilter2DKernel. Data has Width*Height elements. }
  TCVTOOLFilter2DKernel = record
    Width, Height, AnchorX, AnchorY: Integer;
    Data: array of Double;
  end;

{ Builds a validated kernel. Values must contain exactly Width*Height numbers.
  AnchorX/AnchorY = -1 selects Width div 2 / Height div 2. }
function CVTOOLMakeFilter2DKernel(const Width, Height: Integer;
  const Values: array of Double; const AnchorX: Integer = -1;
  const AnchorY: Integer = -1): TCVTOOLFilter2DKernel;

{ Filter2D plane entry points. The destination is resized to the source size.
  A nil or empty source produces 0 x 0. Invalid kernels raise EArgumentException.
  The kernel is correlation, matching cv::filter2D. }
procedure Filter2DPlaneTo(const Src, Dst: TRasterPlane8;
  const Kernel: TCVTOOLFilter2DKernel;
  const Border: TCVTOOLBorderMode = bmReflect101;
  const BorderValue: Byte = 0; const Delta: Double = 0.0);

function Filter2DPlane(const Src: TRasterPlane8;
  const Kernel: TCVTOOLFilter2DKernel;
  const Border: TCVTOOLBorderMode = bmReflect101;
  const BorderValue: Byte = 0; const Delta: Double = 0.0): TRasterPlane8;

{ Raster wrappers: every channel is filtered with the same kernel and Delta;
  the border colour is applied per channel. Alpha is filtered like RGB. }
procedure Filter2DRasterTo(const Src, Dst: TMRaster;
  const Kernel: TCVTOOLFilter2DKernel;
  const Border: TCVTOOLBorderMode = bmReflect101;
  const BorderColor: TRColor = 0; const Delta: Double = 0.0);

function Filter2DRaster(const Src: TMRaster;
  const Kernel: TCVTOOLFilter2DKernel;
  const Border: TCVTOOLBorderMode = bmReflect101;
  const BorderColor: TRColor = 0; const Delta: Double = 0.0): TMRaster;

implementation

function CVTOOLMakeFilter2DKernel(const Width, Height: Integer;
  const Values: array of Double; const AnchorX: Integer = -1;
  const AnchorY: Integer = -1): TCVTOOLFilter2DKernel;
var
  I, Count: Integer;
begin
  if (Width <= 0) or (Height <= 0) then
      raise EArgumentException.CreateFmt(
        'CVTOOLMakeFilter2DKernel: invalid size %dx%d', [Width, Height]);
  Count := Width * Height;
  if Length(Values) <> Count then
      raise EArgumentException.CreateFmt(
        'CVTOOLMakeFilter2DKernel: expected %d values, got %d',
        [Count, Length(Values)]);

  Result.Width := Width;
  Result.Height := Height;
  if AnchorX < 0 then
      Result.AnchorX := Width div 2
  else
      Result.AnchorX := AnchorX;
  if AnchorY < 0 then
      Result.AnchorY := Height div 2
  else
      Result.AnchorY := AnchorY;
  if (Result.AnchorX >= Width) or (Result.AnchorY >= Height) then
      raise EArgumentException.Create(
        'CVTOOLMakeFilter2DKernel: anchor outside kernel');

  SetLength(Result.Data, Count);
  for I := 0 to Count - 1 do
      Result.Data[I] := Values[I];
end;

procedure Filter2DPlaneTo(const Src, Dst: TRasterPlane8;
  const Kernel: TCVTOOLFilter2DKernel;
  const Border: TCVTOOLBorderMode;
  const BorderValue: Byte; const Delta: Double);
var
  Work, ReadSrc: TRasterPlane8;
  W, H, X, Y, KX, KY, KW, KH, AX, AY, X0, X1, Y0, Y1, Xo: Integer;
  DstRow, SrcRow: PByte;
  Rows: array of PByte;
  KD: array of Double;
  Ko, I: Integer;
  InteriorX, InteriorY: Boolean;
  SX, SY: Int64;
  Sum: Double;
  V: Int64;
begin
  if Dst = nil then
      Exit;

  if (Src = nil) or Src.IsEmpty then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;

  if (Kernel.Width <= 0) or (Kernel.Height <= 0) then
      raise EArgumentException.Create(
        'Filter2DPlaneTo: empty kernel');
  if Length(Kernel.Data) <> Kernel.Width * Kernel.Height then
      raise EArgumentException.Create(
        'Filter2DPlaneTo: kernel data length does not match size');
  if (Kernel.AnchorX < 0) or (Kernel.AnchorX >= Kernel.Width) or
    (Kernel.AnchorY < 0) or (Kernel.AnchorY >= Kernel.Height) then
      raise EArgumentException.Create(
        'Filter2DPlaneTo: anchor outside kernel');

  Work := nil;
  ReadSrc := Src;
  if Src = Dst then
    begin
      Work := Src.Clone;
      ReadSrc := Work;
    end;
  try
    W := ReadSrc.Width;
    H := ReadSrc.Height;
    KW := Kernel.Width;
    KH := Kernel.Height;
    AX := Kernel.AnchorX;
    AY := Kernel.AnchorY;
    Dst.SetSize(W, H, 0);

    { The window fits inside the frame on [X0, X1) by [Y0, Y1). Everywhere else
      at least one tap comes from the border policy. Splitting the two paths
      matters: a 31x31 Gabor over a 256 square is 250 million taps, and the
      border function alone is a bounds check plus a case per tap. The interior
      path reads the source rows once per output row and indexes straight into
      the pixel array. }
    X0 := AX;
    X1 := W - (KW - 1 - AX);
    Y0 := AY;
    Y1 := H - (KH - 1 - AY);

    SetLength(Rows, KH);
    SetLength(KD, KW * KH);
    for I := 0 to KW * KH - 1 do
        KD[I] := Kernel.Data[I];
    for Y := 0 to H - 1 do
      begin
        DstRow := Dst.ScanLine[Y];
        InteriorY := (Y >= Y0) and (Y < Y1);
        if InteriorY then
          for KY := 0 to KH - 1 do
              Rows[KY] := ReadSrc.ScanLine[Y + KY - AY];
        for X := 0 to W - 1 do
          begin
            Sum := Delta;
            InteriorX := InteriorY and (X >= X0) and (X < X1);
            if InteriorX then
              begin
                Xo := X - AX;
                for KY := 0 to KH - 1 do
                  begin
                    SrcRow := Rows[KY];
                    Ko := KY * KW;
                    for KX := 0 to KW - 1 do
                        Sum := Sum + KD[Ko + KX] * SrcRow[Xo + KX];
                  end;
              end
            else
              begin
                for KY := 0 to KH - 1 do
                  begin
                    SY := Int64(Y) + KY - AY;
                    Ko := KY * KW;
                    for KX := 0 to KW - 1 do
                      begin
                        SX := Int64(X) + KX - AX;
                        Sum := Sum + KD[Ko + KX] *
                          CVTOOLBorderTap(ReadSrc, SX, SY, Border, BorderValue);
                      end;
                  end;
              end;
            V := CVTOOLRoundHalfEven(Sum);
            if V < 0 then
                V := 0
            else if V > 255 then
                V := 255;
            DstRow[X] := Byte(V);
          end;
      end;
  finally
    Rows := nil;
    KD := nil;
    if Work <> nil then
        DisposeObject(Work);
  end;
end;
function Filter2DPlane(const Src: TRasterPlane8;
  const Kernel: TCVTOOLFilter2DKernel;
  const Border: TCVTOOLBorderMode;
  const BorderValue: Byte; const Delta: Double): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    Filter2DPlaneTo(Src, Result, Kernel, Border, BorderValue, Delta);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure Filter2DRasterTo(const Src, Dst: TMRaster;
  const Kernel: TCVTOOLFilter2DKernel;
  const Border: TCVTOOLBorderMode;
  const BorderColor: TRColor; const Delta: Double);
var
  Work, ReadSrc: TMRaster;
  SrcPlane, PlaneR, PlaneG, PlaneB, PlaneA: TRasterPlane8;
  BorderEntry: TRColorEntry;
  X, Y: Integer;
begin
  if Dst = nil then
      Exit;

  Work := nil;
  ReadSrc := Src;
  if (Src <> nil) and (Src = Dst) then
    begin
      Work := Src.Clone;
      ReadSrc := Work;
    end;
  try
    if (ReadSrc = nil) or (ReadSrc.Width <= 0) or (ReadSrc.Height <= 0) then
      begin
        Dst.SetSize(0, 0, RColor(0, 0, 0, 0));
        Exit;
      end;

    BorderEntry := TRColorEntry(BorderColor);
    SrcPlane := TRasterPlane8.Create;
    PlaneR := TRasterPlane8.Create;
    PlaneG := TRasterPlane8.Create;
    PlaneB := TRasterPlane8.Create;
    PlaneA := TRasterPlane8.Create;
    try
      SrcPlane.BuildFromChannel(ReadSrc, mpR);
      Filter2DPlaneTo(SrcPlane, PlaneR, Kernel, Border, BorderEntry.R, Delta);
      SrcPlane.BuildFromChannel(ReadSrc, mpG);
      Filter2DPlaneTo(SrcPlane, PlaneG, Kernel, Border, BorderEntry.G, Delta);
      SrcPlane.BuildFromChannel(ReadSrc, mpB);
      Filter2DPlaneTo(SrcPlane, PlaneB, Kernel, Border, BorderEntry.B, Delta);
      SrcPlane.BuildFromChannel(ReadSrc, mpA);
      Filter2DPlaneTo(SrcPlane, PlaneA, Kernel, Border, BorderEntry.A, Delta);

      Dst.SetSize(ReadSrc.Width, ReadSrc.Height, RColor(0, 0, 0, 0));
      for Y := 0 to Dst.Height - 1 do
        for X := 0 to Dst.Width - 1 do
            Dst.Pixel[X, Y] := RColor(PlaneR.Pixel[X, Y], PlaneG.Pixel[X, Y],
              PlaneB.Pixel[X, Y], PlaneA.Pixel[X, Y]);
    finally
      DisposeObject(SrcPlane);
      DisposeObject(PlaneR);
      DisposeObject(PlaneG);
      DisposeObject(PlaneB);
      DisposeObject(PlaneA);
    end;
  finally
    if Work <> nil then
        DisposeObject(Work);
  end;
end;

function Filter2DRaster(const Src: TMRaster;
  const Kernel: TCVTOOLFilter2DKernel;
  const Border: TCVTOOLBorderMode;
  const BorderColor: TRColor; const Delta: Double): TMRaster;
begin
  Result := TMRaster.Create;
  try
    Filter2DRasterTo(Src, Result, Kernel, Border, BorderColor, Delta);
  except
    DisposeObject(Result);
    raise;
  end;
end;

end.
