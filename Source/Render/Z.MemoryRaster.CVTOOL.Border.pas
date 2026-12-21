{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : copyMakeBorder for 8-bit planes and rasters.         * }
{ *                                                                              * }
{ * Source of truth: modules/core/src/copy.cpp                                   * }
{ *   copyMakeBorder (line ~180), borderInterpolate (line ~90). The public       * }
{ *   modes mirror OpenCV: constant, replicate, reflect, reflect101 and wrap.    * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ * - The destination is (Src.Width + Left + Right) by                           * }
{ *   (Src.Height + Top + Bottom). Margins must be non-negative; negative        * }
{ *   margins raise EArgumentException.                                          * }
{ * - Destination (x,y) samples source (x-Left, y-Top). In-range coordinates     * }
{ *   are copied exactly. Out-of-range coordinates are folded through            * }
{ *   CVTOOLBorderIndex for replicate/reflect/reflect101/wrap, or replaced by    * }
{ *   the caller's border value/colour for constant.                             * }
{ * - A nil or empty source collapses Dst to 0x0. Src=Dst is supported through   * }
{ *   a temporary image because the destination has different dimensions.        * }
{ * - Raster wrappers copy all four channels exactly; the constant border colour * }
{ *   includes its alpha. No colour conversion is performed.                     * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Border;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Remap;

procedure CopyMakeBorderPlaneTo(const Src, Dst: TRasterPlane8;
  const Left, Top, Right, Bottom: Integer;
  const Border: TCVTOOLBorderMode = bmReflect101;
  const BorderValue: Byte = 0);

function CopyMakeBorderPlane(const Src: TRasterPlane8;
  const Left, Top, Right, Bottom: Integer;
  const Border: TCVTOOLBorderMode = bmReflect101;
  const BorderValue: Byte = 0): TRasterPlane8;

procedure CopyMakeBorderRasterTo(const Src, Dst: TMRaster;
  const Left, Top, Right, Bottom: Integer;
  const Border: TCVTOOLBorderMode = bmReflect101;
  const BorderColor: TRColor = 0);

function CopyMakeBorderRaster(const Src: TMRaster;
  const Left, Top, Right, Bottom: Integer;
  const Border: TCVTOOLBorderMode = bmReflect101;
  const BorderColor: TRColor = 0): TMRaster;

implementation

procedure CheckMargins(const Left, Top, Right, Bottom: Integer);
begin
  if (Left < 0) or (Top < 0) or (Right < 0) or (Bottom < 0) then
      raise EArgumentException.CreateFmt(
        'CVTOOL copyMakeBorder: negative margin %d/%d/%d/%d',
        [Left, Top, Right, Bottom]);
end;

procedure CopyMakeBorderPlaneTo(const Src, Dst: TRasterPlane8;
  const Left, Top, Right, Bottom: Integer;
  const Border: TCVTOOLBorderMode; const BorderValue: Byte);
var
  Tmp: TRasterPlane8;
  DW, DH, X, Y, SX, SY, IX, IY: Integer;
begin
  if Dst = nil then
      Exit;
  if (Src = nil) or Src.IsEmpty then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;
  CheckMargins(Left, Top, Right, Bottom);
  DW := Src.Width + Left + Right;
  DH := Src.Height + Top + Bottom;

  Tmp := TRasterPlane8.Create;
  try
    Tmp.SetSize(DW, DH, 0);
    for Y := 0 to DH - 1 do
      for X := 0 to DW - 1 do
        begin
          SX := X - Left;
          SY := Y - Top;
          IX := CVTOOLBorderIndex(SX, Src.Width, Border);
          IY := CVTOOLBorderIndex(SY, Src.Height, Border);
          if (IX < 0) or (IY < 0) then
              Tmp.Pixel[X, Y] := BorderValue
          else
              Tmp.Pixel[X, Y] := Src.Pixel[IX, IY];
        end;
    Dst.SetSize(DW, DH, 0);
    for Y := 0 to DH - 1 do
      for X := 0 to DW - 1 do
          Dst.Pixel[X, Y] := Tmp.Pixel[X, Y];
  finally
    DisposeObject(Tmp);
  end;
end;

function CopyMakeBorderPlane(const Src: TRasterPlane8;
  const Left, Top, Right, Bottom: Integer;
  const Border: TCVTOOLBorderMode; const BorderValue: Byte): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    CopyMakeBorderPlaneTo(Src, Result, Left, Top, Right, Bottom, Border, BorderValue);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure CopyMakeBorderRasterTo(const Src, Dst: TMRaster;
  const Left, Top, Right, Bottom: Integer;
  const Border: TCVTOOLBorderMode; const BorderColor: TRColor);
var
  Tmp: TMRaster;
  DW, DH, X, Y, SX, SY, IX, IY: Integer;
begin
  if Dst = nil then
      Exit;
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;
  CheckMargins(Left, Top, Right, Bottom);
  DW := Src.Width + Left + Right;
  DH := Src.Height + Top + Bottom;

  Tmp := TMRaster.Create;
  try
    Tmp.SetSize(DW, DH);
    for Y := 0 to DH - 1 do
      for X := 0 to DW - 1 do
        begin
          SX := X - Left;
          SY := Y - Top;
          IX := CVTOOLBorderIndex(SX, Src.Width, Border);
          IY := CVTOOLBorderIndex(SY, Src.Height, Border);
          if (IX < 0) or (IY < 0) then
              Tmp.Pixel[X, Y] := BorderColor
          else
              Tmp.Pixel[X, Y] := Src.Pixel[IX, IY];
        end;
    Dst.SetSize(DW, DH);
    for Y := 0 to DH - 1 do
      for X := 0 to DW - 1 do
          Dst.Pixel[X, Y] := Tmp.Pixel[X, Y];
  finally
    DisposeObject(Tmp);
  end;
end;

function CopyMakeBorderRaster(const Src: TMRaster;
  const Left, Top, Right, Bottom: Integer;
  const Border: TCVTOOLBorderMode; const BorderColor: TRColor): TMRaster;
begin
  Result := TMRaster.Create;
  try
    CopyMakeBorderRasterTo(Src, Result, Left, Top, Right, Bottom, Border, BorderColor);
  except
    DisposeObject(Result);
    raise;
  end;
end;

end.
