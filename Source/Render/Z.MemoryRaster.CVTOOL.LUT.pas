{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : 8-bit 256-entry lookup table transforms.             * }
{ *                                                                              * }
{ * Source of truth: modules/core/src/lut.cpp                                    * }
{ *   LUT (line ~230), LUT8u (line ~180). The public contract is a pure byte     * }
{ *   map: Dst(x,y) = Table[Src(x,y)]. No interpolation, no multi-table per      * }
{ *   channel and no 16-bit/float inputs.                                        * }
{ *                                                                              * }
{ * Plane semantics                                                              * }
{ * - LUTPlaneTo resizes Dst to Src unless the two objects are the same plane;   * }
{ *   the table lookup is safe in place because one byte is read and written per * }
{ *   pixel. Nil or empty Src collapses Dst to 0x0.                              * }
{ * - Raster wrappers apply the same table to red, green and blue and copy       * }
{ *   alpha unchanged. Multi-channel OpenCV LUT applies one table to every       * }
{ *   channel, but alpha is deliberately excluded here because a byte map        * }
{ *   usually encodes luminance or a colour ramp and would otherwise make the    * }
{ *   image translucent.                                                         * }
{ *                                                                              * }
{ * Why this unit exists                                                         * }
{ * - Histogram exposes equalisation and normalisation LUTs, but no general      * }
{ *   caller-supplied map. OpenCV users routinely build a 256-byte table once    * }
{ *   and apply it to many frames; this unit is that missing primitive.          * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.LUT;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base;

type
  TCVTOOLLUT = array [0..255] of Byte;

function CVTOOLIdentityLUT: TCVTOOLLUT;
function CVTOOLInvertLUT: TCVTOOLLUT;

procedure LUTPlaneTo(const Src, Dst: TRasterPlane8; const Table: TCVTOOLLUT);
function LUTPlane(const Src: TRasterPlane8; const Table: TCVTOOLLUT): TRasterPlane8;

procedure LUTRasterTo(const Src, Dst: TMRaster; const Table: TCVTOOLLUT);
function LUTRaster(const Src: TMRaster; const Table: TCVTOOLLUT): TMRaster;

implementation

function CVTOOLIdentityLUT: TCVTOOLLUT;
var
  I: Integer;
begin
  for I := 0 to 255 do
      Result[I] := Byte(I);
end;

function CVTOOLInvertLUT: TCVTOOLLUT;
var
  I: Integer;
begin
  for I := 0 to 255 do
      Result[I] := Byte(255 - I);
end;

procedure LUTPlaneTo(const Src, Dst: TRasterPlane8; const Table: TCVTOOLLUT);
var
  X, Y: Integer;
begin
  if Dst = nil then
      Exit;
  if (Src = nil) or Src.IsEmpty then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;
  if Dst <> Src then
      Dst.SetSize(Src.Width, Src.Height, 0);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        Dst.Pixel[X, Y] := Table[Src.Pixel[X, Y]];
end;

function LUTPlane(const Src: TRasterPlane8; const Table: TCVTOOLLUT): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    LUTPlaneTo(Src, Result, Table);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure LUTRasterTo(const Src, Dst: TMRaster; const Table: TCVTOOLLUT);
var
  X, Y: Integer;
  SrcRow, DstRow: PRColorArray;
  C: TRColor;
begin
  if Dst = nil then
      Exit;
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;
  if Dst <> Src then
      Dst.SetSize(Src.Width, Src.Height);
  for Y := 0 to Src.Height - 1 do
    begin
      SrcRow := Src.ScanLine[Y];
      DstRow := Dst.ScanLine[Y];
      for X := 0 to Src.Width - 1 do
        begin
          C := SrcRow^[X];
          DstRow^[X] := TRColor(Cardinal(Table[Byte(C and $FF)]) or
            (Cardinal(Table[Byte((C shr 8) and $FF)]) shl 8) or
            (Cardinal(Table[Byte((C shr 16) and $FF)]) shl 16) or
            (Cardinal(C) and $FF000000));
        end;
    end;
end;

function LUTRaster(const Src: TMRaster; const Table: TCVTOOLLUT): TMRaster;
begin
  Result := TMRaster.Create;
  try
    LUTRasterTo(Src, Result, Table);
  except
    DisposeObject(Result);
    raise;
  end;
end;

end.
