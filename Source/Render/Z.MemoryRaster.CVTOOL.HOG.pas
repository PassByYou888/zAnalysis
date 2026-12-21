{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : HOG (histogram of oriented gradients) descriptor.    * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/hog.cpp and the HOGDescriptor layout    * }
{ * used by modules/objdetect. The port keeps the classical unsigned 9 bin       * }
{ * gradient histogram, cell grid and L2 Hys block normalization.                * }
{ *                                                                              * }
{ * Pipeline reproduced                                                          * }
{ *   1. central differences gx, gy with replicated borders;                     * }
{ *   2. gradient magnitude and unsigned orientation in [0, 180);                * }
{ *   3. bilinear vote into the two neighbouring orientation bins of the cell    * }
{ *      containing the pixel;                                                   * }
{ *   4. one L2 Hys normalized vector per block of BlockSize x BlockSize cells;  * }
{ *   5. blocks scanned top to bottom, left to right with BlockStride cells.     * }
{ *                                                                              * }
{ * Deviations from OpenCV:                                                      * }
{ *   - no spatial trilinear interpolation between neighbouring cells;           * }
{ *   - no Gaussian window or gamma correction before differentiation;           * }
{ *   - unsigned gradients and 9 bins only, no signed variant;                   * }
{ *   - the whole plane is described, the caller slices windows itself.          * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.HOG;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base;

type
  TCVTOOLHOGDescriptor = array of Single;

function HOGDescriptorLength(const SrcWidth, SrcHeight: Integer;
  const CellSize: Integer = 8;
  const BlockSize: Integer = 2;
  const BlockStride: Integer = 1;
  const Bins: Integer = 9): Integer;

function HOGDescriptorPlane(const Src: TRasterPlane8;
  const CellSize: Integer = 8;
  const BlockSize: Integer = 2;
  const BlockStride: Integer = 1;
  const Bins: Integer = 9;
  const L2HysThreshold: Double = 0.2): TCVTOOLHOGDescriptor;

{ Grid arithmetic behind every descriptor length: cells per side and blocks per
  side for the given cell/block/stride. False when the plate is too small for
  one block; the four outs are then zero. This was an implementation-private
  helper, which made the arithmetic untestable from a demo page; it is part of
  the contract now. }
function HOGGrid(const SrcWidth, SrcHeight, CellSize, BlockSize,
  BlockStride, Bins: Integer; out CellsX, CellsY, BlocksX, BlocksY: Integer): Boolean;

implementation

function HOGGrid(const SrcWidth, SrcHeight, CellSize, BlockSize,
  BlockStride, Bins: Integer; out CellsX, CellsY, BlocksX, BlocksY: Integer): Boolean;
begin
  CellsX := 0;
  CellsY := 0;
  BlocksX := 0;
  BlocksY := 0;
  Result := False;
  if (SrcWidth <= 0) or (SrcHeight <= 0) or (CellSize <= 0) or
    (BlockSize <= 0) or (BlockStride <= 0) or (Bins <= 0) then
      Exit;
  CellsX := SrcWidth div CellSize;
  CellsY := SrcHeight div CellSize;
  if (CellsX < BlockSize) or (CellsY < BlockSize) then
      Exit;
  BlocksX := (CellsX - BlockSize) div BlockStride + 1;
  BlocksY := (CellsY - BlockSize) div BlockStride + 1;
  Result := (BlocksX > 0) and (BlocksY > 0);
end;

function HOGDescriptorLength(const SrcWidth, SrcHeight: Integer;
  const CellSize: Integer; const BlockSize: Integer;
  const BlockStride: Integer; const Bins: Integer): Integer;
var
  CX, CY, BX, BY: Integer;
begin
  if not HOGGrid(SrcWidth, SrcHeight, CellSize, BlockSize, BlockStride, Bins,
    CX, CY, BX, BY) then
      Exit(0);
  Result := BX * BY * BlockSize * BlockSize * Bins;
end;

function HOGDescriptorPlane(const Src: TRasterPlane8;
  const CellSize: Integer; const BlockSize: Integer;
  const BlockStride: Integer; const Bins: Integer;
  const L2HysThreshold: Double): TCVTOOLHOGDescriptor;
var
  CellsX, CellsY, BlocksX, BlocksY: Integer;
  Hist: array of Single;
  X, Y, GX, GY, CX, CY, B0, B1: Integer;
  Mag, Angle, BinPos, Frac, Sum, Norm, V, T: Double;
  BX, BY, IX, IY, I, N: Integer;
begin
  SetLength(Result, 0);
  if not HOGGrid(Src.Width, Src.Height, CellSize, BlockSize, BlockStride,
    Bins, CellsX, CellsY, BlocksX, BlocksY) then
      Exit;
  SetLength(Hist, CellsX * CellsY * Bins);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        GX := Integer(Src.Pixel[CVTOOLClampInt(X + 1, 0, Src.Width - 1), Y])
          - Integer(Src.Pixel[CVTOOLClampInt(X - 1, 0, Src.Width - 1), Y]);
        GY := Integer(Src.Pixel[X, CVTOOLClampInt(Y + 1, 0, Src.Height - 1)])
          - Integer(Src.Pixel[X, CVTOOLClampInt(Y - 1, 0, Src.Height - 1)]);
        if (GX = 0) and (GY = 0) then
            Continue;
        Mag := Sqrt(GX * GX + GY * GY);
        Angle := RadToDeg(ArcTan2(GY, GX));
        if Angle < 0 then
            Angle := Angle + 180;
        if Angle >= 180 then
            Angle := Angle - 180;
        BinPos := Angle / (180 / Bins);
        B0 := Trunc(BinPos);
        if B0 >= Bins then
            B0 := Bins - 1;
        B1 := (B0 + 1) mod Bins;
        Frac := BinPos - B0;
        CX := X div CellSize;
        CY := Y div CellSize;
        I := (CY * CellsX + CX) * Bins;
        Hist[I + B0] := Hist[I + B0] + Mag * (1 - Frac);
        Hist[I + B1] := Hist[I + B1] + Mag * Frac;
      end;
  N := BlocksX * BlocksY * BlockSize * BlockSize * Bins;
  SetLength(Result, N);
  I := 0;
  for BY := 0 to BlocksY - 1 do
    for BX := 0 to BlocksX - 1 do
      begin
        Sum := 0;
        for CY := 0 to BlockSize - 1 do
          for CX := 0 to BlockSize - 1 do
            begin
              IX := (BY * BlockStride + CY) * CellsX + BX * BlockStride + CX;
              for B1 := 0 to Bins - 1 do
                begin
                  V := Hist[IX * Bins + B1];
                  Sum := Sum + V * V;
                end;
            end;
        Norm := Sqrt(Sum + 1E-6);
        T := 0;
        for CY := 0 to BlockSize - 1 do
          for CX := 0 to BlockSize - 1 do
            begin
              IX := (BY * BlockStride + CY) * CellsX + BX * BlockStride + CX;
              for B1 := 0 to Bins - 1 do
                begin
                  V := Hist[IX * Bins + B1] / Norm;
                  if V > L2HysThreshold then
                      V := L2HysThreshold;
                  Result[I] := V;
                  T := T + V * V;
                  Inc(I);
                end;
            end;
        Norm := Sqrt(T + 1E-6);
        for B1 := I - BlockSize * BlockSize * Bins to I - 1 do
            Result[B1] := Result[B1] / Norm;
      end;
end;

end.
