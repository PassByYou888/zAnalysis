{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : 8-bit arithmetic, bitwise and comparison.            * }
{ *                                                                              * }
{ * Source of truth: modules/core/src/arithm.cpp, the 8-bit saturating element   * }
{ * operations and compare kernels. This unit exposes the subset used by the     * }
{ * project pipeline; it is not a depth-generic core arithmetic engine.          * }
{ *                                                                              * }
{ * Why this unit exists                                                         * }
{ * Threshold, Filter2D and the detectors need deterministic byte arithmetic:    * }
{ * saturating add/subtract, absolute difference, weighted blend, min/max,       * }
{ * bitwise masks and comparison masks. The host raster API is intentionally     * }
{ * not the contract for these CVTOOL operators.                                 * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ * - Add saturates to 255; subtract saturates to 0; absdiff is |A-B|.           * }
{ * - AddWeighted computes Alpha*A + Beta*B + Gamma, then round-half-even and    * }
{ *   saturation. Integer inputs still follow the same byte contract.            * }
{ * - Min and Max are element-wise byte choices.                                 * }
{ * - Bitwise And/Or/Xor are byte operations; there is no Not because it is      * }
{ *   simply 255 xor A and callers can express it explicitly.                    * }
{ * - Compare writes 255 for true and 0 for false, matching an 8-bit mask.       * }
{ * - A and B must have identical dimensions. Nil or empty inputs collapse Dst   * }
{ *   to 0 x 0; mismatched non-empty inputs raise EArgumentException.            * }
{ * - All operations are pixel independent, so Dst may alias A or B.             * }
{ *                                                                              * }
{ * Deviations, deliberate and visible in the output                             * }
{ * - One 8-bit plane at a time. No multi-channel, 16-bit, float, mask array,    * }
{ *   dtype conversion or OpenCL path.                                           * }
{ * - AddWeighted uses Double coefficients, not OpenCV fixed-point rounding.     * }
{ *   For byte inputs the only difference can be an exact half tie, which is     * }
{ *   resolved half-even here.                                                   * }
{ * - No reduce, norm, mean, minMaxLoc or per-channel arithmetic wrappers.       * }
{ *                                                                              * }
{ * Determinism                                                                  * }
{ * - No random state, wall clock or thread order. Every output byte is a pure   * }
{ *   function of the two input bytes and the requested coefficients.            * }
{ *                                                                              * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Arithmetic;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Remap;

type
  TCVTOOLCompareOp = (tcoEQ, tcoGT, tcoGE, tcoLT, tcoLE, tcoNE);
  TCVTOOLBitwiseOp = (tboAnd, tboOr, tboXor);

{ Saturating element-wise add. Dst is resized to A; A and B must share the
  same dimensions. Nil or empty inputs collapse Dst to 0 x 0. }
procedure AddPlaneTo(const A, B, Dst: TRasterPlane8);
function AddPlane(const A, B: TRasterPlane8): TRasterPlane8;

{ Saturating A - B; values below zero become zero. }
procedure SubtractPlaneTo(const A, B, Dst: TRasterPlane8);
function SubtractPlane(const A, B: TRasterPlane8): TRasterPlane8;

{ Absolute difference |A - B|. }
procedure AbsDiffPlaneTo(const A, B, Dst: TRasterPlane8);
function AbsDiffPlane(const A, B: TRasterPlane8): TRasterPlane8;

{ Alpha*A + Beta*B + Gamma, rounded half-even and saturated to a byte. }
procedure AddWeightedPlaneTo(const A, B, Dst: TRasterPlane8;
  const Alpha, Beta, Gamma: Double);
function AddWeightedPlane(const A, B: TRasterPlane8;
  const Alpha, Beta, Gamma: Double): TRasterPlane8;

procedure MinPlaneTo(const A, B, Dst: TRasterPlane8);
function MinPlane(const A, B: TRasterPlane8): TRasterPlane8;

procedure MaxPlaneTo(const A, B, Dst: TRasterPlane8);
function MaxPlane(const A, B: TRasterPlane8): TRasterPlane8;

procedure BitwisePlaneTo(const A, B, Dst: TRasterPlane8;
  const Op: TCVTOOLBitwiseOp);
function BitwisePlane(const A, B: TRasterPlane8;
  const Op: TCVTOOLBitwiseOp): TRasterPlane8;

{ Compare writes 255 where the condition is true and 0 otherwise. }
procedure ComparePlaneTo(const A, B, Dst: TRasterPlane8;
  const Op: TCVTOOLCompareOp);
function ComparePlane(const A, B: TRasterPlane8;
  const Op: TCVTOOLCompareOp): TRasterPlane8;

implementation

function PrepareBinary(const A, B, Dst: TRasterPlane8): Boolean;
begin
  Result := False;
  if Dst = nil then
      Exit;
  if (A = nil) or (B = nil) then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;
  if A.IsEmpty or B.IsEmpty then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;
  if (A.Width <> B.Width) or (A.Height <> B.Height) then
      raise EArgumentException.CreateFmt(
        'CVTOOL arithmetic: size mismatch %dx%d vs %dx%d',
        [A.Width, A.Height, B.Width, B.Height]);
  if (Dst <> A) and (Dst <> B) then
      Dst.SetSize(A.Width, A.Height, 0);
  Result := True;
end;

function ClampByte(const V: Int64): Byte;
begin
  if V <= 0 then
      Result := 0
  else if V >= 255 then
      Result := 255
  else
      Result := Byte(V);
end;

procedure AddPlaneTo(const A, B, Dst: TRasterPlane8);
var
  X, Y: Integer;
  ARow, BRow, DRow: PByte;
begin
  if not PrepareBinary(A, B, Dst) then
      Exit;
  for Y := 0 to A.Height - 1 do
    begin
      ARow := A.ScanLine[Y];
      BRow := B.ScanLine[Y];
      DRow := Dst.ScanLine[Y];
      for X := 0 to A.Width - 1 do
          DRow[X] := ClampByte(Int64(ARow[X]) + BRow[X]);
    end;
end;

function AddPlane(const A, B: TRasterPlane8): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    AddPlaneTo(A, B, Result);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure SubtractPlaneTo(const A, B, Dst: TRasterPlane8);
var
  X, Y: Integer;
  ARow, BRow, DRow: PByte;
  V: Int64;
begin
  if not PrepareBinary(A, B, Dst) then
      Exit;
  for Y := 0 to A.Height - 1 do
    begin
      ARow := A.ScanLine[Y];
      BRow := B.ScanLine[Y];
      DRow := Dst.ScanLine[Y];
      for X := 0 to A.Width - 1 do
        begin
          V := Int64(ARow[X]) - BRow[X];
          if V < 0 then
              DRow[X] := 0
          else
              DRow[X] := Byte(V);
        end;
    end;
end;

function SubtractPlane(const A, B: TRasterPlane8): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    SubtractPlaneTo(A, B, Result);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure AbsDiffPlaneTo(const A, B, Dst: TRasterPlane8);
var
  X, Y: Integer;
  ARow, BRow, DRow: PByte;
  V: Int64;
begin
  if not PrepareBinary(A, B, Dst) then
      Exit;
  for Y := 0 to A.Height - 1 do
    begin
      ARow := A.ScanLine[Y];
      BRow := B.ScanLine[Y];
      DRow := Dst.ScanLine[Y];
      for X := 0 to A.Width - 1 do
        begin
          V := Int64(ARow[X]) - BRow[X];
          if V < 0 then
              V := -V;
          DRow[X] := ClampByte(V);
        end;
    end;
end;

function AbsDiffPlane(const A, B: TRasterPlane8): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    AbsDiffPlaneTo(A, B, Result);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure AddWeightedPlaneTo(const A, B, Dst: TRasterPlane8;
  const Alpha, Beta, Gamma: Double);
var
  X, Y: Integer;
  ARow, BRow, DRow: PByte;
  V: Int64;
begin
  if not PrepareBinary(A, B, Dst) then
      Exit;
  for Y := 0 to A.Height - 1 do
    begin
      ARow := A.ScanLine[Y];
      BRow := B.ScanLine[Y];
      DRow := Dst.ScanLine[Y];
      for X := 0 to A.Width - 1 do
        begin
          V := CVTOOLRoundHalfEven(Alpha * ARow[X] + Beta * BRow[X] + Gamma);
          DRow[X] := ClampByte(V);
        end;
    end;
end;

function AddWeightedPlane(const A, B: TRasterPlane8;
  const Alpha, Beta, Gamma: Double): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    AddWeightedPlaneTo(A, B, Result, Alpha, Beta, Gamma);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure MinPlaneTo(const A, B, Dst: TRasterPlane8);
var
  X, Y: Integer;
  ARow, BRow, DRow: PByte;
begin
  if not PrepareBinary(A, B, Dst) then
      Exit;
  for Y := 0 to A.Height - 1 do
    begin
      ARow := A.ScanLine[Y];
      BRow := B.ScanLine[Y];
      DRow := Dst.ScanLine[Y];
      for X := 0 to A.Width - 1 do
        if ARow[X] < BRow[X] then
            DRow[X] := ARow[X]
        else
            DRow[X] := BRow[X];
    end;
end;

function MinPlane(const A, B: TRasterPlane8): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    MinPlaneTo(A, B, Result);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure MaxPlaneTo(const A, B, Dst: TRasterPlane8);
var
  X, Y: Integer;
  ARow, BRow, DRow: PByte;
begin
  if not PrepareBinary(A, B, Dst) then
      Exit;
  for Y := 0 to A.Height - 1 do
    begin
      ARow := A.ScanLine[Y];
      BRow := B.ScanLine[Y];
      DRow := Dst.ScanLine[Y];
      for X := 0 to A.Width - 1 do
        if ARow[X] > BRow[X] then
            DRow[X] := ARow[X]
        else
            DRow[X] := BRow[X];
    end;
end;

function MaxPlane(const A, B: TRasterPlane8): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    MaxPlaneTo(A, B, Result);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure BitwisePlaneTo(const A, B, Dst: TRasterPlane8;
  const Op: TCVTOOLBitwiseOp);
var
  X, Y: Integer;
  ARow, BRow, DRow: PByte;
  V: Byte;
begin
  if not PrepareBinary(A, B, Dst) then
      Exit;
  for Y := 0 to A.Height - 1 do
    begin
      ARow := A.ScanLine[Y];
      BRow := B.ScanLine[Y];
      DRow := Dst.ScanLine[Y];
      for X := 0 to A.Width - 1 do
        begin
          case Op of
            tboAnd: V := ARow[X] and BRow[X];
            tboOr: V := ARow[X] or BRow[X];
            tboXor: V := ARow[X] xor BRow[X];
          else
            V := 0;
          end;
          DRow[X] := V;
        end;
    end;
end;

function BitwisePlane(const A, B: TRasterPlane8;
  const Op: TCVTOOLBitwiseOp): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    BitwisePlaneTo(A, B, Result, Op);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure ComparePlaneTo(const A, B, Dst: TRasterPlane8;
  const Op: TCVTOOLCompareOp);
var
  X, Y: Integer;
  ARow, BRow, DRow: PByte;
  Cond: Boolean;
begin
  if not PrepareBinary(A, B, Dst) then
      Exit;
  for Y := 0 to A.Height - 1 do
    begin
      ARow := A.ScanLine[Y];
      BRow := B.ScanLine[Y];
      DRow := Dst.ScanLine[Y];
      for X := 0 to A.Width - 1 do
        begin
          case Op of
            tcoEQ: Cond := ARow[X] = BRow[X];
            tcoGT: Cond := ARow[X] > BRow[X];
            tcoGE: Cond := ARow[X] >= BRow[X];
            tcoLT: Cond := ARow[X] < BRow[X];
            tcoLE: Cond := ARow[X] <= BRow[X];
            tcoNE: Cond := ARow[X] <> BRow[X];
          else
            Cond := False;
          end;
          if Cond then
              DRow[X] := 255
          else
              DRow[X] := 0;
        end;
    end;
end;

function ComparePlane(const A, B: TRasterPlane8;
  const Op: TCVTOOLCompareOp): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    ComparePlaneTo(A, B, Result, Op);
  except
    DisposeObject(Result);
    raise;
  end;
end;

end.
