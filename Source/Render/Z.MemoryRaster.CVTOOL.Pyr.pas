{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : gaussian pyramid, pyrDown and pyrUp.                 * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/pyramids.cpp                            * }
{ *   pyrDown_ / PyrDownInvoker  (line ~884), pyrUp_ (line ~1042),               * }
{ *   FixPtCast<uchar, 8> and <uchar, 6>.                                        * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ *   - pyrDown halves the raster: destination is ((W+1) div 2, (H+1) div 2),    * }
{ *     so an odd width or height keeps the extra sample.                        * }
{ *   - pyrUp doubles it exactly: destination is (2*W, 2*H).                     * }
{ *   - Both use the separable binomial kernel 1 4 6 4 1 over 16 on each axis.   * }
{ *     pyrDown accumulates 16 per axis, 256 in total, and rounds with           * }
{ *     (sum + 128) div 256. pyrUp accumulates 8 per axis, 64 in total, and      * }
{ *     rounds with (sum + 32) div 64. Both are half up, as FixPtCast does.      * }
{ *   - Everything is integer: there is no floating point anywhere in this       * }
{ *     unit, so win32 (x87), win64 (SSE2), arm and linux produce bit identical  * }
{ *     output. That is a property worth stating, not an accident.               * }
{ *                                                                              * }
{ * Border handling, and one real asymmetry                                      * }
{ *   - pyrDown clamps nothing: every horizontal tap index is REFLECT_101 of     * }
{ *     2*x-2 .. 2*x+2 and every vertical tap is REFLECT_101 of 2*y-2 .. 2*y+2,  * }
{ *     both on the full resolution grid. The two axes are treated identically.  * }
{ *   - pyrUp samples rows through REFLECT_101 of 2*sy on the doubled grid, then * }
{ *     halves the coordinate, exactly like borderInterpolate(sy*2, H*2)/2.      * }
{ *     That makes the top edge mirror onto row 1 (weight 2 on row 1) while the  * }
{ *     bottom edge maps to row H-1 itself (weight 7 on row H-1 plus 1 on        * }
{ *     H-2). This is upstream behaviour, not a mistake of this port: it falls   * }
{ *     out of the REFLECT_101 definition at half pixel offsets, so it is kept   * }
{ *     and covered by an exact test instead of being "fixed".                   * }
{ *   - The left and right horizontal edges of pyrUp are hard coded in upstream  * }
{ *     (6*s0 + 2*s1 ; 4*(s0+s1) on the left, 7*s + 1*(s-1) ; 8*s on the right)  * }
{ *     and are NOT the result of a generic five tap lookup. They are reproduced * }
{ *     literally here. A single sample wide row collapses to 8*s before the     * }
{ *     vertical pass, which is upstream's own shortcut.                         * }
{ *                                                                              * }
{ * Deliberate limitations                                                       * }
{ *   - Only the canonical destination sizes are supported. Upstream also        * }
{ *     accepts a destination up to two pixels off for pyrDown and one extra     * }
{ *     row for pyrUp (legacy GPU pipeline support). Those variants would drag   * }
{ *     in the width0 / tabR special cases for no benefit to this library, so    * }
{ *     a caller asking for them is rejected instead of silently approximated.   * }
{ *   - Sub matrix and ROI origins are not modelled: this library has no         * }
{ *     strided views, so every plane is a full image.                           * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Pyr;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base;

type
  { Vertical pass bookkeeping: one entry per cached horizontally resampled row.
    pyrDown needs five of them, pyrUp three; the same type serves both so the
    two code paths cannot drift apart in their buffer handling. }
  TCVTOOLPyrIntRow = array of Integer;
  TCVTOOLPyrRing = array [0 .. 4] of TCVTOOLPyrIntRow;

  { Halves Src into Dst; Dst is resized to ((W+1) div 2, (H+1) div 2).
    An empty source collapses Dst to 0x0, the same rule the resize unit uses. }
procedure PyrDownPlaneTo(const Src, Dst: TRasterPlane8);

function PyrDownPlane(const Src: TRasterPlane8): TRasterPlane8;

{ Doubles Src into Dst; Dst is resized to exactly (2*W, 2*H). }
procedure PyrUpPlaneTo(const Src, Dst: TRasterPlane8);

function PyrUpPlane(const Src: TRasterPlane8): TRasterPlane8;

{ Raster wrappers. Every channel is transformed independently, which is what
  upstream does for a multi channel image; alpha follows the same geometry so a
  semi transparent image stays aligned with its colour. }
procedure PyrDownRasterTo(const Src, Dst: TMRaster); overload;
function PyrDownRaster(const Src: TMRaster): TMRaster; overload;
procedure PyrUpRasterTo(const Src, Dst: TMRaster); overload;
function PyrUpRaster(const Src: TMRaster): TMRaster; overload;

{ Destination size helpers, exposed so callers can allocate without guessing. }
function PyrDownWidth(const SrcWidth: Integer): Integer;
function PyrDownHeight(const SrcHeight: Integer): Integer;

implementation

{ REFLECT_101, with the exact algebra of cv::borderInterpolate:
    p < 0    -> -p
    p >= len -> 2*len - 2 - p
  repeated until the index is inside [0, len-1]. A one sample axis maps every
  index to 0, which is what makes the pyramid collapse to a constant. }
function Reflect101Index(const P, Len: Integer): Integer;
begin
  if (P >= 0) and (P < Len) then
    Exit(P);
  if Len <= 1 then
    Exit(0);
  Result := P;
  repeat
    if Result < 0 then
      Result := -Result
    else
      Result := 2 * Len - 2 - Result;
  until (Result >= 0) and (Result < Len);
end;

function PyrDownWidth(const SrcWidth: Integer): Integer;
begin
  if SrcWidth <= 0 then
    Result := 0
  else
    Result := (SrcWidth + 1) div 2;
end;

function PyrDownHeight(const SrcHeight: Integer): Integer;
begin
  if SrcHeight <= 0 then
    Result := 0
  else
    Result := (SrcHeight + 1) div 2;
end;

{ Horizontal pass of pyrDown: one source row, resampled to DstW columns.
  Row[X] holds the unnormalised sum, at most 16*255, so Integer is plenty. }
procedure PyrDownHRow(const Src: TRasterPlane8; const Sy, DstW: Integer;
  var Row: TCVTOOLPyrIntRow);
var
  X, K: Integer;
  Tap: array [0 .. 4] of Integer;
  SrcRow: PByte;
  Sum: Integer;
begin
  SrcRow := Src.ScanLine[Reflect101Index(Sy, Src.Height)];
  for X := 0 to DstW - 1 do
    begin
      for K := 0 to 4 do
          Tap[K] := Reflect101Index(2 * X - 2 + K, Src.Width);
      Sum := 0;
      for K := 0 to 4 do
        begin
          { weights 1, 4, 6, 4, 1 of the binomial kernel }
          case K of
            0, 4: Inc(Sum, SrcRow[Tap[K]]);
            1, 3: Inc(Sum, 4 * SrcRow[Tap[K]]);
          else
            Inc(Sum, 6 * SrcRow[Tap[K]]);
          end;
        end;
      Row[X] := Sum;
    end;
end;

{ Source row used by pyrUp for the virtual row Sy, which may be -1 or H.
  Upstream asks borderInterpolate(2*Sy, 2*H, REFLECT_101) and divides by two. }
function PyrUpSourceRow(const Sy, SrcHeight: Integer): Integer;
begin
  Result := Reflect101Index(2 * Sy, 2 * SrcHeight) div 2;
end;

{ Horizontal pass of pyrUp: one source row, expanded to 2*W columns.
  The three branches below are copied from the upstream loop, not derived from
  a generic tap formula; they differ at the edges on purpose (see unit header). }
procedure PyrUpHRow(const Src: TRasterPlane8; const Sy, DstW: Integer;
  var Row: TCVTOOLPyrIntRow);
var
  X: Integer;
  SrcRow: PByte;
begin
  SrcRow := Src.ScanLine[PyrUpSourceRow(Sy, Src.Height)];

  if Src.Width = 1 then
    begin
      { Upstream shortcut: a single sample row becomes 8*s in both columns. }
      Row[0] := 8 * SrcRow[0];
      Row[1] := Row[0];
      Exit;
    end;

  { left edge }
  Row[0] := 6 * SrcRow[0] + 2 * SrcRow[1];
  Row[1] := 4 * (SrcRow[0] + SrcRow[1]);

  { interior }
  for X := 1 to Src.Width - 2 do
    begin
      Row[2 * X] := SrcRow[X - 1] + 6 * SrcRow[X] + SrcRow[X + 1];
      Row[2 * X + 1] := 4 * (SrcRow[X] + SrcRow[X + 1]);
    end;

  { right edge }
  X := Src.Width - 1;
  Row[2 * X] := SrcRow[X - 1] + 7 * SrcRow[X];
  Row[2 * X + 1] := 8 * SrcRow[X];
end;

procedure PyrDownPlaneTo(const Src, Dst: TRasterPlane8);
var
  SrcW, SrcH, DstW, DstH: Integer;
  X, Y, K, Sy, LastSy, Slot: Integer;
  Ring: TCVTOOLPyrRing;
  DstRow: PByte;
  Sum: Integer;
begin
  if Dst = nil then
    Exit;

  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;

  SrcW := Src.Width;
  SrcH := Src.Height;
  DstW := PyrDownWidth(SrcW);
  DstH := PyrDownHeight(SrcH);

  Dst.SetSize(DstW, DstH, 0);

  for K := 0 to 4 do
      SetLength(Ring[K], DstW);

  { sy0 is -2 in upstream, so a row Sy lives in slot (Sy + 2) mod 5. Rows are
    produced strictly in increasing order; each destination row asks for the
    same five consecutive source rows shifted by two, so only the newest two
    are ever computed. }
  LastSy := -3;
  for Y := 0 to DstH - 1 do
    begin
      for K := 0 to 4 do
        begin
          Sy := Y * 2 - 2 + K;
          if Sy > LastSy then
            begin
              Slot := (Sy + 2) mod 5;
              PyrDownHRow(Src, Sy, DstW, Ring[Slot]);
              LastSy := Sy;
            end;
        end;

      DstRow := Dst.ScanLine[Y];
      for X := 0 to DstW - 1 do
        begin
          Sum := Ring[(Y * 2) mod 5][X] + 4 * Ring[(Y * 2 + 1) mod 5][X] +
            6 * Ring[(Y * 2 + 2) mod 5][X] + 4 * Ring[(Y * 2 + 3) mod 5][X] +
            Ring[(Y * 2 + 4) mod 5][X];
          DstRow[X] := Byte((Sum + 128) div 256);
        end;
    end;
end;

function PyrDownPlane(const Src: TRasterPlane8): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    PyrDownPlaneTo(Src, Result);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure PyrUpPlaneTo(const Src, Dst: TRasterPlane8);
var
  SrcW, SrcH, DstW, DstH: Integer;
  X, Y, K, Sy, LastSy, Slot: Integer;
  Ring: TCVTOOLPyrRing;
  DstRow0, DstRow1: PByte;
  Sum0, Sum1: Integer;
begin
  if Dst = nil then
    Exit;

  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;

  SrcW := Src.Width;
  SrcH := Src.Height;
  DstW := SrcW * 2;
  DstH := SrcH * 2;

  Dst.SetSize(DstW, DstH, 0);

  for K := 0 to 2 do
      SetLength(Ring[K], DstW);

  { sy0 is -1 for pyrUp, so slot = (Sy + 1) mod 3. Ring size three: row Y-1 is
    dropped exactly when row Y+1 arrives. }
  LastSy := -2;
  for Y := 0 to SrcH - 1 do
    begin
      for K := 0 to 2 do
        begin
          Sy := Y - 1 + K;
          if Sy > LastSy then
            begin
              Slot := (Sy + 1) mod 3;
              PyrUpHRow(Src, Sy, DstW, Ring[Slot]);
              LastSy := Sy;
            end;
        end;

      DstRow0 := Dst.ScanLine[Y * 2];
      DstRow1 := Dst.ScanLine[Y * 2 + 1];
      for X := 0 to DstW - 1 do
        begin
          Sum0 := Ring[Y mod 3][X] + 6 * Ring[(Y + 1) mod 3][X] +
            Ring[(Y + 2) mod 3][X];
          Sum1 := 4 * (Ring[(Y + 1) mod 3][X] + Ring[(Y + 2) mod 3][X]);
          DstRow0[X] := Byte((Sum0 + 32) div 64);
          DstRow1[X] := Byte((Sum1 + 32) div 64);
        end;
    end;
end;

function PyrUpPlane(const Src: TRasterPlane8): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    PyrUpPlaneTo(Src, Result);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure PyrDownRasterTo(const Src, Dst: TMRaster);
var
  SrcPlane, PlaneR, PlaneG, PlaneB, PlaneA: TRasterPlane8;
  X, Y: Integer;
begin
  if Dst = nil then
    Exit;
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Dst.SetSize(0, 0, RColor(0, 0, 0, 0));
      Exit;
    end;

  SrcPlane := TRasterPlane8.Create;
  PlaneR := TRasterPlane8.Create;
  PlaneG := TRasterPlane8.Create;
  PlaneB := TRasterPlane8.Create;
  PlaneA := TRasterPlane8.Create;
  try
    Dst.SetSize(PyrDownWidth(Src.Width), PyrDownHeight(Src.Height),
      RColor(0, 0, 0, 0));
    SrcPlane.BuildFromChannel(Src, mpR);
    PyrDownPlaneTo(SrcPlane, PlaneR);
    SrcPlane.BuildFromChannel(Src, mpG);
    PyrDownPlaneTo(SrcPlane, PlaneG);
    SrcPlane.BuildFromChannel(Src, mpB);
    PyrDownPlaneTo(SrcPlane, PlaneB);
    SrcPlane.BuildFromChannel(Src, mpA);
    PyrDownPlaneTo(SrcPlane, PlaneA);

    { Recombined through the plane default property: indexing a raw PByte is not
      portable between FPC and Delphi without POINTERMATH (see the resize unit
      and NOTES item 11). }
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
end;

function PyrDownRaster(const Src: TMRaster): TMRaster;
begin
  Result := TMRaster.Create;
  try
    PyrDownRasterTo(Src, Result);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure PyrUpRasterTo(const Src, Dst: TMRaster);
var
  SrcPlane, PlaneR, PlaneG, PlaneB, PlaneA: TRasterPlane8;
  X, Y: Integer;
begin
  if Dst = nil then
    Exit;
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Dst.SetSize(0, 0, RColor(0, 0, 0, 0));
      Exit;
    end;

  SrcPlane := TRasterPlane8.Create;
  PlaneR := TRasterPlane8.Create;
  PlaneG := TRasterPlane8.Create;
  PlaneB := TRasterPlane8.Create;
  PlaneA := TRasterPlane8.Create;
  try
    Dst.SetSize(Src.Width * 2, Src.Height * 2, RColor(0, 0, 0, 0));
    SrcPlane.BuildFromChannel(Src, mpR);
    PyrUpPlaneTo(SrcPlane, PlaneR);
    SrcPlane.BuildFromChannel(Src, mpG);
    PyrUpPlaneTo(SrcPlane, PlaneG);
    SrcPlane.BuildFromChannel(Src, mpB);
    PyrUpPlaneTo(SrcPlane, PlaneB);
    SrcPlane.BuildFromChannel(Src, mpA);
    PyrUpPlaneTo(SrcPlane, PlaneA);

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
end;

function PyrUpRaster(const Src: TMRaster): TMRaster;
begin
  Result := TMRaster.Create;
  try
    PyrUpRasterTo(Src, Result);
  except
    DisposeObject(Result);
    raise;
  end;
end;

end.
