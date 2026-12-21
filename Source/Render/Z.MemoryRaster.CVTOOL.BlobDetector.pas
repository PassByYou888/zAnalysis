{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : simple bright blob detector on a grey plane.         * }
{ *                                                                              * }
{ * Source of truth: modules/features2d/src/blobdetector.cpp. The port keeps the  * }
{ * useful part of SimpleBlobDetector: threshold, connected components, area and  * }
{ * circularity filters, and centroid keypoints.                                  * }
{ *                                                                              * }
{ * Deviations from OpenCV:                                                      * }
{ *   - a single user supplied threshold instead of the multi threshold sweep;    * }
{ *   - bright blobs only (foreground is pixel >= Threshold);                    * }
{ *   - circularity is 4*Pi*area/perimeter^2 with the chain coded boundary      * }
{ *     perimeter (diagonal steps cost sqrt(2)), so a disc measures near 1;      * }
{ *     the 4-neighbour staircase perimeter is kept only as a reference.        * }
{ *   - no convexity, inertia, colour or repeatability filters.                  * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.BlobDetector;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Features,
  Z.MemoryRaster.CVTOOL.ConnectedComponents,
  Z.MemoryRaster.CVTOOL.Contours;

{ Bright connected regions larger than MinArea and smaller than MaxArea
  (MaxArea = 0 means no upper bound). MinCircularity = 0 disables the shape
  filter. The returned keypoint uses the centroid, Size = sqrt(area),
  Response = area, Angle = -1, Octave = 0. }
function BlobDetectPlane(const Src: TRasterPlane8;
  const Threshold: Byte = 128;
  const MinArea: Integer = 25;
  const MaxArea: Integer = 0;
  const MinCircularity: Double = 0;
  const Connectivity8: Boolean = True): TCVTOOLKeyPointArray;

implementation

function BlobPerimeter(const CC: TCVTOOLConnectedComponents;
  const Label_, W, H: Integer): Integer;
var
  X, Y: Integer;
begin
  Result := 0;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      if CC.Labels[X, Y] = Label_ then
        begin
          if (X = 0) or (CC.Labels[X - 1, Y] <> Label_) then
              Inc(Result);
          if (X = W - 1) or (CC.Labels[X + 1, Y] <> Label_) then
              Inc(Result);
          if (Y = 0) or (CC.Labels[X, Y - 1] <> Label_) then
              Inc(Result);
          if (Y = H - 1) or (CC.Labels[X, Y + 1] <> Label_) then
              Inc(Result);
        end;
end;

{ 4*Pi*area/perimeter^2 with the chain coded perimeter: a digitised disc
  measures about 1 and an axis aligned square 0.785, so the score can be read
  as distance from one. Zero when the boundary cannot be traced. }
function BlobCircularity(const CC: TCVTOOLConnectedComponents;
  const Label_, Area: Integer): Double;
var
  P: Double;
begin
  Result := 0;
  if Area <= 0 then
      Exit;
  P := ComponentBoundaryPerimeter(CC, Label_);
  if P <= 0 then
      Exit;
  Result := 4 * Pi * Area / (P * P);
end;

procedure BlobSort(var A: TCVTOOLKeyPointArray);
var
  I, J: Integer;
  T: TCVTOOLKeyPoint;
begin
  for I := 1 to High(A) do
    begin
      T := A[I];
      J := I - 1;
      while (J >= 0) and (A[J].Response < T.Response) do
        begin
          A[J + 1] := A[J];
          Dec(J);
        end;
      A[J + 1] := T;
    end;
end;

function BlobDetectPlane(const Src: TRasterPlane8;
  const Threshold: Byte; const MinArea: Integer; const MaxArea: Integer;
  const MinCircularity: Double;
  const Connectivity8: Boolean): TCVTOOLKeyPointArray;
var
  Bin: TRasterPlane8;
  CC: TCVTOOLConnectedComponents;
  X, Y, I, L, Area, Count: Integer;
  Circle: Double;
  St: TCVTOOLComponentStat;
begin
  SetLength(Result, 0);
  if (Src = nil) or Src.IsEmpty or (MinArea < 0) then
      Exit;
  Bin := TRasterPlane8.Create;
  try
    Bin.SetSize(Src.Width, Src.Height, 0);
    for Y := 0 to Src.Height - 1 do
      for X := 0 to Src.Width - 1 do
        if Src.Pixel[X, Y] >= Threshold then
            Bin.Pixel[X, Y] := 1;
    CC := ConnectedComponentsPlane(Bin, Connectivity8);
    try
      Count := 0;
      for I := 1 to CC.Count do
        begin
          St := CC.Stat(I);
          Area := St.Area;
          if (Area < MinArea) or ((MaxArea > 0) and (Area > MaxArea)) then
              Continue;
          if MinCircularity > 0 then
            begin
              Circle := BlobCircularity(CC, I, Area);
              if Circle < MinCircularity then
                  Continue;
            end;
          SetLength(Result, Count + 1);
          Result[Count].X := St.CentroidX;
          Result[Count].Y := St.CentroidY;
          Result[Count].Size := Sqrt(Area);
          Result[Count].Angle := -1;
          Result[Count].Response := Area;
          Result[Count].Octave := 0;
          Result[Count].ClassId := 0;
          Inc(Count);
        end;
      BlobSort(Result);
    finally
      DisposeObject(CC);
    end;
  finally
    DisposeObject(Bin);
  end;
end;

end.
