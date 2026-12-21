{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : distance transform (ported from upstream).           * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/distransform.cpp                        * }
{ * (distanceTransformEx_3x3 / distanceTransformEx_5x5 and                       * }
{ *  getDistanceTransformMask).                                                  * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ *   - The input is a binary mask where ZERO pixels are the sources (this is    * }
{ *     the upstream convention, not the intuitive "non zero is foreground").    * }
{ *   - Distance types and chamfer weights:                                      * }
{ *       DIST_L1 3x3 : orthogonal 1,     diagonal 2                             * }
{ *       DIST_L2 3x3 : orthogonal 0.955, diagonal 1.3693                        * }
{ *       DIST_C  3x3 : orthogonal 1,     diagonal 1                             * }
{ *       DIST_L1 5x5 : 1 / 2 / 3                                                * }
{ *       DIST_L2 5x5 : 1 / 1.4 / 2.1969                                         * }
{ *       DIST_C  5x5 : 1 / 1 / 2                                                * }
{ *     These are upstream's tuned approximations; for DIST_L2 they are not      * }
{ *     sqrt(2) on purpose.                                                      * }
{ *   - Two raster passes (forward top left, backward bottom right), which is    * }
{ *     exact for the chamfer masks used here.                                   * }
{ *   - With labels requested, every pixel receives the connected component      * }
{ *     index of its nearest zero pixel. Zero regions are labelled with          * }
{ *     connectedComponents of the inverted mask, exactly as upstream does.      * }
{ *                                                                              * }
{ * Deliberate differences                                                       * }
{ *   - Distances are Double, not upstream's fixed point 16.16 float; the        * }
{ *     difference is far below one grey level of any consumer.                  * }
{ *   - If the mask contains no zero pixel at all, distances stay at +infinity   * }
{ *     (upstream saturates at DIST_MAX). Use IsInfiniteDistance() to test.      * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.DistanceTransform;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster, Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.ConnectedComponents;

type
  TCVTOOLDistanceType = (dtL1, dtL2, dtC);

const
  { Larger than any possible distance in a 2^31 pixel image. }
  CVTOOL_DISTANCE_INFINITE = 1.0e20;

{ Computes the distance transform of Src. MaskSize must be 3 or 5.
  Labels, when supplied, is resized and filled with the component index of the
  nearest zero pixel (0 where no zero pixel exists). }
function DistanceTransformPlane(const Src: TRasterPlane8;
  const DistanceType: TCVTOOLDistanceType;
  const MaskSize: Integer = 3;
  const Labels: TCVTOOLLabelMap = nil): TCVTOOLFloatMap;

{ Binary mask entry point: False pixels are the sources. }
function DistanceTransformBinary(const Src: TMorphologyBinaryzation;
  const DistanceType: TCVTOOLDistanceType;
  const MaskSize: Integer = 3;
  const Labels: TCVTOOLLabelMap = nil): TCVTOOLFloatMap;

{ Grey raster entry point: pixels darker than Threshold are sources. }
function DistanceTransformRaster(const Src: TMRaster;
  const DistanceType: TCVTOOLDistanceType;
  const MaskSize: Integer = 3;
  const Threshold: Byte = 1;
  const Labels: TCVTOOLLabelMap = nil;
  const GrayMode: TCVTOOLGrayMode = gmAverage): TCVTOOLFloatMap;

{ Scales the distance map into a visible grey raster. MaxDistance <= 0 means
  "use the largest finite distance in the map". }
procedure NormalizeDistanceToRaster(const Dist: TCVTOOLFloatMap;
  const Dst: TMRaster; const MaxDistance: Double = 0);

function IsInfiniteDistance(const Value: Double): Boolean;

implementation

type
  TCVTOOLNeighbor = record
    DX: Integer;
    DY: Integer;
    Cost: Double;
  end;
  TCVTOOLNeighborList = array of TCVTOOLNeighbor;

procedure BuildNeighbors(const DistanceType: TCVTOOLDistanceType; const MaskSize: Integer;
  var Forward, Backward: TCVTOOLNeighborList);
var
  HV, DIAG, LONG: Double;

  procedure Add(var List: TCVTOOLNeighborList; const DX, DY: Integer; const Cost: Double);
  begin
    SetLength(List, Length(List) + 1);
    List[High(List)].DX := DX;
    List[High(List)].DY := DY;
    List[High(List)].Cost := Cost;
  end;

begin
  case DistanceType of
    dtL1:
      if MaskSize = 3 then
        begin
          HV := 1; DIAG := 2; LONG := 0;
        end
      else
        begin
          HV := 1; DIAG := 2; LONG := 3;
        end;
    dtL2:
      if MaskSize = 3 then
        begin
          HV := 0.955; DIAG := 1.3693; LONG := 0;
        end
      else
        begin
          HV := 1; DIAG := 1.4; LONG := 2.1969;
        end;
    else
      if MaskSize = 3 then
        begin
          HV := 1; DIAG := 1; LONG := 0;
        end
      else
        begin
          HV := 1; DIAG := 1; LONG := 2;
        end;
  end;

  SetLength(Forward, 0);
  SetLength(Backward, 0);

  if MaskSize = 3 then
    begin
      Add(Forward, -1, -1, DIAG);
      Add(Forward, 0, -1, HV);
      Add(Forward, 1, -1, DIAG);
      Add(Forward, -1, 0, HV);

      Add(Backward, 1, 1, DIAG);
      Add(Backward, 0, 1, HV);
      Add(Backward, -1, 1, DIAG);
      Add(Backward, 1, 0, HV);
    end
  else
    begin
      { Order copied from distanceTransformEx_5x5: it decides which label wins
        when two neighbours have the same distance. }
      Add(Forward, -1, -2, LONG);
      Add(Forward, 1, -2, LONG);
      Add(Forward, -2, -1, LONG);
      Add(Forward, -1, -1, DIAG);
      Add(Forward, 0, -1, HV);
      Add(Forward, 1, -1, DIAG);
      Add(Forward, 2, -1, LONG);
      Add(Forward, -1, 0, HV);

      Add(Backward, 1, 2, LONG);
      Add(Backward, -1, 2, LONG);
      Add(Backward, 2, 1, LONG);
      Add(Backward, 1, 1, DIAG);
      Add(Backward, 0, 1, HV);
      Add(Backward, -1, 1, DIAG);
      Add(Backward, -2, 1, LONG);
      Add(Backward, 1, 0, HV);
    end;
end;

function IsInfiniteDistance(const Value: Double): Boolean;
begin
  Result := Value >= CVTOOL_DISTANCE_INFINITE * 0.5;
end;

function DistanceTransformPlane(const Src: TRasterPlane8;
  const DistanceType: TCVTOOLDistanceType; const MaskSize: Integer;
  const Labels: TCVTOOLLabelMap): TCVTOOLFloatMap;
var
  W, H, x, y, i, idx, nx, ny: Integer;
  Dist: array of Double;
  Lab: array of Integer;
  LabValid: Boolean;
  Forward, Backward: TCVTOOLNeighborList;
  Best, Candidate: Double;
  BestLabel, SrcVal: Integer;
  CC: TCVTOOLConnectedComponents;
  Inv: TRasterPlane8;
begin
  Result := TCVTOOLFloatMap.Create;
  if (Src = nil) or Src.IsEmpty then
      Exit;
  if (MaskSize <> 3) and (MaskSize <> 5) then
      raise EArgumentException.Create('DistanceTransform: mask size must be 3 or 5');

  W := Src.Width;
  H := Src.Height;
  Result.SetSize(W, H, 0);

  SetLength(Dist, W * H);
  for y := 0 to H - 1 do
    for x := 0 to W - 1 do
      begin
        if Src.Pixel[x, y] = 0 then
            Dist[x + y * W] := 0
        else
            Dist[x + y * W] := CVTOOL_DISTANCE_INFINITE;
      end;

  LabValid := Labels <> nil;
  if LabValid then
    begin
      { Label the zero regions. upstream does exactly this: connectedComponents
        on the inverted mask, then propagate the label during the chamfer pass. }
      Inv := TRasterPlane8.Create;
      try
        Inv.SetSize(W, H, 0);
        for y := 0 to H - 1 do
          for x := 0 to W - 1 do
            if Src.Pixel[x, y] = 0 then
                Inv.Pixel[x, y] := 255;
        CC := ConnectedComponentsPlane(Inv, True);
        try
          SetLength(Lab, W * H);
          for y := 0 to H - 1 do
            for x := 0 to W - 1 do
                Lab[x + y * W] := CC.Labels[x, y];
        finally
          DisposeObject(CC);
        end;
      finally
        DisposeObject(Inv);
      end;
      Labels.SetSize(W, H, 0);
    end
  else
      SetLength(Lab, 0);

  BuildNeighbors(DistanceType, MaskSize, Forward, Backward);

  { Forward pass: only neighbours already visited in raster order are used. }
  for y := 0 to H - 1 do
    for x := 0 to W - 1 do
      begin
        idx := x + y * W;
        if Dist[idx] = 0 then
            Continue;
        Best := Dist[idx];
        BestLabel := 0;
        if LabValid then
            BestLabel := Lab[idx];
        for i := 0 to Length(Forward) - 1 do
          begin
            nx := x + Forward[i].DX;
            ny := y + Forward[i].DY;
            if (nx < 0) or (ny < 0) or (nx >= W) or (ny >= H) then
                Continue;
            Candidate := Dist[nx + ny * W] + Forward[i].Cost;
            { Strict comparison keeps the first neighbour on ties, matching
              upstream's 'if (t0 > t)' update rule. }
            if Candidate < Best then
              begin
                Best := Candidate;
                if LabValid then
                    BestLabel := Lab[nx + ny * W];
              end;
          end;
        Dist[idx] := Best;
        if LabValid then
            Lab[idx] := BestLabel;
      end;

  { Backward pass: mirror image, uses the already refined values. }
  for y := H - 1 downto 0 do
    for x := W - 1 downto 0 do
      begin
        idx := x + y * W;
        if Dist[idx] = 0 then
            Continue;
        Best := Dist[idx];
        BestLabel := 0;
        if LabValid then
            BestLabel := Lab[idx];
        for i := 0 to Length(Backward) - 1 do
          begin
            nx := x + Backward[i].DX;
            ny := y + Backward[i].DY;
            if (nx < 0) or (ny < 0) or (nx >= W) or (ny >= H) then
                Continue;
            Candidate := Dist[nx + ny * W] + Backward[i].Cost;
            if Candidate < Best then
              begin
                Best := Candidate;
                if LabValid then
                    BestLabel := Lab[nx + ny * W];
              end;
          end;
        Dist[idx] := Best;
        if LabValid then
            Lab[idx] := BestLabel;
      end;

  for y := 0 to H - 1 do
    for x := 0 to W - 1 do
        Result.Value[x, y] := Dist[x + y * W];

  if LabValid then
    for y := 0 to H - 1 do
      for x := 0 to W - 1 do
          Labels.Labels[x, y] := Lab[x + y * W];
end;

function DistanceTransformBinary(const Src: TMorphologyBinaryzation;
  const DistanceType: TCVTOOLDistanceType; const MaskSize: Integer;
  const Labels: TCVTOOLLabelMap): TCVTOOLFloatMap;
var
  Plane: TRasterPlane8;
  x, y: Integer;
begin
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Result := TCVTOOLFloatMap.Create;
      Exit;
    end;

  Plane := TRasterPlane8.Create;
  try
    { cv::distanceTransform computes the distance to the closest ZERO pixel, so
      the plane must hold 0 at the sources and 255 everywhere else. The binary
      mask uses False for "source", therefore False maps to 0 (not to 255). }
    Plane.SetSize(Src.Width, Src.Height, 255);
    for y := 0 to Src.Height - 1 do
      for x := 0 to Src.Width - 1 do
        if not Src.Pixel[x, y] then
            Plane.Pixel[x, y] := 0;
    Result := DistanceTransformPlane(Plane, DistanceType, MaskSize, Labels);
  finally
    DisposeObject(Plane);
  end;
end;

function DistanceTransformRaster(const Src: TMRaster;
  const DistanceType: TCVTOOLDistanceType; const MaskSize: Integer;
  const Threshold: Byte; const Labels: TCVTOOLLabelMap;
  const GrayMode: TCVTOOLGrayMode): TCVTOOLFloatMap;
var
  Plane: TRasterPlane8;
  x, y: Integer;
  T: Byte;
  v: Byte;
begin
  Result := nil;
  if Src = nil then
    begin
      Result := TCVTOOLFloatMap.Create;
      Exit;
    end;

  T := Threshold;
  if T = 0 then
      T := 1;
  Plane := TRasterPlane8.Create;
  try
    Plane.BuildFromRaster(Src, GrayMode);
    for y := 0 to Plane.Height - 1 do
      for x := 0 to Plane.Width - 1 do
        begin
          v := Plane.Pixel[x, y];
          if v < T then
              Plane.Pixel[x, y] := 0
          else
              Plane.Pixel[x, y] := 255;
        end;
    Result := DistanceTransformPlane(Plane, DistanceType, MaskSize, Labels);
  finally
    DisposeObject(Plane);
  end;
end;

procedure NormalizeDistanceToRaster(const Dist: TCVTOOLFloatMap; const Dst: TMRaster;
  const MaxDistance: Double);
var
  x, y, v: Integer;
  MaxV, d: Double;
  Line: PRColorArray;
begin
  if (Dist = nil) or (Dst = nil) then
      Exit;

  MaxV := MaxDistance;
  if MaxV <= 0 then
    begin
      MaxV := 0;
      for y := 0 to Dist.Height - 1 do
        for x := 0 to Dist.Width - 1 do
          begin
            d := Dist.Value[x, y];
            if not IsInfiniteDistance(d) then
              if d > MaxV then
                  MaxV := d;
          end;
      if MaxV <= 0 then
          MaxV := 1;
    end;

  Dst.SetSize(Dist.Width, Dist.Height, RColor(0, 0, 0, $FF));
  for y := 0 to Dist.Height - 1 do
    begin
      Line := Dst.ScanLine[y];
      for x := 0 to Dist.Width - 1 do
        begin
          d := Dist.Value[x, y];
          if IsInfiniteDistance(d) then
              v := 255
          else
              v := CVTOOLClampInt(Round(d / MaxV * 255), 0, 255);
          Line^[x] := RColor(v, v, v, $FF);
        end;
    end;
  Dst.DoChange;
end;

end.
