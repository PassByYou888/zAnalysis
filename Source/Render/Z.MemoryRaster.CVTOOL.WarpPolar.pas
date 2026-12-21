{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : linear and logarithmic polar warp.                   * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/imgwarp.cpp, cv::warpPolar (line        * }
{ * ~3731), plus the cartToPolar angle convention used by its inverse branch.    * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ * - Forward linear: destination x is radius rho in 0..MaxRadius, destination   * }
{ *   y is angle phi in 0..2pi. Source coordinate is                             * }
{ *   (CenterX + rho*cos(phi), CenterY + rho*sin(phi)).                          * }
{ * - Forward log: rho = exp(x * ln(MaxRadius) / DstWidth) - 1.                  * }
{ * - Inverse: source is a polar image whose width is radius and whose height    * }
{ *   is angle. Destination pixel (x,y) maps to rho = length((x,y)-center) and   * }
{ *   phi = atan2(y-centerY, x-centerX), then x = rho / Kmag and y = phi /       * }
{ *   Kangle. The source is padded by one wrapped row top and bottom, exactly    * }
{ *   like upstream, so angle 0 and 2pi share the same polar row.                * }
{ * - Both modes use the Remap unit for nearest/bilinear sampling, five border   * }
{ *   modes and the same ties-to-even coordinate rounding.                       * }
{ *                                                                              * }
{ * Deliberate deviations                                                        * }
{ * - The public entry points always fill outliers with BorderValue. Upstream    * }
{ *   with flags lacking WARP_FILL_OUTLIERS uses BORDER_TRANSPARENT and leaves   * }
{ *   the destination untouched; a fresh destination is zero either way.         * }
{ * - Only linear and log polar modes are exposed. WARP_POLAR_LOG is a Boolean   * }
{ *   mode here rather than a flag bit.                                          * }
{ * - Destination dimensions are explicit parameters. Upstream can derive them   * }
{ *   from MaxRadius; that convenience is left to the caller.                    * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.WarpPolar;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base, Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Border;

type
  TCVTOOLWarpPolarMode = (wpmLinear, wpmLog);

{ Forward or inverse polar warp. Dst must already have the desired dimensions;
  it is resized to the map dimensions by RemapPlaneTo. MaxRadius must be > 0;
  log mode also requires MaxRadius > 1. Src and Dst may alias only when the
  dimensions are unchanged because the operation is routed through a temporary
  plane otherwise. }
procedure WarpPolarPlaneTo(const Src, Dst: TRasterPlane8;
  const DstWidth, DstHeight: Integer;
  const CenterX, CenterY, MaxRadius: Double;
  const Mode: TCVTOOLWarpPolarMode; const Inverse: Boolean;
  const Method: TCVTOOLRemapMethod = rmLinear;
  const Border: TCVTOOLBorderMode = bmConstant;
  const BorderValue: Byte = 0);

function WarpPolarPlane(const Src: TRasterPlane8;
  const DstWidth, DstHeight: Integer;
  const CenterX, CenterY, MaxRadius: Double;
  const Mode: TCVTOOLWarpPolarMode; const Inverse: Boolean;
  const Method: TCVTOOLRemapMethod = rmLinear;
  const Border: TCVTOOLBorderMode = bmConstant;
  const BorderValue: Byte = 0): TRasterPlane8;

procedure WarpPolarRasterTo(const Src, Dst: TMRaster;
  const DstWidth, DstHeight: Integer;
  const CenterX, CenterY, MaxRadius: Double;
  const Mode: TCVTOOLWarpPolarMode; const Inverse: Boolean;
  const Method: TCVTOOLRemapMethod = rmLinear;
  const Border: TCVTOOLBorderMode = bmConstant;
  const BorderColor: TRColor = 0);

function WarpPolarRaster(const Src: TMRaster;
  const DstWidth, DstHeight: Integer;
  const CenterX, CenterY, MaxRadius: Double;
  const Mode: TCVTOOLWarpPolarMode; const Inverse: Boolean;
  const Method: TCVTOOLRemapMethod = rmLinear;
  const Border: TCVTOOLBorderMode = bmConstant;
  const BorderColor: TRColor = 0): TMRaster;

implementation

procedure CheckWarpPolar(const MaxRadius: Double; const Mode: TCVTOOLWarpPolarMode);
begin
  if MaxRadius <= 0 then
      raise EArgumentException.CreateFmt(
        'CVTOOL WarpPolar: MaxRadius must be positive, got %.6f', [MaxRadius]);
  if (Mode = wpmLog) and (MaxRadius <= 1.0) then
      raise EArgumentException.CreateFmt(
        'CVTOOL WarpPolar: log mode needs MaxRadius > 1, got %.6f', [MaxRadius]);
end;

procedure BuildForwardMaps(const DstWidth, DstHeight: Integer;
  const CenterX, CenterY, MaxRadius: Double; const Mode: TCVTOOLWarpPolarMode;
  const MapX, MapY: TCVTOOLFloatMap);
var
  X, Y: Integer;
  KAngle, KMag, Rho, Phi, CP, SP: Double;
begin
  MapX.SetSize(DstWidth, DstHeight, 0);
  MapY.SetSize(DstWidth, DstHeight, 0);
  KAngle := 2.0 * Pi / DstHeight;
  for Y := 0 to DstHeight - 1 do
    begin
      Phi := KAngle * Y;
      CP := Cos(Phi);
      SP := Sin(Phi);
      for X := 0 to DstWidth - 1 do
        begin
          if Mode = wpmLog then
            begin
              KMag := Ln(MaxRadius) / DstWidth;
              Rho := Exp(X * KMag) - 1.0;
            end
          else
              Rho := X * MaxRadius / DstWidth;
          MapX.Value[X, Y] := CenterX + Rho * CP;
          MapY.Value[X, Y] := CenterY + Rho * SP;
        end;
    end;
end;

procedure BuildInverseMaps(const DstWidth, DstHeight: Integer;
  const SrcWidth, SrcHeight: Integer;
  const CenterX, CenterY, MaxRadius: Double; const Mode: TCVTOOLWarpPolarMode;
  const MapX, MapY: TCVTOOLFloatMap);
var
  X, Y: Integer;
  DX, DY, Angle, Radius, KAngle, KMag, Rho, Phi: Double;
begin
  MapX.SetSize(DstWidth, DstHeight, 0);
  MapY.SetSize(DstWidth, DstHeight, 0);
  KAngle := 2.0 * Pi / SrcHeight;
  if Mode = wpmLog then
      KMag := Ln(MaxRadius) / SrcWidth
  else
      KMag := MaxRadius / SrcWidth;

  for Y := 0 to DstHeight - 1 do
    for X := 0 to DstWidth - 1 do
      begin
        DX := X - CenterX;
        DY := Y - CenterY;
        Angle := ArcTan2(DY, DX);
        if Angle < 0 then
            Angle := Angle + 2.0 * Pi;
        Radius := Sqrt(DX * DX + DY * DY);
        if Mode = wpmLog then
            Rho := Ln(Radius + 1.0) / KMag
        else
            Rho := Radius / KMag;
        Phi := Angle / KAngle;
        MapX.Value[X, Y] := Rho;
        MapY.Value[X, Y] := Phi + 1.0;
      end;
end;

procedure WarpPolarPlaneTo(const Src, Dst: TRasterPlane8;
  const DstWidth, DstHeight: Integer;
  const CenterX, CenterY, MaxRadius: Double;
  const Mode: TCVTOOLWarpPolarMode; const Inverse: Boolean;
  const Method: TCVTOOLRemapMethod; const Border: TCVTOOLBorderMode;
  const BorderValue: Byte);
var
  MapX, MapY: TCVTOOLFloatMap;
  Padded, Tmp: TRasterPlane8;
begin
  if Dst = nil then
      Exit;
  CheckWarpPolar(MaxRadius, Mode);
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) or
    (DstWidth <= 0) or (DstHeight <= 0) then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;

  if Src = Dst then
    begin
      Tmp := TRasterPlane8.Create;
      try
        WarpPolarPlaneTo(Src, Tmp, DstWidth, DstHeight, CenterX, CenterY,
          MaxRadius, Mode, Inverse, Method, Border, BorderValue);
        Dst.Assign(Tmp);
      finally
        DisposeObject(Tmp);
      end;
      Exit;
    end;

  MapX := TCVTOOLFloatMap.Create;
  MapY := TCVTOOLFloatMap.Create;
  Padded := nil;
  try
    if Inverse then
      begin
        if (Src.Width < 2) or (Src.Height < 2) then
          begin
            Dst.SetSize(0, 0, 0);
            Exit;
          end;
        Padded := CopyMakeBorderPlane(Src, 0, 1, 0, 1, bmWrap, 0);
        BuildInverseMaps(DstWidth, DstHeight, Src.Width, Src.Height,
          CenterX, CenterY, MaxRadius, Mode, MapX, MapY);
        RemapPlaneTo(Padded, Dst, MapX, MapY, Method, Border, BorderValue);
      end
    else
      begin
        BuildForwardMaps(DstWidth, DstHeight, CenterX, CenterY, MaxRadius,
          Mode, MapX, MapY);
        RemapPlaneTo(Src, Dst, MapX, MapY, Method, Border, BorderValue);
      end;
  finally
    if Padded <> nil then
        DisposeObject(Padded);
    DisposeObject(MapX);
    DisposeObject(MapY);
  end;
end;

function WarpPolarPlane(const Src: TRasterPlane8;
  const DstWidth, DstHeight: Integer;
  const CenterX, CenterY, MaxRadius: Double;
  const Mode: TCVTOOLWarpPolarMode; const Inverse: Boolean;
  const Method: TCVTOOLRemapMethod; const Border: TCVTOOLBorderMode;
  const BorderValue: Byte): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  WarpPolarPlaneTo(Src, Result, DstWidth, DstHeight, CenterX, CenterY,
    MaxRadius, Mode, Inverse, Method, Border, BorderValue);
end;

procedure WarpPolarRasterTo(const Src, Dst: TMRaster;
  const DstWidth, DstHeight: Integer;
  const CenterX, CenterY, MaxRadius: Double;
  const Mode: TCVTOOLWarpPolarMode; const Inverse: Boolean;
  const Method: TCVTOOLRemapMethod; const Border: TCVTOOLBorderMode;
  const BorderColor: TRColor);
var
  MapX, MapY: TCVTOOLFloatMap;
  SrcPlane, Padded: TRasterPlane8;
  PlaneR, PlaneG, PlaneB, PlaneA: TRasterPlane8;
  Tmp: TMRaster;
  C: TRColorEntry;
  X, Y: Integer;
begin
  if Dst = nil then
      Exit;
  CheckWarpPolar(MaxRadius, Mode);
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) or
    (DstWidth <= 0) or (DstHeight <= 0) then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;

  if Src = Dst then
    begin
      Tmp := TMRaster.Create;
      try
        WarpPolarRasterTo(Src, Tmp, DstWidth, DstHeight, CenterX, CenterY,
          MaxRadius, Mode, Inverse, Method, Border, BorderColor);
        Dst.Assign(Tmp);
      finally
        DisposeObject(Tmp);
      end;
      Exit;
    end;

  MapX := TCVTOOLFloatMap.Create;
  MapY := TCVTOOLFloatMap.Create;
  SrcPlane := TRasterPlane8.Create;
  PlaneR := TRasterPlane8.Create;
  PlaneG := TRasterPlane8.Create;
  PlaneB := TRasterPlane8.Create;
  PlaneA := TRasterPlane8.Create;
  Padded := nil;
  try
    if Inverse then
      begin
        if (Src.Width < 2) or (Src.Height < 2) then
          begin
            Dst.SetSize(0, 0, 0);
            Exit;
          end;
        BuildInverseMaps(DstWidth, DstHeight, Src.Width, Src.Height,
          CenterX, CenterY, MaxRadius, Mode, MapX, MapY);
      end
    else
        BuildForwardMaps(DstWidth, DstHeight, CenterX, CenterY, MaxRadius,
          Mode, MapX, MapY);

    C := TRColorEntry(BorderColor);
    SrcPlane.BuildFromChannel(Src, mpR);
    if Inverse then
      begin
        Padded := CopyMakeBorderPlane(SrcPlane, 0, 1, 0, 1, bmWrap, 0);
        RemapPlaneTo(Padded, PlaneR, MapX, MapY, Method, Border, C.R);
        DisposeObject(Padded);
        Padded := nil;
      end
    else
        RemapPlaneTo(SrcPlane, PlaneR, MapX, MapY, Method, Border, C.R);

    SrcPlane.BuildFromChannel(Src, mpG);
    if Inverse then
      begin
        Padded := CopyMakeBorderPlane(SrcPlane, 0, 1, 0, 1, bmWrap, 0);
        RemapPlaneTo(Padded, PlaneG, MapX, MapY, Method, Border, C.G);
        DisposeObject(Padded);
        Padded := nil;
      end
    else
        RemapPlaneTo(SrcPlane, PlaneG, MapX, MapY, Method, Border, C.G);

    SrcPlane.BuildFromChannel(Src, mpB);
    if Inverse then
      begin
        Padded := CopyMakeBorderPlane(SrcPlane, 0, 1, 0, 1, bmWrap, 0);
        RemapPlaneTo(Padded, PlaneB, MapX, MapY, Method, Border, C.B);
        DisposeObject(Padded);
        Padded := nil;
      end
    else
        RemapPlaneTo(SrcPlane, PlaneB, MapX, MapY, Method, Border, C.B);

    SrcPlane.BuildFromChannel(Src, mpA);
    if Inverse then
      begin
        Padded := CopyMakeBorderPlane(SrcPlane, 0, 1, 0, 1, bmWrap, 0);
        RemapPlaneTo(Padded, PlaneA, MapX, MapY, Method, Border, C.A);
        DisposeObject(Padded);
        Padded := nil;
      end
    else
        RemapPlaneTo(SrcPlane, PlaneA, MapX, MapY, Method, Border, C.A);

    Dst.SetSize(DstWidth, DstHeight, 0);
    for Y := 0 to Dst.Height - 1 do
      for X := 0 to Dst.Width - 1 do
          Dst.Pixel[X, Y] := RColor(PlaneR.Pixel[X, Y], PlaneG.Pixel[X, Y],
            PlaneB.Pixel[X, Y], PlaneA.Pixel[X, Y]);
  finally
    if Padded <> nil then
        DisposeObject(Padded);
    DisposeObject(MapX);
    DisposeObject(MapY);
    DisposeObject(SrcPlane);
    DisposeObject(PlaneR);
    DisposeObject(PlaneG);
    DisposeObject(PlaneB);
    DisposeObject(PlaneA);
  end;
end;

function WarpPolarRaster(const Src: TMRaster;
  const DstWidth, DstHeight: Integer;
  const CenterX, CenterY, MaxRadius: Double;
  const Mode: TCVTOOLWarpPolarMode; const Inverse: Boolean;
  const Method: TCVTOOLRemapMethod; const Border: TCVTOOLBorderMode;
  const BorderColor: TRColor): TMRaster;
begin
  Result := TMRaster.Create;
  WarpPolarRasterTo(Src, Result, DstWidth, DstHeight, CenterX, CenterY,
    MaxRadius, Mode, Inverse, Method, Border, BorderColor);
end;

end.
