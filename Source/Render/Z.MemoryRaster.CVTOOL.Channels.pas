{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : channel split, merge and swap for TRasterColor.      * }
{ *                                                                              * }
{ * Source of truth: modules/core/src/split.cpp and merge.cpp, plus the channel  * }
{ * order documented by TRasterColor: B, G, R, A in ascending byte order.        * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ * - Split writes one byte plane per channel; merge rebuilds a raster.          * }
{ * - Missing colour planes are zero and a missing alpha plane is opaque.        * }
{ * - Dimensions of all supplied planes must agree, otherwise merge raises.      * }
{ * - Split and swap are alias safe; merge only reads its plane inputs.          * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Channels;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base;

type
  TCVTOOLChannel = (tcBlue, tcGreen, tcRed, tcAlpha);

function ChannelOffset(const Channel: TCVTOOLChannel): Byte;

procedure SplitChannelTo(const Src: TMRaster; const Channel: TCVTOOLChannel;
  const Dst: TRasterPlane8);

function SplitChannel(const Src: TMRaster;
  const Channel: TCVTOOLChannel): TRasterPlane8;

{ Splits into the four optional planes. A nil plane is skipped. }
procedure SplitRasterTo(const Src: TMRaster;
  const B, G, R, A: TRasterPlane8);

{ Rebuilds a raster from optional planes. Nil colour planes are zero; a nil
  alpha plane is opaque. All supplied planes must share one size. }
procedure MergeRasterTo(const B, G, R, A: TRasterPlane8; const Dst: TMRaster);

function MergeRaster(const B, G, R, A: TRasterPlane8): TMRaster;

procedure MergeRGBTo(const B, G, R: TRasterPlane8; const Dst: TMRaster);

function MergeRGB(const B, G, R: TRasterPlane8): TMRaster;

procedure SwapChannelsTo(const Src, Dst: TMRaster;
  const First, Second: TCVTOOLChannel);

function SwapChannels(const Src: TMRaster;
  const First, Second: TCVTOOLChannel): TMRaster;

implementation

function ChannelOffset(const Channel: TCVTOOLChannel): Byte;
begin
  case Channel of
    tcBlue: Result := 0;
    tcGreen: Result := 1;
    tcRed: Result := 2;
    else Result := 3;
  end;
end;

procedure SplitChannelTo(const Src: TMRaster; const Channel: TCVTOOLChannel;
  const Dst: TRasterPlane8);
var
  X, Y: Integer;
  C: TRColor;
  P: PByte;
begin
  if Dst = nil then
      Exit;
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;
  Dst.SetSize(Src.Width, Src.Height, 0);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        C := Src.Pixel[X, Y];
        P := @C;
        Dst.Pixel[X, Y] := P[ChannelOffset(Channel)];
      end;
end;

function SplitChannel(const Src: TMRaster;
  const Channel: TCVTOOLChannel): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    SplitChannelTo(Src, Channel, Result);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure SplitRasterTo(const Src: TMRaster;
  const B, G, R, A: TRasterPlane8);
begin
  if B <> nil then
      SplitChannelTo(Src, tcBlue, B);
  if G <> nil then
      SplitChannelTo(Src, tcGreen, G);
  if R <> nil then
      SplitChannelTo(Src, tcRed, R);
  if A <> nil then
      SplitChannelTo(Src, tcAlpha, A);
end;

procedure CheckPlaneSizes(const B, G, R, A: TRasterPlane8;
  out W, H: Integer);
var
  I, Count: Integer;
  P: TRasterPlane8;
begin
  W := 0;
  H := 0;
  Count := 0;
  for I := 0 to 3 do
    begin
      case I of
        0: P := B;
        1: P := G;
        2: P := R;
        else P := A;
      end;
      if P <> nil then
        begin
          if Count = 0 then
            begin
              W := P.Width;
              H := P.Height;
            end
          else if (P.Width <> W) or (P.Height <> H) then
              raise EArgumentException.CreateFmt(
                'CVTOOL merge: plane size %dx%d does not match %dx%d',
                [P.Width, P.Height, W, H]);
          Inc(Count);
        end;
    end;
end;

procedure MergeRasterTo(const B, G, R, A: TRasterPlane8; const Dst: TMRaster);
var
  X, Y, W, H: Integer;
  Line: PRColorArray;
  BV, GV, RV, AV: Byte;
begin
  if Dst = nil then
      Exit;
  CheckPlaneSizes(B, G, R, A, W, H);
  if (W <= 0) or (H <= 0) then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;
  Dst.SetSize(W, H);
  for Y := 0 to H - 1 do
    begin
      Line := Dst.ScanLine[Y];
      for X := 0 to W - 1 do
        begin
          if B = nil then
              BV := 0
          else
              BV := B.Pixel[X, Y];
          if G = nil then
              GV := 0
          else
              GV := G.Pixel[X, Y];
          if R = nil then
              RV := 0
          else
              RV := R.Pixel[X, Y];
          if A = nil then
              AV := 255
          else
              AV := A.Pixel[X, Y];
          Line^[X] := RColor(RV, GV, BV, AV);
        end;
    end;
end;

function MergeRaster(const B, G, R, A: TRasterPlane8): TMRaster;
begin
  Result := TMRaster.Create;
  try
    MergeRasterTo(B, G, R, A, Result);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure MergeRGBTo(const B, G, R: TRasterPlane8; const Dst: TMRaster);
begin
  MergeRasterTo(B, G, R, nil, Dst);
end;

function MergeRGB(const B, G, R: TRasterPlane8): TMRaster;
begin
  Result := MergeRaster(B, G, R, nil);
end;

procedure SwapChannelsTo(const Src, Dst: TMRaster;
  const First, Second: TCVTOOLChannel);
var
  X, Y: Integer;
  C: TRColor;
  P: PByte;
  O1, O2: Byte;
  Tmp: Byte;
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
  O1 := ChannelOffset(First);
  O2 := ChannelOffset(Second);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        C := Src.Pixel[X, Y];
        P := @C;
        Tmp := P[O1];
        P[O1] := P[O2];
        P[O2] := Tmp;
        Dst.Pixel[X, Y] := C;
      end;
end;

function SwapChannels(const Src: TMRaster;
  const First, Second: TCVTOOLChannel): TMRaster;
begin
  Result := TMRaster.Create;
  try
    SwapChannelsTo(Src, Result, First, Second);
  except
    DisposeObject(Result);
    raise;
  end;
end;

end.
