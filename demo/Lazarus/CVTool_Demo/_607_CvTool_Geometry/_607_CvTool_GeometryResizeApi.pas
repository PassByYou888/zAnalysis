unit _607_CvTool_GeometryResizeApi;

{
  Thin adapter around the CVTOOL Resize unit for the _607 page.

  Reason for the indirection: Resize declares TCVTOOLResizeMethod = (rmNearest,
  rmLinear, rmArea, rmCubic) while Remap declares TCVTOOLRemapMethod = (rmNearest,
  rmLinear).  Delphi resolves those enum member names unqualified, so a page
  that uses both units cannot say "rmLinear" without the compiler picking one
  and rejecting the other.  Since the library does not enable SCOPEDENUMS,
  this unit isolates the Resize names behind an explicit ordinal selector,
  which also documents the mapping in one place.

  Ported from S:\CVTool_Demo\_607_CvTool_Geometry\CV607ResizeApi.pas.  What
  changed: the unit name carries the demo prefix; System.* RTL prefixes -> plain
  FPC unit names; the FPC_DELPHI_MODE define is gone, the unit only needs
  {$MODE DELPHI}.  FPC is case insensitive like Delphi, so the same ambiguity
  this unit exists to avoid would bite here too.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math, Types,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Resize;

type
  { Selector indexes into TCVTOOLResizeMethod in declaration order. }
  TCV607ResizeSelector = (rsNearest, rsLinear, rsArea, rsCubic);

function ResizeBySelector(const Src: TRasterPlane8;
  const DstWidth, DstHeight: Integer;
  const Selector: TCV607ResizeSelector): TRasterPlane8;

implementation

function ResizeBySelector(const Src: TRasterPlane8;
  const DstWidth, DstHeight: Integer;
  const Selector: TCV607ResizeSelector): TRasterPlane8;
var
  Method: TCVTOOLResizeMethod;
begin
  case Selector of
    rsNearest: Method := rmNearest;
    rsLinear: Method := rmLinear;
    rsArea: Method := rmArea;
  else
    Method := rmCubic;
  end;
  Result := ResizePlane(Src, DstWidth, DstHeight, Method);
end;

end.
