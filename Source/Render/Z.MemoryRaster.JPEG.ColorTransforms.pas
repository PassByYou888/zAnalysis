{ ****************************************************************************** }
{ * Color Transforms for JPEG support                                          * }
{ ****************************************************************************** }

unit Z.MemoryRaster.JPEG.ColorTransforms;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{$R-}

{ Colour transforms walk several pixels through one typed pointer
  (e.g. "(D + 1)^ := C"), which needs pointer math.  Z.Define.inc switches it
  off globally, so every unit that needs it re-enables it here. }
{$POINTERMATH ON}

interface

uses Z.Core, Z.MemoryRaster.JPEG.Type_LIB;

// Fixed point scale of the JFIF colour matrices.  This *must* be a compile time
// constant rather than an object field: a shift count read from a field forces
// FPC to emit "movslq field,%r12 / movl %r12d,%ecx / shrl %cl,%reg" for every
// colour component of every pixel, i.e. three variable shifts and three 64bit
// sign extends per pixel.  With a constant the same work becomes "shrl $10".
// The constants sit in the interface because RangeLimitDescale, which uses them,
// is an inline function and an inline body may not reference implementation
// section symbols.
const
  cJfifColorConvBits = 10;
  cJfifColorConvScale = 1 shl cJfifColorConvBits;   // 1024

type
  // Abstract color transform
  TColorTransform = class(TJPEG_Persistent)
  public
    constructor Create; virtual;
    // Dest cellstride (#bytes per cell)
    function DstCellStride: Integer; virtual; abstract;
    // Source cellstride (#bytes per cell)
    function SrcCellStride: Integer; virtual; abstract;
    // Transform Count colors from Source to Dest
    procedure Transform(Source, Dest: Pointer; Count: Integer); virtual; abstract;
  end;

  // Transform class
  TColorTransformClass = class of TColorTransform;

  // Null transform: 8bit/pixel direct copy.
  TNullTransform8bit = class(TColorTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // Null transform: 16bit/pixel direct copy.
  TNullTransform16bit = class(TColorTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // Null transform: 24bit/pixel direct copy.
  TNullTransform24bit = class(TColorTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // Null transform: 32bit/pixel direct copy.
  TNullTransform32bit = class(TColorTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // Invert gray values from 0->255 and 255->0
  TTransformInverseGray8bit = class(TColorTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // Inversion transform: invert colour triplets RGB->BGR, can be used for any
  // 24bit triplet of colours that needs to be inverted in order.
  TTransformInvertTriplet24bit = class(TColorTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // Abstract JFIF transform (transforms used by JPEG's JFIF spec)
  // JFIF uses YCbCr with ITU-R BT.601 (formerly CCIR 601) matrix.
  // Reference: https://www.w3.org/Graphics/JPEG/jfif3.pdf
  TJfifTransform = class(TColorTransform)
  private
    // Fixed-point scale factor (1024).  Note that the number of bits lives in the
    // unit level constant cJfifColorConvBits: the descale has to use a constant
    // shift count, a field would turn it into a variable shift per component.
    FColorConvScale: Integer;
    function RangeLimitDescale(A: Integer): Integer; inline;
  public
    constructor Create; override;
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
  end;

  // Abstract JFIF forward transform (YCbCr to RGB space)
  TJfifFwdTransform = class(TJfifTransform)
  private
    FCbtoBT: array [0 .. 255] of Integer;
    FCbtoGT: array [0 .. 255] of Integer;
    FCrtoGT: array [0 .. 255] of Integer;
    FCrtoRT: array [0 .. 255] of Integer;
    FY_toRT: array [0 .. 255] of Integer;
    F__toB: Integer;
    F__toG: Integer;
    F__toR: Integer;
    procedure InitYCbCrTables;
  public
    constructor Create; override;
  end;

  // Abstract JFIF inverse transform (RGB to YCbCr space)
  TJfifInvTransform = class(TJfifTransform)
  private
    FBtoCb: array [0 .. 255] of Integer;
    FBtoCr: array [0 .. 255] of Integer;
    FBtoY_: array [0 .. 255] of Integer;
    FGtoCb: array [0 .. 255] of Integer;
    FGtoCr: array [0 .. 255] of Integer;
    FGtoY_: array [0 .. 255] of Integer;
    FRtoCb: array [0 .. 255] of Integer;
    FRtoCr: array [0 .. 255] of Integer;
    FRtoY_: array [0 .. 255] of Integer;
    F__toCb: Integer;
    F__toCr: Integer;
    procedure InitRGBToYCbCrTables;
  public
    constructor Create; override;
  end;

  // Y-Cb-Cr (24bit) to BGR (24bit) colour transform.
  TTransformYCbCrToBGR = class(TJfifFwdTransform)
  public
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // Y-Cb-Cr (24bit) to BGRA (32bit) colour transform.
  TTransformYCbCrToBGRA = class(TJfifFwdTransform)
  public
    function DstCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // Y-Cb-Cr (24bit) to gray (8bit) colour transform.
  TTransformYCbCrToGray = class(TJfifFwdTransform)
  public
    function DstCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // Y-Cb-Cr-A (32bit) to BGR (24bit) colour transform.
  TTransformYCbCrAToBGR = class(TJfifFwdTransform)
  public
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // YCbCrK to BGR. YCbCr is first converted to CMY, then CMYK is converted to RGB
  TTransformYCbCrKToBGR = class(TJfifFwdTransform)
  public
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // YCbCrK to BGRA.
  TTransformYCbCrKToBGRA = class(TJfifFwdTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // Y-Cb-Cr-A (32bit) to BGRA (32bit) colour transform.
  TTransformYCbCrAToBGRA = class(TJfifFwdTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // CMYK (32bit) to BGR (24bit) colour transform.
  // This expects inverted CMYK (as saved by Photoshop-compatible encoder).
  // It first un-inverts the values, then applies simple CMYK->RGB formula.
  TTransformCMYKToBGR = class(TColorTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // CMYK (32bit) to BGR (24bit) colour transform, Adobe specific.
  // Expects inverted CMYK input, un-inverts then applies Adobe formula.
  TTransformCMYKToBGR_Adobe = class(TColorTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // CMYK (32bit) to BGRA (32bit) colour transform, Adobe specific.
  // Expects inverted CMYK input, un-inverts then applies Adobe formula.
  TTransformCMYKToBGRA_Adobe = class(TColorTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // RGB (BGR) to CMYK colour transform for encoding.
  // Produces inverted CMYK (Photoshop-compatible).
  TTransformBGRToCMYK = class(TColorTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // RGBA (BGRA) to CMYK colour transform for encoding (alpha channel ignored).
  // Produces inverted CMYK (Photoshop-compatible).
  TTransformBGRAToCMYK = class(TColorTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // YCCK (32bit) to BGR (24bit) colour transform.
  TTransformYCCKToBGR = class(TJfifFwdTransform)
  public
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // YCCK (32bit) to BGRA (32bit) colour transform.
  TTransformYCCKToBGRA = class(TJfifFwdTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // YCCK to BGR color transform, as Adobe does it.
  TTransformYCCKToBGR_Adobe = class(TJfifFwdTransform)
  private
    F0_65: Integer;
    F44_8: Integer;
    procedure InitConst;
  public
    constructor Create; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // Gray (8bit) to BGR (24bit) transform.
  TTransformGrayToBGR = class(TColorTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // Gray (8bit) to BGRA (32bit) transform.
  TTransformGrayToBGRA = class(TColorTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // Gray + Alpha (16bit) to BGR (24bit) transform.
  TTransformGrayAToBGR = class(TColorTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // Gray + Alpha (16bit) to BGRA (32bit) transform.
  TTransformGrayAToBGRA = class(TColorTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // RGB (24bit) to BGRA (32bit) transform.
  TTransformRGBToBGRA = class(TColorTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // RGBA (32bit) to BGR (24bit) transform.
  TTransformRGBAToBGR = class(TColorTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // BGRA (32bit) to BGR (24bit) transform with background color.
  TTransformBGRAToBGR = class(TColorTransform)
  private
    FBkColor: Cardinal;
    function GetBkColor: Cardinal;
    procedure SetBkColor(const Value: Cardinal);
  public
    constructor Create; override;
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
    property BkColor: Cardinal read GetBkColor write SetBkColor;
  end;

  // RGB (24bit) to Y-Cb-Cr (24bit) colour transform.
  TTransformBGRToYCbCr = class(TJfifInvTransform)
  public
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // RGB (24bit) to Gray (8bit) colour transform.
  TTransformBGRToGray = class(TJfifInvTransform)
  public
    function DstCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // RGB (24bit) to GrayA (16bit) colour transform.
  TTransformBGRToGrayA = class(TJfifInvTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // RGBA (32bit) to Gray (8bit) colour transform.
  TTransformBGRAToGray = class(TJfifInvTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // RGBA (32bit) to GrayA (16bit) colour transform.
  TTransformBGRAToGrayA = class(TJfifInvTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // RGBA (32bit) to Y-Cb-Cr-A (32bit) colour transform.
  TTransformBGRAToYCbCrA = class(TJfifInvTransform)
  public
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // RGBA (32bit) to Y-Cb-Cr (24bit) colour transform.
  TTransformBGRAToYCbCr = class(TJfifInvTransform)
  public
    function SrcCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // CIE L*a*b* (24bit) to BGR (24bit)
  TTransformCIELabToBGR = class(TNullTransform24bit)
  private
    FAmax: Double;
    FAmin: Double;
    FAofs: Integer;
    FBmax: Double;
    FBmin: Double;
    FBofs: Integer;
    FXw: Double;
    FYw: Double;
    FZw: Double;
  public
    constructor Create; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
    property Amax: Double read FAmax write FAmax;
    property Amin: Double read FAmin write FAmin;
    property Aofs: Integer read FAofs write FAofs;
    property Bmax: Double read FBmax write FBmax;
    property Bmin: Double read FBmin write FBmin;
    property Bofs: Integer read FBofs write FBofs;
    property Xw: Double read FXw write FXw;
    property Yw: Double read FYw write FYw;
    property Zw: Double read FZw write FZw;
  end;

  // ITU CIE L*a*b* (24bit) to BGR (24bit)
  TTransformITUCIELabToBGR = class(TTransformCIELabToBGR)
  public
    constructor Create; override;
  end;

  // CIE L*a*b* (24bit) to BGRA (32bit)
  TTransformCIELabToBGRA = class(TNullTransform32bit)
  private
    FAmax: Double;
    FAmin: Double;
    FAofs: Integer;
    FBmax: Double;
    FBmin: Double;
    FBofs: Integer;
    FXw: Double;
    FYw: Double;
    FZw: Double;
  public
    constructor Create; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
    property Amax: Double read FAmax write FAmax;
    property Amin: Double read FAmin write FAmin;
    property Aofs: Integer read FAofs write FAofs;
    property Bmax: Double read FBmax write FBmax;
    property Bmin: Double read FBmin write FBmin;
    property Bofs: Integer read FBofs write FBofs;
    property Xw: Double read FXw write FXw;
    property Yw: Double read FYw write FYw;
    property Zw: Double read FZw write FZw;
  end;

  // ITU CIE L*a*b* (24bit) to BGRA (32bit)
  TTransformITUCIELabToBGRA = class(TTransformCIELabToBGRA)
  public
    constructor Create; override;
  end;

  // Abstract YUV transform
  TYuvTransform = class(TColorTransform)
  private
    FBias: Integer;
    FMaxValue: Integer;
    FPrecision: Integer;
    FScaleFact: Integer;
    function Clip(Value_: Integer): Integer;
    procedure InitScaleFact;
  public
    constructor Create; override;
    function DstCellStride: Integer; override;
    function SrcCellStride: Integer; override;
  end;

  // YUV forward transform
  TYuvFwdTransform = class(TYuvTransform)
  private
    FUtoB: array [0 .. 255] of Integer;
    FUtoG: array [0 .. 255] of Integer;
    FVtoG: array [0 .. 255] of Integer;
    FVtoR: array [0 .. 255] of Integer;
    FYtoB: array [0 .. 255] of Integer;
    FYtoG: array [0 .. 255] of Integer;
    FYtoR: array [0 .. 255] of Integer;
    procedure InitTables;
  public
    constructor Create; override;
  end;

  TTransformYUVToRGB = class(TYuvFwdTransform)
  public
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  TTransformYUVToCMYK = class(TYuvFwdTransform)
  public
    function DstCellStride: Integer; override;
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

  // YUV inverse transform
  TYuvInvTransform = class(TYuvTransform)
  private
    FUfromB: array [0 .. 255] of Integer;
    FUfromG: array [0 .. 255] of Integer;
    FUfromR: array [0 .. 255] of Integer;
    FVfromB: array [0 .. 255] of Integer;
    FVfromG: array [0 .. 255] of Integer;
    FVfromR: array [0 .. 255] of Integer;
    FYfromB: array [0 .. 255] of Integer;
    FYfromG: array [0 .. 255] of Integer;
    FYfromR: array [0 .. 255] of Integer;
    procedure InitTables;
  public
    constructor Create; override;
  end;

  TTransformRGBToYUV = class(TYuvInvTransform)
  public
    procedure Transform(Source, Dest: Pointer; Count: Integer); override;
  end;

implementation

uses Math;

{ TColorTransform }

constructor TColorTransform.Create;
begin
  inherited Create;
end;

{ TNullTransform8bit }

function TNullTransform8bit.DstCellStride: Integer;
begin
  Result := 1;
end;

function TNullTransform8bit.SrcCellStride: Integer;
begin
  Result := 1;
end;

procedure TNullTransform8bit.Transform(Source, Dest: Pointer; Count: Integer);
begin
  CopyPtr(Source, Dest, Count);
end;

{ TNullTransform16bit }

function TNullTransform16bit.DstCellStride: Integer;
begin
  Result := 2;
end;

function TNullTransform16bit.SrcCellStride: Integer;
begin
  Result := 2;
end;

procedure TNullTransform16bit.Transform(Source, Dest: Pointer; Count: Integer);
begin
  CopyPtr(Source, Dest, Count * 2);
end;

{ TNullTransform24bit }

function TNullTransform24bit.DstCellStride: Integer;
begin
  Result := 3;
end;

function TNullTransform24bit.SrcCellStride: Integer;
begin
  Result := 3;
end;

procedure TNullTransform24bit.Transform(Source, Dest: Pointer; Count: Integer);
begin
  CopyPtr(Source, Dest, Count * 3);
end;

{ TNullTransform32bit }

function TNullTransform32bit.DstCellStride: Integer;
begin
  Result := 4;
end;

function TNullTransform32bit.SrcCellStride: Integer;
begin
  Result := 4;
end;

procedure TNullTransform32bit.Transform(Source, Dest: Pointer; Count: Integer);
begin
  CopyPtr(Source, Dest, Count * 4);
end;

{ TTransformInverseGray8bit }

function TTransformInverseGray8bit.DstCellStride: Integer;
begin
  Result := 1;
end;

function TTransformInverseGray8bit.SrcCellStride: Integer;
begin
  Result := 1;
end;

procedure TTransformInverseGray8bit.Transform(Source, Dest: Pointer; Count: Integer);
var
  G, IG: PByte;
begin
  G := Source;
  IG := Dest;
  while Count > 0 do
    begin
      IG^ := G^ xor $FF;
      inc(G);
      inc(IG);
      dec(Count);
    end;
end;

{ TTransformInvertTriplet24bit }

function TTransformInvertTriplet24bit.DstCellStride: Integer;
begin
  Result := 3;
end;

function TTransformInvertTriplet24bit.SrcCellStride: Integer;
begin
  Result := 3;
end;

procedure TTransformInvertTriplet24bit.Transform(Source, Dest: Pointer; Count: Integer);
var
  T: byte;
  X1S, X2S, X3S: PByte;
  X1D, X2D, X3D: PByte;
begin
  X1S := Source;
  X2S := Source;
  inc(X2S);
  X3S := Source;
  inc(X3S, 2);
  X3D := Dest;
  X2D := Dest;
  inc(X2D);
  X1D := Dest;
  inc(X1D, 2);

  if Source = Dest then
    begin
      while Count > 0 do
        begin
          T := X1S^;
          X1S^ := X3S^;
          X3S^ := T;
          inc(X1S, 3);
          inc(X3S, 3);
          dec(Count);
        end;
    end
  else
    begin
      while Count > 0 do
        begin
          X1D^ := X1S^;
          X2D^ := X2S^;
          X3D^ := X3S^;
          inc(X1S, 3);
          inc(X2S, 3);
          inc(X3S, 3);
          inc(X1D, 3);
          inc(X2D, 3);
          inc(X3D, 3);
          dec(Count);
        end;
    end;
end;

{ TJfifTransform }

constructor TJfifTransform.Create;
begin
  inherited Create;
  // Keep the field for the table initialisation and the K channel maths below;
  // the hot descale path uses the constants above.
  FColorConvScale := cJfifColorConvScale;
end;

function TJfifTransform.DstCellStride: Integer;
begin
  Result := 3;
end;

function TJfifTransform.RangeLimitDescale(A: Integer): Integer;
begin
  // The old code was "A div FColorConvScale" plus a clamp of the *result*.
  // For every A <= 0 the division yields a value <= 0 which was clamped to 0,
  // so those inputs can be short-circuited before the shift.  That keeps the
  // output bit identical while allowing a shift (1 cycle) instead of an idiv
  // (~20..40 cycles) for the overwhelmingly common positive case.
  //
  // Do not replace the two comparisons with a sign-mask construction: that
  // variant (M := -(Cardinal(A) shr 31) and then two mask operations per clamp)
  // is branch free but costs 17 micro ops instead of 5, and an interleaved A/B
  // on real photographs showed the whole decode 20 % slower.  The branches are
  // well predicted on photographic data; only synthetic noise input makes them
  // mispredict, which makes a random-data micro benchmark misleading here.
  if A <= 0 then
      Result := 0
  else
    begin
      Result := A shr cJfifColorConvBits;
      if Result > 255 then
          Result := 255;
    end;
end;

function TJfifTransform.SrcCellStride: Integer;
begin
  Result := 3;
end;

{ TJfifFwdTransform }

constructor TJfifFwdTransform.Create;
begin
  inherited Create;
  InitYCbCrTables;
end;

procedure TJfifFwdTransform.InitYCbCrTables;
// JFIF YCbCr to RGB (ITU-R BT.601)
// Constants from JFIF spec:
// R = Y + 1.402 (Cr-128)
// G = Y - 0.34414 (Cb-128) - 0.71414 (Cr-128)
// B = Y + 1.772 (Cb-128)
var
  i: Integer;
begin
  F__toR := Round(-179.456 * FColorConvScale);
  F__toG := Round(135.53664 * FColorConvScale);
  F__toB := Round(-226.816 * FColorConvScale);
  for i := 0 to 255 do
    begin
      FY_toRT[i] := Round(1 * FColorConvScale * i);
      FCrtoRT[i] := Round(1.402 * FColorConvScale * i);
      FCbtoGT[i] := Round(-0.34414 * FColorConvScale * i);
      FCrtoGT[i] := Round(-0.71414 * FColorConvScale * i);
      FCbtoBT[i] := Round(1.772 * FColorConvScale * i);
    end;
end;

{ TTransformYCbCrToBGR }

procedure TTransformYCbCrToBGR.Transform(Source, Dest: Pointer; Count: Integer);
var
  R, G, B, Y, Cb, Cr: PByte;
  Yi, Ri, Gi, Bi: Integer;
begin
  Y := Source;
  Cb := Source;
  inc(Cb);
  Cr := Source;
  inc(Cr, 2);

  B := Dest;
  G := Dest;
  inc(G);
  R := Dest;
  inc(R, 2);

  while Count > 0 do
    begin
      Yi := FY_toRT[Y^];
      Ri := Yi + FCrtoRT[Cr^] + F__toR;
      Gi := Yi + FCbtoGT[Cb^] + FCrtoGT[Cr^] + F__toG;
      Bi := Yi + FCbtoBT[Cb^] + F__toB;
      R^ := RangeLimitDescale(Ri);
      G^ := RangeLimitDescale(Gi);
      B^ := RangeLimitDescale(Bi);

      inc(Y, 3);
      inc(Cb, 3);
      inc(Cr, 3);
      inc(R, 3);
      inc(G, 3);
      inc(B, 3);
      dec(Count);
    end;
end;

{ TTransformYCbCrToBGRA }

function TTransformYCbCrToBGRA.DstCellStride: Integer;
begin
  Result := 4;
end;

procedure TTransformYCbCrToBGRA.Transform(Source, Dest: Pointer; Count: Integer);
var
  S: PByte;
  D: PCardinal;
  Yi, Ri, Gi, Bi: Integer;
  C: Cardinal;
begin
  S := Source;
  D := PCardinal(Dest);

  while Count > 0 do
    begin
      Yi := FY_toRT[S[0]];                              // Y
      Ri := Yi + FCrtoRT[S[2]] + F__toR;                 // R
      Gi := Yi + FCbtoGT[S[1]] + FCrtoGT[S[2]] + F__toG; // G
      Bi := Yi + FCbtoBT[S[1]] + F__toB;                 // B

      // Build the BGRA cell in memory order (B,G,R,A on little endian) and store
      // it with a single 32bit write instead of four byte writes.
      C := $FF000000;
      C := C or (Cardinal(RangeLimitDescale(Bi)));
      C := C or (Cardinal(RangeLimitDescale(Gi)) shl 8);
      C := C or (Cardinal(RangeLimitDescale(Ri)) shl 16);
      D^ := C;
      inc(S, 3);
      inc(D);
      dec(Count);
    end;
end;

{ TTransformYCbCrToGray }

function TTransformYCbCrToGray.DstCellStride: Integer;
begin
  Result := 1;
end;

procedure TTransformYCbCrToGray.Transform(Source, Dest: Pointer; Count: Integer);
var
  G, Y: PByte;
begin
  Y := Source;
  G := Dest;
  while Count > 0 do
    begin
      G^ := Y^;
      inc(Y, 3);
      inc(G);
      dec(Count);
    end;
end;

{ TTransformYCbCrAToBGR }

function TTransformYCbCrAToBGR.SrcCellStride: Integer;
begin
  Result := 4;
end;

procedure TTransformYCbCrAToBGR.Transform(Source, Dest: Pointer; Count: Integer);
var
  R, G, B, Y, Cb, Cr: PByte;
  Yi, Ri, Gi, Bi: Integer;
begin
  Y := Source;
  Cb := Source;
  inc(Cb);
  Cr := Source;
  inc(Cr, 2);

  B := Dest;
  G := Dest;
  inc(G);
  R := Dest;
  inc(R, 2);

  while Count > 0 do
    begin
      Yi := FY_toRT[Y^];
      Ri := Yi + FCrtoRT[Cr^] + F__toR;
      Gi := Yi + FCbtoGT[Cb^] + FCrtoGT[Cr^] + F__toG;
      Bi := Yi + FCbtoBT[Cb^] + F__toB;
      R^ := RangeLimitDescale(Ri);
      G^ := RangeLimitDescale(Gi);
      B^ := RangeLimitDescale(Bi);
      inc(Y, 4);
      inc(Cb, 4);
      inc(Cr, 4);
      inc(R, 3);
      inc(G, 3);
      inc(B, 3);
      dec(Count);
    end;
end;

{ TTransformYCbCrAToBGRA }

function TTransformYCbCrAToBGRA.DstCellStride: Integer;
begin
  Result := 4;
end;

function TTransformYCbCrAToBGRA.SrcCellStride: Integer;
begin
  Result := 4;
end;

procedure TTransformYCbCrAToBGRA.Transform(Source, Dest: Pointer; Count: Integer);
var
  S: PByte;
  D: PCardinal;
  Yi, Ri, Gi, Bi: Integer;
  C: Cardinal;
begin
  S := Source;
  D := PCardinal(Dest);

  while Count > 0 do
    begin
      Yi := FY_toRT[S[0]];
      Ri := Yi + FCrtoRT[S[2]] + F__toR;
      Gi := Yi + FCbtoGT[S[1]] + FCrtoGT[S[2]] + F__toG;
      Bi := Yi + FCbtoBT[S[1]] + F__toB;

      // Alpha is taken straight from the source (YA byte, offset 3).
      C := Cardinal(S[3]) shl 24;
      C := C or (Cardinal(RangeLimitDescale(Bi)));
      C := C or (Cardinal(RangeLimitDescale(Gi)) shl 8);
      C := C or (Cardinal(RangeLimitDescale(Ri)) shl 16);
      D^ := C;

      inc(S, 4);
      inc(D);
      dec(Count);
    end;
end;

{ TTransformYCbCrKToBGR }

function TTransformYCbCrKToBGR.SrcCellStride: Integer;
begin
  Result := 4;
end;

procedure TTransformYCbCrKToBGR.Transform(Source, Dest: Pointer; Count: Integer);
// YCbCrK: YCbCr converted to CMY, then combined with K for CMYK->RGB
var
  R, G, B, Y, Cb, Cr, K: PByte;
  Yi, Cu, Mu, Yu, Ko, Kk: Integer;
begin
  Y := Source;
  Cb := Source;
  inc(Cb);
  Cr := Source;
  inc(Cr, 2);
  K := Source;
  inc(K, 3);

  B := Dest;
  G := Dest;
  inc(G);
  R := Dest;
  inc(R, 2);

  while Count > 0 do
    begin
      Yi := FY_toRT[Y^];
      Ko := K^;
      Kk := (255 - Ko) * FColorConvScale;

      Cu := (Yi + FCrtoRT[Cr^] + F__toR);  // Cyan
      Mu := (Yi + FCbtoGT[Cb^] + FCrtoGT[Cr^] + F__toG); // Magenta
      Yu := (Yi + FCbtoBT[Cb^] + F__toB);   // Yellow

      // CMYK->RGB
      R^ := RangeLimitDescale(255 * FColorConvScale - (Cu * Ko) div 255 - Kk);
      G^ := RangeLimitDescale(255 * FColorConvScale - (Mu * Ko) div 255 - Kk);
      B^ := RangeLimitDescale(255 * FColorConvScale - (Yu * Ko) div 255 - Kk);

      inc(Y, 4);
      inc(Cb, 4);
      inc(Cr, 4);
      inc(K, 4);
      inc(R, 3);
      inc(G, 3);
      inc(B, 3);
      dec(Count);
    end;
end;

{ TTransformYCbCrKToBGRA }

function TTransformYCbCrKToBGRA.DstCellStride: Integer;
begin
  Result := 4;
end;

function TTransformYCbCrKToBGRA.SrcCellStride: Integer;
begin
  Result := 4;
end;

procedure TTransformYCbCrKToBGRA.Transform(Source, Dest: Pointer; Count: Integer);
var
  R, G, B, A, Y, Cb, Cr, K: PByte;
  Yi, Cu, Mu, Yu, Ko, Kk: Integer;
begin
  Y := Source;
  Cb := Source;
  inc(Cb);
  Cr := Source;
  inc(Cr, 2);
  K := Source;
  inc(K, 3);

  B := Dest;
  G := Dest;
  inc(G);
  R := Dest;
  inc(R, 2);
  A := Dest;
  inc(A, 3);

  while Count > 0 do
    begin
      Yi := FY_toRT[Y^];
      Ko := K^;
      Kk := (255 - Ko) * FColorConvScale;

      Cu := (Yi + FCrtoRT[Cr^] + F__toR);
      Mu := (Yi + FCbtoGT[Cb^] + FCrtoGT[Cr^] + F__toG);
      Yu := (Yi + FCbtoBT[Cb^] + F__toB);

      R^ := RangeLimitDescale(255 * FColorConvScale - (Cu * Ko) div 255 - Kk);
      G^ := RangeLimitDescale(255 * FColorConvScale - (Mu * Ko) div 255 - Kk);
      B^ := RangeLimitDescale(255 * FColorConvScale - (Yu * Ko) div 255 - Kk);
      A^ := $FF;

      inc(Y, 4);
      inc(Cb, 4);
      inc(Cr, 4);
      inc(K, 4);
      // The destination is a 32bit cell (stride 4) for every component; the old
      // code advanced R by 3 here, so R drifted one byte per pixel and every
      // pixel after the first got a wrong red channel.
      inc(R, 4);
      inc(G, 4);
      inc(B, 4);
      inc(A, 4);
      dec(Count);
    end;
end;

{ TTransformCMYKToBGR }
// Expected input: Inverted CMYK (Photoshop compatible). We first un-invert to standard.

function TTransformCMYKToBGR.DstCellStride: Integer;
begin
  Result := 3;
end;

function TTransformCMYKToBGR.SrcCellStride: Integer;
begin
  Result := 4;
end;

procedure TTransformCMYKToBGR.Transform(Source, Dest: Pointer; Count: Integer);
var
  pC, pM, pY, pK: PByte;
  pB, pG, pR: PByte;
  c, m, y, k: Integer;
  function RangeLimit(A: Integer): Integer; inline;
  begin
    if A < 0 then Result := 0
    else if A > 255 then Result := 255
    else Result := A;
  end;
begin
  pC := Source;
  pM := Source; Inc(pM);
  pY := Source; Inc(pY, 2);
  pK := Source; Inc(pK, 3);

  pB := Dest;
  pG := Dest; Inc(pG);
  pR := Dest; Inc(pR, 2);

  while Count > 0 do
  begin
    // Input is inverted, restore to standard [0..255] CMYK
    c := 255 - pC^;
    m := 255 - pM^;
    y := 255 - pY^;
    k := 255 - pK^;

    // Simple CMYK to RGB (no Adobe transform)
    pR^ := RangeLimit(255 - c - k);
    pG^ := RangeLimit(255 - m - k);
    pB^ := RangeLimit(255 - y - k);

    Inc(pC, 4);
    Inc(pM, 4);
    Inc(pY, 4);
    Inc(pK, 4);
    Inc(pR, 3);
    Inc(pG, 3);
    Inc(pB, 3);
    Dec(Count);
  end;
end;

{ TTransformCMYKToBGR_Adobe }
// Adobe specific CMYK to RGB, expects inverted input, un-inverts then applies Adobe formula.

function TTransformCMYKToBGR_Adobe.DstCellStride: Integer;
begin
  Result := 3;
end;

function TTransformCMYKToBGR_Adobe.SrcCellStride: Integer;
begin
  Result := 4;
end;

procedure TTransformCMYKToBGR_Adobe.Transform(Source, Dest: Pointer; Count: Integer);
var
  pC, pM, pY, pK: PByte;
  pB, pG, pR: PByte;
  c, m, y, k: Integer;
  tempR, tempG, tempB: Integer;
  function RangeLimit(A: Integer): Integer; inline;
  begin
    if A < 0 then Result := 0
    else if A > 255 then Result := 255
    else Result := A;
  end;
begin
  pC := Source;
  pM := Source; Inc(pM);
  pY := Source; Inc(pY, 2);
  pK := Source; Inc(pK, 3);

  pB := Dest;
  pG := Dest; Inc(pG);
  pR := Dest; Inc(pR, 2);

  while Count > 0 do
  begin
    // Un-invert
    c := 255 - pC^;
    m := 255 - pM^;
    y := 255 - pY^;
    k := 255 - pK^;

    // Adobe CMYK to RGB formula:
    // R = 1 - min(1, C*(1-K) + K)  scaled to 0..255
    // G = 1 - min(1, M*(1-K) + K)
    // B = 1 - min(1, Y*(1-K) + K)
    tempR := (c * (255 - k)) div 255 + k;
    tempG := (m * (255 - k)) div 255 + k;
    tempB := (y * (255 - k)) div 255 + k;
    if tempR > 255 then tempR := 255;
    if tempG > 255 then tempG := 255;
    if tempB > 255 then tempB := 255;

    pR^ := 255 - tempR;
    pG^ := 255 - tempG;
    pB^ := 255 - tempB;

    Inc(pC, 4);
    Inc(pM, 4);
    Inc(pY, 4);
    Inc(pK, 4);
    Inc(pR, 3);
    Inc(pG, 3);
    Inc(pB, 3);
    Dec(Count);
  end;
end;

{ TTransformCMYKToBGRA_Adobe }

function TTransformCMYKToBGRA_Adobe.DstCellStride: Integer;
begin
  Result := 4;
end;

function TTransformCMYKToBGRA_Adobe.SrcCellStride: Integer;
begin
  Result := 4;
end;

procedure TTransformCMYKToBGRA_Adobe.Transform(Source, Dest: Pointer; Count: Integer);
var
  pC, pM, pY, pK: PByte;
  pB, pG, pR, pA: PByte;
  c, m, y, k: Integer;
  tempR, tempG, tempB: Integer;
  function RangeLimit(A: Integer): Integer; inline;
  begin
    if A < 0 then Result := 0
    else if A > 255 then Result := 255
    else Result := A;
  end;
begin
  pC := Source;
  pM := Source; Inc(pM);
  pY := Source; Inc(pY, 2);
  pK := Source; Inc(pK, 3);

  pB := Dest;
  pG := Dest; Inc(pG);
  pR := Dest; Inc(pR, 2);
  pA := Dest; Inc(pA, 3);

  while Count > 0 do
  begin
    c := 255 - pC^;
    m := 255 - pM^;
    y := 255 - pY^;
    k := 255 - pK^;

    tempR := (c * (255 - k)) div 255 + k;
    tempG := (m * (255 - k)) div 255 + k;
    tempB := (y * (255 - k)) div 255 + k;
    if tempR > 255 then tempR := 255;
    if tempG > 255 then tempG := 255;
    if tempB > 255 then tempB := 255;

    pR^ := 255 - tempR;
    pG^ := 255 - tempG;
    pB^ := 255 - tempB;
    pA^ := 255; // opaque

    Inc(pC, 4);
    Inc(pM, 4);
    Inc(pY, 4);
    Inc(pK, 4);
    Inc(pR, 4);
    Inc(pG, 4);
    Inc(pB, 4);
    Inc(pA, 4);
    Dec(Count);
  end;
end;

{ TTransformBGRToCMYK }
// RGB (BGR order) to CMYK for encoding. Output is inverted for Photoshop compatibility.

function TTransformBGRToCMYK.DstCellStride: Integer;
begin
  Result := 4;
end;

function TTransformBGRToCMYK.SrcCellStride: Integer;
begin
  Result := 3;
end;

procedure TTransformBGRToCMYK.Transform(Source, Dest: Pointer; Count: Integer);
var
  pB, pG, pR: PByte;
  pC, pM, pY, pK: PByte;
  r, g, b, c, m, y, k: Integer;
begin
  pB := Source; pG := Source; Inc(pG); pR := Source; Inc(pR, 2);
  pC := Dest; pM := Dest; Inc(pM); pY := Dest; Inc(pY, 2); pK := Dest; Inc(pK, 3);

  while Count > 0 do
  begin
    r := pR^; g := pG^; b := pB^;

    // Standard RGB -> CMYK: K = 1 - max(R,G,B), i.e. k = 255 - max(...) in
    // inverted form.
    if r > g then k := r else k := g;
    if b > k then k := b;
    k := 255 - k;

    // Only k = 255 is singular (it means the pixel is pure black, so the
    // denominator 255-k would be zero and the limit of the under colour
    // removal is c = m = y = 0).  The previous code also zeroed c when k = 0,
    // which silently dropped the chromatic part of every fully saturated pixel,
    // and it left m and y untouched in both special cases.
    if k = 255 then
    begin
      c := 0;
      m := 0;
      y := 0;
    end
    else
    begin
      c := (255 - r - k) * 255 div (255 - k);
      m := (255 - g - k) * 255 div (255 - k);
      y := (255 - b - k) * 255 div (255 - k);
      if c < 0 then c := 0 else if c > 255 then c := 255;
      if m < 0 then m := 0 else if m > 255 then m := 255;
      if y < 0 then y := 0 else if y > 255 then y := 255;
    end;

    // Output inverted (Photoshop compatibility)
    pC^ := 255 - c;
    pM^ := 255 - m;
    pY^ := 255 - y;
    pK^ := 255 - k;

    Inc(pB, 3); Inc(pG, 3); Inc(pR, 3);
    Inc(pC, 4); Inc(pM, 4); Inc(pY, 4); Inc(pK, 4);
    Dec(Count);
  end;
end;

{ TTransformBGRAToCMYK }

function TTransformBGRAToCMYK.DstCellStride: Integer;
begin
  Result := 4;
end;

function TTransformBGRAToCMYK.SrcCellStride: Integer;
begin
  Result := 4;
end;

procedure TTransformBGRAToCMYK.Transform(Source, Dest: Pointer; Count: Integer);
var
  pB, pG, pR, pA: PByte;
  pC, pM, pY, pK: PByte;
  r, g, b, c, m, y, k: Integer;
begin
  pB := Source; pG := Source; Inc(pG); pR := Source; Inc(pR, 2); pA := Source; Inc(pA, 3);
  pC := Dest; pM := Dest; Inc(pM); pY := Dest; Inc(pY, 2); pK := Dest; Inc(pK, 3);

  while Count > 0 do
  begin
    r := pR^; g := pG^; b := pB^;

    if r > g then k := r else k := g;
    if b > k then k := b;
    k := 255 - k;

    // Same defect as in TTransformBGRToCMYK: only k = 255 is singular, and in
    // both special cases m and y used to be left with the previous pixel's
    // value.  Pure black (k = 255) has no under colour, k = 0 must not be
    // special cased at all because 255-k is then 255.
    if k = 255 then
    begin
      c := 0;
      m := 0;
      y := 0;
    end
    else
    begin
      c := (255 - r - k) * 255 div (255 - k);
      m := (255 - g - k) * 255 div (255 - k);
      y := (255 - b - k) * 255 div (255 - k);
      if c < 0 then c := 0 else if c > 255 then c := 255;
      if m < 0 then m := 0 else if m > 255 then m := 255;
      if y < 0 then y := 0 else if y > 255 then y := 255;
    end;

    // Inverted output
    pC^ := 255 - c;
    pM^ := 255 - m;
    pY^ := 255 - y;
    pK^ := 255 - k;

    Inc(pB, 4); Inc(pG, 4); Inc(pR, 4); Inc(pA, 4);
    Inc(pC, 4); Inc(pM, 4); Inc(pY, 4); Inc(pK, 4);
    Dec(Count);
  end;
end;

{ TTransformYCCKToBGR }

function TTransformYCCKToBGR.SrcCellStride: Integer;
begin
  Result := 4;
end;

procedure TTransformYCCKToBGR.Transform(Source, Dest: Pointer; Count: Integer);
// YCCK: YCbCr encoded CMY + K. Convert YCbCr->CMY, then CMYK->RGB.
var
  R, G, B, Y, Cb, Cr, K: PByte;
  Yi, Cu, Mu, Yu, Ko, Kk: Integer;
begin
  Y := Source;
  Cb := Source;
  inc(Cb);
  Cr := Source;
  inc(Cr, 2);
  K := Source;
  inc(K, 3);

  B := Dest;
  G := Dest;
  inc(G);
  R := Dest;
  inc(R, 2);

  while Count > 0 do
    begin
      Yi := FY_toRT[Y^];
      Ko := K^;
      Kk := (255 - Ko) * FColorConvScale;

      Cu := (Yi + FCrtoRT[Cr^] + F__toR);
      Mu := (Yi + FCbtoGT[Cb^] + FCrtoGT[Cr^] + F__toG);
      Yu := (Yi + FCbtoBT[Cb^] + F__toB);

      // CMYK->RGB with inverted K (Ko)
      R^ := RangeLimitDescale(255 * FColorConvScale - (Cu * Ko) div 255 - Kk);
      G^ := RangeLimitDescale(255 * FColorConvScale - (Mu * Ko) div 255 - Kk);
      B^ := RangeLimitDescale(255 * FColorConvScale - (Yu * Ko) div 255 - Kk);

      inc(Y, 4);
      inc(Cb, 4);
      inc(Cr, 4);
      inc(K, 4);
      inc(R, 3);
      inc(G, 3);
      inc(B, 3);
      dec(Count);
    end;
end;

{ TTransformYCCKToBGRA }

function TTransformYCCKToBGRA.DstCellStride: Integer;
begin
  Result := 4;
end;

function TTransformYCCKToBGRA.SrcCellStride: Integer;
begin
  Result := 4;
end;

procedure TTransformYCCKToBGRA.Transform(Source, Dest: Pointer; Count: Integer);
var
  R, G, B, A, Y, Cb, Cr, K: PByte;
  Yi, Cu, Mu, Yu, Ko, Kk: Integer;
begin
  Y := Source;
  Cb := Source;
  inc(Cb);
  Cr := Source;
  inc(Cr, 2);
  K := Source;
  inc(K, 3);

  B := Dest;
  G := Dest;
  inc(G);
  R := Dest;
  inc(R, 2);
  A := Dest;
  inc(A, 3);

  while Count > 0 do
    begin
      Yi := FY_toRT[Y^];
      Ko := K^;
      Kk := (255 - Ko) * FColorConvScale;

      Cu := (Yi + FCrtoRT[Cr^] + F__toR);
      Mu := (Yi + FCbtoGT[Cb^] + FCrtoGT[Cr^] + F__toG);
      Yu := (Yi + FCbtoBT[Cb^] + F__toB);

      R^ := RangeLimitDescale(255 * FColorConvScale - (Cu * Ko) div 255 - Kk);
      G^ := RangeLimitDescale(255 * FColorConvScale - (Mu * Ko) div 255 - Kk);
      B^ := RangeLimitDescale(255 * FColorConvScale - (Yu * Ko) div 255 - Kk);
      A^ := $FF;

      inc(Y, 4);
      inc(Cb, 4);
      inc(Cr, 4);
      inc(K, 4);
      inc(R, 4);
      inc(G, 4);
      inc(B, 4);
      inc(A, 4);
      dec(Count);
    end;
end;

{ TTransformYCCKToBGR_Adobe }

constructor TTransformYCCKToBGR_Adobe.Create;
begin
  inherited Create;
  InitConst;
end;

procedure TTransformYCCKToBGR_Adobe.InitConst;
begin
  F0_65 := Round(0.65 * FColorConvScale);
  F44_8 := Round(44.8 * FColorConvScale); // 128 - 0.65 * 128
end;

function TTransformYCCKToBGR_Adobe.SrcCellStride: Integer;
begin
  Result := 4;
end;

procedure TTransformYCCKToBGR_Adobe.Transform(Source, Dest: Pointer; Count: Integer);
// Adobe YCCK to RGB: inverts Y,Cb,Cr and K, applies JFIF YCbCr->RGB then scales around 128.
var
  R, G, B, Y, Cb, Cr, K: PByte;
  Yi, Ki, Ri, Gi, Bi, Cbi, Cri: Integer;
  function ScaleAndRangeLimit(A: Integer): Integer;
  begin
    A := (A * F0_65) div FColorConvScale + F44_8;
    Result := A div FColorConvScale;
    if Result < 0 then
        Result := 0
    else
      if Result > 255 then
        Result := 255;
  end;
begin
  Y := Source;
  Cb := Source;
  inc(Cb);
  Cr := Source;
  inc(Cr, 2);
  K := Source;
  inc(K, 3);

  B := Dest;
  G := Dest;
  inc(G);
  R := Dest;
  inc(R, 2);

  while Count > 0 do
    begin
      // Invert all components, K has 220-offset
      Yi := FY_toRT[255 - Y^];
      Cbi := 255 - Cb^;
      Cri := 255 - Cr^;
      Ki := (220 - K^) * FColorConvScale;
      Ri := Yi + FCrtoRT[Cri] + F__toR - Ki;
      Gi := Yi + FCbtoGT[Cbi] + FCrtoGT[Cri] + F__toG - Ki;
      Bi := Yi + FCbtoBT[Cbi] + F__toB - Ki;
      R^ := ScaleAndRangeLimit(Ri);
      G^ := ScaleAndRangeLimit(Gi);
      B^ := ScaleAndRangeLimit(Bi);
      inc(Y, 4);
      inc(Cb, 4);
      inc(Cr, 4);
      inc(K, 4);
      inc(R, 3);
      inc(G, 3);
      inc(B, 3);
      dec(Count);
    end;
end;

{ TTransformGrayToBGR }

function TTransformGrayToBGR.DstCellStride: Integer;
begin
  Result := 3;
end;

function TTransformGrayToBGR.SrcCellStride: Integer;
begin
  Result := 1;
end;

procedure TTransformGrayToBGR.Transform(Source, Dest: Pointer; Count: Integer);
var
  R, G, B, Y: PByte;
begin
  Y := Source;
  B := Dest;
  G := Dest;
  inc(G);
  R := Dest;
  inc(R, 2);

  while Count > 0 do
    begin
      R^ := Y^;
      G^ := Y^;
      B^ := Y^;
      inc(Y, 1);
      inc(R, 3);
      inc(G, 3);
      inc(B, 3);
      dec(Count);
    end;
end;

{ TTransformGrayToBGRA }

function TTransformGrayToBGRA.DstCellStride: Integer;
begin
  Result := 4;
end;

function TTransformGrayToBGRA.SrcCellStride: Integer;
begin
  Result := 1;
end;

procedure TTransformGrayToBGRA.Transform(Source, Dest: Pointer; Count: Integer);
var
  R, G, B, A, Y: PByte;
begin
  Y := Source;
  B := Dest;
  G := Dest;
  inc(G);
  R := Dest;
  inc(R, 2);
  A := Dest;
  inc(A, 3);

  while Count > 0 do
    begin
      R^ := Y^;
      G^ := Y^;
      B^ := Y^;
      A^ := $FF;
      inc(Y, 1);
      inc(R, 4);
      inc(G, 4);
      inc(B, 4);
      inc(A, 4);
      dec(Count);
    end;
end;

{ TTransformGrayAToBGR }

function TTransformGrayAToBGR.DstCellStride: Integer;
begin
  Result := 3;
end;

function TTransformGrayAToBGR.SrcCellStride: Integer;
begin
  Result := 2;
end;

procedure TTransformGrayAToBGR.Transform(Source, Dest: Pointer; Count: Integer);
var
  R, G, B, Y: PByte;
begin
  Y := Source;
  B := Dest;
  G := Dest;
  inc(G);
  R := Dest;
  inc(R, 2);

  while Count > 0 do
    begin
      R^ := Y^;
      G^ := Y^;
      B^ := Y^;
      inc(Y, 2);
      inc(R, 3);
      inc(G, 3);
      inc(B, 3);
      dec(Count);
    end;
end;

{ TTransformGrayAToBGRA }

function TTransformGrayAToBGRA.DstCellStride: Integer;
begin
  Result := 4;
end;

function TTransformGrayAToBGRA.SrcCellStride: Integer;
begin
  Result := 2;
end;

procedure TTransformGrayAToBGRA.Transform(Source, Dest: Pointer; Count: Integer);
var
  R, G, B, A, Y, YA: PByte;
begin
  Y := Source;
  YA := Source;
  inc(YA);

  B := Dest;
  G := Dest;
  inc(G);
  R := Dest;
  inc(R, 2);
  A := Dest;
  inc(A, 3);

  while Count > 0 do
    begin
      R^ := Y^;
      G^ := Y^;
      B^ := Y^;
      A^ := YA^;
      inc(Y, 2);
      inc(YA, 2);
      inc(R, 4);
      inc(G, 4);
      inc(B, 4);
      inc(A, 4);
      dec(Count);
    end;
end;

{ TTransformRGBToBGRA }

function TTransformRGBToBGRA.DstCellStride: Integer;
begin
  Result := 4;
end;

function TTransformRGBToBGRA.SrcCellStride: Integer;
begin
  Result := 3;
end;

procedure TTransformRGBToBGRA.Transform(Source, Dest: Pointer; Count: Integer);
var
  R, G, B, A, Rs, Gs, Bs: PByte;
begin
  Rs := Source;
  Gs := Source;
  inc(Gs);
  Bs := Source;
  inc(Bs, 2);

  B := Dest;
  G := Dest;
  inc(G);
  R := Dest;
  inc(R, 2);
  A := Dest;
  inc(A, 3);

  while Count > 0 do
    begin
      R^ := Rs^;
      G^ := Gs^;
      B^ := Bs^;
      A^ := $FF;
      inc(Rs, 3);
      inc(Gs, 3);
      inc(Bs, 3);
      inc(R, 4);
      inc(G, 4);
      inc(B, 4);
      inc(A, 4);
      dec(Count);
    end;
end;

{ TTransformRGBAToBGR }

function TTransformRGBAToBGR.DstCellStride: Integer;
begin
  Result := 3;
end;

function TTransformRGBAToBGR.SrcCellStride: Integer;
begin
  Result := 4;
end;

procedure TTransformRGBAToBGR.Transform(Source, Dest: Pointer; Count: Integer);
var
  R, G, B, Rs, Gs, Bs: PByte;
begin
  Rs := Source;
  Gs := Source;
  inc(Gs);
  Bs := Source;
  inc(Bs, 2);

  B := Dest;
  G := Dest;
  inc(G);
  R := Dest;
  inc(R, 2);

  while Count > 0 do
    begin
      R^ := Rs^;
      G^ := Gs^;
      B^ := Bs^;
      inc(Rs, 4);
      inc(Gs, 4);
      inc(Bs, 4);
      inc(R, 3);
      inc(G, 3);
      inc(B, 3);
      dec(Count);
    end;
end;

{ TTransformBGRAToBGR }

constructor TTransformBGRAToBGR.Create;
begin
  inherited;
  FBkColor := $FFFFFFFF;
end;

function TTransformBGRAToBGR.DstCellStride: Integer;
begin
  Result := 3;
end;

function TTransformBGRAToBGR.GetBkColor: Cardinal;
begin
  Result := FBkColor and $00FFFFFF;
end;

procedure TTransformBGRAToBGR.SetBkColor(const Value: Cardinal);
begin
  FBkColor := Value or $FF000000;
end;

function TTransformBGRAToBGR.SrcCellStride: Integer;
begin
  Result := 4;
end;

procedure TTransformBGRAToBGR.Transform(Source, Dest: Pointer; Count: Integer);
var
  T: Integer;
  R, G, B, A, Rd, Gd, Bd: PByte;
  Rb, Gb, Bb: byte;
begin
  B := Source;
  G := Source;
  inc(G);
  R := Source;
  inc(R, 2);
  A := Source;
  inc(A, 3);

  Bd := Dest;
  Gd := Dest;
  inc(Gd);
  Rd := Dest;
  inc(Rd, 2);

  Rb := FBkColor and $000000FF;
  Gb := (FBkColor and $0000FF00) shr 8;
  Bb := (FBkColor and $00FF0000) shr 16;

  while Count > 0 do
    begin
      if A^ = 0 then
        begin
          Rd^ := Rb;
          Gd^ := Gb;
          Bd^ := Bb;
        end
      else
        begin
          if A^ = 255 then
            begin
              Rd^ := R^;
              Gd^ := G^;
              Bd^ := B^;
            end
          else
            begin
              T := A^ * Rb + $80;
              Rd^ := R^ + Rb - (T shr 8 + T) shr 8;
              T := A^ * Gb + $80;
              Gd^ := G^ + Gb - (T shr 8 + T) shr 8;
              T := A^ * Bb + $80;
              Bd^ := B^ + Bb - (T shr 8 + T) shr 8;
            end;
        end;

      inc(R, 4);
      inc(G, 4);
      inc(B, 4);
      inc(A, 4);
      inc(Rd, 3);
      inc(Gd, 3);
      inc(Bd, 3);
      dec(Count);
    end;
end;

{ TJfifInvTransform }

constructor TJfifInvTransform.Create;
begin
  inherited Create;
  InitRGBToYCbCrTables;
end;

procedure TJfifInvTransform.InitRGBToYCbCrTables;
// RGB to YCbCr (ITU-R BT.601) for inverse transform
var
  i: Integer;
begin
  F__toCb := Round(128 * FColorConvScale);
  F__toCr := Round(128 * FColorConvScale);
  for i := 0 to 255 do
    begin
      FRtoY_[i] := Round(0.299 * FColorConvScale * i);
      FGtoY_[i] := Round(0.587 * FColorConvScale * i);
      FBtoY_[i] := Round(0.114 * FColorConvScale * i);
      FRtoCb[i] := Round(-0.1687 * FColorConvScale * i);
      FGtoCb[i] := Round(-0.3313 * FColorConvScale * i);
      FBtoCb[i] := Round(0.5 * FColorConvScale * i);
      FRtoCr[i] := Round(0.5 * FColorConvScale * i);
      FGtoCr[i] := Round(-0.4187 * FColorConvScale * i);
      FBtoCr[i] := Round(-0.0813 * FColorConvScale * i);
    end;
end;

{ TTransformBGRToYCbCr }

procedure TTransformBGRToYCbCr.Transform(Source, Dest: Pointer; Count: Integer);
var
  R, G, B, Y, Cb, Cr: PByte;
  Ri, Gi, Bi: Integer;
begin
  B := Source;
  G := Source;
  inc(G);
  R := Source;
  inc(R, 2);

  Y := Dest;
  Cb := Dest;
  inc(Cb);
  Cr := Dest;
  inc(Cr, 2);

  while Count > 0 do
    begin
      Ri := R^;
      Gi := G^;
      Bi := B^;
      Y^ := RangeLimitDescale(FRtoY_[Ri] + FGtoY_[Gi] + FBtoY_[Bi]);
      Cb^ := RangeLimitDescale(FRtoCb[Ri] + FGtoCb[Gi] + FBtoCb[Bi] + F__toCb);
      Cr^ := RangeLimitDescale(FRtoCr[Ri] + FGtoCr[Gi] + FBtoCr[Bi] + F__toCr);

      inc(R, 3);
      inc(G, 3);
      inc(B, 3);
      inc(Y, 3);
      inc(Cb, 3);
      inc(Cr, 3);
      dec(Count);
    end;
end;

{ TTransformBGRToGray }

function TTransformBGRToGray.DstCellStride: Integer;
begin
  Result := 1;
end;

procedure TTransformBGRToGray.Transform(Source, Dest: Pointer; Count: Integer);
var
  R, G, B, Y: PByte;
begin
  B := Source;
  G := Source;
  inc(G);
  R := Source;
  inc(R, 2);

  Y := Dest;
  while Count > 0 do
    begin
      Y^ := RangeLimitDescale(FRtoY_[R^] + FGtoY_[G^] + FBtoY_[B^]);
      inc(R, 3);
      inc(G, 3);
      inc(B, 3);
      inc(Y, 1);
      dec(Count);
    end;
end;

{ TTransformBGRToGrayA }

function TTransformBGRToGrayA.DstCellStride: Integer;
begin
  Result := 2;
end;

function TTransformBGRToGrayA.SrcCellStride: Integer;
begin
  Result := 3;
end;

procedure TTransformBGRToGrayA.Transform(Source, Dest: Pointer; Count: Integer);
var
  R, G, B, Y, YA: PByte;
begin
  B := Source;
  G := Source;
  inc(G);
  R := Source;
  inc(R, 2);

  Y := Dest;
  YA := Dest;
  inc(YA);

  while Count > 0 do
    begin
      Y^ := RangeLimitDescale(FRtoY_[R^] + FGtoY_[G^] + FBtoY_[B^]);
      YA^ := $FF;
      inc(R, 3);
      inc(G, 3);
      inc(B, 3);
      inc(Y, 2);
      inc(YA, 2);
      dec(Count);
    end;
end;

{ TTransformBGRAToGray }

function TTransformBGRAToGray.DstCellStride: Integer;
begin
  Result := 1;
end;

function TTransformBGRAToGray.SrcCellStride: Integer;
begin
  Result := 4;
end;

procedure TTransformBGRAToGray.Transform(Source, Dest: Pointer; Count: Integer);
var
  R, G, B, Y: PByte;
begin
  B := Source;
  G := Source;
  inc(G);
  R := Source;
  inc(R, 2);

  Y := Dest;
  while Count > 0 do
    begin
      Y^ := RangeLimitDescale(FRtoY_[R^] + FGtoY_[G^] + FBtoY_[B^]);
      inc(R, 4);
      inc(G, 4);
      inc(B, 4);
      inc(Y, 1);
      dec(Count);
    end;
end;

{ TTransformBGRAToGrayA }

function TTransformBGRAToGrayA.DstCellStride: Integer;
begin
  Result := 2;
end;

function TTransformBGRAToGrayA.SrcCellStride: Integer;
begin
  Result := 4;
end;

procedure TTransformBGRAToGrayA.Transform(Source, Dest: Pointer; Count: Integer);
var
  R, G, B, A, Y, YA: PByte;
begin
  B := Source;
  G := Source;
  inc(G);
  R := Source;
  inc(R, 2);
  A := Source;
  inc(A, 3);

  Y := Dest;
  YA := Dest;
  inc(YA);

  while Count > 0 do
    begin
      Y^ := RangeLimitDescale(FRtoY_[R^] + FGtoY_[G^] + FBtoY_[B^]);
      YA^ := A^;
      inc(R, 4);
      inc(G, 4);
      inc(B, 4);
      inc(A, 4);
      inc(Y, 2);
      inc(YA, 2);
      dec(Count);
    end;
end;

{ TTransformBGRAToYCbCrA }

function TTransformBGRAToYCbCrA.DstCellStride: Integer;
begin
  Result := 4;
end;

function TTransformBGRAToYCbCrA.SrcCellStride: Integer;
begin
  Result := 4;
end;

procedure TTransformBGRAToYCbCrA.Transform(Source, Dest: Pointer; Count: Integer);
var
  R, G, B, A, Y, Cb, Cr, Ay: PByte;
  Ri, Gi, Bi: Integer;
begin
  B := Source;
  G := Source;
  inc(G);
  R := Source;
  inc(R, 2);
  A := Source;
  inc(A, 3);

  Y := Dest;
  Cb := Dest;
  inc(Cb);
  Cr := Dest;
  inc(Cr, 2);
  Ay := Dest;
  inc(Ay, 3);

  while Count > 0 do
    begin
      Ri := R^;
      Gi := G^;
      Bi := B^;
      Y^ := RangeLimitDescale(FRtoY_[Ri] + FGtoY_[Gi] + FBtoY_[Bi]);
      Cb^ := RangeLimitDescale(FRtoCb[Ri] + FGtoCb[Gi] + FBtoCb[Bi] + F__toCb);
      Cr^ := RangeLimitDescale(FRtoCr[Ri] + FGtoCr[Gi] + FBtoCr[Bi] + F__toCr);
      Ay^ := A^;
      inc(R, 4);
      inc(G, 4);
      inc(B, 4);
      inc(A, 4);
      inc(Y, 4);
      inc(Cb, 4);
      inc(Cr, 4);
      inc(Ay, 4);
      dec(Count);
    end;
end;

{ TTransformBGRAToYCbCr }

function TTransformBGRAToYCbCr.SrcCellStride: Integer;
begin
  Result := 4;
end;

procedure TTransformBGRAToYCbCr.Transform(Source, Dest: Pointer; Count: Integer);
var
  R, G, B, Y, Cb, Cr: PByte;
  Ri, Gi, Bi: Integer;
begin
  B := Source;
  G := Source;
  inc(G);
  R := Source;
  inc(R, 2);

  Y := Dest;
  Cb := Dest;
  inc(Cb);
  Cr := Dest;
  inc(Cr, 2);

  while Count > 0 do
    begin
      Ri := R^;
      Gi := G^;
      Bi := B^;
      Y^ := RangeLimitDescale(FRtoY_[Ri] + FGtoY_[Gi] + FBtoY_[Bi]);
      Cb^ := RangeLimitDescale(FRtoCb[Ri] + FGtoCb[Gi] + FBtoCb[Bi] + F__toCb);
      Cr^ := RangeLimitDescale(FRtoCr[Ri] + FGtoCr[Gi] + FBtoCr[Bi] + F__toCr);
      inc(R, 4);
      inc(G, 4);
      inc(B, 4);
      inc(Y, 3);
      inc(Cb, 3);
      inc(Cr, 3);
      dec(Count);
    end;
end;

{ TTransformCIELabToBGR }

constructor TTransformCIELabToBGR.Create;
begin
  inherited;
  FXw := 0.9505;
  FYw := 1.0;
  FZw := 1.0890;
  FAmin := -100;
  FAmax := 100;
  FBmin := -100;
  FBmax := 100;
  FAofs := 128;
  FBofs := 128;
end;

procedure TTransformCIELabToBGR.Transform(Source, Dest: Pointer; Count: Integer);
  function Limit(X: Double): Double;
  begin
    Result := X;
    if Result < 0 then
        Result := 0
    else if Result > 1 then
        Result := 1;
  end;
  function RangeLimitDescale(X: Double): Integer;
  begin
    Result := Round(X * 255);
    if Result < 0 then
        Result := 0
    else if Result > 255 then
        Result := 255;
  end;
  function GFunc(X: Double): Double;
  begin
    if X >= 6 / 29 then
        Result := X * X * X
    else
        Result := (108 / 841) * (X - (4 / 29));
  end;
  function Gamma(X: Double): Double;
  begin
    if X < 0.0031308 then
        Result := 12.92 * X
    else
        Result := 1.055 * Power(X, 1.0 / 2.4) - 0.055;
  end;
var
  Lb, Ab, Bb: PByte;
  Ld, Ad, Bd, L, M, N, X, Y, Z, R, G, B: Double;
  Rf, Gf, Bf: PByte;
begin
  Lb := Source;
  Ab := Source;
  inc(Ab);
  Bb := Source;
  inc(Bb, 2);

  Bf := Dest;
  Gf := Dest;
  inc(Gf);
  Rf := Dest;
  inc(Rf, 2);

  while Count > 0 do
    begin
      Ld := Lb^ * (100 / 255);
      Ad := Ab^ - FAofs;
      Bd := Bb^ - FBofs;

      L := (Ld + 16) / 116 + Ad / 500;
      M := (Ld + 16) / 116;
      N := (Ld + 16) / 116 - Bd / 200;

      X := FXw * GFunc(L);
      Y := FYw * GFunc(M);
      Z := FZw * GFunc(N);

      R := 3.24071 * X + -1.53726 * Y + -0.498571 * Z;
      G := -0.969258 * X + 1.87599 * Y + 0.0415557 * Z;
      B := 0.0556352 * X + -0.203996 * Y + 1.05707 * Z;

      R := Gamma(R);
      G := Gamma(G);
      B := Gamma(B);

      Rf^ := RangeLimitDescale(R);
      Gf^ := RangeLimitDescale(G);
      Bf^ := RangeLimitDescale(B);

      inc(Lb, 3);
      inc(Ab, 3);
      inc(Bb, 3);
      inc(Rf, 3);
      inc(Gf, 3);
      inc(Bf, 3);
      dec(Count);
    end;
end;

{ TTransformITUCIELabToBGR }

constructor TTransformITUCIELabToBGR.Create;
begin
  inherited;
  FAofs := 128;
  FBofs := 96;
end;

{ TTransformCIELabToBGRA }

constructor TTransformCIELabToBGRA.Create;
begin
  inherited;
  FXw := 0.9505;
  FYw := 1.0;
  FZw := 1.0890;
  FAmin := -100;
  FAmax := 100;
  FBmin := -100;
  FBmax := 100;
  FAofs := 128;
  FBofs := 128;
end;

procedure TTransformCIELabToBGRA.Transform(Source, Dest: Pointer; Count: Integer);
  function Limit(X: Double): Double;
  begin
    Result := X;
    if Result < 0 then
        Result := 0
    else if Result > 1 then
        Result := 1;
  end;
  function RangeLimitDescale(X: Double): Integer;
  begin
    Result := Round(X * 255);
    if Result < 0 then
        Result := 0
    else if Result > 255 then
        Result := 255;
  end;
  function GFunc(X: Double): Double;
  begin
    if X >= 6 / 29 then
        Result := X * X * X
    else
        Result := (108 / 841) * (X - (4 / 29));
  end;
  function Gamma(X: Double): Double;
  begin
    if X < 0.0031308 then
        Result := 12.92 * X
    else
        Result := 1.055 * Power(X, 1.0 / 2.4) - 0.055;
  end;
var
  Lb, Ab, Bb: PByte;
  Ld, Ad, Bd, L, M, N, X, Y, Z, R, G, B: Double;
  Rf, Gf, Bf, Af: PByte;
begin
  Lb := Source;
  Ab := Source;
  inc(Ab);
  Bb := Source;
  inc(Bb, 2);

  Bf := Dest;
  Gf := Dest;
  inc(Gf);
  Rf := Dest;
  inc(Rf, 2);
  Af := Dest;
  inc(Af, 3);

  while Count > 0 do
    begin
      Ld := Lb^ * (100 / 255);
      Ad := Ab^ - FAofs;
      Bd := Bb^ - FBofs;

      L := (Ld + 16) / 116 + Ad / 500;
      M := (Ld + 16) / 116;
      N := (Ld + 16) / 116 - Bd / 200;

      X := FXw * GFunc(L);
      Y := FYw * GFunc(M);
      Z := FZw * GFunc(N);

      R := 3.24071 * X + -1.53726 * Y + -0.498571 * Z;
      G := -0.969258 * X + 1.87599 * Y + 0.0415557 * Z;
      B := 0.0556352 * X + -0.203996 * Y + 1.05707 * Z;

      R := Gamma(R);
      G := Gamma(G);
      B := Gamma(B);

      Rf^ := RangeLimitDescale(R);
      Gf^ := RangeLimitDescale(G);
      Bf^ := RangeLimitDescale(B);
      Af^ := $FF;

      inc(Lb, 3);
      inc(Ab, 3);
      inc(Bb, 3);
      inc(Rf, 4);
      inc(Gf, 4);
      inc(Bf, 4);
      inc(Af, 4);
      dec(Count);
    end;
end;

{ TTransformITUCIELabToBGRA }

constructor TTransformITUCIELabToBGRA.Create;
begin
  inherited;
  FAofs := 128;
  FBofs := 96;
end;

{ TYuvTransform }

constructor TYuvTransform.Create;
begin
  inherited;
  InitScaleFact;
end;

function TYuvTransform.Clip(Value_: Integer): Integer;
begin
  if Value_ < 0 then
      Result := 0
  else
    if Value_ >= FMaxValue then
      Result := FMaxValue
  else
      Result := Value_;
end;

function TYuvTransform.DstCellStride: Integer;
begin
  Result := 3;
end;

procedure TYuvTransform.InitScaleFact;
begin
  FPrecision := 10;
  FScaleFact := 1 shl FPrecision;
  FBias := (FPrecision - 1);
  FMaxValue := $FF * FScaleFact;
end;

function TYuvTransform.SrcCellStride: Integer;
begin
  Result := 3;
end;

{ TYuvFwdTransform }

constructor TYuvFwdTransform.Create;
begin
  inherited;
  InitTables;
end;

procedure TYuvFwdTransform.InitTables;
var
  i: Integer;
begin
  for i := 0 to 255 do
    begin
      FYtoR[i] := Round((1.164 * i - 222.912) * FScaleFact);
      FYtoG[i] := Round((1.164 * i + 135.488) * FScaleFact);
      FYtoB[i] := Round((1.164 * i - 276.928) * FScaleFact);
      FUtoG[i] := Round(-0.391 * i * FScaleFact);
      FUtoB[i] := Round(2.018 * i * FScaleFact);
      FVtoR[i] := Round(1.596 * i * FScaleFact);
      FVtoG[i] := Round(-0.813 * i * FScaleFact);
    end;
end;

{ TTransformYUVToRGB }

procedure TTransformYUVToRGB.Transform(Source, Dest: Pointer; Count: Integer);
var
  i: Integer;
  Ri, Gi, Bi: Integer;
  R, G, B, Y, U, V: PByte;
begin
  Y := Source;
  U := Y;
  inc(U);
  V := U;
  inc(V);
  R := Dest;
  G := R;
  inc(G);
  B := G;
  inc(B);

  for i := 0 to Count - 1 do
    begin
      Ri := Clip(FYtoR[Y^] + FVtoR[V^] + FBias);
      Gi := Clip(FYtoG[Y^] + FUtoG[U^] + FVtoG[V^] + FBias);
      Bi := Clip(FYtoB[Y^] + FUtoB[U^] + FBias);
      R^ := Ri shr FPrecision;
      G^ := Gi shr FPrecision;
      B^ := Bi shr FPrecision;
      inc(Y, 3);
      inc(U, 3);
      inc(V, 3);
      inc(R, 3);
      inc(G, 3);
      inc(B, 3);
    end;
end;

{ TTransformYUVToCMYK }

function TTransformYUVToCMYK.DstCellStride: Integer;
begin
  Result := 4;
end;

procedure TTransformYUVToCMYK.Transform(Source, Dest: Pointer; Count: Integer);
var
  i: Integer;
  Ri, Gi, Bi: Integer;
  C, M, L, Y, U, V: PByte;
begin
  Y := Source;
  U := Y;
  inc(U);
  V := U;
  inc(V);
  C := Dest;
  M := C;
  inc(M);
  L := M;
  inc(L);

  for i := 0 to Count - 1 do
    begin
      Ri := Clip(FYtoR[Y^] + FVtoR[V^] + FBias);
      Gi := Clip(FYtoG[Y^] + FUtoG[U^] + FVtoG[V^] + FBias);
      Bi := Clip(FYtoB[Y^] + FUtoB[U^] + FBias);
      C^ := Ri shr FPrecision xor $FF;
      M^ := Gi shr FPrecision xor $FF;
      L^ := Bi shr FPrecision xor $FF;
      inc(Y, 4);
      inc(U, 4);
      inc(V, 4);
      inc(C, 4);
      inc(M, 4);
      inc(L, 4);
    end;
end;

{ TYuvInvTransform }

constructor TYuvInvTransform.Create;
begin
  inherited;
  InitTables;
end;

procedure TYuvInvTransform.InitTables;
var
  i: Integer;
begin
  for i := 0 to 255 do
    begin
      FYfromR[i] := Round((0.257 * i + 16) * FScaleFact);
      FUfromR[i] := Round((-0.148 * i + 128) * FScaleFact);
      FVfromR[i] := Round((0.439 * i + 128) * FScaleFact);
      FYfromG[i] := Round(0.504 * i * FScaleFact);
      FUfromG[i] := Round(-0.291 * i * FScaleFact);
      FVfromG[i] := Round(-0.368 * i * FScaleFact);
      FYfromB[i] := Round(0.098 * i * FScaleFact);
      FUfromB[i] := Round(0.439 * i * FScaleFact);
      FVfromB[i] := Round(-0.071 * i * FScaleFact);
    end;
end;

{ TTransformRGBToYUV }

procedure TTransformRGBToYUV.Transform(Source, Dest: Pointer; Count: Integer);
var
  i: Integer;
  Yi, Ui, Vi: Integer;
  R, G, B, Y, U, V: PByte;
begin
  R := Source;
  G := R;
  inc(G);
  B := G;
  inc(B);
  Y := Dest;
  U := Y;
  inc(U);
  V := U;
  inc(V);

  for i := 0 to Count - 1 do
    begin
      Yi := Clip(FYfromR[R^] + FYfromG[G^] + FYfromB[B^] + FBias);
      Ui := Clip(FUfromR[R^] + FUfromG[G^] + FUfromB[B^] + FBias);
      Vi := Clip(FVfromR[R^] + FVfromG[G^] + FVfromB[B^] + FBias);
      Y^ := Yi shr FPrecision;
      U^ := Ui shr FPrecision;
      V^ := Vi shr FPrecision;
      inc(R, 3);
      inc(G, 3);
      inc(B, 3);
      inc(Y, 3);
      inc(U, 3);
      inc(V, 3);
    end;
end;

end.

