{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : upstream derived support layer (base containers).    * }
{ *                                                                              * }
{ * This unit is the foundation of the Z.MemoryRaster.CVTOOL.* family. It        * }
{ * provides the compact single channel working buffers that the ported          * }
{ * algorithms need, plus integral images (the workhorse behind O(1) box         * }
{ * statistics, adaptive thresholding and template matching).                    * }
{ *                                                                              * }
{ * Design notes                                                                 * }
{ *   - TRasterPlane8 owns exactly Width*Height bytes, row major, no padding.    * }
{ *     upstream Mats are strided; ours are contiguous, which is both faster and * }
{ *     simpler, at the cost of one copy when the source is a TMRaster.          * }
{ *   - Grey conversion follows the host library convention (mean of R,G,B),     * }
{ *     because every existing Z.MemoryRaster morphology entry point uses        * }
{ *     RColor2Gray = (R+G+B)/3. gmLuma is offered for callers that want the     * }
{ *     BT.601 weights used by cv::cvtColor (0.299/0.587/0.114).                 * }
{ *   - Channel extraction uses the host RColorToMorph for every component       * }
{ *     except R/G/B/A, so YIQ/HSI/CMYK maps agree with TMorphomatics.           * }
{ *   - ToMorphomatics and ToRaster are the reverse bridges; both copy, and      * }
{ *     Bits is a borrowed view invalidated by SetSize/Assign.                   * }
{ *   - Integral images are always Int64. A 8-bit 8192x8192 plane reaches        * }
{ *     255*67M ~= 1.7e10, far beyond 32 bit, so Int64 is mandatory, not a       * }
{ *     nicety.                                                                  * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Base;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster;

type
  { Grey conversion policy.
    gmAverage : (R+G+B)/3, identical to RColor2Gray / TMorphomatics mpGrayscale.
    gmLuma    : 0.299R + 0.587G + 0.114B, the BT.601 weights used by cv::cvtColor. }
  TCVTOOLGrayMode = (gmAverage, gmLuma);

  TRasterPlane8 = class;

  { A single channel 8 bit image. Rows are contiguous (stride = Width). }
  TRasterPlane8 = class(TCore_Object_Intermediate)
  private
    FWidth: Integer;
    FHeight: Integer;
    FBits: array of Byte;
    function GetPixel(const X, Y: Integer): Byte;
    procedure SetPixel(const X, Y: Integer; const Value: Byte);
    function GetScanLine(const Y: Integer): PByte;
    function GetBits: PByte;
  public
    constructor Create;
    destructor Destroy; override;

    { Reallocates the buffer. Content is undefined unless FillValue is given. }
    procedure SetSize(const NewWidth, NewHeight: Integer; const FillValue: Byte = 0);
    procedure Clear(const Value: Byte = 0);
    function IsEmpty: Boolean;
    function PixelCount: Integer;

    function Clone: TRasterPlane8;
    procedure Assign(const Src: TRasterPlane8);

    { Conversion helpers. All of them resize the destination first. }
    procedure BuildFromRaster(const Src: TMRaster; const Mode: TCVTOOLGrayMode = gmAverage);
    procedure BuildFromChannel(const Src: TMRaster; const Channel: TMorphologyPixel);
    procedure BuildFromBinaryzation(const Src: TMorphologyBinaryzation);
    procedure BuildFromMorphomatics(const Src: TMorphomatics);

    { value >= Threshold becomes True. Threshold 1 therefore means "non zero". }
    function ToBinaryzation(const Threshold: Byte = 1): TMorphologyBinaryzation;
    { Normalized 0..1 copy for the host's TMorphomatics pipeline. }
    function ToMorphomatics: TMorphomatics;
    { Writes the plane as an opaque grey raster into Dst (resized to match). }
    procedure DrawToRaster(const Dst: TMRaster; const Alpha: Byte = $FF);
    { Allocates and returns a grey TMRaster with the requested alpha. }
    function ToRaster(const Alpha: Byte = $FF): TMRaster;

    property Pixel[const X, Y: Integer]: Byte read GetPixel write SetPixel; default;
    property ScanLine[const Y: Integer]: PByte read GetScanLine;
    { Contiguous Width*Height byte buffer; nil when empty. Do not keep the
      pointer across SetSize/Assign. }
    property Bits: PByte read GetBits;
    property Width: Integer read FWidth;
    property Height: Integer read FHeight;
  end;

  { Summed area table over a TRasterPlane8.
      Sum(X,Y)   = sum of pixels in [0..X-1] x [0..Y-1]
      BoxSum     = sum of pixels in the inclusive rectangle [X1..X2] x [Y1..Y2]
    Both arrays are (Width+1)*(Height+1) so that no border special case is
    needed inside the box query. }
  TCVTOOLIntegralImage = class(TCore_Object_Intermediate)
  private
    FWidth: Integer;
    FHeight: Integer;
    FSum: array of Int64;
    FSqSum: array of Int64;
    FSquaredValid: Boolean;
    function GetSumAt(const X, Y: Integer): Int64;
    function GetSqSumAt(const X, Y: Integer): Int64;
    function Index(const X, Y: Integer): Integer;
  public
    constructor Create;
    destructor Destroy; override;

    procedure Build(const Src: TRasterPlane8; const NeedSquared: Boolean = False);
    procedure Clear;

    { Inclusive rectangle. Coordinates are clamped, an empty rectangle returns 0. }
    function BoxSum(const X1, Y1, X2, Y2: Integer): Int64;
    function BoxSqSum(const X1, Y1, X2, Y2: Integer): Int64;
    function BoxMean(const X1, Y1, X2, Y2: Integer): Double;

    property SumAt[const X, Y: Integer]: Int64 read GetSumAt;
    property SqSumAt[const X, Y: Integer]: Int64 read GetSqSumAt;
    property SquaredValid: Boolean read FSquaredValid;
    property Width: Integer read FWidth;
    property Height: Integer read FHeight;
  end;

  { Float result map, e.g. the correlation surface of matchTemplate. }
  TCVTOOLFloatMap = class(TCore_Object_Intermediate)
  private
    FWidth: Integer;
    FHeight: Integer;
    FValues: array of Single;
    function GetValue(const X, Y: Integer): Single;
    procedure SetValue(const X, Y: Integer; const Value: Single);
    { Direct row access, so hot loops do not pay for the (clamped) property
      accessor. The caller must not keep the pointer across a SetSize call. }
    function GetScanLine(const Y: Integer): PSingle;
  public
    constructor Create;
    destructor Destroy; override;
    procedure SetSize(const NewWidth, NewHeight: Integer; const FillValue: Single = 0);
    procedure Fill(const Value: Single);
    function IsEmpty: Boolean;
    property Value[const X, Y: Integer]: Single read GetValue write SetValue; default;
    property ScanLine[const Y: Integer]: PSingle read GetScanLine;
    property Width: Integer read FWidth;
    property Height: Integer read FHeight;
  end;

  { Integer label map produced by connected components and by the labelled
    distance transform. Label 0 denotes the background. }
  TCVTOOLLabelMap = class(TCore_Object_Intermediate)
  private
    FWidth: Integer;
    FHeight: Integer;
    FLabels: array of Integer;
    function GetLabel(const X, Y: Integer): Integer;
    procedure SetLabel(const X, Y: Integer; const Value: Integer);
  public
    constructor Create;
    destructor Destroy; override;
    procedure SetSize(const NewWidth, NewHeight: Integer; const FillValue: Integer = 0);
    procedure Clear;
    function IsEmpty: Boolean;
    property Labels[const X, Y: Integer]: Integer read GetLabel write SetLabel; default;
    property Width: Integer read FWidth;
    property Height: Integer read FHeight;
  end;

{ Clamps Value into [MinV, MaxV]. Kept local so the units do not depend on
  Z.UnicodeMixedLib just for umlClamp. }
function CVTOOLClampInt(const Value, MinV, MaxV: Integer): Integer;
function CVTOOLClampFloat(const Value, MinV, MaxV: Double): Double;
{ One pixel grey conversion, same policies as TRasterPlane8.BuildFromRaster. }
function CVTOOLGrayOfColor(const Color: TRColor; const Mode: TCVTOOLGrayMode): Byte;

implementation

function CVTOOLClampInt(const Value, MinV, MaxV: Integer): Integer;
begin
  if Value < MinV then
      Result := MinV
  else if Value > MaxV then
      Result := MaxV
  else
      Result := Value;
end;

function CVTOOLClampFloat(const Value, MinV, MaxV: Double): Double;
begin
  if Value < MinV then
      Result := MinV
  else if Value > MaxV then
      Result := MaxV
  else
      Result := Value;
end;

function CVTOOLGrayOfColor(const Color: TRColor; const Mode: TCVTOOLGrayMode): Byte;
var
  R, G, B: Integer;
begin
  R := TRColorEntry(Color).R;
  G := TRColorEntry(Color).G;
  B := TRColorEntry(Color).B;
  case Mode of
    gmLuma:
      { Fixed point BT.601: 306/601/117 sum to 1024, +512 rounds to nearest. }
      Result := Byte((306 * R + 601 * G + 117 * B + 512) shr 10);
    else
      { (R+G+B)/3 rounded to nearest: adding 1 before the division reproduces
        Round(x/3) for every x in 0..765. }
      Result := Byte((R + G + B + 1) div 3);
  end;
end;

{ Maps a host TRColor to the requested morphology component. R/G/B/A are
  returned verbatim, mpGrayscale uses the library's average, and every other
  component goes through the host's own RColorToMorph so the byte plane and
  TMorphomatics agree on YIQ/HSI/CMYK/approximate channel semantics. }
function CVTOOLChannelOfColor(const Color: TRColor; const Channel: TMorphologyPixel): Byte;
begin
  case Channel of
    mpR: Result := TRColorEntry(Color).R;
    mpG: Result := TRColorEntry(Color).G;
    mpB: Result := TRColorEntry(Color).B;
    mpA: Result := TRColorEntry(Color).A;
    mpGrayscale: Result := CVTOOLGrayOfColor(Color, gmAverage);
  else
    Result := Byte(CVTOOLClampInt(Round(RColorToMorph(Color, Channel) * 255), 0, 255));
  end;
end;

{ TRasterPlane8 }

constructor TRasterPlane8.Create;
begin
  inherited Create;
  FWidth := 0;
  FHeight := 0;
  SetLength(FBits, 0);
end;

destructor TRasterPlane8.Destroy;
begin
  SetLength(FBits, 0);
  inherited Destroy;
end;

procedure TRasterPlane8.SetSize(const NewWidth, NewHeight: Integer; const FillValue: Byte);
var
  NewLen: Int64;
begin
  FWidth := Max(NewWidth, 0);
  FHeight := Max(NewHeight, 0);
  NewLen := Int64(FWidth) * Int64(FHeight);
  if NewLen > High(Integer) then
      raise EOutOfMemory.Create('TRasterPlane8.SetSize: image too large');

  SetLength(FBits, Integer(NewLen));
  if (NewLen > 0) and (FillValue <> 0) then
      FillChar(FBits[0], NewLen, FillValue);
end;

procedure TRasterPlane8.Clear(const Value: Byte);
begin
  if Length(FBits) > 0 then
      FillChar(FBits[0], Length(FBits), Value);
end;

function TRasterPlane8.IsEmpty: Boolean;
begin
  Result := (FWidth <= 0) or (FHeight <= 0);
end;

function TRasterPlane8.PixelCount: Integer;
begin
  Result := FWidth * FHeight;
end;

function TRasterPlane8.GetPixel(const X, Y: Integer): Byte;
begin
  if (FWidth <= 0) or (FHeight <= 0) then
    begin
      Result := 0;
      Exit;
    end;
  { Clamping rather than raising keeps Pixel[] safe for sampling code that
    deliberately reads outside the border (BORDER_REPLICATE semantics). }
  Result := FBits[CVTOOLClampInt(X, 0, FWidth - 1) + CVTOOLClampInt(Y, 0, FHeight - 1) * FWidth];
end;

procedure TRasterPlane8.SetPixel(const X, Y: Integer; const Value: Byte);
begin
  if (X < 0) or (Y < 0) or (X >= FWidth) or (Y >= FHeight) then
      Exit;
  FBits[X + Y * FWidth] := Value;
end;

function TRasterPlane8.GetScanLine(const Y: Integer): PByte;
begin
  if (FWidth <= 0) or (FHeight <= 0) then
    begin
      Result := nil;
      Exit;
    end;
  Result := @FBits[CVTOOLClampInt(Y, 0, FHeight - 1) * FWidth];
end;

function TRasterPlane8.GetBits: PByte;
begin
  if Length(FBits) = 0 then
      Result := nil
  else
      Result := @FBits[0];
end;

function TRasterPlane8.Clone: TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  Result.Assign(Self);
end;

procedure TRasterPlane8.Assign(const Src: TRasterPlane8);
begin
  if Src = Self then
      Exit;
  if Src = nil then
    begin
      SetSize(0, 0);
      Exit;
    end;
  SetSize(Src.Width, Src.Height);
  if Length(FBits) > 0 then
      Move(Src.FBits[0], FBits[0], Length(FBits));
end;

procedure TRasterPlane8.BuildFromRaster(const Src: TMRaster; const Mode: TCVTOOLGrayMode);
var
  x, y: Integer;
  SrcLine: PRColorArray;
  C: TRColor;
begin
  if Src = nil then
    begin
      SetSize(0, 0);
      Exit;
    end;

  SetSize(Src.Width, Src.Height);
  for y := 0 to FHeight - 1 do
    begin
      SrcLine := Src.ScanLine[y];
      for x := 0 to FWidth - 1 do
        begin
          C := SrcLine^[x];
          FBits[x + y * FWidth] := CVTOOLGrayOfColor(C, Mode);
        end;
    end;
end;

procedure TRasterPlane8.BuildFromChannel(const Src: TMRaster; const Channel: TMorphologyPixel);
var
  x, y: Integer;
  SrcLine: PRColorArray;
  C: TRColor;
begin
  if Src = nil then
    begin
      SetSize(0, 0);
      Exit;
    end;

  SetSize(Src.Width, Src.Height);
  for y := 0 to FHeight - 1 do
    begin
      SrcLine := Src.ScanLine[y];
      for x := 0 to FWidth - 1 do
        begin
          C := SrcLine^[x];
          FBits[x + y * FWidth] := CVTOOLChannelOfColor(C, Channel);
        end;
    end;
end;

procedure TRasterPlane8.BuildFromBinaryzation(const Src: TMorphologyBinaryzation);
var
  x, y: Integer;
begin
  if Src = nil then
    begin
      SetSize(0, 0);
      Exit;
    end;

  SetSize(Src.Width, Src.Height);
  for y := 0 to FHeight - 1 do
    for x := 0 to FWidth - 1 do
      if Src.Pixel[x, y] then
          FBits[x + y * FWidth] := 255
      else
          FBits[x + y * FWidth] := 0;
end;

procedure TRasterPlane8.BuildFromMorphomatics(const Src: TMorphomatics);
var
  x, y, iv: Integer;
  v: TMorphomaticsValue;
begin
  if Src = nil then
    begin
      SetSize(0, 0);
      Exit;
    end;

  SetSize(Src.Width, Src.Height);
  for y := 0 to FHeight - 1 do
    for x := 0 to FWidth - 1 do
      begin
        v := Src.Pixel[x, y];
        { TMorphomaticsValue is 0..1 in the host library, but algorithms may
          temporarily store out-of-range data. Saturation keeps the byte view
          well defined. }
        iv := Round(v * 255);
        FBits[x + y * FWidth] := Byte(CVTOOLClampInt(iv, 0, 255));
      end;
end;

function TRasterPlane8.ToBinaryzation(const Threshold: Byte): TMorphologyBinaryzation;
var
  x, y: Integer;
  T: Byte;
begin
  Result := TMorphologyBinaryzation.Create;
  Result.SetSize(FWidth, FHeight, False);
  if IsEmpty then
      Exit;

  T := Threshold;
  if T = 0 then
      T := 1;
  for y := 0 to FHeight - 1 do
    for x := 0 to FWidth - 1 do
        Result.Pixel[x, y] := FBits[x + y * FWidth] >= T;
end;

function TRasterPlane8.ToMorphomatics: TMorphomatics;
var
  x, y: Integer;
begin
  Result := TMorphomatics.Create;
  Result.SetSize(FWidth, FHeight, 0);
  if IsEmpty then
      Exit;

  for y := 0 to FHeight - 1 do
    for x := 0 to FWidth - 1 do
        Result.Pixel[x, y] := FBits[x + y * FWidth] / 255.0;
end;

procedure TRasterPlane8.DrawToRaster(const Dst: TMRaster; const Alpha: Byte);
var
  x, y: Integer;
  DstLine: PRColorArray;
  v: Byte;
begin
  if Dst = nil then
      Exit;

  Dst.SetSize(FWidth, FHeight, RColor(0, 0, 0, Alpha));
  for y := 0 to FHeight - 1 do
    begin
      DstLine := Dst.ScanLine[y];
      for x := 0 to FWidth - 1 do
        begin
          v := FBits[x + y * FWidth];
          DstLine^[x] := RColor(v, v, v, Alpha);
        end;
    end;
  Dst.DoChange;
end;

function TRasterPlane8.ToRaster(const Alpha: Byte): TMRaster;
begin
  Result := TMRaster.Create;
  DrawToRaster(Result, Alpha);
end;

{ TCVTOOLIntegralImage }

constructor TCVTOOLIntegralImage.Create;
begin
  inherited Create;
  FWidth := 0;
  FHeight := 0;
  FSquaredValid := False;
end;

destructor TCVTOOLIntegralImage.Destroy;
begin
  SetLength(FSum, 0);
  SetLength(FSqSum, 0);
  inherited Destroy;
end;

function TCVTOOLIntegralImage.Index(const X, Y: Integer): Integer;
begin
  { X in 0..Width, Y in 0..Height }
  Result := X + (FWidth + 1) * Y;
end;

procedure TCVTOOLIntegralImage.Clear;
begin
  FWidth := 0;
  FHeight := 0;
  SetLength(FSum, 0);
  SetLength(FSqSum, 0);
  FSquaredValid := False;
end;

procedure TCVTOOLIntegralImage.Build(const Src: TRasterPlane8; const NeedSquared: Boolean);
var
  x, y, RowStride, W1: Integer;
  Line: PByte;
  RowAcc, DiagAcc, v: Int64;
begin
  Clear;
  if (Src = nil) or Src.IsEmpty then
      Exit;

  FWidth := Src.Width;
  FHeight := Src.Height;
  FSquaredValid := NeedSquared;
  W1 := FWidth + 1;

  SetLength(FSum, W1 * (FHeight + 1));
  if NeedSquared then
      SetLength(FSqSum, W1 * (FHeight + 1))
  else
      SetLength(FSqSum, 0);

  { Row 0 and column 0 are zero. FillChar is enough for the whole table;
    the loop below only writes cells with x,y >= 1. }
  FillChar(FSum[0], Length(FSum) * SizeOf(Int64), 0);
  if NeedSquared then
      FillChar(FSqSum[0], Length(FSqSum) * SizeOf(Int64), 0);

  for y := 0 to FHeight - 1 do
    begin
      Line := Src.ScanLine[y];
      { Pixel row y maps to integral cell row y+1. The earlier version used
        y*W1 here, which shifted the whole table up by one row: every cell near
        the bottom border read a zero row, and the y = 0 iteration indexed
        FSum[-W1+x+1], i.e. BEFORE the buffer (undefined behaviour). }
      RowStride := (y + 1) * W1;
      RowAcc := 0;
      DiagAcc := 0;
      for x := 0 to FWidth - 1 do
        begin
          v := PByteBuffer(Line)^[x];
          RowAcc := RowAcc + v;
          if NeedSquared then
              DiagAcc := DiagAcc + v * v;

          { S(x+1,y+1) = row prefix sum + S(x+1,y) }
          FSum[RowStride + x + 1] := RowAcc + FSum[RowStride + x + 1 - W1];
          if NeedSquared then
              FSqSum[RowStride + x + 1] := DiagAcc + FSqSum[RowStride + x + 1 - W1];
        end;
    end;
end;

function TCVTOOLIntegralImage.GetSumAt(const X, Y: Integer): Int64;
begin
  if (Length(FSum) = 0) or (FWidth <= 0) or (FHeight <= 0) then
    begin
      Result := 0;
      Exit;
    end;
  Result := FSum[Index(CVTOOLClampInt(X, 0, FWidth), CVTOOLClampInt(Y, 0, FHeight))];
end;

function TCVTOOLIntegralImage.GetSqSumAt(const X, Y: Integer): Int64;
begin
  if (not FSquaredValid) or (Length(FSqSum) = 0) then
    begin
      Result := 0;
      Exit;
    end;
  Result := FSqSum[Index(CVTOOLClampInt(X, 0, FWidth), CVTOOLClampInt(Y, 0, FHeight))];
end;

function TCVTOOLIntegralImage.BoxSum(const X1, Y1, X2, Y2: Integer): Int64;
var
  ax1, ay1, ax2, ay2: Integer;
begin
  if (Length(FSum) = 0) or (FWidth <= 0) or (FHeight <= 0) then
    begin
      Result := 0;
      Exit;
    end;

  ax1 := CVTOOLClampInt(X1, 0, FWidth);
  ay1 := CVTOOLClampInt(Y1, 0, FHeight);
  ax2 := CVTOOLClampInt(X2, 0, FWidth - 1);
  ay2 := CVTOOLClampInt(Y2, 0, FHeight - 1);

  if (ax2 < ax1) or (ay2 < ay1) then
    begin
      Result := 0;
      Exit;
    end;

  { Inclusive rectangle -> use the exclusive right/bottom index. }
  Result := FSum[Index(ax2 + 1, ay2 + 1)]
    - FSum[Index(ax1, ay2 + 1)]
    - FSum[Index(ax2 + 1, ay1)]
    + FSum[Index(ax1, ay1)];
end;

function TCVTOOLIntegralImage.BoxSqSum(const X1, Y1, X2, Y2: Integer): Int64;
var
  ax1, ay1, ax2, ay2: Integer;
begin
  if (not FSquaredValid) or (Length(FSqSum) = 0) then
    begin
      Result := 0;
      Exit;
    end;

  ax1 := CVTOOLClampInt(X1, 0, FWidth);
  ay1 := CVTOOLClampInt(Y1, 0, FHeight);
  ax2 := CVTOOLClampInt(X2, 0, FWidth - 1);
  ay2 := CVTOOLClampInt(Y2, 0, FHeight - 1);
  if (ax2 < ax1) or (ay2 < ay1) then
    begin
      Result := 0;
      Exit;
    end;

  Result := FSqSum[Index(ax2 + 1, ay2 + 1)]
    - FSqSum[Index(ax1, ay2 + 1)]
    - FSqSum[Index(ax2 + 1, ay1)]
    + FSqSum[Index(ax1, ay1)];
end;

function TCVTOOLIntegralImage.BoxMean(const X1, Y1, X2, Y2: Integer): Double;
var
  ax1, ay1, ax2, ay2, Area: Integer;
begin
  ax1 := CVTOOLClampInt(X1, 0, FWidth);
  ay1 := CVTOOLClampInt(Y1, 0, FHeight);
  ax2 := CVTOOLClampInt(X2, 0, FWidth - 1);
  ay2 := CVTOOLClampInt(Y2, 0, FHeight - 1);
  Area := (ax2 - ax1 + 1) * (ay2 - ay1 + 1);
  if Area <= 0 then
      Result := 0
  else
      Result := BoxSum(ax1, ay1, ax2, ay2) / Area;
end;

{ TCVTOOLFloatMap }

constructor TCVTOOLFloatMap.Create;
begin
  inherited Create;
  FWidth := 0;
  FHeight := 0;
  SetLength(FValues, 0);
end;

destructor TCVTOOLFloatMap.Destroy;
begin
  SetLength(FValues, 0);
  inherited Destroy;
end;

procedure TCVTOOLFloatMap.SetSize(const NewWidth, NewHeight: Integer; const FillValue: Single);
var
  NewLen: Int64;
  i: Integer;
begin
  FWidth := Max(NewWidth, 0);
  FHeight := Max(NewHeight, 0);
  NewLen := Int64(FWidth) * Int64(FHeight);
  if NewLen > High(Integer) then
      raise EOutOfMemory.Create('TCVTOOLFloatMap.SetSize: map too large');
  SetLength(FValues, Integer(NewLen));
  for i := 0 to Length(FValues) - 1 do
      FValues[i] := FillValue;
end;

procedure TCVTOOLFloatMap.Fill(const Value: Single);
var
  i: Integer;
begin
  for i := 0 to Length(FValues) - 1 do
      FValues[i] := Value;
end;

function TCVTOOLFloatMap.IsEmpty: Boolean;
begin
  Result := (FWidth <= 0) or (FHeight <= 0);
end;

function TCVTOOLFloatMap.GetScanLine(const Y: Integer): PSingle;
begin
  if (FWidth <= 0) or (FHeight <= 0) or (Y < 0) or (Y >= FHeight) then
      Result := nil
  else
      Result := @FValues[Y * FWidth];
end;

function TCVTOOLFloatMap.GetValue(const X, Y: Integer): Single;
begin
  if (FWidth <= 0) or (FHeight <= 0) then
    begin
      Result := 0;
      Exit;
    end;
  Result := FValues[CVTOOLClampInt(X, 0, FWidth - 1) + CVTOOLClampInt(Y, 0, FHeight - 1) * FWidth];
end;

procedure TCVTOOLFloatMap.SetValue(const X, Y: Integer; const Value: Single);
begin
  if (X < 0) or (Y < 0) or (X >= FWidth) or (Y >= FHeight) then
      Exit;
  FValues[X + Y * FWidth] := Value;
end;

{ TCVTOOLLabelMap }

constructor TCVTOOLLabelMap.Create;
begin
  inherited Create;
  FWidth := 0;
  FHeight := 0;
  SetLength(FLabels, 0);
end;

destructor TCVTOOLLabelMap.Destroy;
begin
  SetLength(FLabels, 0);
  inherited Destroy;
end;

procedure TCVTOOLLabelMap.SetSize(const NewWidth, NewHeight: Integer; const FillValue: Integer);
var
  NewLen: Int64;
  i: Integer;
begin
  FWidth := Max(NewWidth, 0);
  FHeight := Max(NewHeight, 0);
  NewLen := Int64(FWidth) * Int64(FHeight);
  if NewLen > High(Integer) then
      raise EOutOfMemory.Create('TCVTOOLLabelMap.SetSize: label map too large');
  SetLength(FLabels, Integer(NewLen));
  for i := 0 to Length(FLabels) - 1 do
      FLabels[i] := FillValue;
end;

procedure TCVTOOLLabelMap.Clear;
begin
  SetSize(0, 0, 0);
end;

function TCVTOOLLabelMap.IsEmpty: Boolean;
begin
  Result := (FWidth <= 0) or (FHeight <= 0);
end;

function TCVTOOLLabelMap.GetLabel(const X, Y: Integer): Integer;
begin
  if (FWidth <= 0) or (FHeight <= 0) then
    begin
      Result := 0;
      Exit;
    end;
  Result := FLabels[CVTOOLClampInt(X, 0, FWidth - 1) + CVTOOLClampInt(Y, 0, FHeight - 1) * FWidth];
end;

procedure TCVTOOLLabelMap.SetLabel(const X, Y: Integer; const Value: Integer);
begin
  if (X < 0) or (Y < 0) or (X >= FWidth) or (Y >= FHeight) then
      Exit;
  FLabels[X + Y * FWidth] := Value;
end;

end.
