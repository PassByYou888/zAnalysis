{ ****************************************************************************** }
{ * memory Rasterization JPEG support                                          * }
{ ****************************************************************************** }

unit Z.MemoryRaster.JPEG.Image_LIB;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{$R-}

interface

uses Classes, SysUtils,
  Z.Core, Z.MemoryStream, Z.PascalStrings,
  Z.MemoryRaster.JPEG.Type_LIB,
  Z.MemoryRaster.JPEG.Marker,
  Z.MemoryRaster.JPEG.MapIterator,
  Z.MemoryRaster.JPEG.DICT,
  Z.MemoryRaster.JPEG.BitStream,
  Z.MemoryRaster.JPEG.Huffman,
  Z.MemoryRaster.JPEG.Lossless,
  Z.MemoryRaster.JPEG.ColorTransforms,
  Z.MemoryRaster.JPEG.Coder;

const
  cNativeJpgVersion = '1.5, update byQQ600585';

type
  TJpegSaveOptions = class;

  TJpegLoadOption = (
    loOnlyMetadata,
    loTileMode
    );
  TJpegLoadOptions = set of TJpegLoadOption;

  TCreateMapEvent = function(var Iterator_: TMapIterator): TObject of object;
  TJpegProvideStripEvent = procedure(Sender: TObject; Left_, Top_: integer; ABitmapIter: TMapIterator) of object;

  TJpegImage = class(TJPEG_Base_Object)
  private
    FDataSize: int64;
    FOnUpdate: TUpdateEvent;
    FCoder: TJpegCoder;
    FMarkers: TJpegMarkerList;
    FJpegInfo: TJpegInfo;
    FCoderStream: TMS64;
    FLoadOptions: TJpegLoadOptions;
    FLoadScale: TJpegScale;
    FMapIterator: TMapIterator;
    FMapWidth: integer;
    FMapHeight: integer;
    FPixelFormat: TPixelFormat;
    FICCProfile: TJpegICCProfile;
    FStoredCS: TJpegColorSpace;
    FBitmapCS: TJpegColorSpace;
    FDCTCodingMethod: TJpegDCTCodingMethod;
    FLossless: TLosslessOperation;
    FSaveOptions: TJpegSaveOptions;
    FOnCreateMap: TCreateMapEvent;
    FOnProvideStrip: TJpegProvideStripEvent;
    FOnExternalCMS: TJpegExternalCMSEvent;
    function GetExifInfo: TEXIFMarker;
    function GetIptcInfo: TIPTCMarker;
    function GetJfifInfo: TJFIFMarker;
    function GetAdobeAPP14Info: TAdobeApp14Marker;
    function GetICCProfile: TJpegICCProfile;
    procedure SetICCProfile(const Value: TJpegICCProfile);
    function GetLossless: TLosslessOperation;
    function GetComment: TPascalString;
    procedure SetComment(const Value: TPascalString);
    function GetHeight: integer;
    function GetImageHeight: integer;
    function GetImageWidth: integer;
    function GetWidth: integer;
    procedure GetBitmapTileSize(Scale_: TJpegScale; var Width_, Height_: integer);
    procedure BeforeLosslessUpdate(Sender: TObject);
    procedure AfterLosslessUpdate(Sender: TObject);
    procedure AVI1MarkerCheck;
  protected
    procedure EntropyDecodeSkip(S: TMS64);
    procedure InitializeDecode;
    function LoadMarker(S: TMS64): byte;
    procedure GetColorTransformFromBitmap(var Class_: TColorTransformClass);
    procedure GetColorTransformToBitmap(var Class_: TColorTransformClass; var Format_: TPixelFormat);
    function HasSamples: boolean;
    function HasCoefficients: boolean;
    function VerifyBitmapColorSpaceForSave: TJpegColorSpace;
    procedure AddMinimalMarkersForColorSpaceDetection(Colors_: TJpegColorSpace);
  public
    constructor Create(Owner_: TJPEG_Base_Object); override;
    destructor Destroy; override;
    procedure Clear;
    procedure Compress(Iterator_: TMapIterator);
    procedure GetBitmapSize(Scale_: TJpegScale; var Width_, Height_: integer);
    procedure LoadJpeg(Scale_: TJpegScale; DoCreateBitmap: boolean);
    procedure LoadFromFile(const FileName_: string);
    procedure LoadFromStream(Stream: TMS64);
    procedure LoadTileBlock(var Left_, Top_, Right_, Bottom_: integer);
    procedure Reload;
    procedure SaveJpeg;
    procedure SaveToFile(const FileName_: string);
    procedure SaveToStream(Stream: TMS64);
    procedure SaveBitmapStripByStrip(Width_, Height_: integer);
    function UpdateBitmap: TObject;
    procedure ExtractMetadata(List_: TJpegMarkerList);
    procedure InjectMetadata(List_: TJpegMarkerList);
    function HasBitmap: boolean;
    function HasICCProfile: boolean;
    function DetectInternalColorSpace: TJpegColorSpace;

    property JpegInfo: TJpegInfo read FJpegInfo;
    property Coder: TJpegCoder read FCoder;
    property DataSize: int64 read FDataSize;
    property Markers: TJpegMarkerList read FMarkers;
    property Lossless: TLosslessOperation read GetLossless;
    property JfifInfo: TJFIFMarker read GetJfifInfo;
    property ExifInfo: TEXIFMarker read GetExifInfo;
    property IptcInfo: TIPTCMarker read GetIptcInfo;
    property AdobeAPP14Info: TAdobeApp14Marker read GetAdobeAPP14Info;
    property ICCProfile: TJpegICCProfile read GetICCProfile write SetICCProfile;
    property Comment: TPascalString read GetComment write SetComment;
    property ImageWidth: integer read GetImageWidth;
    property ImageHeight: integer read GetImageHeight;
    property Width: integer read GetWidth;
    property Height: integer read GetHeight;
    property LoadOptions: TJpegLoadOptions read FLoadOptions write FLoadOptions;
    property LoadScale: TJpegScale read FLoadScale write FLoadScale;
    property StoredCS: TJpegColorSpace read FStoredCS write FStoredCS;
    property BitmapCS: TJpegColorSpace read FBitmapCS write FBitmapCS;
    property DCTCodingMethod: TJpegDCTCodingMethod read FDCTCodingMethod write FDCTCodingMethod;
    property SaveOptions: TJpegSaveOptions read FSaveOptions;
    property OnProvideStrip: TJpegProvideStripEvent read FOnProvideStrip write FOnProvideStrip;
    property OnExternalCMS: TJpegExternalCMSEvent read FOnExternalCMS write FOnExternalCMS;
    property OnUpdate: TUpdateEvent read FOnUpdate write FOnUpdate;
    property OnCreateMap: TCreateMapEvent read FOnCreateMap write FOnCreateMap;
  end;

  TJpegSaveOptions = class(TCore_Object_Intermediate)
  private
    FOwner: TJpegImage;
    FQuality: TJpegQuality;
    FOptimizeHuffmanTables: boolean;
    FCodingMethod: TJpegEncodingMethod;
    FUseSubSampling: boolean;
  protected
    procedure AddMarkers(Stored_: TJpegColorSpace; Width_, Height_: integer);
    procedure SetupDefaultHuffmanTables; virtual;
    procedure SetupQuantTables; virtual;
    procedure SetTableMultiplication(Table_: TQuantizationTable; MultiplyPercent: integer; const DefaultTable_: TIntArray64);
  public
    constructor Create(Owner_: TJpegImage);
    property Quality: TJpegQuality read FQuality write FQuality;
    property OptimizeHuffmanTables: boolean read FOptimizeHuffmanTables write FOptimizeHuffmanTables;
    property CodingMethod: TJpegEncodingMethod read FCodingMethod write FCodingMethod;
    property UseSubSampling: boolean read FUseSubSampling write FUseSubSampling;
  end;

implementation

uses
  Math;

function TJpegImage.GetExifInfo: TEXIFMarker;
begin
  Result := TEXIFMarker(FMarkers.ByTag(mkApp1));
end;

function TJpegImage.GetIptcInfo: TIPTCMarker;
begin
  Result := TIPTCMarker(FMarkers.ByTag(mkApp13));
end;

function TJpegImage.GetJfifInfo: TJFIFMarker;
begin
  Result := TJFIFMarker(FMarkers.ByTag(mkAPP0));
end;

function TJpegImage.GetAdobeAPP14Info: TAdobeApp14Marker;
begin
  Result := TAdobeApp14Marker(FMarkers.ByTag(mkAPP14));
end;

function TJpegImage.GetICCProfile: TJpegICCProfile;
var
  M: TICCProfileMarker;
begin
  if Assigned(FICCProfile) then
  begin
    Result := FICCProfile;
    exit;
  end;
  Result := nil;
  M := TICCProfileMarker(FMarkers.ByClass(TICCProfileMarker));
  if not Assigned(M) or not M.IsValid then exit;
  FICCProfile := TJpegICCProfile.Create;
  FICCProfile.ReadFromMarkerList(FMarkers);
  Result := FICCProfile;
end;

procedure TJpegImage.SetICCProfile(const Value: TJpegICCProfile);
begin
  DisposeObjectAndNil(FICCProfile);
  FMarkers.RemoveMarkers([mkApp2]);
  if Assigned(Value) then
    Value.WriteToMarkerList(FMarkers);
end;

function TJpegImage.GetLossless: TLosslessOperation;
begin
  if not Assigned(FLossless) then
  begin
    FLossless := TLosslessOperation.Create(Self);
    FLossless.OnBeforeLossless := BeforeLosslessUpdate;
    FLossless.OnAfterLossless := AfterLosslessUpdate;
  end;
  Result := FLossless;
end;

function TJpegImage.GetComment: TPascalString;
var
  M: TCOMMarker;
begin
  M := TCOMMarker(FMarkers.ByTag(mkCOM));
  if not Assigned(M) then Result := '' else Result := M.Comment;
end;

procedure TJpegImage.SetComment(const Value: TPascalString);
var
  M: TCOMMarker;
begin
  M := TCOMMarker(FMarkers.ByTag(mkCOM));
  if not Assigned(M) then
  begin
    if not FMarkers.HasMarker([mkSOI]) then
      raise EInvalidImage.Create(sCommentCannotBeSet);
    M := TCOMMarker.Create(FJpegInfo, mkCOM);
    FMarkers.InsertAfter([mkSOI, mkAPP0], M);
  end;
  M.Comment := Value;
end;

function TJpegImage.GetHeight: integer;
var D: integer;
begin
  D := sdGetDivisor(FLoadScale);
  Result := (GetImageHeight + D - 1) div D;
end;

function TJpegImage.GetImageHeight: integer;
begin
  if Assigned(FJpegInfo) then Result := FJpegInfo.FHeight else Result := 0;
end;

function TJpegImage.GetImageWidth: integer;
begin
  if Assigned(FJpegInfo) then Result := FJpegInfo.FWidth else Result := 0;
end;

function TJpegImage.GetWidth: integer;
var D: integer;
begin
  D := sdGetDivisor(FLoadScale);
  Result := (GetImageWidth + D - 1) div D;
end;

procedure TJpegImage.GetBitmapTileSize(Scale_: TJpegScale; var Width_, Height_: integer);
var W, H, Divisor: integer;
begin
  W := FJpegInfo.FTileWidth;
  H := FJpegInfo.FTileHeight;
  Divisor := sdGetDivisor(Scale_);
  Width_ := (W + Divisor - 1) div Divisor;
  Height_ := (H + Divisor - 1) div Divisor;
end;

procedure TJpegImage.BeforeLosslessUpdate(Sender: TObject);
begin
  if not HasCoefficients then
    LoadJpeg(jsFull, False);
end;

procedure TJpegImage.AfterLosslessUpdate(Sender: TObject);
begin
  SaveJpeg;
  Reload;
  LoadJpeg(jsFull, False);
  if Assigned(FOnUpdate) then
    FOnUpdate(Sender);
end;

procedure TJpegImage.AVI1MarkerCheck;
var
  i: integer;
  DHTExists, AVI1Exists: boolean;
  DHTMarker: TDHTMarker;
  MS: TMS64;
begin
  DHTExists := False;
  AVI1Exists := False;
  if FMarkers.Num > 0 then
    with FMarkers.Repeat_ do
      repeat
        DHTExists := DHTExists or (Queue^.Data is TDHTMarker);
        AVI1Exists := AVI1Exists or (Queue^.Data is TAVI1Marker);
      until not Next;
  if (not DHTExists) and AVI1Exists then
  begin
    DHTMarker := TDHTMarker.Create(FJpegInfo, mkDHT);
    FMarkers.Insert_At(FMarkers.Count - 1, DHTMarker);
    MS := TMS64.Create;
    try
      MS.SetPointerWithProtectedMode(@cMjpgDHTSeg, SizeOf(cMjpgDHTSeg));
      DHTMarker.LoadFromStream(MS, MS.Size);
    finally
      MS.Free;
    end;
  end;
end;

procedure TJpegImage.EntropyDecodeSkip(S: TMS64);
var B, ReadBytes: byte;
  First, Last, P: PByte;
begin
  First := S.Memory;
  Last := First;
  inc(Last, S.Size);
  P := First;
  inc(P, S.Position);
  while cardinal(P) < cardinal(Last) do
  begin
    if P^ = $FF then
    begin
      inc(P);
      if P^ <> 0 then
      begin
        dec(P, 1);
        S.Position := cardinal(P) - cardinal(First);
        exit;
      end;
    end;
    inc(P);
  end;
end;

procedure TJpegImage.InitializeDecode;
begin
  case FJpegInfo.FEncodingMethod of
    emBaselineDCT:
      begin
        if not Assigned(FCoder) or (FCoder.ClassType <> TJpegBaselineCoder) then
        begin
          DisposeObject(FCoder);
          FCoder := TJpegBaselineCoder.Create(Self, FJpegInfo);
        end;
      end;
    emExtendedDCT:
      begin
        if not Assigned(FCoder) or (FCoder.ClassType <> TJpegExtendedCoder) then
        begin
          DisposeObject(FCoder);
          FCoder := TJpegExtendedCoder.Create(Self, FJpegInfo);
        end;
      end;
    emProgressiveDCT:
      begin
        if not Assigned(FCoder) or (FCoder.ClassType <> TJpegProgressiveCoder) then
        begin
          DisposeObject(FCoder);
          FCoder := TJpegProgressiveCoder.Create(Self, FJpegInfo);
        end;
      end;
    else
      begin
        DisposeObject(FCoder);
        FCoder := nil;
        exit;
      end;
  end;
  FCoder.Clear;
  FCoder.Method := FDCTCodingMethod;
  FCoder.TileMode := loTileMode in FLoadOptions;
  FCoder.Initialize(FLoadScale);
end;

function TJpegImage.LoadMarker(S: TMS64): byte;
var B, MarkerTag, BytesRead: byte;
  Marker: TJpegMarker;
  JpegMarkerClass: TJpegMarkerClass;
  Size: word;
  StreamPos: integer;
begin
  Result := mkNone;
  BytesRead := S.Read(B, 1);
  if BytesRead = 0 then exit;

  if B = $FF then
  begin
    S.Read(MarkerTag, 1);
    while MarkerTag = $FF do
    begin
      MarkerTag := mkNone;
      S.Read(MarkerTag, 1);
    end;

    case MarkerTag of
      mkAPP0 .. mkAPP15:
      begin
        JpegMarkerClass := FindJpegMarkerClassList(MarkerTag, S);
        if JpegMarkerClass = nil then
          JpegMarkerClass := TAPPnMarker;
        Marker := JpegMarkerClass.Create(FJpegInfo, MarkerTag);
      end;
      mkDHT: Marker := TDHTMarker.Create(FJpegInfo, MarkerTag);
      mkDQT: Marker := TDQTMarker.Create(FJpegInfo, MarkerTag);
      mkDRI: Marker := TDRIMarker.Create(FJpegInfo, MarkerTag);
      mkSOF0 .. mkSOF3, mkSOF5 .. mkSOF7, mkSOF9 .. mkSOF11, mkSOF13 .. mkSOF15: Marker := TSOFnMarker.Create(FJpegInfo, MarkerTag);
      mkSOS: Marker := TSOSMarker.Create(FJpegInfo, MarkerTag);
      mkSOI: Marker := TSOIMarker.Create(FJpegInfo, MarkerTag);
      mkEOI: Marker := TEOIMarker.Create(FJpegInfo, MarkerTag);
      mkRST0 .. mkRST7: Marker := TRSTMarker.Create(FJpegInfo, MarkerTag);
      mkCOM: Marker := TCOMMarker.Create(FJpegInfo, MarkerTag);
      mkDNL: Marker := TDNLMarker.Create(FJpegInfo, MarkerTag);
      else Marker := TJpegMarker.Create(FJpegInfo, MarkerTag);
    end;

    FMarkers.Add(Marker);
    Marker.Owner := Self;

    if MarkerTag in [mkAPP0 .. mkAPP15, mkDHT, mkDQT, mkDRI,
      mkSOF0, mkSOF1, mkSOF2, mkSOF3, mkSOF5, mkSOF6, mkSOF7, mkSOF9, mkSOF10, mkSOF11, mkSOF13, mkSOF14, mkSOF15,
      mkSOS, mkCOM, mkDNL] then
      Size := TJpegMarker.GetWord(S) - 2
    else
      Size := 0;

    StreamPos := S.Position;
    Marker.LoadFromStream(S, Size);

    if not(MarkerTag in [mkSOF0 .. mkSOF2, mkSOS, mkRST0 .. mkRST7, mkEOI]) then
      S.Position := StreamPos + Size;
  end
  else
  begin
    repeat
      BytesRead := S.Read(B, 1);
    until (BytesRead = 0) or (B = $FF);
    if BytesRead = 0 then
      raise EInvalidImage.Create(sMarkerExpected);
    S.Seek(-1, TSeekOrigin.soCurrent);
  end;
  Result := MarkerTag;
end;

procedure TJpegImage.GetColorTransformFromBitmap(var Class_: TColorTransformClass);
var InternalCS, Input: TJpegColorSpace;
begin
  if FStoredCS = jcAutoDetect then
    InternalCS := DetectInternalColorSpace
  else
    InternalCS := FStoredCS;

  Input := FBitmapCS;
  if Input = jcAutoDetect then
  begin
    case FPixelFormat of
      spf8bit: Input := jcGray;
      spf24bit: Input := jcRGB;
      spf32bit: Input := jcRGBA;
      else Input := jcRGB;
    end;
  end;

  Class_ := nil;
  case FJpegInfo.FFrameCount of
    1: if FPixelFormat = spf8bit then Class_ := TNullTransform8bit;
    2: if FPixelFormat = spf16bit then Class_ := TNullTransform16bit;
    3: if FPixelFormat = spf24bit then Class_ := TNullTransform24bit;
    4: if FPixelFormat = spf32bit then Class_ := TNullTransform32bit;
  end;

  case InternalCS of
    jcGray:
      case Input of
        jcRGB: Class_ := TTransformBGRToGray;
        jcRGBA: Class_ := TTransformBGRAToGray;
      end;
    jcGrayA:
      case Input of
        jcRGB: Class_ := TTransformBGRToGrayA;
        jcRGBA: Class_ := TTransformBGRAToGrayA;
      end;
    jcRGB:
      case Input of
        jcRGB: Class_ := TTransformInvertTriplet24bit;
        jcRGBA: Class_ := TTransformRGBAToBGR;
      end;
    jcYCbCr, jcPhotoYCC:
      case Input of
        jcRGB: Class_ := TTransformBGRToYCbCr;
        jcRGBA: Class_ := TTransformBGRAToYCbCr;
      end;
    jcYCbCrA:
      case Input of
        jcRGBA: Class_ := TTransformBGRAToYCbCrA;
      end;
    jcCMYK:
      case Input of
        jcRGB: Class_ := TTransformBGRToCMYK;
        jcRGBA: Class_ := TTransformBGRAToCMYK;
      end;
  end;
end;

procedure TJpegImage.GetColorTransformToBitmap(var Class_: TColorTransformClass; var Format_: TPixelFormat);
var
  Warning: boolean;
  InternalCS, OutputCS: TJpegColorSpace;
  procedure SetClassAndFormat(C: TColorTransformClass; F: TPixelFormat);
  begin
    Class_ := C;
    Format_ := F;
  end;
begin
  case FJpegInfo.FFrameCount of
    1: SetClassAndFormat(TNullTransform8bit, spf8bit);
    2: SetClassAndFormat(TNullTransform16bit, spf16bit);
    3: SetClassAndFormat(TNullTransform24bit, spf24bit);
    4: SetClassAndFormat(TNullTransform32bit, spf32bit);
    else SetClassAndFormat(nil, spf24bit);
  end;

  if FStoredCS = jcAutoDetect then
    InternalCS := DetectInternalColorSpace
  else
    InternalCS := FStoredCS;

  if FBitmapCS = jcAutoDetect then
    OutputCS := InternalCS
  else
    OutputCS := FBitmapCS;

  if Assigned(FOnExternalCMS) then
    exit;

  Warning := False;
  case InternalCS of
    jcGray:
      case OutputCS of
        jcRGB: SetClassAndFormat(TTransformGrayToBGR, spf24bit);
        jcRGBA: SetClassAndFormat(TTransformGrayToBGRA, spf32bit);
        jcGray: ;
        else Warning := True;
      end;
    jcGrayA:
      case OutputCS of
        jcRGB: SetClassAndFormat(TTransformGrayAToBGR, spf24bit);
        jcRGBA: SetClassAndFormat(TTransformGrayAToBGRA, spf32bit);
        jcGrayA: ;
        else Warning := True;
      end;
    jcRGB:
      case OutputCS of
        jcRGBA: SetClassAndFormat(TTransformRGBToBGRA, spf32bit);
        jcRGB: SetClassAndFormat(TTransformInvertTriplet24bit, spf24bit);
        else Warning := True;
      end;
    jcRGBA:
      case OutputCS of
        jcRGB: SetClassAndFormat(TTransformRGBAToBGR, spf24bit);
        jcRGBA: ;
        else Warning := True;
      end;
    jcYCbCr, jcPhotoYCC:
      case OutputCS of
        jcGray: SetClassAndFormat(TTransformYCbCrToGray, spf8bit);
        jcRGB: SetClassAndFormat(TTransformYCbCrToBGR, spf24bit);
        jcRGBA: SetClassAndFormat(TTransformYCbCrToBGRA, spf32bit);
        else Warning := True;
      end;
    jcYCbCrA, jcPhotoYCCA:
      case OutputCS of
        jcRGB: SetClassAndFormat(TTransformYCbCrAToBGR, spf24bit);
        jcRGBA: SetClassAndFormat(TTransformYCbCrAToBGRA, spf32bit);
        else Warning := True;
      end;
    jcYCbCrK:
      case OutputCS of
        jcRGB: SetClassAndFormat(TTransformYCbCrKToBGR, spf24bit);
        jcRGBA: SetClassAndFormat(TTransformYCbCrKToBGRA, spf32bit);
        else Warning := True;
      end;
    jcCMYK:
      case OutputCS of
        jcRGB: SetClassAndFormat(TTransformCMYKToBGR_Adobe, spf24bit);
        jcRGBA: SetClassAndFormat(TTransformCMYKToBGRA_Adobe, spf32bit);
        else Warning := True;
      end;
    jcYCCK:
      case OutputCS of
        jcRGB: SetClassAndFormat(TTransformYCCKToBGR, spf24bit);
        jcRGBA: SetClassAndFormat(TTransformYCCKToBGRA, spf32bit);
        else Warning := True;
      end;
    jcITUCieLAB:
      case OutputCS of
        jcRGB: SetClassAndFormat(TTransformITUCIELabToBGR, spf24bit);
        jcRGBA: SetClassAndFormat(TTransformITUCIELabToBGRA, spf32bit);
        else Warning := True;
      end;
    else Warning := True;
  end;
end;

function TJpegImage.HasSamples: boolean;
begin
  Result := Assigned(FCoder) and FCoder.HasSamples;
end;

function TJpegImage.HasCoefficients: boolean;
begin
  Result := Assigned(FCoder) and FCoder.HasCoefficients;
end;

function TJpegImage.VerifyBitmapColorSpaceForSave: TJpegColorSpace;
var Error: boolean;
begin
  Error := False;
  Result := FStoredCS;
  case FBitmapCS of
    jcAutoDetect:
    begin
      if not(FPixelFormat in [spf8bit, spf24bit, spf32bit]) then
        FPixelFormat := spf24bit;
      // A 32bit source has to map to YCbCrA, not to YCCK.  YCCK is a space
      // with no encoder transform at all (Compress rejects it), while YCbCrA
      // has one and its components carry the identifiers #1#2#3#4 that
      // DetectInternalColorSpace recognises.  The second block of this very
      // function already maps jcRGBA to jcYCbCrA for that reason, so the old
      // jcYCCK value contradicted this function and turned an auto save of a
      // 32bit bitmap into a four component file full of raw BGRA bytes.
      case FPixelFormat of
        spf8bit: Result := jcGray;
        spf24bit: Result := jcYCbCr;
        spf32bit: Result := jcYCbCrA;
      end;
    end;
    jcGray: Error := FPixelFormat <> spf8bit;
    jcGrayA: Error := FPixelFormat <> spf16bit;
    jcRGB, jcYCbCr, jcPhotoYCC: Error := FPixelFormat <> spf24bit;
    jcRGBA, jcYCbCrA, jcCMYK, jcYCCK, jcPhotoYCCA: Error := FPixelFormat <> spf32bit;
  end;
  if Error then
    raise EInvalidImage.Create(sInvalidFormatForSelectedCS);
  if Result = jcAutoDetect then
  begin
    case FBitmapCS of
      jcGray: Result := jcGray;
      jcGrayA: Result := jcGrayA;
      jcRGB, jcYCbCr: Result := jcYCbCr;
      jcRGBA, jcYCbCrA: Result := jcYCbCrA;
      else Result := FBitmapCS;
    end;
  end;
end;

procedure TJpegImage.AddMinimalMarkersForColorSpaceDetection(Colors_: TJpegColorSpace);
var M: TJpegMarker;
begin
  Markers.Insert_At(0, TSOIMarker.Create(FJpegInfo, mkSOI));
  if Colors_ in [jcGray, jcYCbCr] then
    Markers.Insert_At(1, TJFIFMarker.Create(FJpegInfo, mkAPP0))
  else if Colors_ in [jcRGB, jcCMYK, jcYCCK] then
  begin
    M := TAdobeApp14Marker.Create(FJpegInfo, mkAPP14);
    case Colors_ of
      jcRGB, jcCMYK: TAdobeApp14Marker(M).Transform := 0;
      jcYCCK: TAdobeApp14Marker(M).Transform := 2;
    end;
    Markers.Insert_At(1, M);
  end;
end;

constructor TJpegImage.Create(Owner_: TJPEG_Base_Object);
begin
  inherited Create(Owner_);
  FMarkers := TJpegMarkerList.Create(Self);
  FJpegInfo := TJpegInfo.Create;
  FCoderStream := TMS64.CustomCreate(512 * 1024);
  FSaveOptions := TJpegSaveOptions.Create(Self);
  FMapIterator := TMapIterator.Create;
  FStoredCS := jcRGB;
  FBitmapCS := jcRGB;
  FDCTCodingMethod := dmAccurate;
end;

destructor TJpegImage.Destroy;
begin
  DisposeObject(FSaveOptions);
  DisposeObject(FCoder);
  DisposeObject(FMapIterator);
  DisposeObject(FICCProfile);
  DisposeObject(FJpegInfo);
  DisposeObject(FCoderStream);
  DisposeObject(FMarkers);
  DisposeObject(FLossless);
  inherited;
end;

procedure TJpegImage.Clear;
begin
  FMarkers.Clear;
  FJpegInfo.Clear;
  FCoderStream.Clear;
  DisposeObjectAndNil(FCoder);
  if Assigned(FLossless) then FLossless.Clear;
  DisposeObjectAndNil(FICCProfile);
end;

procedure TJpegImage.Compress(Iterator_: TMapIterator);
var
  TransformClass: TColorTransformClass;
  Transform: TColorTransform;
  StoredCS_: TJpegColorSpace;
begin
  if not Assigned(Iterator_) or (Iterator_.Width * Iterator_.Height = 0) then
    exit;

  FPixelFormat := sdBitCountToPixelFormat(Iterator_.BitCount);
  FJpegInfo.FWidth := Iterator_.Width;
  FJpegInfo.FHeight := Iterator_.Height;
  FLoadScale := jsFull;
  FMapWidth := FJpegInfo.FWidth;
  FMapHeight := FJpegInfo.FHeight;

  if not Assigned(FCoder) then
    FCoder := TJpegBaselineCoder.Create(Self, FJpegInfo);

  if FCoder.Scale <> jsFull then
    exit;

  StoredCS_ := VerifyBitmapColorSpaceForSave;
  // Colour spaces without an encoder transform must be rejected loudly.  Before
  // this check the transform lookup below silently kept the raw component copy
  // that GetColorTransformFromBitmap installs as a fallback, so asking for
  // jcYCCK (or jcRGBA) wrote a four component file that was *labelled* as YCCK
  // but actually contained untouched BGRA bytes.  Every other decoder then
  // shows garbage and nothing reports an error: pure red came back from GDI+
  // as (66,40,116) with no warning at all.  Those spaces are decode only.
  // jcYCbCrA and jcPhotoYCC stay writable: both have a real transform and are
  // identified inside this library by their component identifiers (#1#2#3#4
  // selects YCbCrA and 'YCc' selects PhotoYCC), so they are honest private
  // extensions rather than silently corrupt ones.  jcPhotoYCCA, jcYCbCrK and
  // jcITUCieLAB are excluded for the same reason as jcYCCK: no transform.
  if not (StoredCS_ in [jcGray, jcGrayA, jcRGB, jcYCbCr, jcPhotoYCC, jcYCbCrA, jcCMYK]) then
    raise EInvalidImage.Create(sUnsupportedColorSpace);
  AddMinimalMarkersForColorSpaceDetection(StoredCS_);
  FSaveOptions.AddMarkers(StoredCS_, FMapWidth, FMapHeight);

  GetColorTransformFromBitmap(TransformClass);
  if not Assigned(TransformClass) then
    raise EInvalidImage.Create(sUnsupportedColorSpace);

  Transform := TransformClass.Create;
  try
    FCoder.Initialize(jsFull);
    FCoder.SamplesFromImage(Iterator_, Transform);
    FCoder.ForwardDCT;
  finally
    Transform.Free;
  end;

  FMarkers.Add(TEOIMarker.Create(FJpegInfo, mkEOI));
  FCoder.HasCoefficients := True;
end;

procedure TJpegImage.GetBitmapSize(Scale_: TJpegScale; var Width_, Height_: integer);
var W, H, Divisor: integer;
begin
  W := FJpegInfo.FWidth;
  H := FJpegInfo.FHeight;
  Divisor := sdGetDivisor(Scale_);
  Width_ := (W + Divisor - 1) div Divisor;
  Height_ := (H + Divisor - 1) div Divisor;
end;

procedure TJpegImage.LoadJpeg(Scale_: TJpegScale; DoCreateBitmap: boolean);
var Iteration: cardinal; MarkerTag, ExtraTag: byte;
begin
  FLoadScale := Scale_;
  // Marker walk: the repeat form is the TBigList idiom.  The marker count is
  // frozen when the iterator is created, exactly like the old for-loop bound
  // was, so markers appended by LoadMarker during the scan are not re-visited.
  if FMarkers.Num > 0 then
    with FMarkers.Repeat_ do
      repeat
        MarkerTag := Queue^.Data.MarkerTag;
        case MarkerTag of
          mkSOF0 .. mkSOF2:
            InitializeDecode;
          mkSOS:
            if Assigned(FCoder) then
            begin
              Iteration := 0;
              FCoder.Decode(FCoderStream, Iteration);
              while FCoderStream.Position < FCoderStream.Size do
              begin
                ExtraTag := LoadMarker(FCoderStream);
                case ExtraTag of
                  mkSOS:
                  begin
                    inc(Iteration);
                    FCoder.Decode(FCoderStream, Iteration);
                  end;
                  mkDHT: ; // ignore
                  else FCoderStream.Position := FCoderStream.Size;
                end;
              end;
            end;
          mkEOI:
            FCoder.Finalize;
        end;
      until not Next;
  if DoCreateBitmap then
    UpdateBitmap;
end;

procedure TJpegImage.LoadFromFile(const FileName_: string);
var M: TMS64;
begin
  M := TMS64.CustomCreate(512 * 1024);
  try
    M.LoadFromFile(FileName_);
    M.Position := 0;
    LoadFromStream(M);
  finally
    M.Free;
  end;
end;

procedure TJpegImage.LoadFromStream(Stream: TMS64);
var MarkerTag: byte; EOI1, EOI2: PByte; EOIMarker: TEOIMarker;
begin
  Clear;
  if Assigned(FOnUpdate) then FOnUpdate(Self);
  FDataSize := Stream.Size;
  try
    repeat
      MarkerTag := LoadMarker(Stream);
    until (MarkerTag = mkSOS) or (MarkerTag = mkNone);

    if MarkerTag = mkSOS then
    begin
      AVI1MarkerCheck;
      FCoderStream.Clear;
      FCoderStream.CopyFrom(Stream, Stream.Size - Stream.Position);
      FCoderStream.Position := 0;
      if FCoderStream.Size >= 2 then
      begin
        EOI1 := FCoderStream.Memory;
        inc(EOI1, FCoderStream.Size - 2);
        EOI2 := EOI1;
        inc(EOI2);
        if (EOI1^ = $FF) and (EOI2^ = mkEOI) then
        begin
          FCoderStream.Size := FCoderStream.Size - 2;
          EOIMarker := TEOIMarker.Create(FJpegInfo, mkEOI);
          FMarkers.Add(EOIMarker);
        end;
      end;
    end;
  except
    on E: Exception do
    begin
      if E.Message <> sInputStreamChopped then
        raise;
    end;
  end;
end;

procedure TJpegImage.LoadTileBlock(var Left_, Top_, Right_, Bottom_: integer);
var
  Divisor, McuW, McuH: integer;
  XStart, YStart, XCount, YCount: integer;
  McuLeft, McuTop, McuRight, McuBottom: integer;
  i: integer;
  MarkerTag: byte;
  Transform: TColorTransform;
  TransformClass: TColorTransformClass;
begin
  if not Assigned(FCoder) then
  begin
    if FMarkers.Num > 0 then
      with FMarkers.Repeat_ do
        repeat
          MarkerTag := Queue^.Data.MarkerTag;
          case MarkerTag of
            mkSOF0 .. mkSOF2:
              InitializeDecode;
            mkSOS:
              if FCoder is TJpegBaselineCoder then
                TJpegBaselineCoder(FCoder).Decode(FCoderStream, 0);
          end;
        until not Next;
  end;

  if FCoder.ClassType <> TJpegBaselineCoder then
    exit;

  Divisor := sdGetDivisor(FLoadScale);
  McuW := FJpegInfo.FMCUWidth div Divisor;
  McuH := FJpegInfo.FMCUHeight div Divisor;

  McuLeft := Max(0, Left_ div McuW);
  McuRight := Min(FJpegInfo.FHorzMCUCount, (Right_ + McuW - 1) div McuW);
  McuTop := Max(0, Top_ div McuH);
  McuBottom := Min(FJpegInfo.FVertMcuCount, (Bottom_ + McuH - 1) div McuH);

  XCount := McuRight - McuLeft;
  YCount := McuBottom - McuTop;
  XStart := McuLeft;
  YStart := McuTop;
  Left_ := McuLeft * McuW;
  Top_ := McuTop * McuH;
  Right_ := McuRight * McuW;
  Bottom_ := McuBottom * McuH;

  if (XCount <= 0) or (YCount <= 0) then exit;

  FJpegInfo.FTileWidth := McuW * XCount * Divisor;
  FJpegInfo.FTileHeight := McuH * YCount * Divisor;

  FCoder.DecodeBlock(FCoderStream, XStart, YStart, XCount, YCount);

  GetColorTransformToBitmap(TransformClass, FPixelFormat);
  if TransformClass = nil then exit;

  Transform := TransformClass.Create;
  try
    FCoder.InverseDCT;
    GetBitmapTileSize(FLoadScale, FJpegInfo.FTileWidth, FJpegInfo.FTileHeight);
    FMapIterator.Width := FJpegInfo.FTileWidth;
    FMapIterator.Height := FJpegInfo.FTileHeight;
    FMapIterator.CellStride := sdPixelFormatToByteCount(FPixelFormat);
    if Assigned(FOnCreateMap) then
      FOnCreateMap(FMapIterator);
    FCoder.SamplesToImage(FMapIterator, Transform);
  finally
    Transform.Free;
  end;
  FCoder.HasSamples := True;
end;

procedure TJpegImage.Reload;
var MS: TMS64;
begin
  MS := TMS64.CustomCreate(512 * 1024);
  try
    SaveToStream(MS);
    MS.Position := 0;
    LoadFromStream(MS);
  finally
    MS.Free;
  end;
end;

procedure TJpegImage.SaveJpeg;
const cFF: byte = $FF;
var i: integer; M: TJpegMarker; SeenDHT: boolean; DHT: TDHTMarker;
begin
  if not HasCoefficients then exit;

  SeenDHT := False;
  i := 0;
  // Index driven on purpose: the body inserts a DHT marker and then re-runs the
  // same index ("Continue" skips the increment), so the historical - and here
  // deliberately preserved - semantics of this write-back loop depend on the
  // index, not on an iterator position.
  while i < FMarkers.Num do
  begin
    M := Markers[i];
    if M is TDHTMarker then SeenDHT := True;

    if (M is TSOSMarker) and not SeenDHT then
    begin
      M.WriteMarker;
      FCoder.Encode(nil, 0);
      DHT := FCoder.CreateDHTMarker;
      if Assigned(DHT) then
      begin
        DHT.WriteMarker;
        FMarkers.Insert_At(i - 1, DHT);
        SeenDHT := True;
        Continue;
      end;
    end;

    if not(M.MarkerTag in [mkSOI, mkEOI, mkRST0 .. mkRST7]) then
      M.WriteMarker;

    if M is TSOSMarker then
    begin
      FCoderStream.Size := 0;
      FCoder.Encode(FCoderStream, 0);
      FCoderStream.Position := 0;
    end;

    inc(i);
  end;
end;

procedure TJpegImage.SaveToFile(const FileName_: string);
var FS: TMS64;
begin
  FS := TMS64.CustomCreate(512 * 1024);
  try
    SaveToStream(FS);
    FS.SaveToFile(FileName_);
  finally
    FS.Free;
  end;
end;

procedure TJpegImage.SaveToStream(Stream: TMS64);
const cFF: byte = $FF;
var Marker: TJpegMarker; MS: TMS64; MarkerSize, SwappedSize: word;
begin
  if FMarkers.Num > 0 then
    with FMarkers.Repeat_ do
      repeat
        Marker := Queue^.Data;
        // mkEOI is the end of the stream and is written exactly once, after the
        // coder data.  Both a parsed file and a compressed image carry an EOI
        // entry in FMarkers, so writing it here as well appended a second FFD9:
        // a byte level diff of a parse + save round trip showed the copy
        // identical to the original up to the original size and then one extra
        // EOI pair.  Skipping it here makes that round trip byte identical again
        // and keeps every encoded file canonical (one terminal EOI).
        if Marker.MarkerTag <> mkEOI then
          begin
            Stream.WriteUInt8(cFF);
            Stream.WriteUInt8(Marker.MarkerTag);
            if not(Marker.MarkerTag in [mkSOI, mkEOI, mkRST0 .. mkRST7]) then
            begin
              MS := TMS64.CustomCreate(8 * 1024);
              try
                Marker.SaveToStream(MS);
                MarkerSize := MS.Size + 2;
                SwappedSize := Swap(MarkerSize);
                Stream.WriteUInt16(SwappedSize);
                Stream.WritePtr(MS.Memory, MS.Size);
              finally
                MS.Free;
              end;
            end;
            if Marker is TSOSMarker then
            begin
              Stream.WritePtr(FCoderStream.Memory, FCoderStream.Size);
              FCoderStream.Position := 0;
            end;
          end;
      until not Next;
  Stream.WriteUInt8(cFF);
  Stream.WriteUInt8(mkEOI);
end;

procedure TJpegImage.SaveBitmapStripByStrip(Width_, Height_: integer);
const cFF: byte = $FF;
var
  BitmapIter: TMapIterator;
  TransformClass: TColorTransformClass;
  Transform: TColorTransform;
  Stored: TJpegColorSpace;
  i, y: integer;
  M: TJpegMarker;
  BaselineCoder: TJpegBaselineCoder;
begin
  if not Assigned(FOnProvideStrip) then exit;
  if not Assigned(FOnCreateMap) then exit;

  Transform := nil;
  BitmapIter := TMapIterator.CreateDebug(Self);
  try
    case FBitmapCS of
      jcGray: BitmapIter.BitCount := 8;
      jcGrayA: BitmapIter.BitCount := 16;
      jcRGB, jcYCbCr, jcPhotoYCC: BitmapIter.BitCount := 24;
      jcRGBA, jcYCbCrA, jcCMYK, jcYCCK, jcPhotoYCCA: BitmapIter.BitCount := 32;
      else BitmapIter.BitCount := 24;
    end;
    FPixelFormat := sdBitCountToPixelFormat(BitmapIter.BitCount);
    BitmapIter.CellStride := BitmapIter.BitCount div 8;

    DisposeObjectAndNil(FCoder);
    FCoder := TJpegBaselineCoder.Create(Self, FJpegInfo);
    BaselineCoder := TJpegBaselineCoder(FCoder);

    Stored := VerifyBitmapColorSpaceForSave;
    // Same invariant as in Compress, and it must be checked here *before* the
    // first byte is written: this path streams the image strip by strip, so a
    // stored space without a transform used to leave a truncated file behind
    // when the lookup below returned nil and the procedure simply exited.
    if not (Stored in [jcGray, jcGrayA, jcRGB, jcYCbCr, jcPhotoYCC, jcYCbCrA, jcCMYK]) then
      raise EInvalidImage.Create(sUnsupportedColorSpace);
    AddMinimalMarkersForColorSpaceDetection(Stored);
    FSaveOptions.OptimizeHuffmanTables := False;
    FSaveOptions.AddMarkers(Stored, Width_, Height_);
    FMarkers.Add(TEOIMarker.Create(FJpegInfo, mkEOI));

    GetColorTransformFromBitmap(TransformClass);
    if not Assigned(TransformClass) then
      raise EInvalidImage.Create(sUnsupportedColorSpace);
    Transform := TransformClass.Create;

    FCoder.TileMode := True;
    FCoder.Initialize(jsFull);

    BitmapIter.Width := Width_;
    BitmapIter.Height := FJpegInfo.FMCUHeight;
    FOnCreateMap(BitmapIter);

    if FMarkers.Num > 0 then
      with FMarkers.Repeat_ do
        repeat
          M := Queue^.Data;
          if not(M.MarkerTag in [mkSOI, mkEOI, mkRST0 .. mkRST7]) then
            M.WriteMarker;

          if M is TSOSMarker then
          begin
            BaselineCoder.EncodeStripStart(FCoderStream);
            for y := 0 to FJpegInfo.FVertMcuCount - 1 do
            begin
              BitmapIter.Method := imReaderX;
              FOnProvideStrip(Self, 0, y * FJpegInfo.FMCUHeight, BitmapIter);
              FCoder.SamplesFromImage(BitmapIter, Transform);
              FCoder.ForwardDCT;
              BaselineCoder.EncodeStrip(FCoderStream);
            end;
            BaselineCoder.EncodeStripClose;
          end;
        until not Next;
  finally
    BitmapIter.Free;
    Transform.Free;
  end;
end;

function TJpegImage.UpdateBitmap: TObject;
var Transform: TColorTransform; TransformClass: TColorTransformClass;
begin
  Result := nil;
  if not HasCoefficients then exit;

  if not HasSamples then
  begin
    GetColorTransformToBitmap(TransformClass, FPixelFormat);
    if TransformClass = nil then exit;
    Transform := TransformClass.Create;
    try
      FCoder.InverseDCT;
      GetBitmapSize(FLoadScale, FMapWidth, FMapHeight);
      FMapIterator.Width := FMapWidth;
      FMapIterator.Height := FMapHeight;
      FMapIterator.CellStride := sdPixelFormatToByteCount(FPixelFormat);
      if Assigned(FOnCreateMap) then
        Result := FOnCreateMap(FMapIterator);
      FCoder.SamplesToImage(FMapIterator, Transform);
    finally
      Transform.Free;
    end;
    FCoder.HasSamples := True;
    if Assigned(FOnExternalCMS) then
      FOnExternalCMS(Self, Result);
  end;
end;

procedure TJpegImage.ExtractMetadata(List_: TJpegMarkerList);
var
  Keep: array of TJpegMarker;
  Idx, Count: integer;
begin
  // Two passes: the first walk only collects, because a TBigList node must not
  // be unlinked while its iterator is alive.  The second pass moves the collected
  // markers into the destination list without freeing them.
  Count := 0;
  SetLength(Keep, FMarkers.Num);
  if FMarkers.Num > 0 then
    with FMarkers.Repeat_ do
      repeat
        if Queue^.Data.MarkerTag in [mkAPP0 .. mkAPP15, mkCOM] then
          begin
            Keep[Count] := Queue^.Data;
            inc(Count);
          end;
      until not Next;
  SetLength(Keep, Count);
  for Idx := 0 to Count - 1 do
      List_.Add(FMarkers.Extract(Keep[Idx]));
end;

procedure TJpegImage.InjectMetadata(List_: TJpegMarkerList);
begin
  FMarkers.RemoveMarkers([mkAPP0 .. mkAPP15, mkCOM]);
  while List_.Num > 0 do
    FMarkers.Insert_At(1, List_.Extract(List_[List_.Num - 1]));
end;

function TJpegImage.HasBitmap: boolean;
begin
  Result := Assigned(FMapIterator.Map);
end;

function TJpegImage.HasICCProfile: boolean;
var M: TICCProfileMarker;
begin
  if Assigned(FICCProfile) then
    Result := True
  else
  begin
    M := TICCProfileMarker(FMarkers.ByClass(TICCProfileMarker));
    Result := Assigned(M) and M.IsValid;
  end;
end;

function TJpegImage.DetectInternalColorSpace: TJpegColorSpace;
var JFIF: TJFIFMarker; Adobe: TAdobeApp14Marker; IDStr: TPascalString;
  function GetComponentIDString: TPascalString;
  var i: integer;
  begin
    Result.L := FJpegInfo.FFrameCount;
    for i := 0 to FJpegInfo.FFrameCount - 1 do
      Result[i + 1] := SystemChar(FJpegInfo.FFrames[i].FComponentID);
  end;
begin
  Result := jcAutoDetect;
  // Defaults follow libjpeg: one component is grayscale, three are YCbCr and
  // four are CMYK.  Everything else has to be declared by the APP14 transform
  // or by the component identifiers below.
  case FJpegInfo.FFrameCount of
    1: Result := jcGray;
    2: Result := jcGrayA;
    3: Result := jcYCbCr;
    4: Result := jcCMYK;
  end;

  // The Adobe APP14 marker wins over every other hint, exactly as in libjpeg:
  // transform 0 means three components are RGB (four are CMYK), transform 1
  // means YCbCr and transform 2 means YCCK.  JFIF is a weaker hint and must not
  // short circuit this decision - doing so made this library decode true 4:4:4
  // RGB files as YCbCr, i.e. pure red (255,0,0) came back as (76,255,28).
  Adobe := GetAdobeAPP14Info;
  if Assigned(Adobe) and Adobe.IsValid then
  begin
    case Adobe.Transform of
      0: begin
           case FJpegInfo.FFrameCount of
             3: Result := jcRGB;
             4: Result := jcCMYK;
           end;
         end;
      1: Result := jcYCbCr;
      2: Result := jcYCCK;
    end;
    exit;
  end;

  // A JFIF header states the conventional interpretation, so it settles the
  // one and three component cases without further guessing.
  JFIF := GetJfifInfo;
  if Assigned(JFIF) and JFIF.IsValid then
    if FJpegInfo.FFrameCount in [1, 3] then exit;

  if FMarkers.ByClass(TG3FAXMarker) <> nil then
  begin
    Result := jcITUCieLAB;
    exit;
  end;

  // Note: an earlier version also guessed "no chroma subsampling means RGB".
  // That heuristic is not in libjpeg and it misfires on the (much more common)
  // case of a full resolution YCbCr file, so it was removed; the identifiers
  // below are the only remaining non marker based signal.
  IDStr := GetComponentIDString;
  case FJpegInfo.FFrameCount of
    3:
    begin
      if IDStr = #1#2#3 then Result := jcYCbCr;
      if IDStr = 'RGB' then Result := jcRGB;
      if IDStr = 'YCc' then Result := jcPhotoYCC;
    end;
    4:
    begin
      if IDStr = #1#2#3#4 then
      begin
        if HasICCProfile then
          Result := jcYCbCrK
        else
          Result := jcYCbCrA;
      end;
      if IDStr = 'RGBA' then Result := jcRGBA;
      if IDStr = 'YCcA' then Result := jcPhotoYCCA;
    end;
  end;
end;

{ TJpegSaveOptions }

procedure TJpegSaveOptions.AddMarkers(Stored_: TJpegColorSpace; Width_, Height_: integer);
var i: integer; Info: TJpegInfo; Frame: TFrameComponent; SOF: TSOFnMarker; SOS: TSOSMarker;
begin
  Info := FOwner.FJpegInfo;
  Info.FWidth := Width_;
  Info.FHeight := Height_;
  Info.FSamplePrecision := 8;
  case Stored_ of
    jcGray: Info.FFrameCount := 1;
    jcGrayA: Info.FFrameCount := 2;
    jcRGB, jcYCbCr, jcPhotoYCC: Info.FFrameCount := 3;
    jcRGBA, jcYCbCrA, jcCMYK, jcYCCK, jcPhotoYCCA: Info.FFrameCount := 4;
    else raise EInvalidImage.Create(sUnsupportedColorSpace);
  end;

  case Stored_ of
    jcYCbCr, jcYCbCrA, jcYCCK, jcPhotoYCC, jcPhotoYCCA:
      FUseSubSampling := True
    else
      FUseSubSampling := False;
  end;

  for i := 0 to Info.FFrameCount - 1 do
  begin
    Frame := Info.FFrames[i];
    if (i in [1, 2]) then
    begin
      Frame.FHorzSampling := 1;
      Frame.FVertSampling := 1;
      if FUseSubSampling then
        Frame.FQTable := 1
      else
        Frame.FQTable := 0;
    end
    else
    begin
      if FUseSubSampling then
      begin
        Frame.FHorzSampling := 2;
        Frame.FVertSampling := 2;
      end
      else
      begin
        Frame.FHorzSampling := 1;
        Frame.FVertSampling := 1;
      end;
      Frame.FQTable := 0;
    end;
    Frame.FComponentID := i + 1;
  end;
  if FUseSubSampling then
  begin
    Info.FHorzSamplingMax := 2;
    Info.FVertSamplingMax := 2;
  end
  else
  begin
    Info.FHorzSamplingMax := 1;
    Info.FVertSamplingMax := 1;
  end;

  SetupQuantTables;
  SOF := TSOFnMarker.Create(Info, mkSOF0);
  FOwner.Markers.Add(SOF);

  if not OptimizeHuffmanTables then
    SetupDefaultHuffmanTables;

  SOS := TSOSMarker.Create(Info, mkSOS);
  FOwner.Markers.Add(SOS);
  SetLength(SOS.FMarkerInfo, Info.FFrameCount);
  SOS.FScanCount := Info.FFrameCount;
  // A baseline (sequential, non refined) scan must declare the whole spectral
  // band: Ss = 0 and Se = 63, with Ah = Al = 0.  Leaving these fields at their
  // zero default made every encoder output advertise Ss = 0, Se = 0, which is
  // not a legal sequential scan; libjpeg based decoders (GDI+, ImageMagick,
  // browsers) then report "Invalid SOS parameters for sequential JPEG" and
  // silently repair the header.  Byte dump of the emitted segment before the
  // fix: 03 01 00 02 11 03 11 00 00 00  (last three bytes are Ss, Se, Ah/Al),
  // while Photoshop and Windows write 00 3F 00 at that position.
  SOS.InitSequentialScan;
  for i := 0 to Info.FFrameCount - 1 do
  begin
    SOS.FMarkerInfo[i].ComponentID := i + 1;
    SOS.FMarkerInfo[i].DCTable := Info.FFrames[i].FQTable;
    SOS.FMarkerInfo[i].ACTable := Info.FFrames[i].FQTable;
  end;
end;

procedure TJpegSaveOptions.SetupDefaultHuffmanTables;
var M: TDHTMarker;
  procedure FillTable(var Info: TDHTMarkerInfo; Bits, Values: PByte; Tc, Th: byte);
  var i, Count: integer;
  begin
    Count := 0;
    Info.Tc := Tc;
    Info.Th := Th;
    for i := 0 to 15 do
    begin
      Info.BitLengths[i] := Bits^;
      inc(Count, Bits^);
      inc(Bits);
    end;
    SetLength(Info.BitValues, Count);
    for i := 0 to Count - 1 do
    begin
      Info.BitValues[i] := Values^;
      inc(Values);
    end;
  end;
begin
  M := TDHTMarker.Create(FOwner.FJpegInfo, mkDHT);
  if FUseSubSampling then
    SetLength(M.FMarkerInfo, 4)
  else
    SetLength(M.FMarkerInfo, 2);

  FillTable(M.FMarkerInfo[0], @cHuffmanBitsDcLum[0], @cHuffmanValDcLum[0], 0, 0);
  FillTable(M.FMarkerInfo[1], @cHuffmanBitsAcLum[0], @cHuffmanValAcLum[0], 1, 0);

  if FUseSubSampling then
  begin
    FillTable(M.FMarkerInfo[2], @cHuffmanBitsDcChrom[0], @cHuffmanValDcChrom[0], 0, 1);
    FillTable(M.FMarkerInfo[3], @cHuffmanBitsAcChrom[0], @cHuffmanValAcChrom[0], 1, 1);
  end;
  FOwner.Markers.Add(M);
end;

procedure TJpegSaveOptions.SetupQuantTables;
var QMul: integer; T: TQuantizationTable; M: TDQTMarker;
begin
  if FQuality < 1 then FQuality := 1 else if FQuality > 100 then FQuality := 100;
  if FQuality < 50 then QMul := 5000 div FQuality else QMul := 200 - FQuality * 2;

  M := TDQTMarker.Create(FOwner.FJpegInfo, mkDQT);
  if FUseSubSampling then
    SetLength(M.FTableIndices, 2)
  else
    SetLength(M.FTableIndices, 1);

  T := FOwner.FJpegInfo.FQuantizationTables[0];
  SetTableMultiplication(T, QMul, cStdLuminanceQuantTbl);
  M.FTableIndices[0] := 0;

  if FUseSubSampling then
  begin
    T := FOwner.FJpegInfo.FQuantizationTables[1];
    SetTableMultiplication(T, QMul, cStdChrominanceQuantTbl);
    M.FTableIndices[1] := 1;
  end;
  FOwner.Markers.Add(M);
end;

procedure TJpegSaveOptions.SetTableMultiplication(Table_: TQuantizationTable; MultiplyPercent: integer; const DefaultTable_: TIntArray64);
var i, Q: integer;
begin
  for i := 0 to 63 do
  begin
    Q := (DefaultTable_[cJpegInverseZigZag8x8[i]] * MultiplyPercent + 50) div 100;
    if Q <= 0 then Q := 1 else if Q > 255 then Q := 255;
    Table_.FQuant[i] := Q;
  end;
end;

constructor TJpegSaveOptions.Create(Owner_: TJpegImage);
begin
  inherited Create;
  FOwner := Owner_;
  FQuality := cDefaultJpgCompressionQuality;
  FOptimizeHuffmanTables := True;
  FCodingMethod := emBaselineDCT;
  FUseSubSampling := True;
end;

end.
