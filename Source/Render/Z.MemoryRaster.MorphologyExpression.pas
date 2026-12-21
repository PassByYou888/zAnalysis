{ ****************************************************************************** }
{ * Morphology Expression support                                              * }
{ ****************************************************************************** }
unit Z.MemoryRaster.MorphologyExpression;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
{$IFDEF FPC}
  Z.FPC.GenericList,
{$ENDIF FPC}
  TypInfo, Variants, SysUtils,
  Z.PascalStrings, Z.UPascalStrings, Z.Core, Z.UnicodeMixedLib, Z.ListEngine, Z.Status, Z.Parsing, Z.DFE, Z.MemoryStream,
  Z.Expression, Z.OpCode, Z.Geometry2D, Z.Geometry3D, Z.MemoryRaster, Z.DrawEngine,
  { CV toolset bridge. The expression layer used to stop at the morphology
    operators of Z.MemoryRaster; the CV() family below exposes the OpenCV style
    operators of Z.MemoryRaster.CVTOOL.* to scripts. Only the units actually
    wrapped are listed, so the link set stays explicit and reviewable. }
  Z.MemoryRaster.CVTOOL.Base, Z.MemoryRaster.CVTOOL.Blur, Z.MemoryRaster.CVTOOL.Gaussian,
  Z.MemoryRaster.CVTOOL.Threshold, Z.MemoryRaster.CVTOOL.Deriv, Z.MemoryRaster.CVTOOL.Canny,
  Z.MemoryRaster.CVTOOL.Resize, Z.MemoryRaster.CVTOOL.Pyr, Z.MemoryRaster.CVTOOL.Histogram,
  Z.MemoryRaster.CVTOOL.Clahe, Z.MemoryRaster.CVTOOL.DistanceTransform, Z.MemoryRaster.CVTOOL.Color,
  Z.MemoryRaster.CVTOOL.Morph, Z.MemoryRaster.CVTOOL.ConnectedComponents, Z.MemoryRaster.CVTOOL.Stats;

type
  TMorphExpStep = class;
  TMorphExpSteps = class;
  TMorphExp = class;
  TMorphExpRunTime = class;

  TExp_API = class(TCore_Object_Intermediate)
  private
    SegGradientLevel: Byte;
  protected
    // registration api
    procedure RegInternalAPI(Exp: TMorphExpRunTime);

    // step
    function FindStep(meRT: TMorphExpRunTime; token: U_String): TMorphExpStep;

    // input
    function MorphExp_Main(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_Inherited(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_Token(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;

    // copy
    function MorphExp_AssignInput(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;

    // rasterization
    function MorphExp_Sigma(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_Gradient(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_Scale(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_FitSize(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_BlendBlack(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_BlendWhite(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_DrawToRaster(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_LFBlendRaster(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_RFBlendRaster(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_FlipHorz(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_FlipVert(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_Rotate(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_HoughRotate(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_Raster(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_CombineMorphToRaster(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;

    // Segmentation
    procedure DoGetPixelSegClassify(X, Y: Integer; Color: TRColor; var Classify: TMorphologyClassify);
    procedure DoGetMorphomaticsSegClassify(X, Y: Integer; Morph: TMorphomaticsValue; var Classify: TMorphologyClassify);
    function MorphExp_BuildSegmentation(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_BinarizationMaxSeg(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_ProjectionMaxSeg(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_ProjectionMaxSegAsClip(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_RemoveSegNoise(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_BinarizationSeg(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_ProjectionSeg(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;

    // Morphomatics
    function MorphExp_BuildMorphomatics(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_BuildApproximateMorphomatics(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;

    // Morphomatics: classic morphomatics filter
    function Filter_AVG(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Filter_WeightedAVG(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Filter_GeometricMean(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Filter_Median(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Filter_Max(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Filter_Min(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Filter_MiddlePoint(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Filter_TruncatedAVG(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Filter_Previtt(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Filter_Sobel(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Filter_Sharr(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Filter_Laplace(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;

    // Morphomatics: classic morphomatics transform
    function Transform_Linear(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Transform_Log(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Transform_Gamma(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Transform_HistogramEqualization(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Transform_Contrast(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Transform_Gradient(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Transform_Clamp(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Transform_Add(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Transform_Sub(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Transform_Mul(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Transform_Div(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Transform_LFCombineAdd(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Transform_LFCombineSub(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Transform_LFCombineMul(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Transform_LFCombineDiv(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Transform_RFCombineAdd(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Transform_RFCombineSub(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Transform_RFCombineMul(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Transform_RFCombineDiv(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Transform_MorphFromPolygon(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;

    // Morphology Binaryzation
    function Binarization(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Binarization_InRange(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Binarization_Bernsen(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Binarization_FloydSteinbergDithering(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function Binarization_OTSU(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;

    // Morphomatics and Binaryzation
    function MorphExp_Invert(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_Dilatation(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_Erosion(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_Opening(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_Closing(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_OpeningAndClosing(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_ClosingAndOpening(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_Skeleton(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;

    // output
    function MorphExp_SetOutput(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_ViewHistogram(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;

    // modern segmentation: convolution pre-pass and pool merging
    function MorphExp_SegEx(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_SegMerge(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;

    // morphomatics to morphomatics arithmetic (Morph.Add_/Sub_/Mul_/Div_)
    function MorphExp_MorphCombine(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;

    // generic filter dispatcher (TMorphFilter)
    function MorphExp_MorphFilter(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;

    { CV toolset handlers. Grouped by the payload they produce:
      raster in -> raster out (filters, edges, geometry, colour),
      raster in -> binaryzation out (threshold, canny, in-range),
      raster in -> segmentation out (connected components),
      raster in -> no payload change (statistics). }
    function MorphExp_CVBox(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_CVMedian(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_CVGaussian(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_CVSobel(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_CVLaplacian(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_CVCanny(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_CVThreshold(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_CVOtsu(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_CVTriangle(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_CVAdaptive(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_CVEqualize(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_CVClahe(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_CVResize(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_CVPyrDown(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_CVPyrUp(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_CVDistance(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_CVHSV(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_CVInRange(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_CVMorph(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_CVComponents(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function MorphExp_CVStats(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
  end;

  TMorphExpRunTime = class(TOpCustomRunTime)
  public
    Step: TMorphExpStep;
    API: TExp_API;
    constructor Create;
    destructor Destroy; override;
    function MorphExp: TMorphExp;
  end;

  TMorphData = class(TCore_Object_Intermediate)
  private
    FRaster: TMRaster;
    FSegmentation: TMorphologySegmentation;
    FBinaryzation: TMorphologyBinaryzation;
    FMorphomatics: TMorphomatics;

    { Payload channels are exposed as properties with a releasing setter.
      A step usually begins with "Inherited", which deep-copies the previous
      stage into OutData; the following operation then replaces one channel.
      A plain field write would orphan the copied payload, so every write goes
      through these setters and the previous instance is freed first. }
    procedure SetRaster(const Value: TMRaster);
    procedure SetSegmentation(const Value: TMorphologySegmentation);
    procedure SetBinaryzation(const Value: TMorphologyBinaryzation);
    procedure SetMorphomatics(const Value: TMorphomatics);
  public
    DebugViewer: TMRaster; // debug used

    constructor Create; virtual;
    destructor Destroy; override;
    procedure Clear;
    function FoundData: Integer;
    function Assign(sour: TMorphData): Integer;
    procedure BuildDebugViewer;

    property Raster: TMRaster read FRaster write SetRaster;
    property Segmentation: TMorphologySegmentation read FSegmentation write SetSegmentation;
    property Binaryzation: TMorphologyBinaryzation read FBinaryzation write SetBinaryzation;
    property Morphomatics: TMorphomatics read FMorphomatics write SetMorphomatics;
  end;

  TMorphExpStep = class(TCore_Object_Intermediate)
  public
    ExpStyle: TTextStyle;
    ExpStr, ExpResult: SystemString; // expression body and result
    MorphExp: TMorphExp; // owner expression engine
    InData: TMorphData; // link for prev step OutData,seealso result data
    OutData: TMorphData; // result data
    token: U_String; // step label
    constructor Create(exp_: TMorphExp); virtual;
    destructor Destroy; override;
    procedure ResetData;
  end;

  TMorphExpStepList_Decl = TGenericsList<TMorphExpStep>;

  TMorphExpSteps = class(TMorphExpStepList_Decl)
  public
    constructor Create;
    destructor Destroy; override;

    procedure Remove(obj: TMorphExpStep);
    procedure Delete(index: Integer);
    procedure Clear;

    function FindTokenStep(token: U_String): TMorphExpStep;
  end;

  TMorphExp = class(TCore_Object_Intermediate)
  private
    FSteps: TMorphExpSteps;
    FInData, FOutData: TMorphData;
    { FOutData is owned by the step that called SetOutput, never by this class.
      FOutStep keeps the owner identity so a stale link can be detected after
      the step list was cleared, without dereferencing freed memory. }
    FOutStep: TMorphExpStep;
    FShowLog: Boolean;
    FLastError: SystemString;
  public
    // custom const define for expression
    VL_Const: THashVariantList;
    property InData: TMorphData read FInData;

    constructor Create;
    destructor Destroy; override;

    // reset all
    procedure Reset();

    // set input
    procedure InputRaster(fileName: SystemString); overload;
    procedure InputRaster(stream: TCore_Stream); overload;
    procedure InputRaster(Raster: TMRaster); overload;

    // add text expression
    procedure AddExp(Exp: U_String);
    procedure AddPascalExp(Exp: U_String);
    procedure AddCExp(Exp: U_String);

    // run
    function Run(): Boolean; overload;
    function Run(Raster: TMRaster; script: U_String): Boolean; overload;
    property Steps: TMorphExpSteps read FSteps;

    // output data
    property OutData: TMorphData read FOutData;
    property OutStep: TMorphExpStep read FOutStep;
    { Marks "step" as the producer of the final output. Called by SetOutput. }
    procedure SetOutputStep(Step: TMorphExpStep);
    function CheckOutData: Boolean;
    property ShowLog: Boolean read FShowLog write FShowLog;
    { Text of the last failure (expression error or raised exception). }
    property LastError: SystemString read FLastError;

    class procedure Test();
  end;

  TOnRegExternalAPI_C = procedure(Exp: TMorphExpRunTime);
  TOnRegExternalAPI_M = procedure(Exp: TMorphExpRunTime) of object;
{$IFDEF FPC}
  TOnRegExternalAPI_P = procedure(Exp: TMorphExpRunTime) is nested;
{$ELSE FPC}
  TOnRegExternalAPI_P = reference to procedure(Exp: TMorphExpRunTime);
{$ENDIF FPC}

function RegMorphExpExternalAPI(OnRegC: TOnRegExternalAPI_C; OnRegM: TOnRegExternalAPI_M; OnRegP: TOnRegExternalAPI_P): Pointer;
procedure RemoveMorphExpExternalAPI(p: Pointer);

implementation

type
  POnRegExternalAPIData = ^TOnRegExternalAPIData;

  TOnRegExternalAPIData = record
    OnRegExternalAPI_C: TOnRegExternalAPI_C;
    OnRegExternalAPI_M: TOnRegExternalAPI_M;
    OnRegExternalAPI_P: TOnRegExternalAPI_P;
  end;

  TOnRegExternalAPIDataList = TGenericsList<POnRegExternalAPIData>;

var
  ExternalAPIDataList_: TOnRegExternalAPIDataList;

procedure InitExternalAPI;
begin
  ExternalAPIDataList_ := TOnRegExternalAPIDataList.Create;
end;

procedure FreeExternalAPI;
var
  i: Integer;
begin
  for i := 0 to ExternalAPIDataList_.Count - 1 do
      dispose(ExternalAPIDataList_[i]);
  ExternalAPIDataList_.Clear;
  DisposeObject(ExternalAPIDataList_);
end;

function RegMorphExpExternalAPI(OnRegC: TOnRegExternalAPI_C; OnRegM: TOnRegExternalAPI_M; OnRegP: TOnRegExternalAPI_P): Pointer;
var
  p: POnRegExternalAPIData;
begin
  new(p);
  p^.OnRegExternalAPI_C := OnRegC;
  p^.OnRegExternalAPI_M := OnRegM;
  p^.OnRegExternalAPI_P := OnRegP;
  ExternalAPIDataList_.Add(p);
  Result := p;
end;

procedure RemoveMorphExpExternalAPI(p: Pointer);
begin
  if p = nil then
      exit;
  ExternalAPIDataList_.Remove(POnRegExternalAPIData(p));
  dispose(POnRegExternalAPIData(p));
end;

procedure TExp_API.RegInternalAPI(Exp: TMorphExpRunTime);
begin
  Exp.Reg_RT_OpM('Main', 'Main(): Morphology expression main', MorphExp_Main)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('GetMain', 'GetMain(): Morphology expression main', MorphExp_Main)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Inherited', 'Inherited(step name): data Inherited ', MorphExp_Inherited)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('In', 'In(step name): input data  ', MorphExp_Inherited)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Input', 'Input(step name): input data  ', MorphExp_Inherited)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Label', 'Label(step name): set step name ', MorphExp_Token)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('L', 'L(step name): set step name ', MorphExp_Token)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('N', 'N(step name): set step name ', MorphExp_Token)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('NOP', 'NOP(): copy input data ', MorphExp_AssignInput)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Copy', 'Copy(): copy input data ', MorphExp_AssignInput)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Clone', 'Clone(): copy input data ', MorphExp_AssignInput)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Assign', 'Assign(): copy input data ', MorphExp_AssignInput)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Sigma', 'Sigma(sigma Thresold, Gaussian Kernel size): Sigma Gaussian ', MorphExp_Sigma)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Gradient', 'Gradient(Gradient level): build Gradient ', MorphExp_Gradient)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Scale', 'Scale(k): scale raster ', MorphExp_Scale)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('FitSize', 'FitSize(Width, Height): scale raster ', MorphExp_FitSize)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('FitScale', 'FitScale(Width, Height): scale raster ', MorphExp_FitSize)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Fit', 'Fit(Width, Height): scale raster ', MorphExp_FitSize)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Black', 'Black(): background is black ', MorphExp_BlendBlack)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('White', 'White(): background is white ', MorphExp_BlendWhite)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Draw', 'Draw(token,TMorphologyPixel): draw raster ', MorphExp_DrawToRaster)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('LFBlend', 'LFBlend(token..n): left to right blend raster ', MorphExp_LFBlendRaster)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('RFBlend', 'RFBlend(token..n): right to left blend raster ', MorphExp_RFBlendRaster)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('FlipHorz', 'FlipHorz(): flip horz ', MorphExp_FlipHorz)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('FlipVert', 'FlipVert(): flip vert ', MorphExp_FlipVert)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Rotate', 'MorphExp_Rotate(angle): rotate ', MorphExp_Rotate)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('HoughRotate', 'HoughRotate(style): Calibrate Rotate, style = 0,1,2', MorphExp_HoughRotate)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Raster', 'Raster(): build raster ', MorphExp_Raster)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('CombineMorphToRaster', 'CombineMorphToRaster(TMorphologyPixel,Morphomatics data): Combine Morph as new raster ', MorphExp_CombineMorphToRaster)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('BuildSegmentation', 'BuildSegmentation(): build Segmentation ', MorphExp_BuildSegmentation)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Seg', 'Seg(): build Segmentation ', MorphExp_BuildSegmentation)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('BinMaxSeg', 'BinMaxSeg(): build Binarization from max segmentation ', MorphExp_BinarizationMaxSeg)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('ProjectionMaxSeg', 'ProjectionMaxSeg(source): build projection raster from max segmentation ', MorphExp_ProjectionMaxSeg)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('ProjMaxSeg', 'ProjMaxSeg(source): build projection raster from max segmentation ', MorphExp_ProjectionMaxSeg)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('ProjectionMaxSegCut', 'ProjectionMaxSegCut(source): build projection cut raster from max segmentation ', MorphExp_ProjectionMaxSegAsClip)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('ProjMaxSegCut', 'ProjMaxSegCut(source): build projection cut raster from max segmentation ', MorphExp_ProjectionMaxSegAsClip)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('RemoveSegNoise', 'RemoveSegNoise(PixelNoiseThreshold): remove noise from segmentation ', MorphExp_RemoveSegNoise)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('RemoveSeg', 'RemoveSeg(PixelNoiseThreshold): remove noise from segmentation ', MorphExp_RemoveSegNoise)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('BinSeg', 'BinSeg(): build Binarization from all segmentation ', MorphExp_BinarizationSeg)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('ProjectionSeg', 'ProjectionSeg(source): build projection raster from all segmentation ', MorphExp_ProjectionSeg)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('ProjSeg', 'ProjSeg(source): build projection raster from all segmentation ', MorphExp_ProjectionSeg)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('BuildMorphomatics', 'BuildMorphomatics(TMorphologyPixel): build output of Morphomatics ', MorphExp_BuildMorphomatics)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Morph', 'Morph(TMorphologyPixel): build output of Morphomatics ', MorphExp_BuildMorphomatics)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('BuildApproximateMorphomatics', 'BuildApproximateMorphomatics(r,g,b): build output of Morphomatics ', MorphExp_BuildApproximateMorphomatics)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('ApproximateMorphomatics', 'ApproximateMorphomatics(r,g,b): build output of Morphomatics ', MorphExp_BuildApproximateMorphomatics)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('ApproximateMorph', 'ApproximateMorph(r,g,b): build output of Morphomatics ', MorphExp_BuildApproximateMorphomatics)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('CustomMorph', 'CustomMorph(r,g,b): build output of Morphomatics ', MorphExp_BuildApproximateMorphomatics)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Filter_AVG', 'Filter_AVG(boxW, boxH): Morphomatics avg filter ', Filter_AVG)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('AVG', 'AVG(boxW, boxH): Morphomatics avg filter ', Filter_AVG)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Filter_WeightedAVG', 'Filter_WeightedAVG(boxW, boxH): Morphomatics WeightedAVG filter ', Filter_WeightedAVG)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('WeightedAVG', 'WeightedAVG(boxW, boxH): Morphomatics WeightedAVG filter ', Filter_WeightedAVG)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Filter_GeometricMean', 'Filter_GeometricMean(boxW, boxH): Morphomatics GeometricMean filter ', Filter_GeometricMean)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('GeometricMean', 'GeometricMean(boxW, boxH): Morphomatics GeometricMean filter ', Filter_GeometricMean)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('GeoMean', 'GeoMean(boxW, boxH): Morphomatics GeometricMean filter ', Filter_GeometricMean)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Filter_Median', 'Filter_Median(boxW, boxH): Morphomatics Median filter ', Filter_Median)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Median', 'Median(boxW, boxH): Morphomatics Median filter ', Filter_Median)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Filter_Max', 'Filter_Max(boxW, boxH): Morphomatics max filter ', Filter_Max)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('&Max', '&Max(boxW, boxH): Morphomatics max filter ', Filter_Max)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Maximum', 'Maximum(boxW, boxH): Morphomatics max filter ', Filter_Max)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Filter_Min', 'Filter_Min(boxW, boxH): Morphomatics min filter ', Filter_Min)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('&Min', '&Min(boxW, boxH): Morphomatics min filter ', Filter_Min)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Minimum', 'Minimum(boxW, boxH): Morphomatics min filter ', Filter_Min)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Filter_MiddlePoint', 'Filter_MiddlePoint(boxW, boxH): Morphomatics MiddlePoint filter ', Filter_MiddlePoint)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('MiddlePoint', 'MiddlePoint(boxW, boxH): Morphomatics MiddlePoint filter ', Filter_MiddlePoint)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Middle', 'Middle(boxW, boxH): Morphomatics MiddlePoint filter ', Filter_MiddlePoint)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Filter_TruncatedAVG', 'Filter_TruncatedAVG(boxW, boxH, distance): Morphomatics TruncatedAVG filter ', Filter_TruncatedAVG)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('TruncatedAVG', 'TruncatedAVG(boxW, boxH, distance): Morphomatics TruncatedAVG filter ', Filter_TruncatedAVG)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Filter_Previtt', 'Filter_Previtt(AdditiveToOriginal): Morphomatics Previtt filter ', Filter_Previtt)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Previtt', 'Previtt(AdditiveToOriginal): Morphomatics Previtt filter ', Filter_Previtt)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Filter_Sobel', 'Filter_Sobel(AdditiveToOriginal): Morphomatics Sobel filter ', Filter_Sobel)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Sobel', 'Sobel(AdditiveToOriginal): Morphomatics Sobel filter ', Filter_Sobel)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Filter_Sharr', 'Filter_Sharr(AdditiveToOriginal): Morphomatics Sharr filter ', Filter_Sharr)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Sharr', 'Sharr(AdditiveToOriginal): Morphomatics Sharr filter ', Filter_Sharr)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Filter_Laplace', 'Filter_Laplace(AdditiveToOriginal): Morphomatics Laplace filter ', Filter_Laplace)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Laplace', 'Laplace(AdditiveToOriginal): Morphomatics Laplace filter ', Filter_Laplace)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Transform_Linear', 'Transform_Linear(K, B): Morphomatics Linear Transform ', Transform_Linear)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Linear', 'Linear(K, B): Morphomatics Linear Transform ', Transform_Linear)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Transform_Log', 'Transform_Log(C): Morphomatics log Transform ', Transform_Log)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Log', 'Log(C): Morphomatics log Transform ', Transform_Log)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Logarithms', 'Logarithms(C): Morphomatics log Transform ', Transform_Log)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Transform_Gamma', 'Transform_Gamma(C, GAMMA): Morphomatics GAMMA Transform ', Transform_Gamma)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Gamma', 'Gamma(C, GAMMA): Morphomatics GAMMA Transform ', Transform_Gamma)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Transform_HistogramEqualization', 'Transform_HistogramEqualization(): Morphomatics HistogramEqualization Transform ', Transform_HistogramEqualization)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('HistogramEqualization', 'HistogramEqualization(): Morphomatics HistogramEqualization Transform ', Transform_HistogramEqualization)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Hist', 'Hist(): Morphomatics HistogramEqualization Transform ', Transform_HistogramEqualization)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Transform_Contrast', 'Transform_Contrast(K): Morphomatics Contrast Transform ', Transform_Contrast)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Contrast', 'Contrast(K): Morphomatics Contrast Transform ', Transform_Contrast)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Transform_Gradient', 'Transform_Gradient(level): Morphomatics Gradient Transform ', Transform_Gradient)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Transform_Clamp', 'Transform_Clamp(min, max): Morphomatics Clamp Transform ', Transform_Clamp)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Transform_Add', 'Transform_Add(Value): Morphomatics Add operation ', Transform_Add)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Transform_Sub', 'Transform_Sub(Value): Morphomatics Sub operation ', Transform_Sub)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Transform_Mul', 'Transform_Mul(Value): Morphomatics Mul operation ', Transform_Mul)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Transform_Div', 'Transform_Div(Value): Morphomatics Div operation ', Transform_Div)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('&Add', '&Add(Value): Morphomatics Add operation ', Transform_Add)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('&Sub', '&Sub(Value): Morphomatics Sub operation ', Transform_Sub)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('&Mul', '&Mul(Value): Morphomatics Mul operation ', Transform_Mul)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('&Div', '&Div(Value): Morphomatics Div operation ', Transform_Div)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('&Clamp', '&Clamp(min, max): Morphomatics Clamp Transform ', Transform_Clamp)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('LFCombineAdd', 'LFCombineAdd(Value): Morphomatics Left to right combine add operation ', Transform_LFCombineAdd)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('LFCombineSub', 'LFCombineSub(Value): Morphomatics Left to right combine sub operation ', Transform_LFCombineSub)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('LFCombineMul', 'LFCombineMul(Value): Morphomatics Left to right combine mul operation ', Transform_LFCombineMul)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('LFCombineDiv', 'LFCombineDiv(Value): Morphomatics Left to right combine div operation ', Transform_LFCombineDiv)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('RFCombineAdd', 'RLFCombineAdd(Value): Morphomatics right to left combine add operation ', Transform_RFCombineAdd)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('RFCombineSub', 'RLFCombineSub(Value): Morphomatics right to left combine sub operation ', Transform_RFCombineSub)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('RFCombineMul', 'RLFCombineMul(Value): Morphomatics right to left combine mul operation ', Transform_RFCombineMul)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('RFCombineDiv', 'RLFCombineDev(Value): Morphomatics right to left combine div operation ', Transform_RFCombineDiv)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('MorphFromPolygon', 'MorphFromPolygon(InsideValue, OutsideValue, Polygon): Morphomatics mul polygon ', Transform_MorphFromPolygon)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('MorphPolygon', 'MorphPolygon(InsideValue, OutsideValue, Polygon): Morphomatics mul polygon ', Transform_MorphFromPolygon)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('MorphPoly', 'MorphPoly(InsideValue, OutsideValue, Polygon): Morphomatics mul polygon ', Transform_MorphFromPolygon)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Binarization', 'Binarization(Thresold): build output of Binarization ', Binarization)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Bin', 'Bin(Thresold): build output of Binarization ', Binarization)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Binarization_InRange', 'Binarization_InRange(Min, Max): build output of Binarization ', Binarization_InRange)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('BinRange', 'BinRange(Min, Max): build output of Binarization ', Binarization_InRange)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Binarization_Bernsen', 'Binarization_Bernsen(Range, Thresold): build output of Binarization ', Binarization_Bernsen)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('BinBernsen', 'BinBernsen(Range, Thresold): build output of Binarization ', Binarization_Bernsen)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Bernsen', 'Bernsen(Range, Thresold): build output of Binarization ', Binarization_Bernsen)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Binarization_FloydSteinbergDithering', 'Binarization_FloydSteinbergDithering(): build output of Binarization ', Binarization_FloydSteinbergDithering)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('BinFloydSteinbergDithering', 'BinFloydSteinbergDithering(): build output of Binarization ', Binarization_FloydSteinbergDithering)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('FloydSteinbergDithering', 'FloydSteinbergDithering(): build output of Binarization ', Binarization_FloydSteinbergDithering)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Binarization_OTSU', 'Binarization_OTSU(): build output of Binarization ', Binarization_OTSU)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('BinOTSU', 'BinOTSU(): build output of Binarization ', Binarization_OTSU)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('OTSU', 'OTSU(): build output of Binarization ', Binarization_OTSU)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('Invert', 'Invert(): build output of Morphomatics or Binarization ', MorphExp_Invert)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Inv', 'Inv(): build output of Morphomatics or Binarization ', MorphExp_Invert)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Dilatation', 'Dilatation(Convolution Kernel Size w,h): build output of Morphomatics or Binarization ', MorphExp_Dilatation)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Erosion', 'Erosion(Convolution Kernel Size w,h): build output of Morphomatics or Binarization ', MorphExp_Erosion)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Opening', 'Opening(Convolution Kernel Size w,h): build output of Morphomatics or Binarization ', MorphExp_Opening)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Closing', 'Closing(Convolution Kernel Size w,h): build output of Morphomatics or Binarization ', MorphExp_Closing)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('OpeningAndClosing', 'OpeningAndClosing(Convolution Kernel Size w,h): build output of Morphomatics or Binarization ', MorphExp_OpeningAndClosing)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('ClosingAndOpening', 'ClosingAndOpening(Convolution Kernel Size w,h): build output of Morphomatics or Binarization ', MorphExp_ClosingAndOpening)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Skeleton', 'Skeleton(): build Skeleton output of Binarization ', MorphExp_Skeleton)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('ViewHistogram', 'ViewHistogram(): build Histogram for viewer ', MorphExp_ViewHistogram)^.Category := 'Morphology';

  Exp.Reg_RT_OpM('IsOut', 'IsOut(): set output data from this step. ', MorphExp_SetOutput)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('SetOutput', 'SetOutput(): set output data from this step. ', MorphExp_SetOutput)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('Output', 'Output(): set output data from this step. ', MorphExp_SetOutput)^.Category := 'Morphology';

  { Modern library surface. These entries expose capabilities that were added to
    Z.MemoryRaster after this unit was written; the older entries above remain
    untouched so existing scripts keep working. }

  { Advanced segmentation uses the convolution overload of
    TMorphologySegmentation.BuildSegmentation: a convolution pass on the class
    map removes speckle before pools are linked, which the plain Seg() path
    cannot do. OpMask is a bit set of TBinaryzationOperation:
      bit0 dilatation, bit1 erosion, bit2 opening, bit3 closing,
      bit4 opening+closing, bit5 closing+opening. }
  Exp.Reg_RT_OpM('SegEx', 'SegEx(GradientLevel, ConvW, ConvH, MaxClassify, MinGranularity, OpMask): segmentation with convolution pre-pass', MorphExp_SegEx)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('SegConvolution', 'SegConvolution(GradientLevel, ConvW, ConvH, MaxClassify, MinGranularity, OpMask): see SegEx', MorphExp_SegEx)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('SegMerge', 'SegMerge(): merge overlapping segmentation pools', MorphExp_SegMerge)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('MergeSeg', 'MergeSeg(): merge overlapping segmentation pools', MorphExp_SegMerge)^.Category := 'Morphology';

  { Morphomatics to morphomatics arithmetic. The scalar variants (Transform_Add
    and friends) stay available; these use TMorphomatics.ADD_/SUB_/MUL_/DIV_
    which operate on a second raster-sized field. }
  Exp.Reg_RT_OpM('MorphAdd', 'MorphAdd(step): this Morphomatics + Morphomatics of step', MorphExp_MorphCombine)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('MorphSub', 'MorphSub(step): this Morphomatics - Morphomatics of step', MorphExp_MorphCombine)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('MorphMul', 'MorphMul(step): this Morphomatics * Morphomatics of step', MorphExp_MorphCombine)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('MorphDiv', 'MorphDiv(step): this Morphomatics / Morphomatics of step', MorphExp_MorphCombine)^.Category := 'Morphology';

  { Generic filter dispatcher driven by the TMorphFilter enum. }
  Exp.Reg_RT_OpM('Filter', 'Filter(TMorphFilter): quick 5x5 filter, e.g. Filter(mfMedian)', MorphExp_MorphFilter)^.Category := 'Morphology';
  Exp.Reg_RT_OpM('ProcessFilter', 'ProcessFilter(TMorphFilter): see Filter', MorphExp_MorphFilter)^.Category := 'Morphology';

  { CV toolset, category 'CV'. Names are prefixed with CV because the plain
    morphology names (Sobel, Median, Laplace) are already taken by the
    Morphomatics operators above and the two are not interchangeable:
    Morphomatics works on the morphology class map, CV works on pixels. }
  Exp.Reg_RT_OpM('CVBox', 'CVBox(kw, kh): box filter, kh defaults to kw', MorphExp_CVBox)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVMedian', 'CVMedian(k): median blur, k odd >= 3', MorphExp_CVMedian)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVGaussian', 'CVGaussian(k, sigma): separable gaussian blur', MorphExp_CVGaussian)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVSobel', 'CVSobel(dx, dy, k): sobel derivative, k = 1,3,5,7', MorphExp_CVSobel)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVLaplacian', 'CVLaplacian(k): absolute laplacian, k = 1 or 3', MorphExp_CVLaplacian)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVLaplace', 'CVLaplace(k): see CVLaplacian', MorphExp_CVLaplacian)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVCanny', 'CVCanny(low, high, aperture): canny edges as Binaryzation', MorphExp_CVCanny)^.Category := 'CV';
  Exp.Reg_RT_OpM('Canny', 'Canny(low, high, aperture): see CVCanny', MorphExp_CVCanny)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVThreshold', 'CVThreshold(t): fixed binary threshold as Binaryzation', MorphExp_CVThreshold)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVBin', 'CVBin(t): see CVThreshold', MorphExp_CVThreshold)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVOtsu', 'CVOtsu(): otsu binary threshold, level published as cv_otsu', MorphExp_CVOtsu)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVTriangle', 'CVTriangle(): triangle binary threshold, level published as cv_triangle', MorphExp_CVTriangle)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVAdaptive', 'CVAdaptive(block, delta, method): adaptive threshold, method = mean|gaussian', MorphExp_CVAdaptive)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVEqualize', 'CVEqualize(): histogram equalization', MorphExp_CVEqualize)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVHistEq', 'CVHistEq(): see CVEqualize', MorphExp_CVEqualize)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVClahe', 'CVClahe(clip, tiles): contrast limited adaptive equalization', MorphExp_CVClahe)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVResize', 'CVResize(w, h, method): method = nearest|linear|area|cubic', MorphExp_CVResize)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVPyrDown', 'CVPyrDown(): half size pyramid step', MorphExp_CVPyrDown)^.Category := 'CV';
  Exp.Reg_RT_OpM('PyrDown', 'PyrDown(): see CVPyrDown', MorphExp_CVPyrDown)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVPyrUp', 'CVPyrUp(): double size pyramid step', MorphExp_CVPyrUp)^.Category := 'CV';
  Exp.Reg_RT_OpM('PyrUp', 'PyrUp(): see CVPyrUp', MorphExp_CVPyrUp)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVDistance', 'CVDistance(type): distance transform normalized to 0..255, type = l1|l2|c', MorphExp_CVDistance)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVDist', 'CVDist(type): see CVDistance', MorphExp_CVDistance)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVHSV', 'CVHSV(): convert rgb raster to hsv raster', MorphExp_CVHSV)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVInRange', 'CVInRange(r0,g0,b0, r1,g1,b1): colour range mask as Binaryzation', MorphExp_CVInRange)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVMorph', 'CVMorph(op, shape, w, h, iter): morphologyEx with rect|cross|ellipse element', MorphExp_CVMorph)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVComponents', 'CVComponents(minArea, conn8, threshold): connected components as Segmentation', MorphExp_CVComponents)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVConn', 'CVConn(minArea, conn8, threshold): see CVComponents', MorphExp_CVComponents)^.Category := 'CV';
  Exp.Reg_RT_OpM('CVStats', 'CVStats(): mean/stddev/min/max published as cv_* constants, payload unchanged', MorphExp_CVStats)^.Category := 'CV';
end;

function TExp_API.FindStep(meRT: TMorphExpRunTime; token: U_String): TMorphExpStep;
var
  index: Integer;
begin
  Result := nil;
  if token.L = 0 then
      exit;
  index := meRT.MorphExp.FSteps.IndexOf(meRT.Step) - 1;
  while index >= 0 do
    begin
      if token.Same(meRT.MorphExp.FSteps[index].token) then
        begin
          Result := meRT.MorphExp.FSteps[index];
          break;
        end
      else
          dec(index);
    end;
end;

function TExp_API.MorphExp_Main(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  meRT.Step.InData := meRT.MorphExp.FInData;
  meRT.Step.OutData.Assign(meRT.MorphExp.FInData);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_Inherited(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  prev_Step: TMorphExpStep;
  token: U_String;
  index: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;

  index := meRT.MorphExp.FSteps.IndexOf(meRT.Step) - 1;
  if length(Param) = 1 then
    begin
      token := umlVarToStr(Param[0], False);
      // index 0 is a valid match: a pipeline may label its first step.
      while index >= 0 do
        begin
          if token.Same(meRT.MorphExp.FSteps[index].token) then
              break
          else
              dec(index);
        end;
    end;

  while index >= 0 do
    begin
      prev_Step := meRT.MorphExp.FSteps[index];
      if prev_Step.OutData.FoundData > 0 then
        begin
          meRT.Step.InData := prev_Step.OutData;
          Result := OP_RT_Data^.Name + '[ok]';
          exit;
        end
      else if prev_Step.InData.FoundData > 0 then
        begin
          meRT.Step.InData := prev_Step.InData;
          Result := OP_RT_Data^.Name + '[ok]';
          exit;
        end
      else
          dec(index);
    end;
  Result := OP_RT_Data^.Name + '[error: data is nil]';
end;

function TExp_API.MorphExp_Token(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  case length(Param) of
    1:
      begin
        meRT.Step.token := umlVarToStr(Param[0], False);
        Result := OP_RT_Data^.Name + PFormat('[label: %s]', [meRT.Step.token.Text]);
      end;
    else
      begin
        meRT.Step.token := '';
        Result := OP_RT_Data^.Name + PFormat('[Label is NULL]', []);
      end;
  end;
end;

function TExp_API.MorphExp_AssignInput(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  sigma_: TGeoFloat;
  SigmaGaussianKernelFactor_: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_Sigma(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  sigma_: TGeoFloat;
  SigmaGaussianKernelFactor_: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Raster = nil) and (meRT.Step.InData.Morphomatics = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be raster or Morphomatics input]';
      exit;
    end;
  meRT.Step.OutData.Assign(meRT.Step.InData);

  sigma_ := 3.0;
  SigmaGaussianKernelFactor_ := 3;
  case length(Param) of
    2:
      begin
        sigma_ := Param[0];
        SigmaGaussianKernelFactor_ := Param[1];
      end;
    1: sigma_ := Param[0];
  end;

  if meRT.Step.OutData.Raster <> nil then
      meRT.Step.OutData.Raster.SigmaGaussian(sigma_, SigmaGaussianKernelFactor_);
  if meRT.Step.OutData.Morphomatics <> nil then
      meRT.Step.OutData.Morphomatics.SigmaGaussian(sigma_, SigmaGaussianKernelFactor_);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_Gradient(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  level: Byte;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Raster = nil) and (meRT.Step.InData.Morphomatics = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be raster or Morphomatics input]';
      exit;
    end;

  meRT.Step.OutData.Assign(meRT.Step.InData);

  level := $FF;
  case length(Param) of
    1: level := Param[0];
  end;

  if meRT.Step.OutData.Raster <> nil then
      meRT.Step.OutData.Raster.Grayscale_Gradient(level);
  if meRT.Step.OutData.Morphomatics <> nil then
      meRT.Step.OutData.Morphomatics.Gradient(level);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_Scale(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  k: TGeoFloat;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Raster = nil) and (meRT.Step.InData.Morphomatics = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be raster or Morphomatics input]';
      exit;
    end;

  meRT.Step.OutData.Assign(meRT.Step.InData);

  k := 1.0;
  case length(Param) of
    1: k := Param[0];
  end;

  if meRT.Step.InData.Raster <> nil then
      meRT.Step.OutData.Raster.Scale(k)
  else if meRT.Step.InData.Morphomatics <> nil then
      meRT.Step.OutData.Morphomatics.Scale(k);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_FitSize(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  Width, Height: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Raster = nil) and (meRT.Step.InData.Morphomatics = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be raster or Morphomatics input]';
      exit;
    end;

  meRT.Step.OutData.Assign(meRT.Step.InData);

  Width := 512;
  Height := 512;
  case length(Param) of
    1:
      begin
        Width := Param[0];
        Height := Param[0];
      end;
    2:
      begin
        Width := Param[0];
        Height := Param[1];
      end;
  end;

  if meRT.Step.InData.Raster <> nil then
      meRT.Step.OutData.Raster.FitScale(Width, Height)
  else if meRT.Step.InData.Morphomatics <> nil then
      meRT.Step.OutData.Morphomatics.FitScale(Width, Height);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_BlendBlack(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Raster = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be raster input]';
      exit;
    end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Raster.BlendColor(RColor(0, 0, 0));

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_BlendWhite(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Raster = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be raster input]';
      exit;
    end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Raster.BlendColor(RColor($FF, $FF, $FF));

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_DrawToRaster(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  MorphPix_: TMorphologyPixel;
  drawToRasterToken: U_String;
  step_: TMorphExpStep;
  i: Integer;
  out_: TMorphData;
  viewer_: TMRaster;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  MorphPix_ := mpGrayscale;
  drawToRasterToken := '';
  { A string argument is a canvas label, a non string argument is the pixel
    channel: Draw('base') draws onto the canvas of step "base", while
    Draw(mpYIQ_Y) draws onto a fresh canvas. The old code always parsed the
    first argument as a label, so a channel-only call was impossible. }
  if length(Param) >= 1 then
    begin
      if VarIsStr(Param[0]) then
          drawToRasterToken := umlVarToStr(Param[0], False)
      else
          MorphPix_ := Param[0];
    end;
  if length(Param) >= 2 then
      MorphPix_ := Param[1];

  out_ := meRT.Step.OutData;

  { Draw onto the canvas of a previous step when a label was given, otherwise
    onto a fresh canvas matching the input size. A named step without a raster
    payload is reported instead of dereferenced (the old code crashed here). }
  if drawToRasterToken.L > 0 then
    begin
      step_ := FindStep(meRT, drawToRasterToken);
      if (step_ = nil) or (step_.OutData.Raster = nil) then
        begin
          Result := OP_RT_Data^.Name + PFormat('[error: "%s" must be raster input]', [drawToRasterToken.Text]);
          exit;
        end;
      out_.Assign(step_.OutData);
    end
  else
    begin
      out_.Clear;
      out_.Raster := NewRaster();
      if meRT.Step.InData.Raster <> nil then
          out_.Raster.SetSize(meRT.Step.InData.Raster.Width, meRT.Step.InData.Raster.Height, RColor(0, 0, 0, 0));
    end;

  if meRT.Step.InData.Raster <> nil then
      out_.Raster.Draw(meRT.Step.InData.Raster)
  else if meRT.Step.InData.Morphomatics <> nil then
    begin
      out_.Raster.DrawMorphomatics(MorphPix_, meRT.Step.InData.Morphomatics);
      for i := 2 to length(Param) - 1 do
          out_.Raster.DrawMorphomatics(Param[i], meRT.Step.InData.Morphomatics);
    end
  else if meRT.Step.InData.Binaryzation <> nil then
    begin
      out_.Raster.DrawBinaryzation(MorphPix_, meRT.Step.InData.Binaryzation);
      for i := 2 to length(Param) - 1 do
          out_.Raster.DrawBinaryzation(Param[i], meRT.Step.InData.Binaryzation);
    end
  else if meRT.Step.InData.Segmentation <> nil then
    begin
      { Segmentation has no per channel draw path; blend its viewer raster so a
        pre-selected canvas keeps its previous content. }
      viewer_ := meRT.Step.InData.Segmentation.BuildViewer();
      try
        out_.Raster.Draw(viewer_);
      finally
        DisposeObject(viewer_);
      end;
    end
  else
    begin
      Result := OP_RT_Data^.Name + '[error: unsupported input type]';
      exit;
    end;

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_LFBlendRaster(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  i: Integer;
  n: U_String;
  step_: TMorphExpStep;
  w, h: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  w := 0;
  h := 0;

  { An empty parameter list used to build a 0x0 canvas; report it instead. }
  if length(Param) = 0 then
    begin
      Result := OP_RT_Data^.Name + '[error: at least one raster label is required]';
      exit;
    end;

  // check
  for i := Low(Param) to High(Param) do
    begin
      n := umlVarToStr(Param[i], False);
      step_ := FindStep(meRT, n);
      if (step_ <> nil) and (step_.OutData.FoundData > 0) and (step_.OutData.Raster <> nil) then
        begin
          w := umlMax(w, step_.OutData.Raster.Width);
          h := umlMax(h, step_.OutData.Raster.Height);
        end
      else
        begin
          Result := OP_RT_Data^.Name + PFormat('[error: "%s" must be raster input]', [n.Text]);
          exit;
        end;
    end;

  meRT.Step.OutData.Clear;
  meRT.Step.OutData.Raster := NewRaster();
  meRT.Step.OutData.Raster.SetSize(w, h, RColor(0, 0, 0, 0));

  // blend
  for i := Low(Param) to High(Param) do
      FindStep(meRT, umlVarToStr(Param[i], False)).OutData.Raster.DrawTo(meRT.Step.OutData.Raster);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_RFBlendRaster(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  i: Integer;
  n: U_String;
  step_: TMorphExpStep;
  w, h: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  w := 0;
  h := 0;

  // check
  for i := High(Param) downto Low(Param) do
    begin
      n := umlVarToStr(Param[i], False);
      step_ := FindStep(meRT, n);
      if (step_ <> nil) and (step_.OutData.FoundData > 0) and (step_.OutData.Raster <> nil) then
        begin
          w := umlMax(w, step_.OutData.Raster.Width);
          h := umlMax(h, step_.OutData.Raster.Height);
        end
      else
        begin
          Result := OP_RT_Data^.Name + PFormat('[error: "%s" must be raster input]', [n.Text]);
          exit;
        end;
    end;

  meRT.Step.OutData.Clear;
  meRT.Step.OutData.Raster := NewRaster();
  meRT.Step.OutData.Raster.SetSize(w, h, RColor(0, 0, 0, 0));

  // blend
  for i := High(Param) downto Low(Param) do
      FindStep(meRT, umlVarToStr(Param[i], False)).OutData.Raster.DrawTo(meRT.Step.OutData.Raster);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_FlipHorz(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  Ang: TGeoFloat;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Raster = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be raster input]';
      exit;
    end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Raster.FlipHorz();
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_FlipVert(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  Ang: TGeoFloat;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Raster = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be raster input]';
      exit;
    end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Raster.FlipVert();
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_Rotate(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  Ang: TGeoFloat;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Raster = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be raster input]';
      exit;
    end;

  meRT.Step.OutData.Assign(meRT.Step.InData);

  Ang := 0;
  case length(Param) of
    1: Ang := Param[0];
  end;

  case Round(Ang) of
    90: meRT.Step.OutData.Raster.Rotate90();
    -90, 270: meRT.Step.OutData.Raster.Rotate270();
    // 180 degrees used to call Rotate270, which mirrored the image twice instead
    // of once and produced a 90 degree result.
    180, -180: meRT.Step.OutData.Raster.Rotate180();
    else meRT.Step.OutData.Raster.Rotate(Ang, 0, RColor(0, 0, 0, 0));
  end;
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_HoughRotate(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  s: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Raster = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be raster input]';
      exit;
    end;

  s := 0;
  case length(Param) of
    1: s := Param[0];
  end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  case s of
    1: meRT.Step.OutData.Raster.CalibrateRotate_LineDistance(RColor(0, 0, 0, 0));
    2: meRT.Step.OutData.Raster.CalibrateRotate_LineMatched(RColor(0, 0, 0, 0));
    else meRT.Step.OutData.Raster.CalibrateRotate_AVG(RColor(0, 0, 0, 0));
  end;

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_Raster(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  Result := OP_RT_Data^.Name + '[ok]';
  if (meRT.Step.InData.Raster <> nil) then
      meRT.Step.OutData.Assign(meRT.Step.InData)
  else if (meRT.Step.InData.Morphomatics <> nil) then
    begin
      if length(Param) > 0 then
          meRT.Step.OutData.Raster := meRT.Step.InData.Morphomatics.BuildViewer(Param[0])
      else
          meRT.Step.OutData.Raster := meRT.Step.InData.Morphomatics.BuildViewer()
    end
  else if (meRT.Step.InData.Binaryzation <> nil) then
    begin
      if length(Param) > 0 then
          meRT.Step.OutData.Raster := meRT.Step.InData.Binaryzation.BuildViewer(Param[0])
      else
          meRT.Step.OutData.Raster := meRT.Step.InData.Binaryzation.BuildViewer();
    end
  else if (meRT.Step.InData.Segmentation <> nil) then
    begin
      meRT.Step.OutData.Raster := meRT.Step.InData.Segmentation.BuildViewer();
    end
  else
      Result := OP_RT_Data^.Name + '[error: data is nil]';
end;

function TExp_API.MorphExp_CombineMorphToRaster(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  i: Integer;
  n: U_String;
  mp: TMorphPixel;
  step_: TMorphExpStep;
  w, h: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  w := 0;
  h := 0;
  i := 0;

  // check
  while i < length(Param) do
    begin
      n := umlVarToStr(Param[i], False);
      inc(i);
      if i < length(Param) then
        begin
          n := umlVarToStr(Param[i], False);
          step_ := FindStep(meRT, n);
          if (step_ <> nil) and (step_.OutData.FoundData > 0) and (step_.OutData.Morphomatics <> nil) then
            begin
              w := umlMax(w, step_.OutData.Morphomatics.Width);
              h := umlMax(h, step_.OutData.Morphomatics.Height);
            end
          else
            begin
              Result := OP_RT_Data^.Name + PFormat('[error: "%s" must be Morphomatics input]', [n.Text]);
              exit;
            end;
          inc(i);
        end
      else
        begin
          Result := OP_RT_Data^.Name + PFormat('[error: "%s" must be TMorphPixel,Morphomatics input]', [n.Text]);
          exit;
        end;
    end;

  meRT.Step.OutData.Clear;
  meRT.Step.OutData.Raster := NewRaster();
  meRT.Step.OutData.Raster.SetSize(w, h, RColor(0, 0, 0, $FF));

  // combine
  i := 0;
  while i < length(Param) do
    begin
      mp := Param[i];
      inc(i);
      n := umlVarToStr(Param[i], False);
      step_ := FindStep(meRT, n);
      inc(i);
      meRT.Step.OutData.Raster.DrawMorphomatics(mp, step_.OutData.Morphomatics);
    end;

  Result := OP_RT_Data^.Name + '[ok]';
end;

procedure TExp_API.DoGetPixelSegClassify(X, Y: Integer; Color: TRColor; var Classify: TMorphologyClassify);
begin
  if SegGradientLevel = 0 then
      Classify := Color
  else
      Classify := RColorGradient(Color, SegGradientLevel);
end;

procedure TExp_API.DoGetMorphomaticsSegClassify(X, Y: Integer; Morph: TMorphomaticsValue; var Classify: TMorphologyClassify);
begin
  if SegGradientLevel = 0 then
      Classify := Round(Morph * $FF)
  else
      Classify := Trunc(Trunc(Trunc(umlClamp(Morph, 0.0, 1.0) * $FF) / ($FF / 16)) * ($FF / 16));
end;

function TExp_API.MorphExp_BuildSegmentation(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  SegGradientLevel := 3;
  case length(Param) of
    1: SegGradientLevel := Param[0];
  end;

  if meRT.Step.InData.Raster <> nil then
    begin
      meRT.Step.OutData.Segmentation := TMorphologySegmentation.Create;
      meRT.Step.OutData.Segmentation.OnGetPixelSegClassify := DoGetPixelSegClassify;
      meRT.Step.OutData.Segmentation.BuildSegmentation(meRT.Step.InData.Raster);
      meRT.Step.OutData.Segmentation.RemoveNoise(100);
      Result := OP_RT_Data^.Name + '[ok]';
    end
  else if meRT.Step.InData.Morphomatics <> nil then
    begin
      meRT.Step.OutData.Segmentation := TMorphologySegmentation.Create;
      meRT.Step.OutData.Segmentation.OnGetMorphomaticsSegClassify := DoGetMorphomaticsSegClassify;
      meRT.Step.OutData.Segmentation.BuildSegmentation(meRT.Step.InData.Morphomatics);
      meRT.Step.OutData.Segmentation.RemoveNoise(100);
      Result := OP_RT_Data^.Name + '[ok]';
    end
  else if meRT.Step.InData.Binaryzation <> nil then
    begin
      meRT.Step.OutData.Segmentation := TMorphologySegmentation.Create;
      meRT.Step.OutData.Segmentation.BuildSegmentation(meRT.Step.InData.Binaryzation);
      meRT.Step.OutData.Segmentation.RemoveNoise(100);
      Result := OP_RT_Data^.Name + '[ok]';
    end
  else
      Result := OP_RT_Data^.Name + '[error: must be raster or Morphology or Binaryzation input]';
end;

function TExp_API.MorphExp_BinarizationMaxSeg(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Segmentation <> nil) and (meRT.Step.InData.Segmentation.Count > 0) then
    begin
      meRT.Step.OutData.Binaryzation := meRT.Step.InData.Segmentation[0].BuildBinaryzation;
      Result := OP_RT_Data^.Name + '[ok]';
    end
  else
      Result := OP_RT_Data^.Name + '[error: must be Segmentation input]';
end;

function TExp_API.MorphExp_ProjectionMaxSeg(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  SourceRasterToken: U_String;
  step_: TMorphExpStep;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Segmentation = nil) or (meRT.Step.InData.Segmentation.Count <= 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Segmentation input]';
      exit;
    end;

  SourceRasterToken := '';
  case length(Param) of
    1: SourceRasterToken := umlVarToStr(Param[0], False);
  end;

  step_ := FindStep(meRT, SourceRasterToken);
  if (step_ = nil) or (step_.OutData.Raster = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: projection source]';
      exit;
    end;

  meRT.Step.OutData.Raster := meRT.Step.InData.Segmentation[0].Projection(step_.OutData.Raster);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_ProjectionMaxSegAsClip(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  SourceRasterToken: U_String;
  step_: TMorphExpStep;
  r: TRectV2;
  tmp: TMRaster;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Segmentation = nil) or (meRT.Step.InData.Segmentation.Count <= 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Segmentation input]';
      exit;
    end;

  SourceRasterToken := '';
  case length(Param) of
    1: SourceRasterToken := umlVarToStr(Param[0], False);
  end;

  step_ := FindStep(meRT, SourceRasterToken);
  if (step_ = nil) or (step_.OutData.Raster = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: projection source]';
      exit;
    end;

  r := meRT.Step.InData.Segmentation[0].BoundsRectV2;
  tmp := meRT.Step.InData.Segmentation[0].Projection(step_.OutData.Raster);
  meRT.Step.OutData.Raster := tmp.BuildAreaCopyAs(r);
  DisposeObject(tmp);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_RemoveSegNoise(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  PixelNoiseThreshold: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Segmentation = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Segmentation input]';
      exit;
    end;

  PixelNoiseThreshold := 100;
  case length(Param) of
    1: PixelNoiseThreshold := Param[0];
  end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Segmentation.RemoveNoise(PixelNoiseThreshold);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_BinarizationSeg(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Segmentation <> nil) then
    begin
      meRT.Step.OutData.Binaryzation := meRT.Step.InData.Segmentation.BuildBinaryzation;
      Result := OP_RT_Data^.Name + '[ok]';
    end
  else
      Result := OP_RT_Data^.Name + '[error: must be Segmentation input]';
end;

function TExp_API.MorphExp_ProjectionSeg(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  SourceRasterToken: U_String;
  step_: TMorphExpStep;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Segmentation = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Segmentation input]';
      exit;
    end;

  SourceRasterToken := '';
  case length(Param) of
    1: SourceRasterToken := umlVarToStr(Param[0], False);
  end;

  step_ := FindStep(meRT, SourceRasterToken);
  if (step_ = nil) or (step_.OutData.Raster = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: projection source]';
      exit;
    end;

  meRT.Step.OutData.Raster := meRT.Step.InData.Segmentation.Projection(step_.OutData.Raster);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_BuildMorphomatics(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  MorphPix_: TMorphologyPixel;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Raster <> nil then
    begin
      MorphPix_ := TMorphologyPixel.mpGrayscale;
      case length(Param) of
        1: MorphPix_ := Param[0];
      end;

      meRT.Step.OutData.Morphomatics := meRT.Step.InData.Raster.BuildMorphomatics(MorphPix_);
      Result := OP_RT_Data^.Name + '[ok]';
    end
  else if meRT.Step.InData.Binaryzation <> nil then
    begin
      meRT.Step.OutData.Morphomatics := meRT.Step.InData.Binaryzation.BuildMorphomatics();
      Result := OP_RT_Data^.Name + '[ok]';
    end
  else
      Result := OP_RT_Data^.Name + '[error: must be raster input]';
end;

function TExp_API.MorphExp_BuildApproximateMorphomatics(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  v: Byte;
  Color: TRColorEntry;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Raster <> nil then
    begin
      Color.BGRA := RColor(0, 0, 0);
      if length(Param) = 3 then
        begin
          Color.r := ifv_(Param[0] > 1.0, Param[0], Param[0] * $FF);
          Color.G := ifv_(Param[1] > 1.0, Param[1], Param[1] * $FF);
          Color.B := ifv_(Param[2] > 1.0, Param[2], Param[2] * $FF);
        end;

      meRT.Step.OutData.Morphomatics := meRT.Step.InData.Raster.BuildApproximateMorphomatics(Color.BGRA);
      Result := OP_RT_Data^.Name + '[ok]';
    end
  else if meRT.Step.InData.Binaryzation <> nil then
    begin
      meRT.Step.OutData.Morphomatics := meRT.Step.InData.Binaryzation.BuildMorphomatics();
      Result := OP_RT_Data^.Name + '[ok]';
    end
  else
      Result := OP_RT_Data^.Name + '[error: must be raster input]';
end;

function TExp_API.Filter_AVG(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  BoxW, BoxH: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  BoxW := 5;
  BoxH := 5;
  case length(Param) of
    1:
      begin
        BoxW := Param[0];
        BoxH := Param[0];
      end;
    2:
      begin
        BoxW := Param[0];
        BoxH := Param[1];
      end;
  end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.Average(BoxW, BoxH);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Filter_WeightedAVG(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  BoxW, BoxH: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  BoxW := 5;
  BoxH := 5;
  case length(Param) of
    1:
      begin
        BoxW := Param[0];
        BoxH := Param[0];
      end;
    2:
      begin
        BoxW := Param[0];
        BoxH := Param[1];
      end;
  end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.WeightedAVG(BoxW, BoxH);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Filter_GeometricMean(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  BoxW, BoxH: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  BoxW := 5;
  BoxH := 5;
  case length(Param) of
    1:
      begin
        BoxW := Param[0];
        BoxH := Param[0];
      end;
    2:
      begin
        BoxW := Param[0];
        BoxH := Param[1];
      end;
  end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.GeometricMean(BoxW, BoxH);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Filter_Median(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  BoxW, BoxH: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  BoxW := 5;
  BoxH := 5;
  case length(Param) of
    1:
      begin
        BoxW := Param[0];
        BoxH := Param[0];
      end;
    2:
      begin
        BoxW := Param[0];
        BoxH := Param[1];
      end;
  end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.Median(BoxW, BoxH);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Filter_Max(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  BoxW, BoxH: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  BoxW := 5;
  BoxH := 5;
  case length(Param) of
    1:
      begin
        BoxW := Param[0];
        BoxH := Param[0];
      end;
    2:
      begin
        BoxW := Param[0];
        BoxH := Param[1];
      end;
  end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.Maximum(BoxW, BoxH);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Filter_Min(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  BoxW, BoxH: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  BoxW := 5;
  BoxH := 5;
  case length(Param) of
    1:
      begin
        BoxW := Param[0];
        BoxH := Param[0];
      end;
    2:
      begin
        BoxW := Param[0];
        BoxH := Param[1];
      end;
  end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.Minimum(BoxW, BoxH);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Filter_MiddlePoint(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  BoxW, BoxH: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  BoxW := 5;
  BoxH := 5;
  case length(Param) of
    1:
      begin
        BoxW := Param[0];
        BoxH := Param[0];
      end;
    2:
      begin
        BoxW := Param[0];
        BoxH := Param[1];
      end;
  end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.MiddlePoint(BoxW, BoxH);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Filter_TruncatedAVG(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  BoxW, BoxH, d: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  BoxW := 5;
  BoxH := 5;
  d := 2;
  case length(Param) of
    1:
      begin
        BoxW := Param[0];
        BoxH := Param[0];
        d := BoxW div 2;
      end;
    2:
      begin
        BoxW := Param[0];
        BoxH := Param[1];
        d := BoxW div 2;
      end;
    3:
      begin
        BoxW := Param[0];
        BoxH := Param[1];
        d := Param[2];
      end;
  end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.TruncatedAVG(BoxW, BoxH, 3);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Filter_Previtt(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  AdditiveToOriginal: Boolean;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  AdditiveToOriginal := False;
  case length(Param) of
    1: AdditiveToOriginal := Param[0];
  end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.Previtt(AdditiveToOriginal);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Filter_Sobel(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  AdditiveToOriginal: Boolean;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  AdditiveToOriginal := False;
  case length(Param) of
    1: AdditiveToOriginal := Param[0];
  end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.Sobel(AdditiveToOriginal);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Filter_Sharr(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  AdditiveToOriginal: Boolean;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  AdditiveToOriginal := False;
  case length(Param) of
    1: AdditiveToOriginal := Param[0];
  end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.Sharr(AdditiveToOriginal);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Filter_Laplace(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  AdditiveToOriginal: Boolean;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  AdditiveToOriginal := False;
  case length(Param) of
    1: AdditiveToOriginal := Param[0];
  end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.Laplace(AdditiveToOriginal);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Transform_Linear(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  k, B: TMorphomaticsValue;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  k := 0.9;
  B := 0.1;
  case length(Param) of
    1:
      begin
        k := Param[0];
      end;
    2:
      begin
        k := Param[0];
        B := Param[1];
      end;
  end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.Linear(k, B);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Transform_Log(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  c: TMorphomaticsValue;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  c := 1.0;
  case length(Param) of
    1:
      begin
        c := Param[0];
      end;
  end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.Logarithms(c);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Transform_Gamma(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  c, GAMMA: TMorphomaticsValue;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  c := 0.5;
  GAMMA := 1.0;
  case length(Param) of
    1:
      begin
        c := Param[0];
      end;
    2:
      begin
        c := Param[0];
        GAMMA := Param[1];
      end;
  end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.GAMMA(c, GAMMA);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Transform_HistogramEqualization(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.HistogramEqualization();
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Transform_Contrast(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  k: TMorphomaticsValue;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  k := 1.0;
  case length(Param) of
    1:
      begin
        k := Param[0];
      end;
  end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.Contrast(k);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Transform_Gradient(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  level: Byte;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  level := 16;
  case length(Param) of
    1:
      begin
        level := Param[0];
      end;
  end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.Gradient(level);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Transform_Clamp(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  MinV, MaxV: TMorphomaticsValue;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  MinV := 0.0;
  MaxV := 1.0;
  case length(Param) of
    1:
      begin
        MinV := Param[0];
      end;
    2:
      begin
        MinV := Param[0];
        MaxV := Param[1];
      end;
  end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.Clamp(MinV, MaxV);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Transform_Add(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  v: TMorphomaticsValue;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  v := 0.0;
  if length(Param) > 0 then
      v := Param[0];

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.Add_(v);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Transform_Sub(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  v: TMorphomaticsValue;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  v := 0.0;
  if length(Param) > 0 then
      v := Param[0];

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.Sub_(v);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Transform_Mul(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  v: TMorphomaticsValue;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  v := 0.0;
  if length(Param) > 0 then
      v := Param[0];

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.Mul_(v);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Transform_Div(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  v: TMorphomaticsValue;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  v := 0.0;
  if length(Param) > 0 then
      v := Param[0];

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.Div_(v);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Transform_LFCombineAdd(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  i: Integer;
  n: U_String;
  step_: TMorphExpStep;
  w, h: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  w := 0;
  h := 0;

  // check
  for i := Low(Param) to High(Param) do
    begin
      n := umlVarToStr(Param[i], False);
      step_ := FindStep(meRT, n);
      if (step_ <> nil) and (step_.OutData.FoundData > 0) and (step_.OutData.Morphomatics <> nil) then
        begin
          w := umlMax(w, step_.OutData.Morphomatics.Width);
          h := umlMax(h, step_.OutData.Morphomatics.Height);
        end
      else
        begin
          Result := OP_RT_Data^.Name + PFormat('[error: "%s" must be Morphomatics input]', [n.Text]);
          exit;
        end;
    end;

  meRT.Step.OutData.Clear;
  meRT.Step.OutData.Morphomatics := TMorphomatics.Create;
  meRT.Step.OutData.Morphomatics.SetSize(w, h, 0);
  meRT.Step.OutData.Morphomatics.Add_(FindStep(meRT, umlVarToStr(Param[Low(Param)], False)).OutData.Morphomatics);

  // fill
  for i := Low(Param) + 1 to High(Param) do
      meRT.Step.OutData.Morphomatics.Add_(FindStep(meRT, umlVarToStr(Param[i], False)).OutData.Morphomatics);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Transform_LFCombineSub(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  i: Integer;
  n: U_String;
  step_: TMorphExpStep;
  w, h: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  w := 0;
  h := 0;

  // check
  for i := Low(Param) to High(Param) do
    begin
      n := umlVarToStr(Param[i], False);
      step_ := FindStep(meRT, n);
      if (step_ <> nil) and (step_.OutData.FoundData > 0) and (step_.OutData.Morphomatics <> nil) then
        begin
          w := umlMax(w, step_.OutData.Morphomatics.Width);
          h := umlMax(h, step_.OutData.Morphomatics.Height);
        end
      else
        begin
          Result := OP_RT_Data^.Name + PFormat('[error: "%s" must be Morphomatics input]', [n.Text]);
          exit;
        end;
    end;

  meRT.Step.OutData.Clear;
  meRT.Step.OutData.Morphomatics := TMorphomatics.Create;
  meRT.Step.OutData.Morphomatics.SetSize(w, h, 0);
  meRT.Step.OutData.Morphomatics.Add_(FindStep(meRT, umlVarToStr(Param[Low(Param)], False)).OutData.Morphomatics);

  // fill
  for i := Low(Param) + 1 to High(Param) do
      meRT.Step.OutData.Morphomatics.Sub_(FindStep(meRT, umlVarToStr(Param[i], False)).OutData.Morphomatics);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Transform_LFCombineMul(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  i: Integer;
  n: U_String;
  step_: TMorphExpStep;
  w, h: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  w := 0;
  h := 0;

  // check
  for i := Low(Param) to High(Param) do
    begin
      n := umlVarToStr(Param[i], False);
      step_ := FindStep(meRT, n);
      if (step_ <> nil) and (step_.OutData.FoundData > 0) and (step_.OutData.Morphomatics <> nil) then
        begin
          w := umlMax(w, step_.OutData.Morphomatics.Width);
          h := umlMax(h, step_.OutData.Morphomatics.Height);
        end
      else
        begin
          Result := OP_RT_Data^.Name + PFormat('[error: "%s" must be Morphomatics input]', [n.Text]);
          exit;
        end;
    end;

  meRT.Step.OutData.Clear;
  meRT.Step.OutData.Morphomatics := TMorphomatics.Create;
  meRT.Step.OutData.Morphomatics.SetSize(w, h, 0);
  meRT.Step.OutData.Morphomatics.Add_(FindStep(meRT, umlVarToStr(Param[Low(Param)], False)).OutData.Morphomatics);

  // fill
  for i := Low(Param) + 1 to High(Param) do
      meRT.Step.OutData.Morphomatics.Mul_(FindStep(meRT, umlVarToStr(Param[i], False)).OutData.Morphomatics);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Transform_LFCombineDiv(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  i: Integer;
  n: U_String;
  step_: TMorphExpStep;
  w, h: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  w := 0;
  h := 0;

  // check
  for i := Low(Param) to High(Param) do
    begin
      n := umlVarToStr(Param[i], False);
      step_ := FindStep(meRT, n);
      if (step_ <> nil) and (step_.OutData.FoundData > 0) and (step_.OutData.Morphomatics <> nil) then
        begin
          w := umlMax(w, step_.OutData.Morphomatics.Width);
          h := umlMax(h, step_.OutData.Morphomatics.Height);
        end
      else
        begin
          Result := OP_RT_Data^.Name + PFormat('[error: "%s" must be Morphomatics input]', [n.Text]);
          exit;
        end;
    end;

  meRT.Step.OutData.Clear;
  meRT.Step.OutData.Morphomatics := TMorphomatics.Create;
  meRT.Step.OutData.Morphomatics.SetSize(w, h, 0);
  meRT.Step.OutData.Morphomatics.Add_(FindStep(meRT, umlVarToStr(Param[Low(Param)], False)).OutData.Morphomatics);

  // fill
  for i := Low(Param) + 1 to High(Param) do
      meRT.Step.OutData.Morphomatics.Div_(FindStep(meRT, umlVarToStr(Param[i], False)).OutData.Morphomatics);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Transform_RFCombineAdd(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  i: Integer;
  n: U_String;
  step_: TMorphExpStep;
  w, h: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  w := 0;
  h := 0;

  // check
  for i := High(Param) downto Low(Param) do
    begin
      n := umlVarToStr(Param[i], False);
      step_ := FindStep(meRT, n);
      if (step_ <> nil) and (step_.OutData.FoundData > 0) and (step_.OutData.Morphomatics <> nil) then
        begin
          w := umlMax(w, step_.OutData.Morphomatics.Width);
          h := umlMax(h, step_.OutData.Morphomatics.Height);
        end
      else
        begin
          Result := OP_RT_Data^.Name + PFormat('[error: "%s" must be Morphomatics input]', [n.Text]);
          exit;
        end;
    end;

  meRT.Step.OutData.Clear;
  meRT.Step.OutData.Morphomatics := TMorphomatics.Create;
  meRT.Step.OutData.Morphomatics.SetSize(w, h, 0);
  meRT.Step.OutData.Morphomatics.Add_(FindStep(meRT, umlVarToStr(Param[High(Param)], False)).OutData.Morphomatics);

  // fill
  for i := High(Param) - 1 downto Low(Param) do
      meRT.Step.OutData.Morphomatics.Add_(FindStep(meRT, umlVarToStr(Param[i], False)).OutData.Morphomatics);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Transform_RFCombineSub(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  i: Integer;
  n: U_String;
  step_: TMorphExpStep;
  w, h: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  w := 0;
  h := 0;

  // check
  for i := High(Param) downto Low(Param) do
    begin
      n := umlVarToStr(Param[i], False);
      step_ := FindStep(meRT, n);
      if (step_ <> nil) and (step_.OutData.FoundData > 0) and (step_.OutData.Morphomatics <> nil) then
        begin
          w := umlMax(w, step_.OutData.Morphomatics.Width);
          h := umlMax(h, step_.OutData.Morphomatics.Height);
        end
      else
        begin
          Result := OP_RT_Data^.Name + PFormat('[error: "%s" must be Morphomatics input]', [n.Text]);
          exit;
        end;
    end;

  meRT.Step.OutData.Clear;
  meRT.Step.OutData.Morphomatics := TMorphomatics.Create;
  meRT.Step.OutData.Morphomatics.SetSize(w, h, 0);
  meRT.Step.OutData.Morphomatics.Add_(FindStep(meRT, umlVarToStr(Param[High(Param)], False)).OutData.Morphomatics);

  // fill
  for i := High(Param) - 1 downto Low(Param) do
      meRT.Step.OutData.Morphomatics.Sub_(FindStep(meRT, umlVarToStr(Param[i], False)).OutData.Morphomatics);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Transform_RFCombineMul(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  i: Integer;
  n: U_String;
  step_: TMorphExpStep;
  w, h: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  w := 0;
  h := 0;

  // check
  for i := High(Param) downto Low(Param) do
    begin
      n := umlVarToStr(Param[i], False);
      step_ := FindStep(meRT, n);
      if (step_ <> nil) and (step_.OutData.FoundData > 0) and (step_.OutData.Morphomatics <> nil) then
        begin
          w := umlMax(w, step_.OutData.Morphomatics.Width);
          h := umlMax(h, step_.OutData.Morphomatics.Height);
        end
      else
        begin
          Result := OP_RT_Data^.Name + PFormat('[error: "%s" must be Morphomatics input]', [n.Text]);
          exit;
        end;
    end;

  meRT.Step.OutData.Clear;
  meRT.Step.OutData.Morphomatics := TMorphomatics.Create;
  meRT.Step.OutData.Morphomatics.SetSize(w, h, 0);
  meRT.Step.OutData.Morphomatics.Add_(FindStep(meRT, umlVarToStr(Param[High(Param)], False)).OutData.Morphomatics);

  // fill
  for i := High(Param) - 1 downto Low(Param) do
      meRT.Step.OutData.Morphomatics.Mul_(FindStep(meRT, umlVarToStr(Param[i], False)).OutData.Morphomatics);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Transform_RFCombineDiv(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  i: Integer;
  n: U_String;
  step_: TMorphExpStep;
  w, h: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  w := 0;
  h := 0;

  // check
  for i := High(Param) downto Low(Param) do
    begin
      n := umlVarToStr(Param[i], False);
      step_ := FindStep(meRT, n);
      if (step_ <> nil) and (step_.OutData.FoundData > 0) and (step_.OutData.Morphomatics <> nil) then
        begin
          w := umlMax(w, step_.OutData.Morphomatics.Width);
          h := umlMax(h, step_.OutData.Morphomatics.Height);
        end
      else
        begin
          Result := OP_RT_Data^.Name + PFormat('[error: "%s" must be Morphomatics input]', [n.Text]);
          exit;
        end;
    end;

  meRT.Step.OutData.Clear;
  meRT.Step.OutData.Morphomatics := TMorphomatics.Create;
  meRT.Step.OutData.Morphomatics.SetSize(w, h, 0);
  meRT.Step.OutData.Morphomatics.Add_(FindStep(meRT, umlVarToStr(Param[High(Param)], False)).OutData.Morphomatics);

  // fill
  for i := High(Param) - 1 downto Low(Param) do
      meRT.Step.OutData.Morphomatics.Div_(FindStep(meRT, umlVarToStr(Param[i], False)).OutData.Morphomatics);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Transform_MorphFromPolygon(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  InsideValue, OutsideValue: TMorphomaticsValue;
  buff: TArrayVec2;
  poly: T2DPolygon;
  Morph: TMorphMath;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;
  if meRT.Step.InData.Morphomatics = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  if length(Param) <> 3 then
    begin
      Result := OP_RT_Data^.Name + '[error: parameter illegal]';
      exit;
    end;

  InsideValue := Param[0];
  OutsideValue := Param[1];
  buff := StrToArrayVec2(Param[2]);
  poly := T2DPolygon.Create;
  poly.GiveListDataFromBuff(buff);
  SetLength(buff, 0);
  Morph := TMorphMath.Create;
  Morph.SetSize(meRT.Step.InData.Morphomatics.Width, meRT.Step.InData.Morphomatics.Height);
  Morph.FillValueFromPolygon(poly, InsideValue, OutsideValue);
  DisposeObject(poly);
  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.Mul_(Morph);
  DisposeObject(Morph);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Binarization(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  Thresold: TMorphomaticsValue;
  Morph: TMorphMath;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Raster = nil) and (meRT.Step.InData.Morphomatics = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be raster or Morphomatics input]';
      exit;
    end;

  Thresold := 0.5;
  case length(Param) of
    1: Thresold := Param[0];
  end;

  if meRT.Step.InData.Morphomatics <> nil then
    begin
      meRT.Step.OutData.Binaryzation := meRT.Step.InData.Morphomatics.Binarization(Thresold);
    end;
  if meRT.Step.InData.Raster <> nil then
    begin
      Morph := meRT.Step.InData.Raster.BuildMorphomatics(TMorphPixel.mpYIQ_Y);
      meRT.Step.OutData.Binaryzation := Morph.Binarization(Thresold);
      DisposeObject(Morph);
    end;

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Binarization_InRange(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  Min_, Max_: TMorphomaticsValue;
  Morph: TMorphMath;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Raster = nil) and (meRT.Step.InData.Morphomatics = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be raster or Morphomatics input]';
      exit;
    end;

  Min_ := 0.1;
  Max_ := 0.9;
  case length(Param) of
    1:
      begin
        Min_ := Param[0];
      end;
    2:
      begin
        Min_ := Param[0];
        Max_ := Param[1];
      end;
  end;

  if meRT.Step.InData.Morphomatics <> nil then
    begin
      meRT.Step.OutData.Binaryzation := meRT.Step.InData.Morphomatics.Binarization_InRange(Min_, Max_);
    end;
  if meRT.Step.InData.Raster <> nil then
    begin
      Morph := meRT.Step.InData.Raster.BuildMorphomatics(TMorphPixel.mpYIQ_Y);
      meRT.Step.OutData.Binaryzation := Morph.Binarization_InRange(Min_, Max_);
      DisposeObject(Morph);
    end;

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Binarization_Bernsen(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  r: Integer;
  ContrastThresold: TMorphomaticsValue;
  Morph: TMorphMath;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Raster = nil) and (meRT.Step.InData.Morphomatics = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be raster or Morphomatics input]';
      exit;
    end;

  r := 5;
  ContrastThresold := 0.5;
  case length(Param) of
    1:
      begin
        r := Param[0];
      end;
    2:
      begin
        r := Param[0];
        ContrastThresold := Param[1];
      end;
  end;

  if meRT.Step.InData.Morphomatics <> nil then
    begin
      meRT.Step.OutData.Binaryzation := meRT.Step.InData.Morphomatics.Binarization_Bernsen(r, ContrastThresold);
    end;
  if meRT.Step.InData.Raster <> nil then
    begin
      Morph := meRT.Step.InData.Raster.BuildMorphomatics(TMorphPixel.mpYIQ_Y);
      meRT.Step.OutData.Binaryzation := Morph.Binarization_Bernsen(r, ContrastThresold);
      DisposeObject(Morph);
    end;
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Binarization_FloydSteinbergDithering(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  Morph: TMorphMath;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Raster = nil) and (meRT.Step.InData.Morphomatics = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be raster or Morphomatics input]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics <> nil then
    begin
      meRT.Step.OutData.Binaryzation := meRT.Step.InData.Morphomatics.Binarization_FloydSteinbergDithering();
    end;
  if meRT.Step.InData.Raster <> nil then
    begin
      Morph := meRT.Step.InData.Raster.BuildMorphomatics(TMorphPixel.mpYIQ_Y);
      meRT.Step.OutData.Binaryzation := Morph.Binarization_FloydSteinbergDithering();
      DisposeObject(Morph);
    end;
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.Binarization_OTSU(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  Morph: TMorphMath;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Raster = nil) and (meRT.Step.InData.Morphomatics = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be raster or Morphomatics input]';
      exit;
    end;

  if meRT.Step.InData.Morphomatics <> nil then
    begin
      meRT.Step.OutData.Binaryzation := meRT.Step.InData.Morphomatics.Binarization_OTSU();
    end;
  if meRT.Step.InData.Raster <> nil then
    begin
      Morph := meRT.Step.InData.Raster.BuildMorphomatics(TMorphPixel.mpYIQ_Y);
      meRT.Step.OutData.Binaryzation := Morph.Binarization_OTSU();
      DisposeObject(Morph);
    end;
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_Invert(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Morphomatics = nil) and (meRT.Step.InData.Binaryzation = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics or Binaryzation input]';
      exit;
    end;

  meRT.Step.OutData.Assign(meRT.Step.InData);

  if meRT.Step.InData.Morphomatics <> nil then
      meRT.Step.OutData.Morphomatics.Invert();
  if meRT.Step.InData.Binaryzation <> nil then
      meRT.Step.OutData.Binaryzation.Invert();

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_Dilatation(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  CKW, CKH: Integer;
  ConvolutionKernel_: TMorphologyBinaryzation;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Morphomatics = nil) and (meRT.Step.InData.Binaryzation = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics or Binaryzation input]';
      exit;
    end;

  CKW := 5;
  CKH := 5;
  case length(Param) of
    1:
      begin
        CKW := Param[0];
        CKH := Param[0];
      end;
    2:
      begin
        CKW := Param[0];
        CKH := Param[1];
      end;
  end;

  ConvolutionKernel_ := TMorphologyBinaryzation.Create;
  ConvolutionKernel_.SetConvolutionSize(CKW, CKH, True);
  meRT.Step.OutData.Assign(meRT.Step.InData);

  if meRT.Step.InData.Morphomatics <> nil then
      meRT.Step.OutData.Morphomatics.Dilatation(ConvolutionKernel_);
  if meRT.Step.InData.Binaryzation <> nil then
      meRT.Step.OutData.Binaryzation.Dilatation(ConvolutionKernel_);

  DisposeObject(ConvolutionKernel_);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_Erosion(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  CKW, CKH: Integer;
  ConvolutionKernel_: TMorphologyBinaryzation;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Morphomatics = nil) and (meRT.Step.InData.Binaryzation = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics or Binaryzation input]';
      exit;
    end;

  CKW := 5;
  CKH := 5;
  case length(Param) of
    1:
      begin
        CKW := Param[0];
        CKH := Param[0];
      end;
    2:
      begin
        CKW := Param[0];
        CKH := Param[1];
      end;
  end;

  ConvolutionKernel_ := TMorphologyBinaryzation.Create;
  ConvolutionKernel_.SetConvolutionSize(CKW, CKH, True);
  meRT.Step.OutData.Assign(meRT.Step.InData);

  if meRT.Step.InData.Morphomatics <> nil then
      meRT.Step.OutData.Morphomatics.Erosion(ConvolutionKernel_);
  if meRT.Step.InData.Binaryzation <> nil then
      meRT.Step.OutData.Binaryzation.Erosion(ConvolutionKernel_);

  DisposeObject(ConvolutionKernel_);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_Opening(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  CKW, CKH: Integer;
  ConvolutionKernel_: TMorphologyBinaryzation;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Morphomatics = nil) and (meRT.Step.InData.Binaryzation = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics or Binaryzation input]';
      exit;
    end;

  CKW := 5;
  CKH := 5;
  case length(Param) of
    1:
      begin
        CKW := Param[0];
        CKH := Param[0];
      end;
    2:
      begin
        CKW := Param[0];
        CKH := Param[1];
      end;
  end;

  ConvolutionKernel_ := TMorphologyBinaryzation.Create;
  ConvolutionKernel_.SetConvolutionSize(CKW, CKH, True);
  meRT.Step.OutData.Assign(meRT.Step.InData);

  if meRT.Step.InData.Morphomatics <> nil then
      meRT.Step.OutData.Morphomatics.Opening(ConvolutionKernel_);
  if meRT.Step.InData.Binaryzation <> nil then
      meRT.Step.OutData.Binaryzation.Opening(ConvolutionKernel_);

  DisposeObject(ConvolutionKernel_);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_Closing(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  CKW, CKH: Integer;
  ConvolutionKernel_: TMorphologyBinaryzation;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Morphomatics = nil) and (meRT.Step.InData.Binaryzation = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics or Binaryzation input]';
      exit;
    end;

  CKW := 5;
  CKH := 5;
  case length(Param) of
    1:
      begin
        CKW := Param[0];
        CKH := Param[0];
      end;
    2:
      begin
        CKW := Param[0];
        CKH := Param[1];
      end;
  end;

  ConvolutionKernel_ := TMorphologyBinaryzation.Create;
  ConvolutionKernel_.SetConvolutionSize(CKW, CKH, True);
  meRT.Step.OutData.Assign(meRT.Step.InData);

  if meRT.Step.InData.Morphomatics <> nil then
      meRT.Step.OutData.Morphomatics.Closing(ConvolutionKernel_);
  if meRT.Step.InData.Binaryzation <> nil then
      meRT.Step.OutData.Binaryzation.Closing(ConvolutionKernel_);

  DisposeObject(ConvolutionKernel_);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_OpeningAndClosing(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  CKW, CKH: Integer;
  ConvolutionKernel_: TMorphologyBinaryzation;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Morphomatics = nil) and (meRT.Step.InData.Binaryzation = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics or Binaryzation input]';
      exit;
    end;

  CKW := 5;
  CKH := 5;
  case length(Param) of
    1:
      begin
        CKW := Param[0];
        CKH := Param[0];
      end;
    2:
      begin
        CKW := Param[0];
        CKH := Param[1];
      end;
  end;

  ConvolutionKernel_ := TMorphologyBinaryzation.Create;
  ConvolutionKernel_.SetConvolutionSize(CKW, CKH, True);
  meRT.Step.OutData.Assign(meRT.Step.InData);

  if meRT.Step.InData.Morphomatics <> nil then
      meRT.Step.OutData.Morphomatics.OpeningAndClosing(ConvolutionKernel_);
  if meRT.Step.InData.Binaryzation <> nil then
      meRT.Step.OutData.Binaryzation.OpeningAndClosing(ConvolutionKernel_);

  DisposeObject(ConvolutionKernel_);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_ClosingAndOpening(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  CKW, CKH: Integer;
  ConvolutionKernel_: TMorphologyBinaryzation;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Morphomatics = nil) and (meRT.Step.InData.Binaryzation = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics or Binaryzation input]';
      exit;
    end;

  CKW := 5;
  CKH := 5;
  case length(Param) of
    1:
      begin
        CKW := Param[0];
        CKH := Param[0];
      end;
    2:
      begin
        CKW := Param[0];
        CKH := Param[1];
      end;
  end;

  ConvolutionKernel_ := TMorphologyBinaryzation.Create;
  ConvolutionKernel_.SetConvolutionSize(CKW, CKH, True);
  meRT.Step.OutData.Assign(meRT.Step.InData);

  if meRT.Step.InData.Morphomatics <> nil then
      meRT.Step.OutData.Morphomatics.ClosingAndOpening(ConvolutionKernel_);
  if meRT.Step.InData.Binaryzation <> nil then
      meRT.Step.OutData.Binaryzation.ClosingAndOpening(ConvolutionKernel_);

  DisposeObject(ConvolutionKernel_);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_Skeleton(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  CKW, CKH: Integer;
  ConvolutionKernel_: TMorphologyBinaryzation;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  if (meRT.Step.InData.Binaryzation = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Binaryzation input]';
      exit;
    end;

  CKW := 5;
  CKH := 5;
  case length(Param) of
    1:
      begin
        CKW := Param[0];
        CKH := Param[0];
      end;
    2:
      begin
        CKW := Param[0];
        CKH := Param[1];
      end;
  end;

  ConvolutionKernel_ := TMorphologyBinaryzation.Create;
  ConvolutionKernel_.SetConvolutionSize(CKW, CKH, True);

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Binaryzation.Skeleton(ConvolutionKernel_);
  DisposeObject(ConvolutionKernel_);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_SetOutput(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  Thresold: TMorphomaticsValue;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.OutData = nil) or (meRT.Step.OutData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  meRT.MorphExp.SetOutputStep(meRT.Step);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_ViewHistogram(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  H: Integer;
  Morph: TMorphMath;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  H := 100;
  if length(Param) >= 1 then
      H := Param[0];

  { Histogram is defined on Morphomatics. A raster input is converted through the
    grayscale channel first, which removes the old restriction to Morphomatics
    only and matches the behaviour of Binarization and Seg. }
  if meRT.Step.InData.Morphomatics <> nil then
      meRT.Step.OutData.Raster := meRT.Step.InData.Morphomatics.BuildHistogram(H, RColorF(1, 1, 1))
  else if meRT.Step.InData.Raster <> nil then
    begin
      Morph := meRT.Step.InData.Raster.BuildMorphomatics(TMorphPixel.mpGrayscale);
      try
        meRT.Step.OutData.Raster := Morph.BuildHistogram(H, RColorF(1, 1, 1));
      finally
        DisposeObject(Morph);
      end;
    end
  else
    begin
      Result := OP_RT_Data^.Name + '[error: must be raster or Morphomatics input]';
      exit;
    end;

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_SegEx(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
const
  { Bit order of the OpMask parameter. }
  COpMaskTable: array [0 .. 5] of TBinaryzationOperation = (
    boDilatation, boErosion, boOpening, boClosing, boOpeningAndClosing, boClosingAndOpening);
var
  meRT: TMorphExpRunTime;
  ops: array of TBinaryzationOperation;
  gradientLevel, convW, convH, maxClassify, minGranularity, mask, i: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;

  { The convolution pre-pass only exists for the raster overload; Morphomatics
    and Binaryzation keep their plain build path through Seg(). }
  if meRT.Step.InData.Raster = nil then
    begin
      Result := OP_RT_Data^.Name + '[error: must be raster input, use Seg() for other payloads]';
      exit;
    end;

  gradientLevel := 3;
  convW := 3;
  convH := 3;
  maxClassify := $FF;
  minGranularity := 100;
  mask := 1; { dilatation }

  if length(Param) >= 1 then
      gradientLevel := Param[0];
  if length(Param) >= 2 then
      convW := Param[1];
  if length(Param) >= 3 then
      convH := Param[2];
  if length(Param) >= 4 then
      maxClassify := Param[3];
  if length(Param) >= 5 then
      minGranularity := Param[4];
  if length(Param) >= 6 then
      mask := Param[5];

  { Guard against values that would make the class map explode or divide by zero
    inside the convolution pass. }
  if gradientLevel < 0 then
      gradientLevel := 0;
  if gradientLevel > $FF then
      gradientLevel := $FF;
  if convW < 1 then
      convW := 1;
  if convH < 1 then
      convH := 1;
  if maxClassify < 1 then
      maxClassify := 1;
  if minGranularity < 0 then
      minGranularity := 0;

  SegGradientLevel := Byte(gradientLevel);

  SetLength(ops, 0);
  for i := Low(COpMaskTable) to High(COpMaskTable) do
    if (mask and (1 shl i)) <> 0 then
      begin
        SetLength(ops, length(ops) + 1);
        ops[length(ops) - 1] := COpMaskTable[i];
      end;

  meRT.Step.OutData.Segmentation := TMorphologySegmentation.Create;
  meRT.Step.OutData.Segmentation.OnGetPixelSegClassify := DoGetPixelSegClassify;
  meRT.Step.OutData.Segmentation.BuildSegmentation(meRT.Step.InData.Raster,
    ops, convW, convH, maxClassify, minGranularity);
  { Same pool level noise control as the plain Seg() path, so the only
    difference between the two APIs is the convolution pre-pass. }
  meRT.Step.OutData.Segmentation.RemoveNoise(minGranularity);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_SegMerge(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.Segmentation = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Segmentation input]';
      exit;
    end;

  { Merge works in place, so it runs on a copy: a pipeline normally reuses the
    same Segmentation through several steps and must not lose the original. }
  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Segmentation.MergeOverlapSegmentation();

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_MorphCombine(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  step_: TMorphExpStep;
  token: U_String;
  x, y: Integer;
  src, dst: TMorphomatics;
  a, b: TMorphomaticsValue;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.Morphomatics = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  if length(Param) <> 1 then
    begin
      Result := OP_RT_Data^.Name + '[error: expects one step label]';
      exit;
    end;

  token := umlVarToStr(Param[0], False);
  step_ := FindStep(meRT, token);
  if (step_ = nil) or (step_.OutData.Morphomatics = nil) then
    begin
      Result := OP_RT_Data^.Name + PFormat('[error: "%s" must be Morphomatics input]', [token.Text]);
      exit;
    end;

  meRT.Step.OutData.Assign(meRT.Step.InData);
  dst := meRT.Step.OutData.Morphomatics;
  src := step_.OutData.Morphomatics;

  if SameText(OP_RT_Data^.Name, 'MorphSub') then
      dst.SUB_(src)
  else if SameText(OP_RT_Data^.Name, 'MorphMul') then
      dst.MUL_(src)
  else if SameText(OP_RT_Data^.Name, 'MorphDiv') then
    begin
      { TMorphomatics.DIV_ divides by the raw pixel and returns Inf/NaN for a
        zero divisor, which then propagates through every later filter. Divide
        here with a zero guard so a pipeline stays numerically clean. }
      for y := 0 to umlMin(dst.Height, src.Height) - 1 do
        for x := 0 to umlMin(dst.Width, src.Width) - 1 do
          begin
            a := dst[x, y];
            b := src[x, y];
            if b = 0 then
                dst[x, y] := 0
            else
                dst[x, y] := a / b;
          end;
    end
  else
      dst.ADD_(src);

  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_MorphFilter(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  filter: TMorphFilter;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  if (meRT.Step.InData = nil) or (meRT.Step.InData.Morphomatics = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be Morphomatics input]';
      exit;
    end;

  filter := mfAverage;
  if length(Param) >= 1 then
      filter := Param[0];

  meRT.Step.OutData.Assign(meRT.Step.InData);
  meRT.Step.OutData.Morphomatics.ProcessFilter(filter);

  Result := OP_RT_Data^.Name + '[ok]';
end;

constructor TMorphExpRunTime.Create;
var
  i: Integer;
begin
  inherited Create;
  Step := nil;
  API := TExp_API.Create;
  API.RegInternalAPI(Self);
  for i := 0 to ExternalAPIDataList_.Count - 1 do
    begin
      if Assigned(ExternalAPIDataList_[i]^.OnRegExternalAPI_C) then
          ExternalAPIDataList_[i]^.OnRegExternalAPI_C(Self);

      if Assigned(ExternalAPIDataList_[i]^.OnRegExternalAPI_M) then
          ExternalAPIDataList_[i]^.OnRegExternalAPI_M(Self);

      if Assigned(ExternalAPIDataList_[i]^.OnRegExternalAPI_P) then
          ExternalAPIDataList_[i]^.OnRegExternalAPI_P(Self);
    end;
end;

destructor TMorphExpRunTime.Destroy;
begin
  DisposeObject(API);
  inherited Destroy;
end;

function TMorphExpRunTime.MorphExp: TMorphExp;
begin
  Result := Step.MorphExp;
end;

constructor TMorphData.Create;
begin
  inherited Create;
  Raster := nil;
  Segmentation := nil;
  Binaryzation := nil;
  Morphomatics := nil;
  DebugViewer := nil;
end;

destructor TMorphData.Destroy;
begin
  Clear;
  inherited Destroy;
end;

procedure TMorphData.SetRaster(const Value: TMRaster);
begin
  if FRaster = Value then
      exit;
  DisposeObjectAndNil(FRaster);
  FRaster := Value;
end;

procedure TMorphData.SetSegmentation(const Value: TMorphologySegmentation);
begin
  if FSegmentation = Value then
      exit;
  DisposeObjectAndNil(FSegmentation);
  FSegmentation := Value;
end;

procedure TMorphData.SetBinaryzation(const Value: TMorphologyBinaryzation);
begin
  if FBinaryzation = Value then
      exit;
  DisposeObjectAndNil(FBinaryzation);
  FBinaryzation := Value;
end;

procedure TMorphData.SetMorphomatics(const Value: TMorphomatics);
begin
  if FMorphomatics = Value then
      exit;
  DisposeObjectAndNil(FMorphomatics);
  FMorphomatics := Value;
end;

procedure TMorphData.Clear;
begin
  try
      DisposeObjectAndNil(FRaster);
  except
  end;

  try
      DisposeObjectAndNil(FSegmentation);
  except
  end;

  try
      DisposeObjectAndNil(FBinaryzation);
  except
  end;

  try
      DisposeObjectAndNil(FMorphomatics);
  except
  end;

  try
      DisposeObjectAndNil(DebugViewer);
  except
  end;
end;

function TMorphData.FoundData: Integer;
begin
  Result := 0;

  if FRaster <> nil then
      inc(Result);
  if FSegmentation <> nil then
      inc(Result);
  if FBinaryzation <> nil then
      inc(Result);
  if FMorphomatics <> nil then
      inc(Result);
end;

function TMorphData.Assign(sour: TMorphData): Integer;
begin
  Clear;
  Result := 0;

  if sour.Raster <> nil then
    begin
      Raster := NewRaster();
      Raster.Assign(sour.Raster);
      inc(Result);
    end;
  if sour.Segmentation <> nil then
    begin
      Segmentation := TMorphologySegmentation.Create;
      Segmentation.Assign(sour.Segmentation);
      inc(Result);
    end;
  if sour.Binaryzation <> nil then
    begin
      Binaryzation := TMorphologyBinaryzation.Create;
      Binaryzation.Assign(sour.Binaryzation);
      inc(Result);
    end;
  if sour.Morphomatics <> nil then
    begin
      Morphomatics := TMorphomatics.Create;
      Morphomatics.Assign(sour.Morphomatics);
      inc(Result);
    end;
end;

procedure TMorphData.BuildDebugViewer;
var
  rasterLst: TMemoryRasterList;
  nR: TMRaster;
  i: Integer;
  L, w, h: Integer;
  r: TRectV2;
  tmpFinal: TMRaster;
begin
  DisposeObjectAndNil(DebugViewer);
  tmpFinal := nil;

  rasterLst := TMemoryRasterList.Create;
  if Raster <> nil then
    begin
      nR := NewRaster();
      nR.Assign(Raster);
      rasterLst.Add(nR);
    end;
  if Segmentation <> nil then
    begin
      nR := Segmentation.BuildViewer();
      rasterLst.Add(nR);
    end;
  if Binaryzation <> nil then
    begin
      nR := Binaryzation.BuildViewer();
      rasterLst.Add(nR);
    end;
  if Morphomatics <> nil then
    begin
      nR := Morphomatics.BuildViewer();
      rasterLst.Add(nR);
    end;

  if rasterLst.Count > 0 then
    begin
      if rasterLst.Count = 1 then
          tmpFinal := rasterLst.First
      else
        begin
          w := 0;
          h := 0;
          for i := 0 to rasterLst.Count - 1 do
            begin
              inc(w, rasterLst[i].Width + 1);
              h := umlMax(rasterLst[i].Height + 10, h);
            end;
          tmpFinal := NewRaster();
          tmpFinal.SetSize(w, h, RColor(0, 0, 0, 0));

          L := 0;
          for i := 0 to rasterLst.Count - 1 do
            begin
              r[0] := Vec2(L, (h - rasterLst[i].Height) div 2);
              r[1] := Vec2Add(r[0], rasterLst[i].Size2D);
              tmpFinal.FillRect(r, RColorF(0.5, 0.5, 0.5, 1.0));
              rasterLst[i].DrawTo(tmpFinal, Round(r[0, 0]), Round(r[0, 1]));
              inc(L, rasterLst[i].Width + 1);
            end;

          for i := 0 to rasterLst.Count - 1 do
              DisposeObject(rasterLst[i]);
        end;
    end;
  DisposeObject(rasterLst);
  DebugViewer := tmpFinal;
end;

constructor TMorphExpStep.Create(exp_: TMorphExp);
begin
  inherited Create;
  ExpStyle := TTextStyle.tsPascal;
  ExpStr := '';
  ExpResult := '';
  MorphExp := exp_;
  InData := nil;
  OutData := TMorphData.Create;
  token := '';
end;

destructor TMorphExpStep.Destroy;
begin
  DisposeObject(OutData);
  inherited Destroy;
end;

procedure TMorphExpStep.ResetData;
begin
  InData := nil;
  OutData.Clear;
end;

constructor TMorphExpSteps.Create;
begin
  inherited Create;
end;

destructor TMorphExpSteps.Destroy;
begin
  Clear;
  inherited Destroy;
end;

procedure TMorphExpSteps.Remove(obj: TMorphExpStep);
begin
  DisposeObject(obj);
  inherited Remove(obj);
end;

procedure TMorphExpSteps.Delete(index: Integer);
begin
  if (index >= 0) and (index < Count) then
    begin
      DisposeObject(Items[index]);
      inherited Delete(index);
    end;
end;

procedure TMorphExpSteps.Clear;
var
  i: Integer;
begin
  for i := 0 to Count - 1 do
      DisposeObject(Items[i]);
  inherited Clear;
end;

function TMorphExpSteps.FindTokenStep(token: U_String): TMorphExpStep;
var
  i: Integer;
begin
  if token.L > 0 then
    for i := 0 to Count - 1 do
      if token.Same(@Items[i].token) then
        begin
          Result := Items[i];
          exit;
        end;
  Result := nil;
end;

constructor TMorphExp.Create;
var
  i: Integer;
  MorphPix_: TMorphologyPixel;
  Filter_: TMorphFilter;
begin
  inherited Create;
  FSteps := TMorphExpSteps.Create;
  FInData := TMorphData.Create;
  FOutData := nil;
  FOutStep := nil;
  FLastError := '';
  FShowLog := True;
  VL_Const := THashVariantList.CustomCreate($FF);

  { Publish every enum member as an expression constant. Building the table from
    type information keeps scripts in sync with the library: members such as
    mpApproximateBlack, mpCyan or mfTruncatedAVG were unreachable while the
    table was a hand written subset of the enum. }
  for i := Ord(Low(TMorphologyPixel)) to Ord(High(TMorphologyPixel)) do
    begin
      MorphPix_ := TMorphologyPixel(i);
      VL_Const[GetEnumName(TypeInfo(TMorphologyPixel), i)] := MorphPix_;
    end;
  for i := Ord(Low(TMorphFilter)) to Ord(High(TMorphFilter)) do
    begin
      Filter_ := TMorphFilter(i);
      VL_Const[GetEnumName(TypeInfo(TMorphFilter), i)] := Filter_;
    end;
end;

destructor TMorphExp.Destroy;
begin
  DisposeObject(FInData);
  DisposeObject(FSteps);
  DisposeObject(VL_Const);
  inherited Destroy;
end;

procedure TMorphExp.Reset;
begin
  FInData.Clear;
  FSteps.Clear;
  // The output link points into the step list, so it must be dropped together
  // with the steps, otherwise OutData would reference a destroyed object.
  FOutStep := nil;
  FOutData := nil;
  FLastError := '';
end;

procedure TMorphExp.InputRaster(fileName: SystemString);
begin
  FInData.Clear;
  FInData.Raster := NewRasterFromFile(fileName);
end;

procedure TMorphExp.InputRaster(stream: TCore_Stream);
begin
  FInData.Clear;
  FInData.Raster := NewRasterFromStream(stream);
end;

procedure TMorphExp.InputRaster(Raster: TMRaster);
begin
  FInData.Clear;
  FInData.Raster := NewRaster();
  FInData.Raster.Assign(Raster);
end;

procedure TMorphExp.AddExp(Exp: U_String);
begin
  AddPascalExp(Exp);
end;

procedure TMorphExp.AddPascalExp(Exp: U_String);
var
  s: TMorphExpStep;
begin
  if Exp.TrimChar(#9#32).L = 0 then
      exit;
  s := TMorphExpStep.Create(Self);
  s.ExpStyle := tsPascal;
  s.ExpStr := Exp;
  FSteps.Add(s);
end;

procedure TMorphExp.AddCExp(Exp: U_String);
var
  s: TMorphExpStep;
begin
  if Exp.TrimChar(#9#32).L = 0 then
      exit;
  s := TMorphExpStep.Create(Self);
  s.ExpStyle := tsC;
  s.ExpStr := Exp;
  FSteps.Add(s);
end;

function TMorphExp.Run(): Boolean;
var
  rt: TMorphExpRunTime;
  i: Integer;
  s: TMorphExpStep;
  r: Variant;
  n, expr: U_String;
  err: Boolean;
  spec: TPascalStringList;

  { Records a failure without hiding it: the text is kept on the instance so a
    headless caller can report why a pipeline stopped. }
  procedure Fail(const Text_: SystemString);
  begin
    err := True;
    FLastError := Text_;
    if FShowLog then
        DoStatus('morph expression failure: ' + Text_);
  end;

begin
  for i := 0 to FSteps.Count - 1 do
      FSteps[i].ResetData();

  // Output selection belongs to the previous run.
  FOutStep := nil;
  FOutData := nil;
  FLastError := '';

  rt := TMorphExpRunTime.Create;
  err := False;
  spec := TPascalStringList.Create;
  spec.Add('&');
  for i := 0 to FSteps.Count - 1 do
    begin
      s := FSteps[i];
      rt.Step := s;

      n := s.ExpStr;
      if n.TrimChar(#32#9).L = 0 then
          n := 'in,Copy';

      r := Null;
      try
          r := EvaluateExpressionValue(False, spec, False, s.ExpStyle, n, rt, VL_Const);
      except
          { Do not swallow interpreter faults. Previously the exception was
            dropped and the step silently produced nothing. }
          on E: Exception do
            begin
              s.ExpResult := 'exception: ' + E.Message;
              Fail(s.ExpStr + ' -> ' + E.Message);
            end;
      end;

      if err then
          break;

      if VarIsNull(r) then
        begin
          Fail('expression returned no value: ' + s.ExpStr);
          break;
        end
      else
        begin
          n.Text := umlVarToStr(r, False);
          s.ExpResult := n;
        end;
      if FShowLog then
        begin
          expr := s.ExpStr;
          if expr.L > 30 then
              expr := expr.Copy(1, 27).Text + '...';
          if n.L > 30 then
              n := n.Copy(1, 27).Text + '...';
          DoStatus(expr.Text + ' = ' + n);
        end;
      err := n.GetPos('error') > 0;
      if err then
        begin
          FLastError := s.ExpResult;
          break;
        end;
    end;
  DisposeObject(rt);
  DisposeObject(spec);
  Result := (not err);
end;

function TMorphExp.Run(Raster: TMRaster; script: U_String): Boolean;
var
  pl: TPascalStringList;
  i: Integer;
begin
  Reset;
  InputRaster(Raster);
  pl := TPascalStringList.Create;
  pl.AsText := script;
  for i := 0 to pl.Count - 1 do
      AddExp(pl[i]);
  DisposeObject(pl);
  Result := Run();
end;

procedure TMorphExp.SetOutputStep(Step: TMorphExpStep);
begin
  if Step = nil then
    begin
      FOutStep := nil;
      FOutData := nil;
      exit;
    end;
  // FOutData stays a borrowed reference: TMorphExp never frees step payloads.
  FOutStep := Step;
  FOutData := Step.OutData;
end;

function TMorphExp.CheckOutData: Boolean;
begin
  { A step list may be cleared through Steps.Clear while OutData was pointing at
    one of its members. Pointer comparison with IndexOf stays valid even when the
    object is already gone, and the stale link is dropped without dereferencing. }
  if (FOutStep <> nil) and (FSteps.IndexOf(FOutStep) < 0) then
    begin
      FOutStep := nil;
      FOutData := nil;
    end;

  Result := (FInData.FoundData > 0) and (FOutData <> nil) and (FOutData.FoundData > 0);
end;

{ ==== CV toolset bridge ================================================== }
{ Contract shared by every CV() handler:
    - the working payload is the current step's OutData once it holds something,
      otherwise the step input. A single script line may call several operators
      ("Inherited,CVThreshold(200),CVComponents(50)"), and each call must see the
      channel the previous call in the same line just produced. Reading InData
      only would make such chains silently operate on the pre-line image;
    - CVTOOL works on pixels, so a payload without a raster channel is reported
      instead of being converted silently. The binary channel is used directly
      where one exists (CVComponents), because re-deriving it would discard the
      decision the script already made;
    - handlers replace one channel and leave the inherited channels alone, which
      is why a binary step keeps the raster it was derived from;
    - parameters are optional and clamped, so a short script still runs and an
      out of range value cannot turn into an out of bounds kernel. }

{ The data a handler should read: the step buffer if it already has content,
  else the link that Inherited/Raster() installed. }
function CVApiData(meRT: TMorphExpRunTime): TMorphData;
begin
  Result := nil;
  if (meRT.Step.OutData <> nil) and (meRT.Step.OutData.FoundData > 0) then
      Result := meRT.Step.OutData;
  if Result = nil then
      Result := meRT.Step.InData;
end;

{ Channel resolution: whatever this line produced most recently, otherwise what
  it inherited. Both are needed - "CVBox(3),CVCanny()" adds a binary channel to
  a raster the line itself made, while "CVCanny(),CVBox(3)" has to reach back to
  the inherited raster because the binary step did not carry one forward. }
function CVApiRaster(meRT: TMorphExpRunTime): TMRaster;
begin
  Result := nil;
  if (meRT.Step.OutData <> nil) and (meRT.Step.OutData.Raster <> nil) then
      Result := meRT.Step.OutData.Raster
  else if meRT.Step.InData <> nil then
      Result := meRT.Step.InData.Raster;
end;

function CVApiBinary(meRT: TMorphExpRunTime): TMorphologyBinaryzation;
begin
  Result := nil;
  if (meRT.Step.OutData <> nil) and (meRT.Step.OutData.Binaryzation <> nil) then
      Result := meRT.Step.OutData.Binaryzation
  else if meRT.Step.InData <> nil then
      Result := meRT.Step.InData.Binaryzation;
end;

function CVApiFloat(const Param: TOpParam; const Index: Integer; const Def: Double): Double;
var
  v: Variant;
  t: Integer;
begin
  Result := Def;
  if (Index < 0) or (Index >= length(Param)) then
      exit;
  v := Param[Index];
  if VarIsNull(v) or VarIsEmpty(v) then
      exit;
  { Only numeric variants are accepted. Feeding a string into a Double raises
    on FPC and silently zeroes on some Delphi builds, so the type is tested
    first and a wrong type keeps the documented default. }
  t := VarType(v) and varTypeMask;
  if not(t in [varSmallint, varInteger, varSingle, varDouble, varCurrency,
    varShortInt, varByte, varWord, varLongWord, varInt64]) then
      exit;
  Result := VarAsType(v, varDouble);
end;

function CVApiInt(const Param: TOpParam; const Index: Integer; const Def: Integer): Integer;
begin
  Result := Round(CVApiFloat(Param, Index, Def));
end;

function CVApiStr(const Param: TOpParam; const Index: Integer; const Def: SystemString): SystemString;
var
  v: Variant;
begin
  Result := Def;
  if (Index < 0) or (Index >= length(Param)) then
      exit;
  v := Param[Index];
  if VarIsStr(v) then
      Result := VarToStr(v);
end;

function CVApiOddAtLeast(const Value, MinValue: Integer): Integer;
begin
  Result := Value;
  if Result < MinValue then
      Result := MinValue;
  if (Result and 1) = 0 then
      inc(Result);
end;

{ Returns '' when the step owns a raster payload, otherwise the text the
  handler should return unchanged. Keeping the guard in one place is what makes
  twenty wrappers readable. }
function CVApiNeedRaster(const meRT: TMorphExpRunTime; const OpName: SystemString; out Src: TMRaster): SystemString;
var
  d: TMorphData;
begin
  Src := nil;
  Result := '';
  d := CVApiData(meRT);
  if (d = nil) or (d.FoundData = 0) then
      Result := OpName + '[error: data is nil]'
  else
    begin
      Src := CVApiRaster(meRT);
      if Src = nil then
          Result := OpName + '[error: must be raster input]';
    end;
end;

{ Text or ordinal parsers. Scripts may use readable names ('gradient') while
  generated scripts may pass the enum ordinal; both end up in the same enum. }
function CVApiParseMorphOp(const S: SystemString; out Op: TCVTOOLMorphOp): Boolean;
var
  n: SystemString;
begin
  n := LowerCase(Trim(S));
  Result := True;
  if (n = '') or (n = 'erode') or (n = 'erosion') or (n = '0') then
      Op := moErode
  else if (n = 'dilate') or (n = 'dilatation') or (n = '1') then
      Op := moDilate
  else if (n = 'open') or (n = 'opening') or (n = '2') then
      Op := moOpen
  else if (n = 'close') or (n = 'closing') or (n = '3') then
      Op := moClose
  else if (n = 'gradient') or (n = '4') then
      Op := moGradient
  else if (n = 'tophat') or (n = 'top') or (n = '5') then
      Op := moTophat
  else if (n = 'blackhat') or (n = 'black') or (n = '6') then
      Op := moBlackhat
  else
      Result := False;
end;

function CVApiParseStructShape(const S: SystemString; out Shape: TCVTOOLStructShape): Boolean;
var
  n: SystemString;
begin
  n := LowerCase(Trim(S));
  Result := True;
  if (n = '') or (n = 'rect') or (n = '0') then
      Shape := ssRect
  else if (n = 'cross') or (n = '1') then
      Shape := ssCross
  else if (n = 'ellipse') or (n = 'ell') or (n = '2') then
      Shape := ssEllipse
  else
      Result := False;
end;

function CVApiParseResizeMethod(const S: SystemString; out Method: TCVTOOLResizeMethod): Boolean;
var
  n: SystemString;
begin
  n := LowerCase(Trim(S));
  Result := True;
  if (n = '') or (n = 'linear') or (n = '1') then
      Method := rmLinear
  else if (n = 'nearest') or (n = '0') then
      Method := rmNearest
  else if (n = 'area') or (n = '2') then
      Method := rmArea
  else if (n = 'cubic') or (n = '3') then
      Method := rmCubic
  else
      Result := False;
end;

function CVApiParseDistanceType(const S: SystemString; out DType: TCVTOOLDistanceType): Boolean;
var
  n: SystemString;
begin
  n := LowerCase(Trim(S));
  Result := True;
  if (n = '') or (n = 'l2') or (n = '1') then
      DType := dtL2
  else if (n = 'l1') or (n = '0') then
      DType := dtL1
  else if (n = 'c') or (n = '2') then
      DType := dtC
  else
      Result := False;
end;

function CVApiParseAdaptiveMethod(const S: SystemString; out Method: TCVTOOLAdaptiveMethod): Boolean;
var
  n: SystemString;
begin
  n := LowerCase(Trim(S));
  Result := True;
  if (n = '') or (n = 'mean') or (n = 'meanc') or (n = '0') then
      Method := amMeanC
  else if (n = 'gaussian') or (n = 'gaussianc') or (n = '1') then
      Method := amGaussianC
  else
      Result := False;
end;

function TExp_API.MorphExp_CVBox(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  src: TMRaster;
  err: SystemString;
  kw, kh: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  err := CVApiNeedRaster(meRT, OP_RT_Data^.Name, src);
  if err <> '' then
    begin
      Result := err;
      exit;
    end;

  kw := CVApiInt(Param, 0, 3);
  kh := CVApiInt(Param, 1, kw);
  if kw < 1 then
      kw := 1;
  if kh < 1 then
      kh := 1;

  meRT.Step.OutData.Raster := BoxFilterRaster(src, kw, kh, True);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_CVMedian(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  src: TMRaster;
  err: SystemString;
  k: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  err := CVApiNeedRaster(meRT, OP_RT_Data^.Name, src);
  if err <> '' then
    begin
      Result := err;
      exit;
    end;

  { Upstream requires an odd kernel greater than one; an even value would
    silently change the filter centre, so it is rounded up instead. }
  k := CVApiOddAtLeast(CVApiInt(Param, 0, 3), 3);

  meRT.Step.OutData.Raster := MedianBlurRaster(src, k);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_CVGaussian(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  src: TMRaster;
  err: SystemString;
  k: Integer;
  sigma: Double;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  err := CVApiNeedRaster(meRT, OP_RT_Data^.Name, src);
  if err <> '' then
    begin
      Result := err;
      exit;
    end;

  k := CVApiOddAtLeast(CVApiInt(Param, 0, 5), 1);
  sigma := CVApiFloat(Param, 1, 0);
  if sigma < 0 then
      sigma := 0;

  meRT.Step.OutData.Raster := GaussianBlurRaster(src, k, k, sigma, sigma);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_CVSobel(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  src: TMRaster;
  err: SystemString;
  dx, dy, k: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  err := CVApiNeedRaster(meRT, OP_RT_Data^.Name, src);
  if err <> '' then
    begin
      Result := err;
      exit;
    end;

  dx := CVApiInt(Param, 0, 1);
  dy := CVApiInt(Param, 1, 0);
  { Upstream only defines the ksize 1,3,5,7 apertures. }
  k := CVApiOddAtLeast(CVApiInt(Param, 2, 3), 1);
  if k > 7 then
      k := 7;
  if (dx < 0) or (dx > 2) then
      dx := 1;
  if (dy < 0) or (dy > 2) then
      dy := 0;
  if (dx + dy) = 0 then
      dx := 1;

  meRT.Step.OutData.Raster := SobelRaster(src, dx, dy, k, 1, 0);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_CVLaplacian(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  src: TMRaster;
  err: SystemString;
  plane, res: TRasterPlane8;
  k: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  err := CVApiNeedRaster(meRT, OP_RT_Data^.Name, src);
  if err <> '' then
    begin
      Result := err;
      exit;
    end;

  k := CVApiInt(Param, 0, 1);
  if k <> 1 then
      k := 3; { the 3x3 aperture is the only one with a distinct kernel }

  plane := TRasterPlane8.Create;
  try
    plane.BuildFromRaster(src);
    res := LaplacianAbsPlane(plane, 1, 0);
    try
      meRT.Step.OutData.Raster := res.ToRaster();
    finally
      DisposeObject(res);
    end;
  finally
    DisposeObject(plane);
  end;
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_CVCanny(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  src: TMRaster;
  err: SystemString;
  bin: TMorphologyBinaryzation;
  lo, hi: Double;
  aperture: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  err := CVApiNeedRaster(meRT, OP_RT_Data^.Name, src);
  if err <> '' then
    begin
      Result := err;
      exit;
    end;

  lo := CVApiFloat(Param, 0, 50);
  hi := CVApiFloat(Param, 1, 150);
  aperture := CVApiOddAtLeast(CVApiInt(Param, 2, 3), 3);
  if aperture > 7 then
      aperture := 7;
  { Canny compares with high >= low; swapping keeps the operator defined
    instead of returning an empty edge map. }
  if hi < lo then
    begin
      lo := lo + hi;
      hi := lo - hi;
      lo := lo - hi;
    end;

  bin := TMorphologyBinaryzation.Create;
  CannyEdgeRaster(src, bin, lo, hi, aperture);
  meRT.Step.OutData.Binaryzation := bin;
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_CVThreshold(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  src: TMRaster;
  err: SystemString;
  plane: TRasterPlane8;
  bin: TMorphologyBinaryzation;
  t: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  err := CVApiNeedRaster(meRT, OP_RT_Data^.Name, src);
  if err <> '' then
    begin
      Result := err;
      exit;
    end;

  t := CVApiInt(Param, 0, 128);
  if t < 0 then
      t := 0;
  if t > 255 then
      t := 255;

  plane := ThresholdRaster(src, Byte(t), 255, ttBinary);
  try
    bin := plane.ToBinaryzation(1);
  finally
    DisposeObject(plane);
  end;
  meRT.Step.OutData.Binaryzation := bin;
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_CVOtsu(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  src: TMRaster;
  err: SystemString;
  plane, res: TRasterPlane8;
  bin: TMorphologyBinaryzation;
  thresh: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  err := CVApiNeedRaster(meRT, OP_RT_Data^.Name, src);
  if err <> '' then
    begin
      Result := err;
      exit;
    end;

  plane := TRasterPlane8.Create;
  try
    plane.BuildFromRaster(src);
    thresh := 0;
    res := ThresholdAutoPlane(plane, thresh, atOtsu, 255, False);
    try
      bin := res.ToBinaryzation(1);
    finally
      DisposeObject(res);
    end;
  finally
    DisposeObject(plane);
  end;

  { The level is worth keeping: tuning a pipeline usually starts by looking at
    what the automatic threshold actually chose. }
  meRT.MorphExp.VL_Const['cv_otsu'] := thresh;
  meRT.Step.OutData.Binaryzation := bin;
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_CVTriangle(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  src: TMRaster;
  err: SystemString;
  plane, res: TRasterPlane8;
  bin: TMorphologyBinaryzation;
  thresh: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  err := CVApiNeedRaster(meRT, OP_RT_Data^.Name, src);
  if err <> '' then
    begin
      Result := err;
      exit;
    end;

  plane := TRasterPlane8.Create;
  try
    plane.BuildFromRaster(src);
    thresh := 0;
    res := ThresholdAutoPlane(plane, thresh, atTriangle, 255, False);
    try
      bin := res.ToBinaryzation(1);
    finally
      DisposeObject(res);
    end;
  finally
    DisposeObject(plane);
  end;

  meRT.MorphExp.VL_Const['cv_triangle'] := thresh;
  meRT.Step.OutData.Binaryzation := bin;
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_CVAdaptive(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  src: TMRaster;
  err: SystemString;
  bin: TMorphologyBinaryzation;
  method: TCVTOOLAdaptiveMethod;
  block: Integer;
  delta: Double;
  methodStr: SystemString;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  err := CVApiNeedRaster(meRT, OP_RT_Data^.Name, src);
  if err <> '' then
    begin
      Result := err;
      exit;
    end;

  methodStr := CVApiStr(Param, 2, 'mean');
  if not CVApiParseAdaptiveMethod(methodStr, method) then
    begin
      Result := OP_RT_Data^.Name + '[error: unknown adaptive method "' + methodStr + '"]';
      exit;
    end;

  { Upstream needs an odd block size greater than one. }
  block := CVApiOddAtLeast(CVApiInt(Param, 0, 15), 3);
  if block > 127 then
      block := 127;
  delta := CVApiFloat(Param, 1, 5);

  bin := TMorphologyBinaryzation.Create;
  AdaptiveThresholdRaster(src, bin, method, block, delta, False);
  meRT.Step.OutData.Binaryzation := bin;
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_CVEqualize(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  src: TMRaster;
  err: SystemString;
  plane, res: TRasterPlane8;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  err := CVApiNeedRaster(meRT, OP_RT_Data^.Name, src);
  if err <> '' then
    begin
      Result := err;
      exit;
    end;

  plane := TRasterPlane8.Create;
  try
    plane.BuildFromRaster(src);
    res := EqualizeHistPlane(plane);
    try
      meRT.Step.OutData.Raster := res.ToRaster();
    finally
      DisposeObject(res);
    end;
  finally
    DisposeObject(plane);
  end;
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_CVClahe(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  src: TMRaster;
  err: SystemString;
  clip: Double;
  tiles: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  err := CVApiNeedRaster(meRT, OP_RT_Data^.Name, src);
  if err <> '' then
    begin
      Result := err;
      exit;
    end;

  clip := CVApiFloat(Param, 0, 2);
  if clip < 0 then
      clip := 0;
  tiles := CVApiInt(Param, 1, 8);
  if tiles < 1 then
      tiles := 1;
  if tiles > 64 then
      tiles := 64;

  meRT.Step.OutData.Raster := CLAHERaster(src, clip, tiles, tiles);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_CVResize(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  src: TMRaster;
  err: SystemString;
  w, h: Integer;
  method: TCVTOOLResizeMethod;
  methodStr: SystemString;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  err := CVApiNeedRaster(meRT, OP_RT_Data^.Name, src);
  if err <> '' then
    begin
      Result := err;
      exit;
    end;

  w := CVApiInt(Param, 0, src.Width);
  h := CVApiInt(Param, 1, src.Height);
  if w < 1 then
      w := 1;
  if h < 1 then
      h := 1;
  if w > 32768 then
      w := 32768;
  if h > 32768 then
      h := 32768;

  methodStr := CVApiStr(Param, 2, 'linear');
  if not CVApiParseResizeMethod(methodStr, method) then
    begin
      Result := OP_RT_Data^.Name + '[error: unknown resize method "' + methodStr + '"]';
      exit;
    end;

  meRT.Step.OutData.Raster := ResizeRaster(src, w, h, method);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_CVPyrDown(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  src: TMRaster;
  err: SystemString;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  err := CVApiNeedRaster(meRT, OP_RT_Data^.Name, src);
  if err <> '' then
    begin
      Result := err;
      exit;
    end;

  { A pyramid step halves both axes; below 2 pixels the result would be empty. }
  if (src.Width < 2) or (src.Height < 2) then
    begin
      Result := OP_RT_Data^.Name + '[error: image smaller than 2x2]';
      exit;
    end;

  meRT.Step.OutData.Raster := PyrDownRaster(src);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_CVPyrUp(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  src: TMRaster;
  err: SystemString;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  err := CVApiNeedRaster(meRT, OP_RT_Data^.Name, src);
  if err <> '' then
    begin
      Result := err;
      exit;
    end;

  if (src.Width < 1) or (src.Height < 1) then
    begin
      Result := OP_RT_Data^.Name + '[error: empty image]';
      exit;
    end;

  meRT.Step.OutData.Raster := PyrUpRaster(src);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_CVDistance(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  src: TMRaster;
  err: SystemString;
  dist: TCVTOOLFloatMap;
  dst: TMRaster;
  mask: TMRaster;
  srcBin: TMorphologyBinaryzation;
  dtype: TCVTOOLDistanceType;
  typeStr: SystemString;
  x, y: Integer;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  err := CVApiNeedRaster(meRT, OP_RT_Data^.Name, src);
  if err <> '' then
    begin
      Result := err;
      exit;
    end;

  typeStr := CVApiStr(Param, 0, 'l2');
  if not CVApiParseDistanceType(typeStr, dtype) then
    begin
      Result := OP_RT_Data^.Name + '[error: unknown distance type "' + typeStr + '"]';
      exit;
    end;

  { The usual chain is Threshold -> Distance, and the distance that matters is
    the one to the blobs just decided. Computing it on the raw raster instead
    would measure distances to arbitrary dark pixels, which looks plausible and
    is almost never what the script asked for. }
  srcBin := CVApiBinary(meRT);
  mask := nil;
  try
    if srcBin <> nil then
      begin
        mask := NewRaster();
        mask.SetSize(srcBin.Width, srcBin.Height, RColor(0, 0, 0));
        for y := 0 to srcBin.Height - 1 do
          for x := 0 to srcBin.Width - 1 do
            if srcBin[x, y] then
                mask[x, y] := RColor(255, 255, 255);
        dist := DistanceTransformRaster(mask, dtype, 3, 128);
      end
    else
        dist := DistanceTransformRaster(src, dtype, 3, 1);
  finally
    DisposeObject(mask);
  end;

  try
    dst := TMRaster.Create;
    try
      { MaxDistance 0 asks the helper to scale by the observed maximum, so the
        result is a viewable 0..255 map rather than raw distances. }
      NormalizeDistanceToRaster(dist, dst, 0);
    except
      DisposeObject(dst);
      raise;
    end;
    meRT.Step.OutData.Raster := dst;
  finally
    DisposeObject(dist);
  end;
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_CVHSV(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  src: TMRaster;
  err: SystemString;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  err := CVApiNeedRaster(meRT, OP_RT_Data^.Name, src);
  if err <> '' then
    begin
      Result := err;
      exit;
    end;

  meRT.Step.OutData.Raster := RasterToHSV(src, 180);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_CVInRange(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  src: TMRaster;
  err: SystemString;
  plane: TRasterPlane8;
  bin: TMorphologyBinaryzation;
  r0, g0, b0, r1, g1, b1: Integer;

  function ClampByte(const V: Integer): Byte;
  begin
    if V < 0 then
        Result := 0
    else if V > 255 then
        Result := 255
    else
        Result := V;
  end;

begin
  meRT := OpRunTime as TMorphExpRunTime;
  err := CVApiNeedRaster(meRT, OP_RT_Data^.Name, src);
  if err <> '' then
    begin
      Result := err;
      exit;
    end;

  r0 := CVApiInt(Param, 0, 0);
  g0 := CVApiInt(Param, 1, 0);
  b0 := CVApiInt(Param, 2, 0);
  r1 := CVApiInt(Param, 3, 255);
  g1 := CVApiInt(Param, 4, 255);
  b1 := CVApiInt(Param, 5, 255);

  plane := InRangeRaster(src,
    RColor(ClampByte(r0), ClampByte(g0), ClampByte(b0)),
    RColor(ClampByte(r1), ClampByte(g1), ClampByte(b1)));
  try
    bin := plane.ToBinaryzation(1);
  finally
    DisposeObject(plane);
  end;
  meRT.Step.OutData.Binaryzation := bin;
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_CVMorph(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  src: TMRaster;
  err: SystemString;
  op: TCVTOOLMorphOp;
  shape: TCVTOOLStructShape;
  opStr, shapeStr: SystemString;
  w, h, iter: Integer;
  elem: TCVTOOLStructElement;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  err := CVApiNeedRaster(meRT, OP_RT_Data^.Name, src);
  if err <> '' then
    begin
      Result := err;
      exit;
    end;

  opStr := CVApiStr(Param, 0, 'dilate');
  if not CVApiParseMorphOp(opStr, op) then
    begin
      Result := OP_RT_Data^.Name + '[error: unknown morphology op "' + opStr + '"]';
      exit;
    end;

  shapeStr := CVApiStr(Param, 1, 'rect');
  if not CVApiParseStructShape(shapeStr, shape) then
    begin
      Result := OP_RT_Data^.Name + '[error: unknown struct shape "' + shapeStr + '"]';
      exit;
    end;

  w := CVApiInt(Param, 2, 3);
  h := CVApiInt(Param, 3, w);
  iter := CVApiInt(Param, 4, 1);
  if w < 1 then
      w := 1;
  if w > 63 then
      w := 63;
  if h < 1 then
      h := 1;
  if h > 63 then
      h := 63;
  if iter < 1 then
      iter := 1;
  if iter > 16 then
      iter := 16;

  { Negative anchors mean "centre of the element"; StructElement raises for an
    anchor outside the element, so the centre is the only safe default. }
  elem := StructElement(shape, w, h, -1, -1);
  meRT.Step.OutData.Raster := MorphologyExRaster(src, op, elem, iter);
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_CVComponents(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  src: TMRaster;
  cc: TCVTOOLConnectedComponents;
  bin, srcBin: TMorphologyBinaryzation;
  seg: TMorphologySegmentation;
  mask: TMRaster;
  accepted: array of Boolean;
  minArea, thresh, i, x, y, lbl: Integer;
  conn8: Boolean;
begin
  meRT := OpRunTime as TMorphExpRunTime;

  { This operator is the one exception to the raster-only rule: a binary payload
    is a fully formed decision and counting it is the common case. }
  srcBin := CVApiBinary(meRT);
  src := CVApiRaster(meRT);
  if (CVApiData(meRT) = nil) or (CVApiData(meRT).FoundData = 0) then
    begin
      Result := OP_RT_Data^.Name + '[error: data is nil]';
      exit;
    end;
  if (srcBin = nil) and (src = nil) then
    begin
      Result := OP_RT_Data^.Name + '[error: must be raster or binaryzation input]';
      exit;
    end;

  minArea := CVApiInt(Param, 0, 1);
  conn8 := CVApiInt(Param, 1, 1) <> 0;
  thresh := CVApiInt(Param, 2, 1);
  if minArea < 0 then
      minArea := 0;
  if thresh < 1 then
      thresh := 1;
  if thresh > 255 then
      thresh := 255;

  { If this line already produced a binary decision (CVThreshold, CVOtsu, Canny,
    CVInRange...), that decision is what the script means to count.
    Re-thresholding the raster would silently discard it - and with the default
    level of 1 it would label almost every pixel, which is the trap this branch
    exists to avoid. }
  if srcBin <> nil then
    begin
      mask := NewRaster();
      try
        mask.SetSize(srcBin.Width, srcBin.Height, RColor(0, 0, 0));
        for y := 0 to srcBin.Height - 1 do
          for x := 0 to srcBin.Width - 1 do
            if srcBin[x, y] then
                mask[x, y] := RColor(255, 255, 255);
        cc := ConnectedComponentsRaster(mask, 128, conn8);
      finally
        DisposeObject(mask);
      end;
    end
  else
      cc := ConnectedComponentsRaster(src, Byte(thresh), conn8);

  try
    { Area filtering happens on the label map, then the kept labels are turned
      into one binary mask. Building the segmentation from the mask keeps the
      result inside the Z pipeline instead of introducing a second geometry
      model: Draw/SegMerge/RemoveNoise keep working afterwards. }
    SetLength(accepted, cc.Count + 1);
    for i := 1 to cc.Count do
        accepted[i] := cc.Stat(i).Area >= minArea;

    bin := TMorphologyBinaryzation.Create;
    try
      { The label map dimensions follow whichever channel was counted, so a
        binary-only payload works exactly like a raster one. }
      if srcBin <> nil then
          bin.SetSize(srcBin.Width, srcBin.Height, False)
      else
          bin.SetSize(src.Width, src.Height, False);
      for y := 0 to bin.Height - 1 do
        for x := 0 to bin.Width - 1 do
          begin
            lbl := cc.Labels[x, y];
            if (lbl > 0) and (lbl <= cc.Count) and accepted[lbl] then
                bin.Pixel[x, y] := True;
          end;

      seg := TMorphologySegmentation.Create;
      seg.OnGetPixelSegClassify := DoGetPixelSegClassify;
      seg.BuildSegmentation(bin);

      meRT.MorphExp.VL_Const['cv_components'] := cc.Count;
      meRT.MorphExp.VL_Const['cv_components_kept'] := seg.Count;
      meRT.Step.OutData.Segmentation := seg;
    finally
      DisposeObject(bin);
    end;
  finally
    DisposeObject(cc);
  end;
  Result := OP_RT_Data^.Name + '[ok]';
end;

function TExp_API.MorphExp_CVStats(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  meRT: TMorphExpRunTime;
  src: TMRaster;
  err: SystemString;
  plane: TRasterPlane8;
  mm: TCVTOOLMinMaxLoc;
  mean, stddev: Double;
  samples: Int64;
  d: TMorphData;
begin
  meRT := OpRunTime as TMorphExpRunTime;
  err := CVApiNeedRaster(meRT, OP_RT_Data^.Name, src);
  if err <> '' then
    begin
      Result := err;
      exit;
    end;

  plane := TRasterPlane8.Create;
  try
    plane.BuildFromRaster(src);
    FillChar(mm, SizeOf(mm), 0);
    MinMaxLocPlane(plane, mm);
    samples := MeanStdDevPlane(plane, mean, stddev);
  finally
    DisposeObject(plane);
  end;

  { Statistics do not touch the payload: the numbers are published as ordinary
    constants so the next step can branch on them, e.g. CVGaussian(5, cv_stddev). }
  meRT.MorphExp.VL_Const['cv_mean'] := mean;
  meRT.MorphExp.VL_Const['cv_stddev'] := stddev;
  meRT.MorphExp.VL_Const['cv_samples'] := samples;
  meRT.MorphExp.VL_Const['cv_min'] := mm.MinValue;
  meRT.MorphExp.VL_Const['cv_max'] := mm.MaxValue;
  meRT.MorphExp.VL_Const['cv_min_x'] := mm.MinX;
  meRT.MorphExp.VL_Const['cv_min_y'] := mm.MinY;
  meRT.MorphExp.VL_Const['cv_max_x'] := mm.MaxX;
  meRT.MorphExp.VL_Const['cv_max_y'] := mm.MaxY;

  { The payload is carried forward unchanged. Inside a line the data may already
    be the step buffer, in which case there is nothing to copy. }
  d := CVApiData(meRT);
  if (d <> nil) and (d <> meRT.Step.OutData) then
      meRT.Step.OutData.Assign(d);
  Result := OP_RT_Data^.Name + '[ok]';
end;

class procedure TMorphExp.Test;
var
  r: TMRaster;
begin
  r := NewRaster();
  r.SetSize(1024, 1024, RColor(0, 0, 0));
  AddColorNoise32(r, 100);

  with TMorphExp.Create do
    begin
      InputRaster(r);
      AddExp('main');
      AddExp('Inherited,Sigma(5.5,3.5)');
      AddExp('Inherited,BuildMorphomatics(mpYIQ_Y)');
      AddExp('Inherited,Binarization(0.5),SetOutput');
      if Run() then
        begin
          // final is Binaryzation output
        end;
      Free;
    end;
  DisposeObject(r);
end;

initialization

InitExternalAPI();

finalization

FreeExternalAPI();

end.
