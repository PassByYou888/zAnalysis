{ ****************************************************************************** }
{ * DrawEngine                                                                 * }
{ ****************************************************************************** }
unit Z.DrawEngine;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses Variants, Types,
{$IFDEF FPC}
  Z.FPC.GenericList,
{$ENDIF FPC}
  Z.Core, Z.Cadencer, Z.Geometry2D, Z.Geometry.Low, Z.Geometry3D, Z.UnicodeMixedLib,
  Z.HashList.Templet,
  Z.ListEngine, Z.TextDataEngine, Z.MemoryRaster, Z.PascalStrings, Z.UPascalStrings,
  Z.Parsing, Z.Expression, Z.OpCode,
  Z.MemoryStream, Z.Notify, Z.BulletMovementEngine;

type
{$REGION 'Base Define'}
  TDrawEngine = class;
  TDrawEngine_Raster = class;
  TEffect = class;
  TDEColor = TVec4;
  PDEColor = ^TDEColor;
  TDEVec = TVec2;
  PDEVec = ^TDEVec;
  TDERect = TRectV2;
  PDERect = ^TRectV2;
  TDEFloat = TGeoFloat;
  PDEFloat = ^TDEFloat;

  TPolyDrawOption = record
    LineColor: TDEColor;
    PointColor: TDEColor;
    LineWidth: TDEFloat;
    PointScreenRadius: TDEFloat;
  end;

  PPolyDrawOption = ^TPolyDrawOption;

  TDSegmentionText = record
    Text: SystemString;
    Size: TDEFloat;
    COLOR: TDEColor;
    BK_COLOR: TDEColor;
    ID: Integer;
    BOX_COLOR: TDEColor;
    BOX_Line: TDEFloat;
  end;

  TDSegmentionLine = array of TDSegmentionText;
  TDArraySegmentionText = array of TDSegmentionLine;

  TDSegmentionText_Draw_ = record
    Text: SystemString;
    R4: TV2R4;
    ID: Integer;
  end;

  TDSegmentionText_Draw_Info = TBigList<TDSegmentionText_Draw_>;

  TDViewerOption = (voFPS, voEdge, voPictureState, voTextBox);
  TDViewerOptions = set of TDViewerOption;

  TScroll_Text_Direction = (stdLT, stdRT, stdRB, stdLB);

  TSequenceAnimationBase = class;
  TParticles = class;
{$ENDREGION 'Base Define'}
{$REGION 'DrawEngine RectType'}
  PDE4V = ^TDE4V;

  TDE4V = record
  public
    Left, Top, Right, Bottom, Angle: TDEFloat;
    function IsEqual(Dest: TDE4V): Boolean;
    function IsZero: Boolean;
    function Width: TDEFloat;
    function Height: TDEFloat;
    function MakeRectV2: TDERect; overload;
    function MakeRectf: TRectf; overload;
    function BoundRect: TDERect;
    function Centroid: TDEVec;
    function Add(v: TDEVec): TDE4V; overload;
    function Add(x, y: TDEFloat): TDE4V; overload;
    function Scale(f: TDEFloat): TDE4V; overload;
    function GetDistance(Dest: TDE4V): TDEFloat;
    function GetAngleDistance(Dest: TDE4V): TDEFloat;
    function MovementToLerp(Dest: TDE4V; mLerp, rLerp: Double): TDE4V;
    function MovementToDistance(Dest: TDE4V; mSpeed, rSpeed: TDEFloat): TDE4V;
    function MovementToDistanceCompleteTime(Dest: TDE4V; mSpeed, rSpeed: TDEFloat): Double;
    function Fit(Dest: TDE4V): TDE4V; overload;
    function Fit(Dest: TDERect): TDE4V; overload;
    class function Init(r: TDERect; Ang: TDEFloat): TDE4V; overload; static;
    class function Init(r: TDERect): TDE4V; overload; static;
    class function Init(r: TRectf; Ang: TDEFloat): TDE4V; overload; static;
    class function Init(r: TRectf): TDE4V; overload; static;
    class function Init(r: TRect; Ang: TDEFloat): TDE4V; overload; static;
    class function Init(r: TRect): TDE4V; overload; static;
    class function Init(CenPos: TDEVec; Width_, Height_, Ang: TDEFloat): TDE4V; overload; static;
    class function Init(Width_, Height_, Ang: TDEFloat): TDE4V; overload; static;
    class function Init: TDE4V; overload; static;
    class function Create(r: TDERect; Ang: TDEFloat): TDE4V; overload; static;
    class function Create(r: TDERect): TDE4V; overload; static;
    class function Create(r: TRectf; Ang: TDEFloat): TDE4V; overload; static;
    class function Create(r: TRectf): TDE4V; overload; static;
    class function Create(r: TRect; Ang: TDEFloat): TDE4V; overload; static;
    class function Create(r: TRect): TDE4V; overload; static;
    class function Create(CenPos: TDEVec; Width_, Height_, Ang: TDEFloat): TDE4V; overload; static;
    class function Create(Width_, Height_, Ang: TDEFloat): TDE4V; overload; static;
    class function Create: TDE4V; overload; static;
  end;
{$ENDREGION 'DrawEngine RectType'}
{$REGION 'Texture'}

  TDETexture = class;

  TDETexture_Pool_Decl = TBigList<TDETexture>;

  TDETexture = class(TSequenceMemoryRaster)
  private
    Ptr_QueueStruct__: TDETexture_Pool_Decl.PQueueStruct;
    LastDrawUsage: TTimeTick;
    FIsShadow: Boolean;
    FStaticShadow: TDETexture;
    FSIGMA: TGeoFloat;
    FSigmaGaussianKernelFactor: Integer;
  public
    Name: SystemString;
    constructor Create; override;
    destructor Destroy; override;

    procedure DrawUsage; virtual;
    procedure ReleaseGPUMemory; virtual;
    procedure NoUsage; override;
    procedure Sync_Memory_To_GPU; virtual;

    function StaticShadow(): TDETexture; overload;
    function StaticShadow(const SIGMA_: TGeoFloat; const SigmaGaussianKernelFactor_: Integer): TDETexture; overload;
    property IsShadow: Boolean read FIsShadow;
  end;

  TDETexture_Pool = class(TDETexture_Pool_Decl)
  public
    constructor Create;
    destructor Destroy; override;
    procedure ReleaseGPUMemory;
    procedure ReleaseNoUsageTextureMemory(timeout: TTimeTick);
  end;

  TDETextureClass = class of TDETexture;
  TGetTexture = procedure(TextureOfName: SystemString; var Texture: TDETexture);

{$ENDREGION 'Texture'}
{$REGION 'DrawEngine Interface'}

  TDrawEngineInterface = class(TCore_Object_Intermediate)
  protected
    FClipStack: array of TDERect;
    FClipNeed: Boolean;
  public
    procedure SetSize(r: TDERect); virtual; // set canvas or rasterization size
    procedure SetLineWidth(w: TDEFloat); virtual; // set line width
    procedure DrawDotLine(pt1, pt2: TDEVec; COLOR: TDEColor); virtual; // draw dot line
    procedure DrawLine(pt1, pt2: TDEVec; COLOR: TDEColor); virtual; // draw line
    procedure DrawRect(r: TDERect; Angle: TDEFloat; COLOR: TDEColor); virtual; // draw-box
    procedure FillRect(r: TDERect; Angle: TDEFloat; COLOR: TDEColor); virtual; // fill box
    procedure DrawEllipse(r: TDERect; COLOR: TDEColor); virtual; // draw ellipse
    procedure FillEllipse(r: TDERect; COLOR: TDEColor); virtual; // fill ellipse
    procedure FillPolygon(PolygonBuff: TArrayVec2; COLOR: TDEColor); virtual; // fill polygon
    procedure DrawText(Shadow: Boolean; Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat); virtual; // draw text
    procedure DrawPicture(Shadow: Boolean; t: TCore_Object; Sour, Dest: TDE4V; Alpha: TDEFloat); virtual; // draw picture
    procedure Flush; virtual; // flush
    procedure ResetState; virtual; // reset-state
    procedure BeginDraw; virtual; // begin draw
    procedure EndDraw; virtual; // end draw
    function CurrentScreenSize: TDEVec; virtual; // get canvas or rasterization size
    function GetTextSize(const Text: SystemString; Size: TDEFloat): TDEVec; virtual; // compute text for pixel size
  { the visible coverage of the same text: no leading above or below, so it is
    the number a layout needs to centre type optically.  The base class falls
    back to GetTextSize, which keeps every existing backend valid. }
  function GetTextInkSize(const Text: SystemString; Size: TDEFloat): TDEVec; virtual;
  { ink offset from the origin; 0 keeps callers on the cell box }
  function GetTextInkTop(const Text: SystemString; Size: TDEFloat): TDEFloat; virtual;
  { clip stack: PushClip narrows everything drawn afterwards to r (device
    pixels, same space the primitives are given in), PopClip restores the
    previous level.  An empty stack means "no clip", which is the state every
    existing project runs in, so nothing changes until somebody pushes. }
  procedure PushClip(const r: TDERect); virtual;
  procedure PopClip; virtual;
  procedure ResetClip; virtual;
  function ClipBox: TDERect; // effective clip in device pixels
  function ClipEmpty: Boolean; // nothing can be drawn at the current level
  property ClipActive: Boolean read FClipNeed;
    function ReadyOK: Boolean; virtual; // check state
  end;
{$ENDREGION 'DrawEngine Interface'}
{$REGION 'Command Sequence'}

  TDrawCommandParam_1Float = record
    f: TDEFloat;
  end;

  PDrawCommandParam_1Float = ^TDrawCommandParam_1Float;

  TDrawCommandParam_1Rect = record
    r: TDERect;
  end;

  PDrawCommandParam_1Rect = ^TDrawCommandParam_1Rect;

  TDrawCommandParam_PT_Color = record
    pt1, pt2: TDEVec;
    COLOR: TDEColor;
  end;

  PDrawCommandParam_PT_Color = ^TDrawCommandParam_PT_Color;

  TDrawCommandParam_Rect_Color = record
    r: TDERect;
    Angle: TDEFloat;
    COLOR: TDEColor;
  end;

  PDrawCommandParam_Rect_Color = ^TDrawCommandParam_Rect_Color;

  TDrawCommandParam_Polygon = record
    PolygonBuff: TArrayVec2;
    COLOR: TDEColor;
  end;

  PDrawCommandParam_Polygon = ^TDrawCommandParam_Polygon;

  TDrawCommandParam_DrawText = record
    Text: SystemString;
    Size: TDEFloat;
    r: TDERect;
    COLOR: TDEColor;
    center: Boolean;
    RotateVec: TDEVec;
    Angle: TDEFloat;
    bak_r: TDERect;
    bak_color: TDEColor;
    function IsNormal: Boolean;
  end;

  PDrawCommandParam_DrawText = ^TDrawCommandParam_DrawText;

  TDrawCommandParam_Picture = record
    t: TCore_Object;
    Sour, Dest: TDE4V;
    Alpha: TDEFloat;
    bak_t: TCore_Object;
    bak_dest: TDE4V;
    bak_alpha: TDEFloat;
    function IsNormal: Boolean;
  end;

  PDrawCommandParam_Picture = ^TDrawCommandParam_Picture;

  TCustomDraw_Method = procedure(Sender: TDrawEngine; DrawInterface: TDrawEngineInterface;
    const UserData: Pointer; const UserObject: TCore_Object) of object;

  TDrawCommandParam_Custom = record
    OnDraw: TCustomDraw_Method;
    UserData: Pointer;
    UserObject: TCore_Object;
  end;

  PDrawCommandParam_Custom = ^TDrawCommandParam_Custom;

  TDrawCommandType = (dctSetSize, dctSetLineWidth,
    dctDotLine, dctLine, dctDrawRect, dctFillRect, dctDrawEllipse, dctFillEllipse, dctPolygon,
    dctDrawText, dctDrawPicture, dctUserCustom, dctClipPush, dctClipPop, dctClipReset, dctFlush);

  TDrawExecute = class;

  TDrawCommand = record
    t: TDrawCommandType;
    Data: Pointer;
    procedure DoFreeData;
    procedure Execute(OwnerDrawExecute: TDrawExecute; Draw: TDrawEngineInterface);
    procedure CopyTo(var Dst: TDrawCommand);
  end;

  PDrawCommand = ^TDrawCommand;

  TTextureOutputState = record
    Source: TCore_Object;
    SourceRect, DestScreen: TV2Rect4;
    Alpha: TDEFloat;
    Normal: Boolean;
    Index: Integer;
  end;

  PTextureOutputState = ^TTextureOutputState;
  TTextureOutputStateBuffer = array of TTextureOutputState;

  TDrawQueue = class(TCore_Object_Intermediate)
  protected
    FOwner: TDrawEngine;
    FCommandList: TCore_List;

    FStartDrawShadowIndex: Integer;
    FScreenShadowOffset: TDEVec;
    FScreenShadowAlpha: TDEFloat;
    FShadowSIGMA: TGeoFloat;
    FShadowSigmaGaussianKernelFactor: Integer;
  public
    constructor Create(Owner_: TDrawEngine);
    destructor Destroy; override;

    procedure Assign(Source: TDrawQueue);
    { queue manager }
    procedure Clear(ForceFree: Boolean);
    { post command }
    procedure SetSize(r: TDERect); {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}
    procedure SetLineWidth(w: TDEFloat); {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}
    procedure DrawDotLine(pt1, pt2: TDEVec; COLOR: TDEColor); {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}
    procedure DrawLine(pt1, pt2: TDEVec; COLOR: TDEColor); {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}
    procedure DrawRect(r: TDERect; Angle: TDEFloat; COLOR: TDEColor); {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}
    procedure FillRect(r: TDERect; Angle: TDEFloat; COLOR: TDEColor); {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}
    procedure DrawEllipse(pt: TDEVec; radius: TDEFloat; COLOR: TDEColor); overload; {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}
    procedure DrawEllipse(r: TDERect; COLOR: TDEColor); overload; {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}
    procedure FillEllipse(pt: TDEVec; radius: TDEFloat; COLOR: TDEColor); overload; {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}
    procedure FillEllipse(r: TDERect; COLOR: TDEColor); overload; {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}
    procedure FillPolygon(PolygonBuff: TArrayVec2; COLOR: TDEColor); {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}
    procedure DrawText(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat); {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}
    procedure DrawPicture(t: TCore_Object; Sour, Dest: TDE4V; Alpha: TDEFloat); {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}
    procedure DrawUserCustom(const OnDraw: TCustomDraw_Method; const UserData: Pointer; const UserObject: TCore_Object); {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}
    procedure PushClip(const r: TDERect); {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}
    procedure PopClip; {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}
    procedure ResetClip; {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}
    procedure Flush; {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}
    procedure BeginCaptureShadow(const ScreenOffsetVec_: TDEVec; const Alpha_: TDEFloat); overload;
    procedure BeginCaptureShadow(const ScreenOffsetVec_: TDEVec; const Alpha_: TDEFloat; ShadowSIGMA_: TGeoFloat; ShadowSigmaGaussianKernelFactor_: Integer); overload;
    procedure EndCaptureShadow;
    procedure BuildTextureOutputState(var buff: TTextureOutputStateBuffer);
    property Owner: TDrawEngine read FOwner;
  end;

{$ENDREGION 'Command Sequence'}
{$REGION 'draw execute'}

  TDrawExecute = class(TCore_Object_Intermediate)
  protected
    FOwner: TDrawEngine;
  public
    Command_Buffer: array of PDrawCommand;
    property Owner: TDrawEngine read FOwner;
    constructor Create(Owner_: TDrawEngine);
    destructor Destroy; override;
    procedure Clear;
    procedure PickQueue(Queue: TDrawQueue);
    procedure Sync_Memory_To_GPU(Parallel_: Boolean; ThNum_: Integer);
    procedure Execute(Draw: TDrawEngineInterface);
  end;
{$ENDREGION 'draw execute'}
{$REGION 'UI base'}

  TDrawEngine_UIBase = class;
  TDrawEngine_UI_Pool_Decl = TBigList<TDrawEngine_UIBase>;

  TDrawEngine_UIClick = procedure(Sender: TDrawEngine_UIBase) of object;

  TDrawEngine_UIBase = class(TCore_Object_Intermediate)
  private
    Ptr_QueueStruct__: TDrawEngine_UI_Pool_Decl.PQueueStruct;
  public
    DataObject: TCore_Object;
    DataPointer: Pointer;
    DataVariant: Variant;
    Owner: TDrawEngine;
    OnClick: TDrawEngine_UIClick;
    Visibled: Boolean;

    constructor Create(Owner_: TDrawEngine);
    destructor Destroy; override;

    function TapDown(x, y: TDEFloat): Boolean; virtual;
    function TapMove(x, y: TDEFloat): Boolean; virtual;
    function TapUp(x, y: TDEFloat): Boolean; virtual;

    procedure DoClick; virtual;

    procedure DoDraw; virtual;
  end;

  TDrawEngine_UI_Pool = class(TDrawEngine_UI_Pool_Decl)
  public
    procedure DoFree(var Data: TDrawEngine_UIBase); override;
  end;

  TDrawEngine_UIClass = class of TDrawEngine_UIBase;

  TDrawEngine_RectButton = class(TDrawEngine_UIBase)
  private
    Downed: Boolean;
    DownPT, MovePT, UpPT: TDEVec;
  public
    Button: TDERect;
    Text: SystemString;
    TextSize: Integer;

    constructor Create(Owner_: TDrawEngine);
    destructor Destroy; override;

    function TapDown(x, y: TDEFloat): Boolean; override;
    function TapMove(x, y: TDEFloat): Boolean; override;
    function TapUp(x, y: TDEFloat): Boolean; override;

    procedure DoDraw; override;
  end;

{$ENDREGION 'UI base'}
{$REGION 'Bullet'}

  TBullet_AngleTransform = (batNormal, batFMX, batForeverZero);

  TBullet_Base = class;

  TOnBulletRender = procedure(Bullet: TBullet_Base; D: TDrawEngine; InScene: Boolean; var Handled: Boolean; out LastRenderScreen: TV2Rect4) of object;

  TBullet_Base = class(TCore_InterfacedObject_Intermediate, IBulletMovementInterface)
  public
    MEngine: TBulletMovementEngine;
    Position__: TDEVec;
    Angle__: TDEFloat;
    RenderAngleTransform: TBullet_AngleTransform;
    DoneDoFree: Boolean;
    RenderNum: Int64;
    LastRenderBox__: TV2Rect4;
    AutoFreeObjects: TCore_ObjectList;
    OnBulletRender: TOnBulletRender;

    constructor Create(AngleTransform_: TBullet_AngleTransform; Pos_: TDEVec; Ang_, MoveSpeed_, RollSpeed_: TGeoFloat; Path_: TV2L);
    destructor Destroy; override;
    procedure Prepare; virtual;
    procedure Progress(deltaTime: Double); virtual;
    procedure Render(D: TDrawEngine; InScene: Boolean); virtual;

    function GetFinalAngle(A_: TDEFloat): TDEFloat;
    function Angle: TDEFloat;
    property Position: TDEVec read Position__;

    { IBulletMovementInterface }
    function GetBulletPosition: TVec2; virtual;
    procedure SetBulletPosition(const Value: TVec2); virtual;
    function GetBulletRollAngle: TGeoFloat; virtual;
    procedure SetBulletRollAngle(const Value: TGeoFloat); virtual;
    procedure StartBulletMovement; virtual;
    procedure DoneBulletMovement; virtual;
    procedure StartBulletRoll; virtual;
    procedure DoneBulletRoll; virtual;
    procedure StopBullet; virtual;
    procedure PauseBullet; virtual;
    procedure ResumeBullet; virtual;
    procedure BulletStep(OldStep, NewStep: TBulletMovementStepData); virtual;
    procedure BulletProgress(deltaTime: Double); virtual;
  end;

  TBullet_Text = class(TBullet_Base)
  public
    Text: SystemString;
    TextSize: Integer;
    TextColor: TDEColor;

    constructor Create(AngleTransform_: TBullet_AngleTransform;
      Text_: SystemString; TextSize_: Integer; TextColor_: TDEColor;
      Pos_: TDEVec; Ang_, MoveSpeed_, RollSpeed_: TGeoFloat; Path_: TV2L);
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; InScene: Boolean); override;
  end;

  TBullet_Text_OverlapShadow = class(TBullet_Text)
  public
    constructor Create(AngleTransform_: TBullet_AngleTransform;
      Text_: SystemString; TextSize_: Integer; TextColor_: TDEColor;
      Pos_: TDEVec; Ang_, MoveSpeed_, RollSpeed_: TGeoFloat; Path_: TV2L);
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; InScene: Boolean); override;
  end;

  TBullet_Picture = class(TBullet_Base)
  public
    Picture: TCore_Object;
    Sour: TDERect;
    DestSize: TDEVec;
    Alpha: TDEFloat;
    Fit: Boolean;

    constructor Create(AngleTransform_: TBullet_AngleTransform;
      Picture_: TCore_Object; Sour_: TDERect; DestSize_: TDEVec; Alpha_: TDEFloat; Fit_: Boolean;
      Pos_: TDEVec; Ang_, MoveSpeed_, RollSpeed_: TGeoFloat; Path_: TV2L);
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; InScene: Boolean); override;
  end;

  TBullet_Picture_OverlapShadow = class(TBullet_Picture)
  public
    constructor Create(AngleTransform_: TBullet_AngleTransform;
      Picture_: TCore_Object; Sour_: TDERect; DestSize_: TDEVec; Alpha_: TDEFloat; Fit_: Boolean;
      Pos_: TDEVec; Ang_, MoveSpeed_, RollSpeed_: TGeoFloat; Path_: TV2L);
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; InScene: Boolean); override;
  end;

  TBullet_SequenceAnimation = class(TBullet_Base)
  public
    flag: Variant;
    Picture: TDETexture;
    CompleteTime: Double;
    Looped: Boolean;
    DestSize: TDEVec;
    Alpha: TDEFloat;
    Fit: Boolean;

    constructor Create(AngleTransform_: TBullet_AngleTransform;
      flag_: Variant; Picture_: TDETexture; CompleteTime_: Double; Looped_: Boolean; DestSize_: TDEVec; Alpha_: TDEFloat; Fit_: Boolean;
      Pos_: TDEVec; Ang_, MoveSpeed_, RollSpeed_: TGeoFloat; Path_: TV2L);
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; InScene: Boolean); override;
  end;

  TBullet_Pool_Decl = TBigList<TBullet_Base>;

  TBullet_Pool = class(TBullet_Pool_Decl)
  public
    constructor Create;
    destructor Destroy; override;
    procedure DoFree(var Data: TBullet_Base); override;
    procedure Progress(deltaTime: Double); virtual;
    procedure Render(D: TDrawEngine; InScene: Boolean); overload;
    procedure DebugRender(D: TDrawEngine; InScene: Boolean; boxColor: TDEColor); overload;
    function RenderBoxIsOverlap(box: TDERect): Boolean; overload;
    function RenderBoxIsOverlap(box, ignoreRegion: TDERect): Boolean; overload;
  end;

  TBulletPool = TBullet_Pool;

{$ENDREGION 'Bullet'}
{$REGION 'Sequence Animation'}
  TSequence_Animation_Base_Pool_Decl = TBigList<TSequenceAnimationBase>;
  TSequence_Animation_Play_Mode = (sapmLoop, sapmPlayOne);

  TSequenceAnimationBase = class(TCore_Object_Intermediate)
  private
    Ptr_QueueStruct__: TSequence_Animation_Base_Pool_Decl.PQueueStruct;
  protected
    Effect: TEffect;
    Owner: TDrawEngine;
    procedure Progress(deltaTime: Double);
  public
    Source: TCore_Object;
    Width: Integer;
    Height: Integer;
    Total: Integer;
    Column: Integer;
    CompleteTime: Double;
    PlayMode: TSequence_Animation_Play_Mode;
    OverAnimationSmoothTime: Double;
    flag: Variant;

    CurrentTime: Double;
    Last_Draw_Is_Used: Boolean;

    constructor Create(Owner_: TDrawEngine); virtual;
    destructor Destroy; override;

    function SequenceAnimationPlaying: Boolean;
    function GetOverAnimationSmoothAlpha(Alpha: TDEFloat): TDEFloat;
    function IsOver: Boolean;
    function SequenceIndex: Integer;
    function SequenceFrameRect: TDE4V;
    procedure LoadFromStream(stream: TCore_Stream);
    procedure SaveToStream(stream: TCore_Stream);
  end;

  TSequence_Animation_Base_Pool = class(TSequence_Animation_Base_Pool_Decl)
  public
    procedure DoFree(var Data: TSequenceAnimationBase); override;
  end;
{$ENDREGION 'Sequence Animation'}
{$REGION 'Particle'}

  TParticles_Pool_Decl = TBigList<TParticles>;

  TParticle_Data = record
    Source: TSequenceAnimationBase;
    Position: TDEVec;
    Direction: TDEVec;
    Speed: TDEFloat;
    radius: TDEFloat;
    Angle: TDEFloat;
    Alpha: TDEFloat;
    Acceleration: TDEFloat;
    CurrentTime: Double;
  end;

  TParticle_Data_Pool = TBigList<TParticle_Data>;

  TParticles = class(TCore_Object_Intermediate)
  private
    Ptr_QueueStruct__: TParticles_Pool_Decl.PQueueStruct;
    Effect: TEffect;
    Owner: TDrawEngine;
    Particle_Data_Buffer: TParticle_Data_Pool;
    PrepareParticleCount: Double;
    NoEnabledAutoFree: Boolean;
    LastDrawPosition: TDEVec;
    procedure Progress(deltaTime: Double);
  public
    SequenceTexture: TCore_Object;
    SequenceTextureCompleteTime: Double;
    MaxParticle: Integer;
    ParticleSize: TDEFloat;
    ParticleSizeMinScale: TDEFloat;
    ParticleSizeMaxScale: TDEFloat;
    MinAlpha: TDEFloat;
    MaxAlpha: TDEFloat;
    FireSource: TDERect;
    FireDirection: TDERect;
    MinSpeed: TDEFloat;
    MaxSpeed: TDEFloat;
    Acceleration: TDEFloat;
    RotationOfSecond: TDEFloat;
    GenSpeedOfPerSecond: Integer;
    LifeTime: Double;
    Enabled: Boolean;
    Visible: Boolean;

    constructor Create(Owner_: TDrawEngine); virtual;
    destructor Destroy; override;
    procedure MakeParticle();
    function VisibledParticle: NativeInt;
    procedure FinishAndDelayFree;
    procedure LoadFromStream(stream: TCore_Stream);
    procedure SaveToStream(stream: TCore_Stream);
  end;

  TTParticleClass = class of TParticles;

  TParticles_Pool = class(TParticles_Pool_Decl)
  public
    procedure DoFree(var Data: TParticles); override;
  end;
{$ENDREGION 'Particle'}
{$REGION 'Effect'}

  TEffect_Mode = (emSequenceAnimation, emParticle, emNo);

  TEffect = class(TCore_Object_Intermediate)
  public
    Owner: TDrawEngine;
    Mode: TEffect_Mode;
    Particle: TParticles;
    SequenceAnimation: TSequenceAnimationBase;
    SequenceAnimation_Width: TDEFloat;
    SequenceAnimation_Height: TDEFloat;
    SequenceAnimation_Angle: TDEFloat;
    SequenceAnimation_Alpha: TDEFloat;
    constructor Create(Owner_: TDrawEngine); virtual;
    destructor Destroy; override;
    procedure Reset;
    procedure LoadFromStream(stream: TCore_Stream);
    procedure SaveToStream(stream: TCore_Stream);
    procedure Draw(Pos: TDEVec);
    procedure DrawInScene(Pos: TDEVec);
  end;
{$ENDREGION 'Effect'}
{$REGION 'DrawEngine pool'}

  TDrawEngine_Pool_Data = record
    DrawEng: TDrawEngine;
    Bind_Obj: TCore_Object;
    LastActivted: TTimeTick;
    Ptr_QueueStruct__: Pointer;
  end;

  TDrawEngine_Pool_Data_List_Decl = TBigList<TDrawEngine_Pool_Data>;

  TDrawEngine_Pool_Data_List = class(TDrawEngine_Pool_Data_List_Decl)
  public
    procedure DoFree(var Data: TDrawEngine_Pool_Data); override;
  end;

  TDrawEngineClass = class of TDrawEngine;

  TDrawEnginePool = class(TCore_InterfacedObject_Intermediate, ICadencerProgressInterface)
  protected
    FCritical__: TCritical;
    FDrawEngineClass: TDrawEngineClass;
    FDrawEngine_Pool: TDrawEngine_Pool_Data_List;
    FPostProgress: TN_Progress_Tool;
    FCadEng: TCadencer;
    FLastDeltaTime: Double;
    FLastTriggerIsCheckThread: Boolean;
    procedure CadencerProgress(const deltaTime, newTime: Double);
  public
    constructor Create;
    destructor Destroy; override;

    procedure Clear;
    procedure ClearActivtedTimeOut(tick: TTimeTick);

    procedure Progress(deltaTime: Double); overload;
    function Progress(): Double; overload;

    property DrawEngineClass: TDrawEngineClass read FDrawEngineClass write FDrawEngineClass;

    function GetEng(const Bind_Obj: TCore_Object; const Draw: TDrawEngineInterface): TDrawEngine; overload;
    function GetEng(const Bind_Obj: TCore_Object): TDrawEngine; overload;
    function EngNum: NativeInt;

    { delay run support }
    property ProgressEngine: TN_Progress_Tool read FPostProgress;
    property ProgressPost: TN_Progress_Tool read FPostProgress;
    property PostProgress: TN_Progress_Tool read FPostProgress;
    property PostRun: TN_Progress_Tool read FPostProgress;
    property PostExecute: TN_Progress_Tool read FPostProgress;

    { Z.Cadencer engine }
    property CadencerEngine: TCadencer read FCadEng;
    property LastDeltaTime: Double read FLastDeltaTime;
  end;
{$ENDREGION 'DrawEngine pool'}
{$REGION 'Expression'}

  TDrawTextExpressionRunTime = class(TOpCustomRunTime)
  private
    function cc(v: Variant): TDEFloat;
    function oprt_size(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_id(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_line(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_box_rgba(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_rgba(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_bgra(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_red(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_green(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_blue(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_alpha(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_r(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_g(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_b(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_a(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_BK_rgba(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_BK_bgra(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_BK_red(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_BK_green(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_BK_blue(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_BK_alpha(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_BK_r(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_BK_g(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_BK_b(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
    function oprt_BK_a(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
  protected
    Size: PDEFloat;
    COLOR, BK_COLOR: PDEColor;
    ID: PInteger;
    BOX_COLOR: PDEColor;
    BOX_Line: PDEFloat;
    constructor CustomCreate(maxHashLen: Integer); override;
    destructor Destroy; override;
    procedure PrepareRegistation; override;
  end;

  TDrawTextExpressionRunTimeClass = class of TDrawTextExpressionRunTime;
{$ENDREGION 'Expression'}
{$REGION 'DrawEngine soft rasterization'}

  TSoftRaster_TextCoordinate = record
    C: SystemChar;
    DrawBox, BoundBox: TV2R4;
  end;

  TSoftRaster_TextCoordinate_List = TGenericsList<TSoftRaster_TextCoordinate>;

  TDrawEngine_Raster = class(TDrawEngineInterface)
  private
    FMemory: TDETexture;
    FWorkRaster: TMRaster;
    FUsedAgg: Boolean;
    FEngine: TDrawEngine;
    FFreeEngine: Boolean;
    FTextCoordinates: TSoftRaster_TextCoordinate_List;

    function DEColor2RasterColor(const COLOR: TDEColor): TRasterColor; overload;
    function DEColor2RasterColor(const COLOR: TDEColor; const Alpha: Byte): TRasterColor; overload;
  public
    constructor Create; virtual;
    destructor Destroy; override;
    procedure SetSize(r: TDERect); override;
    procedure SetLineWidth(w: TDEFloat); override;
    procedure DrawDotLine(pt1, pt2: TDEVec; COLOR: TDEColor); override;
    procedure DrawLine(pt1, pt2: TDEVec; COLOR: TDEColor); override;
    procedure DrawRect(r: TDERect; Angle: TDEFloat; COLOR: TDEColor); override;
    procedure FillRect(r: TDERect; Angle: TDEFloat; COLOR: TDEColor); override;
    procedure DrawEllipse(r: TDERect; COLOR: TDEColor); override;
    procedure FillEllipse(r: TDERect; COLOR: TDEColor); override;
    procedure FillPolygon(PolygonBuff: TArrayVec2; COLOR: TDEColor); override;
    procedure DrawText(Shadow: Boolean; Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat); override;
    procedure DrawPicture(Shadow: Boolean; t: TCore_Object; Sour, Dest: TDE4V; Alpha: TDEFloat); override;
    procedure Flush; override;
    procedure ResetState; override;
    procedure BeginDraw; override;
    procedure EndDraw; override;
    function CurrentScreenSize: TDEVec; override;
    function GetTextSize(const Text: SystemString; Size: TDEFloat): TDEVec; override;
    function GetTextInkSize(const Text: SystemString; Size: TDEFloat): TDEVec; override;
    function GetTextInkTop(const Text: SystemString; Size: TDEFloat): TDEFloat; override;
    function ReadyOK: Boolean; override;
  public
    property Memory: TDETexture read FMemory;
    property UsedAgg: Boolean read FUsedAgg write FUsedAgg;
    function Engine: TDrawEngine;
    procedure SetWorkMemory(m: TMRaster);
    property TextCoordinate: TSoftRaster_TextCoordinate_List read FTextCoordinates;
  end;
{$ENDREGION 'DrawEngine soft rasterization'}
{$REGION 'DeflectionPolygonListRenderer'}

  TDeflectionPolygonListRenderer = class(TDeflectionPolygonList)
  public
    Critical: TCritical;
    RendererConfigure: THashTextEngine;

    constructor Create;
    destructor Destroy; override;
    // rebuild configure
    procedure RebuildConfigure(clear_: Boolean); overload;
    procedure RebuildConfigure; overload;
    procedure BuildRendererConfigure(FileName: SystemString); overload;
    procedure BuildRendererConfigure(stream: TCore_Stream); overload;
    // save
    procedure SaveRendererConfigure(stream: TCore_Stream); overload;
    procedure SaveRendererConfigure(FileName: SystemString); overload;
    // load
    procedure LoadRendererConfigure(stream: TCore_Stream); overload;
    procedure LoadRendererConfigure(FileName: SystemString); overload;
    // render
    procedure Render(D: TDrawEngine; Dest: TDERect; InScene: Boolean);
  end;
{$ENDREGION 'DeflectionPolygonListRenderer'}
{$REGION 'Text'}

  TScroll_Text_Data_Source = class;
  TScroll_Text_Data_Source_Pool_Decl = TBigList<TScroll_Text_Data_Source>;

  TScroll_Text_Data_Source = class(TCore_Object)
  private
    Ptr_QueueStruct__: TScroll_Text_Data_Source_Pool_Decl.PQueueStruct;
  public
    Forever: Boolean;
    LifeTime: Double;
    TextSize: Integer;
    TextColor: TDEColor;
    BKColor: TDEColor;
    Text: SystemString;
    Tag: TCore_Object;
    constructor Create;
    destructor Destroy; override;
  end;

  TScroll_Text_Data_Source_Pool = class(TScroll_Text_Data_Source_Pool_Decl)
  public
    procedure DoFree(var Data: TScroll_Text_Data_Source); override;
  end;

  TText_Size_Cache_Pool = TString_Big_Hash_Pair_Pool<TVec2>;
  TDArraySegmentionText_Cache_Pool_Decl = TCritical_String_Big_Hash_Pair_Pool<TDArraySegmentionText>;

  TDArraySegmentionText_Cache_Pool = class(TDArraySegmentionText_Cache_Pool_Decl)
  public
    procedure DoFree(var Key: SystemString; var Value: TDArraySegmentionText); override;
  end;

{$ENDREGION 'Text'}
{$REGION 'DrawEngine'}

  TDrawEngine = class(TCore_InterfacedObject_Intermediate, ICadencerProgressInterface)
  protected
    FRasterization: TDrawEngine_Raster; // build-in rasteriztion output
    FDrawInterface: TDrawEngineInterface; // external output
    FDrawCommand: TDrawQueue;
    FDrawExecute: TDrawExecute;
    FMinimize_Metric: TGeoFloat;
    FCommandCounter: Integer;
    FPerformaceCounter: Cardinal;
    FLastPerformaceTime: TTimeTick;
    FFrameCounterOfPerSec: Double;
    FCommandCounterOfPerSec: Double;
    FWidth, FHeight: TDEFloat;
    FLastDeltaTime, FLastNewTime: Double;
    FViewOptions: TDViewerOptions;
    FScroll_Text_Offset: TDEVec;
    FScroll_Text_Direction: TScroll_Text_Direction;
    FLast_Draw_Info: SystemString;
    FFPS_Addional_Info: SystemString;
    FTextSizeCache: TText_Size_Cache_Pool;
    { centre text by its ink box rather than its cell box; off by default so
      that every existing layout stays exactly where it was }
    FTextAlignByInk: Boolean;
    { align the ink top of a draw to the rect top instead of the cell top }
    FTextTopByInk: Boolean;
    FMaxScrollText: Integer;
    FScroll_Text_Pool: TScroll_Text_Data_Source_Pool;
    FDownPT, FMovePT, FUpPT: TDEVec;
    FLastAcceptDownUI: TDrawEngine_UIBase;
    FUI_Pool: TDrawEngine_UI_Pool;
    FSequence_Animation_Pool: TSequence_Animation_Base_Pool;
    FParticles_Pool: TParticles_Pool;
    FLastDynamicSeqenceFlag: Cardinal;

    // post tech
    FCadencerEng: TCadencer;
    FPostProgress: TN_Progress_Tool;

    // base state
    FFPS_Info_Offset: TDEVec;
    FFPSFontSize: TDEFloat;
    FFPSFontColor: TDEColor;
    FScreenFrameColor: TDEColor;
    FScreenFrameSize: TDEFloat;

    // texture state
    FTextureLibrary: THashObjectList;
    FOnGetTexture: TGetTexture;
    FDefaultTexture: TDETexture;
    FPictureFlushInfo: TTextureOutputStateBuffer;
    FTextureOutputStateBox: TDERect;

    // user define
    FUserData: Pointer;
    FUserValue: Variant;
    FUserVariants: THashVariantList;
    FUserObjects: THashObjectList;
    FUserAutoFreeObjects: THashObjectList;

    procedure SetDrawInterface(const Value: TDrawEngineInterface);
    procedure DoFlush; virtual;

    function DoTapDown(x, y: TDEFloat): Boolean; virtual;
    function DoTapMove(x, y: TDEFloat): Boolean; virtual;
    function DoTapUp(x, y: TDEFloat): Boolean; virtual;

    function GetUserVariants: THashVariantList;
    function GetUserObjects: THashObjectList;
    function GetUserAutoFreeObjects: THashObjectList;

    { Z.Cadencer interface }
    procedure CadencerProgress(const deltaTime, newTime: Double);
  public
    Scale: TDEFloat;
    Offset: TDEVec;

    constructor Create;
    destructor Destroy; override;

    { minimize metric }
    property Minimize_Metric: TGeoFloat read FMinimize_Metric write FMinimize_Metric;
    { view options }
    property ViewOptions: TDViewerOptions read FViewOptions write FViewOptions;
    property View_Options: TDViewerOptions read FViewOptions write FViewOptions;
    property DrawOptions: TDViewerOptions read FViewOptions write FViewOptions;
    property Draw_Options: TDViewerOptions read FViewOptions write FViewOptions;
    property Options: TDViewerOptions read FViewOptions write FViewOptions;
    { text options }
    property Scroll_Text_Direction: TScroll_Text_Direction read FScroll_Text_Direction write FScroll_Text_Direction;
    property Scroll_Text_Offset: TDEVec read FScroll_Text_Offset write FScroll_Text_Offset;
    property LastDrawInfo: SystemString read FLast_Draw_Info;
    property Last_Draw_Info: SystemString read FLast_Draw_Info;
    property FPS_Addional_Info: SystemString read FFPS_Addional_Info write FFPS_Addional_Info;

    { coordinate: scene to screen }
    function SceneToScreen(pt: TDEVec): TDEVec; overload;
    function SceneToScreen(x, y: TDEFloat): TDEVec; overload;
    function SceneToScreen(r: TDE4V): TDE4V; overload;
    function SceneToScreen(r: TDERect): TDERect; overload;
    function SceneToScreen(r: TRectf): TRectf; overload;
    function SceneToScreen(r: TRect): TRect; overload;
    function SceneToScreen(r: TV2Rect4): TV2Rect4; overload;
    function SceneToScreen(buff: TArrayVec2): TArrayVec2; overload;
    { coordinate: screen to scene }
    function ScreenToScene(pt: TDEVec): TDEVec; overload;
    function ScreenToScene(x, y: TDEFloat): TDEVec; overload;
    function ScreenToScene(r: TDERect): TDERect; overload;
    function ScreenToScene(r: TRectf): TRectf; overload;
    function ScreenToScene(r: TRect): TRect; overload;
    function ScreenToScene(r: TDE4V): TDE4V; overload;
    function ScreenToScene(r: TV2Rect4): TV2Rect4; overload;
    function ScreenToScene(buff: TArrayVec2): TArrayVec2; overload;

    { camera rect }
    function GetCameraR: TDERect;
    procedure SetCameraR(const Value: TDERect);
    property CameraR: TDERect read GetCameraR write SetCameraR;
    { camera centre }
    function GetCamera_Centre: TDEVec;
    procedure SetCamera_Centre(const Value: TDEVec);
    property Camera_Centre: TDEVec read GetCamera_Centre write SetCamera_Centre;
    { camera box left-top }
    function GetCamera_LeftTop: TDEVec;
    procedure SetCamera_LeftTop(const Value: TDEVec);
    property Camera_LeftTop: TDEVec read GetCamera_LeftTop write SetCamera_LeftTop;
    { camera box right-bottom }
    function GetCamera_RightBottom: TDEVec;
    procedure SetCamera_RightBottom(const Value: TDEVec);
    property Camera_RightBottom: TDEVec read GetCamera_RightBottom write SetCamera_RightBottom;
    { camera scale }
    procedure ScaleCamera(f: TDEFloat);
    procedure ScaleCameraFromWheelDelta(WheelDelta: Integer);
    procedure ResetCamera();

    { state }
    property LastDeltaTime: Double read FLastDeltaTime;
    property LastNewTime: Double read FLastNewTime write FLastNewTime;
    function ReadyOK: Boolean;
    property FrameCounterOfPerSec: Double read FFrameCounterOfPerSec;
    property CommandCounterOfPerSec: Double read FCommandCounterOfPerSec;

    { screen }
    function ScreenCentreToScene: TDEVec;
    function ScreenRectToScene: TDERect;
    function ScreenRectV2: TDERect;
    property ScreenRect: TDERect read ScreenRectV2;
    property ScreenRectV20: TDERect read ScreenRectV2;
    property ScreenV2: TDERect read ScreenRectV2;
    function ScreenV2Rect4: TV2Rect4;
    property ScreenV4: TV2Rect4 read ScreenV2Rect4;
    procedure SetSize; overload;
    procedure SetSize(w, h: TDEFloat); overload;
    procedure SetSize(siz: TDEVec); overload;
    procedure SetSize(raster: TMRaster); overload;
    procedure SetSizeAndOffset(r: TDERect); overload;
    property Width: TDEFloat read FWidth;
    property Height: TDEFloat read FHeight;
    function Screen_Size_Vec: TDEVec;
    property Size_Vec: TDEVec read Screen_Size_Vec;
    function SceneWidth: TDEFloat;
    function SceneHeight: TDEFloat;
    function Scene_Size_Vec: TDEVec;
    function Compute_Screen_Box(siz, SPos: TDEVec): TDERect;
    function Compute_Scale_Position_Box(sour_box: TDERect; siz, SPos: TDEVec): TDERect;

    { draw buffer }
    procedure SetDrawBounds(w, h: TDEFloat); overload;
    procedure SetDrawBounds(siz: TDEVec); overload;
    procedure SetDrawBounds(r: TDERect); overload;
    procedure SetDrawBounds(r: TRectf); overload;

    { compute text }
    procedure ClearTextCache;
    function Compute_Text_Scale_Position_Box(box: TDERect; Text_: SystemString; TextSize: TDEFloat; SPos: TDEVec): TDERect;
    function GetTextSize(const t: SystemString; Size: TDEFloat): TDEVec; overload;
    { visible coverage of the text, without the font leading; InkTop optionally
      receives the offset from the drawn origin down to the first ink row }
    function GetTextInkSize(const Text: SystemString; Size: TDEFloat): TDEVec; overload;
    function GetTextSize(const buff: TDSegmentionLine): TDEVec; overload;
    function GetTextSize(const buff: TDArraySegmentionText): TDEVec; overload;
    function GetTextSizeR(const Text: SystemString; Size: TDEFloat): TDERect; overload;
    function GetTextSizeR(const buff: TDArraySegmentionText): TDERect; overload;
    function ComputeScaleTextSize(const t: SystemString; Size: TDEFloat; MaxSiz: TDEVec): TDEFloat;
    { distance from the drawn origin down to the first ink row of the text }
    function GetTextInkTop(const Text: SystemString; Size: TDEFloat): TDEFloat;
    { top left corner a centred draw must use so that the ink of Text lands in
      the middle of nr; leaves the cell box of the caller untouched }
    function InkOrderPoint(nr: TDERect; const Text: SystemString; Size: TDEFloat): TDEVec;


    { when set, DrawText with center = true aligns the ink box, not the cell box }
    property TextAlignByInk: Boolean read FTextAlignByInk write FTextAlignByInk;
    { when set, a draw without center lands its first ink row on the rect top }
    property TextTopByInk: Boolean read FTextTopByInk write FTextTopByInk;

    { scroll text and UI }
    property MaxScrollText: Integer read FMaxScrollText write FMaxScrollText;
    procedure ClearScrollText;
    function PostScrollText(LifeTime: Double; Text_: SystemString; Size: Integer; COLOR, BK: TDEColor): TScroll_Text_Data_Source; overload;
    function PostScrollText(LifeTime: Double; Text_: SystemString; Size: Integer; COLOR: TDEColor): TScroll_Text_Data_Source; overload;
    function PostScrollText(Tag: TCore_Object; LifeTime: Double; Text_: SystemString; Size: Integer; COLOR, BK: TDEColor): TScroll_Text_Data_Source; overload;
    function PostScrollText(Tag: TCore_Object; LifeTime: Double; Text_: SystemString; Size: Integer; COLOR: TDEColor): TScroll_Text_Data_Source; overload;
    function GetLastPostScrollText: SystemString;

    procedure ClearUI;
    procedure AllUINoVisibled;
    function TapDown(x, y: TDEFloat): Boolean;
    function TapMove(x, y: TDEFloat): Boolean;
    function TapUp(x, y: TDEFloat): Boolean;

    { shadow }
    procedure BeginCaptureShadow(const ScreenOffsetVec: TDEVec; const Alpha: TDEFloat); overload;
    procedure BeginCaptureShadow(const ScreenOffsetVec: TDEVec; const Alpha: TDEFloat; ShadowSIGMA: TGeoFloat; ShadowSigmaGaussianKernelFactor: Integer); overload;
    procedure EndCaptureShadow;
    function CaptureShadow: Boolean;
    function LastCaptureScreenShadowOffsetVec: TDEVec;
    function LastCaptureScreenShadowAlpha: TDEFloat;

    { compute clip rect }
    function ScreenRectInScreen(r: TDERect): Boolean; overload;
    function ScreenRectInScreen(r: TV2Rect4): Boolean; overload;
    function SceneRectInScreen(r: TDERect): Boolean; overload;
    function SceneRectInScreen(r: TV2Rect4): Boolean; overload;

    { custom draw }
    procedure DrawUserCustom(const OnDraw: TCustomDraw_Method; const UserData: Pointer; const UserObject: TCore_Object);

    { draw geometry: array vec2 line }
    procedure DrawOutSideSmoothArrayLine(DotLine: Boolean; arry: TArrayVec2; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
    procedure DrawOutSideSmoothArrayLineInScene(DotLine: Boolean; arry: TArrayVec2; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
    procedure DrawInSideSmoothArrayLine(DotLine: Boolean; arry: TArrayVec2; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
    procedure DrawInSideSmoothArrayLineInScene(DotLine: Boolean; arry: TArrayVec2; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
    procedure DrawArrayLine(arry: TArrayVec2; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawArrayLineInScene(arry: TArrayVec2; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawOutSideSmoothPL(DotLine: Boolean; pl: TV2L; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
    procedure DrawOutSideSmoothPLInScene(DotLine: Boolean; pl: TV2L; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
    procedure DrawInSideSmoothPL(DotLine: Boolean; pl: TV2L; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
    procedure DrawInSideSmoothPLInScene(DotLine: Boolean; pl: TV2L; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
    procedure DrawPL(DotLine: Boolean; pl: TV2L; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawPLInScene(DotLine: Boolean; pl: TV2L; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawPL(pl: TV2L; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawPLInScene(pl: TV2L; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawPLInScene(pl: TV2L; ClosedLine: Boolean; opt: TPolyDrawOption); overload;
    procedure DrawPolyInScene(Poly: TDeflectionPolygon; ClosedLine: Boolean; opt: TPolyDrawOption);
    procedure DrawPolyExpandInScene(Poly: TDeflectionPolygon; ExpandDistance: TDEFloat; ClosedLine: Boolean; opt: TPolyDrawOption);
    procedure DrawTriangle(DotLine: Boolean; const t: TTriangle; COLOR: TDEColor; LineWidth: TDEFloat; DrawCentre: Boolean); overload;
    procedure DrawTriangle(DotLine: Boolean; const t: TTriangleList; COLOR: TDEColor; LineWidth: TDEFloat; DrawCentre: Boolean); overload;
    procedure DrawTriangleInScene(DotLine: Boolean; const t: TTriangle; COLOR: TDEColor; LineWidth: TDEFloat; DrawCentre: Boolean); overload;
    procedure DrawTriangleInScene(DotLine: Boolean; const t: TTriangleList; COLOR: TDEColor; LineWidth: TDEFloat; DrawCentre: Boolean); overload;

    { draw dotline }
    procedure DrawDotLine(pt1, pt2: TDEVec; COLOR: TDEColor; LineWidth: TDEFloat);
    procedure DrawDotLineInScene(pt1, pt2: TDEVec; COLOR: TDEColor; LineWidth: TDEFloat);

    { draw line }
    procedure DrawLine(pt1, pt2: TDEVec; COLOR: TDEColor; LineWidth: TDEFloat);
    procedure DrawLineInScene(pt1, pt2: TDEVec; COLOR: TDEColor; LineWidth: TDEFloat);

    { draw corner }
    procedure DrawCorner(box: TV2Rect4; COLOR: TDEColor; BoundLineLength, LineWidth: TDEFloat); overload;
    procedure DrawCorner(box: TDERect; COLOR: TDEColor; BoundLineLength, LineWidth: TDEFloat); overload;
    procedure DrawCornerInScene(box: TV2Rect4; COLOR: TDEColor; BoundLineLength, LineWidth: TDEFloat); overload;
    procedure DrawCornerInScene(box: TDERect; COLOR: TDEColor; BoundLineLength, LineWidth: TDEFloat); overload;

    { draw DE4V rect }
    procedure DrawDE4V(D: TDE4V; COLOR: TDEColor; LineWidth: TDEFloat);
    procedure DrawDE4VInScene(D: TDE4V; COLOR: TDEColor; LineWidth: TDEFloat);

    { draw screen point }
    procedure DrawScreenPoint(pt: TDEVec; COLOR: TDEColor; LineWidth: TDEFloat);
    procedure DrawScreenPointInScene(pt: TDEVec; COLOR: TDEColor; LineWidth: TDEFloat);

    { draw point }
    procedure DrawCross(pt: TDEVec; COLOR: TDEColor; LineLength, LineWidth: TDEFloat);
    procedure DrawPoint(pt: TDEVec; COLOR: TDEColor; LineLength, LineWidth: TDEFloat);
    procedure DrawPointInScene(pt: TDEVec; COLOR: TDEColor; LineLength, LineWidth: TDEFloat);
    procedure DrawDotLinePoint(pt: TDEVec; COLOR: TDEColor; LineLength, LineWidth: TDEFloat);
    procedure DrawDotLinePointInScene(pt: TDEVec; COLOR: TDEColor; LineLength, LineWidth: TDEFloat);

    procedure DrawArrayVec2(arry: TArrayVec2; COLOR: TDEColor; LineLength, LineWidth: TDEFloat);
    procedure DrawArrayVec2InScene(arry: TArrayVec2; COLOR: TDEColor; LineLength, LineWidth: TDEFloat);

    { draw box }
    procedure DrawBox(box: TV2Rect4; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawBoxInScene(box: TV2Rect4; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawBox(r: TDERect; axis: TDEVec; Angle: TDEFloat; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawBoxInScene(r: TDERect; axis: TDEVec; Angle: TDEFloat; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawBox(r: TDERect; Angle: TDEFloat; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawBoxInScene(r: TDERect; Angle: TDEFloat; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawBox(r: TDERect; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawBoxInScene(r: TDERect; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawLabelBox(lab: SystemString; labSiz: TDEFloat; labColor: TDEColor; box: TDERect; boxColor: TDEColor; boxLineWidth: TDEFloat);
    procedure DrawLabelBoxInScene(lab: SystemString; labSiz: TDEFloat; labColor: TDEColor; box: TDERect; boxColor: TDEColor; boxLineWidth: TDEFloat);

    { draw dot line box }
    procedure DrawDotLineBox(box: TV2Rect4; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawDotLineBoxInScene(box: TV2Rect4; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawDotLineBox(r: TDERect; axis: TDEVec; Angle: TDEFloat; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawDotLineBox(r: TDERect; Angle: TDEFloat; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawDotLineBoxInScene(r: TDERect; axis: TDEVec; Angle: TDEFloat; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawDotLineBox(r: TDERect; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawDotLineBoxInScene(r: TDERect; COLOR: TDEColor; LineWidth: TDEFloat); overload;

    { fill box }
    procedure FillBox(); overload;
    procedure FillBox(box: TV2Rect4); overload;
    procedure FillBox(box: TDERect); overload;
    procedure FillBox(box: TV2Rect4; COLOR: TDEColor); overload;
    procedure FillBoxInScene(box: TV2Rect4; COLOR: TDEColor); overload;
    procedure FillBox(r: TDERect; Angle: TDEFloat; COLOR: TDEColor); overload;
    procedure FillBoxInScene(r: TDERect; Angle: TDEFloat; COLOR: TDEColor); overload;
    procedure FillBox(r: TDERect; COLOR: TDEColor); overload;
    procedure FillBoxInScene(r: TDERect; COLOR: TDEColor); overload;

    { draw ellipse }
    procedure DrawEllipse(pt: TDEVec; radius: TDEFloat; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawEllipse(pt: TDEVec; radius: TDEFloat; COLOR: TDEColor); overload;
    procedure DrawEllipse(r: TDERect; COLOR: TDEColor); overload;
    procedure DrawEllipse(r: TDERect; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawEllipseInScene(pt: TDEVec; radius: TDEFloat; COLOR: TDEColor; LineWidth: TDEFloat); overload;
    procedure DrawEllipseInScene(pt: TDEVec; radius: TDEFloat; COLOR: TDEColor); overload;
    procedure DrawEllipseInScene(r: TDERect; COLOR: TDEColor); overload;
    procedure DrawEllipseInScene(r: TDERect; COLOR: TDEColor; LineWidth: TDEFloat); overload;

    { fill ellipse }
    procedure FillEllipse(pt: TDEVec; radius: TDEFloat; COLOR: TDEColor); overload;
    procedure FillEllipse(r: TDERect; COLOR: TDEColor); overload;
    procedure FillEllipseInScene(pt: TDEVec; radius: TDEFloat; COLOR: TDEColor); overload;
    procedure FillEllipseInScene(r: TDERect; COLOR: TDEColor); overload;

    { fill and draw a polygon }
    procedure FillPolygon(PolygonBuff: TArrayVec2; COLOR: TDEColor);
    procedure FillPolygonInScene(PolygonBuff: TArrayVec2; COLOR: TDEColor);
    procedure DrawPolygon(PolygonBuff: TArrayVec2; COLOR: TDEColor; LineWidth: TDEFloat);
    procedure DrawPolygonInScene(PolygonBuff: TArrayVec2; COLOR: TDEColor; LineWidth: TDEFloat);
    procedure DrawPolygonDotLine(PolygonBuff: TArrayVec2; COLOR: TDEColor; LineWidth: TDEFloat);
    procedure DrawPolygonDotLineInScene(PolygonBuff: TArrayVec2; COLOR: TDEColor; LineWidth: TDEFloat);

    { draw text }
    class function RebuildTextColor(Text: SystemString; ts: TTextStyle;
      TextDecl_prefix_, TextDecl_postfix_,
      Comment_prefix_, Comment_postfix_,
      Number_prefix_, Number_postfix_,
      Symbol_prefix_, Symbol_postfix_,
      Ascii_prefix_, Ascii_postfix_: SystemString): SystemString;
    class function RebuildNumAndWordColor(Text: SystemString;
      Number_prefix_, Number_postfix_: SystemString;
      Ascii_matched_, Ascii_replace_: array of SystemString): SystemString;
    class function RebuildNumColor(Text: SystemString; Number_prefix_, Number_postfix_: SystemString): SystemString;
    { draw background and text }
    function Draw_BK_Text(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function Draw_BK_Text(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean): TV2Rect4; overload;
    function Draw_BK_Text(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4; overload;
    function Draw_BK_Text(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScreenPt: TDEVec): TV2Rect4; overload;
    function Draw_BK_Text(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScreenPt: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function Draw_BK_Text(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor): TV2Rect4; overload;
    function Draw_BK_Text_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4; overload;
    function Draw_BK_Text_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function Draw_BK_Text_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4; overload;
    function Draw_BK_Text_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean): TV2Rect4; overload;
    function Draw_BK_Text_L(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScreenPt: TDEVec): TV2Rect4; overload;
    function Draw_BK_Text_L(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScreenPt: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function Draw_BK_Text_L(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor): TV2Rect4; overload;
    function Draw_BK_Text_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4; overload;
    function Draw_BK_Text_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function Draw_BK_Text_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4; overload;
    function Draw_BK_Text_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean): TV2Rect4; overload;
    function Draw_BK_Text_R(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScreenPt: TDEVec): TV2Rect4; overload;
    function Draw_BK_Text_R(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScreenPt: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function Draw_BK_Text_R(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor): TV2Rect4; overload;
    { draw background text in scene }
    function Draw_BK_TextInScene(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function Draw_BK_TextInScene(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean): TV2Rect4; overload;
    function Draw_BK_TextInScene(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScenePos: TDEVec): TV2Rect4; overload;
    function Draw_BK_TextInScene(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScenePos: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function Draw_BK_TextInScene(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor): TV2Rect4; overload;
    function Draw_BK_TextInScene_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function Draw_BK_TextInScene_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean): TV2Rect4; overload;
    function Draw_BK_TextInScene_L(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScenePos: TDEVec): TV2Rect4; overload;
    function Draw_BK_TextInScene_L(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScenePos: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function Draw_BK_TextInScene_L(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor): TV2Rect4; overload;
    function Draw_BK_TextInScene_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function Draw_BK_TextInScene_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean): TV2Rect4; overload;
    function Draw_BK_TextInScene_R(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScenePos: TDEVec): TV2Rect4; overload;
    function Draw_BK_TextInScene_R(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScenePos: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function Draw_BK_TextInScene_R(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor): TV2Rect4; overload;
    { draw text }
    function DrawText(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function DrawText(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean): TV2Rect4; overload;
    function DrawText(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4; overload;
    function DrawText(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScreenPt: TDEVec): TV2Rect4; overload;
    function DrawText(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScreenPt: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function DrawText(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR: TDEColor): TV2Rect4; overload;
    function DrawText_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4; overload;
    function DrawText_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function DrawText_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4; overload;
    function DrawText_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean): TV2Rect4; overload;
    function DrawText_L(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScreenPt: TDEVec): TV2Rect4; overload;
    function DrawText_L(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScreenPt: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function DrawText_L(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR: TDEColor): TV2Rect4; overload;
    function DrawText_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4; overload;
    function DrawText_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function DrawText_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4; overload;
    function DrawText_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean): TV2Rect4; overload;
    function DrawText_R(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScreenPt: TDEVec): TV2Rect4; overload;
    function DrawText_R(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScreenPt: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function DrawText_R(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR: TDEColor): TV2Rect4; overload;
    { draw text in scene }
    function DrawTextInScene(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function DrawTextInScene(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean): TV2Rect4; overload;
    function DrawTextInScene(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScenePos: TDEVec): TV2Rect4; overload;
    function DrawTextInScene(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScenePos: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function DrawTextInScene(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR: TDEColor): TV2Rect4; overload;
    function DrawTextInScene_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function DrawTextInScene_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean): TV2Rect4; overload;
    function DrawTextInScene_L(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScenePos: TDEVec): TV2Rect4; overload;
    function DrawTextInScene_L(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScenePos: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function DrawTextInScene_L(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR: TDEColor): TV2Rect4; overload;
    function DrawTextInScene_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function DrawTextInScene_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean): TV2Rect4; overload;
    function DrawTextInScene_R(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScenePos: TDEVec): TV2Rect4; overload;
    function DrawTextInScene_R(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScenePos: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function DrawTextInScene_R(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR: TDEColor): TV2Rect4; overload;
    { draw order text }
    function DrawSegmentionText_L(const buff: TDArraySegmentionText; pt: TDEVec; RotateVec: TDEVec; Angle: TDEFloat; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4; overload;
    function DrawSegmentionText_L(const buff: TDArraySegmentionText; pt: TDEVec; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function DrawSegmentionText_L(const buff: TDArraySegmentionText; pt: TDEVec): TV2Rect4; overload;
    function DrawSegmentionText_R(const buff: TDArraySegmentionText; pt: TDEVec; RotateVec: TDEVec; Angle: TDEFloat; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4; overload;
    function DrawSegmentionText_R(const buff: TDArraySegmentionText; pt: TDEVec; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function DrawSegmentionText_R(const buff: TDArraySegmentionText; pt: TDEVec): TV2Rect4; overload;
    { draw order text in scene }
    function DrawSegmentionTextInScene_L(const buff: TDArraySegmentionText; pt: TDEVec; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function DrawSegmentionTextInScene_L(const buff: TDArraySegmentionText; pt: TDEVec): TV2Rect4; overload;
    function DrawSegmentionTextInScene_R(const buff: TDArraySegmentionText; pt: TDEVec; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4; overload;
    function DrawSegmentionTextInScene_R(const buff: TDArraySegmentionText; pt: TDEVec): TV2Rect4; overload;

    { draw tile texture }
    procedure DrawTile(t: TCore_Object; Sour: TDERect; Alpha: TDEFloat); overload;
    procedure DrawTile(t: TCore_Object); overload;
    { draw texture }
    procedure DrawPicture(t: TCore_Object; Sour, DestScreen: TDE4V; Alpha: TDEFloat); overload;
    procedure DrawPicture(t: TCore_Object; Sour: TDERect; DestScreen: TDE4V; Alpha: TDEFloat); overload;
    procedure DrawPicture(t: TCore_Object; Sour, DestScreen: TDERect; Alpha: TDEFloat); overload;
    procedure DrawPicture(t: TCore_Object; Sour: TDERect; destScreenPt: TDEVec; Angle, Alpha: TDEFloat); overload;
    procedure DrawPicture(t: TCore_Object; Sour, DestScreen: TDERect; Angle, Alpha: TDEFloat); overload;
    function DrawPicture(indentEndge: Boolean; t: TCore_Object; Sour, DestScreen: TDERect; Alpha: TDEFloat): TDERect; overload;
    { fit draw texture }
    procedure FitDrawPicture(t: TCore_Object; Sour, DestScreen: TDERect; Angle, Alpha: TDEFloat); overload;
    function FitDrawPicture(t: TCore_Object; Sour, DestScreen: TDERect; Alpha: TDEFloat): TDERect; overload;
    function FitDrawPicture(indentEndge: Boolean; t: TCore_Object; Sour, DestScreen: TDERect; Alpha: TDEFloat): TDERect; overload;
    { draw texture in scene }
    procedure DrawPictureInScene(t: TCore_Object; Sour, destScene: TDE4V; Alpha: TDEFloat); overload;
    procedure DrawPictureInScene(t: TCore_Object; Sour: TDERect; destScene: TDE4V; Alpha: TDEFloat); overload;
    procedure DrawPictureInScene(t: TCore_Object; destScene: TDE4V; Alpha: TDEFloat); overload;
    procedure DrawPictureInScene(t: TCore_Object; Sour, destScene: TDERect; Alpha: TDEFloat); overload;
    procedure DrawPictureInScene(t: TCore_Object; Sour: TDERect; destScenePt: TDEVec; Angle, Alpha: TDEFloat); overload;
    procedure DrawPictureInScene(t: TCore_Object; Sour, destScene: TDERect; Angle, Alpha: TDEFloat); overload;
    procedure DrawPictureInScene(t: TCore_Object; destScenePt: TDEVec; Width_, Height_, Angle, Alpha: TDEFloat); overload;
    function DrawPictureInScene(indentEndge: Boolean; t: TCore_Object; Sour, destScene: TDERect; Alpha: TDEFloat): TDERect; overload;
    { fit draw texture in scene }
    procedure FitDrawPictureInScene(t: TCore_Object; Sour, destScene: TDERect; Angle, Alpha: TDEFloat); overload;
    function FitDrawPictureInScene(t: TCore_Object; Sour, destScene: TDERect; Alpha: TDEFloat): TDERect; overload;
    function FitDrawPictureInScene(indentEndge: Boolean; t: TCore_Object; Sour, destScene: TDERect; Alpha: TDEFloat): TDERect; overload;
    { draw texture packing in scene }
    function DrawRectPackingInScene(rp: TRectPacking; destOffset: TDEVec; Alpha: TDEFloat; ShowBox: Boolean): TDERect;
    function DrawPicturePackingInScene(Input_: TMR_List; Margins: TDEFloat; destOffset: TDEVec; Alpha: TDEFloat; ShowBox: Boolean): TDERect; overload;
    function DrawPicturePackingInScene(Input_: TMR_List; Margins: TDEFloat; destOffset: TDEVec; Alpha: TDEFloat): TDERect; overload;
    function DrawPictureMatrixPackingInScene(Input_: TMR_2D_Matrix; Margins: TDEFloat; destOffset: TDEVec; Alpha: TDEFloat; ShowBox: Boolean): TDERect; overload;
    function DrawPictureMatrixPackingInScene(Input_: TMR_2D_Matrix; var output_: TMatrix_RectV2;
      Packing_Style_1, Packing_Style_2: TRectPacking_Style; Margins: TDEFloat; destOffset: TDEVec; Alpha: TDEFloat; ShowBox: Boolean): TDERect; overload;
    { draw text packing in scene }
    function DrawTextPackingInScene(Input_: TArrayPascalString; text_color: TDEColor; text_siz, Margins: TDEFloat; destOffset: TDEVec; ShowBox: Boolean): TDERect; overload;
    function DrawTextPackingInScene(Input_: TArrayPascalString; text_color: TDEColor; text_siz, Margins: TDEFloat; destOffset: TDEVec): TDERect; overload;

    { sequence animation }
    function CreateSequenceAnimation(stream: TCore_Stream): TSequenceAnimationBase; overload;
    function GetOrCreateSequenceAnimation(flag: Variant; t: TCore_Object): TSequenceAnimationBase;
    function SequenceAnimationPlaying(flag: Variant; t: TCore_Object): Boolean;
    function SequenceAnimationIsOver(flag: Variant; t: TCore_Object): Boolean;
    function ExistsSequenceAnimation(SA: TSequenceAnimationBase): Boolean;
    function GetNewSequenceFlag: Variant;
    { prototype: draw sequence texture }
    function ManualDrawSequenceTexture(flag: Variant; t: TCore_Object; TextureWidth, TextureHeight, Total, Column: Integer; CompleteTime: Double; Looped: Boolean;
      DestScreen: TDE4V; Alpha: TDEFloat): TSequenceAnimationBase; virtual;
    { draw sequence texture }
    function DrawSequenceTexture(flag: Variant; t: TCore_Object; TextureWidth, TextureHeight, Total, Column: Integer; CompleteTime: Double; Looped: Boolean;
      DestScreen: TDE4V; Alpha: TDEFloat): TSequenceAnimationBase; overload;
    function DrawSequenceTexture(flag: Variant; t: TDETexture; CompleteTime: Double; Looped: Boolean; DestScreen: TDE4V; Alpha: TDEFloat): TSequenceAnimationBase; overload;
    function DrawSequenceTexture(flag: Variant; t: TDETexture; CompleteTime: Double; Looped: Boolean; DestScreen: TDERect; Alpha: TDEFloat): TSequenceAnimationBase; overload;
    function DrawSequenceTexture(flag: Variant; t: TDETexture; CompleteTime: Double; DestScreen: TDE4V; Alpha: TDEFloat): TSequenceAnimationBase; overload;
    function FitDrawSequenceTexture(flag: Variant; t: TDETexture; CompleteTime: Double; Looped: Boolean; DestScreen: TDE4V; Alpha: TDEFloat): TDERect; overload;
    function FitDrawSequenceTexture(flag: Variant; t: TDETexture; CompleteTime: Double; Looped: Boolean; DestScreen: TDERect; Alpha: TDEFloat): TDERect; overload;
    function FitDrawSequenceTexture(indentEndge: Boolean; flag: Variant; t: TDETexture; CompleteTime: Double; Looped: Boolean; DestScreen: TDERect; Alpha: TDEFloat): TDERect; overload;
    procedure DrawSequenceTexture(SA: TSequenceAnimationBase; DestScreen: TDE4V; Alpha: TDEFloat); overload;
    { draw sequence texture in scene }
    function DrawSequenceTextureInScene(flag: Variant; t: TCore_Object; TextureWidth, TextureHeight, Total, Column: Integer; CompleteTime: Double; Looped: Boolean;
      destScene: TDE4V; Alpha: TDEFloat): TSequenceAnimationBase; overload;
    function DrawSequenceTextureInScene(flag: Variant; t: TDETexture; CompleteTime: Double; Looped: Boolean; destScene: TDE4V; Alpha: TDEFloat): TSequenceAnimationBase; overload;
    function DrawSequenceTextureInScene(flag: Variant; t: TDETexture; CompleteTime: Double; Looped: Boolean; destScene: TDERect; Alpha: TDEFloat): TSequenceAnimationBase; overload;
    function DrawSequenceTextureInScene(flag: Variant; t: TDETexture; CompleteTime: Double; destScene: TDE4V; Alpha: TDEFloat): TSequenceAnimationBase; overload;
    function FitDrawSequenceTextureInScene(flag: Variant; t: TDETexture; CompleteTime: Double; Looped: Boolean; destScene: TDE4V; Alpha: TDEFloat): TDERect; overload;
    function FitDrawSequenceTextureInScene(flag: Variant; t: TDETexture; CompleteTime: Double; Looped: Boolean; destScene: TDERect; Alpha: TDEFloat): TDERect; overload;
    function FitDrawSequenceTextureInScene(indentEndge: Boolean; flag: Variant; t: TDETexture; CompleteTime: Double; Looped: Boolean; destScene: TDERect; Alpha: TDEFloat): TDERect; overload;
    procedure DrawSequenceTextureInScene(SA: TSequenceAnimationBase; destScene: TDE4V; Alpha: TDEFloat); overload;

    { particles }
    function CreateParticles: TParticles; overload;
    function CreateParticles(stream: TCore_Stream): TParticles; overload;
    procedure DeleteParticles(p: TParticles);
    procedure FreeAndDeleteParticles(p: TParticles);
    procedure ClearParticles;
    function TotalParticleData: NativeInt;
    function ParticleCount: Integer;
    procedure DrawParticle(Particle: TParticles; DestScreen: TDEVec); overload;
    procedure DrawParticle(Particle: TParticles); overload;
    procedure DrawParticleInScene(Particle: TParticles; destScene: TDEVec); overload;
    procedure DrawParticleInScene(Particle: TParticles); overload;

    { texture IO }
    function GetTexture(TextureName: SystemString): TDETexture;
    function GetTextureName(t: TCore_Object): SystemString;
    class function NewTexture: TDETexture;

    { flush - thread }
    procedure PrepareTextureOutputState;
    procedure PrepareFlush(Seg_Info: TDSegmentionText_Draw_Info); overload;
    procedure PrepareFlush; overload;
    procedure ClearFlush;
    procedure Flush; overload;
    procedure Flush(Seg_Info: TDSegmentionText_Draw_Info); overload;
    procedure Flush(Prepare: Boolean); overload;
    procedure Flush(Prepare: Boolean; Seg_Info: TDSegmentionText_Draw_Info); overload;
    procedure CopyFlushTo(Dst: TDrawExecute);
    property PictureFlushInfo: TTextureOutputStateBuffer read FPictureFlushInfo;

    { Z.Cadencer progress }
    procedure Progress(deltaTime: Double); overload; virtual;

    { auto progress }
    function Progress(): Double; overload;

    { delay run support }
    property ProgressEngine: TN_Progress_Tool read FPostProgress;
    property ProgressPost: TN_Progress_Tool read FPostProgress;
    property PostProgress: TN_Progress_Tool read FPostProgress;
    property PostRun: TN_Progress_Tool read FPostProgress;
    property PostExecute: TN_Progress_Tool read FPostProgress;

    { Z.Cadencer engine }
    property CadencerEngine: TCadencer read FCadencerEng;

    { build-in rasterization }
    property Rasterization: TDrawEngine_Raster read FRasterization;
    { draw interface }
    property DrawInterface: TDrawEngineInterface read FDrawInterface write SetDrawInterface;
    procedure SetDrawInterfaceAsDefault;
    { clip stack, screen(device) coordinates, ordered inside the draw sequence }
    procedure PushClip(const r: TDERect); overload;
    procedure PushClip(x0, y0, x1, y1: TDEFloat); overload;
    procedure PopClip;
    procedure ResetClip;
    { draw sequence }
    property DrawCommand: TDrawQueue read FDrawCommand;
    property DrawExecute: TDrawExecute read FDrawExecute;

    { misc }
    property FPS_Info_Offset: TDEVec read FFPS_Info_Offset write FFPS_Info_Offset;
    property FPSFontSize: TDEFloat read FFPSFontSize write FFPSFontSize;
    property FPSFontColor: TDEColor read FFPSFontColor write FFPSFontColor;
    property ScreenFrameColor: TDEColor read FScreenFrameColor write FScreenFrameColor;
    property EdgeColor: TDEColor read FScreenFrameColor write FScreenFrameColor;
    property ScreenFrameSize: TDEFloat read FScreenFrameSize write FScreenFrameSize;
    property EdgeSize: TDEFloat read FScreenFrameSize write FScreenFrameSize;

    { texture }
    property TextureLibrary: THashObjectList read FTextureLibrary;
    property OnGetTexture: TGetTexture read FOnGetTexture write FOnGetTexture;
    property DefaultTexture: TDETexture read FDefaultTexture;
    property TextureOutputStateBox: TDERect read FTextureOutputStateBox write FTextureOutputStateBox;

    { user variant }
    property UserVariants: THashVariantList read GetUserVariants;
    property UserObjects: THashObjectList read GetUserObjects;
    property UserAutoFreeObjects: THashObjectList read GetUserAutoFreeObjects;
    property UserData: Pointer read FUserData write FUserData;
    property UserValue: Variant read FUserValue write FUserValue;
  end;
{$ENDREGION 'DrawEngine'}
{$REGION 'TMRaster_Helper_'}

  TRasterHelper_ = class helper for TMRaster
  public
    function GetDrawEngine: TDrawEngine;
    property DrawEngine: TDrawEngine read GetDrawEngine;
  end;
{$ENDREGION 'TMRaster_Helper_'}
{$REGION 'Box_Instance'}

  TBox_Instance_Tool<T_: class> = class(TCore_Object_Intermediate)
  public type
    TBox_Instance = record
      box: TRectV2;
      Instance: T_;
    end;

    PBox_Instance = ^TBox_Instance;
    TBox_Instance_Array = array of TBox_Instance;
    TBox_Instance_Matrix = array of array of TBox_Instance;
  private
    FXBox, FYBox: Integer;
  public
    Matrix: TBox_Instance_Matrix;
    Buffer: array of PBox_Instance;
    constructor Create(XBox_, YBox_: Integer);
    destructor Destroy; override;
    procedure Reset(XBox_, YBox_: Integer; reset_Instance_: Boolean); overload;
    procedure Reset(Instance: T_); overload;
    procedure Reset(); overload;
    procedure Resize(Width, Height: TGeoFloat);
    property XBox: Integer read FXBox;
    property YBox: Integer read FYBox;
  end;
{$ENDREGION 'Box_Instance'}
{$REGION 'API'}


const
  NULLVec: TDEVec = (0, 0);
  ZeroVec: TDEVec = (0, 0);

function DrawPool(Bind_Obj: TCore_Object; Draw: TDrawEngineInterface): TDrawEngine; overload;
function DrawPool(Bind_Obj: TCore_Object): TDrawEngine; overload;
function DrawPool(): TDrawEnginePool; overload;
function DrawEnginePool(Bind_Obj: TCore_Object; Draw: TDrawEngineInterface): TDrawEngine; overload;
function DrawEnginePool(Bind_Obj: TCore_Object): TDrawEngine; overload;

function DEVec(x, y: TDEFloat): TDEVec; overload;
function DEVec(pt: TPointf): TDEVec; overload;
function DEColorInv(const COLOR: TDEColor): TDEColor; overload;
function DEColorInv(const r, g, b, a: TDEFloat): TDEColor; overload;
function DEColor(const r, g, b, a: TDEFloat): TDEColor; overload;
function DEColor(const r, g, b: TDEFloat): TDEColor; overload;
function DEColor(const C: TDEColor; const Alpha: TDEFloat): TDEColor; overload;
function DEColor(const C: TVec3; const Alpha: TDEFloat): TDEColor; overload;
function DEColor(const C: TVec4): TDEColor; overload;
function DEColor(const C: TVector3; const Alpha: TDEFloat): TDEColor; overload;
function DEColor(const C: TVector4): TDEColor; overload;
function DEColor(const C: TRasterColor): TDEColor; overload;
function DEColor(const C: TRasterColor; const Alpha: TDEFloat): TDEColor; overload;
function DEColor2RasterColor(const C: TDEColor): TRasterColor; {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}

function DColor2RColor(const C: TDEColor): TRasterColor; {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}
function RColor2DColor(const C: TRasterColor): TDEColor; {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}

function DEAlpha(C: TDEColor): TDEFloat; {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}
function DERect(const x, y, radius: TDEFloat): TDERect; overload;
function DERect(const x1, y1, x2, y2: TDEFloat): TDERect; overload;
function DERect(const p1, p2: T2DPoint): TDERect; overload;
function DERect(const x, y: TDEFloat; const p2: T2DPoint): TDERect; overload;
function DERect(const Rect: TRect): TDERect; overload;
function DERect(const Rect: TRectf): TDERect; overload;

function Interval2Delta(interval: Integer): Double; {$IFDEF INLINE_ASM}inline; {$ENDIF INLINE_ASM}

procedure FitScale(const Sour, Dest: TDERect; var outOffset: TDEVec; var outScale: TDEFloat); overload;
procedure FitScale(const Sour: TDERect; const DestWidth, DestHeight: TDEFloat; var outOffset: TDEVec; var outScale: TDEFloat); overload;
procedure FitScale(const Sour: TRectf; const DestWidth, DestHeight: TDEFloat; var outOffset: TDEVec; var outScale: TDEFloat); overload;
procedure FitScale(const Sour, Dest: TRectf; var outOffset: TDEVec; var outScale: TDEFloat); overload;
procedure FitScale(const sourWidth, sourHeight, DestWidth, DestHeight: TDEFloat; var outOffset: TDEVec; var outScale: TDEFloat); overload;
{$ENDREGION 'API'}
{$REGION 'SegmentionText'}
function Is_Segmention_Text(const s: SystemString): Boolean;
function ArraySegmentionTextToString(var buff: TDArraySegmentionText): TPascalString;
function Remove_Segmentation_Text(const s: U_String): U_String;
function Extract_Segmentation_Text_To_Single_Line(const s: U_String): U_StringArray;
function Extract_Segmention_Text(const s: TPascalString; Size: TDEFloat; COLOR, BK_COLOR: TDEColor; RT: TDrawTextExpressionRunTimeClass): TDArraySegmentionText;
function Get_Cache_Segmention_Text(const s: TPascalString; Size: TDEFloat; COLOR, BK_COLOR: TDEColor; RT: TDrawTextExpressionRunTimeClass): TDArraySegmentionText;
procedure FreeSegmentionText(var buff: TDArraySegmentionText);
function CopySegmentionText(buff: TDArraySegmentionText): TDArraySegmentionText;
{$ENDREGION 'SegmentionText'}


var
  Draw_Engine_Auto_Hook_Check_Thread: Boolean; // default is false
  DefaultTextureClass: TDETextureClass = TDETexture;
  EnginePool: TDrawEnginePool = nil;
  TexturePool: TDETexture_Pool = nil;
  FontPool: TFontRasterPool = nil;
  Null_Segmention_Text: TDArraySegmentionText;
  Segmention_Text_Cache_Pool: TDArraySegmentionText_Cache_Pool;

implementation

uses Math, Z.DFE, Z.Status;

var
  Hooked_OnCheckThreadSynchronize: TOn_Check_Thread_Synchronize;

procedure DoCheckThreadSynchronize();
begin
  if Assigned(Hooked_OnCheckThreadSynchronize) then
    begin
      try
          Hooked_OnCheckThreadSynchronize();
      except
      end;
    end;
  if Draw_Engine_Auto_Hook_Check_Thread then
      DrawPool().Progress;
end;

function DrawPool(Bind_Obj: TCore_Object; Draw: TDrawEngineInterface): TDrawEngine;
begin
  Result := EnginePool.GetEng(Bind_Obj, Draw);
end;

function DrawPool(Bind_Obj: TCore_Object): TDrawEngine;
begin
  Result := EnginePool.GetEng(Bind_Obj);
end;

function DrawPool(): TDrawEnginePool;
begin
  Result := EnginePool;
end;

function DrawEnginePool(Bind_Obj: TCore_Object; Draw: TDrawEngineInterface): TDrawEngine;
begin
  Result := EnginePool.GetEng(Bind_Obj, Draw);
end;

function DrawEnginePool(Bind_Obj: TCore_Object): TDrawEngine;
begin
  Result := EnginePool.GetEng(Bind_Obj);
end;

function DEVec(x, y: TDEFloat): TDEVec;
begin
  Result[0] := x;
  Result[1] := y;
end;

function DEVec(pt: TPointf): TDEVec;
begin
  Result[0] := pt.x;
  Result[1] := pt.y;
end;

function DEColorInv(const COLOR: TDEColor): TDEColor;
begin
  Result[0] := 1.0 - COLOR[0];
  Result[1] := 1.0 - COLOR[1];
  Result[2] := 1.0 - COLOR[2];
  Result[3] := COLOR[3];
end;

function DEColorInv(const r, g, b, a: TDEFloat): TDEColor;
begin
  Result[0] := 1.0 - r;
  Result[1] := 1.0 - g;
  Result[2] := 1.0 - b;
  Result[3] := a;
end;

function DEColor(const r, g, b, a: TDEFloat): TDEColor;
begin
  Result[0] := r;
  Result[1] := g;
  Result[2] := b;
  Result[3] := a;
end;

function DEColor(const r, g, b: TDEFloat): TDEColor;
begin
  Result[0] := r;
  Result[1] := g;
  Result[2] := b;
  Result[3] := 1.0;
end;

function DEColor(const C: TDEColor; const Alpha: TDEFloat): TDEColor;
begin
  Result := C;
  Result[3] := Alpha;
end;

function DEColor(const C: TVec3; const Alpha: TDEFloat): TDEColor;
begin
  Result[0] := C[0];
  Result[1] := C[1];
  Result[2] := C[2];
  Result[3] := Alpha;
end;

function DEColor(const C: TVec4): TDEColor;
begin
  Result[0] := C[0];
  Result[1] := C[1];
  Result[2] := C[2];
  Result[3] := C[3];
end;

function DEColor(const C: TVector3; const Alpha: TDEFloat): TDEColor;
begin
  Result[0] := C.buff[0];
  Result[1] := C.buff[1];
  Result[2] := C.buff[2];
  Result[3] := Alpha;
end;

function DEColor(const C: TVector4): TDEColor;
begin
  Result[0] := C.buff[0];
  Result[1] := C.buff[1];
  Result[2] := C.buff[2];
  Result[3] := C.buff[3];
end;

function DEColor(const C: TRasterColor): TDEColor;
begin
  RColor2F(C, Result[0], Result[1], Result[2], Result[3]);
end;

function DEColor(const C: TRasterColor; const Alpha: TDEFloat): TDEColor;
begin
  Result := DEColor(C);
  Result[3] := Alpha;
end;

function DEColor2RasterColor(const C: TDEColor): TRasterColor;
begin
  Result := RColorF(C[0], C[1], C[2], C[3]);
end;

function DColor2RColor(const C: TDEColor): TRasterColor;
begin
  Result := RColorF(C[0], C[1], C[2], C[3]);
end;

function RColor2DColor(const C: TRasterColor): TDEColor;
begin
  RColor2F(C, Result[0], Result[1], Result[2], Result[3]);
end;

function DEAlpha(C: TDEColor): TDEFloat;
begin
  Result := C[3];
end;

function DERect(const x, y, radius: TDEFloat): TDERect;
begin
  Result[0][0] := x - radius;
  Result[0][1] := y - radius;
  Result[1][0] := x + radius;
  Result[1][1] := y + radius;
end;

function DERect(const x1, y1, x2, y2: TDEFloat): TDERect;
begin
  Result[0][0] := x1;
  Result[0][1] := y1;
  Result[1][0] := x2;
  Result[1][1] := y2;
end;

function DERect(const p1, p2: T2DPoint): TDERect;
begin
  Result[0] := p1;
  Result[1] := p2;
end;

function DERect(const x, y: TDEFloat; const p2: T2DPoint): TDERect;
begin
  Result[0] := DEVec(x, y);
  Result[1] := p2;
end;

function DERect(const Rect: TRect): TDERect;
begin
  Result[0][0] := Rect.Left;
  Result[0][1] := Rect.Top;
  Result[1][0] := Rect.Right;
  Result[1][1] := Rect.Bottom;
end;

function DERect(const Rect: TRectf): TDERect;
begin
  Result[0][0] := Rect.Left;
  Result[0][1] := Rect.Top;
  Result[1][0] := Rect.Right;
  Result[1][1] := Rect.Bottom;
end;

function Interval2Delta(interval: Integer): Double;
begin
  Result := 1.0 / (1000.0 / interval);
end;

procedure FitScale(const Sour, Dest: TDERect; var outOffset: TDEVec; var outScale: TDEFloat);
var
  r: TDERect;
begin
  { compute scale }
  r := RectFit(Sour, Dest);
  outScale := RectWidth(r) / RectWidth(Sour);
  outOffset := r[0];
end;

procedure FitScale(const Sour: TDERect; const DestWidth, DestHeight: TDEFloat; var outOffset: TDEVec; var outScale: TDEFloat);
begin
  FitScale(Sour, DERect(0, 0, DestWidth, DestHeight), outOffset, outScale);
end;

procedure FitScale(const Sour: TRectf; const DestWidth, DestHeight: TDEFloat; var outOffset: TDEVec; var outScale: TDEFloat);
begin
  FitScale(DERect(Sour), DERect(0, 0, DestWidth, DestHeight), outOffset, outScale);
end;

procedure FitScale(const Sour, Dest: TRectf; var outOffset: TDEVec; var outScale: TDEFloat);
begin
  FitScale(DERect(Sour), DERect(Dest), outOffset, outScale);
end;

procedure FitScale(const sourWidth, sourHeight, DestWidth, DestHeight: TDEFloat; var outOffset: TDEVec; var outScale: TDEFloat);
begin
  FitScale(DERect(0, 0, sourWidth, sourHeight), DERect(0, 0, DestWidth, DestHeight), outOffset, outScale);
end;

function Is_Segmention_Text(const s: SystemString): Boolean;
var
  i: SystemChar;
  cc: Integer;
begin
  cc := 0;
  for i in s do
    if i = '|' then
        inc(cc);
  Result := (cc >= 2) and ((cc mod 2) = 0);
end;

function ArraySegmentionTextToString(var buff: TDArraySegmentionText): TPascalString;
var
  i, j: Integer;
begin
  Result := '';
  for j := Low(buff) to high(buff) do
    for i := Low(buff[j]) to high(buff[j]) do
        Result.Append(buff[j, i].Text);
end;

var
  { The style run parser runs on every caption, and since a run that does not
    parse is now drawn as text, failing is a normal outcome: "A | B | C" and
    "row 12 | " fail by design. Printing a status line per failure flooded the
    IDE and the console of the headless probes, one line per caption per frame.
    Turn this on while hunting a typo in a markup string. }
  Segmention_Text_Parse_Diagnostic: Boolean = False;

{ Declared ahead of Is_Segmentation_Run, which needs the real grammar to decide
  whether a pipe pair is markup; the body sits further down, next to the layout
  code that also uses it. }
function Parse_Segmention_TextSet(const order_s: SystemString; var o: TDSegmentionText; RT: TDrawTextExpressionRunTimeClass; var oprt: TDrawTextExpressionRunTime): Boolean; forward;

{ Tells whether the run between two pipe characters (positions a and b, both
  pointing at a '|') is a style declaration, i.e. markup that has to be removed
  from a plain text copy.

  The answer must be the one the layout side gets, otherwise measured text and
  drawn text disagree. It is therefore produced by the same parser:
    * an empty or blank run ("||", "|  |") is the "reset to caller style" form;
    * a run that is one of the four reset keywords is markup as well (the layout
      side consumes those before it ever calls the parser);
    * anything else is handed to Parse_Segmention_TextSet. A run such as
      "A | B | C" fails there and stays in the plain text.
  A hand written "contains an =" test was tried first and was wrong for
  "|color(1,0.5,0.5)|", which is valid markup without any '=' character. }
function Is_Segmentation_Run(const s: U_String; a, b: Integer; var oprt: TDrawTextExpressionRunTime): Boolean;
const
  cKey: array [0 .. 3] of string = ('default', 'nil', 'null', 'origin');
var
  i, k, ch, st, en, n, x: Integer;
  run: TPascalString;
  o: TDSegmentionText;
begin
  { Empty run: the reset form. }
  Result := True;
  st := a + 1;
  en := b - 1;
  while (st <= en) and (Ord(s.buff[st]) = Ord(' ')) do
      Inc(st);
  while (en >= st) and (Ord(s.buff[en]) = Ord(' ')) do
      Dec(en);
  if st > en then
      exit;

  run := '';
  for i := st to en do
      run.Append(s.buff[i]);

  for k := 0 to High(cKey) do
    begin
      if run.Len <> Length(cKey[k]) then
          continue;
      Result := True;
      for x := 1 to run.Len do
        begin
          ch := Ord(run[x]);
          if (ch >= Ord('A')) and (ch <= Ord('Z')) then
              Inc(ch, 32);
          if ch <> Ord(cKey[k][x]) then
            begin
              Result := False;
              break;
            end;
        end;
      if Result then
          exit;
    end;

  { Not a keyword: let the real parser decide. }
  FillChar(o, SizeOf(o), 0);
  Result := Parse_Segmention_TextSet(run, o, nil, oprt);
end;

function Remove_Segmentation_Text(const s: U_String): U_String;
var
  m64: TMem64;
  C: SystemChar;
  b: Boolean;
  i, pc, pidx: Integer;
  pipes: array of Integer;
  markup: array of Boolean;
  oprt: TDrawTextExpressionRunTime;

  procedure Emit(const Ch: SystemChar);
  begin
    if m64 <> nil then
        m64.Write(Ch, SizeOf(SystemChar))
    else
        Result.Append(Ch);
  end;

begin
  Result := '';
  m64 := nil;
  oprt := nil;
  try
    if s.L > 500 then
        m64 := TMem64.CustomCreate(s.L);

    { Pipe positions and, for each pipe, whether it belongs to a real style run.
      Only a marked pipe toggles the "inside markup" state; an unmarked pipe is a
      plain character, so "A | B | C" survives intact while "|r=1|red" still
      loses its declaration. Both this function and Extract_Segmention_Text ask
      Is_Segmentation_Run, so plain text and drawn text agree by construction. }
    SetLength(pipes, s.L + 1);
    SetLength(markup, s.L + 1);
    pc := 0;
    for i := 0 to s.L - 1 do
      if Ord(s.buff[i]) = Ord('|') then
        begin
          if pc <= High(pipes) then
            begin
              pipes[pc] := i;
              markup[pc] := False;
            end;
          Inc(pc);
        end;

    i := 0;
    while (i + 1 < pc) and (i + 1 <= High(pipes)) do
      begin
        if Is_Segmentation_Run(s, pipes[i], pipes[i + 1], oprt) then
          begin
            markup[i] := True;
            markup[i + 1] := True;
          end;
        Inc(i, 2);
      end;

    b := False;
    pidx := 0;
    for i := 0 to s.L - 1 do
      begin
        C := s.buff[i];
        if (pidx < pc) and (pidx <= High(pipes)) and (pipes[pidx] = i) then
          begin
            if markup[pidx] then
                b := not b
            else if not b then
                Emit(C);
            Inc(pidx);
          end
        else if not b then
            Emit(C);
      end;

    if m64 <> nil then
      begin
        Result.L := m64.Size div SizeOf(SystemChar);
        if Result.L > 0 then
            CopyPtr(m64.Memory, @Result.buff[0], m64.Size);
      end;
  finally
    if m64 <> nil then
        disposeObject(m64);
    if oprt <> nil then
        disposeObject(oprt);
  end;
end;

function Extract_Segmentation_Text_To_Single_Line(const s: U_String): U_StringArray;
var
  i: Integer;
  C: SystemChar;
  n: U_String;
  b_seg: Boolean;
  last_seg: U_String;
  L: TPascalStringList;
begin
  n := '';
  b_seg := False;
  last_seg := '';
  L := TPascalStringList.Create;
  for i := 1 to s.L do
    begin
      C := s[i];
      if C = '|' then
        begin
          b_seg := not b_seg;
          if b_seg then
              last_seg := '';
          last_seg.Append(C);
        end
      else if b_seg then
          last_seg.Append(C);

      if not CharIn(C, [#13, #10]) then
          n.Append(C);

      if C = #10 then
        begin
          L.Add(n);
          n := last_seg;
        end;
    end;
  L.Add(n);
  SetLength(Result, L.Count);
  for i := 0 to L.Count - 1 do
      Result[i] := L[i];
  disposeObject(L);
end;

{ One style run such as "r=1,g=0,b=0", "color(1,0.5,0.5)" or "s:12,size=20".
  This used to be a nested function of Extract_Segmention_Text, so only the
  layout side could ask "is this a declaration?". Remove_Segmentation_Text -
  the plain text copy that callers measure and store - needs the very same
  answer, and a second, cheaper test there disagreed with the parser: that path
  kept "|color(1,0.5,0.5)|" because the run carries no "=" sign. Sharing one
  parser is the only way drawn text and plain text cannot drift apart.

  oprt is the runtime the evaluator binds colours and sizes to; the caller owns
  it and disposes it. A nil class means the base class is used. }
function Parse_Segmention_TextSet(const order_s: SystemString; var o: TDSegmentionText; RT: TDrawTextExpressionRunTimeClass; var oprt: TDrawTextExpressionRunTime): Boolean;
type
  TFillOrderState = (fosWait, fosBeginProc, fosBeginVar);
var
  t: TTextParsing;
  i: Integer;
  p, paramB, paramE: PTokenData;
  state: TFillOrderState;
  vName, vParam: TPascalString;
  v: Variant;
begin
  Result := False;

  t := TTextParsing.Create(order_s, tsText);
  try
    i := 0;
    state := fosWait;
    p := nil;
    paramB := nil;
    paramE := nil;

    while i < t.TokenCount do
      begin
        case state of
          fosWait:
            begin
              p := t.TokenProbeR(i, [ttAscii]);
              if p = nil then
                  break;
              vName := p^.Text;
              i := p^.Index + 1;
              p := t.TokenProbeR(i, [ttSymbol]);
              if p = nil then
                begin
                  if Segmention_Text_Parse_Diagnostic then DoStatus('Illegal declaration: %s', [vName.Text]);
                  exit;
                end;
              i := p^.Index;
              if p^.Text.Same('=', ':') then
                begin
                  state := fosBeginVar;
                  paramB := p;
                  paramE := p;
                end
              else if p^.Text.Same('(') then
                begin
                  state := fosBeginProc;
                  paramB := p;
                  paramE := p;
                end
              else if p^.Text.Same(',') then
                  inc(i)
              else
                begin
                  if Segmention_Text_Parse_Diagnostic then DoStatus('Illegal declaration: %s', [vName.Text]);
                  exit;
                end;
              continue;
            end;
          fosBeginProc:
            begin
              paramE := t.IndentSymbolEndProbeR(paramE^.Index, '(', ')');
              if paramE = nil then
                begin
                  if Segmention_Text_Parse_Diagnostic then DoStatus('Illegal function indent: %s', [vName.Text]);
                  exit;
                end;

              vParam := t.TokenCombine(paramB^.Index, paramE^.Index);

              if umlTrimSpace(vParam) <> '' then
                begin
                  if oprt = nil then
        if RT <> nil then
            oprt := RT.Create
        else
            oprt := TDrawTextExpressionRunTime.Create;

                  oprt.Size := @o.Size;
                  oprt.COLOR := @o.COLOR;
                  oprt.BK_COLOR := @o.BK_COLOR;
                  oprt.ID := @o.ID;
                  oprt.BOX_COLOR := @o.BOX_COLOR;
                  oprt.BOX_Line := @o.BOX_Line;
                  if VarIsNull(EvaluateExpressionValue(tsPascal, vName.Text + vParam.Text, oprt)) then
                    begin
                      if Segmention_Text_Parse_Diagnostic then DoStatus('Illegal Expression: %s', [vName.Text + vParam.Text]);
                      exit;
                    end;
                end;

              if paramE = nil then
                  break;

              i := paramE^.Index + 1;
              state := fosWait;
            end;
          fosBeginVar:
            begin
              if paramE <> nil then
                  paramE := t.TokenProbeR(paramE^.Index + 1, [ttSymbol]);

              if paramE <> nil then
                begin
                  if paramE^.Text.Same('(') then
                    begin
                      paramE := t.IndentSymbolEndProbeR(paramE^.Index, '(', ')');
                      if paramE = nil then
                        begin
                          if Segmention_Text_Parse_Diagnostic then DoStatus('Illegal variant set indent: %s', [vName.Text]);
                          exit;
                        end;
                      continue;
                    end
                  else if not paramE^.Text.Same(',', ';') then
                      continue
                  else
                      vParam := t.TokenCombine(paramB^.Index + 1, paramE^.Index - 1);
                end
              else
                  vParam := t.TokenCombine(paramB^.Index + 1, t.TokenCount - 1);

              vParam := umlTrimSpace(vParam);
              if vParam.Len > 0 then
                begin
                  if oprt = nil then
        if RT <> nil then
            oprt := RT.Create
        else
            oprt := TDrawTextExpressionRunTime.Create;

                  oprt.Size := @o.Size;
                  oprt.COLOR := @o.COLOR;
                  oprt.BK_COLOR := @o.BK_COLOR;
                  oprt.ID := @o.ID;
                  oprt.BOX_COLOR := @o.BOX_COLOR;
                  oprt.BOX_Line := @o.BOX_Line;
                  v := EvaluateExpressionValue(tsPascal, vParam.Text, oprt);

                  if vName.Same('s', 'size', 'siz') then
                      o.Size := v
                  else if vName.Same('id') then
                      o.ID := v
                  else if vName.Same('line', 'l', 'boxline', 'box_line') then
                      o.BOX_Line := v
                  else if vName.Same('red', 'r') then
                      o.COLOR[0] := v
                  else if vName.Same('green', 'g') then
                      o.COLOR[1] := v
                  else if vName.Same('blue', 'b') then
                      o.COLOR[2] := v
                  else if vName.Same('alpha', 'a') then
                      o.COLOR[3] := v
                  else if vName.Same('bk_red', 'bk_r') then
                      o.BK_COLOR[0] := v
                  else if vName.Same('bk_green', 'bk_g') then
                      o.BK_COLOR[1] := v
                  else if vName.Same('bk_blue', 'bk_b') then
                      o.BK_COLOR[2] := v
                  else if vName.Same('bk_alpha', 'bk_a') then
                      o.BK_COLOR[3] := v
                  else
                    begin
                      DoStatus('Invalid variable: %s', [vName.Text]);
                      exit;
                    end;
                end;

              if paramE = nil then
                  break;

              i := paramE^.Index + 1;
              state := fosWait;
            end;
        end;
      end;

    Result := True;
  finally
      disposeObject(t);
  end;
end;


function Extract_Segmention_Text(const s: TPascalString; Size: TDEFloat; COLOR, BK_COLOR: TDEColor; RT: TDrawTextExpressionRunTimeClass): TDArraySegmentionText;
type
  TSegmentionTextList = TGenericsList<TDSegmentionText>;
  TSegmentionTextLists = TGenericsList<TSegmentionTextList>;

var
  oprt: TDrawTextExpressionRunTime;

  procedure ProcessLBreak(o: TDSegmentionText; L: TSegmentionTextLists);
  var
    n_o: TDSegmentionText;
    n: TPascalString;
  begin
    n := umlDeleteChar(o.Text, #13);

    n_o.Text := umlGetFirstStr___(n, #10);
    n_o.Size := o.Size;
    n_o.COLOR := o.COLOR;
    n_o.BK_COLOR := o.BK_COLOR;
    n_o.ID := o.ID;
    n_o.BOX_COLOR := o.BOX_COLOR;
    n_o.BOX_Line := o.BOX_Line;
    L.Last.Add(n_o);

    while n.Exists(#10) do
      begin
        n := umlDeleteFirstStr___(n, #10);
        n_o.Text := umlGetFirstStr___(n, #10);
        n_o.Size := o.Size;
        n_o.COLOR := o.COLOR;
        n_o.BK_COLOR := o.BK_COLOR;
        n_o.ID := o.ID;
        n_o.BOX_COLOR := o.BOX_COLOR;
        n_o.BOX_Line := o.BOX_Line;
        L.Add(TSegmentionTextList.Create);
        L.Last.Add(n_o);
      end;
  end;

var
  t: TTextParsing;
  i, j: Integer;
  L: TSegmentionTextLists;
  o: TDSegmentionText;
  pb, pe: PTokenData;
  n: TPascalString;

  { Emit one pipe pair as ordinary text. The pair is written as three separate
    runs - the opening pipe, the run between the pipes, the closing pipe -
    because a run that keeps both pipes in one segment would be routed back
    into this same parser when the segment is drawn, and that recursion is what
    crashed the text engine. A single pipe can never satisfy the even-pipe
    rule, so every run produced here is drawn literally. }
  procedure Emit_Pipe_Pair_As_Text(pbIndex, peIndex: Integer);
  begin
    o.Text := '|';
    ProcessLBreak(o, L);
    if pbIndex + 1 <= peIndex - 1 then
      begin
        o.Text := t.TokenCombine(pbIndex + 1, peIndex - 1);
        ProcessLBreak(o, L);
      end;
    o.Text := '|';
    ProcessLBreak(o, L);
  end;
begin
  SetLength(Result, 0);

  if (not Is_Segmention_Text(s)) and (not s.Exists(#10)) then
    begin
      SetLength(Result, 1, 1);
      Result[0, 0].Text := s;
      Result[0, 0].Size := Size;
      Result[0, 0].COLOR := COLOR;
      Result[0, 0].BK_COLOR := BK_COLOR;
      Result[0, 0].ID := 0;
      Result[0, 0].BOX_COLOR := DEColor(0, 0, 0, 0);
      Result[0, 0].BOX_Line := 1.0;
      exit;
    end;

  t := TTextParsing.Create(s, tsText);
  L := TSegmentionTextLists.Create;
  L.Add(TSegmentionTextList.Create);
  oprt := nil;


  o.Text := '';
  o.Size := Size;
  o.COLOR := COLOR;
  o.BK_COLOR := BK_COLOR;
  o.ID := 0;
  o.BOX_COLOR := DEColor(0, 0, 0, 0);
  o.BOX_Line := 1.0;

  i := t.FirstToken^.Index;
  while i < t.TokenCount do
    begin
      pb := t.TokenProbeR(i, [ttSymbol], '|');
      if pb = nil then
        begin
          o.Text := t.TokenCombine(i, t.TokenCount - 1);
          ProcessLBreak(o, L);
          break;
        end
      else
        begin
          if pb^.Index > i then
            begin
              o.Text := t.TokenCombine(i, pb^.Index - 1);
              ProcessLBreak(o, L);
            end;
          pe := t.TokenProbeR(pb^.Index + 1, [ttSymbol], '|');
          if pe = nil then
            begin
              { An unpaired pipe is a character, not a markup error: this text
                only reached the segmentation parser because it also carries a
                line break, and dropping it would hide the whole caption. Draw
                the remainder as it stands and stop looking for pairs. }
              o.Text := t.TokenCombine(pb^.Index, t.TokenCount - 1);
              ProcessLBreak(o, L);
              break;
            end
          else
            begin
              i := pe^.Index + 1;

              { fill order preset }
              { The inner run spans every token strictly between the two pipes,
                including the case of exactly one token. The old test used a
                strict comparison, so "|B|" reported an empty run and the B was
                silently swallowed by the reset branch; a really empty pair
                ("||") still yields an empty run and stays a pure reset. }
              if pb^.Index + 1 <= pe^.Index - 1 then
                begin
                  n := t.TokenCombine(pb^.Index + 1, pe^.Index - 1);
                  n := umlTrimSpace(n);
                end
              else
                  n := '';

              if (n.Len > 0) and (not n.Same('default', 'nil', 'null', 'origin')) then
                begin
                  o.Size := Size;
                  o.COLOR := COLOR;
                  o.BK_COLOR := BK_COLOR;
                  o.ID := 0;
                  o.BOX_COLOR := DEColor(0, 0, 0, 0);
                  o.BOX_Line := 1.0;
                  if not Parse_Segmention_TextSet(n, o, RT, oprt) then
                    begin
                      { A pipe pair whose inner run is not a style set is plain
                        text, not an error. Previously this aborted the whole
                        layout, so a caption such as "A | B | C" rendered as
                        nothing at all - the pipe count was even, the text was
                        routed into the segmentation parser, "B" failed as a
                        style specification and every other character was
                        dropped. }
                      Emit_Pipe_Pair_As_Text(pb^.Index, pe^.Index);
                    end
                  else
                      o.COLOR[3] := o.COLOR[3] * COLOR[3];
                end
              else if n.Len > 0 then
                begin
                  { Reset keywords (|default|, |nil|, |null|, |origin|) put the
                    run back to the caller supplied style and print nothing. }
                  o.Size := Size;
                  o.COLOR := COLOR;
                  o.BK_COLOR := BK_COLOR;
                  o.ID := 0;
                  o.BOX_COLOR := DEColor(0, 0, 0, 0);
                  o.BOX_Line := 1.0;
                end
              else
                begin
                  { Two pipes with nothing between them - "a||b" - are the
                    documented "reset to the caller supplied style and print
                    nothing" form used all over the samples to close a styled
                    run ("...|s:12|value||"). It must stay invisible. Only a
                    pair that actually carries an inner run is treated as an
                    attempted declaration, and when that declaration fails the
                    run is emitted as text instead of vanishing. }
                  o.Size := Size;
                  o.COLOR := COLOR;
                  o.BK_COLOR := BK_COLOR;
                  o.ID := 0;
                  o.BOX_COLOR := DEColor(0, 0, 0, 0);
                  o.BOX_Line := 1.0;
                end;
            end;
        end;
    end;
  disposeObject(t);

  { The layout is now always delivered: a malformed style run or an unpaired
    pipe is drawn as literal text instead of emptying the buffer, so there is
    no failure state left to test here. }
  SetLength(Result, L.Count);
  for j := 0 to L.Count - 1 do
    begin
      SetLength(Result[j], L[j].Count);
      for i := 0 to L[j].Count - 1 do
          Result[j, i] := L[j][i];
    end;

  for i := 0 to L.Count - 1 do
      disposeObject(L[i]);
  disposeObject(L);

  if oprt <> nil then
      disposeObject(oprt);
end;

function Get_Cache_Segmention_Text(const s: TPascalString; Size: TDEFloat; COLOR, BK_COLOR: TDEColor; RT: TDrawTextExpressionRunTimeClass): TDArraySegmentionText;
var
  n: SystemString;
  p: TDArraySegmentionText_Cache_Pool_Decl.PPair_Pool_Value__;
begin
  n := PFormat('%f,%f,%f,%f,%f,%f,%f,%f,%f,%s',
    [Size, COLOR[0], COLOR[1], COLOR[2], COLOR[3], BK_COLOR[0], BK_COLOR[1], BK_COLOR[2], BK_COLOR[3], s.Text]);

  if not Segmention_Text_Cache_Pool.Exists_Key(n) then
    begin
      if Segmention_Text_Cache_Pool.Num > $FFFF * 10 then
          Segmention_Text_Cache_Pool.Queue_Pool.Next;

      p := Segmention_Text_Cache_Pool.Add(n, Null_Segmention_Text, False);
      p^.Data.Second := Extract_Segmention_Text(s, Size, COLOR, BK_COLOR, RT);
      Result := CopySegmentionText(p^.Data.Second);
    end
  else
      Result := CopySegmentionText(Segmention_Text_Cache_Pool[n]);
end;

procedure FreeSegmentionText(var buff: TDArraySegmentionText);
var
  i, j: Integer;
begin
  for j := low(buff) to high(buff) do
    begin
      for i := low(buff[j]) to high(buff[j]) do
          buff[j, i].Text := '';
      SetLength(buff[j], 0);
    end;
  SetLength(buff, 0);
end;

function CopySegmentionText(buff: TDArraySegmentionText): TDArraySegmentionText;
var
  i, j: Integer;
begin
  SetLength(Result, length(buff));
  for j := low(buff) to high(buff) do
    begin
      SetLength(Result[j], length(buff[j]));
      for i := low(buff[j]) to high(buff[j]) do
          Result[j, i] := buff[j, i];
    end;
end;

procedure TDArraySegmentionText_Cache_Pool.DoFree(var Key: SystemString; var Value: TDArraySegmentionText);
begin
  FreeSegmentionText(Value);
  inherited DoFree(Key, Value);
end;

function TDE4V.IsEqual(Dest: TDE4V): Boolean;
begin
  Result := Z.Geometry2D.IsEqual(Left, Dest.Left) and
    Z.Geometry2D.IsEqual(Top, Dest.Top) and
    Z.Geometry2D.IsEqual(Right, Dest.Right) and
    Z.Geometry2D.IsEqual(Bottom, Dest.Bottom) and
    Z.Geometry2D.IsEqual(Angle, Dest.Angle);
end;

function TDE4V.IsZero: Boolean;
begin
  Result :=
    Z.Geometry2D.IsZero(Left) and
    Z.Geometry2D.IsZero(Top) and
    Z.Geometry2D.IsZero(Right) and
    Z.Geometry2D.IsZero(Bottom);
end;

function TDE4V.Width: TDEFloat;
begin
  if Right > Left then
      Result := Right - Left
  else
      Result := Left - Right;
end;

function TDE4V.Height: TDEFloat;
begin
  if Bottom > Top then
      Result := Bottom - Top
  else
      Result := Top - Bottom;
end;

function TDE4V.MakeRectV2: TDERect;
begin
  Result := DERect(Left, Top, Right, Bottom);
end;

function TDE4V.MakeRectf: TRectf;
begin
  Result.Left := Left;
  Result.Top := Top;
  Result.Right := Right;
  Result.Bottom := Bottom;
end;

function TDE4V.BoundRect: TDERect;
begin
  Result := Z.Geometry2D.TV2Rect4.Init(MakeRectV2, Angle).BoundRect;
end;

function TDE4V.Centroid: TDEVec;
begin
  Result := Z.Geometry2D.TV2Rect4.Init(MakeRectV2, Angle).Centroid;
end;

function TDE4V.Add(v: TDEVec): TDE4V;
var
  r: TDERect;
begin
  r := MakeRectV2;
  r[0] := Vec2Add(r[0], v);
  r[1] := Vec2Add(r[1], v);
  Result := Init(r, Angle);
end;

function TDE4V.Add(x, y: TDEFloat): TDE4V;
var
  r: TDERect;
begin
  r := MakeRectV2;
  r[0] := Vec2Add(r[0], x, y);
  r[1] := Vec2Add(r[1], x, y);
  Result := Init(r, Angle);
end;

function TDE4V.Scale(f: TDEFloat): TDE4V;
begin
  Result.Left := Left * f;
  Result.Top := Top * f;
  Result.Right := Right * f;
  Result.Bottom := Bottom * f;
  Result.Angle := Angle;
end;

function TDE4V.GetDistance(Dest: TDE4V): TDEFloat;
begin
  Result := Z.Geometry3D.Distance(MakeRectV2, Dest.MakeRectV2);
end;

function TDE4V.GetAngleDistance(Dest: TDE4V): TDEFloat;
begin
  Result := Z.Geometry3D.AngleDistance(Angle, Dest.Angle);
end;

function TDE4V.MovementToLerp(Dest: TDE4V; mLerp, rLerp: Double): TDE4V;
var
  r: TDERect;
begin
  Result.Angle := MovementLerp(Angle, Dest.Angle, rLerp);

  r := MovementLerp(MakeRectV2, Dest.MakeRectV2, mLerp);
  Result.Left := r[0][0];
  Result.Top := r[0][1];
  Result.Right := r[1][0];
  Result.Bottom := r[1][1];
end;

function TDE4V.MovementToDistance(Dest: TDE4V; mSpeed, rSpeed: TDEFloat): TDE4V;
var
  r: TDERect;
begin
  Result.Angle := SmoothAngle(Angle, Dest.Angle, rSpeed);

  r := MovementDistance(MakeRectV2, Dest.MakeRectV2, mSpeed);
  Result.Left := r[0][0];
  Result.Top := r[0][1];
  Result.Right := r[1][0];
  Result.Bottom := r[1][1];
end;

function TDE4V.MovementToDistanceCompleteTime(Dest: TDE4V; mSpeed, rSpeed: TDEFloat): Double;
var
  d1, d2: Double;
begin
  d1 := Z.Geometry3D.AngleRollDistanceDeltaTime(Angle, Dest.Angle, rSpeed);
  d2 := Z.Geometry3D.MovementDistanceDeltaTime(MakeRectV2, Dest.MakeRectV2, mSpeed);
  if d1 > d2 then
      Result := d1
  else
      Result := d2;
end;

function TDE4V.Fit(Dest: TDE4V): TDE4V;
var
  r: TDERect;
begin
  r := RectFit(Dest.MakeRectV2, MakeRectV2);
  Result.Angle := Angle;
  Result.Left := r[0][0];
  Result.Top := r[0][1];
  Result.Right := r[1][0];
  Result.Bottom := r[1][1];
end;

function TDE4V.Fit(Dest: TDERect): TDE4V;
var
  r: TDERect;
begin
  r := RectFit(Dest, MakeRectV2);
  Result.Angle := Angle;
  Result.Left := r[0][0];
  Result.Top := r[0][1];
  Result.Right := r[1][0];
  Result.Bottom := r[1][1];
end;

class function TDE4V.Init(r: TDERect; Ang: TDEFloat): TDE4V;
begin
  with Result do
    begin
      Left := r[0][0];
      Top := r[0][1];
      Right := r[1][0];
      Bottom := r[1][1];
      Angle := Ang;
    end;
end;

class function TDE4V.Init(r: TDERect): TDE4V;
begin
  Result := TDE4V.Init(r, 0);
end;

class function TDE4V.Init(r: TRectf; Ang: TDEFloat): TDE4V;
begin
  Result := Init(DERect(r), Ang);
end;

class function TDE4V.Init(r: TRectf): TDE4V;
begin
  Result := TDE4V.Init(r, 0);
end;

class function TDE4V.Init(r: TRect; Ang: TDEFloat): TDE4V;
begin
  Result := Init(DERect(r), Ang);
end;

class function TDE4V.Init(r: TRect): TDE4V;
begin
  Result := TDE4V.Init(r, 0);
end;

class function TDE4V.Init(CenPos: TDEVec; Width_, Height_, Ang: TDEFloat): TDE4V;
var
  r: TDERect;
begin
  r[0][0] := CenPos[0] - Width_ * 0.5;
  r[0][1] := CenPos[1] - Height_ * 0.5;
  r[1][0] := CenPos[0] + Width_ * 0.5;
  r[1][1] := CenPos[1] + Height_ * 0.5;
  Result := Init(r, Ang);
end;

class function TDE4V.Init(Width_, Height_, Ang: TDEFloat): TDE4V;
begin
  Result := Init(DERect(0, 0, Width_, Height_), Ang);
end;

class function TDE4V.Init: TDE4V;
begin
  Result := Init(ZeroRect, 0);
end;

class function TDE4V.Create(r: TDERect; Ang: TDEFloat): TDE4V;
begin
  with Result do
    begin
      Left := r[0][0];
      Top := r[0][1];
      Right := r[1][0];
      Bottom := r[1][1];
      Angle := Ang;
    end;
end;

class function TDE4V.Create(r: TDERect): TDE4V;
begin
  Result := TDE4V.Create(r, 0);
end;

class function TDE4V.Create(r: TRectf; Ang: TDEFloat): TDE4V;
begin
  Result := Create(DERect(r), Ang);
end;

class function TDE4V.Create(r: TRectf): TDE4V;
begin
  Result := TDE4V.Create(r, 0);
end;

class function TDE4V.Create(r: TRect; Ang: TDEFloat): TDE4V;
begin
  Result := Create(DERect(r), Ang);
end;

class function TDE4V.Create(r: TRect): TDE4V;
begin
  Result := TDE4V.Create(r, 0);
end;

class function TDE4V.Create(CenPos: TDEVec; Width_, Height_, Ang: TDEFloat): TDE4V;
var
  r: TDERect;
begin
  r[0][0] := CenPos[0] - Width_ * 0.5;
  r[0][1] := CenPos[1] - Height_ * 0.5;
  r[1][0] := CenPos[0] + Width_ * 0.5;
  r[1][1] := CenPos[1] + Height_ * 0.5;
  Result := Create(r, Ang);
end;

class function TDE4V.Create(Width_, Height_, Ang: TDEFloat): TDE4V;
begin
  Result := Create(DERect(0, 0, Width_, Height_), Ang);
end;

class function TDE4V.Create: TDE4V;
begin
  Result := Create(ZeroRect, 0);
end;

constructor TDETexture.Create;
begin
  inherited Create;
  Ptr_QueueStruct__ := nil;

  LastDrawUsage := GetTimeTick();
  FIsShadow := False;
  FStaticShadow := nil;
  FSIGMA := 0;
  FSigmaGaussianKernelFactor := 0;

  if TexturePool <> nil then
    begin
      TexturePool.Lock;
      Ptr_QueueStruct__ := TexturePool.Add(Self);
      TexturePool.UnLock;
    end;
end;

destructor TDETexture.Destroy;
begin
  if (Ptr_QueueStruct__ <> nil) and (TexturePool <> nil) then
    begin
      TexturePool.Lock;
      Ptr_QueueStruct__^.Data := nil;
      TexturePool.Remove_P(Ptr_QueueStruct__);
      Ptr_QueueStruct__ := nil;
      TexturePool.UnLock;
    end;
  if FStaticShadow <> nil then
      disposeObject(FStaticShadow);
  inherited Destroy;
end;

procedure TDETexture.DrawUsage;
begin
  LastDrawUsage := GetTimeTick();
end;

procedure TDETexture.ReleaseGPUMemory;
begin
end;

procedure TDETexture.NoUsage;
begin
  inherited NoUsage;
  ReleaseGPUMemory();
  DisposeObjectAndNil(FStaticShadow);
end;

procedure TDETexture.Sync_Memory_To_GPU;
begin
end;

function TDETexture.StaticShadow: TDETexture;
begin
  Result := StaticShadow(0, 0);
end;

function TDETexture.StaticShadow(const SIGMA_: TGeoFloat; const SigmaGaussianKernelFactor_: Integer): TDETexture;
var
  i: Integer;
  bits_: PRColorArray;
begin
  if (not IsEqual(FSIGMA, SIGMA_)) or (FSigmaGaussianKernelFactor <> SigmaGaussianKernelFactor_) and (FStaticShadow <> nil) then
      DisposeObjectAndNil(FStaticShadow);

  if FStaticShadow = nil then
    begin
      if not FIsShadow then
        begin
          FStaticShadow := DefaultTextureClass.Create;
          FStaticShadow.FIsShadow := True;
          FStaticShadow.SetSize(Width, Height);
          bits_ := FStaticShadow.Bits;
          for i := (Width * Height) - 1 downto 0 do
              bits_^[i] := RColor(0, 0, 0, TRasterColorEntry(Bits^[i]).a);

          if (SIGMA_ > 0) and (SigmaGaussianKernelFactor_ > 0) then
              FStaticShadow.SigmaGaussian(SIGMA_, SigmaGaussianKernelFactor_);

          FSIGMA := SIGMA_;
          FSigmaGaussianKernelFactor := SigmaGaussianKernelFactor_;
        end
      else
          Result := Self;
    end;
  Result := FStaticShadow;
end;

constructor TDETexture_Pool.Create;
begin
  inherited Create;
end;

destructor TDETexture_Pool.Destroy;
begin
  { skip gpu memory free, fixed by.qq600585 }
  Lock;
  if Num > 0 then
    with repeat_ do
      repeat
        try
            Queue^.Data.Ptr_QueueStruct__ := nil;
        except
        end;
      until not Next;
  UnLock;

  inherited Destroy;
end;

procedure TDETexture_Pool.ReleaseGPUMemory;
begin
  Lock;
  if Num > 0 then
    with repeat_ do
      repeat
        try
            Queue^.Data.ReleaseGPUMemory();
        except
        end;
      until not Next;
  UnLock;
end;

procedure TDETexture_Pool.ReleaseNoUsageTextureMemory(timeout: TTimeTick);
var
  tk: TTimeTick;
begin
  tk := GetTimeTick();
  Lock;
  if Num > 0 then
    with repeat_ do
      repeat
        try
          if tk - Queue^.Data.LastDrawUsage > timeout then
            begin
              Queue^.Data.LastDrawUsage := tk;
              Queue^.Data.ReleaseGPUMemory();
            end;
        except
        end;
      until not Next;
  UnLock;
end;

procedure TDrawEngineInterface.SetSize(r: TDERect);
begin

end;

procedure TDrawEngineInterface.SetLineWidth(w: TDEFloat);
begin

end;

procedure TDrawEngineInterface.DrawDotLine(pt1, pt2: TDEVec; COLOR: TDEColor);
begin

end;

procedure TDrawEngineInterface.DrawLine(pt1, pt2: TDEVec; COLOR: TDEColor);
begin

end;

procedure TDrawEngineInterface.DrawRect(r: TDERect; Angle: TDEFloat; COLOR: TDEColor);
begin

end;

procedure TDrawEngineInterface.FillRect(r: TDERect; Angle: TDEFloat; COLOR: TDEColor);
begin

end;

procedure TDrawEngineInterface.DrawEllipse(r: TDERect; COLOR: TDEColor);
begin

end;

procedure TDrawEngineInterface.FillEllipse(r: TDERect; COLOR: TDEColor);
begin

end;

procedure TDrawEngineInterface.FillPolygon(PolygonBuff: TArrayVec2; COLOR: TDEColor);
begin

end;

procedure TDrawEngineInterface.DrawText(Shadow: Boolean; Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat);
begin

end;

procedure TDrawEngineInterface.DrawPicture(Shadow: Boolean; t: TCore_Object; Sour, Dest: TDE4V; Alpha: TDEFloat);
begin

end;

procedure TDrawEngineInterface.Flush;
begin

end;

procedure TDrawEngineInterface.ResetState;
begin

end;

procedure TDrawEngineInterface.BeginDraw;
begin

end;

procedure TDrawEngineInterface.EndDraw;
begin

end;

function TDrawEngineInterface.CurrentScreenSize: TDEVec;
begin
  Result := NULLVec;
end;

function TDrawEngineInterface.GetTextSize(const Text: SystemString; Size: TDEFloat): TDEVec;
begin
  Result := NULLVec;
end;

{ Backends that know their font override this; the fallback keeps the cell box
  of GetTextSize so that nothing that never asked for ink can break. }
function TDrawEngineInterface.GetTextInkSize(const Text: SystemString; Size: TDEFloat): TDEVec;
begin
  Result := GetTextSize(Text, Size);
end;

function TDrawEngineInterface.GetTextInkTop(const Text: SystemString; Size: TDEFloat): TDEFloat;
begin
  Result := 0;
end;

{ --- clip stack ------------------------------------------------------------
  The stack keeps one already-intersected rect per level, so a pop restores
  the exact state the level below had.  An empty stack is the "no clip" state
  every existing project lives in, and FClipNeed lets a backend skip the test
  with a single boolean. }

function DEClip_Intersect(const A, B: TDERect): TDERect;
begin
  Result[0, 0] := Max(A[0, 0], B[0, 0]);
  Result[0, 1] := Max(A[0, 1], B[0, 1]);
  Result[1, 0] := Min(A[1, 0], B[1, 0]);
  Result[1, 1] := Min(A[1, 1], B[1, 1]);
end;

procedure TDrawEngineInterface.PushClip(const r: TDERect);
var
  n: Integer;
begin
  n := Length(FClipStack);
  SetLength(FClipStack, n + 1);
  if n > 0 then
      FClipStack[n] := DEClip_Intersect(FClipStack[n - 1], r)
  else
      FClipStack[n] := r;
  FClipNeed := True;
end;

procedure TDrawEngineInterface.PopClip;
var
  n: Integer;
begin
  n := Length(FClipStack);
  if n > 0 then
      SetLength(FClipStack, n - 1);
  FClipNeed := Length(FClipStack) > 0;
end;

procedure TDrawEngineInterface.ResetClip;
begin
  SetLength(FClipStack, 0);
  FClipNeed := False;
end;

function TDrawEngineInterface.ClipBox: TDERect;
var
  n: Integer;
  sz: TDEVec;
begin
  n := Length(FClipStack);
  if n > 0 then
      Result := FClipStack[n - 1]
  else
    begin
      sz := CurrentScreenSize;
      Result[0, 0] := 0;
      Result[0, 1] := 0;
      Result[1, 0] := sz[0];
      Result[1, 1] := sz[1];
    end;
end;

function TDrawEngineInterface.ClipEmpty: Boolean;
var
  r: TDERect;
begin
  if not FClipNeed then
      Result := False
  else
    begin
      r := ClipBox;
      Result := (r[1, 0] <= r[0, 0]) or (r[1, 1] <= r[0, 1]);
    end;
end;

function TDrawEngineInterface.ReadyOK: Boolean;
begin
  Result := False;
end;

function TDrawCommandParam_DrawText.IsNormal: Boolean;
begin
  Result := IsEqual(r, bak_r) and VectorEquals(COLOR, bak_color);
end;

function TDrawCommandParam_Picture.IsNormal: Boolean;
begin
  Result := (t = bak_t) and IsEqual(Alpha, bak_alpha) and Dest.IsEqual(bak_dest);
end;

procedure TDrawCommand.DoFreeData;
begin
  case t of
    dctSetLineWidth: Dispose(PDrawCommandParam_1Float(Data));
    dctDotLine, dctLine: Dispose(PDrawCommandParam_PT_Color(Data));
    dctSetSize: Dispose(PDrawCommandParam_1Rect(Data));
    dctDrawRect, dctFillRect, dctDrawEllipse, dctFillEllipse: Dispose(PDrawCommandParam_Rect_Color(Data));
    dctPolygon:
      begin
        SetLength(PDrawCommandParam_Polygon(Data)^.PolygonBuff, 0);
        Dispose(PDrawCommandParam_Polygon(Data));
      end;
    dctDrawText:
      begin
        PDrawCommandParam_DrawText(Data)^.Text := '';
        Dispose(PDrawCommandParam_DrawText(Data));
      end;
    dctDrawPicture: Dispose(PDrawCommandParam_Picture(Data));
    dctClipPush: Dispose(PDrawCommandParam_1Rect(Data));
    dctUserCustom: Dispose(PDrawCommandParam_Custom(Data));
  end;
end;

procedure TDrawCommand.Execute(OwnerDrawExecute: TDrawExecute; Draw: TDrawEngineInterface);
begin
  case t of
    dctSetSize: with PDrawCommandParam_1Rect(Data)^ do
          Draw.SetSize(r);
    dctSetLineWidth: with PDrawCommandParam_1Float(Data)^ do
          Draw.SetLineWidth(f);
    dctDotLine: with PDrawCommandParam_PT_Color(Data)^ do
          Draw.DrawDotLine(pt1, pt2, COLOR);
    dctLine: with PDrawCommandParam_PT_Color(Data)^ do
          Draw.DrawLine(pt1, pt2, COLOR);
    dctDrawRect: with PDrawCommandParam_Rect_Color(Data)^ do
          Draw.DrawRect(r, Angle, COLOR);
    dctFillRect: with PDrawCommandParam_Rect_Color(Data)^ do
          Draw.FillRect(r, Angle, COLOR);
    dctDrawEllipse: with PDrawCommandParam_Rect_Color(Data)^ do
          Draw.DrawEllipse(r, COLOR);
    dctFillEllipse: with PDrawCommandParam_Rect_Color(Data)^ do
          Draw.FillEllipse(r, COLOR);
    dctPolygon: with PDrawCommandParam_Polygon(Data)^ do
          Draw.FillPolygon(PolygonBuff, COLOR);
    dctDrawText: with PDrawCommandParam_DrawText(Data)^ do
          Draw.DrawText(not IsNormal, Text, Size, r, COLOR, center, RotateVec, Angle);
    dctDrawPicture: with PDrawCommandParam_Picture(Data)^ do
          Draw.DrawPicture(not IsNormal, t, Sour, Dest, Alpha);
    dctUserCustom: with PDrawCommandParam_Custom(Data)^ do
          OnDraw(OwnerDrawExecute.FOwner, Draw, UserData, UserObject);
    dctClipPush: with PDrawCommandParam_1Rect(Data)^ do
          Draw.PushClip(r);
    dctClipPop: Draw.PopClip;
    dctClipReset: Draw.ResetClip;
    dctFlush: Draw.Flush;
  end;
end;

procedure TDrawCommand.CopyTo(var Dst: TDrawCommand);
var
  i: Integer;
begin
  Dst.t := t;
  Dst.Data := nil;
  case t of
    dctSetSize:
      begin
        new(PDrawCommandParam_1Rect(Dst.Data));
        PDrawCommandParam_1Rect(Dst.Data)^ := PDrawCommandParam_1Rect(Data)^;
      end;
    dctSetLineWidth:
      begin
        new(PDrawCommandParam_1Float(Dst.Data));
        PDrawCommandParam_1Float(Dst.Data)^ := PDrawCommandParam_1Float(Data)^;
      end;
    dctDotLine:
      begin
        new(PDrawCommandParam_PT_Color(Dst.Data));
        PDrawCommandParam_PT_Color(Dst.Data)^ := PDrawCommandParam_PT_Color(Data)^;
      end;
    dctLine:
      begin
        new(PDrawCommandParam_PT_Color(Dst.Data));
        PDrawCommandParam_PT_Color(Dst.Data)^ := PDrawCommandParam_PT_Color(Data)^;
      end;
    dctDrawRect:
      begin
        new(PDrawCommandParam_Rect_Color(Dst.Data));
        PDrawCommandParam_Rect_Color(Dst.Data)^ := PDrawCommandParam_Rect_Color(Data)^;
      end;
    dctFillRect:
      begin
        new(PDrawCommandParam_Rect_Color(Dst.Data));
        PDrawCommandParam_Rect_Color(Dst.Data)^ := PDrawCommandParam_Rect_Color(Data)^;
      end;
    dctDrawEllipse:
      begin
        new(PDrawCommandParam_Rect_Color(Dst.Data));
        PDrawCommandParam_Rect_Color(Dst.Data)^ := PDrawCommandParam_Rect_Color(Data)^;
      end;
    dctFillEllipse:
      begin
        new(PDrawCommandParam_Rect_Color(Dst.Data));
        PDrawCommandParam_Rect_Color(Dst.Data)^ := PDrawCommandParam_Rect_Color(Data)^;
      end;
    dctPolygon:
      begin
        new(PDrawCommandParam_Polygon(Dst.Data));
        PDrawCommandParam_Polygon(Dst.Data)^.COLOR := PDrawCommandParam_Polygon(Data)^.COLOR;
        for i := 0 to length(PDrawCommandParam_Polygon(Data)^.PolygonBuff) - 1 do
            PDrawCommandParam_Polygon(Dst.Data)^.PolygonBuff[i] := PDrawCommandParam_Polygon(Data)^.PolygonBuff[i];
      end;
    dctDrawText:
      begin
        new(PDrawCommandParam_DrawText(Dst.Data));
        PDrawCommandParam_DrawText(Dst.Data)^ := PDrawCommandParam_DrawText(Data)^;
      end;
    dctDrawPicture:
      begin
        new(PDrawCommandParam_Picture(Dst.Data));
        PDrawCommandParam_Picture(Dst.Data)^ := PDrawCommandParam_Picture(Data)^;
      end;
    dctClipPush:
      begin
        new(PDrawCommandParam_1Rect(Dst.Data));
        PDrawCommandParam_1Rect(Dst.Data)^ := PDrawCommandParam_1Rect(Data)^;
      end;
    dctUserCustom:
      begin
        new(PDrawCommandParam_Custom(Dst.Data));
        PDrawCommandParam_Custom(Dst.Data)^ := PDrawCommandParam_Custom(Data)^;
      end;
  end;
end;

constructor TDrawQueue.Create(Owner_: TDrawEngine);
begin
  inherited Create;
  FOwner := Owner_;
  FCommandList := TCore_List.Create;

  FStartDrawShadowIndex := -1;
  FScreenShadowOffset := NULLVec;
  FScreenShadowAlpha := 0.5;
  FShadowSIGMA := 0;
  FShadowSigmaGaussianKernelFactor := 0;
end;

destructor TDrawQueue.Destroy;
begin
  Clear(True);
  disposeObject(FCommandList);
  inherited Destroy;
end;

procedure TDrawQueue.Assign(Source: TDrawQueue);
var
  i: Integer;
  p: PDrawCommand;
begin
  for i := 0 to Source.FCommandList.Count - 1 do
    begin
      new(p);
      PDrawCommand(Source.FCommandList[i])^.CopyTo(p^);
      FCommandList.Add(p);
    end;
end;

procedure TDrawQueue.Clear(ForceFree: Boolean);
var
  i: Integer;
  p: PDrawCommand;
begin
  for i := 0 to FCommandList.Count - 1 do
    begin
      p := FCommandList[i];
      if ForceFree then
          p^.DoFreeData;
      Dispose(p);
    end;
  FCommandList.Clear;
end;

procedure TDrawQueue.SetSize(r: TDERect);
var
  p: PDrawCommand;
  Data: PDrawCommandParam_1Rect;
begin
  new(p);
  new(Data);

  Data^.r := r;

  p^.t := dctSetSize;
  p^.Data := Data;

  FCommandList.Add(p);
end;

procedure TDrawQueue.SetLineWidth(w: TDEFloat);
var
  p: PDrawCommand;
  Data: PDrawCommandParam_1Float;
begin
  new(p);
  new(Data);

  Data^.f := w;

  p^.t := dctSetLineWidth;
  p^.Data := Data;

  FCommandList.Add(p);
end;

procedure TDrawQueue.DrawDotLine(pt1, pt2: TDEVec; COLOR: TDEColor);
var
  p: PDrawCommand;
  Data: PDrawCommandParam_PT_Color;
begin
  if DEAlpha(COLOR) > 0 then
    if Vec2Distance(pt1, pt2) >= FOwner.FMinimize_Metric then
      begin
        new(p);
        new(Data);

        Data^.pt1 := pt1;
        Data^.pt2 := pt2;
        Data^.COLOR := COLOR;

        p^.t := dctDotLine;
        p^.Data := Data;

        FCommandList.Add(p);
      end;
end;

procedure TDrawQueue.DrawLine(pt1, pt2: TDEVec; COLOR: TDEColor);
var
  p: PDrawCommand;
  Data: PDrawCommandParam_PT_Color;
begin
  if DEAlpha(COLOR) > 0 then
    if Vec2Distance(pt1, pt2) >= FOwner.FMinimize_Metric then
      begin
        new(p);
        new(Data);

        Data^.pt1 := pt1;
        Data^.pt2 := pt2;
        Data^.COLOR := COLOR;

        p^.t := dctLine;
        p^.Data := Data;

        FCommandList.Add(p);
      end;
end;

procedure TDrawQueue.DrawRect(r: TDERect; Angle: TDEFloat; COLOR: TDEColor);
var
  p: PDrawCommand;
  Data: PDrawCommandParam_Rect_Color;
begin
  if DEAlpha(COLOR) > 0 then
    if RectArea(r) >= FOwner.FMinimize_Metric then
      begin
        new(p);
        new(Data);

        Data^.r := r;
        Data^.Angle := Angle;
        Data^.COLOR := COLOR;

        p^.t := dctDrawRect;
        p^.Data := Data;

        FCommandList.Add(p);
      end;
end;

procedure TDrawQueue.PushClip(const r: TDERect);
var
  p: PDrawCommand;
  Data: PDrawCommandParam_1Rect;
begin
  new(p);
  new(Data);
  Data^.r := r;
  p^.t := dctClipPush;
  p^.Data := Data;
  FCommandList.Add(p);
end;

procedure TDrawQueue.PopClip;
var
  p: PDrawCommand;
begin
  new(p);
  p^.t := dctClipPop;
  p^.Data := nil;
  FCommandList.Add(p);
end;

procedure TDrawQueue.ResetClip;
var
  p: PDrawCommand;
begin
  new(p);
  p^.t := dctClipReset;
  p^.Data := nil;
  FCommandList.Add(p);
end;

procedure TDrawQueue.FillRect(r: TDERect; Angle: TDEFloat; COLOR: TDEColor);
var
  p: PDrawCommand;
  Data: PDrawCommandParam_Rect_Color;
begin
  if DEAlpha(COLOR) > 0 then
    if RectArea(r) >= FOwner.FMinimize_Metric then
      begin
        new(p);
        new(Data);

        Data^.r := r;
        Data^.Angle := Angle;
        Data^.COLOR := COLOR;

        p^.t := dctFillRect;
        p^.Data := Data;

        FCommandList.Add(p);
      end;
end;

procedure TDrawQueue.DrawEllipse(pt: TDEVec; radius: TDEFloat; COLOR: TDEColor);
var
  r: TDERect;
begin
  if DEAlpha(COLOR) > 0 then
    begin
      r[0][0] := pt[0] - radius;
      r[0][1] := pt[1] - radius;
      r[1][0] := pt[0] + radius;
      r[1][1] := pt[1] + radius;
      if RectArea(r) >= FOwner.FMinimize_Metric then
          DrawEllipse(r, COLOR);
    end;
end;

procedure TDrawQueue.DrawEllipse(r: TDERect; COLOR: TDEColor);
var
  p: PDrawCommand;
  Data: PDrawCommandParam_Rect_Color;
begin
  if DEAlpha(COLOR) > 0 then
    if RectArea(r) >= FOwner.FMinimize_Metric then
      begin
        new(p);
        new(Data);

        Data^.r := r;
        Data^.COLOR := COLOR;

        p^.t := dctDrawEllipse;
        p^.Data := Data;

        FCommandList.Add(p);
      end;
end;

procedure TDrawQueue.FillEllipse(pt: TDEVec; radius: TDEFloat; COLOR: TDEColor);
var
  r: TDERect;
begin
  if DEAlpha(COLOR) > 0 then
    begin
      r[0][0] := pt[0] - radius;
      r[0][1] := pt[1] - radius;
      r[1][0] := pt[0] + radius;
      r[1][1] := pt[1] + radius;
      if RectArea(r) >= FOwner.FMinimize_Metric then
          FillEllipse(r, COLOR);
    end;
end;

procedure TDrawQueue.FillEllipse(r: TDERect; COLOR: TDEColor);
var
  p: PDrawCommand;
  Data: PDrawCommandParam_Rect_Color;
begin
  if DEAlpha(COLOR) > 0 then
    if RectArea(r) >= FOwner.FMinimize_Metric then
      begin
        new(p);
        new(Data);

        Data^.r := r;
        Data^.COLOR := COLOR;

        p^.t := dctFillEllipse;
        p^.Data := Data;

        FCommandList.Add(p);
      end;
end;

procedure TDrawQueue.FillPolygon(PolygonBuff: TArrayVec2; COLOR: TDEColor);
var
  p: PDrawCommand;
  Data: PDrawCommandParam_Polygon;
  i: Integer;
begin
  if DEAlpha(COLOR) > 0 then
    if PolygonArea(PolygonBuff) >= FOwner.FMinimize_Metric then
      begin
        new(p);
        new(Data);

        SetLength(Data^.PolygonBuff, length(PolygonBuff));
        for i := 0 to length(PolygonBuff) - 1 do
            Data^.PolygonBuff[i] := PolygonBuff[i];
        Data^.COLOR := COLOR;

        p^.t := dctPolygon;
        p^.Data := Data;

        FCommandList.Add(p);
      end;
end;

procedure TDrawQueue.DrawText(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat);
var
  Accept_Draw: Boolean;
  p: PDrawCommand;
  Data: PDrawCommandParam_DrawText;
begin
  if Text = '' then
      exit;
  if (DEAlpha(COLOR) > 0) and (Size >= FOwner.FMinimize_Metric) then
    begin
      Accept_Draw := False;
      Accept_Draw := Accept_Draw or RectWithinRect(r, Owner.ScreenRect);
      Accept_Draw := Accept_Draw or RectWithinRect(Owner.ScreenRect, r);
      Accept_Draw := Accept_Draw or RectToRectIntersect(Owner.ScreenRect, r);
      Accept_Draw := Accept_Draw or RectToRectIntersect(r, Owner.ScreenRect);
      if Accept_Draw and (Size > 5) then
        begin
          new(p);
          new(Data);

          Data^.Text := Text;
          Data^.Size := Size;
          Data^.r := r;
          Data^.COLOR := COLOR;
          Data^.center := center;
          Data^.RotateVec := RotateVec;
          Data^.Angle := Angle;

          Data^.bak_r := Data^.r;
          Data^.bak_color := Data^.COLOR;

          p^.t := dctDrawText;
          p^.Data := Data;

          if (FStartDrawShadowIndex >= 0) then
            begin
              Data^.r := Z.Geometry2D.RectOffset(Data^.r, FScreenShadowOffset);
              Data^.COLOR := DEColor(0, 0, 0, Data^.COLOR[3] * FScreenShadowAlpha);
            end;

          FCommandList.Add(p);
        end;
    end;
end;

procedure TDrawQueue.DrawPicture(t: TCore_Object; Sour, Dest: TDE4V; Alpha: TDEFloat);
var
  Accept_Draw: Boolean;
  p: PDrawCommand;
  Data: PDrawCommandParam_Picture;
  r: TDERect;
begin
  if (Alpha > 0) and (RectArea(Dest.MakeRectV2) >= FOwner.FMinimize_Metric) then
    begin
      r := Dest.BoundRect;
      Accept_Draw := False;
      Accept_Draw := Accept_Draw or RectWithinRect(r, Owner.ScreenRect);
      Accept_Draw := Accept_Draw or RectWithinRect(Owner.ScreenRect, r);
      Accept_Draw := Accept_Draw or RectToRectIntersect(Owner.ScreenRect, r);
      Accept_Draw := Accept_Draw or RectToRectIntersect(r, Owner.ScreenRect);
      if Accept_Draw then
        begin
          new(p);
          new(Data);

          Data^.t := t;
          Data^.Sour := Sour;
          Data^.Dest := Dest;
          Data^.Alpha := Alpha;

          Data^.bak_t := t;
          Data^.bak_dest := Dest;
          Data^.bak_alpha := Alpha;

          p^.t := dctDrawPicture;
          p^.Data := Data;

          if (FStartDrawShadowIndex >= 0) and (Data^.t is TDETexture) and (not TDETexture(Data^.t).FIsShadow) then
            begin
              Data^.t := TDETexture(Data^.t).StaticShadow(FShadowSIGMA, FShadowSigmaGaussianKernelFactor);
              Data^.Dest := Data^.Dest.Add(FScreenShadowOffset);
              Data^.Alpha := Data^.Alpha * FScreenShadowAlpha;
            end;

          FCommandList.Add(p);
        end;
    end;
end;

procedure TDrawQueue.DrawUserCustom(const OnDraw: TCustomDraw_Method; const UserData: Pointer; const UserObject: TCore_Object);
var
  p: PDrawCommand;
  Data: PDrawCommandParam_Custom;
begin
  new(p);
  new(Data);

  Data^.OnDraw := OnDraw;
  Data^.UserData := UserData;
  Data^.UserObject := UserObject;

  p^.t := dctUserCustom;
  p^.Data := Data;

  FCommandList.Add(p);
end;

procedure TDrawQueue.Flush;
var
  p: PDrawCommand;
begin
  new(p);

  p^.t := dctFlush;
  p^.Data := nil;

  FCommandList.Add(p);
end;

procedure TDrawQueue.BeginCaptureShadow(const ScreenOffsetVec_: TDEVec; const Alpha_: TDEFloat);
begin
  BeginCaptureShadow(ScreenOffsetVec_, Alpha_, 0, 0);
end;

procedure TDrawQueue.BeginCaptureShadow(const ScreenOffsetVec_: TDEVec; const Alpha_: TDEFloat; ShadowSIGMA_: TGeoFloat; ShadowSigmaGaussianKernelFactor_: Integer);
begin
  EndCaptureShadow;
  FStartDrawShadowIndex := FCommandList.Count;
  FScreenShadowOffset := ScreenOffsetVec_;
  FScreenShadowAlpha := Alpha_;
  FShadowSIGMA := ShadowSIGMA_;
  FShadowSigmaGaussianKernelFactor := ShadowSigmaGaussianKernelFactor_;
end;

procedure TDrawQueue.EndCaptureShadow;
var
  i: Integer;
  lst: TCore_List;

  p: PDrawCommand;
  pTextureData: PDrawCommandParam_Picture;
  pTextData: PDrawCommandParam_DrawText;
begin
  if FStartDrawShadowIndex >= 0 then
    begin
      i := FStartDrawShadowIndex;
      FStartDrawShadowIndex := -1;

      lst := TCore_List.Create;

      while i < FCommandList.Count do
        begin
          p := PDrawCommand(FCommandList[i]);
          if (p^.t = dctDrawPicture) and (PDrawCommandParam_Picture(p^.Data)^.t is TDETexture) and
            (TDETexture(PDrawCommandParam_Picture(p^.Data)^.t).FIsShadow) then
            begin
              new(pTextureData);
              pTextureData^ := PDrawCommandParam_Picture(p^.Data)^;
              pTextureData^.t := pTextureData^.bak_t;
              pTextureData^.Dest := pTextureData^.bak_dest;
              pTextureData^.Alpha := pTextureData^.bak_alpha;

              new(p);
              p^.t := dctDrawPicture;
              p^.Data := pTextureData;
              lst.Add(p);
              inc(i);
            end
          else if (p^.t = dctDrawText) then
            begin
              new(pTextData);
              pTextData^ := PDrawCommandParam_DrawText(p^.Data)^;
              pTextData^.r := pTextData^.bak_r;
              pTextData^.COLOR := pTextData^.bak_color;

              new(p);
              p^.t := dctDrawText;
              p^.Data := pTextData;
              lst.Add(p);
              inc(i);
            end
          else
            begin
              lst.Add(p);
              FCommandList.Delete(i);
            end;
        end;

      for i := 0 to lst.Count - 1 do
          FCommandList.Add(lst[i]);

      disposeObject(lst);
    end;
end;

procedure TDrawQueue.BuildTextureOutputState(var buff: TTextureOutputStateBuffer);
var
  i, j: Integer;
  p: PDrawCommand;
  ptex: PDrawCommandParam_Picture;
begin
  try
    j := 0;
    for i := 0 to FCommandList.Count - 1 do
      if (PDrawCommand(FCommandList[i])^.t = dctDrawPicture) then
          inc(j);

    SetLength(buff, j);
    j := 0;
    for i := 0 to FCommandList.Count - 1 do
      begin
        p := PDrawCommand(FCommandList[i]);
        if (p^.t = dctDrawPicture) then
          begin
            ptex := PDrawCommandParam_Picture(p^.Data);
            buff[j].Source := ptex^.t;
            buff[j].SourceRect := TV2Rect4.Init(ptex^.Sour.MakeRectV2, ptex^.Sour.Angle);
            buff[j].DestScreen := TV2Rect4.Init(ptex^.Dest.MakeRectV2, ptex^.Dest.Angle);
            buff[j].Alpha := ptex^.Alpha;
            buff[j].Normal := ptex^.IsNormal;
            buff[j].Index := i;
            inc(j);
          end;
      end;
  except
  end;
end;

constructor TDrawExecute.Create(Owner_: TDrawEngine);
begin
  inherited Create;
  FOwner := Owner_;
  SetLength(Command_Buffer, 0);
end;

destructor TDrawExecute.Destroy;
begin
  Clear;
  inherited Destroy;
end;

procedure TDrawExecute.Clear;
var
  i: Integer;
  p: PDrawCommand;
begin
  for i := high(Command_Buffer) downto low(Command_Buffer) do
    begin
      p := Command_Buffer[i];
      p^.DoFreeData;
      Dispose(p);
    end;
  SetLength(Command_Buffer, 0);
end;

procedure TDrawExecute.PickQueue(Queue: TDrawQueue);
var
  i: Integer;
begin
  SetLength(Command_Buffer, Queue.FCommandList.Count);
  for i := 0 to Queue.FCommandList.Count - 1 do
      Command_Buffer[i] := Queue.FCommandList[i];
  Queue.FCommandList.Clear;
end;

procedure TDrawExecute.Sync_Memory_To_GPU(Parallel_: Boolean; ThNum_: Integer);
{$IFDEF Parallel}
{$IFDEF FPC}
  procedure Nested_ParallelFor(pass: Integer);
  var
    p: PDrawCommand;
    Param: PDrawCommandParam_Picture;
  begin
    p := Command_Buffer[pass];
    if p^.t = dctDrawPicture then
      begin
        Param := p^.Data;
        if Param^.t is TDETexture then
          begin
            TDETexture(Param^.t).Sync_Memory_To_GPU();
            if TDETexture(Param^.t).FStaticShadow <> nil then
                TDETexture(Param^.t).FStaticShadow.Sync_Memory_To_GPU();
          end;
      end;
  end;
{$ENDIF FPC}
{$ELSE Parallel}
  procedure DoFor();
  var
    pass: Integer;
    p: PDrawCommand;
    Param: PDrawCommandParam_Picture;
  begin
    for pass := 0 to length(Command_Buffer) - 1 do
      begin
        p := Command_Buffer[pass];
        if p^.t = dctDrawPicture then
          begin
            Param := p^.Data;
            if Param^.t is TDETexture then
              begin
                TDETexture(Param^.t).Sync_Memory_To_GPU();
                if TDETexture(Param^.t).FStaticShadow <> nil then
                    TDETexture(Param^.t).FStaticShadow.Sync_Memory_To_GPU();
              end;
          end;
      end;
  end;
{$ENDIF Parallel}


begin
{$IFDEF Parallel}
{$IFDEF FPC}
  ParallelFor(ThNum_, Parallel_, 0, length(Command_Buffer) - 1, Nested_ParallelFor);
{$ELSE FPC}
  ParallelFor(ThNum_, Parallel_, 0, length(Command_Buffer) - 1, procedure(pass: Integer)
    var
      p: PDrawCommand;
      Param: PDrawCommandParam_Picture;
    begin
      p := Command_Buffer[pass];
      if p^.t = dctDrawPicture then
        begin
          Param := p^.Data;
          if Param^.t is TDETexture then
            begin
              TDETexture(Param^.t).Sync_Memory_To_GPU();
              if TDETexture(Param^.t).FStaticShadow <> nil then
                  TDETexture(Param^.t).FStaticShadow.Sync_Memory_To_GPU();
            end;
        end;
    end);
{$ENDIF FPC}
{$ELSE Parallel}
  DoFor();
{$ENDIF Parallel}
end;

procedure TDrawExecute.Execute(Draw: TDrawEngineInterface);
var
  i: Integer;
begin
  Draw.ResetState;
  Draw.BeginDraw;
  for i := Low(Command_Buffer) to high(Command_Buffer) do
      Command_Buffer[i]^.Execute(Self, Draw);
  Draw.Flush;
  Draw.EndDraw;
end;

constructor TDrawEngine_UIBase.Create(Owner_: TDrawEngine);
begin
  inherited Create;
  DataObject := nil;
  DataPointer := nil;
  DataVariant := Null;
  Owner := Owner_;
  OnClick := nil;
  Visibled := True;
  Ptr_QueueStruct__ := Owner.FUI_Pool.Add(Self);
end;

destructor TDrawEngine_UIBase.Destroy;
begin
  if (Ptr_QueueStruct__ <> nil) and (Owner <> nil) then
    begin
      Ptr_QueueStruct__^.Data := nil;
      Owner.FUI_Pool.Remove_P(Ptr_QueueStruct__);
    end;

  inherited Destroy;
end;

function TDrawEngine_UIBase.TapDown(x, y: TDEFloat): Boolean;
begin
  Result := False;
end;

function TDrawEngine_UIBase.TapMove(x, y: TDEFloat): Boolean;
begin
  Result := False;
end;

function TDrawEngine_UIBase.TapUp(x, y: TDEFloat): Boolean;
begin
  Result := False;
end;

procedure TDrawEngine_UIBase.DoClick;
begin
  if Assigned(OnClick) then
      OnClick(Self);
end;

procedure TDrawEngine_UIBase.DoDraw;
begin
end;

procedure TDrawEngine_UI_Pool.DoFree(var Data: TDrawEngine_UIBase);
begin
  if Data <> nil then
    begin
      Data.Ptr_QueueStruct__ := nil;
      DisposeObjectAndNil(Data);
    end;
end;

constructor TDrawEngine_RectButton.Create(Owner_: TDrawEngine);
begin
  inherited Create(Owner_);
  Downed := False;
  DownPT := NULLPoint;
  MovePT := NULLPoint;
  UpPT := NULLPoint;
  Button := NULLRect;
  TextSize := 9;
end;

destructor TDrawEngine_RectButton.Destroy;
begin
  inherited Destroy;
end;

function TDrawEngine_RectButton.TapDown(x, y: TDEFloat): Boolean;
begin
  if PointInRect(DEVec(x, y), Button) then
    begin
      Downed := True;
      DownPT := DEVec(x, y);
      MovePT := DownPT;
      UpPT := DownPT;
      Result := True;
    end
  else
    begin
      Result := inherited TapDown(x, y);
      Downed := False;
      DownPT := NULLPoint;
      MovePT := NULLPoint;
      UpPT := NULLPoint;
    end;
end;

function TDrawEngine_RectButton.TapMove(x, y: TDEFloat): Boolean;
begin
  if Downed then
    begin
      MovePT := DEVec(x, y);
      UpPT := MovePT;
      Result := True;
    end
  else
    begin
      Result := inherited TapMove(x, y);
    end;
end;

function TDrawEngine_RectButton.TapUp(x, y: TDEFloat): Boolean;
begin
  if Downed then
    begin
      UpPT := DEVec(x, y);
      DoClick;
      Downed := False;
      Result := True;
    end
  else
    begin
      Result := inherited TapUp(x, y);
    end;
end;

procedure TDrawEngine_RectButton.DoDraw;
var
  r: TDERect;
  C: TDEColor;
begin
  inherited DoDraw;
  if Downed then
    begin
      r := Button;
      r[0] := Vec2Add(r[0], DEVec(2, 2));
      r[1] := Vec2Add(r[1], DEVec(2, 2));
    end
  else
      r := Button;

  Owner.FDrawCommand.SetLineWidth(1);
  C := DEColor(0, 0, 0, 0.0);
  Owner.FDrawCommand.FillRect(r, 0, C);
  C := DEColor(1, 1, 1, 1);
  Owner.FDrawCommand.DrawRect(r, 0, C);
  Owner.FDrawCommand.DrawText(Text, TextSize, r, C, True, DEVec(0.5, 0.5), 0);
end;

constructor TBullet_Base.Create(AngleTransform_: TBullet_AngleTransform; Pos_: TDEVec; Ang_, MoveSpeed_, RollSpeed_: TGeoFloat; Path_: TV2L);
begin
  inherited Create;
  MEngine := TBulletMovementEngine.Create;
  MEngine.OnInterface := Self;
  Position__ := Pos_;
  Angle__ := Ang_;
  MEngine.MoveSpeed := MoveSpeed_;
  MEngine.RollSpeed := RollSpeed_;
  RenderAngleTransform := AngleTransform_;
  DoneDoFree := True;
  AutoFreeObjects := TCore_ObjectList.Create;
  AutoFreeObjects.AutoFreeObj := True;
  RenderNum := 0;
  LastRenderBox__ := TV2R4.Init;
  OnBulletRender := nil;
  MEngine.Start(Path_);
end;

destructor TBullet_Base.Destroy;
begin
  disposeObject(AutoFreeObjects);
  MEngine.OnInterface := nil;
  disposeObject(MEngine);
  inherited Destroy;
end;

procedure TBullet_Base.Prepare;
begin

end;

procedure TBullet_Base.Progress(deltaTime: Double);
begin
  MEngine.Progress(deltaTime);
end;

function TBullet_Base.GetFinalAngle(A_: TDEFloat): TDEFloat;
begin
  case RenderAngleTransform of
    TBullet_AngleTransform.batNormal: Result := A_;
    TBullet_AngleTransform.batFMX: Result := FinalAngle4FMX(A_);
    TBullet_AngleTransform.batForeverZero: Result := 0;
    else Result := 0;
  end;
end;

function TBullet_Base.Angle: TDEFloat;
begin
  Result := GetFinalAngle(Angle__);
end;

procedure TBullet_Base.Render(D: TDrawEngine; InScene: Boolean);
begin
  inc(RenderNum);
end;

function TBullet_Base.GetBulletPosition: TVec2;
begin
  Result := Position__;
end;

procedure TBullet_Base.SetBulletPosition(const Value: TVec2);
begin
  Position__ := Value;
end;

function TBullet_Base.GetBulletRollAngle: TGeoFloat;
begin
  Result := Angle__;
end;

procedure TBullet_Base.SetBulletRollAngle(const Value: TGeoFloat);
begin
  Angle__ := Value;
end;

procedure TBullet_Base.StartBulletMovement;
begin

end;

procedure TBullet_Base.DoneBulletMovement;
begin

end;

procedure TBullet_Base.StartBulletRoll;
begin

end;

procedure TBullet_Base.DoneBulletRoll;
begin

end;

procedure TBullet_Base.StopBullet;
begin

end;

procedure TBullet_Base.PauseBullet;
begin

end;

procedure TBullet_Base.ResumeBullet;
begin

end;

procedure TBullet_Base.BulletStep(OldStep, NewStep: TBulletMovementStepData);
begin

end;

procedure TBullet_Base.BulletProgress(deltaTime: Double);
begin

end;

constructor TBullet_Text.Create(AngleTransform_: TBullet_AngleTransform;
Text_: SystemString; TextSize_: Integer; TextColor_: TDEColor;
Pos_: TDEVec; Ang_, MoveSpeed_, RollSpeed_: TGeoFloat; Path_: TV2L);
begin
  inherited Create(AngleTransform_, Pos_, Ang_, MoveSpeed_, RollSpeed_, Path_);
  Text := Text_;
  TextSize := TextSize_;
  TextColor := TextColor_;
end;

destructor TBullet_Text.Destroy;
begin
  inherited Destroy;
end;

procedure TBullet_Text.Render(D: TDrawEngine; InScene: Boolean);
var
  siz: TDEVec;
begin
  inherited Render(D, InScene);
  siz := D.GetTextSize(Text, TextSize);

  if InScene then
      LastRenderBox__ := D.DrawTextInScene(Text, TextSize, RectV2(Position__, siz[0], siz[1]), TextColor, True, Vec2(0.5, 0.5), Angle)
  else
      LastRenderBox__ := D.DrawText(Text, TextSize, RectV2(Position__, siz[0], siz[1]), TextColor, True, Vec2(0.5, 0.5), Angle);
end;

constructor TBullet_Text_OverlapShadow.Create(AngleTransform_: TBullet_AngleTransform;
Text_: SystemString; TextSize_: Integer; TextColor_: TDEColor;
Pos_: TDEVec; Ang_, MoveSpeed_, RollSpeed_: TGeoFloat; Path_: TV2L);
begin
  inherited Create(AngleTransform_,
    Text_, TextSize_, TextColor_,
    Pos_, Ang_, MoveSpeed_, RollSpeed_, Path_);
  MEngine.MaxStepHistoryNum := 10;
end;

destructor TBullet_Text_OverlapShadow.Destroy;
begin
  inherited Destroy;
end;

procedure TBullet_Text_OverlapShadow.Render(D: TDrawEngine; InScene: Boolean);
var
  siz: TDEVec;
  i: Integer;
  p: TBulletMovementStepHistory.POrderStruct;
  C: TDEColor;
begin
  siz := D.GetTextSize(Text, TextSize);

  i := 1;
  p := MEngine.StepHistory.Current;
  C := TextColor;

  while p <> nil do
    begin
      C[3] := i / MEngine.MaxStepHistoryNum * 0.2;
      if InScene then
          D.DrawTextInScene(Text, TextSize, RectV2(p^.Data.Position, siz[0], siz[1]), C, True, Vec2(0.5, 0.5), GetFinalAngle(p^.Data.Angle))
      else
          D.DrawText(Text, TextSize, RectV2(p^.Data.Position, siz[0], siz[1]), C, True, Vec2(0.5, 0.5), GetFinalAngle(p^.Data.Angle));
      p := p^.Next;
      inc(i);
    end;

  inherited Render(D, InScene);
end;

constructor TBullet_Picture.Create(AngleTransform_: TBullet_AngleTransform;
Picture_: TCore_Object; Sour_: TDERect; DestSize_: TDEVec; Alpha_: TDEFloat; Fit_: Boolean;
Pos_: TDEVec; Ang_, MoveSpeed_, RollSpeed_: TGeoFloat; Path_: TV2L);
begin
  inherited Create(AngleTransform_, Pos_, Ang_, MoveSpeed_, RollSpeed_, Path_);
  Picture := Picture_;
  Sour := Sour_;
  DestSize := DestSize_;
  Alpha := Alpha_;
  Fit := Fit_;
end;

destructor TBullet_Picture.Destroy;
begin
  inherited Destroy;
end;

procedure TBullet_Picture.Render(D: TDrawEngine; InScene: Boolean);
begin
  inherited Render(D, InScene);

  if InScene then
    begin
      if Fit then
          D.FitDrawPictureInScene(Picture, Sour, RectV2(Position, DestSize[0], DestSize[1]), Angle, Alpha)
      else
          D.DrawPictureInScene(Picture, Sour, RectV2(Position, DestSize[0], DestSize[1]), Angle, Alpha);
      LastRenderBox__ := TV2R4.Init(D.SceneToScreen(RectV2(Position, DestSize[0], DestSize[1])), Angle);
    end
  else
    begin
      if Fit then
          D.FitDrawPicture(Picture, Sour, RectV2(Position, DestSize[0], DestSize[1]), Angle, Alpha)
      else
          D.DrawPicture(Picture, Sour, RectV2(Position, DestSize[0], DestSize[1]), Angle, Alpha);
      LastRenderBox__ := TV2R4.Init(RectV2(Position, DestSize[0], DestSize[1]), Angle);
    end;
end;

constructor TBullet_Picture_OverlapShadow.Create(AngleTransform_: TBullet_AngleTransform;
Picture_: TCore_Object; Sour_: TDERect; DestSize_: TDEVec; Alpha_: TDEFloat; Fit_: Boolean;
Pos_: TDEVec; Ang_, MoveSpeed_, RollSpeed_: TGeoFloat; Path_: TV2L);
begin
  inherited Create(AngleTransform_,
    Picture_, Sour_, DestSize_, Alpha_, Fit_,
    Pos_, Ang_, MoveSpeed_, RollSpeed_, Path_);
  MEngine.MaxStepHistoryNum := 10;
end;

destructor TBullet_Picture_OverlapShadow.Destroy;
begin
  inherited Destroy;
end;

procedure TBullet_Picture_OverlapShadow.Render(D: TDrawEngine; InScene: Boolean);
var
  i: Integer;
  p: TBulletMovementStepHistory.POrderStruct;
begin
  i := 1;
  p := MEngine.StepHistory.Current;

  while p <> nil do
    begin
      if InScene then
        begin
          if Fit then
              D.FitDrawPictureInScene(Picture, Sour, RectV2(p^.Data.Position, DestSize[0], DestSize[1]), GetFinalAngle(p^.Data.Angle), i / MEngine.MaxStepHistoryNum * 0.2)
          else
              D.DrawPictureInScene(Picture, Sour, RectV2(p^.Data.Position, DestSize[0], DestSize[1]), GetFinalAngle(p^.Data.Angle), i / MEngine.MaxStepHistoryNum * 0.2);
        end
      else
        begin
          if Fit then
              D.FitDrawPicture(Picture, Sour, RectV2(p^.Data.Position, DestSize[0], DestSize[1]), GetFinalAngle(p^.Data.Angle), i / MEngine.MaxStepHistoryNum * 0.2)
          else
              D.DrawPicture(Picture, Sour, RectV2(p^.Data.Position, DestSize[0], DestSize[1]), GetFinalAngle(p^.Data.Angle), i / MEngine.MaxStepHistoryNum * 0.2);
        end;

      p := p^.Next;
      inc(i);
    end;

  inherited Render(D, InScene);
end;

constructor TBullet_SequenceAnimation.Create(AngleTransform_: TBullet_AngleTransform;
flag_: Variant; Picture_: TDETexture; CompleteTime_: Double; Looped_: Boolean; DestSize_: TDEVec; Alpha_: TDEFloat; Fit_: Boolean;
Pos_: TDEVec; Ang_, MoveSpeed_, RollSpeed_: TGeoFloat; Path_: TV2L);
begin
  inherited Create(AngleTransform_, Pos_, Ang_, MoveSpeed_, RollSpeed_, Path_);
  flag := flag_;
  Picture := Picture_;
  CompleteTime := CompleteTime_;
  Looped := Looped_;
  DestSize := DestSize_;
  Alpha := Alpha_;
  Fit := Fit_;
end;

destructor TBullet_SequenceAnimation.Destroy;
begin
  inherited Destroy;
end;

procedure TBullet_SequenceAnimation.Render(D: TDrawEngine; InScene: Boolean);
begin
  inherited Render(D, InScene);

  if InScene then
    begin
      if Fit then
          D.FitDrawSequenceTextureInScene(flag, Picture, CompleteTime, Looped, TDE4V.Init(RectV2(Position, DestSize[0], DestSize[1]), Angle), Alpha)
      else
          D.DrawSequenceTextureInScene(flag, Picture, CompleteTime, Looped, TDE4V.Init(RectV2(Position, DestSize[0], DestSize[1]), Angle), Alpha);
      LastRenderBox__ := TV2R4.Init(D.SceneToScreen(RectV2(Position, DestSize[0], DestSize[1])), Angle);
    end
  else
    begin
      if Fit then
          D.FitDrawSequenceTexture(flag, Picture, CompleteTime, Looped, TDE4V.Init(RectV2(Position, DestSize[0], DestSize[1]), Angle), Alpha)
      else
          D.DrawSequenceTexture(flag, Picture, CompleteTime, Looped, TDE4V.Init(RectV2(Position, DestSize[0], DestSize[1]), Angle), Alpha);
      LastRenderBox__ := TV2R4.Init(RectV2(Position, DestSize[0], DestSize[1]), Angle);
    end;
end;

constructor TBullet_Pool.Create;
begin
  inherited Create;
end;

destructor TBullet_Pool.Destroy;
begin
  Clear;
  inherited Destroy;
end;

procedure TBullet_Pool.DoFree(var Data: TBullet_Base);
begin
  if Data <> nil then
    begin
      DisposeObjectAndNil(Data);
    end;
end;

procedure TBullet_Pool.Progress(deltaTime: Double);
begin
  if Num > 0 then
    with repeat_ do
      repeat
        Queue^.Data.Progress(deltaTime);
        if Queue^.Data.DoneDoFree and (not Queue^.Data.MEngine.Active) then
            Push_To_Recycle_Pool(Queue);
      until not Next;
  Free_Recycle_Pool;
end;

procedure TBullet_Pool.Render(D: TDrawEngine; InScene: Boolean);
var
  b: TBullet_Base;
  Handled: Boolean;
begin
  if Num > 0 then
    with repeat_ do
      repeat
        b := Queue^.Data;
        Handled := False;
        if Assigned(b.OnBulletRender) then
          begin
            try
                b.OnBulletRender(b, D, InScene, Handled, b.LastRenderBox__);
            except
            end;
          end;

        if not Handled then
          begin
            try
                Queue^.Data.Render(D, InScene);
            except
            end;
          end;
      until not Next;
end;

procedure TBullet_Pool.DebugRender(D: TDrawEngine; InScene: Boolean; boxColor: TDEColor);
var
  bound: TDERect;
  cen: TDEVec;
begin
  Render(D, InScene);
  if Num > 0 then
    with repeat_ do
      repeat
        bound := Queue^.Data.LastRenderBox__.BoundRect;
        cen := Queue^.Data.Position;

        try
          D.DrawCorner(Queue^.Data.LastRenderBox__, boxColor, 5, 1);
          D.DrawCross(cen, boxColor, 10, 1);
          D.DrawLine(cen, Vec2Rotation(cen, (RectWidth(bound) + RectHeight(bound)) * 0.5, Queue^.Data.Angle), boxColor, 4);
        except
        end;
      until not Next;
end;

function TBullet_Pool.RenderBoxIsOverlap(box: TDERect): Boolean;
var
  b: TBullet_Base;
  r: TRectV2;
begin
  Result := False;
  if Num > 0 then
    with repeat_ do
      repeat
        b := Queue^.Data;
        if b.RenderNum > 0 then
          begin
            r := b.LastRenderBox__.BoundRect;
            if RectWithinRect(r, box) or RectWithinRect(box, r) or RectToRectIntersect(box, r) or RectToRectIntersect(r, box) then
              begin
                Result := True;
                exit;
              end;
          end;
      until not Next;
end;

function TBullet_Pool.RenderBoxIsOverlap(box, ignoreRegion: TDERect): Boolean;
var
  b: TBullet_Base;
  r: TRectV2;
begin
  Result := False;
  if Num > 0 then
    with repeat_ do
      repeat
        b := Queue^.Data;
        if (b.RenderNum > 0) then
          begin
            r := b.LastRenderBox__.BoundRect;
            if not RectWithinRect(r, ignoreRegion) then
              if RectWithinRect(r, box) or RectWithinRect(box, r) or RectToRectIntersect(box, r) or RectToRectIntersect(r, box) then
                begin
                  Result := True;
                  exit;
                end;
          end;
      until not Next;
end;

procedure TSequenceAnimationBase.Progress(deltaTime: Double);
begin
  CurrentTime := CurrentTime + deltaTime;

  if PlayMode = sapmLoop then
    while (CurrentTime > CompleteTime) do
        CurrentTime := CurrentTime - CompleteTime;
end;

constructor TSequenceAnimationBase.Create(Owner_: TDrawEngine);
begin
  inherited Create;
  Ptr_QueueStruct__ := nil;
  Effect := nil;
  Owner := Owner_;
  Source := nil;
  Width := 0;
  Height := 0;
  Total := 0;
  Column := 0;
  CompleteTime := 0;
  PlayMode := sapmPlayOne;
  OverAnimationSmoothTime := 0.5;
  flag := Null;
  CurrentTime := 0;
  Last_Draw_Is_Used := False;
end;

destructor TSequenceAnimationBase.Destroy;
begin
  if Effect <> nil then
      Effect.SequenceAnimation := nil;
  if (Ptr_QueueStruct__ <> nil) and (Owner <> nil) then
    begin
      Ptr_QueueStruct__^.Data := nil;
      Owner.FSequence_Animation_Pool.Remove_P(Ptr_QueueStruct__);
    end;
  inherited Destroy;
end;

function TSequenceAnimationBase.SequenceAnimationPlaying: Boolean;
begin
  Result := CurrentTime <= CompleteTime;
end;

function TSequenceAnimationBase.GetOverAnimationSmoothAlpha(Alpha: TDEFloat): TDEFloat;
var
  v: TDEFloat;
begin
  if SequenceAnimationPlaying then
      Result := Alpha
  else
    begin
      v := CurrentTime - CompleteTime;
      if (v > OverAnimationSmoothTime) then
          Result := 0.0
      else if v > 0 then
        begin
          Result := Alpha - (1.0 / (OverAnimationSmoothTime / v));
          if Result < 0 then
              Result := 0.0;
        end
      else
          Result := Alpha;
    end;
end;

function TSequenceAnimationBase.IsOver: Boolean;
begin
  Result := (not SequenceAnimationPlaying) and (CurrentTime > CompleteTime + OverAnimationSmoothTime);
end;

function TSequenceAnimationBase.SequenceIndex: Integer;
begin
  if CurrentTime <= CompleteTime then
      Result := Round((CurrentTime / CompleteTime) * (Total - 1))
  else
      Result := Total - 1;
end;

function TSequenceAnimationBase.SequenceFrameRect: TDE4V;
var
  idx: Integer;
  rowIdx, colIdx: Integer;
  Row: Integer;
  Width_, Height_: Integer;
begin
  if Total <= 1 then
      exit(TDE4V.Init(Width, Height, 0));

  if Column > Total then
      Column := Total;

  idx := SequenceIndex;
  colIdx := idx mod Column;
  rowIdx := idx div Column;
  Row := Total div Column;
  if Total mod Column > 0 then
      inc(Row);

  Width_ := Width div Column;
  Height_ := Height div Row;

  Result := TDE4V.Init(Rect(colIdx * Width_, rowIdx * Height_, colIdx * Width_ + Width_, rowIdx * Height_ + Height_), 0);
end;

procedure TSequenceAnimationBase.LoadFromStream(stream: TCore_Stream);
var
  df: TDFE;
begin
  df := TDFE.Create;
  df.LoadFromStream(stream);

  Source := Owner.GetTexture(df.Reader.ReadString);
  Width := df.Reader.ReadInteger;
  Height := df.Reader.ReadInteger;
  Total := df.Reader.ReadInteger;
  Column := df.Reader.ReadInteger;
  CompleteTime := df.Reader.ReadDouble;
  PlayMode := TSequence_Animation_Play_Mode(df.Reader.ReadInteger);

  flag := Owner.GetNewSequenceFlag;

  CurrentTime := 0;
  Last_Draw_Is_Used := True;

  disposeObject(df);
end;

procedure TSequenceAnimationBase.SaveToStream(stream: TCore_Stream);
var
  df: TDFE;
begin
  df := TDFE.Create;

  df.WriteString(Owner.GetTextureName(Source));
  df.WriteInteger(Width);
  df.WriteInteger(Height);
  df.WriteInteger(Total);
  df.WriteInteger(Column);
  df.WriteDouble(CompleteTime);
  df.WriteInteger(Integer(PlayMode));

  df.SaveToStream(stream);
  disposeObject(df);
end;

procedure TSequence_Animation_Base_Pool.DoFree(var Data: TSequenceAnimationBase);
begin
  if Data <> nil then
    begin
      Data.Ptr_QueueStruct__ := nil;
      DisposeObjectAndNil(Data);
    end;
end;

procedure TParticles.Progress(deltaTime: Double);
var
  k: TDEFloat;
begin
  { gen particle }
  if Enabled then
    begin
      PrepareParticleCount := PrepareParticleCount + (deltaTime * GenSpeedOfPerSecond);
      while PrepareParticleCount >= 1 do
        begin
          PrepareParticleCount := PrepareParticleCount - 1;
          MakeParticle();
        end;
    end;

  if MaxParticle > 0 then
    while Particle_Data_Buffer.Num > MaxParticle do
        Particle_Data_Buffer.Next;

  { particle life }
  if Particle_Data_Buffer.Num > 0 then
    begin
      Particle_Data_Buffer.Free_Recycle_Pool;
      with Particle_Data_Buffer.repeat_ do
        repeat
          Queue^.Data.CurrentTime := Queue^.Data.CurrentTime + deltaTime;
          if Queue^.Data.CurrentTime > LifeTime then
              Particle_Data_Buffer.Push_To_Recycle_Pool(Queue)
          else
            begin
              Queue^.Data.Acceleration := Queue^.Data.Acceleration + Acceleration * deltaTime;
              k := Vec2Distance(ZeroPoint, Queue^.Data.Direction) * Queue^.Data.Speed;
              Queue^.Data.Position := MovementDistance(Queue^.Data.Position, Vec2Add(Queue^.Data.Position, Queue^.Data.Direction), (k + k * Queue^.Data.Acceleration) * deltaTime);
              Queue^.Data.Alpha := Clamp(MaxAlpha - (Queue^.Data.CurrentTime / LifeTime) * MaxAlpha, MinAlpha, 1.0);
              Queue^.Data.Angle := NormalizeDegAngle(Queue^.Data.Angle + deltaTime * RotationOfSecond);
            end;
        until not Next;
      Particle_Data_Buffer.Free_Recycle_Pool;
    end;
end;

constructor TParticles.Create(Owner_: TDrawEngine);
begin
  inherited Create;
  Ptr_QueueStruct__ := nil;
  Effect := nil;
  Owner := Owner_;
  Particle_Data_Buffer := TParticle_Data_Pool.Create;
  PrepareParticleCount := 0;
  NoEnabledAutoFree := False;
  LastDrawPosition := ZeroPoint;

  { temp define }
  SequenceTexture := Owner.DefaultTexture;

  SequenceTextureCompleteTime := 1.0;
  MinAlpha := 0.0;
  MaxAlpha := 1.0;
  MaxParticle := 100;
  ParticleSize := 10;
  ParticleSizeMinScale := 0.4;
  ParticleSizeMaxScale := 0.6;
  FireSource := DERect(0, 0, 0, 0);
  FireDirection := DERect(0, 0, 1, 1);
  MinSpeed := 1;
  MaxSpeed := 1;
  Acceleration := 0;
  RotationOfSecond := 0;
  GenSpeedOfPerSecond := 50;
  LifeTime := 2.0;
  Enabled := True;
  Visible := True;
end;

destructor TParticles.Destroy;
var
  i: Integer;
begin
  if Effect <> nil then
      Effect.Particle := nil;
  if Owner <> nil then
      Owner.DeleteParticles(Self);
  if Ptr_QueueStruct__ <> nil then
      Ptr_QueueStruct__^.Data := nil;
  disposeObject(Particle_Data_Buffer);
  inherited Destroy;
end;

procedure TParticles.MakeParticle();
begin
  with Particle_Data_Buffer.Add_Null()^ do
    begin
      Data.Source := Owner.GetOrCreateSequenceAnimation(Owner.GetNewSequenceFlag, SequenceTexture);
      Data.Source.CompleteTime := umlRandomRangeD(SequenceTextureCompleteTime * 0.9, SequenceTextureCompleteTime * 1.1);
      Data.Source.PlayMode := TSequence_Animation_Play_Mode.sapmLoop;
      Data.Source.Last_Draw_Is_Used := True;

      Data.Position := DEVec(
      umlRandomRangeS(FireSource[0][0], FireSource[1][0]) + LastDrawPosition[0],
        umlRandomRangeS(FireSource[0][1], FireSource[1][1]) + LastDrawPosition[1]);

      Data.Direction := Vec2Normalize(DEVec(
        umlRandomRangeS(FireDirection[0][0], FireDirection[1][0]),
        umlRandomRangeS(FireDirection[0][1], FireDirection[1][1])));

      Data.Speed := umlRandomRangeS(MinSpeed, MaxSpeed);

      Data.radius := ParticleSize * umlRandomRangeS(ParticleSizeMinScale, ParticleSizeMaxScale);
      Data.Angle := 0;
      Data.Alpha := MaxAlpha;
      Data.CurrentTime := 0;
      Data.Acceleration := 0;
    end;
end;

function TParticles.VisibledParticle: NativeInt;
begin
  Result := Particle_Data_Buffer.Num;
end;

procedure TParticles.FinishAndDelayFree;
begin
  NoEnabledAutoFree := True;
  Enabled := False;
end;

procedure TParticles.LoadFromStream(stream: TCore_Stream);
var
  df: TDFE;
begin
  df := TDFE.Create;
  df.LoadFromStream(stream);

  SequenceTexture := Owner.GetTexture(df.Reader.ReadString);
  SequenceTextureCompleteTime := df.Reader.ReadDouble;
  MaxParticle := df.Reader.ReadInteger;
  ParticleSize := df.Reader.ReadSingle;
  ParticleSizeMinScale := df.Reader.ReadSingle;
  ParticleSizeMaxScale := df.Reader.ReadSingle;
  MinAlpha := df.Reader.ReadSingle;
  MaxAlpha := df.Reader.ReadSingle;
  with df.Reader.ReadArraySingle do
      FireSource := DERect(Buffer[0], Buffer[1], Buffer[2], Buffer[3]);
  with df.Reader.ReadArraySingle do
      FireDirection := DERect(Buffer[0], Buffer[1], Buffer[2], Buffer[3]);
  MinSpeed := df.Reader.ReadSingle;
  MaxSpeed := df.Reader.ReadSingle;
  Acceleration := df.Reader.ReadSingle;
  RotationOfSecond := df.Reader.ReadSingle;
  GenSpeedOfPerSecond := df.Reader.ReadInteger;
  LifeTime := df.Reader.ReadDouble;
  Enabled := df.Reader.ReadBool;
  Visible := df.Reader.ReadBool;

  disposeObject(df);
end;

procedure TParticles.SaveToStream(stream: TCore_Stream);
var
  df: TDFE;
begin
  df := TDFE.Create;

  df.WriteString(Owner.GetTextureName(SequenceTexture));
  df.WriteDouble(SequenceTextureCompleteTime);
  df.WriteInteger(MaxParticle);
  df.WriteSingle(ParticleSize);
  df.WriteSingle(ParticleSizeMinScale);
  df.WriteSingle(ParticleSizeMaxScale);
  df.WriteSingle(MinAlpha);
  df.WriteSingle(MaxAlpha);
  with df.WriteArraySingle do
    begin
      Add(FireSource[0, 0]);
      Add(FireSource[0, 1]);
      Add(FireSource[1, 0]);
      Add(FireSource[1, 1]);
    end;
  with df.WriteArraySingle do
    begin
      Add(FireDirection[0, 0]);
      Add(FireDirection[0, 1]);
      Add(FireDirection[1, 0]);
      Add(FireDirection[1, 1]);
    end;
  df.WriteSingle(MinSpeed);
  df.WriteSingle(MaxSpeed);
  df.WriteSingle(Acceleration);
  df.WriteSingle(RotationOfSecond);
  df.WriteInteger(GenSpeedOfPerSecond);
  df.WriteDouble(LifeTime);
  df.WriteBool(Enabled);
  df.WriteBool(Visible);

  df.SaveToStream(stream);
  disposeObject(df);
end;

procedure TParticles_Pool.DoFree(var Data: TParticles);
begin
  if Data <> nil then
    begin
      Data.Ptr_QueueStruct__ := nil;
      DisposeObjectAndNil(Data);
    end;
end;

constructor TEffect.Create(Owner_: TDrawEngine);
begin
  inherited Create;
  Owner := Owner_;
  Mode := emNo;
  Particle := nil;
  SequenceAnimation := nil;
  SequenceAnimation_Width := 0;
  SequenceAnimation_Height := 0;
  SequenceAnimation_Angle := 0;
  SequenceAnimation_Alpha := 1.0;
end;

destructor TEffect.Destroy;
begin
  Reset;
  inherited;
end;

procedure TEffect.Reset;
begin
  if Particle <> nil then
      disposeObject(Particle);
  if SequenceAnimation <> nil then
      disposeObject(SequenceAnimation);
end;

procedure TEffect.LoadFromStream(stream: TCore_Stream);
var
  df: TDFE;
  ms: TMS64;
begin
  Reset;
  df := TDFE.Create;
  df.LoadFromStream(stream);

  Mode := TEffect_Mode(df.Reader.ReadInteger);
  ms := TMS64.Create;
  df.Reader.ReadStream(ms);
  ms.Position := 0;
  case Mode of
    emSequenceAnimation:
      begin
        SequenceAnimation := Owner.CreateSequenceAnimation(ms);
        SequenceAnimation.Effect := Self;
        SequenceAnimation_Width := df.Reader.ReadSingle;
        SequenceAnimation_Height := df.Reader.ReadSingle;
        SequenceAnimation_Angle := df.Reader.ReadSingle;
        SequenceAnimation_Alpha := df.Reader.ReadSingle;
      end;
    emParticle:
      begin
        Particle := Owner.CreateParticles;
        Particle.LoadFromStream(ms);
        Particle.Effect := Self;
        SequenceAnimation_Width := 0;
        SequenceAnimation_Height := 0;
        SequenceAnimation_Angle := 0;
        SequenceAnimation_Alpha := 1.0;
      end;
  end;
  disposeObject(ms);

  disposeObject(df);
end;

procedure TEffect.SaveToStream(stream: TCore_Stream);
var
  df: TDFE;
  ms: TMS64;
begin
  Reset;
  df := TDFE.Create;

  df.WriteInteger(Integer(Mode));
  ms := TMS64.Create;
  case Mode of
    emSequenceAnimation:
      begin
        SequenceAnimation.SaveToStream(ms);
        df.WriteStream(ms);
        df.WriteSingle(SequenceAnimation_Width);
        df.WriteSingle(SequenceAnimation_Height);
        df.WriteSingle(SequenceAnimation_Angle);
        df.WriteSingle(SequenceAnimation_Alpha);
      end;
    emParticle:
      begin
        Particle.SaveToStream(ms);
        df.WriteStream(ms);
      end;
  end;
  disposeObject(ms);

  df.SaveToStream(stream);

  disposeObject(df);
end;

procedure TEffect.Draw(Pos: TDEVec);
begin
  case Mode of
    emSequenceAnimation:
      begin
        if SequenceAnimation = nil then
            exit;
        Owner.DrawSequenceTexture(SequenceAnimation,
          TDE4V.Init(MakeRectV2(
            Pos[0] - SequenceAnimation_Width * 0.5, Pos[1] - SequenceAnimation_Height * 0.5,
            Pos[0] + SequenceAnimation_Width * 0.5, Pos[1] + SequenceAnimation_Height * 0.5), SequenceAnimation_Angle),
          SequenceAnimation_Alpha);
      end;
    emParticle:
      begin
        if Particle = nil then
            exit;
        Owner.DrawParticle(Particle, Pos);
      end;
  end;
end;

procedure TEffect.DrawInScene(Pos: TDEVec);
begin
  case Mode of
    emSequenceAnimation:
      begin
        if SequenceAnimation = nil then
            exit;
        Owner.DrawSequenceTextureInScene(SequenceAnimation,
          TDE4V.Init(MakeRectV2(
            Pos[0] - SequenceAnimation_Width * 0.5, Pos[1] - SequenceAnimation_Height * 0.5,
            Pos[0] + SequenceAnimation_Width * 0.5, Pos[1] + SequenceAnimation_Height * 0.5), SequenceAnimation_Angle),
          SequenceAnimation_Alpha);
      end;
    emParticle:
      begin
        if Particle = nil then
            exit;
        Owner.DrawParticleInScene(Particle, Pos);
      end;
  end;
end;

procedure TDrawEngine_Pool_Data_List.DoFree(var Data: TDrawEngine_Pool_Data);
begin
  DisposeObjectAndNil(Data.DrawEng);
  Data.Bind_Obj := nil;
  Data.Ptr_QueueStruct__ := nil;
end;

procedure TDrawEnginePool.CadencerProgress(const deltaTime, newTime: Double);
begin
  Progress(deltaTime);
end;

constructor TDrawEnginePool.Create;
begin
  inherited Create;
  FCritical__ := TCritical.Create('TDrawEnginePool.FCritical__');
  FDrawEngineClass := TDrawEngine;
  FDrawEngine_Pool := TDrawEngine_Pool_Data_List.Create;
  FPostProgress := TN_Progress_Tool.Create;
  FCadEng := TCadencer.Create;
  FCadEng.ProgressInterface := Self;
  FLastDeltaTime := 0;
  FLastTriggerIsCheckThread := False;
end;

destructor TDrawEnginePool.Destroy;
begin
  Clear;
  disposeObject(FDrawEngine_Pool);
  disposeObject(FPostProgress);
  disposeObject(FCadEng);
  disposeObject(FCritical__);
  inherited Destroy;
end;

procedure TDrawEnginePool.Clear;
begin
  FCritical__.Lock;
  FDrawEngine_Pool.Clear;
  FCritical__.UnLock;
end;

procedure TDrawEnginePool.ClearActivtedTimeOut(tick: TTimeTick);
var
  tk: TTimeTick;
begin
  tk := GetTimeTick;
  FCritical__.Lock;
  if FDrawEngine_Pool.Num > 0 then
    with FDrawEngine_Pool.repeat_ do
      repeat
        if tk - Queue^.Data.LastActivted > tick then
            FDrawEngine_Pool.Push_To_Recycle_Pool(Queue);
      until not Next;
  FDrawEngine_Pool.Free_Recycle_Pool;
  FCritical__.UnLock;
end;

procedure TDrawEnginePool.Progress(deltaTime: Double);
begin
  ClearActivtedTimeOut(60 * 1000);
  FPostProgress.Progress(deltaTime);
  FCritical__.Lock;
  if FDrawEngine_Pool.Num > 0 then
    with FDrawEngine_Pool.repeat_ do
      repeat
          Queue^.Data.DrawEng.Progress(deltaTime);
      until not Next;
  FLastDeltaTime := deltaTime;
  FCritical__.UnLock;
end;

function TDrawEnginePool.Progress(): Double;
begin
  FCadEng.Progress();
  Result := FLastDeltaTime;
end;

function TDrawEnginePool.GetEng(const Bind_Obj: TCore_Object; const Draw: TDrawEngineInterface): TDrawEngine;
var
  p: TDrawEngine_Pool_Data_List_Decl.PQueueStruct;
begin
  FCritical__.Lock;
  if FDrawEngine_Pool.Num > 0 then
    with FDrawEngine_Pool.repeat_ do
      repeat
        if Queue^.Data.Bind_Obj = Bind_Obj then
          begin
            Queue^.Data.LastActivted := GetTimeTick();
            if Queue^.Data.DrawEng.FDrawInterface <> Draw then
                Queue^.Data.DrawEng.FDrawInterface := Draw;
            Queue^.Data.DrawEng.SetSize;
            FDrawEngine_Pool.MoveToFirst(Queue);
            Result := Queue^.Data.DrawEng;
            FCritical__.UnLock;
            exit;
          end;
      until not Next;

  p := FDrawEngine_Pool.Add_Null;
  p^.Data.DrawEng := FDrawEngineClass.Create;
  p^.Data.DrawEng.FDrawInterface := Draw;
  p^.Data.DrawEng.ViewOptions := [];
  p^.Data.Bind_Obj := Bind_Obj;
  p^.Data.LastActivted := GetTimeTick;
  p^.Data.DrawEng.SetSize;
  FDrawEngine_Pool.MoveToFirst(p);
  Result := p^.Data.DrawEng;
  FCritical__.UnLock;
end;

function TDrawEnginePool.GetEng(const Bind_Obj: TCore_Object): TDrawEngine;
var
  p: TDrawEngine_Pool_Data_List_Decl.PQueueStruct;
begin
  FCritical__.Lock;
  if FDrawEngine_Pool.Num > 0 then
    with FDrawEngine_Pool.repeat_ do
      repeat
        if Queue^.Data.Bind_Obj = Bind_Obj then
          begin
            Queue^.Data.LastActivted := GetTimeTick();
            FDrawEngine_Pool.MoveToFirst(Queue);
            Result := Queue^.Data.DrawEng;
            FCritical__.UnLock;
            exit;
          end;
      until not Next;

  p := FDrawEngine_Pool.Add_Null;
  p^.Data.DrawEng := FDrawEngineClass.Create;
  p^.Data.DrawEng.ViewOptions := [];
  p^.Data.Bind_Obj := Bind_Obj;
  p^.Data.LastActivted := GetTimeTick;
  FDrawEngine_Pool.MoveToFirst(p);
  Result := p^.Data.DrawEng;
  FCritical__.UnLock;
end;

function TDrawEnginePool.EngNum: NativeInt;
begin
  Result := FDrawEngine_Pool.Num;
end;

function TDrawEngine_Raster.DEColor2RasterColor(const COLOR: TDEColor): TRasterColor;
begin
  Result := RasterColorF(COLOR[0], COLOR[1], COLOR[2], COLOR[3]);
end;

function TDrawEngine_Raster.DEColor2RasterColor(const COLOR: TDEColor; const Alpha: Byte): TRasterColor;
begin
  Result := RasterColorF(COLOR[0], COLOR[1], COLOR[2], COLOR[3]);
end;

constructor TDrawEngine_Raster.Create;
begin
  inherited Create;
  FEngine := nil;
  FMemory := DefaultTextureClass.Create;
  FWorkRaster := nil;
  FUsedAgg := True;
  FFreeEngine := False;
  FTextCoordinates := TSoftRaster_TextCoordinate_List.Create;
end;

destructor TDrawEngine_Raster.Destroy;
begin
  disposeObject(FMemory);
  if (FFreeEngine) and (FEngine <> nil) then
      disposeObject(FEngine);
  disposeObject(FTextCoordinates);
  inherited Destroy;
end;

procedure TDrawEngine_Raster.SetSize(r: TDERect);
begin
  if not FMemory.IsMemoryMap then
      FMemory.SetSize(Round(RectWidth(r)), Round(RectHeight(r)), RColor(0, 0, 0, 0));
end;

procedure TDrawEngine_Raster.SetLineWidth(w: TDEFloat);
begin
  if not FUsedAgg then
      exit;

  FMemory.Agg.LineWidth := w
end;

procedure TDrawEngine_Raster.DrawDotLine(pt1, pt2: TDEVec; COLOR: TDEColor);
var
  cb: TDERect;
begin
  if FClipNeed then
    begin
      cb := ClipBox;
      if (Min(pt1[0], pt2[0]) >= cb[1, 0]) or (Max(pt1[0], pt2[0]) <= cb[0, 0]) or
        (Min(pt1[1], pt2[1]) >= cb[1, 1]) or (Max(pt1[1], pt2[1]) <= cb[0, 1]) then
          Exit;
    end;
  FMemory.LineF(pt1, pt2, DEColor2RasterColor(COLOR), True);
end;

procedure TDrawEngine_Raster.DrawLine(pt1, pt2: TDEVec; COLOR: TDEColor);
var
  cb: TDERect;
begin
  if FClipNeed then
    begin
      { a hair line cannot be cut in half by TMRaster, so a line whose bounding
        box misses the clip is dropped and one that touches it is drawn whole }
      cb := ClipBox;
      if (Min(pt1[0], pt2[0]) >= cb[1, 0]) or (Max(pt1[0], pt2[0]) <= cb[0, 0]) or
        (Min(pt1[1], pt2[1]) >= cb[1, 1]) or (Max(pt1[1], pt2[1]) <= cb[0, 1]) then
          Exit;
    end;
  FMemory.LineF(pt1, pt2, DEColor2RasterColor(COLOR), True);
end;

procedure TDrawEngine_Raster.DrawRect(r: TDERect; Angle: TDEFloat; COLOR: TDEColor);
var
  cb: TDERect;
begin
  if FClipNeed then
    begin
      cb := ClipBox;
      if (r[0, 0] >= cb[1, 0]) or (r[1, 0] <= cb[0, 0]) or (r[0, 1] >= cb[1, 1]) or (r[1, 1] <= cb[0, 1]) then
          Exit;
    end;
  FMemory.DrawRect(r, Angle, DEColor2RasterColor(COLOR));
end;

procedure TDrawEngine_Raster.FillRect(r: TDERect; Angle: TDEFloat; COLOR: TDEColor);
begin
  if FClipNeed then
    begin
      { a filled box is one solid run per line, so it can be cut exactly }
      r := DEClip_Intersect(r, ClipBox);
      if (r[1, 0] <= r[0, 0]) or (r[1, 1] <= r[0, 1]) then
          Exit;
    end;
  FMemory.FillRect(r, Angle, DEColor2RasterColor(COLOR));
end;

procedure TDrawEngine_Raster.DrawEllipse(r: TDERect; COLOR: TDEColor);
var
  C: TDEVec;
  cb: TDERect;
begin
  if FClipNeed then
    begin
      cb := ClipBox;
      if (r[0, 0] >= cb[1, 0]) or (r[1, 0] <= cb[0, 0]) or (r[0, 1] >= cb[1, 1]) or (r[1, 1] <= cb[0, 1]) then
          Exit;
    end;
  C := RectCentre(r);
  FMemory.DrawEllipse(C, RectWidth(r) * 0.5, RectHeight(r) * 0.5, DEColor2RasterColor(COLOR));
end;

procedure TDrawEngine_Raster.FillEllipse(r: TDERect; COLOR: TDEColor);
var
  C: TDEVec;
  cb: TDERect;
begin
  if FClipNeed then
    begin
      cb := ClipBox;
      if (r[0, 0] >= cb[1, 0]) or (r[1, 0] <= cb[0, 0]) or (r[0, 1] >= cb[1, 1]) or (r[1, 1] <= cb[0, 1]) then
          Exit;
    end;
  C := RectCentre(r);
  FMemory.FillEllipse(C, RectWidth(r) * 0.5, RectHeight(r) * 0.5, DEColor2RasterColor(COLOR));
end;

procedure TDrawEngine_Raster.FillPolygon(PolygonBuff: TArrayVec2; COLOR: TDEColor);
var
  cb: TDERect;
  i: Integer;
  x0, y0, x1, y1: TDEFloat;
begin
  if FClipNeed then
    begin
      if Length(PolygonBuff) = 0 then
          Exit;
      cb := ClipBox;
      x0 := PolygonBuff[0][0];
      y0 := PolygonBuff[0][1];
      x1 := x0;
      y1 := y0;
      for i := 1 to Length(PolygonBuff) - 1 do
        begin
          x0 := Min(x0, PolygonBuff[i][0]);
          y0 := Min(y0, PolygonBuff[i][1]);
          x1 := Max(x1, PolygonBuff[i][0]);
          y1 := Max(y1, PolygonBuff[i][1]);
        end;
      if (x0 >= cb[1, 0]) or (x1 <= cb[0, 0]) or (y0 >= cb[1, 1]) or (y1 <= cb[0, 1]) then
          Exit;
    end;
  FMemory.FillPolygon(PolygonBuff, DEColor2RasterColor(COLOR));
end;

procedure TDrawEngine_Raster.DrawText(Shadow: Boolean; Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat);
var
  vSiz: TDEVec;
  x, y: TDEFloat;
  DrawCoordinate, BoundBoxCoordinate: TArrayV2R4;
  i: Integer;
  info: TSoftRaster_TextCoordinate;
  cb: TDERect;
begin
  vSiz := FMemory.TextSize(Text, Size);
  if center then
    begin
      x := r[0, 0] + (RectWidth(r) - vSiz[0]) * 0.5;
      y := r[0, 1] + (RectHeight(r) - vSiz[1]) * 0.5;
    end
  else
    begin
      x := r[0, 0];
      y := r[0, 1];
    end;
  if FClipNeed then
    begin
      { glyphs are stamped one by one by TMRaster; a whole string that misses
        the clip is skipped, one that touches it is drawn in full }
      cb := ClipBox;
      if (x >= cb[1, 0]) or (y >= cb[1, 1]) or (x + vSiz[0] <= cb[0, 0]) or (y + vSiz[1] <= cb[0, 1]) then
          Exit;
    end;
  FMemory.DrawText(Text, Round(x), Round(y), RotateVec, Angle, 1.0, Size, DEColor2RasterColor(COLOR));

  if not Shadow then
    begin
      { compute text coordinates }
      FMemory.ComputeDrawTextCoordinate(Text, Round(x), Round(y), RotateVec, Angle, Size, DrawCoordinate, BoundBoxCoordinate);
      for i := 0 to length(DrawCoordinate) - 1 do
        begin
          info.C := Text[FirstCharPos + i];
          info.DrawBox := DrawCoordinate[i];
          info.BoundBox := BoundBoxCoordinate[i];
          FTextCoordinates.Add(info);
        end;
      SetLength(DrawCoordinate, 0);
      SetLength(BoundBoxCoordinate, 0);
    end;
end;

procedure TDrawEngine_Raster.DrawPicture(Shadow: Boolean; t: TCore_Object; Sour, Dest: TDE4V; Alpha: TDEFloat);
var
  d, s, cb, inter, ns: TDERect;
  sx, sy: TDEFloat;
begin
  if t is TDETexture then
      TDETexture(t).DrawUsage;

  if FClipNeed then
    begin
      { axis aligned quads can be cut exactly on both sides: trim the
        destination and move the source window by the same fraction }
      d := Dest.MakeRectV2;
      cb := ClipBox;
      inter := DEClip_Intersect(d, cb);
      if (inter[1, 0] <= inter[0, 0]) or (inter[1, 1] <= inter[0, 1]) then
          Exit;
      if (Dest.Angle = 0) and (Sour.Angle = 0) and
        ((inter[0, 0] <> d[0, 0]) or (inter[0, 1] <> d[0, 1]) or
        (inter[1, 0] <> d[1, 0]) or (inter[1, 1] <> d[1, 1])) then
        begin
          s := Sour.MakeRectV2;
          sx := 0;
          sy := 0;
          if RectWidth(d) <> 0 then
              sx := RectWidth(s) / RectWidth(d);
          if RectHeight(d) <> 0 then
              sy := RectHeight(s) / RectHeight(d);
          ns[0, 0] := s[0, 0] + (inter[0, 0] - d[0, 0]) * sx;
          ns[0, 1] := s[0, 1] + (inter[0, 1] - d[0, 1]) * sy;
          ns[1, 0] := s[0, 0] + (inter[1, 0] - d[0, 0]) * sx;
          ns[1, 1] := s[0, 1] + (inter[1, 1] - d[0, 1]) * sy;
          Sour := TDE4V.Init(ns, 0);
          Dest := TDE4V.Init(inter, 0);
        end;
    end;

  if t is TMRaster then
      TMRaster(t).ProjectionTo(FMemory, TV2Rect4.Init(Sour.MakeRectV2, Sour.Angle), TV2Rect4.Init(Dest.MakeRectV2, Dest.Angle), True, Alpha)
  else
      DoStatus('texture error! ' + t.ClassName);
end;

procedure TDrawEngine_Raster.Flush;
begin
  { A raster pass renders straight into WorkMemory, so every flush changes the
    caller's raster without changing its pointer or size.  Mark it dirty here;
    texture presenters (OpenGL externals and FMX TBitmap cache) watch IsChanged
    to re-upload the pixels on the next frame. }
  if FWorkRaster <> nil then
      FWorkRaster.IsChanged := True;
end;

procedure TDrawEngine_Raster.ResetState;
begin
end;

procedure TDrawEngine_Raster.BeginDraw;
begin
  if FUsedAgg then
      FMemory.OpenAgg
  else
      FMemory.CloseAgg;
  FTextCoordinates.Clear;
end;

procedure TDrawEngine_Raster.EndDraw;
begin
  if not FUsedAgg then
      FMemory.CloseAgg;
end;

function TDrawEngine_Raster.CurrentScreenSize: TDEVec;
begin
  Result := FMemory.SizeOf2DPoint;
end;

function TDrawEngine_Raster.GetTextSize(const Text: SystemString; Size: TDEFloat): TDEVec;
begin
  Result := FMemory.TextSize(Text, Size);
end;

function TDrawEngine_Raster.GetTextInkSize(const Text: SystemString; Size: TDEFloat): TDEVec;
begin
  Result := FMemory.TextInkSize(Text, Size);
end;

function TDrawEngine_Raster.GetTextInkTop(const Text: SystemString; Size: TDEFloat): TDEFloat;
var
  s: TVec2;
begin
  s := FMemory.TextInkSize(Text, Size, Result);
end;

function TDrawEngine_Raster.ReadyOK: Boolean;
begin
  Result := True;
end;

function TDrawEngine_Raster.Engine: TDrawEngine;
begin
  if FEngine = nil then
    begin
      FEngine := TDrawEngineClass.Create;
      FFreeEngine := True;
    end;
  FEngine.FDrawInterface := Self;
  Result := FEngine;
end;

function TDrawTextExpressionRunTime.cc(v: Variant): TDEFloat;
begin
  if v > 1 then
      Result := v / $FF
  else
      Result := v;
end;

function TDrawTextExpressionRunTime.oprt_size(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
begin
  Result := Size^;
  if length(Param) > 0 then
      Size^ := Param[0];
end;

function TDrawTextExpressionRunTime.oprt_id(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
begin
  Result := ID^;
  if length(Param) > 0 then
      ID^ := Param[0];
end;

function TDrawTextExpressionRunTime.oprt_line(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
begin
  Result := BOX_Line^;
  if length(Param) > 0 then
      BOX_Line^ := Param[0];
end;

function TDrawTextExpressionRunTime.oprt_box_rgba(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  i: Integer;
begin
  Result := 0;
  BOX_COLOR^[3] := 1.0;
  for i := 0 to Min(4, length(Param)) - 1 do
      BOX_COLOR^[i] := cc(Param[i]);
end;

function TDrawTextExpressionRunTime.oprt_rgba(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  i: Integer;
begin
  Result := 0;
  COLOR^[3] := 1.0;
  for i := 0 to Min(4, length(Param)) - 1 do
      COLOR^[i] := cc(Param[i]);
end;

function TDrawTextExpressionRunTime.oprt_bgra(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  i: Integer;
begin
  Result := 0;
  for i := 0 to Min(4, length(Param)) - 1 do
      COLOR^[i] := cc(Param[i]);
  TSwap<TGeoFloat>.Do_(COLOR^[0], COLOR^[2]);
end;

function TDrawTextExpressionRunTime.oprt_red(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
begin
  Result := 0;
  if length(Param) > 0 then
      COLOR^[0] := cc(Param[0]);
end;

function TDrawTextExpressionRunTime.oprt_green(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
begin
  Result := 0;
  if length(Param) > 0 then
      COLOR^[1] := cc(Param[0]);
end;

function TDrawTextExpressionRunTime.oprt_blue(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
begin
  Result := 0;
  if length(Param) > 0 then
      COLOR^[2] := cc(Param[0]);
end;

function TDrawTextExpressionRunTime.oprt_alpha(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
begin
  Result := 0;
  if length(Param) > 0 then
      COLOR^[3] := cc(Param[0]);
end;

function TDrawTextExpressionRunTime.oprt_r(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
begin
  Result := COLOR^[0];
end;

function TDrawTextExpressionRunTime.oprt_g(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
begin
  Result := COLOR^[1];
end;

function TDrawTextExpressionRunTime.oprt_b(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
begin
  Result := COLOR^[2];
end;

function TDrawTextExpressionRunTime.oprt_a(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
begin
  Result := COLOR^[3];
end;

function TDrawTextExpressionRunTime.oprt_BK_rgba(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  i: Integer;
begin
  Result := 0;
  BK_COLOR^[3] := 1.0;
  for i := 0 to Min(4, length(Param)) - 1 do
      BK_COLOR^[i] := cc(Param[i]);
end;

function TDrawTextExpressionRunTime.oprt_BK_bgra(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
var
  i: Integer;
begin
  Result := 0;
  for i := 0 to Min(4, length(Param)) - 1 do
      BK_COLOR^[i] := cc(Param[i]);
  TSwap<TGeoFloat>.Do_(BK_COLOR^[0], BK_COLOR^[2]);
end;

function TDrawTextExpressionRunTime.oprt_BK_red(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
begin
  Result := 0;
  if length(Param) > 0 then
      BK_COLOR^[0] := cc(Param[0]);
end;

function TDrawTextExpressionRunTime.oprt_BK_green(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
begin
  Result := 0;
  if length(Param) > 0 then
      BK_COLOR^[1] := cc(Param[0]);
end;

function TDrawTextExpressionRunTime.oprt_BK_blue(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
begin
  Result := 0;
  if length(Param) > 0 then
      BK_COLOR^[2] := cc(Param[0]);
end;

function TDrawTextExpressionRunTime.oprt_BK_alpha(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
begin
  Result := 0;
  if length(Param) > 0 then
      BK_COLOR^[3] := cc(Param[0]);
end;

function TDrawTextExpressionRunTime.oprt_BK_r(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
begin
  Result := BK_COLOR^[0];
end;

function TDrawTextExpressionRunTime.oprt_BK_g(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
begin
  Result := BK_COLOR^[1];
end;

function TDrawTextExpressionRunTime.oprt_BK_b(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
begin
  Result := BK_COLOR^[2];
end;

function TDrawTextExpressionRunTime.oprt_BK_a(OpRunTime: TOpCustomRunTime; OP_RT_Data: POpRTData; var Param: TOpParam): Variant;
begin
  Result := BK_COLOR^[3];
end;

constructor TDrawTextExpressionRunTime.CustomCreate(maxHashLen: Integer);
begin
  inherited CustomCreate(maxHashLen);
  Size := nil;
  COLOR := nil;
  BK_COLOR := nil;
  ID := nil;
  BOX_COLOR := nil;
  BOX_Line := nil;
end;

destructor TDrawTextExpressionRunTime.Destroy;
begin
  inherited Destroy;
end;

procedure TDrawTextExpressionRunTime.PrepareRegistation;
begin
  inherited PrepareRegistation;
  Reg_RT_OpM('size', oprt_size);
  Reg_RT_OpM('s', oprt_size);
  Reg_RT_OpM('siz', oprt_size);

  Reg_RT_OpM('id', oprt_id);

  Reg_RT_OpM('l', oprt_line);
  Reg_RT_OpM('line', oprt_line);
  Reg_RT_OpM('boxline', oprt_line);
  Reg_RT_OpM('box_line', oprt_line);

  Reg_RT_OpM('boxcolor', oprt_box_rgba);
  Reg_RT_OpM('box', oprt_box_rgba);
  Reg_RT_OpM('box_color', oprt_box_rgba);

  Reg_RT_OpM('c', oprt_rgba);
  Reg_RT_OpM('cr', oprt_rgba);
  Reg_RT_OpM('color', oprt_rgba);
  Reg_RT_OpM('setcolor', oprt_rgba);
  Reg_RT_OpM('rgb', oprt_rgba);
  Reg_RT_OpM('rgba', oprt_rgba);

  Reg_RT_OpM('bgr', oprt_bgra);
  Reg_RT_OpM('bgra', oprt_bgra);

  Reg_RT_OpM('red', oprt_red);
  Reg_RT_OpM('green', oprt_green);
  Reg_RT_OpM('blue', oprt_blue);
  Reg_RT_OpM('alpha', oprt_alpha);

  Reg_RT_OpM('r', oprt_r);
  Reg_RT_OpM('g', oprt_g);
  Reg_RT_OpM('b', oprt_b);
  Reg_RT_OpM('a', oprt_a);

  Reg_RT_OpM('bk', oprt_BK_rgba);

  Reg_RT_OpM('bk_c', oprt_BK_rgba);
  Reg_RT_OpM('bk_cr', oprt_BK_rgba);
  Reg_RT_OpM('bk_color', oprt_BK_rgba);
  Reg_RT_OpM('bk_setcolor', oprt_BK_rgba);
  Reg_RT_OpM('bk_rgb', oprt_BK_rgba);
  Reg_RT_OpM('bk_rgba', oprt_BK_rgba);

  Reg_RT_OpM('bk_bgr', oprt_BK_bgra);
  Reg_RT_OpM('bk_bgra', oprt_BK_bgra);

  Reg_RT_OpM('bk_red', oprt_BK_red);
  Reg_RT_OpM('bk_green', oprt_BK_green);
  Reg_RT_OpM('bk_blue', oprt_BK_blue);
  Reg_RT_OpM('bk_alpha', oprt_BK_alpha);

  Reg_RT_OpM('bk_r', oprt_BK_r);
  Reg_RT_OpM('bk_g', oprt_BK_g);
  Reg_RT_OpM('bk_b', oprt_BK_b);
  Reg_RT_OpM('bk_a', oprt_BK_a);
end;

procedure TDrawEngine_Raster.SetWorkMemory(m: TMRaster);
begin
  FWorkRaster := m;
  Memory.SetWorkMemory(m);
  Engine.SetSize(m);
end;

constructor TDeflectionPolygonListRenderer.Create;
begin
  inherited Create;
  Critical := TCritical.Create('TDeflectionPolygonListRenderer.Critical');
  RendererConfigure := THashTextEngine.Create;
end;

destructor TDeflectionPolygonListRenderer.Destroy;
begin
  disposeObject(RendererConfigure);
  disposeObject(Critical);
  inherited Destroy;
end;

procedure TDeflectionPolygonListRenderer.RebuildConfigure(clear_: Boolean);
var
  i: Integer;
  Poly: TDeflectionPolygon;
begin
  if clear_ then
      RendererConfigure.Clear;
  for i := 0 to Count - 1 do
    begin
      Poly := Items[i];
      if (Poly.Name <> '') and (not RendererConfigure.Exists(Poly.Name)) then
        begin
          RendererConfigure.HitString[Poly.Name, 'LineStyle'] := 'Polygon';
          RendererConfigure.HitString[Poly.Name, 'LineWidth'] := '1';
          RendererConfigure.HitString[Poly.Name, 'LineColor'] := '1,1,1';
          RendererConfigure.HitString[Poly.Name, 'LineAlpha'] := '1.0';
          RendererConfigure.HitString[Poly.Name, 'LineVisible'] := 'True';

          RendererConfigure.HitString[Poly.Name, 'FillStyle'] := 'Polygon';
          RendererConfigure.HitString[Poly.Name, 'FillColor'] := '0.5,0.5,0.5';
          RendererConfigure.HitString[Poly.Name, 'FillAlpha'] := '0.5';
          RendererConfigure.HitString[Poly.Name, 'FillVisible'] := 'True';

          RendererConfigure.HitString[Poly.Name, 'Text'] := Poly.Name;
          RendererConfigure.HitString[Poly.Name, 'TextColor'] := '1,1,1';
          RendererConfigure.HitString[Poly.Name, 'TextAlpha'] := '1.0';
          RendererConfigure.HitString[Poly.Name, 'TextSize'] := '12';
          RendererConfigure.HitString[Poly.Name, 'TextVisible'] := 'True';
        end;
    end;
end;

procedure TDeflectionPolygonListRenderer.RebuildConfigure;
begin
  RebuildConfigure(True);
end;

procedure TDeflectionPolygonListRenderer.BuildRendererConfigure(FileName: SystemString);
begin
  RebuildConfigure;
  RendererConfigure.SaveToFile(FileName);
end;

procedure TDeflectionPolygonListRenderer.BuildRendererConfigure(stream: TCore_Stream);
begin
  RebuildConfigure;
  RendererConfigure.SaveToStream(stream);
end;

procedure TDeflectionPolygonListRenderer.SaveRendererConfigure(stream: TCore_Stream);
begin
  RebuildConfigure(False);
  RendererConfigure.SaveToStream(stream);
end;

procedure TDeflectionPolygonListRenderer.SaveRendererConfigure(FileName: SystemString);
begin
  RebuildConfigure(False);
  RendererConfigure.SaveToFile(FileName);
end;

procedure TDeflectionPolygonListRenderer.LoadRendererConfigure(stream: TCore_Stream);
begin
  RendererConfigure.Clear;
  RendererConfigure.LoadFromStream(stream);
  RebuildConfigure(False);
end;

procedure TDeflectionPolygonListRenderer.LoadRendererConfigure(FileName: SystemString);
begin
  RendererConfigure.Clear;
  RendererConfigure.LoadFromFile(FileName);
  RebuildConfigure(False);
end;

procedure TDeflectionPolygonListRenderer.Render(D: TDrawEngine; Dest: TDERect; InScene: Boolean);
type
  TRenderStyle = (rsInsideSpline, rsOutsideSpline, rsPolygon);

  function RS(s: TPascalString): TRenderStyle;
  begin
    if s.Same('InsideSpline', 'Inside', 'In') then
        Result := rsInsideSpline
    else if s.Same('OutsideSpline', 'Outside', 'Out') then
        Result := rsOutsideSpline
    else
        Result := rsPolygon
  end;

var
  nl: TListPascalString;
  i: Integer;
  Poly: TDeflectionPolygon;
  s: TRenderStyle;
  buff: TArrayVec2;
  color3: TVec3;
  Alpha: TGeoFloat;
  Width: TGeoFloat;
  Text: SystemString;
  TextSize: TGeoFloat;
  lb, le, sizV2: TDEVec;
begin
  nl := TListPascalString.Create;
  RendererConfigure.GetSectionList(nl);

  for i := 0 to nl.Count - 1 do
    begin
      Poly := FindPolygon(nl[i]);
      if Poly <> nil then
        begin
          if umlStrToBool(RendererConfigure.GetDefaultText(Poly.Name, 'FillVisible', 'False')) then
            begin
              s := RS(RendererConfigure.GetDefaultText(Poly.Name, 'FillStyle', 'Polygon'));
              case s of
                rsInsideSpline: buff := Poly.BuildProjectionSplineSmoothInSideClosedArray(BackgroundBox, Dest);
                rsOutsideSpline: buff := Poly.BuildProjectionSplineSmoothOutSideClosedArray(BackgroundBox, Dest);
                else buff := Poly.BuildProjectionArray(BackgroundBox, Dest);
              end;
              color3 := StrToVec3(RendererConfigure.GetDefaultText(Poly.Name, 'FillColor', '0.5,0.5,0.5'));
              Alpha := umlStrToFloat(RendererConfigure.GetDefaultText(Poly.Name, 'FillAlpha', '0.5'), 0.5);

              if InScene then
                  D.FillPolygonInScene(buff, DEColor(color3, Alpha))
              else
                  D.FillPolygon(buff, DEColor(color3, Alpha));
              SetLength(buff, 0);
            end;

          if umlStrToBool(RendererConfigure.GetDefaultText(Poly.Name, 'LineVisible', 'False')) then
            begin
              s := RS(RendererConfigure.GetDefaultText(Poly.Name, 'LineStyle', 'Polygon'));
              case s of
                rsInsideSpline: buff := Poly.BuildProjectionSplineSmoothInSideClosedArray(BackgroundBox, Dest);
                rsOutsideSpline: buff := Poly.BuildProjectionSplineSmoothOutSideClosedArray(BackgroundBox, Dest);
                else buff := Poly.BuildProjectionArray(BackgroundBox, Dest);
              end;
              color3 := StrToVec3(RendererConfigure.GetDefaultText(Poly.Name, 'LineColor', '1,1,1'));
              Alpha := umlStrToFloat(RendererConfigure.GetDefaultText(Poly.Name, 'LineAlpha', '1.0'), 1.0);
              Width := umlStrToFloat(RendererConfigure.GetDefaultText(Poly.Name, 'LineWidth', '1.0'), 1.0);

              if InScene then
                  D.DrawPolygonInScene(buff, DEColor(color3, Alpha), Width)
              else
                  D.DrawPolygon(buff, DEColor(color3, Alpha), Width);

              SetLength(buff, 0);
            end;

          if umlStrToBool(RendererConfigure.GetDefaultText(Poly.Name, 'TextVisible', 'False')) then
            begin
              Text := RendererConfigure.GetDefaultText(Poly.Name, 'Text', Poly.Name);
              color3 := StrToVec3(RendererConfigure.GetDefaultText(Poly.Name, 'TextColor', '1,1,1'));
              Alpha := umlStrToFloat(RendererConfigure.GetDefaultText(Poly.Name, 'TextAlpha', '1'), 1);
              TextSize := umlStrToFloat(RendererConfigure.GetDefaultText(Poly.Name, 'TextSize', '12'), 12);

              sizV2 := D.GetTextSize(Text, TextSize);

              le := RectProjection(BackgroundBox, Dest, Poly.Position);
              lb := RectProjection(BackgroundBox, Dest, PointRotation(Poly.Position, sizV2[0], Poly.Angle));

              D.BeginCaptureShadow(Vec2(1, 1), 0.9);
              if InScene then
                  D.DrawTextInScene(lb, le, Text, TextSize, DEColor(color3, Alpha))
              else
                  D.DrawText(lb, le, Text, TextSize, DEColor(color3, Alpha));
              D.EndCaptureShadow;
            end;
        end;
    end;
  disposeObject(nl);
end;

constructor TScroll_Text_Data_Source.Create;
begin
  inherited Create;
  Forever := False;
  LifeTime := 0;
  TextSize := 11;
  TextColor := DEColor(1, 1, 1);
  BKColor := DEColor(0, 0, 0);
  Text := '';
  Tag := nil;
end;

destructor TScroll_Text_Data_Source.Destroy;
begin
  Forever := False;
  LifeTime := 0;
  TextSize := 11;
  TextColor := DEColor(1, 1, 1);
  BKColor := DEColor(0, 0, 0);
  Text := '';
  Tag := nil;
  inherited Destroy;
end;

procedure TScroll_Text_Data_Source_Pool.DoFree(var Data: TScroll_Text_Data_Source);
begin
  if Data <> nil then
    begin
      Data.Ptr_QueueStruct__ := nil;
      DisposeObjectAndNil(Data);
    end;
end;

procedure TDrawEngine.SetDrawInterface(const Value: TDrawEngineInterface);
begin
  if Value = nil then
      FDrawInterface := FRasterization
  else
      FDrawInterface := Value;
end;

procedure TDrawEngine.DoFlush;
begin
end;

function TDrawEngine.DoTapDown(x, y: TDEFloat): Boolean;
begin
  Result := False;
end;

function TDrawEngine.DoTapMove(x, y: TDEFloat): Boolean;
begin
  Result := False;
end;

function TDrawEngine.DoTapUp(x, y: TDEFloat): Boolean;
begin
  Result := False;
end;

function TDrawEngine.GetUserVariants: THashVariantList;
begin
  if FUserVariants = nil then
      FUserVariants := THashVariantList.Create;

  Result := FUserVariants;
end;

function TDrawEngine.GetUserObjects: THashObjectList;
begin
  if FUserObjects = nil then
      FUserObjects := THashObjectList.Create(False);

  Result := FUserObjects;
end;

function TDrawEngine.GetUserAutoFreeObjects: THashObjectList;
begin
  if FUserAutoFreeObjects = nil then
      FUserAutoFreeObjects := THashObjectList.Create(True);

  Result := FUserAutoFreeObjects;
end;

procedure TDrawEngine.CadencerProgress(const deltaTime, newTime: Double);
begin
  Progress(deltaTime);
end;

constructor TDrawEngine.Create;
begin
  inherited Create;

  FRasterization := TDrawEngine_Raster.Create;
  FRasterization.FEngine := Self;
  FRasterization.FFreeEngine := False;
  FDrawInterface := FRasterization;

  FDrawCommand := TDrawQueue.Create(Self);
  FDrawExecute := TDrawExecute.Create(Self);

  FMinimize_Metric := 1.0;

  Scale := 1.0;
  Offset := DEVec(0, 0);

  FCommandCounter := 0;
  FPerformaceCounter := 0;
  FLastPerformaceTime := GetTimeTick;
  FFrameCounterOfPerSec := 0;
  FCommandCounterOfPerSec := 0;
  FWidth := 0;
  FHeight := 0;
  FLastDeltaTime := 0;
  FLastNewTime := 0;
  FViewOptions := [voFPS, voEdge];

  FScroll_Text_Direction := TScroll_Text_Direction.stdLB;
  FScroll_Text_Offset := DEVec(5, 5);
  FLast_Draw_Info := '';
  FFPS_Addional_Info := '';

  FTextSizeCache := TText_Size_Cache_Pool.Create(2000, Vec2(0, 0));

  FMaxScrollText := 100;
  FScroll_Text_Pool := TScroll_Text_Data_Source_Pool.Create;

  FDownPT := NULLPoint;
  FMovePT := NULLPoint;
  FUpPT := NULLPoint;
  FLastAcceptDownUI := nil;
  FUI_Pool := TDrawEngine_UI_Pool.Create;

  FSequence_Animation_Pool := TSequence_Animation_Base_Pool.Create;
  FParticles_Pool := TParticles_Pool.Create;
  FLastDynamicSeqenceFlag := 0;

  FCadencerEng := TCadencer.Create;
  FCadencerEng.ProgressInterface := Self;
  FPostProgress := TN_Progress_Tool.Create;

  FFPS_Info_Offset := DEVec(5, 5);
  FFPSFontSize := 12;
  FFPSFontColor := DEColor(1, 1, 1, 1);
  FScreenFrameColor := DEColor(0.5, 0.2, 0.2, 0.5);
  FScreenFrameSize := 1;

  FTextureLibrary := THashObjectList.Create(True);
  FOnGetTexture := nil;

  FDefaultTexture := DefaultTextureClass.Create;
  FDefaultTexture.SetSize(2, 2, RasterColorF(0, 0, 0, 1));

  SetLength(FPictureFlushInfo, 0);

  FTextureOutputStateBox := DERect(0, 0, 100, 100);

  FUserData := nil;
  FUserValue := Null;
  FUserVariants := nil;
  FUserObjects := nil;
  FUserAutoFreeObjects := nil;
end;

destructor TDrawEngine.Destroy;
var
  i: Integer;
begin
  ClearScrollText;
  ClearUI;

  disposeObject(FDrawCommand);
  disposeObject(FDrawExecute);
  disposeObject(FScroll_Text_Pool);
  disposeObject(FUI_Pool);
  disposeObject(FTextSizeCache);

  disposeObject(FSequence_Animation_Pool);

  ClearParticles;
  disposeObject(FParticles_Pool);
  disposeObject(FTextureLibrary);
  disposeObject(FDefaultTexture);

  disposeObject(FCadencerEng);
  disposeObject(FPostProgress);

  disposeObject(FRasterization);

  if FUserVariants <> nil then
      disposeObject(FUserVariants);
  if FUserObjects <> nil then
      disposeObject(FUserObjects);
  if FUserAutoFreeObjects <> nil then
      disposeObject(FUserAutoFreeObjects);
  inherited Destroy;
end;

function TDrawEngine.SceneToScreen(pt: TDEVec): TDEVec;
begin
  Result[0] := Offset[0] + (pt[0] * Scale);
  Result[1] := Offset[1] + (pt[1] * Scale);
end;

function TDrawEngine.SceneToScreen(x, y: TDEFloat): TDEVec;
begin
  Result := SceneToScreen(DEVec(x, y));
end;

function TDrawEngine.SceneToScreen(r: TDE4V): TDE4V;
begin
  Result := TDE4V.Init(SceneToScreen(r.MakeRectV2), r.Angle);
end;

function TDrawEngine.SceneToScreen(r: TDERect): TDERect;
begin
  Result[0] := SceneToScreen(r[0]);
  Result[1] := SceneToScreen(r[1]);
end;

function TDrawEngine.SceneToScreen(r: TRectf): TRectf;
begin
  Result := MakeRectf(SceneToScreen(RectV2(r)));
end;

function TDrawEngine.SceneToScreen(r: TRect): TRect;
begin
  Result := MakeRect(SceneToScreen(RectV2(r)));
end;

function TDrawEngine.SceneToScreen(r: TV2Rect4): TV2Rect4;
begin
  Result.LeftTop := SceneToScreen(r.LeftTop);
  Result.RightTop := SceneToScreen(r.RightTop);
  Result.RightBottom := SceneToScreen(r.RightBottom);
  Result.LeftBottom := SceneToScreen(r.LeftBottom);
end;

function TDrawEngine.SceneToScreen(buff: TArrayVec2): TArrayVec2;
var
  i: Integer;
begin
  SetLength(Result, length(buff));
  for i := 0 to length(buff) - 1 do
      Result[i] := SceneToScreen(buff[i]);
end;

function TDrawEngine.ScreenToScene(pt: TDEVec): TDEVec;
begin
  Result[0] := (pt[0] - Offset[0]) / Scale;
  Result[1] := (pt[1] - Offset[1]) / Scale;
end;

function TDrawEngine.ScreenToScene(x, y: TDEFloat): TDEVec;
begin
  Result := ScreenToScene(DEVec(x, y));
end;

function TDrawEngine.ScreenToScene(r: TDERect): TDERect;
begin
  Result[0] := ScreenToScene(r[0]);
  Result[1] := ScreenToScene(r[1]);
end;

function TDrawEngine.ScreenToScene(r: TRectf): TRectf;
begin
  Result := MakeRectf(ScreenToScene(RectV2(r)));
end;

function TDrawEngine.ScreenToScene(r: TRect): TRect;
begin
  Result := MakeRect(ScreenToScene(RectV2(r)));
end;

function TDrawEngine.ScreenToScene(r: TDE4V): TDE4V;
begin
  Result := TDE4V.Init(ScreenToScene(r.MakeRectV2), r.Angle);
end;

function TDrawEngine.ScreenToScene(r: TV2Rect4): TV2Rect4;
begin
  Result.LeftTop := ScreenToScene(r.LeftTop);
  Result.RightTop := ScreenToScene(r.RightTop);
  Result.RightBottom := ScreenToScene(r.RightBottom);
  Result.LeftBottom := ScreenToScene(r.LeftBottom);
end;

function TDrawEngine.ScreenToScene(buff: TArrayVec2): TArrayVec2;
var
  i: Integer;
begin
  SetLength(Result, length(buff));
  for i := 0 to length(buff) - 1 do
      Result[i] := ScreenToScene(buff[i]);
end;

function TDrawEngine.GetCameraR: TDERect;
begin
  Result := ScreenRectToScene;
end;

procedure TDrawEngine.SetCameraR(const Value: TDERect);
var
  r: TDERect;
begin
  r := RectFit(ScreenRect, Value, True);
  Scale := Width / RectWidth(r);
  Offset[0] := -(r[0, 0] * Scale);
  Offset[1] := -(r[0, 1] * Scale);
end;

function TDrawEngine.GetCamera_Centre: TDEVec;
begin
  Result := ScreenCentreToScene;
end;

procedure TDrawEngine.SetCamera_Centre(const Value: TDEVec);
var
  siz: TDEVec;
  hf: TDEFloat;
begin
  siz := Vec2Mul(RectSize(CameraR), 0.5);
  CameraR := RectV2(Value[0] - siz[0], Value[1] - siz[1], Value[0] + siz[0], Value[1] + siz[1]);
end;

function TDrawEngine.GetCamera_LeftTop: TDEVec;
begin
  Result := ScreenToScene(0, 0);
end;

procedure TDrawEngine.SetCamera_LeftTop(const Value: TDEVec);
var
  siz: TDEVec;
begin
  siz := RectSize(CameraR);
  CameraR := RectV2(Value[0], Value[1], Value[0] + siz[0], Value[1] + siz[1]);
end;

function TDrawEngine.GetCamera_RightBottom: TDEVec;
begin
  Result := ScreenToScene(Width, Height);
end;

procedure TDrawEngine.SetCamera_RightBottom(const Value: TDEVec);
var
  siz: TDEVec;
begin
  siz := RectSize(CameraR);
  CameraR := RectV2(Value[0] - siz[0], Value[1] - siz[1], Value[0], Value[1]);
end;

procedure TDrawEngine.ScaleCamera(f: TDEFloat);
var
  siz: TDEVec;
  sr: TDERect;
begin
  sr := ScreenRectToScene;
  siz := Vec2Div(RectSize(sr), f);
  SetCameraR(RectV2(RectCentre(sr), siz[0], siz[1]));
end;

procedure TDrawEngine.ScaleCameraFromWheelDelta(WheelDelta: Integer);
begin
  if WheelDelta > 0 then
      ScaleCamera(1.1)
  else
      ScaleCamera(0.9);
end;

procedure TDrawEngine.ResetCamera;
begin
  Scale := 1.0;
  Offset := DEVec(0, 0);
end;

function TDrawEngine.ReadyOK: Boolean;
begin
  Result := (FDrawInterface <> nil) and (FDrawInterface.ReadyOK);
end;

function TDrawEngine.ScreenCentreToScene: TDEVec;
begin
  Result := ScreenToScene(DEVec(Width * 0.5, Height * 0.5));
end;

function TDrawEngine.ScreenRectToScene: TDERect;
begin
  Result[0] := ScreenToScene(0, 0);
  Result[1] := ScreenToScene(Width, Height);
end;

function TDrawEngine.ScreenRectV2: TDERect;
begin
  Result[0] := NULLPoint;
  Result[1][0] := Width;
  Result[1][1] := Height;
end;

function TDrawEngine.ScreenV2Rect4: TV2Rect4;
begin
  Result := TV2Rect4.Init(Width, Height);
end;

procedure TDrawEngine.SetSize;
begin
  if ReadyOK then
      SetSize(FDrawInterface.CurrentScreenSize);
end;

procedure TDrawEngine.SetSize(w, h: TDEFloat);
begin
  FWidth := w;
  FHeight := h;
end;

procedure TDrawEngine.SetSize(siz: TDEVec);
begin
  FWidth := siz[0];
  FHeight := siz[1];
end;

procedure TDrawEngine.SetSize(raster: TMRaster);
begin
  SetSize(raster.Size2D);
end;

procedure TDrawEngine.SetSizeAndOffset(r: TDERect);
begin
  FWidth := RectWidth(r);
  FHeight := RectHeight(r);
  Offset := r[0];
end;

function TDrawEngine.Screen_Size_Vec: TDEVec;
begin
  Result[0] := FWidth;
  Result[1] := FHeight;
end;

function TDrawEngine.SceneWidth: TDEFloat;
begin
  Result := Width / Scale;
end;

function TDrawEngine.SceneHeight: TDEFloat;
begin
  Result := Height / Scale;
end;

function TDrawEngine.Scene_Size_Vec: TDEVec;
begin
  Result[0] := Width / Scale;
  Result[1] := Height / Scale;
end;

function TDrawEngine.Compute_Screen_Box(siz, SPos: TDEVec): TDERect;
begin
  Result := Compute_Scale_Position_To_Abs_Size(ScreenRectV2, siz, SPos);
end;

function TDrawEngine.Compute_Scale_Position_Box(sour_box: TDERect; siz, SPos: TDEVec): TDERect;
begin
  Result := Compute_Scale_Position_To_Abs_Size(ForwardRect(sour_box), siz, SPos);
end;

procedure TDrawEngine.SetDrawBounds(w, h: TDEFloat);
begin
  FWidth := w;
  FHeight := h;
  FDrawCommand.SetSize(DERect(0, 0, w, h));
end;

procedure TDrawEngine.SetDrawBounds(siz: TDEVec);
begin
  SetDrawBounds(siz[0], siz[1]);
end;

procedure TDrawEngine.SetDrawBounds(r: TDERect);
begin
  SetDrawBounds(RectWidth(r), RectHeight(r));
end;

procedure TDrawEngine.SetDrawBounds(r: TRectf);
begin
  SetDrawBounds(DERect(r));
end;

procedure TDrawEngine.ClearTextCache;
begin
  FTextSizeCache.Clear;
end;

function TDrawEngine.Compute_Text_Scale_Position_Box(box: TDERect; Text_: SystemString; TextSize: TDEFloat; SPos: TDEVec): TDERect;
begin
  Result := Compute_Scale_Position_To_Abs_Size(ForwardRect(box), GetTextSize(Text_, TextSize), SPos);
end;

function TDrawEngine.GetTextSize(const t: SystemString; Size: TDEFloat): TDEVec;
var
  buff: TDArraySegmentionText;
  n: SystemString;
begin
  if (FDrawInterface <> nil) and (t <> '') and (FDrawInterface.ReadyOK) then
    begin
      if Is_Segmention_Text(t) then
        begin
          n := umlFloatToStr(Size) + '_' + t;

          if not FTextSizeCache.Exists_Key(n) then
            begin
              buff := Get_Cache_Segmention_Text(t, Size, DEColor(1, 1, 1, 1), DEColor(0, 0, 0, 0), TDrawTextExpressionRunTime);
              FTextSizeCache.Add(n, GetTextSize(buff), False);
              if FTextSizeCache.Num > 2000 then
                  FTextSizeCache.Queue_Pool.Next;
            end;
          Result := FTextSizeCache[n];
        end
      else
        begin
          n := umlFloatToStr(Size) + '_' + t;
          if not FTextSizeCache.Exists_Key(n) then
            begin
              try
                  FTextSizeCache.Add(n, FDrawInterface.GetTextSize(t, Size), False);
              except
              end;
              if FTextSizeCache.Num > 2000 then
                  FTextSizeCache.Queue_Pool.Next;
            end;
          Result := FTextSizeCache[n];
        end;
    end
  else
      Result := DEVec(0, 0);
end;

function TDrawEngine.InkOrderPoint(nr: TDERect; const Text: SystemString; Size: TDEFloat): TDEVec;
var
  ink: TDEVec;
begin
  ink := GetTextInkSize(Text, Size);
  Result[0] := nr[0, 0] + (RectWidth(nr) - ink[0]) * 0.5;
  Result[1] := nr[0, 1] + (RectHeight(nr) - ink[1]) * 0.5 - GetTextInkTop(Text, Size);
end;

function TDrawEngine.GetTextInkTop(const Text: SystemString; Size: TDEFloat): TDEFloat;
begin
  if (FDrawInterface <> nil) and (FDrawInterface.ReadyOK) then
    begin
      Result := FDrawInterface.GetTextInkTop(Text, Size);
    end
  else
    Result := 0;
end;

function TDrawEngine.GetTextInkSize(const Text: SystemString; Size: TDEFloat): TDEVec;
begin
  if (FDrawInterface <> nil) and (Text <> '') and (FDrawInterface.ReadyOK) then
      Result := FDrawInterface.GetTextInkSize(Text, Size)
  else
      Result := DEVec(0, 0);
end;

function TDrawEngine.GetTextSize(const buff: TDSegmentionLine): TDEVec;
var
  i: Integer;
  r4_siz: TDEVec;
begin
  Result := DEVec(0, 0);

  if length(buff) = 0 then
      exit;

  for i := 0 to length(buff) - 1 do
    begin
      r4_siz := GetTextSize(buff[i].Text, buff[i].Size);
      Result[0] := Result[0] + r4_siz[0];
      if r4_siz[1] > Result[1] then
          Result[1] := r4_siz[1];
    end;
end;

function TDrawEngine.GetTextSize(const buff: TDArraySegmentionText): TDEVec;
var
  i: Integer;
  r4_siz: TDEVec;
begin
  Result := DEVec(0, 0);

  if length(buff) = 0 then
      exit;

  for i := 0 to length(buff) - 1 do
    begin
      r4_siz := GetTextSize(buff[i]);

      Result[1] := Result[1] + r4_siz[1];
      if r4_siz[0] > Result[0] then
          Result[0] := r4_siz[0];
    end;
end;

function TDrawEngine.GetTextSizeR(const Text: SystemString; Size: TDEFloat): TDERect;
begin
  Result[0] := NULLVec;
  Result[1] := GetTextSize(Text, Size);
end;

function TDrawEngine.GetTextSizeR(const buff: TDArraySegmentionText): TDERect;
begin
  Result[0] := NULLVec;
  Result[1] := GetTextSize(buff);
end;

function TDrawEngine.ComputeScaleTextSize(const t: SystemString; Size: TDEFloat; MaxSiz: TDEVec): TDEFloat;
var
  L: TDEFloat;
  lsiz: TDEVec;
begin
  L := Size;
  lsiz := GetTextSize(t, L);
  { compute scale }
  if lsiz[0] > MaxSiz[0] then
      L := L * (MaxSiz[0] / lsiz[0])
  else if lsiz[1] > MaxSiz[1] then
      L := L * (MaxSiz[1] / lsiz[1]);
  Result := L;
end;

procedure TDrawEngine.ClearScrollText;
begin
  FScroll_Text_Pool.Clear;
end;

function TDrawEngine.PostScrollText(LifeTime: Double; Text_: SystemString; Size: Integer; COLOR, BK: TDEColor): TScroll_Text_Data_Source;
var
  n: U_String;
  Sour: TScroll_Text_Data_Source;
begin
  if not ReadyOK then
      exit(nil);

  n := Text_;

  if n.Exists(#10) then
    begin
      n := n.DeleteChar(#13);
      PostScrollText(LifeTime, umlGetFirstStr___(n, #10), Size, COLOR);
      n := umlDeleteFirstStr___(n, #10);
      Result := PostScrollText(LifeTime, n, Size, COLOR);
      exit;
    end;

  Sour := TScroll_Text_Data_Source.Create;
  Sour.Ptr_QueueStruct__ := FScroll_Text_Pool.Add(Sour);
  Sour.LifeTime := LifeTime;
  Sour.TextSize := Size;
  Sour.TextColor := COLOR;
  Sour.BKColor := BK;
  Sour.Text := Text_;
  Sour.Tag := nil;

  if FMaxScrollText <= 0 then
      exit;
  if FScroll_Text_Pool.Num > FMaxScrollText then
    begin
      with FScroll_Text_Pool.repeat_ do
        repeat
          if FScroll_Text_Pool.Num < FMaxScrollText then
              break;
          if not Queue^.Data.Forever then
              Discard;
        until not Next;
    end;
  Result := Sour;
end;

function TDrawEngine.PostScrollText(LifeTime: Double; Text_: SystemString; Size: Integer; COLOR: TDEColor): TScroll_Text_Data_Source;
begin
  Result := PostScrollText(LifeTime, Text_, Size, COLOR, DEColor(0, 0, 0, 0));
end;

function TDrawEngine.PostScrollText(Tag: TCore_Object; LifeTime: Double; Text_: SystemString; Size: Integer; COLOR, BK: TDEColor): TScroll_Text_Data_Source;
var
  n: U_String;
  Sour: TScroll_Text_Data_Source;
begin
  if not ReadyOK then
      exit(nil);

  n := Text_;
  if n.Exists(#10) then
    begin
      n := n.DeleteChar(#13);
      PostScrollText(Tag, LifeTime, umlGetFirstStr___(n, #10), Size, COLOR);
      n := umlDeleteFirstStr___(n, #10);
      Result := PostScrollText(Tag, LifeTime, n, Size, COLOR);
      exit;
    end;

  Sour := nil;

  if FScroll_Text_Pool.Num > 0 then
    with FScroll_Text_Pool.repeat_ do
      repeat
        if Queue^.Data.Tag = Tag then
          begin
            Sour := Queue^.Data;
            break;
          end;
      until not Next;

  if Sour = nil then
    begin
      Sour := TScroll_Text_Data_Source.Create;
      Sour.Ptr_QueueStruct__ := FScroll_Text_Pool.Add(Sour);
    end;

  Sour.LifeTime := LifeTime;
  Sour.TextSize := Size;
  Sour.TextColor := COLOR;
  Sour.BKColor := BK;
  Sour.Text := Text_;
  Sour.Tag := Tag;
  Result := Sour;
end;

function TDrawEngine.PostScrollText(Tag: TCore_Object; LifeTime: Double; Text_: SystemString; Size: Integer; COLOR: TDEColor): TScroll_Text_Data_Source;
begin
  Result := PostScrollText(Tag, LifeTime, Text_, Size, COLOR, DEColor(0, 0, 0, 0));
end;

function TDrawEngine.GetLastPostScrollText: SystemString;
begin
  Result := '';
  if FScroll_Text_Pool.Num > 0 then
      Result := FScroll_Text_Pool.Last^.Data.Text;
end;

procedure TDrawEngine.ClearUI;
begin
  FUI_Pool.Clear;
  FLastAcceptDownUI := nil;
end;

procedure TDrawEngine.AllUINoVisibled;
begin
  if FUI_Pool.Num > 0 then
    with FUI_Pool.repeat_ do
      repeat
          Queue^.Data.Visibled := False;
      until not Next;
end;

function TDrawEngine.TapDown(x, y: TDEFloat): Boolean;
var
  ui: TDrawEngine_UIBase;
begin
  FDownPT := DEVec(x, y);
  FMovePT := FDownPT;
  FUpPT := FMovePT;
  FLastAcceptDownUI := nil;

  if FUI_Pool.Num > 0 then
    with FUI_Pool.repeat_ do
      repeat
        ui := Queue^.Data;
        if (ui.Visibled) and (ui.TapDown(x, y)) then
          begin
            FLastAcceptDownUI := ui;
            Result := True;
            exit;
          end;
      until not Next;
  Result := DoTapDown(x, y);
end;

function TDrawEngine.TapMove(x, y: TDEFloat): Boolean;
var
  ui: TDrawEngine_UIBase;
begin
  FMovePT := DEVec(x, y);
  FUpPT := FMovePT;
  if FLastAcceptDownUI <> nil then
    begin
      Result := FLastAcceptDownUI.TapMove(x, y);
    end
  else
    begin
      if FUI_Pool.Num > 0 then
        with FUI_Pool.repeat_ do
          repeat
            ui := Queue^.Data;
            if (ui.Visibled) and (ui.TapMove(x, y)) then
              begin
                Result := True;
                exit;
              end;
          until not Next;

      Result := DoTapMove(x, y);
    end;
end;

function TDrawEngine.TapUp(x, y: TDEFloat): Boolean;
var
  ui: TDrawEngine_UIBase;
begin
  FUpPT := DEVec(x, y);
  if FLastAcceptDownUI <> nil then
    begin
      Result := FLastAcceptDownUI.TapUp(x, y);
    end
  else
    begin
      if FUI_Pool.Num > 0 then
        with FUI_Pool.repeat_ do
          repeat
            ui := Queue^.Data;
            if (ui.Visibled) and (ui.TapUp(x, y)) then
              begin
                Result := True;
                exit;
              end;
          until not Next;
      Result := DoTapUp(x, y);
    end;
end;

procedure TDrawEngine.BeginCaptureShadow(const ScreenOffsetVec: TDEVec; const Alpha: TDEFloat);
begin
  FDrawCommand.BeginCaptureShadow(ScreenOffsetVec, Alpha);
end;

procedure TDrawEngine.BeginCaptureShadow(const ScreenOffsetVec: TDEVec; const Alpha: TDEFloat; ShadowSIGMA: TGeoFloat; ShadowSigmaGaussianKernelFactor: Integer);
begin
  FDrawCommand.BeginCaptureShadow(ScreenOffsetVec, Alpha, ShadowSIGMA, ShadowSigmaGaussianKernelFactor);
end;

procedure TDrawEngine.EndCaptureShadow;
begin
  FDrawCommand.EndCaptureShadow;
end;

function TDrawEngine.CaptureShadow: Boolean;
begin
  Result := FDrawCommand.FStartDrawShadowIndex >= 0;
end;

function TDrawEngine.LastCaptureScreenShadowOffsetVec: TDEVec;
begin
  Result := FDrawCommand.FScreenShadowOffset;
end;

function TDrawEngine.LastCaptureScreenShadowAlpha: TDEFloat;
begin
  Result := FDrawCommand.FScreenShadowAlpha;
end;

function TDrawEngine.ScreenRectInScreen(r: TDERect): Boolean;
begin
  Result := RectWithinRect(r, ScreenRect);
  Result := Result or RectWithinRect(ScreenRect, r);
  Result := Result or RectToRectIntersect(ScreenRect, r);
  Result := Result or RectToRectIntersect(r, ScreenRect);
end;

function TDrawEngine.ScreenRectInScreen(r: TV2Rect4): Boolean;
begin
  Result := ScreenRectInScreen(r.BoundRect);
end;

function TDrawEngine.SceneRectInScreen(r: TDERect): Boolean;
begin
  Result := ScreenRectInScreen(SceneToScreen(r));
end;

function TDrawEngine.SceneRectInScreen(r: TV2Rect4): Boolean;
begin
  Result := ScreenRectInScreen(SceneToScreen(r));
end;

procedure TDrawEngine.DrawUserCustom(const OnDraw: TCustomDraw_Method; const UserData: Pointer; const UserObject: TCore_Object);
begin
  if Assigned(OnDraw) then
      FDrawCommand.DrawUserCustom(OnDraw, UserData, UserObject);
end;

procedure TDrawEngine.DrawOutSideSmoothArrayLine(DotLine: Boolean; arry: TArrayVec2; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
var
  pl: TV2L;
begin
  pl := TV2L.Create;
  pl.AssignFromArrayV2(arry);
  DrawOutSideSmoothPL(DotLine, pl, ClosedLine, COLOR, LineWidth);
  disposeObject(pl);
end;

procedure TDrawEngine.DrawOutSideSmoothArrayLineInScene(DotLine: Boolean; arry: TArrayVec2; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
var
  pl: TV2L;
begin
  pl := TV2L.Create;
  pl.AssignFromArrayV2(arry);
  DrawOutSideSmoothPLInScene(DotLine, pl, ClosedLine, COLOR, LineWidth);
  disposeObject(pl);
end;

procedure TDrawEngine.DrawInSideSmoothArrayLine(DotLine: Boolean; arry: TArrayVec2; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
var
  pl: TV2L;
begin
  pl := TV2L.Create;
  pl.AssignFromArrayV2(arry);
  DrawInSideSmoothPL(DotLine, pl, ClosedLine, COLOR, LineWidth);
  disposeObject(pl);
end;

procedure TDrawEngine.DrawInSideSmoothArrayLineInScene(DotLine: Boolean; arry: TArrayVec2; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
var
  pl: TV2L;
begin
  pl := TV2L.Create;
  pl.AssignFromArrayV2(arry);
  DrawInSideSmoothPLInScene(DotLine, pl, ClosedLine, COLOR, LineWidth);
  disposeObject(pl);
end;

procedure TDrawEngine.DrawArrayLine(arry: TArrayVec2; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
var
  pl: TV2L;
begin
  pl := TV2L.Create;
  pl.AssignFromArrayV2(arry);
  DrawPL(pl, ClosedLine, COLOR, LineWidth);
  disposeObject(pl);
end;

procedure TDrawEngine.DrawArrayLineInScene(arry: TArrayVec2; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
var
  pl: TV2L;
begin
  pl := TV2L.Create;
  pl.AssignFromArrayV2(arry);
  DrawPLInScene(pl, ClosedLine, COLOR, LineWidth);
  disposeObject(pl);
end;

procedure TDrawEngine.DrawOutSideSmoothPL(DotLine: Boolean; pl: TV2L; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
var
  n: TV2L;
begin
  n := TV2L.Create;
  if ClosedLine then
      pl.SplineSmoothOutSideClosed(n)
  else
      pl.SplineSmoothOpened(n);
  DrawPL(DotLine, n, ClosedLine, COLOR, LineWidth);
  disposeObject(n);
end;

procedure TDrawEngine.DrawOutSideSmoothPLInScene(DotLine: Boolean; pl: TV2L; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
var
  n: TV2L;
begin
  n := TV2L.Create;
  if ClosedLine then
      pl.SplineSmoothOutSideClosed(n)
  else
      pl.SplineSmoothOpened(n);
  DrawPLInScene(DotLine, n, ClosedLine, COLOR, LineWidth);
  disposeObject(n);
end;

procedure TDrawEngine.DrawInSideSmoothPL(DotLine: Boolean; pl: TV2L; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
var
  n: TV2L;
begin
  n := TV2L.Create;
  if ClosedLine then
      pl.SplineSmoothInSideClosed(n)
  else
      pl.SplineSmoothOpened(n);
  DrawPL(DotLine, n, ClosedLine, COLOR, LineWidth);
  disposeObject(n);
end;

procedure TDrawEngine.DrawInSideSmoothPLInScene(DotLine: Boolean; pl: TV2L; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
var
  n: TV2L;
begin
  n := TV2L.Create;
  if ClosedLine then
      pl.SplineSmoothInSideClosed(n)
  else
      pl.SplineSmoothOpened(n);
  DrawPLInScene(DotLine, n, ClosedLine, COLOR, LineWidth);
  disposeObject(n);
end;

procedure TDrawEngine.DrawPL(DotLine: Boolean; pl: TV2L; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
var
  i: Integer;
  t1, t2: TDEVec;
begin
  FDrawCommand.SetLineWidth(LineWidth);

  for i := 1 to pl.Count - 1 do
    begin
      t1 := pl[i - 1]^;
      t2 := pl[i]^;
      if DotLine then
          FDrawCommand.DrawDotLine(t1, t2, COLOR)
      else
          FDrawCommand.DrawLine(t1, t2, COLOR);
    end;
  if (ClosedLine) and (pl.Count > 1) then
    begin
      t1 := pl.First^;
      t2 := pl.Last^;
      if DotLine then
          FDrawCommand.DrawDotLine(t1, t2, COLOR)
      else
          FDrawCommand.DrawLine(t1, t2, COLOR);
    end;
end;

procedure TDrawEngine.DrawPLInScene(DotLine: Boolean; pl: TV2L; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
var
  i: Integer;
  t1, t2: TDEVec;
begin
  FDrawCommand.SetLineWidth(LineWidth);

  for i := 1 to pl.Count - 1 do
    begin
      t1 := SceneToScreen(pl[i - 1]^);
      t2 := SceneToScreen(pl[i]^);
      if DotLine then
          FDrawCommand.DrawDotLine(t1, t2, COLOR)
      else
          FDrawCommand.DrawLine(t1, t2, COLOR);
    end;
  if (ClosedLine) and (pl.Count > 1) then
    begin
      t1 := SceneToScreen(pl.First^);
      t2 := SceneToScreen(pl.Last^);
      if DotLine then
          FDrawCommand.DrawDotLine(t1, t2, COLOR)
      else
          FDrawCommand.DrawLine(t1, t2, COLOR);
    end;
end;

procedure TDrawEngine.DrawPL(pl: TV2L; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawPL(False, pl, ClosedLine, COLOR, LineWidth);
end;

procedure TDrawEngine.DrawPLInScene(pl: TV2L; ClosedLine: Boolean; COLOR: TDEColor; LineWidth: TDEFloat);
var
  i: Integer;
  t1, t2: TDEVec;
begin
  FDrawCommand.SetLineWidth(LineWidth * Scale);

  for i := 1 to pl.Count - 1 do
    begin
      t1 := SceneToScreen(pl[i - 1]^);
      t2 := SceneToScreen(pl[i]^);
      FDrawCommand.DrawLine(t1, t2, COLOR);
    end;
  if (ClosedLine) and (pl.Count > 1) then
    begin
      t1 := SceneToScreen(pl.Last^);
      t2 := SceneToScreen(pl.First^);
      FDrawCommand.DrawLine(t1, t2, COLOR);
    end;
end;

procedure TDrawEngine.DrawPLInScene(pl: TV2L; ClosedLine: Boolean; opt: TPolyDrawOption);
var
  i: Integer;
  t1, t2: TDEVec;
  r: TDERect;
begin
  FDrawCommand.SetLineWidth(opt.LineWidth * Scale);
  for i := 0 to pl.Count - 1 do
    begin
      t1 := SceneToScreen(pl[i]^);
      r[0][0] := t1[0] - opt.PointScreenRadius;
      r[0][1] := t1[1] - opt.PointScreenRadius;
      r[1][0] := t1[0] + opt.PointScreenRadius;
      r[1][1] := t1[1] + opt.PointScreenRadius;
      FDrawCommand.DrawEllipse(r, opt.PointColor);
    end;

  for i := 1 to pl.Count - 1 do
    begin
      t1 := SceneToScreen(pl[i - 1]^);
      t2 := SceneToScreen(pl[i]^);
      FDrawCommand.DrawLine(t1, t2, opt.LineColor);
    end;
  if (ClosedLine) and (pl.Count > 1) then
    begin
      t1 := SceneToScreen(pl.First^);
      t2 := SceneToScreen(pl.Last^);
      FDrawCommand.DrawLine(t1, t2, opt.LineColor);
    end;
end;

procedure TDrawEngine.DrawPolyInScene(Poly: TDeflectionPolygon; ClosedLine: Boolean; opt: TPolyDrawOption);
var
  i: Integer;
  t1, t2: TDEVec;
  r: TDERect;
begin
  if Poly.Count = 0 then
      exit;
  FDrawCommand.SetLineWidth(opt.LineWidth * Scale);

  for i := 1 to Poly.Count - 1 do
    begin
      t1 := SceneToScreen(Poly.Points[i - 1]);
      t2 := SceneToScreen(Poly.Points[i]);
      FDrawCommand.DrawLine(t1, t2, opt.LineColor);
    end;
  if (ClosedLine) and (Poly.Count > 1) then
    begin
      t1 := SceneToScreen(Poly.Points[0]);
      t2 := SceneToScreen(Poly.Points[Poly.Count - 1]);
      FDrawCommand.DrawLine(t1, t2, opt.LineColor);
    end;
  for i := 0 to Poly.Count - 1 do
    begin
      t1 := SceneToScreen(Poly.Points[i]);
      r[0][0] := t1[0] - opt.PointScreenRadius;
      r[0][1] := t1[1] - opt.PointScreenRadius;
      r[1][0] := t1[0] + opt.PointScreenRadius;
      r[1][1] := t1[1] + opt.PointScreenRadius;
      FDrawCommand.DrawEllipse(r, opt.PointColor);
    end;
end;

procedure TDrawEngine.DrawPolyExpandInScene(Poly: TDeflectionPolygon; ExpandDistance: TDEFloat; ClosedLine: Boolean; opt: TPolyDrawOption);
var
  i: Integer;
  t1, t2: TDEVec;
  r: TDERect;
begin
  FDrawCommand.SetLineWidth(opt.LineWidth * Scale);

  for i := 0 to Poly.Count - 1 do
    begin
      t1 := SceneToScreen(Poly.Expands[i, ExpandDistance]);
      r[0][0] := t1[0] - opt.PointScreenRadius;
      r[0][1] := t1[1] - opt.PointScreenRadius;
      r[1][0] := t1[0] + opt.PointScreenRadius;
      r[1][1] := t1[1] + opt.PointScreenRadius;
      FDrawCommand.DrawEllipse(r, opt.PointColor);
    end;

  for i := 1 to Poly.Count - 1 do
    begin
      t1 := SceneToScreen(Poly.Expands[i - 1, ExpandDistance]);
      t2 := SceneToScreen(Poly.Expands[i, ExpandDistance]);
      FDrawCommand.DrawLine(t1, t2, opt.LineColor);
    end;
  if (ClosedLine) and (Poly.Count > 1) then
    begin
      t1 := SceneToScreen(Poly.Expands[0, ExpandDistance]);
      t2 := SceneToScreen(Poly.Expands[Poly.Count - 1, ExpandDistance]);
      FDrawCommand.DrawLine(t1, t2, opt.LineColor);
    end;
end;

procedure TDrawEngine.DrawTriangle(DotLine: Boolean; const t: TTriangle; COLOR: TDEColor; LineWidth: TDEFloat; DrawCentre: Boolean);
begin
  if DotLine then
    begin
      DrawDotLine(t[0], t[1], COLOR, LineWidth);
      DrawDotLine(t[1], t[2], COLOR, LineWidth);
      DrawDotLine(t[2], t[0], COLOR, LineWidth);
    end
  else
    begin
      DrawLine(t[0], t[1], COLOR, LineWidth);
      DrawLine(t[1], t[2], COLOR, LineWidth);
      DrawLine(t[2], t[0], COLOR, LineWidth);
    end;
  if DrawCentre then
      DrawPoint(TriCentre(t), COLOR, LineWidth * 2, LineWidth);
end;

procedure TDrawEngine.DrawTriangle(DotLine: Boolean; const t: TTriangleList; COLOR: TDEColor; LineWidth: TDEFloat; DrawCentre: Boolean);
var
  i: Integer;
begin
  for i := 0 to t.Count - 1 do
      DrawTriangle(DotLine, t[i]^, COLOR, LineWidth, DrawCentre);
end;

procedure TDrawEngine.DrawTriangleInScene(DotLine: Boolean; const t: TTriangle; COLOR: TDEColor; LineWidth: TDEFloat; DrawCentre: Boolean);
begin
  if DotLine then
    begin
      DrawDotLineInScene(t[0], t[1], COLOR, LineWidth);
      DrawDotLineInScene(t[1], t[2], COLOR, LineWidth);
      DrawDotLineInScene(t[2], t[0], COLOR, LineWidth);
    end
  else
    begin
      DrawLineInScene(t[0], t[1], COLOR, LineWidth);
      DrawLineInScene(t[1], t[2], COLOR, LineWidth);
      DrawLineInScene(t[2], t[0], COLOR, LineWidth);
    end;
  if DrawCentre then
      DrawPointInScene(TriCentre(t), COLOR, LineWidth * 2, LineWidth);
end;

procedure TDrawEngine.DrawTriangleInScene(DotLine: Boolean; const t: TTriangleList; COLOR: TDEColor; LineWidth: TDEFloat; DrawCentre: Boolean);
var
  i: Integer;
begin
  for i := 0 to t.Count - 1 do
      DrawTriangleInScene(DotLine, t[i]^, COLOR, LineWidth, DrawCentre);
end;

procedure TDrawEngine.DrawDotLine(pt1, pt2: TDEVec; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  FDrawCommand.SetLineWidth(LineWidth);
  FDrawCommand.DrawDotLine(pt1, pt2, COLOR);
end;

procedure TDrawEngine.DrawDotLineInScene(pt1, pt2: TDEVec; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawDotLine(SceneToScreen(pt1), SceneToScreen(pt2), COLOR, LineWidth * Scale);
end;

procedure TDrawEngine.DrawLine(pt1, pt2: TDEVec; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  FDrawCommand.SetLineWidth(LineWidth);
  FDrawCommand.DrawLine(pt1, pt2, COLOR);
end;

procedure TDrawEngine.DrawLineInScene(pt1, pt2: TDEVec; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawLine(SceneToScreen(pt1), SceneToScreen(pt2), COLOR, LineWidth * Scale);
end;

procedure TDrawEngine.DrawCorner(box: TV2Rect4; COLOR: TDEColor; BoundLineLength, LineWidth: TDEFloat);
  procedure DrawCornerLine_(left_, cen_, right_: TDEVec);
  begin
    if Vec2Distance(cen_, right_) > BoundLineLength then
        FDrawCommand.DrawLine(cen_, Vec2LerpTo(cen_, right_, BoundLineLength), COLOR);
    if Vec2Distance(cen_, left_) > BoundLineLength then
        FDrawCommand.DrawLine(cen_, Vec2LerpTo(cen_, left_, BoundLineLength), COLOR);
  end;

begin
  if (Vec2Distance(box.LeftTop, box.RightTop) < BoundLineLength * 2) or
    (Vec2Distance(box.RightTop, box.RightBottom) < BoundLineLength * 2) or
    (Vec2Distance(box.RightBottom, box.LeftBottom) < BoundLineLength * 2) or
    (Vec2Distance(box.LeftBottom, box.LeftTop) < BoundLineLength * 2) then
    begin
      DrawLine(box.LeftTop, box.RightTop, COLOR, LineWidth);
      DrawLine(box.RightTop, box.RightBottom, COLOR, LineWidth);
      DrawLine(box.RightBottom, box.LeftBottom, COLOR, LineWidth);
      DrawLine(box.LeftBottom, box.LeftTop, COLOR, LineWidth);
    end
  else
    begin
      FDrawCommand.SetLineWidth(LineWidth);
      DrawCornerLine_(box.LeftBottom, box.LeftTop, box.RightTop);
      DrawCornerLine_(box.LeftTop, box.RightTop, box.RightBottom);
      DrawCornerLine_(box.RightTop, box.RightBottom, box.LeftBottom);
      DrawCornerLine_(box.LeftTop, box.LeftBottom, box.RightBottom);
    end;
end;

procedure TDrawEngine.DrawCorner(box: TDERect; COLOR: TDEColor; BoundLineLength, LineWidth: TDEFloat);
begin
  DrawCorner(TV2Rect4.Init(box, 0), COLOR, BoundLineLength, LineWidth);
end;

procedure TDrawEngine.DrawCornerInScene(box: TV2Rect4; COLOR: TDEColor; BoundLineLength, LineWidth: TDEFloat);
begin
  DrawCorner(SceneToScreen(box), COLOR, BoundLineLength * Scale, LineWidth * Scale);
end;

procedure TDrawEngine.DrawCornerInScene(box: TDERect; COLOR: TDEColor; BoundLineLength, LineWidth: TDEFloat);
begin
  DrawCorner(SceneToScreen(box), COLOR, BoundLineLength * Scale, LineWidth * Scale);
end;

procedure TDrawEngine.DrawDE4V(D: TDE4V; COLOR: TDEColor; LineWidth: TDEFloat);
var
  pr: TV2Rect4;
begin
  pr := TV2Rect4.Init(D.MakeRectV2, D.Angle);
  DrawLine(pr.LeftTop, pr.RightTop, COLOR, LineWidth);
  DrawLine(pr.RightTop, pr.RightBottom, COLOR, LineWidth);
  DrawLine(pr.RightBottom, pr.LeftBottom, COLOR, LineWidth);
  DrawLine(pr.LeftBottom, pr.LeftTop, COLOR, LineWidth);
end;

procedure TDrawEngine.DrawDE4VInScene(D: TDE4V; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawDE4V(SceneToScreen(D), COLOR, LineWidth * Scale);
end;

procedure TDrawEngine.DrawScreenPoint(pt: TDEVec; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawLine(DEVec(pt[0], 0), DEVec(pt[0], Height), COLOR, LineWidth);
  DrawLine(DEVec(0, pt[1]), DEVec(Width, pt[1]), COLOR, LineWidth);
end;

procedure TDrawEngine.DrawScreenPointInScene(pt: TDEVec; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawScreenPoint(SceneToScreen(pt), COLOR, LineWidth);
end;

procedure TDrawEngine.DrawCross(pt: TDEVec; COLOR: TDEColor; LineLength, LineWidth: TDEFloat);
begin
  DrawPoint(pt, COLOR, LineLength, LineWidth);
end;

procedure TDrawEngine.DrawPoint(pt: TDEVec; COLOR: TDEColor; LineLength, LineWidth: TDEFloat);
var
  pt1, pt2: TDEVec;
begin
  FDrawCommand.SetLineWidth(LineWidth);

  pt1[0] := pt[0] - LineLength;
  pt1[1] := pt[1] + LineLength;
  pt2[0] := pt[0] + LineLength;
  pt2[1] := pt[1] - LineLength;
  FDrawCommand.DrawLine(pt1, pt2, COLOR);

  pt1[0] := pt[0] + LineLength;
  pt1[1] := pt[1] + LineLength;
  pt2[0] := pt[0] - LineLength;
  pt2[1] := pt[1] - LineLength;
  FDrawCommand.DrawLine(pt1, pt2, COLOR);
end;

procedure TDrawEngine.DrawPointInScene(pt: TDEVec; COLOR: TDEColor; LineLength, LineWidth: TDEFloat);
begin
  DrawPoint(SceneToScreen(pt), COLOR, LineLength * Scale, LineWidth * Scale);
end;

procedure TDrawEngine.DrawDotLinePoint(pt: TDEVec; COLOR: TDEColor; LineLength, LineWidth: TDEFloat);
var
  pt1, pt2: TDEVec;
begin
  FDrawCommand.SetLineWidth(LineWidth);

  pt1[0] := pt[0] - LineLength;
  pt1[1] := pt[1] + LineLength;
  pt2[0] := pt[0] + LineLength;
  pt2[1] := pt[1] - LineLength;
  FDrawCommand.DrawDotLine(pt1, pt2, COLOR);

  pt1[0] := pt[0] + LineLength;
  pt1[1] := pt[1] + LineLength;
  pt2[0] := pt[0] - LineLength;
  pt2[1] := pt[1] - LineLength;
  FDrawCommand.DrawDotLine(pt1, pt2, COLOR);
end;

procedure TDrawEngine.DrawDotLinePointInScene(pt: TDEVec; COLOR: TDEColor; LineLength, LineWidth: TDEFloat);
begin
  DrawDotLinePoint(SceneToScreen(pt), COLOR, LineLength * Scale, LineWidth * Scale);
end;

procedure TDrawEngine.DrawArrayVec2(arry: TArrayVec2; COLOR: TDEColor; LineLength, LineWidth: TDEFloat);
var
  i: Integer;
begin
  for i := low(arry) to high(arry) do
      DrawPoint(arry[i], COLOR, LineLength, LineWidth);
end;

procedure TDrawEngine.DrawArrayVec2InScene(arry: TArrayVec2; COLOR: TDEColor; LineLength, LineWidth: TDEFloat);
var
  i: Integer;
begin
  for i := low(arry) to high(arry) do
      DrawPointInScene(arry[i], COLOR, LineLength, LineWidth);
end;

procedure TDrawEngine.DrawBox(box: TV2Rect4; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawLine(box.LeftTop, box.RightTop, COLOR, LineWidth);
  DrawLine(box.RightTop, box.RightBottom, COLOR, LineWidth);
  DrawLine(box.RightBottom, box.LeftBottom, COLOR, LineWidth);
  DrawLine(box.LeftBottom, box.LeftTop, COLOR, LineWidth);
end;

procedure TDrawEngine.DrawBoxInScene(box: TV2Rect4; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawBox(SceneToScreen(box), COLOR, LineWidth * Scale);
end;

procedure TDrawEngine.DrawBox(r: TDERect; axis: TDEVec; Angle: TDEFloat; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawBox(TV2Rect4.Init(r, axis, Angle), COLOR, LineWidth);
end;

procedure TDrawEngine.DrawBoxInScene(r: TDERect; axis: TDEVec; Angle: TDEFloat; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawBox(SceneToScreen(r), SceneToScreen(axis), Angle, COLOR, LineWidth * Scale);
end;

procedure TDrawEngine.DrawBox(r: TDERect; Angle: TDEFloat; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  FDrawCommand.SetLineWidth(LineWidth);
  FDrawCommand.DrawRect(r, Angle, COLOR);
end;

procedure TDrawEngine.DrawBoxInScene(r: TDERect; Angle: TDEFloat; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawBox(SceneToScreen(r), Angle, COLOR, LineWidth * Scale);
end;

procedure TDrawEngine.DrawBox(r: TDERect; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawBox(r, 0, COLOR, LineWidth);
end;

procedure TDrawEngine.DrawBoxInScene(r: TDERect; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawBox(SceneToScreen(r), COLOR, LineWidth * Scale);
end;

procedure TDrawEngine.DrawLabelBox(lab: SystemString; labSiz: TDEFloat; labColor: TDEColor;
box: TDERect; boxColor: TDEColor; boxLineWidth: TDEFloat);
var
  L: TDEFloat;
  r, lr: TDERect;
  lsiz, bsiz: TDEVec;
begin
  r := ForwardRect(box);
  DrawBox(r, boxColor, boxLineWidth);
  if TPascalString(lab).TrimChar(#13#10#32) = '' then
      exit;
  L := labSiz;
  lsiz := GetTextSize(lab, L);
  bsiz := RectSize(r);
  if (lsiz[0] < bsiz[0]) and (lsiz[1] < bsiz[1]) then
    begin
      lr[0] := r[0];
      lr[1] := Vec2Add(lr[0], lsiz);
    end
  else
    begin
      { compute font scale size }
      if (lsiz[0] - bsiz[0] * 0.8) > (lsiz[1] - bsiz[1] * 0.8) then
          L := L * (bsiz[0] * 0.8 / lsiz[0])
      else
          L := L * (bsiz[1] * 0.8 / lsiz[1]);
      lsiz := GetTextSize(lab, L);
      lr[0] := r[0];
      lr[1] := Vec2Add(lr[0], lsiz);
    end;

  FillBox(lr, boxColor);
  if L > 1.0 then
      DrawText(lab, L, lr, labColor, False);
end;

procedure TDrawEngine.DrawLabelBoxInScene(lab: SystemString; labSiz: TDEFloat; labColor: TDEColor;
box: TDERect; boxColor: TDEColor; boxLineWidth: TDEFloat);
begin
  DrawLabelBox(lab, labSiz, labColor, SceneToScreen(box), boxColor, boxLineWidth);
end;

procedure TDrawEngine.DrawDotLineBox(box: TV2Rect4; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawDotLine(box.LeftTop, box.RightTop, COLOR, LineWidth);
  DrawDotLine(box.RightTop, box.RightBottom, COLOR, LineWidth);
  DrawDotLine(box.RightBottom, box.LeftBottom, COLOR, LineWidth);
  DrawDotLine(box.LeftBottom, box.LeftTop, COLOR, LineWidth);
end;

procedure TDrawEngine.DrawDotLineBoxInScene(box: TV2Rect4; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawDotLineBox(SceneToScreen(box), COLOR, LineWidth * Scale);
end;

procedure TDrawEngine.DrawDotLineBox(r: TDERect; axis: TDEVec; Angle: TDEFloat; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawDotLineBox(TV2Rect4.Init(r, axis, Angle), COLOR, LineWidth);
end;

procedure TDrawEngine.DrawDotLineBox(r: TDERect; Angle: TDEFloat; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawDotLineBox(TV2Rect4.Init(r, Angle), COLOR, LineWidth);
end;

procedure TDrawEngine.DrawDotLineBoxInScene(r: TDERect; axis: TDEVec; Angle: TDEFloat; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawDotLineBox(SceneToScreen(r), SceneToScreen(axis), Angle, COLOR, LineWidth * Scale);
end;

procedure TDrawEngine.DrawDotLineBox(r: TDERect; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawDotLineBox(TV2Rect4.Init(r), COLOR, LineWidth);
end;

procedure TDrawEngine.DrawDotLineBoxInScene(r: TDERect; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawDotLineBox(SceneToScreen(r), COLOR, LineWidth * Scale);
end;

procedure TDrawEngine.FillBox();
begin
  FillBox(ScreenRect);
end;

procedure TDrawEngine.FillBox(box: TV2Rect4);
begin
  FillBox(box, DEColor(0, 0, 0));
end;

procedure TDrawEngine.FillBox(box: TDERect);
begin
  FillBox(box, DEColor(0, 0, 0));
end;

procedure TDrawEngine.FillBox(box: TV2Rect4; COLOR: TDEColor);
var
  buff: TArrayVec2;
begin
  buff := box.GetArrayVec2();
  FillPolygon(buff, COLOR);
  SetLength(buff, 0);
end;

procedure TDrawEngine.FillBoxInScene(box: TV2Rect4; COLOR: TDEColor);
begin
  FillBox(SceneToScreen(box), COLOR);
end;

procedure TDrawEngine.FillBox(r: TDERect; Angle: TDEFloat; COLOR: TDEColor);
begin
  FDrawCommand.FillRect(r, Angle, COLOR);
end;

procedure TDrawEngine.FillBoxInScene(r: TDERect; Angle: TDEFloat; COLOR: TDEColor);
begin
  FillBox(SceneToScreen(r), Angle, COLOR);
end;

procedure TDrawEngine.FillBox(r: TDERect; COLOR: TDEColor);
begin
  FillBox(r, 0, COLOR);
end;

procedure TDrawEngine.FillBoxInScene(r: TDERect; COLOR: TDEColor);
begin
  FillBox(SceneToScreen(r), COLOR);
end;

procedure TDrawEngine.DrawEllipse(pt: TDEVec; radius: TDEFloat; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  FDrawCommand.SetLineWidth(LineWidth);
  FDrawCommand.DrawEllipse(pt, radius, COLOR);
end;

procedure TDrawEngine.DrawEllipse(pt: TDEVec; radius: TDEFloat; COLOR: TDEColor);
begin
  FDrawCommand.DrawEllipse(pt, radius, COLOR);
end;

procedure TDrawEngine.DrawEllipse(r: TDERect; COLOR: TDEColor);
begin
  FDrawCommand.DrawEllipse(r, COLOR);
end;

procedure TDrawEngine.DrawEllipse(r: TDERect; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  FDrawCommand.SetLineWidth(LineWidth);
  FDrawCommand.DrawEllipse(r, COLOR);
end;

procedure TDrawEngine.DrawEllipseInScene(pt: TDEVec; radius: TDEFloat; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawEllipse(SceneToScreen(pt), radius * Scale, COLOR, LineWidth);
end;

procedure TDrawEngine.DrawEllipseInScene(pt: TDEVec; radius: TDEFloat; COLOR: TDEColor);
begin
  DrawEllipse(SceneToScreen(pt), radius * Scale, COLOR);
end;

procedure TDrawEngine.DrawEllipseInScene(r: TDERect; COLOR: TDEColor);
begin
  DrawEllipse(SceneToScreen(r), COLOR);
end;

procedure TDrawEngine.DrawEllipseInScene(r: TDERect; COLOR: TDEColor; LineWidth: TDEFloat);
begin
  DrawEllipse(SceneToScreen(r), COLOR, LineWidth);
end;

procedure TDrawEngine.FillEllipse(pt: TDEVec; radius: TDEFloat; COLOR: TDEColor);
begin
  FDrawCommand.FillEllipse(pt, radius, COLOR);
end;

procedure TDrawEngine.FillEllipse(r: TDERect; COLOR: TDEColor);
begin
  FDrawCommand.FillEllipse(r, COLOR);
end;

procedure TDrawEngine.FillEllipseInScene(pt: TDEVec; radius: TDEFloat; COLOR: TDEColor);
begin
  FillEllipse(SceneToScreen(pt), radius * Scale, COLOR);
end;

procedure TDrawEngine.FillEllipseInScene(r: TDERect; COLOR: TDEColor);
begin
  FillEllipse(SceneToScreen(r), COLOR);
end;

procedure TDrawEngine.FillPolygon(PolygonBuff: TArrayVec2; COLOR: TDEColor);
begin
  FDrawCommand.FillPolygon(PolygonBuff, COLOR);
end;

procedure TDrawEngine.FillPolygonInScene(PolygonBuff: TArrayVec2; COLOR: TDEColor);
var
  buff: TArrayVec2;
begin
  buff := SceneToScreen(PolygonBuff);
  FillPolygon(buff, COLOR);
  SetLength(buff, 0);
end;

procedure TDrawEngine.DrawPolygon(PolygonBuff: TArrayVec2; COLOR: TDEColor; LineWidth: TDEFloat);
var
  L, i: Integer;
  t1, t2: TDEVec;
begin
  L := length(PolygonBuff);
  FDrawCommand.SetLineWidth(LineWidth);

  for i := 1 to L - 1 do
    begin
      t1 := PolygonBuff[i - 1];
      t2 := PolygonBuff[i];
      FDrawCommand.DrawLine(t1, t2, COLOR);
    end;
  if (L > 1) then
    begin
      t1 := PolygonBuff[0];
      t2 := PolygonBuff[L - 1];
      FDrawCommand.DrawLine(t1, t2, COLOR);
    end;
end;

procedure TDrawEngine.DrawPolygonInScene(PolygonBuff: TArrayVec2; COLOR: TDEColor; LineWidth: TDEFloat);
var
  buff: TArrayVec2;
begin
  buff := SceneToScreen(PolygonBuff);
  DrawPolygon(buff, COLOR, LineWidth);
  SetLength(buff, 0);
end;

procedure TDrawEngine.DrawPolygonDotLine(PolygonBuff: TArrayVec2; COLOR: TDEColor; LineWidth: TDEFloat);
var
  L, i: Integer;
  t1, t2: TDEVec;
begin
  L := length(PolygonBuff);
  FDrawCommand.SetLineWidth(LineWidth);

  for i := 1 to L - 1 do
    begin
      t1 := PolygonBuff[i - 1];
      t2 := PolygonBuff[i];
      FDrawCommand.DrawDotLine(t1, t2, COLOR);
    end;
  if (L > 1) then
    begin
      t1 := PolygonBuff[0];
      t2 := PolygonBuff[L - 1];
      FDrawCommand.DrawDotLine(t1, t2, COLOR);
    end;
end;

procedure TDrawEngine.DrawPolygonDotLineInScene(PolygonBuff: TArrayVec2; COLOR: TDEColor; LineWidth: TDEFloat);
var
  buff: TArrayVec2;
begin
  buff := SceneToScreen(PolygonBuff);
  { Was a self call, i.e. unbounded recursion (stack overflow) on every use.
    Delegate to the screen-space implementation. }
  DrawPolygonDotLine(buff, COLOR, LineWidth);
  SetLength(buff, 0);
end;

class function TDrawEngine.RebuildTextColor(Text: SystemString; ts: TTextStyle;
TextDecl_prefix_, TextDecl_postfix_,
  Comment_prefix_, Comment_postfix_,
  Number_prefix_, Number_postfix_,
  Symbol_prefix_, Symbol_postfix_,
  Ascii_prefix_, Ascii_postfix_: SystemString): SystemString;
var
  tp: TTextParsing;
  i: Integer;
  p: PTokenData;
begin
  if not Is_Segmention_Text(Text) then
    begin
      tp := TTextParsing.Create(Text, ts);
      for i := 0 to tp.TokenCount - 1 do
        begin
          p := tp[i];
          case p^.tokenType of
            ttTextDecl: p^.Text := TextDecl_prefix_ + p^.Text + TextDecl_postfix_;
            ttComment: p^.Text := Comment_prefix_ + p^.Text + Comment_prefix_;
            ttNumber: p^.Text := Number_prefix_ + p^.Text + Number_postfix_;
            ttSymbol: p^.Text := Symbol_prefix_ + p^.Text + Symbol_postfix_;
            ttAscii: p^.Text := Ascii_prefix_ + p^.Text + Ascii_postfix_;
          end;
        end;
      Result := tp.FastRebuildTokenTo;
      disposeObject(tp);
    end
  else
      Result := Text;
end;

class function TDrawEngine.RebuildNumAndWordColor(Text: SystemString;
Number_prefix_, Number_postfix_: SystemString;
Ascii_matched_, Ascii_replace_: array of SystemString): SystemString;
var
  tp: TTextParsing;
  i, j: Integer;
  p: PTokenData;
begin
  if length(Ascii_matched_) <> length(Ascii_replace_) then
      raiseInfo('error.');
  if not Is_Segmention_Text(Text) then
    begin
      tp := TTextParsing.Create(Text);
      for i := 0 to tp.TokenCount - 1 do
        begin
          p := tp[i];
          case p^.tokenType of
            ttNumber: p^.Text := Number_prefix_ + p^.Text + Number_postfix_;
            ttAscii:
              begin
                for j := 0 to length(Ascii_matched_) - 1 do
                  if umlMultipleMatch(True, Ascii_matched_[j], p^.Text) then
                      p^.Text := Ascii_replace_[j];
              end;
          end;
        end;
      Result := tp.FastRebuildTokenTo;
      disposeObject(tp);
    end
  else
      Result := Text;
end;

class function TDrawEngine.RebuildNumColor(Text: SystemString; Number_prefix_, Number_postfix_: SystemString): SystemString;
var
  tp: TTextParsing;
  i: Integer;
  p: PTokenData;
begin
  if not Is_Segmention_Text(Text) then
    begin
      tp := TTextParsing.Create(Text);
      for i := 0 to tp.TokenCount - 1 do
        begin
          p := tp[i];
          case p^.tokenType of
            ttNumber: p^.Text := Number_prefix_ + p^.Text + Number_postfix_;
          end;
        end;
      Result := tp.FastRebuildTokenTo;
      disposeObject(tp);
    end
  else
      Result := Text;
end;

function TDrawEngine.Draw_BK_Text(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4;
begin
  Result := Draw_BK_Text_L(Text, Size, r, COLOR, BK, center, RotateVec, Angle);
end;

function TDrawEngine.Draw_BK_Text(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean): TV2Rect4;
begin
  Result := Draw_BK_Text(Text, Size, r, COLOR, BK, center, DEVec(0.5, 0.5), 0);
end;

function TDrawEngine.Draw_BK_Text(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4;
begin
  Result := Draw_BK_Text_L(Text, Size, r, COLOR, BK, center, DEVec(0.5, 0.5), 0, Seg_Info);
end;

function TDrawEngine.Draw_BK_Text(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScreenPt: TDEVec): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScreenPt;
  r[1] := Vec2Add(ScreenPt, siz);
  Result := Draw_BK_Text(Text, Size, r, COLOR, BK, False);
end;

function TDrawEngine.Draw_BK_Text(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScreenPt: TDEVec; Angle: TDEFloat): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScreenPt;
  r[1] := Vec2Add(ScreenPt, siz);
  Result := Draw_BK_Text(Text, Size, r, COLOR, BK, False, DEVec(0, 0), Angle);
end;

function TDrawEngine.Draw_BK_Text(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor): TV2Rect4;
begin
  Result := Draw_BK_Text_L(lb, le, Text, Size, COLOR, BK);
end;

function TDrawEngine.Draw_BK_Text_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4;
var
  nr: TDERect;
  buff: TDArraySegmentionText;
  siz, order_pt: TDEVec;
begin
  nr := ForwardRect(r);
  buff := Get_Cache_Segmention_Text(Text, Size, COLOR, BK, TDrawTextExpressionRunTime);
  siz := GetTextSize(buff);
  if center then
    begin
      if FTextAlignByInk and (not Is_Segmention_Text(Text)) then
          { the cell box carries the font leading and sits the ink low; centre
            the ink instead and pull the origin up by the ink offset }
          order_pt := InkOrderPoint(nr, Text, Size)
      else
        begin
          order_pt[0] := nr[0, 0] + (RectWidth(nr) - siz[0]) * 0.5;
          order_pt[1] := nr[0, 1] + (RectHeight(nr) - siz[1]) * 0.5;
        end;
    end
  else if FTextTopByInk and (not Is_Segmention_Text(Text)) then
      begin
        { the caller handed a rect whose top is where the type should start,
          so line the first ink row up with it }
        order_pt := nr[0];
        order_pt[1] := order_pt[1] - GetTextInkTop(Text, Size);
      end
  else
      order_pt := nr[0];

  Result := DrawSegmentionText_L(buff, order_pt, RotateVec, Angle, Seg_Info);
  FreeSegmentionText(buff);
end;

function TDrawEngine.Draw_BK_Text_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4;
var
  nr: TDERect;
  buff: TDArraySegmentionText;
  siz, order_pt: TDEVec;
begin
  nr := ForwardRect(r);
  buff := Get_Cache_Segmention_Text(Text, Size, COLOR, BK, TDrawTextExpressionRunTime);
  siz := GetTextSize(buff);
  if center then
    begin
      if FTextAlignByInk and (not Is_Segmention_Text(Text)) then
          { the cell box carries the font leading and sits the ink low; centre
            the ink instead and pull the origin up by the ink offset }
          order_pt := InkOrderPoint(nr, Text, Size)
      else
        begin
          order_pt[0] := nr[0, 0] + (RectWidth(nr) - siz[0]) * 0.5;
          order_pt[1] := nr[0, 1] + (RectHeight(nr) - siz[1]) * 0.5;
        end;
    end
  else if FTextTopByInk and (not Is_Segmention_Text(Text)) then
      begin
        { the caller handed a rect whose top is where the type should start,
          so line the first ink row up with it }
        order_pt := nr[0];
        order_pt[1] := order_pt[1] - GetTextInkTop(Text, Size);
      end
  else
      order_pt := nr[0];

  Result := DrawSegmentionText_L(buff, order_pt, RotateVec, Angle);
  FreeSegmentionText(buff);
end;

function TDrawEngine.Draw_BK_Text_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4;
begin
  Result := Draw_BK_Text_L(Text, Size, r, COLOR, BK, center, DEVec(0.5, 0.5), 0, Seg_Info);
end;

function TDrawEngine.Draw_BK_Text_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean): TV2Rect4;
begin
  Result := Draw_BK_Text_L(Text, Size, r, COLOR, BK, center, DEVec(0.5, 0.5), 0);
end;

function TDrawEngine.Draw_BK_Text_L(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScreenPt: TDEVec): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScreenPt;
  r[1] := Vec2Add(ScreenPt, siz);
  Result := Draw_BK_Text_L(Text, Size, r, COLOR, BK, False);
end;

function TDrawEngine.Draw_BK_Text_L(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScreenPt: TDEVec; Angle: TDEFloat): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScreenPt;
  r[1] := Vec2Add(ScreenPt, siz);
  Result := Draw_BK_Text_L(Text, Size, r, COLOR, BK, False, DEVec(0, 0), Angle);
end;

function TDrawEngine.Draw_BK_Text_L(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor): TV2Rect4;
var
  buff: TDArraySegmentionText;
  siz: TDEVec;
begin
  buff := Get_Cache_Segmention_Text(Text, Size, COLOR, BK, TDrawTextExpressionRunTime);
  siz := GetTextSize(Text, Size);
  Result := DrawSegmentionText_L(buff, Vec2LerpTo(lb, le, (Vec2Distance(lb, le) - siz[0]) * 0.5), DEVec(0, 0), PointAngle(le, lb));
  FreeSegmentionText(buff);
end;

function TDrawEngine.Draw_BK_Text_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4;
var
  nr: TDERect;
  buff: TDArraySegmentionText;
  siz, order_pt: TDEVec;
begin
  nr := ForwardRect(r);
  buff := Get_Cache_Segmention_Text(Text, Size, COLOR, BK, TDrawTextExpressionRunTime);
  siz := GetTextSize(buff);
  if center then
    begin
      if FTextAlignByInk and (not Is_Segmention_Text(Text)) then
          { the cell box carries the font leading and sits the ink low; centre
            the ink instead and pull the origin up by the ink offset }
          order_pt := InkOrderPoint(nr, Text, Size)
      else
        begin
          order_pt[0] := nr[0, 0] + (RectWidth(nr) - siz[0]) * 0.5;
          order_pt[1] := nr[0, 1] + (RectHeight(nr) - siz[1]) * 0.5;
        end;
    end
  else if FTextTopByInk and (not Is_Segmention_Text(Text)) then
      begin
        { the caller handed a rect whose top is where the type should start,
          so line the first ink row up with it }
        order_pt := nr[0];
        order_pt[1] := order_pt[1] - GetTextInkTop(Text, Size);
      end
  else
      order_pt := nr[0];

  Result := DrawSegmentionText_R(buff, order_pt, RotateVec, Angle, Seg_Info);
  FreeSegmentionText(buff);
end;

function TDrawEngine.Draw_BK_Text_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4;
var
  nr: TDERect;
  buff: TDArraySegmentionText;
  siz, order_pt: TDEVec;
begin
  nr := ForwardRect(r);
  buff := Get_Cache_Segmention_Text(Text, Size, COLOR, BK, TDrawTextExpressionRunTime);
  siz := GetTextSize(buff);
  if center then
    begin
      if FTextAlignByInk and (not Is_Segmention_Text(Text)) then
          { the cell box carries the font leading and sits the ink low; centre
            the ink instead and pull the origin up by the ink offset }
          order_pt := InkOrderPoint(nr, Text, Size)
      else
        begin
          order_pt[0] := nr[0, 0] + (RectWidth(nr) - siz[0]) * 0.5;
          order_pt[1] := nr[0, 1] + (RectHeight(nr) - siz[1]) * 0.5;
        end;
    end
  else if FTextTopByInk and (not Is_Segmention_Text(Text)) then
      begin
        { the caller handed a rect whose top is where the type should start,
          so line the first ink row up with it }
        order_pt := nr[0];
        order_pt[1] := order_pt[1] - GetTextInkTop(Text, Size);
      end
  else
      order_pt := nr[0];

  Result := DrawSegmentionText_R(buff, order_pt, RotateVec, Angle);
  FreeSegmentionText(buff);
end;

function TDrawEngine.Draw_BK_Text_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4;
begin
  Result := Draw_BK_Text_R(Text, Size, r, COLOR, BK, center, DEVec(0.5, 0.5), 0, Seg_Info);
end;

function TDrawEngine.Draw_BK_Text_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean): TV2Rect4;
begin
  Result := Draw_BK_Text_R(Text, Size, r, COLOR, BK, center, DEVec(0.5, 0.5), 0);
end;

function TDrawEngine.Draw_BK_Text_R(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScreenPt: TDEVec): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScreenPt;
  r[1] := Vec2Add(ScreenPt, siz);
  Result := Draw_BK_Text_R(Text, Size, r, COLOR, BK, False);
end;

function TDrawEngine.Draw_BK_Text_R(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScreenPt: TDEVec; Angle: TDEFloat): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScreenPt;
  r[1] := Vec2Add(ScreenPt, siz);
  Result := Draw_BK_Text_R(Text, Size, r, COLOR, BK, False, DEVec(0, 0), Angle);
end;

function TDrawEngine.Draw_BK_Text_R(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor): TV2Rect4;
var
  buff: TDArraySegmentionText;
  siz: TDEVec;
begin
  buff := Get_Cache_Segmention_Text(Text, Size, COLOR, BK, TDrawTextExpressionRunTime);
  siz := GetTextSize(Text, Size);
  Result := DrawSegmentionText_R(buff, Vec2LerpTo(lb, le, (Vec2Distance(lb, le) - siz[0]) * 0.5), DEVec(0, 0), PointAngle(le, lb));
  FreeSegmentionText(buff);
end;

function TDrawEngine.Draw_BK_TextInScene(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4;
begin
  Result := Draw_BK_TextInScene_L(Text, Size, r, COLOR, BK, center, RotateVec, Angle);
end;

function TDrawEngine.Draw_BK_TextInScene(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean): TV2Rect4;
begin
  Result := Draw_BK_TextInScene(Text, Size, r, COLOR, BK, center, DEVec(0.5, 0.5), 0);
end;

function TDrawEngine.Draw_BK_TextInScene(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScenePos: TDEVec): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScenePos;
  r[1] := Vec2Add(ScenePos, siz);
  Result := Draw_BK_TextInScene(Text, Size, r, COLOR, BK, False);
end;

function TDrawEngine.Draw_BK_TextInScene(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScenePos: TDEVec; Angle: TDEFloat): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScenePos;
  r[1] := Vec2Add(ScenePos, siz);
  Result := Draw_BK_TextInScene(Text, Size, r, COLOR, BK, False, DEVec(0, 0), Angle);
end;

function TDrawEngine.Draw_BK_TextInScene(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor): TV2Rect4;
begin
  Result := Draw_BK_TextInScene_L(lb, le, Text, Size, COLOR, BK);
end;

function TDrawEngine.Draw_BK_TextInScene_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4;
begin
  Result := Draw_BK_Text_L(Text, Size * Scale, SceneToScreen(r), COLOR, BK, center, RotateVec, Angle);
end;

function TDrawEngine.Draw_BK_TextInScene_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean): TV2Rect4;
begin
  Result := Draw_BK_TextInScene_L(Text, Size, r, COLOR, BK, center, DEVec(0.5, 0.5), 0);
end;

function TDrawEngine.Draw_BK_TextInScene_L(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScenePos: TDEVec): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScenePos;
  r[1] := Vec2Add(ScenePos, siz);
  Result := Draw_BK_TextInScene_L(Text, Size, r, COLOR, BK, False);
end;

function TDrawEngine.Draw_BK_TextInScene_L(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScenePos: TDEVec; Angle: TDEFloat): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScenePos;
  r[1] := Vec2Add(ScenePos, siz);
  Result := Draw_BK_TextInScene_L(Text, Size, r, COLOR, BK, False, DEVec(0, 0), Angle);
end;

function TDrawEngine.Draw_BK_TextInScene_L(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor): TV2Rect4;
begin
  Result := Draw_BK_Text_L(SceneToScreen(lb), SceneToScreen(le), Text, Size, COLOR, BK);
end;

function TDrawEngine.Draw_BK_TextInScene_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4;
begin
  Result := Draw_BK_Text_R(Text, Size * Scale, SceneToScreen(r), COLOR, BK, center, RotateVec, Angle);
end;

function TDrawEngine.Draw_BK_TextInScene_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR, BK: TDEColor; center: Boolean): TV2Rect4;
begin
  Result := Draw_BK_TextInScene_R(Text, Size, r, COLOR, BK, center, DEVec(0.5, 0.5), 0);
end;

function TDrawEngine.Draw_BK_TextInScene_R(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScenePos: TDEVec): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScenePos;
  r[1] := Vec2Add(ScenePos, siz);
  Result := Draw_BK_TextInScene_R(Text, Size, r, COLOR, BK, False);
end;

function TDrawEngine.Draw_BK_TextInScene_R(const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor; ScenePos: TDEVec; Angle: TDEFloat): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScenePos;
  r[1] := Vec2Add(ScenePos, siz);
  Result := Draw_BK_TextInScene_R(Text, Size, r, COLOR, BK, False, DEVec(0, 0), Angle);
end;

function TDrawEngine.Draw_BK_TextInScene_R(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR, BK: TDEColor): TV2Rect4;
begin
  Result := Draw_BK_Text_R(SceneToScreen(lb), SceneToScreen(le), Text, Size, COLOR, BK);
end;

function TDrawEngine.DrawText(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4;
begin
  Result := DrawText_L(Text, Size, r, COLOR, center, RotateVec, Angle);
end;

function TDrawEngine.DrawText(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean): TV2Rect4;
begin
  Result := DrawText(Text, Size, r, COLOR, center, DEVec(0.5, 0.5), 0);
end;

function TDrawEngine.DrawText(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4;
begin
  Result := DrawText_L(Text, Size, r, COLOR, center, DEVec(0.5, 0.5), 0, Seg_Info);
end;

function TDrawEngine.DrawText(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScreenPt: TDEVec): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScreenPt;
  r[1] := Vec2Add(ScreenPt, siz);
  Result := DrawText(Text, Size, r, COLOR, False);
end;

function TDrawEngine.DrawText(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScreenPt: TDEVec; Angle: TDEFloat): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScreenPt;
  r[1] := Vec2Add(ScreenPt, siz);
  Result := DrawText(Text, Size, r, COLOR, False, DEVec(0, 0), Angle);
end;

function TDrawEngine.DrawText(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR: TDEColor): TV2Rect4;
begin
  Result := DrawText_L(lb, le, Text, Size, COLOR);
end;

function TDrawEngine.DrawText_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4;
var
  nr: TDERect;
  buff: TDArraySegmentionText;
  siz, order_pt: TDEVec;
begin
  nr := ForwardRect(r);
  buff := Get_Cache_Segmention_Text(Text, Size, COLOR, DEColor(0, 0, 0, 0), TDrawTextExpressionRunTime);
  siz := GetTextSize(buff);
  if center then
    begin
      if FTextAlignByInk and (not Is_Segmention_Text(Text)) then
          { the cell box carries the font leading and sits the ink low; centre
            the ink instead and pull the origin up by the ink offset }
          order_pt := InkOrderPoint(nr, Text, Size)
      else
        begin
          order_pt[0] := nr[0, 0] + (RectWidth(nr) - siz[0]) * 0.5;
          order_pt[1] := nr[0, 1] + (RectHeight(nr) - siz[1]) * 0.5;
        end;
    end
  else if FTextTopByInk and (not Is_Segmention_Text(Text)) then
      begin
        { the caller handed a rect whose top is where the type should start,
          so line the first ink row up with it }
        order_pt := nr[0];
        order_pt[1] := order_pt[1] - GetTextInkTop(Text, Size);
      end
  else
      order_pt := nr[0];

  Result := DrawSegmentionText_L(buff, order_pt, RotateVec, Angle, Seg_Info);
  FreeSegmentionText(buff);
end;

function TDrawEngine.DrawText_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4;
var
  nr: TDERect;
  buff: TDArraySegmentionText;
  siz, order_pt: TDEVec;
begin
  nr := ForwardRect(r);
  buff := Get_Cache_Segmention_Text(Text, Size, COLOR, DEColor(0, 0, 0, 0), TDrawTextExpressionRunTime);
  siz := GetTextSize(buff);
  if center then
    begin
      if FTextAlignByInk and (not Is_Segmention_Text(Text)) then
          { the cell box carries the font leading and sits the ink low; centre
            the ink instead and pull the origin up by the ink offset }
          order_pt := InkOrderPoint(nr, Text, Size)
      else
        begin
          order_pt[0] := nr[0, 0] + (RectWidth(nr) - siz[0]) * 0.5;
          order_pt[1] := nr[0, 1] + (RectHeight(nr) - siz[1]) * 0.5;
        end;
    end
  else if FTextTopByInk and (not Is_Segmention_Text(Text)) then
      begin
        { the caller handed a rect whose top is where the type should start,
          so line the first ink row up with it }
        order_pt := nr[0];
        order_pt[1] := order_pt[1] - GetTextInkTop(Text, Size);
      end
  else
      order_pt := nr[0];

  Result := DrawSegmentionText_L(buff, order_pt, RotateVec, Angle);
  FreeSegmentionText(buff);
end;

function TDrawEngine.DrawText_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4;
begin
  Result := DrawText_L(Text, Size, r, COLOR, center, DEVec(0.5, 0.5), 0, Seg_Info);
end;

function TDrawEngine.DrawText_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean): TV2Rect4;
begin
  Result := DrawText_L(Text, Size, r, COLOR, center, DEVec(0.5, 0.5), 0);
end;

function TDrawEngine.DrawText_L(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScreenPt: TDEVec): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScreenPt;
  r[1] := Vec2Add(ScreenPt, siz);
  Result := DrawText_L(Text, Size, r, COLOR, False);
end;

function TDrawEngine.DrawText_L(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScreenPt: TDEVec; Angle: TDEFloat): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScreenPt;
  r[1] := Vec2Add(ScreenPt, siz);
  Result := DrawText_L(Text, Size, r, COLOR, False, DEVec(0, 0), Angle);
end;

function TDrawEngine.DrawText_L(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR: TDEColor): TV2Rect4;
var
  buff: TDArraySegmentionText;
  siz: TDEVec;
begin
  buff := Get_Cache_Segmention_Text(Text, Size, COLOR, DEColor(0, 0, 0, 0), TDrawTextExpressionRunTime);
  siz := GetTextSize(Text, Size);
  Result := DrawSegmentionText_L(buff, Vec2LerpTo(lb, le, (Vec2Distance(lb, le) - siz[0]) * 0.5), DEVec(0, 0), PointAngle(le, lb));
  FreeSegmentionText(buff);
end;

function TDrawEngine.DrawText_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4;
var
  nr: TDERect;
  buff: TDArraySegmentionText;
  siz, order_pt: TDEVec;
begin
  nr := ForwardRect(r);
  buff := Get_Cache_Segmention_Text(Text, Size, COLOR, DEColor(0, 0, 0, 0), TDrawTextExpressionRunTime);
  siz := GetTextSize(buff);
  if center then
    begin
      if FTextAlignByInk and (not Is_Segmention_Text(Text)) then
          { the cell box carries the font leading and sits the ink low; centre
            the ink instead and pull the origin up by the ink offset }
          order_pt := InkOrderPoint(nr, Text, Size)
      else
        begin
          order_pt[0] := nr[0, 0] + (RectWidth(nr) - siz[0]) * 0.5;
          order_pt[1] := nr[0, 1] + (RectHeight(nr) - siz[1]) * 0.5;
        end;
    end
  else if FTextTopByInk and (not Is_Segmention_Text(Text)) then
      begin
        { the caller handed a rect whose top is where the type should start,
          so line the first ink row up with it }
        order_pt := nr[0];
        order_pt[1] := order_pt[1] - GetTextInkTop(Text, Size);
      end
  else
      order_pt := nr[0];

  Result := DrawSegmentionText_R(buff, order_pt, RotateVec, Angle, Seg_Info);
  FreeSegmentionText(buff);
end;

function TDrawEngine.DrawText_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4;
var
  nr: TDERect;
  buff: TDArraySegmentionText;
  siz, order_pt: TDEVec;
begin
  nr := ForwardRect(r);
  buff := Get_Cache_Segmention_Text(Text, Size, COLOR, DEColor(0, 0, 0, 0), TDrawTextExpressionRunTime);
  siz := GetTextSize(buff);
  if center then
    begin
      if FTextAlignByInk and (not Is_Segmention_Text(Text)) then
          { the cell box carries the font leading and sits the ink low; centre
            the ink instead and pull the origin up by the ink offset }
          order_pt := InkOrderPoint(nr, Text, Size)
      else
        begin
          order_pt[0] := nr[0, 0] + (RectWidth(nr) - siz[0]) * 0.5;
          order_pt[1] := nr[0, 1] + (RectHeight(nr) - siz[1]) * 0.5;
        end;
    end
  else if FTextTopByInk and (not Is_Segmention_Text(Text)) then
      begin
        { the caller handed a rect whose top is where the type should start,
          so line the first ink row up with it }
        order_pt := nr[0];
        order_pt[1] := order_pt[1] - GetTextInkTop(Text, Size);
      end
  else
      order_pt := nr[0];

  Result := DrawSegmentionText_R(buff, order_pt, RotateVec, Angle);
  FreeSegmentionText(buff);
end;

function TDrawEngine.DrawText_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4;
begin
  Result := DrawText_R(Text, Size, r, COLOR, center, DEVec(0.5, 0.5), 0, Seg_Info);
end;

function TDrawEngine.DrawText_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean): TV2Rect4;
begin
  Result := DrawText_R(Text, Size, r, COLOR, center, DEVec(0.5, 0.5), 0);
end;

function TDrawEngine.DrawText_R(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScreenPt: TDEVec): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScreenPt;
  r[1] := Vec2Add(ScreenPt, siz);
  Result := DrawText_R(Text, Size, r, COLOR, False);
end;

function TDrawEngine.DrawText_R(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScreenPt: TDEVec; Angle: TDEFloat): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScreenPt;
  r[1] := Vec2Add(ScreenPt, siz);
  Result := DrawText_R(Text, Size, r, COLOR, False, DEVec(0, 0), Angle);
end;

function TDrawEngine.DrawText_R(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR: TDEColor): TV2Rect4;
var
  buff: TDArraySegmentionText;
  siz: TDEVec;
begin
  buff := Get_Cache_Segmention_Text(Text, Size, COLOR, DEColor(0, 0, 0, 0), TDrawTextExpressionRunTime);
  siz := GetTextSize(Text, Size);
  Result := DrawSegmentionText_R(buff, Vec2LerpTo(lb, le, (Vec2Distance(lb, le) - siz[0]) * 0.5), DEVec(0, 0), PointAngle(le, lb));
  FreeSegmentionText(buff);
end;

function TDrawEngine.DrawTextInScene(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4;
begin
  Result := DrawTextInScene_L(Text, Size, r, COLOR, center, RotateVec, Angle);
end;

function TDrawEngine.DrawTextInScene(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean): TV2Rect4;
begin
  Result := DrawTextInScene(Text, Size, r, COLOR, center, DEVec(0.5, 0.5), 0);
end;

function TDrawEngine.DrawTextInScene(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScenePos: TDEVec): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScenePos;
  r[1] := Vec2Add(ScenePos, siz);
  Result := DrawTextInScene(Text, Size, r, COLOR, False);
end;

function TDrawEngine.DrawTextInScene(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScenePos: TDEVec; Angle: TDEFloat): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScenePos;
  r[1] := Vec2Add(ScenePos, siz);
  Result := DrawTextInScene(Text, Size, r, COLOR, False, DEVec(0, 0), Angle);
end;

function TDrawEngine.DrawTextInScene(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR: TDEColor): TV2Rect4;
begin
  Result := DrawTextInScene_L(lb, le, Text, Size, COLOR);
end;

function TDrawEngine.DrawTextInScene_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4;
begin
  Result := DrawText_L(Text, Size * Scale, SceneToScreen(r), COLOR, center, RotateVec, Angle);
end;

function TDrawEngine.DrawTextInScene_L(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean): TV2Rect4;
begin
  Result := DrawTextInScene_L(Text, Size, r, COLOR, center, DEVec(0.5, 0.5), 0);
end;

function TDrawEngine.DrawTextInScene_L(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScenePos: TDEVec): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScenePos;
  r[1] := Vec2Add(ScenePos, siz);
  Result := DrawTextInScene_L(Text, Size, r, COLOR, False);
end;

function TDrawEngine.DrawTextInScene_L(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScenePos: TDEVec; Angle: TDEFloat): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScenePos;
  r[1] := Vec2Add(ScenePos, siz);
  Result := DrawTextInScene_L(Text, Size, r, COLOR, False, DEVec(0, 0), Angle);
end;

function TDrawEngine.DrawTextInScene_L(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR: TDEColor): TV2Rect4;
begin
  { The rectangle overloads scale the font by the camera; this corner overload
    did not, so text rendered through it shrank/grew wrongly under a zoomed
    scene camera. Keep it consistent with DrawTextInScene_L(Text, Size, r...). }
  Result := DrawText_L(SceneToScreen(lb), SceneToScreen(le), Text, Size * Scale, COLOR);
end;

function TDrawEngine.DrawTextInScene_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4;
begin
  Result := DrawText_R(Text, Size * Scale, SceneToScreen(r), COLOR, center, RotateVec, Angle);
end;

function TDrawEngine.DrawTextInScene_R(const Text: SystemString; Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean): TV2Rect4;
begin
  Result := DrawTextInScene_R(Text, Size, r, COLOR, center, DEVec(0.5, 0.5), 0);
end;

function TDrawEngine.DrawTextInScene_R(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScenePos: TDEVec): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScenePos;
  r[1] := Vec2Add(ScenePos, siz);
  Result := DrawTextInScene_R(Text, Size, r, COLOR, False);
end;

function TDrawEngine.DrawTextInScene_R(const Text: SystemString; Size: TDEFloat; COLOR: TDEColor; ScenePos: TDEVec; Angle: TDEFloat): TV2Rect4;
var
  siz: TDEVec;
  r: TDERect;
begin
  siz := GetTextSize(Text, Size);
  r[0] := ScenePos;
  r[1] := Vec2Add(ScenePos, siz);
  Result := DrawTextInScene_R(Text, Size, r, COLOR, False, DEVec(0, 0), Angle);
end;

function TDrawEngine.DrawTextInScene_R(const lb, le: TDEVec; const Text: SystemString; Size: TDEFloat; COLOR: TDEColor): TV2Rect4;
begin
  Result := DrawText_R(SceneToScreen(lb), SceneToScreen(le), Text, Size, COLOR);
end;

function TDrawEngine.DrawSegmentionText_L(const buff: TDArraySegmentionText; pt: TDEVec; RotateVec: TDEVec; Angle: TDEFloat; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4;
var
  r4_x, r4_x_, r4_y: TDEFloat;
  lsiz, siz, rotAxis, r4_centre, r4_siz: TDEVec;
  r4_rect: TDERect;
  R4: TV2Rect4;
  r2: TDERect;
  a: TDEFloat;
  j, i: Integer;
begin
  Result := TV2Rect4.Init();
  if length(buff) = 0 then
      exit;
  { order text size }
  siz := GetTextSize(buff);
  { rectangle axis }
  rotAxis := Vec2Add(pt, Vec2Mul(siz, RotateVec));
  r4_x := pt[0];
  r4_y := pt[1];
  for j := low(buff) to high(buff) do
    begin
      lsiz := GetTextSize(buff[j]);
      r4_x_ := r4_x;
      // pass1: bg
      for i := low(buff[j]) to high(buff[j]) do
        if buff[j, i].COLOR[3] > 0 then
          begin
            { compute segmentation text size }
            r4_siz := GetTextSize(buff[j, i].Text, buff[j, i].Size);
            { right offset }
            r4_rect[0, 0] := r4_x;
            r4_rect[0, 1] := r4_y + (lsiz[1] - r4_siz[1]) * 0.5;
            r4_rect[1] := Vec2Add(r4_rect[0], r4_siz);
            r4_x := r4_rect[1, 0];
            { segmentation transform to local }
            R4 := TV2Rect4.Init(ForwardRect(r4_rect));
            R4 := R4.Rotation(rotAxis, Angle);
            r4_centre := Vec2Middle(R4.LeftTop, R4.RightBottom);
            { draw background }
            if buff[j, i].BK_COLOR[3] * buff[j, i].COLOR[3] > 0 then
                FDrawCommand.FillRect(RectV2(r4_centre, r4_siz[0], r4_siz[1]), Vec2Angle(r4_centre, Vec2Middle(R4.LeftTop, R4.LeftBottom)), DEColor(buff[j, i].BK_COLOR, buff[j, i].BK_COLOR[3] * buff[j, i].COLOR[3]));
          end;
      // pass2: text+seg+state
      r4_x := r4_x_;
      for i := low(buff[j]) to high(buff[j]) do
        if buff[j, i].COLOR[3] > 0 then
          begin
            { compute segmentation text size }
            r4_siz := GetTextSize(buff[j, i].Text, buff[j, i].Size);
            { right offset }
            r4_rect[0, 0] := r4_x;
            r4_rect[0, 1] := r4_y + (lsiz[1] - r4_siz[1]) * 0.5;
            r4_rect[1] := Vec2Add(r4_rect[0], r4_siz);
            r4_x := r4_rect[1, 0];
            { segmentation transform to local }
            R4 := TV2Rect4.Init(ForwardRect(r4_rect));
            R4 := R4.Rotation(rotAxis, Angle);
            r4_centre := Vec2Middle(R4.LeftTop, R4.RightBottom);
            { now draw }
            r2 := RectV2(r4_centre, r4_siz[0], r4_siz[1]); { compute new rectangle }
            a := Vec2Angle(r4_centre, Vec2Middle(R4.LeftTop, R4.LeftBottom)); { transform angle }
            FDrawCommand.DrawText(
            buff[j, i].Text, { text }
            buff[j, i].Size, { text size }
            r2, { compute new rectangle }
            buff[j, i].COLOR, { color }
            False, { centre }
            DEVec(0.5, 0.5), { rotation axis coordinate }
            a); { transform angle }
            { update segmentation information }
            if Seg_Info <> nil then
              with Seg_Info.Add_Null^ do
                begin
                  Data.Text := buff[j, i].Text;
                  Data.R4 := R4;
                  Data.ID := buff[j, i].ID;
                end;
            { draw view-options state box }
            if voTextBox in FViewOptions then
                DrawBox(R4, EdgeColor, EdgeSize);
          end;
      // pass3: box
      r4_x := r4_x_;
      for i := low(buff[j]) to high(buff[j]) do
        if buff[j, i].COLOR[3] > 0 then
          begin
            { compute segmentation text size }
            r4_siz := GetTextSize(buff[j, i].Text, buff[j, i].Size);
            { right offset }
            r4_rect[0, 0] := r4_x;
            r4_rect[0, 1] := r4_y + (lsiz[1] - r4_siz[1]) * 0.5;
            r4_rect[1] := Vec2Add(r4_rect[0], r4_siz);
            r4_x := r4_rect[1, 0];
            { segmentation transform to local }
            R4 := TV2Rect4.Init(ForwardRect(r4_rect));
            R4 := R4.Rotation(rotAxis, Angle);
            r4_centre := Vec2Middle(R4.LeftTop, R4.RightBottom);
            { now draw segmentation box }
            if (buff[j, i].BOX_COLOR[3] > 0) and (buff[j, i].BOX_Line > 0) then
                DrawBox(R4, DEColor(buff[j, i].BOX_COLOR, buff[j, i].BOX_COLOR[3] * buff[j, i].COLOR[3]), buff[j, i].BOX_Line);
          end;
      { next line }
      r4_x := pt[0];
      r4_y := r4_y + lsiz[1];
    end;

  Result := TV2Rect4.Init(RectV2(pt, Vec2Add(pt, siz)), rotAxis, Angle);
end;

function TDrawEngine.DrawSegmentionText_L(const buff: TDArraySegmentionText; pt: TDEVec; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4;
begin
  Result := DrawSegmentionText_L(buff, pt, RotateVec, Angle, nil);
end;

function TDrawEngine.DrawSegmentionText_L(const buff: TDArraySegmentionText; pt: TDEVec): TV2Rect4;
begin
  Result := DrawSegmentionText_L(buff, pt, DEVec(0.5, 0.5), 0);
end;

function TDrawEngine.DrawSegmentionText_R(const buff: TDArraySegmentionText; pt: TDEVec; RotateVec: TDEVec; Angle: TDEFloat; Seg_Info: TDSegmentionText_Draw_Info): TV2Rect4;
var
  r4_x, r4_x_, r4_y: TDEFloat;
  lsiz, siz, rotAxis, r4_centre, r4_siz: TDEVec;
  r4_rect: TDERect;
  R4: TV2Rect4;
  r2: TDERect;
  a: TDEFloat;
  j, i: Integer;
begin
  Result := TV2Rect4.Init();
  if length(buff) = 0 then
      exit;
  { order text size }
  siz := GetTextSize(buff);
  { rectangle axis }
  rotAxis := Vec2Add(pt, Vec2Mul(siz, RotateVec));
  r4_x := pt[0] + siz[0];
  r4_y := pt[1];
  for j := low(buff) to high(buff) do
    begin
      lsiz := GetTextSize(buff[j]);
      r4_x_ := r4_x;

      // pass1: bg
      for i := high(buff[j]) downto low(buff[j]) do
        if buff[j, i].COLOR[3] > 0 then
          begin
            { compute segmentation text size }
            r4_siz := GetTextSize(buff[j, i].Text, buff[j, i].Size);
            { right offset }
            r4_x := r4_x - r4_siz[0];
            r4_rect[0, 0] := r4_x;
            r4_rect[0, 1] := r4_y + (lsiz[1] - r4_siz[1]) * 0.5;
            r4_rect[1] := Vec2Add(r4_rect[0], r4_siz);
            { segmentation transform to local }
            R4 := TV2Rect4.Init(ForwardRect(r4_rect));
            R4 := R4.Rotation(rotAxis, Angle);
            r4_centre := Vec2Middle(R4.LeftTop, R4.RightBottom);
            { draw background }
            if buff[j, i].BK_COLOR[3] * buff[j, i].COLOR[3] > 0 then
                FDrawCommand.FillRect(RectV2(r4_centre, r4_siz[0], r4_siz[1]), Vec2Angle(r4_centre, Vec2Middle(R4.LeftTop, R4.LeftBottom)), DEColor(buff[j, i].BK_COLOR, buff[j, i].BK_COLOR[3] * buff[j, i].COLOR[3]));
          end;
      // pass2: text+seg+state
      r4_x := r4_x_;
      for i := high(buff[j]) downto low(buff[j]) do
        if buff[j, i].COLOR[3] > 0 then
          begin
            { compute segmentation text size }
            r4_siz := GetTextSize(buff[j, i].Text, buff[j, i].Size);
            { right offset }
            r4_x := r4_x - r4_siz[0];
            r4_rect[0, 0] := r4_x;
            r4_rect[0, 1] := r4_y + (lsiz[1] - r4_siz[1]) * 0.5;
            r4_rect[1] := Vec2Add(r4_rect[0], r4_siz);
            { segmentation transform to local }
            R4 := TV2Rect4.Init(ForwardRect(r4_rect));
            R4 := R4.Rotation(rotAxis, Angle);
            r4_centre := Vec2Middle(R4.LeftTop, R4.RightBottom);
            { now draw }
            r2 := RectV2(r4_centre, r4_siz[0], r4_siz[1]); { compute new rectangle }
            a := Vec2Angle(r4_centre, Vec2Middle(R4.LeftTop, R4.LeftBottom)); { transform angle }
            FDrawCommand.DrawText(
            buff[j, i].Text, { text }
            buff[j, i].Size, { text size }
            r2, { compute new rectangle }
            buff[j, i].COLOR, { color }
            False, { centre }
            DEVec(0.5, 0.5), { rotation axis coordinate }
            a); { transform angle }
            { update segmentation information }
            if Seg_Info <> nil then
              with Seg_Info.Add_Null^ do
                begin
                  Data.Text := buff[j, i].Text;
                  Data.R4 := R4;
                  Data.ID := buff[j, i].ID;
                end;
            { draw view-options state box }
            if voTextBox in FViewOptions then
                DrawBox(R4, EdgeColor, EdgeSize);
          end;
      // pass3: box
      r4_x := r4_x_;
      for i := high(buff[j]) downto low(buff[j]) do
        if buff[j, i].COLOR[3] > 0 then
          begin
            { compute segmentation text size }
            r4_siz := GetTextSize(buff[j, i].Text, buff[j, i].Size);
            { right offset }
            r4_x := r4_x - r4_siz[0];
            r4_rect[0, 0] := r4_x;
            r4_rect[0, 1] := r4_y + (lsiz[1] - r4_siz[1]) * 0.5;
            r4_rect[1] := Vec2Add(r4_rect[0], r4_siz);
            { segmentation transform to local }
            R4 := TV2Rect4.Init(ForwardRect(r4_rect));
            R4 := R4.Rotation(rotAxis, Angle);
            r4_centre := Vec2Middle(R4.LeftTop, R4.RightBottom);
            { now draw segmentation box }
            if (buff[j, i].BOX_COLOR[3] > 0) and (buff[j, i].BOX_Line > 0) then
                DrawBox(R4, DEColor(buff[j, i].BOX_COLOR, buff[j, i].BOX_COLOR[3] * buff[j, i].COLOR[3]), buff[j, i].BOX_Line);
          end;

      { next line }
      r4_x := pt[0] + siz[0];
      r4_y := r4_y + lsiz[1];
    end;

  Result := TV2Rect4.Init(RectV2(pt, Vec2Add(pt, siz)), rotAxis, Angle);
end;

function TDrawEngine.DrawSegmentionText_R(const buff: TDArraySegmentionText; pt: TDEVec; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4;
begin
  Result := DrawSegmentionText_R(buff, pt, RotateVec, Angle, nil);
end;

function TDrawEngine.DrawSegmentionText_R(const buff: TDArraySegmentionText; pt: TDEVec): TV2Rect4;
begin
  Result := DrawSegmentionText_R(buff, pt, DEVec(0.5, 0.5), 0);
end;

function TDrawEngine.DrawSegmentionTextInScene_L(const buff: TDArraySegmentionText; pt: TDEVec; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4;
begin
  Result := DrawSegmentionText_L(buff, SceneToScreen(pt), DEVec(0.5, 0.5), 0);
end;

function TDrawEngine.DrawSegmentionTextInScene_L(const buff: TDArraySegmentionText; pt: TDEVec): TV2Rect4;
begin
  Result := DrawSegmentionTextInScene_L(buff, pt, DEVec(0.5, 0.5), 0);
end;

function TDrawEngine.DrawSegmentionTextInScene_R(const buff: TDArraySegmentionText; pt: TDEVec; RotateVec: TDEVec; Angle: TDEFloat): TV2Rect4;
begin
  Result := DrawSegmentionText_R(buff, SceneToScreen(pt), DEVec(0.5, 0.5), 0);
end;

function TDrawEngine.DrawSegmentionTextInScene_R(const buff: TDArraySegmentionText; pt: TDEVec): TV2Rect4;
begin
  Result := DrawSegmentionTextInScene_R(buff, pt, DEVec(0.5, 0.5), 0);
end;

procedure TDrawEngine.DrawTile(t: TCore_Object; Sour: TDERect; Alpha: TDEFloat);
var
  i, j, w, h: TDEFloat;
begin
  w := RectWidth(Sour);
  h := RectHeight(Sour);
  i := 0;
  while i < Width do
    begin
      j := 0;
      while j < Height do
        begin
          DrawPicture(t, Sour, RectV2(i, j, i + w, j + h), Alpha);
          j := j + h;
        end;
      i := i + w;
    end;
end;

procedure TDrawEngine.DrawTile(t: TCore_Object);
begin
  if t is TDETexture then
      DrawTile(t, TDETexture(t).BoundsRectV2, 1.0);
end;

procedure TDrawEngine.DrawPicture(t: TCore_Object; Sour, DestScreen: TDE4V; Alpha: TDEFloat);
begin
  FDrawCommand.DrawPicture(t, Sour, DestScreen, Alpha);
end;

procedure TDrawEngine.DrawPicture(t: TCore_Object; Sour: TDERect; DestScreen: TDE4V; Alpha: TDEFloat);
begin
  DrawPicture(t, TDE4V.Init(Sour, 0), DestScreen, Alpha);
end;

procedure TDrawEngine.DrawPicture(t: TCore_Object; Sour, DestScreen: TDERect; Alpha: TDEFloat);
begin
  DrawPicture(t, TDE4V.Init(Sour, 0), TDE4V.Init(DestScreen, 0), Alpha);
end;

procedure TDrawEngine.DrawPicture(t: TCore_Object; Sour: TDERect; destScreenPt: TDEVec; Angle, Alpha: TDEFloat);
var
  w, h: TDEFloat;
begin
  w := Sour[1][0] - Sour[0][0];
  h := Sour[1][1] - Sour[0][1];
  DrawPicture(t, TDE4V.Init(Sour, 0), TDE4V.Init(destScreenPt, w, h, Angle), Alpha);
end;

procedure TDrawEngine.DrawPicture(t: TCore_Object; Sour, DestScreen: TDERect; Angle, Alpha: TDEFloat);
begin
  DrawPicture(t, TDE4V.Init(Sour, 0), TDE4V.Init(DestScreen, Angle), Alpha);
end;

function TDrawEngine.DrawPicture(indentEndge: Boolean; t: TCore_Object; Sour, DestScreen: TDERect; Alpha: TDEFloat): TDERect;
begin
  if indentEndge then
      Result := RectEdge(DestScreen, Vec2Mul(RectSize(DestScreen), -0.05))
  else
      Result := DestScreen;

  DrawPicture(t, Sour, Result, Alpha);
end;

procedure TDrawEngine.FitDrawPicture(t: TCore_Object; Sour, DestScreen: TDERect; Angle, Alpha: TDEFloat);
begin
  DrawPicture(t, Sour, RectFit(Sour, DestScreen), Angle, Alpha);
end;

function TDrawEngine.FitDrawPicture(t: TCore_Object; Sour, DestScreen: TDERect; Alpha: TDEFloat): TDERect;
begin
  Result := RectFit(Sour, DestScreen);
  DrawPicture(t, Sour, Result, Alpha);
end;

function TDrawEngine.FitDrawPicture(indentEndge: Boolean; t: TCore_Object; Sour, DestScreen: TDERect; Alpha: TDEFloat): TDERect;
begin
  if indentEndge then
      Result := RectEdge(DestScreen, Vec2Mul(RectSize(DestScreen), -0.05))
  else
      Result := DestScreen;

  FitDrawPicture(t, Sour, Result, Alpha);
end;

procedure TDrawEngine.DrawPictureInScene(t: TCore_Object; Sour, destScene: TDE4V; Alpha: TDEFloat);
begin
  DrawPicture(t, Sour, SceneToScreen(destScene), Alpha);
end;

procedure TDrawEngine.DrawPictureInScene(t: TCore_Object; Sour: TDERect; destScene: TDE4V; Alpha: TDEFloat);
begin
  DrawPictureInScene(t, TDE4V.Init(Sour, 0), destScene, Alpha);
end;

procedure TDrawEngine.DrawPictureInScene(t: TCore_Object; destScene: TDE4V; Alpha: TDEFloat);
begin
  DrawPictureInScene(t, TDE4V.Init, destScene, Alpha);
end;

procedure TDrawEngine.DrawPictureInScene(t: TCore_Object; Sour, destScene: TDERect; Alpha: TDEFloat);
begin
  DrawPictureInScene(t, TDE4V.Init(Sour, 0), TDE4V.Init(destScene, 0), Alpha);
end;

procedure TDrawEngine.DrawPictureInScene(t: TCore_Object; Sour: TDERect; destScenePt: TDEVec; Angle, Alpha: TDEFloat);
var
  w, h: TDEFloat;
begin
  w := Sour[1][0] - Sour[0][0];
  h := Sour[1][1] - Sour[0][1];
  DrawPictureInScene(t, TDE4V.Init(Sour, 0), TDE4V.Init(destScenePt, w, h, Angle), Alpha);
end;

procedure TDrawEngine.DrawPictureInScene(t: TCore_Object; Sour, destScene: TDERect; Angle, Alpha: TDEFloat);
begin
  DrawPictureInScene(t, TDE4V.Init(Sour, 0), TDE4V.Init(destScene, Angle), Alpha);
end;

procedure TDrawEngine.DrawPictureInScene(t: TCore_Object; destScenePt: TDEVec; Width_, Height_, Angle, Alpha: TDEFloat);
begin
  DrawPictureInScene(t, TDE4V.Init, TDE4V.Init(destScenePt, Width_, Height_, Angle), Alpha);
end;

function TDrawEngine.DrawPictureInScene(indentEndge: Boolean; t: TCore_Object; Sour, destScene: TDERect; Alpha: TDEFloat): TDERect;
begin
  if indentEndge then
      Result := RectEdge(destScene, Vec2Mul(RectSize(destScene), -0.05))
  else
      Result := destScene;

  DrawPictureInScene(t, Sour, Result, Alpha);
end;

procedure TDrawEngine.FitDrawPictureInScene(t: TCore_Object; Sour, destScene: TDERect; Angle, Alpha: TDEFloat);
begin
  DrawPictureInScene(t, Sour, RectFit(Sour, destScene), Angle, Alpha);
end;

function TDrawEngine.FitDrawPictureInScene(t: TCore_Object; Sour, destScene: TDERect; Alpha: TDEFloat): TDERect;
begin
  Result := RectFit(Sour, destScene);
  DrawPictureInScene(t, Sour, Result, Alpha);
end;

function TDrawEngine.FitDrawPictureInScene(indentEndge: Boolean; t: TCore_Object; Sour, destScene: TDERect; Alpha: TDEFloat): TDERect;
begin
  if indentEndge then
      Result := RectEdge(destScene, Vec2Mul(RectSize(destScene), -0.05))
  else
      Result := destScene;

  Result := FitDrawPictureInScene(t, Sour, Result, Alpha);
end;

function TDrawEngine.DrawRectPackingInScene(rp: TRectPacking; destOffset: TDEVec; Alpha: TDEFloat; ShowBox: Boolean): TDERect;
var
  i: Integer;
  t: TMRaster;
  r: TDERect;
begin
  Result := NULLRect;
  for i := 0 to rp.Count - 1 do
    begin
      t := rp[i]^.Data2 as TMRaster;
      r := RectAdd(rp[i]^.Rect, destOffset);
      if i = 0 then
          Result := r
      else
          Result := BoundRect(Result, r);
      DrawPictureInScene(t, t.BoundsRectV2, r, Alpha);
      if ShowBox then
          DrawLabelBox(PFormat('%d - %d*%d', [i + 1, t.Width, t.Height]), 12, DEColor(1, 1, 1), SceneToScreen(r), DEColor(1, 0, 0), 2);
    end;
end;

function TDrawEngine.DrawPicturePackingInScene(Input_: TMR_List; Margins: TDEFloat; destOffset: TDEVec; Alpha: TDEFloat; ShowBox: Boolean): TDERect;
var
  rp: TRectPacking;
  i: Integer;
begin
  Result := NULLRect;
  if Input_.Count = 0 then
      exit;
  rp := TRectPacking.Create;
  rp.Margins := Margins;

  for i := 0 to Input_.Count - 1 do
      rp.Add(nil, Input_[i], Input_[i].BoundsRectV2);

  rp.Build();
  Result := DrawRectPackingInScene(rp, destOffset, Alpha, ShowBox);
  disposeObject(rp);
end;

function TDrawEngine.DrawPicturePackingInScene(Input_: TMR_List; Margins: TDEFloat; destOffset: TDEVec; Alpha: TDEFloat): TDERect;
begin
  Result := DrawPicturePackingInScene(Input_, Margins, destOffset, Alpha, True);
end;

function TDrawEngine.DrawPictureMatrixPackingInScene(Input_: TMR_2D_Matrix; Margins: TDEFloat; destOffset: TDEVec; Alpha: TDEFloat; ShowBox: Boolean): TDERect;
var
  rp: TRectPacking;
  i, j: Integer;
  L: TMR_List;
  tr: TRectPacking;
  r, rr: TDERect;
begin
  Result := NULLRect;
  if Input_.Count = 0 then
      exit;

  rp := TRectPacking.Create;
  rp.Margins := Margins;

  for i := 0 to Input_.Count - 1 do
    begin
      L := Input_[i];
      if L.Count = 0 then
          continue;
      tr := TRectPacking.Create;
      tr.Margins := 2;
      tr.UserToken := L.UserToken;
      for j := 0 to L.Count - 1 do
          tr.Add(nil, L[j], L[j].BoundsRectV2);
      tr.Build();
      rp.Add(nil, tr, tr.GetBoundsBox);
    end;
  rp.Build();

  for i := 0 to rp.Count - 1 do
    begin
      tr := rp[i]^.Data2 as TRectPacking;
      r := RectAdd(rp[i]^.Rect, destOffset);
      rr := DrawRectPackingInScene(tr, r[0], Alpha, False);
      DrawLabelBox(PFormat('%s %d', [tr.UserToken.Text, tr.Count]), 12, DEColor(1, 1, 1), SceneToScreen(r), DEColor(1, 0, 0), 1);
      disposeObject(tr);

      if i = 0 then
          Result := rr
      else
          Result := BoundRect(Result, rr);
    end;

  disposeObject(rp);
end;

function TDrawEngine.DrawPictureMatrixPackingInScene(Input_: TMR_2D_Matrix; var output_: TMatrix_RectV2;
Packing_Style_1, Packing_Style_2: TRectPacking_Style; Margins: TDEFloat; destOffset: TDEVec; Alpha: TDEFloat; ShowBox: Boolean): TDERect;
var
  rp: TRectPacking;
  i, j: Integer;
  L: TMR_List;
  tr: TRectPacking;
  r, rr: TDERect;
begin
  Result := NULLRect;
  if Input_.Count = 0 then
      exit;

  rp := TRectPacking.Create;
  rp.Style := Packing_Style_1;
  rp.Margins := Margins;

  for i := 0 to Input_.Count - 1 do
    begin
      L := Input_[i];
      if L.Count = 0 then
          continue;
      tr := TRectPacking.Create;
      tr.Style := Packing_Style_2;
      tr.Margins := 2;
      tr.UserToken := L.UserToken;
      for j := 0 to L.Count - 1 do
          tr.Add(nil, L[j], L[j].BoundsRectV2);
      tr.Build();
      rp.Add(nil, tr, tr.GetBoundsBox);
    end;
  rp.Build();

  // init output box
  SetLength(output_, rp.Count);

  for i := 0 to rp.Count - 1 do
    begin
      tr := rp[i]^.Data2 as TRectPacking;
      r := RectAdd(rp[i]^.Rect, destOffset);
      rr := DrawRectPackingInScene(tr, r[0], Alpha, False);
      DrawLabelBox(PFormat('%s %d', [tr.UserToken.Text, tr.Count]), 12, DEColor(1, 1, 1), SceneToScreen(r), DEColor(1, 0, 0), 1);
      // update output box
      SetLength(output_[i], tr.Count);
      for j := 0 to tr.Count - 1 do
          output_[i, j] := RectAdd(tr[j]^.Rect, r[0]);
      disposeObject(tr);

      if i = 0 then
          Result := rr
      else
          Result := BoundRect(Result, rr);
    end;

  disposeObject(rp);
end;

function TDrawEngine.DrawTextPackingInScene(Input_: TArrayPascalString; text_color: TDEColor; text_siz, Margins: TDEFloat; destOffset: TDEVec; ShowBox: Boolean): TDERect;
var
  rp: TRectPacking;
  i: Integer;
  p: PPascalString;
  r: TDERect;
begin
  Result := NULLRect;
  if length(Input_) = 0 then
      exit;
  rp := TRectPacking.Create;
  rp.Margins := Margins;

  for i := 0 to length(Input_) - 1 do
      rp.Add(@Input_[i], nil, GetTextSizeR(Input_[i], text_siz));

  rp.Build();

  for i := 0 to rp.Count - 1 do
    begin
      p := rp[i]^.Data1;
      r := RectAdd(rp[i]^.Rect, destOffset);
      if i = 0 then
          Result := r
      else
          Result := BoundRect(Result, r);

      DrawTextInScene(p^, text_siz, r, text_color, True);
      if ShowBox then
          DrawBoxInScene(r, DEColor(1, 0, 0), 2);
    end;

  disposeObject(rp);
end;

function TDrawEngine.DrawTextPackingInScene(Input_: TArrayPascalString; text_color: TDEColor; text_siz, Margins: TDEFloat; destOffset: TDEVec): TDERect;
begin
  Result := DrawTextPackingInScene(Input_, text_color, text_siz, Margins, destOffset, True);
end;

function TDrawEngine.CreateSequenceAnimation(stream: TCore_Stream): TSequenceAnimationBase;
begin
  Result := TSequenceAnimationBase.Create(Self);
  Result.LoadFromStream(stream);
  Result.Ptr_QueueStruct__ := FSequence_Animation_Pool.Add(Result);
end;

function TDrawEngine.GetOrCreateSequenceAnimation(flag: Variant; t: TCore_Object): TSequenceAnimationBase;
begin
  if FSequence_Animation_Pool.Num > 0 then
    with FSequence_Animation_Pool.repeat_ do
      repeat
        Result := Queue^.Data;
        try
          if (Result.Source = t) and (VarType(Result.flag) = VarType(flag)) and (umlSameVarValue(Result.flag, flag)) then
            begin
              FSequence_Animation_Pool.MoveToFirst(Queue);
              exit;
            end;
        except
        end;
      until not Next;

  Result := TSequenceAnimationBase.Create(Self);
  Result.Source := t;
  Result.flag := flag;

  if t is TSequenceMemoryRaster then
    begin
      Result.Width := TSequenceMemoryRaster(t).Width;
      Result.Height := TSequenceMemoryRaster(t).Height;
      Result.Total := TSequenceMemoryRaster(t).Total;
      Result.Column := TSequenceMemoryRaster(t).Column;
    end;
  Result.CompleteTime := 1.0;
  Result.PlayMode := TSequence_Animation_Play_Mode.sapmPlayOne;

  Result.Last_Draw_Is_Used := True;
  Result.Ptr_QueueStruct__ := FSequence_Animation_Pool.Add(Result);
  FSequence_Animation_Pool.MoveToFirst(Result.Ptr_QueueStruct__);
end;

function TDrawEngine.SequenceAnimationPlaying(flag: Variant; t: TCore_Object): Boolean;
var
  SA: TSequenceAnimationBase;
begin
  Result := False;
  SA := nil;
  if FSequence_Animation_Pool.Num > 0 then
    with FSequence_Animation_Pool.repeat_ do
      repeat
        SA := Queue^.Data;
        if (SA.Source = t) and (VarType(SA.flag) = VarType(flag)) and (umlSameVarValue(SA.flag, flag)) then
            break;
      until not Next;
  if SA = nil then
      exit;
  Result := SA.SequenceAnimationPlaying;
end;

function TDrawEngine.SequenceAnimationIsOver(flag: Variant; t: TCore_Object): Boolean;
var
  SA: TSequenceAnimationBase;
begin
  Result := True;
  SA := nil;
  if FSequence_Animation_Pool.Num > 0 then
    with FSequence_Animation_Pool.repeat_ do
      repeat
        SA := Queue^.Data;
        if (SA.Source = t) and (VarType(SA.flag) = VarType(flag)) and (umlSameVarValue(SA.flag, flag)) then
            break;
      until not Next;
  if SA = nil then
      exit;
  Result := SA.IsOver;
end;

function TDrawEngine.ExistsSequenceAnimation(SA: TSequenceAnimationBase): Boolean;
begin
  Result := False;
  if FSequence_Animation_Pool.Num > 0 then
    with FSequence_Animation_Pool.repeat_ do
      repeat
        if Queue^.Data = SA then
            exit(True);
      until not Next;
end;

function TDrawEngine.GetNewSequenceFlag: Variant;
begin
  Result := FLastDynamicSeqenceFlag;
  FLastDynamicSeqenceFlag := FLastDynamicSeqenceFlag + 1;
end;

function TDrawEngine.ManualDrawSequenceTexture(flag: Variant; t: TCore_Object; TextureWidth, TextureHeight, Total, Column: Integer; CompleteTime: Double; Looped: Boolean;
DestScreen: TDE4V; Alpha: TDEFloat): TSequenceAnimationBase;
var
  SA: TSequenceAnimationBase;
begin
  Result := nil;
  if Total = 0 then
      exit;
  if Column = 0 then
      exit;

  SA := GetOrCreateSequenceAnimation(flag, t);
  SA.Width := TextureWidth;
  SA.Height := TextureHeight;
  SA.Total := Total;
  SA.Column := Column;
  SA.CompleteTime := CompleteTime;
  if Looped then
      SA.PlayMode := TSequence_Animation_Play_Mode.sapmLoop
  else
      SA.PlayMode := TSequence_Animation_Play_Mode.sapmPlayOne;

  SA.Last_Draw_Is_Used := True;
  DrawPicture(SA.Source, SA.SequenceFrameRect, DestScreen, SA.GetOverAnimationSmoothAlpha(Alpha));
  Result := SA;
end;

function TDrawEngine.DrawSequenceTexture(flag: Variant; t: TCore_Object; TextureWidth, TextureHeight, Total, Column: Integer; CompleteTime: Double; Looped: Boolean;
DestScreen: TDE4V; Alpha: TDEFloat): TSequenceAnimationBase;
begin
  Result := ManualDrawSequenceTexture(flag, t, TextureWidth, TextureHeight, Total, Column, CompleteTime, Looped, DestScreen, Alpha);
end;

function TDrawEngine.DrawSequenceTexture(flag: Variant; t: TDETexture; CompleteTime: Double; Looped: Boolean; DestScreen: TDE4V; Alpha: TDEFloat): TSequenceAnimationBase;
begin
  Result := DrawSequenceTexture(flag, t, t.Width, t.Height, t.Total, t.Column, CompleteTime, Looped, DestScreen, Alpha);
end;

function TDrawEngine.DrawSequenceTexture(flag: Variant; t: TDETexture; CompleteTime: Double; Looped: Boolean; DestScreen: TDERect; Alpha: TDEFloat): TSequenceAnimationBase;
begin
  Result := DrawSequenceTexture(flag, t, t.Width, t.Height, t.Total, t.Column, CompleteTime, Looped, TDE4V.Init(DestScreen, 0), Alpha);
end;

function TDrawEngine.DrawSequenceTexture(flag: Variant; t: TDETexture; CompleteTime: Double; DestScreen: TDE4V; Alpha: TDEFloat): TSequenceAnimationBase;
begin
  Result := DrawSequenceTexture(flag, t, t.Width, t.Height, t.Total, t.Column, CompleteTime, False, DestScreen, Alpha);
end;

function TDrawEngine.FitDrawSequenceTexture(flag: Variant; t: TDETexture; CompleteTime: Double; Looped: Boolean; DestScreen: TDE4V; Alpha: TDEFloat): TDERect;
begin
  DrawSequenceTextureInScene(flag, t, t.Width, t.Height, t.Total, t.Column, CompleteTime, Looped, DestScreen, Alpha);
  Result := DestScreen.BoundRect;
end;

function TDrawEngine.FitDrawSequenceTexture(flag: Variant; t: TDETexture; CompleteTime: Double; Looped: Boolean; DestScreen: TDERect; Alpha: TDEFloat): TDERect;
begin
  Result := RectFit(t.FrameRect2D, DestScreen);
  DrawSequenceTextureInScene(flag, t, t.Width, t.Height, t.Total, t.Column, CompleteTime, Looped, TDE4V.Init(Result, 0), Alpha);
end;

function TDrawEngine.FitDrawSequenceTexture(indentEndge: Boolean; flag: Variant; t: TDETexture; CompleteTime: Double; Looped: Boolean; DestScreen: TDERect; Alpha: TDEFloat): TDERect;
var
  D: TDERect;
begin
  if indentEndge then
      D := RectEdge(DestScreen, Vec2Mul(RectSize(DestScreen), -0.05))
  else
      D := DestScreen;

  Result := RectFit(t.FrameRect2D, D);
  DrawSequenceTextureInScene(flag, t, t.Width, t.Height, t.Total, t.Column, CompleteTime, Looped, TDE4V.Init(Result, 0), Alpha);
end;

procedure TDrawEngine.DrawSequenceTexture(SA: TSequenceAnimationBase; DestScreen: TDE4V; Alpha: TDEFloat);
begin
  SA.Last_Draw_Is_Used := True;
  DrawPicture(SA.Source, SA.SequenceFrameRect, DestScreen, SA.GetOverAnimationSmoothAlpha(Alpha));
end;

function TDrawEngine.DrawSequenceTextureInScene(flag: Variant; t: TCore_Object; TextureWidth, TextureHeight, Total, Column: Integer; CompleteTime: Double; Looped: Boolean;
destScene: TDE4V; Alpha: TDEFloat): TSequenceAnimationBase;
begin
  Result := DrawSequenceTexture(flag, t, TextureWidth, TextureHeight, Total, Column, CompleteTime, Looped, SceneToScreen(destScene), Alpha);
end;

function TDrawEngine.DrawSequenceTextureInScene(flag: Variant; t: TDETexture; CompleteTime: Double; Looped: Boolean; destScene: TDE4V; Alpha: TDEFloat): TSequenceAnimationBase;
begin
  Result := DrawSequenceTextureInScene(flag, t, t.Width, t.Height, t.Total, t.Column, CompleteTime, Looped, destScene, Alpha);
end;

function TDrawEngine.DrawSequenceTextureInScene(flag: Variant; t: TDETexture; CompleteTime: Double; Looped: Boolean; destScene: TDERect; Alpha: TDEFloat): TSequenceAnimationBase;
begin
  Result := DrawSequenceTextureInScene(flag, t, t.Width, t.Height, t.Total, t.Column, CompleteTime, Looped, TDE4V.Init(destScene, 0), Alpha);
end;

function TDrawEngine.DrawSequenceTextureInScene(flag: Variant; t: TDETexture; CompleteTime: Double; destScene: TDE4V; Alpha: TDEFloat): TSequenceAnimationBase;
begin
  Result := DrawSequenceTextureInScene(flag, t, t.Width, t.Height, t.Total, t.Column, CompleteTime, False, destScene, Alpha);
end;

function TDrawEngine.FitDrawSequenceTextureInScene(flag: Variant; t: TDETexture; CompleteTime: Double; Looped: Boolean; destScene: TDE4V; Alpha: TDEFloat): TDERect;
begin
  DrawSequenceTextureInScene(flag, t, t.Width, t.Height, t.Total, t.Column, CompleteTime, Looped, destScene, Alpha);
  Result := destScene.BoundRect;
end;

function TDrawEngine.FitDrawSequenceTextureInScene(flag: Variant; t: TDETexture; CompleteTime: Double; Looped: Boolean; destScene: TDERect; Alpha: TDEFloat): TDERect;
begin
  Result := RectFit(t.FrameRect2D, destScene);
  DrawSequenceTextureInScene(flag, t, t.Width, t.Height, t.Total, t.Column, CompleteTime, Looped, TDE4V.Init(Result, 0), Alpha);
end;

function TDrawEngine.FitDrawSequenceTextureInScene(indentEndge: Boolean; flag: Variant; t: TDETexture; CompleteTime: Double; Looped: Boolean; destScene: TDERect; Alpha: TDEFloat): TDERect;
var
  D: TDERect;
begin
  if indentEndge then
      D := RectEdge(destScene, Vec2Mul(RectSize(destScene), -0.05))
  else
      D := destScene;

  Result := RectFit(t.FrameRect2D, D);
  DrawSequenceTextureInScene(flag, t, t.Width, t.Height, t.Total, t.Column, CompleteTime, Looped, TDE4V.Init(Result, 0), Alpha);
end;

procedure TDrawEngine.DrawSequenceTextureInScene(SA: TSequenceAnimationBase; destScene: TDE4V; Alpha: TDEFloat);
begin
  DrawSequenceTexture(SA, SceneToScreen(destScene), Alpha);
end;

function TDrawEngine.CreateParticles: TParticles;
begin
  Result := TParticles.Create(Self);
  Result.Ptr_QueueStruct__ := FParticles_Pool.Add(Result);
end;

function TDrawEngine.CreateParticles(stream: TCore_Stream): TParticles;
begin
  Result := TParticles.Create(Self);
  Result.LoadFromStream(stream);
  Result.Ptr_QueueStruct__ := FParticles_Pool.Add(Result);
end;

procedure TDrawEngine.DeleteParticles(p: TParticles);
begin
  if p.Owner = Self then
      p.Owner := nil;
  if p.Ptr_QueueStruct__ = nil then
      exit;
  p.Ptr_QueueStruct__^.Data := nil;
  FParticles_Pool.Remove_P(p.Ptr_QueueStruct__);
  p.Ptr_QueueStruct__ := nil;
end;

procedure TDrawEngine.FreeAndDeleteParticles(p: TParticles);
begin
  if p.Owner = Self then
      p.Owner := nil;
  if p.Ptr_QueueStruct__ = nil then
      exit;
  FParticles_Pool.Remove_P(p.Ptr_QueueStruct__);
end;

procedure TDrawEngine.ClearParticles;
begin
  FParticles_Pool.Clear;
end;

function TDrawEngine.TotalParticleData: NativeInt;
begin
  Result := 0;
  if FParticles_Pool.Num > 0 then
    with FParticles_Pool.repeat_ do
      repeat
          inc(Result, Queue^.Data.Particle_Data_Buffer.Num);
      until not Next;
end;

function TDrawEngine.ParticleCount: Integer;
begin
  Result := FParticles_Pool.Num;
end;

procedure TDrawEngine.DrawParticle(Particle: TParticles; DestScreen: TDEVec);
var
  i: Integer;
begin
  { share particle }
  if (Particle.Owner <> Self) then
    begin
      if Particle.Owner <> nil then
          Particle.Owner.DeleteParticles(Particle);
      DeleteParticles(Particle);
      Particle.Owner := Self;
      Particle.Ptr_QueueStruct__ := FParticles_Pool.Add(Particle);
    end;

  Particle.Owner := Self;
  Particle.LastDrawPosition := DestScreen;

  if Particle.Visible then
    begin
      try
        if Particle.Particle_Data_Buffer.Num > 0 then
          with Particle.Particle_Data_Buffer.repeat_ do
            repeat
                DrawSequenceTexture(Queue^.Data.Source,
                TDE4V.Init(Queue^.Data.Position, Queue^.Data.radius * 2, Queue^.Data.radius * 2, Queue^.Data.Angle),
                Queue^.Data.Alpha);
            until not Next;
      except
      end;
    end;
end;

procedure TDrawEngine.DrawParticle(Particle: TParticles);
begin
  DrawParticle(Particle, DEVec(0, 0));
end;

procedure TDrawEngine.DrawParticleInScene(Particle: TParticles; destScene: TDEVec);
begin
  DrawParticle(Particle, SceneToScreen(destScene));
end;

procedure TDrawEngine.DrawParticleInScene(Particle: TParticles);
begin
  DrawParticle(Particle, SceneToScreen(DEVec(0, 0)));
end;

function TDrawEngine.GetTexture(TextureName: SystemString): TDETexture;
begin
  Result := FTextureLibrary[TextureName] as TDETexture;
  if Result = nil then
    begin
      if Assigned(FOnGetTexture) then
          FOnGetTexture(TextureName, Result);
      if Result <> nil then
        begin
          Result.Name := TextureName;
          FTextureLibrary.Add(TextureName, Result);
        end;
    end;
  if Result = nil then
      PostScrollText(10, 'no exists Texture ' + TextureName, 12, DEColor(1, 0.5, 0.5, 1));
end;

function TDrawEngine.GetTextureName(t: TCore_Object): SystemString;
begin
  if t is TDETexture then
      Result := TDETexture(t).Name
  else
      Result := FTextureLibrary.GetObjAsName(t);
end;

class function TDrawEngine.NewTexture: TDETexture;
begin
  Result := DefaultTextureClass.Create;
end;

procedure TDrawEngine.PrepareTextureOutputState;
var
  bakScale: TDEFloat;
  bakOffset: TDEVec;
  r: TDERect;

  rl: TRectPacking;
  i: Integer;
  ptex: PTextureOutputState;
  pr: PRectPackData;
begin
  bakScale := Scale;
  bakOffset := Offset;
  try
    rl := TRectPacking.Create;

    for i := Low(FPictureFlushInfo) to High(FPictureFlushInfo) do
      begin
        ptex := @(FPictureFlushInfo[i]);
        if not rl.Data2Exists(ptex^.Source) then
          begin
            if ptex^.Source is TMRaster then
                rl.Add(ptex, ptex^.Source, ptex^.SourceRect.BoundRect);
          end;
      end;
    rl.Build();

    r := RectFit(DERect(0, 0, rl.MaxWidth + 4, rl.MaxHeight + 4), FTextureOutputStateBox);
    Scale := RectWidth(r) / rl.MaxWidth;
    Offset := r[0];

    FillBox(FTextureOutputStateBox, DEColor(0, 0, 0, 0.95));

    for i := 0 to rl.Count - 1 do
      begin
        pr := rl[i];
        ptex := pr^.Data1;
        DrawPictureInScene(ptex^.Source, ptex^.SourceRect.BoundRect, TDE4V.Init(pr^.Rect, 0), 0.5);
      end;
    DrawText('Texture:' + umlIntToStr(rl.Count).Text + ' Area:' + umlIntToStr(Round(rl.MaxWidth)).Text + ' x ' + umlIntToStr(Round(rl.MaxHeight)).Text,
      10, DEColor(1, 1, 1, 1), r[0]);
    disposeObject(rl);
  except
  end;
  Scale := bakScale;
  Offset := bakOffset;
end;

procedure TDrawEngine.PrepareFlush(Seg_Info: TDSegmentionText_Draw_Info);
var
  lastTime: TTimeTick;
  i: Integer;
  abs_vec, lt_pt, rt_pt, rb_pt, lb_pt, siz: TDEVec;
  last_draw_info_box, r: TDERect;
  st: TScroll_Text_Data_Source;
  SA: TSequenceAnimationBase;
begin
  lastTime := GetTimeTick;
  inc(FPerformaceCounter);

  DoFlush;

  FLast_Draw_Info := 'resolution: ' + umlIntToStr(Round(Width)).Text + ' * ' + umlIntToStr(Round(Height)).Text;
  if Round(FrameCounterOfPerSec) > 0 then
      FLast_Draw_Info := FLast_Draw_Info + ' fps: ' + umlIntToStr(Round(FrameCounterOfPerSec)).Text + ' pipe: ' + umlIntToStr(Round(CommandCounterOfPerSec)).Text;
  FLast_Draw_Info := FLast_Draw_Info + FFPS_Addional_Info;

  siz := DEVec(0, 0);
  if voFPS in FViewOptions then
      siz := GetTextSize(FLast_Draw_Info, FFPSFontSize);

  last_draw_info_box[0] := FFPS_Info_Offset;
  last_draw_info_box[1] := Vec2Add(last_draw_info_box[0], siz);

  try
    abs_vec := DEVec(Abs(FScroll_Text_Offset[0]), Abs(FScroll_Text_Offset[1]));
    lt_pt := DEVec(abs_vec[0], abs_vec[1] + last_draw_info_box[1, 1]);
    rt_pt := DEVec(Width - abs_vec[0], abs_vec[1] + last_draw_info_box[1, 1]);
    rb_pt := DEVec(Width - abs_vec[0], Height - abs_vec[1]);
    lb_pt := DEVec(abs_vec[0], Height - abs_vec[1]);

    if FScroll_Text_Pool.Num > 0 then
      begin
        if FScroll_Text_Direction in [stdLT, stdRT] then
          begin
            with FScroll_Text_Pool.repeat_ do
              repeat
                st := Queue^.Data;
                siz := GetTextSize(st.Text, st.TextSize);
                if st.LifeTime > 0 then
                  begin
                    case FScroll_Text_Direction of
                      stdLT:
                        begin
                          r[0] := lt_pt;
                          r[1] := Vec2Add(r[0], siz);
                          lt_pt[1] := lt_pt[1] + siz[1];
                          Draw_BK_Text_L(st.Text, st.TextSize, r, st.TextColor, st.BKColor, False, Seg_Info);
                        end;
                      stdRT:
                        begin
                          r[0] := DEVec(rt_pt[0] - siz[0], rt_pt[1]);
                          r[1] := Vec2Add(r[0], siz);
                          rt_pt[1] := rt_pt[1] + siz[1];
                          Draw_BK_Text_R(st.Text, st.TextSize, r, st.TextColor, st.BKColor, False, Seg_Info);
                        end;
                    end;
                  end;
              until not Next;
          end
        else if FScroll_Text_Direction in [stdLB, stdRB] then
          begin
            with FScroll_Text_Pool.Invert_Repeat_ do
              repeat
                st := Queue^.Data;
                siz := GetTextSize(st.Text, st.TextSize);
                if st.LifeTime > 0 then
                  begin
                    case FScroll_Text_Direction of
                      stdRB:
                        begin
                          r[0] := Vec2Sub(rb_pt, siz);
                          r[1] := Vec2Add(r[0], siz);
                          rb_pt[1] := rb_pt[1] - siz[1];
                          Draw_BK_Text_R(st.Text, st.TextSize, r, st.TextColor, st.BKColor, False, Seg_Info);
                        end;
                      stdLB:
                        begin
                          r[0] := DEVec(lb_pt[0], lb_pt[1] - siz[1]);
                          r[1] := Vec2Add(r[0], siz);
                          lb_pt[1] := lb_pt[1] - siz[1];
                          Draw_BK_Text_L(st.Text, st.TextSize, r, st.TextColor, st.BKColor, False, Seg_Info);
                        end;
                    end;
                  end;
              until not Prev;
          end;
      end;
  except
  end;

  try
    if FUI_Pool.Num > 0 then
      with FUI_Pool.repeat_ do
        repeat
          if Queue^.Data.Visibled then
              Queue^.Data.DoDraw;
        until not Next;
  except
  end;

  if voEdge in FViewOptions then
    begin
      FDrawCommand.SetLineWidth(FScreenFrameSize);
      FDrawCommand.DrawRect(MakeRect(1, 1, Width - 1, Height - 1), 0, FScreenFrameColor);
    end;

  if voFPS in FViewOptions then
    begin
      DrawText(FLast_Draw_Info, FFPSFontSize, last_draw_info_box, FFPSFontColor, False, Seg_Info);
    end;

  if lastTime - FLastPerformaceTime > 1000 then
    begin
      FFrameCounterOfPerSec := FPerformaceCounter / ((lastTime - FLastPerformaceTime) / 1000);
      FCommandCounterOfPerSec := FCommandCounter / ((lastTime - FLastPerformaceTime) / 1000);
      FLastPerformaceTime := lastTime;
      FPerformaceCounter := 0;
      FCommandCounter := 0;
    end;

  if FSequence_Animation_Pool.Num > 0 then
    begin
      FSequence_Animation_Pool.Free_Recycle_Pool;
      with FSequence_Animation_Pool.repeat_ do
        repeat
          SA := Queue^.Data;
          if not SA.Last_Draw_Is_Used then
              FSequence_Animation_Pool.Push_To_Recycle_Pool(Queue);
        until not Next;
      FSequence_Animation_Pool.Free_Recycle_Pool;
    end;

  if voPictureState in FViewOptions then
      PrepareTextureOutputState;
end;

procedure TDrawEngine.PrepareFlush;
begin
  PrepareFlush(nil);
end;

procedure TDrawEngine.ClearFlush;
begin
  FDrawCommand.Clear(True);
  FDrawExecute.Clear;
  SetLength(FPictureFlushInfo, 0);
end;

procedure TDrawEngine.Flush;
begin
  Flush(True, nil);
end;

procedure TDrawEngine.Flush(Seg_Info: TDSegmentionText_Draw_Info);
begin
  Flush(True, Seg_Info);
end;

procedure TDrawEngine.Flush(Prepare: Boolean);
begin
  Flush(Prepare, nil);
end;

procedure TDrawEngine.Flush(Prepare: Boolean; Seg_Info: TDSegmentionText_Draw_Info);
begin
  try
    FDrawCommand.BuildTextureOutputState(FPictureFlushInfo);

    if Prepare then
        PrepareFlush(Seg_Info);

    if FDrawInterface <> nil then
      begin
        FDrawExecute.Clear;
        FDrawExecute.PickQueue(FDrawCommand);
        FCommandCounter := FCommandCounter + length(FDrawExecute.Command_Buffer);
        FDrawExecute.Execute(FDrawInterface);
        FDrawExecute.Clear;
      end
    else
        ClearFlush;
  except
  end;
end;

procedure TDrawEngine.CopyFlushTo(Dst: TDrawExecute);
begin
  FDrawCommand.BuildTextureOutputState(FPictureFlushInfo);
  Dst.PickQueue(FDrawCommand);
  FCommandCounter := FCommandCounter + length(Dst.Command_Buffer);
end;

procedure TDrawEngine.Progress(deltaTime: Double);
var
  st: TScroll_Text_Data_Source;
  p: TParticles;
begin
  if FSequence_Animation_Pool.Num > 0 then
    with FSequence_Animation_Pool.repeat_ do
      repeat
        Queue^.Data.Progress(deltaTime);
        Queue^.Data.Last_Draw_Is_Used := False;
      until not Next;

  if FScroll_Text_Pool.Num > 0 then
    begin
      FScroll_Text_Pool.Free_Recycle_Pool;
      with FScroll_Text_Pool.repeat_ do
        repeat
          st := Queue^.Data;
          if not st.Forever then
            begin
              if st.LifeTime - deltaTime < 0 then
                begin
                  FScroll_Text_Pool.Push_To_Recycle_Pool(Queue);
                end
              else
                begin
                  if (deltaTime > 0) and (st.LifeTime < 1.0 + deltaTime) then
                    begin
                      st.TextColor[3] := MaxF(0, st.TextColor[3] - deltaTime);
                      st.BKColor[3] := MaxF(0, st.BKColor[3] - deltaTime);
                    end;
                  st.LifeTime := st.LifeTime - deltaTime;
                end;
            end;
        until not Next;
      FScroll_Text_Pool.Free_Recycle_Pool;
    end;

  if FParticles_Pool.Num > 0 then
    begin
      FParticles_Pool.Free_Recycle_Pool;
      with FParticles_Pool.repeat_ do
        repeat
          p := Queue^.Data;
          p.Progress(deltaTime);

          if (p.NoEnabledAutoFree) and (p.Owner = Self) and (((not p.Enabled) and (p.Visible) and (p.VisibledParticle = 0)) or
            ((not p.Enabled) and (not p.Visible))) then
            begin
              p.Owner := nil;
              FParticles_Pool.Push_To_Recycle_Pool(Queue);
            end;
        until not Next;
      FParticles_Pool.Free_Recycle_Pool;
    end;

  FLastDeltaTime := deltaTime;
  FLastNewTime := FLastNewTime + FLastDeltaTime;

  FPostProgress.Progress(deltaTime);
end;

function TDrawEngine.Progress(): Double;
begin
  FCadencerEng.Progress();
  Result := FLastDeltaTime;
end;

procedure TDrawEngine.SetDrawInterfaceAsDefault;
begin
  DrawInterface := FRasterization;
end;

{ Clip lives in the command queue, so it takes effect in draw order together
  with the primitives it is meant to bound. }

procedure TDrawEngine.PushClip(const r: TDERect);
begin
  FDrawCommand.PushClip(r);
end;

procedure TDrawEngine.PushClip(x0, y0, x1, y1: TDEFloat);
var
  r: TDERect;
begin
  r[0, 0] := x0;
  r[0, 1] := y0;
  r[1, 0] := x1;
  r[1, 1] := y1;
  FDrawCommand.PushClip(r);
end;

procedure TDrawEngine.PopClip;
begin
  FDrawCommand.PopClip;
end;

procedure TDrawEngine.ResetClip;
begin
  FDrawCommand.ResetClip;
end;

function TRasterHelper_.GetDrawEngine: TDrawEngine;
begin
  Result := TDrawEngine(DrawEngineMap);
end;

constructor TBox_Instance_Tool<T_>.Create(XBox_, YBox_: Integer);
var
  i, x, y: Integer;
begin
  inherited Create;
  FXBox := XBox_;
  FYBox := YBox_;
  SetLength(Matrix, FYBox, FXBox);
  SetLength(Buffer, FYBox * FXBox);
  i := 0;

  for y := 0 to FYBox - 1 do
    for x := 0 to FXBox - 1 do
      begin
        Matrix[y, x].box := RectV2(0, 0, 1, 1);
        FillChar(Matrix[y, x].Instance, SizeOf(T_), 0); // FPC 3.2.2 rejects nil for an anonymous generic field
        Buffer[i] := @Matrix[y, x];
        inc(i);
      end;
end;

destructor TBox_Instance_Tool<T_>.Destroy;
begin
  SetLength(Matrix, 0, 0);
  inherited Destroy;
end;

procedure TBox_Instance_Tool<T_>.Reset(XBox_, YBox_: Integer; reset_Instance_: Boolean);
var
  swap_buff: TBox_Instance_Array;
  i, x, y: Integer;
begin
  SetLength(swap_buff, FYBox * FXBox);
  i := 0;
  for y := 0 to FYBox - 1 do
    for x := 0 to FXBox - 1 do
      begin
        swap_buff[i] := Matrix[y, x];
        inc(i);
      end;

  FXBox := XBox_;
  FYBox := YBox_;
  SetLength(Matrix, FYBox, FXBox);
  SetLength(Buffer, FYBox * FXBox);
  i := 0;
  for y := 0 to FYBox - 1 do
    for x := 0 to FXBox - 1 do
      begin
        if i < length(swap_buff) then
          begin
            Matrix[y, x] := swap_buff[i];
            if reset_Instance_ then
                FillChar(Matrix[y, x].Instance, SizeOf(T_), 0); // FPC 3.2.2 rejects nil for an anonymous generic field
          end
        else
          begin
            Matrix[y, x].box := RectV2(0, 0, 1, 1);
            FillChar(Matrix[y, x].Instance, SizeOf(T_), 0); // FPC 3.2.2 rejects nil for an anonymous generic field
          end;
        Buffer[i] := @Matrix[y, x];
        inc(i);
      end;
end;

procedure TBox_Instance_Tool<T_>.Reset(Instance: T_);
var
  x, y: Integer;
begin
  for y := 0 to FYBox - 1 do
    for x := 0 to FXBox - 1 do
      if Matrix[y, x].Instance = Instance then
          FillChar(Matrix[y, x].Instance, SizeOf(T_), 0); // FPC 3.2.2 rejects nil for an anonymous generic field
end;

procedure TBox_Instance_Tool<T_>.Reset;
var
  x, y: Integer;
begin
  for y := 0 to FYBox - 1 do
    for x := 0 to FXBox - 1 do
        FillChar(Matrix[y, x].Instance, SizeOf(T_), 0); // FPC 3.2.2 rejects nil for an anonymous generic field
end;

procedure TBox_Instance_Tool<T_>.Resize(Width, Height: TGeoFloat);
var
  x, y: Integer;
  siz: TVec2;
  r: TRectV2;
begin
  siz := Vec2(Width / FXBox, Height / FYBox);
  for y := 0 to FYBox - 1 do
    for x := 0 to FXBox - 1 do
      begin
        r[0] := Vec2Mul(siz, Vec2(x, y));
        r[1] := Vec2Add(r[0], siz);
        Matrix[y, x].box := RectEdge(r, -1);
      end;
end;

initialization

DefaultTextureClass := TDETexture;
EnginePool := TDrawEnginePool.Create;
TexturePool := TDETexture_Pool.Create;
FontPool := TFontRasterPool.Create(True);

SetLength(Null_Segmention_Text, 0, 0);
Segmention_Text_Cache_Pool := TDArraySegmentionText_Cache_Pool.Create($FFFF, Null_Segmention_Text);

Hooked_OnCheckThreadSynchronize := Z.Core.OnCheckThreadSynchronize;
Z.Core.OnCheckThreadSynchronize := DoCheckThreadSynchronize;
Draw_Engine_Auto_Hook_Check_Thread := False;

finalization

Z.Core.OnCheckThreadSynchronize := Hooked_OnCheckThreadSynchronize;

if EnginePool <> nil then
  begin
    disposeObject(EnginePool);
    EnginePool := nil;
  end;

disposeObject(FontPool);
FontPool := nil;

disposeObject(TexturePool);
TexturePool := nil;

disposeObject(Segmention_Text_Cache_Pool);
Segmention_Text_Cache_Pool := nil;

end.
