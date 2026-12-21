{ ****************************************************************************** }
{ * Z.DrawEngine.ScriptChart                                                 * }
{ * Node-expression diagrams (flowchart / user flow / block diagram) for       * }
{ * Z.DrawEngine, driven by a compact mermaid-like script plus an optional     * }
{ * data table.                                                                * }
{ *                                                                           * }
{ * The unit owns four stages:                                                 * }
{ *   1. Script parsing   - a line oriented mermaid subset into nodes, edges   * }
{ *                         and subgraph groups; unknown constructs are        * }
{ *                         reported as warnings instead of being ignored.     * }
{ *   2. Data binding     - an optional TChartDataTable supplies labels,       * }
{ *                         shapes, colours and edges keyed by node id.        * }
{ *   3. Layout           - cycle breaking, longest-path ranking, barycenter   * }
{ *                         ordering, layered cross placement and orthogonal   * }
{ *                         or curved edge routing with per-face slots.        * }
{ *   4. Rendering        - shapes, arrow heads, edge chips, group boxes and   * }
{ *                         labels through TChartCanvas, so the very same      * }
{ *                         description paints in screen pixels (ccmScreen)    * }
{ *                         or in world units (ccmScene) and follows the       * }
{ *                         camera without any change to the script.           * }
{ *                                                                           * }
{ * The script is the source of truth for topology. Render() re-parses it on   * }
{ * every call; node/edge objects are meant for inspection and hit testing,    * }
{ * not for mutation.                                                         * }
{ ****************************************************************************** }
{ ****************************************************************************** }
unit Z.DrawEngine.ScriptChart;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Classes, StrUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data;

type
  { Diagram dialect. The header keyword selects layout defaults; every kind
    shares the same node/edge model, so a script can be re-labelled freely. }
  TScriptChartKind = (sckFlowchart, sckUserFlow, sckBlock);

  TScriptChartDirection = (scdTopDown, scdBottomUp, scdLeftRight, scdRightLeft);

  { Node silhouettes. snsRect is the mermaid default, snsRound is used by
    user flow diagrams, the rest map to the familiar bracket forms. snsCylinder
    is mermaid's database form, written [(name)]; it is appended last so the
    ordinals of the older shapes keep their stored meaning. }
  TScriptChartNodeShape = (snsRect, snsRound, snsStadium, snsCircle, snsDiamond,
    snsHexagon, snsParallelogram, snsSubroutine, snsCylinder);

  TScriptChartEdgeStyle = (sesSolid, sesThick, sesDotted);

  { serCurve is a cubic bezier that leaves and enters along the face normal,
    serElbow is an orthogonal three-segment route, serStraight cuts a direct
    line between the two boundaries. }
  TScriptChartEdgeRoute = (serStraight, serCurve, serElbow);

  { Which side of a node rectangle an edge touches. Slots distribute several
    edges that share one face so they do not collapse onto a single point. }
  TSCEdgeFace = (sefTop, sefBottom, sefLeft, sefRight);

  TScriptChartNode = class;
  TScriptChartEdge = class;
  TScriptChartGroup = class;

  TScriptChartNodeArray = array of TScriptChartNode;
  TScriptChartEdgeArray = array of TScriptChartEdge;
  TScriptChartGroupArray = array of TScriptChartGroup;
  TScriptChartStringArray = array of SystemString;
  TScriptChartIntArray = array of Integer;
  { A "layer" is a rank band of nodes. It is an alias, not a second array type:
    Delphi uses name equivalence for arrays, so a separately declared
    `array of TScriptChartNode` would be incompatible with TScriptChartNodeArray
    while FPC accepts the assignment structurally. Aliasing keeps both names and
    both compilers happy. }
  TScriptChartNodeLayer = TScriptChartNodeArray;
  TScriptChartLayers = array of TScriptChartNodeLayer;

  { Visual language for diagrams. Presets borrow the chart themes so a diagram
    placed next to a chart on the same surface matches its palette. }
  TScriptChartTheme = class(TCore_Object_Intermediate)
  public
    Name: SystemString;

    Background: TDEColor;

    NodeFill: TDEColor;
    NodeStroke: TDEColor;
    NodeText: TDEColor;
    NodeStrokeWidth: Double;

    EdgeColor: TDEColor;
    EdgeWidth: Double;
    EdgeLabelColor: TDEColor;
    EdgeLabelBackground: TDEColor;

    { Auxiliary text: node notes and the chart caption. Muted on purpose so it
      never competes with the label. }
    NoteText: TDEColor;
    NoteBackground: TDEColor;

    GroupText: TDEColor;
    GroupStrokeWidth: Double;
    GroupFillAlpha: Double;

    { Node label font size in design units (design unit == pixel at this size). }
    FontSize: Double;
    CornerRadius: Double;

    { Twelve accent colours used for group boxes and node tinting. }
    Palette: TArrayTDEColor;

    constructor Create; virtual;
    procedure Assign(Source: TScriptChartTheme); virtual;

    function Color(const Index: Integer): TDEColor;

    class function Light: TScriptChartTheme; static;
    class function Dark: TScriptChartTheme; static;
    class function Blueprint: TScriptChartTheme; static;
    class function Paper: TScriptChartTheme; static;
    class function Learn: TScriptChartTheme; static;
    class function Preset(const AName: SystemString): TScriptChartTheme; static;

    { Maps an existing chart theme onto the diagram vocabulary. A host that
      adapts its own palettes builds a TChartTheme first and passes it here, so
      diagrams and charts cannot drift apart when the host invents new names. }
    class function FromChartTheme(const ATheme: TChartTheme): TScriptChartTheme; static;
  end;

  { One diagram vertex. Geometry fields are in design units, i.e. pixels at
    Theme.FontSize; Render maps them into the requested coordinate mode. }
  TScriptChartNode = class(TCore_Object_Intermediate)
  public
    ID: SystemString;
    Index: Integer;
    { Raw label from the script or from the data table. Empty means "show ID". }
    LabelText: SystemString;
    LabelExplicit: Boolean;
    { Wrapped label with LF between visual lines, produced during layout. }
    TextBlock: SystemString;

    { Auxiliary explanation drawn as a second, smaller text block inside the
      node. Fed by "note <id> ..." statements or by the data table note
      column. Unlike LabelText it never replaces the label. }
    NoteText: SystemString;
    NoteExplicit: Boolean;
    NoteLines: TScriptChartStringArray;
    NoteW, NoteH: Double;
    NoteRect: TRectV2;

    { Preferred position inside its rank band. Only used when Ordering asks
      for it; HasOrderKey separates "no hint" from a hint of 0. }
    OrderKey: Double;
    HasOrderKey: Boolean;

    { Row of the bound data table this node was filled from, -1 when the node
      only exists in the script. A UI can use it to jump from a clicked box to
      the record behind it. }
    DataRow: Integer;

    Shape: TScriptChartNodeShape;
    ShapeExplicit: Boolean;
    GroupID: SystemString;
    Group: TScriptChartGroup;

    FillColor: TDEColor;
    StrokeColor: TDEColor;
    TextColor: TDEColor;
    FillExplicit: Boolean;
    StrokeExplicit: Boolean;
    TextExplicit: Boolean;

    TextLines: TScriptChartStringArray;
    TextW, TextH: Double;
    SizeW, SizeH: Double;

    Rank, Order: Integer;
    CrossPos, MainPos: Double;
    Rect: TRectV2;

    Visible: Boolean;

    constructor Create; virtual;
    { Display label: the explicit label, otherwise the node id. }
    function DisplayLabel: SystemString;
  end;

  { One directed (or undirected) connector. Points and label anchor are design
    coordinates produced by routing. }
  TScriptChartEdge = class(TCore_Object_Intermediate)
  public
    Source: TScriptChartNode;
    Target: TScriptChartNode;
    LabelText: SystemString;
    Style: TScriptChartEdgeStyle;
    HasArrow: Boolean;
    Bidirectional: Boolean;
    Color: TDEColor;
    ColorExplicit: Boolean;

    { Layout state. LayoutReversed marks a back edge that was flipped only to
      break a cycle; drawing still follows Source -> Target. BackRouted means
      the edge was sent around the outside of the diagram instead of through
      the layered area. }
    LayoutReversed: Boolean;
    BackRouted: Boolean;
    SrcFace, DstFace: TSCEdgeFace;
    SrcSlot, DstSlot: Double;

    Points: TArrayVec2;
    StartDir, EndDir: TVec2;
    LabelPoint: TVec2;
    Visible: Boolean;

    constructor Create; virtual;
  end;

  { A subgraph / group box. Rect is computed from member nodes and nested
    groups; Depth drives painting order (outer boxes first). }
  TScriptChartGroup = class(TCore_Object_Intermediate)
  public
    ID: SystemString;
    Title: SystemString;
    Depth: Integer;
    ColorIndex: Integer;
    Parent: TScriptChartGroup;
    Rect: TRectV2;
    HasRect: Boolean;

    constructor Create; virtual;
    function DisplayTitle: SystemString;
  end;

  TScriptChartLayoutInfo = record
    ContentRect: TRectV2;
    RenderRect: TRectV2;
    FitScale: Double;
    Clipped: Boolean;
  end;

  { Ordering strategy for nodes that share a rank band. }
  TScriptChartOrdering = (scoAuto, scoDeclaration, scoData);

  { Hit test result. Kind = spkNone means nothing was hit. DesignPoint is the
    queried point converted into design units, Distance is in design units and
    is 0 when the point lies inside a node or group box. Node wins over Edge
    wins over Group, and among nodes the one painted last (top most) wins. }
  TScriptChartPickKind = (spkNone, spkNode, spkGroup, spkEdge);

  TScriptChartPick = record
    Kind: TScriptChartPickKind;
    Node: TScriptChartNode;
    Group: TScriptChartGroup;
    Edge: TScriptChartEdge;
    DesignPoint: TVec2;
    Distance: Double;
    function Hit: Boolean;
  end;

  { A short label item that is drawn on top of a node or inside the chart
    frame: the pickable geometry and its caption travel together so a UI can
    show a tooltip without re-deriving anything. }
  TScriptChartAnnotation = record
    Node: TScriptChartNode;
    Text: SystemString;
    Rect: TRectV2;
  end;


  TScriptChart = class(TCore_Object_Intermediate)
  private
    FScript: SystemString;
    FData: TChartDataTable;
    FTheme: TScriptChartTheme;

    FNodes: TScriptChartNodeArray;
    FEdges: TScriptChartEdgeArray;
    FGroups: TScriptChartGroupArray;
    FGroupStack: TScriptChartGroupArray;
    FCurrentGroup: TScriptChartGroup;

    FKind: TScriptChartKind;
    FKindUserSet: Boolean;
    FDirection: TScriptChartDirection;
    FDirectionUserSet: Boolean;
    FRoute: TScriptChartEdgeRoute;
    FRouteUserSet: Boolean;
    FDefaultShape: TScriptChartNodeShape;

    FNodeGap: Double;
    FRankGap: Double;
    FPaddingX: Double;
    FPaddingY: Double;
    FMinNodeWidth: Double;
    FMinNodeHeight: Double;
    FMaxLabelWidth: Double;
    FContentMargin: Double;

    FAutoFit: Boolean;
    FMaxFitScale: Double;
    FMinFontSize: Double;
    FFitMargin: Double;
    FDrawBackground: Boolean;
    FDrawGroupBoxes: Boolean;

    FImportDataEdges: Boolean;
    FDataOverridesScript: Boolean;

    FOrdering: TScriptChartOrdering;
    FOrderSweeps: Integer;
    FEdgePickTolerance: Double;
    FChartNote: SystemString;
    FChartNoteFromScript: Boolean;
    { Chart caption measured during Render: the block, its mode font size and
      the strip it reserved at the bottom of the frame. }
    FNoteCaptionBlock: SystemString;
    FNoteCaptionSize: Double;
    FNoteCaptionPad: Double;
    FNoteCaptionW: Double;
    FNoteCaptionH: Double;
    FNoteCaptionRect: TRectV2;
    FShowChartNote: Boolean;
    FLastCrossings: Integer;
    FLastPick: TScriptChartPick;

    FWarningList: TCore_StringList;
    FPendingNotes: TCore_StringList;
    FLastError: SystemString;
    FLastDiagnostics: SystemString;
    FLastLayout: TScriptChartLayoutInfo;
    FLastMode: TChartCoordMode;
    FRenderCount: Integer;
    FClipped: Boolean;

    FLayers: TScriptChartLayers;
    FPreds, FSuccs: array of TScriptChartIntArray;
    FRankCount: Integer;
    FContentBounds: TRectV2;

    FDesignToModeScale: Double;
    FDesignToModeOrigin: TVec2;

    procedure SetScript(const Value: SystemString);
    procedure SetDirection(const Value: TScriptChartDirection);
    procedure SetRoute(const Value: TScriptChartEdgeRoute);

    procedure ClearGraph;
    procedure AddWarning(const LineNo: Integer; const Msg: SystemString);
    procedure SetError(const LineNo: Integer; const Msg: SystemString);

    function EnsureNode(const ID: SystemString): TScriptChartNode;
    function EnsureGroup(const ID, Title: SystemString): TScriptChartGroup;
    function FindNode(const ID: SystemString): TScriptChartNode;
    function FindEdge(const S, T: TScriptChartNode): TScriptChartEdge;
    function FindGroup(const ID: SystemString): TScriptChartGroup;
    function AddEdge(const S, T: TScriptChartNode; const AStyle: TScriptChartEdgeStyle;
      const AHasArrow, ABidirectional: Boolean;
      const ALabel: SystemString): TScriptChartEdge;

    function ParseScript: Boolean;
    function ParseHeaderLine(const Line: SystemString): Boolean;
    function ParseStatement(const S: SystemString; const LineNo: Integer): Boolean;
    function ParseSubgraphLine(const S: SystemString; const LineNo: Integer): Boolean;
    { "note" lines: "note <id> text" (node note) or "note text" (chart caption).
      Node notes are queued and applied once the whole script is read, so they
      can appear before the node they describe. }
    function ParseNoteLine(const Line: SystemString; const LineNo: Integer;
      var ChartNote: SystemString): Boolean;
    procedure ApplyPendingNotes;
    { Strips the markup that assistants put in labels (<b>, <br/>, span ...)
      once the whole script is read. }
    procedure NormalizeAllLabels;

    procedure ApplyDataBinding;
    procedure ApplyNodeData(const N: TScriptChartNode);
    procedure ImportEdgesFromData;
    function FindDataColumn(const Names: array of SystemString): TChartColumn;
    function NodeDataRow(const N: TScriptChartNode;
      const IDCol: TChartColumn): Integer;

    procedure MeasureNode(const Canvas: TChartCanvas; const N: TScriptChartNode);
    function WrapLabel(const Canvas: TChartCanvas; const AText: SystemString;
      const AFontSize, AMaxWidth: Double): TScriptChartStringArray;

    procedure DoLayout(const Canvas: TChartCanvas);
    procedure BuildRanks;
    procedure BuildLayers;
    procedure SweepLayer(const LayerIdx: Integer; const UseSuccs: Boolean);
    procedure OrderLayers;
    procedure AssignPositions;
    procedure BuildGroupRects;
    procedure RouteEdges;
    procedure RouteOneEdge(const E: TScriptChartEdge; const EdgeIndex: Integer);
    { Moves a label off its edge midpoint when that midpoint lies inside a node
      the edge merely passes over, which is what a rank-skipping edge does. }
    procedure RefineLabelPoint(const E: TScriptChartEdge);
    procedure ComputeContentBounds;

    function EffectiveFill(const N: TScriptChartNode): TDEColor;
    function EffectiveStroke(const N: TScriptChartNode): TDEColor;
    function EffectiveText(const N: TScriptChartNode): TDEColor;
    function EffectiveEdgeColor(const E: TScriptChartEdge): TDEColor;
    function GroupColorOf(const G: TScriptChartGroup): TDEColor;

    function MapPoint(const P: TVec2): TVec2;
    function MapRect(const R: TRectV2): TRectV2;
    procedure ApplyOrderKeys;
    procedure PaintGroupBoxes(const Canvas: TChartCanvas; const K: Double);
    procedure PaintGroupTitles(const Canvas: TChartCanvas; const K: Double);
    procedure DrawEdges(const Canvas: TChartCanvas; const K: Double);
    procedure DrawNodeShape(const Canvas: TChartCanvas; const N: TScriptChartNode;
      const K: Double);
    procedure DrawNodes(const Canvas: TChartCanvas; const K: Double);
    procedure DrawEdgeLabels(const Canvas: TChartCanvas; const K: Double);
    procedure DrawChartNote(const Canvas: TChartCanvas; const Frame: TRectV2; const K: Double);
    function PrepareChartNote(const Canvas: TChartCanvas; const Frame: TRectV2;
      const AMode: TChartCoordMode): Double;
    function ModeTextSize(const Canvas: TChartCanvas; const Text: SystemString;
      const Size: Double): TVec2;
    function ModeWrap(const Canvas: TChartCanvas; const Text: SystemString;
      const Size, MaxW: Double): TScriptChartStringArray;
    procedure DrawArrowHead(const Canvas: TChartCanvas; const Tip: TVec2;
      const Dir: TVec2; const K: Double; const AColor: TDEColor);
    procedure StrokeDashed(const Canvas: TChartCanvas; const Pts: TArrayVec2;
      const Color: TDEColor; const Width, Dash, Gap: Double);

    function BuildDiagnostics: SystemString;
  public
    constructor Create; virtual;
    destructor Destroy; override;

    { ---- input -------------------------------------------------------- }
    property Script: SystemString read FScript write SetScript;
    property Data: TChartDataTable read FData;
    function LoadScriptFile(const FileName: SystemString): Boolean;
    function LoadDataCSVFile(const FileName: SystemString): Boolean;
    function LoadDataCSVText(const CSVText: SystemString): Boolean;

    { ---- dialect and layout knobs -------------------------------------- }
    property Kind: TScriptChartKind read FKind write FKind;
    property Direction: TScriptChartDirection read FDirection write SetDirection;
    property Route: TScriptChartEdgeRoute read FRoute write SetRoute;

    property NodeGap: Double read FNodeGap write FNodeGap;
    property RankGap: Double read FRankGap write FRankGap;
    property PaddingX: Double read FPaddingX write FPaddingX;
    property PaddingY: Double read FPaddingY write FPaddingY;
    property MinNodeWidth: Double read FMinNodeWidth write FMinNodeWidth;
    property MinNodeHeight: Double read FMinNodeHeight write FMinNodeHeight;
    { Labels wrap at this width; the widest line drives the node width. }
    property MaxLabelWidth: Double read FMaxLabelWidth write FMaxLabelWidth;
    property ContentMargin: Double read FContentMargin write FContentMargin;

    { ---- fitting ------------------------------------------------------- }
    property AutoFit: Boolean read FAutoFit write FAutoFit;
    property MaxFitScale: Double read FMaxFitScale write FMaxFitScale;
    { Fit scale is raised when the resulting font would be too small to be
      painted by the engine (DrawText drops sizes <= 5); content is then
      clipped and LastLayout.Clipped reports it. }
    property MinFontSize: Double read FMinFontSize write FMinFontSize;
    property FitMargin: Double read FFitMargin write FFitMargin;
    property DrawBackground: Boolean read FDrawBackground write FDrawBackground;
    property DrawGroupBoxes: Boolean read FDrawGroupBoxes write FDrawGroupBoxes;

    { ---- data binding -------------------------------------------------- }
    { Import 'from'/'to' rows from Data even when the script already has
      edges; rows whose pair exists are merged, new pairs are appended. }
    property ImportDataEdges: Boolean read FImportDataEdges write FImportDataEdges;
    { When True, data labels/shapes/colours replace script supplied values. }
    property DataOverridesScript: Boolean read FDataOverridesScript write FDataOverridesScript;

    { ---- theme --------------------------------------------------------- }
    property Theme: TScriptChartTheme read FTheme;
    procedure ApplyTheme(const AName: SystemString);
    { Applies a ready-made theme into the live object instead of replacing it,
      so a host-held theme object (and any reference to it) stays valid. }
    procedure ApplyThemeObject(const ATheme: TScriptChartTheme);

    { ---- inspection ---------------------------------------------------- }
    function GetNodeCount: Integer;
    function GetEdgeCount: Integer;
    function GetGroupCount: Integer;
    function GetNode(const Index: Integer): TScriptChartNode;
    function GetEdge(const Index: Integer): TScriptChartEdge;
    function GetGroup(const Index: Integer): TScriptChartGroup;

    property NodeCount: Integer read GetNodeCount;
    property EdgeCount: Integer read GetEdgeCount;
    property GroupCount: Integer read GetGroupCount;
    property Nodes[const Index: Integer]: TScriptChartNode read GetNode;
    property Edges[const Index: Integer]: TScriptChartEdge read GetEdge;
    property Groups[const Index: Integer]: TScriptChartGroup read GetGroup;
    property NodeByName[const ID: SystemString]: TScriptChartNode read FindNode;
    function NodeRect(const ID: SystemString): TRectV2;
    function NodeAtDesignPoint(const P: TVec2): TScriptChartNode;

    { ---- picking (click / select / drag) -------------------------------- }
    { Edge hit tolerance in design units; -1 in a pick call means "use this
      property". Default is 6. }
    property EdgePickTolerance: Double read FEdgePickTolerance write FEdgePickTolerance;

    { Inverse of the fit transform that Render applied last, so a UI can turn
      pointer mode coordinates back into design units. }
    function ModeToDesign(const P: TVec2): TVec2;
    function RectToMode(const R: TRectV2): TRectV2;

    { Hit test in design units. Priority is node > edge > group; among nodes
      the last painted one wins. Distance is in design units, 0 inside a box.
      The clickable surface of a node is its whole Rect, the surface of a group
      is its box (nodes inside it win because they are tested first). }
    function PickAtDesign(const P: TVec2; const EdgeTolerance: Double = -1): TScriptChartPick;
    { Same, in mode units of the last render. AMode must equal LastMode
      otherwise the fit transform does not apply and the pick misses. }
    function PickAtMode(const P: TVec2; const AMode: TChartCoordMode;
      const EdgeTolerance: Double = -1): TScriptChartPick;
    { Same, in engine/screen coordinates. In scene mode the engine's camera
      (Scale / Offset) is applied first, then the design transform. }
    function PickAtScreen(const AEngine: TDrawEngine; const P: TVec2;
      const EdgeTolerance: Double = -1): TScriptChartPick;
    function NodeAtModePoint(const P: TVec2; const AMode: TChartCoordMode): TScriptChartNode;
    { Result of the most recent Pick* call, handy when the caller only needs
      "what did I hit". }
    property LastPick: TScriptChartPick read FLastPick;

    { ---- ordering -------------------------------------------------------- }
    { scoAuto: barycenter sweeps, best crossing count kept (default).
      scoDeclaration: declaration order inside each rank band.
      scoData: node OrderKey where present, declaration order otherwise. }
    property Ordering: TScriptChartOrdering read FOrdering write FOrdering;
    property OrderSweeps: Integer read FOrderSweeps write FOrderSweeps;
    { Edge crossings in the current layout. The auto strategy minimises it, so
      a UI can report "how tidy" the diagram is with a real number. }
    function CrossingCount: Integer;
    property LastCrossings: Integer read FLastCrossings;

    { ---- auxiliary text -------------------------------------------------- }
    { Chart level caption painted in the frame corner. }
    property ChartNote: SystemString read FChartNote write FChartNote;
    property ShowChartNote: Boolean read FShowChartNote write FShowChartNote;
    { Where the caption was painted by the last render, in mode units; empty
      when it is hidden or the note is blank. }
    function GetChartNoteRect: TRectV2;
    { Every node note with the rectangle it occupies, for tooltips, side
      panels or hit testing of the note itself. }
    function GetAnnotationCount: Integer;
    function GetAnnotation(const Index: Integer): TScriptChartAnnotation;
    property AnnotationCount: Integer read GetAnnotationCount;
    property Annotations[const Index: Integer]: TScriptChartAnnotation read GetAnnotation;

    { Parses the script and binds the data table. Returns False and fills
      LastError on syntax problems; warnings stay non fatal. }
    function Parse: Boolean;

    { Renders into AEngine. ARect is in AMode units. Content is uniformly
      scaled to fit the rectangle (AutoFit) so node boxes and text always
      agree. Returns False when there is nothing to draw. }
    function Render(const AEngine: TDrawEngine; const ARect: TRectV2;
      const AMode: TChartCoordMode = ccmScreen): Boolean;

    { Maps a design point into the last render's coordinate mode. Useful for
      hit testing without duplicating the fit transform. }
    function DesignToMode(const P: TVec2): TVec2;

    property LastLayout: TScriptChartLayoutInfo read FLastLayout;
    property LastError: SystemString read FLastError;
    property LastDiagnostics: SystemString read FLastDiagnostics;
    property LastMode: TChartCoordMode read FLastMode;
    property RenderCount: Integer read FRenderCount;
    property Warnings: TCore_StringList read FWarningList;
    property ContentBounds: TRectV2 read FContentBounds;
  end;

{ ---------------------------------------------------------------------------- }
{ Name helpers (also used by the data binding and by diagnostics)              }
{ ---------------------------------------------------------------------------- }

function ScriptChartShapeName(const S: TScriptChartNodeShape): SystemString;
function ScriptChartShapeFromName(const S: SystemString;
  const Default: TScriptChartNodeShape): TScriptChartNodeShape;
function ScriptChartDirectionName(const D: TScriptChartDirection): SystemString;
function ScriptChartRouteName(const R: TScriptChartEdgeRoute): SystemString;
function ScriptChartKindName(const K: TScriptChartKind): SystemString;
function ScriptChartOrderingName(const O: TScriptChartOrdering): SystemString;

{ Reverse lookups: the text spellings a script header or a Markdown info string
  may use, back to the enum. Unrecognised text yields Default. }
function ScriptChartDirectionFromName(const S: SystemString;
  const Default: TScriptChartDirection): TScriptChartDirection;
function ScriptChartRouteFromName(const S: SystemString;
  const Default: TScriptChartEdgeRoute): TScriptChartEdgeRoute;
function ScriptChartKindFromName(const S: SystemString;
  const Default: TScriptChartKind): TScriptChartKind;
function ScriptChartOrderingFromName(const S: SystemString;
  const Default: TScriptChartOrdering): TScriptChartOrdering;

{ Validity of a candidate name, for callers that must reject a typo instead of
  silently keeping the default. True when FromName recognises the text. }
function ScriptChartDirectionIsValid(const S: SystemString): Boolean;
function ScriptChartRouteIsValid(const S: SystemString): Boolean;
function ScriptChartKindIsValid(const S: SystemString): Boolean;
function ScriptChartOrderingIsValid(const S: SystemString): Boolean;

{ Reads a script or document as text. See the implementation for why a raw
  byte copy into SystemString is not portable. Returns False when the file
  cannot be opened. }
function ScriptChartLoadTextFile(const FileName: SystemString;
  out Text: SystemString): Boolean;

implementation

{ Implementation is split by feature; each include keeps the original order. }
{$I Z.DrawEngine.ScriptChart.Common.inc}
{$I Z.DrawEngine.ScriptChart.Theme.inc}
{$I Z.DrawEngine.ScriptChart.Model.inc}
{$I Z.DrawEngine.ScriptChart.Parse.inc}
{$I Z.DrawEngine.ScriptChart.Data.inc}
{$I Z.DrawEngine.ScriptChart.Layout.inc}
{$I Z.DrawEngine.ScriptChart.Render.inc}
{$I Z.DrawEngine.ScriptChart.Diagnostics.inc}
{$I Z.DrawEngine.ScriptChart.Access.inc}
{$I Z.DrawEngine.ScriptChart.Pick.inc}

end.
