unit Z.DrawEngine.UI.Core;

{
  Core of the Z UI layer: the view tree and the scene that drives it.

  Design in three sentences
  -------------------------
  1. A view is a rectangle in its parent's space plus a paint routine and a few
     event handlers.  No platform objects, no canvas handles: painting always
     goes through a TDrawEngine, so the same tree renders into the software
     rasterizer and into the OpenGL engine with no branching.
  2. The scene owns exactly three pieces of interaction state - hover, capture
     (the view that keeps receiving the pointer after a press) and focus - which
     is the minimum that makes dragging, clicking and typing behave.
  3. Layout is explicit.  There is no auto layout engine in P0: a widget's
     rectangle is set by its parent when it is added.  A layout pass is a later
     phase, and keeping it out now removes the largest source of magic.

  What is deliberately absent in P0: clipping (windows are drawn without
  scrolling, so nothing needs it yet), multi-touch, IME composition windows.
  Each is a known phase, not an oversight; see README.md.
}

{ Delphi rejects the MODE directive; FPC needs it for Delphi semantics. }
{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}{$H+}

interface

uses
  Z.PascalStrings, SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.DrawEngine, Z.DrawEngine.UI.Types, Z.DrawEngine.UI.Theme,
  Z.DrawEngine.UI.Text;

type
  TUIView = class;
  TUIScene = class;
  { A scene level tick: the animation unit binds one of these to drive moves
    that involve several views.  Declared here rather than referencing the
    animation unit, which itself uses this one. }
  TUITickProc = procedure(Dt: Double) of object;

  TUIView = class
  private
    FParent: TUIView;
    FChildren: TList;
    FScene: TUIScene;
    FLeft, FTop, FWidth, FHeight: TDEFloat;
    FVisible: Boolean;
    FEnabled: Boolean;
    FFocusable: Boolean;
    FTabStop: Boolean;
    FHitTestable: Boolean;
    FName: SystemString;
    FHint: SystemString;
    FCursor: TUICursor;
    FIsHover: Boolean;
    FIsPressed: Boolean;
    FShowFocusRing: Boolean;
    FTag: Pointer;
    FPassThrough: Boolean;
    { Layout policy.  Anchors decide what a parent resize does to this view;
      Align docks it inside the parent instead; Margins keep it off the edges.
      The defaults reproduce the pre-layout behaviour exactly: a fixed top-left
      corner with no docking and no margin. }
    FAnchors: TUIAnchors;
    FAlign: TUIAlignMode;
    FMargins: TUIMargins;
    FAutoSize: Boolean;
    FClipChildren: Boolean;
    FOnChildLayout: TNotifyEvent;
    { Set while this view is repositioning its own children.  A child that
      repaints (or a DoBoundsChanged that touches the parent) must not start a
      second layout pass over the same list. }
    FInLayout: Boolean;
    procedure SetParent(const V: TUIView);
    procedure SetVisible(const V: Boolean);
    procedure SetEnabled(const V: Boolean);
    procedure SetBounds(const V: TUIRect);
    procedure SetAnchors(const V: TUIAnchors);
    procedure SetAlign(const V: TUIAlignMode);
    procedure SetMargins(const V: TUIMargins);
    procedure SetAutoSize(const V: Boolean);
    procedure SetClipChildren(const V: Boolean);
    function GetBounds: TUIRect;
    function GetClientRect: TUIRect;
    function GetChildCount: Integer;
    function GetChild(Index: Integer): TUIView;
    procedure SetCursor(const V: TUICursor);
    function GetFocused: Boolean;
    function GetTheme: TUITheme;
    { One layout pass over the children: dock the aligned ones in order, then
      move/stretch the anchored ones by the size delta the parent just took. }
    procedure LayoutChildren(const OldW, OldH: TDEFloat);
    procedure NotifyChildLayout;
  protected
    { Called when this view joins or leaves a scene.  Virtual because a widget
      whose chrome is measured against the theme has to re-measure once it can
      see that theme: a window built before it was added was built against the
      process default, and the two can differ (a calibrated theme, a host that
      hands the scene its own palette). }
    procedure AttachScene(const S: TUIScene); virtual;
    { Subclass hooks.  The framework calls them in tree order; a subclass only
      describes its own appearance and behaviour. }
    procedure DoPaint(D: TDrawEngine); virtual;
    procedure DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean); virtual;
    procedure DoMouseMove(const P: TUIPointerEvent; var Handled: Boolean); virtual;
    procedure DoMouseUp(const P: TUIPointerEvent; var Handled: Boolean); virtual;
    procedure DoMouseWheel(const P: TUIPointerEvent; var Handled: Boolean); virtual;
    procedure DoKeyDown(const K: TUIKeyEvent; var Handled: Boolean); virtual;
    procedure DoTextInput(const S: SystemString; var Handled: Boolean); virtual;
    procedure DoEnter; virtual;
    procedure DoLeave; virtual;
    procedure DoGotFocus(const Reason: TUIFocusReason); virtual;
    procedure DoLostFocus; virtual;
    { A press landed outside every modal subtree.  A popup menu uses this to
      dismiss itself; ordinary dialogs ignore it. }
    procedure DoOutsidePress(X, Y: TDEFloat); virtual;
    { True when the point (in this view's own coordinates) belongs to the view.
      The default is the whole rectangle; round or shaped widgets override. }
    function HitTestSelf(X, Y: TDEFloat): Boolean; virtual;
    { Called after Left/Top/Width/Height changed; a composite widget rebuilds its
      child layout here (a window moves its title bar and its content area).
      Anchors and docking have already been applied when this runs. }
    procedure DoBoundsChanged; virtual;
    { A widget that owns its size recomputes it here; TUIView calls this from
      AutoSizeSelf whenever AutoSize is on.  The default does nothing, so a
      view that does not opt in keeps the rectangle its host gave it. }
    procedure DoAutoSize; virtual;
    { Per-frame hook, called by TUIScene.Tick on every visible view.  Used for
      the two things that need time rather than input: the caret blink clock and
      a list's kinetic scroll after a finger flick. }
    procedure DoTick(const Dt: Double); virtual;
    { Told by the scene that it is shutting down.  A popup leaves the tree and
      the modal stack here; every other view is just a child and does nothing. }
    procedure Dismiss; virtual;
    procedure Repaint;
    procedure RequestFocus;
    property Scene: TUIScene read FScene;
  public
    constructor Create; virtual;
    destructor Destroy; override;

    { --- tree --- }
    { Adds AView as the last child (topmost), detaching it from any previous
      parent.  Returns AView so calls chain: Add(A).Add(B). }
    function Add(AView: TUIView): TUIView;
    procedure Remove(AView: TUIView);
    procedure Clear;
    function IndexOf(AView: TUIView): Integer;
    { True when AView is this view or sits somewhere below it. }
    function Contains(AView: TUIView): Boolean;

    { --- geometry --- }
    { The rectangle in screen pixels, computed by walking to the root. }
    function ScreenRect: TUIRect; virtual;
    function IsDescendantOf(AAncestor: TUIView): Boolean;
    function LocalToScreen(const P: TUIPoint): TUIPoint;

    { --- painting and routing --- }
    procedure Paint(D: TDrawEngine);
    function HitTest(X, Y: TDEFloat): TUIView;
    procedure MouseDown(const P: TUIPointerEvent; var Handled: Boolean);
    procedure MouseMove(const P: TUIPointerEvent; var Handled: Boolean);
    procedure MouseUp(const P: TUIPointerEvent; var Handled: Boolean);
    procedure MouseWheel(const P: TUIPointerEvent; var Handled: Boolean);
    procedure KeyDown(const K: TUIKeyEvent; var Handled: Boolean);
    procedure TextInput(const S: SystemString; var Handled: Boolean);
    procedure Enter;
    procedure Leave;
    { Public focus request.  A host that wants "the caret goes into this field
      now" - a search box on a key, a dialog opening on its first field - calls
      this without knowing the scene.  Does nothing when the view cannot take
      focus or is not mounted. }
    procedure Focus;
    { Runs DoTick down the subtree, visible views only. }
    procedure Tick(const Dt: Double);
    { Applies DoAutoSize when AutoSize is on.  Widgets call it themselves when
      their content changes; a host may call it after changing the theme. }
    procedure AutoSizeSelf;

    property Parent: TUIView read FParent write SetParent;
    property ChildCount: Integer read GetChildCount;
    property Children[Index: Integer]: TUIView read GetChild;
    property Bounds: TUIRect read GetBounds write SetBounds;
    { The parent's own box in this view's coordinate space, i.e. the area a
      docked child is arranged in. }
    property ClientRect: TUIRect read GetClientRect;
    { Which edges follow the parent when it resizes.  Default [akLeft, akTop]:
      nothing moves, which is what every pre-layout page expects. }
    property Anchors: TUIAnchors read FAnchors write SetAnchors;
    { Dock this view inside its parent.  ualNone keeps the explicit rectangle
      (anchors still apply); the strip values consume the parent in child
      order, ualClient takes the remainder. }
    property Align: TUIAlignMode read FAlign write SetAlign;
    property Margins: TUIMargins read FMargins write SetMargins;
    { True makes the widget size itself: a label fits its text, an edit takes a
      row height, a list takes its visible-row count. }
    property AutoSize: Boolean read FAutoSize write SetAutoSize;
    { Cuts the children to this view's rectangle.  A window turns it on, so a
      wide label cannot spill out of the frame; a scene root leaves it off. }
    property ClipChildren: Boolean read FClipChildren write SetClipChildren;
    { Fired after a child was added, removed or moved.  A window uses it to fit
      itself to its content when AutoSize is on. }
    property OnChildLayout: TNotifyEvent read FOnChildLayout write FOnChildLayout;
    property Left: TDEFloat read FLeft;
    property Top: TDEFloat read FTop;
    property Width: TDEFloat read FWidth;
    property Height: TDEFloat read FHeight;
    property Visible: Boolean read FVisible write SetVisible;
    property Enabled: Boolean read FEnabled write SetEnabled;
    property Focusable: Boolean read FFocusable write FFocusable;
    property TabStop: Boolean read FTabStop write FTabStop;
    property HitTestable: Boolean read FHitTestable write FHitTestable;
    { True for a modal that lets a press it does not contain fall through to the
      modal below it - a submenu over its parent menu.  A dialog leaves this
      False, so it keeps swallowing what misses it. }
    property PassThroughModal: Boolean read FPassThrough write FPassThrough;
    property IsHover: Boolean read FIsHover;
    property IsPressed: Boolean read FIsPressed;
    { Per widget switch for the ring.  A widget that shows focus some other way
      (a field draws a coloured border, a picture shows a hover frame) turns the
      ring off here instead of every painter testing for it. }
    property ShowFocusRing: Boolean read FShowFocusRing write FShowFocusRing;
    { The rectangle the ring encloses, in screen space.  Defaults to ScreenRect;
      a checkbox or a radio returns its little indicator box instead, so the
      ring steps outside the box and no longer paints over the tick.  Anything
      that computes a box for its own painting overrides this and both stay in
      step, because the painter asks the same function. }
    function FocusRingRect: TUIRect; virtual;
    { Paints the focus ring when this view holds the focus and ShowFocusRing is
      on.  Widgets call it as the *last* paint statement: the ring is chrome and
      must never be covered by the control's own caption or tick. }
    procedure PaintFocusRing(D: TDrawEngine);
    property Focused: Boolean read GetFocused;
    property Name: SystemString read FName write FName;
    { One line of help shown by a TUIToolTip when the pointer rests on the view. }
    property Hint: SystemString read FHint write FHint;
    property Cursor: TUICursor read FCursor write SetCursor;
    property Tag: Pointer read FTag write FTag;
    property Theme: TUITheme read GetTheme;
  end;

  { Plain rectangle that can host children.  Transparent to the pointer by
    default (HitTestable = False), so a click on empty panel space reaches
    whatever is behind it, which is what a dialog backdrop needs. }
  TUIPanel = class(TUIView)
  private
    FFill: TDEColor;
    FStroke: TDEColor;
    FStrokeWidth: TDEFloat;
    FPadding: TDEFloat;
    FRoundRadius: TDEFloat;
  protected
    procedure DoPaint(D: TDrawEngine); override;
  public
    constructor Create; override;
    property Fill: TDEColor read FFill write FFill;
    property Stroke: TDEColor read FStroke write FStroke;
    property StrokeWidth: TDEFloat read FStrokeWidth write FStrokeWidth;
    property Padding: TDEFloat read FPadding write FPadding;
  end;

  { One string.  Size 0 means "theme body size", an alpha of 0 in Color means
    "theme ink"; that keeps a label usable without a theme reference.

    Two long standing complaints of the old pages are fixed here: a label fits
    itself to its text when AutoSize is on, and it shows a real ellipsis instead
    of spilling out of its rectangle (Ellipsis defaults to True).  The fit is
    utf8-aware, so a Chinese caption is never cut inside a character. }
  TUILabel = class(TUIView)
  private
    FText: SystemString;
    FSize: TDEFloat;
    FColor: TDEColor;
    FAlign: TUIAlign;
    FEllipsis: Boolean;
    procedure SetText(const V: SystemString);
    procedure SetSize(const V: TDEFloat);
  protected
    procedure DoPaint(D: TDrawEngine); override;
    procedure DoAutoSize; override;
  public
    constructor Create; override;
    property Text: SystemString read FText write SetText;
    property Size: TDEFloat read FSize write SetSize;
    property Color: TDEColor read FColor write FColor;
    property Align: TUIAlign read FAlign write FAlign;
    { True (default): a caption wider than the rectangle is shortened with a
      single '…'.  False: it is clipped to the rectangle (no spill either way). }
    property Ellipsis: Boolean read FEllipsis write FEllipsis;
  end;

  { The scene owns the tree root and all interaction state.

    Cursor: the scene reports the cursor the widget under the pointer asked for;
    the host applies it.  Caret: the scene owns the blink clock so that every
    text field blinks in phase and the host needs no timer per widget. }
  TUIScene = class
  private
    FRoot: TUIPanel;
    FTheme: TUITheme;
    FWidth, FHeight: TDEFloat;
    FFocus: TUIView;
    FHover: TUIView;
    FCapture: TUIView;
    FCursor: TUICursor;
    FCaretOn: Boolean;
    { Windows are raised on click; a host may turn that off for a fixed layout. }
    FAutoRaise: Boolean;
    { Modal stack: the last entry owns input until it is popped. }
    FModals: TList;
    FCaretTime: Double;
    FDirty: Boolean;
    { A host that paints something under the tree (a grid, a chart, artwork)
      turns this off: Paint then leaves the surface alone and only the tree is
      drawn, so what the host put there stays visible. }
    FOpaque: Boolean;
    { Owned, always valid measuring engine.  Text metrics only need a font, not
      a surface, so this can serve input handlers between frames.  A host may
      free its paint engine right after Flush; measuring through that one
      crashed the first click after a still was rendered. }
    FMeasureEngine: TDrawEngine;
    FOnCursorChanged: TNotifyEvent;
    FOnFocusChanged: TNotifyEvent;
    FAnimTicks: array of TUITickProc;
    function HitTarget(X, Y: TDEFloat): TUIView;
    procedure SetSize(W, H: TDEFloat);
    function GetRoot: TUIPanel;
    function GetMeasurer: TDrawEngine;
  public
    constructor Create(W, H: TDEFloat);
    destructor Destroy; override;

    { Advances the caret blink; call once per frame with the frame delta. }
    procedure Tick(Dt: Double);
    { Paints background + tree.  The engine must already be sized. }
    procedure Paint(D: TDrawEngine);

    function PointerDown(X, Y: TDEFloat; Button: TUIPointerButton = pbLeft;
      Shift: Boolean = False; Ctrl: Boolean = False; Alt: Boolean = False;
      Source: TUIPointerSource = psMouse): Boolean;
    function PointerMove(X, Y: TDEFloat; Shift: Boolean = False;
      Ctrl: Boolean = False; Alt: Boolean = False;
      Source: TUIPointerSource = psMouse): Boolean;
    function PointerUp(X, Y: TDEFloat; Button: TUIPointerButton = pbLeft;
      Shift: Boolean = False; Ctrl: Boolean = False; Alt: Boolean = False;
      Source: TUIPointerSource = psMouse): Boolean;
    function PointerWheel(X, Y: TDEFloat; Delta: Integer): Boolean;
    { The pointer left the canvas (a host calls this on its mouse-leave).  Hover
      is dropped so no widget keeps a highlight it can no longer lose; an active
      capture is kept, because a drag that runs off the edge must still finish. }
    procedure PointerLeave;
    function KeyDown(Key: Word; Shift: Boolean = False; Ctrl: Boolean = False;
      Alt: Boolean = False): Boolean;
    function TextInput(const S: SystemString): Boolean;

    procedure SetFocus(AView: TUIView; const Reason: TUIFocusReason = frProgram);
    { Called before a subtree leaves the scene: drops hover, capture and focus
      that point inside it, so a closed menu cannot leave the scene holding a
      pointer to a freed view. }
    procedure ForgetSubtree(AView: TUIView);
    procedure ClearFocus;
    procedure FocusNext(Back: Boolean = False);
    { Depth first list of every view that can take focus by Tab. }
    procedure CollectTabOrder(AList: TList);
    { Depth first search by Name over the whole tree, nil when absent.  A host
      that binds "focus the search field" to a key names the field once, instead
      of keeping a pointer that a rebuilt page would leave dangling. }
    function FindView(const AName: SystemString): TUIView;

    { Applies the cursor a widget asked for; a composite widget (a window over
      its title bar) calls it while routing the pointer. }
    procedure SetCursor(const V: TUICursor);
    { Move the top level ancestor of V to the end of the root, i.e. on top. }
    procedure RaiseView(V: TUIView);
    procedure PushModal(V: TUIView);
    procedure PopModal(const V: TUIView = nil);
    function ModalTop: TUIView;
    function ModalCount: Integer;
    function FindFirstStop(V: TUIView): TUIView;

    procedure Invalidate;

    { Resize the scene (and therefore the root panel).  A host that switches
      profile - desktop to touch, which changes the geometry factor - has to tell
      the tree, or hit testing past the old bounds stops. }
    procedure Resize(W, H: TDEFloat);
    procedure ClearDirty;

    property Root: TUIPanel read GetRoot;
    property Theme: TUITheme read FTheme write FTheme;
    property Width: TDEFloat read FWidth;
    property Height: TDEFloat read FHeight;
    property Focused: TUIView read FFocus;
    property Hovered: TUIView read FHover;
    property Captured: TUIView read FCapture;
    property Cursor: TUICursor read FCursor;
    property CaretOn: Boolean read FCaretOn;
    { Clicking a window brings it to the front.  Off for fixed canvas layouts. }
    property AutoRaise: Boolean read FAutoRaise write FAutoRaise;
    { True (default): Paint fills the whole surface with the theme's FormBg
      first.  False: the tree is drawn over whatever is already there, which is
      what a host needs when it paints its own backdrop before calling Paint. }
    property Opaque: Boolean read FOpaque write FOpaque;
    { Top of the modal stack, nil when the scene is not modal. }
    property Modal: TUIView read ModalTop;
    property Dirty: Boolean read FDirty;
    property OnCursorChanged: TNotifyEvent read FOnCursorChanged write FOnCursorChanged;
    property OnFocusChanged: TNotifyEvent read FOnFocusChanged write FOnFocusChanged;
    { Registered by the animation unit.  Called once per tick, after the tree. }
    procedure AddAnimTick(const P: TUITickProc);
    procedure RemoveAnimTick(const P: TUITickProc);
    { True when V is still mounted: an animator must ask before touching a view
      it captured earlier, because a closed window frees its children. }
    function Contains(V: TUIView): Boolean;
    property Measurer: TDrawEngine read GetMeasurer;
  end;

{ ------------------------------ text drawing ------------------------------ }

function UITextWidth(D: TDrawEngine; const S: SystemString; Size: TDEFloat): TDEFloat;
function UITextInkHeight(D: TDrawEngine; const S: SystemString; Size: TDEFloat): TDEFloat;
{ The pixel height of one line of characters at Size, measured on a probe that
  carries an ascender, a descender and a CJK glyph.  This is the number a row has
  to be built from: it is what a line actually paints, so a font that renders
  taller (or a CJK face with a deeper box) gets taller rows instead of clipped
  text, without any font-size multiplier to keep in step. }
function UILineHeight(D: TDrawEngine; Size: TDEFloat): TDEFloat;
{ Turns the theme's padding into a size: RowHeight and TitleHeight become one
  measured line plus RowPad / TitlePad.  A host calls this once per palette, as
  soon as a measurer with its real text backend exists (see the README, "Row
  height comes from pixels").  Without it the declared heights stand, so a
  headless test or a plain page still lays out. }
procedure UICalibrateTheme(Th: TUITheme; D: TDrawEngine);
{ Distance from the cell top down to the first painted row, i.e. the third value
  the backend reports.  Exposed so a page can show "cell vs ink" honestly and a
  test can check the placement arithmetic without guessing. }
function UITextInkTop(D: TDrawEngine; const S: SystemString; Size: TDEFloat): TDEFloat;
{ Physical size of a string that may span several lines.  W is the widest line,
  H is Lines times the line box of this size, so a caption with a line break
  reports the height it really paints instead of the height of one line. }
procedure UITextBlockSize(D: TDrawEngine; const S: SystemString; Size: TDEFloat;
  out W, H: TDEFloat; out Lines: Integer);
{ Draws every line of S, the whole block centred vertically in R.  Used wherever
  a caption can carry a break; the single line helpers below stay for the hot
  path that never does. }
procedure UIDrawTextBlock(D: TDrawEngine; const R: TUIRect; const S: SystemString;
  Size: TDEFloat; Color: TDEColor; Align: TUIAlign);
{ Draws S with its ink box centred inside R.  Mirrors the demo suite's
  InkCenterTop: the engine's cell is ~2x the ink height, so drawing at the rect
  top would hang every label low in its button. }
procedure UIDrawTextCentered(D: TDrawEngine; const R: TUIRect; const S: SystemString;
  Size: TDEFloat; Color: TDEColor);
procedure UIDrawTextLeft(D: TDrawEngine; const R: TUIRect; const S: SystemString;
  Size: TDEFloat; Color: TDEColor);
procedure UIDrawTextRight(D: TDrawEngine; const R: TUIRect; const S: SystemString;
  Size: TDEFloat; Color: TDEColor);
{ Shortens S with a single character ellipsis until it fits MaxW.  The cut is
  taken on a utf8 boundary, so a Chinese or emoji caption loses whole characters
  instead of turning into invalid byte soup (the old byte-wise SetLength did
  exactly that, and the broken tail measured as a box in the font). }
function UIFitText(D: TDrawEngine; const S: SystemString; Size, MaxW: TDEFloat): SystemString;

{ Process wide measuring engine for code that has no scene yet - a widget sizes
  itself in its constructor, before a host adds it to a tree.  Created on first
  use and freed by this unit. }
function UISharedMeasurer: TDrawEngine;

{ 1-px frames drawn as four filled bars instead of four lines.

  Why: the GL backend renders strokes through GL_LINE_SMOOTH, which splits an
  axis aligned 1 px line at an integer coordinate over two rows at half
  coverage, while the raster engine fills one solid row.  The frames therefore
  came out dimmer and visually thinner in GL.  A filled bar has no sampling
  ambiguity, so both backends produce the same pixels.  Diagonals (the close
  box, the tick mark) stay lines on purpose: they need antialiasing and have no
  pixel exact alternative at arbitrary angles. }
procedure UIFrame(D: TDrawEngine; const R: TUIRect; const C: TDEColor; W: Integer);

{ The focus ring of one widget.

  Why this is a function and not two lines at every paint site: the ring used to
  be drawn at R inset by 1.5 px, which on a checkbox row means the ring runs
  straight over the box - the user reads a double border, not a focus.  The ring
  now sits OUTSIDE the widget by the theme's FocusPad, and only falls back to the
  inside when the parent has no room (a row flush with a window edge), so a
  whole ring is always visible.  Returns the rectangle that was framed, for a
  painter that wants to align something to it. }
function UIFocusRing(D: TDrawEngine; V: TUIView; const R: TUIRect): TUIRect;

implementation

const
  ELLIPSIS = UI_ELLIPSIS;

var
  { Process wide measuring engine; created by UISharedMeasurer, freed below. }
  UIMeasureEngine: TDrawEngine = nil;
  { Diagnostic switch, default on: clip a label to its own box.  Turned off it
    only disables that inner clip - the window still clips its children. }
  UIClipText: Boolean = True;

{ True when a host has switched the glyph cache on: the three funnels below then
  paste a sheet rasterised by the CPU rasteriser instead of calling the engine's
  own text path, which is what makes a GL frame agree with a software frame. }
function UIGlyphCacheActive: Boolean;
begin
  Result := (UIGlyphCache <> nil) and UIGlyphCache.Enabled;
end;

{ ------------------------------ text drawing ------------------------------ }

{ One funnel for every metric in the layer.  A host assigned an
  IUITextRenderer gets its numbers; otherwise the engine atlas answers.  Keeping
  the three values together is what lets the two paths agree: the old code
  asked the engine twice for the ink height and three times for the ink top in a
  single call, which was fine when the answer was cached and is not fine for a
  backend that rasterises on demand. }
{ The layer carries UTF-8 bytes in a SystemString; the raster font wants
  Unicode and decodes an unmarked AnsiString with the system code page, which
  turns every Chinese caption into a page of unrelated glyphs.  Marking the
  page is the whole fix: measure and draw then agree, and CJK arrives. }
function UIEngineString(const S: SystemString): SystemString;
var
  R: RawByteString;
begin
  Result := S;
  if (Result <> '') and (StringCodePage(Result) <> CP_UTF8) then
    begin
      R := Result;
      SetCodePage(R, CP_UTF8, False);
      Result := R;
    end;
end;

procedure UITextMetrics(D: TDrawEngine; const S: SystemString; Size: TDEFloat;
  out W, InkH, InkTop: TDEFloat);
var
  v: TDEVec;
  hw, hh, ht: TDEFloat;
begin
  { The host measures into locals: a backend that cannot measure this string
    must not leave zeros behind, or the engine fallback would draw nothing. }
  if UITextRenderer <> nil then
      if UITextRenderer.Measure(S, Size, hw, hh, ht) then
        begin
          W := hw;
          InkH := hh;
          InkTop := ht;
          Exit;
        end;
  v := D.GetTextSize(UIEngineString(S), Size);
  W := v[0];
  v := D.GetTextInkSize(UIEngineString(S), Size);
  InkH := v[1];
  InkTop := D.GetTextInkTop(UIEngineString(S), Size);
end;

function UITextWidth(D: TDrawEngine; const S: SystemString; Size: TDEFloat): TDEFloat;
var
  inkH, inkTop: TDEFloat;
begin
  UITextMetrics(D, S, Size, Result, inkH, inkTop);
end;

function UITextInkHeight(D: TDrawEngine; const S: SystemString; Size: TDEFloat): TDEFloat;
var
  w, inkTop: TDEFloat;
begin
  UITextMetrics(D, S, Size, w, Result, inkTop);
end;

{ A cap, a descender, a lowercase bowl and a CJK square: between them they reach
  the highest and lowest pixel a line of text can use in either script, so the
  ink box of the probe is the line box. }
const
  UI_LINE_PROBE = 'Hgjpq中1';

function UILineHeight(D: TDrawEngine; Size: TDEFloat): TDEFloat;
begin
  if D = nil then
      Exit(Size * 1.4);
  Result := UITextInkHeight(D, UI_LINE_PROBE, Size);
  { A backend with no font would report zero and collapse every row: keep a
    readable floor rather than a 12 px row under 16 px type. }
  if Result <= 0 then
      Result := Size * 1.4;
end;

procedure UICalibrateTheme(Th: TUITheme; D: TDrawEngine);
var
  Line: TDEFloat;
begin
  if (Th = nil) or (D = nil) then
      Exit;
  Line := UILineHeight(D, Th.FontSize);
  Th.RowHeight := Round(Line + Th.RowPad * 2);
  Th.TitleHeight := Round(Th.RowHeight + Th.TitlePad);
end;

function UITextInkTop(D: TDrawEngine; const S: SystemString; Size: TDEFloat): TDEFloat;
var
  w, inkH: TDEFloat;
begin
  UITextMetrics(D, S, Size, w, inkH, Result);
end;

{ True when a host backend painted the string.  Ordered: host backend, then the
  glyph cache sheets (both backends paste identical pixels), then the engine. }
function UITryHostText(D: TDrawEngine; const S: SystemString; Size: TDEFloat;
  X, Y: TDEFloat; Color: TDEColor): Boolean;
begin
  Result := (UITextRenderer <> nil) and UITextRenderer.Draw(D, S, Size, X, Y, Color);
end;

{ Where to put the cell so the ink is centred in R, without ever pushing the ink
  out of a box that is shorter than the text.  A 15 px font needs 20 px of ink
  (ascenders plus descenders), so a label the host sized to 18 used to hang 4 px
  above its rectangle; with windows clipping their children that read as a
  chopped caption.  Clamping keeps the top of the text at the box top and lets
  the descenders take the loss, which is what every toolkit does. }
function UITextCellTop(const R: TUIRect; InkH, InkTop: TDEFloat): TDEFloat;
begin
  Result := R[0, 1] + ((R[1, 1] - R[0, 1]) - InkH) * 0.5 - InkTop;
  if Result + InkTop + InkH > R[1, 1] then
      Result := R[1, 1] - InkH - InkTop;
  if Result + InkTop < R[0, 1] then
      Result := R[0, 1] - InkTop;
  if Result + InkTop + InkH > R[1, 1] then
      Result := R[1, 1] - InkH - InkTop;
end;

{ The same placement, but measured from the line box of the font size instead of
  from the ink of the individual string.  "APPLY" has no descender and "apply"
  has, so centring each caption in its own ink box moved the baseline by two or
  three pixels from one button to the next and the row of captions looked
  crooked although every one of them was perfectly centred.  One line box per
  size puts every caption of that size on the same baseline. }
function UILineCellTop(D: TDrawEngine; const R: TUIRect; Size: TDEFloat): TDEFloat;
var
  w, lineH, lineTop: TDEFloat;
begin
  UITextMetrics(D, UI_LINE_PROBE, Size, w, lineH, lineTop);
  if lineH <= 0 then
      lineH := Size * 1.4;
  Result := R[0, 1] + ((R[1, 1] - R[0, 1]) - lineH) * 0.5 - lineTop;
  if Result + lineTop + lineH > R[1, 1] then
      Result := R[1, 1] - lineH - lineTop;
  if Result + lineTop < R[0, 1] then
      Result := R[0, 1] - lineTop;
  { Optical correction: a caption made of capitals and x-height letters fills the
    upper part of its line box, so a strictly box centred line reads one pixel
    high.  Half a pixel down keeps every caption on the same baseline and makes
    a single line look centred in its button. }
  Result := Result + 0.5;
end;

procedure UIDrawTextCentered(D: TDrawEngine; const R: TUIRect; const S: SystemString;
  Size: TDEFloat; Color: TDEColor);
var
  w, inkH, inkTop, x, y: TDEFloat;
begin
  if S = '' then
      Exit;
  UITextMetrics(D, S, Size, w, inkH, inkTop);
  x := R[0, 0] + ((R[1, 0] - R[0, 0]) - w) * 0.5;
  { Centre this caption's own ink, not the line probe's box.  The probe carries
    ascenders and descenders, so centring it left a caption of capitals about a
    pixel high - and an x-height caption ("abc") a pixel and a half high, which
    is what a reader calls "the text hugs the top".  The clamps inside
    UITextCellTop still keep the ink inside a box shorter than the type. }
  y := UITextCellTop(R, inkH, inkTop);
  if UITryHostText(D, S, Size, x, y, Color) then
      Exit;
  if UIGlyphCacheActive and UIGlyphCache.Draw(D, S, Size, x, y, Color) then
      Exit;
  D.DrawText(UIEngineString(S), Size, RectV2(x, y + inkTop, x + w, y + inkTop + inkH),
    Color, False);
end;

procedure UIDrawTextLeft(D: TDrawEngine; const R: TUIRect; const S: SystemString;
  Size: TDEFloat; Color: TDEColor);
var
  w, inkH, inkTop, y: TDEFloat;
begin
  if S = '' then
      Exit;
  UITextMetrics(D, S, Size, w, inkH, inkTop);
  y := UITextCellTop(R, inkH, inkTop);
  { Colour markup: a caption may carry the engine's pipe style runs, e.g.
    "plain |color(1,0.45,0.45)|red|default| plain".  Those runs cannot go
    through the host renderer or the glyph cache - both paint one colour - so
    the engine's own text path draws them, which is also what makes a UI
    caption and artwork on the same surface use the same syntax. }
  if Is_Segmention_Text(S) then
    begin
      { The engine text path clips to the rect it is given, so the rect has to be
        one full line box: inkH + inkTop measured off a string that still carries
        the markup tokens is a couple of pixels short and saws the bottoms off
        the glyphs. }
      D.DrawText_L(UIEngineString(S), Size, RectV2(R[0, 0], y - 1, R[1, 0], y + UILineHeight(D, Size) + 2),
        Color, False, DEVec(0, 0), 0, nil);
      Exit;
    end;
  if UITryHostText(D, S, Size, R[0, 0], y, Color) then
      Exit;
  if UIGlyphCacheActive and UIGlyphCache.Draw(D, S, Size, R[0, 0], y, Color) then
      Exit;
  D.DrawText(UIEngineString(S), Size, RectV2(R[0, 0], y + inkTop, R[0, 0] + w, y + inkTop + inkH),
    Color, False);
end;

procedure UIDrawTextRight(D: TDrawEngine; const R: TUIRect; const S: SystemString;
  Size: TDEFloat; Color: TDEColor);
var
  w, inkH, inkTop, x, y: TDEFloat;
begin
  if S = '' then
      Exit;
  UITextMetrics(D, S, Size, w, inkH, inkTop);
  x := R[1, 0] - w;
  y := UITextCellTop(R, inkH, inkTop);
  if UITryHostText(D, S, Size, x, y, Color) then
      Exit;
  if UIGlyphCacheActive and UIGlyphCache.Draw(D, S, Size, x, y, Color) then
      Exit;
  D.DrawText(UIEngineString(S), Size, RectV2(x, y + inkTop, x + w, y + inkTop + inkH),
    Color, False);
end;

function UIIsBreak(const S: SystemString; I: Integer): Boolean;
begin
  Result := (S[I] = #10) or (S[I] = #13);
end;

procedure UITextBlockSize(D: TDrawEngine; const S: SystemString; Size: TDEFloat;
  out W, H: TDEFloat; out Lines: Integer);
var
  i, Start: Integer;
  Line: SystemString;
  LW, LH: TDEFloat;
begin
  LH := UILineHeight(D, Size);
  W := 0;
  Lines := 1;
  Start := 1;
  i := 1;
  while i <= Length(S) + 1 do
    begin
      if (i > Length(S)) or UIIsBreak(S, i) then
        begin
          Line := Copy(S, Start, i - Start);
          LW := UITextWidth(D, Line, Size);
          if LW > W then
              W := LW;
          if i <= Length(S) then
            begin
              if (S[i] = #13) and (i < Length(S)) and (S[i + 1] = #10) then
                  Inc(i);
              Inc(Lines);
              Start := i + 1;
            end;
        end;
      Inc(i);
    end;
  H := LH * Lines;
end;

procedure UIDrawTextBlock(D: TDrawEngine; const R: TUIRect; const S: SystemString;
  Size: TDEFloat; Color: TDEColor; Align: TUIAlign);
var
  i, Start, LineNo, Lines, N: Integer;
  Line: SystemString;
  Parts: array of SystemString;
  BW, BH, LH, Y, TopRel, BotRel, w, h, t: TDEFloat;
  RR: TUIRect;
begin
  if S = '' then
      Exit;
  UITextBlockSize(D, S, Size, BW, BH, Lines);
  LH := UILineHeight(D, Size);

  { Split once: the block is measured line by line and then drawn line by line,
    and both passes need the same strings. }
  SetLength(Parts, Lines);
  N := 0;
  Start := 1;
  i := 1;
  while i <= Length(S) + 1 do
    begin
      if (i > Length(S)) or UIIsBreak(S, i) then
        begin
          if N < Lines then
              Parts[N] := Copy(S, Start, i - Start);
          Inc(N);
          if i <= Length(S) then
            begin
              if (S[i] = #13) and (i < Length(S)) and (S[i + 1] = #10) then
                  Inc(i);
              Start := i + 1;
            end;
        end;
      Inc(i);
    end;
  if N > Lines then
      Lines := N;

  { Centre the ink of the block, not the stack of line boxes.  Every line is
    drawn ink centred inside its own cell, so the ink of line k starts at
    k*LH + (LH - inkH_k)/2; a cell is taller than the letters in it, because the
    measuring probe reaches a CJK square and a descender.  Centring the boxes
    instead left a block of plain Latin text three to five pixels high - the
    defect this pass removes.  The envelope is taken over every line, so a tall
    first line and a short last line both count. }
  TopRel := 0;
  BotRel := LH;
  if Lines > 0 then
    begin
      TopRel := 1e9;
      BotRel := -1e9;
      for i := 0 to Lines - 1 do
        begin
          Line := Parts[i];
          UITextMetrics(D, Line, Size, w, h, t);
          if h <= 0 then
              h := LH;
          t := i * LH + (LH - h) * 0.5;
          if t < TopRel then
              TopRel := t;
          if t + h > BotRel then
              BotRel := t + h;
        end;
      if TopRel > BotRel then
        begin
          TopRel := 0;
          BotRel := LH;
        end;
    end;

  Y := R[0, 1] + ((R[1, 1] - R[0, 1]) - (BotRel - TopRel)) * 0.5 - TopRel;
  if Y + BotRel > R[1, 1] then
      Y := R[1, 1] - BotRel;
  if Y + TopRel < R[0, 1] then
      Y := R[0, 1] - TopRel;

  LineNo := 0;
  for LineNo := 0 to Lines - 1 do
    begin
      Line := Parts[LineNo];
      RR := UIRect(R[0, 0], Y + LineNo * LH, R[1, 0], Y + (LineNo + 1) * LH);
      { A block is clipped to the box, so a line wider than the box used to be
        cut mid-glyph.  Each line is fitted on its own: the long one ends in an
        ellipsis, the short ones stay exactly as written. }
      Line := UIFitText(D, Line, Size, UIRectWidth(RR));
      case Align of
        uaCenter: UIDrawTextCentered(D, RR, Line, Size, Color);
        uaRight: UIDrawTextRight(D, RR, Line, Size, Color);
        else UIDrawTextLeft(D, RR, Line, Size, Color);
      end;
    end;
end;

function UIFitText(D: TDrawEngine; const S: SystemString; Size, MaxW: TDEFloat): SystemString;
var  Fit: SystemString;  Bounds: array of Integer;   { byte offset of each character start, plus the end }
  n, i, lo, hi, mid: Integer;
begin
  if S = '' then
      Exit('');
  if UITextWidth(D, S, Size) <= MaxW then
      Exit(S);
  { Not even the ellipsis fits: an ellipsis alone is still a truthful answer,
    and an empty string would read as "no caption". }
  if UITextWidth(D, ELLIPSIS, Size) > MaxW then
      Exit(ELLIPSIS);

  { Index the character starts once, then bisect on the character count.  Width
    grows with every character a font draws, so the prefix that fits is found in
    log2(n) measurements instead of the byte-at-a-time walk this used to do -
    which cost one full string measurement per dropped character, every frame an
    overlong caption was painted. }
  SetLength(Bounds, Length(S) + 1);
  n := 0;
  i := 1;
  while i <= Length(S) do
    begin
      Bounds[n] := i;
      Inc(n);
      i := UIUtf8Next(S, i);
    end;
  Bounds[n] := Length(S) + 1;

  { Largest character count that still fits with the ellipsis after it. }
  lo := 0;
  hi := n - 1;
  while lo < hi do
    begin
      mid := (lo + hi + 1) div 2;
      if UITextWidth(D, Copy(S, 1, Bounds[mid] - 1) + ELLIPSIS, Size) <= MaxW then
          lo := mid
      else
          hi := mid - 1;
    end;
  if lo <= 0 then
      Exit(ELLIPSIS);
  Fit := Copy(S, 1, Bounds[lo] - 1);
  { Trailing spaces before the ellipsis read as a gap; drop them, but keep a
    caption that was only spaces from collapsing to the ellipsis alone. }
  while (Fit <> '') and (Fit[Length(Fit)] = ' ') do
      SetLength(Fit, Length(Fit) - 1);
  Result := Fit + ELLIPSIS;
end;

{ A measure engine with no surface.  Text metrics only need a font, so this is
  the same trick TUIScene.Measurer uses, lifted to unit scope for widgets that
  have to size themselves before any scene exists. }
function UISharedMeasurer: TDrawEngine;
begin
  if UIMeasureEngine = nil then
      UIMeasureEngine := TDrawEngine.Create;
  Result := UIMeasureEngine;
end;

procedure UIFrame(D: TDrawEngine; const R: TUIRect; const C: TDEColor; W: Integer);
var
  x0, y0, x1, y1, t: Integer;
begin
  x0 := Round(R[0, 0]);
  y0 := Round(R[0, 1]);
  x1 := Round(R[1, 0]);
  y1 := Round(R[1, 1]);
  t := W;
  if t < 1 then
      t := 1;
  if (x1 - x0 < 2) or (y1 - y0 < 2) then
      Exit;
  if t * 2 > x1 - x0 then
      t := (x1 - x0) div 2;
  if t * 2 > y1 - y0 then
      t := (y1 - y0) div 2;
  if t < 1 then
      Exit;
  D.FillBox(UIRectWH(x0, y0, x1 - x0, t), 0, C);
  D.FillBox(UIRectWH(x0, y1 - t, x1 - x0, t), 0, C);
  D.FillBox(UIRectWH(x0, y0 + t, t, y1 - y0 - 2 * t), 0, C);
  D.FillBox(UIRectWH(x1 - t, y0 + t, t, y1 - y0 - 2 * t), 0, C);
end;

function UIFocusRing(D: TDrawEngine; V: TUIView; const R: TUIRect): TUIRect;
var
  Th: TUITheme;
  Pad: TDEFloat;
  Cand, PS: TUIRect;
  W: Integer;
begin
  Result := R;
  if V = nil then
      Exit;
  Th := V.Theme;
  if Th = nil then
      Th := UIThemeDefault;
  Pad := Th.FocusPad;
  if Pad < 0 then
      Pad := 0;
  W := Round(Th.FocusWidth);
  if W < 1 then
      W := 1;
  Cand := UIInflate(R, Pad);
  { Outward only when the parent can hold it.  A control flush with a window
    edge keeps the whole ring by moving inside instead of losing half of it to
    the clip rectangle. }
  if V.Parent <> nil then
    begin
      PS := V.Parent.ScreenRect;
      if (Cand[0, 0] < PS[0, 0]) or (Cand[0, 1] < PS[0, 1]) or
        (Cand[1, 0] > PS[1, 0]) or (Cand[1, 1] > PS[1, 1]) then
          Cand := UIInflate(R, -(1.5));
    end;
  UIFrame(D, Cand, Th.FocusRing, W);
  Result := Cand;
end;

{ --------------------------------- TUIView -------------------------------- }
procedure TUIView.DoOutsidePress;
begin
  { Nothing by default: only a popup cares that the press missed it. }
end;

procedure TUIView.Dismiss;
begin
  { Nothing by default: a plain child is torn down by its parent. }
end;

constructor TUIView.Create;
begin
  inherited Create;
  FChildren := TList.Create;
  FVisible := True;
  FEnabled := True;
  FFocusable := False;
  FTabStop := False;
  FHitTestable := False;
  FCursor := ucDefault;
  FName := '';
  { Pre-layout geometry, i.e. what every page already relies on. }
  FAnchors := UIAnchorsTopLeft;
  FAlign := ualNone;
  FMargins := UIMargins(0, 0, 0, 0);
  FAutoSize := False;
  FClipChildren := False;
  FShowFocusRing := True;
end;

destructor TUIView.Destroy;
begin
  { Detach from the parent *without* freeing ourselves twice: SetParent(nil)
    only removes the reference. }
  if FParent <> nil then
      FParent.Remove(Self);
  Clear;
  FreeAndNil(FChildren);
  inherited Destroy;
end;

procedure TUIView.SetParent(const V: TUIView);
begin
  if V = FParent then
      Exit;
  if FParent <> nil then
      FParent.Remove(Self);
  if V <> nil then
      V.Add(Self);
end;

function TUIView.Add(AView: TUIView): TUIView;
begin
  Result := AView;
  if AView = nil then
      Exit;
  if AView.FParent = Self then
    begin
      { Already here: raise to top, which is what a re-add means. }
      FChildren.Remove(AView);
      FChildren.Add(AView);
      Repaint;
      Exit;
    end;
  { The detach is done here and *not* through SetParent: SetParent calls Add,
    so routing one through the other would recurse forever. }
  if AView.FParent <> nil then
      AView.FParent.Remove(AView);
  AView.FParent := Self;
  FChildren.Add(AView);
  AView.AttachScene(FScene);
  { A docked child has to claim its strip immediately; anchored children are
    left exactly where the host put them (delta 0). }
  LayoutChildren(FWidth, FHeight);
  NotifyChildLayout;
  Repaint;
end;

procedure TUIView.Remove(AView: TUIView);
begin
  if (AView = nil) or (FChildren = nil) then
      Exit;
  if FChildren.IndexOf(AView) >= 0 then
    begin
      if FScene <> nil then
          FScene.ForgetSubtree(AView);
      FChildren.Remove(AView);
      AView.FParent := nil;
      AView.AttachScene(nil);
      NotifyChildLayout;
      Repaint;
    end;
end;

procedure TUIView.Clear;
var
  I: Integer;
begin
  if FChildren = nil then
      Exit;
  for I := FChildren.Count - 1 downto 0 do
      TUIView(FChildren[I]).Free;
  FChildren.Clear;
end;

function TUIView.IndexOf(AView: TUIView): Integer;
begin
  Result := FChildren.IndexOf(AView);
end;

function TUIView.GetChildCount: Integer;
begin
  Result := FChildren.Count;
end;

function TUIView.GetChild(Index: Integer): TUIView;
begin
  Result := TUIView(FChildren[Index]);
end;

procedure TUIView.AttachScene(const S: TUIScene);
var
  I: Integer;
begin
  FScene := S;
  for I := 0 to FChildren.Count - 1 do
      TUIView(FChildren[I]).AttachScene(S);
end;

procedure TUIView.SetVisible(const V: Boolean);
begin
  if FVisible = V then
      Exit;
  FVisible := V;
  Repaint;
end;

procedure TUIView.SetEnabled(const V: Boolean);
begin
  if FEnabled = V then
      Exit;
  FEnabled := V;
  if not V then
    begin
      FIsPressed := False;
      FIsHover := False;
    end;
  Repaint;
end;

procedure TUIView.SetBounds(const V: TUIRect);
var
  OldW, OldH: TDEFloat;
begin
  OldW := FWidth;
  OldH := FHeight;
  FLeft := V[0, 0];
  FTop := V[0, 1];
  FWidth := V[1, 0] - V[0, 0];
  FHeight := V[1, 1] - V[0, 1];
  if FWidth < 0 then
      FWidth := 0;
  if FHeight < 0 then
      FHeight := 0;
  { Children first: anchors and docking need the new size, and a widget's own
    DoBoundsChanged (a window's content area) must see already arranged
    children so it can fit itself to them. }
  LayoutChildren(OldW, OldH);
  DoBoundsChanged;
  Repaint;
end;

function TUIView.GetBounds: TUIRect;
begin
  Result := UIRectWH(FLeft, FTop, FWidth, FHeight);
end;

function TUIView.GetClientRect: TUIRect;
begin
  Result := UIRectWH(0, 0, FWidth, FHeight);
end;

procedure TUIView.SetAnchors(const V: TUIAnchors);
begin
  if FAnchors = V then
      Exit;
  FAnchors := V;
  Repaint;
end;

procedure TUIView.SetAlign(const V: TUIAlignMode);
begin
  if FAlign = V then
      Exit;
  FAlign := V;
  { Docking only means something once a parent arranges us: ask it to run one
    pass now, so a host may set Align after the window is already on screen. }
  if FParent <> nil then
      FParent.NotifyChildLayout;
  NotifyChildLayout;
  Repaint;
end;

procedure TUIView.SetMargins(const V: TUIMargins);
begin
  FMargins := V;
  if FParent <> nil then
      FParent.NotifyChildLayout;
  Repaint;
end;

procedure TUIView.SetAutoSize(const V: Boolean);
begin
  if FAutoSize = V then
      Exit;
  FAutoSize := V;
  if FAutoSize then
      AutoSizeSelf;
end;

procedure TUIView.SetClipChildren(const V: Boolean);
begin
  if FClipChildren = V then
      Exit;
  FClipChildren := V;
  Repaint;
end;

procedure TUIView.NotifyChildLayout;
begin
  if Assigned(FOnChildLayout) then
      FOnChildLayout(Self);
end;

procedure TUIView.LayoutChildren(const OldW, OldH: TDEFloat);
var
  I: Integer;
  C: TUIView;
  DX, DY, L, T, W, H, AvailTop, AvailLeft, AvailRight, AvailBottom: TDEFloat;
  R: TUIRect;
  Dock: Boolean;
begin
  if FInLayout or (FChildren = nil) or (FChildren.Count = 0) then
      Exit;
  FInLayout := True;
  try
    DX := FWidth - OldW;
    DY := FHeight - OldH;
    AvailLeft := 0;
    AvailTop := 0;
    AvailRight := FWidth;
    AvailBottom := FHeight;
    for I := 0 to FChildren.Count - 1 do
      begin
        C := TUIView(FChildren[I]);
        Dock := C.FAlign <> ualNone;
        if Dock then
          begin
            L := AvailLeft + C.FMargins.Left;
            T := AvailTop + C.FMargins.Top;
            W := (AvailRight - AvailLeft) - C.FMargins.Left - C.FMargins.Right;
            H := (AvailBottom - AvailTop) - C.FMargins.Top - C.FMargins.Bottom;
            case C.FAlign of
              ualTop:
                begin
                  H := C.FHeight;
                  AvailTop := T + H + C.FMargins.Bottom;
                end;
              ualBottom:
                begin
                  H := C.FHeight;
                  T := AvailBottom - C.FMargins.Bottom - H;
                  AvailBottom := T - C.FMargins.Top;
                end;
              ualLeft:
                begin
                  W := C.FWidth;
                  AvailLeft := L + W + C.FMargins.Right;
                end;
              ualRight:
                begin
                  W := C.FWidth;
                  L := AvailRight - C.FMargins.Right - W;
                  AvailRight := L - C.FMargins.Left;
                end;
            end;
            if W < 0 then
                W := 0;
            if H < 0 then
                H := 0;
            R := UIRectWH(L, T, W, H);
            if (C.FLeft <> R[0, 0]) or (C.FTop <> R[0, 1]) or
               (C.FWidth <> W) or (C.FHeight <> H) then
                C.SetBounds(R);
            Continue;
          end;
        { Anchors.  A first size (OldW = 0) is not a resize: the host is placing
          the child, so nothing is adjusted and no child jumps to an edge. }
        if (OldW <= 0) and (OldH <= 0) then
            Continue;
        L := C.FLeft;
        T := C.FTop;
        W := C.FWidth;
        H := C.FHeight;
        if (akLeft in C.FAnchors) and (akRight in C.FAnchors) then
            W := W + DX
        else if akRight in C.FAnchors then
            L := L + DX
        else if not (akLeft in C.FAnchors) then
            { Neither edge named: keep the horizontal centre ratio, which is what
              a centred button in a dialog wants. }
            L := L + DX * 0.5;
        if (akTop in C.FAnchors) and (akBottom in C.FAnchors) then
            H := H + DY
        else if akBottom in C.FAnchors then
            T := T + DY
        else if not (akTop in C.FAnchors) then
            T := T + DY * 0.5;
        if W < 0 then
            W := 0;
        if H < 0 then
            H := 0;
        if (L <> C.FLeft) or (T <> C.FTop) or (W <> C.FWidth) or (H <> C.FHeight) then
            C.SetBounds(UIRectWH(L, T, W, H));
      end;
  finally
    FInLayout := False;
  end;
end;

procedure TUIView.DoAutoSize;
begin
  { A bare view has no content to measure. }
end;

procedure TUIView.AutoSizeSelf;
begin
  if FAutoSize then
      DoAutoSize;
end;

procedure TUIView.DoTick(const Dt: Double);
begin
end;

procedure TUIView.Tick(const Dt: Double);
var
  I: Integer;
begin
  if not FVisible then
      Exit;
  DoTick(Dt);
  for I := 0 to FChildren.Count - 1 do
      TUIView(FChildren[I]).Tick(Dt);
end;

function TUIView.ScreenRect: TUIRect;
var
  Base: TUIRect;
begin
  if FParent <> nil then
    begin
      Base := FParent.ScreenRect;
      Result := UIRectWH(Base[0, 0] + FLeft, Base[0, 1] + FTop, FWidth, FHeight);
    end
  else
      Result := GetBounds;
end;

function TUIView.LocalToScreen(const P: TUIPoint): TUIPoint;
var
  R: TUIRect;
begin
  R := ScreenRect;
  Result[0] := R[0, 0] + P[0];
  Result[1] := R[0, 1] + P[1];
end;

procedure TUIView.Repaint;
begin
  if FScene <> nil then
      FScene.Invalidate;
end;

procedure TUIView.RequestFocus;
begin
  if FScene <> nil then
      FScene.SetFocus(Self, frProgram);
end;

procedure TUIView.Focus;
begin
  { A host calls this, so it must be harmless on a view that is not mounted or
    one the scene considers unfocusable: the scene's SetFocus already ignores
    both, and going through RequestFocus keeps one code path. }
  if (not FVisible) or (not FEnabled) or (not FFocusable) then
      Exit;
  RequestFocus;
end;

procedure TUIView.SetCursor(const V: TUICursor);
begin
  FCursor := V;
  { The hovered view owns the cursor while the pointer is on it; a widget that
    changes its cursor mid hover must not have to wait for the next move. }
  if (FScene <> nil) and FIsHover then
      FScene.SetCursor(V);
end;

function TUIView.GetFocused: Boolean;
begin
  Result := (FScene <> nil) and (FScene.FFocus = Self);
end;

function TUIView.FocusRingRect: TUIRect;
begin
  Result := ScreenRect;
end;

procedure TUIView.PaintFocusRing(D: TDrawEngine);
begin
  if Focused and FShowFocusRing then
      UIFocusRing(D, Self, FocusRingRect);
end;

function TUIView.GetTheme: TUITheme;
begin
  if FScene <> nil then
      Result := FScene.Theme
  else
      Result := UIThemeDefault;
end;

procedure TUIView.DoPaint(D: TDrawEngine);
begin
  { A bare view draws nothing. }
end;

procedure TUIView.Paint(D: TDrawEngine);
var
  I: Integer;
  Child: TUIView;
  R: TUIRect;
begin
  if not FVisible then
      Exit;
  { The view paints itself first, *outside* its own child clip, so a window's
    drop shadow can still fall on the page while its children are cut to the
    client area. }
  DoPaint(D);
  if (FChildren = nil) or (FChildren.Count = 0) then
      Exit;
  if FClipChildren then
    begin
      R := ScreenRect;
      D.PushClip(R);
    end;
  try
    for I := 0 to FChildren.Count - 1 do
      begin
        Child := TUIView(FChildren[I]);
        Child.Paint(D);
      end;
  finally
    if FClipChildren then
        D.PopClip;
  end;
end;

procedure TUIView.DoBoundsChanged;
begin
end;

function TUIView.HitTestSelf(X, Y: TDEFloat): Boolean;
begin
  Result := UIContains(UIRectWH(0, 0, FWidth, FHeight), X, Y);
end;

function TUIView.HitTest(X, Y: TDEFloat): TUIView;
var
  I: Integer;
  R: TUIRect;
  Child: TUIView;
  LX, LY: TDEFloat;
begin
  Result := nil;
  if (not FVisible) or (not FEnabled) then
      Exit;
  R := ScreenRect;
  { Outside our own rectangle means the whole subtree is out: children live
    inside the parent's box, so this prune is exact, not a heuristic. }
  if not UIContains(R, X, Y) then
      Exit;
  for I := FChildren.Count - 1 downto 0 do
    begin
      Child := TUIView(FChildren[I]);
      Result := Child.HitTest(X, Y);
      if Result <> nil then
          Exit;
    end;
  if FHitTestable then
    begin
      LX := X - R[0, 0];
      LY := Y - R[0, 1];
      if HitTestSelf(LX, LY) then
          Result := Self;
    end;
end;

function TUIView.IsDescendantOf(AAncestor: TUIView): Boolean;
var
  V: TUIView;
begin
  Result := False;
  V := Self;
  while V <> nil do
    begin
      if V = AAncestor then
          Exit(True);
      V := V.Parent;
    end;
end;

procedure TUIView.MouseDown(const P: TUIPointerEvent; var Handled: Boolean);
begin
  if (not FVisible) or (not FEnabled) then
      Exit;
  FIsPressed := True;
  DoMouseDown(P, Handled);
end;

procedure TUIView.MouseMove(const P: TUIPointerEvent; var Handled: Boolean);
begin
  if not FVisible then
      Exit;
  DoMouseMove(P, Handled);
end;

procedure TUIView.MouseUp(const P: TUIPointerEvent; var Handled: Boolean);
var
  WasPressed: Boolean;
begin
  if not FVisible then
      Exit;
  WasPressed := FIsPressed;
  FIsPressed := False;
  if WasPressed then
      DoMouseUp(P, Handled);
end;

procedure TUIView.MouseWheel(const P: TUIPointerEvent; var Handled: Boolean);
begin
  if (not FVisible) or (not FEnabled) then
      Exit;
  DoMouseWheel(P, Handled);
end;

procedure TUIView.KeyDown(const K: TUIKeyEvent; var Handled: Boolean);
begin
  if (not FVisible) or (not FEnabled) then
      Exit;
  DoKeyDown(K, Handled);
end;

procedure TUIView.TextInput(const S: SystemString; var Handled: Boolean);
begin
  if (not FVisible) or (not FEnabled) then
      Exit;
  DoTextInput(S, Handled);
end;

procedure TUIView.Enter;
begin
  if FIsHover then
      Exit;
  FIsHover := True;
  DoEnter;
end;

procedure TUIView.Leave;
begin
  if not FIsHover then
      Exit;
  FIsHover := False;
  FIsPressed := False;
  DoLeave;
end;

procedure TUIView.DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean);
begin
end;

procedure TUIView.DoMouseMove(const P: TUIPointerEvent; var Handled: Boolean);
begin
end;

procedure TUIView.DoMouseUp(const P: TUIPointerEvent; var Handled: Boolean);
begin
end;

procedure TUIView.DoMouseWheel(const P: TUIPointerEvent; var Handled: Boolean);
begin
end;

procedure TUIView.DoKeyDown(const K: TUIKeyEvent; var Handled: Boolean);
begin
end;

procedure TUIView.DoTextInput(const S: SystemString; var Handled: Boolean);
begin
end;

procedure TUIView.DoEnter;
begin
  if FScene <> nil then
      FScene.SetCursor(FCursor);
end;

procedure TUIView.DoLeave;
begin
  Repaint;
end;

procedure TUIView.DoGotFocus(const Reason: TUIFocusReason);
begin
  Repaint;
end;

procedure TUIView.DoLostFocus;
begin
  Repaint;
end;

{ --------------------------------- TUIPanel ------------------------------- }

constructor TUIPanel.Create;
begin
  inherited Create;
  FFill := DEColor(0, 0, 0, 0);
  FStroke := DEColor(0, 0, 0, 0);
  FStrokeWidth := 1;
  FPadding := 0;
  FHitTestable := False;
end;

procedure TUIPanel.DoPaint(D: TDrawEngine);
var
  R: TUIRect;
begin
  R := ScreenRect;
  if FFill[3] > 0.001 then
      D.FillBox(R, FFill);
  if FStroke[3] > 0.001 then
      UIFrame(D, R, FStroke, Round(FStrokeWidth));
end;

{ --------------------------------- TUILabel ------------------------------- }

constructor TUILabel.Create;
begin
  inherited Create;
  FSize := 0;
  FColor := DEColor(0, 0, 0, 0);
  FAlign := uaLeft;
  FHitTestable := False;
  FText := '';
  { A caption that does not fit is shortened, not spilled: this is the default
    because the old behaviour (draw the whole string, let it leave the window)
    is never what a page wants. }
  FEllipsis := True;
end;

procedure TUILabel.SetText(const V: SystemString);
begin
  if FText = V then
      Exit;
  FText := V;
  if FAutoSize then
      AutoSizeSelf;
  Repaint;
end;

procedure TUILabel.SetSize(const V: TDEFloat);
begin
  if FSize = V then
      Exit;
  FSize := V;
  if FAutoSize then
      AutoSizeSelf;
  Repaint;
end;

procedure TUILabel.DoAutoSize;
var
  D: TDrawEngine;
  Sz, W, H: TDEFloat;
  Lines: Integer;
begin
  if Scene <> nil then
      D := Scene.Measurer
  else
      D := UISharedMeasurer;
  if FSize > 0 then
      Sz := FSize
  else
      Sz := Theme.FontSize;
  { A caption with a break is measured as a block: width is the longest line and
    height is one line per break.  Fitting it with the single line rule gave a
    two line caption a one line box, and the second line was then clipped away
    by the paint clip - the label looked truncated rather than wrapped. }
  if (Pos(#10, FText) > 0) or (Pos(#13, FText) > 0) then
    begin
      UITextBlockSize(D, FText, Sz, W, H, Lines);
      Bounds := UIRectWH(FLeft, FTop, W, H);
      Exit;
    end;
  W := UITextWidth(D, FText, Sz);
  { Height comes from a line, not from this string's own ink: "abc" has no
    ascender and "gyp" no cap, so an ink fit would give two labels in one row
    different heights and different baselines.  One measured line keeps a column
    of labels on the same rhythm and keeps a descender inside the box. }
  H := UILineHeight(D, Sz);
  Bounds := UIRectWH(FLeft, FTop, W, H);
end;

procedure TUILabel.DoPaint(D: TDrawEngine);
var
  R: TUIRect;
  Sz: TDEFloat;
  LH: TDEFloat;
  C: TDEColor;
  S: SystemString;
begin
  if FText = '' then
      Exit;
  R := ScreenRect;
  if FSize > 0 then
      Sz := FSize
  else
      Sz := Theme.FontSize;
  { A label is clipped to its own box, so a box shorter than the line box cuts
    the lower third off every glyph - the ink then reads as sawed off.  Grow the
    paint rect to one full line box, centred on the box the author gave us: the
    caption stays where it was put, and the descenders come back. }
  LH := UILineHeight(D, Sz);
  if UIRectHeight(R) < LH then
      R := UIRect(R[0, 0], (R[0, 1] + R[1, 1] - LH) * 0.5,
        R[1, 0], (R[0, 1] + R[1, 1] + LH) * 0.5);
  if FColor[3] > 0.001 then
      C := FColor
  else
      C := Theme.Ink;
  S := FText;
  { A break in the caption is painted line by line: one ink height would report
    a single line and hang the block off the first baseline. }
  if (Pos(#10, S) > 0) or (Pos(#13, S) > 0) then
    begin
      if UIClipText then
          D.PushClip(R);
      try
        UIDrawTextBlock(D, R, S, Sz, C, FAlign);
      finally
        if UIClipText then
            D.PopClip;
      end;
      Exit;
    end;
  if FEllipsis then
      S := UIFitText(D, S, Sz, UIRectWidth(R));
  { Even the fitted string can start one pixel left of the box on a backend
    whose advance rounds up, so the draw is clipped as well.  Both backends cut
    a picture exactly, and host text is a picture. }
  if UIClipText then
    begin
      D.PushClip(R);
      try
        case FAlign of
          uaCenter: UIDrawTextCentered(D, R, S, Sz, C);
          uaRight: UIDrawTextRight(D, R, S, Sz, C);
          else UIDrawTextLeft(D, R, S, Sz, C);
        end;
      finally
        D.PopClip;
      end;
    end
  else
    case FAlign of
      uaCenter: UIDrawTextCentered(D, R, S, Sz, C);
      uaRight: UIDrawTextRight(D, R, S, Sz, C);
      else UIDrawTextLeft(D, R, S, Sz, C);
    end;
end;

{ --------------------------------- TUIScene ------------------------------- }

constructor TUIScene.Create(W, H: TDEFloat);
begin
  inherited Create;
  FTheme := UIThemeDefault;
  FWidth := W;
  FHeight := H;
  FCaretOn := True;
  FCaretTime := 0;
  FCursor := ucDefault;
  FDirty := True;
  FAutoRaise := True;
  FOpaque := True;
  FModals := TList.Create;
  FRoot := TUIPanel.Create;
  FRoot.Name := 'root';
  FRoot.Bounds := UIRectWH(0, 0, W, H);
  FRoot.AttachScene(Self);
end;

destructor TUIScene.Destroy;
var
  R: TUIView;
  Guard: Integer;
begin
  { Dismiss popups while the tree is still whole.  A popup is owned by one widget
    (a combo owns its drop) but lives as a child of the root, and the root frees
    its children on the way down: an open drop would be freed by the root first
    and its owner would free it again, which is the access violation a combo used
    to leave behind when it was closed with the drop still down.  Closing them
    detaches and un-modalises them, so the owner is the only one left to free it. }
  Guard := 0;
  while (ModalTop <> nil) and (Guard < 64) do
    begin
      Inc(Guard);
      ModalTop.Dismiss;
    end;
  { Detach the tree before freeing it.  A widget destructor may still try to
    close a popup it owns, and a popup that believes it is on this scene would
    walk a half destroyed tree.  Clearing Scene first makes every such call a
    no-op. }
  R := FRoot;
  FRoot := nil;
  if R <> nil then
    begin
      R.AttachScene(nil);
      R.Free;
    end;
  FreeAndNil(FMeasureEngine);
  FreeAndNil(FModals);
  inherited Destroy;
end;

function TUIScene.ModalCount: Integer;
begin
  if FModals = nil then
      Result := 0
  else
      Result := FModals.Count;
end;

function TUIScene.ModalTop: TUIView;
begin
  if (FModals = nil) or (FModals.Count = 0) then
      Result := nil
  else
      Result := TUIView(FModals[FModals.Count - 1]);
end;

{ Depth first: the first tab stop under V in paint order, i.e. the control a
  person reaches with one Tab. }
function TUIScene.FindFirstStop(V: TUIView): TUIView;
var
  I: Integer;
  R: TUIView;
begin
  Result := nil;
  if V = nil then
      Exit;
  if V.Focusable and V.TabStop and V.Visible and V.Enabled then
      Exit(V);
  for I := 0 to V.ChildCount - 1 do
    begin
      R := FindFirstStop(V.Children[I]);
      if R <> nil then
          Exit(R);
    end;
end;

procedure TUIScene.PushModal(V: TUIView);
var
  First: TUIView;
begin
  if V = nil then
      Exit;
  if FModals.IndexOf(V) >= 0 then
      Exit;
  FModals.Add(V);
  { A modal that cannot take focus would leave the ring on a widget behind it,
    which then still receives the keyboard.  A window is not focusable itself,
    so the keyboard lands on the first stop the dialog offers. }
  First := FindFirstStop(V);
  if First <> nil then
      SetFocus(First, frProgram)
  else if V.Focusable then
      SetFocus(V, frProgram);
  RaiseView(V);
  Invalidate;
end;

procedure TUIScene.PopModal(const V: TUIView);
var
  N: Integer;
  Gone: TUIView;
begin
  if FModals.Count = 0 then
      Exit;
  if V = nil then
      N := FModals.Count - 1
  else
      N := FModals.IndexOf(V);
  if N < 0 then
      Exit;
  { Resolve the entry that is leaving: a caller that pops "the top" passes nil,
    and the focus test still has to name the view that is about to go away. }
  Gone := TUIView(FModals[N]);
  FModals.Delete(N);
  { Focus must not stay on a widget that just became unreachable: the host is
    free to destroy the dialog right after the pop, and a ring left inside it
    would be a dangling pointer on the next repaint. }
  if (FFocus <> nil) and ((FFocus = Gone) or FFocus.IsDescendantOf(Gone)) then
      SetFocus(nil, frProgram);
  if (ModalTop <> nil) and ((FFocus = nil) or (not FFocus.IsDescendantOf(ModalTop))) then
      SetFocus(ModalTop, frProgram);
  Invalidate;
end;

procedure TUIScene.RaiseView(V: TUIView);
var
  Top: TUIView;
  Keep: TUIView;
begin
  if V = nil then
      Exit;
  Top := V;
  while (Top.Parent <> nil) and (Top.Parent <> FRoot) do
      Top := Top.Parent;
  if Top.Parent <> FRoot then
      Exit;
  if FRoot.IndexOf(Top) = FRoot.ChildCount - 1 then
      Exit;
  { Re-raising detaches the window, which drops the focus ring if it was inside.
    Take it back after the window is back in the tree. }
  Keep := FFocus;
  FRoot.Remove(Top);
  FRoot.Add(Top);
  if (Keep <> nil) and Keep.IsDescendantOf(Top) then
      SetFocus(Keep, frProgram);
  Invalidate;
end;

{ The hit test entry point: with a modal on the stack only that subtree is
  reachable, so a click outside it is a no-op instead of a click on a window
  behind it. }
function TUIScene.HitTarget(X, Y: TDEFloat): TUIView;
var
  M: TUIView;
  N: Integer;
begin
  if FModals.Count = 0 then
    begin
      Result := FRoot.HitTest(X, Y);
      Exit;
    end;
  { Walk down the modal stack: a pass-through modal that does not contain the
    point hands it to the modal below, which is how a submenu and its parent
    share one pointer.  The first modal that is not pass-through ends the walk,
    so nothing behind a dialog is ever reachable. }
  Result := nil;
  for N := FModals.Count - 1 downto 0 do
    begin
      M := TUIView(FModals[N]);
      Result := M.HitTest(X, Y);
      if Result <> nil then
          Exit;
      if not M.FPassThrough then
          Exit;
    end;
end;

function TUIScene.GetMeasurer: TDrawEngine;
begin
  if FMeasureEngine = nil then
      FMeasureEngine := TDrawEngine.Create;
  Result := FMeasureEngine;
end;

procedure TUIScene.SetSize(W, H: TDEFloat);
begin
  FWidth := W;
  FHeight := H;
  FRoot.Bounds := UIRectWH(0, 0, W, H);
  Invalidate;
end;

procedure TUIScene.Resize(W, H: TDEFloat);
begin
  SetSize(W, H);
end;

function TUIScene.GetRoot: TUIPanel;
begin
  Result := FRoot;
end;

procedure TUIScene.Invalidate;
begin
  FDirty := True;
end;

procedure TUIScene.ClearDirty;
begin
  FDirty := False;
end;

procedure TUIScene.SetCursor(const V: TUICursor);
begin
  if FCursor = V then
      Exit;
  FCursor := V;
  if Assigned(FOnCursorChanged) then
      FOnCursorChanged(Self);
end;

procedure TUIScene.Tick(Dt: Double);
var
  I: Integer;
begin
  FCaretTime := FCaretTime + Dt;
  if FCaretTime >= UI_CARET_BLINK then
    begin
      FCaretTime := FCaretTime - UI_CARET_BLINK;
      FCaretOn := not FCaretOn;
      { Only a focused text field shows a caret, so only then is a repaint owed. }
      if (FFocus <> nil) and FFocus.Focusable then
          Invalidate;
    end;
  { Time-driven widget behaviour: a list decelerating after a flick, a window
    animating a restore.  Kept down the tree so every view gets the same clock
    the host already ticks for the caret. }
  if FRoot <> nil then
      FRoot.Tick(Dt);
  { Scene level ticks, used by the animation unit: a move can span several views
    and several owners, so the scene keeps a list rather than one slot. }
  if Length(FAnimTicks) > 0 then
      for I := 0 to High(FAnimTicks) do
          FAnimTicks[I](Dt);
end;

procedure TUIScene.AddAnimTick(const P: TUITickProc);
var
  N: Integer;
begin
  if not Assigned(P) then
      Exit;
  N := Length(FAnimTicks);
  SetLength(FAnimTicks, N + 1);
  FAnimTicks[N] := P;
end;

procedure TUIScene.RemoveAnimTick(const P: TUITickProc);
var
  I, N, J: Integer;
begin
  N := Length(FAnimTicks);
  for I := 0 to N - 1 do
      if (TMethod(FAnimTicks[I]).Code = TMethod(P).Code) and
         (TMethod(FAnimTicks[I]).Data = TMethod(P).Data) then
        begin
          for J := I to N - 2 do
              FAnimTicks[J] := FAnimTicks[J + 1];
          SetLength(FAnimTicks, N - 1);
          Exit;
        end;
end;

function TUIView.Contains(AView: TUIView): Boolean;
var
  I: Integer;
begin
  if AView = Self then
      Exit(True);
  if FChildren <> nil then
      for I := 0 to FChildren.Count - 1 do
          if TUIView(FChildren[I]).Contains(AView) then
              Exit(True);
  Result := False;
end;

function TUIScene.Contains(V: TUIView): Boolean;
begin
  Result := (FRoot <> nil) and FRoot.Contains(V);
end;

procedure TUIScene.Paint(D: TDrawEngine);
begin
  if FOpaque then
      D.FillBox(D.ScreenRect, FTheme.FormBg);
  FRoot.Paint(D);
end;

function TUIScene.PointerDown(X, Y: TDEFloat; Button: TUIPointerButton; Shift,
  Ctrl, Alt: Boolean; Source: TUIPointerSource): Boolean;
var
  P: TUIPointerEvent;
  V: TUIView;
  Handled: Boolean;
begin
  P.X := X;
  P.Y := Y;
  P.Button := Button;
  P.Wheel := 0;
  P.Shift := Shift;
  P.Ctrl := Ctrl;
  P.Alt := Alt;
  P.Source := Source;
  V := HitTarget(X, Y);
  Handled := False;
  if V <> nil then
    begin
      { Clicking anywhere in a window brings that window to the front: without
        this, two overlapping windows keep the oldest one on top forever. }
      if FAutoRaise then
          RaiseView(V);
      { Focus follows the click, but only a view that can take focus changes it:
        clicking a label or a panel must not drop the ring out of a field. }
      if V.Focusable then
          SetFocus(V, frPointer);
      FCapture := V;
      V.MouseDown(P, Handled);
    end
  else
    begin
      { A click outside a modal is swallowed, and it must not also drop the
        focus: the dialog keeps the keyboard until it is popped. }
      if ModalTop <> nil then
          ModalTop.DoOutsidePress(X, Y)
      else
          ClearFocus;
      FCapture := nil;
    end;
  Invalidate;
  Result := Handled;
end;

function TUIScene.PointerMove(X, Y: TDEFloat; Shift: Boolean; Ctrl: Boolean;
  Alt: Boolean; Source: TUIPointerSource): Boolean;
var
  P: TUIPointerEvent;
  V: TUIView;
  Handled: Boolean;
begin
  P.X := X;
  P.Y := Y;
  P.Button := pbLeft;
  P.Wheel := 0;
  P.Shift := Shift;
  P.Ctrl := Ctrl;
  P.Alt := Alt;
  P.Source := Source;
  Handled := False;
  { Capture wins: a pressed button or a dragged window keeps the pointer even
    when it leaves its own rectangle. }
  if FCapture <> nil then
    begin
      FCapture.MouseMove(P, Handled);
      Exit(Handled);
    end;
  V := HitTarget(X, Y);
  if V <> FHover then
    begin
      if FHover <> nil then
          FHover.Leave;
      FHover := V;
      if V <> nil then
        begin
          V.Enter;
          SetCursor(V.Cursor);
        end
      else
          SetCursor(ucDefault);
      Invalidate;
    end;
  if V <> nil then
      V.MouseMove(P, Handled);
  Result := Handled;
end;

function TUIScene.PointerUp(X, Y: TDEFloat; Button: TUIPointerButton; Shift,
  Ctrl, Alt: Boolean; Source: TUIPointerSource): Boolean;
var
  P: TUIPointerEvent;
  V: TUIView;
  Handled: Boolean;
begin
  P.X := X;
  P.Y := Y;
  P.Button := Button;
  P.Wheel := 0;
  P.Shift := Shift;
  P.Ctrl := Ctrl;
  P.Alt := Alt;
  P.Source := Source;
  Handled := False;
  if FCapture <> nil then
    begin
      V := FCapture;
      FCapture := nil;
      V.MouseUp(P, Handled);
    end
  else
    begin
      V := HitTarget(X, Y);
      if V <> nil then
          V.MouseUp(P, Handled);
    end;
  Invalidate;
  Result := Handled;
end;

procedure TUIScene.PointerLeave;
begin
  { A capture means a press is still down somewhere else on the canvas: the
    drag must keep receiving moves, so nothing is dropped here. }
  if FCapture <> nil then
      Exit;
  if FHover <> nil then
    begin
      FHover.Leave;
      FHover := nil;
      SetCursor(ucDefault);
      Invalidate;
    end;
end;

function TUIScene.PointerWheel(X, Y: TDEFloat; Delta: Integer): Boolean;
var
  P: TUIPointerEvent;
  V: TUIView;
  Handled: Boolean;
begin
  P.X := X;
  P.Y := Y;
  P.Button := pbLeft;
  P.Wheel := Delta;
  P.Shift := False;
  P.Ctrl := False;
  P.Alt := False;
  V := HitTarget(X, Y);
  Handled := False;
  if V <> nil then
      V.MouseWheel(P, Handled);
  Result := Handled;
end;

function TUIScene.KeyDown(Key: Word; Shift: Boolean; Ctrl: Boolean;
  Alt: Boolean): Boolean;
var
  K: TUIKeyEvent;
  Handled: Boolean;
begin
  K.Key := Key;
  K.Shift := Shift;
  K.Ctrl := Ctrl;
  K.Alt := Alt;
  Handled := False;
  if FFocus <> nil then
      FFocus.KeyDown(K, Handled);
  if (not Handled) and (Key = UIKey_Tab) then
    begin
      FocusNext(Shift);
      Handled := True;
    end;
  { Escape drops the focus ring.  Nothing else in the kernel reacts to it, so
    it doubles as the universal cancel for any widget that wants it first. }
  if (not Handled) and (Key = UIKey_Escape) and (FFocus <> nil) then
    begin
      ClearFocus;
      Handled := True;
    end;
  Result := Handled;
end;

function TUIScene.TextInput(const S: SystemString): Boolean;
var
  Handled: Boolean;
begin
  Handled := False;
  if S = '' then
      Exit(False);
  if FFocus <> nil then
      FFocus.TextInput(S, Handled);
  Result := Handled;
end;

procedure TUIScene.SetFocus(AView: TUIView; const Reason: TUIFocusReason);
begin
  if AView = FFocus then
      Exit;
  if FFocus <> nil then
      FFocus.DoLostFocus;
  FFocus := AView;
  if FFocus <> nil then
    begin
      FCaretOn := True;
      FCaretTime := 0;
      FFocus.DoGotFocus(Reason);
    end;
  if Assigned(FOnFocusChanged) then
      FOnFocusChanged(Self);
  Invalidate;
end;

procedure TUIScene.ClearFocus;
begin
  SetFocus(nil, frProgram);
end;

procedure TUIScene.ForgetSubtree(AView: TUIView);
begin
  if AView = nil then
      Exit;
  if (FCapture <> nil) and FCapture.IsDescendantOf(AView) then
      FCapture := nil;
  if (FHover <> nil) and FHover.IsDescendantOf(AView) then
    begin
      FHover.Leave;
      FHover := nil;
      SetCursor(ucDefault);
    end;
  if (FFocus <> nil) and FFocus.IsDescendantOf(AView) then
      SetFocus(nil, frProgram);
end;

procedure TUIScene.CollectTabOrder(AList: TList);

  procedure Walk(V: TUIView);
  var
    I: Integer;
  begin
    if (not V.Visible) or (not V.Enabled) then
        Exit;
    if V.Focusable and V.TabStop then
        AList.Add(V);
    for I := 0 to V.ChildCount - 1 do
        Walk(V.Children[I]);
  end;

begin
  Walk(FRoot);
end;

function TUIScene.FindView(const AName: SystemString): TUIView;

  function Walk(V: TUIView): TUIView;
  var
    I: Integer;
  begin
    Result := nil;
    if V = nil then
        Exit;
    if SameText(V.Name, AName) then
        Exit(V);
    for I := 0 to V.ChildCount - 1 do
      begin
        Result := Walk(V.Children[I]);
        if Result <> nil then
            Exit;
      end;
  end;

begin
  if AName = '' then
      Result := nil
  else
      Result := Walk(FRoot);
end;

procedure TUIScene.FocusNext(Back: Boolean);
var
  List: TList;
  Idx, I, N: Integer;
  Next: TUIView;
begin
  List := TList.Create;
  try
    CollectTabOrder(List);
    N := List.Count;
    if N = 0 then
      begin
        ClearFocus;
        Exit;
      end;
    Idx := List.IndexOf(FFocus);
    if Idx < 0 then
      begin
        if Back then
            I := N - 1
        else
            I := 0;
      end
    else
      begin
        if Back then
            I := (Idx - 1 + N) mod N
        else
            I := (Idx + 1) mod N;
      end;
    Next := TUIView(List[I]);
    if Back then
        SetFocus(Next, frShiftTab)
    else
        SetFocus(Next, frTab);
  finally
    FreeAndNil(List);
  end;
end;

{ Delphi 37 flags a bare finalization section as "declaration expected", so the
  unit carries an empty initialization in front of it.  The measurer itself is
  still created lazily on first use, never here. }
initialization

finalization
  FreeAndNil(UIMeasureEngine);

end.





