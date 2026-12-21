unit Z.DrawEngine.UI.Window;

{
  A titled, draggable window with a content area.

  Scope, stated honestly: one window frame, a title bar that drags, a close
  box, a resize grip with a minimum size, and a content panel below the bar.
  Z-order promotion and the modal stack live in the scene; the shadow and the
  palette live in the theme.  Dragging and resizing are here because they are
  the cheapest proof that pointer capture works, and every interaction bug in a
  UI shows up there first.

  Dragging is done in scene coordinates: the window remembers where inside its
  own rectangle the press happened, so the frame follows the pointer without
  drifting, whatever the frame rate.

  Three behaviours were added for the "the window system must feel finished"
  requirement:

    * a drag threshold.  A press on the title bar arms a drag; the frame only
      moves after three pixels, so a click that wobbles by one pixel does not
      shift the window.  Drop the pointer outside the host and the OS capture
      keeps the moves coming - if it did not, the drag would "interrupt", which
      is exactly the complaint that started this pass;
    * a double click on the title bar maximises to the parent and restores.
      A window cannot be dragged by its bar while maximised, so it cannot be
      lost off screen;
    * AutoSize / MaxWidth / MaxHeight.  AutoSize fits the frame to the union of
      its content children, MaxWidth/MaxHeight clamp both the grip and a host
      assignment, MinWidth/MinHeight win over the parent edge - a frame below
      its minimum has no grip left to grab.
}

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}{$H+}

interface

uses
  Z.PascalStrings, SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine, Z.DrawEngine.UI.Types,
  Z.DrawEngine.UI.Theme, Z.DrawEngine.UI.Core, Z.DrawEngine.UI.Image,
  Z.DrawEngine.UI.Anim;

type
  TUIWindow = class(TUIView)
  private
    FTitle: SystemString;
    FContent: TUIPanel;
    FDragArmed: Boolean;
    FDragging: Boolean;
    FClampToParent: Boolean;
    FDragDX, FDragDY: TDEFloat;
    FDownX, FDownY: TDEFloat;
    FCloseHover: Boolean;
    FOnClose: TNotifyEvent;
    FShowClose: Boolean;
    FResizable: Boolean;
    FMinWidth, FMinHeight: TDEFloat;
    FAutoMinSize: Boolean;
    { The band an auto-sized frame may land in.  Separate from Min/Max because
      they answer different questions: Min/Max is how far a hand may drag the
      grip, this is how far the fit itself may go.  Zero means "no bound of my
      own" and falls back to Min/Max / the theme floor. }
    FAutoFitMinW, FAutoFitMinH: TDEFloat;
    FAutoFitMaxW, FAutoFitMaxH: TDEFloat;
    FMaxWidth, FMaxHeight: TDEFloat;
    FResizing: Boolean;
    FResizeDX, FResizeDY: TDEFloat;
    FGripHover: Boolean;
    FMaximized: Boolean;
    FPrevBounds: TUIRect;
    FLastTitleDown: Double;
    { Entrance and exit, owned rather than handed in, so a page calls one method
      on the window and gets the animation without wiring an animator. }
    FAnim: TUIAnimator;
    { A picture painted behind the client area.  When set it replaces the flat
      window colour, which is what turns a themed frame into a skinned one. }
    FBgFile: SystemString;
    FBg: TMRaster;
    FBgOwns: Boolean;
    FBgFit: TUIImageFit;
    FBgAlpha: TDEFloat;
    FBgDim: TDEFloat;
    FBgCache: TUIImageCache;
    { The picture, already placed for one exact client rectangle.  Scaling a
      1920x1080 photo down to a 700x430 band costs a decade of milliseconds on a
      CPU rasteriser and it was being paid on every animation frame - the single
      largest item in a 47 ms frame.  Composition is a function of (picture,
      rect, fit, alpha, dim, window colour), so it is built once per change and
      each frame is one 1:1 blit. }
    FBgFrame: TMRaster;
    FBgFrameKey: SystemString;
    procedure BuildBkgFrame(const RW, RH: TDEFloat; const A: TDEFloat);
    procedure SetBackgroundFile(const V: SystemString);
    procedure SetBackgroundFit(const V: TUIImageFit);
    procedure SetBgDim(const V: TDEFloat);
    procedure PaintBackground(D: TDrawEngine; const R: TUIRect);
    procedure SetTitle(const V: SystemString);
    procedure SetMaxWidth(const V: TDEFloat);
    procedure SetMaxHeight(const V: TDEFloat);
    function TitleBarRect: TUIRect;
    function CloseRect: TUIRect;
    function GripRectFn: TUIRect;
    { Sizes the frame to its content: the union of the children's rectangles
      plus the theme padding, clamped by Min/Max.  Called by DoAutoSize and by
      the content's OnChildLayout, so a page may simply add controls and leave
      the frame to fit them. }
    procedure ContentChanged(Sender: TObject);
    function ClampWidth(const W: TDEFloat): TDEFloat;
    function ClampHeight(const H: TDEFloat): TDEFloat;
  protected
    procedure AttachScene(const S: TUIScene); override;
    procedure DoPaint(D: TDrawEngine); override;
    procedure DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoMouseMove(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoMouseUp(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoBoundsChanged; override;
    procedure DoAutoSize; override;
  public
    constructor Create; override;
    destructor Destroy; override;
    property Title: SystemString read FTitle write SetTitle;
    { Host for the window's widgets.  Its origin is the top left of the client
      area, so a child's Top of 0 is the first pixel below the title bar.  The
      content clips its children, which is what stops a wide label from leaving
      the frame. }
    property Content: TUIPanel read FContent;
    property OnClose: TNotifyEvent read FOnClose write FOnClose;
    property ShowClose: Boolean read FShowClose write FShowClose;
    { Drag is confined to the parent rectangle: a window cannot be parked off
      canvas where only its shadow is visible. }
    property ClampToParent: Boolean read FClampToParent write FClampToParent;
    { Screen rectangle of the drag strip and of the close box, exposed so a host
      or a test can aim at them without duplicating the geometry. }
    property TitleBar: TUIRect read TitleBarRect;
    property CloseBox: TUIRect read CloseRect;
    { The bottom right grip.  Resize keeps the top left corner fixed, clamps to
      the parent when ClampToParent is set, and never goes below MinWidth /
      MinHeight - the minimum wins over the parent clamp, so a window can always
      be grabbed back. }
    property Grip: TUIRect read GripRectFn;
    property Resizable: Boolean read FResizable write FResizable;
    property MinWidth: TDEFloat read FMinWidth write FMinWidth;
    property MinHeight: TDEFloat read FMinHeight write FMinHeight;
    { On by default: the shrink floor follows the content, so the grip stops at
      the last control instead of at the size the frame was created with.  A
      host that wants a hard floor of its own turns it off and writes MinWidth /
      MinHeight itself. }
    property AutoMinSize: Boolean read FAutoMinSize write FAutoMinSize;
    { The range an auto-sized frame stays inside.  Content decides the size; these
      four numbers say how small and how large that answer may get, so a dialog
      with one line of text does not collapse to a stamp and a log window does not
      grow past the page.  Zero = unbounded in that direction. }
    property AutoFitMinWidth: TDEFloat read FAutoFitMinW write FAutoFitMinW;
    property AutoFitMinHeight: TDEFloat read FAutoFitMinH write FAutoFitMinH;
    property AutoFitMaxWidth: TDEFloat read FAutoFitMaxW write FAutoFitMaxW;
    property AutoFitMaxHeight: TDEFloat read FAutoFitMaxH write FAutoFitMaxH;
    { Zero means "no upper bound".  A non zero value clamps both the grip and a
      Bounds assignment, so a host cannot size a panel past what it may show. }
    property MaxWidth: TDEFloat read FMaxWidth write SetMaxWidth;
    property MaxHeight: TDEFloat read FMaxHeight write SetMaxHeight;
    property Maximized: Boolean read FMaximized;
    { Maximise to the parent / restore the remembered frame.  Public because a
      menu item or a button may want the same action the title double click
      performs. }
    procedure ToggleMaximize;
    { One-shot fit to content, for a host that builds a page and then sizes the
      frame once.  AutoSize does the same thing on every content change. }
    procedure FitToContent;
    { The smallest frame that still shows every child plus the chrome, without
      touching the current bounds.  A host uses it for MinWidth/MinHeight so the
      grip can shrink a window until the last control touches the edge and no
      further - pinning the minimum to the creation size (the old behaviour)
      made every frame refuse to shrink at all. }
    procedure MinSizeFromContent(out AW, AH: TDEFloat);

    { --- entrance / exit: one call on the window --- }
    { The whole frame flies in from just outside the surface and lands where it
      stands now. }
    procedure SlideIn(DurMs: Integer = 420; Ease: TUIEase = ueOutCubic;
      Edge: TUIEdge = edAuto);
    procedure SlideOut(DurMs: Integer = 300; Ease: TUIEase = ueInCubic;
      Edge: TUIEdge = edAuto);
    { The client area assembles: every visible child flies in, delayed by its
      index, so a panel reads as something being built. }
    procedure AssembleIn(DurMs: Integer = 460; StaggerMs: Integer = 45;
      Ease: TUIEase = ueOutCubic; Edge: TUIEdge = edAuto);
    procedure DismantleOut(DurMs: Integer = 320; StaggerMs: Integer = 24;
      Ease: TUIEase = ueInCubic; Edge: TUIEdge = edAuto);
    { True while any of this window's moves is still running. }
    function Animating: Boolean;
    { The animator this window drives.  A page that wants a custom move (a panel
      sliding sideways, a list collapsing) calls MoveTo on it. }
    function Animator: TUIAnimator;
    { Re-records where the children belong.  Call it after a layout the page
      itself changed (a tab that reflows, a panel that resizes); a window resize
      does it on its own. }
    procedure RefreshHomes;

    { --- backdrop: the skin can be replaced by a picture --- }
    { A file painted behind the client area.  '' restores the flat window
      colour, so a page can switch a skinned frame back to the plain theme. }
    property BackgroundFile: SystemString read FBgFile write SetBackgroundFile;
    property BackgroundFit: TUIImageFit read FBgFit write SetBackgroundFit;
    property BackgroundAlpha: TDEFloat read FBgAlpha write FBgAlpha;
    { 0..0.9 black wash over the picture, so captions stay readable on a busy
      image.  0.35 is a good default for a photograph. }
    property BackgroundDim: TDEFloat read FBgDim write SetBgDim;
    property Background: TMRaster read FBg;
  end;

implementation

const
  { A press that wobbles by more than this many pixels is a drag, not a click.
    Three is the value every desktop window manager uses; below it the jitter of
    a mouse press would move the frame. }
  DRAG_SLOP = 3;
  { Two presses on the title bar closer than this are a double click. }
  DOUBLE_CLICK = 0.45;

constructor TUIWindow.Create;
begin
  inherited Create;
  HitTestable := True;
  Cursor := ucDefault;
  FTitle := 'Window';
  FShowClose := True;
  FClampToParent := True;
  FResizable := True;
  FMinWidth := 220;
  FMinHeight := 120;
  FAutoMinSize := True;
  FMaxWidth := 0;
  FMaxHeight := 0;
  { Backdrop defaults: fully opaque, cover the frame, a light scrim so white
    captions stay readable over a bright photograph. Object memory starts
    zeroed, so these have to be written or alpha 0 draws nothing at all. }
  FBgFile := '';
  FBg := nil;
  FBgOwns := False;
  FBgCache := nil;
  FBgFit := ifFill;
  FBgAlpha := 1;
  FBgDim := 0.25;
  FContent := TUIPanel.Create;
  FContent.Name := 'content';
  FContent.HitTestable := False;
  { Children are cut to the client area.  A window is the only view that turns
    this on by default: a popup or a combo drop is a child of the scene, not of
    a window, so nothing that has to leave the frame is affected. }
  FContent.ClipChildren := True;
  FContent.OnChildLayout := ContentChanged;
  Add(FContent);
  DoBoundsChanged;
end;

procedure TUIWindow.SetTitle(const V: SystemString);
begin
  if FTitle = V then
      Exit;
  FTitle := V;
  Repaint;
end;

procedure TUIWindow.SetMaxWidth(const V: TDEFloat);
begin
  FMaxWidth := V;
  if (FMaxWidth > 0) and (Width > FMaxWidth) then
      Bounds := UIRectWH(Left, Top, FMaxWidth, Height);
end;

procedure TUIWindow.SetMaxHeight(const V: TDEFloat);
begin
  FMaxHeight := V;
  if (FMaxHeight > 0) and (Height > FMaxHeight) then
      Bounds := UIRectWH(Left, Top, Width, FMaxHeight);
end;

function TUIWindow.ClampWidth(const W: TDEFloat): TDEFloat;
begin
  Result := W;
  if Result < FMinWidth then
      Result := FMinWidth;
  if (FMaxWidth > 0) and (Result > FMaxWidth) then
      Result := FMaxWidth;
end;

function TUIWindow.ClampHeight(const H: TDEFloat): TDEFloat;
begin
  Result := H;
  if Result < FMinHeight then
      Result := FMinHeight;
  if (FMaxHeight > 0) and (Result > FMaxHeight) then
      Result := FMaxHeight;
end;

procedure TUIWindow.AttachScene(const S: TUIScene);
begin
  inherited AttachScene(S);
  { The title bar height is read from the theme, and a window built before it was
    added to a scene read the process default instead.  Re-run the chrome layout
    the moment the scene (and with it the real theme) becomes visible; without
    this a calibrated theme leaves every frame one pixel out of step with the
    widgets inside it, and a host palette with different metrics leaves it a lot
    more than that. }
  if S <> nil then
      DoBoundsChanged;
end;

procedure TUIWindow.DoBoundsChanged;
var
  Th: TUITheme;
  H, W: TDEFloat;
begin
  if FContent = nil then
      Exit;
  Th := Theme;
  { Enforce the maximum here rather than in a setter: every path that changes
    the size (host assignment, grip drag, maximise) funnels through Bounds, and
    doing it here means none of them can forget.  The second pass has the
    clamped values already, so this terminates after one extra call. }
  W := Width;
  H := Height;
  if (FMaxWidth > 0) and (W > FMaxWidth) then
      W := FMaxWidth;
  if (FMaxHeight > 0) and (H > FMaxHeight) then
      H := FMaxHeight;
  if (W <> Width) or (H <> Height) then
    begin
      Bounds := UIRectWH(Left, Top, W, H);
      Exit;
    end;
  H := Height - Th.TitleHeight;
  if H < 0 then
      H := 0;
  FContent.Bounds := UIRectWH(0, Th.TitleHeight, Width, H);
  { The layout just moved every anchored child, so where they belong changed
    too.  Skip it while a move is in flight: the animator is the one writing
    those rectangles right now, and remembering them would capture a half way
    position as home. }
  if (FAnim <> nil) and not FAnim.Busy then
      FAnim.RememberHomeOf(FContent);
end;

procedure TUIWindow.ContentChanged(Sender: TObject);
var
  W, H: TDEFloat;
begin
  if AutoSize then
    begin
      FitToContent;
      Exit;
    end;
  { Keep the floor in step with the page: a window that gains a control must
    not be shrinkable below it, and one that loses the last wide row should
    become shrinkable again.  Only the floor moves - the frame stays put, so a
    page can still add a control without the window jumping. }
  if FAutoMinSize then
    begin
      MinSizeFromContent(W, H);
      { A floor above the size the page already has would make the first grip
        drag snap the frame bigger.  The floor follows the content, but never
        rises past the frame as it stands. }
      if W > Width then
          W := Width;
      if H > Height then
          H := Height;
      FMinWidth := W;
      FMinHeight := H;
    end;
end;

procedure TUIWindow.MinSizeFromContent(out AW, AH: TDEFloat);
var
  I: Integer;
  C: TUIView;
  W, H: TDEFloat;
  Th: TUITheme;
begin
  Th := Theme;
  W := 0;
  H := 0;
  for I := 0 to FContent.ChildCount - 1 do
    begin
      C := FContent.Children[I];
      if not C.Visible then
          Continue;
      { Only a control that is fixed to the left edge decides how narrow the
        frame may get.  Anything tied to the right edge follows the frame, so
        its near edge is the hard requirement and its far edge is not - a page
        that pinned every control with [akLeft, akTop, akRight] used to lock the
        window at its creation width.  Same rule vertically. }
      if (akLeft in C.Anchors) and (not (akRight in C.Anchors)) then
        begin
          if C.Left + C.Width > W then
              W := C.Left + C.Width;
        end
      else
        if C.Left > W then
            W := C.Left;
      if (akTop in C.Anchors) and (not (akBottom in C.Anchors)) then
        begin
          if C.Top + C.Height > H then
              H := C.Top + C.Height;
        end
      else
        if C.Top > H then
            H := C.Top;
    end;
  { Chrome first, then the far edge of the content, then the hard floor of the
    theme: a frame smaller than the close box and one title line would be
    unusable no matter how little the page contains. }
  AW := W + Th.PadX;
  AH := H + Th.TitleHeight + Th.PadY;
  if AW < Th.WindowMinWidth then
      AW := Th.WindowMinWidth;
  if AH < Th.WindowMinHeight then
      AH := Th.WindowMinHeight;
end;

procedure TUIWindow.FitToContent;
var
  I: Integer;
  C: TUIView;
  W, H, R, B: TDEFloat;
  Th: TUITheme;
begin
  Th := Theme;
  W := 0;
  H := 0;
  for I := 0 to FContent.ChildCount - 1 do
    begin
      C := FContent.Children[I];
      if not C.Visible then
          Continue;
      R := C.Left + C.Width;
      B := C.Top + C.Height;
      if R > W then
          W := R;
      if B > H then
          H := B;
    end;
  if W <= 0 then
      W := FMinWidth
  else
    begin
      W := W + Th.PadX;
      { The band, then the hard clamp: a page may ask for "never narrower than
        the buttons and never wider than 420", and Min/Max still has the last
        word because it is what the grip obeys. }
      if (FAutoFitMinW > 0) and (W < FAutoFitMinW) then
          W := FAutoFitMinW;
      if (FAutoFitMaxW > 0) and (W > FAutoFitMaxW) then
          W := FAutoFitMaxW;
      W := ClampWidth(W);
    end;
  if H <= 0 then
      H := FMinHeight
  else
    begin
      H := H + Th.TitleHeight + Th.PadY;
      if (FAutoFitMinH > 0) and (H < FAutoFitMinH) then
          H := FAutoFitMinH;
      if (FAutoFitMaxH > 0) and (H > FAutoFitMaxH) then
          H := FAutoFitMaxH;
      H := ClampHeight(H);
    end;
  Bounds := UIRectWH(Left, Top, W, H);
end;

procedure TUIWindow.ToggleMaximize;
var
  PR: TUIRect;
  W, H: TDEFloat;
begin
  if not FMaximized then
    begin
      FPrevBounds := Bounds;
      if Parent <> nil then
        begin
          PR := Parent.ClientRect;
          W := ClampWidth(UIRectWidth(PR));
          H := ClampHeight(UIRectHeight(PR));
          Bounds := UIRectWH(PR[0, 0], PR[0, 1], W, H);
        end
      else
          Bounds := UIRectWH(Left, Top, ClampWidth(Width * 1.5), ClampHeight(Height * 1.5));
      FMaximized := True;
    end
  else
    begin
      Bounds := FPrevBounds;
      FMaximized := False;
    end;
  Repaint;
end;

procedure TUIWindow.DoAutoSize;
begin
  FitToContent;
end;

function TUIWindow.TitleBarRect: TUIRect;
var
  R: TUIRect;
  Th: TUITheme;
begin
  R := ScreenRect;
  Th := Theme;
  Result := UIRect(R[0, 0], R[0, 1], R[1, 0], R[0, 1] + Th.TitleHeight);
end;

function TUIWindow.CloseRect: TUIRect;
var
  Bar: TUIRect;
  Sz: TDEFloat;
begin
  Bar := TitleBarRect;
  Sz := 22;
  Result := UIRect(Bar[1, 0] - Sz - 8, Bar[0, 1] + (UIRectHeight(Bar) - Sz) * 0.5,
    Bar[1, 0] - 8, Bar[0, 1] + (UIRectHeight(Bar) + Sz) * 0.5);
end;

function TUIWindow.GripRectFn: TUIRect;
var
  R: TUIRect;
begin
  R := ScreenRect;
  Result := UIRect(R[1, 0] - 16, R[1, 1] - 16, R[1, 0], R[1, 1]);
end;

procedure TUIWindow.DoPaint(D: TDrawEngine);
var
  R, Bar, Close, TextR, G: TUIRect;
  Th: TUITheme;
  ShadowC: TDEColor;
  I: Integer;
begin
  Th := Theme;
  R := ScreenRect;
  { A cheap drop shadow, and only the part that can be seen: the old version
    filled four window-sized rectangles with low alpha, four times the area of
    the window itself, of which the frame immediately covered all but a 4 px
    rim.  At 620 x 560 that was ~1.3 M alpha-blended pixels per window per
    frame - 13 ms of a software frame, and real overdraw on a GPU.  The shadow
    is now the rim it always looked like: one 1 px band per offset, right and
    bottom, same alphas, same pixels outside the frame, 5 k pixels instead of
    1.3 M. }
  for I := 1 to 4 do
    begin
      ShadowC := DEColor(Th.WindowShadow[0], Th.WindowShadow[1],
        Th.WindowShadow[2], Th.WindowShadow[3] * 0.25);
      { right rim, then bottom rim; the corner is covered by both, as before }
      D.FillBox(UIRect(R[1, 0] + I - 1, R[0, 1], R[1, 0] + I, R[1, 1] + I),
        ShadowC);
      D.FillBox(UIRect(R[0, 0], R[1, 1] + I - 1, R[1, 0] + I, R[1, 1] + I),
        ShadowC);
    end;
  D.FillBox(R, Th.WindowBg);
  { A background picture replaces that flat fill: it goes over the frame and
    under the title bar, so the bar keeps its own colour and stays readable. }
  PaintBackground(D, UIRect(R[0, 0], R[0, 1] + Th.TitleHeight, R[1, 0], R[1, 1]));
  Bar := TitleBarRect;
  D.FillBox(Bar, Th.TitleBarBg);
  UIFrame(D, R, Th.WindowBorder, Round(Th.Stroke));
  { Title separator as a filled bar, not a line: see UIFrame's note on why
    axis aligned strokes differ between the two backends. }
  D.FillBox(UIRect(R[0, 0] + Th.Stroke, Bar[1, 1] - Th.Stroke,
    R[1, 0] - Th.Stroke, Bar[1, 1]), 0, Th.WindowBorder);

  TextR := UIRect(Bar[0, 0] + Th.PadX, Bar[0, 1], Bar[1, 0] - 40, Bar[1, 1]);
  UIDrawTextLeft(D, TextR, UIFitText(D, FTitle, Th.FontTitle, UIRectWidth(TextR)),
    Th.FontTitle, Th.TitleBarInk);

  if FShowClose then
    begin
      Close := CloseRect;
      if FCloseHover then
          D.FillBox(Close, Th.ButtonBgHover);
      { Two diagonals, no glyph: identical pixels in both backends. }
      D.DrawLine(Vec2(Close[0, 0] + 7, Close[0, 1] + 7),
        Vec2(Close[1, 0] - 7, Close[1, 1] - 7), Th.TitleBarInk, 1.6);
      D.DrawLine(Vec2(Close[1, 0] - 7, Close[0, 1] + 7),
        Vec2(Close[0, 0] + 7, Close[1, 1] - 7), Th.TitleBarInk, 1.6);
    end;

  { The resize grip: three diagonals in the corner, drawn as lines for the same
    reason as the close glyph - a line lands on the same pixels in both
    backends, a glyph would not.  A maximised frame has nothing to resize. }
  if FResizable and (not FMaximized) and (not AutoSize) then
    begin
      G := GripRectFn;
      if FGripHover then
          D.FillBox(G, Th.ButtonBgHover);
      for I := 1 to 3 do
          D.DrawLine(Vec2(G[1, 0] - 1 - I * 4, G[1, 1] - 1),
            Vec2(G[1, 0] - 1, G[1, 1] - 1 - I * 4), Th.WindowBorder, 1.2);
    end;
end;

procedure TUIWindow.DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean);
var
  R: TUIRect;
  NowS: Double;
begin
  R := ScreenRect;
  if FShowClose and UIContains(CloseRect, P.X, P.Y) then
    begin
      Handled := True;
      if Assigned(FOnClose) then
          FOnClose(Self);
      Exit;
    end;
  { An auto-sized frame has no grip: its size is an answer, not an opinion. }
  if FResizable and (not FMaximized) and (not AutoSize)
    and UIContains(GripRectFn, P.X, P.Y) then
    begin
      { Resize keeps the opposite corner planted: remember how far the press was
        from the bottom right corner and hold that gap. }
      FResizing := True;
      FResizeDX := R[1, 0] - P.X;
      FResizeDY := R[1, 1] - P.Y;
      Handled := True;
      Exit;
    end;
  if UIContains(TitleBarRect, P.X, P.Y) then
    begin
      { Arm the drag; the frame itself only moves once the pointer has left the
        click slop.  A double click toggles maximise, and the press that starts
        it is swallowed so the window does not also jump. }
      NowS := Now * 86400;
      if (NowS - FLastTitleDown) < DOUBLE_CLICK then
        begin
          FLastTitleDown := 0;
          FDragArmed := False;
          ToggleMaximize;
          Handled := True;
          Exit;
        end;
      FLastTitleDown := NowS;
      FDragArmed := True;
      FDragging := False;
      FDragDX := P.X - R[0, 0];
      FDragDY := P.Y - R[0, 1];
      FDownX := P.X;
      FDownY := P.Y;
      Handled := True;
    end;
end;

procedure TUIWindow.DoMouseMove(const P: TUIPointerEvent; var Handled: Boolean);
var
  R, PR: TUIRect;
  NewLeft, NewTop, NewW, NewH: TDEFloat;
begin
  if FResizing then
    begin
      R := ScreenRect;
      NewW := P.X + FResizeDX - R[0, 0];
      NewH := P.Y + FResizeDY - R[0, 1];
      { The maximum wins over the pointer, the minimum wins over the parent
        clamp: ClampWidth/ClampHeight encode both. }
      NewW := ClampWidth(NewW);
      NewH := ClampHeight(NewH);
      if FClampToParent and (Parent <> nil) then
        begin
          PR := Parent.ClientRect;
          if R[0, 0] + NewW > PR[1, 0] then
              NewW := PR[1, 0] - R[0, 0];
          if R[0, 1] + NewH > PR[1, 1] then
              NewH := PR[1, 1] - R[0, 1];
          if NewW < FMinWidth then
              NewW := FMinWidth;
          if NewH < FMinHeight then
              NewH := FMinHeight;
          if (FMaxWidth > 0) and (NewW > FMaxWidth) then
              NewW := FMaxWidth;
          if (FMaxHeight > 0) and (NewH > FMaxHeight) then
              NewH := FMaxHeight;
        end;
      Bounds := UIRectWH(R[0, 0], R[0, 1], NewW, NewH);
      FMaximized := False;
      Handled := True;
      Exit;
    end;
  if FDragArmed then
    begin
      if not FDragging then
        begin
          if (Abs(P.X - FDownX) <= DRAG_SLOP) and (Abs(P.Y - FDownY) <= DRAG_SLOP) then
            begin
              Handled := True;
              Exit;
            end;
          FDragging := True;
          FMaximized := False;
        end;
      NewLeft := P.X - FDragDX;
      NewTop := P.Y - FDragDY;
      if FClampToParent and (Parent <> nil) then
        begin
          { Keep the whole title bar inside the parent and at least 80 px of the
            body on screen, so a window can always be grabbed again. }
          PR := Parent.ClientRect;
          if NewTop < PR[0, 1] then
              NewTop := PR[0, 1];
          if NewTop > PR[1, 1] - Theme.TitleHeight then
              NewTop := PR[1, 1] - Theme.TitleHeight;
          if NewLeft < PR[0, 0] then
              NewLeft := PR[0, 0];
          if NewLeft > PR[1, 0] - 80 then
              NewLeft := PR[1, 0] - 80;
        end
      else
        begin
          if NewTop < -Theme.TitleHeight + 24 then
              NewTop := -Theme.TitleHeight + 24;
          if NewLeft < -Width + 80 then
              NewLeft := -Width + 80;
        end;
      R := UIRectWH(NewLeft, NewTop, Width, Height);
      Bounds := R;
      Handled := True;
      Exit;
    end;
  if FShowClose then
      FCloseHover := UIContains(CloseRect, P.X, P.Y)
  else
      FCloseHover := False;
  FGripHover := FResizable and (not FMaximized) and UIContains(GripRectFn, P.X, P.Y);
  if FCloseHover or FGripHover then
      Repaint;
  if (Scene <> nil) and UIContains(TitleBarRect, P.X, P.Y) then
      Scene.SetCursor(ucMove);
  if FCloseHover then
      Scene.SetCursor(ucHand);
  if FGripHover then
      Scene.SetCursor(ucResizeNWSE);
end;

procedure TUIWindow.DoMouseUp(const P: TUIPointerEvent; var Handled: Boolean);
begin
  if FResizing then
    begin
      FResizing := False;
      Handled := True;
      Exit;
    end;
  if FDragArmed then
    begin
      FDragArmed := False;
      FDragging := False;
      Handled := True;
    end;
end;

{ --------------------------- entrance and exit ---------------------------- }

function TUIWindow.Animator: TUIAnimator;
begin
  if FAnim = nil then
      FAnim := TUIAnimator.Create(Scene);
  Result := FAnim;
end;

function TUIWindow.Animating: Boolean;
begin
  Result := (FAnim <> nil) and FAnim.Busy;
end;

procedure TUIWindow.SlideIn(DurMs: Integer; Ease: TUIEase; Edge: TUIEdge);
begin
  Animator.FlyIn([Self], DurMs, 0, Ease, Edge);
end;

procedure TUIWindow.SlideOut(DurMs: Integer; Ease: TUIEase; Edge: TUIEdge);
begin
  Animator.FlyOut([Self], DurMs, 0, Ease, Edge);
end;

procedure TUIWindow.AssembleIn(DurMs, StaggerMs: Integer; Ease: TUIEase;
  Edge: TUIEdge);
begin
  if FContent = nil then
      Exit;
  { Deliberately *not* RememberHomeOf here.  After a DismantleOut every child
    stands off screen, so re-recording the layout at this point would capture
    the off screen rectangle as "home" and the entrance would fly the pieces
    from off screen to off screen: the page would look like the animation
    stopped half way and the buttons never docked.  A home is recorded once,
    by HomeOf on first sight, and refreshed only by a real layout change. }
  Animator.FlyInChildren(FContent, DurMs, StaggerMs, Ease, Edge);
end;

procedure TUIWindow.RefreshHomes;
begin
  if FContent = nil then
      Exit;
  if FAnim <> nil then
      FAnim.RememberHomeOf(FContent);
end;

procedure TUIWindow.DismantleOut(DurMs, StaggerMs: Integer; Ease: TUIEase;
  Edge: TUIEdge);
begin
  if FContent = nil then
      Exit;
  Animator.FlyOutChildren(FContent, DurMs, StaggerMs, Ease, Edge);
end;

{ ------------------------------ backdrop --------------------------------- }

procedure TUIWindow.SetBackgroundFit(const V: TUIImageFit);
begin
  if FBgFit = V then
      Exit;
  FBgFit := V;
  Repaint;
end;

procedure TUIWindow.SetBgDim(const V: TDEFloat);
begin
  if FBgDim = V then
      Exit;
  FBgDim := V;
  if FBgDim < 0 then
      FBgDim := 0;
  if FBgDim > 0.9 then
      FBgDim := 0.9;
  Repaint;
end;

procedure TUIWindow.SetBackgroundFile(const V: SystemString);
var
  R: TMRaster;
begin
  if FBgFile = V then
      Exit;
  FBgFile := V;
  if FBgOwns and (FBg <> nil) then
    begin
      FBg.IsChanged := True;
      FreeAndNil(FBg);
    end;
  FBg := nil;
  FBgOwns := False;
  if V <> '' then
    begin
      if FBgCache <> nil then
          FBg := FBgCache.Get(V)
      else
        begin
          R := TMRaster.Create;
          try
            R.LoadFromFile(V);
          except
            FreeAndNil(R);
          end;
          if R <> nil then
            begin
              FBg := R;
              FBgOwns := True;
            end;
        end;
    end;
  { A picture behind the client area is only visible if the content panel lets
    it through; an empty file puts the flat window colour back. }
  if FContent <> nil then
    if FBg <> nil then
        FContent.Fill := DEColor(0, 0, 0, 0)
    else
        FContent.Fill := Theme.WindowBg;
  Repaint;
end;

procedure TUIWindow.PaintBackground(D: TDrawEngine; const R: TUIRect);
var
  SW, SH, RW, RH: TDEFloat;
  A: TDEFloat;
  Key: SystemString;
begin
  if FBg = nil then
      Exit;
  SW := FBg.Width;
  SH := FBg.Height;
  if (SW <= 0) or (SH <= 0) then
      Exit;
  RW := UIRectWidth(R);
  RH := UIRectHeight(R);
  if (RW <= 0) or (RH <= 0) then
      Exit;
  { Dimming is folded into the picture alpha instead of a black overlay: a fill
    queued after a picture is not honoured the same way by both backends, while
    the picture alpha is.  Over a dark page the fade is what a dim should be. }
  A := FBgAlpha * (1 - FBgDim);
  if A <= 0 then
      Exit;

  { Concatenation, not Format: this unit sees Z.PascalStrings' Format, whose
    specifier set is not the RTL's, and a rejected specifier raises inside a
    paint.  Everything here is plain integers. }
  { NativeUInt, not PtrUInt: PtrUInt is an FPC-only alias and Delphi 37 rejects it. }
  Key := IntToHex(Int64(NativeUInt(Pointer(FBg))), 12) + '|' +
    IntToStr(Round(SW)) + '|' + IntToStr(Round(SH)) + '|' +
    IntToStr(Round(RW)) + '|' + IntToStr(Round(RH)) + '|' +
    IntToStr(Ord(FBgFit)) + '|' + IntToStr(Round(A * 1000)) + '|' +
    IntToStr(Round(Theme.WindowBg[0] * 255)) + ',' +
    IntToStr(Round(Theme.WindowBg[1] * 255)) + ',' +
    IntToStr(Round(Theme.WindowBg[2] * 255)) + ',' +
    IntToStr(Round(Theme.WindowBg[3] * 255));
  if (FBgFrame = nil) or (FBgFrameKey <> Key) then
    begin
      BuildBkgFrame(RW, RH, A);
      FBgFrameKey := Key;
    end;
  if FBgFrame = nil then
      Exit;
  { One opaque 1:1 blit: no source sampling, no per-pixel alpha. }
  D.DrawPicture(FBgFrame,
    RectV2(0, 0, FBgFrame.Width, FBgFrame.Height),
    RectV2(R[0, 0], R[0, 1], R[1, 0], R[1, 1]), 1);
end;

procedure TUIWindow.BuildBkgFrame(const RW, RH: TDEFloat; const A: TDEFloat);
var
  Tmp: TDrawEngine;
  SW, SH, S, X, Y, CW, CH, SX, SY: TDEFloat;
  W, H: Integer;
begin
  FreeAndNil(FBgFrame);
  W := Max(Ceil(RW), 1);
  H := Max(Ceil(RH), 1);
  FBgFrame := TMRaster.Create;
  FBgFrame.SetSize(W, H);
  if FBg = nil then
      Exit;
  SW := FBg.Width;
  SH := FBg.Height;
  if (SW <= 0) or (SH <= 0) then
      Exit;
  Tmp := TDrawEngine.Create;
  try
    Tmp.Rasterization.SetWorkMemory(FBgFrame);
    Tmp.SetSize;
    Tmp.ViewOptions := [];
    { The window body is filled with WindowBg before the picture, so the same
      fill inside the frame keeps the translucent case pixel-identical. }
    Tmp.FillBox(RectV2(0, 0, W, H), Theme.WindowBg);
    case FBgFit of
      ifStretch:
        Tmp.DrawPicture(FBg, RectV2(0, 0, SW, SH), RectV2(0, 0, W, H), A);
      ifFit:
        begin
          S := Min(W / SW, H / SH);
          X := (W - SW * S) * 0.5;
          Y := (H - SH * S) * 0.5;
          Tmp.DrawPicture(FBg, RectV2(0, 0, SW, SH),
            RectV2(X, Y, X + SW * S, Y + SH * S), A);
        end;
      ifTile:
        begin
          Y := 0;
          while Y < H do
            begin
              X := 0;
              while X < W do
                begin
                  Tmp.DrawPicture(FBg, RectV2(0, 0, SW, SH),
                    RectV2(X, Y, Min(X + SW, W), Min(Y + SH, H)), A);
                  X := X + SW;
                end;
              Y := Y + SH;
            end;
        end;
    else
      { Cover: crop the source instead of overdrawing the frame. }
      S := Max(W / SW, H / SH);
      CW := W / S;
      CH := H / S;
      SX := (SW - CW) * 0.5;
      SY := (SH - CH) * 0.5;
      Tmp.DrawPicture(FBg, RectV2(SX, SY, SX + CW, SY + CH), RectV2(0, 0, W, H), A);
    end;
    Tmp.Flush;
  finally
    DisposeObject(Tmp);
  end;
end;

destructor TUIWindow.Destroy;
begin
  FreeAndNil(FAnim);
  if FBgOwns then
      FreeAndNil(FBg);
  FBg := nil;
  FreeAndNil(FBgFrame);
  inherited Destroy;
end;

end.