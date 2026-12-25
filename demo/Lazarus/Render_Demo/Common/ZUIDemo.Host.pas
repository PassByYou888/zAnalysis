unit ZUIDemo.Host;

{
  Shared host for the UI demos in this folder.

  One form, one TDrawEngine_OpenGL view, one TUIScene.  A demo only fills the
  scene in BuildScene; input, theme, backend switching, the status line and the
  screenshot path live here, so six demos cannot drift apart.

  Layout
  ------
  A demo writes logical units - R(x, y, w, h) - and the host multiplies them by
  Scale, which is the whole geometry factor.  Type is NOT scaled with it: the
  theme's font sizes are absolute device pixels (body 16 px = 12 pt), so turning
  the geometry factor up for a touch screen grows the hit areas without turning
  the page into a poster.  Desktop: scale 1.0.  Touch: scale 1.25.

  Text
  ----
  The host installs a GDI text backend (ZUIDemo.GDIText) as the layer's
  IUITextRenderer.  That is what makes Chinese draw at all - the engine's baked
  atlas is a Latin subset - and it makes GL and software frames agree, because
  both paste the same raster.  F3 still flips the engine's own glyph cache, which
  is a separate mechanism (it only applies when no host backend is installed).

  Input
  -----
  Keys every demo shares
    F1   dark / light theme
    F2   GL <-> software rasteriser (same scene, two backends)
    F3   engine glyph cache on / off
    F4   desktop <-> touch profile
    F5   write ui_<demo>.png next to the binary and say so in the status line
    Tab  walk focus, Enter / Space activate, typing edits the focused field
    Ctrl+V / Ctrl+C / Ctrl+X / Ctrl+A in a focused field
    Esc  close the top modal (menu, drop-down, dialog)
  Chinese arrives through OnUTF8KeyPress, one codepoint at a time, so an IME
  commit lands in the field exactly like an ASCII keystroke.

  Touch profile
  -------------
  Single tap and drag only - no right button, no wheel, no hover.
    * geometry scale 1.25, so a 34 px row is a 42 px target
    * a 600 ms press with <10 px movement opens the context action (the same
      call a right-click makes), and the release that follows is swallowed so
      the underlying control does not also activate
    * lists pan by dragging the body and by dragging the scrollbar thumb
    * hints appear on press-and-hold instead of on hover

  Command line
  ------------
    <demo> --shot <file.png>     paint into a software raster, save, exit
    <demo> --glshot <file.png>   capture the real GL frame, save, exit
    <demo> --script <steps>      drive input before the shot (see RunScript)
    <demo> --touch               start in the touch profile
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Controls, Forms, Graphics, ExtCtrls, Math, Windows,
  Clipbrd, LazUTF8, LCLType,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.DrawEngine.LCL.OpenGL,
  Z.DrawEngine.UI.Types, Z.DrawEngine.UI.Theme, Z.DrawEngine.UI.Core,
  Z.DrawEngine.UI.Widgets, Z.DrawEngine.UI.Window, Z.DrawEngine.UI.List,
  Z.DrawEngine.UI.Popup, Z.DrawEngine.UI.Combo, Z.DrawEngine.UI.Text,
  ZUIDemo.GDIText, ZUIDemo.IME;

const
  { The logical client size every page in this batch is laid out for.  The
    scene is created at this size, and a --size start then looks to the views
    exactly like the user dragging the window bigger. }
  ZUI_DESIGN_W = 760;
  ZUI_DESIGN_H = 520;

type
  TZUIDemoForm = class(TForm)
    { Streamed from the demo .lfm; the host binds its events in FormShow. }
    GLView: TDrawEngine_OpenGL;
  private    FShotFile: string;
    { --dump: write every view's class, absolute rectangle and caption to a TSV
      once the page has settled, so a reviewer can hold the layout numbers and
      the painted pixels side by side instead of guessing from a screenshot. }
    FDumpFile: string;
    FScript: string;
    FScriptDone: Boolean;
  FShownTicks: Integer;
    FShotGL: Boolean;
    FHostTextOff: Boolean;
    { --trace: per tick and per frame timings into the run log.  A stutter that
      a person feels but a screenshot cannot show needs numbers. }
    FTrace: Boolean;
    FTraceN: Integer;
    FForceSoft: Boolean;
    FAutoSoftDone: Boolean;
    FShotTicks: Integer;
    FLastTick: QWord;
    { touch: press bookkeeping for the long press }
    FDownAt: QWord;
    FDownX, FDownY: Integer;
    FDown: Boolean;
    FDownMoved: Boolean;
    FLongFired: Boolean;
    FSwallowUp: Boolean;
    FClipMirror: string;
    { F6: every window on the page swaps its flat skin for one photograph, and
      back.  The point is that the skin is a layer, not the window itself - a
      theme change keeps working with a backdrop up. }
    FUseBackdrop: Boolean;
    FStartBackdrop: Boolean;
    FBackdropFile: string;
    procedure ToggleBackdrop;
    procedure DoShots;
    procedure BindView;
    procedure DoDump;
    { Diagnostic mode: replaces LCL's modal error box with one trace line plus
      an exit, so a headless run fails loudly instead of hanging in a dialog. }
    { --script step;step;... drives the scene with synthetic input, so a batch
      run can reach a state that needs clicks and typing without a mouse.
      Steps: down x,y | move x,y | up x,y | rdown x,y | key code | text string |
             wait n | touch on|off | theme n | dump
      dump prints the visible tree with screen rectangles to stdout, which is how
      a test finds out where a control really is instead of trusting the layout
      numbers in the demo source. }
    procedure RunScript(const S: string);
    { --bench: N synchronous repaints of the live view, one log line of cost. }
    procedure RunBench;
    { The "dump" verb: one line per view, indented by depth. }
    procedure DumpTree(V: TUIView; Depth: Integer);
    { Metrics that decide every row and title, printed above the tree so a run
      can tell a layout drift from a font drift without guessing. }
    procedure DumpTheme;
    procedure SyncClipboardToOS;
    procedure SyncClipboardFromOS;
    { Tells the IME where the insertion point is, so the candidate list opens
      under the field being typed into instead of in the corner of the window.
      Cheap and idempotent: it only talks to imm32 when the caret moved. }
    procedure UpdateIME;
  protected
    FView: TDrawEngine_OpenGL;
    FScene: TUIScene;
    FTimer: TTimer;
    FRaster: TMRaster;
    FSoftEng: TDrawEngine;
    FSoftware: Boolean;
    { Palette state.  One theme instance is rebuilt when the scheme or the
      geometry factor changes; the scene only borrows it. }
    FTheme: TUITheme;
    FThemeKind: TUIThemeKind;
    FUseGlyphCache: Boolean;
    { True while the host's own text backend answers.  F3 flips it, which is the
      switch between "GDI paints the captions" and "the engine's own atlas
      paints them"; the glyph sheet cache only has a say in the second case. }
    FHostText: Boolean;
    { What the GL context says it is, captured on the first frame. }
    FGLInfo: string;
    FStatus: TUILabel;
    FLegend: TUILabel;
    FScale: TDEFloat;
    FLogicalW, FLogicalH: Integer;
    FTip: TUIToolTip;
    FTouch: Boolean;
    FText: TGDITextRenderer;
    FTextRef: IUITextRenderer;
    { set when stdout was rebound to a log file for a scripted or headless run }
    FLogFile: string;
    FOutToFile: Boolean;
    { --size override, applied after the window exists so it goes through the
      same resize path a mouse drag uses }
    FSizeOverride: string;
    { --bench N: repaint the live GL view N times and report the frame cost.
      A frame rate argued about without a number is a guess; this prints the
      number into the run log, text build and texture upload included, because
      it drives the same Paint the user's eyes go through. }
    FBenchFrames: Integer;
    FBenchDone: Boolean;
    { last caret rectangle handed to the IME, client pixels; FIMESet is False
      while the focus is not in a text field and the IME is on its default spot }
    FIMECaret: TZUICaretRect;
    FIMESet: Boolean;

    { a demo fills this in; the host calls it once, before the first frame }
    procedure BuildScene; virtual; abstract;
    { hook for a demo that paints under the tree (grid, guides, artwork) }
    procedure PaintBackdrop(D: TDrawEngine); virtual;
    procedure Tick(Sender: TObject); virtual;
    { a demo that needs a key the scene does not consume (Esc on its own modal,
      a shortcut of its own) answers here first }
    procedure ExtraKey(Key: Word; Shift: TShiftState; var Handled: Boolean); virtual;
    { the same for a raw press, in device pixels: a demo that owns a context
      menu needs the point before the tree turns the press into a click }
    procedure ExtraPointerDown(Button: TMouseButton; X, Y: Integer;
      var Handled: Boolean); virtual;
    { a press held without moving, in device pixels.  Default: the same thing a
      right click does, so a page that has a context menu gets it on touch. }
    procedure ExtraLongPress(X, Y: Integer; var Handled: Boolean); virtual;
    { the two profile switches, virtual so a page can re-apply its own hints }
    procedure SetTouch(const V: Boolean); virtual;
    procedure SayTouchHint; virtual;

    procedure GLRender(Sender: TObject);
    procedure SoftRender(Sender: TObject);
    procedure ViewMouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure ViewMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
    procedure ViewMouseUp(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure ViewMouseWheel(Sender: TObject; Shift: TShiftState;
      WheelDelta: Integer; MousePos: TPoint; var Handled: Boolean);
    procedure ViewMouseLeave(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormKeyPress(Sender: TObject; var Key: char);
    procedure FormUTF8KeyPress(Sender: TObject; var UTF8Key: TUTF8Char);
    { The user dragged a window edge: the scene, the status line and the
      backdrop all follow the new client size, in device pixels. }
    procedure FormResize(Sender: TObject);
    { The first show settles the client size (a size set before the handle
      exists is only queued), so the scene is aligned one more time here. }
    procedure FormShow(Sender: TObject);
    { Closing the window must end the process.  The page is created with
      CreateNew and is not the LCL main form, so the default close only hides
      it and leaves the message loop running - which is what made every one of
      these demos look like it refused to quit. }
    procedure FormClose(Sender: TObject; var Action: TCloseAction);

    { logical -> device rectangle, so the demo code reads like a layout sketch }
    function R(X, Y, W, H: TDEFloat): TUIRect;
    { adds a resizable window with a title bar and returns it }
    function NewWindow(const ATitle: string; X, Y, W, H: TDEFloat): TUIWindow;
    { one line at the bottom: what the demo is, and where to click }
    procedure Say(const S: string);
    { (re)builds FTheme from FThemeKind and FScale, then applies it }
    procedure RebuildTheme;
    procedure ApplyTheme;
    procedure SetThemeKind(const K: TUIThemeKind);
    { F1: walk every palette in TUIThemes.Named }
    procedure CycleTheme;
    procedure SetSoftware(const V: Boolean);
    procedure RefreshCaption;
  public
    constructor CreateNew(AOwner: TComponent; Num: Integer = 0); override;
    destructor Destroy; override;
    { The scene, for pages that drive scene level features themselves - the
      animation unit binds to Scene.AnimTick, so a page must be able to reach it
      without the host knowing about animation. }
    property Scene: TUIScene read FScene;
  end;

implementation

const
  { Desktop geometry factor.  Type is not multiplied by it: the theme's fonts
    are absolute, 16 px body = 12 pt. }
  DesktopScale = 1.0;
  TouchScale = 1.25;
  { A press that stays inside this square for this long is a long press. }
  LONG_PRESS_MS = 600;
  LONG_PRESS_SLOP = 10;

function UIKeys(Shift: TShiftState): Boolean;
begin
  Result := (ssShift in Shift) or (ssCtrl in Shift) or (ssAlt in Shift);
end;

{ Type stays 12 pt whatever the geometry does.  Everything else comes from the
  theme, scaled by the geometry factor.

  Row height is not set here any more.  The theme carries the padding (RowPad,
  TitlePad) and ApplyTheme measures one real line of glyphs to turn that padding
  into RowHeight/TitleHeight - so a row is as tall as the pixels need, not as
  tall as a constant said. }
procedure ApplyType(Th: TUITheme; const Geometry: TDEFloat);
begin
  Th.FontSize := 16;
  Th.FontSmall := 12;
  Th.FontTitle := 17;
  Th.RowPad := Round(9 * Geometry);
  Th.TitlePad := Round(6 * Geometry);
  if Geometry <> 1 then
    begin
      { metrics scale, glyphs do not }
      Th.PadX := Round(12 * Geometry);
      Th.PadY := Round(9 * Geometry);
      Th.Gap := Round(10 * Geometry);
      Th.CaretWidth := 2;
      Th.ButtonMinWidth := Round(96 * Geometry);
      Th.ToggleBox := Round(18 * Geometry);
      Th.TrackHeight := Round(8 * Geometry);
      Th.ThumbWidth := Round(13 * Geometry);
      Th.ThumbHeight := Round(23 * Geometry);
      Th.FieldMinWidth := Round(160 * Geometry);
      Th.WindowMinWidth := Round(200 * Geometry);
      Th.WindowMinHeight := Round(96 * Geometry);
    end;
end;

procedure TZUIDemoForm.BindView;
begin
  if GLView = nil then
    begin
      GLView := TDrawEngine_OpenGL.Create(Self);
      GLView.Name := 'GLView';
    end;
  FView := GLView;
  FView.Parent := Self;
  FView.Align := alClient;
  FView.TabStop := False;
  FView.OnRender := GLRender;
  FView.OnSoftRender := SoftRender;
  FView.OnMouseDown := ViewMouseDown;
  FView.OnMouseMove := ViewMouseMove;
  FView.OnMouseUp := ViewMouseUp;
  FView.OnMouseWheel := ViewMouseWheel;
  FView.OnMouseLeave := ViewMouseLeave;
end;

constructor TZUIDemoForm.CreateNew(AOwner: TComponent; Num: Integer = 0);
var
  i: Integer;
begin
  inherited CreateNew(AOwner, Num);
  { The page is a real application window: resizable by the user, never smaller
    than the layout it was designed at.  A console subsystem binary would show a
    black console box behind it, so every program is linked as a GUI subsystem
    application and this is the only window. }
  BorderStyle := bsSizeable;
  Position := poScreenCenter;
  KeyPreview := True;
  FScale := DesktopScale;
  FTouch := False;
  FLogicalW := 760;
  FLogicalH := 520;

  for i := 1 to ParamCount do
    begin
      if (ParamStr(i) = '--shot') and (i < ParamCount) then
          FShotFile := ParamStr(i + 1);
      if (ParamStr(i) = '--glshot') and (i < ParamCount) then
        begin
          FShotFile := ParamStr(i + 1);
          FShotGL := True;
        end;
      if (ParamStr(i) = '--script') and (i < ParamCount) then
          FScript := ParamStr(i + 1);
      if ParamStr(i) = '--touch' then
        begin
          FTouch := True;
          FScale := TouchScale;
        end;
      { --bg: start with the photograph skin already on, so a scripted shot can
        capture the background path without a keystroke. }
      if ParamStr(i) = '--bg' then
          FStartBackdrop := True;
      { --size 900x600: a test hook for the resize path, so a scripted run can
        prove the scene, the status line and the backdrop follow the client. }
      if (ParamStr(i) = '--size') and (i < ParamCount) then
          FSizeOverride := ParamStr(i + 1);
      if (ParamStr(i) = '--bench') and (i < ParamCount) then
          FBenchFrames := StrToIntDef(ParamStr(i + 1), 0);
      if (ParamStr(i) = '--dump') and (i < ParamCount) then
          FDumpFile := ParamStr(i + 1);
      { --hosttext off: paint captions with the engine's own font raster instead
        of the host GDI sheets.  The two backends have to agree pixel for pixel,
        and a batch run is the only way to compare them without a keyboard. }
      if (ParamStr(i) = '--hosttext') and (i < ParamCount) then
          FHostTextOff := LowerCase(ParamStr(i + 1)) = 'off';
      if ParamStr(i) = '--trace' then
          FTrace := True;
      { --soft: start on the software page path.  A box whose only OpenGL is the
        Microsoft 1.1 rasteriser draws every quad on the CPU through GDI, which
        costs far more per frame than rendering the page into a raster and
        blitting it once; the auto rule below uses the same switch. }
      if ParamStr(i) = '--soft' then
          FForceSoft := True;
    end;

  { A GUI subsystem binary has no console, so WriteLn would go nowhere: when the
    host is driven by a script or a headless shot, stdout is rebound to a log
    next to the executable (name_run.log), which is also what a scripted run
    needs in order to be checked afterwards.  A plain double click has no console
    either, and a page that prints while building its scene then raised an I/O
    error ("File not open") in a modal box before its window ever appeared - that
    is what "328 does not open" looked like.  The log is therefore bound
    unconditionally, and a log that cannot be opened falls back to NUL so a
    second instance never pops the same box. }
  FLogFile := ChangeFileExt(ParamStr(0), '_run.log');
  AssignFile(Output, FLogFile);
  {$I-}
  Rewrite(Output);
  {$I+}
  if IOResult <> 0 then
    begin
      FLogFile := 'NUL';
      AssignFile(Output, FLogFile);
      {$I-}
      Rewrite(Output);
      {$I+}
      IOResult;
    end;
  FOutToFile := True;

  { the host owns text: GDI, so CJK draws and both backends paste the same
    pixels.  Kept in FText for the F3 diagnostics line. }
  FText := TGDITextRenderer.Create;
  FTextRef := FText;
  UITextRenderer := FTextRef;
  { The engine's sheet cache is *not* reachable while a host backend is
    installed: the draw funnels ask the host first, then the cache, then the
    engine.  Turning it on here would look like a change and do nothing, so it
    stays off until F3 takes the host backend out of the loop. }
  FHostText := not FHostTextOff;
  if FHostTextOff then
      UITextRenderer := nil;
  FUseGlyphCache := False;
  UIGlyphCacheReady.Enabled := False;

  { the logical grid is the scene's coordinate system; the client area is that
    grid times Scale, so one scene unit is one device pixel at 1:1 painting }
  ClientWidth := Round(FLogicalW * FScale);
  ClientHeight := Round(FLogicalH * FScale);
  { The user may stretch the window past the designed layout, and may also
    shrink it well below that layout - the page is anchored, so a narrow frame
    trims the right and bottom edges instead of refusing the drag.  Pinning the
    constraints to the size the page was built at made every window refuse to
    shrink, which reads as "the minimum size is wrong". }
  if FSizeOverride <> '' then
    begin
      i := Pos('x', LowerCase(FSizeOverride));
      if i > 1 then
        begin
          ClientWidth := Round(StrToIntDef(Copy(FSizeOverride, 1, i - 1), FLogicalW) * FScale);
          ClientHeight := Round(StrToIntDef(Copy(FSizeOverride, i + 1, MaxInt), FLogicalH) * FScale);
        end;
    end;
  Constraints.MinWidth := Round(ClientWidth * 0.55);
  Constraints.MinHeight := Round(ClientHeight * 0.55);

  { Num = 0 keeps the old CreateNew path (a runtime view).  A streamed form
    (.Create) fills GLView from its .lfm after this constructor, so FormShow
    calls BindView once the design file has been read. }
  if Num = 0 then
      BindView;

  OnKeyDown := FormKeyDown;
  OnKeyPress := FormKeyPress;
  OnUTF8KeyPress := FormUTF8KeyPress;
  OnResize := FormResize;
  OnShow := FormShow;
  OnClose := FormClose;

  FRaster := TMRaster.Create;
  FSoftEng := TDrawEngine.Create;

  { A UI page opens in the same house style as the canvas demos (warm black,
    amber accent, cream ink) so the two series read as one family; F1 walks the
    rest of the palettes from here. }
  FThemeKind := utLab;
  FTheme := nil;
  RebuildTheme;

  { The scene is created at the design size every page is laid out for.  When
    --size asks for a bigger window the resize is done after BuildScene, so the
    anchors on the page see a real delta and arrange themselves.  Creating the
    scene straight at the final size would tell every view that it was never
    resized, and a window with all four anchors would still sit in the corner
    of a large client area. }
  if FSizeOverride <> '' then
      FScene := TUIScene.Create(ZUI_DESIGN_W, ZUI_DESIGN_H)
  else
      FScene := TUIScene.Create(ClientWidth, ClientHeight);
  { the host paints under the tree (backdrop), so the scene must not wipe it }
  FScene.Opaque := False;
  { One measured line of glyphs, through the same backend that paints, decides
    the row and title heights before the first widget is built. }
  UICalibrateTheme(FTheme, FScene.Measurer);
  FScene.Theme := FTheme;

  { the hint line is a scene label, not a VCL control: it has to survive the
    switch between backends and it has to look like the rest of the page.
    Inset and type match the body: at 6 px it sat on the window edge and at 17 px
    it was the largest text on the page, so the hint read as a stray caption
    rather than as a footer. }
  FStatus := TUILabel.Create;
  FStatus.Bounds := R(14, FLogicalH - 30, FLogicalW - 28, 22);
  FStatus.Size := 12;
  FStatus.Text := 'loading';
  FScene.Root.Add(FStatus);

  { The shared keys are identical on every page and nothing on screen said so.
    A right aligned legend makes the palette and the photo skin reachable
    without reading the source, and it leaves the page hint on the left alone. }
  FLegend := TUILabel.Create;
  FLegend.Bounds := R(FLogicalW - 258, FLogicalH - 30, 244, 22);
  FLegend.Size := 12;
  FLegend.Align := uaRight;
  FLegend.Text := 'F1 palette   F6 skin';
  FScene.Root.Add(FLegend);

  FTip := TUIToolTip.Create;
  FTip.Attach(FScene);

  { A page that raises while building used to leave a bare window with no
    diagnosis at all: no console, no modal box, just a default sized frame.  The
    failure now lands in the status line and in the run log, so the page can be
    fixed instead of guessed at. }
  try
    BuildScene;
  except
    on E: Exception do
      begin
        WriteLn('BuildScene failed at [', FStatus.Text, ']: ', E.ClassName,
          ': ', E.Message);
        Flush(Output);
        FStatus.Text := 'BUILD ERROR  ' + E.ClassName + ': ' + E.Message +
          '   [last step: ' + FStatus.Text + ']';
      end;
  end;
  { Only when --size changed the window: this is the one size delta the views
    get to see at startup (see the note where the scene is created). }
  if FSizeOverride <> '' then
      FScene.Resize(ClientWidth, ClientHeight);
  RefreshCaption;

  FTimer := TTimer.Create(Self);
  FTimer.Interval := 16;
  FTimer.OnTimer := Tick;
  FTimer.Enabled := True;
  FLastTick := GetTickCount64;
end;

destructor TZUIDemoForm.Destroy;
begin
  { Construction can fail before the timer exists (a page raising inside
    BuildScene leaves the form half built), so every teardown step here has to
    survive a nil.  Without the guard the destructor itself faults and the real
    error is replaced by an access violation from the cleanup. }
  if FTimer <> nil then
      FTimer.Enabled := False;
  { Dependency order matters here.  The scene owns views, the views hold text
    sheets, and the sheets hold rasters the engine may still reference from a
    queued draw.  Freeing the text backend first (the old order) left the scene
    painting through a dangling renderer and produced an access violation at
    shutdown on any page that had just built a new string, e.g. a combo pick.
    Canvas first, backend last. }
  FreeAndNil(FStatus);
  FreeAndNil(FScene);
  FreeAndNil(FTheme);
  FreeAndNil(FSoftEng);
  FreeAndNil(FRaster);
  { The view owns the engine, and the engine can still hold pictures it queued
    for the next frame.  It has to go before the text backend, because that
    backend owns those pictures - freeing the sheets first left the GL queue
    pointing at released rasters, which is the access violation a page raised
    after a combo pick. }
  FreeAndNil(FView);
  { the renderer is reference counted through the interface: dropping both
    references frees it, and calling Free here would be a second destruction }
  if UITextRenderer = FTextRef then
      UITextRenderer := nil;
  FTextRef := nil;
  FText := nil;
  if FOutToFile then
    begin
      CloseFile(Output);
      FOutToFile := False;
    end;
  inherited Destroy;
end;

function TZUIDemoForm.R(X, Y, W, H: TDEFloat): TUIRect;
begin
  Result := UIRectWH(X * FScale, Y * FScale, W * FScale, H * FScale);
end;

function TZUIDemoForm.NewWindow(const ATitle: string; X, Y, W, H: TDEFloat): TUIWindow;
begin
  Result := TUIWindow.Create;
  Result.Title := ATitle;
  Result.Bounds := R(X, Y, W, H);
  Result.Resizable := True;
  { The shrink floor is derived from the page by the window itself (AutoMinSize
    is on by default), so pinning it to the creation size here - the old
    MinWidth := W - made every frame refuse to shrink and was the reason the
    window stack demo could not be dragged smaller than it opened. }
  FScene.Root.Add(Result);
end;

procedure TZUIDemoForm.Say(const S: string);
begin
  if FStatus <> nil then
      FStatus.Text := S;
end;

procedure TZUIDemoForm.RebuildTheme;
begin
  { One instance, rebuilt on every palette or geometry change: the metrics must
    be scaled by the current profile and the colours come from the chosen
    scheme.  Type stays absolute - see ApplyType. }
  FreeAndNil(FTheme);
  FTheme := TUIThemes.Named(FThemeKind).Scaled(FScale);
  ApplyType(FTheme, FScale);
end;

procedure TZUIDemoForm.ApplyTheme;
begin
  if FScene <> nil then
    begin
      { Rows are built from one real line of glyphs, measured through the same
        backend that paints: the theme only says how much air to leave.  Doing it
        here means the numbers follow the font and the geometry factor together,
        which is what keeps a 1.25x touch profile from clipping text. }
      UICalibrateTheme(FTheme, FScene.Measurer);
      FScene.Theme := FTheme;
      { Every widget reads the theme through the scene, so one assignment plus a
        repaint is the whole switch. }
      FScene.Invalidate;
    end;
end;

procedure TZUIDemoForm.SetThemeKind(const K: TUIThemeKind);
begin
  if FThemeKind = K then
      Exit;
  FThemeKind := K;
  RebuildTheme;
  ApplyTheme;
  RefreshCaption;
  FView.InvalidateGL;
  FView.Invalidate;
end;

procedure TZUIDemoForm.CycleTheme;
begin
  SetThemeKind(TUIThemes.Next(FThemeKind));
  Say(Format('palette: %s  (%d of %d)  -  F1 next, F2 renderer, F4 input profile',
    [TUIThemes.KindName(FThemeKind), Ord(FThemeKind) + 1, UIThemeKindCount]));
end;

procedure TZUIDemoForm.ToggleBackdrop;

  procedure Walk(V: TUIView);
  var
    I: Integer;
  begin
    if V is TUIWindow then
      begin
        if FUseBackdrop then
          begin
            { The GL picture path paints a raster at full strength whatever
              alpha it is handed, so the dim lives in the asset itself and the
              window only carries the file. }
            TUIWindow(V).BackgroundFile := FBackdropFile;
          end
        else
            TUIWindow(V).BackgroundFile := '';
      end;
    for I := 0 to V.ChildCount - 1 do
        Walk(V.Children[I]);
  end;

begin
  FUseBackdrop := not FUseBackdrop;
  if FBackdropFile = '' then
      FBackdropFile := ExpandFileName(ExtractFilePath(ParamStr(0)) +
        '..\Common\media\backdrop.png');
  if FUseBackdrop and not FileExists(FBackdropFile) then
    begin
      FUseBackdrop := False;
      Say('no backdrop file: ' + FBackdropFile);
      Exit;
    end;
  Walk(FScene.Root);
  FScene.Invalidate;
  FView.InvalidateGL;
  if FUseBackdrop then
      Say('window skin replaced by a photograph - F1 palette still works, F6 back to flat skin')
  else
      Say('flat skin restored - F6 puts the photograph back');
end;

procedure TZUIDemoForm.RefreshCaption;
var
  S: string;
begin
  S := '  ' + Caption;
  if FSoftware then
      S := S + '   [RENDER: software raster]'
  else
      S := S + '   [RENDER: OpenGL]';
  if FTouch then
      S := S + '  [INPUT: touch]'
  else
      S := S + '  [INPUT: mouse + keys]';
  S := S + '  [' + TUIThemes.KindName(FThemeKind) + ']';
  if FHostText then
      S := S + '  [TEXT: host]'
  else
      S := S + '  [TEXT: engine atlas]';
  { GL is only a GPU when a driver answers.  A bare box gets GDI Generic 1.1,
    which rasterises on the CPU, so the caption says which one is live. }
  if FGLInfo <> '' then
    if Pos('GDI Generic', FGLInfo) > 0 then
        S := S + '  [GL: SOFTWARE 1.1]'
    else
        S := S + '  [GL: hardware]';
  Caption := Trim(S);
end;

procedure TZUIDemoForm.SetSoftware(const V: Boolean);
begin
  FSoftware := V;
  RefreshCaption;
  if V then
    begin
      { Rendering the page and handing it over as a blit page is what actually
        switches the presentation; the flag alone only changed the caption, so
        F2 used to claim a backend it never selected. }
      FSoftEng.Rasterization.SetWorkMemory(FRaster);
      SoftRender(FView);
    end
  else
      FView.ClearSoftPage;
  FView.Invalidate;
  FView.InvalidateGL;
end;

procedure SetListBars(V: TUIView; const W: TDEFloat); forward;

procedure TZUIDemoForm.SetTouch(const V: Boolean);
begin
  if FTouch = V then
      Exit;
  FTouch := V;
  if FTouch then
      FScale := TouchScale
  else
      FScale := DesktopScale;
  { one rebuild covers both the palette and the scaled metrics }
  RebuildTheme;
  ApplyTheme;

  ClientWidth := Round(FLogicalW * FScale);
  ClientHeight := Round(FLogicalH * FScale);
  { the scene has to follow the canvas, or hit testing past the old edge stops }
  FScene.Resize(ClientWidth, ClientHeight);
  { a finger needs a wider bar and a wider grab zone than a mouse does }
  if FTouch then
      SetListBars(FScene.Root, 9)
  else
      SetListBars(FScene.Root, 4);
  FStatus.Bounds := R(6, FLogicalH - 26, FLogicalW - 12, 22);
  RefreshCaption;
  SayTouchHint;
  FView.InvalidateGL;
  FView.Invalidate;
end;

procedure TZUIDemoForm.FormResize(Sender: TObject);
begin
  if (FScene = nil) or (ClientWidth <= 0) or (ClientHeight <= 0) then
      Exit;
  { The client area is the scene grid times the profile scale, so a drag lands
    as a new logical size: pages keep laying out in logical units while the
    backdrop and the scene work in device pixels. }
  FLogicalW := Round(ClientWidth / FScale);
  FLogicalH := Round(ClientHeight / FScale);
  FScene.Resize(ClientWidth, ClientHeight);
  if FStatus <> nil then
      FStatus.Bounds := R(6, FLogicalH - 26, FLogicalW - 12, 22);
  if FView <> nil then
    begin
      FView.InvalidateGL;
      FView.Invalidate;
    end;
end;

procedure TZUIDemoForm.FormShow(Sender: TObject);
begin
  if FView = nil then
      BindView;
  FormResize(Sender);
  if FStartBackdrop then
      ToggleBackdrop;
end;

procedure TZUIDemoForm.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  Action := caFree;
  { Stop the frame timer first: a tick between this close and the teardown would
    paint through a half freed scene.  Then end the message loop, which is what
    actually returns from Application.Run and lets the process exit. }
  if FTimer <> nil then
      FTimer.Enabled := False;
  Application.Terminate;
end;

procedure SetListBars(V: TUIView; const W: TDEFloat);
var
  i: Integer;
begin
  if V is TUIList then
      TUIList(V).BarWidth := W;
  for i := 0 to V.ChildCount - 1 do
      SetListBars(V.Children[i], W);
end;

procedure TZUIDemoForm.SayTouchHint;
begin
  { a page overrides this with its own tap map }
end;

procedure TZUIDemoForm.PaintBackdrop(D: TDrawEngine);
begin
  { the scene is not opaque, so every demo owns its background: a demo that
    paints artwork calls inherited first and then draws on top of it }
  D.FillBox(UIRectWH(0, 0, Round(FLogicalW * FScale), Round(FLogicalH * FScale)), 0,
    FScene.Theme.FormBg);
end;

procedure TZUIDemoForm.ExtraKey(Key: Word; Shift: TShiftState; var Handled: Boolean);
begin
  Handled := False;
end;

procedure TZUIDemoForm.ExtraPointerDown(Button: TMouseButton; X, Y: Integer;
  var Handled: Boolean);
begin
  Handled := False;
end;

procedure TZUIDemoForm.ExtraLongPress(X, Y: Integer; var Handled: Boolean);
begin
  ExtraPointerDown(mbRight, X, Y, Handled);
end;

procedure TZUIDemoForm.GLRender(Sender: TObject);
var
  sl: TStringList;
  fn: string;
  T0, TA, TB: QWord;
begin
  if FView.Engine = nil then
      Exit;
  if (FGLInfo = '') and (not FSoftware) then
    begin
      FGLInfo := GLInfoText;
      fn := ChangeFileExt(ParamStr(0), '') + '_gl.txt';
      sl := TStringList.Create;
      try
        sl.Add('# what answered the OpenGL calls on this machine');
        sl.Add(FGLInfo);
        sl.SaveToFile(fn);
      except
      end;
      sl.Free;
      RefreshCaption;
      Say(FGLInfo);
    end;
  FView.Engine.ViewOptions := [];
  if FTrace then
    begin
      T0 := GetTickCount64;
      PaintBackdrop(FView.Engine);
      TA := GetTickCount64;
      FScene.Paint(FView.Engine);
      TB := GetTickCount64;
      FView.Engine.Flush;
      WriteLn(Format('paint %4d  %3d ms  (bg %d scene %d flush %d)  swap %.1f',
        [FShownTicks, GetTickCount64 - T0, TA - T0, TB - TA,
         GetTickCount64 - TB, GLStat_SwapMs]));
      Flush(Output);
    end
  else
    begin
      PaintBackdrop(FView.Engine);
      FScene.Paint(FView.Engine);
      FView.Engine.Flush;
    end;
end;

procedure TZUIDemoForm.SoftRender(Sender: TObject);
var
  W, H: Integer;
  T0: QWord;
begin
  W := FView.ClientWidth;
  H := FView.ClientHeight;
  if (W < 2) or (H < 2) then
      Exit;
  T0 := GetTickCount64;
  if (FRaster.Width <> W) or (FRaster.Height <> H) then
      FRaster.SetSize(W, H, RColor(0, 0, 0));
  FSoftEng.Rasterization.SetWorkMemory(FRaster);
  FSoftEng.SetSize;
  FSoftEng.ViewOptions := [];
  PaintBackdrop(FSoftEng);
  FScene.Paint(FSoftEng);
  FSoftEng.Flush;
  { Present through GDI: the control blits this raster into its window, which on
    a box without a vendor OpenGL driver is one memcpy per frame instead of a
    full page of CPU-rasterised quads. }
  FView.SetSoftPage(FRaster, RectV2(0, 0, W, H));
  if FTrace then
    begin
      WriteLn(Format('paint %4d  %3d ms  (soft page %dx%d)',
        [FShownTicks, GetTickCount64 - T0, W, H]));
      Flush(Output);
    end;
end;

procedure TZUIDemoForm.Tick(Sender: TObject);
var
  Now_: QWord;
  T0: QWord;
  Dt: Double;
  H: Boolean;
  Held: TPoint;
begin
  Now_ := GetTickCount64;
  Inc(FShownTicks);
  { The tick delta feeds scene animations, so it has to be computed on every
    tick: an undefined Dt froze every entrance and exit mid flight. }
  Dt := (Now_ - FLastTick) / 1000;
  FLastTick := Now_;
  if Dt < 0 then
      Dt := 0;
  if Dt > 0.2 then
      Dt := 0.2;

  { A box with no vendor OpenGL driver answers "GDI Generic 1.1": every quad and
    every glyph quad is then drawn on the CPU by the Microsoft rasteriser, and a
    frame costs several times what the software page path costs (one page render
    plus one BitBlt).  Switch once, as soon as the driver string is known - and
    before the script runs, so a scripted story reads the backend it will use.
    With a real driver the GL path keeps its place. }
  if (not FAutoSoftDone) and (FGLInfo <> '') and (not FForceSoft) and
     (not FSoftware) and (Pos('GDI Generic', FGLInfo) > 0) then
    begin
      FAutoSoftDone := True;
      SetSoftware(True);
      { No Say here: the caption already reports the backend, and the page's own
        status line is teaching text a visitor needs to read. }
    end;

  { The script drives the page on the first tick, not at shot time: the ticks
    that follow are what turn a synthetic press into a real widget state (focus,
    caret, IME placement), and a shot taken right after the script would not
    prove any of that. }
  if (FBenchFrames > 0) and (not FBenchDone) and (FShownTicks > 2) then
    begin
      FBenchDone := True;
      FTimer.Enabled := False;
      RunBench;
      Exit;
    end;

  if (FScript <> '') and (not FScriptDone) then
    begin
      FScriptDone := True;
      RunScript(FScript);
    end;

  { touch: a press that has not moved for LONG_PRESS_MS opens the context
    action.  Fired from the ticker, not from the release, so the menu appears
    under the finger the way it does on a phone. }
  if FDown and not FLongFired and (Now_ - FDownAt >= LONG_PRESS_MS) then
    begin
      GetCursorPos(Held);
      Held := ScreenToClient(Held);
      { a press that slid out of the window is not a hold any more }
      if not FDownMoved then
        begin
          H := False;
          ExtraLongPress(FDownX, FDownY, H);
          if H then
            begin
              FLongFired := True;
              FSwallowUp := True;
              FView.InvalidateGL;
            end;
        end;
    end;

  UIGlyphCacheReady.Enabled := FUseGlyphCache;
  if FTrace then
    begin
      T0 := GetTickCount64;
      FScene.Tick(Dt);
      FTip.Tick(Dt);
      WriteLn(Format('tick %4d  dt %6.3f  scene %3d ms',
        [FShownTicks, Dt, GetTickCount64 - T0]));
      Flush(Output);
    end
  else
    begin
      FScene.Tick(Dt);
      FTip.Tick(Dt);
    end;

  { An animation invalidates the scene from inside its tick, and the ticker is
    the only thing running while it plays - nothing else ever asks the window to
    paint.  Without this hand-off the screen stayed at the first frame of the
    animation until the next mouse message arrived, which a person reads as
    "the click did nothing, then every piece jumped into place at once". }
  if FScene.Dirty then
    begin
      FScene.ClearDirty;
      if FSoftware then
          FView.Invalidate
      else
          FView.InvalidateGL;
    end;

  { A box with no vendor OpenGL driver answers "GDI Generic 1.1": every quad and
    every glyph quad is then drawn on the CPU by the Microsoft rasteriser, and a
    frame costs several times what the software page path costs (one page render
    plus one BitBlt).  Switch once, as soon as the driver string is known.  With
    a real driver the GL path keeps its place. }
  UpdateIME;

  if (FShotFile <> '') or (FDumpFile <> '') then
    begin
      Inc(FShotTicks);
      { Capture after the entrance animation has landed, not on its way in.
        At three ticks 334 still had a button halfway across the screen, so the
        still showed a stray fragment at the left edge instead of the page. }
      if FShotTicks >= 45 then
        begin
          if FDumpFile <> '' then
              DoDump
          else if FShotFile <> '' then
              DoShots;
        end;
    end;
end;

procedure TZUIDemoForm.DoDump;
var
  L: TStringList;

  procedure Walk(V: TUIView; Depth: Integer; Ox, Oy: TDEFloat);
  var
    i: Integer;
    Cap: string;
    R: TUIRect;
  begin
    R := V.Bounds;
    Cap := '';
    if V is TUILabel then
        Cap := TUILabel(V).Text
    else if V is TUIButton then
        Cap := TUIButton(V).Caption
    else if V is TUIWindow then
        Cap := TUIWindow(V).Title
    else if V is TUIList then
        Cap := IntToStr(TUIList(V).Items.Count) + ' rows';
    Cap := StringReplace(Cap, #13, ' ', [rfReplaceAll]);
    Cap := StringReplace(Cap, #10, ' | ', [rfReplaceAll]);
    Cap := StringReplace(Cap, #9, ' ', [rfReplaceAll]);
    L.Add(Format('%s%s'#9'%.0f'#9'%.0f'#9'%.0f'#9'%.0f'#9'%s',
      [StringOfChar(' ', Depth * 2), V.ClassName, Ox + R[0, 0], Oy + R[0, 1],
       UIRectWidth(R), UIRectHeight(R), Cap]));
    for i := 0 to V.ChildCount - 1 do
        Walk(V.Children[i], Depth + 1, Ox + R[0, 0], Oy + R[0, 1]);
  end;

begin
  L := TStringList.Create;
  try
    L.Add('kind'#9'x'#9'y'#9'w'#9'h'#9'caption');
    if (FScene <> nil) and (FScene.Root <> nil) then
        Walk(FScene.Root, 0, 0, 0);
    L.SaveToFile(FDumpFile);
  finally
    L.Free;
  end;
  WriteLn('dump ', FDumpFile);
  Flush(Output);
  Application.Terminate;
end;

procedure TZUIDemoForm.DoShots;
var
  R: TMRaster;
  Ok: Boolean;
begin
  FTimer.Enabled := False;
  R := TMRaster.Create;
  try
    if FShotGL then
      begin
        R.SetSize(FView.ClientWidth, FView.ClientHeight, RColor(0, 0, 0));
        Ok := FView.CaptureToRaster(R, True);
      end
    else
      begin
        R.SetSize(FView.ClientWidth, FView.ClientHeight, RColor(0, 0, 0));
        FSoftEng.Rasterization.SetWorkMemory(R);
        FSoftEng.SetSize;
        FSoftEng.ViewOptions := [];
        PaintBackdrop(FSoftEng);
        FScene.Paint(FSoftEng);
        FSoftEng.Flush;
        Ok := True;
      end;
    if Ok then
      begin
        R.SaveToFile(FShotFile);
        WriteLn('shot ', FShotFile, ' ', R.Width, 'x', R.Height);
      end
    else
        WriteLn('shot FAILED ', FShotFile);
  finally
    R.Free;
  end;
  Flush(Output);
  Application.Terminate;
end;

procedure TZUIDemoForm.RunBench;
var
  I: Integer;
  T0, T1: QWord;
  Ms: Double;
  Hits0, Miss0, Sheets: Integer;
  BenchOut: TextFile;
begin
  Hits0 := FText.Hits;
  Miss0 := FText.Misses;
  T0 := GetTickCount64;
  for I := 1 to FBenchFrames do
    begin
      FView.Invalidate;
      FView.Update;
      FView.Repaint;
    end;
  T1 := GetTickCount64;
  Ms := (T1 - T0) / FBenchFrames;
  if Ms <= 0 then
      Ms := 0.01;
  Sheets := FText.SheetCount;
  { A GUI binary's stdout is unreliable (the log binding can land on NUL), so
    the number goes to a file next to the exe: a benchmark nobody can read is
    not a benchmark. }
  AssignFile(BenchOut, ChangeFileExt(ParamStr(0), '_bench.txt'));
  {$I-}
  Rewrite(BenchOut);
  {$I+}
  if IOResult = 0 then
    begin
      WriteLn(BenchOut, Format(
        'bench frames=%d avg=%0.2fms fps=%0.1f text hit=%d miss=%d sheets=%d',
        [FBenchFrames, Ms, 1000 / Ms, FText.Hits - Hits0, FText.Misses - Miss0, Sheets]));
      CloseFile(BenchOut);
    end;
  Application.Terminate;
end;

procedure TZUIDemoForm.RunScript(const S: string);
var
  Steps: TStringList;
  Tk, Verb, Arg: string;
  i, P, X, Y: Integer;
  H: Boolean;

  function SplitPoint(const A: string; out AX, AY: Integer): Boolean;
  begin
    P := Pos(',', A);
    Result := P > 0;
    if not Result then
        Exit;
    AX := Round(StrToFloatDef(Copy(A, 1, P - 1), 0) * FScale);
    AY := Round(StrToFloatDef(Copy(A, P + 1, MaxInt), 0) * FScale);
  end;

begin
  if S = '' then
      Exit;
  Steps := TStringList.Create;
  try
    { the steps are written in logical units and scaled here, so a script reads
      like the layout code }
    Steps.Delimiter := ';';
    Steps.StrictDelimiter := True;
    Steps.DelimitedText := S;
    for i := 0 to Steps.Count - 1 do
      begin
        Tk := Trim(Steps[i]);
        if Tk = '' then
            Continue;
        P := Pos(' ', Tk);
        if P > 0 then
          begin
            Verb := LowerCase(Trim(Copy(Tk, 1, P - 1)));
            Arg := Trim(Copy(Tk, P + 1, MaxInt));
          end
        else
          begin
            Verb := LowerCase(Tk);
            Arg := '';
          end;
        if Verb = 'down' then
          begin
            if SplitPoint(Arg, X, Y) then
                FScene.PointerDown(X, Y, pbLeft, False, False, False);
          end
        else if Verb = 'rdown' then
          begin
            if SplitPoint(Arg, X, Y) then
              begin
                ExtraPointerDown(mbRight, X, Y, H);
                if not H then
                    FScene.PointerDown(X, Y, pbRight, False, False, False);
              end;
          end
        else if Verb = 'hold' then
          begin
            { a long press, as the touch profile produces it }
            if SplitPoint(Arg, X, Y) then
              begin
                FScene.PointerDown(X, Y, pbLeft, False, False, False);
                ExtraLongPress(X, Y, H);
              end;
          end
        else if Verb = 'move' then
          begin
            if SplitPoint(Arg, X, Y) then
                FScene.PointerMove(X, Y, False, False, False);
          end
        else if Verb = 'up' then
          begin
            if SplitPoint(Arg, X, Y) then
                FScene.PointerUp(X, Y, pbLeft, False, False, False);
          end
        else if Verb = 'theme' then
          begin
            { Test hook: pick a palette by index.  The F1 key does the same thing
              through FormKeyDown; a script cannot press a real key, and the
              palette sheet for the docs needs every scheme on demand. }
            X := StrToIntDef(Arg, 0);
            if (X >= 0) and (X < UIThemeKindCount) then
                SetThemeKind(TUIThemeKind(X));
          end
        else if Verb = 'key' then
          begin
            X := StrToIntDef(Arg, 0);
            if X = 27 then
                ExtraKey(27, [], H)
            else
                FScene.KeyDown(Word(X), False, False, False);
          end
        else if Verb = 'text' then
            FScene.TextInput(Arg)
        else if Verb = 'dump' then
          begin
            DumpTheme;
            DumpTree(FScene.Root, 0);
          end
        { size WxH drives the real resize path: the client area changes, the
          form's OnResize fires and the scene is laid out again exactly as it
          is when a user drags the window border.  A batch can therefore prove
          that a page follows the window, not just that --size was parsed. }
        else if Verb = 'size' then
          begin
            X := Pos('x', LowerCase(Arg));
            if X > 0 then
              begin
                ClientWidth := StrToIntDef(Copy(Arg, 1, X - 1), ClientWidth);
                ClientHeight := StrToIntDef(Copy(Arg, X + 1, MaxInt), ClientHeight);
              end;
          end
        else if Verb = 'touch' then
            SetTouch(LowerCase(Arg) = 'on')
        else if Verb = 'wait' then
            FScene.Tick(StrToFloatDef(Arg, 0.1));
      end;
    FScene.Tick(0.05);
  finally
    Steps.Free;
  end;
end;

procedure TZUIDemoForm.DumpTree(V: TUIView; Depth: Integer);
var
  I: Integer;
  R: TUIRect;
  Floor: string;
begin
  if V = nil then
      Exit;
  R := V.ScreenRect;
  { A window's shrink floor is part of its geometry, so a batch has to be able
    to read it back; nothing else in the tree has one. }
  if V is TUIWindow then
      Floor := Format(' min=%0.0fx%0.0f', [TUIWindow(V).MinWidth, TUIWindow(V).MinHeight])
  else
      Floor := '';
  Writeln(StringOfChar(' ', Depth * 2), V.ClassName,
    ' [', Round(R[0, 0]), ',', Round(R[0, 1]), ' ', Round(R[1, 0] - R[0, 0]), 'x',
    Round(R[1, 1] - R[0, 1]), ']', ' name=', V.Name,
    ' vis=', BoolToStr(V.Visible, True), ' focus=', BoolToStr(V.Focused, True), Floor);
  for I := 0 to V.ChildCount - 1 do
      DumpTree(V.Children[I], Depth + 1);
end;

procedure TZUIDemoForm.DumpTheme;
begin
  WriteLn(Format('theme=%s scale=%0.2f touch=%s font=%0.0f/%0.0f/%0.0f row=%0.0f(pad %0.0f) title=%0.0f(pad %0.0f) line=%0.2f',
    [TUIThemes.KindName(FThemeKind), FScale, BoolToStr(FTouch, True), FTheme.FontSize,
     FTheme.FontSmall, FTheme.FontTitle, FTheme.RowHeight, FTheme.RowPad,
     FTheme.TitleHeight, FTheme.TitlePad,
     UILineHeight(FScene.Measurer, FTheme.FontSize)]));
end;



function ButtonOf(B: TMouseButton): TUIPointerButton;
begin
  case B of
    mbRight: Result := pbRight;
    mbMiddle: Result := pbMiddle;
  else
      Result := pbLeft;
  end;
end;

{ The touch profile reports every sample as psTouch, so a widget can widen its
  grab zone or treat a drag as a pan instead of a selection. }
function SourceOf(const Touch: Boolean): TUIPointerSource;
begin
  if Touch then
      Result := psTouch
  else
      Result := psMouse;
end;

procedure TZUIDemoForm.ViewMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
var
  Handled: Boolean;
begin
  ExtraPointerDown(Button, X, Y, Handled);
  if Handled then
    begin
      FView.InvalidateGL;
      Exit;
    end;

  FDown := Button = mbLeft;
  FDownAt := GetTickCount64;
  FDownX := X;
  FDownY := Y;
  FDownMoved := False;
  FLongFired := False;
  FSwallowUp := False;

  FScene.PointerDown(X, Y, ButtonOf(Button), ssShift in Shift, ssCtrl in Shift,
    ssAlt in Shift, SourceOf(FTouch));
  { OS capture for as long as the scene holds a view.  A window drag keeps
    receiving moves after the pointer leaves the canvas; without this the drag
    stops at the edge, which is exactly the "drag interrupts" complaint.
    SetCapture is used directly because LCL exposes no portable MouseCapture on
    this control; the handle is valid for the lifetime of the form. }
  if FScene.Captured <> nil then
      SetCapture(FView.Handle);
  FView.InvalidateGL;
end;

procedure TZUIDemoForm.ViewMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
begin
  if FDown then
      if (Abs(X - FDownX) > LONG_PRESS_SLOP) or (Abs(Y - FDownY) > LONG_PRESS_SLOP) then
          FDownMoved := True;
  FScene.PointerMove(X, Y, ssShift in Shift, ssCtrl in Shift, ssAlt in Shift,
    SourceOf(FTouch));
  FView.InvalidateGL;
end;

procedure TZUIDemoForm.ViewMouseUp(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
begin
  FDown := False;
  if GetCapture = FView.Handle then
      ReleaseCapture;
  if FSwallowUp then
    begin
      { the long press already opened a menu; this release is the same gesture }
      FSwallowUp := False;
      FView.InvalidateGL;
      Exit;
    end;
  FScene.PointerUp(X, Y, ButtonOf(Button), ssShift in Shift, ssCtrl in Shift,
    ssAlt in Shift, SourceOf(FTouch));
  FView.InvalidateGL;
end;

procedure TZUIDemoForm.ViewMouseLeave(Sender: TObject);
begin
  { Hover is dropped, a live drag is not: PointerLeave keeps the capture. }
  FScene.PointerLeave;
  FView.InvalidateGL;
end;

procedure TZUIDemoForm.ViewMouseWheel(Sender: TObject; Shift: TShiftState;
  WheelDelta: Integer; MousePos: TPoint; var Handled: Boolean);
begin
  Handled := FScene.PointerWheel(MousePos.X, MousePos.Y, WheelDelta);
  FView.InvalidateGL;
end;

procedure TZUIDemoForm.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
var
  Handled: Boolean;
begin
  ExtraKey(Key, Shift, Handled);
  if Handled then
    begin
      Key := 0;
      FView.InvalidateGL;
      Exit;
    end;
  if Key = 112 then { F1 }
    begin
      CycleTheme;
      Key := 0;
      Exit;
    end;
  if Key = 113 then { F2 }
    begin
      SetSoftware(not FSoftware);
      Key := 0;
      Exit;
    end;
  if Key = 114 then { F3 - which text backend answers }
    begin
      FHostText := not FHostText;
      if FHostText then
          UITextRenderer := FTextRef
      else
          UITextRenderer := nil;
      { the sheet cache is the engine's own rasteriser behind a one quad paste,
        so it belongs to the engine path only }
      FUseGlyphCache := not FHostText;
      UIGlyphCacheReady.Enabled := FUseGlyphCache;
      RefreshCaption;
      if FHostText then
          Say('text: host backend (GDI) - Chinese draws, both backends paste one raster')
      else
          Say(Format('text: engine atlas only - no GDI in the frame, but the baked ' +
            'atlas holds no CJK glyph (%d sheets, %d hits)', [UIGlyphCacheReady.Count,
             UIGlyphCacheReady.Hits]));
      FView.InvalidateGL;
      FView.Invalidate;
      Key := 0;
      Exit;
    end;
  if Key = 115 then { F4 }
    begin
      SetTouch(not FTouch);
      Key := 0;
      Exit;
    end;
  if Key = 116 then { F5: a still of whatever is on screen }
    begin
      FShotFile := ExtractFilePath(ParamStr(0)) + 'ui_' + LowerCase(Application.Title) + '.png';
      FShotTicks := 2;
      Key := 0;
      Exit;
    end;

  if Key = 117 then { F6: skin <-> photograph for every window on the page }
    begin
      ToggleBackdrop;
      Key := 0;
      Exit;
    end;

  { clipboard: the layer keeps a process buffer, the host mirrors it to and from
    the OS clipboard around the keystroke }
  if (ssCtrl in Shift) and (Key = 86) then { V }
      SyncClipboardFromOS;

  if FScene.KeyDown(Key, UIKeys(Shift), ssCtrl in Shift, ssAlt in Shift) then
      Key := 0;
  if (ssCtrl in Shift) and ((Key = 0) or (Key = 86) or (Key = 67) or (Key = 88)) then
      SyncClipboardToOS;
  FView.InvalidateGL;
end;

procedure TZUIDemoForm.FormKeyPress(Sender: TObject; var Key: char);
begin
  if Key < #32 then
      Exit;
  if FScene.TextInput(Key) then
      Key := #0;
  FView.InvalidateGL;
end;

procedure TZUIDemoForm.FormUTF8KeyPress(Sender: TObject; var UTF8Key: TUTF8Char);
begin
  { one codepoint, already UTF-8.  This is the only path that can carry Chinese:
    OnKeyPress hands out bytes of the ANSI code page, which an IME never fills
    for CJK. }
  if UTF8Key = '' then
      Exit;
  if UTF8Key < #32 then
      Exit;
  if FScene.TextInput(UTF8Key) then
    begin
      UTF8Key := '';
      FView.InvalidateGL;
    end;
end;

procedure TZUIDemoForm.SyncClipboardFromOS;
var
  S: string;
begin
  try
    if Clipboard.HasFormat(CF_UNICODETEXT) then
      begin
        S := Clipboard.AsText;
        UIClipboardSet(S);
        FClipMirror := S;
      end;
  except
    { a locked clipboard is not worth a crash: the layer keeps its own buffer }
  end;
end;

procedure TZUIDemoForm.SyncClipboardToOS;
var
  S: string;
begin
  S := UIClipboardGet;
  if (S = '') or (S = FClipMirror) then
      Exit;
  try
    Clipboard.AsText := S;
    FClipMirror := S;
  except
  end;
end;
procedure TZUIDemoForm.UpdateIME;
var
  E: TUIEdit;
  R: TUIRect;
  CR: TZUICaretRect;
begin
  { The focus may be on any view; only an edit has an insertion point. }
  E := nil;
  if FScene.Focused is TUIEdit then
      E := TUIEdit(FScene.Focused);
  if (E = nil) or (not E.CaretScreenRect(R)) then
    begin
      { Leaving a field: hand the IME back to the system once, not every tick. }
      if FIMESet then
        begin
          ZUIRestoreIME(FView.Handle);
          FIMESet := False;
        end;
      Exit;
    end;

  { Scene coordinates are already client pixels of the canvas (the theme is
    scaled, the geometry is not), so the rectangle needs no conversion. }
  CR.X := Round(R[0, 0]);
  CR.Y := Round(R[0, 1]);
  CR.W := Round(R[1, 0] - R[0, 0]);
  CR.H := Round(R[1, 1] - R[0, 1]);
  if FIMESet and (CR.X = FIMECaret.X) and (CR.Y = FIMECaret.Y)
    and (CR.W = FIMECaret.W) and (CR.H = FIMECaret.H) then
      Exit;

  FIMECaret := CR;
  FIMESet := ZUIPlaceIME(FView.Handle, CR);
  { Off unless ZUI_IME_TRACE is set: a batch run can then show where the IME was
    pointed without a screenshot of a candidate list. }
  if SysUtils.GetEnvironmentVariable('ZUI_IME_TRACE') <> '' then
      Writeln('ime caret ', CR.X, ',', CR.Y, ' ', CR.W, 'x', CR.H,
        ' placed=', FIMESet);
end;

end.
