unit RenderDemo.Host;

{
  Host for the ported Render_Demo series (Lazarus/FPC, Z.DrawEngine + OpenGL).

  Provenance
  ----------
  Delphi original: S:\Render_Demo\Common\MotionDemo.Host.pas plus the per-demo
  FMX form.  The original binds TDrawEngineInterface_FMX to a TPaintBox canvas
  for the live page, and to an offscreen TBitmap for the unattended frames.

  What the port does instead, and why
  -----------------------------------
    * The live page is rendered by the *raster* backend (TDrawEngine into a
      TMRaster) and that raster is presented by TDrawEngine_OpenGL, exactly the
      pattern already proven on this machine by Q:\Learn_Demo.  Reason: the FMX
      presenter does not exist on FPC, and the GL presenter rounds glyph boxes
      differently, so drawing straight into GL would shift every label of a
      1600x900 page that was tuned against integer raster metrics.
    * The raster is regenerated at the control's own size on every paint for
      "flow" scenes (Ctx.Width/Height follow the window, as the Delphi host
      did), and at the fixed 1600x900 authoring size for "fixed" scenes (those
      that map the design space themselves, as _217 did with a matrix).
    * An --auto frame is the same render call into the same raster at
      1600x900, so the PNG and the window show identical pixels.

  UI
  --
  The chrome (frame, GL surface, parameter deck) is a designed .lfm form
  declared in RenderDemo.Host.lfm.  No control is created in code - the host
  only binds behaviour and text to the controls it is handed.

  Owner rules honoured here
  -------------------------
    * every artifact sits next to the exe and starts with the exe base name;
    * no absolute path is ever built;
    * text is at least 12 pt (the Delphi deck used 9-10 pt, so the port widens
      the deck to 360 px and keeps the same wording);
    * labels carry Anchors so a resized window keeps the deck laid out.

  File contract (identical to the Delphi host):
    <exe>_data.json     live parameters, read back on the next start
    <exe>_run.log       trace and status of this run
    <exe>_screen.png    the live page at exit, or of a --ui-shot run
    <exe>_frame_NN.png  one frame per capture step of an --auto run
    <exe>_shot_NN.png   manual SNAPSHOT files
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math, Graphics, Controls, Forms, StdCtrls, ComCtrls,
  ExtCtrls,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.Json, Z.DrawEngine,
  GL, Z.DrawEngine.LCL.OpenGL,
  RenderDemo.Scene, RenderDemo.Kit
{$IFDEF MSWINDOWS}
  , Windows
{$ENDIF}
  ;

type
  { Handles of the runtime parameter deck.  The layout lives in the .lfm; the
    host only binds behaviour.  Any member may be nil (a scene that declares no
    parameter) and such a row is hidden instead of being left inert. }
  TDemoDeck = record
    ParamBar: array [0 .. 2] of TTrackBar;
    ParamValue: array [0 .. 2] of TLabel;
    ParamName: array [0 .. 2] of TLabel;
    SpeedBar: TTrackBar;
    SpeedValue: TLabel;
    AnimateCheck: TCheckBox;
    StatusLabel: TLabel;
    ResetButton: TButton;
    SnapshotButton: TButton;
    ExitButton: TButton;
  end;

  TDemoHost = class
  private
    FForm: TForm;
    FView: TDrawEngine_OpenGL;
    FScene: TDemoScene;
    FDeck: TDemoDeck;
    { Scene surface: one raster and one engine for the whole session, so
      engine-owned caches inside a scene stay valid across frames. }
    FRaster: TMRaster;
    FEng: TDrawEngine;
    FShotIndex: Integer;
    FExitCode: Integer;
    FAutoMode: Boolean;
    FAutoFrames: Integer;
    FUiShot: string;
    FDeckTest: Boolean;
    { --mode-test=<base>: capture <base>_a.png, switch the render path the way the
      RENDER button does, capture <base>_b.png.  Empty means off. }
    FModeTest: string;
    FTime: Double;
    FSpeed: Single;
    FAnimate: Boolean;
    FParam: array [0 .. 2] of Single;
    FFrameIndex: Integer;
    FDesignFixed: Boolean;
    FExitFilesDone: Boolean;
    FStartTick: QWord;
    FTickCount: Integer;
    { --perf diagnostics: a one-off breakdown of the live path, and a frame
      counter that reports the rate the timer actually achieves.  Both are off
      unless the flag is passed, so a demo never pays for them. }
    FPerfWanted: Boolean;
    FPerfDone: Boolean;
    FPerfFrames: Integer;
  { Frames this view has really painted since the counter was last reset.  The
    still capture waits on this instead of on a fixed delay: on a machine whose
    OpenGL is GDI Generic the first frame alone costs about a second, and a grab
    taken earlier catches a half painted client area. }
  FPaintedFrames: Integer;
    FPerfTick: QWord;
    FPerfPaintMs: Double;
    FPerfRasterMs: Double;
    FPerfPresentMs: Double;
    { Live path selector.  False keeps the historical pipeline (rasterize the
      page on the CPU, then upload the picture as one texture).  True hands the
      scene's draw commands straight to the GL engine, which draws the page
      with the backend's design-space viewport and never resamples a bitmap. }
    FDirectLive: Boolean;
    { --gl-shot: capture the GL back buffer a few frames in and stop.  This is
      the only way to see what the direct path really produces, because the
      window is composited by the driver and a GDI screen grab needs a desktop
      session. }
    FShotGLWanted: Boolean;
    FShotGLFrames: Integer;
    FShotGLFile: string;
    { Milliseconds the control spent between two OnRender calls: flush of the
      command buffer, SwapBuffers, and idle.  Timing the gap is the only honest
      way to attribute what is left once the page itself costs nothing. }
    FLastPaintEnd: Double;
    FPresentMs: Double;
    { Guards the software frame handler against re-entering the renderer. }
    FInSoftPaint: Boolean;
    { Set once, from the first live frame, when the path had to be chosen by
      asking the driver what it is rather than by trusting the .lpr default. }
    FAutoPathProbed: Boolean;
    FOnPathAutoFallback: TNotifyEvent;
    { Typography policy, parsed once from --ink / --inktop.  It has to be pushed
      onto every engine that draws a page, not only onto FEng: the direct path
      renders into FView.Engine, which is a second TDrawEngine with its own
      defaults, and a policy set only on FEng silently did nothing there. }
    FInkAlign: Boolean;
    FInkTop: Boolean;
    procedure ApplyInkPolicy(D: TDrawEngine);
    { Asks the driver who it is and drops to the raster presentation when the
      answer is a software emulation.  Runs at most once, from PaintLive. }
    procedure ProbePathCapability;
    procedure SoftFramePaint(Sender: TObject);
    procedure PerfProbe;
    procedure PerfFrameDone(const APaintMs, APresentMs, ARasterMs: Double);
    { Live path B: the scene draws into the GL engine itself. }
    procedure PaintLiveDirect;
    { Saves the GL back buffer as a PNG, then quits (--gl-shot). }
    procedure CaptureGLShot;
    function DemoFile(const ASuffix: string): string;
    procedure LogStatus(const AText: string);
    procedure LogReport;
    procedure FillContext(out Ctx: TDemoContext; const AWidth, AHeight: Integer;
      const ATime: Double; const AIndex, ACount: Integer; const ALive: Boolean);
    procedure EnsureRaster(const W, H: Integer);
    { Renders the scene into FRaster at W x H.  Shared by the live page and by
      the unattended frames so both produce identical pixels. }
    procedure RenderSceneToRaster(const W, H: Integer);
    procedure LoadDemoData;
    procedure SaveDemoData;
    { Deck helpers: LCL TTrackBar positions are integers, the scene parameters
      are floats, so every bar maps 0..1000 onto [Min..Max]. }
    function BarValue(const Bar: TTrackBar; AMin, AMax: Single): Single;
    procedure SetBarRange(const Bar: TTrackBar; AMin, AMax, AValue: Single);
    procedure DeckRefresh;
    { True when the caller asked for an unattended run. }
    function CaptureClient(AForm: TForm; Dst: TMRaster): Boolean;
    function CaptureWindow(const AFileName: string): Boolean;
    { Software counterpart of CaptureGLShot: grabs the window and crops the GL
      view rectangle out of it, so both presentations produce the same
      1516 x 852 still and can be compared pixel for pixel. }
    procedure CaptureSoftShot;
    procedure ClearRow(const I: Integer);
    function ReportLine(const AText: string): string;
  public
    constructor Create(AForm: TForm; AView: TDrawEngine_OpenGL;
      AScene: TDemoScene);
    destructor Destroy; override;
    procedure ParseCommandLine;
    function UsesAutomation: Boolean;
    function RunAutomation: Boolean;
    procedure WriteExitArtifacts;
    { Draws the live page into the GL surface; called from OnRender. }
    procedure PaintLive;
    { One timer tick: advances the clock and refreshes the status line. }
    procedure Advance;
    procedure AttachDeck(const ADeck: TDemoDeck);
    { Deck verbs, wired by the frame's .lfm handlers. }
    procedure DeckBarChange(Sender: TObject);
    procedure DeckSpeedChange(Sender: TObject);
    procedure DeckAnimateChange(Sender: TObject);
    procedure DeckResetClick(Sender: TObject);
    procedure DeckSnapshotClick(Sender: TObject);
    procedure DeckExitClick(Sender: TObject);
    procedure RunDeckTest;
    { --metrics: asks the engine itself how wide a string is at each size we use,
      so a layout audit can use real advances instead of a guessed factor. }
    procedure DumpTextMetrics;
    function DeckTestPending: Boolean;
    property ExitCode: Integer read FExitCode;
    property Scene: TDemoScene read FScene;
    { True for scenes that author their own 1600x900 space (the _217 style,
      which scaled a fixed design with a matrix).  False for scenes that lay out
      from Ctx.Width/Height (the _300 style). }
    property DesignFixed: Boolean read FDesignFixed write FDesignFixed;
    procedure SetDirectLive(const Value: Boolean);
    { True: the page is drawn by GL directly instead of being rasterized and
      uploaded as a picture.  The .lpr no longer has to ask for it - every demo
      opens on this side and the frame button switches - and writing it also
      tells the scene which backend is presenting, so the page's own labels stop
      claiming to be an OpenGL canvas while a raster is on screen. }
    property DirectLive: Boolean read FDirectLive write SetDirectLive;
    { Raised once, from inside the first paint, when ProbePathCapability moved
      the run from GL to the raster path.  FDirectLive is already updated, so
      the frame only has to re-label its RENDER button. }
    property OnPathAutoFallback: TNotifyEvent
      read FOnPathAutoFallback write FOnPathAutoFallback;
  end;

  { The designed window.  Everything visible is declared in
    RenderDemo.Host.lfm; this class carries behaviour only. }
  TDemoFrame = class(TForm)
    GLView: TDrawEngine_OpenGL;
    btnRenderMode: TButton;
    Sidebar: TPanel;
    Edge: TPanel;
    lblTitle: TLabel;
    lblSub: TLabel;
    lblScene: TLabel;
    lblParams: TLabel;
    lblParam0: TLabel;
    valParam0: TLabel;
    trkParam0: TTrackBar;
    lblParam1: TLabel;
    valParam1: TLabel;
    trkParam1: TTrackBar;
    lblParam2: TLabel;
    valParam2: TLabel;
    trkParam2: TTrackBar;
    lblSpeed: TLabel;
    valSpeed: TLabel;
    trkSpeed: TTrackBar;
    chkAnimate: TCheckBox;
    lblAnimate: TLabel;
    btnReset: TButton;
    btnSnapshot: TButton;
    btnExit: TButton;
    lblStatus: TLabel;
    lblNote: TLabel;
    Timer1: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure GLViewRender(Sender: TObject);
    procedure Timer1Timer(Sender: TObject);
    procedure BtnResetClick(Sender: TObject);
    procedure BtnSnapshotClick(Sender: TObject);
    procedure BtnExitClick(Sender: TObject);
    procedure TrkChange(Sender: TObject);
    procedure ChkAnimateChange(Sender: TObject);
    procedure BtnRenderModeClick(Sender: TObject);
    procedure AppException(Sender: TObject; E: Exception);
  private
    FHost: TDemoHost;
    FScene: TDemoScene;
    FDesignFixed: Boolean;
    FDirectLive: Boolean;
    FUiShotRequested: Boolean;
    procedure BuildDeck(out ADeck: TDemoDeck);
    procedure ApplyChrome;
    procedure ApplyRenderMode;
    procedure SyncRenderSpace;
    { Called by the host when it moved the run off GL because the driver has no
      device behind it; the button label is the only thing left to fix. }
    procedure PathAutoFallback(Sender: TObject);
    { Grows the client so the GL surface equals the authored design box. }
    procedure FitDesignOneToOne;
  public
    constructor Create(TheOwner: TComponent); override;
    { Hands the scene to the frame and creates the host.  Call once, after
      CreateForm and before Execute. }
    procedure AttachScene(AScene: TDemoScene);
    { Parses the command line, runs unattended work or shows the window. }
    procedure Execute;
    property Host: TDemoHost read FHost;
    property DesignFixed: Boolean read FDesignFixed write FDesignFixed;
    property DirectLive: Boolean read FDirectLive write FDirectLive;
  end;

var
  DemoFrame: TDemoFrame;

{ Creates the frame, attaches the scene and runs it.  Every demo's .lpr calls
  this single procedure, so the streaming guard, the DesignFixed switch and the
  automation contract cannot drift from demo to demo.
  ADesignFixed = True for scenes that author their own 1600x900 space. }
procedure RunDemo(AScene: TDemoScene; const ADesignFixed: Boolean); overload;

{ Same, plus the choice of live path.  ADirectLive = True draws the page with
  GL commands instead of rasterizing it into a bitmap and uploading that; it is
  an overload so the 104 existing .lpr entry calls stay untouched.

  EVERY demo ships both paths now, so the two argument form starts on the GL
  side and the frame button flips to the raster side.  The raster path is what
  these pages were tuned against, so it stays one click away, not dropped. }
procedure RunDemo(AScene: TDemoScene; const ADesignFixed,
  ADirectLive: Boolean); overload;

implementation

const
  { A still is only useful if the window has really painted.  Three frames is
    one more than the paint latency of this machine needs (the first frame alone
    costs about a second on GDI Generic OpenGL), and eight seconds is the guard:
    a demo that never paints still writes a picture and says so in its log. }
  UI_SHOT_FRAMES = 3;
  UI_SHOT_WAIT_MS = 8000;

{$IFDEF MSWINDOWS}
  { PrintWindow flags.  The Windows unit in this FPC ships the declaration but
    not these two names, and PW_RENDERFULLCONTENT is the one that matters: without
    it a composited window (or one whose content is GL backed) prints as a white
    rectangle. }
  PW_CLIENTONLY = $00000001;
  PW_RENDERFULLCONTENT = $00000002;
{$ENDIF}

{$IFDEF MSWINDOWS}
function PrintWindow(hWnd: HWND; hdcBlt: HDC; nFlags: UINT): BOOL; stdcall;
  external 'user32.dll' name 'PrintWindow';
{$ENDIF}

{$R *.lfm}

{ The GL surface class is not on the Lazarus palette, so it must be in the class
  registry before the .lfm is streamed, otherwise the form loader cannot resolve
  "object GLView: TDrawEngine_OpenGL".
  "Classes." is spelled out because the Windows unit also exports a RegisterClass
  for window classes and would shadow the RTL one here. }
procedure RegisterGLCore;
begin
  if Classes.GetClass('TDrawEngine_OpenGL') = nil then
      Classes.RegisterClass(TDrawEngine_OpenGL);
end;

{ The GL surface publishes Left/Top/Width/Height/Align and Anchors, but not
  TabOrder.  A TabOrder line in the .lfm raises
  "EReadError: Unknown property TabOrder" at stream time, and LCL answers that
  with a modal dialog - which an unattended run can never dismiss, so it looks
  like a hang.  The .lfm therefore keeps only published properties. }
constructor TDemoFrame.Create(TheOwner: TComponent);
begin
  inherited Create(TheOwner);
end;

procedure RunDemo(AScene: TDemoScene; const ADesignFixed: Boolean);
begin
  { True, not False: the GL path is the one the frame opens on and the button
    switches to the raster path.  This is the only place the default lives, so
    no .lpr had to change for the whole set to gain both presentations. }
  RunDemo(AScene, ADesignFixed, True);
end;

procedure RunDemo(AScene: TDemoScene; const ADesignFixed,
  ADirectLive: Boolean);
begin
  try
    Application.CreateForm(TDemoFrame, DemoFrame);
  except
    { A streaming fault would otherwise open a modal error box that an
      unattended run can never dismiss, which looks exactly like a hang. }
    on E: Exception do
      begin
        Trace('lpr:createform-failed ' + E.ClassName + ': ' + E.Message);
        Halt(4);
      end;
  end;
  DemoFrame.DesignFixed := ADesignFixed;
  DemoFrame.DirectLive := ADirectLive;
  DemoFrame.AttachScene(AScene);
  DemoFrame.Execute;
end;

{ ------------------------------- host ------------------------------------- }

constructor TDemoHost.Create(AForm: TForm; AView: TDrawEngine_OpenGL;
  AScene: TDemoScene);
var
  I: Integer;
begin
  inherited Create;
  FForm := AForm;
  FView := AView;
  FScene := AScene;
  FSpeed := 1.0;
  FAnimate := True;
  FExitCode := 0;
  FAutoFrames := 4;
  FTime := 0;
  FFrameIndex := 0;
  FShotIndex := 0;
  FStartTick := GetTickCount64;
  FTickCount := 0;
  FDesignFixed := False;
  FDirectLive := False;
  FShotGLWanted := False;
  FShotGLFrames := 4;
  FShotGLFile := '';
  FLastPaintEnd := 0;
  FPresentMs := 0;
  FPerfWanted := HasArg('--perf');
  FPerfDone := False;
  FPerfFrames := 0;
  FPerfTick := GetTickCount64;
  FPerfPaintMs := 0;
  FPerfRasterMs := 0;
  FInSoftPaint := False;
  for I := 0 to 2 do
    if (AScene <> nil) and (I < AScene.LiveParamCount) then
        FParam[I] := AScene.LiveParams[I].Default;
  FRaster := TMRaster.Create;
  FEng := TDrawEngine.Create;
  FEng.ViewOptions := [];
  { Optical centring.  The cell box the engine measures carries the atlas leading
    and sits the ink low, so centring by it drops the type ~2.5 px below the
    middle of a box.  --ink switches every centred draw on the page to the ink
    box, which is how the pilot run is compared against the default. }
  { Typography policy, decided once for the whole set:
      - glyphs are sampled crisp (the library default) and never through GDI;
      - centred draws align the ink box, because the cell box carries leading and
        drops the type ~2.5 px below the middle of its box;
      - a draw with center = false keeps the cell top, because the pages position
        their own text rects and were laid out against that origin (shifting every
        line up by the ink offset collides with the rules above them, measured on
        _217).  --inktop is kept as a per-page experiment;
      - boxes drawn by the shared chrome helpers centre their ink themselves.
    --noink restores the historical cell-box centring for A/B captures. }
  FInkAlign := not HasArg('--noink');
  FInkTop := HasArg('--inktop');
  ApplyInkPolicy(FEng);
  Trace('host:ink-align=' + BoolToStr(FEng.TextAlignByInk, True) +
    ' inktop=' + BoolToStr(FEng.TextTopByInk, True));
  if FEng.TextTopByInk or FEng.TextAlignByInk then
      Trace(Format('host:ink-probe top=%.2f ink=%.2f,%.2f cell=%.2f,%.2f',
        [FEng.GetTextInkTop('STROKE WEIGHT', 16),
         FEng.GetTextInkSize('STROKE WEIGHT', 16)[0],
         FEng.GetTextInkSize('STROKE WEIGHT', 16)[1],
         FEng.GetTextSize('STROKE WEIGHT', 16)[0],
         FEng.GetTextSize('STROKE WEIGHT', 16)[1]]));
  { The software presentation paints through Paint instead of the GL context, so
    the control fires its own render callback to let the host rebuild the page at
    the start of every software frame.  Without it the scene would be drawn once
    and the same page blitted forever. }
  if FView <> nil then
      FView.OnSoftRender := SoftFramePaint;
  { Glyph policy is inherited, on purpose.  The library default is fsCrisp (see
    TFontSampling in Z.MemoryRaster.pas), and that is what these pages want: the
    baked atlas is 28 px Tahoma while the body type here is 11..13 px.  A host
    level override would hide a regression in the library default and would let
    the interactive window and the unattended runs (--auto / --ui-shot /
    --deck-test) drift apart, so nothing is assigned here. }
  Trace('host:create');
  LoadDemoData;
end;

destructor TDemoHost.Destroy;
begin
  WriteExitArtifacts;
  DisposeObject(FRaster);
  DisposeObject(FEng);
  inherited Destroy;
end;

function TDemoHost.DemoFile(const ASuffix: string): string;
begin
  Result := ArtifactPath(ASuffix);
end;

{ Pushes the typography policy onto an engine.  Cheap (two writes), so it runs
  before every page render instead of only once: the direct path draws into
  FView.Engine, and that engine may be created or reset after the host's own. }
procedure TDemoHost.ApplyInkPolicy(D: TDrawEngine);
begin
  if D = nil then
      Exit;
  D.TextAlignByInk := FInkAlign;
  D.TextTopByInk := FInkTop;
end;

procedure TDemoHost.SoftFramePaint(Sender: TObject);
begin
  { The control calls this from its paint handler, once per software frame.  It
    is the exact counterpart of the GL path's OnRender, so it simply runs the
    same frame routine; the re-entrancy guard is there because rebuilding the
    page can invalidate the control (a resized raster, a font page change) and
    an invalidation raised while painting must not re-enter the renderer. }
  if FInSoftPaint then
      Exit;
  FInSoftPaint := True;
  try
    PaintLive;
  finally
    FInSoftPaint := False;
  end;
end;

procedure TDemoHost.SetDirectLive(const Value: Boolean);
begin
  FDirectLive := Value;
  { The two presentations own the client area, so whichever one is leaving has
    to hand it back: a stale software page would keep being blitted over the GL
    frames, and a stale GL frame would sit under a returning software page. }
  if (FView <> nil) and Value then
      FView.ClearSoftPage;
  { One place decides what the page calls its own output, so the label cannot
    drift from the backend that is actually drawing. }
  CanvasIsGL := Value;
  { Every start and every toggle records itself here.  A still cannot state
    which unit drew it (--auto stills always come from the raster engine), so
    this line is what lets a run log and a screenshot be checked against each
    other -- and it is the per demo evidence that both paths exist in a build. }
  LogStatus('backend=' + CanvasBackend +
    Format(' direct=%s', [BoolToStr(FDirectLive, True)]));
end;

procedure TDemoHost.LogStatus(const AText: string);
begin
  Trace('status: ' + AText);
end;

function TDemoHost.ReportLine(const AText: string): string;
begin
  Result := 'report: ' + AText;
end;

procedure TDemoHost.LogReport;
var
  Lines: TStringList;
  I: Integer;
begin
  if FScene = nil then
      Exit;
  { The scene writes into a plain list and the host owns the file: the scene
    never learns a path, and every demo keeps one log format. }
  Lines := TStringList.Create;
  try
    FScene.Report(Lines);
    for I := 0 to Lines.Count - 1 do
        Trace(ReportLine(Lines[I]));
  finally
    Lines.Free;
  end;
end;

function TDemoHost.BarValue(const Bar: TTrackBar; AMin, AMax: Single): Single;
begin
  if Bar = nil then
      Exit(AMin);
  if AMax <= AMin then
      Exit(AMin);
  Result := AMin + (AMax - AMin) * (Bar.Position / 1000.0);
end;

procedure TDemoHost.SetBarRange(const Bar: TTrackBar; AMin, AMax, AValue: Single);
var
  P: Integer;
begin
  if Bar = nil then
      Exit;
  { Range first, then position: assigning Position fires OnChange, and a handler
    that read the old range would clamp what it is being told. }
  Bar.Min := 0;
  Bar.Max := 1000;
  Bar.Frequency := 1;
  if AMax > AMin then
      P := Round((AValue - AMin) / (AMax - AMin) * 1000)
  else
      P := 0;
  if P < 0 then
      P := 0;
  if P > 1000 then
      P := 1000;
  Bar.Position := P;
end;

procedure TDemoHost.ClearRow(const I: Integer);
begin
  if FDeck.ParamBar[I] <> nil then
      FDeck.ParamBar[I].Visible := False;
  if FDeck.ParamValue[I] <> nil then
      FDeck.ParamValue[I].Visible := False;
  if FDeck.ParamName[I] <> nil then
      FDeck.ParamName[I].Visible := False;
end;

procedure TDemoHost.AttachDeck(const ADeck: TDemoDeck);
var
  I: Integer;
begin
  FDeck := ADeck;
  for I := 0 to 2 do
    begin
      if FDeck.ParamBar[I] = nil then
          Continue;
      if (FScene = nil) or (I >= FScene.LiveParamCount) then
        begin
          { A slider that moves nothing is worse than no slider at all. }
          ClearRow(I);
          Continue;
        end;
      SetBarRange(FDeck.ParamBar[I], FScene.LiveParams[I].Min,
        FScene.LiveParams[I].Max, FParam[I]);
      if not Assigned(FDeck.ParamBar[I].OnChange) then
          FDeck.ParamBar[I].OnChange := DeckBarChange;
      if FDeck.ParamName[I] <> nil then
          FDeck.ParamName[I].Caption := FScene.LiveParams[I].Name;
    end;
  if FDeck.SpeedBar <> nil then
    begin
      FDeck.SpeedBar.Min := 0;
      FDeck.SpeedBar.Max := 1000;
      FDeck.SpeedBar.Frequency := 1;
      FDeck.SpeedBar.Position := Round((FSpeed - 0.2) / 1.8 * 1000);
      if not Assigned(FDeck.SpeedBar.OnChange) then
          FDeck.SpeedBar.OnChange := DeckSpeedChange;
    end;
  if FDeck.AnimateCheck <> nil then
    begin
      FDeck.AnimateCheck.Checked := FAnimate;
      if not Assigned(FDeck.AnimateCheck.OnChange) then
          FDeck.AnimateCheck.OnChange := DeckAnimateChange;
    end;
  if (FDeck.ResetButton <> nil) and not Assigned(FDeck.ResetButton.OnClick) then
      FDeck.ResetButton.OnClick := DeckResetClick;
  if (FDeck.SnapshotButton <> nil) and
    not Assigned(FDeck.SnapshotButton.OnClick) then
      FDeck.SnapshotButton.OnClick := DeckSnapshotClick;
  if (FDeck.ExitButton <> nil) and not Assigned(FDeck.ExitButton.OnClick) then
      FDeck.ExitButton.OnClick := DeckExitClick;
  DeckRefresh;
  Trace('deck:attached params=' + IntToStr(FScene.LiveParamCount));
end;

procedure TDemoHost.DeckRefresh;
var
  I: Integer;
  Span: Single;
  S: string;
begin
  if FScene = nil then
      Exit;
  for I := 0 to 2 do
    begin
      if (FDeck.ParamValue[I] = nil) or (I >= FScene.LiveParamCount) then
          Continue;
      { Decimal places follow the declaration, as in the Delphi deck: a suffix
        means a unit (pixels, degrees), otherwise a narrow range keeps 3 digits
        and a wide one keeps 1. }
      Span := FScene.LiveParams[I].Max - FScene.LiveParams[I].Min;
      { Decimals follow the declared range, not a fixed pattern: a 1.0-wide
        stroke must not print "2 x" for 1.5, and a 90-degree spin does not need
        three digits after the point. }
      if Span < 0.6 then
          S := Format('%.2f%s', [FParam[I], FScene.LiveParams[I].Suffix])
      else if Span < 4 then
          S := Format('%.1f%s', [FParam[I], FScene.LiveParams[I].Suffix])
      else
          S := Format('%.0f%s', [FParam[I], FScene.LiveParams[I].Suffix]);
      FDeck.ParamValue[I].Caption := S;
    end;
  if FDeck.SpeedValue <> nil then
      FDeck.SpeedValue.Caption := Format('%.2f x', [FSpeed]);
  if FDeck.AnimateCheck <> nil then
      FDeck.AnimateCheck.Checked := FAnimate;
end;

procedure TDemoHost.DeckBarChange(Sender: TObject);
var
  I: Integer;
begin
  if (FScene = nil) or (Sender = nil) then
      Exit;
  for I := 0 to Min(2, FScene.LiveParamCount - 1) do
    if (FDeck.ParamBar[I] <> nil) and (Sender = FDeck.ParamBar[I]) then
      begin
        FParam[I] := BarValue(FDeck.ParamBar[I], FScene.LiveParams[I].Min,
          FScene.LiveParams[I].Max);
        DeckRefresh;
        SaveDemoData;
        { The scene caches its analysis, so the repaint is what forces a rebuild
          with the new value. }
        if FView <> nil then
            FView.InvalidateGL;
        Trace(Format('deck:param%d=%.4f', [I, FParam[I]]));
        Exit;
      end;
end;

procedure TDemoHost.DeckSpeedChange(Sender: TObject);
begin
  if FDeck.SpeedBar = nil then
      Exit;
  FSpeed := 0.2 + 1.8 * (FDeck.SpeedBar.Position / 1000.0);
  if FSpeed < 0.2 then
      FSpeed := 0.2;
  if FSpeed > 2.0 then
      FSpeed := 2.0;
  DeckRefresh;
  SaveDemoData;
  Trace(Format('deck:speed=%.2f', [FSpeed]));
end;

procedure TDemoHost.DeckAnimateChange(Sender: TObject);
begin
  if FDeck.AnimateCheck = nil then
      Exit;
  FAnimate := FDeck.AnimateCheck.Checked;
  SaveDemoData;
  Trace('deck:animate=' + BoolToStr(FAnimate, True));
end;

procedure TDemoHost.DeckResetClick(Sender: TObject);
var
  I: Integer;
begin
  if FScene = nil then
      Exit;
  for I := 0 to Min(2, FScene.LiveParamCount - 1) do
      FParam[I] := FScene.LiveParams[I].Default;
  FSpeed := 1.0;
  FTime := 0;
  FFrameIndex := 0;
  FAnimate := True;
  for I := 0 to Min(2, FScene.LiveParamCount - 1) do
    if FDeck.ParamBar[I] <> nil then
      begin
        { Detach while the value jumps back, otherwise the reset would be
          written down as a user edit once per row. }
        FDeck.ParamBar[I].OnChange := nil;
        SetBarRange(FDeck.ParamBar[I], FScene.LiveParams[I].Min,
          FScene.LiveParams[I].Max, FParam[I]);
        FDeck.ParamBar[I].OnChange := DeckBarChange;
      end;
  if FDeck.SpeedBar <> nil then
    begin
      FDeck.SpeedBar.OnChange := nil;
      FDeck.SpeedBar.Position := Round((FSpeed - 0.2) / 1.8 * 1000);
      FDeck.SpeedBar.OnChange := DeckSpeedChange;
    end;
  DeckRefresh;
  SaveDemoData;
  if FView <> nil then
      FView.InvalidateGL;
  Trace('deck:reset');
end;

procedure TDemoHost.DeckSnapshotClick(Sender: TObject);
var
  FileName: string;
begin
  Inc(FShotIndex);
  FileName := DemoFile(Format('_shot_%.2d.png', [FShotIndex]));
  if CaptureWindow(FileName) then
      LogStatus(Format('snapshot=%s bytes=%d',
        [ExtractFileName(FileName), FileBytes(FileName)]))
  else
      LogStatus('snapshot_failed=' + ExtractFileName(FileName));
end;

procedure TDemoHost.DeckExitClick(Sender: TObject);
begin
  { Closing skips nothing in LCL, but the exit files are written here anyway so
    they exist even if the close is cancelled by another handler. }
  WriteExitArtifacts;
  if FForm <> nil then
      FForm.Close;
end;

function TDemoHost.DeckTestPending: Boolean;
begin
  Result := FDeckTest;
end;

procedure TDemoHost.DumpTextMetrics;
const
  SIZE_LIST: array[0..5] of Integer = (8, 9, 10, 11, 12, 13);
  SAMPLE: array[0..3] of string = (
    'MMMMMMMMMM',
    'Turret (+12,-26)',
    'the quick brown fox jumps over the lazy dog',
    'STROKE WEIGHT');
var
  SI, TI: Integer;
  V, VI: TDEVec;
  W, H, IW, IH: Double;
begin
  for SI := Low(SIZE_LIST) to High(SIZE_LIST) do
    for TI := Low(SAMPLE) to High(SAMPLE) do
      begin
        V := FEng.GetTextSize(SAMPLE[TI], SIZE_LIST[SI]);
        VI := FEng.GetTextInkSize(SAMPLE[TI], SIZE_LIST[SI]);
        W := V[0];
        H := V[1];
        IW := VI[0];
        IH := VI[1];
        LogStatus(Format('metrics: size=%d chars=%d w=%.1f h=%.1f adv=%.4f ink=%.1f,%.1f text=%s',
          [SIZE_LIST[SI], Length(SAMPLE[TI]), W, H,
           W / (Length(SAMPLE[TI]) * SIZE_LIST[SI]), IW, IH, SAMPLE[TI]]));
      end;
end;

procedure TDemoHost.RunDeckTest;
var
  I, Pumps, Failures: Integer;
  Bar: TTrackBar;
  Saved, Probe: Single;
  ShotFile, Caption: string;
  Procedure_Ok: Boolean;
  SavedDirect: Boolean;

  procedure Check(const AName: string; ACondition: Boolean;
    const ADetail: string);
  begin
    if ACondition then
        LogStatus('decktest:' + AName + '=ok ' + ADetail)
    else
      begin
        Inc(Failures);
        LogStatus('decktest:' + AName + '=FAIL ' + ADetail);
      end;
  end;

begin
  Failures := 0;
  Procedure_Ok := True;
  if FScene = nil then
    begin
      LogStatus('decktest:scene=nil');
      Exit;
    end;
  if (FForm = nil) or (FDeck.ParamBar[0] = nil) then
    begin
      LogStatus('decktest:deck=missing');
      Exit;
    end;
  { The window must be laid out before a bar can report a sane track length. }
  FForm.Show;
  for Pumps := 1 to 30 do
    begin
      Application.ProcessMessages;
      Sleep(5);
    end;

  for I := 0 to FScene.LiveParamCount - 1 do
    begin
      Bar := FDeck.ParamBar[I];
      if Bar = nil then
        begin
          Check(Format('param%d', [I]), False, 'no bar bound');
          Continue;
        end;
      Saved := FParam[I];

      Bar.Position := 0;
      DeckBarChange(Bar);
      Check(Format('param%d_min', [I]),
        Abs(FParam[I] - FScene.LiveParams[I].Min) < 1E-2,
        Format('want %.4f got %.4f', [FScene.LiveParams[I].Min, FParam[I]]));

      Bar.Position := 1000;
      DeckBarChange(Bar);
      Check(Format('param%d_max', [I]),
        Abs(FParam[I] - FScene.LiveParams[I].Max) < 1E-2,
        Format('want %.4f got %.4f', [FScene.LiveParams[I].Max, FParam[I]]));

      Caption := '';
      if FDeck.ParamValue[I] <> nil then
          Caption := FDeck.ParamValue[I].Caption;
      Check(Format('param%d_caption', [I]),
        (FDeck.ParamValue[I] = nil) or (Caption <> ''), Caption);

      SetBarRange(Bar, FScene.LiveParams[I].Min, FScene.LiveParams[I].Max,
        Saved);
      DeckBarChange(Bar);
    end;

  if FDeck.SpeedBar <> nil then
    begin
      Probe := 1.7;
      FDeck.SpeedBar.Position := Round((Probe - 0.2) / 1.8 * 1000);
      DeckSpeedChange(FDeck.SpeedBar);
      Check('speed', Abs(FSpeed - Probe) < 5E-2,
        Format('want %.2f got %.2f', [Probe, FSpeed]));
      FDeck.SpeedBar.Position := Round((1.0 - 0.2) / 1.8 * 1000);
      DeckSpeedChange(FDeck.SpeedBar);
    end
  else
      Check('speed', False, 'no bar bound');

  if FDeck.AnimateCheck <> nil then
    begin
      FDeck.AnimateCheck.Checked := False;
      DeckAnimateChange(FDeck.AnimateCheck);
      Check('animate_off', not FAnimate, 'Checked=False');
      FDeck.AnimateCheck.Checked := True;
      DeckAnimateChange(FDeck.AnimateCheck);
      Check('animate_on', FAnimate, 'Checked=True');
    end
  else
      Check('animate', False, 'no check box bound');

  { SNAPSHOT must produce a real file next to the exe. }
  FShotIndex := 0;
  ShotFile := DemoFile('_shot_01.png');
  if FileExists(ShotFile) then
      { "SysUtils." is spelled out: the Windows unit also exports DeleteFile,
        taking a PChar, and would win the overload with an AnsiString. }
      SysUtils.DeleteFile(ShotFile);
  DeckSnapshotClick(nil);
  Check('snapshot', FileExists(ShotFile),
    Format('bytes=%d', [FileBytes(ShotFile)]));

  DeckResetClick(nil);
  Check('reset',
    Abs(FParam[0] - FScene.LiveParams[0].Default) < 1E-2,
    Format('param0 want %.4f got %.4f',
      [FScene.LiveParams[0].Default, FParam[0]]));

  { The GL / software toggle is a user facing control of every page, so it is
    exercised here as well: flip it, check the host really changed presentation,
    then put it back.  Without this line a broken toggle would only be found by
    a person clicking it. }
  SavedDirect := FDirectLive;
  SetDirectLive(not SavedDirect);
  Check('render_toggle', FDirectLive <> SavedDirect,
    'direct=' + BoolToStr(FDirectLive, True));
  SetDirectLive(SavedDirect);
  Check('render_toggle_back', FDirectLive = SavedDirect,
    'direct=' + BoolToStr(FDirectLive, True));

  LogStatus(Format('decktest:done failures=%d', [Failures]));
  Trace('decktest:done');
end;

procedure TDemoHost.EnsureRaster(const W, H: Integer);
begin
  if (W < 2) or (H < 2) then
      Exit;
  if (FRaster.Width <> W) or (FRaster.Height <> H) then
    begin
      FRaster.SetSize(W, H, RColor(0, 0, 0));
      { The engine draws into this raster through its rasterization surface;
        after a size change the work memory has to be rebound. }
      FEng.Rasterization.SetWorkMemory(FRaster);
      FEng.SetSize;
      FEng.ViewOptions := [];
    end;
end;

procedure TDemoHost.FillContext(out Ctx: TDemoContext;
  const AWidth, AHeight: Integer; const ATime: Double;
  const AIndex, ACount: Integer; const ALive: Boolean);
var
  I: Integer;
begin
  Ctx.Width := AWidth;
  Ctx.Height := AHeight;
  Ctx.Time := ATime;
  Ctx.SceneIndex := AIndex;
  Ctx.SceneCount := ACount;
  Ctx.LiveActive := ALive;
  for I := 0 to 2 do
      Ctx.LiveParam[I] := FParam[I];
end;

procedure TDemoHost.RenderSceneToRaster(const W, H: Integer);
var
  Ctx: TDemoContext;
begin
  if FScene = nil then
      Exit;
  EnsureRaster(W, H);
  if (FRaster.Width <> W) or (FRaster.Height <> H) then
      Exit;
  { Do NOT touch CanvasIsGL here.  An earlier version flipped it to False around
    this render so that off screen stills would caption themselves "raster"; that
    version crashed _283_ImageSamplingLab, _285_ImageBlendLab and _288_SceneNodeLab
    with EStackOverflow (exit 3) within 700 ms, while the identical build without
    the flip ran to completion.  The root cause is not understood, so the flag is
    now written only by SetDirectLive, which follows the presentation switch.  A
    consequence worth knowing: an --auto still shows the caption of the configured
    presentation backend, even though its pixels came from this raster engine. }
  { Clear with the page background first: without it a shrinking repaint would
    leave the previous, larger frame's edges visible. }
  FEng.FillBox(FEng.ScreenRect, BgColor);
  FillContext(Ctx, W, H, FTime, FFrameIndex, FAutoFrames, FAnimate);
  ApplyInkPolicy(FEng);
  FScene.Render(FEng, Ctx);
  FEng.Flush;
end;

{ --perf: one frame of the live path split into its three real costs.

  The ported pages are drawn by the software rasterizer into FRaster and then
  presented as one textured quad, so a "live OpenGL canvas" is really three
  different jobs: rasterize the page on the CPU, re-pack and upload the picture
  as a texture, and draw one quad.  These three are timed separately, and a
  fourth number is taken by drawing the same scene straight into the GL engine,
  which is what the page would cost if the engine rasterized it on the GPU.

  Only runs when --perf is passed, only once, and only from inside OnRender,
  where the GL context is current. }
procedure TDemoHost.PerfProbe;
const
  REPS = 3;
var
  Ctx: TDemoContext;
  T0, T1, T2, T3, T4, ClearMs, CachedMs, FillMs, OneToOneMs, Den: Double;
  I: Integer;
  Renderer, Vendor, Version: string;
  W, H: Integer;
begin
  Renderer := '?';
  Vendor := '?';
  Version := '?';
  { The probe issues GL calls, and on the software path it runs from the paint
    handler rather than from inside the GL render callback.  Making the context
    current here keeps the same probe usable on both paths instead of silently
    reporting nonsense; a failure means the GL half cannot be measured at all,
    which the caller sees as zero milliseconds. }
  if (FView <> nil) and (not FView.MakeCurrent) then
      Exit;
  if glGetString(GL_RENDERER) <> nil then
      Renderer := string(PChar(glGetString(GL_RENDERER)));
  if glGetString(GL_VENDOR) <> nil then
      Vendor := string(PChar(glGetString(GL_VENDOR)));
  if glGetString(GL_VERSION) <> nil then
      Version := string(PChar(glGetString(GL_VERSION)));
  Trace(Format('perf: gl renderer="%s" vendor="%s" version="%s"',
    [Renderer, Vendor, Version]));
  Trace(Format('perf: gl max_texture=%d tile_limit=%d design_fixed=%s',
    [FView.GLInterface.MaxTexture, 0, BoolToStr(FDesignFixed, True)]));

  { 0. the pure clear, so the cost of touching 1.44M pixels is separated from the
    cost of the page itself. }
  T0 := PerfMs;
  for I := 1 to REPS do
    begin
      FEng.FillBox(FEng.ScreenRect, BgColor);
      FEng.Flush;
    end;
  ClearMs := (PerfMs - T0) / REPS;

  { 1. the page as the port currently draws it: CPU rasterizer into FRaster.
    EnsureRaster first, otherwise the engine has no work memory and every
    command below would be a no-op that times as zero. }
  EnsureRaster(DEMO_WIDTH, DEMO_HEIGHT);
  FillContext(Ctx, DEMO_WIDTH, DEMO_HEIGHT, FTime, FFrameIndex, 0, False);
  ApplyInkPolicy(FEng);
  FScene.Render(FEng, Ctx);
  FEng.Flush;
  T0 := PerfMs;
  for I := 1 to REPS do
    begin
      FEng.FillBox(FEng.ScreenRect, BgColor);
      ApplyInkPolicy(FEng);
      FScene.Render(FEng, Ctx);
      FEng.Flush;
    end;
  T1 := PerfMs;

  { 2. the presented path: drop the cached tiles, re-pack BGRA to RGBA, upload,
    draw the quad, and wait for the GPU so the upload is really paid for. }
  for I := 1 to REPS do
    begin
      FView.GLInterface.Invalidate_Texture(FRaster);
      FView.Engine.DrawPicture(FRaster, RectV2(0, 0, DEMO_WIDTH, DEMO_HEIGHT),
        RectV2(0, 0, DEMO_WIDTH, DEMO_HEIGHT), 1);
      FView.Engine.Flush;
      glFinish;
    end;
  T2 := PerfMs;

  { 3. the same quad again, with the tiles still valid: this is the cost of
    drawing a picture that is already on the "GPU" - i.e. the quad plus the
    swap, with no repack and no upload.  The difference against step 2 is
    exactly what re-packaging every frame costs. }
  T3 := PerfMs;
  for I := 1 to REPS do
    begin
      FView.Engine.DrawPicture(FRaster, RectV2(0, 0, DEMO_WIDTH, DEMO_HEIGHT),
        RectV2(0, 0, DEMO_WIDTH, DEMO_HEIGHT), 1);
      FView.Engine.Flush;
      glFinish;
    end;
  CachedMs := (PerfMs - T3) / REPS;

  { 4. an untextured full-screen fill through GL: the raw fill rate of whatever
    driver is behind "OpenGL" on this machine. }
  T4 := PerfMs;
  for I := 1 to REPS do
    begin
      FView.Engine.FillBox(FView.Engine.ScreenRect, BgColor);
      FView.Engine.Flush;
      glFinish;
    end;
  T3 := PerfMs;
  FillMs := (T3 - T4) / REPS;

  { 5. the same scene, drawn straight into the GL engine. }
  W := FView.ClientWidth;
  H := FView.ClientHeight;

  { 5b. the same picture blitted 1:1 to the client size instead of scaled down
    from 1600 to the client width.  A scaled quad asks the software GL to filter
    1.1M pixels; a 1:1 quad asks for none. }
  T4 := PerfMs;
  if (W >= 64) and (H >= 64) then
    for I := 1 to REPS do
      begin
        FView.Engine.DrawPicture(FRaster, RectV2(0, 0, W, H), RectV2(0, 0, W, H), 1);
        FView.Engine.Flush;
        glFinish;
      end;
  OneToOneMs := (PerfMs - T4) / REPS;
  if (W < 64) or (H < 64) then
      Trace('perf: direct skipped, client too small')
  else
    for I := 1 to REPS do
      begin
        FView.Engine.FillBox(FView.Engine.ScreenRect, BgColor);
        FillContext(Ctx, W, H, FTime, FFrameIndex, 0, False);
        ApplyInkPolicy(FView.Engine);
        FScene.Render(FView.Engine, Ctx);
        FView.Engine.Flush;
        glFinish;
      end;

  Trace(Format('perf: page %dx%d client %dx%d', [DEMO_WIDTH, DEMO_HEIGHT, W, H]));
  Den := ClearMs;
  if Den < 0.001 then
      Den := 0.001;
  Trace(Format('perf: clear=%.3f mb_per_s=%.0f', [ClearMs,
    DEMO_WIDTH * DEMO_HEIGHT / 1000 / Den]));
  Trace(Format('perf: page=%.2f ms  present=%.2f ms  cached_quad=%.2f ms  repack_upload=%.2f ms',
    [(T1 - T0) / REPS - ClearMs, (T2 - T1) / REPS, CachedMs,
     ((T2 - T1) - CachedMs * REPS) / REPS]));
  Den := FillMs;
  if Den < 0.001 then
      Den := 0.001;
  Trace(Format('perf: gl_fill=%.2f ms for %dx%d = %.0f kpixel_per_ms  direct_gl=%.2f ms',
    [FillMs, W, H, W * H / 1000 / Den, (PerfMs - T3) / REPS]));
  Trace(Format('perf: blit_1to1=%.2f ms vs scaled cached_quad=%.2f ms', [OneToOneMs, CachedMs]));
  Trace(Format('perf: frame_total=%.2f ms', [(T1 - T0) / REPS + (T2 - T1) / REPS]));
  Trace(Format('perf: upload_bytes_per_frame=%d', [DEMO_WIDTH * DEMO_HEIGHT * 4]));
  { Leave the surface in a sane state: the caller paints the real frame next. }
  FView.InvalidateGL;
end;

procedure TDemoHost.PerfFrameDone(const APaintMs, APresentMs,
  ARasterMs: Double);
var
  Ms: QWord;
  N: Integer;
begin
  Inc(FPerfFrames);
  FPerfPaintMs := FPerfPaintMs + APaintMs;
  FPerfPresentMs := FPerfPresentMs + APresentMs;
  FPerfRasterMs := FPerfRasterMs + ARasterMs;
  Ms := GetTickCount64 - FPerfTick;
  if Ms >= 1000 then
    begin
      N := FPerfFrames;
      if N < 1 then
          N := 1;
      Trace(Format('perf: fps=%.1f paints=%d paint=%.2f raster=%.2f present=%.2f' +
        ' gl_flush=%.1f gl_swap=%.1f  (ms/frame: %.1f)',
        [FPerfFrames * 1000 / Ms, FPerfFrames, FPerfPaintMs / N,
         FPerfRasterMs / N, FPerfPresentMs / N,
         GLStat_FlushMs, GLStat_SwapMs, Ms / N]));
      FPerfFrames := 0;
      FPerfPaintMs := 0;
      FPerfRasterMs := 0;
      FPerfPresentMs := 0;
      FPerfTick := GetTickCount64;
    end;
end;

procedure TDemoHost.PaintLiveDirect;
var
  Ctx: TDemoContext;
begin
  if (FView = nil) or (FView.Engine = nil) or (FScene = nil) then
      Exit;

  { The backend presents the client area as the authored design box, so the
    scene keeps working in 1600x900 units and the scale is applied by the
    viewport - one transform, no bitmap in between.  Scenes that lay out from
    Ctx get the plain client size and no design box at all. }
  if FDesignFixed then
    begin
      if (FView.GLInterface.DesignWidth <> DEMO_WIDTH) or
         (FView.GLInterface.DesignHeight <> DEMO_HEIGHT) then
          FView.SetDesignSize(DEMO_WIDTH, DEMO_HEIGHT);
      FillContext(Ctx, DEMO_WIDTH, DEMO_HEIGHT, FTime, FFrameIndex,
        FAutoFrames, FAnimate);
    end
  else
    begin
      if FView.GLInterface.DesignWidth > 0 then
          FView.SetDesignSize(0, 0);
      FillContext(Ctx, FView.ClientWidth, FView.ClientHeight, FTime,
        FFrameIndex, FAutoFrames, FAnimate);
    end;

  { Same background as the raster path so the two presentations match pixel
    for pixel at 1:1.  The clear itself is done by the backend (AutoClear) with
    this colour, which is cheaper than filling a full-page box. }
  FView.ClearColor := BgColor;

  ApplyInkPolicy(FView.Engine);
  FScene.Render(FView.Engine, Ctx);
  { Executed here rather than left to the control, because --gl-shot has to read
    the back buffer after the commands really ran.  The control's own Flush
    right after OnRender then finds an empty queue, which is free. }
  FView.Engine.Flush;

  if FShotGLWanted then
    begin
      if FShotGLFrames > 0 then
          Dec(FShotGLFrames);
      if FShotGLFrames = 0 then
          CaptureGLShot;
    end;
end;

{ Reads the framebuffer the direct path just drew into and writes it next to the
  exe.  Uses the client size, so the file shows exactly what the user sees -
  letterbox bands included. }
procedure TDemoHost.CaptureGLShot;
var
  Shot: TMRaster;
  W, H: Integer;
begin
  FShotGLWanted := False;
  W := FView.ClientWidth;
  H := FView.ClientHeight;
  if (W < 2) or (H < 2) then
    begin
      LogStatus('glshot: client too small');
      Application.Terminate;
      Exit;
    end;
  Shot := TMRaster.Create;
  try
    Shot.SetSize(W, H, RColor(0, 0, 0));
    if FView.CaptureToRaster(Shot, True) and SaveRasterPNG(Shot, FShotGLFile) then
      begin
        LogStatus(Format('glshot: %dx%d -> %s', [W, H, ExtractFileName(FShotGLFile)]));
        FExitCode := 0;
      end
    else
      begin
        LogStatus('glshot: capture failed');
        FExitCode := 5;
      end;
  finally
    DisposeObject(Shot);
  end;
  Application.Terminate;
end;

procedure TDemoHost.CaptureSoftShot;
{ The software presentation draws through GDI, so there is no framebuffer to
  read.  A screen grab of the window, cropped to the view rectangle, is the
  closest equivalent: same pixels the user is looking at, same size as a GL
  shot, so the two paths can be diffed without rescaling either one. }
var
  Full, Shot: TMRaster;
  X, Y, L, T, W, H, SW, SH: Integer;
  SrcRow, DstRow: PRColorArray;
  Black: TRasterColor;
begin
  FShotGLWanted := False;
  if (FForm = nil) or (FView = nil) then
    begin
      LogStatus('softshot: no window');
      Application.Terminate;
      Exit;
    end;
  L := FView.Left;
  T := FView.Top;
  W := FView.Width;
  H := FView.Height;
  if (W < 2) or (H < 2) then
    begin
      LogStatus('softshot: view too small');
      Application.Terminate;
      Exit;
    end;
  Full := TMRaster.Create;
  Shot := TMRaster.Create;
  try
    if not CaptureClient(FForm, Full) then
      begin
        LogStatus('softshot: capture failed');
        FExitCode := 5;
        Application.Terminate;
        Exit;
      end;
    SW := Full.Width;
    SH := Full.Height;
    Black := RColor(0, 0, 0);
    Shot.SetSize(W, H, Black);
    for Y := 0 to H - 1 do
      begin
        DstRow := Shot.ScanLine[Y];
        if (T + Y >= 0) and (T + Y < SH) then
          begin
            SrcRow := Full.ScanLine[T + Y];
            for X := 0 to W - 1 do
              if (L + X >= 0) and (L + X < SW) then
                  DstRow^[X] := SrcRow^[L + X]
              else
                  DstRow^[X] := Black;
          end;
      end;
    if SaveRasterPNG(Shot, FShotGLFile) then
      begin
        LogStatus(Format('softshot: %dx%d at %d,%d -> %s', [W, H, L, T,
          ExtractFileName(FShotGLFile)]));
        FExitCode := 0;
      end
    else
      begin
        LogStatus('softshot: write failed');
        FExitCode := 5;
      end;
  finally
    DisposeObject(Shot);
    DisposeObject(Full);
    Application.Terminate;
  end;
end;

procedure TDemoHost.ProbePathCapability;
{ Chooses the opening presentation from what the driver actually is, once.

  Every demo used to open on the GL path because that is the better pipeline on
  a machine with a GPU: the engine's commands go straight to the device and no
  page-sized bitmap is ever uploaded.  That reasoning inverts when there is no
  device at all.  On this host the GL context is Microsoft's "GDI Generic" 1.1
  emulation - Win32_VideoController lists only the Hyper-V / Remote Display
  adapters - and every glVertex / glTexImage call is executed by the CPU, which
  measured about 20 % slower per page than the raster engine already in the port
  (README @41).  Opening on GL there ships the worse path as the default.

  So the first frame asks the driver, and switches to the raster side when the
  answer is an emulation.  Three rules keep this from hiding anything:
    - an explicit --soft already starts on the raster side, so nothing changes;
    - --gl-shot and --perf keep the GL path even on an emulation, because they
      exist to show and measure that path as it really is;
    - the switch goes through SetDirectLive, i.e. the same door the RENDER
      button uses, so the backend= log line and the button stay truthful. }
var
  Renderer, Version: string;
  Major, I: Integer;
  P: PChar;

  function GLText(const AName: Cardinal): string;
  begin
    Result := '';
    P := PChar(glGetString(AName));
    if P <> nil then
        Result := string(P);
  end;

begin
  if FAutoPathProbed then
      Exit;
  FAutoPathProbed := True;
  if (not FDirectLive) or (FView = nil) then
      Exit;
  if HasArg('--gl-shot') or HasArg('--perf') then
      Exit;
  if not FView.MakeCurrent then
      Exit;
  Renderer := GLText(GL_RENDERER);
  Version := GLText(GL_VERSION);
  { GL 1.1 is the floor every Windows driver has to expose; anything at 2.0 or
    above means a real ICD.  Unknown counts as real, so a driver whose string
    this code cannot parse keeps today's behaviour. }
  Major := -1;
  I := 1;
  while (I <= Length(Version)) and (Version[I] in ['0' .. '9']) do
      Inc(I);
  if I > 1 then
      Major := StrToIntDef(Copy(Version, 1, I - 1), -1);
  Trace(Format('path: gl renderer="%s" version="%s" major=%d',
    [Renderer, Version, Major]));
  if (Pos('GDI GENERIC', UpperCase(Renderer)) = 0) and
     ((Major < 0) or (Major >= 2)) then
      Exit;
  LogStatus(Format('path: "%s" %s has no device behind it; opening on the raster path',
    [Renderer, Version]));
  SetDirectLive(False);
  if Assigned(FOnPathAutoFallback) then
      FOnPathAutoFallback(Self);
end;

procedure TDemoHost.PaintLive;
var
  W, H, DW, DH: Integer;
  S: Double;
  Dest: TRectV2;
  PaintT0, RasterT1: Double;
begin
  if (FView = nil) or (FScene = nil) then
      Exit;
  { One question, one answer, before the first frame decides anything. }
  ProbePathCapability;
  if FPerfWanted then
    begin
      PaintT0 := PerfMs;
      if not FPerfDone then
        begin
          FPerfDone := True;
          PerfProbe;
        end;
    end
  else
      PaintT0 := 0;
  W := FView.ClientWidth;
  H := FView.ClientHeight;
  if (W < 2) or (H < 2) then
      Exit;
  Inc(FPaintedFrames);

  if FDirectLive then
    begin
      if FPerfWanted and (FLastPaintEnd > 0) then
          FPresentMs := FPresentMs + (PaintT0 - FLastPaintEnd);
      PaintLiveDirect;
      { Nothing is uploaded or blitted any more, so the whole frame cost is the
        command submission: report it as paint and leave present at zero. }
      if FPerfWanted then
        begin
          FLastPaintEnd := PerfMs;
          PerfFrameDone(PerfMs - PaintT0, FPresentMs, 0);
          FPresentMs := 0;
        end;
      Exit;
    end;

  { The raster path works in client pixels end to end.  A design box left set
    by a previous direct frame would be applied on top of the picture this path
    already fitted, so the page would be scaled twice - clear it here as well,
    not only on the toggle, because the toggle is not the only way a run can
    enter this branch. }
  if FView.GLInterface.DesignWidth > 0 then
      FView.SetDesignSize(0, 0);

  if FDesignFixed then
    begin
      DW := DEMO_WIDTH;
      DH := DEMO_HEIGHT;
    end
  else
    begin
      DW := W;
      DH := H;
    end;
  RenderSceneToRaster(DW, DH);
  RasterT1 := PerfMs;
  if FDesignFixed then
    begin
      { One uniform scale keeps the authored aspect ratio, and the page is
        never upscaled past 1:1 - a 1600x900 raster blown up would only soften
        the 11 px type the page was tuned for.

        No matte any more.  The direct GL path fits the design box into the
        same client, so a 10 px matte here made the two presentations disagree
        by 2.4 % in scale and by 10 px in origin: toggling SOFTWARE / OPENGL
        jumped the whole page, which is the very comparison the toggle exists
        to make.  Fit both paths the same way instead. }
      S := Math.Min(W / DW, H / DH);
      if S > 1 then
          S := 1;
      if S <= 0 then
          S := 1;
      Dest := RectV2((W - DW * S) * 0.5, (H - DH * S) * 0.5,
        (W - DW * S) * 0.5 + DW * S, (H - DH * S) * 0.5 + DH * S);
    end
  else
      Dest := RectV2(0, 0, W, H);
  { The raster branch is the software path, so it presents the page through GDI.
    It used to hand the page to the GL engine as one textured quad, which on a
    machine without a vendor ICD costs a 5.7 MB upload plus a full-window quad
    every frame - three to four times the cost of rasterizing the page in the
    first place (measured: 93 ms of glFlush against 26 ms of drawing).  GDI
    reads the raster's own BGRA pixels, so the upload disappears entirely. }
  FView.SetSoftPage(FRaster, Dest);
  if FShotGLWanted then
    begin
      if FShotGLFrames > 0 then
          Dec(FShotGLFrames);
      if FShotGLFrames = 0 then
          CaptureSoftShot;
    end;
  if FPerfWanted then
    begin
      { PerfFrameDone already accumulates ARasterMs into FPerfRasterMs.  Adding
        it here as well doubled every printed raster figure (a 25 ms scene was
        reported as 50 ms), which made the breakdown look like it summed past
        the frame time. }
      PerfFrameDone(PerfMs - PaintT0, PerfMs - RasterT1, RasterT1 - PaintT0);
    end;
end;

procedure TDemoHost.Advance;
var
  Ms: QWord;
begin
  if FAnimate then
    begin
      FTime := FTime + 0.033 * FSpeed;
      FFrameIndex := Trunc(FTime / PHASE_PERIOD) + 1;
    end;
  Inc(FTickCount);
  ms := GetTickCount64 - FStartTick;
  { The status line is refreshed twice a second: a caption that changed every
    tick would cost more than the frame it describes. }
  if (FDeck.StatusLabel <> nil) and (ms >= 500) then
    begin
      FDeck.StatusLabel.Caption := Format('%.1f FPS  /  T %.2f',
        [FTickCount * 1000.0 / ms, FTime]);
      FStartTick := GetTickCount64;
      FTickCount := 0;
    end;
end;

{ ---------------------------- persistence -------------------------------- }

procedure TDemoHost.LoadDemoData;
var
  J: TZ_JsonObject;
  F: string;
  I: Integer;
begin
  F := DemoFile('_data.json');
  if not FileExists(F) then
      Exit;
  J := TZ_JsonObject.Create;
  try
    J.LoadFromFile(F);
    if J.Exists('speed') then
        FSpeed := EnsureRange(J.GetFloat('speed'), 0.2, 2.0);
    if J.Exists('animate') then
        FAnimate := J.GetBool('animate');
    if FScene <> nil then
      for I := 0 to Min(2, FScene.LiveParamCount - 1) do
        if J.Exists('param' + IntToStr(I)) then
            FParam[I] := EnsureRange(J.GetFloat('param' + IntToStr(I)),
              FScene.LiveParams[I].Min, FScene.LiveParams[I].Max);
    Trace('data:loaded ' + ExtractFileName(F));
  finally
    J.Free;
  end;
end;

procedure TDemoHost.SaveDemoData;
var
  J: TZ_JsonObject;
  I: Integer;
begin
  J := TZ_JsonObject.Create;
  try
    if FScene <> nil then
        J.SetString('scene', FScene.Meta.FileBase)
    else
        J.SetString('scene', '');
    for I := 0 to 2 do
        J.SetFloat('param' + IntToStr(I), FParam[I]);
    J.SetFloat('speed', FSpeed);
    J.SetBool('animate', FAnimate);
    J.SaveToFile(DemoFile('_data.json'));
  finally
    J.Free;
  end;
end;

{ --------------------------- window capture ------------------------------- }

{$IFDEF MSWINDOWS}
{ Captures the client area of the real window.  The GL surface has no LCL canvas,
  so PaintTo would leave that rectangle blank; a screen BitBlt is the only path
  that shows what the user actually sees (deck included). }
function TDemoHost.CaptureClient(AForm: TForm; Dst: TMRaster): Boolean;
var
  ScreenDC, MemDC: HDC;
  Bmp: HBITMAP;
  OldObj: HGDIOBJ;
  Bits: Pointer;
  BI: TBitmapInfo;
  P: TPoint;
  W, H, X, Y: Integer;
  Row: PRColorArray;
  Src: PCardinal;
  V: Cardinal;
begin
  Result := False;
  W := AForm.ClientWidth;
  H := AForm.ClientHeight;
  if (W < 2) or (H < 2) then
    begin
      LogStatus(Format('capture: no client %dx%d', [W, H]));
      Exit;
    end;
  P := AForm.ClientOrigin;
  { A client origin outside the desktop cannot be read back by BitBlt, and that
    failure is silent: the caller only sees False and falls back to the off
    screen page, which is a still without any of the window chrome.  Say the
    origin out loud so a still that lost its sidebar explains itself. }
  ScreenDC := GetDC(0);
  if ScreenDC = 0 then
    begin
      LogStatus('capture: GetDC(0) failed');
      Exit;
    end;
  LogStatus(Format('capture: client %dx%d at %d,%d desktop=%dx%d', [W, H, P.X, P.Y,
    Screen.Width, Screen.Height]));
  try
    MemDC := CreateCompatibleDC(ScreenDC);
    if MemDC = 0 then
      begin
        LogStatus('capture: CreateCompatibleDC failed');
        Exit;
      end;
    try
      FillChar(BI, SizeOf(BI), 0);
      BI.bmiHeader.biSize := SizeOf(TBitmapInfoHeader);
      BI.bmiHeader.biWidth := W;
      { Negative height asks for a top-down DIB so row 0 is the first scanline. }
      BI.bmiHeader.biHeight := -H;
      BI.bmiHeader.biPlanes := 1;
      BI.bmiHeader.biBitCount := 32;
      BI.bmiHeader.biCompression := BI_RGB;
      Bits := nil;
      Bmp := CreateDIBSection(ScreenDC, BI, DIB_RGB_COLORS, Bits, 0, 0);
      if (Bmp = 0) or (Bits = nil) then
        begin
          LogStatus('capture: CreateDIBSection failed');
          Exit;
        end;
      try
        OldObj := SelectObject(MemDC, Bmp);
        try
          { Two sources, in order of fidelity.  The screen read is exact but needs
            a visible, unlocked desktop: when the console is locked (or the
            session is disconnected) BitBlt returns an invalid handle and every
            still silently lost its sidebar.  PrintWindow asks the window to draw
            itself into our DC instead, which keeps working while the desktop is
            not readable.  PW_RENDERFULLCONTENT (0x2) is what makes the composited
            and DirectX/OpenGL backed content come along on Windows 8.1+. }
          if not BitBlt(MemDC, 0, 0, W, H, ScreenDC, P.X, P.Y, SRCCOPY) then
            begin
              LogStatus(Format('capture: BitBlt %dx%d at %d,%d failed err=%d',
                [W, H, P.X, P.Y, GetLastError]));
              if AForm.HandleAllocated and
                 PrintWindow(AForm.Handle, MemDC,
                   PW_CLIENTONLY or PW_RENDERFULLCONTENT) then
                LogStatus('capture: used PrintWindow fallback')
              else
                begin
                  LogStatus(Format('capture: PrintWindow failed err=%d',
                    [GetLastError]));
                  Exit;
                end;
            end;
          Dst.SetSize(W, H, RColor(0, 0, 0));
          for Y := 0 to H - 1 do
            begin
              Src := PCardinal(PByte(Bits) + PtrUInt(Y) * PtrUInt(W) * 4);
              Row := Dst.ScanLine[Y];
              for X := 0 to W - 1 do
                begin
                  { A 32 bit DIB leaves the alpha byte at 0; the raster stores
                    BGRA and the PNG writer would keep that as transparent. }
                  V := Src[X];
                  Row^[X] := TRasterColor(V or $FF000000);
                end;
            end;
          Result := True;
        finally
          SelectObject(MemDC, OldObj);
        end;
      finally
        DeleteObject(Bmp);
      end;
    finally
      DeleteDC(MemDC);
    end;
  finally
    ReleaseDC(0, ScreenDC);
  end;
end;
{$ELSE}
function TDemoHost.CaptureClient(AForm: TForm; Dst: TMRaster): Boolean;
begin
  { No LCL independent screen grab on this platform: the caller falls back to
    the rendered page so the artifact still exists, and the log says so. }
  Result := False;
end;
{$ENDIF}

function TDemoHost.CaptureWindow(const AFileName: string): Boolean;
var
  Shot: TMRaster;
begin
  Result := False;
  if FForm = nil then
      Exit;
  Shot := TMRaster.Create;
  try
    if CaptureClient(FForm, Shot) then
      begin
        Shot.SaveToFile(AFileName);
        Result := FileExists(AFileName) and (FileBytes(AFileName) > 1024);
      end;
  finally
    DisposeObject(Shot);
  end;
  if not Result then
    begin
      { Fallback: the rendered page, so a headless run still leaves a picture
        and the log states which path produced it. }
      if (FScene <> nil) and (FRaster.Width > 1) then
        begin
          Result := SaveRasterPNG(FRaster, AFileName);
          LogStatus('capture: screen grab failed, wrote the rendered page');
        end;
    end;
end;

{ --------------------------- command line -------------------------------- }

procedure TDemoHost.ParseCommandLine;
var
  I, P, ParamIndex: Integer;
  S, Key, Value: string;
  V: Single;
begin
  I := 1;
  while I <= ParamCount do
    begin
      S := ParamStr(I);
      P := Pos('=', S);
      if P > 0 then
        begin
          Key := Copy(S, 1, P - 1);
          Value := Copy(S, P + 1, MaxInt);
        end
      else
        begin
          Key := S;
          Value := '';
          { Take the next token as a value only when it is one.  Any key used
            to swallow whatever followed it, so "--ui-shot --soft" wrote the
            still into a file literally named "--soft" and silently dropped
            the switch - a real trap, since an unknown switch is meant to be
            ignored, not to eat the next one. }
          if (I < ParamCount) and (Key <> '--auto') and
            (Copy(ParamStr(I + 1), 1, 2) <> '--') then
            begin
              Value := ParamStr(I + 1);
              Inc(I);
            end;
        end;

      if SameText(Key, '--auto') then
          FAutoMode := True
      else if SameText(Key, '--frames') then
          FAutoFrames := Max(1, StrToIntDef(Value, 4))
      else if SameText(Key, '--ui-shot') then
        begin
          if Value = '' then
              FUiShot := DemoFile('_screen.png')
          else
              FUiShot := Value;
        end
      else if SameText(Key, '--deck-test') then
          FDeckTest := True
      else if SameText(Key, '--mode-test') then
        begin
          if Value = '' then
              FModeTest := DemoFile('_mode.png')
          else
              FModeTest := Value;
        end
      else if SameText(Key, '--gl-shot') then
        begin
          FShotGLWanted := True;
          if Value = '' then
              FShotGLFile := DemoFile('_glshot.png')
          else
              FShotGLFile := Value;
        end
      else if SameText(Key, '--speed') then
        begin
          if TryStrToFloat(Value, V) then
              FSpeed := EnsureRange(V, 0.2, 2.0);
        end
      else if SameText(Key, '--p0') or SameText(Key, '--p1') or
        SameText(Key, '--p2') then
        begin
          if TryStrToFloat(Value, V) then
            begin
              ParamIndex := Ord(Key[4]) - Ord('0');
              if (FScene <> nil) and (ParamIndex >= 0) and
                (ParamIndex < FScene.LiveParamCount) then
                  FParam[ParamIndex] := EnsureRange(V,
                    FScene.LiveParams[ParamIndex].Min,
                    FScene.LiveParams[ParamIndex].Max);
            end;
        end;
      Inc(I);
    end;

  { Only the file name is logged: the log must not carry the machine's directory
    layout, and the file always sits next to the exe anyway. }
  Trace(Format('host:cli auto=%s frames=%d ui=%s p0=%.3f p1=%.3f p2=%.3f',
    [BoolToStr(FAutoMode, True), FAutoFrames, ExtractFileName(FUiShot),
     FParam[0], FParam[1], FParam[2]]));
end;

function TDemoHost.UsesAutomation: Boolean;
begin
  Result := FAutoMode or (FUiShot <> '') or FDeckTest or (FModeTest <> '');
end;

function TDemoHost.RunAutomation: Boolean;
var
  I: Integer;
  FileName, Target: string;
  Phase: Integer;
  FailCount: Integer;
  Lines: TStringList;
  Deadline: QWord;
begin
  Result := UsesAutomation;
  if not Result then
      Exit;
  if FDeckTest then
    begin
      RunDeckTest;
      SaveDemoData;
      Trace(Format('host:deck-test-done exit=%d', [FExitCode]));
      Exit;
    end;

  { ---------------------------------------------------------------------
    --mode-test: render the page once in the mode the process started in,
    then switch the render path through the same two calls the RENDER button
    makes (DirectLive, then the design box) and render it again.  Both stills
    come out of one process, so a reviewer can compare the two paths on the
    same frame of the same scene, and the switch itself is exercised without
    needing a mouse - which this session cannot drive when the desktop is
    locked.  Files: <base>_a.png and <base>_b.png next to the exe.
    --------------------------------------------------------------------- }
  if FModeTest <> '' then
    begin
      FTime := PHASE_PERIOD;
      FFrameIndex := 1;
      if FForm <> nil then
        begin
          FForm.Show;
          FForm.Invalidate;
          {$IFDEF WINDOWS}
          SetWindowPos(FForm.Handle, HWND_TOPMOST, 0, 0, 0, 0,
            SWP_NOMOVE or SWP_NOSIZE or SWP_NOACTIVATE);
          {$ENDIF}
          Deadline := GetTickCount64 + UI_SHOT_WAIT_MS;
          while (FPaintedFrames < UI_SHOT_FRAMES) and (GetTickCount64 < Deadline) do
            begin
              if FView <> nil then
                  FView.InvalidateGL;
              Application.ProcessMessages;
              Sleep(5);
            end;
          for I := 1 to 20 do
            begin
              Application.ProcessMessages;
              Sleep(5);
            end;
          FileName := ChangeFileExt(FModeTest, '_a.png');
          if CaptureWindow(FileName) then
              LogStatus(Format('modetest:a=%s bytes=%d path=%s',
                [ExtractFileName(FileName), FileBytes(FileName),
                 BoolToStr(DirectLive, 'GL', 'SOFTWARE')]));
          { The switch, in the order the frame does it: decide the path, then set
            the coordinate space the new path works in.  A design box left set
            while the raster path runs would scale an already fitted page twice. }
          DirectLive := not DirectLive;
          if FView <> nil then
            begin
              if DirectLive and FDesignFixed then
                  FView.SetDesignSize(DEMO_WIDTH, DEMO_HEIGHT)
              else
                  FView.SetDesignSize(0, 0);
              FPaintedFrames := 0;
              FView.InvalidateGL;
            end;
          Deadline := GetTickCount64 + UI_SHOT_WAIT_MS;
          while (FPaintedFrames < UI_SHOT_FRAMES) and (GetTickCount64 < Deadline) do
            begin
              if FView <> nil then
                  FView.InvalidateGL;
              Application.ProcessMessages;
              Sleep(5);
            end;
          for I := 1 to 20 do
            begin
              Application.ProcessMessages;
              Sleep(5);
            end;
          FileName := ChangeFileExt(FModeTest, '_b.png');
          if CaptureWindow(FileName) then
              LogStatus(Format('modetest:b=%s bytes=%d path=%s',
                [ExtractFileName(FileName), FileBytes(FileName),
                 BoolToStr(DirectLive, 'GL', 'SOFTWARE')]));
          {$IFDEF WINDOWS}
          SetWindowPos(FForm.Handle, HWND_NOTOPMOST, 0, 0, 0, 0,
            SWP_NOMOVE or SWP_NOSIZE or SWP_NOACTIVATE);
          {$ENDIF}
        end;
      LogStatus(Format('exit frames=2 code=%d', [FExitCode]));
      Exit;
    end;

  FailCount := 0;


  if FUiShot <> '' then
    begin
      { The still must show the page a human sees, deck included, so the window
        is realised first and the capture is the real client area. }
      FTime := PHASE_PERIOD;
      FFrameIndex := 1;
      if FForm <> nil then
        begin
          FForm.Show;
          FForm.Invalidate;
          { An unattended run has no focus, so any other window that happens to
            cover this one lands in the still: the first audited pass of this
            fix produced 18 PNGs of somebody else's desktop, all ~181 KB and all
            identical.  Raising the window to topmost for the duration of the
            grab costs nothing and makes the screen read well defined; it is
            put back afterwards so the demo leaves no window order behind. }
          {$IFDEF WINDOWS}
          SetWindowPos(FForm.Handle, HWND_TOPMOST, 0, 0, 0, 0,
            SWP_NOMOVE or SWP_NOSIZE or SWP_NOACTIVATE);
          {$ENDIF}
          { Wait for real paint, not for a fixed delay.  This used to be two
            fixed sleep loops of 300 ms and 200 ms, which is shorter than the
            first frame costs here (perf: paints=1 paint=992.72), so the still
            could show a client area that was still being drawn - that is what
            D36 really was: the right hand strip of the GL page came out black
            because the window had not finished its first swap yet.  Now the loop
            runs until the view has produced UI_SHOT_FRAMES frames, with a wall
            clock guard so a stuck demo still produces a still and a log line. }
          FPaintedFrames := 0;
          Deadline := GetTickCount64 + UI_SHOT_WAIT_MS;
          while (FPaintedFrames < UI_SHOT_FRAMES) and (GetTickCount64 < Deadline) do
            begin
              { The invalidation has to be inside the loop: ProcessMessages alone
                delivers WM_PAINT only when something asked for one, so the first
                version of this loop spun for its full eight seconds and gave up
                with painted=1 - and that single frame was the half sized one the
                window had painted before its resize. }
              if FView <> nil then
                  FView.InvalidateGL;
              Application.ProcessMessages;
              Sleep(5);
            end;
          { One more paint so the still describes the current scene clock, then a
            short settle, which is enough now that a frame is really complete. }
          if FView <> nil then
              FView.InvalidateGL;
          for I := 1 to 40 do
            begin
              Application.ProcessMessages;
              Sleep(5);
            end;
          Target := FUiShot;
          { One line that makes a bad still self-explanatory: the still is a
            screen grab of this client area, so the sizes must agree. }
          if (FForm <> nil) and (FView <> nil) then
              LogStatus(Format('ui_shot_layout form=%dx%d view=%dx%d ' +
                'surface=%dx%d design=%dx%d letterbox=%d,%d %dx%d painted=%d',
                [FForm.ClientWidth, FForm.ClientHeight, FView.Width,
                 FView.Height, FView.GLInterface.SurfaceWidth,
                 FView.GLInterface.SurfaceHeight, FView.GLInterface.DesignWidth,
                 FView.GLInterface.DesignHeight, FView.GLInterface.ViewX,
                 FView.GLInterface.ViewY, FView.GLInterface.ViewW,
                 FView.GLInterface.ViewH, FPaintedFrames]));
          if CaptureWindow(Target) then
            begin
              {$IFDEF WINDOWS}
              SetWindowPos(FForm.Handle, HWND_NOTOPMOST, 0, 0, 0, 0,
                SWP_NOMOVE or SWP_NOSIZE or SWP_NOACTIVATE);
              {$ENDIF}
              LogStatus(Format('ui_shot=%s bytes=%d',
                [ExtractFileName(Target), FileBytes(Target)]));
              SaveDemoData;
              LogReport;
              LogStatus(Format('exit frames=1 code=%d', [FExitCode]));
              Exit;
            end;
        end;
      LogStatus('ui_shot_window_failed, falling back to an offscreen render');
      RenderSceneToRaster(DEMO_WIDTH, DEMO_HEIGHT);
      if SaveRasterPNG(FRaster, FUiShot) then
          LogStatus('ui_shot=' + ExtractFileName(FUiShot))
      else
        begin
          FExitCode := 1;
          LogStatus('ui_shot_missing=' + ExtractFileName(FUiShot));
        end;
      SaveDemoData;
      LogReport;
      LogStatus(Format('exit frames=1 code=%d', [FExitCode]));
      Exit;
    end;

  { Identity first, so a log can be attributed even when the run dies early. }
  if FScene <> nil then
    begin
      LogStatus('scene=' + FScene.Meta.FileBase);
      LogStatus('title=' + FScene.Meta.Title);
    end;
  LogStatus(Format('param0=%.3f param1=%.3f param2=%.3f',
    [FParam[0], FParam[1], FParam[2]]));

  try
    for I := 0 to FAutoFrames - 1 do
      begin
        FFrameIndex := I + 1;
        { Fixed capture times: frame N is the same phase in every run. }
        FTime := PHASE_PERIOD * (I + 1);
        RenderSceneToRaster(DEMO_WIDTH, DEMO_HEIGHT);
        FileName := DemoFile(Format('_frame_%.2d.png', [I]));
        if SaveRasterPNG(FRaster, FileName) then
          begin
            Phase := Trunc(FTime / PHASE_PERIOD);
            if (FScene <> nil) and (FScene.PhaseCount > 0) then
                Phase := Phase mod FScene.PhaseCount;
            LogStatus(Format('frame=%.2d phase=%d file=%s bytes=%d',
              [I, Phase, ExtractFileName(FileName), FileBytes(FileName)]));
          end
        else
          begin
            FExitCode := 1;
            Inc(FailCount);
            LogStatus(Format('frame_%.2d missing after save: %s',
              [I, ExtractFileName(FileName)]));
          end;
      end;
  except
    on E: Exception do
      begin
        FExitCode := 1;
        LogStatus('exception=' + E.ClassName + ': ' + E.Message);
      end;
  end;

  { The scene states what it measured; this is what makes a run verifiable
    instead of merely pretty. }
  LogReport;
  if HasArg('--metrics') then
      DumpTextMetrics;
  LogStatus(Format('auto_complete frames=%d exit=%d', [FAutoFrames, FExitCode]));
  SaveDemoData;
  Trace(Format('host:auto-done exit=%d', [FExitCode]));
end;

procedure TDemoHost.WriteExitArtifacts;
begin
  if FExitFilesDone then
      Exit;
  FExitFilesDone := True;
  try
    SaveDemoData;
  except
    on E: Exception do
        Trace('data:save-failed ' + E.ClassName + ': ' + E.Message);
  end;
  { The whole window, captured while it still has pixels. }
  if (FForm <> nil) and FForm.Visible and (FForm.ClientWidth > 2) and
    (FForm.ClientHeight > 2) then
      CaptureWindow(DemoFile('_screen.png'));
end;

{ ------------------------------- frame ------------------------------------ }

procedure TDemoFrame.FormCreate(Sender: TObject);
begin
  { A run that dies must still leave a log, so tracing starts before anything
    else in the window can fail. }
  TraceStart;
  Trace('frame:create');
  Position := poScreenCenter;
  { OnRender is public, not published, on the presenter, so it is bound here
    instead of in the .lfm. }
  if GLView <> nil then
    begin
      GLView.OnRender := GLViewRender;
      GLView.ClearColor := DEColor(0, 0, 0, 1);
      GLView.AutoClear := True;
    end;
  Application.OnException := AppException;
  if Timer1 <> nil then
      Timer1.Enabled := False;
  ApplyChrome;
end;

procedure TDemoFrame.ApplyChrome;
begin
  { Text that is identical for every demo.  It lives here, not in the .lfm, so
    the .lfm stays a pure layout description that one demo cannot silently
    diverge from.  Every access is guarded: a streamed form that lost a control
    must degrade to "that caption stays empty", never to an access violation
    behind a modal dialog an unattended run can never dismiss. }
  if lblParams <> nil then
      lblParams.Caption := 'SCENE PARAMETERS';
  if lblSpeed <> nil then
      lblSpeed.Caption := 'TIME SCALE';
  if lblAnimate <> nil then
      lblAnimate.Caption := 'LIVE ANIMATION';
  if chkAnimate <> nil then
      chkAnimate.Caption := '';
  if btnReset <> nil then
      btnReset.Caption := 'RESET';
  if btnSnapshot <> nil then
      btnSnapshot.Caption := 'SNAPSHOT';
  if btnExit <> nil then
      btnExit.Caption := 'EXIT';
  if lblStatus <> nil then
      lblStatus.Caption := 'idle';
end;

{ Reflects the current live path in the top-left button and, on a switch, in the
  GL backend's coordinate space.

  This is the only place that knows the two paths do not share a space: the
  direct path draws the scene in the authored 1600x900 box and lets the viewport
  apply the scale, while the raster path hands the engine a bitmap that is
  already in client pixels - leaving the design box on there would scale the
  same page twice and also letterbox a picture that is already fitted. }
procedure TDemoFrame.ApplyRenderMode;
var
  Direct: Boolean;
begin
  if FHost = nil then
      Exit;
  Direct := FHost.DirectLive;
  if btnRenderMode <> nil then
    begin
      { The switch is on every demo now, design fixed or flow, because both paths
        exist for every scene: the same Scene.Render runs against the software
        engine backed by FRaster and against the GL engine, only the backend
        differs.  It used to be hidden unless the .lpr asked for the GL side,
        which silently left 103 demos with a single presentation. }
      btnRenderMode.Visible := True;
      if Direct then
          btnRenderMode.Caption := 'RENDER: GL'
      else
          btnRenderMode.Caption := 'RENDER: SOFTWARE';
    end;
end;

procedure TDemoFrame.PathAutoFallback(Sender: TObject);
begin
  { The host already flipped DirectLive; nothing else mirrored that state except
    this label, which is why it is the one thing rebuilt here.  The design box
    is cleared by the raster branch itself, so no SyncRenderSpace is needed. }
  ApplyRenderMode;
  Trace('frame:path-auto-software');
end;

{ Switches the GL backend's coordinate space to the one the new path works in.

  Called only when the path really changes, never at startup: the direct path
  announces its design box on every frame itself, and a design box left set
  while the raster path runs would be applied on top of the picture that path
  already fitted, i.e. the page would be scaled twice. }
procedure TDemoFrame.SyncRenderSpace;
begin
  if (GLView = nil) or (FHost = nil) then
      Exit;
  if FHost.DirectLive and FDesignFixed then
      GLView.SetDesignSize(DEMO_WIDTH, DEMO_HEIGHT)
  else
      GLView.SetDesignSize(0, 0);
  GLView.InvalidateGL;
end;

procedure TDemoFrame.BtnRenderModeClick(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.DirectLive := not FHost.DirectLive;
  ApplyRenderMode;
  SyncRenderSpace;
  if FHost.DirectLive then
      FHost.LogStatus('render path: GL direct')
  else
      FHost.LogStatus('render path: software raster + upload');
  Trace('frame:render-mode ' + IntToStr(Ord(FHost.DirectLive)));
end;

procedure TDemoFrame.BuildDeck(out ADeck: TDemoDeck);
begin
  FillChar(ADeck, SizeOf(ADeck), 0);
  ADeck.ParamBar[0] := trkParam0;
  ADeck.ParamBar[1] := trkParam1;
  ADeck.ParamBar[2] := trkParam2;
  ADeck.ParamValue[0] := valParam0;
  ADeck.ParamValue[1] := valParam1;
  ADeck.ParamValue[2] := valParam2;
  ADeck.ParamName[0] := lblParam0;
  ADeck.ParamName[1] := lblParam1;
  ADeck.ParamName[2] := lblParam2;
  ADeck.SpeedBar := trkSpeed;
  ADeck.SpeedValue := valSpeed;
  ADeck.AnimateCheck := chkAnimate;
  ADeck.StatusLabel := lblStatus;
  ADeck.ResetButton := btnReset;
  ADeck.SnapshotButton := btnSnapshot;
  ADeck.ExitButton := btnExit;
end;

procedure TDemoFrame.AttachScene(AScene: TDemoScene);
var
  Deck: TDemoDeck;
begin
  FScene := AScene;
  if FHost <> nil then
      FreeAndNil(FHost);
  FHost := TDemoHost.Create(Self, GLView, AScene);
  FHost.DesignFixed := FDesignFixed;
  { --soft starts on the software raster path instead of GL direct.  The
    btnRenderMode switch is interactive and therefore unreachable from an
    unattended run, so without this there is no way to capture or time the
    raster path from a script.  It only decides the starting side; the button
    still toggles both ways. }
  if HasArg('--soft') then
      FDirectLive := False;
  FHost.DirectLive := FDirectLive;
  { The default above may still be overruled by the driver itself: on a host
    whose GL is a CPU emulation the first paint switches to the raster side and
    calls back here so the button says what is really on screen. }
  FHost.OnPathAutoFallback := PathAutoFallback;
  ApplyRenderMode;
  BuildDeck(Deck);
  FHost.AttachDeck(Deck);
  if AScene <> nil then
    begin
      Caption := 'Z.DrawEngine / ' + AScene.Meta.Title;
      if lblTitle <> nil then
          lblTitle.Caption := AScene.Meta.Title;
      if lblSub <> nil then
          lblSub.Caption := AScene.Meta.Subtitle;
      if lblScene <> nil then
          lblScene.Caption := 'SCENE ' + AScene.Meta.FileBase;
      if lblNote <> nil then
          lblNote.Caption :=
            AScene.Meta.Description + sLineBreak + sLineBreak +
            'Drag a slider to change the page live; RESET restores the defaults, ' +
            'SNAPSHOT writes ' + ExeBase + '_shot_NN.png next to this exe.';
    end;
end;

procedure TDemoFrame.Execute;
var
  I: Integer;
begin
  if FHost = nil then
      Exit;
  FHost.ParseCommandLine;
  if FHost.UsesAutomation then
    begin
      Trace('frame:automation-enter');
      FHost.RunAutomation;
      Trace(Format('frame:automation-leave code=%d', [FHost.ExitCode]));
      Halt(FHost.ExitCode);
    end;
  { Interactive: the timer drives the animation clock, the GL surface repaints
    itself from OnRender. }
  Show;
  Timer1.Enabled := True;
  for I := 1 to 3 do
      Application.ProcessMessages;
  Application.Run;
  Halt(FHost.ExitCode);
end;

procedure TDemoFrame.FormShow(Sender: TObject);
begin
  { Present the design box 1:1 when the desktop has room for it.

    A design-fixed scene draws in 1600 x 900 units and the backend then fits
    that box into whatever surface the GL control owns.  With the shipped
    window the surface is 1240 x 900, so the box lands at 77.5% and every
    glyph and every one-pixel line is resampled - that is the softness the GL
    path was blamed for, and it is pure loss: 1600 x 900 is still rasterised,
    only to be shrunk afterwards.  Widening the client by the width the side
    panel occupies makes the surface exactly the design box: the same amount of
    drawing, 29% more visible pixels, no resampling.

    The .lfm keeps the portable 1600 x 900 default, so on a smaller desktop
    nothing changes and the letterbox still fits the box. }
  if (FDesignFixed) and (GLView <> nil) then
    FitDesignOneToOne;
  if GLView <> nil then
      GLView.InvalidateGL;
end;

{ Grows the client so the GL surface is exactly DEMO_WIDTH x DEMO_HEIGHT when the
  work area can hold it; otherwise grows it as far as the design aspect allows, so
  the page area still has the authored 16:9 shape and the backend has no letterbox
  to fill.

  Why the second branch exists: a 1920 px desktop cannot hold 1600 + 360 px of
  window, so the first version of this routine simply gave up and kept the .lfm
  size.  The page area then was 1240 x 900, the design box 1600 x 900, and the
  backend fitted one into the other - 0.775 scale with 101 px of black above and
  below, a quarter of the surface wasted and every glyph resampled.  Skinny
  letterbox bands in all early stills of the design fixed scenes were that.
  Growing to 1536 x 864 instead keeps the whole surface useful at 0.96 scale. }
procedure TDemoFrame.FitDesignOneToOne;
var
  ExtraX, ExtraY, MaxW, MaxH, PageW: Integer;

  procedure Centre;
  begin
    { Position=poScreenCenter was resolved against the .lfm size, so resizing
      afterwards pushed the right hand part of the window - the whole side panel -
      off the desktop, which is exactly what the first --ui-shot of this change
      caught: the panel was drawn 200 px wide and the rest of the still was black
      because that region was not on screen for the grab. }
    Left := Screen.WorkAreaLeft + (Screen.WorkAreaWidth - Width) div 2;
    if Left < Screen.WorkAreaLeft then
        Left := Screen.WorkAreaLeft;
    Top := Screen.WorkAreaTop + (Screen.WorkAreaHeight - Height) div 2;
    if Top < Screen.WorkAreaTop then
        Top := Screen.WorkAreaTop;
  end;

begin
  if GLView.Width >= DEMO_WIDTH then
      Exit;
  ExtraX := ClientWidth - GLView.Width;
  ExtraY := ClientHeight - GLView.Height;
  if (ExtraX < 1) or (ExtraY < 0) then
      Exit;
  { 24 px sideways and 80 px downwards keep the frame and the taskbar clear. }
  MaxW := Screen.WorkAreaWidth - 24;
  MaxH := Screen.WorkAreaHeight - 80;
  if (DEMO_WIDTH + ExtraX <= MaxW) and (DEMO_HEIGHT + ExtraY <= MaxH) then
    begin
      ClientWidth := DEMO_WIDTH + ExtraX;
      ClientHeight := DEMO_HEIGHT + ExtraY;
      Centre;
      Exit;
    end;
  { Largest page that keeps the design aspect and still fits: the width limit is
    the horizontal room left by the panel, the height limit is the vertical room
    scaled back into page units. }
  PageW := MaxW - ExtraX;
  if (MaxH - ExtraY) * DEMO_WIDTH div DEMO_HEIGHT < PageW then
      PageW := (MaxH - ExtraY) * DEMO_WIDTH div DEMO_HEIGHT;
  if PageW > DEMO_WIDTH then
      PageW := DEMO_WIDTH;
  { Below this the deck costs more room than the page it describes. }
  if PageW < 640 then
      Exit;
  ClientWidth := PageW + ExtraX;
  ClientHeight := PageW * DEMO_HEIGHT div DEMO_WIDTH + ExtraY;
  Centre;
end;

procedure TDemoFrame.FormDestroy(Sender: TObject);
begin
  if Timer1 <> nil then
      Timer1.Enabled := False;
  if FHost <> nil then
    begin
      FHost.WriteExitArtifacts;
      FreeAndNil(FHost);
    end;
  Trace('frame:destroy');
  TraceFinish;
end;

procedure TDemoFrame.FormResize(Sender: TObject);
begin
  if GLView <> nil then
      GLView.InvalidateGL;
end;

procedure TDemoFrame.GLViewRender(Sender: TObject);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure TDemoFrame.Timer1Timer(Sender: TObject);
begin
  if FHost <> nil then
    begin
      FHost.Advance;
      GLView.InvalidateGL;
    end;
end;

procedure TDemoFrame.BtnResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure TDemoFrame.BtnSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure TDemoFrame.BtnExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

procedure TDemoFrame.TrkChange(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  if Sender = trkSpeed then
      FHost.DeckSpeedChange(Sender)
  else
      FHost.DeckBarChange(Sender);
end;

procedure TDemoFrame.ChkAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

{ An escaped exception is fatal for an unattended run: record it where the
  harness looks and leave, instead of showing a modal dialog nobody can close. }
procedure TDemoFrame.AppException(Sender: TObject; E: Exception);
begin
  Trace('exception: ' + E.ClassName + ': ' + E.Message);
  if FHost <> nil then
      FHost.WriteExitArtifacts;
  Halt(3);
end;

initialization
  RegisterGLCore;

end.
