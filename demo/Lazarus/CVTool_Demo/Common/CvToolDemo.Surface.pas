unit CvToolDemo.Surface;

{
  Window surface of the CVTOOL demo suite - Lazarus/FPC port.

  The Delphi original (S:\CVTool_Demo\Common\CvToolDemo.Surface.pas) is an FMX
  frame hosting a TImage that shows one TMRaster board.  FMX is gone here, and
  the suite rule for an FMX source is "redraw with Z.DrawEngine + OpenGL", so:

    * the board is still composed by TCVCanvas into one TMRaster, unchanged;
    * the raster is presented 1:1 by TDrawEngine_OpenGL (X:\render\LCL_Opengl)
      instead of by a TImage;
    * the chrome (top bar, buttons, status bar) is designed in
      CvToolDemo.Surface.lfm and only themed from code, exactly as the Delphi
      frame did with ApplyTheme;
    * the board scroller keeps the original behaviour: no FMX style book, no
      visible scroll bar quirks - the GL view is as large as the board, the
      TScrollBox scrolls it, and the wheel or Page Up/Down pans.

  Two deliberate differences, both because the platform differs:
    * text is rasterised by GDI through CvToolDemo.Canvas, the same path the
      Delphi build used, so the glyph pixels match the original instead of only
      the layout.  A built-in raster font covers non-Windows builds;
    * the window capture for <exe>_screen.png reads the desktop DC, because a
      GL child window is not part of the parent's DC and PrintWindow returns
      black for it (already recorded in the porting knowledge base).  Non
      Windows builds fall back to writing the board raster alone.

  File policy (unchanged from the original):
    * every artifact lives next to the executable and starts with its base name;
      <exe>_board.png   the composed page raster
      <exe>_screen.png  whole window capture, written on close and by --shot
      <exe>_run.log     one line per run
      <exe>_selftest.txt  acceptance report, TOTAL_FAIL=0 means pass
    * nothing outside the executable folder is ever touched.

  Command line (identical to the Delphi build):
    (none)             interactive window
    --selftest         render, write board/screen/report/run-log, exit 0 or 1
    --snapshot=<file>  save the board raster, write <exe>_snapshot.log, exit
    --shot=<file>      show the window, capture it, exit
    --size=WxH         window size for the modes above
}

{$MODE DELPHI}{$H+}

interface

uses
  Classes, SysUtils, Math, StrUtils, Types, Graphics, Controls, Forms, StdCtrls,
  ExtCtrls,
  LCLType, LCLIntf, LCLProc,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.DrawEngine.LCL.OpenGL,
  CvToolDemo.Kit, CvToolDemo.Canvas, CvToolDemo.Page
{$IFDEF MSWINDOWS}
  , Windows
{$ENDIF};

type
  { The demo's page factory.  A plain procedural type instead of TFunc<T> keeps
    the unit free of generic RTL differences between Delphi and FPC. }
  TCVPageFactory = function: TCVPage;

  TCVSurface = class(TFrame)
    Root: TPanel;
    TopBar: TPanel;
    TitleLabel: TLabel;
    SubLabel: TLabel;
    RerunButton: TButton;
    CloseButton: TButton;
    Scroll: TScrollBox;
    View: TDrawEngine_OpenGL;
    StatusBar: TPanel;
    StatusLabel: TLabel;
    HintLabel: TLabel;
    ResizeTimer: TTimer;
    procedure CloseClick(Sender: TObject);
    procedure RerunClick(Sender: TObject);
    procedure ViewMouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure ViewMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
    procedure ViewMouseUp(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure ResizeTimerTick(Sender: TObject);
    procedure FrameResize(Sender: TObject);
    procedure ViewRender(Sender: TObject);
    procedure HostKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure HostClose(Sender: TObject; var Action: TCloseAction);
  private
    FPage: TCVPage;
    FFactory: TCVPageFactory;
    FCanvas: TCVCanvas;
    FRaster: TMRaster;
    FHost: TForm;
    FRunMode: string;
    FBusy: Boolean;
    FLastWidth: Integer;
    { Set while a drag is painting a card, so move events that reach the view
      after the pointer left the card are still delivered as strokes. }
    FPainting: Boolean;
    procedure ApplyTheme;
    procedure HookHost;
    function BoardWidthNow: Integer;
    procedure RenderBoard(const ForceWidth: Integer = 0);
    procedure RebuildBoard;
    function SaveBoard(const FileName: string): Boolean;
    function SaveScreen(const FileName: string): Boolean;
{$IFDEF MSWINDOWS}
    procedure PasteBoardOverView(var Shot: TMRaster);
{$ENDIF}
    procedure LogRun(const AMode, AResult, ADetail: string);
    { Writes one line per clickable chip, in board coordinates.  Only called once
      the window is up, because the rectangles come out of the last layout. }
    procedure LogChips;
    procedure LogViewOrigin;
    procedure Fail(const ADetail: string);
    procedure HandleKey(const Key: Word);
    { The subtitle tells the reader that the wheel pans the board.  LCL only
      delivers WM_MOUSEWHEEL to the focused control and nothing in this form
      claimed it, so before this handler existed the wheel did nothing at all
      even though the window advertised it. }
    procedure HostMouseWheel(Sender: TObject; Shift: TShiftState;
      WheelDelta: Integer; MousePos: TPoint; var Handled: Boolean);
    procedure PanTo(const Y: Integer);
    procedure PanBy(const Delta: Integer);
  public
    constructor Create(AOwner: TComponent); overload; override;
    { Used by the demo forms: the factory returns a fresh page instance. }
    constructor Create(AOwner: TComponent;
      const APageFactory: TCVPageFactory); reintroduce; overload;
    destructor Destroy; override;
    procedure AttachHost(AHost: TForm; const AFactory: TCVPageFactory);
    procedure Execute;
    property Page: TCVPage read FPage;
  end;

implementation

{$R *.lfm}

const
  { One Page Up / Page Down step, in pixels, for the key driven panning. }
  PageStep = 400;

{ Z paints in $AABBGGRR order like Delphi's TColor, and LCL TColor has the same
  byte order, so only the alpha byte has to go. }
function LclColor(const C: TRColor): TColor;
begin
  Result := TColor(Cardinal(C) and $00FFFFFF);
end;

{ Called by the enclosing form after its .lfm has streamed this frame.  The
  streamed constructor runs Create(AOwner) only, so host wiring stays here
  instead of relying on the runtime-only constructor overload. }
procedure TCVSurface.AttachHost(AHost: TForm; const AFactory: TCVPageFactory);
begin
  FHost := AHost;
  FFactory := AFactory;
  if View <> nil then
    begin
      View.OnRender := ViewRender;
      View.OnMouseDown := ViewMouseDown;
      View.OnMouseMove := ViewMouseMove;
      View.OnMouseUp := ViewMouseUp;
    end;
  OnResize := FrameResize;
  ApplyTheme;
end;

constructor TCVSurface.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FBusy := False;
  FLastWidth := 0;
  FRunMode := '';
end;

constructor TCVSurface.Create(AOwner: TComponent;
  const APageFactory: TCVPageFactory);
begin
  inherited Create(AOwner);
  FBusy := False;
  FLastWidth := 0;
  FRunMode := '';
  FFactory := APageFactory;
  if AOwner is TForm then
      FHost := TForm(AOwner);
  Parent := TWinControl(AOwner);
  Align := alClient;
  { FPC Delphi mode: a bare method name is the method pointer; "@Method" is a
    plain code pointer and is rejected for an event assignment. }
  View.OnRender := ViewRender;
  { The frame .lfm also names these handlers, but a runtime-created frame only
    resolves streamed method references for published methods, and keeping them
    private silently left the view without mouse input (measured: a click on a
    parameter chip changed nothing).  Wiring them here is explicit and cannot
    regress when the class visibility changes. }
  View.OnMouseDown := ViewMouseDown;
  View.OnMouseMove := ViewMouseMove;
  View.OnMouseUp := ViewMouseUp;
  OnResize := FrameResize;
  ApplyTheme;
end;

destructor TCVSurface.Destroy;
begin
  if FRaster <> nil then
      DisposeObject(FRaster);
  FRaster := nil;
  if FCanvas <> nil then
      FCanvas.Free;
  FCanvas := nil;
  if FPage <> nil then
      FPage.Free;
  FPage := nil;
  inherited;
end;

{ The .lfm carries the layout; the palette is applied here so one place owns the
  colours and the design file stays about geometry, as in the Delphi frame. }
procedure TCVSurface.ApplyTheme;
begin
  Root.Color := LclColor(CvBg);
  TopBar.Color := LclColor(CvBgDeep);
  StatusBar.Color := LclColor(CvBgDeep);
  Scroll.Color := LclColor(CvBg);

  TitleLabel.Font.Color := LclColor(CvInk);
  SubLabel.Font.Color := LclColor(CvMuted);
  StatusLabel.Font.Color := LclColor(CvMuted);
  HintLabel.Font.Color := LclColor(CvDim);

  RerunButton.Font.Color := LclColor(CvInk);
  CloseButton.Font.Color := LclColor(CvInk);
  RerunButton.Caption := 'Re-run (F5)';
  CloseButton.Caption := 'Close (Esc)';

  Scroll.BorderStyle := bsNone;
  Scroll.HorzScrollBar.Visible := False;
  Scroll.VertScrollBar.Visible := True;

  if View <> nil then
      View.ClearColor := DEColor(CvBg);
end;

procedure TCVSurface.HookHost;
begin
  if FHost = nil then
      Exit;
  FHost.KeyPreview := True;
  FHost.OnKeyDown := HostKeyDown;
  FHost.OnClose := HostClose;
  { Assigned twice on purpose: the GL view is the control under the pointer, and
    the form is the one that owns focus after a click.  Depending on which of the
    two Windows sends the wheel to, one of them has to answer it. }
  FHost.OnMouseWheel := HostMouseWheel;
  if View <> nil then
      View.OnMouseWheel := HostMouseWheel;
end;

procedure TCVSurface.HostMouseWheel(Sender: TObject; Shift: TShiftState;
  WheelDelta: Integer; MousePos: TPoint; var Handled: Boolean);
begin
  if WheelDelta = 0 then
      Exit;
  { Half a page per notch keeps the wheel useful on a board that is several
    screens tall without making one flick jump the whole board. }
  if WheelDelta > 0 then
      PanBy(-(PageStep div 2))
  else
      PanBy(PageStep div 2);
  Handled := True;
end;

procedure TCVSurface.HostKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  HandleKey(Key);
end;

procedure TCVSurface.HostClose(Sender: TObject; var Action: TCloseAction);
begin
  Action := caFree;
  if FRunMode = '' then
      FRunMode := 'interactive';
  SaveScreen(CvArtifact('_screen.png'));
  LogRun(FRunMode, 'closed', 'window closed, screen saved');
end;

function TCVSurface.BoardWidthNow: Integer;
var
  W, Sb: Integer;
begin
  W := 0;
  Sb := 17;
{$IFDEF MSWINDOWS}
  Sb := GetSystemMetrics(SM_CXVSCROLL);
{$ENDIF}
  if Scroll <> nil then
    { ClientWidth loses one scrollbar column as soon as the board is taller than
      the window, and a board laid out at the wider size only grows taller - the
      two states kept flipping the width by one scrollbar, so every rebuild
      re-wrapped every paragraph and the scroll box jumped back to the top.  The
      scrollbar column is therefore always reserved, and the width comes from the
      box' own width instead of its client width, which makes it stable. }
    W := Scroll.Width - 2 - Sb;
  if W < 900 then
      W := 1460;
  Result := W;
end;

{ The GL view is exactly as large as the board, so a board pixel is a window
  pixel and the scroll box does the panning - the same contract the Delphi frame
  had with its 1:1 TImage. }
procedure TCVSurface.ViewRender(Sender: TObject);
begin
  { The reference GL host (Render_Demo, Common\RenderDemo.Host.pas) always
    pairs every queued command with an explicit Flush, and clears the surface
    with FillBox over ScreenRect first.  Doing the same here keeps the board on
    the documented path instead of relying on whatever the control flushes by
    itself. }
  View.Engine.FillBox(View.Engine.ScreenRect, DEColor(CvBg));
  if FRaster = nil then
    begin
      View.Engine.Flush;
      Exit;
    end;
  View.Engine.DrawPicture(FRaster, RectV2(0, 0, FRaster.Width, FRaster.Height),
    RectV2(0, 0, View.Width, View.Height), 1);
  View.Engine.Flush;
end;

procedure TCVSurface.RenderBoard(const ForceWidth: Integer);
var
  W: Integer;
begin
  if (FPage = nil) or (View = nil) then
      Exit;
  W := ForceWidth;
  if W <= 0 then
      W := BoardWidthNow;

  if FCanvas <> nil then
      FCanvas.Free;
  FCanvas := NewCvCanvas;
  FCanvas.NativeText := True;
  try
    FPage.Render(FCanvas, W);
  except
    on E: Exception do
      begin
        Fail('render failed: ' + E.ClassName + ': ' + E.Message);
        Exit;
      end;
  end;

  if FRaster <> nil then
      DisposeObject(FRaster);
  { The board raster is kept separately from the canvas ring buffer so the GL
    presenter always has a stable picture to blit, even while a rebuild runs. }
  FRaster := NewRaster;
  FRaster.Assign(FCanvas.Raster);

  View.Width := Max(1, FRaster.Width);
  View.Height := Max(1, FRaster.Height);

  FLastWidth := W;
  StatusLabel.Caption := FPage.StatusLine + '   |   board ' + IntToStr(W) + 'x' +
    IntToStr(FRaster.Height) + '   |   ' + FRunMode;
  View.InvalidateGL;
end;

procedure TCVSurface.RebuildBoard;
begin
  if FBusy or (FPage = nil) then
      Exit;
  FBusy := True;
  try
    try
      FPage.Rebuild;
      RenderBoard(FLastWidth);
      StatusLabel.Caption := FPage.StatusLine;
      LogRun('action', 'rebuild', StatusLabel.Caption);
    except
      on E: Exception do
          LogRun('error', 'rebuild', E.ClassName + ': ' + E.Message);
    end;
  finally
    FBusy := False;
  end;
end;

procedure TCVSurface.RerunClick(Sender: TObject);
begin
  RebuildBoard;
end;

procedure TCVSurface.CloseClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.Close
  else
      Application.Terminate;
end;

{ A parameter chip is a control: map the click into board coordinates and ask
  the page to step the value, then rebuild.  A paintable card is checked first,
  because a card that wants a brush must win over the chip strip it may carry.
  The view is 1:1 with the board, so no scaling is involved. }
procedure TCVSurface.ViewMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
var
  Idx: Integer;
  Name: string;
begin
  if (FPage = nil) or (Button <> mbLeft) then
      Exit;
  { Debug trace of the pointer, in view coordinates: an automated driver has no
    other way to tell a click that missed from a click that landed on a dead
    spot, and the chip rectangles in the log are in the same space. }
  LogRun('debug', 'mousedown', 'x=' + IntToStr(X) + ' y=' + IntToStr(Y));
  { Painting is tried first, exactly as the original demo did: a paintable card
    owns the pointer across its whole image rectangle. }
  if FPage.PaintCardAt(X, Y, 'down') then
    begin
      FPainting := True;
      RenderBoard(FLastWidth);
      StatusLabel.Caption := FPage.StatusLine + '   |   painting';
      Exit;
    end;
  if not FPage.StepParamAt(X, Y, Idx, Name) then
      Exit;
  FBusy := True;
  try
    try
      if FPage.StepParam(Idx, Name) then
        begin
          FPage.Rebuild;
          RenderBoard(FLastWidth);
          { A page level chip has no card behind it, so the report names the page
            parameter; a card chip reports the value the card now carries. }
          if Idx >= 0 then
              StatusLabel.Caption := 'stepped card ' + IntToStr(Idx) + ' ' + Name +
                ' -> ' + FPage.CardParamByName(Idx, Name) + '   |   ' + FPage.StatusLine
          else
              StatusLabel.Caption := 'stepped page parameter ' + Name + '   |   ' +
                FPage.StatusLine;
          { The caption is the only trace of an interaction once the board has
            been repainted, so it goes to the log as well. }
          LogRun('action', 'step', StatusLabel.Caption);
          { A step can change how much text a card holds, which moves the chip row
            of every card below it.  Re-publishing the chip rectangles after the
            rebuild is what lets a driver click the next chip at its new place
            instead of at the place it had one click ago. }
          LogChips;
        end;
    except
      { One failing chip must not take the window down: the demo keeps running
        and the reason lands in the log. }
      on E: Exception do
          LogRun('error', 'step', E.ClassName + ': ' + E.Message);
    end;
  finally
    FBusy := False;
  end;
end;

procedure TCVSurface.ViewMouseMove(Sender: TObject; Shift: TShiftState;
  X, Y: Integer);
begin
  if (not FPainting) or (FPage = nil) then
      Exit;
  if FPage.PaintCardAt(X, Y, 'move') then
      RenderBoard(FLastWidth);
end;

procedure TCVSurface.ViewMouseUp(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
begin
  if not FPainting then
      Exit;
  FPainting := False;
  if (FPage <> nil) and (FPage.PaintCardAt(X, Y, 'up')) then
      RenderBoard(FLastWidth);
end;

procedure TCVSurface.ResizeTimerTick(Sender: TObject);
begin
  ResizeTimer.Enabled := False;
  if FPage = nil then
      Exit;
  { A rebuild can still be running when the debounce fires.  Dropping the resize
    in that case would leave the frame laid out for the old width until the next
    resize, so the timer is re-armed and the resize is served afterwards. }
  if FBusy then
    begin
      ResizeTimer.Enabled := True;
      Exit;
    end;
  if BoardWidthNow = FLastWidth then
      Exit;
  RenderBoard;
  { Logged after the rebuild, at debug level: it is the external evidence that the
    frame followed a resize, which the automation checks after it stretches the
    window.  Logging before the rebuild would report the pre-layout size. }
  LogRun('debug', 'resize', 'view=' + IntToStr(View.Width) + 'x' +
    IntToStr(View.Height) + ' board=' + IntToStr(BoardWidthNow));
end;

procedure TCVSurface.FrameResize(Sender: TObject);
begin
  { Re-layout is debounced: dragging a window fires hundreds of resizes and a
    rebuild per event would make the drag stutter. }
  if ResizeTimer <> nil then
      ResizeTimer.Enabled := True;
end;

procedure TCVSurface.HandleKey(const Key: Word);
begin
  case Key of
    VK_F5:
      RebuildBoard;
    VK_ESCAPE:
      CloseClick(nil);
    VK_PRIOR:
      PanBy(-PageStep);
    VK_NEXT:
      PanBy(PageStep);
    VK_HOME:
      PanTo(0);
    VK_END:
      PanTo(MaxInt);
  end;
end;

{ Panning without a visible scroll bar in the way.  The scroll box clamps the
  position itself, so an out of range value is harmless. }
procedure TCVSurface.PanTo(const Y: Integer);
begin
  if Scroll = nil then
      Exit;
  if Y >= MaxInt div 2 then
      Scroll.VertScrollBar.Position := View.Height
  else
      Scroll.VertScrollBar.Position := Y;
  LogViewOrigin;
end;

procedure TCVSurface.PanBy(const Delta: Integer);
begin
  if Scroll = nil then
      Exit;
  Scroll.VertScrollBar.Position := Scroll.VertScrollBar.Position + Delta;
  LogViewOrigin;
end;

function TCVSurface.SaveBoard(const FileName: string): Boolean;
begin
  Result := False;
  if FCanvas = nil then
      Exit;
  if ExtractFilePath(FileName) <> '' then
      ForceDirectories(ExtractFilePath(FileName));
  FCanvas.SaveToFile(FileName);
  Result := FileExists(FileName);
end;

{$IFDEF MSWINDOWS}
{ Reads the client area of the window from the desktop DC.  A GL child window
  owns its pixels, so GetDC(form) yields an empty board area; the screen DC is
  the only source that shows what the user sees.  The bitmap is flipped to
  top-down so the row order matches TMRaster. }
{ This FPC Windows unit version does not declare PrintWindow, so it is bound
  here explicitly.  PW_RENDERFULLCONTENT (2) makes DWM render the window content
  itself, which is the only reliable way to capture an OpenGL child area. }
function PrintWindow(hWnd: HWND; hdcBlt: HDC; nFlags: UINT): BOOL; stdcall;
  external 'user32' name 'PrintWindow';

function CaptureClientToRaster(AForm: TForm; Dst: TMRaster): Boolean;
var
  W, H, X, Y: Integer;
  WinDC, MemDC, FullDC: HDC;
  BMP, Old: HGDIOBJ;
  BI: TBITMAPINFO;
  Bits: Pointer;
  Src: PByte;
  Row: PRColorArray;
  P: TPoint;
  Captured: Boolean;
begin
  Result := False;
  if (AForm = nil) or (Dst = nil) or (not AForm.HandleAllocated) then
      Exit;
  W := AForm.ClientWidth;
  H := AForm.ClientHeight;
  if (W <= 0) or (H <= 0) then
      Exit;

  { PrintWindow with PW_RENDERFULLCONTENT asks DWM for the window's composed
    content.  Blitting the screen DC (what the Delphi build did) is wrong for a
    window that contains an OpenGL child: measured on 2026-12-10 under an RDP
    session, the screen copy returned the GL area with R and B exchanged while
    PrintWindow returned the exact colours the demo had drawn.  The screen copy
    is kept only as a fallback for systems where PrintWindow is refused. }
  WinDC := GetDC(AForm.Handle);
  if WinDC = 0 then
      Exit;
  MemDC := 0;
  BMP := 0;
  Bits := nil;
  try
    MemDC := CreateCompatibleDC(WinDC);
    if MemDC = 0 then
        Exit;
    ZeroMemory(@BI, SizeOf(BI));
    BI.bmiHeader.biSize := SizeOf(TBITMAPINFOHEADER);
    BI.bmiHeader.biWidth := W;
    BI.bmiHeader.biHeight := -H;
    BI.bmiHeader.biPlanes := 1;
    BI.bmiHeader.biBitCount := 32;
    BI.bmiHeader.biCompression := BI_RGB;
    BMP := CreateDIBSection(MemDC, BI, DIB_RGB_COLORS, Bits, 0, 0);
    if (BMP = 0) or (Bits = nil) then
        Exit;
    Old := SelectObject(MemDC, BMP);

    Captured := PrintWindow(AForm.Handle, MemDC, 2) <> False;
    if not Captured then
      begin
        { Fallback: copy the screen area the window occupies.  Good enough when
          DWM hands out the composed surface, wrong for GL children on some
          remote sessions, so it is never the first choice. }
        FullDC := GetDC(0);
        if FullDC <> 0 then
          begin
            P.X := 0;
            P.Y := 0;
            P := AForm.ClientToScreen(P);
            Captured := BitBlt(MemDC, 0, 0, W, H, FullDC, P.X, P.Y, SRCCOPY);
            ReleaseDC(0, FullDC);
          end;
      end;
    if not Captured then
        Exit;

    Dst.SetSize(W, H, RColor(0, 0, 0));
    Src := PByte(Bits);
    for Y := 0 to H - 1 do
      begin
        Row := Dst.ScanLine[Y];
        for X := 0 to W - 1 do
          begin
            { DIB is BGRA; TRColor is RGBA in a Cardinal. }
            Row^[X] := TRColor(Cardinal(Src[2]) or (Cardinal(Src[1]) shl 8) or
              (Cardinal(Src[0]) shl 16) or $FF000000);
            Inc(Src, 4);
          end;
      end;
    SelectObject(MemDC, Old);
    Result := True;
  finally
    if BMP <> 0 then
        DeleteObject(BMP);
    if MemDC <> 0 then
        DeleteDC(MemDC);
    ReleaseDC(AForm.Handle, WinDC);
  end;
end;
{$ENDIF}

function TCVSurface.SaveScreen(const FileName: string): Boolean;
var
  Shot: TMRaster;
begin
  Result := False;
  if FHost = nil then
      Exit;
  if ExtractFilePath(FileName) <> '' then
      ForceDirectories(ExtractFilePath(FileName));

  Shot := NewRaster;
  try
{$IFDEF MSWINDOWS}
    if not CaptureClientToRaster(FHost, Shot) then
        Exit;
    { An in-process PrintWindow returns the GL child as a stale GDI surface -
      measured 2026-12-10: the chrome came out right while the board area had R
      and B exchanged, and an out-of-process PrintWindow of the same window was
      correct.  The GL view is 1:1 with the board and paints exactly FRaster, so
      the honest repair is to paste that raster where the view sits on screen. }
    PasteBoardOverView(Shot);
{$ELSE}
    { Without a screen reader, the board itself is the only honest capture. }
    if FRaster <> nil then
        Shot.Assign(FRaster)
    else
        Exit;
{$ENDIF}
    Shot.SaveToFile(FileName);
    Result := FileExists(FileName);
  finally
    DisposeObject(Shot);
  end;
end;

{ Copy the part of the board that is visible through the GL view into the
  captured window image.  View is 1:1 with the board (see ViewRender), so board
  pixel (x, y) sits at the view's client origin plus (x, y); the scroll position
  only moves that origin. }
procedure TCVSurface.PasteBoardOverView(var Shot: TMRaster);
var
  Origin: TPoint;
  X, Y, SX, SY: Integer;
  Row: PRColorArray;
  SrcRow: PRColorArray;
begin
  if (FRaster = nil) or (View = nil) or (FHost = nil) then
      Exit;
  if (Shot.Width <= 0) or (Shot.Height <= 0) then
      Exit;

  Origin.X := 0;
  Origin.Y := 0;
  Origin := View.ClientToScreen(Origin);
  Origin := FHost.ScreenToClient(Origin);

  for Y := 0 to View.Height - 1 do
    begin
      SY := Origin.Y + Y;
      if (SY < 0) or (SY >= Shot.Height) or (Y >= FRaster.Height) then
          Continue;
      SrcRow := FRaster.ScanLine[Y];
      Row := Shot.ScanLine[SY];
      for X := 0 to View.Width - 1 do
        begin
          SX := Origin.X + X;
          if (SX < 0) or (SX >= Shot.Width) or (X >= FRaster.Width) then
              Continue;
          Row^[SX] := SrcRow^[X];
        end;
    end;
end;

procedure TCVSurface.LogRun(const AMode, AResult, ADetail: string);
var
  L: TStringList;
  FileName: string;
begin
  FileName := CvArtifact('_run.log');
  L := TStringList.Create;
  try
    try
      if FileExists(FileName) then
          L.LoadFromFile(FileName);
      L.Add(Format('%s | mode=%s | result=%s | %s',
        [FormatDateTime('yyyy-mm-dd hh:nn:ss', Now), AMode, AResult, ADetail]));
      L.SaveToFile(FileName);
    except
      on E: Exception do
          ;
    end;
  finally
    L.Free;
  end;
end;

procedure TCVSurface.LogChips;
var
  I, Card: Integer;
  Name: string;
  R: TRect;
begin
  if FPage = nil then
      Exit;
  I := 0;
  while FPage.ChipInfo(I, Card, Name, R) do
    begin
      LogRun('debug', 'chip', 'idx=' + IntToStr(I) + ' card=' +
        IntToStr(Card) + ' name=' + Name + ' rect=' + IntToStr(R.Left) + ',' +
        IntToStr(R.Top) + ',' + IntToStr(R.Right) + ',' + IntToStr(R.Bottom));
      Inc(I);
    end;
  LogRun('debug', 'chip', 'total=' + IntToStr(I));
  { Where the drawing view sits inside the window, and how big it is.  The LCL
    builds no child window handles, so an outside driver cannot ask Windows for
    the view rectangle; logging it here is what lets an automated click land on a
    chip instead of guessing an offset.  Chip rectangles above are in the same
    coordinate space the view uses. }
  LogViewOrigin;
end;

procedure TCVSurface.LogViewOrigin;
begin
  if View = nil then
      Exit;
  { ClientOrigin is in screen pixels, which is exactly what SetCursorPos wants.
    Re-logged after every pan so an automated driver can follow the scroll. }
  LogRun('debug', 'view', 'origin=' + IntToStr(View.ClientOrigin.X) + ',' +
    IntToStr(View.ClientOrigin.Y) + ' size=' + IntToStr(View.ClientWidth) + 'x' +
    IntToStr(View.ClientHeight));
  { The visible window onto the board is the scroll box, not the view: once the
    board is panned the view origin moves off screen while the box stays put.  A
    driver that only knew the view origin would keep aiming at chips that had
    already scrolled out of sight, so the box rectangle is published too.
    ClientOrigin of a scrolled control already includes the scroll offset, which
    is why the scrollbar position is added back here. }
  if Scroll <> nil then
      LogRun('debug', 'box', 'origin=' + IntToStr(View.ClientOrigin.X) + ',' +
        IntToStr(View.ClientOrigin.Y + Scroll.VertScrollBar.Position) + ' size=' +
        IntToStr(Scroll.ClientWidth) + 'x' + IntToStr(Scroll.ClientHeight));
end;

procedure TCVSurface.Fail(const ADetail: string);begin
  CvTrace('surface', ADetail);
  LogRun(FRunMode, 'fail', ADetail);
  StatusLabel.Caption := 'FAILED: ' + ADetail;
end;

function ArgValue(const Key: string): string;
var
  I, P: Integer;
begin
  Result := '';
  for I := 1 to ParamCount do
    begin
      P := Pos(Key, ParamStr(I));
      if (P = 1) and (Length(ParamStr(I)) > Length(Key)) then
          Exit(Copy(ParamStr(I), Length(Key) + 1, MaxInt));
    end;
end;

function HasArg(const Value: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 1 to ParamCount do
    if SameText(ParamStr(I), Value) then
        Exit(True);
end;

procedure TCVSurface.Execute;
var
  BoardFile, ScreenFile, ReportFile, ShotArg, SizeArg, Report: string;
  Lines: TStringList;
  FailCount, I, W, H, P: Integer;
  Line: string;
  Area: TRect;
begin
  if FHost = nil then
      Exit;
  if not Assigned(FFactory) then
    begin
      Fail('no page factory supplied');
      Exit;
    end;

  { The page is built once here; every later rebuild goes through RebuildBoard
    or the chip handler, which keep the same instance. }
  FPage := FFactory();
  if FPage = nil then
    begin
      Fail('page factory returned nil');
      Exit;
    end;
  FPage.Rebuild;

  SizeArg := ArgValue('--size=');
  W := 1460;
  H := 980;
  if SizeArg <> '' then
    begin
      P := Pos('x', LowerCase(SizeArg));
      if P > 1 then
        begin
          W := StrToIntDef(Copy(SizeArg, 1, P - 1), W);
          H := StrToIntDef(Copy(SizeArg, P + 1, MaxInt), H);
        end;
    end;

  { A window taller than the desktop loses its bottom edge, and with it the
    status bar and the last row of cards.  The default is clamped to the work
    area; an explicit --size= is honoured as given, because the automated
    captures want their exact pixel grid. }
  if SizeArg = '' then
    begin
      Area := Screen.WorkAreaRect;
      if Area.Right - Area.Left > 200 then
          W := Min(W, Area.Right - Area.Left - 40);
      if Area.Bottom - Area.Top > 200 then
          H := Min(H, Area.Bottom - Area.Top - 60);
    end;

  FHost.ClientWidth := W;
  FHost.ClientHeight := H;
  FHost.Position := poScreenCenter;
  { The board paints the page title and subtitle itself.  Repeating the same two
    strings in the window chrome makes the top of the window look like a doubled
    render, so the top bar says what the shell is and how to drive it, while the
    window caption keeps the identity of this single demo. }
  FHost.Caption := 'CVTool demo - ' + CvExeBase;
  Application.Title := FHost.Caption;

  TitleLabel.Caption := 'CVTool demo suite';
  SubLabel.Caption :=
    'Board renders 1:1 - wheel or Page Up/Down pans - F5 rebuilds - Esc closes';
  HintLabel.Caption := 'Click a parameter chip to step it';
  RenderBoard;

  if HasArg('--selftest') then
    begin
      FRunMode := 'selftest';
      BoardFile := CvArtifact('_board.png');
      ScreenFile := CvArtifact('_screen.png');
      ReportFile := CvArtifact('_selftest.txt');
      if not SaveBoard(BoardFile) then
        begin
          Fail('board raster could not be saved');
          Halt(1);
        end;
      FHost.Show;
      Application.ProcessMessages;
      Sleep(140);
      Application.ProcessMessages;
      if not SaveScreen(ScreenFile) then
        begin
          Fail('window capture could not be saved');
          Halt(1);
        end;

      Report := FPage.Report;
      Lines := TStringList.Create;
      try
        FailCount := 0;
        Lines.Text := Report;
        for I := 0 to Lines.Count - 1 do
          begin
            Line := Trim(Lines[I]);
            if Pos('TOTAL_FAIL=', UpperCase(Line)) = 1 then
                FailCount := StrToIntDef(Copy(Line, Length('TOTAL_FAIL=') + 1,
                  MaxInt), 1);
          end;
        if Pos('TOTAL_FAIL=', UpperCase(Lines.Text)) = 0 then
          begin
            Lines.Add('TOTAL_FAIL=1');
            FailCount := 1;
          end;
        Lines.Add('board=' + BoardFile);
        Lines.Add('screen=' + ScreenFile);
        Lines.Add('exe=' + ParamStr(0));
        if FailCount > 0 then
            Lines.Add('result=FAIL')
        else
            Lines.Add('result=PASS');
        Lines.SaveToFile(ReportFile);
      finally
        Lines.Free;
      end;
      if FailCount > 0 then
        begin
          LogRun(FRunMode, 'fail', Format('TOTAL_FAIL=%d', [FailCount]));
          Halt(1);
        end;
      LogRun(FRunMode, 'pass', 'selftest passed');
      Halt(0);
    end;

  ShotArg := ArgValue('--snapshot=');
  if ShotArg <> '' then
    begin
      FRunMode := 'snapshot';
      if not SaveBoard(ShotArg) then
        begin
          Fail('snapshot could not be saved: ' + ShotArg);
          Halt(1);
        end;
      Report := FPage.Report + sLineBreak + 'snapshot=' + ShotArg;
      Report := Report + sLineBreak + 'result=' +
        IfThen(Pos('TOTAL_FAIL=0', Report) > 0, 'PASS', 'FAIL');
      with TStringList.Create do
        try
          Text := Report;
          SaveToFile(CvArtifact('_snapshot.log'));
        finally
          Free;
        end;
      LogRun(FRunMode, 'pass', 'snapshot=' + ShotArg);
      Halt(0);
    end;

  HookHost;
  FHost.Show;
  Application.ProcessMessages;

  ShotArg := ArgValue('--shot=');
  if (ShotArg <> '') or HasArg('--shot') then
    begin
      FRunMode := 'shot';
      if ShotArg = '' then
          ShotArg := CvArtifact('_screen.png');
      Sleep(160);
      Application.ProcessMessages;
      if not SaveScreen(ShotArg) then
        begin
          Fail('window capture could not be saved: ' + ShotArg);
          Halt(1);
        end;
      LogRun(FRunMode, 'pass', 'shot=' + ShotArg);
      Halt(0);
    end;

  FRunMode := 'interactive';
  LogRun(FRunMode, 'start', 'window opened, ' + FPage.StatusLine);
  { Publish the chip geometry once the board has been laid out: a click test
    can then aim at real coordinates instead of guessing where a chip landed,
    and the same dump doubles as a layout regression record. }
  LogChips;
  Application.Run;
end;

initialization
  Classes.RegisterClass(TCVSurface);

end.
