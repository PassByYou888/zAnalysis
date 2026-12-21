unit ChartDemo.Host;

{ Window host for the ported Chart_Demo suite.

  Ported from S:\Chart_Demo\Common\ChartDemo.Host.pas (Delphi 13 / FMX).
  Responsibilities are unchanged:

    * bind a TDemoPage to a window and paint it every frame;
    * offer the two render paths the suite documents, R = software raster
      surface (TDrawEngine_Raster into a TMRaster) and H = hardware surface
      (TDrawEngine_OpenGL, X:\render\LCL_Opengl);
    * keyboard: T / Shift+T theme, R / H renderer, S screenshot, Esc close;
    * the same five actions as visible footer buttons (THEME, RASTER,
      HARDWARE, SNAP, CLOSE) with hover feedback, because a demo a reader
      cannot drive without knowing the keys is a demo that reads as broken;
    * every file the demo touches lives next to the executable and carries the
      executable name as its prefix:
        <exe>_data.json    startup data, created on first run
        <exe>_run.log      run log, written line by line and closed on exit
        <exe>_screen.png   screenshot, written on exit (and on S)
    * the same small command line so the suite can be verified without a human:
        --auto=<frames>   close after N painted frames
        --mode=raster|hardware
        --theme=<name>
        --no-shot         skip the exit screenshot
        --click=<x>,<y>   dispatch one synthetic left click
        --size=<w>x<h>    resize the client area before the first frame

  What changed against the Delphi unit, and why:

    * TDrawEngineInterface_FMX does not exist on FPC.  The hardware path is the
      OpenGL presenter, whose engine is handed to the page exactly as the FMX
      one was: the page draws in pixels and never learns which backend ran.
    * The GL control is a real component in the .lfm (GLView), not a control
      built in code, so the window is still designed rather than assembled.
      The class is not on the Lazarus palette, so the unit registers it before
      any form is streamed; without that the loader aborts with
      "EReadError: Unknown property/class".
    * Capturing the hardware path cannot use PaintTo: the GL frame is read back
      with CaptureToRaster.  It has to happen before the buffer swap, so the
      screenshot redraws the frame it wants instead of reading a stale back
      buffer - the first probe of this port produced a blank page that way.
    * The log is written line by line through a file handle instead of being
      buffered until exit, so a demo that dies still says how far it got.

  The host never writes an absolute path and never reads outside the executable
  directory, so copying the exe plus its data file to any folder keeps it
  working. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Math, DateUtils, Controls, Forms, ExtCtrls, LCLType, Graphics,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.DrawEngine.LCL.OpenGL,
  ChartDemo.Base;

type
  TChartDemoMode = (cdmRaster, cdmHardware);

  TChartDemoHost = class(TObject)
  private
    FForm: TForm;
    FGL: TDrawEngine_OpenGL;
    FPage: TDemoPage;
    FSoft: TDrawEngine_Raster;
    FSoftRaster: TMRaster;
    FSoftBind: TCore_Object;
    FTimer: TTimer;
    FMode: TChartDemoMode;
    FExeBase: SystemString;
    FDataFile: SystemString;
    FLogFile: SystemString;
    FShotFile: SystemString;
    FLog: TFileStream;
    FFrameCount: Integer;
    FAutoFrames: Integer;
    FClosePosted: Boolean;
    FNeedsPaint: Boolean;
    FWantShot: Boolean;
    FLastRenderMS: Double;
    FTotalRenderMS: Double;
    FStartTick: TDateTime;
    FLastError: SystemString;
    { --click=x,y: one synthetic left click, dispatched through the very handler
      a real click uses. It exists so the footer buttons can be proven in a
      headless run instead of by hand. }
    FClickX: Integer;
    FClickY: Integer;
    { --click=theme|raster|hardware|snap|close: the same synthetic click aimed at
      a button by name. Pixel coordinates are recorded by the run that produced
      the layout, so a scripted click test that spells out 1005,890 breaks the
      day a caption changes width; a name cannot. }
    FClickName: SystemString;
    FClickDone: Boolean;
    { Clickable footer buttons. The rectangles are produced by the same routine
      that paints them, so a caption can never drift away from its hit area. }
    FThemeBtn: TRectV2;
    FRasterBtn: TRectV2;
    FHardwareBtn: TRectV2;
    FSnapBtn: TRectV2;
    FCloseBtn: TRectV2;
    FHot: Integer;
    { True once a raster frame exists, so the raster screenshot has something
      to save rather than an empty buffer. }
    FHasRasterFrame: Boolean;
    { --size=WxH requests. LCL rescales a form to the screen DPI while it is
      being shown, which silently overwrites any client size set in the
      constructor; the request is therefore stored here and applied in OnShow,
      after scaling has already happened. 0 means "leave the form as designed". }
    FSizeW: Integer;
    FSizeH: Integer;
    FSizeApplied: Boolean;
    procedure Hook;
    procedure Unhook;
    procedure GLViewRender(Sender: TObject);
    procedure OnFormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure OnFormShow(Sender: TObject);
    procedure OnFormResize(Sender: TObject);
    procedure OnFormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure OnMouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure OnMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
    procedure OnTimer(Sender: TObject);
    procedure ApplyMode(const AMode: TChartDemoMode);
    procedure CycleTheme(const ADelta: Integer);
    procedure DrawFooter(const D: TDrawEngine; const R: TRectV2);
    function HitButton(const X, Y: Double): Integer;
    function NamedClickPoint(const AName: SystemString; out X, Y: Integer): Boolean;
    procedure PaintRaster(const W, H: Integer);
    procedure PresentRaster(const W, H: Integer);
    procedure SaveScreenshot;
    procedure WriteLog(const AReason: SystemString);
    procedure Note(const S: SystemString);
    procedure NoteBinary(const S: RawByteString);
  public
    constructor Create(const AForm: TForm; const AGL: TDrawEngine_OpenGL;
      const APage: TDemoPage);
    destructor Destroy; override;

    { Draws one frame into the GL surface. Called from GLView.OnRender, so the
      GL context is current and the engine already knows the surface size. }
    procedure Paint;
    { Handles one mouse press in window coordinates. }
    procedure Press(const X, Y: Integer);

    property Mode: TChartDemoMode read FMode;
    property Page: TDemoPage read FPage;
    property LastError: SystemString read FLastError;
    property FrameCount: Integer read FFrameCount;
  end;

  { The designed window.  The GL surface is declared in each demo's .lfm; this
    class carries the behaviour every page shares, so a demo form unit stays
    tiny: it names its page and nothing else. }
  TChartDemoForm = class(TForm)
    GLView: TDrawEngine_OpenGL;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
  private
    FHost: TChartDemoHost;
  public
    { Overridden by each demo form to build its page. Ownership moves to the
      host, which frees it on destroy. }
    function CreatePage: TDemoPage; virtual;
    property Host: TChartDemoHost read FHost;
  end;

implementation

const
  cFrameInterval = 33; { ms, ~30 fps: enough for a chart page, cheap on a VM }
  cIdleInterval = 200; { ms, interactive tick that only checks the dirty flag }
  { LCL delivers VK codes here; 27 is VK_ESCAPE on every target. }
  cKeyEscape = 27;
  { Smallest client area a page can still be read in. The chart library draws
    its legend and axis labels at fixed point sizes and has no clipping, so a
    card shrunk below this starts printing captions over its neighbours; the
    form therefore refuses to be dragged smaller. --size is clamped by the same
    constraint, which is why the log reports the applied value, not the asked
    one, whenever the request is below the floor. }
  cMinClientW = 1024;
  cMinClientH = 700;

function ExeDir: SystemString;
begin
  Result := ExtractFilePath(ParamStr(0));
end;

function ExeBaseName: SystemString;
begin
  Result := ChangeFileExt(ExtractFileName(ParamStr(0)), '');
end;

function CmdValue(const AName, ADefault: SystemString): SystemString;
var
  i: Integer;
  S: SystemString;
begin
  Result := ADefault;
  for i := 1 to ParamCount do
  begin
    S := ParamStr(i);
    if SameText(Copy(S, 1, Length(AName) + 1), AName + '=') then
    begin
      Result := Copy(S, Length(AName) + 2, MaxInt);
      Exit;
    end;
  end;
end;

function HasCmd(const AName: SystemString): Boolean;
var
  i: Integer;
begin
  Result := False;
  for i := 1 to ParamCount do
    if SameText(ParamStr(i), AName) then
    begin
      Result := True;
      Exit;
    end;
end;

{ Short, explicit renderer name used by the footer and the log. }
function ModeWord(const ARaster: Boolean): SystemString;
begin
  if ARaster then
    Result := 'RASTER'
  else
    Result := 'HARDWARE';
end;

{ Bottom status strip with the clickable controls. It belongs to the host, not
  to a page: every demo shows the same facts and the same five buttons, and a
  page cannot forget to draw them. The buttons are the mouse face of the keys,
  so the suite is usable without a keyboard. }
procedure TChartDemoHost.DrawFooter(const D: TDrawEngine; const R: TRectV2);
var
  Y, Right_, StatusWidth, Size_: Double;
  Status_: SystemString;

  procedure Place(const ACaption: SystemString; const AActive, AHot_: Boolean;
    const AAccent: TDEColor; var ARect: TRectV2; const AGap: Double);
  var
    Fill, Stroke, Ink: TDEColor;
  begin
    ARect := DemoRect(Right_ - (D.GetTextSize(ACaption, Size_)[0] + 26), Y + 3,
      Right_, R[1, 1] - 3);
    Right_ := ARect[0, 0] - AGap;
    if AActive then
    begin
      Fill := DAlpha(AAccent, 0.24);
      Stroke := AAccent;
      Ink := AAccent;
    end
    else if AHot_ then
    begin
      Fill := DAlpha(AAccent, 0.12);
      Stroke := AAccent;
      Ink := AAccent;
    end
    else
    begin
      Fill := DemoPanel;
      Stroke := DemoBorder;
      Ink := DemoInk;
    end;
    DemoFill(D, ARect, Fill);
    D.DrawBox(ARect, Stroke, 1.0);
    DemoText(D, ARect[0, 0] + 7, ARect[0, 1], ChartRectWidth(ARect) - 14,
      ChartRectHeight(ARect), ACaption, Size_, Ink, AActive);
  end;

begin
  Y := R[1, 1] - DemoFooterHeight;
  DemoFill(D, DemoRect(R[0, 0], Y, R[1, 0], R[1, 1]), DemoHeader);
  DemoFill(D, DemoRect(R[0, 0], Y, R[1, 0], Y + 1), DemoBorder);

  { Right to left, so a longer theme name pushes the row left instead of
    printing outside its box. }
  Size_ := 9.4;
  Right_ := R[1, 0] - DemoPageMargin;
  { Each caption names its own hotkey: the footer is the whole user interface of
    a demo, and a button nobody knows is clickable is a button nobody clicks. }
  Place('CLOSE', False, FHot = 5, DemoPink, FCloseBtn, 8);
  Place('SNAP (S)', False, FHot = 4, DemoAmber, FSnapBtn, 8);
  Place('HARDWARE (H)', FMode = cdmHardware, FHot = 3, DemoGreen, FHardwareBtn, 8);
  Place('RASTER (R)', FMode = cdmRaster, FHot = 2, DemoCyan, FRasterBtn, 12);
  Place('THEME ' + UpperCase(DemoThemeName) + ' (T)', False, FHot = 1,
    DemoViolet, FThemeBtn, 0);

  Status_ := Format('THEME %s   MODE %s   FRAME %d   RENDER %.0f ms',
    [UpperCase(DemoThemeName), ModeWord(FMode = cdmRaster), FFrameCount,
     FLastRenderMS]);
  StatusWidth := Math.Max(120.0, FThemeBtn[0, 0] - R[0, 0] - DemoPageMargin - 16);
  DemoText(D, R[0, 0] + DemoPageMargin, Y + 5, StatusWidth,
    DemoFooterHeight - 6, Status_, 8.4, DemoMuted);

  { --footer-diag: the chip rectangles as painted, one line. The captions are
    measured with the same call that sizes them, so a footer question ("is the
    row still inside the window at the floor size?") is answered by numbers
    instead of by squinting at a screenshot. }
  if HasCmd('--footer-diag') then
    Note(Format
      ('footer chips x: close %.1f..%.1f snap %.1f..%.1f hw %.1f..%.1f raster %.1f..%.1f theme %.1f..%.1f status_w=%.1f',
      [FCloseBtn[0, 0], FCloseBtn[1, 0], FSnapBtn[0, 0], FSnapBtn[1, 0],
       FHardwareBtn[0, 0], FHardwareBtn[1, 0], FRasterBtn[0, 0], FRasterBtn[1, 0],
       FThemeBtn[0, 0], FThemeBtn[1, 0], StatusWidth]));
end;

function TChartDemoHost.HitButton(const X, Y: Double): Integer;

  function Inside(const ARect: TRectV2): Boolean;
  begin
    { An unpainted footer leaves the rectangles empty at the origin; a click
      there before the first frame must not trigger CLOSE. }
    Result := (ARect[1, 0] > ARect[0, 0]) and (X >= ARect[0, 0]) and
      (X <= ARect[1, 0]) and (Y >= ARect[0, 1]) and (Y <= ARect[1, 1]);
  end;

begin
  if Inside(FThemeBtn) then
  begin
    Result := 1;
    Exit;
  end;
  if Inside(FRasterBtn) then
  begin
    Result := 2;
    Exit;
  end;
  if Inside(FHardwareBtn) then
  begin
    Result := 3;
    Exit;
  end;
  if Inside(FSnapBtn) then
  begin
    Result := 4;
    Exit;
  end;
  if Inside(FCloseBtn) then
  begin
    Result := 5;
    Exit;
  end;
  Result := 0;
end;

function TChartDemoHost.NamedClickPoint(const AName: SystemString;
  out X, Y: Integer): Boolean;

  function Centre(const ARect: TRectV2; out CX, CY: Integer): Boolean;
  begin
    { An unpainted footer leaves every rectangle at the origin, and the centre of
      an empty rectangle would be a click on the window corner. }
    Result := ARect[1, 0] > ARect[0, 0];
    if Result then
    begin
      CX := Round((ARect[0, 0] + ARect[1, 0]) * 0.5);
      CY := Round((ARect[0, 1] + ARect[1, 1]) * 0.5);
    end;
  end;

var
  Key: SystemString;
begin
  X := -1;
  Y := -1;
  Key := LowerCase(AName);
  if (Key = 'theme') or (Key = 't') then
    Result := Centre(FThemeBtn, X, Y)
  else if (Key = 'raster') or (Key = 'r') then
    Result := Centre(FRasterBtn, X, Y)
  else if (Key = 'hardware') or (Key = 'hw') or (Key = 'h') then
    Result := Centre(FHardwareBtn, X, Y)
  else if (Key = 'snap') or (Key = 's') then
    Result := Centre(FSnapBtn, X, Y)
  else if (Key = 'close') then
    Result := Centre(FCloseBtn, X, Y)
  else
    Result := False;
end;

constructor TChartDemoHost.Create(const AForm: TForm;
  const AGL: TDrawEngine_OpenGL; const APage: TDemoPage);
var
  ModeName, ThemeName, S: SystemString;
  n, SizeW, SizeH: Integer;
begin
  inherited Create;
  FForm := AForm;
  FGL := AGL;
  FStartTick := Now;
  FExeBase := ExeBaseName;
  FDataFile := ExeDir + FExeBase + '_data.json';
  FLogFile := ExeDir + FExeBase + '_run.log';
  FShotFile := ExeDir + FExeBase + '_screen.png';
  FLog := nil;
  FWantShot := not HasCmd('--no-shot');
  FHasRasterFrame := False;

  Note('=== begin exe=' + ExtractFileName(ParamStr(0)));
  Note('folder=' + ExeDir);

  { The page is created by the form before the host so a page may size itself
    from the client area if it ever needs to. The chart data built by its
    constructor is the default; the data file, when present, overwrites the
    values. }
  FPage := APage;

  if FPage <> nil then
  begin
    Note('page=' + FPage.Id + ' charts=' + IntToStr(FPage.ChartCount));
    if FileExists(FDataFile) then
    begin
      try
        n := FPage.LoadData(FDataFile);
        if n < 0 then
          Note(Format('data=%s regenerated (older data revision)',
            [ExtractFileName(FDataFile)]))
        else
          Note(Format('data=%s charts_restored=%d',
            [ExtractFileName(FDataFile), n]));
      except
        on e: Exception do
        begin
          FLastError := 'data load failed: ' + e.Message;
          Note(FLastError);
        end;
      end;
    end
    else
    begin
      try
        FPage.SaveData(FDataFile);
        Note('data file created: ' + ExtractFileName(FDataFile));
      except
        on e: Exception do
          Note('data file create failed: ' + e.Message);
      end;
    end;

    ThemeName := CmdValue('--theme', DemoThemeName);
    SetDemoTheme(ThemeName);
    FPage.RefreshTheme;
    FPage.PublishChrome;
  end
  else
    Note('no page: ' + FLastError);

  FSoftRaster := NewRaster();
  FSoftBind := TCore_Object.Create;
  FSoft := TDrawEngine_Raster.Create;

  ModeName := LowerCase(CmdValue('--mode', 'hardware'));
  if ModeName = 'raster' then
    FMode := cdmRaster
  else
    FMode := cdmHardware;

  FAutoFrames := StrToIntDef(CmdValue('--auto', '0'), 0);

  FClickX := -1;
  FClickY := -1;
  FClickName := '';
  S := CmdValue('--click', '');
  if S <> '' then
  begin
    n := Pos(',', S);
    if n > 1 then
    begin
      FClickX := StrToIntDef(Copy(S, 1, n - 1), -1);
      FClickY := StrToIntDef(Copy(S, n + 1, MaxInt), -1);
    end
    else
      FClickName := S;
  end;

  Hook;

  { --size=WxH resizes the client area before the first frame. GLView is
    alClient, so LCL moves it with the form exactly as it does when a human
    drags the border: this is the anchor path, not a special drawing path. The
    page then lays itself out from the new client area. Used by the size sweep;
    a normal run leaves it out. }
  S := CmdValue('--size', '');
  FSizeW := 0;
  FSizeH := 0;
  FSizeApplied := False;
  if S <> '' then
  begin
    n := Pos('x', LowerCase(S));
    if n > 1 then
    begin
      SizeW := StrToIntDef(Copy(S, 1, n - 1), 0);
      SizeH := StrToIntDef(Copy(S, n + 1, MaxInt), 0);
      if (SizeW >= 320) and (SizeH >= 240) then
      begin
        FSizeW := SizeW;
        FSizeH := SizeH;
        Note(Format('size asked=%dx%d (%dx%d at construction, applied on show)',
          [SizeW, SizeH, FForm.ClientWidth, FForm.ClientHeight]));
      end
      else
        Note('size ignored (too small): ' + S);
    end
    else
      Note('size ignored (expected wxh): ' + S);
  end;

  FNeedsPaint := True;
  FTimer := TTimer.Create(FForm);
  { Static charts need no animation. In interactive use the timer only checks
    the dirty flag, so a 200 ms tick costs nothing; the automatic verification
    run drives real frames instead. }
  if FAutoFrames > 0 then
    FTimer.Interval := cFrameInterval
  else
    FTimer.Interval := cIdleInterval;
  FTimer.OnTimer := @OnTimer;
  FTimer.Enabled := True;

  Note(Format('mode=%s auto=%d theme=%s', [ModeName, FAutoFrames,
    DemoThemeName]));
end;

destructor TChartDemoHost.Destroy;
begin
  if FTimer <> nil then
  begin
    FTimer.Enabled := False;
    FTimer.Free;
    FTimer := nil;
  end;

  { The exit screenshot and log are written here, not in the form destructor:
    at this point the page still exists, so the log can report its state. }
  try
    if FWantShot then
      SaveScreenshot;
  except
    on e: Exception do
      Note('screenshot failed: ' + e.Message);
  end;
  try
    WriteLog('exit');
  except
    { A failed log write must never stop the process from closing. }
  end;

  Unhook;
  DisposeObject([FSoft, FSoftRaster]);
  DisposeObject(FSoftBind);
  FPage.Free;
  FPage := nil;
  if FLog <> nil then
    FreeAndNil(FLog);
  inherited Destroy;
end;

procedure TChartDemoHost.NoteBinary(const S: RawByteString);
begin
  if FLog = nil then
  begin
    try
      if FileExists(FLogFile) then
        FLog := TFileStream.Create(FLogFile, fmCreate or fmShareDenyWrite)
      else
        FLog := TFileStream.Create(FLogFile, fmCreate or fmShareDenyWrite);
    except
      FLog := nil;
      Exit;
    end;
  end;
  try
    FLog.WriteBuffer(S[1], Length(S));
  except
    { a log write must never be the reason the demo fails }
  end;
end;

procedure TChartDemoHost.Note(const S: SystemString);
var
  Line: RawByteString;
begin
  { Timestamped so a reader can tell first-run file creation from a late
    repaint failure. }
  Line := RawByteString(FormatDateTime('hh:nn:ss.zzz', Now) + '  ' + S + #13#10);
  NoteBinary(Line);
end;

procedure TChartDemoHost.Hook;
begin
  FGL.OnRender := @GLViewRender;
  FForm.OnKeyDown := @OnFormKeyDown;
  FForm.OnResize := @OnFormResize;
  FForm.OnShow := @OnFormShow;
  FForm.OnCloseQuery := @OnFormCloseQuery;
  FGL.OnMouseDown := @OnMouseDown;
  FGL.OnMouseMove := @OnMouseMove;
  { The GL surface takes the focus on a click, so the form only sees the keys
    when it previews them. }
  FForm.KeyPreview := True;
  { A page that is dragged to a postage stamp is not a page any more: the chart
    cards need room for a legend, an axis and a caption. The floor is applied
    here so the user feels the stop while dragging instead of discovering
    overlapping text after letting go. }
  FForm.Constraints.MinWidth := cMinClientW;
  FForm.Constraints.MinHeight := cMinClientH;
end;

procedure TChartDemoHost.Unhook;
begin
  if FForm = nil then
    Exit;
  FGL.OnRender := nil;
  FForm.OnKeyDown := nil;
  FForm.OnResize := nil;
  FForm.OnShow := nil;
  FForm.OnCloseQuery := nil;
  FGL.OnMouseDown := nil;
  FGL.OnMouseMove := nil;
end;

procedure TChartDemoHost.ApplyMode(const AMode: TChartDemoMode);
begin
  if FMode = AMode then
    Exit;
  FMode := AMode;
  Note('mode switched to ' + LowerCase(ModeWord(AMode = cdmRaster)));
  FNeedsPaint := True;
  FGL.InvalidateGL;
end;

procedure TChartDemoHost.PaintRaster(const W, H: Integer);
var
  D: TDrawEngine;
  R: TRectV2;
begin
  if (W < 8) or (H < 8) then
    Exit;

  FSoftRaster.SetSize(W, H, RColor(0, 0, 0));
  FSoft.SetWorkMemory(FSoftRaster);
  D := DrawPool(FSoftBind, FSoft);
  D.SetSize;
  D.ViewOptions := [];
  R := DemoRect(0, 0, W, H);
  D.FillBox(R, DemoBg);
  if FPage <> nil then
  begin
    FPage.PublishChrome;
    FPage.Render(D, R);
  end;
  DrawFooter(D, R);
  D.Flush;
  FHasRasterFrame := True;
end;

procedure TChartDemoHost.PresentRaster(const W, H: Integer);
var
  D: TDrawEngine;
begin
  { Present the raster surface through the GL surface: the page geometry was
    rasterised by the CPU backend, so the two paths really differ. }
  D := FGL.Engine;
  D.FillBox(DemoRect(0, 0, W, H), DemoBg);
  D.DrawTile(FSoftRaster, DemoRect(0, 0, W, H), 1.0);
end;

procedure TChartDemoHost.Paint;
var
  D: TDrawEngine;
  R: TRectV2;
  T0: TDateTime;
  W, H: Integer;
begin
  if FPage = nil then
    Exit;

  { Layout always uses the client size of the surface, never a dirty rect: a
    page laid out for a partial rectangle would shift and clip. }
  W := FGL.ClientWidth;
  H := FGL.ClientHeight;
  if (W < 8) or (H < 8) then
    Exit;
  R := DemoRect(0, 0, W, H);
  T0 := Now;

  try
    if FMode = cdmHardware then
    begin
      D := FGL.Engine;
      D.ViewOptions := [];
      D.FillBox(R, DemoBg);
      FPage.PublishChrome;
      FPage.Render(D, R);
      DrawFooter(D, R);
    end
    else
    begin
      PaintRaster(W, H);
      PresentRaster(W, H);
    end;
  except
    on e: Exception do
    begin
      FLastError := 'paint failed: ' + e.Message;
      Note(FLastError);
    end;
  end;

  FNeedsPaint := False;
  FLastRenderMS := MilliSecondsBetween(Now, T0);
  FTotalRenderMS := FTotalRenderMS + FLastRenderMS;
  Inc(FFrameCount);

  if (FAutoFrames > 0) and (FFrameCount >= FAutoFrames) and (not FClosePosted) then
  begin
    FClosePosted := True;
    { Closing inside a paint handler tears down the surface being painted, so
      the actual close is deferred to the next timer tick. }
    FTimer.Enabled := True;
  end;
end;

procedure TChartDemoHost.GLViewRender(Sender: TObject);
begin
  Paint;
end;

procedure TChartDemoHost.CycleTheme(const ADelta: Integer);
begin
  CycleDemoTheme(ADelta);
  if FPage <> nil then
  begin
    FPage.RefreshTheme;
    FPage.PublishChrome;
  end;
  Note('theme=' + DemoThemeName);
  FGL.InvalidateGL;
end;

procedure TChartDemoHost.OnFormKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  case Key of
    Ord('R'):
      ApplyMode(cdmRaster);
    Ord('H'):
      ApplyMode(cdmHardware);
    Ord('T'):
      begin
        if ssShift in Shift then
          CycleTheme(-1)
        else
          CycleTheme(1);
      end;
    Ord('S'):
      begin
        SaveScreenshot;
        Note('screenshot on demand');
      end;
    cKeyEscape:
      FForm.Close;
  end;
end;

procedure TChartDemoHost.OnFormShow(Sender: TObject);
begin
  { The DPI rescale happens while the form is being shown, so a client size set
    earlier is thrown away. Applying it here - once - makes --size describe the
    real client area, and the very same code path a human provokes by dragging
    the border then re-lays the page out. }
  if FSizeApplied or ((FSizeW <= 0) or (FSizeH <= 0)) then
    Exit;
  FSizeApplied := True;
  FForm.ClientWidth := FSizeW;
  FForm.ClientHeight := FSizeH;
  { LCL clamps the request to the constraint floor, so the applied size is read
    back instead of assumed: a sweep that asks for 640x480 gets 1024x700 and the
    log has to say so. }
  Note(Format('size asked=%dx%d applied=%dx%d (min %dx%d)', [FSizeW, FSizeH,
    FForm.ClientWidth, FForm.ClientHeight, cMinClientW, cMinClientH]));
  FNeedsPaint := True;
  FGL.InvalidateGL;
end;

procedure TChartDemoHost.OnFormResize(Sender: TObject);
begin
  FNeedsPaint := True;
  FGL.InvalidateGL;
end;

procedure TChartDemoHost.OnFormCloseQuery(Sender: TObject;
  var CanClose: Boolean);
begin
  CanClose := True;
end;

procedure TChartDemoHost.Press(const X, Y: Integer);
begin
  { Only the footer buttons act. A click on the plot has to stay inert: a page
    is for reading, and a stray click used to repaint a different palette. }
  case HitButton(X, Y) of
    1:
      CycleTheme(1);
    2:
      ApplyMode(cdmRaster);
    3:
      ApplyMode(cdmHardware);
    4:
      begin
        SaveScreenshot;
        Note('screenshot on demand');
      end;
    5:
      FForm.Close;
  end;
end;

procedure TChartDemoHost.OnMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
begin
  if Button <> mbLeft then
    Exit;
  Press(X, Y);
end;

procedure TChartDemoHost.OnMouseMove(Sender: TObject; Shift: TShiftState;
  X, Y: Integer);
var
  Hot: Integer;
begin
  Hot := HitButton(X, Y);
  if Hot = FHot then
    Exit;
  FHot := Hot;
  if Hot > 0 then
    FGL.Cursor := crHandPoint
  else
    FGL.Cursor := crDefault;
  FGL.InvalidateGL;
end;

procedure TChartDemoHost.OnTimer(Sender: TObject);
begin
  if FClosePosted then
  begin
    FTimer.Enabled := False;
    FForm.Close;
    Exit;
  end;
  CheckThread;
  EnginePool.Progress();
  { The synthetic click runs after one painted frame, so the footer rectangles
    are valid; it then exercises the same hit test a real mouse would. }
  if ((FClickX >= 0) or (FClickName <> '')) and (not FClickDone) and
    (FFrameCount > 0) then
  begin
    FClickDone := True;
    if FClickName <> '' then
    begin
      if NamedClickPoint(FClickName, FClickX, FClickY) then
        Note(Format('click name=%s at=%d,%d hit=%d', [FClickName, FClickX,
          FClickY, HitButton(FClickX, FClickY)]))
      else
      begin
        Note('click name=' + FClickName + ' unknown');
        FClickX := -1;
      end;
    end
    else
      Note(Format('click=%d,%d hit=%d', [FClickX, FClickY,
        HitButton(FClickX, FClickY)]));
    if FClickX >= 0 then
      Press(FClickX, FClickY);
    FGL.InvalidateGL;
  end;
  if FAutoFrames > 0 then
    FGL.InvalidateGL
  else if FNeedsPaint then
  begin
    FNeedsPaint := False;
    FGL.InvalidateGL;
  end;
end;

procedure TChartDemoHost.SaveScreenshot;
var
  Shot: TMRaster;
  W, H: Integer;
begin
  if FMode = cdmRaster then
  begin
    if (not FHasRasterFrame) or (FSoftRaster = nil) or (FSoftRaster.Width < 8) then
    begin
      { A raster demo that never painted has no pixels; draw the frame it is
        about to be asked for instead of writing an empty file. }
      W := Math.Max(8, FGL.ClientWidth);
      H := Math.Max(8, FGL.ClientHeight);
      PaintRaster(W, H);
      if not FHasRasterFrame then
        Exit;
    end;
    FSoftRaster.SaveToFile(FShotFile);
    Exit;
  end;

  { Hardware path: the GL frame is read from the framebuffer, and the buffer
    that holds it is gone once the control swaps. Drawing the frame here,
    without swapping, is what makes the PNG the same pixels the window shows. }
  W := Math.Max(8, FGL.ClientWidth);
  H := Math.Max(8, FGL.ClientHeight);
  Shot := NewRaster();
  try
    FGL.Render;
    if FGL.CaptureToRaster(Shot, True) then
      Shot.SaveToFile(FShotFile)
    else
      Note('gl capture failed, error=' + IntToStr(FGL.GLInterface.LastGLError));
  finally
    DisposeObject(Shot);
  end;
end;

procedure TChartDemoHost.WriteLog(const AReason: SystemString);
var
  i: Integer;
  Avg: Double;
begin
  Note('---');
  Note('reason=' + AReason);
  Note('exe=' + ExtractFileName(ParamStr(0)));
  Note('log=' + ExtractFileName(FLogFile));
  Note('shot=' + ExtractFileName(FShotFile));
  Note('data=' + ExtractFileName(FDataFile));
  Note(Format('size=%dx%d', [FGL.ClientWidth, FGL.ClientHeight]));
  Note(Format('frames=%d', [FFrameCount]));
  if FFrameCount > 0 then
    Avg := FTotalRenderMS / FFrameCount
  else
    Avg := 0;
  Note(Format('render_ms_avg=%.2f last=%.2f', [Avg, FLastRenderMS]));
  Note(Format('elapsed_s=%.2f', [MilliSecondsBetween(Now, FStartTick) / 1000]));
  Note('mode=' + LowerCase(ModeWord(FMode = cdmRaster)));
  Note('theme=' + DemoThemeName);
  Note(Format('gl_drawcalls=%d gl_error=%d',
    [FGL.GLInterface.DrawCallCount, FGL.GLInterface.LastGLError]));
  if FPage <> nil then
  begin
    Note('page=' + FPage.Id);
    Note('charts=' + IntToStr(FPage.ChartCount));
    if FPage.LastError <> '' then
      Note('page_error=' + FPage.LastError);
    for i := 0 to FPage.ChartCount - 1 do
      Note(Format('chart[%d]=type_count:%d series:%d rows:%d',
        [i, FPage.Charts[i].Data.ColumnCount, FPage.Charts[i].SeriesCount,
         FPage.Charts[i].Data.RowCount]));
  end;
  if FLastError <> '' then
    Note('host_error=' + FLastError);
  if FLastError = '' then
    Note('ok=true')
  else
    Note('ok=false');
end;

{ ---------------------------------------------------------------------------- }
{ TChartDemoForm                                                               }
{ ---------------------------------------------------------------------------- }

function TChartDemoForm.CreatePage: TDemoPage;
begin
  { A form that forgets to override this still opens and logs "no page", which
    is a readable failure instead of an access violation. }
  Result := nil;
end;

procedure TChartDemoForm.FormCreate(Sender: TObject);
begin
  FHost := TChartDemoHost.Create(Self, GLView, CreatePage);
end;

procedure TChartDemoForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
end;

initialization
  { The GL surface is not on the Lazarus palette, so the form loader cannot
    resolve "object GLView: TDrawEngine_OpenGL" unless the class is registered
    before the first .lfm is streamed. }
  if Classes.GetClass('TDrawEngine_OpenGL') = nil then
    Classes.RegisterClass(TDrawEngine_OpenGL);

end.
