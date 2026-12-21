unit _296_ScriptChart_OverviewHost;

{ LCL host for the ScriptChart overview suite (Lazarus / FPC port).

  Ported from S:\Chart_Demo\_296_ScriptChart_Overview\ScriptDemo.Host.pas.

  The host owns the window, the two render paths, page navigation, theming and
  headless capture. A page owns only its script.

  Two render paths, identical page code:
    * Raster   - TDrawEngine_Raster into a TMRaster, then the finished bitmap
                 is presented through the OpenGL surface. Deterministic, and the
                 path used for every snapshot.
    * Hardware - TDrawEngine_OpenGL drawing straight into the GL surface.

  Command line:
    --page <n|id>        open on that page (1-based index or page id)
    --theme <name>       initial theme preset
    --mode raster|hardware
    --auto=<frames>      render N frames, then close (verification runs)
    --export-all[=<dir>] render every page once, write PNG + .log + .script.txt
    --no-shot            skip the exit screenshot

  Both capture modes are driven by the program itself: no external screen
  capture, no user interaction. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Math, DateUtils, Contnrs, Controls, Forms, ExtCtrls, LCLType,
  Graphics,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.DrawEngine.LCL.OpenGL,
  ChartDemo.Base,
  _296_ScriptChart_OverviewPage,
  _296_ScriptChart_OverviewPages;

type
  TScriptMode = (tsmRaster, tsmHardware);

  TScriptOverviewHost = class(TObject)
  private
    FForm: TForm;
    FGL: TDrawEngine_OpenGL;
    FPages: TObjectList;
    FIndex: Integer;
    FMode: TScriptMode;
    FHot: Integer;
    FSoftRaster: TMRaster;
    FSoft: TDrawEngine_Raster;
    FSoftBind: TCore_Object;
    FTimer: TTimer;
    FFrameCount: Integer;
    FAutoFrames: Integer;
    FClosePosted: Boolean;
    FShotWanted: Boolean;
    FExportAll: Boolean;
    FExportDir: SystemString;
    FPageArg: SystemString;
    FNotice: SystemString;
    { --size=WxH request, stored rather than applied: LCL rescales the form to
      the screen DPI while showing it, which overwrites a client size set during
      construction. OnShow applies it once, after that rescale. }
    FSizeW: Integer;
    FSizeH: Integer;
    FSizeApplied: Boolean;
    FLastError: SystemString;
    FLastRenderMS: Double;
    FLog: TStringList;
    FLogFile: SystemString;
    FShotFile: SystemString;
    FExeBase: SystemString;
    FPrevRect, FNextRect, FThemeRect, FRasterRect, FHardwareRect,
      FSnapRect, FAllRect: TRectV2;
    { --click=theme|raster|hardware|snap|all|next|prev: one synthetic click on a
      footer button, resolved by name after the first painted frame so the
      rectangles are real. It runs through Press, the same path a mouse takes. }
    FClickName: SystemString;
    FClickDone: Boolean;
    procedure Hook;
    procedure Unhook;
    procedure OnRender(Sender: TObject);
    procedure OnKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure OnMouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure OnMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
    procedure OnTimer(Sender: TObject);
    procedure OnCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure OnFormShow(Sender: TObject);
    procedure ParseArguments;
    procedure ParseSizeRequest;
    procedure PreparePages(const ADataRoot: SystemString);
    function Page: TScriptPage;
    function PageCount: Integer;
    function ActiveThemeName: SystemString;
    procedure SetPage(const AIndex: Integer);
    procedure StepPage(const ADelta: Integer);
    procedure CycleTheme(const ADelta: Integer);
    procedure ApplyThemeToPages;
    procedure SetMode(const Value: TScriptMode);
    function ContentRect(const W, H: Double): TRectV2;
    procedure DrawBackdrop(const D: TDrawEngine; const W, H: Double);
    procedure DrawHeader(const D: TDrawEngine; const W: Double);
    procedure DrawFooter(const D: TDrawEngine; const W, H: Double);
    procedure DrawButton(const D: TDrawEngine; const R: TRectV2;
      const ACaption: SystemString; const AActive, AHot_: Boolean;
      const AAccent: TDEColor);
    function ButtonWidth(const D: TDrawEngine;
      const ACaption: SystemString): Double;
    procedure RenderAll(const D: TDrawEngine; const W, H: Double);
    procedure Paint;
    procedure PaintRaster(const W, H: Integer);
    procedure PresentRaster(const W, H: Integer);
    procedure RenderRasterSnapshot(const FileName: SystemString);
    procedure WriteSnapshotLog(const AFileName, AThemeName,
      AModeName: SystemString);
    procedure SaveSnapshot(const FileName: SystemString);
    function CaptureFileName(const ADir, AId, ATheme: SystemString;
      const AIndex: Integer): SystemString;
    procedure SnapshotAll(const ADir: SystemString);
    procedure WriteExitArtifacts;
    function PointInRect(const R: TRectV2; const X, Y: Double): Boolean;
    function DefaultSnapshotName: SystemString;
    function ModeTag: SystemString;
    procedure Note(const S: SystemString);
    procedure Press(const X, Y: Integer);
    procedure ClickIfAsked;
  public
    constructor Create(const AForm: TForm; const AGL: TDrawEngine_OpenGL);
    destructor Destroy; override;
    property Mode: TScriptMode read FMode;
    property LastError: SystemString read FLastError;
  end;

implementation

const
  { Same floor as the shared host: a page needs room for its cards, its footer
    buttons and its captions, and the chart library has no clipping of its own,
    so the window refuses to shrink past the point where the page still reads.
    --size is clamped by this, and the log therefore reports the applied size. }
  cMinClientW = 1024;
  cMinClientH = 700;

function ExeDir: SystemString;
begin
  Result := ExtractFilePath(ParamStr(0));
end;

{ Writes UTF-8 without BOM. TStringList.SaveToFile uses the default code page on
  this toolchain, which would turn every CJK title in a snapshot log into '?';
  the suite is compared byte for byte between runs, so the encoding is fixed
  here instead of left to the RTL. }
procedure WriteUtf8(const AFileName, AText: SystemString);
var
  Stream: TFileStream;
  Data: UTF8String;
begin
  Data := UTF8String(AText);
  Stream := TFileStream.Create(AFileName, fmCreate);
  try
    if Length(Data) > 0 then
      Stream.WriteBuffer(Data[1], Length(Data));
  finally
    Stream.Free;
  end;
end;

function ExeBase: SystemString;
begin
  Result := ChangeFileExt(ExtractFileName(ParamStr(0)), '');
end;

function CmdValue(const AName, ADefault: SystemString): SystemString;
var
  I, N: Integer;
  S: SystemString;
begin
  Result := ADefault;
  N := ParamCount;
  I := 1;
  while I <= N do
  begin
    S := ParamStr(I);
    if SameText(S, AName) then
    begin
      if I < N then
        Result := ParamStr(I + 1);
      Exit;
    end;
    if Pos(LowerCase(AName) + '=', LowerCase(S)) = 1 then
    begin
      Result := Copy(S, Length(AName) + 2, MaxInt);
      Exit;
    end;
    Inc(I);
  end;
end;

function HasCmd(const AName: SystemString): Boolean;
var
  I, N: Integer;
  S: SystemString;
begin
  Result := False;
  N := ParamCount;
  for I := 1 to N do
  begin
    S := ParamStr(I);
    if SameText(S, AName) then
      Exit(True);
    if Pos(LowerCase(AName) + '=', LowerCase(S)) = 1 then
      Exit(True);
  end;
end;

{ ---------------------------- construction -------------------------------- }

constructor TScriptOverviewHost.Create(const AForm: TForm;
  const AGL: TDrawEngine_OpenGL);
begin
  inherited Create;
  FForm := AForm;
  FGL := AGL;
  FIndex := 0;
  FMode := tsmRaster;
  FHot := 0;
  FFrameCount := 0;
  FAutoFrames := 0;
  FClosePosted := False;
  FLastError := '';
  FLastRenderMS := 0;
  FNotice := '';
  FExportAll := False;
  FExportDir := '';
  FPageArg := '';
  FSizeW := 0;
  FSizeH := 0;
  FSizeApplied := False;

  FExeBase := ExeBase;
  FLogFile := ExeDir + FExeBase + '_run.log';
  FShotFile := ExeDir + FExeBase + '_screen.png';
  FShotWanted := not HasCmd('--no-shot');
  FLog := TStringList.Create;
  FLog.LineBreak := #13#10;

  Note('=== begin exe=' + ExtractFileName(ParamStr(0)));
  Note('folder=' + ExeDir);

  { The side-car files of the CSV page live next to the executable; a fresh
    folder gets them written on first run. }
  EnsureSideCars(ExeDir);

  ParseArguments;
  PreparePages(ExeDir);

  FSoftRaster := NewRaster();
  FSoftBind := TCore_Object.Create;
  FSoft := TDrawEngine_Raster.Create;

  Hook;

  Note(SysUtils.Format('mode=%s auto=%d theme=%s pages=%d',
    [ModeTag, FAutoFrames, DemoThemeName, PageCount]));

  FTimer := TTimer.Create(FForm);
  FTimer.Interval := 120;
  FTimer.OnTimer := @OnTimer;
  FTimer.Enabled := True;
end;

destructor TScriptOverviewHost.Destroy;
begin
  if FTimer <> nil then
  begin
    FTimer.Enabled := False;
    FTimer.Free;
    FTimer := nil;
  end;
  Unhook;

  { The exit screenshot and log are written here, not in the form destructor:
    the GL surface is already gone by then and only the raster path can still
    produce an image. }
  if FShotWanted then
    WriteExitArtifacts;

  FreeAndNil(FSoft);
  FreeAndNil(FSoftBind);
  FreeAndNil(FSoftRaster);
  FreeAndNil(FLog);
  FreeAndNil(FPages);
  inherited Destroy;
end;

procedure TScriptOverviewHost.ParseArguments;
var
  ThemeName: SystemString;
  ModeName: SystemString;
begin
  FPageArg := CmdValue('--page', '');

  ThemeName := CmdValue('--theme', '');
  if ThemeName <> '' then
  begin
    { SetDemoTheme falls back to the first palette on an unknown name, so a typo
      would render a different palette with no trace of it. Say so, and keep the
      fallback so the demo still starts. }
    if not DemoHasTheme(ThemeName) then
      FNotice := 'unknown theme "' + ThemeName + '"; valid: ' + DemoThemeNames;
    SetDemoTheme(ThemeName);
  end;

  ModeName := LowerCase(CmdValue('--mode', 'raster'));
  if ModeName = 'hardware' then
    FMode := tsmHardware
  else
    FMode := tsmRaster;

  FAutoFrames := StrToIntDef(CmdValue('--auto', '0'), 0);

  FClickName := CmdValue('--click', '');
  FClickDone := False;

  if HasCmd('--export-all') then
  begin
    FExportAll := True;
    FExportDir := CmdValue('--export-all', '');
    if FExportDir = '' then
      FExportDir := ExeDir;
  end;

  ParseSizeRequest;
end;

procedure TScriptOverviewHost.ParseSizeRequest;
var
  S: SystemString;
  N, W, H: Integer;
begin
  S := CmdValue('--size', '');
  if S = '' then
    Exit;
  N := Pos('x', LowerCase(S));
  if N <= 1 then
  begin
    Note('size ignored (expected wxh): ' + S);
    Exit;
  end;
  W := StrToIntDef(Copy(S, 1, N - 1), 0);
  H := StrToIntDef(Copy(S, N + 1, MaxInt), 0);
  if (W < 320) or (H < 240) then
  begin
    Note('size ignored (too small): ' + S);
    Exit;
  end;
  FSizeW := W;
  FSizeH := H;
  Note(SysUtils.Format('size asked=%dx%d (applied on show)', [W, H]));
end;

procedure TScriptOverviewHost.PreparePages(const ADataRoot: SystemString);
var
  I, Index: Integer;
begin
  FPages := BuildScriptPages(ADataRoot);
  for I := 0 to FPages.Count - 1 do
    { A page that fails to parse is kept: it shows its own error text, which is
      how the error and warning pages demonstrate the behaviour. }
    TScriptPage(FPages[I]).Prepare;

  { --page accepts either a 1-based index or a page id, because a snapshot
    script is easier to read with the id. }
  if FPageArg <> '' then
  begin
    Index := StrToIntDef(FPageArg, 0);
    if Index > 0 then
      FIndex := Index - 1
    else
    begin
      FIndex := 0;
      for I := 0 to FPages.Count - 1 do
        if SameText(TScriptPage(FPages[I]).Id, FPageArg) then
        begin
          FIndex := I;
          Break;
        end;
    end;
  end;
  if FIndex < 0 then
    FIndex := 0;
  if FIndex >= FPages.Count then
    FIndex := FPages.Count - 1;

  ApplyThemeToPages;
  SetPage(FIndex);
end;

function TScriptOverviewHost.Page: TScriptPage;
begin
  Result := TScriptPage(FPages[FIndex]);
end;

function TScriptOverviewHost.PageCount: Integer;
begin
  Result := FPages.Count;
end;

function TScriptOverviewHost.ActiveThemeName: SystemString;
begin
  { A page whose script carries "theme:" owns the palette it renders with, so
    the capture name and the log must follow the page, not the host. }
  Result := Page.ThemeName;
  if Result = '' then
    Result := DemoThemeName;
end;

function TScriptOverviewHost.ModeTag: SystemString;
begin
  if FMode = tsmHardware then
    Result := 'hardware'
  else
    Result := 'raster';
end;

procedure TScriptOverviewHost.ApplyThemeToPages;
var
  I: Integer;
begin
  for I := 0 to FPages.Count - 1 do
    TScriptPage(FPages[I]).ApplyTheme(DemoThemeName);
end;

procedure TScriptOverviewHost.SetPage(const AIndex: Integer);
begin
  if FPages.Count = 0 then
    Exit;
  FIndex := EnsureRange(AIndex, 0, FPages.Count - 1);
  FForm.Caption := SysUtils.Format('%s [%d/%d] [%s] - Z.DrawEngine.ScriptChart Demo',
    [Page.Title, FIndex + 1, PageCount, UpperCase(DemoThemeName)]);
  if FGL <> nil then
    FGL.InvalidateGL;
end;

procedure TScriptOverviewHost.StepPage(const ADelta: Integer);
var
  N: Integer;
begin
  N := PageCount;
  if N = 0 then
    Exit;
  SetPage((FIndex + ADelta + N) mod N);
  Note('page=' + Page.Id);
end;

procedure TScriptOverviewHost.CycleTheme(const ADelta: Integer);
begin
  if ADelta < 0 then
    CycleDemoTheme(-1)
  else
    CycleDemoTheme(1);
  { A theme switch re-applies the palette to every parsed object; pages that
    carry their own "theme:" statement keep it. }
  ApplyThemeToPages;
  SetPage(FIndex);
  Note('theme=' + DemoThemeName);
end;

procedure TScriptOverviewHost.SetMode(const Value: TScriptMode);
begin
  if FMode = Value then
    Exit;
  FMode := Value;
  Note('mode=' + ModeTag);
  FGL.InvalidateGL;
end;

{ ---------------------------- painting ------------------------------------- }

function TScriptOverviewHost.PointInRect(const R: TRectV2;
  const X, Y: Double): Boolean;
begin
  Result := (X >= R[0, 0]) and (X <= R[1, 0]) and
    (Y >= R[0, 1]) and (Y <= R[1, 1]);
end;

function TScriptOverviewHost.ContentRect(const W, H: Double): TRectV2;
begin
  Result := DemoRect(20, 104, W - 20, H - 36);
end;

procedure TScriptOverviewHost.DrawBackdrop(const D: TDrawEngine;
  const W, H: Double);
var
  X, Y: Double;
begin
  DemoFill(D, DemoRect(0, 0, W, H), DemoBg);

  { A restrained grid keeps the surface from reading as an empty bitmap; the
    alpha is low enough that it never competes with chart grid lines. }
  X := 0;
  while X < W do
  begin
    D.DrawLine(Vec2(X, 0), Vec2(X, H), DAlpha(DemoBorder, 0.13), 1);
    X := X + 80;
  end;
  Y := 0;
  while Y < H do
  begin
    D.DrawLine(Vec2(0, Y), Vec2(W, Y), DAlpha(DemoBorder, 0.13), 1);
    Y := Y + 80;
  end;

  DemoFill(D, DemoRect(0, 0, W, 84), DemoHeader);
  D.DrawLine(Vec2(0, 84), Vec2(W, 84), DAlpha(DemoAccent, 0.42), 1);
  DemoFill(D, DemoRect(0, 86, W, 88), DAlpha(DemoAccent, 0.16));
  DemoFill(D, DemoRect(0, 0, 5, 84), DemoAccent);
end;

procedure TScriptOverviewHost.DrawButton(const D: TDrawEngine;
  const R: TRectV2; const ACaption: SystemString;
  const AActive, AHot_: Boolean; const AAccent: TDEColor);
var
  Fill, Stroke, TextColor: TDEColor;
begin
  if AActive then
  begin
    Fill := DAlpha(AAccent, 0.20);
    Stroke := AAccent;
    TextColor := AAccent;
  end
  else if AHot_ then
  begin
    Fill := DemoPanelRaised;
    Stroke := DAlpha(AAccent, 0.70);
    TextColor := DemoMuted;
  end
  else
  begin
    Fill := DemoPanel;
    Stroke := DemoBorder;
    TextColor := DemoMuted;
  end;
  DemoFill(D, R, Fill);
  D.DrawBox(R, Stroke, 1.0);
  { Centred in the button box: DemoText already centres vertically, so a fixed
    offset would shift every caption down onto the border. }
  DemoText(D, R[0, 0] + 4, R[0, 1], R[1, 0] - R[0, 0] - 8,
    R[1, 1] - R[0, 1], ACaption, 9.0, TextColor, True);
end;

{ Width of a button caption plus padding, so the boxes size themselves and no
  label can be clipped by a hard coded width. }
function TScriptOverviewHost.ButtonWidth(const D: TDrawEngine;
  const ACaption: SystemString): Double;
begin
  Result := D.GetTextSize(ACaption, 9.0)[0] + 22;
end;

procedure TScriptOverviewHost.DrawHeader(const D: TDrawEngine; const W: Double);
var
  Right: Double;

  procedure Place(var ARect: TRectV2; const ACaption: SystemString;
    const Gap: Double; const Accent: TDEColor; const Active, Hot_: Boolean);
  begin
    ARect := DemoRect(Right - ButtonWidth(D, ACaption), 23, Right, 59);
    Right := ARect[0, 0] - Gap;
    DrawButton(D, ARect, ACaption, Active, Hot_, Accent);
  end;

begin
  DemoText(D, 24, 10, W - 760, 14,
    'Z.DRAWENGINE.SCRIPTCHART / LAZARUS FPC PORT', 9.0, DemoMuted, False);
  DemoText(D, 24, 24, W - 760, 30, Page.Title, 21.0, DemoInk, False);
  DemoText(D, 24, 55, W - 760, 20,
    SysUtils.Format('%d/%d  %s  ', [FIndex + 1, PageCount, Page.SubTitle]),
    10.0, DemoMuted, False);

  { Laid out right to left with measured widths, so a longer theme name simply
    pushes the row left instead of printing outside its box. }
  Right := W - 20;
  Place(FSnapRect, 'SNAP (S)', 6, DemoAmber, False, FHot = 4);
  Place(FAllRect, 'ALL (A)', 6, DemoAmber, False, FHot = 5);
  Place(FHardwareRect, 'HW (H)', 6, DemoGreen, FMode = tsmHardware, FHot = 3);
  Place(FRasterRect, 'RASTER (R)', 6, DemoAccent, FMode = tsmRaster, FHot = 2);
  Place(FThemeRect, 'THEME ' + UpperCase(DemoThemeName), 10, DemoViolet, True,
    FHot = 1);
  Place(FNextRect, 'NEXT', 6, DemoViolet, False, FHot = 7);
  Place(FPrevRect, 'PREV', 0, DemoViolet, False, FHot = 6);
end;

procedure TScriptOverviewHost.DrawFooter(const D: TDrawEngine;
  const W, H: Double);
var
  Status, PageTheme: SystemString;
  StatusColor: TDEColor;
begin
  DemoFill(D, DemoRect(0, H - 26, W, H), DemoHeader);
  D.DrawLine(Vec2(0, H - 26), Vec2(W, H - 26), DAlpha(DemoBorder, 0.60), 1);

  PageTheme := ActiveThemeName;
  { Separators are the pipe character again. The raster text engine used to
    drop any string carrying two or more pipes, because such a string was fed
    to the style-run parser and a run that failed to parse as a declaration
    aborted the whole layout - this status line rendered as nothing. The engine
    now draws a failed style run as literal text (X:\Render\Z.DrawEngine.pas),
    so the footer can use pipes as designed; that keeps this demo a live
    end-to-end check of the fix. }
  Status := SysUtils.Format('PAGE %d/%d %s   |   THEME %s   |   MODE %s   |   %d x %d   |   %s',
    [FIndex + 1, PageCount, Page.Id, UpperCase(PageTheme), ModeTag,
     Round(W), Round(H), Page.Metric]);
  Status := Status + SysUtils.Format('   |   parse %.1f ms   |   draw %.1f ms',
    [Page.ParseMS, FLastRenderMS]);
  if Page.WarningCount > 0 then
    Status := Status + SysUtils.Format('   |   %d warning(s)', [Page.WarningCount]);
  if FLastError <> '' then
  begin
    StatusColor := DemoPink;
    Status := 'ERROR: ' + FLastError + '   |   ' + Status;
  end
  else if FNotice <> '' then
  begin
    StatusColor := DemoAmber;
    Status := 'NOTE: ' + FNotice + '   /   ' + Status;
  end
  else
    StatusColor := DemoMuted;

  { The keyboard hint sits on its own lane: an 8.8 pt status line can run under
    the hint on a narrow window, so it is a separate text box, not a suffix. }
  DemoText(D, 24, H - 20, W - 500, 14, Status, 8.8, StatusColor, False);
  DemoText(D, W - 470, H - 20, 454, 14,
    'N/P PAGE   T THEME   R/H MODE   S SNAP   A ALL   ESC QUIT', 8.4,
    DAlpha(DemoMuted, 0.8), False);
end;

procedure TScriptOverviewHost.RenderAll(const D: TDrawEngine; const W, H: Double);
var
  T0: TDateTime;
begin
  D.ViewOptions := [];
  D.SetSize;
  DrawBackdrop(D, W, H);
  DrawHeader(D, W);

  FLastError := '';
  T0 := Now;
  try
    Page.Render(D, ContentRect(W, H));
  except
    on E: Exception do
      FLastError := E.ClassName + ': ' + E.Message;
  end;
  FLastRenderMS := MilliSecondsBetween(Now, T0);
  if Page.LastError <> '' then
    FLastError := Page.LastError;

  DrawFooter(D, W, H);
  D.Flush;
end;

procedure TScriptOverviewHost.PaintRaster(const W, H: Integer);
var
  D: TDrawEngine;
begin
  if (W < 8) or (H < 8) then
    Exit;
  FSoftRaster.SetSize(W, H, RColor(0, 0, 0));
  FSoft.SetWorkMemory(FSoftRaster);
  D := DrawPool(FSoftBind, FSoft);
  D.SetSize;
  D.ViewOptions := [];
  DrawBackdrop(D, W, H);
  DrawHeader(D, W);
  FLastError := '';
  try
    Page.Render(D, ContentRect(W, H));
  except
    on E: Exception do
      FLastError := E.ClassName + ': ' + E.Message;
  end;
  DrawFooter(D, W, H);
  D.Flush;
end;

procedure TScriptOverviewHost.PresentRaster(const W, H: Integer);
var
  D: TDrawEngine;
begin
  { Present the raster surface through the GL surface: the page geometry was
    rasterised by the CPU backend, so the two paths really differ. }
  D := FGL.Engine;
  D.FillBox(DemoRect(0, 0, W, H), DemoBg);
  D.DrawTile(FSoftRaster, DemoRect(0, 0, W, H), 1.0);
end;

procedure TScriptOverviewHost.Paint;
var
  D: TDrawEngine;
  W, H: Integer;
begin
  if FPages = nil then
    Exit;
  W := FGL.ClientWidth;
  H := FGL.ClientHeight;
  if (W < 8) or (H < 8) then
    Exit;

  try
    if FMode = tsmHardware then
    begin
      D := FGL.Engine;
      D.ViewOptions := [];
      D.FillBox(DemoRect(0, 0, W, H), DemoBg);
      FLastError := '';
      RenderAll(D, W, H);
    end
    else
    begin
      PaintRaster(W, H);
      PresentRaster(W, H);
    end;
  except
    on E: Exception do
    begin
      FLastError := 'paint failed: ' + E.Message;
      Note(FLastError);
    end;
  end;

  Inc(FFrameCount);
  ClickIfAsked;
  if (FAutoFrames > 0) and (FFrameCount >= FAutoFrames) and (not FClosePosted) then
  begin
    FClosePosted := True;
    { Closing inside a paint handler tears down the surface being painted, so
      the actual close is deferred to the next timer tick. }
    FTimer.Enabled := True;
  end;
end;

procedure TScriptOverviewHost.OnRender(Sender: TObject);
begin
  Paint;
end;

{ ---------------------------- interaction ---------------------------------- }

procedure TScriptOverviewHost.Hook;
begin
  FGL.OnRender := @OnRender;
  FGL.OnMouseDown := @OnMouseDown;
  FGL.OnMouseMove := @OnMouseMove;
  FForm.OnKeyDown := @OnKeyDown;
  FForm.OnCloseQuery := @OnCloseQuery;
  FForm.OnShow := @OnFormShow;
  FForm.KeyPreview := True;
  FForm.Constraints.MinWidth := cMinClientW;
  FForm.Constraints.MinHeight := cMinClientH;
end;

procedure TScriptOverviewHost.OnFormShow(Sender: TObject);
begin
  if FSizeApplied or ((FSizeW <= 0) or (FSizeH <= 0)) then
    Exit;
  FSizeApplied := True;
  FForm.ClientWidth := FSizeW;
  FForm.ClientHeight := FSizeH;
  Note(SysUtils.Format('size asked=%dx%d applied=%dx%d (min %dx%d)',
    [FSizeW, FSizeH, FForm.ClientWidth, FForm.ClientHeight, cMinClientW,
     cMinClientH]));
  FGL.InvalidateGL;
end;

procedure TScriptOverviewHost.Unhook;
begin
  if FForm = nil then
    Exit;
  FGL.OnRender := nil;
  FGL.OnMouseDown := nil;
  FGL.OnMouseMove := nil;
  FForm.OnKeyDown := nil;
  FForm.OnCloseQuery := nil;
  FForm.OnShow := nil;
end;

procedure TScriptOverviewHost.Press(const X, Y: Integer);
begin
  if PointInRect(FPrevRect, X, Y) then
    StepPage(-1)
  else if PointInRect(FNextRect, X, Y) then
    StepPage(1)
  else if PointInRect(FThemeRect, X, Y) then
    CycleTheme(1)
  else if PointInRect(FRasterRect, X, Y) then
    SetMode(tsmRaster)
  else if PointInRect(FHardwareRect, X, Y) then
    SetMode(tsmHardware)
  else if PointInRect(FSnapRect, X, Y) then
    SaveSnapshot(DefaultSnapshotName)
  else if PointInRect(FAllRect, X, Y) then
    SnapshotAll(ExeDir);
end;

procedure TScriptOverviewHost.ClickIfAsked;

  function Centre(const ARect: TRectV2; out CX, CY: Integer): Boolean;
  begin
    { Empty rectangles sit at the origin before the first footer is painted; a
      click on their centre would land in the window corner. }
    Result := ARect[1, 0] > ARect[0, 0];
    if Result then
    begin
      CX := Round((ARect[0, 0] + ARect[1, 0]) * 0.5);
      CY := Round((ARect[0, 1] + ARect[1, 1]) * 0.5);
    end;
  end;

var
  Key: SystemString;
  R: TRectV2;
  X, Y: Integer;
  Found: Boolean;
begin
  if FClickDone or (FClickName = '') or (FFrameCount <= 0) then
    Exit;
  FClickDone := True;
  Key := LowerCase(FClickName);
  Found := True;
  if (Key = 'theme') or (Key = 't') then
    R := FThemeRect
  else if (Key = 'raster') or (Key = 'r') then
    R := FRasterRect
  else if (Key = 'hardware') or (Key = 'hw') or (Key = 'h') then
    R := FHardwareRect
  else if (Key = 'snap') or (Key = 's') then
    R := FSnapRect
  else if (Key = 'all') or (Key = 'a') then
    R := FAllRect
  else if (Key = 'next') then
    R := FNextRect
  else if (Key = 'prev') then
    R := FPrevRect
  else
    Found := False;
  if (not Found) or (not Centre(R, X, Y)) then
  begin
    Note('click name=' + FClickName + ' unresolved');
    Exit;
  end;
  Note(SysUtils.Format('click name=%s at=%d,%d', [FClickName, X, Y]));
  Press(X, Y);
end;

procedure TScriptOverviewHost.OnMouseDown(Sender: TObject;
  Button: TMouseButton; Shift: TShiftState; X, Y: Integer);begin
  if Button <> mbLeft then
    Exit;
  Press(X, Y);
end;

procedure TScriptOverviewHost.OnMouseMove(Sender: TObject;
  Shift: TShiftState; X, Y: Integer);
var
  NewHot: Integer;
begin
  NewHot := 0;
  if PointInRect(FPrevRect, X, Y) then
    NewHot := 6
  else if PointInRect(FNextRect, X, Y) then
    NewHot := 7
  else if PointInRect(FThemeRect, X, Y) then
    NewHot := 1
  else if PointInRect(FRasterRect, X, Y) then
    NewHot := 2
  else if PointInRect(FHardwareRect, X, Y) then
    NewHot := 3
  else if PointInRect(FSnapRect, X, Y) then
    NewHot := 4
  else if PointInRect(FAllRect, X, Y) then
    NewHot := 5;
  if NewHot <> FHot then
  begin
    FHot := NewHot;
    FGL.InvalidateGL;
  end;
end;

procedure TScriptOverviewHost.OnKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  case Key of
    Ord('N'), VK_RIGHT:
      StepPage(1);
    Ord('P'), VK_LEFT:
      StepPage(-1);
    Ord('R'):
      SetMode(tsmRaster);
    Ord('H'):
      SetMode(tsmHardware);
    Ord('S'):
      begin
        SaveSnapshot(DefaultSnapshotName);
        Note('screenshot on demand');
      end;
    Ord('A'):
      SnapshotAll(ExeDir);
    Ord('T'):
      begin
        if ssShift in Shift then
          CycleTheme(-1)
        else
          CycleTheme(1);
      end;
    VK_ESCAPE:
      FForm.Close;
  end;
end;

procedure TScriptOverviewHost.OnTimer(Sender: TObject);
begin
  if FClosePosted then
  begin
    FTimer.Enabled := False;
    FForm.Close;
    Exit;
  end;
  if FExportAll then
  begin
    { The export runs once, after the window exists and the surface has a size:
      the raster snapshots need a real client rect. }
    FExportAll := False;
    FClosePosted := False;
    SnapshotAll(FExportDir);
    Note('export-all done: ' + FExportDir);
    FForm.Close;
    Exit;
  end;
  if FAutoFrames > 0 then
    FGL.InvalidateGL;
end;

procedure TScriptOverviewHost.OnCloseQuery(Sender: TObject;
  var CanClose: Boolean);
begin
  CanClose := True;
end;

{ ---------------------------- capture -------------------------------------- }

function TScriptOverviewHost.CaptureFileName(const ADir, AId, ATheme: SystemString;
  const AIndex: Integer): SystemString;
var
  N: SystemString;
begin
  { Two-digit page numbers so a directory listing sorts in reading order.
    Built by hand rather than with a zero-padded format: the string layer of
    this library accepts %d but not a width flag. }
  N := IntToStr(AIndex);
  if Length(N) < 2 then
    N := '0' + N;
  Result := IncludeTrailingPathDelimiter(ADir) + FExeBase + '_' + N + '_' +
    AId + '_' + ATheme + '.png';
end;

function TScriptOverviewHost.DefaultSnapshotName: SystemString;
begin
  Result := CaptureFileName(ExeDir, Page.Id,
    LowerCase(ActiveThemeName) + '_' + ModeTag, FIndex + 1);
end;

procedure TScriptOverviewHost.RenderRasterSnapshot(const FileName: SystemString);
var
  Raster: TMRaster;
  Presenter: TDrawEngine_Raster;
  Bind: TCore_Object;
  D: TDrawEngine;
  W, H: Integer;
begin
  W := Max(1, FGL.ClientWidth);
  H := Max(1, FGL.ClientHeight);
  Raster := NewRaster();
  try
    Raster.SetSize(W, H, RColor(0, 0, 0));
    Presenter := TDrawEngine_Raster.Create;
    Bind := TCore_Object.Create;
    try
      Presenter.SetWorkMemory(Raster);
      D := DrawPool(Bind, Presenter);
      D.SetSize;
      D.ViewOptions := [];
      DrawBackdrop(D, W, H);
      DrawHeader(D, W);
      FLastError := '';
      try
        Page.Render(D, ContentRect(W, H));
      except
        on E: Exception do
          FLastError := E.ClassName + ': ' + E.Message;
      end;
      if Page.LastError <> '' then
        FLastError := Page.LastError;
      DrawFooter(D, W, H);
      D.Flush;
      Raster.SaveToFile(FileName);
    finally
      Bind.Free;
      Presenter.Free;
    end;
  finally
    Raster.Free;
  end;
end;

procedure TScriptOverviewHost.WriteSnapshotLog(const AFileName, AThemeName,
  AModeName: SystemString);
var
  LogName, Status: SystemString;
  Lines: TStringList;
  I: Integer;
begin
  LogName := ChangeFileExt(AFileName, '.log');
  if FLastError = '' then
    Status := 'OK'
  else
    Status := 'ERROR';
  Lines := TStringList.Create;
  try
    Lines.LineBreak := #13#10;
    Lines.Add('PAGE=' + Page.Id);
    Lines.Add('INDEX=' + SysUtils.Format('%d/%d', [FIndex + 1, PageCount]));
    Lines.Add('TITLE=' + Page.Title);
    Lines.Add('KIND=' + Page.KindName);
    Lines.Add('THEME=' + LowerCase(AThemeName));
    Lines.Add('MODE=' + AModeName);
    Lines.Add('SIZE=' + IntToStr(FGL.ClientWidth) + 'x' + IntToStr(FGL.ClientHeight));
    Lines.Add('METRIC=' + Page.Metric);
    Lines.Add('PARSE_MS=' + FormatFloat('0.00', Page.ParseMS));
    Lines.Add('RENDER_MS=' + FormatFloat('0.0', FLastRenderMS));
    Lines.Add('WARNINGS=' + IntToStr(Page.WarningCount));
    for I := 0 to Min(Page.WarningCount, 6) - 1 do
      Lines.Add('WARN_' + IntToStr(I + 1) + '=' + Page.Warnings[I]);
    Lines.Add('STATUS=' + Status);
    Lines.Add('ERROR=' + FLastError);
    if FNotice <> '' then
      Lines.Add('NOTE=' + FNotice);
    Lines.Add('TYPES=' + Page.TypeList);
    Lines.Add('README=' + Page.ReadmeLine);
    WriteUtf8(LogName, Lines.Text);
  finally
    Lines.Free;
  end;
end;

procedure TScriptOverviewHost.SaveSnapshot(const FileName: SystemString);
var
  Actual, ThemeName: SystemString;
begin
  Actual := FileName;
  ForceDirectories(ExtractFileDir(Actual));
  ThemeName := ActiveThemeName;
  { Always through the raster path: a GL read-back can return the previous
    frame on a window that was just resized, while the CPU path renders the
    same page deterministically. }
  RenderRasterSnapshot(Actual);
  WriteSnapshotLog(Actual, ThemeName, ModeTag);
  Note('snapshot=' + ExtractFileName(Actual));
end;

procedure TScriptOverviewHost.SnapshotAll(const ADir: SystemString);
var
  I: Integer;
  FileName, ScriptCopy: SystemString;
  SavedIdx: Integer;
  SavedMode: TScriptMode;
begin
  SavedIdx := FIndex;
  { Every page is captured through the raster path regardless of the window
    mode, so a batch of captures is comparable. }
  SavedMode := FMode;
  FMode := tsmRaster;
  try
    ForceDirectories(ADir);
    for I := 0 to FPages.Count - 1 do
    begin
      FIndex := I;
      FileName := CaptureFileName(ADir, Page.Id, LowerCase(ActiveThemeName), I + 1);
      RenderRasterSnapshot(FileName);
      WriteSnapshotLog(FileName, ActiveThemeName, 'raster');
      { The exact text the page rendered, next to the image: a reader can
        compare the picture with the script without opening the executable. }
      ScriptCopy := Page.ScriptText;
      WriteUtf8(ChangeFileExt(FileName, '.script.txt'), ScriptCopy);
    end;
  finally
    FMode := SavedMode;
    FIndex := SavedIdx;
  end;
end;

procedure TScriptOverviewHost.WriteExitArtifacts;
var
  LogName: SystemString;
  I: Integer;
begin
  try
    RenderRasterSnapshot(FShotFile);
  except
    on E: Exception do
      FLastError := 'exit snapshot failed: ' + E.Message;
  end;

  LogName := FLogFile;
  FLog.Add('pages=' + IntToStr(PageCount));
  FLog.Add('page=' + Page.Id + ' (' + IntToStr(FIndex + 1) + '/' +
    IntToStr(PageCount) + ')');
  FLog.Add('title=' + Page.Title);
  FLog.Add('theme=' + LowerCase(ActiveThemeName));
  FLog.Add('mode=' + ModeTag);
  FLog.Add('size=' + IntToStr(FGL.ClientWidth) + 'x' + IntToStr(FGL.ClientHeight));
  FLog.Add('parse_ms=' + FormatFloat('0.00', Page.ParseMS));
  FLog.Add('warnings=' + IntToStr(Page.WarningCount));
  for I := 0 to Min(Page.WarningCount, 6) - 1 do
    FLog.Add('warn_' + IntToStr(I + 1) + '=' + Page.Warnings[I]);
  FLog.Add('error=' + FLastError);
  FLog.Add('screen=' + ExtractFileName(FShotFile));
  WriteUtf8(LogName, FLog.Text);
end;

procedure TScriptOverviewHost.Note(const S: SystemString);
begin
  FLog.Add(FormatDateTime('hh:nn:ss.zzz', Now) + '  ' + S);
end;

end.
