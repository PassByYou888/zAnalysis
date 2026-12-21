unit ScriptDemo.Host;

{ FMX host for the ScriptChart overview suite.

  The host owns the window, the two render paths, page navigation, theming and
  headless capture. A page owns only its script.

  Two render paths, identical page code:
    * Raster   - TDrawEngine_Raster into a TMRaster, then the finished bitmap
                 is presented on the FMX surface. Deterministic, and the path
                 used for every snapshot.
    * Hardware - TDrawEngineInterface_FMX drawing into the FMX canvas.

  Command line:
    --page <n|id>        open on that page (1-based index or page id)
    --theme <name>       initial theme preset
    --mode raster|hardware
    --snapshot <file>    render the current page once, write PNG + .log, exit
    --snapshot-all <dir> render every page once, write PNG + .log per page, exit

  Both snapshot modes are driven by the program itself: no external screen
  capture, no user interaction. }

interface

uses
  System.SysUtils, System.Classes, System.Math, System.Diagnostics,
  System.IOUtils, System.UITypes, System.Types, System.Generics.Collections,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Graphics, FMX.Objects,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.DrawEngine.FMX,
  ChartDemo.Common,
  ScriptDemo.Page,
  ScriptDemo.Pages;

type
  TDemoRenderMode = (drmRaster, drmHardware);

  TScriptDemoHost = class
  private
    FForm: TForm;
    FPaint: TPaintBox;
    FPages: TObjectList<TScriptPage>;
    FPageIndex: Integer;
    FIntf: TDrawEngineInterface_FMX;
    FMode: TDemoRenderMode;
    FRaster: TMRaster;
    FBitmap: TBitmap;
    FTimer: TTimer;
    FSnapshotFile: SystemString;
    FSnapshotAllDir: SystemString;
    FPageArg: SystemString;
    FClosed: Boolean;
    FAutoCapture: Boolean;
    FLastError: SystemString;
    FNotice: SystemString;
    FRenderMS: Double;
    FHotTarget: Integer;
    FPrevRect: TRectV2;
    FNextRect: TRectV2;
    FRasterRect: TRectV2;
    FHardwareRect: TRectV2;
    FSnapshotRect: TRectV2;
    FExportRect: TRectV2;
    FThemeRect: TRectV2;
    procedure PaintBoxPaint(Sender: TObject; Canvas: TCanvas);
    procedure PaintBoxMouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Single);
    procedure PaintBoxMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Single);
    procedure PaintBoxMouseLeave(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word; var KeyChar: WideChar;
      Shift: TShiftState);
    procedure CaptureTimer(Sender: TObject);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
    procedure WriteExitArtifacts;
    procedure ParseArguments;
    procedure PreparePages(const ADataRoot: SystemString);
    function Page: TScriptPage;
    function PageCount: Integer;
    function ActiveThemeName: SystemString;
    procedure SetPage(const AIndex: Integer);
    procedure StepPage(const ADelta: Integer);
    procedure CycleTheme(const ADelta: Integer);
    procedure ApplyThemeToPages;
    function ContentRect(const W, H: Double): TRectV2;
    procedure DrawBackdrop(const D: TDrawEngine; const W, H: Double);
    procedure DrawHeader(const D: TDrawEngine; const W: Double);
    procedure DrawFooter(const D: TDrawEngine; const W, H: Double);
    procedure DrawButton(const D: TDrawEngine; const R: TRectV2;
      const ACaption: SystemString; const AActive, AHot: Boolean;
      const AAccent: TDEColor);
    function ButtonWidth(const D: TDrawEngine;
      const ACaption: SystemString): Double;
    procedure RenderAll(const D: TDrawEngine; const W, H: Double);
    procedure RenderRasterSnapshot(const FileName: SystemString);
    procedure WriteSnapshotLog(const AFileName, AThemeName, AModeName: SystemString);
    procedure SaveSnapshot(const FileName: SystemString);
    procedure SnapshotAll(const ADir: SystemString);
    procedure SetMode(const Value: TDemoRenderMode);
    function PointInRect(const R: TRectV2; const X, Y: Double): Boolean;
    function DefaultSnapshotName: SystemString;
    function ThemeTag: SystemString;
    function ModeTag: SystemString;
  public
    constructor Create(const AForm: TForm);
    destructor Destroy; override;
    property Pages: TObjectList<TScriptPage> read FPages;
    property Mode: TDemoRenderMode read FMode;
    property LastError: SystemString read FLastError;
  end;

  implementation

const
  CaptureDelayMS = 900;

{ Base name of the executable without extension. Every file this demo writes is
  prefixed with it, and every file it reads lives next to the executable, so the
  whole folder can be copied anywhere and still run. }
function ExeTag: SystemString;
begin
  Result := ChangeFileExt(ExtractFileName(ParamStr(0)), '');
end;

{ Directory of the executable, always with a trailing separator. }
function ExeDir: SystemString;
begin
  Result := ExtractFilePath(ParamStr(0));
end;

{ Builds "<dir>\<exe>_<nn>_<id>_<theme>.png". Padding is done here rather than
  with a format specifier: the string layer of this library has its own Format
  that accepts %d and %s but not a width or zero-pad flag, and an unsupported
  flag quietly produced " 1_" instead of "01_". }
function CaptureFileName(const ADir, AId, ATheme: SystemString;
  const AIndex: Integer): SystemString;
var
  N: SystemString;
begin
  N := IntToStr(AIndex);
  if Length(N) < 2 then
    N := '0' + N;
  Result := System.IOUtils.TPath.Combine(ADir,
    ExeTag + '_' + N + '_' + AId + '_' + ATheme + '.png');
end;

constructor TScriptDemoHost.Create(const AForm: TForm);
begin
  inherited Create;
  FForm := AForm;
  FMode := drmRaster;
  FClosed := False;
  FAutoCapture := False;
  FHotTarget := 0;
  FLastError := '';
  FRenderMS := 0;
  FPageIndex := 0;
  FSnapshotFile := '';
  FSnapshotAllDir := '';

  ParseArguments;

  { Every page is parsed once at startup. Parsing is cheap (a chart document
    with twenty rows parses in tens of microseconds) and it means a theme
    switch or a page switch never touches the script. }
  PreparePages(ExtractFilePath(ParamStr(0)));

  FPaint := TPaintBox.Create(FForm);
  FPaint.Parent := FForm;
  FPaint.Align := TAlignLayout.Client;
  FPaint.OnPaint := PaintBoxPaint;
  FPaint.OnMouseDown := PaintBoxMouseDown;
  FPaint.OnMouseMove := PaintBoxMouseMove;
  FPaint.OnMouseLeave := PaintBoxMouseLeave;
  FForm.OnKeyDown := FormKeyDown;
  FForm.OnClose := FormClose;

  FIntf := TDrawEngineInterface_FMX.Create;

  ApplyThemeToPages;
  FForm.Caption := Format('%s [%d/%d] [%s] - Z.DrawEngine.ScriptChart Demo',
    [Page.Title, FPageIndex + 1, PageCount, UpperCase(DemoThemeName)]);

  if (FSnapshotFile <> '') or (FSnapshotAllDir <> '') then
  begin
    FAutoCapture := True;
    FTimer := TTimer.Create(FForm);
    FTimer.Interval := CaptureDelayMS;
    FTimer.OnTimer := CaptureTimer;
    FTimer.Enabled := True;
  end;
end;

destructor TScriptDemoHost.Destroy;
begin
  if FTimer <> nil then
  begin
    FTimer.Enabled := False;
    FTimer.Free;
  end;
  if FForm <> nil then
    FForm.OnKeyDown := nil;
  if FPaint <> nil then
  begin
    FPaint.OnPaint := nil;
    FPaint.OnMouseDown := nil;
    FPaint.OnMouseMove := nil;
    FPaint.OnMouseLeave := nil;
    FPaint.Parent := nil;
    FPaint.Free;
  end;
  FreeAndNil(FIntf);
  FreeAndNil(FRaster);
  FreeAndNil(FBitmap);
  FreeAndNil(FPages);
  inherited Destroy;
end;

procedure TScriptDemoHost.ParseArguments;
var
  I: Integer;
begin
  { ParamCount excludes the executable. Each option is a name/value pair, so
    the loop stops one short of the last index. }
  I := 1;
  while I < ParamCount do
  begin
    if SameText(ParamStr(I), '--snapshot') then
      FSnapshotFile := ParamStr(I + 1)
    else if SameText(ParamStr(I), '--snapshot-all') then
      FSnapshotAllDir := ParamStr(I + 1)
    else if SameText(ParamStr(I), '--mode') then
    begin
      if SameText(ParamStr(I + 1), 'hardware') then
        FMode := drmHardware
      else
        FMode := drmRaster;
    end
    else if SameText(ParamStr(I), '--theme') then
    begin
      { SetDemoTheme falls back to the first theme on an unknown name, so a
        typo used to render a different palette with no trace of it. Say so
        instead, and keep the fallback so the demo still starts. }
      if not DemoHasTheme(ParamStr(I + 1)) then
        FNotice := 'unknown theme "' + ParamStr(I + 1) + '"; valid: ' +
          DemoThemeNames;
      SetDemoTheme(ParamStr(I + 1));
    end
    else if SameText(ParamStr(I), '--page') then
      FPageArg := ParamStr(I + 1);
    Inc(I, 2);
  end;
end;

procedure TScriptDemoHost.PreparePages(const ADataRoot: SystemString);
var
  I, Index: Integer;
begin
  { The catalogue's one on-disk document lives next to the executable, like
    every other file this suite reads or writes. }
  FPages := BuildScriptPages(ADataRoot);
  for I := 0 to FPages.Count - 1 do
    { A page that fails to parse is kept: it shows its own error text, which is
      how the error and warning pages demonstrate the behaviour. }
    FPages[I].Prepare;

  { --page accepts either a 1-based index or a page id, because a snapshot
    script is easier to read with the id. }
  if FPageArg <> '' then
  begin
    Index := StrToIntDef(FPageArg, 0);
    if Index > 0 then
      FPageIndex := Index - 1
    else
    begin
      FPageIndex := 0;
      for I := 0 to FPages.Count - 1 do
        if SameText(FPages[I].Id, FPageArg) then
        begin
          FPageIndex := I;
          Break;
        end;
    end;
  end;
  if FPageIndex < 0 then
    FPageIndex := 0;
  if FPageIndex >= FPages.Count then
    FPageIndex := FPages.Count - 1;
end;

function TScriptDemoHost.Page: TScriptPage;
begin
  Result := FPages[FPageIndex];
end;

function TScriptDemoHost.PageCount: Integer;
begin
  Result := FPages.Count;
end;

procedure TScriptDemoHost.ApplyThemeToPages;
var
  I: Integer;
begin
  for I := 0 to FPages.Count - 1 do
    FPages[I].ApplyTheme(DemoThemeName);
end;

procedure TScriptDemoHost.SetPage(const AIndex: Integer);
begin
  if FPages.Count = 0 then
    Exit;
  FPageIndex := EnsureRange(AIndex, 0, FPages.Count - 1);
  FForm.Caption := Format('%s [%d/%d] [%s] - Z.DrawEngine.ScriptChart Demo',
    [Page.Title, FPageIndex + 1, PageCount, UpperCase(DemoThemeName)]);
  if FPaint <> nil then
    FPaint.Repaint;
end;

procedure TScriptDemoHost.StepPage(const ADelta: Integer);
var
  N: Integer;
begin
  N := PageCount;
  if N = 0 then
    Exit;
  SetPage((FPageIndex + ADelta + N) mod N);
end;

procedure TScriptDemoHost.CycleTheme(const ADelta: Integer);
begin
  if ADelta < 0 then
    CycleDemoTheme(-1)
  else
    CycleDemoTheme(1);
  { A theme switch re-applies the preset to every parsed object; pages that
    carry their own "theme:" statement keep it (see TScriptPage.ApplyTheme). }
  ApplyThemeToPages;
  SetPage(FPageIndex);
end;

function TScriptDemoHost.PointInRect(const R: TRectV2; const X, Y: Double): Boolean;
begin
  Result := (X >= R[0, 0]) and (X <= R[1, 0]) and
    (Y >= R[0, 1]) and (Y <= R[1, 1]);
end;

function TScriptDemoHost.ContentRect(const W, H: Double): TRectV2;
begin
  Result := DemoRect(20, 104, W - 20, H - 36);
end;

function TScriptDemoHost.ThemeTag: SystemString;
begin
  Result := UpperCase(DemoThemeName);
end;

function TScriptDemoHost.ModeTag: SystemString;
begin
  if FMode = drmHardware then
    Result := 'hardware'
  else
    Result := 'raster';
end;

function TScriptDemoHost.DefaultSnapshotName: SystemString;
begin
  { Captures land next to the executable, prefixed with its name: the demo is
    self contained, so a copy of the folder is a complete run. }
  Result := CaptureFileName(ExeDir, Page.Id,
    LowerCase(ActiveThemeName) + '_' + ModeTag, FPageIndex + 1);
end;

function TScriptDemoHost.ActiveThemeName: SystemString;
begin
  { A page whose script carries "theme:" owns the palette it renders with, so
    the capture name and the log must follow the page, not the host: the two
    used to disagree for exactly that page. }
  Result := Page.ThemeName;
  if Result = '' then
    Result := DemoThemeName;
end;

procedure TScriptDemoHost.SetMode(const Value: TDemoRenderMode);
begin
  if FMode = Value then
    Exit;
  FMode := Value;
  if FPaint <> nil then
    FPaint.Repaint;
end;

procedure TScriptDemoHost.DrawBackdrop(const D: TDrawEngine; const W, H: Double);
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

procedure TScriptDemoHost.DrawButton(const D: TDrawEngine; const R: TRectV2;
  const ACaption: SystemString; const AActive, AHot: Boolean;
  const AAccent: TDEColor);
var
  Fill, Stroke, TextColor: TDEColor;
begin
  if AActive then
  begin
    Fill := DAlpha(AAccent, 0.20);
    Stroke := AAccent;
    TextColor := AAccent;
  end
  else if AHot then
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
  { Centred in the button box, not offset from its top edge: DemoText already
    centres vertically, so a fixed +9 shifted every caption down onto the
    border. }
  DemoText(D, R[0, 0] + 4, R[0, 1], R[1, 0] - R[0, 0] - 8,
    R[1, 1] - R[0, 1], ACaption, 9.0, TextColor, True);
end;

{ Width of a button caption plus padding, so the boxes size themselves and no
  label can be clipped by a hard coded width. }
function TScriptDemoHost.ButtonWidth(const D: TDrawEngine;
  const ACaption: SystemString): Double;
var
  S: TVec2;
begin
  S := D.GetTextSize(ACaption, 9.0);
  Result := S[0] + 22;
end;

procedure TScriptDemoHost.DrawHeader(const D: TDrawEngine; const W: Double);
var
  Right: Double;

  procedure Place(var ARect: TRectV2; const ACaption: SystemString;
    const Gap: Double; const Accent: TDEColor; const Active, Hot: Boolean);
  begin
    ARect := DemoRect(Right - ButtonWidth(D, ACaption), 23, Right, 59);
    Right := ARect[0, 0] - Gap;
    DrawButton(D, ARect, ACaption, Active, Hot, Accent);
  end;

begin
  DemoText(D, 24, 10, W - 620, 14,
    'Z.DRAWENGINE.SCRIPTCHART / DELPHI FMX DEMO', 9.0, DemoMuted, False);
  DemoText(D, 24, 24, W - 620, 30, Page.Title, 21.0, DemoInk, False);
  DemoText(D, 24, 55, W - 620, 20,
    Format('%d/%d  %s  ', [FPageIndex + 1, PageCount, Page.SubTitle]),
    10.0, DemoMuted, False);

  { Laid out right to left with measured widths, so a longer theme name simply
    pushes the row left instead of printing outside its box. }
  Right := W - 20;
  Place(FSnapshotRect, 'SNAP (S)', 6, DemoAmber, False, FHotTarget = 4);
  Place(FExportRect, 'EXPORT ALL (A)', 6, DemoAmber, False, FHotTarget = 5);
  Place(FHardwareRect, 'HARDWARE (H)', 6, DemoGreen, FMode = drmHardware,
    FHotTarget = 3);
  Place(FRasterRect, 'RASTER (R)', 6, DemoAccent, FMode = drmRaster,
    FHotTarget = 2);
  Place(FThemeRect, 'THEME ' + UpperCase(ThemeTag), 10, DemoViolet, True,
    FHotTarget = 1);
  Place(FNextRect, 'NEXT', 6, DemoViolet, False, FHotTarget = 7);
  Place(FPrevRect, 'PREV', 0, DemoViolet, False, FHotTarget = 6);
end;

procedure TScriptDemoHost.DrawFooter(const D: TDrawEngine; const W, H: Double);
var
  Status, PageTheme: SystemString;
  StatusColor: TDEColor;
begin
  DemoFill(D, DemoRect(0, H - 26, W, H), DemoHeader);
  D.DrawLine(Vec2(0, H - 26), Vec2(W, H - 26), DAlpha(DemoBorder, 0.60), 1);

  PageTheme := ActiveThemeName;

  { Timings are wall clock, so printing them would make two captures of the
    same page differ by one antialiased digit and break any byte comparison.
    While a capture is in flight the footer says so instead, and the numbers
    go to the .log next to the image. }
  Status := Format('PAGE %d/%d %s   |   THEME %s   |   MODE %s   |   %d x %d   |   %s',
    [FPageIndex + 1, PageCount, Page.Id, UpperCase(PageTheme), ModeTag,
     Round(W), Round(H), Page.Metric]);
  if FAutoCapture then
    Status := Status + '   |   parse/draw: see .log'
  else
    Status := Status + Format('   |   parse %.1f ms   |   draw %.1f ms',
      [Page.ParseMS, FRenderMS]);
  if Page.WarningCount > 0 then
    Status := Status + Format('   |   %d warning(s)', [Page.WarningCount]);
  if FLastError <> '' then
  begin
    StatusColor := DemoPink;
    Status := 'ERROR: ' + FLastError + '   |   ' + Status;
  end
  else if FNotice <> '' then
  begin
    StatusColor := DemoAmber;
    Status := 'NOTE: ' + FNotice + '   |   ' + Status;
  end
  else
    StatusColor := DemoMuted;

  DemoText(D, 24, H - 20, W - 420, 14, Status, 8.8, StatusColor, False);
  DemoText(D, W - 388, H - 20, 372, 14,
    '< > PAGE   T THEME   R/H MODE   S SNAP   A ALL   ESC QUIT', 8.4,
    DAlpha(DemoMuted, 0.8), False);
end;

procedure TScriptDemoHost.RenderAll(const D: TDrawEngine; const W, H: Double);
var
  Stopwatch: TStopwatch;
begin
  D.ViewOptions := [];
  D.SetDrawBounds(W, H);
  DrawBackdrop(D, W, H);
  DrawHeader(D, W);

  FLastError := '';
  Stopwatch := TStopwatch.StartNew;
  try
    Page.Render(D, ContentRect(W, H));
  except
    on E: Exception do
      FLastError := E.ClassName + ': ' + E.Message;
  end;
  Stopwatch.Stop;
  FRenderMS := Stopwatch.Elapsed.TotalMilliseconds;
  if Page.LastError <> '' then
    FLastError := Page.LastError;

  DrawFooter(D, W, H);
  D.Flush;
end;

procedure TScriptDemoHost.PaintBoxPaint(Sender: TObject; Canvas: TCanvas);
var
  W, H: Integer;
  Presenter: TDrawEngine_Raster;
  D: TDrawEngine;
begin
  if (FPaint = nil) or (Canvas = nil) then
    Exit;
  W := Max(1, Round(FPaint.Width));
  H := Max(1, Round(FPaint.Height));

  if FMode = drmHardware then
  begin
    FIntf.SetSurface(Canvas, FPaint);
    D := DrawPool(FPaint, FIntf);
    RenderAll(D, W, H);
    Exit;
  end;

  FRaster.Free;
  FRaster := NewRaster();
  FRaster.SetSize(W, H, RColor(14, 18, 26, 255));
  Presenter := TDrawEngine_Raster.Create;
  try
    Presenter.SetWorkMemory(FRaster);
    D := Presenter.Engine;
    RenderAll(D, W, H);
    FBitmap.Free;
    FBitmap := TBitmap.Create;
    MemoryBitmapToBitmap(FRaster, FBitmap);
    Canvas.DrawBitmap(FBitmap, RectF(0, 0, FBitmap.Width, FBitmap.Height),
      RectF(0, 0, W, H), 1.0, False);
  finally
    Presenter.Free;
  end;
end;

procedure TScriptDemoHost.PaintBoxMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Single);
begin
  if Button <> TMouseButton.mbLeft then
    Exit;
  if PointInRect(FPrevRect, X, Y) then
    StepPage(-1)
  else if PointInRect(FNextRect, X, Y) then
    StepPage(1)
  else if PointInRect(FThemeRect, X, Y) then
    CycleTheme(1)
  else if PointInRect(FRasterRect, X, Y) then
    SetMode(drmRaster)
  else if PointInRect(FHardwareRect, X, Y) then
    SetMode(drmHardware)
  else if PointInRect(FSnapshotRect, X, Y) then
    SaveSnapshot(DefaultSnapshotName)
  else if PointInRect(FExportRect, X, Y) then
    SnapshotAll(ExeDir);
end;

procedure TScriptDemoHost.PaintBoxMouseMove(Sender: TObject; Shift: TShiftState;
  X, Y: Single);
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
  else if PointInRect(FSnapshotRect, X, Y) then
    NewHot := 4
  else if PointInRect(FExportRect, X, Y) then
    NewHot := 5;
  if NewHot <> FHotTarget then
  begin
    FHotTarget := NewHot;
    FPaint.Repaint;
  end;
end;

procedure TScriptDemoHost.PaintBoxMouseLeave(Sender: TObject);
begin
  if FHotTarget <> 0 then
  begin
    FHotTarget := 0;
    FPaint.Repaint;
  end;
end;

procedure TScriptDemoHost.FormKeyDown(Sender: TObject; var Key: Word;
  var KeyChar: WideChar; Shift: TShiftState);
begin
  case KeyChar of
    'n', 'N', '.', '>':
      StepPage(1);
    'p', 'P', ',', '<':
      StepPage(-1);
    'r', 'R':
      SetMode(drmRaster);
    'h', 'H':
      SetMode(drmHardware);
    's', 'S':
      SaveSnapshot(DefaultSnapshotName);
    'a', 'A':
      SnapshotAll(ExeDir);
    't', 'T':
      if ssShift in Shift then
        CycleTheme(-1)
      else
        CycleTheme(1);
    #27:
      FForm.Close;
  end;
end;

procedure TScriptDemoHost.RenderRasterSnapshot(const FileName: SystemString);
var
  Raster: TMRaster;
  Presenter: TDrawEngine_Raster;
  D: TDrawEngine;
  W, H: Integer;
begin
  W := Max(1, Round(FPaint.Width));
  H := Max(1, Round(FPaint.Height));
  Raster := NewRaster();
  Raster.SetSize(W, H,
    RColor(Round(DemoBg[0] * 255), Round(DemoBg[1] * 255),
      Round(DemoBg[2] * 255), 255));
  Presenter := TDrawEngine_Raster.Create;
  try
    Presenter.SetWorkMemory(Raster);
    D := Presenter.Engine;
    RenderAll(D, W, H);
    Raster.SaveToFile(FileName);
  finally
    Presenter.Free;
    Raster.Free;
  end;
end;

procedure TScriptDemoHost.WriteSnapshotLog(const AFileName, AThemeName,
  AModeName: SystemString);
var
  LogName, Status: SystemString;
  Lines: TStringBuilder;
  I: Integer;
begin
  LogName := ChangeFileExt(AFileName, '.log');
  if FLastError = '' then
    Status := 'OK'
  else
    Status := 'ERROR';
  Lines := TStringBuilder.Create;
  try
    Lines.AppendLine('PAGE=' + Page.Id);
    Lines.AppendLine('INDEX=' + Format('%d/%d', [FPageIndex + 1, PageCount]));
    Lines.AppendLine('TITLE=' + Page.Title);
    Lines.AppendLine('KIND=' + Page.KindName);
    Lines.AppendLine('THEME=' + LowerCase(AThemeName));
    Lines.AppendLine('MODE=' + AModeName);
    Lines.AppendLine('SIZE=' + IntToStr(Round(FPaint.Width)) + 'x' +
      IntToStr(Round(FPaint.Height)));
    Lines.AppendLine('METRIC=' + Page.Metric);
    Lines.AppendLine('PARSE_MS=' + FormatFloat('0.00', Page.ParseMS));
    Lines.AppendLine('RENDER_MS=' + FormatFloat('0.0', FRenderMS));
    Lines.AppendLine('WARNINGS=' + IntToStr(Page.WarningCount));
    for I := 0 to Min(Page.WarningCount, 6) - 1 do
      Lines.AppendLine('WARN_' + IntToStr(I + 1) + '=' + Page.Warnings[I]);
    Lines.AppendLine('STATUS=' + Status);
    Lines.AppendLine('ERROR=' + FLastError);
    if FNotice <> '' then
      Lines.AppendLine('NOTE=' + FNotice);
    Lines.AppendLine('TYPES=' + Page.TypeList);
    Lines.AppendLine('README=' + Page.ReadmeLine);
    TFile.WriteAllText(LogName, Lines.ToString, TEncoding.UTF8);
  finally
    Lines.Free;
  end;
end;

procedure TScriptDemoHost.SaveSnapshot(const FileName: SystemString);
var
  Bmp: TBitmap;
  Actual, ThemeName: SystemString;
begin
  Actual := System.IOUtils.TPath.GetFullPath(FileName);
  ForceDirectories(ExtractFileDir(Actual));
  ThemeName := ActiveThemeName;
  if FMode = drmHardware then
  begin
    { TControl.MakeScreenshot paints into an offscreen bitmap; it is initiated
      by the program, never by an external capture tool. }
    Bmp := FPaint.MakeScreenshot;
    try
      Bmp.SaveToFile(Actual);
    finally
      Bmp.Free;
    end;
  end
  else
    RenderRasterSnapshot(Actual);
  WriteSnapshotLog(Actual, ThemeName, ModeTag);
end;

procedure TScriptDemoHost.SnapshotAll(const ADir: SystemString);
var
  I: Integer;
  FileName: SystemString;
  SavedMode: TDemoRenderMode;
  SavedIndex: Integer;
begin
  SavedIndex := FPageIndex;
  { Every page is captured through the raster path regardless of the window
    mode, so a batch of captures is byte-comparable. }
  SavedMode := FMode;
  FMode := drmRaster;
  try
    ForceDirectories(ADir);
    for I := 0 to FPages.Count - 1 do
    begin
      FPageIndex := I;
      FileName := CaptureFileName(ADir, Page.Id, LowerCase(ActiveThemeName),
        I + 1);
      RenderRasterSnapshot(FileName);
      WriteSnapshotLog(FileName, ActiveThemeName, 'raster');
      { The exact text the page rendered, next to the image: a reader can
        compare the picture with the script without opening the executable. }
      TFile.WriteAllText(ChangeFileExt(FileName, '.script.txt'),
        Page.ScriptText, TEncoding.UTF8);
    end;
  finally
    FMode := SavedMode;
    FPageIndex := SavedIndex;
  end;
end;

procedure TScriptDemoHost.CaptureTimer(Sender: TObject);
begin
  if FClosed then
    Exit;
  FClosed := True;
  FTimer.Enabled := False;
  if FSnapshotAllDir <> '' then
    SnapshotAll(FSnapshotAllDir)
  else
    SaveSnapshot(FSnapshotFile);
  { A headless run leaves the same two artifacts an interactive run leaves, so
    the batch output and the exit output follow one convention. }
  WriteExitArtifacts;
  Application.Terminate;
end;

procedure TScriptDemoHost.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  { A headless run has already written its captures and its exit artifacts. }
  if not FAutoCapture then
    WriteExitArtifacts;
end;

procedure TScriptDemoHost.WriteExitArtifacts;
var
  Shot, LogName: SystemString;
  Lines: TStringBuilder;
  I: Integer;
begin
  Shot := System.IOUtils.TPath.Combine(ExeDir, ExeTag + '_screen.png');
  try
    RenderRasterSnapshot(Shot);
  except
    on E: Exception do
      FLastError := 'exit snapshot failed: ' + E.Message;
  end;

  LogName := System.IOUtils.TPath.Combine(ExeDir, ExeTag + '_run.log');
  Lines := TStringBuilder.Create;
  try
    Lines.AppendLine('exe=' + ExtractFileName(ParamStr(0)));
    Lines.AppendLine('pages=' + IntToStr(PageCount));
    Lines.AppendLine('page=' + Page.Id + ' (' + IntToStr(FPageIndex + 1) +
      '/' + IntToStr(PageCount) + ')');
    Lines.AppendLine('title=' + Page.Title);
    Lines.AppendLine('theme=' + LowerCase(ActiveThemeName));
    Lines.AppendLine('mode=' + ModeTag);
    Lines.AppendLine('size=' + IntToStr(Round(FPaint.Width)) + 'x' +
      IntToStr(Round(FPaint.Height)));
    Lines.AppendLine('parse_ms=' + FormatFloat('0.00', Page.ParseMS));
    Lines.AppendLine('render_ms=' + FormatFloat('0.0', FRenderMS));
    Lines.AppendLine('warnings=' + IntToStr(Page.WarningCount));
    for I := 0 to Min(Page.WarningCount, 6) - 1 do
      Lines.AppendLine('warn_' + IntToStr(I + 1) + '=' + Page.Warnings[I]);
    Lines.AppendLine('error=' + FLastError);
    Lines.AppendLine('screen=' + ExtractFileName(Shot));
    TFile.WriteAllText(LogName, Lines.ToString, TEncoding.UTF8);
  finally
    Lines.Free;
  end;
end;

end.
