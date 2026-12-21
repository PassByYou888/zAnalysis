unit ChartDemo.Host;

{ Window host for the Chart_Demo suite.

  Responsibilities, kept out of the pages:
    * bind a TDemoPage to an FMX form and paint it every frame;
    * offer the two render paths the suite documents, R = software raster
      surface (TDrawEngine_Raster into a TMRaster) and H = hardware FMX canvas
      (TDrawEngineInterface_FMX);
    * keyboard: T / Shift+T theme, R / H renderer, S screenshot, Esc close;
    * the same five actions as visible footer buttons (THEME, RASTER,
      HARDWARE, SNAP, CLOSE) with hover feedback, because a demo a reader
      cannot drive without knowing the keys is a demo that reads as broken;
    * every file the demo touches lives next to the executable and carries the
      executable name as its prefix:
        <exe>_data.json    startup data, created on first run
        <exe>_run.log      run log, written on exit
        <exe>_screen.png   screenshot, written on exit (and on S)
    * a small command line so the suite can be verified without a human:
        --auto=<frames>   close after N painted frames
        --mode=raster|hardware
        --theme=<name>
        --no-shot         skip the exit screenshot

  The host never writes an absolute path and never reads outside the executable
  directory, so copying the exe plus its data file to any folder keeps it
  working. }


interface

uses
  System.SysUtils, System.Classes, System.Math, System.DateUtils, System.Types, System.UITypes,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Graphics, FMX.Surfaces,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.DrawEngine, Z.MemoryRaster,
  Z.DrawEngine.FMX,
  ChartDemo.Common;

type
  TChartDemoMode = (cdmRaster, cdmHardware);

  TChartDemoHost = class(TObject)
  private
    FForm: TForm;
    FPage: TDemoPage;
    FHW: TDrawEngineInterface_FMX;
    FSoft: TDrawEngine_Raster;
    FSoftRaster: TMRaster;
    FSoftBind: TCore_Object;
    FTimer: TTimer;
    FMode: TChartDemoMode;
    FExeBase: SystemString;
    FDataFile: SystemString;
    FLogFile: SystemString;
    FShotFile: SystemString;
    FLog: TStringList;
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
    FClickDone: Boolean;
    { Clickable footer buttons. The rectangles are produced by the same routine
      that paints them, so a caption can never drift away from its hit area. }
    FThemeBtn: TRectV2;
    FRasterBtn: TRectV2;
    FHardwareBtn: TRectV2;
    FSnapBtn: TRectV2;
    FCloseBtn: TRectV2;
    FHot: Integer;
    procedure Hook;
    procedure Unhook;
    procedure OnFormPaint(Sender: TObject; Canvas: TCanvas; const ARect: TRectF);
    procedure OnFormKeyDown(Sender: TObject; var Key: Word; var KeyChar: WideChar;
      Shift: TShiftState);
    procedure OnFormResize(Sender: TObject);
    procedure OnFormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure OnFormMouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Single);
    procedure OnFormMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Single);
    procedure OnTimer(Sender: TObject);
    procedure ApplyMode(const AMode: TChartDemoMode);
    procedure CycleTheme(const ADelta: Integer);
    procedure DrawFooter(const D: TDrawEngine; const R: TRectV2);
    function HitButton(const X, Y: Double): Integer;
    procedure PaintRaster(Canvas: TCanvas; const ARect: TRectF);
    procedure SaveScreenshot;
    procedure WriteLog(const AReason: SystemString);
    procedure Note(const S: SystemString);
  public
    constructor Create(const AForm: TForm; const AFactory: TDemoPageFactory);
    destructor Destroy; override;

    property Mode: TChartDemoMode read FMode;
    property Page: TDemoPage read FPage;
    property LastError: SystemString read FLastError;
  end;

implementation

const
  cFrameInterval = 33; { ms, ~30 fps: enough for a chart page, cheap on a VM }
  cIdleInterval = 200; { ms, interactive tick that only checks the dirty flag }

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
      Exit(Copy(S, Length(AName) + 2, MaxInt));
  end;
end;

function HasCmd(const AName: SystemString): Boolean;
var
  i: Integer;
begin
  for i := 1 to ParamCount do
    if SameText(ParamStr(i), AName) then
      Exit(True);
  Result := False;
end;

const
  { FMX delivers VK codes; 27 is VK_ESCAPE on every Windows target and needs no
    Winapi unit here. }
  cKeyEscape = 27;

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

  procedure Place(const ACaption: SystemString; const AActive, AHot: Boolean;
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
    else if AHot then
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
  Place('CLOSE', False, FHot = 5, DemoPink, FCloseBtn, 8);
  Place('SNAP', False, FHot = 4, DemoAmber, FSnapBtn, 8);
  Place('HARDWARE', FMode = cdmHardware, FHot = 3, DemoGreen, FHardwareBtn, 8);
  Place('RASTER', FMode = cdmRaster, FHot = 2, DemoCyan, FRasterBtn, 12);
  Place('THEME ' + UpperCase(DemoThemeName), False, FHot = 1, DemoViolet,
    FThemeBtn, 0);

  Status_ := Format('THEME %s   MODE %s   FRAME %d   RENDER %.0f ms',
    [UpperCase(DemoThemeName), ModeWord(FMode = cdmRaster), FFrameCount, FLastRenderMS]);
  StatusWidth := Max(120.0, FThemeBtn[0, 0] - R[0, 0] - DemoPageMargin - 16);
  DemoText(D, R[0, 0] + DemoPageMargin, Y + 5, StatusWidth,
    DemoFooterHeight - 6, Status_, 8.4, DemoMuted);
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
    Exit(1);
  if Inside(FRasterBtn) then
    Exit(2);
  if Inside(FHardwareBtn) then
    Exit(3);
  if Inside(FSnapBtn) then
    Exit(4);
  if Inside(FCloseBtn) then
    Exit(5);
  Result := 0;
end;

constructor TChartDemoHost.Create(const AForm: TForm; const AFactory: TDemoPageFactory);
var
  ModeName, ThemeName, S: SystemString;
  n: Integer;
begin
  inherited Create;
  FForm := AForm;
  FStartTick := Now;
  FExeBase := ExeBaseName;
  FDataFile := ExeDir + FExeBase + '_data.json';
  FLogFile := ExeDir + FExeBase + '_run.log';
  FShotFile := ExeDir + FExeBase + '_screen.png';
  FLog := TStringList.Create;
  FWantShot := not HasCmd('--no-shot');

  { The page is created after the form so a page may size itself from the
    client area if it ever needs to. The chart data built by its constructor is
    the default; the data file, when present, overwrites the values. }
  FPage := nil;
  if Assigned(AFactory) then
  begin
    try
      FPage := AFactory();
    except
      on e: Exception do
        FLastError := 'page create failed: ' + e.Message;
    end;
  end;

  if FPage <> nil then
  begin
    Note('page=' + FPage.Id + ' charts=' + IntToStr(FPage.ChartCount));
    if FileExists(FDataFile) then
    begin
      try
        n := FPage.LoadData(FDataFile);
        if n < 0 then
          Note(Format('data=%s regenerated (older data revision)', [ExtractFileName(FDataFile)]))
        else
          Note(Format('data=%s charts_restored=%d', [ExtractFileName(FDataFile), n]));
      except
        on e: Exception do
        begin
          FLastError := 'data load failed: ' + e.Message;
          Note('data load failed: ' + e.Message);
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
  FHW := TDrawEngineInterface_FMX.Create;
  FSoft := TDrawEngine_Raster.Create;

  ModeName := LowerCase(CmdValue('--mode', 'hardware'));
  if ModeName = 'raster' then
    FMode := cdmRaster
  else
    FMode := cdmHardware;

  FAutoFrames := StrToIntDef(CmdValue('--auto', '0'), 0);

  FClickX := -1;
  FClickY := -1;
  S := CmdValue('--click', '');
  if S <> '' then
  begin
    n := Pos(',', S);
    if n > 1 then
    begin
      FClickX := StrToIntDef(Copy(S, 1, n - 1), -1);
      FClickY := StrToIntDef(Copy(S, n + 1, MaxInt), -1);
    end;
  end;

  Hook;

  FNeedsPaint := True;
  FTimer := TTimer.Create(FForm);
  { Static charts need no animation. In interactive use the timer only checks
    the dirty flag, so a 200 ms tick costs nothing; the automatic verification
    run drives real frames instead. }
  if FAutoFrames > 0 then
    FTimer.Interval := cFrameInterval
  else
    FTimer.Interval := cIdleInterval;
  FTimer.OnTimer := OnTimer;
  FTimer.Enabled := True;

  Note(Format('mode=%s auto=%d theme=%s', [ModeName, FAutoFrames, DemoThemeName]));
end;

destructor TChartDemoHost.Destroy;
begin
  if FTimer <> nil then
  begin
    FTimer.Enabled := False;
    FTimer.Free;
    FTimer := nil;
  end;

  { The exit log and screenshot are written here, not in the form destructor:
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
  DisposeObject([FSoft, FHW, FSoftRaster]);
  FreeAndNil(FSoftBind);
  FreeAndNil(FPage);
  FreeAndNil(FLog);
  inherited Destroy;
end;

procedure TChartDemoHost.Note(const S: SystemString);
begin
  { Timestamped so a reader can tell first-run file creation from a late
    repaint failure. }
  FLog.Add(Format('%s  %s', [FormatDateTime('hh:nn:ss.zzz', Now), S]));
end;

procedure TChartDemoHost.Hook;
begin
  FForm.OnPaint := OnFormPaint;
  FForm.OnKeyDown := OnFormKeyDown;
  FForm.OnResize := OnFormResize;
  FForm.OnCloseQuery := OnFormCloseQuery;
  FForm.OnMouseDown := OnFormMouseDown;
  FForm.OnMouseMove := OnFormMouseMove;
end;

procedure TChartDemoHost.Unhook;
begin
  if FForm = nil then
    Exit;
  FForm.OnPaint := nil;
  FForm.OnKeyDown := nil;
  FForm.OnResize := nil;
  FForm.OnCloseQuery := nil;
  FForm.OnMouseDown := nil;
  FForm.OnMouseMove := nil;
end;

procedure TChartDemoHost.ApplyMode(const AMode: TChartDemoMode);
begin
  if FMode = AMode then
    Exit;
  FMode := AMode;
  Note('mode switched to ' + LowerCase(ModeWord(AMode = cdmRaster)));
  FNeedsPaint := True;
  FForm.Invalidate;
end;

procedure TChartDemoHost.OnFormPaint(Sender: TObject; Canvas: TCanvas;
  const ARect: TRectF);
var
  D: TDrawEngine;
  R: TRectV2;
  T0: TDateTime;
  W, H: Double;
begin
  if FPage = nil then
    Exit;

  { Layout always uses the client size, never ARect: OnPaint may hand over a
    partial dirty rect, and a page laid out for it would shift and clip. }
  W := Max(64.0, FForm.ClientWidth);
  H := Max(64.0, FForm.ClientHeight);
  R := DemoRect(0, 0, W, H);
  T0 := Now;

  try
    if FMode = cdmHardware then
    begin
      FHW.SetSurface(Canvas, FForm);
      D := DrawPool(FForm, FHW);
      D.ViewOptions := [];
      D.FillBox(R, DemoBg);
      FPage.PublishChrome;
      FPage.Render(D, R);
      DrawFooter(D, R);
      D.Flush;
    end
    else
      PaintRaster(Canvas, ARect);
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

procedure TChartDemoHost.PaintRaster(Canvas: TCanvas; const ARect: TRectF);
var
  D: TDrawEngine;
  R: TRectV2;
  W, H: Integer;
begin
  W := Max(8, FForm.ClientWidth);
  H := Max(8, FForm.ClientHeight);
  if (W < 8) or (H < 8) then
    Exit;

  FSoftRaster.SetSize(W, H, RColor(0, 0, 0));
  FSoft.SetWorkMemory(FSoftRaster);
  D := DrawPool(FSoftBind, FSoft);
  D.ViewOptions := [];
  R := DemoRect(0, 0, W, H);
  D.FillBox(R, DemoBg);
  FPage.PublishChrome;
  FPage.Render(D, R);
  DrawFooter(D, R);
  D.Flush;

  { Present the raster surface through the hardware canvas: the page geometry
    was rasterised by AGG into FSoftRaster, so the two paths really differ. }
  FHW.SetSurface(Canvas, FForm);
  D := DrawPool(FForm, FHW);
  D.ViewOptions := [];
  D.FillBox(DemoRect(0, 0, W, H), DemoBg);
  D.DrawTile(FSoftRaster, DemoRect(0, 0, W, H), 1.0);
  D.Flush;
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
  FForm.Invalidate;
end;

procedure TChartDemoHost.OnFormKeyDown(Sender: TObject; var Key: Word;
  var KeyChar: WideChar; Shift: TShiftState);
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

procedure TChartDemoHost.OnFormResize(Sender: TObject);
begin
  FNeedsPaint := True;
  FForm.Invalidate;
end;

procedure TChartDemoHost.OnFormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  CanClose := True;
end;

procedure TChartDemoHost.OnFormMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Single);
begin
  if Button <> TMouseButton.mbLeft then
    Exit;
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

procedure TChartDemoHost.OnFormMouseMove(Sender: TObject; Shift: TShiftState;
  X, Y: Single);
var
  Hot: Integer;
begin
  Hot := HitButton(X, Y);
  if Hot = FHot then
    Exit;
  FHot := Hot;
  if Hot > 0 then
    FForm.Cursor := crHandPoint
  else
    FForm.Cursor := crDefault;
  FForm.Invalidate;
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
  if (FClickX >= 0) and (not FClickDone) and (FFrameCount > 0) then
  begin
    FClickDone := True;
    Note(Format('click=%d,%d hit=%d', [FClickX, FClickY, HitButton(FClickX, FClickY)]));
    OnFormMouseDown(FForm, TMouseButton.mbLeft, [], FClickX, FClickY);
    FForm.Invalidate;
  end;
  if FAutoFrames > 0 then
    FForm.Invalidate
  else if FNeedsPaint then
  begin
    FNeedsPaint := False;
    FForm.Invalidate;
  end;
end;

procedure TChartDemoHost.SaveScreenshot;
var
  Bmp: TBitmap;
  MS: TMemoryStream;
  W, H: Integer;
begin
  if FMode = cdmRaster then
  begin
    if (FSoftRaster = nil) or (FSoftRaster.Width < 8) then
      Exit;
    MS := TMemoryStream.Create;
    try
      FSoftRaster.SaveToPNGStream(MS);
      MS.SaveToFile(FShotFile);
    finally
      MS.Free;
    end;
    Exit;
  end;

  { Hardware path: PaintTo re-enters OnFormPaint with the bitmap canvas, so the
    saved image is the real canvas output, not a re-render through another
    backend. The bitmap is freed even when the codec raises. }
  W := Max(8, FForm.ClientWidth);
  H := Max(8, FForm.ClientHeight);
  Bmp := TBitmap.Create;
  try
    Bmp.SetSize(W, H);
    FForm.PaintTo(Bmp.Canvas);
    Bmp.SaveToFile(FShotFile);
  finally
    Bmp.Free;
  end;
end;

procedure TChartDemoHost.WriteLog(const AReason: SystemString);
var
  i: Integer;
  Avg: Double;
begin
  FLog.Add('---');
  FLog.Add('reason=' + AReason);
  FLog.Add('exe=' + ExtractFileName(ParamStr(0)));
  FLog.Add('log=' + ExtractFileName(FLogFile));
  FLog.Add('shot=' + ExtractFileName(FShotFile));
  FLog.Add('data=' + ExtractFileName(FDataFile));
  FLog.Add(Format('size=%dx%d', [FForm.ClientWidth, FForm.ClientHeight]));
  FLog.Add(Format('frames=%d', [FFrameCount]));
  if FFrameCount > 0 then
    Avg := FTotalRenderMS / FFrameCount
  else
    Avg := 0;
  FLog.Add(Format('render_ms_avg=%.2f last=%.2f', [Avg, FLastRenderMS]));
  FLog.Add(Format('elapsed_s=%.2f', [MilliSecondsBetween(Now, FStartTick) / 1000]));
  FLog.Add('mode=' + LowerCase(ModeWord(FMode = cdmRaster)));
  FLog.Add('theme=' + DemoThemeName);
  if FPage <> nil then
  begin
    FLog.Add('page=' + FPage.Id);
    FLog.Add('charts=' + IntToStr(FPage.ChartCount));
    if FPage.LastError <> '' then
      FLog.Add('page_error=' + FPage.LastError);
    for i := 0 to FPage.ChartCount - 1 do
      FLog.Add(Format('chart[%d]=type_count:%d series:%d rows:%d',
        [i, FPage.Charts[i].Data.ColumnCount, FPage.Charts[i].SeriesCount,
         FPage.Charts[i].Data.RowCount]));
  end;
  if FLastError <> '' then
    FLog.Add('host_error=' + FLastError);
  if FLastError = '' then
    FLog.Add('ok=true')
  else
    FLog.Add('ok=false');

  FLog.SaveToFile(FLogFile);
end;

end.

