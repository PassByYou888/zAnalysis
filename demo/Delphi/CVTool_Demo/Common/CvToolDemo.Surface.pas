unit CvToolDemo.Surface;

{
  Window surface of the CVTOOL demo suite.

  The visible UI is authored in CvToolDemo.Surface.fmx: a top bar with the demo
  title, subtitle and two buttons, a scroll box holding the board image, and a
  status bar.  This unit only drives it, so all 78 demos share one designed
  window instead of each inventing its own chrome.

  Why a frame and not a form: on this toolchain streaming a TForm and showing it
  raises an access violation inside FMX on the first Show, while streaming a
  TFrame is fine.  The demo forms are therefore created with CreateNew (nothing
  streamed) and this frame carries the whole design.

  File policy:
    * every artifact lives next to the executable and starts with its base name;
    * <exe>_board.png   the composed page raster
      <exe>_screen.png  whole window capture, written on close and by --shot
      <exe>_run.log     one line per run
      <exe>_selftest.txt  acceptance report, TOTAL_FAIL=0 means pass
    * nothing outside the executable folder is ever touched.

  Command line:
    (none)             interactive window
    --selftest         render, write board/screen/report/run-log, exit 0 or 1
    --snapshot=<file>  save the board raster, write <exe>_snapshot.log, exit
    --shot=<file>      show the window, capture it, exit
    --size=WxH         window size for the modes above
}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Types, System.UITypes, System.Math,
  System.StrUtils,
  Winapi.Windows,
  FMX.Types, FMX.Controls, FMX.Controls.Presentation, FMX.Forms, FMX.Objects,
  FMX.Layouts, FMX.Graphics, FMX.StdCtrls, FMX.ExtCtrls,
  Z.Core, Z.MemoryRaster, Z.DrawEngine, Z.DrawEngine.SlowFMX,
  CvToolDemo.Kit, CvToolDemo.Canvas, CvToolDemo.Page;

type
  TCVSurface = class(TFrame)
    Root: TLayout;
    TopBar: TRectangle;
    TitleLabel: TLabel;
    SubLabel: TLabel;
    RerunButton: TButton;
    CloseButton: TButton;
    Scroll: TScrollBox;
    BoardMat: TRectangle;
    Shot: TImage;
    StatusBar: TRectangle;
    StatusLabel: TLabel;
    HintLabel: TLabel;
    ResizeTimer: TTimer;
    procedure CloseClick(Sender: TObject);
    procedure RerunClick(Sender: TObject);
    procedure ShotMouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Single);
    procedure ShotMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Single);
    procedure ShotMouseUp(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Single);
    procedure ResizeTimerTick(Sender: TObject);
    procedure FrameResize(Sender: TObject);
    procedure HostKeyDown(Sender: TObject; var Key: Word; var KeyChar: Char;
      Shift: TShiftState);
    procedure HostClose(Sender: TObject; var Action: TCloseAction);
  private
    FPage: TCVPage;
    FFactory: TFunc<TCVPage>;
    FCanvas: TCVCanvas;
    FHost: TForm;
    FRunMode: string;
    FBusy: Boolean;
    FLastWidth: Integer;
    { Set while a drag is painting a card, so move events that reach the image
      after the pointer left it are still delivered as strokes. }
    FPainting: Boolean;
    procedure ApplyTheme;
    procedure HookHost;
    function BoardWidthNow: Integer;
    procedure RenderBoard(const ForceWidth: Integer = 0);
    procedure RebuildBoard;
    function SaveBoard(const FileName: string): Boolean;
    function SaveScreen(const FileName: string): Boolean;
    procedure LogRun(const AMode, AResult, ADetail: string);
    procedure Fail(const ADetail: string);
    procedure HandleKey(const Key: Word);
    procedure PanTo(const Y: Single);
    procedure PanBy(const Delta: Single);
  public
    constructor Create(AOwner: TComponent); overload; override;
    { Used by the demo forms: the factory returns a fresh page instance. }
    constructor Create(const AOwner: TComponent;
      const APageFactory: TFunc<TCVPage>); reintroduce; overload;
    destructor Destroy; override;
    procedure Execute;
    property Page: TCVPage read FPage;
  end;

implementation

{$R *.fmx}

const
  { One Page Up / Page Down step, in pixels, for the key driven panning. }
  PageStep = 400;

{ TControl.Capture and ReleaseCapture are protected methods in FMX, and a
  painting drag needs them: without capture the move events stop the moment the
  pointer leaves the image, which is exactly when a stroke is dragged past the
  card edge.  Two thin wrappers call the inherited methods, so the RTL stays
  untouched. }
type
  TControlCapture = class(TControl)
  public
    procedure GrabCapture;
    procedure DropCapture;
  end;

procedure TControlCapture.GrabCapture;
begin
  inherited Capture;
end;

procedure TControlCapture.DropCapture;
begin
  inherited ReleaseCapture;
end;

{ Z paints in $AABBGGRR order, FMX expects $AARRGGBB: the red and blue bytes
  must be swapped or the whole dark theme turns blue. }
function FmxColor(const C: TRColor): TAlphaColor;
var
  V: Cardinal;
  R, G, B: Cardinal;
begin
  V := Cardinal(C);
  R := (V shr 16) and $FF;
  G := (V shr 8) and $FF;
  B := V and $FF;
  Result := TAlphaColor($FF000000) or (R shl 16) or (G shl 8) or B;
end;

constructor TCVSurface.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FBusy := False;
  FLastWidth := 0;
end;

constructor TCVSurface.Create(const AOwner: TComponent;
  const APageFactory: TFunc<TCVPage>);
begin
  inherited Create(AOwner);
  FBusy := False;
  FLastWidth := 0;
  FFactory := APageFactory;
  if AOwner is TForm then
      FHost := TForm(AOwner);
  Parent := TForm(AOwner);
  Align := TAlignLayout.Client;
  ApplyTheme;
end;

destructor TCVSurface.Destroy;
begin
  if FCanvas <> nil then
      FCanvas.Free;
  FCanvas := nil;
  if FPage <> nil then
      FPage.Free;
  FPage := nil;
  inherited;
end;

{ The .fmx carries the layout; the palette is applied here so one place owns the
  colours and the design file stays about geometry. }
procedure RestyleLabel(const L: TLabel; const C: TRColor; const Size: Integer;
  const Horz: TTextAlign);
begin
  if L = nil then
      Exit;
  { A label keeps the style's font colour until the style stops owning it. }
  L.StyledSettings := L.StyledSettings - [TStyledSetting.FontColor,
    TStyledSetting.Size];
  L.TextSettings.FontColor := FmxColor(C);
  L.TextSettings.Font.Size := Size;
  L.TextSettings.HorzAlign := Horz;
  L.TextSettings.VertAlign := TTextAlign.Center;
  { A wrapping label silently grows past the 34 px status bar and gets clipped by
    the form.  The chrome labels are one-liners by design, so wrapping is off and
    a narrow window clips the text horizontally instead. }
  L.TextSettings.WordWrap := False;
end;

procedure TCVSurface.ApplyTheme;
begin
  if TopBar <> nil then
      TopBar.Fill.Color := FmxColor(CvBgDeep);
  if StatusBar <> nil then
      StatusBar.Fill.Color := FmxColor(CvBgDeep);

  RestyleLabel(TitleLabel, CvInk, 19, TTextAlign.Leading);
  RestyleLabel(SubLabel, CvMuted, 11, TTextAlign.Leading);
  RestyleLabel(StatusLabel, CvMuted, 10, TTextAlign.Leading);
  RestyleLabel(HintLabel, CvDim, 10, TTextAlign.Trailing);
  { The hint is the last thing on the row: keep it off the window edge. }
  if HintLabel <> nil then
      HintLabel.Margins.Right := 12;

  if RerunButton <> nil then
      RerunButton.Text := 'Re-run (F5)';
  if CloseButton <> nil then
      CloseButton.Text := 'Close (Esc)';
  if Shot <> nil then
    begin
      Shot.WrapMode := TImageWrapMode.Original;
      Shot.Position.X := 0;
      Shot.Position.Y := 0;
    end;

  if Scroll <> nil then
    begin
      { The scroll box style paints a white viewport.  Rather than shipping a
        style book, an oversized dark mat sits behind the board: it is at least
        one viewport tall, so no white band can show under a short board, and it
        scrolls with the content. }
      Scroll.ApplyStyleLookup;
      { The default scroll bar is a light Windows style: a white column down the
        right edge of a dark board reads as a rendering fault.  The bar is hidden
        and the page is panned with the wheel, Page Up/Down and Home/End instead,
        which is what the hint line tells the user. }
      Scroll.ShowScrollBars := False;
      if BoardMat <> nil then
        begin
          BoardMat.Fill.Color := FmxColor(CvBg);
          BoardMat.Stroke.Kind := TBrushKind.None;
          BoardMat.Width := Max(1, Floor(Scroll.ClientWidth));
          BoardMat.Height := Max(1, Floor(Scroll.ClientHeight));
        end;
    end;
end;

procedure TCVSurface.HostKeyDown(Sender: TObject; var Key: Word;
  var KeyChar: Char; Shift: TShiftState);
begin
  HandleKey(Key);
end;

procedure TCVSurface.HostClose(Sender: TObject; var Action: TCloseAction);
begin
  Action := TCloseAction.caFree;
  if FRunMode = '' then
      FRunMode := 'interactive';
  SaveScreen(CvArtifact('_screen.png'));
  LogRun(FRunMode, 'closed', 'window closed, screen saved');
  Application.Terminate;
end;

procedure TCVSurface.HookHost;
begin
  if FHost = nil then
      Exit;
  FHost.OnKeyDown := HostKeyDown;
  FHost.OnClose := HostClose;
end;

function TCVSurface.BoardWidthNow: Integer;
var
  W: Integer;
begin
  W := 0;
  if Scroll <> nil then
      W := Floor(Scroll.ClientWidth) - 2;
  if W < 900 then
      W := 1460;
  Result := W;
end;

procedure TCVSurface.RenderBoard(const ForceWidth: Integer);
var
  W: Integer;
begin
  if (FPage = nil) or (Shot = nil) then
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

  { The image keeps its 1:1 size inside the scroll box: scaling it here would
    blur the very pixels the demo is about. }
  Shot.Width := FCanvas.Width;
  Shot.Height := FCanvas.Height;
  Shot.Position.X := 0;
  Shot.Position.Y := 0;
  { Keep the mat at least one viewport tall so a short board never exposes the
    white scroll-box viewport underneath. }
  if BoardMat <> nil then
    begin
      BoardMat.Width := Max(FCanvas.Width, Floor(Scroll.ClientWidth));
      BoardMat.Height := Max(FCanvas.Height, Floor(Scroll.ClientHeight));
      BoardMat.Position.X := 0;
      BoardMat.Position.Y := 0;
    end;
  if Shot.Bitmap = nil then
      Shot.Bitmap := FMX.Graphics.TBitmap.Create;
  MemoryBitmapToBitmap(FCanvas.Raster, Shot.Bitmap);
  { The bitmap object is reused from frame to frame, so assigning pixels in place
    raises no change notification: without an explicit repaint a rebuild stays
    invisible until the window is resized.  Same for the status line. }
  Shot.Repaint;

  FLastWidth := W;
  StatusLabel.Text := FPage.StatusLine + '   |   board ' + IntToStr(W) + 'x' +
    IntToStr(FCanvas.Height) + '   |   ' + FRunMode;
end;

procedure TCVSurface.RebuildBoard;
begin
  if FBusy or (FPage = nil) then
      Exit;
  FBusy := True;
  try
    FPage.Rebuild;
    RenderBoard(FLastWidth);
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
  because a card that wants a brush must win over the chip strip it may carry. }
procedure TCVSurface.ShotMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Single);
var
  Idx: Integer;
  Name: string;
begin
  if (FPage = nil) or (Button <> TMouseButton.mbLeft) then
      Exit;
  if FPage.PaintCardAt(Round(X), Round(Y), 'down') then
    begin
      FPainting := True;
      TControlCapture(Shot).GrabCapture;
      RenderBoard(FLastWidth);
      StatusLabel.Text := FPage.StatusLine + '   |   painting';
      Exit;
    end;
  if not FPage.StepParamAt(Round(X), Round(Y), Idx, Name) then
      Exit;
  FBusy := True;
  try
    if FPage.StepParam(Idx, Name) then
      begin
        FPage.Rebuild;
        RenderBoard(FLastWidth);
        { A page level chip has no card behind it, so the report names the page
          parameter; a card chip reports the value the card now carries. }
        if Idx >= 0 then
            StatusLabel.Text := 'stepped card ' + IntToStr(Idx) + ' ' + Name +
              ' -> ' + FPage.CardParamByName(Idx, Name) + '   |   ' + FPage.StatusLine
        else
            StatusLabel.Text := 'stepped page parameter ' + Name + '   |   ' +
              FPage.StatusLine;
      end;
  finally
    FBusy := False;
  end;
end;

procedure TCVSurface.ShotMouseMove(Sender: TObject; Shift: TShiftState;
  X, Y: Single);
begin
  if (not FPainting) or (FPage = nil) then
      Exit;
  if FPage.PaintCardAt(Round(X), Round(Y), 'move') then
      RenderBoard(FLastWidth);
end;

procedure TCVSurface.ShotMouseUp(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Single);
begin
  if not FPainting then
      Exit;
  FPainting := False;
  TControlCapture(Shot).DropCapture;
  if (FPage <> nil) and (FPage.PaintCardAt(Round(X), Round(Y), 'up')) then
      RenderBoard(FLastWidth);
end;

procedure TCVSurface.ResizeTimerTick(Sender: TObject);
begin
  ResizeTimer.Enabled := False;
  if FBusy or (FPage = nil) then
      Exit;
  if BoardWidthNow = FLastWidth then
      Exit;
  RenderBoard;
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
    vkF5:
      RebuildBoard;
    vkEscape:
      CloseClick(nil);
    vkPrior:
      PanBy(-PageStep);
    vkNext:
      PanBy(PageStep);
    vkHome:
      PanTo(0);
    vkEnd:
      PanTo(MaxInt);
  end;
end;

{ Scrolling without a visible scroll bar.  The viewport position is clamped by
  the scroll box itself, so an out of range value is harmless. }
procedure TCVSurface.PanTo(const Y: Single);
begin
  if Scroll = nil then
      Exit;
  if Y >= MaxInt / 2 then
      Scroll.ViewportPosition := PointF(0, Shot.Height)
  else
      Scroll.ViewportPosition := PointF(0, Y);
end;

procedure TCVSurface.PanBy(const Delta: Single);
begin
  if Scroll = nil then
      Exit;
  Scroll.ViewportPosition := PointF(0, Scroll.ViewportPosition.Y + Delta);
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

function TCVSurface.SaveScreen(const FileName: string): Boolean;
var
  B: FMX.Graphics.TBitmap;
begin
  Result := False;
  if Root = nil then
      Exit;
  if ExtractFilePath(FileName) <> '' then
      ForceDirectories(ExtractFilePath(FileName));
  B := Root.MakeScreenshot;
  try
    if B = nil then
        Exit;
    B.SaveToFile(FileName);
    Result := FileExists(FileName);
  finally
    B.Free;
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

procedure TCVSurface.Fail(const ADetail: string);
begin
  CvTrace('surface', ADetail);
  LogRun(FRunMode, 'fail', ADetail);
  StatusLabel.Text := 'FAILED: ' + ADetail;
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
  Area: TRectF;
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
  if (SizeArg = '') and (Screen.DisplayCount > 0) then
    begin
      Area := Screen.Displays[0].WorkareaRect;
      if Area.Width > 200 then
          W := Min(W, Round(Area.Width) - 40);
      if Area.Height > 200 then
          H := Min(H, Round(Area.Height) - 60);
    end;

  FHost.ClientWidth := W;
  FHost.ClientHeight := H;
  FHost.Position := TFormPosition.ScreenCenter;
  { The board paints the page title and subtitle itself.  Repeating the same two
    strings in the window chrome makes the top of the window look like a doubled
    render, so the top bar says what the shell is and how to drive it, while the
    window caption keeps the identity of this single demo. }
  FHost.Caption := 'CVTool demo - ' + CvExeBase;
  Application.Title := FHost.Caption;

  TitleLabel.Text := 'CVTool demo suite';
  SubLabel.Text :=
    'Board renders 1:1 - wheel or Page Up/Down pans - F5 rebuilds - Esc closes';
  HintLabel.Text := 'Click a parameter chip to step it';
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
  Application.Run;
end;

end.
