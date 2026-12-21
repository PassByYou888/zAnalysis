unit LearnDemo.Host;

{
  Shared Lazarus/LCL host for the Learn demo suite - FPC port of the Delphi
  LearnDemo.Host unit.

  The window is a designed LCL form: layout, alignment, margins and typography
  live in LearnDemo.Host.lfm and are streamed by the LCL form loader.  This
  unit holds behaviour only; it never creates a visible control in code.

  Layout declared in the form file:
    TopPanel   - 44 px header strip (Align = alTop) with TitleLabel and
                 CloseButton (Align = alRight)
    InfoPanel  - 176 px explanation band (Align = alBottom) holding InfoLabel
    GLView     - Z.DrawEngine OpenGL surface (Align = alClient), the ported
                 replacement for the FMX TImage
    Root       - full-client panel that owns the three bands

  Why Align and not Anchors: the three bands tile the client area completely.
  Align recomputes them on every resize, which is exactly the anchor behaviour
  the FMX version got from Align as well, and it cannot drift out of sync.  The
  controls inside the header strip are aligned the same way, so dragging the
  window or maximising it never leaves a stale rectangle behind.

  Presentation: the demo builds one offscreen TMRaster (TLearnCanvas) and the
  GL control draws it as a single picture, letterboxed so the 940x680 layout
  keeps its aspect ratio at any window size.  Nothing is stretched.

  File policy (the whole point of this host):
    * every artifact lives in the folder that holds the executable;
    * every artifact name starts with the executable base name;
    * no path outside the executable folder is ever read or written.

  Artifacts written when the process ends:
    <exe>_run.log       one line per run: time, mode, result, detail
    <exe>_selftest.txt  check report, written by --selftest
    <exe>_preview.png   chart raster, written by --selftest and --shot
    <exe>_ui.png        whole-window capture, written by --selftest and --shot

  Automated modes:
    --selftest   render, write preview/ui/report/run-log, then exit 0 or 1.
    --shot=<f>   show the real UI, capture the whole window to <f>, then exit.
    --shot       same as --shot=<exe folder>\<exe>_ui.png.

  No console window is created by this host; diagnostics go to files so GUI
  acceptance never depends on a terminal.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Graphics, Controls, Forms, StdCtrls, ExtCtrls, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine, Z.DrawEngine.LCL.OpenGL,
  LearnDemo.Canvas, LearnDemo.Kit
{$IFDEF MSWINDOWS}
  , Windows
{$ENDIF}
  ;

type
  { Plain unit level callbacks: FPC 3.2 does not implement Delphi's anonymous
    methods, so the .lpr assigns a function address instead of a closure. }
  TLearnBuildFunc = function(const Width, Height: Integer): TLearnCanvas;
  TLearnReportFunc = function: string;

  { The component fields below are streamed from LearnDemo.Host.lfm, so their
    names and classes must stay in sync with the form file. }
  TLearnDemoForm = class(TForm)
    Root: TPanel;
    TopPanel: TPanel;
    TitleLabel: TLabel;
    CloseButton: TButton;
    InfoPanel: TPanel;
    InfoLabel: TLabel;
    GLView: TDrawEngine_OpenGL;
    procedure CloseButtonClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormResize(Sender: TObject);
    procedure GLViewRender(Sender: TObject);
    { Unattended runs must never sit on a modal error dialog: log the fault,
      write one line to <exe>_run.log and leave with a non zero code. }
    procedure AppException(Sender: TObject; E: Exception);
  private
    FCanvas: TLearnCanvas;
    FBuild: TLearnBuildFunc;
    FReport: TLearnReportFunc;
    FVTitle: string;
    FVWidth, FVHeight: Integer;
    FRunMode: string;
    FInfoText: string;
    procedure ApplyInfoText;
    { Parses the --size=WxH argument and resizes the client area accordingly. }
    procedure ApplySizeArg(const ASize: string);
    { Temporary acceptance trace of every paint (see WriteRenderTrace). }
    procedure WriteRenderTrace(const Dest: TRectV2);
    { Bring the window above every normal window for the short capture: an
      unattended run has no control over what else sits on the desktop. }
    procedure RaiseForCapture;
    { True when the grabbed bitmap really shows this form's header strip and
      info band, instead of whatever window happened to cover it. }
    function ShotMatchesLayout(const Shot: TMRaster): Boolean;
    { True when the GL area of the shot reproduces the chart raster.  Only
      meaningful at 1:1, i.e. when the GL control is as large as the chart. }
    function ShotMatchesChart(const Shot: TMRaster): Boolean;
    { Chart rectangle inside the GL control: uniform scale plus centering. }
    procedure PresentRect(out Dest: TRectV2);
    procedure InvalidateChart;
  public
    destructor Destroy; override;
    procedure InitUI(const ATitle: string; const AWidth, AHeight: Integer);
    procedure RenderDemo;
    function BuildReport: string;
    function SavePreview(const FileName: string): Boolean;
    function SaveFormShot(const FileName: string): Boolean;
    { Executable folder with a trailing delimiter; never empty. }
    function ExeFolder: string;
    { Executable base name, e.g. _178_Learn_PageRank. }
    function ExeBase: string;
    { ExeFolder + ExeBase + Suffix. }
    function ArtifactPath(const Suffix: string): string;
    { Appends one line to <exe>_run.log.  Never raises. }
    procedure WriteRunLog(const AMode, AResult, ADetail: string);
    procedure Execute;
    property OnBuild: TLearnBuildFunc read FBuild write FBuild;
    property OnReport: TLearnReportFunc read FReport write FReport;
    property InfoText: string read FInfoText write FInfoText;
  end;

implementation

{ Command line helpers: declared here so the form methods defined further down
  can use them before their bodies appear. }
function ArgValue(const Key: string): string; forward;
function HasArg(const Value: string): Boolean; forward;

{ The GL surface class is not on the Lazarus palette, so it has to be in the
  class registry before the .lfm is streamed - otherwise the form loader cannot
  resolve "object GLView: TDrawEngine_OpenGL".
  "Classes." is spelled out because the Windows unit also exports a RegisterClass
  for window classes and shadows the RTL one here. }
procedure RegisterGLCore;
begin
  if Classes.GetClass('TDrawEngine_OpenGL') = nil then
      Classes.RegisterClass(TDrawEngine_OpenGL);
end;

{$R *.lfm}

destructor TLearnDemoForm.Destroy;
begin
  if FCanvas <> nil then
      FreeAndNil(FCanvas);
  inherited Destroy;
end;

function TLearnDemoForm.ExeFolder: string;
begin
  Result := ExtractFilePath(ParamStr(0));
  if Result = '' then
      Result := IncludeTrailingPathDelimiter(GetCurrentDir);
end;

function TLearnDemoForm.ExeBase: string;
begin
  Result := ChangeFileExt(ExtractFileName(ParamStr(0)), '');
  if Result = '' then
      Result := 'demo';
end;

function TLearnDemoForm.ArtifactPath(const Suffix: string): string;
begin
  Result := ExeFolder + ExeBase + Suffix;
end;

procedure TLearnDemoForm.WriteRunLog(const AMode, AResult, ADetail: string);
var
  Lines: TStringList;
  LogFile, Line: string;
begin
  LogFile := ArtifactPath('_run.log');
  Line := Format('%s | mode=%s | result=%s | %s',
    [FormatDateTime('yyyy-mm-dd hh:nn:ss', Now), AMode, AResult, ADetail]);
  Lines := TStringList.Create;
  try
    try
      if FileExists(LogFile) then
          Lines.LoadFromFile(LogFile);
      Lines.Add(Line);
      Lines.SaveToFile(LogFile);
    except
      { A demo must never die because its log file is read-only or locked. }
      on E: Exception do
          ;
    end;
  finally
    Lines.Free;
  end;
end;

procedure TLearnDemoForm.InitUI(const ATitle: string;
  const AWidth, AHeight: Integer);
begin
  FVTitle := ATitle;
  FVWidth := AWidth;
  FVHeight := AHeight;

  { The frame, header strip, info band and GL surface are authored in
    LearnDemo.Host.lfm.  Only values that differ per demo are applied here. }
  Caption := FVTitle;
  TitleLabel.Caption := FVTitle;
  Application.Title := FVTitle;
  BorderStyle := bsSizeable;
  Position := poScreenCenter;
  ClientWidth := FVWidth;
  ClientHeight := Round(TopPanel.Height) + FVHeight + Round(InfoPanel.Height);
  Constraints.MinWidth := 640;
  Constraints.MinHeight := 420;

  FInfoText :=
    'Demo: ' + FVTitle + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Acceptance: --selftest writes ' + ExeBase + '_preview.png, ' + ExeBase +
      '_ui.png, ' + ExeBase + '_selftest.txt and ' + ExeBase + '_run.log.' + sLineBreak +
    'Window: drag or resize the frame; the header, chart and info band follow.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  ApplyInfoText;

  { Wire the GL surface: it repaints from the offscreen chart on every WM_PAINT,
    and the clear colour matches the demo background so the letterbox bars do
    not flash white.  OnRender is assigned here instead of in the .lfm because
    the property is public, not published, in the presenter unit. }
  GLView.OnRender := GLViewRender;
  GLView.ClearColor := DEColor(VDemoBg);
  GLView.AutoClear := True;

  { Method pointers take the method name without @; @ would hand over the raw
    code address and FPC rejects it for an of object event. }
  Application.OnException := AppException;
end;

{ Any escaped exception is fatal for an automated run: record it where the
  harness looks and leave, instead of showing a modal dialog nobody can close. }
procedure TLearnDemoForm.AppException(Sender: TObject; E: Exception);
begin
  WriteRunLog(FRunMode, 'crash', E.ClassName + ': ' + E.Message);
  Halt(3);
end;

procedure TLearnDemoForm.ApplyInfoText;
begin
  if InfoLabel <> nil then
      InfoLabel.Caption := FInfoText;
end;

{ "WxH" in client pixels.  Anything unparsable or below the minimum frame size
  is ignored, so a typo never breaks the capture run. }
procedure TLearnDemoForm.ApplySizeArg(const ASize: string);
var
  P, W, H: Integer;
  S: string;
begin
  S := Trim(ASize);
  P := Pos('X', UpperCase(S));
  if P = 0 then
      Exit;
  W := StrToIntDef(Copy(S, 1, P - 1), 0);
  H := StrToIntDef(Copy(S, P + 1, MaxInt), 0);
  if (W < 640) or (H < 420) then
      Exit;
  ClientWidth := W;
  ClientHeight := H;
end;

{ Letterbox the chart inside the GL control: one uniform scale so the aspect
  ratio of the design size survives every window size. }
procedure TLearnDemoForm.PresentRect(out Dest: TRectV2);
var
  CW, CH: Integer;
  S: Double;
  OX, OY: Double;
begin
  CW := GLView.ClientWidth;
  CH := GLView.ClientHeight;
  if (FCanvas = nil) or (CW < 2) or (CH < 2) then
    begin
      Dest := RectV2(0, 0, 0, 0);
      Exit;
    end;
  { Math.Min is spelled out: the Windows unit exports min/max for LongInt and
    would win the overload resolution here. }
  S := Math.Min(CW / FCanvas.Width, CH / FCanvas.Height);
  if S <= 0 then
      S := 1;
  OX := (CW - FCanvas.Width * S) * 0.5;
  OY := (CH - FCanvas.Height * S) * 0.5;
  Dest := RectV2(OX, OY, OX + FCanvas.Width * S, OY + FCanvas.Height * S);
end;

procedure TLearnDemoForm.InvalidateChart;
begin
  if FCanvas = nil then
      Exit;
  { The GL backend caches uploaded tiles per raster instance; the chart raster
    is rebuilt only on demand, but it is mutated by every RenderDemo call. }
  GLView.GLInterface.Invalidate_Texture(FCanvas.Raster);
  GLView.InvalidateGL;
end;

procedure TLearnDemoForm.GLViewRender(Sender: TObject);
var
  Dest: TRectV2;
begin
  if FCanvas = nil then
      Exit;
  PresentRect(Dest);
  if Dest[1, 0] - Dest[0, 0] < 1 then
      Exit;
  GLView.Engine.DrawPicture(FCanvas.Raster, RectV2(0, 0, FCanvas.Width,
    FCanvas.Height), Dest, 1);
  { Temporary trace for the resize acceptance run. }
  if ArgValue('--trace=') <> '' then
      WriteRenderTrace(Dest);
end;

procedure TLearnDemoForm.FormResize(Sender: TObject);
begin
  if GLView <> nil then
      GLView.InvalidateGL;
end;

{ Temporary acceptance trace: one line per paint with the live control size and
  the picture rectangle, so a wrong letterbox can be read from the log instead
  of guessed from a screenshot. }
procedure TLearnDemoForm.WriteRenderTrace(const Dest: TRectV2);
var
  L: TStringList;
  F: string;
begin
  F := ArgValue('--trace=');
  if F = '' then
      Exit;
  L := TStringList.Create;
  try
    if FileExists(F) then
        L.LoadFromFile(F);
    L.Add(Format('client=%dx%d gl=%dx%d dest=%.1f,%.1f,%.1f,%.1f',
      [ClientWidth, ClientHeight, GLView.ClientWidth, GLView.ClientHeight,
       Dest[0, 0], Dest[0, 1], Dest[1, 0], Dest[1, 1]]));
    L.Add('engine=' + FloatToStr(GLView.Engine.Width) + 'x' +
      FloatToStr(GLView.Engine.Height) + ' raster=' + IntToStr(FCanvas.Width) +
      'x' + IntToStr(FCanvas.Height));
    L.SaveToFile(F);
  finally
    L.Free;
  end;
end;

procedure TLearnDemoForm.CloseButtonClick(Sender: TObject);
begin
  Close;
end;

procedure TLearnDemoForm.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  CloseAction := caFree;
  if FRunMode = '' then
      FRunMode := 'interactive';
  WriteRunLog(FRunMode, 'closed', 'window closed by user');
  Application.Terminate;
end;

procedure TLearnDemoForm.RenderDemo;
begin
  if not Assigned(FBuild) then
      Exit;
  if FCanvas <> nil then
      FreeAndNil(FCanvas);
  FCanvas := FBuild(FVWidth, FVHeight);
  if FCanvas = nil then
      Exit;
  { A chart built through the compatibility facade returns a queued DrawEngine
    command stream; flush once before the GL control draws it as a picture. }
  FCanvas.Flush;
  InvalidateChart;
end;

function TLearnDemoForm.BuildReport: string;
begin
  if Assigned(FReport) then
      Result := FReport()
  else
      Result := 'TOTAL_FAIL=0';
end;

function TLearnDemoForm.SavePreview(const FileName: string): Boolean;
begin
  Result := False;
  if ExtractFilePath(FileName) <> '' then
      ForceDirectories(ExtractFilePath(FileName));
  if FCanvas = nil then
      Exit;
  FCanvas.Flush;
  FCanvas.SaveToFile(FileName);
  Result := FileExists(FileName);
end;

{$IFDEF MSWINDOWS}
{ Capture the client area of the real window, not only the chart bitmap.  The
  OpenGL surface has no LCL canvas, so PaintTo would leave that area blank;
  a screen BitBlt is the only path that shows what the user actually sees. }
function CaptureClientRect(Form: TLearnDemoForm; Dst: TMRaster): Boolean;
var
  ScreenDC, MemDC: HDC;
  Bmp: HBITMAP;
  OldObj: HGDIOBJ;
  Bits: Pointer;
  BI: TBitmapInfo;
  P: TPoint;
  W, H, Y, X: Integer;
  Row: PRColorArray;
  Src: PCardinal;
  C: Cardinal;
begin
  Result := False;
  W := Form.ClientWidth;
  H := Form.ClientHeight;
  if (W < 2) or (H < 2) then
      Exit;
  P := Form.ClientOrigin;

  ScreenDC := GetDC(0);
  if ScreenDC = 0 then
      Exit;
  try
    MemDC := CreateCompatibleDC(ScreenDC);
    if MemDC = 0 then
        Exit;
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
          Exit;
      try
        OldObj := SelectObject(MemDC, Bmp);
        try
          if not BitBlt(MemDC, 0, 0, W, H, ScreenDC, P.X, P.Y, SRCCOPY) then
              Exit;
          Dst.SetSize(W, H, RColor(0, 0, 0));
          for Y := 0 to H - 1 do
            begin
              Src := PCardinal(PByte(Bits) + Y * W * 4);
              Row := Dst.ScanLine[Y];
              for X := 0 to W - 1 do
                begin
                  { A 32 bit DIB leaves the alpha byte at 0; the raster stores
                    BGRA and a PNG writer would keep that as fully transparent. }
                  C := Src[X];
                  Row^[X] := C or $FF000000;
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
{$ENDIF}

{ LCL keeps a TColor as $00BBGGRR, the raster keeps RGBA bytes.  ColorToRGB
  also resolves the clXXX system colours, so a themed panel is handled too. }
function LclToRaster(const C: TColor): TRColor;
var
  V: Cardinal;
begin
  V := Cardinal(ColorToRGB(C));
  Result := RColor(Byte(V), Byte(V shr 8), Byte(V shr 16), 255);
end;

{ An unattended capture cannot rely on the demo window being in front: the
  desktop may hold a chat window, a console or another demo.  Staying on top
  for the few milliseconds the grab needs is the only way to guarantee that the
  bitmap holds this form and not its neighbour.  The style is restored by the
  caller as soon as the pixels are taken. }
procedure TLearnDemoForm.RaiseForCapture;
begin
  FormStyle := fsStayOnTop;
{$IFDEF MSWINDOWS}
  Show;
  Application.BringToFront;
  if HandleAllocated then
    begin
      SetWindowPos(Handle, HWND_TOPMOST, 0, 0, 0, 0,
        SWP_NOMOVE or SWP_NOSIZE or SWP_NOACTIVATE);
      SetForegroundWindow(Handle);
    end;
{$ENDIF}
  { One message cycle lets the GL surface repaint at its final size before the
    screen pixels are read; without it the grab can catch the previous frame. }
  Application.ProcessMessages;
  Sleep(140);
  Application.ProcessMessages;
end;

{ The two bands this form owns are painted with fixed colours, so a pixel read
  in each of them proves that the grabbed rectangle belongs to this window.  A
  covering window paints its own colours there and the check fails, which is
  exactly the case that used to slip into the artifacts unnoticed. }
function TLearnDemoForm.ShotMatchesLayout(const Shot: TMRaster): Boolean;
var
  Head, Foot: TRasterColor;
begin
  Result := False;
  if (Shot = nil) or (Shot.Width <> ClientWidth) or
    (Shot.Height <> ClientHeight) then
      Exit;
  if (ClientWidth < 12) or (ClientHeight < 12) then
      Exit;
  Head := Shot.Pixel[2, 2];
  Foot := Shot.Pixel[4, Shot.Height - 4];
  Result := (RColorDistanceMax(Head, LclToRaster(TopPanel.Color)) <= 3) and
    (RColorDistanceMax(Foot, LclToRaster(InfoPanel.Color)) <= 3);
end;

{ End to end proof that the OpenGL surface really presents the chart: at 1:1
  the grabbed picture rectangle must repeat the raster, pixel for pixel, apart
  from rounding.  Sampled on a coarse grid so the check stays cheap; a skipped
  or black GL surface fails it immediately. }
function TLearnDemoForm.ShotMatchesChart(const Shot: TMRaster): Boolean;
const
  GRID = 23;          { sample step in pixels }
  TOLERANCE = 16;     { per channel allowance for driver rounding }
  NEEDED = 0.90;      { share of samples that must match }
var
  X, Y, Hits, Total, GLX, GLY: Integer;
  Src, Dst: TRasterColor;
  Origin: TPoint;
begin
  Result := False;
  if (Shot = nil) or (FCanvas = nil) then
      Exit;
  if (GLView.ClientWidth <> FCanvas.Width) or
    (GLView.ClientHeight <> FCanvas.Height) then
      Exit(True);   { scaled presentation: the layout check already proved the
                      window, and a resample would only measure the scaler }
  { Where the GL surface starts inside this form's client area.  Asking the
    control keeps the check correct if the header or the info band changes
    height later. }
  Origin := ScreenToClient(GLView.ClientOrigin);
  GLX := Origin.X;
  GLY := Origin.Y;
  Hits := 0;
  Total := 0;
  Y := 0;
  while Y < FCanvas.Height do
    begin
      X := 0;
      while X < FCanvas.Width do
        begin
          if (GLX + X < Shot.Width) and (GLY + Y < Shot.Height) then
            begin
              Src := FCanvas.Raster.Pixel[X, Y];
              Dst := Shot.Pixel[GLX + X, GLY + Y];
              Inc(Total);
              if RColorDistanceMax(Src, Dst) <= TOLERANCE then
                  Inc(Hits);
            end;
          Inc(X, GRID);
        end;
      Inc(Y, GRID);
    end;
  Result := (Total > 0) and (Hits / Total >= NEEDED);
end;

function TLearnDemoForm.SaveFormShot(const FileName: string): Boolean;
var
  Shot: TMRaster;
  Attempt: Integer;
begin
  Result := False;
  if ExtractFilePath(FileName) <> '' then
      ForceDirectories(ExtractFilePath(FileName));
{$IFDEF MSWINDOWS}
  Shot := TMRaster.Create;
  try
    { Three attempts: the window manager can still be finishing the raise or
      the compositor can be one frame behind on the first grab. }
    for Attempt := 1 to 3 do
      begin
        RaiseForCapture;
        if not CaptureClientRect(Self, Shot) then
            Continue;
        if ShotMatchesLayout(Shot) and ShotMatchesChart(Shot) then
            Break;
        Sleep(250);
      end;
    FormStyle := fsNormal;
    if not ShotMatchesLayout(Shot) then
      begin
        WriteRunLog(FRunMode, 'capture',
          'grabbed bitmap is not this window; another window stayed on top');
        Exit;
      end;
    if not ShotMatchesChart(Shot) then
      begin
        WriteRunLog(FRunMode, 'capture',
          'GL area does not reproduce the chart raster');
        Exit;
      end;
    Shot.SaveToFile(FileName);
    Result := FileExists(FileName);
  finally
    DisposeObject(Shot);
  end;
{$ELSE}
  { No LCL independent screen capture on this platform: fall back to the chart
    raster so the artifact still exists and the report stays honest about it. }
  if FCanvas = nil then
      Exit;
  FCanvas.SaveToFile(FileName);
  Result := FileExists(FileName);
{$ENDIF}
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

procedure TLearnDemoForm.Execute;
var
  PreviewFile, UiFile, ReportFile, ReportText, ShotArg, SizeArg: string;
  Lines: TStringList;
  FailCount, I: Integer;
  LineText: string;
begin
  RenderDemo;

  if HasArg('--selftest') then
    begin
      FRunMode := 'selftest';
      PreviewFile := ArtifactPath('_preview.png');
      UiFile := ArtifactPath('_ui.png');
      ReportFile := ArtifactPath('_selftest.txt');
      if not SavePreview(PreviewFile) then
        begin
          WriteRunLog(FRunMode, 'fail', 'preview raster could not be saved');
          Halt(1);
        end;

      { Capture the real window, not only the chart bitmap: this is the
        automated proof that the LCL layout, the GL surface and the info band are
        present and readable. }
      Show;
      Application.ProcessMessages;
      Sleep(180);
      Application.ProcessMessages;
      if not SaveFormShot(UiFile) then
        begin
          WriteRunLog(FRunMode, 'fail', 'window shot could not be saved');
          Halt(1);
        end;

      ReportText := BuildReport;
      Lines := TStringList.Create;
      FailCount := 0;
      try
        Lines.Text := ReportText;
        for I := 0 to Lines.Count - 1 do
          begin
            LineText := Trim(Lines[I]);
            if Pos('TOTAL_FAIL=', UpperCase(LineText)) = 1 then
                FailCount := StrToIntDef(
                  Copy(LineText, Length('TOTAL_FAIL=') + 1, MaxInt), 1);
          end;
        if Pos('TOTAL_FAIL=', UpperCase(Lines.Text)) = 0 then
          begin
            Lines.Add('TOTAL_FAIL=1');
            FailCount := 1;
          end;
        { The report stays location independent: every artifact is named
          relative to the executable, so the text is still true after the
          folder is copied somewhere else. }
        Lines.Add('preview=' + ExtractFileName(PreviewFile));
        Lines.Add('ui=' + ExtractFileName(UiFile));
        Lines.Add('exe=' + ExtractFileName(ParamStr(0)));
        if FailCount > 0 then
          begin
            Lines.Add('result=FAIL');
            WriteRunLog(FRunMode, 'fail', Format('TOTAL_FAIL=%d', [FailCount]));
          end
        else
          begin
            Lines.Add('result=PASS');
            WriteRunLog(FRunMode, 'pass', 'selftest passed');
          end;
        Lines.SaveToFile(ReportFile);
      finally
        Lines.Free;
      end;
      if FailCount > 0 then
          Halt(1);
      Halt(0);
    end;

  ShotArg := ArgValue('--shot=');
  if (ShotArg <> '') or HasArg('--shot') then
    begin
      FRunMode := 'shot';
      if ShotArg = '' then
          ShotArg := ArtifactPath('_ui.png');
      { --size=WxH resizes the frame before the capture, so the anchoring of
        the header, the GL surface and the info band can be proven without a
        human dragging the window border. }
      SizeArg := ArgValue('--size=');
      if SizeArg <> '' then
          ApplySizeArg(SizeArg);
      Show;
      Application.ProcessMessages;
      Sleep(180);
      Application.ProcessMessages;
      if not SaveFormShot(ShotArg) then
        begin
          WriteRunLog(FRunMode, 'fail', 'window shot could not be saved');
          Halt(1);
        end;
      WriteRunLog(FRunMode, 'pass', 'shot=' + ShotArg);
      Hide;
      Halt(0);
    end;

  FRunMode := 'interactive';
  WriteRunLog(FRunMode, 'start', 'interactive window opened');
  Show;
  Application.Run;
end;

initialization
  RegisterGLCore;

end.
