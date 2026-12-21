unit LearnDemo.VclHost;

{

  Shared VCL host for the industry demos (297..465).

  The demos are deliberately NOT clones of one another: a control chart, a
  photo inspection desk and a multi-page deck need different windows.  What they
  do share is the plumbing that is easy to get wrong:

    * where the demo writes its pictures (data\<demo> next to the exe);
    * the --selftest / --shot / --size switches used by the acceptance pass;
    * turning a Z.MemoryRaster into something a TPaintBox can blit 1:1;
    * capturing the real window, including the PrintWindow failure that this
      Windows build shows (BitBlt fallback);
    * de-duplicating resize storms.

  Keeping this here means a new demo only has to describe its own layout and its
  own drawing, which is what a human reviewer actually reads.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  Winapi.Windows,
  System.SysUtils, System.Classes, System.IOUtils, System.Diagnostics,
  Vcl.Graphics, Vcl.Forms, Vcl.Imaging.jpeg,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas;

type
  { The scene hands the host a rectangle and draws into it; the host owns the
    raster size and the bitmap hand-off. }
  TDemoDrawProc = procedure(const ACanvas: TLearnCanvas;
    const AX, AY, AW, AH: Integer) of object;

const
  PW_RENDERFULLCONTENT = 2;

function PrintWindow(hWnd: HWND; hdcBlt: HDC; nFlags: Cardinal): BOOL; stdcall;
  external 'user32.dll' name 'PrintWindow';

{ The only folder a demo may write to: the one that holds the executable.
  A demo never creates a sub directory - several demos share ..\Binary, and a
  flat folder is what makes the suite copyable in one move.  The AFolder
  argument is ignored on purpose: call sites still pass their demo name, but
  the name now travels in the file name instead of a directory (DemoOutFile). }
function DemoDataDir(const AFolder: string): string;

{ <exe dir><exe base>_<ADescription><AExtension>: the one naming rule for every
  file a demo produces or consumes. }
function DemoOutFile(const ADescription, AExtension: string): string;

function DemoHasSwitch(const AValue: string): Boolean;
function DemoSwitch(const APrefix: string): string;
{ --size=WxH, applied before the form is shown. }
procedure DemoApplySize(const AForm: TForm);

procedure DemoEnsureDir(const ADir: string);
{ Appends one timestamped line; diagnostics must never raise into the UI. }
procedure DemoLog(const AFile, AText: string);

{ Creates (or resizes) the canvas and paints the scene into the bitmap.  The
  bitmap is exactly the paint-box size, so the blit stays 1:1 at any DPI. }
procedure DemoRenderToBitmap(var ACanvas: TLearnCanvas; const ADraw: TDemoDrawProc;
  const ABitmap: TBitmap; const AW, AH: Integer; const ABackColor: TRColor;
  out AMilliseconds: Double);

{ Captures the whole window (frame included).  JPEG keeps a 1200x800 shot at
  ~180 KB instead of ~4 MB. }
function DemoCaptureWindow(const AForm: TForm; const AFile, ALogFile: string): Boolean;

{ Ends a --selftest / --shot run.  Halt() runs unit finalisation, and the Z
  thread pool has been observed to keep the process alive after the report has
  been written; the harness needs a deterministic exit code, so it leaves
  through ExitProcess. }
procedure DemoFinish(const ACode: Cardinal); stdcall;

{ Writes the acceptance report next to the pictures: report text, both file
  names, client size and PASS/FAIL.  Returns True when no check failed. }
function DemoWriteSelfTest(const AReportFile, AReportText, APreview, AUi: string;
  const AClientW, AClientH: Integer; const AFailCount: Integer): Boolean;

implementation

function DemoDataDir(const AFolder: string): string;
begin
  { AFolder is deliberately unused - see the interface note. }
  Result := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0)));
end;

function DemoOutFile(const ADescription, AExtension: string): string;
begin
  Result := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0))) +
    ChangeFileExt(ExtractFileName(ParamStr(0)), '') + '_' + ADescription + AExtension;
end;

function DemoHasSwitch(const AValue: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 1 to ParamCount do
    if SameText(ParamStr(I), AValue) then
        Exit(True);
end;

function DemoSwitch(const APrefix: string): string;
var
  I: Integer;
begin
  Result := '';
  for I := 1 to ParamCount do
    if (Pos(APrefix, ParamStr(I)) = 1) and (Length(ParamStr(I)) > Length(APrefix)) then
        Exit(Copy(ParamStr(I), Length(APrefix) + 1, MaxInt));
end;

procedure DemoApplySize(const AForm: TForm);
var
  SizeArg: string;
  P, W, H: Integer;
begin
  SizeArg := DemoSwitch('--size=');
  if SizeArg = '' then
      Exit;
  P := Pos('x', LowerCase(SizeArg));
  if P = 0 then
      Exit;
  W := StrToIntDef(Copy(SizeArg, 1, P - 1), 0);
  H := StrToIntDef(Copy(SizeArg, P + 1, MaxInt), 0);
  if (W >= 640) and (H >= 480) then
    begin
      AForm.ClientWidth := W;
      AForm.ClientHeight := H;
    end;
end;

procedure DemoEnsureDir(const ADir: string);
begin
  if ADir <> '' then
      ForceDirectories(ADir);
end;

procedure DemoLog(const AFile, AText: string);
var
  L: TStringList;
begin
  if AFile = '' then
      Exit;
  try
    DemoEnsureDir(ExtractFilePath(AFile));
    L := TStringList.Create;
    try
      if FileExists(AFile) then
          L.LoadFromFile(AFile);
      L.Add(FormatDateTime('hh:nn:ss', Now) + '  ' + AText);
      L.SaveToFile(AFile);
    finally
      L.Free;
    end;
  except
    { a diagnostic must never take the window down }
  end;
end;

procedure DemoRenderToBitmap(var ACanvas: TLearnCanvas; const ADraw: TDemoDrawProc;
  const ABitmap: TBitmap; const AW, AH: Integer; const ABackColor: TRColor;
  out AMilliseconds: Double);
var
  Stream: TMemoryStream;
  Clock: TStopwatch;
begin
  AMilliseconds := 0;
  if (AW < 32) or (AH < 32) or (not Assigned(ADraw)) then
      Exit;

  Clock := TStopwatch.StartNew;
  if ACanvas = nil then
    begin
      ACanvas := NewLearnCanvas;
      { Chinese labels need a real font; the DrawEngine bitmap font is ASCII. }
      ACanvas.NativeText := True;
      ACanvas.FontFace := 'Microsoft YaHei UI';
    end;

  ACanvas.SetSize(AW, AH, ABackColor);
  ADraw(ACanvas, 0, 0, AW, AH);
  ACanvas.Flush;

  { 24-bit BMP: lossless hand-off without an alpha channel that TBitmap would
    premultiply into grey edges. }
  Stream := TMemoryStream.Create;
  try
    ACanvas.Raster.SaveToBmp24Stream(Stream);
    Stream.Position := 0;
    ABitmap.LoadFromStream(Stream);
  finally
    Stream.Free;
  end;
  AMilliseconds := Clock.Elapsed.TotalMilliseconds;
end;

function DemoCaptureWindow(const AForm: TForm; const AFile, ALogFile: string): Boolean;
var
  Bmp, Full: TBitmap;
  DC: HDC;
  Jpg: TJPEGImage;
  WR: TRect;
  Origin: TPoint;
  CX, CY: Integer;
  PrevCursor: HCURSOR;
begin
  Result := False;
  if not AForm.Visible then
    begin
      DemoLog(ALogFile, 'capture skipped: form not visible');
      Exit;
    end;

  { The BitBlt fallback only sees the window while it is on top, and it reads
    the front buffer: a half-finished repaint would end up in the shot. }
  BringWindowToTop(AForm.Handle);
  SetForegroundWindow(AForm.Handle);
  AForm.Repaint;
  AForm.Update;
  Application.ProcessMessages;

  { The shot must show the client area only.  Capturing the window rectangle
    also picks up the eight pixels of frame the compositor does not repaint for
    us, which shows up as a strip of foreign pixels along the left and bottom
    edge of every accepted screenshot. }
  CX := AForm.ClientWidth;
  CY := AForm.ClientHeight;
  Origin.X := 0;
  Origin.Y := 0;
  ClientToScreen(AForm.Handle, Origin);

  Bmp := TBitmap.Create;
  try
    Bmp.Width := CX;
    Bmp.Height := CY;
    Full := TBitmap.Create;
    try
      Full.Width := AForm.Width;
      Full.Height := AForm.Height;
      Result := PrintWindow(AForm.Handle, Full.Canvas.Handle, PW_RENDERFULLCONTENT);
      DemoLog(ALogFile, Format('printwindow %dx%d ok=%s err=%d',
        [AForm.Width, AForm.Height, BoolToStr(Result, True), GetLastError]));
      if Result then
        begin
          GetWindowRect(AForm.Handle, WR);
          Bmp.Canvas.CopyRect(Rect(0, 0, CX, CY), Full.Canvas,
            Rect(Origin.X - WR.Left, Origin.Y - WR.Top,
                 Origin.X - WR.Left + CX, Origin.Y - WR.Top + CY));
        end;
    finally
      Full.Free;
    end;
    if not Result then
      begin
        { The fallback reads the screen with GetDC(0), and a screen BitBlt also
          paints the mouse pointer: on this desktop the pointer is a small
          cartoon avatar, which looked like a foreign icon pasted over the memo
          text in every accepted screenshot.  Null the cursor for the copy and
          restore both the cursor handle and the show count afterwards, so a
          failed BitBlt cannot leave the desktop without a pointer. }
        PrevCursor := SetCursor(0);
        ShowCursor(False);
        try
          DC := GetDC(0);
          try
            Result := BitBlt(Bmp.Canvas.Handle, 0, 0, CX, CY,
              DC, Origin.X, Origin.Y, SRCCOPY);
          finally
            ReleaseDC(0, DC);
          end;
        finally
          ShowCursor(True);
          SetCursor(PrevCursor);
        end;
        DemoLog(ALogFile, Format('bitblt fallback client=%dx%d ok=%s',
          [CX, CY, BoolToStr(Result, True)]));
      end;
    if Result then
      begin
        DemoEnsureDir(ExtractFilePath(AFile));
        if SameText(ExtractFileExt(AFile), '.jpg') or
           SameText(ExtractFileExt(AFile), '.jpeg') then
          begin
            Jpg := TJPEGImage.Create;
            try
              Jpg.CompressionQuality := 88;
              Jpg.Assign(Bmp);
              Jpg.SaveToFile(AFile);
            finally
              Jpg.Free;
            end;
          end
        else
            Bmp.SaveToFile(AFile);
        Result := FileExists(AFile);
        DemoLog(ALogFile, 'saved ' + AFile + ' ok=' + BoolToStr(Result, True));
      end;
  finally
    Bmp.Free;
  end;
end;

{ Ends a --selftest / --shot run.  Halt() runs unit finalisation, and the Z thread
  pool has been observed to keep the process alive after the report is written;
  the harness needs a deterministic exit code, so it leaves through ExitProcess. }
procedure DemoFinish(const ACode: Cardinal); stdcall;
begin
  ExitProcess(ACode);
end;

function DemoWriteSelfTest(const AReportFile, AReportText, APreview, AUi: string;
  const AClientW, AClientH: Integer; const AFailCount: Integer): Boolean;
var
  Lines: TStringList;
begin
  DemoEnsureDir(ExtractFilePath(AReportFile));
  Lines := TStringList.Create;
  try
    Lines.Text := AReportText;
    Lines.Add('preview=' + APreview);
    Lines.Add('ui=' + AUi);
    Lines.Add('exe=' + ParamStr(0));
    Lines.Add(Format('client=%dx%d', [AClientW, AClientH]));
    if AFailCount > 0 then
        Lines.Add('result=FAIL')
    else
        Lines.Add('result=PASS');
    Lines.SaveToFile(AReportFile, TEncoding.UTF8);
    Result := AFailCount = 0;
  finally
    Lines.Free;
  end;
end;

end.
