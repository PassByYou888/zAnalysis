unit IndustryDemo.Host;

{
  LCL host helpers shared by every ported industry demo.

  This unit is the Lazarus counterpart of LearnDemo.Host.pas on the Delphi
  side, minus the parts that only exist because FMX/VCL separate the "draw"
  from the "show".  It carries three things:

  1. Command line switches.  The Delphi demos were driven by
     --selftest / --shot= / --size=; the port keeps exactly those names so an
     existing acceptance script keeps working, and adds --click= so a demo can
     press its own buttons (the owner's rule that every control must be
     exercised, not merely displayed).

  2. The evidence log: <exe>_run.log, opened once, written line by line through
     an unbuffered handle.  A GUI demo that freezes must still show how far it
     got, so nothing is held in memory until exit.

  3. Window capture: <exe>_screen.png.  Three paths are tried in order of
     fidelity and each one is validated by an ink test, because the first two
     can report success and hand back a black sheet.  The chart itself is not
     captured from the desktop at all: the form asks the Z raster, which is
     exact and works with no desktop attached.

  Everything resolves paths through IndustryDemo.Files, so a demo copies to any
  folder and still runs.
}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Graphics, Forms, Controls, LCLType, LCLIntf,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas,
  IndustryDemo.Files
{$IFDEF MSWINDOWS}
  , Windows
{$ENDIF};

{ ------------------------------------------------------------- switches }

function HasSwitch(const AValue: string): Boolean;
function SwitchValue(const APrefix: string): string;
{ ';' separated names from -click=A;B -> list receives A, B. }
procedure SplitNames(const AValue: string; const AList: TStrings);
{ Applies --size=WxH before the window is shown, so the first layout already
  happens at the requested size. }
procedure ApplySizeSwitch(const AForm: TForm);
{ Pins a control to the top right corner of its parent.

  The VCL sources place their page number label with a bare Left = 1480 and no
  Anchors entry, so it only sits in the corner at the design width of 1600.  Run
  the same window at 1360 and the label's left edge falls outside the client: it
  simply disappears.  Calling this at form create stores the corner offset from
  the current geometry, so the label stays exactly where the source puts it at
  1600 and stays inside the window at any smaller size.  The look does not
  change; only the control follows the right edge, which is what the source's
  own layout intends. }
procedure AnchorTopRight(AControl: TControl);

{ ------------------------------------------------------------- evidence }

function EvidencePath: string;
procedure EvidenceBegin(const ATag: string);
procedure EvidenceNote(const ATag: string);
procedure EvidenceFinish;

{ -------------------------------------------------------------- capture }

{ Saves the whole window as PNG.  Returns False and writes a note into the
  evidence log when every capture path refused. }
function CaptureForm(const AForm: TForm; const AFileName: string): Boolean;
{ Saves a bitmap under the format its extension names.  LCL's TBitmap.SaveToFile
  writes BMP whatever the name says, which is how every demo up to _356 ended up
  with <demo>_ui.png files that were really bitmaps: readers that sniff the
  content were fine, but the name was a lie.  A file should be what it claims,
  so png goes through TPortableNetworkGraphic and jpg through TJPEGImage at the
  same quality 88 the Delphi harness uses. }
function SaveBitmapAs(ABitmap: Graphics.TBitmap; const AFileName: string): Boolean;
{ Copies a Z raster into an LCL bitmap through a 24-bit BMP stream: lossless,
  no alpha channel to premultiply, and no widgetset-specific blit. }
procedure RasterToBitmap(const ACanvas: TLearnCanvas; const ABitmap: Graphics.TBitmap);
{ The window image as a bitmap, used by the self test and by CaptureForm. }
function FormBitmap(const AForm: TForm): Graphics.TBitmap;

implementation

var
  FLog: TFileStream = nil;

{ ------------------------------------------------------------- switches }

function HasSwitch(const AValue: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 1 to ParamCount do
    if SameText(ParamStr(I), AValue) then
        Exit(True);
end;

function SwitchValue(const APrefix: string): string;
var
  I: Integer;
begin
  Result := '';
  for I := 1 to ParamCount do
    if (Pos(APrefix, ParamStr(I)) = 1) and (Length(ParamStr(I)) > Length(APrefix)) then
        Exit(Copy(ParamStr(I), Length(APrefix) + 1, MaxInt));
end;

procedure SplitNames(const AValue: string; const AList: TStrings);
var
  S: string;
begin
  AList.Clear;
  S := AValue;
  while S <> '' do
    begin
      if Pos(';', S) > 0 then
        begin
          AList.Add(Trim(Copy(S, 1, Pos(';', S) - 1)));
          S := Copy(S, Pos(';', S) + 1, MaxInt);
        end
      else
        begin
          AList.Add(Trim(S));
          S := '';
        end;
    end;
end;

procedure ApplySizeSwitch(const AForm: TForm);
var
  SizeArg: string;
  P, W, H: Integer;
begin
  SizeArg := SwitchValue('--size=');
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

procedure AnchorTopRight(AControl: TControl);
begin
  if AControl = nil then
      Exit;
  { akTop+akRight stores the offset from the top right corner of the parent as
    the control stands now, so nothing moves at the current size. }
  AControl.Anchors := [akTop, akRight];
end;

{ ------------------------------------------------------------- evidence }

function EvidencePath: string;
begin
  Result := DemoFile('run', '.log');
end;

{ The whole command line as one string, quotes kept, so a log line shows
  exactly how the demo was started.  Built from ParamStr because fpc has no
  GetCommandLineArgs. }
function CmdLineText: string;
var
  I: Integer;
begin
  Result := '';
  for I := 1 to ParamCount do
    begin
      if Result <> '' then
          Result := Result + ' ';
      if Pos(' ', ParamStr(I)) > 0 then
          Result := Result + '"' + ParamStr(I) + '"'
      else
          Result := Result + ParamStr(I);
    end;
end;

procedure EvidenceWrite(const AText: string);
var
  Line: RawByteString;
begin
  if FLog = nil then
      Exit;
  Line := RawByteString(FormatDateTime('hh:nn:ss', Now) + '  ' + AText + #13#10);
  try
    { TFileStream writes straight through to the OS handle, so there is no user
      space buffer to flush: a demo that dies mid-run leaves the lines it
      already reached. }
    FLog.WriteBuffer(Line[1], Length(Line));
  except
    { The log must never be a reason for the demo to fail. }
  end;
end;

procedure EvidenceBegin(const ATag: string);
var
  Name: string;
begin
  Name := EvidencePath;
  try
    if FileExists(Name) then
        FLog := TFileStream.Create(Name, fmOpenWrite or fmShareDenyWrite)
    else
        FLog := TFileStream.Create(Name, fmCreate or fmShareDenyWrite);
    if FLog.Size > 0 then
        FLog.Seek(0, soEnd);
    EvidenceWrite('=== ' + ATag + ' exe=' + ExtractFileName(ParamStr(0)));
    EvidenceWrite('folder=' + DemoExeDir);
    EvidenceWrite('cmdline=' + CmdLineText);
  except
    FLog := nil;
  end;
end;

procedure EvidenceNote(const ATag: string);
begin
  EvidenceWrite(ATag);
end;

procedure EvidenceFinish;
begin
  EvidenceWrite('=== end');
  FreeAndNil(FLog);
end;

{ -------------------------------------------------------------- capture }

{$IFDEF MSWINDOWS}
{ fpc's Windows unit stops at the NT-era API and does not declare PrintWindow;
  user32 always exports it.  PW_RENDERFULLCONTENT (2) is what makes it capture a
  window that another window covers, which is exactly the self-test situation. }
const
  PW_RENDERFULLCONTENT = 2;

function PrintWindow(hWnd: HWND; hdcBlt: HDC; nFlags: Cardinal): BOOL; stdcall;
  external 'user32.dll' name 'PrintWindow';
{$ENDIF}

{ True when the bitmap is not a uniform black sheet.  A capture that "succeeds"
  and produces black pixels is worse than a failed one: it looks like a demo
  whose window never painted, and the reviewer chases the wrong bug.  Sampled on
  a grid, which is enough to tell ink from no ink and costs nothing. }
function BitmapHasInk(const ABmp: Graphics.TBitmap): Boolean;
var
  X, Y, Step: Integer;
  C: TColor;
begin
  Result := False;
  if (ABmp = nil) or (ABmp.Width < 8) or (ABmp.Height < 8) then
      Exit;
  Step := Max(4, ABmp.Width div 120);
  for Y := 0 to (ABmp.Height div Step) - 1 do
    for X := 0 to (ABmp.Width div Step) - 1 do
      begin
        C := ABmp.Canvas.Pixels[X * Step, Y * Step];
        if Red(C) + Green(C) + Blue(C) > 24 then
            Exit(True);
      end;
end;

function FormBitmap(const AForm: TForm): Graphics.TBitmap;
{$IFDEF MSWINDOWS}
var
  PrevCursor: HCURSOR;
  DC: HDC;
  Ok: Boolean;
  ErrCode: DWORD;
{$ENDIF}
begin
  { Path 1: the widgetset paints the form into a bitmap on request.  Measured
    on this machine (2026-12-09, demo 297): this is the only path that returns
    the real page - PrintWindow with PW_RENDERFULLCONTENT answered TRUE with
    err=0 and delivered an all-black sheet, and a plain BitBlt from the window
    DC was equally black, while GetFormImage produced the expected white panels
    and the dark plot area.  So the portable path is tried first and the Win32
    paths only step in when it produces nothing. }
  Result := AForm.GetFormImage;
  if Result.PixelFormat <> pf24bit then
      Result.PixelFormat := pf24bit;
  EvidenceNote(Format('getformimage %dx%d ink=%s',
    [Result.Width, Result.Height, BoolToStr(BitmapHasInk(Result), True)]));
{$IFDEF MSWINDOWS}
  if not BitmapHasInk(Result) then
    begin
      Result.Free;
      Result := Graphics.TBitmap.Create;
      Result.PixelFormat := pf24bit;
      Result.Width := Max(1, AForm.Width);
      Result.Height := Max(1, AForm.Height);
      Ok := PrintWindow(AForm.Handle, Result.Canvas.Handle, PW_RENDERFULLCONTENT);
      ErrCode := GetLastError;
      EvidenceNote(Format('printwindow size=%dx%d ok=%s err=%d ink=%s',
        [AForm.Width, AForm.Height, BoolToStr(Ok, True), ErrCode,
         BoolToStr(BitmapHasInk(Result), True)]));
      if (not Ok) or (not BitmapHasInk(Result)) then
        begin
          { A window-DC blit also paints the mouse pointer, so the cursor is
            nulled for the copy and restored right after. }
          PrevCursor := SetCursor(0);
          ShowCursor(False);
          try
            DC := GetWindowDC(AForm.Handle);
            try
              Ok := BitBlt(Result.Canvas.Handle, 0, 0, AForm.Width, AForm.Height,
                DC, 0, 0, SRCCOPY);
            finally
              ReleaseDC(AForm.Handle, DC);
            end;
          finally
            ShowCursor(True);
            SetCursor(PrevCursor);
          end;
          EvidenceNote('bitblt fallback ok=' + BoolToStr(Ok, True) +
            ' ink=' + BoolToStr(BitmapHasInk(Result), True));
        end;
    end;
{$ENDIF}
end;

function SaveBitmapAs(ABitmap: Graphics.TBitmap; const AFileName: string): Boolean;
var
  Ext: string;
  Png: TPortableNetworkGraphic;
  Jpg: TJPEGImage;
begin
  Result := False;
  Ext := LowerCase(ExtractFileExt(AFileName));
  try
    if Ext = '.png' then
      begin
        Png := TPortableNetworkGraphic.Create;
        try
          Png.Assign(ABitmap);
          Png.SaveToFile(AFileName);
        finally
          Png.Free;
        end;
      end
    else if (Ext = '.jpg') or (Ext = '.jpeg') then
      begin
        Jpg := TJPEGImage.Create;
        try
          Jpg.CompressionQuality := 88;
          Jpg.Assign(ABitmap);
          Jpg.SaveToFile(AFileName);
        finally
          Jpg.Free;
        end;
      end
    else
        ABitmap.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  except
    { a failed capture must leave a note, never take the demo down }
    on E: Exception do
      EvidenceNote('save failed ' + ExtractFileName(AFileName) + ': ' +
        E.ClassName + ' ' + E.Message);
  end;
end;

function CaptureForm(const AForm: TForm; const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  Result := False;
  if not AForm.Visible then
    begin
      EvidenceNote('capture skipped: form not visible');
      Exit;
    end;
  Bmp := FormBitmap(AForm);
  try
    Result := SaveBitmapAs(Bmp, AFileName);
  finally
    Bmp.Free;
  end;
  EvidenceNote('screen=' + ExtractFileName(AFileName) + ' ok=' +
    BoolToStr(Result, True));
end;

procedure RasterToBitmap(const ACanvas: TLearnCanvas; const ABitmap: Graphics.TBitmap);
var
  Stream: TMemoryStream;
begin
  if ACanvas = nil then
      Exit;
  Stream := TMemoryStream.Create;
  try
    ACanvas.Flush;
    ACanvas.Raster.SaveToBmp24Stream(Stream);
    Stream.Position := 0;
    ABitmap.LoadFromStream(Stream);
  finally
    Stream.Free;
  end;
end;

initialization
finalization
  if FLog <> nil then
      FreeAndNil(FLog);
end.
