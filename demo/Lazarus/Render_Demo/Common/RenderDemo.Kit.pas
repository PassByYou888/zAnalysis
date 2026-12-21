unit RenderDemo.Kit;

{
  Small runtime kit shared by every ported Render_Demo (Lazarus/FPC).

  Responsibilities
  ----------------
    * the only path builder the demos are allowed to use: files live next to the
      exe and carry the exe base name as prefix, so a demo folder can be copied
      anywhere and still run (owner rule 9);
    * command line reading (--auto, --frames=N, --ui-shot, --p0=.., ...);
    * an append-only trace so a run that dies still leaves a readable log;
    * PNG saving for a TMRaster without pulling LCL into the scene layer.

  Deliberately no LCL here: the scene units and this kit compile in a plain FPC
  program too, which keeps the drawing layer testable without a window.
}

{$MODE DELPHI}{$H+}

interface

uses
  {$IFDEF MSWINDOWS}Windows,{$ENDIF}
  SysUtils, Classes,
  Z.Core, Z.Geometry2D, Z.MemoryRaster;

{ Executable folder with a trailing delimiter; never empty. }
function ExeFolder: string;
{ Executable base name without extension, e.g. _217_PrimitiveLanguage. }
function ExeBase: string;
{ ExeFolder + ExeBase + ASuffix: the only place a demo may read or write. }
function ArtifactPath(const ASuffix: string): string;

{ Value of "--key=value"; '' when the switch is absent. }
function ArgValue(const Key: string): string;
{ True when the exact switch is present (case insensitive). }
function HasArg(const Value: string): Boolean;
{ Parses "WxH" (for example from --size=) and returns False when unusable. }
function TryParseSize(const S: string; out W, H: Integer): Boolean;

{ Opens the run log for this process: the previous file is removed so one log
  describes one run, and every later Trace line is appended and flushed. }
procedure TraceStart;
{ Appends "yyyy-mm-dd hh:nn:ss.zzz  text" and flushes immediately. }
procedure Trace(const AText: string);
{ Closes the trace handle; safe to call more than once. }
procedure TraceFinish;

{ Flushes AEngine and saves ARaster as PNG.  Returns False when the file did not
  appear, so a caller can never report success for a missing artifact. }
function SaveRasterPNG(ARaster: TMRaster; const FileName: string): Boolean;

function FileBytes(const FileName: string): Int64;

{ Milliseconds from a monotonic high resolution counter.  GetTickCount64 only
  ticks about every 16 ms on Windows, so it reports 0 for the fast procedural
  builds (Voronoi, Tunnel); every demo that prints a build time should use this
  instead so the number is real. }
function PerfMs: Double;

{ Which backend is presenting the live page right now.

  The scenes draw their own labels - "LIVE OPENGL CANVAS" in the eyebrow and in
  the footer sentence - and every demo now ships both paths, so that sentence
  would be false half the time.  The host writes this flag whenever the path
  changes and the scenes ask for the text instead of hardcoding the word. }
var
  CanvasIsGL: Boolean = True;

{ 'LIVE OPENGL CANVAS' or 'LIVE RASTER CANVAS', for the headings. }
function CanvasLabel: string;
{ 'live OpenGL canvas' or 'live raster canvas', for the footer sentences. }
function CanvasLabelLower: string;
{ 'OpenGL' or 'raster': the bare word a page uses when it names the backend. }
function CanvasWord: string;
{ The same word in capitals, for headings such as "... CANVAS / EDGE TO EDGE". }
function CanvasWordUpper: string;
{ The unit that is actually presenting the page, for the footer's BACKEND note. }
function CanvasBackend: string;

implementation
var
  GTracePath: string = '';
  GTraceOpen: Boolean = False;
  { First counter reading, subtracted so PerfMs starts near zero and keeps its
    full precision. }
  GPerfOrigin: Double = 0;

function ExeFolder: string;
begin
  Result := ExtractFilePath(ParamStr(0));
  if Result = '' then
      Result := IncludeTrailingPathDelimiter(GetCurrentDir);
end;

function ExeBase: string;
begin
  Result := ChangeFileExt(ExtractFileName(ParamStr(0)), '');
  if Result = '' then
      Result := 'demo';
end;

function ArtifactPath(const ASuffix: string): string;
begin
  Result := ExeFolder + ExeBase + ASuffix;
end;

function ArgValue(const Key: string): string;
var
  I, P: Integer;
  S: string;
begin
  Result := '';
  for I := 1 to ParamCount do
    begin
      S := ParamStr(I);
      P := Pos(Key, S);
      if (P = 1) and (Length(S) > Length(Key)) then
          Exit(Copy(S, Length(Key) + 1, MaxInt));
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

function TryParseSize(const S: string; out W, H: Integer): Boolean;
var
  P: Integer;
  T: string;
begin
  Result := False;
  W := 0;
  H := 0;
  T := Trim(S);
  P := Pos('X', UpperCase(T));
  if P = 0 then
      Exit;
  W := StrToIntDef(Trim(Copy(T, 1, P - 1)), 0);
  H := StrToIntDef(Trim(Copy(T, P + 1, MaxInt)), 0);
  Result := (W > 0) and (H > 0);
end;

procedure TraceStart;
var
  F: TextFile;
begin
  { Idempotent: the .lpr starts tracing before the form exists, and FormCreate
    calls this again for a demo launched without the probe.  A second call must
    not wipe the lines the first one already wrote. }
  if GTraceOpen then
      Exit;
  GTracePath := ArtifactPath('_run.log');
  { One log per run: the file describes this run only, and is created now so a
    crash before the first Trace still leaves the file in place. }
  try
    if FileExists(GTracePath) then
        DeleteFile(GTracePath);
    AssignFile(F, GTracePath);
    Rewrite(F);
    CloseFile(F);
    GTraceOpen := True;
  except
    { A demo must never die because its own log is read only. }
    GTraceOpen := False;
  end;
end;

procedure Trace(const AText: string);
var
  F: TextFile;
  Line: string;
begin
  if not GTraceOpen then
      Exit;
  Line := FormatDateTime('yyyy-mm-dd hh:nn:ss.zzz', Now) + '  ' + AText;
  try
    AssignFile(F, GTracePath);
    { Append mode: rewriting would throw away the history a frozen run needs. }
    Append(F);
    try
      WriteLn(F, Line);
    finally
      CloseFile(F);
    end;
  except
    { Ignore: tracing must never be the reason a demo stops. }
  end;
end;

procedure TraceFinish;
begin
  GTraceOpen := False;
end;

function SaveRasterPNG(ARaster: TMRaster; const FileName: string): Boolean;
begin
  Result := False;
  if ARaster = nil then
      Exit;
  { TMRaster picks the encoder from the extension (.png/.bmp/.jpg). }
  ARaster.SaveToFile(FileName);
  Result := FileExists(FileName) and (FileBytes(FileName) > 0);
end;

function FileBytes(const FileName: string): Int64;
var
  SR: TSearchRec;
begin
  Result := 0;
  if FindFirst(FileName, faAnyFile, SR) = 0 then
    try
      Result := SR.Size;
    finally
      FindClose(SR);
    end;
end;

function PerfMs: Double;
{$IFDEF MSWINDOWS}
var
  F, C: Int64;
  V: Double;
begin
  { QueryPerformanceFrequency / Counter: both are guaranteed to succeed on any
    Windows this demo runs on, so no fallback branch is needed.

    The arithmetic has to be done in Double explicitly.  Written the obvious way,

      Result := C * 1000.0 / F;

    an untyped real literal takes the narrowest floating type that holds it
    exactly, so 1000.0 is a Single here, Int64 * Single promotes the whole
    expression to Single, and a counter value of ~6.6e7 ms (18 h of uptime) has
    only 4 ms of resolution in Single.  Every budget printed by these demos came
    out as a multiple of four, which is how the defect was found.

    Subtracting the first reading also keeps the magnitudes small, so no
    precision is spent on the epoch. }
  QueryPerformanceFrequency(F);
  QueryPerformanceCounter(C);
  if F <= 0 then
    begin
      Result := 0;
      Exit;
    end;
  V := Double(C) * 1000.0 / Double(F);
  if GPerfOrigin = 0 then
      GPerfOrigin := V;
  Result := V - GPerfOrigin;
end;
{$ELSE}
var
  T: Double;
begin
  T := Now;
  Result := T * 24 * 60 * 60 * 1000;
end;
{$ENDIF}

function CanvasLabel: string;
begin
  if CanvasIsGL then
      Result := 'LIVE OPENGL CANVAS'
  else
      Result := 'LIVE RASTER CANVAS';
end;

function CanvasWord: string;
begin
  if CanvasIsGL then
      Result := 'OpenGL'
  else
      Result := 'raster';
end;

function CanvasWordUpper: string;
begin
  if CanvasIsGL then
      Result := 'OPENGL'
  else
      Result := 'RASTER';
end;

function CanvasBackend: string;
begin
  if CanvasIsGL then
      Result := 'Z.DrawEngine.LCL.OpenGL'
  else
      Result := 'Z.DrawEngine raster';
end;

function CanvasLabelLower: string;
begin
  if CanvasIsGL then
      Result := 'live OpenGL canvas'  else
      Result := 'live raster canvas';
end;

end.