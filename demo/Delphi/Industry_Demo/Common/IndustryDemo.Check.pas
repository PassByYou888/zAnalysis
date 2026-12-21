unit IndustryDemo.Check;

{
  Shared acceptance checker for the V:\ industry demo series (_297.._300).

  Every demo must prove its numbers, not its looks.  The host
  (LearnDemo.Host) turns --selftest into preview.png + ui.png + selftest.txt and
  fails the process when the report contains TOTAL_FAIL=0 or more.  This unit is
  the single place that formats that report, so all four demos share identical
  output grammar and a broken demo cannot quietly "pass" by printing nothing.

  Design notes:
  * a check is a name plus a boolean plus a human readable detail string;
    the detail is written even on PASS, because a passing number without its
    value is not evidence;
  * close-enough comparisons take an explicit tolerance; no default, otherwise
    callers silently relax the check;
  * the report always ends with TOTAL_FAIL, even when every check passed, so the
    host parser has one stable anchor;
  * all run-time files (trace, crash log, sample inputs, screenshots) live
    under <exe folder>\data\<DemoFolder>\, never in a sibling of the exe.
    A copied Binary folder must therefore keep every demo self-contained.
}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.StrUtils,
  FMX.Forms;

type
  TDemoChecks = class
  private
    FLines: TStringList;
    FPass: Integer;
    FFail: Integer;
  public
    constructor Create;
    destructor Destroy; override;
    { Records one assertion. Detail is free text: expected/actual values,
      the formula used, or why the check exists. }
    procedure Check(const AName: string; const AOk: Boolean;
      const ADetail: string = '');
    { Absolute-tolerance comparison. Tol must be positive. }
    procedure CheckClose(const AName: string; const AActual, AExpected,
      ATol: Double);
    { Convenience wrapper for "the call must refuse bad input". }
    procedure CheckRejected(const AName: string; const AWasAccepted: Boolean;
      const ADetail: string = '');
    function Report: string;
    property PassCount: Integer read FPass;
    property FailCount: Integer read FFail;
  end;

{ Stable fixed-point formatting shared by demo labels and reports. }
function DemoNum(const V: Double; const Digits: Integer = 4): string;

{ Writes exception class + message to TargetFile.  Used by the demos because a
  GUI process that dies inside the FMX message loop leaves no console output:
  without this file, an automated run looks like a hang. }
procedure LogCrash(const E: Exception; const TargetFile: string);

{ Installs the same logger as Application.OnException and terminates with a
  non-zero exit code, so a crashed demo can never be mistaken for a pass.
  The handler must be a method (FMX event types are "of object"), hence the
  guard object below.  It is intentionally never freed: it must outlive the
  message loop, which is the last thing a demo runs. }
procedure InstallCrashLog(const TargetFile: string);

{ Appends one stage line to TargetFile.  A GUI demo that dies inside a drawing
  routine cannot print a stack trace, but the last stage it reached pinpoints
  the fault in seconds.  Failures are swallowed on purpose: tracing must never
  be the reason a demo stops working. }
procedure TraceStage(const TargetFile, AStage: string);

{ Resolves the only writable folder of a demo: the folder that holds the
  executable (..\Binary).  DemoFolder is accepted for source compatibility and
  is deliberately not used as a directory name; a demo writes straight into
  that folder, because a packaged Binary has to run as one flat set. }
function DemoDataDir(const DemoFolder: string): string;

{ Resolves one artefact name beside the executable:
  <exe base>_<FileName base><FileName ext>.  Nothing above the executable
  folder is ever touched: a packaged Binary must run on its own, and two demos
  sharing the folder can never overwrite each other's files. }
function DemoPath(const DemoFolder, FileName: string): string;

{ One-call bootstrap used by every industry demo:
    * clears the previous run's crash log and stage trace (a stale log is worse
      than none, it makes the next reader chase a fault that no longer exists);
    * installs the crash guard;
    * returns the stage-trace path for the caller to pass to its scene.
  DemoFolder is the folder name next to the executable, e.g.
  '_297_Industry_SpcControl'. }
function DemoBoot(const DemoFolder: string): string;

implementation

type
  { Owns the crash file path and exposes an "of object" handler that FMX can
    assign to Application.OnException. }
  TDemoCrashGuard = class
  private
    FTarget: string;
  public
    constructor Create(const ATarget: string);
    procedure Handle(Sender: TObject; E: Exception);
  end;

constructor TDemoCrashGuard.Create(const ATarget: string);
begin
  inherited Create;
  FTarget := ATarget;
end;

procedure TDemoCrashGuard.Handle(Sender: TObject; E: Exception);
begin
  LogCrash(E, FTarget);
  Halt(1);
end;

constructor TDemoChecks.Create;
begin
  inherited Create;
  FLines := TStringList.Create;
  FPass := 0;
  FFail := 0;
end;

destructor TDemoChecks.Destroy;
begin
  FLines.Free;
  inherited Destroy;
end;

procedure TDemoChecks.Check(const AName: string; const AOk: Boolean;
  const ADetail: string);
var
  Prefix: string;
begin
  if AOk then
    begin
      Inc(FPass);
      Prefix := 'PASS  ';
    end
  else
    begin
      Inc(FFail);
      Prefix := 'FAIL  ';
    end;
  FLines.Add(Prefix + AName + '  ' + ADetail);
end;

procedure TDemoChecks.CheckClose(const AName: string; const AActual, AExpected,
  ATol: Double);
var
  Detail: string;
begin
  Detail := Format('actual=%s expected=%s tol=%s',
    [DemoNum(AActual), DemoNum(AExpected), DemoNum(ATol)]);
  Check(AName, Abs(AActual - AExpected) <= ATol, Detail);
end;

procedure TDemoChecks.CheckRejected(const AName: string;
  const AWasAccepted: Boolean; const ADetail: string);
begin
  Check(AName, not AWasAccepted,
    IfThen(ADetail = '', 'call must be rejected', ADetail));
end;

function TDemoChecks.Report: string;
var
  Tail: TStringList;
begin
  Tail := TStringList.Create;
  try
    Tail.Assign(FLines);
    Tail.Add('CHECKS=' + IntToStr(FPass + FFail) +
      ' PASS=' + IntToStr(FPass) + ' FAIL=' + IntToStr(FFail));
    Tail.Add('TOTAL_FAIL=' + IntToStr(FFail));
    Result := Tail.Text;
  finally
    Tail.Free;
  end;
end;

function DemoNum(const V: Double; const Digits: Integer = 4): string;
var
  D: Integer;
  Fmt: string;
begin
  D := Digits;
  if (D < 0) or (D > 12) then
      D := 4;
  Fmt := '0';
  if D > 0 then
      Fmt := Fmt + '.' + StringOfChar('#', D);
  Result := FormatFloat(Fmt, V);
  { The report is consumed by tools that expect '.' as the decimal separator,
    independent of the user locale. }
  Result := StringReplace(Result, ',', '.', [rfReplaceAll]);
end;

procedure LogCrash(const E: Exception; const TargetFile: string);
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('EXCEPTION ' + E.ClassName);
    Lines.Add(E.Message);
    if ExtractFilePath(TargetFile) <> '' then
        ForceDirectories(ExtractFilePath(TargetFile));
    try
      Lines.SaveToFile(TargetFile);
    except
      { A failure while writing the crash log must not raise a second
        exception on top of the first. }
    end;
  finally
    Lines.Free;
  end;
end;

procedure InstallCrashLog(const TargetFile: string);
var
  Guard: TDemoCrashGuard;
begin
  Guard := TDemoCrashGuard.Create(TargetFile);
  Application.OnException := Guard.Handle;
end;

procedure TraceStage(const TargetFile, AStage: string);
var
  Lines: TStringList;
begin
  { TStringList append instead of AssignFile/Append: the Pascal Text record keeps
    a raw pointer into the filename string, and on a network share the Append
    path faulted on the second call.  The file is tiny, so rewriting it is
    cheaper than debugging that pointer. }
  try
    if ExtractFilePath(TargetFile) <> '' then
        ForceDirectories(ExtractFilePath(TargetFile));
    Lines := TStringList.Create;
    try
      if FileExists(TargetFile) then
        try
          Lines.LoadFromFile(TargetFile);
        except
          { A half-written trace must not break the run; start a fresh one. }
          Lines.Clear;
        end;
      Lines.Add(FormatDateTime('hh:mm:ss.zzz', Now) + '  ' + AStage);
      Lines.SaveToFile(TargetFile);
    finally
      Lines.Free;
    end;
  except
    { Diagnostics must not become a failure source. }
  end;
end;

function DemoDataDir(const DemoFolder: string): string;
begin
  { The only writable folder is the one that holds the executable.  DemoFolder
    is kept in the signature so existing call sites still read naturally, but it
    no longer names a directory: the demo name already travels inside every file
    name (DemoPath), which is what keeps one flat folder collision free. }
  Result := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0)));
end;

function DemoPath(const DemoFolder, FileName: string): string;
var
  Base, Ext: string;
begin
  Base := ChangeFileExt(FileName, '');
  Ext := ExtractFileExt(FileName);
  Result := DemoDataDir(DemoFolder) +
    ChangeFileExt(ExtractFileName(ParamStr(0)), '') + '_' + Base + Ext;
end;

function DemoBoot(const DemoFolder: string): string;
var
  ErrorFile: string;
begin
  ErrorFile := DemoPath(DemoFolder, 'runtime_error.txt');
  Result := DemoPath(DemoFolder, 'runtime_trace.txt');
  DeleteFile(ErrorFile);
  DeleteFile(Result);
  InstallCrashLog(ErrorFile);
  TraceStage(Result, 'boot exe=' + ParamStr(0));
end;

end.
