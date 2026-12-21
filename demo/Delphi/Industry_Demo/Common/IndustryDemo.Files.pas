unit IndustryDemo.Files;

{

  File location rules for the industry demo suite (297..465).

  Every demo ships as one .exe in ..\Binary and nothing else.  That means a
  demo may only touch files that sit in the same folder as the executable, and
  every name is derived from the executable name:

      <exe base name>_<description><extension>

  so a picture written by _297_Industry_SpcControl.exe is called
  _297_Industry_SpcControl_preview.png, a run log is
  _297_Industry_SpcControl_run.log, and an input table is
  _297_Industry_SpcControl_data.json.  A dozen demos can therefore share one
  folder without a single name collision, and the whole folder can be copied
  to another machine, another drive or a USB stick and still work: no demos
  path is absolute and no demo uses a sub directory.

  Why a shared unit instead of one helper per demo: a demo that computed its
  own folder once used 'data\<demo>' and the next one used '..\out'; the two
  conventions made the acceptance pass read two different layouts.  One
  function keeps every demo on the same rule, and keeps the rule in one place
  when it changes.

  Everything here is a pure string function: no IO, no state, no raising.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.IOUtils;

{ Folder of the running executable, with a trailing delimiter.  This is the
  only folder a demo is allowed to read or write. }
function DemoExeDir: string;

{ File name of the running executable without extension, used as the prefix of
  every file the demo creates. }
function DemoExeBase: string;

{ <exe dir><exe base>_<ADescription><AExtension>.
  ADescription must not contain a path delimiter; AExtension must start with a
  dot.  Both are passed through unchanged so the caller sees exactly what it
  asked for. }
function DemoFile(const ADescription, AExtension: string): string;

{ Alias of DemoFile under the name the migrated call sites already spell.
  LearnDemo.VclHost publishes the same function for the demos that use the
  VCL host; both must stay the same rule, which is why this one just forwards. }
function DemoOutFile(const ADescription, AExtension: string): string;

{ Same rule, but for the short names a reader sees in a log:
  'preview.png' -> '_297_Industry_SpcControl_preview.png'.  Convenience for the
  many call sites that already spell the whole suffix as one string. }
function DemoNamedFile(const ASuffix: string): string;

implementation

function DemoExeDir: string;
begin
  Result := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0)));
end;

function DemoExeBase: string;
begin
  Result := ChangeFileExt(ExtractFileName(ParamStr(0)), '');
end;

function DemoFile(const ADescription, AExtension: string): string;
begin
  Result := DemoExeDir + DemoExeBase + '_' + ADescription + AExtension;
end;

function DemoOutFile(const ADescription, AExtension: string): string;
begin
  Result := DemoFile(ADescription, AExtension);
end;

function DemoNamedFile(const ASuffix: string): string;
begin
  Result := DemoExeDir + DemoExeBase + '_' + ASuffix;
end;

end.
