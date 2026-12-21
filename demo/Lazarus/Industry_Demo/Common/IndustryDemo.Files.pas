unit IndustryDemo.Files;

{

  File location rules for the industry demo suite (297..489), FPC/Lazarus port.

  Ported from S:\Industry_Demo\Common\IndustryDemo.Files.pas.  Only the unit
  names changed (System.SysUtils -> SysUtils): the rule itself is untouched,
  because it is the contract the whole suite is built on.

  Every demo ships as one .exe in ..\Binary and nothing else.  That means a
  demo may only touch files that sit in the same folder as the executable, and
  every name is derived from the executable name:

      <exe base name>_<description><extension>

  so a picture written by _297_Industry_SpcControl.exe is called
  _297_Industry_SpcControl_chart.png, a run log is
  _297_Industry_SpcControl_run.log, and an input table is
  _297_Industry_SpcControl_data.json.  A dozen demos can therefore share one
  folder without a single name collision, and the whole folder can be copied
  to another machine, another drive or a USB stick and still work: no demo
  path is absolute and no demo uses a sub directory.

  Everything here is a pure string function: no IO, no state, no raising.

}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes;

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

{ Alias of DemoFile under the name the migrated call sites already spell. }
function DemoOutFile(const ADescription, AExtension: string): string;

{ Same rule, but for a short name a reader sees in a log:
  'preview.png' -> '_297_Industry_SpcControl_preview.png'. }
function DemoNamedFile(const ASuffix: string): string;

{ What a reader should see instead of the file name. The naming rule above
  forces the executable prefix in front of every name, and the input pictures
  carry an extra category word ('photos_'), so an unmodified base name puts
  '_424_Ballast_photos_track_clean' in a grid cell where the source showed
  'track_clean'. This drops the prefix and the category word and nothing else;
  a name that does not carry them is returned unchanged. Display only - the
  file itself is still reached through its full path. }
function DemoBaseName(const AFile: string): string;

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

function DemoBaseName(const AFile: string): string;
const
  { the category words this suite uses between the prefix and the description }
  Categories: array[0..3] of string = ('photos_', 'images_', 'pics_', 'shots_');
var
  Base, Head: string;
  I: Integer;
begin
  Base := ChangeFileExt(ExtractFileName(AFile), '');
  Head := DemoExeBase + '_';
  if Copy(Base, 1, Length(Head)) = Head then
    Base := Copy(Base, Length(Head) + 1, MaxInt);
  for I := Low(Categories) to High(Categories) do
    if Copy(Base, 1, Length(Categories[I])) = Categories[I] then
      begin
        Base := Copy(Base, Length(Categories[I]) + 1, MaxInt);
        Break;
      end;
  Result := Base;
end;

end.
