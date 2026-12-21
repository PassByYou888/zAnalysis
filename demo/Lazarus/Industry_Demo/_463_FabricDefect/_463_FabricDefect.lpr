program _463_FabricDefect;

{

  Demo 463 - cloth surface defects: fifty trade names folded onto eight
  physical quantities, eight general operators, one constant set, one frame.
  Lazarus/FPC entry point.

  Ported from S:\Industry_Demo\_463_FabricDefect\_463_FabricDefect.dpr.  The
  measurement and the six page compositions are the author's code and are
  reused unchanged (_463_FabricScene.pas, _463_Z.Industry.FabricDefect.pas); the
  window is _463_FabForm and the pipe to the scene is _463_FabStage.

  The ten photographs travel beside the executable, not inside it:

    _463_FabricDefect_photos_<name>.jpg

  Copy the folder with the exe and the demo runs from anywhere.

  Switches:
    --selftest            write selftest.txt + page1..6.png + ui.jpg, then exit
    --shot=<file>         write one window shot and exit
    --page=<1..6>         open on that page
    --size=<w>x<h>        client size, applied before the window is shown
    --photos=<dir>        photographs from outside the executable
    --dumpui              write <exe>_ui_tree.txt and exit (port only)
    --click=A;B           press named controls in order (port only)

  Binary lands in ..\Binary, intermediates in ..\Temp\dcu\_463_FabricDefect, and
  every artefact a run writes sits beside the executable.

}

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Classes, SysUtils, Forms, Controls, Dialogs, ExtCtrls, StdCtrls, Buttons,
  {$IFDEF MSWINDOWS}
  Windows,
  {$ENDIF}
  IndustryDemo.Files, IndustryDemo.Host,
  _463_FabForm;

{ Finds a control anywhere in the window.  Form.FindComponent only sees the
  controls the form owns, and a .lfm nests some of them inside panels, so the
  search walks the control tree as well. }
function FindAny(AControl: TWinControl; const AName: string): TControl;
var
  I: Integer;
  C: TControl;
begin
  Result := AControl.FindComponent(AName) as TControl;
  if Result <> nil then
      Exit;
  for I := 0 to AControl.ControlCount - 1 do
    begin
      C := AControl.Controls[I];
      if SameText(C.Name, AName) then
        begin
          Result := C;
          Exit;
        end;
      if C is TWinControl then
        begin
          Result := FindAny(TWinControl(C), AName);
          if Result <> nil then
              Exit;
        end;
    end;
end;

type
  { Drives the controls named on the command line, one per timer tick, and
    closes any modal dialog a click may open - the About page is a real modal
    and an automated sweep must not stop on it. }
  TClickDriver = class
  private
    FForm: TForm;
    FNames: TStringList;
    FStep: Integer;
    FHold: Integer;
    FIndex: Integer;
    FStarted: QWord;
    FTimer: TTimer;
    FWatch: TTimer;
    procedure Tick(Sender: TObject);
    procedure Watch(Sender: TObject);
  public
    constructor Create(AForm: TForm; const ANames: TStringList;
      const AStep, AHold: Integer);
    destructor Destroy; override;
  end;

constructor TClickDriver.Create(AForm: TForm; const ANames: TStringList;
  const AStep, AHold: Integer);
begin
  inherited Create;
  FForm := AForm;
  FNames := ANames;
  FStep := AStep;
  FHold := AHold;
  FIndex := 0;
  FStarted := GetTickCount64;
  FTimer := TTimer.Create(nil);
  FTimer.Interval := 400;
  FTimer.OnTimer := @Tick;
  FTimer.Enabled := True;
  FWatch := TTimer.Create(nil);
  FWatch.Interval := 250;
  FWatch.OnTimer := @Watch;
  FWatch.Enabled := True;
end;

destructor TClickDriver.Destroy;
begin
  FWatch.Free;
  FTimer.Free;
  inherited Destroy;
end;

procedure TClickDriver.Tick(Sender: TObject);
var
  Ctrl: TControl;
  Btn: TButton;
  Name: string;
begin
  FTimer.Enabled := False;
  if FIndex < FNames.Count then
    begin
      Name := FNames[FIndex];
      Inc(FIndex);
      Ctrl := FindAny(FForm, Name);
      { Two kinds of pressable control live on this window: the buttons in the
        .lfm are TButton, the six page tabs are TSpeedButton.  Both are driven,
        and the log says which one was actually hit. }
      if Ctrl is TButton then
        begin
          Btn := TButton(Ctrl);
          EvidenceNote('click ' + Name);
          Btn.Click;
        end
      else if Ctrl is TSpeedButton then
        begin
          EvidenceNote('click ' + Name);
          TSpeedButton(Ctrl).Click;
        end
      else if Ctrl = nil then
          EvidenceNote('click target not found: ' + Name)
      else
          EvidenceNote('click target is not pressable: ' + Name + ' ' + Ctrl.ClassName);
    end;
  if FIndex >= FNames.Count then
    begin
      { Everything was pressed; let the last action draw, then close the way a
        user would. }
      if GetTickCount64 - FStarted >= QWord(FHold) then
        begin
          FTimer.Enabled := False;
          FWatch.Enabled := False;
          FForm.Close;
          Exit;
        end;
    end;
  FTimer.Interval := FStep;
  FTimer.Enabled := True;
end;

procedure TClickDriver.Watch(Sender: TObject);
begin
  { Only forms other than the demo window are closed, so the sweep can never
    close the demo itself. }
  if (Screen.ActiveCustomForm <> nil) and (Screen.ActiveCustomForm <> FForm) then
    begin
      EvidenceNote('close modal ' + Screen.ActiveCustomForm.ClassName);
      Screen.ActiveCustomForm.Close;
    end;
end;

{ Stage trace: a run that dies still leaves the last stage it reached. }
procedure Stage(const AText: string);
var
  F: TextFile;
  S: string;
begin
  S := DemoOutFile('trace', '.txt');
  AssignFile(F, S);
  if FileExists(S) then Append(F) else Rewrite(F);
  try
    WriteLn(F, FormatDateTime('hh:nn:ss.zzz', Now) + ' ' + AText);
  finally
    CloseFile(F);
  end;
end;

var
  Shot, ClickList, DumpFile, PageArg: string;
  Names: TStringList;
  Driver: TClickDriver;

procedure RunShell;
begin
  Stage('main: boot start');
  FabForm463.Show;
  Application.ProcessMessages;
  PageArg := SwitchValue('--page=');
  FabForm463.Boot(PageArg, DemoExeDir, HasSwitch('--selftest'));
  Stage('main: boot done');

  if HasSwitch('--selftest') then
    begin
      if FabForm463.FaultCount = 0 then Halt(0) else Halt(1);
    end;

  DumpFile := DemoFile('ui_tree', '.txt');
  if HasSwitch('--dumpui') then
    begin
      Application.ProcessMessages;
      with TStringList.Create do
        try
          Text := FabForm463.UiTree;
          SaveToFile(DumpFile);
        finally
          Free;
        end;
      FabForm463.Hide;
      Halt(0);
    end;

  Shot := SwitchValue('--shot=');
  if Shot <> '' then
    begin
      Application.ProcessMessages;
      if not FabForm463.Shot(Shot) then Halt(3);
      FabForm463.ReleaseHeavy;
      Halt(0);
    end;

  ClickList := SwitchValue('--click=');
  if ClickList <> '' then
    begin
      Names := TStringList.Create;
      SplitNames(ClickList, Names);
      Driver := TClickDriver.Create(FabForm463, Names,
        StrToIntDef(SwitchValue('--step='), 700),
        StrToIntDef(SwitchValue('--hold='), 1400));
      Application.Run;
      { The driver closed the window, so Run returned; the list outlives it. }
      Driver.Free;
      Names.Free;
      Halt(0);
    end;

  Application.Run;
end;

begin
  { The Delphi shell called SetProcessDPIAware.  fpc's Windows unit does not
    declare it and the LCL manifest already marks the process dpi aware, so the
    call is left out rather than declared external for no gain. }
  Application.Initialize;
  Application.Title := '463 FabricDefect';
  Application.CreateForm(TFabForm, FabForm463);
  ApplySizeSwitch(FabForm463);

  try
    RunShell;
  except
    on E: Exception do
      begin
        Stage('unhandled ' + E.ClassName + ': ' + E.Message);
        EvidenceNote('unhandled ' + E.ClassName + ': ' + E.Message);
        EvidenceFinish;
        { 9: the run died, and the log above says where }
        Halt(9);
      end;
  end;
end.
