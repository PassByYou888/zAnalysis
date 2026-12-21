program _462_GearContact;

{

  Demo 462 - gear tooth contact pattern: the five ways a shop decides, priced.
  Lazarus/FPC entry point.

  Ported from S:\Industry_Demo\_462_GearContact\_462_GearContact.dpr.  The
  window is _462_GearForm (layout in _462_GearForm.lfm); the arithmetic and the
  money block are _462_GearBench, which drives Z.Industry.GearContact.  This
  file only wires the window to the shell:

    --selftest          run the bench, save preview + ui.jpg + selftest.txt
    --shot=<file>       render once and save the client area
    --size=<w>x<h>      set the client size before rendering
    --dumpui            write <exe>_ui_tree.txt and exit (port only)
    --click=A;B         press named controls in order; a modal dialog a click
                        opens is closed by the driver, so the sweep cannot stop
    --step=<ms>         ms between clicks (default 700)
    --hold=<ms>         ms to stay alive after the last click (default 1400)

  Binary lands in ..\Binary, intermediates in ..\Temp\dcu\_462_GearContact, and
  every artefact a run writes sits beside the executable.

}

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Classes, SysUtils, Forms, Controls, Dialogs, ExtCtrls, StdCtrls,
  {$IFDEF MSWINDOWS}
  Windows,
  {$ENDIF}
  IndustryDemo.Files, IndustryDemo.Host,
  _462_GearForm;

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
      Ctrl := FForm.FindComponent(Name) as TControl;
      if Ctrl is TButton then
        begin
          Btn := TButton(Ctrl);
          EvidenceNote('click ' + Name);
          if Assigned(Btn.OnClick) then
              Btn.OnClick(Btn);
        end
      else
          EvidenceNote('click target not found: ' + Name);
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

procedure WriteSelfTest(const AForm: TGearForm; const AFile: string);
var
  Lines: TStringList;
  Fails: Integer;
begin
  Fails := AForm.FaultCount;
  Lines := TStringList.Create;
  try
    Lines.Text := AForm.ReportText;
    Lines.Add('preview=' + DemoOutFile('preview', '.png'));
    Lines.Add('ui=' + DemoOutFile('ui', '.jpg'));
    Lines.Add('exe=' + ParamStr(0));
    Lines.Add(Format('client=%dx%d', [AForm.ClientWidth, AForm.ClientHeight]));
    if Fails = 0 then Lines.Add('result=PASS') else Lines.Add('result=FAIL');
    Lines.SaveToFile(AFile);
  finally
    Lines.Free;
  end;
end;

procedure RunSelfTest(const AForm: TGearForm);
var
  Preview, Ui, Report: string;
  Fails: Integer;
begin
  Preview := DemoOutFile('preview', '.png');
  Ui := DemoOutFile('ui', '.jpg');
  Report := DemoOutFile('selftest', '.txt');

  Stage('selftest: show');
  AForm.Show;
  Application.ProcessMessages;
  Stage('selftest: shown');
  Sleep(180);
  Application.ProcessMessages;
  { The window is up with its final client size now, so this is the render the
    user will see. }
  AForm.ForceRender;
  Stage('selftest: rendered');

  if not AForm.SavePreview(Preview) then Halt(2);
  Stage('selftest: preview saved');
  if not AForm.SaveWindow(Ui) then Halt(3);
  Stage('selftest: window saved');

  WriteSelfTest(AForm, Report);
  Fails := AForm.FaultCount;
  EvidenceNote(Format('selftest result=%s fail=%d', [BoolToStr(Fails = 0, True), Fails]));
  AForm.Hide;
  AForm.ReleaseHeavy;
  if Fails > 0 then Halt(1);
  Halt(0);
end;

var
  Shot, ClickList, DumpFile: string;
  Names: TStringList;
  Driver: TClickDriver;

{ Runs after Application.Initialize, inside a guard: an exception that escapes
  would raise the LCL error dialog, and a modal box with nobody at the machine
  looks exactly like a hang. }
procedure RunShell;
begin
  Stage('main: boot start');
  GearForm462.Boot;
  Stage('main: boot done');

  if HasSwitch('--selftest') then
    RunSelfTest(GearForm462);

  DumpFile := DemoFile('ui_tree', '.txt');
  if HasSwitch('--dumpui') then
    begin
      GearForm462.Show;
      Application.ProcessMessages;
      Sleep(150);
      Application.ProcessMessages;
      GearForm462.ForceRender;
      with TStringList.Create do
        try
          Text := GearForm462.UiTree;
          SaveToFile(DumpFile);
        finally
          Free;
        end;
      GearForm462.Hide;
      Halt(0);
    end;

  Shot := SwitchValue('--shot=');
  if Shot <> '' then
    begin
      GearForm462.Show;
      Application.ProcessMessages;
      Sleep(180);
      Application.ProcessMessages;
      GearForm462.ForceRender;
      if not GearForm462.SaveWindow(Shot) then Halt(3);
      GearForm462.Hide;
      Halt(0);
    end;

  ClickList := SwitchValue('--click=');
  if ClickList <> '' then
    begin
      Names := TStringList.Create;
      SplitNames(ClickList, Names);
      Driver := TClickDriver.Create(GearForm462, Names,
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
  Application.Title := '462 齿轮印痕';
  Application.CreateForm(TGearForm, GearForm462);
  ApplySizeSwitch(GearForm462);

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
