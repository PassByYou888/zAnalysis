program _464_LineRate;

{

  464 - one inspection line, measured in pixels per second.

  Five pages: the 7.4 ns budget a 100 m/min 8K line allows, where this machine
  spends its microseconds, what a 128 px halo strip split buys and costs, the
  synthetic 8K band folded into metres per minute, and the industry numbers
  this sits next to.

  The measurement and the five page compositions are the author's code and are
  reused unchanged (_464_LineRateScene.pas, _464_Z.Industry.FabricLine.pas).
  What this build replaces is the outer layer: the Delphi shell is the same one
  every other port uses, with the click driver added so an automated sweep can
  press the rail and the three buttons without a human.

  Switches:
    --selftest          write selftest.txt + page1..5.png + ui.jpg, then exit
    --shot=<file>       write one window shot and exit
    --page=<1..5>       open on that page
    --size=<w>x<h>      client size, applied before the window is shown
    --dumpui            write <exe>_ui_tree.txt and exit (port only)
    --click=A;B         press named controls in order, then close (port only)
    --step=<ms>         ms between clicks (default 700)
    --hold=<ms>         ms to stay alive after the last click (default 1400)

  Binary lands in ..\Binary, intermediates in ..\Temp\dcu\_464_LineRate, and
  every artefact a run writes sits beside the executable: the cloth photograph
  <exe>_photos_plain_white.jpg is read from there and nothing outside that
  folder is touched.

}

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls,
  ExtCtrls, Buttons,
  IndustryDemo.Files, IndustryDemo.Host,
  _464_LineForm;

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
  FTimer.Interval := FStep;
  FTimer.OnTimer := @Tick;
  FTimer.Enabled := True;
  FWatch := TTimer.Create(nil);
  FWatch.Interval := 250;
  FWatch.OnTimer := @Watch;
  FWatch.Enabled := True;
end;

destructor TClickDriver.Destroy;
begin
  FTimer.Free;
  FWatch.Free;
  inherited Destroy;
end;

procedure TClickDriver.Tick(Sender: TObject);
var
  Comp: TComponent;
begin
  if FIndex >= FNames.Count then
    begin
      { the list is done; hold, then close the window so Application.Run
        returns even if a modal was left open }
      if GetTickCount64 - FStarted < QWord(FStep * FNames.Count + FHold) then
          Exit;
      FTimer.Enabled := False;
      FForm.Close;
      Exit;
    end;

  { FindComponent hands back a TComponent, not a TControl: the rail is made of
    TSpeedButtons, the foot of TButtons, and both answer Click. }
  Comp := FForm.FindComponent(FNames[FIndex]);
  if Comp is TSpeedButton then
    begin
      EvidenceNote('click ' + FNames[FIndex]);
      TSpeedButton(Comp).Click;
    end
  else if Comp is TButton then
    begin
      EvidenceNote('click ' + FNames[FIndex]);
      TButton(Comp).Click;
    end
  else
      EvidenceNote('click miss ' + FNames[FIndex]);
  Inc(FIndex);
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

procedure RunShot(const AFile: string);
begin
  Application.ProcessMessages;
  Sleep(120);
  Application.ProcessMessages;
  DemoForm.Repaint;
  DemoForm.Update;
  Application.ProcessMessages;
  if not DemoForm.Shot(AFile) then Halt(3);
end;

var
  Fail, DumpFile: Integer;
  Shot, ClickList, Page: string;
  Names: TStringList;
  Driver: TClickDriver;
  DumpStr: string;

begin
  Application.Initialize;
  Application.Title := '464 验布吞吐';
  Application.CreateForm(TLineForm, DemoForm);

  EvidenceBegin('464 line rate');

  { Every path below runs without a human at the keyboard, so an exception must
    not reach the LCL handler: a dialog nobody clicks looks exactly like a hang.
    The guard turns that into a logged failure with an exit code. }
  try
    { --size must be applied before the window is mapped, or the shot shows the
      design size and the 1280x820 pass silently measures the wrong window }
    ApplySizeSwitch(DemoForm);

    Page := SwitchValue('--page=');
    Fail := DemoForm.Boot(Page, DemoExeDir, HasSwitch('--selftest'));

    if HasSwitch('--selftest') then
      begin
        if Fail > 0 then Halt(1) else Halt(0);
      end;

    if HasSwitch('--dumpui') then
      begin
        DemoForm.Show;
        Application.ProcessMessages;
        Sleep(150);
        Application.ProcessMessages;
        DumpStr := DemoForm.UiTree;
        with TStringList.Create do
          try
            Text := DumpStr;
            SaveToFile(DemoFile('ui_tree', '.txt'));
          finally
            Free;
          end;
        DemoForm.ReleaseHeavy;
        Halt(0);
      end;

    Shot := SwitchValue('--shot=');
    if Shot <> '' then
      begin
        DemoForm.Show;
        Application.ProcessMessages;
        Sleep(200);
        RunShot(Shot);
        DemoForm.ReleaseHeavy;
        Halt(0);
      end;

    ClickList := SwitchValue('--click=');
    if ClickList <> '' then
      begin
        DemoForm.Show;
        Application.ProcessMessages;
        Names := TStringList.Create;
        SplitNames(ClickList, Names);
        Driver := TClickDriver.Create(DemoForm, Names,
          StrToIntDef(SwitchValue('--step='), 700),
          StrToIntDef(SwitchValue('--hold='), 1400));
        Application.Run;
        { the driver closed the window, so Run returned; the list outlives it }
        Driver.Free;
        Names.Free;
        Halt(0);
      end;

    DemoForm.Show;
    Application.Run;
  except
    on E: Exception do
      begin
        EvidenceNote('unhandled ' + E.ClassName + ': ' + E.Message);
        EvidenceFinish;
        { 9: the run died, and the log above says where }
        Halt(9);
      end;
  end;
end.
