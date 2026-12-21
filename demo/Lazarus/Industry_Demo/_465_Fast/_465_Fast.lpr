program _465_Fast;

{

  465 - two tier fabric inspection.

  Tier one looks at the whole 8192 pixel band once and cheaply, and hands the
  few places worth a second look to tier two - the nine stage measurement of
  464 - which then runs only inside those boxes.  Five pages: the two tier
  ledger, where the first tier spends its nanoseconds, the boxes and the hits
  inside them, the column and row profiles, and the three frame pipeline.

  The measurement and the five page compositions are the author's code
  (_465_FastScene.pas, _465_Z.Industry.FabricFast.pas).  What this build
  replaces is the outer layer: the Delphi shell becomes this LCL one, with the
  click driver so an automated sweep can walk the rail and the three buttons
  without a human.

  Switches:
    --selftest          write selftest.txt + page1..5.png + preview.png + ui.jpg
    --shot=<file>       write one window shot and exit
    --page=<1..5>       open on that page
    --size=<w>x<h>      client size, applied before the window is shown
    --dumpui            write <exe>_ui_tree.txt and exit (port only)
    --click=A;B         press named controls in order, then close (port only);
                        lstPages@3 selects the fourth row of the rail
    --step=<ms>         ms between clicks (default 700)
    --hold=<ms>         ms to stay alive after the last click (default 1400)

  Binary lands in ..\Binary, intermediates in ..\Temp\dcu\_465_Fast, and every
  artefact a run writes sits beside the executable: the cloth photograph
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
  _465_FastForm;

type
  { Drives the controls named on the command line, one per timer tick, and
    closes any modal dialog a click may open - the About page is a real modal
    and an automated sweep must not stop on it.

    465's rail is a TListBox, not the TSpeedButtons 463 and 464 used, so a name
    may carry a row index: "lstPages@2" selects the third row and fires the
    list's own OnClick, which is the same path a mouse click takes. }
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
    procedure Press(const AName: string);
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

procedure TClickDriver.Press(const AName: string);
var
  Comp: TComponent;
  Target: string;
  Row, P: Integer;
  L: TListBox;
begin
  Target := AName;
  Row := -1;
  P := Pos('@', Target);
  if P > 0 then
    begin
      Row := StrToIntDef(Copy(Target, P + 1, MaxInt), -1);
      Target := Copy(Target, 1, P - 1);
    end;

  { FindComponent hands back a TComponent, not a TControl.  TSpeedButton, TButton
    and TListBox all appear in this family, so each is handled by its real type. }
  Comp := FForm.FindComponent(Target);
  if Comp is TListBox then
    begin
      L := TListBox(Comp);
      if (Row >= 0) and (Row < L.Items.Count) then
        begin
          L.ItemIndex := Row;
          EvidenceNote(Format('click %s row %d', [Target, Row]));
          { the list has no public Click, and calling the handler directly is
            exactly what a mouse click ends up doing }
          if Assigned(L.OnClick) then
              L.OnClick(L);
        end
      else
          EvidenceNote(Format('click miss %s row %d', [Target, Row]));
      Exit;
    end;
  if Comp is TSpeedButton then
    begin
      EvidenceNote('click ' + Target);
      TSpeedButton(Comp).Click;
      Exit;
    end;
  if Comp is TButton then
    begin
      EvidenceNote('click ' + Target);
      TButton(Comp).Click;
      Exit;
    end;
  EvidenceNote('click miss ' + Target);
end;

procedure TClickDriver.Tick(Sender: TObject);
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
  Press(FNames[FIndex]);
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
  Fail: Integer;
  Shot, ClickList, Page: string;
  Names: TStringList;
  Driver: TClickDriver;
  DumpStr: string;

begin
  Application.Initialize;
  Application.Title := '465 两档验布';
  Application.CreateForm(TFastForm, DemoForm);

  EvidenceBegin('465 two tier');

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
