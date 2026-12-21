{

  Demo 486 - recheck the rejects and you ship more bad parts, not fewer.

  One lot of 60000 parts, each with a true deviation.  Four inspection policies
  run on the same lot:

    0  one look, ship what passes
    1  one look, recheck the rejects once
    3  one look, three rechecks for every reject
    Y  nine rechecks - past the point of diminishing returns

  The line's rule is "any pass releases", which is what rechecking means in
  practice.  A part that is out of spec has a fixed probability of passing any
  single look, so every extra look is another chance to be released: the escape
  rate climbs monotonically and the shipped population looks cleaner and cleaner
  on paper while it gets dirtier in fact.  Nine looks converge on the
  uninspected baseline - the ceiling of the policy.

  Page 4 is the pair worth arguing about: a fine gauge on its own beats the
  coarse gauge, and the same fine gauge plus three rechecks is worse than the
  coarse gauge with one look.  The gauge is not the variable; the decision rule
  is.

  Switches (the author four, plus the port harness):
    --selftest            write selftest.txt + page1..6.png + ui.jpg, then exit
    --shot=<file>         write one window shot and exit
    --page=<1..6>         open on that page
    --size=<w>x<h>        client size, applied before the window is shown
    --dumpui              write <exe>_ui_tree.txt and exit (port only)
    --click=A;B           press named controls in order, then close (port only)
    --step=<ms>           ms between clicks (default 700)
    --hold=<ms>           ms to stay alive after the last click (default 1400)

  The page raster is composed at 1440x690 and the window letterboxes it to the
  paint box, so a 1280 desktop shows the same page smaller, never cropped.

}

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls,
  ExtCtrls, Buttons, Z.Core,
  IndustryDemo.Files, IndustryDemo.Host,
  _486_RecheckStage, _486_RecheckForm;

type
  { Drives the controls named on the command line, one per timer tick, and
    closes any modal dialog a click may open, so a sweep never stops on one. }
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
  Target: string;
  Row, P: Integer;
  L: TListBox;
begin
  if FIndex >= FNames.Count then
    begin
      if GetTickCount64 - FStarted < QWord(FStep * FNames.Count + FHold) then
          Exit;
      FTimer.Enabled := False;
      FForm.Close;
      Exit;
    end;

  { FindComponent hands back a TComponent, not a TControl.  A name may carry a
    row index ("lstPages@2") for a list or grid, which is what a mouse click on
    a row amounts to. }
  Target := FNames[FIndex];
  Row := -1;
  P := Pos('@', Target);
  if P > 0 then
    begin
      Row := StrToIntDef(Copy(Target, P + 1, MaxInt), -1);
      Target := Copy(Target, 1, P - 1);
    end;
  Comp := FForm.FindComponent(Target);
  if Comp is TButton then
    begin
      EvidenceNote('click ' + Target);
      TButton(Comp).Click;
    end
  else if Comp is TSpeedButton then
    begin
      EvidenceNote('click ' + Target);
      TSpeedButton(Comp).Click;
    end
  else if Comp is TListBox then
    begin
      L := TListBox(Comp);
      if (Row >= 0) and (Row < L.Items.Count) then
        begin
          L.ItemIndex := Row;
          EvidenceNote(Format('click %s row %d', [Target, Row]));
          if Assigned(L.OnClick) then
              L.OnClick(L);
        end
      else
          EvidenceNote(Format('click miss %s row %d', [Target, Row]));
    end
  else
      EvidenceNote('click miss ' + FNames[FIndex]);
  Inc(FIndex);
end;

procedure TClickDriver.Watch(Sender: TObject);
begin
  if (Screen.ActiveCustomForm <> nil) and (Screen.ActiveCustomForm <> FForm) then
    begin
      EvidenceNote('close modal ' + Screen.ActiveCustomForm.ClassName);
      Screen.ActiveCustomForm.Close;
    end;
end;

var
  Page, Shot, ClickList: string;
  Names: TStringList;
  Driver: TClickDriver;

begin
  Application.Initialize;
  Application.Title := '486 Recheck';
  Application.CreateForm(TRecheckForm, DemoForm);

  EvidenceBegin('486 recheck');

  try
    ApplySizeSwitch(DemoForm);
    DemoForm.Show;

    Application.ProcessMessages;
    Page := SwitchValue('--page=');
    DemoForm.Boot(Page, DemoExeDir, HasSwitch('--selftest'));
    Application.ProcessMessages;

    { the author ends the process from inside Boot; here the exit code has to
      carry the verdict, so the self test reports and the harness halts }
    if HasSwitch('--selftest') then
      begin
        DemoForm.ReleaseHeavy;
        if DemoForm.Failures > 0 then Halt(1) else Halt(0);
      end;

    if HasSwitch('--dumpui') then
      begin
        Sleep(150);
        Application.ProcessMessages;
        with TStringList.Create do
          try
            Text := DemoForm.UiTree;
            SaveToFile(DemoFile('ui_tree', '.txt'));
          finally
            Free;
          end;
        Halt(0);
      end;

    Shot := SwitchValue('--shot=');
    if Shot <> '' then
      begin
        Sleep(150);
        Application.ProcessMessages;
        if not DemoForm.Shot(Shot) then Halt(3);
        DemoForm.ReleaseHeavy;
        Halt(0);
      end;

    ClickList := SwitchValue('--click=');
    if ClickList <> '' then
      begin
        Names := TStringList.Create;
        SplitNames(ClickList, Names);
        Driver := TClickDriver.Create(DemoForm, Names,
          StrToIntDef(SwitchValue('--step='), 700),
          StrToIntDef(SwitchValue('--hold='), 1400));
        Application.Run;
        Driver.Free;
        Names.Free;
        Halt(0);
      end;

    Application.Run;
  except
    on E: Exception do
      begin
        EvidenceNote('unhandled ' + E.ClassName + ': ' + E.Message);
        EvidenceFinish;
        Halt(9);
      end;
  end;
end.