program _301_Commerce_GrowthDesk;

{

  Demo 301 - e-commerce growth desk.  Lazarus/FPC project entry point.

  Ported from S:\Industry_Demo\_301_Commerce_GrowthDesk\
  _301_Commerce_GrowthDesk.dpr.  The program file keeps the command line and
  leaves the window unit free of acceptance logic.

  Layout of the port: .lpi + .lpr + _301_CommerceGrowthForm.pas/.lfm (the
  window) + _301_CommerceGrowthScene.pas (the model and the two plots).  The
  binary lands in ..\Binary, intermediates in ..\Temp\dcu\<demo>.

  Switches:
    --selftest        render, export the segment csv, write <exe>_chart.png +
                      <exe>_ui.png + <exe>_selftest.txt, exit
    --shot=<file>     show the real window, capture it, exit
    --size=<w>x<h>    force a client size, to prove the re-layout
    --click=A;B       press named buttons in order, for the full click sweep
    --step=<ms>       ms between clicks (default 700)
    --hold=<ms>       ms to stay alive after the last click (default 1200)
}

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Classes, SysUtils, Forms, Controls, Dialogs, ExtCtrls, StdCtrls,
  IndustryDemo.Files, IndustryDemo.Host,
  _301_CommerceGrowthForm;

type
  { Clicks the buttons named on the command line in order, and closes any modal
    dialog a click opens (the "About" page is a real modal, and an automated
    sweep must not stop on it). }
  TClickDriver = class
  private
    FForm: TForm;
    FNames: TStringList;
    FStep: Integer;
    FHold: Integer;
    FIndex: Integer;
    FTimer: TTimer;
    FWatch: TTimer;
    FStarted: QWord;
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
      { Everything was pressed; give the last action time to draw, then close
        through the same path a user would take.  Closing this way is what
        produces <exe>_screen.png. }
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
  { A modal dialog opened by a click would freeze the sweep.  Only forms other
    than the demo window are closed, so the sweep cannot close the demo. }
  if (Screen.ActiveCustomForm <> nil) and (Screen.ActiveCustomForm <> FForm) then
    begin
      EvidenceNote('close modal ' + Screen.ActiveCustomForm.ClassName);
      Screen.ActiveCustomForm.Close;
    end;
end;

procedure RunSelfTest(const AForm: TCommerceGrowthForm);
var
  UiFile, PreviewFile, ReportFile, SegFile: string;
  Lines: TStringList;
  FailCount: Integer;
begin
  { Every artefact is <exe base>_<description>.<ext> in the executable folder:
    no data\ sub directory, so the binary folder stays one flat, copyable set. }
  PreviewFile := DemoFile('chart', '.png');
  UiFile := DemoFile('ui', '.png');
  ReportFile := DemoFile('selftest', '.txt');
  SegFile := DemoFile('segments', '.csv');

  AForm.Show;
  Application.ProcessMessages;
  Sleep(200);
  Application.ProcessMessages;
  { The window is up and has its final client size now, so this render is the
    one the user will see. }
  AForm.ForceRender;

  { The export runs through the same handler the button uses. }
  AForm.BtnExportSegClick(AForm.BtnExportSeg);

  if not AForm.SavePreview(PreviewFile) then
      Halt(2);
  if not AForm.SaveWindow(UiFile) then
      Halt(3);

  FailCount := AForm.FaultCount;
  Lines := TStringList.Create;
  try
    Lines.Text := AForm.ReportText;
    Lines.Add('chart=' + PreviewFile);
    Lines.Add('ui=' + UiFile);
    Lines.Add('segments=' + SegFile);
    Lines.Add('exe=' + ParamStr(0));
    Lines.Add(Format('client=%dx%d', [AForm.ClientWidth, AForm.ClientHeight]));
    if FailCount > 0 then
        Lines.Add('result=FAIL')
    else
        Lines.Add('result=PASS');
    Lines.SaveToFile(ReportFile);
  finally
    Lines.Free;
  end;

  EvidenceNote(Format('selftest result=%s fail=%d',
    [BoolToStr(FailCount = 0, True), FailCount]));
  AForm.Hide;
  AForm.Close;
  if FailCount > 0 then
      Halt(1);
  Halt(0);
end;

var
  ShotFile, ClickList: string;
  Names: TStringList;
  Driver: TClickDriver;

begin
  Application.Initialize;
  Application.Title := '301 电商增长台';
  Application.CreateForm(TCommerceGrowthForm, DemoForm301);
  ApplySizeSwitch(DemoForm301);

  if HasSwitch('--selftest') then
      RunSelfTest(DemoForm301);

  ShotFile := SwitchValue('--shot=');
  if ShotFile <> '' then
    begin
      DemoForm301.Show;
      Application.ProcessMessages;
      Sleep(200);
      Application.ProcessMessages;
      DemoForm301.ForceRender;
      if not DemoForm301.SaveWindow(ShotFile) then
          Halt(3);
      DemoForm301.Hide;
      DemoForm301.Close;
      Halt(0);
    end;

  ClickList := SwitchValue('--click=');
  if ClickList <> '' then
    begin
      Names := TStringList.Create;
      SplitNames(ClickList, Names);
      Driver := TClickDriver.Create(DemoForm301, Names,
        StrToIntDef(SwitchValue('--step='), 700),
        StrToIntDef(SwitchValue('--hold='), 1200));
      Application.Run;
      { The driver closes the window, so Run returns; the list outlives it. }
      Driver.Free;
      Names.Free;
      Halt(0);
    end;

  Application.Run;
end.
