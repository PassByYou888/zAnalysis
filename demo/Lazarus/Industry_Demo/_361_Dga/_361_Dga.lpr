program _361_Dga;

{

  Demo 361 - what the dissolved gas in transformer oil says, five routes.

  Ten years of a substation's oil tests, 1400 samples, seven classes of fault,
  five gases, one fifth of the samples carrying a second fault on top of the
  first, and a 0.26 log-noise on every reading.  Five routes read the same 420
  test samples: two IEC-style ratio tables, the Duval triangle, nearest class
  centre, and a softmax regression.  The demo prices the yearly mistakes each
  route would cause, because a missed arc costs a hundred times a false alarm.

  Lazarus/FPC project entry point.

  Ported from S:\Industry_Demo\_361_Dga\_361_Dga.dpr.
  The program file keeps the command line and the acceptance run, so the window
  unit stays free of test logic.

  Layout of the port: .lpi + .lpr + _361_DgaForm.pas/.lfm (the window) +
  _361_DgaScene.pas (synthesis, five routes, confusion, bills).
  This demo needs no picture: the transformer fleet is generated, so the binary
  folder holds nothing but the exe and its own evidence.  The binary lands in
  ..\Binary, intermediates in ..\Temp\dcu\<demo>.

  Switches:
    --selftest        render, export the route csv, write <exe>_preview.png
                      + <exe>_ui.png + <exe>_selftest.txt, exit
    --shot=<file>     show the real window, capture it, exit
    --size=<w>x<h>    force a client size, to prove the re-layout
    --click=A;B       press named controls in order, for the full click sweep;
                      a TComboBox named here steps to its last item and fires
                      OnChange, so the confusion grid and the KPI strip are both
                      covered by the second route's numbers
    --step=<ms>       ms between clicks (default 700)
    --hold=<ms>       ms to stay alive after the last click (default 1400)

}

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Classes, SysUtils, Forms, Controls, Dialogs, ExtCtrls, StdCtrls,
  IndustryDemo.Files, IndustryDemo.Host,
  _361_DgaForm;

type
  { Drives the controls named on the command line, one per timer tick, and
    closes any modal dialog a click may open - the "About" page is a real modal
    and an automated sweep must not stop on it. }
  TClickDriver = class
  private
    FForm: TForm;
    FNames: TStringList;
    FStep: Integer;
    FHold: Integer;
    FIndex: Integer;
    FStarted: QWord;
    FScreenPath: string;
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
  { The sweep writes the exit screen itself instead of relying on the window to
    have an OnClose handler: a port must not invent one just to get a file out.
    Snapshotting before each click leaves the last snapshot holding the state
    the previous click produced, i.e. the state right before the window is
    closed. }
  FScreenPath := DemoOutFile('screen', '.png');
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
  Combo: TComboBox;
  Name: string;
  Target: Integer;
begin
  FTimer.Enabled := False;
  if FIndex < FNames.Count then
    begin
      { the state left by the previous click, before this one changes it;
        CaptureForm writes its own log line }
      if FScreenPath <> '' then
          CaptureForm(FForm, FScreenPath);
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
      else if Ctrl is TComboBox then
        begin
          { A combo is part of the sweep as well: step it to another item and
            fire the same handler a user's pick would fire.  This window opens
            on R5, the softmax, so stepping to the last item would be a no-op;
            the driver falls back to the first item instead, which is the IEC
            three-ratio table - the route that reads only slope and calls every
            healthy unit a fault, so the confusion grid proves the switch. }
          Combo := TComboBox(Ctrl);
          Target := Combo.Items.Count - 1;
          if Target = Combo.ItemIndex then
              Target := 0;
          EvidenceNote(Format('combo %s index %d->%d', [Name, Combo.ItemIndex,
            Target]));
          if Combo.Items.Count > 0 then
            begin
              Combo.ItemIndex := Target;
              if Assigned(Combo.OnChange) then
                  Combo.OnChange(Combo);
            end;
        end
      else
          EvidenceNote('click target not found: ' + Name);
    end;
  if FIndex >= FNames.Count then
    begin
      { Everything was pressed; let the last action draw, then close the way a
        user would.  The exit screen was already written above. }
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

procedure RunSelfTest(const AForm: TDgaForm);
var
  UiFile, PreviewFile, ReportFile, CsvFile: string;
  Lines: TStringList;
  FailCount: Integer;
begin
  { Every artefact is <exe base>_<description>.<ext> in the executable folder,
    so the binary folder stays one flat, copyable set. }
  PreviewFile := DemoFile('preview', '.png');
  UiFile := DemoFile('ui', '.png');
  ReportFile := DemoFile('selftest', '.txt');
  CsvFile := DemoFile('dga', '.csv');

  AForm.Show;
  Application.ProcessMessages;
  Sleep(200);
  Application.ProcessMessages;
  { The window is up with its final client size now, so this is the render the
    user will see. }
  AForm.ForceRender;

  { Capture before the export, so the window image carries the arrival note the
    Delphi baseline carries; the export then runs through the same handler the
    button uses and the csv stands as its own evidence. }
  if not AForm.SavePreview(PreviewFile) then
      Halt(2);
  if not AForm.SaveWindow(UiFile) then
      Halt(3);

  AForm.BtnExportClick(AForm.BtnExport);
  Application.ProcessMessages;

  FailCount := AForm.FaultCount;
  Lines := TStringList.Create;
  try
    Lines.Text := AForm.ReportText;
    Lines.Add('preview=' + PreviewFile);
    Lines.Add('ui=' + UiFile);
    Lines.Add('csv=' + CsvFile);
    Lines.Add('csv_exists=' + BoolToStr(FileExists(CsvFile), True));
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
  Application.Title := '361 油中气体诊断';
  Application.CreateForm(TDgaForm, DgaForm361);
  EvidenceNote('stage lpr.applysize.begin');
  ApplySizeSwitch(DgaForm361);
  EvidenceNote('stage lpr.applysize.done');

  EvidenceNote('stage lpr.selftest.begin');
  if HasSwitch('--selftest') then
      RunSelfTest(DgaForm361);

  ShotFile := SwitchValue('--shot=');
  if ShotFile <> '' then
    begin
      DgaForm361.Show;
      Application.ProcessMessages;
      Sleep(200);
      Application.ProcessMessages;
      DgaForm361.ForceRender;
      if not DgaForm361.SaveWindow(ShotFile) then
          Halt(3);
      DgaForm361.Hide;
      DgaForm361.Close;
      Halt(0);
    end;

  ClickList := SwitchValue('--click=');
  if ClickList <> '' then
    begin
      Names := TStringList.Create;
      SplitNames(ClickList, Names);
      Driver := TClickDriver.Create(DgaForm361, Names,
        StrToIntDef(SwitchValue('--step='), 700),
        StrToIntDef(SwitchValue('--hold='), 1400));
      Application.Run;
      { The driver closed the window, so Run returned; the list outlives it. }
      Driver.Free;
      Names.Free;
      Halt(0);
    end;

  Application.Run;
end.
