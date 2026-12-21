program _373_Crop;

{

  Demo 373 - a wheat field of 240 plots, one 30-day season, and five ways of
  deciding when to water and when to top-dress: which rule actually earns the
  most, and which part of the earning is the water bill?

  Every plot carries its own soil - how much water it holds, how much nitrogen is
  left, how well the ground drains - and every day the canopy takes a logistic
  step throttled by whichever of water or nitrogen is scarcer, while water
  leaves through evapotranspiration and urea is taken up as the canopy grows.
  All five rules sit on that same plant model, so the only thing that changes is
  the decision.

    R1  fixed calendar   water every third day, urea every tenth, rain or shine
    R2  by eye           water only when the leaves look bad, never any urea
    R3  soil moisture    water whenever the probe says dry, urea twice a season
    R4  moisture+growth  water on dry soil or stalled growth, urea under 0.42
    R5  zone by zone     the R4 rule per plot, the weakest tenth doubled

  Money: 0.1 ha a plot, 2600 a tonne of grain, water 1.4 a cubic metre, urea 4.2
  a kilo.

  Lazarus/FPC project entry point.

  Ported from S:\Industry_Demo\_373_Crop\_373_Crop.dpr.  The program file keeps
  the command line and the acceptance run, so the window unit stays free of test
  logic.

  Binary lands in ..\Binary, intermediates in ..\Temp\dcu\_373_Crop, and every
  file a run writes sits beside the exe as <exe>_<what>.<ext>.

  Switches:
    --selftest        render, write <exe>_preview.png + <exe>_ui.png +
                      <exe>_selftest.txt, exit
    --shot=<file>     show the real window, capture it, exit
    --size=<w>x<h>    force a client size, to prove the re-layout
    --click=A;B       press named controls in order, for the full click sweep;
                      the export button writes <exe>_crop.csv, the about button
                      opens the real modal, which the driver closes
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
  _373_CropForm;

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
          { kept for the demos that do carry a chooser: step it to another item
            and fire the same handler a user's pick would fire }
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

procedure RunSelfTest(const AForm: TCropForm);
var
  UiFile, PreviewFile, ReportFile: string;
  Lines: TStringList;
  FailCount: Integer;
begin
  { Every artefact is <exe base>_<description>.<ext> in the executable folder,
    so the binary folder stays one flat, copyable set.  The source keeps the
    csv out of the self test (only the export button writes it), and so does
    this port; the click sweep is what produces the csv. }
  PreviewFile := DemoFile('preview', '.png');
  UiFile := DemoFile('ui', '.png');
  ReportFile := DemoFile('selftest', '.txt');

  AForm.Show;
  Application.ProcessMessages;
  Sleep(200);
  Application.ProcessMessages;
  { The window is up with its final client size now, so this is the render the
    user will see. }
  AForm.ForceRender;

  if not AForm.SavePreview(PreviewFile) then
      Halt(2);
  if not AForm.SaveWindow(UiFile) then
      Halt(3);

  FailCount := AForm.FaultCount;
  Lines := TStringList.Create;
  try
    Lines.Text := AForm.ReportText;
    Lines.Add('preview=' + PreviewFile);
    Lines.Add('ui=' + UiFile);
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
  { the source writes no log at all; the port opens one so a click sweep
    leaves an audit trail beside the exe }
  EvidenceBegin('373 crop');
  Application.Initialize;
  Application.Title := '373 作物长势';
  Application.CreateForm(TCropForm, CropForm373);
  EvidenceNote('stage lpr.applysize.begin');
  ApplySizeSwitch(CropForm373);
  EvidenceNote('stage lpr.applysize.done');

  EvidenceNote('stage lpr.selftest.begin');
  if HasSwitch('--selftest') then
      RunSelfTest(CropForm373);

  ShotFile := SwitchValue('--shot=');
  if ShotFile <> '' then
    begin
      CropForm373.Show;
      Application.ProcessMessages;
      Sleep(200);
      Application.ProcessMessages;
      CropForm373.ForceRender;
      if not CropForm373.SaveWindow(ShotFile) then
          Halt(3);
      CropForm373.Hide;
      CropForm373.Close;
      Halt(0);
    end;

  ClickList := SwitchValue('--click=');
  if ClickList <> '' then
    begin
      Names := TStringList.Create;
      SplitNames(ClickList, Names);
      Driver := TClickDriver.Create(CropForm373, Names,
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
