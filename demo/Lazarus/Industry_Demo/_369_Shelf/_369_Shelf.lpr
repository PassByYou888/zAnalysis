program _369_Shelf;

{

  Demo 369 - forty facings on four shelves, thirty days, one camera frame a
  minute, and five detectors asked the same question: when do you tell somebody
  the shelf is empty, and what does being wrong cost?

  The month is generated here.  The eye-level row empties on 35 % of the days,
  the bottom bulk row on 8 %, a gap lasts between 35 and 175 minutes, and the
  same month is then replayed against each detector: a fixed depth threshold,
  a frame difference, a stored empty-slot template, the template plus facing
  angle so that a promo card is not a gap, and five frames that must agree.
  An empty facing costs 1.2 yuan a minute of margin, telling somebody to the
  shelf being full again takes 20 minutes, and a clerk walking to a shelf that
  was never empty costs 25 yuan.  The month is multiplied by twelve.

  Lazarus/FPC project entry point.

  Ported from S:\Industry_Demo\_369_Shelf\_369_Shelf.dpr.
  The program file keeps the command line and the acceptance run, so the window
  unit stays free of test logic.

  Layout of the port: .lpi + .lpr + _369_ShelfForm.pas/.lfm (the window) +
  _369_ShelfScene.pas (the month, the five detectors, the bill).  The month is
  generated, so no picture is needed and the binary folder holds nothing but
  the exe and its own evidence.  The binary lands in ..\Binary, intermediates
  in ..\Temp\dcu\<demo>.

  Switches:
    --selftest        render, write <exe>_preview.png + <exe>_ui.png +
                      <exe>_selftest.txt, exit
    --shot=<file>     show the real window, capture it, exit
    --size=<w>x<h>    force a client size, to prove the re-layout
    --click=A;B       press named controls in order, for the full click sweep;
                      the export button writes <exe>_shelf.csv, the about
                      button opens the real modal, which the driver closes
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
  _369_ShelfForm;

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

procedure RunSelfTest(const AForm: TShelfForm);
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
  { UTF-8 in, UTF-8 out: the scene hands the window UTF-16 text, and this is
    what makes the conversion land as the bytes the LCL canvas reads. }
  
  Application.Initialize;
  Application.Title := '369 货架缺货';
  Application.CreateForm(TShelfForm, ShelfForm369);
  EvidenceNote('stage lpr.applysize.begin');
  ApplySizeSwitch(ShelfForm369);
  EvidenceNote('stage lpr.applysize.done');

  EvidenceNote('stage lpr.selftest.begin');
  if HasSwitch('--selftest') then
      RunSelfTest(ShelfForm369);

  ShotFile := SwitchValue('--shot=');
  if ShotFile <> '' then
    begin
      ShelfForm369.Show;
      Application.ProcessMessages;
      Sleep(200);
      Application.ProcessMessages;
      ShelfForm369.ForceRender;
      if not ShelfForm369.SaveWindow(ShotFile) then
          Halt(3);
      ShelfForm369.Hide;
      ShelfForm369.Close;
      Halt(0);
    end;

  ClickList := SwitchValue('--click=');
  if ClickList <> '' then
    begin
      Names := TStringList.Create;
      SplitNames(ClickList, Names);
      Driver := TClickDriver.Create(ShelfForm369, Names,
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
