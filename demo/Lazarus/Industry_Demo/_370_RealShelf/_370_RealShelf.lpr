program _370_RealShelf;

{

  Demo 370 - six real store photographs and five ways to read a facing out of
  them: is this slot empty, and what does believing the wrong answer cost?

  Nothing here is generated.  Each photograph is cut into four shelf bands and
  ten facings per band, and every facing is reduced to three numbers taken
  straight from the pixels: mean luminance, mean colour spread, and mean
  horizontal luminance step.  An empty facing shows the back panel and the price
  rail, so both texture and colour are low; a full facing shows packaging, so
  both are high.  The five routes differ only in what they demand, and their
  thresholds are the 10th, 12th, 15th, 25th and 30th percentiles of what these
  six photographs actually contain rather than numbers invented in advance.

  There is no hand labelling, so the majority vote of the five routes over a
  facing is treated as the working truth and each route is scored against it:
  right, missed, walked for nothing.  A facing that stays empty costs 380 yuan a
  month of margin; a walk to a shelf that was never empty costs 25 yuan, and the
  aisle is walked four times a month.  Everything is multiplied by twelve.

  Lazarus/FPC project entry point.

  Ported from S:\Industry_Demo\_370_RealShelf\_370_RealShelf.dpr.
  The program file keeps the command line and the acceptance run, so the window
  unit stays free of test logic.

  The six photographs are part of the run-time set and live beside the exe as
  _370_RealShelf_photos_shelf1..6.jpg; a bare copy of the exe without them will
  start, print "photo missing" in every cell and fail its own checks, which is
  exactly what the source does.  Photo 1 is 1280x720 (the `photos` check wants
  wider than 1000 px), photos 2-6 are 800x600.  Binary lands in ..\Binary,
  intermediates in ..\Temp\dcu\<demo>.

  Switches:
    --selftest        render, write <exe>_preview.png + <exe>_ui.png +
                      <exe>_selftest.txt, exit
    --shot=<file>     show the real window, capture it, exit
    --size=<w>x<h>    force a client size, to prove the re-layout
    --click=A;B       press named controls in order, for the full click sweep;
                      the export button writes <exe>_shelf_read.csv, the about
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
  _370_RealShelfForm;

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

procedure RunSelfTest(const AForm: TRealShelfForm);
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
    Application.Initialize;
  Application.Title := '370 六张货架照片';
  Application.CreateForm(TRealShelfForm, RealShelfForm370);
  EvidenceNote('stage lpr.applysize.begin');
  ApplySizeSwitch(RealShelfForm370);
  EvidenceNote('stage lpr.applysize.done');

  EvidenceNote('stage lpr.selftest.begin');
  if HasSwitch('--selftest') then
      RunSelfTest(RealShelfForm370);

  ShotFile := SwitchValue('--shot=');
  if ShotFile <> '' then
    begin
      RealShelfForm370.Show;
      Application.ProcessMessages;
      Sleep(200);
      Application.ProcessMessages;
      RealShelfForm370.ForceRender;
      if not RealShelfForm370.SaveWindow(ShotFile) then
          Halt(3);
      RealShelfForm370.Hide;
      RealShelfForm370.Close;
      Halt(0);
    end;

  ClickList := SwitchValue('--click=');
  if ClickList <> '' then
    begin
      Names := TStringList.Create;
      SplitNames(ClickList, Names);
      Driver := TClickDriver.Create(RealShelfForm370, Names,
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
