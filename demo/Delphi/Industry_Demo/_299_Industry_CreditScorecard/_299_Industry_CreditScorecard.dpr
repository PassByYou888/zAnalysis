program _299_Industry_CreditScorecard;

{
  Demo 299 - credit scorecard (VCL).

  Standard layout: .dpr (entry) + .dproj (msbuild settings) +
  _299_CreditScoreForm.dfm (the window as real controls) + _299_CreditScoreForm.pas
  (behaviour) + _299_CreditScoreScene.pas (binning, fit and the two plots).

  The binary goes to ..\Binary, intermediate .dcu files to ..\Temp\dcu.
  Every file a run produces sits beside the executable and is named
  <exe base>_<description>.<ext>, so the folder can be copied as a whole.

  Switches used by the acceptance pass:
    --selftest        render, write <exe>_preview.png + <exe>_ui.jpg +
                      <exe>_selftest.txt, exit
    --shot=<file>     show the window, capture it, exit
    --size=<w>x<h>    force a client size, to prove the re-layout
}

{$APPTYPE GUI}
{$H+}

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.IOUtils,
  Vcl.Forms, Vcl.Controls,
  Vcl.Imaging.pngimage, Vcl.Imaging.jpeg,
  LearnDemo.VclHost,
  _299_CreditScoreForm in '_299_CreditScoreForm.pas' {_299_CreditScoreForm};

{$R *.res}

function RunSelfTest(const AForm: TCreditScoreForm): Integer;
var
  Preview, Ui, Report: string;
  FailCount: Integer;
begin
  Preview := DemoOutFile('preview', '.png');
  Ui := DemoOutFile('ui', '.jpg');
  Report := DemoOutFile('selftest', '.txt');

  AForm.Show;
  Application.ProcessMessages;
  Sleep(160);
  Application.ProcessMessages;
  AForm.ForceRender;

  if not AForm.SavePreview(Preview) then
      Exit(2);
  if not AForm.SaveWindow(Ui) then
      Exit(3);

  FailCount := AForm.FaultCount;
  if not DemoWriteSelfTest(Report, AForm.ReportText, Preview, Ui,
    AForm.ClientWidth, AForm.ClientHeight, FailCount) then
      Exit(1);
  AForm.Hide;
  if FailCount > 0 then
      Exit(1);
  Result := 0;
end;

{ Writes every control that sticks out of the client area: the re-layout proof
  for the acceptance pass, and the only way to see clipping in a picture-less
  run. }
procedure DumpBounds(const AForm: TForm; const AFile: string);
var
  L: TStringList;
  O: TPoint;
  Bad: Integer;

  procedure Walk(const AOwner: TWinControl; const ADepth: Integer);
  var
    I: Integer;
    C: TControl;
    P: TPoint;
    R: TRect;
  begin
    for I := 0 to AOwner.ControlCount - 1 do
      begin
        C := AOwner.Controls[I];
        P := C.ClientToScreen(Point(0, 0));
        R := Rect(P.X, P.Y, P.X + C.Width, P.Y + C.Height);
        if (C.Left + C.Width > AOwner.ClientWidth) or
           (C.Top + C.Height > AOwner.ClientHeight) or
           (C.Left < 0) or (C.Top < 0) then
          begin
            Inc(Bad);
            L.Add(Format('%s%s  inside %s: %d,%d %dx%d vs %dx%d', [StringOfChar(' ', ADepth * 2),
              C.Name, AOwner.Name, C.Left, C.Top, C.Width, C.Height,
              AOwner.ClientWidth, AOwner.ClientHeight]));
          end;
        if (R.Left < O.X) or (R.Top < O.Y) or
           (R.Right > O.X + AForm.ClientWidth) or
           (R.Bottom > O.Y + AForm.ClientHeight) then
          begin
            Inc(Bad);
            L.Add(Format('%s%s  screen %d,%d..%d,%d', [StringOfChar(' ', ADepth * 2),
              C.Name, R.Left, R.Top, R.Right, R.Bottom]));
          end;
        if C is TWinControl then Walk(TWinControl(C), ADepth + 1);
      end;
  end;

begin
  L := TStringList.Create;
  try
    Bad := 0;
    O := AForm.ClientToScreen(Point(0, 0));
    L.Add(Format('client %dx%d at %d,%d', [AForm.ClientWidth, AForm.ClientHeight,
      O.X, O.Y]));
    Walk(AForm, 0);
    L.Insert(0, Format('out-of-bounds=%d', [Bad]));
    L.SaveToFile(AFile, TEncoding.UTF8);
  finally
    L.Free;
  end;
end;

var
  ShotFile: string;
  Form: TCreditScoreForm;

begin
  Application.Initialize;
  Application.MainFormOnTaskbar := True;
  Application.Title := '299 信用评分卡';
  Application.CreateForm(TCreditScoreForm, Form);
  DemoApplySize(Form);

  if DemoHasSwitch('--selftest') then
      DemoFinish(RunSelfTest(Form));

  ShotFile := DemoSwitch('--shot=');
  if ShotFile <> '' then
    begin
      Form.Show;
      Application.ProcessMessages;
      Sleep(160);
      Application.ProcessMessages;
      Form.ForceRender;
      if DemoSwitch('--bounds=') <> '' then
          DumpBounds(Form, DemoSwitch('--bounds='));
      if not Form.SaveWindow(ShotFile) then
          DemoFinish(3);
      Form.Hide;
      DemoFinish(0);
    end;

  Application.Run;
end.
