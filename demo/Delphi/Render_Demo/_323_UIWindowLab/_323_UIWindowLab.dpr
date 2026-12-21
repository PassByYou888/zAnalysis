program _323_UIWindowLab;

{
UI WINDOW LAB (demo 323)
  -----------------------

  The first demo of the Z UI layer.  One scene root, three windows, one
  pointer: the script shows drag, resize, raise, close and a modal dialog,
  and every number in the right column is measured during the run.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _323_UIWindowLabFrm in '_323_UIWindowLabFrm.pas'
    {_323_UIWindowLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_323_UIWindowLabForm, _323_UIWindowLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _323_UIWindowLabForm.RunAutomation then
          begin
            Halt(_323_UIWindowLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_323_UIWindowLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_323_UIWindowLabForm.ExitCode);
end.
