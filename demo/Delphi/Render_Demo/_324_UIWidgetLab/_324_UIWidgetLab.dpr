program _324_UIWidgetLab;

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
  _324_UIWidgetLabFrm in '_324_UIWidgetLabFrm.pas'
    {_324_UIWidgetLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_324_UIWidgetLabForm, _324_UIWidgetLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _324_UIWidgetLabForm.RunAutomation then
          begin
            Halt(_324_UIWidgetLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_324_UIWidgetLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_324_UIWidgetLabForm.ExitCode);
end.
