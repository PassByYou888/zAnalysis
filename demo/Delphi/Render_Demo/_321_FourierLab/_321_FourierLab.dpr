program _321_FourierLab;

{
  FOURIER EPICYCLES  (Z.DrawEngine demo 321)
  ==========================================

  One closed path, one transform, one chain of circles:

    * sample the path, then one complex sum per frequency
    * radius is the magnitude, phase is the starting angle
    * each circle hangs off the tip of the previous one
    * the tip of the chain walks the path again
    * the report checks the error never rises and the samples come back

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _321_FourierLabFrm in '_321_FourierLabFrm.pas'
    {_321_FourierLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_321_FourierLabForm, _321_FourierLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _321_FourierLabForm.RunAutomation then
          begin
            Halt(_321_FourierLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_321_FourierLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_321_FourierLabForm.ExitCode);
end.
