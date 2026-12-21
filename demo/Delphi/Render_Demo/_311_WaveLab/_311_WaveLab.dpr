program _311_WaveLab;

{
  WAVE INTERFERENCE  (Z.DrawEngine demo 311)
  =========================================

  Three buffers, one update, two sources:

    * u new = 2 u - u old + c squared lap u, damped
    * nine point laplacian, wrapped edges, no boundary condition to tune
    * two emitters, half a period apart, written straight into the field
    * twelve quantised bands drawn as runs along each row
    * the probe is one cell, and the chart is its last sixty four frames

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _311_WaveLabFrm in '_311_WaveLabFrm.pas'
    {_311_WaveLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_311_WaveLabForm, _311_WaveLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _311_WaveLabForm.RunAutomation then
          begin
            Halt(_311_WaveLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_311_WaveLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_311_WaveLabForm.ExitCode);
end.
