program _303_BoidsLab;

{
  BOIDS WITH A HASH  (Z.DrawEngine demo 303)
  =========================================

  The flock is rebuilt into a grid every frame:

    * thirty two by thirty two cells, head and next arrays, no allocation
    * each bird scans nine cells, so the work is neighbours and not N squared
    * separation over 1 / d^2, alignment to mean velocity, cohesion to mean offset
    * speed clamped into a band, which is why the histogram has hard walls
    * one filled triangle per bird, colour by speed through the heat ramp

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _303_BoidsLabFrm in '_303_BoidsLabFrm.pas'
    {_303_BoidsLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_303_BoidsLabForm, _303_BoidsLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _303_BoidsLabForm.RunAutomation then
          begin
            Halt(_303_BoidsLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_303_BoidsLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_303_BoidsLabForm.ExitCode);
end.
