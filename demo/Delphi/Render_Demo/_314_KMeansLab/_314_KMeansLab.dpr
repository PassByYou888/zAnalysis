program _314_KMeansLab;

{
  K MEANS CLUSTERS  (Z.DrawEngine demo 314)
  ========================================

  Lloyd iteration, one line each:

    * assign every point to the nearest centre, ties by index
    * move every centre to the mean of its cluster
    * inertia is the sum of squared distances, and it cannot rise
    * a flat step is the stopping rule, and then the centres are reseeded
    * every point is tied to its centre by a faint line, so the partition is
      visible and not merely inferred from colour

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _314_KMeansLabFrm in '_314_KMeansLabFrm.pas'
    {_314_KMeansLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_314_KMeansLabForm, _314_KMeansLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _314_KMeansLabForm.RunAutomation then
          begin
            Halt(_314_KMeansLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_314_KMeansLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_314_KMeansLabForm.ExitCode);
end.
