program _320_JuliaLab;

{
  JULIA RASTER  (Z.DrawEngine demo 320)
  =====================================

  A texture, one orbit per pixel:

    * pixel position is the starting z, one constant c for the picture
    * z becomes z squared plus c, until the orbit escapes or the budget runs out
    * smooth colouring corrects the escape step by the landing radius
    * every pixel is recomputed each frame, nothing is cached
    * the report re-runs a row through a second loop and compares counts

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _320_JuliaLabFrm in '_320_JuliaLabFrm.pas'
    {_320_JuliaLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_320_JuliaLabForm, _320_JuliaLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _320_JuliaLabForm.RunAutomation then
          begin
            Halt(_320_JuliaLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_320_JuliaLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_320_JuliaLabForm.ExitCode);
end.
