program _319_RaycastLab;

{
  RAYCAST CORRIDOR  (Z.DrawEngine demo 319)
  ==========================================

  One camera, a grid of walls, one ray per column:

    * keep the distance to the next vertical and the next horizontal line
    * step whichever is nearer, test the cell just entered
    * the hit distance is exact, never resampled
    * column height is screen height divided by the perpendicular distance
    * the route comes from a flood fill, so the camera is always in open space
    * the report marches the same rays in fine steps and compares

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _319_RaycastLabFrm in '_319_RaycastLabFrm.pas'
    {_319_RaycastLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_319_RaycastLabForm, _319_RaycastLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _319_RaycastLabForm.RunAutomation then
          begin
            Halt(_319_RaycastLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_319_RaycastLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_319_RaycastLabForm.ExitCode);
end.
