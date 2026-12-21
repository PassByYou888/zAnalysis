program _296_SideShooterLab;

{
  SIDE SHOOTER  (Z.DrawEngine / Z.BulletMovementEngine demo 296)
  ==============================================================

  Demo 295 raced three recorders around one track.  This page takes the same
  recorder into a side scrolling shooter, where it answers two questions at
  once:

    * what did this bullet just fly through, so the streak behind it is real
    * what did this enemy fly through before it died, so the afterimage left
      behind is real

    * every bullet owns a Z.BulletMovementEngine walking a two point path
    * the streak is that engine's StepHistory, read back every step
    * every enemy owns one too, walking a sampled sine path
    * a killed enemy hands its recorder to a ghost slot, which fades it out
    * the chart is the live population of the two pools, one sample per step

  The starfield is a pure function of the clock, so an automated capture and the
  live window at the same time show the same sky.

  FILES, all beside the exe and named after it:

    <exe>_ship.png    the player sprite, written on first run if missing
    <exe>_drone.png   the enemy sprite, written on first run if missing
    <exe>_data.json   the state of the last frame, read back on the next start
    <exe>_run.log     the readings, and the verdict of every check

  Nothing is read or written outside the directory that holds the exe.
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _296_SideShooterLabFrm in '_296_SideShooterLabFrm.pas'
    {_296_SideShooterLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_296_SideShooterLabForm, _296_SideShooterLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      { A GUI process that raises inside automation would sit on an exception
        dialog and never flush its log.  This guard turns that into a file
        beside the exe and a non-zero exit code. }
      try
        if _296_SideShooterLabForm.RunAutomation then
          begin
            Halt(_296_SideShooterLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_296_SideShooterLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_296_SideShooterLabForm.ExitCode);
end.
