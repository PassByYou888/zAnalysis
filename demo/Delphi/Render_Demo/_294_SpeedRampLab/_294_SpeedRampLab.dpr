program _294_SpeedRampLab;

{
  SPEED RAMP  (Z.DrawEngine / Z.BulletMovementEngine demo 294)
  ==========================================================

  A trail can carry information, not only presence.

  Demo 291 painted the afterimage of one comet; 292 put two of them side by
  side; 293 compared three renderers over the same motion.  All of them painted
  the tail with one colour, so the tail could say "something came through here",
  but not how fast it was going.

  This page paints the pace.  One Z.BulletMovementEngine walks one closed
  Lissajous figure, and the demo changes Engine.MoveSpeed before every Progress
  call, so the comet really does accelerate and slow down along that figure.
  The recorder stores geometry only; the demo then measures the distance between
  neighbouring samples and gives every segment of the ribbon a colour taken from
  that measurement.  Slow reads cool, fast reads hot, and the calibration strip
  under the stage carries the same ramp, so the picture can be read as a number
  instead of admired as a gradient.

  The right hand cell keeps the demo honest:

    01  SPEED RAMP   the ribbon, its colour ramp, and the pace dial at the head
    02  PACE TRACK   two series on one pair of axes: the pace the demo commanded
                     into the engine, and the pace the recorder measured back
                     out of it.  They come from different sources on purpose;
                     if the engine ignored a speed change, or if the ribbon were
                     painted from the command, they would separate.

  Everything the page needs is beside the exe and named after it:

    <exe>_orb.png    the sprite, written on first run if it is missing
    <exe>_data.json  the state of the last frame
    <exe>_run.log    the readings, and the verdict of every check
    <exe>_screen.png <exe>_frame_NN.png   captures
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _294_SpeedRampLabFrm in '_294_SpeedRampLabFrm.pas'
    {_294_SpeedRampLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_294_SpeedRampLabForm, _294_SpeedRampLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      { A GUI process that raises inside automation would sit on an exception
        dialog and never flush its log.  The guard turns that into a file beside
        the exe and a non-zero exit code. }
      try
        if _294_SpeedRampLabForm.RunAutomation then
          begin
            Halt(_294_SpeedRampLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_294_SpeedRampLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_294_SpeedRampLabForm.ExitCode);
end.
