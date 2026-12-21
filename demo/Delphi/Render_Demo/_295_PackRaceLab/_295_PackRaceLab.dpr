program _295_PackRaceLab;

{
  PACK RACE  (Z.DrawEngine / Z.BulletMovementEngine demo 295)
  ==========================================================

  Demo 294 painted one comet and used the recorder to colour its tail by pace.
  This page asks a bigger question of the same recorder: with three of them
  running at once, who is ahead, and when did that change?

    * three Z.BulletMovementEngine instances run the same closed track
    * each keeps its own history window and paints its own ribbon
    * all three pulse on one period with different phases and amplitudes, so the
      order on the track keeps changing
    * the chart plots accumulated distance minus the pack mean, which makes the
      curves cross exactly where a pass happens

  The two claims are kept apart on purpose.  The picture on the left is drawn
  from the three history windows; the curve on the right is drawn from the
  accumulated distance ring.  A crossing is therefore a real event on the track,
  not an artefact of how the ribbon happens to be drawn.

  Files, all beside the exe and named after it:

    <exe>_orb.png    the sprite, written on first run if it is missing
    <exe>_data.json  the state of the last frame, read back on the next start
    <exe>_run.log    the readings, and the verdict of every check
    <exe>_screen.png <exe>_frame_NN.png   captures
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _295_PackRaceLabFrm in '_295_PackRaceLabFrm.pas'
    {_295_PackRaceLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_295_PackRaceLabForm, _295_PackRaceLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      { A GUI process that raises inside automation would sit on an exception
        dialog and never flush its log.  The guard turns that into a file beside
        the exe and a non-zero exit code. }
      try
        if _295_PackRaceLabForm.RunAutomation then
          begin
            Halt(_295_PackRaceLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_295_PackRaceLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_295_PackRaceLabForm.ExitCode);
end.
