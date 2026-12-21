program _293_TrailWeightsLab;

{
  TRAIL WEIGHTS  (Z.DrawEngine / Z.BulletMovementEngine demo 293)
  ===============================================================

  Demo 291 painted one comet's afterimage as one sprite per recorded sample;
  demo 292 did it twice, side by side.  Both work, but a sprite stack spends
  alpha on every sample, and where samples overlap the alpha adds up, so a fast
  comet with a long history saturates into a blob.

  This page puts the same motion in three lanes and paints each lane with a
  different renderer:

    01  STACK    one sprite per sample, alpha and size ramped with age
    02  STREAK   one polyline, width and alpha ramped with age
    03  HYBRID   the polyline plus the last few samples as sprites

  All three lanes run their own Z.BulletMovementEngine over the same geometry at
  the same commanded speed, so the three recorders hold the same motion and any
  difference on screen comes from the renderer alone.  The chart plots the alpha
  each renderer actually passed to Z.DrawEngine for each sample of the window,
  which is the numeric reason the stack reads as a blob and the streak reads as
  a tail.

  Files: reads and writes only beside the exe, all prefixed with the exe name.
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _293_TrailWeightsLabFrm in '_293_TrailWeightsLabFrm.pas'
    {_293_TrailWeightsLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_293_TrailWeightsLabForm, _293_TrailWeightsLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      { A GUI process that raises inside automation would sit on an exception
        dialog and never flush its log.  The guard turns that into a file beside
        the exe and a non-zero exit code. }
      try
        if _293_TrailWeightsLabForm.RunAutomation then
          begin
            Halt(_293_TrailWeightsLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_293_TrailWeightsLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_293_TrailWeightsLabForm.ExitCode);
end.
