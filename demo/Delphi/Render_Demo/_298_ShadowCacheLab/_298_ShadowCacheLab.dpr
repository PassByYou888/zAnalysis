program _298_ShadowCacheLab;

{
  SHADOW CACHE FIELD  (Z.DrawEngine demo 298)
  ==========================================

  Demo 297 proved that an alpha picture can cast a blur of its own silhouette.
  This page measures the bill: what does one more instance cost once the blur
  exists?  The answer is the whole point - almost nothing, because the shadow is
  cached per texture and not per instance.

    * six TDETexture_FMX photograph strips, the same six reused by every strip
      on the stage, from INSTANCES=8 up to INSTANCES=96
    * every strip is still drawn inside its own BeginCaptureShadow /
      EndCaptureShadow block, with its own rotation and its own bounce
    * the queue time of every single strip is taken on its own stopwatch
      reading, so the chart shows six build spikes and then a flat tail
    * the frame is timed three ways: submit, flush, and the first submit held
      apart because that is the frame that builds all six blurs

  The blur is cached per texture inside the engine (TDETexture.StaticShadow).
  Moving the sigma throws that cache away, so the frame after a BLUR change pays
  the build again - the cliff this page exists to show, next to the flat tail
  that proves the count itself is free.

  FILES, all beside the exe and named after it:

    <exe>_run.log     the readings, and the verdict of every check
    <exe>_data.json   the state of the last frame
    <exe>_tex0..5.png the six strips, rewritten only if a file is missing

  Nothing is read or written outside the directory that holds the exe.
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _298_ShadowCacheLabFrm in '_298_ShadowCacheLabFrm.pas'
    {_298_ShadowCacheLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_298_ShadowCacheLabForm, _298_ShadowCacheLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      { A GUI process that raises inside automation would sit on an exception
        dialog and never flush its log.  This guard turns that into a file
        beside the exe and a non-zero exit code. }
      try
        if _298_ShadowCacheLabForm.RunAutomation then
          begin
            Halt(_298_ShadowCacheLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_298_ShadowCacheLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_298_ShadowCacheLabForm.ExitCode);
end.
