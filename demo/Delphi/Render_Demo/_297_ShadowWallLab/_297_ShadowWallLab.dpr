program _297_ShadowWallLab;

{
  ALPHA SHADOW WALL  (Z.DrawEngine demo 297)
  =========================================

  Demo 296 put a recorder inside a shooter.  This page leaves the movement
  library alone and stresses the rasteriser instead: Z.DrawEngine can cast a
  shadow from a picture's alpha channel, and the shadow pass doubles the amount
  of pixel blending a frame costs.

    * every card on the stage is a TDETexture_FMX built from arithmetic, with a
      rounded alpha silhouette and a three pixel rim
    * every card is drawn inside its own BeginCaptureShadow / EndCaptureShadow
      block, so its shadow is a gaussian blur of its own alpha, offset and
      multiplied by the shadow alpha, queued under the card itself
    * the wall fills the stage: cards overlap, and an opaque mat underneath
      catches every shadow that reaches past a card edge
    * submit time, flush time and the blended megapixel area are measured per
      frame, and the first frame is reported apart because it is the frame that
      builds the blur of every texture

  The blur is cached per texture inside the engine.  Moving the sigma throws
  that cache away, so the frame after a BLUR change pays the build again - the
  cliff this page exists to show.

  FILES, all beside the exe and named after it:

    <exe>_run.log     the readings, and the verdict of every check
    <exe>_data.json   the state of the last frame

  Nothing is read or written outside the directory that holds the exe.
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _297_ShadowWallLabFrm in '_297_ShadowWallLabFrm.pas'
    {_297_ShadowWallLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_297_ShadowWallLabForm, _297_ShadowWallLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      { A GUI process that raises inside automation would sit on an exception
        dialog and never flush its log.  This guard turns that into a file
        beside the exe and a non-zero exit code. }
      try
        if _297_ShadowWallLabForm.RunAutomation then
          begin
            Halt(_297_ShadowWallLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_297_ShadowWallLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_297_ShadowWallLabForm.ExitCode);
end.
