program _283_ImageSamplingLab;

{
  IMAGE SAMPLING LAB  (demo 283)
  ==============================

  WHAT THIS DEMO DOES
  -------------------
  One photograph, shrunk to 120..480 px wide by three different resamplers, all
  four results drawn at true size next to each other:

    DIRECT      nearest neighbour, one sample per output pixel
    HALF CHAIN  repeated exact halving, then one box pass
    AREA BOX    exact area weighted average, fractional edges included
    DIFF        |direct - area|, amplified

  WHY IT IS A SEPARATE PAGE
  -------------------------
  Demo 282 answers where a picture goes; this one answers what happens to the
  pixels on the way in.  The shared photograph carries hairlines, a hard
  checkerboard and concentric rings precisely so the three paths fail
  differently on it, and so the page can measure the failure instead of
  describing it.

  THE CHAIN
    1  source     a test photograph built in this demo, saved beside the exe as
                  <exe>_source.png, loaded from there on later runs.  Demos 282
                  and 283 therefore draw the same art
    2  resample   three ways; rebuilt only when the target width changes, since
                  an exact box pass over a megapixel is not a per-frame cost
    3  draw       TDrawEngine.DrawPicture, 1:1, so the page compares resamplers
                  rather than the engine's own scale filter
    4  verify     the area result must preserve the region mean and must flatten
                  the checkerboard to less than half the direct contrast; both
                  are logged as adt: lines

  READINGS (written to <exe>_run.log)
    adt:target   size and reduction ratio
    adt:mean     grey mean of the source and of both results in the checker area
    adt:checker  contrast of the checker area after each path
    adt:draw     build and cell milliseconds
    adt:source   file or synthesised
    adt:state    ok only when every check passes

  FILES
    reads / writes only beside the exe, every name prefixed with the exe name:
    <exe>_source.png, <exe>_data.json, <exe>_run.log, <exe>_screen.png
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _283_ImageSamplingLabFrm in '_283_ImageSamplingLabFrm.pas' {_283_ImageSamplingLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_283_ImageSamplingLabForm, _283_ImageSamplingLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _283_ImageSamplingLabForm.RunAutomation then
        begin
          Halt(_283_ImageSamplingLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_283_ImageSamplingLabForm.ExitCode);
end.
