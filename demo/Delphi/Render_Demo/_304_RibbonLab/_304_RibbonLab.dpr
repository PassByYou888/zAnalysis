program _304_RibbonLab;

{
  CATMULL ROM RIBBON  (Z.DrawEngine demo 304)
  ===========================================

  Curve in, strip out:

    * sixteen controls on a closed loop with a wobbling radius
    * catmull rom between four points at a time, sampled S times in total
    * tangent from neighbouring samples, normal is that tangent turned 90
    * two rims offset by a breathing half width, body stroked at that width
    * curvature profile on the chart, which is where the strip pinches

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _304_RibbonLabFrm in '_304_RibbonLabFrm.pas'
    {_304_RibbonLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_304_RibbonLabForm, _304_RibbonLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _304_RibbonLabForm.RunAutomation then
          begin
            Halt(_304_RibbonLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_304_RibbonLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_304_RibbonLabForm.ExitCode);
end.
