program _307_LSystemLab;

{
  L SYSTEM GARDEN  (Z.DrawEngine demo 307)
  ======================================

  A rewrite rule, then a turtle:

    * axiom F, rule F -> F[+F]F[-F][F], one pass per level
    * the string is interpreted, not compiled into a mesh
    * the stack holds position, heading and scale at every bracket
    * width and hue both fall with the level, so depth is visible
    * segments stay in unit space and are fitted to the cell once
    * the chart is the segment count per level, which is the growth rate

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _307_LSystemLabFrm in '_307_LSystemLabFrm.pas'
    {_307_LSystemLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_307_LSystemLabForm, _307_LSystemLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _307_LSystemLabForm.RunAutomation then
          begin
            Halt(_307_LSystemLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_307_LSystemLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_307_LSystemLabForm.ExitCode);
end.
