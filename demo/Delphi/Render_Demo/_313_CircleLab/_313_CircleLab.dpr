program _313_CircleLab;

{
  SMALLEST ENCLOSING CIRCLE  (Z.DrawEngine demo 313)
  ================================================

  Incremental support, three passes at most:

    * circle from one point, then two, then the circumcircle of three
    * any point outside becomes support and rescans the prefix
    * circumcircle from the perpendicular bisectors, degenerate cases fall back
    * the radius is monotone over prefixes, which the chart plots directly
    * the support points are drawn pale, and there are never more than three

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _313_CircleLabFrm in '_313_CircleLabFrm.pas'
    {_313_CircleLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_313_CircleLabForm, _313_CircleLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _313_CircleLabForm.RunAutomation then
          begin
            Halt(_313_CircleLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_313_CircleLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_313_CircleLabForm.ExitCode);
end.
