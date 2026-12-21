program _310_HullLab;

{
  CONVEX HULL SWEEP  (Z.DrawEngine demo 310)
  =========================================

  One sort, two walks, sixty four projections:

    * polar scatter with a squared radius, so the hull is a few outliers
    * insertion sort by x then y, then the monotone chain
    * cross product sign decides left turn, collinear points are dropped
    * area by the shoelace sum, perimeter by the edge lengths
    * width by projecting the hull on sixty four directions
    * the chart is that sweep; its minimum is the caliper width

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _310_HullLabFrm in '_310_HullLabFrm.pas'
    {_310_HullLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_310_HullLabForm, _310_HullLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _310_HullLabForm.RunAutomation then
          begin
            Halt(_310_HullLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_310_HullLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_310_HullLabForm.ExitCode);
end.
