program _316_DelaunayLab;

{
  DELAUNAY MESH  (Z.DrawEngine demo 316)
  ======================================

  Bowyer Watson, the whole algorithm in four moves:

    * a super triangle far outside the square holds the first point
    * every triangle whose circumcircle contains the new point is bad
    * the cavity boundary is the edges that only one bad triangle owns
    * fan the boundary back to the point, and the condition still holds

  The amber triangles are the cavity that the last point just rebuilt.
  The chart counts visible triangles per insertion, about two per point.
  The report checks every circle for a stray point and fails if it finds one.

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _316_DelaunayLabFrm in '_316_DelaunayLabFrm.pas'
    {_316_DelaunayLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_316_DelaunayLabForm, _316_DelaunayLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _316_DelaunayLabForm.RunAutomation then
          begin
            Halt(_316_DelaunayLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_316_DelaunayLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_316_DelaunayLabForm.ExitCode);
end.
