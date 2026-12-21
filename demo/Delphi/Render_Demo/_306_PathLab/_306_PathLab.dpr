program _306_PathLab;

{
  A STAR ON A GRID  (Z.DrawEngine demo 306)
  ========================================

  Best first search over a four connected grid:

    * walls from a hash, plus one carved corridor so a path always exists
    * open list as a flat array, linear scan for the smallest f
    * g is steps so far, h is manhattan to the goal, f is g plus h
    * closed cells coloured by g, frontier cells in amber
    * the answer is the parent chain walked back from the goal
    * the chart is the spread of g across the closed set

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _306_PathLabFrm in '_306_PathLabFrm.pas'
    {_306_PathLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_306_PathLabForm, _306_PathLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _306_PathLabForm.RunAutomation then
          begin
            Halt(_306_PathLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_306_PathLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_306_PathLabForm.ExitCode);
end.
