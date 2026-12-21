program _317_HilbertLab;

{
  HILBERT RANGES  (Z.DrawEngine demo 317)
  =======================================

  One index per cell, and a box that asks for cells:

    * the curve visits every cell once and always steps to a neighbour
    * a box becomes a set of index values, and a set becomes runs
    * few runs means a range query, many runs means a scan
    * the same cells in row order give one run per row, every time
    * the report checks the curve is a permutation and every step is legal

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _317_HilbertLabFrm in '_317_HilbertLabFrm.pas'
    {_317_HilbertLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_317_HilbertLabForm, _317_HilbertLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _317_HilbertLabForm.RunAutomation then
          begin
            Halt(_317_HilbertLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_317_HilbertLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_317_HilbertLabForm.ExitCode);
end.
