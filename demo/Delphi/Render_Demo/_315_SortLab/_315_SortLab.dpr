program _315_SortLab;

{
  SORT RACE  (Z.DrawEngine demo 315)
  ================================

  One permutation, two algorithms, one clock:

    * the input is a permutation of 0 .. N-1, so the strip is readable directly
    * merge sort is bottom up, snapshots at merge window boundaries
    * quick sort is median of three, snapshots after each finished partition
    * each comparison is counted, both curves are cumulative comparisons
    * each snapshot is the same share of that algorithm comparison budget
    * merge snapshots splice scratch and live runs, so a mid window state is real
    * the run fails itself if either result is not a sorted permutation

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _315_SortLabFrm in '_315_SortLabFrm.pas'
    {_315_SortLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_315_SortLabForm, _315_SortLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _315_SortLabForm.RunAutomation then
          begin
            Halt(_315_SortLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_315_SortLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_315_SortLabForm.ExitCode);
end.
