program _305_ReactionLab;

{
  GRAY SCOTT FIELDS  (Z.DrawEngine demo 305)
  ==========================================

  Two scalars and one coupling:

    * A and B on a square grid, wrapped, two float buffers and two scratch buffers
    * nine point laplacian on both fields, Da 0.16 and Db 0.08
    * dA = Da lap A - A B B + F (1 - A)
    * dB = Db lap B + A B B - (F + K) B
    * explicit euler, two passes per frame, one filled box per cell
    * the chart is the distribution of B, which is the shape of the pattern

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _305_ReactionLabFrm in '_305_ReactionLabFrm.pas'
    {_305_ReactionLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_305_ReactionLabForm, _305_ReactionLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _305_ReactionLabForm.RunAutomation then
          begin
            Halt(_305_ReactionLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_305_ReactionLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_305_ReactionLabForm.ExitCode);
end.
