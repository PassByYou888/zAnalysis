program _299_FlowFieldLab;

{
  CURL FLOW FIELD  (Z.DrawEngine demo 299)
  ========================================

  A flow field is the cheapest way to make motion look alive: a scalar noise
  field, a curl of it, and a set of particles that are carried by it.

    * the field is fbm value noise, sampled at the particle position times the
      FIELD ZOOM, stretched to a full turn and rotated by the clock
    * one Euler step per frame per particle, then the field wraps at the edge
      so no particle ever falls off the page
    * every particle keeps a five point ring of its own history, so the picture
      is a thousand short trails and not a thousand dots
    * colour is the field magnitude through the heat ramp, and the chart is the
      histogram of exactly that number

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _299_FlowFieldLabFrm in '_299_FlowFieldLabFrm.pas'
    {_299_FlowFieldLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_299_FlowFieldLabForm, _299_FlowFieldLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _299_FlowFieldLabForm.RunAutomation then
          begin
            Halt(_299_FlowFieldLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_299_FlowFieldLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_299_FlowFieldLabForm.ExitCode);
end.
