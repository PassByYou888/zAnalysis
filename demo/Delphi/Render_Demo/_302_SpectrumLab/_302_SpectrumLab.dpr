program _302_SpectrumLab;

{
  SPECTRUM WATERFALL  (Z.DrawEngine demo 302)
  ===========================================

  Signal in, magnitude out, history under it:

    * the signal is a sum of sines with drifting phase plus a hash floor
    * the DFT is direct: N samples times N / 2 bins, cosine and sine per pair
    * magnitudes are stored in a forty row ring, one new row per frame
    * the ring is drawn as small heat coloured rectangles, the waveform above
    * the chart plots the first sixty four bins of the same magnitude array

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _302_SpectrumLabFrm in '_302_SpectrumLabFrm.pas'
    {_302_SpectrumLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_302_SpectrumLabForm, _302_SpectrumLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _302_SpectrumLabForm.RunAutomation then
          begin
            Halt(_302_SpectrumLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_302_SpectrumLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_302_SpectrumLabForm.ExitCode);
end.
