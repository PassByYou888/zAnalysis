program _309_TerrainLab;

{
  CONTOUR TERRAIN  (Z.DrawEngine demo 309)
  =======================================

  Noise, then banding:

    * value noise fbm with a warp term sampled before it
    * one float per cell, 48 to 96 a side, rebuilt every frame
    * eight quantised bands, so the step between bands is the contour
    * dark contours drawn only where the band changes, never per cell
    * the profile is the middle row of the same array

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _309_TerrainLabFrm in '_309_TerrainLabFrm.pas'
    {_309_TerrainLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_309_TerrainLabForm, _309_TerrainLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _309_TerrainLabForm.RunAutomation then
          begin
            Halt(_309_TerrainLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_309_TerrainLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_309_TerrainLabForm.ExitCode);
end.
