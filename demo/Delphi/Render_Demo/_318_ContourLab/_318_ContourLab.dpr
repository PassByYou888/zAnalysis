program _318_ContourLab;

{
  MARCHING SQUARES  (Z.DrawEngine demo 318)
  ==========================================

  One cell, four corners, sixteen cases:

    * a segment on every edge where the field crosses the level
    * the crossing point is a linear interpolation, so neighbours agree exactly
    * the two saddle cases are decided by the cell centre, nothing else
    * the level sweeps, so the coastline is a function of the level
    * the report checks the endpoints are on the level and no end dangles

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _318_ContourLabFrm in '_318_ContourLabFrm.pas'
    {_318_ContourLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_318_ContourLabForm, _318_ContourLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _318_ContourLabForm.RunAutomation then
          begin
            Halt(_318_ContourLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_318_ContourLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_318_ContourLabForm.ExitCode);
end.
