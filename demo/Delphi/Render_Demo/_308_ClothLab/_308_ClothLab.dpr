program _308_ClothLab;

{
  VERLET CLOTH  (Z.DrawEngine demo 308)
  =====================================

  Positions only, no velocity anywhere:

    * x new = x + (x - x old) * drag + force, top row pinned
    * links are index pairs with a rest length measured at build
    * structural right and down, plus both diagonals of every cell
    * relaxation pushes both ends half the error, pinned end stays put
    * strain drives the colour, so taut reads amber and slack reads blue
    * the chart is the hem height per column, which is the drape

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _308_ClothLabFrm in '_308_ClothLabFrm.pas'
    {_308_ClothLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_308_ClothLabForm, _308_ClothLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _308_ClothLabForm.RunAutomation then
          begin
            Halt(_308_ClothLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_308_ClothLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_308_ClothLabForm.ExitCode);
end.
