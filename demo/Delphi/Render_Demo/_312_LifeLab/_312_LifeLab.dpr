program _312_LifeLab;

{
  LIFE ON A GRID  (Z.DrawEngine demo 312)
  =====================================

  One rule, eight neighbours, wrapped edges:

    * birth when the count is exactly three, survival on two or three
    * double buffered, so a generation reads a field nobody is writing
    * age per cell, clamped at forty, drives the colour
    * a ghost layer decays each frame, which is the afterimage of a pattern
    * the chart is population over the last sixty four generations
    * a soup that dies out is reseeded, so the page never sits on an empty field

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _312_LifeLabFrm in '_312_LifeLabFrm.pas'
    {_312_LifeLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_312_LifeLabForm, _312_LifeLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _312_LifeLabForm.RunAutomation then
          begin
            Halt(_312_LifeLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_312_LifeLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_312_LifeLabForm.ExitCode);
end.
