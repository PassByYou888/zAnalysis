program _301_MetaballLab;

{
  METABALL ISOLINE  (Z.DrawEngine demo 301)
  =========================================

  The picture is a level set, not a mesh:

    * N masses drift on coprime Lissajous loops, field = sum of m / (r^2 + eps)
    * a grid of G x G samples, G from 16 to 96, re-sampled every frame
    * marching squares: four edge tests per cell, crossing placed by linear
      interpolation, saddle cells paired in reading order
    * the segment is drawn three times (9 px, 3.4 px, 1.2 px) to fake a glow
    * the chart is one horizontal slice of the same field

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _301_MetaballLabFrm in '_301_MetaballLabFrm.pas'
    {_301_MetaballLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_301_MetaballLabForm, _301_MetaballLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _301_MetaballLabForm.RunAutomation then
          begin
            Halt(_301_MetaballLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_301_MetaballLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_301_MetaballLabForm.ExitCode);
end.
