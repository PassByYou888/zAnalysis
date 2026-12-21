program _300_VoronoiLab;

{
  VORONOI FRACTURE  (Z.DrawEngine demo 300)
  ======================================

  A shard is the set of points closer to its own site than to any other.
  That definition is a recipe: start with the page, and for every rival site
  cut away the half plane on its side of the bisector.

    * N sites scattered by a hash, so the picture is identical on every run
    * each cell is clipped N times, one bisector per rival (quadratic, on
      purpose: the cost card is the point of the demo)
    * area by shoelace, then the shoelace normal sum decides fill colour
    * the shard is offset away from the centre and turned about its centroid,
      which is the whole animation: no physics, no solver

  Files beside the exe: <exe>_run.log, <exe>_data.json, <exe>_frame_NN.png.
  Nothing is read or written outside the directory that holds the exe.

}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _300_VoronoiLabFrm in '_300_VoronoiLabFrm.pas'
    {_300_VoronoiLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_300_VoronoiLabForm, _300_VoronoiLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      try
        if _300_VoronoiLabForm.RunAutomation then
          begin
            Halt(_300_VoronoiLabForm.ExitCode);
          end;
      except
        on E: Exception do
          begin
            TFile.WriteAllText(TPath.Combine(ExtractFilePath(ParamStr(0)),
              '_300_VoronoiLab_auto_err.txt'),
              E.ClassName + ': ' + E.Message + sLineBreak + E.StackTrace);
            Halt(2);
          end;
      end;
    end;
  Application.Run;
  Halt(_300_VoronoiLabForm.ExitCode);
end.
