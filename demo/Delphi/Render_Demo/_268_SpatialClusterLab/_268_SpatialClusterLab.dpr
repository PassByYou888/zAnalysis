program _268_SpatialClusterLab;

{
  Demo 268 - spatial cluster lab.

  One point cloud, four algorithms, all inside one frame:

    DBSCAN              Z.Learn.DBSCAN(Data, eps, minPoints)
                        ClusterID -1 is noise, 1..n are the clusters.
    ConvexHull          one TV2L per cluster, ConvexHull runs in place
    BuildTriangle       constrained Delaunay over the cluster centroids
    SilhouetteScore     CalculateSilhouetteScore over the labelled points

  The cloud is 135 points in three density blobs plus 45 points on a loose ring
  between them, generated from a deterministic hash so every capture shows the
  same data and only the two live parameters change the outcome.

  Panels:
    DENSITY CLUSTERING  every point coloured by ClusterID, noise in grey
    SHAPE OF THE CLUSTER filled hull per cluster, centroid dots, centroid mesh
    QUALITY OF THE SPLIT silhouette score, four eps circles, neighbourhood bars

  eps and min points are live. Lowering eps splits a blob, raising it merges the
  ring into a cluster, which the silhouette number then punishes.
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  _268_SpatialClusterLabFrm in '_268_SpatialClusterLabFrm.pas' {_268_SpatialClusterLabForm};

{ True when the caller asked for an unattended run.  FMX defers the real form
  creation until the message loop starts, so automation cannot rely on OnCreate
  having fired: it must force creation first. }
function HasAutomationArg: Boolean;
var
  I: Integer;
  S: string;
begin
  Result := False;
  for I := 1 to ParamCount do
    begin
      S := ParamStr(I);
      if SameText(S, '--auto') or S.StartsWith('--ui-shot') then
          Exit(True);
    end;
end;

begin
  Application.Initialize;
  Application.CreateForm(T_268_SpatialClusterLabForm, _268_SpatialClusterLabForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _268_SpatialClusterLabForm.RunAutomation then
        begin
          Halt(_268_SpatialClusterLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_268_SpatialClusterLabForm.ExitCode);
end.
