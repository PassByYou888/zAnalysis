program _276_LearnIndex3;

{
  LEARNING INDEX THREE  (demo 276)
  ================================

  WHAT THIS PAGE IS
  -----------------
  A contact sheet for the third batch of learning demos. It runs no library
  algorithm itself: every cell names one lab, the unit it exercises and what
  the lab actually shows. The four working demos are separate projects with
  the same five file layout, so the index is a map, not a launcher.

  THE FOUR LABS
  -------------
  272  TSP Route Lab          Z.Learn.TSP
       Places 12..40 hashed cities, builds a nearest-neighbour tour, then runs
       2-opt passes over it. The field shows the greedy tour faint and the
       improved tour bright; the history panel plots tour length per pass;
       TourLength and ValidateTour verify the result. Live: city count and
       maximum passes.

  273  PageRank Lab           Z.Learn.PageRank
       One fixed 14 node directed graph, ranked by power iteration. Node
       radius follows score, the table prints score next to in-degree, and the
       third panel re-runs ComputePageRank at every iteration cap to plot the
       L1 change. Live: damping and iteration cap.

  274  Decision Tree Lab      Z.Learn.DecisionTree
       CART growth over three overlapping blobs. The first panel is a 440 x
       440 prediction grid rendered as a raster, the second shows the class
       mix of the largest leaves plus feature importance, the third prints
       Explain() for one probe point. Live: max depth and minimum leaf size.

  275  K-Means Palette Lab    Z.Learn.KM
       Quantises a 160 x 160 test image to a computed palette. KMeansCluster
       runs k-means++ over 6400 RGB samples; every pixel is then mapped to the
       nearest centre and the page measures MSE, PSNR, bits per pixel and a
       per-pixel error histogram. Live: colour count and restarts.

  HOW EACH LAB IS VERIFIED
  ------------------------
  Every exe accepts

      --auto [--frames=3] [--p0=.. --p1=..]

  and writes <exe>_frame_00..02.png plus an <exe>_run.log that ends with

      auto_complete frames=3 exit=0

  Exit code 0 plus that line is the pass condition. --p0 and --p1 set the two
  live parameters before the capture, so a preset can be checked visually as
  well as numerically.  Every path is relative to the exe directory and every
  file name starts with the exe base name, so the folder can be copied away.

  LAYOUT CONTRACT
  ---------------
  Each project is five files: .dpr, .dproj, .res, .fmx, .pas. The exe goes to
  ..\Binary, DCUs to ..\Temp\$(Platform)\$(Config), and both Win32 and Win64
  are configured. Builds are plain dcc32 plus MSBuild; no package or IDE-only
  step is involved.

  NOTE
  ----
  The accent dot under the header travels with the clock, so the three
  automated frames differ even though the page itself is static.
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  _276_LearnIndex3Frm in '_276_LearnIndex3Frm.pas' {_276_LearnIndex3Form};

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
  Application.CreateForm(T_276_LearnIndex3Form, _276_LearnIndex3Form);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _276_LearnIndex3Form.RunAutomation then
        begin
          Halt(_276_LearnIndex3Form.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_276_LearnIndex3Form.ExitCode);
end.
