program _273_PageRankLab;

{
  PAGERANK LAB  (demo 273)
  ========================

  WHAT THIS DEMO DOES
  -------------------
  Builds one fixed directed graph of 14 nodes and ranks it with power
  iteration from Z.Learn.PageRank:

    ComputePageRank   iterates  score = (1-d)/n + d * (link mass + dangling
                      mass)  until the L1 change falls under the tolerance or
                      the iteration cap is reached
    InDegreeArray     counts incoming edges, which is deliberately NOT the
                      same quantity as rank

  The graph is built from a ring (so every node has at least one outgoing
  edge), one chord set, two hubs that collect many links, two long chains that
  feed those hubs, and one deliberately small sink so the dangling
  redistribution path in the library is exercised.

  PANELS
  ------
  GRAPH AND RANK
    Circle layout, all 14 edges of the ring plus the chords and hub links.
    Node radius is proportional to the computed score, not to the link count,
    and the strongest node is drawn in cyan with a bright rim.

  RANK TABLE
    The eight strongest nodes, sorted by score, with the raw in-degree at the
    right. A node with many incoming links can still rank below a node that
    is fed by strong nodes; that is the whole point of the algorithm.

  L1 MOVE PER ITERATION
    For iteration caps 1..MAX ITER the demo re-runs ComputePageRank and
    measures the L1 distance between consecutive score vectors. The curve
    falls as the iteration converges; damping close to 1 makes it fall slowly.

  READINGS
  ---------
    damping          live, 0.05..0.95
    max iterations   live, 2..40
    iterations used  passes before the tolerance was met
    converged        tolerance 1e-7 reached inside the cap
    sum of scores    always 1.000, printed as a sanity check
    top node share   the leading score in the graph panel footer

  TRY THIS
  ---------
    * Push damping to 0.95: the convergence curve flattens and the run needs
      more iterations for the same tolerance.
    * Pull damping to 0.05: rank collapses towards uniform, every node has
      almost the same radius.
    * Lower MAX ITER to 2 and watch "converged" become no while the table
      still shows a plausible ordering.

  SOURCE
  ------
  Z.Learn.PageRank: ComputePageRank, InDegreeArray.
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  _273_PageRankLabFrm in '_273_PageRankLabFrm.pas' {_273_PageRankLabForm};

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
  Application.CreateForm(T_273_PageRankLabForm, _273_PageRankLabForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _273_PageRankLabForm.RunAutomation then
        begin
          Halt(_273_PageRankLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_273_PageRankLabForm.ExitCode);
end.
