program _272_TspRouteLab;

{
  TSP ROUTE LAB  (demo 272)
  =========================
  
  WHAT THIS DEMO DOES
  -------------------
  Places a fixed set of cities inside a unit square, then solves the same
  travelling-salesman problem twice with the Z.Learn.TSP unit:
  
    1. NearestNeighborTour  builds a greedy cycle: from each city it jumps to
       the closest city not yet visited. This is fast, and usually visibly bad,
       because the last few hops have to close a long gap.
  
    2. TwoOptImprove takes that cycle and repeatedly looks for a pair of edges
       whose removal and reconnection shortens the tour (the classic 2-opt
       move). It runs for a live number of passes and stops early when a pass
       finds nothing to improve.
  
    3. TourLength scores both cycles with the same distance function, and
       ValidateTour checks that the improved tour still visits every city
       exactly once.
  
  PANELS
  ------
  CITIES AND BOTH TOURS
    The faint amber cycle is the nearest-neighbour baseline, the bright cyan
    cycle is the tour after the 2-opt passes. The red square is the depot (city
    0); every cycle starts and ends there. Both cycles visit all cities, so the
    difference you see is purely the order of the hops.
  
  LENGTH PER PASS
    The history array returned by TwoOptImprove, plotted pass by pass. The
    vertical axis is scaled to the observed range, so the curve shows how much
    each pass actually bought. A flat tail means the search has converged;
    the loop stops on its own before the pass budget is spent.
  
  LONGEST LEGS OF THE TOUR
    The five longest hops that survive every pass, with the city indices at
    each end. These are real constraints of this instance, not failures of the
    search: a leg stays long when every alternative reconnection would be
    worse.
  
  READINGS
  --------
    cities          12..40, set live
    greedy length   total length of the nearest-neighbour cycle
    improved length total length after the 2-opt passes
    improvement %   (greedy - improved) / greedy
    passes used     how many passes ran before the loop stopped
    validate tour   TRUE when the tour is a permutation of all city indices
  
  WHY THE CITIES ARE FIXED
  ------------------------
  Every city position comes from a small integer hash of (index, salt). There
  is no clock and no random generator in this demo, so the same city count
  always produces exactly the same layout, the same baseline and the same
  improved tour. That makes the numbers on screen reproducible by hand.
  
  TRY THIS
  --------
    * Raise MAX PASSES one step at a time and watch the history curve flatten.
    * Drop CITIES to 12: the greedy tour is often already optimal, so the
      improvement lands near zero and the history is a single point.
    * Watch the longest-leg chart when the city count changes; the worst hop
      usually sits where the greedy tour closed its loop early.
  
  SOURCE
  ------
  Z.Learn.TSP: Dist, TourLength, NearestNeighborTour, TwoOptImprove,
  ValidateTour.
  
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  _272_TspRouteLabFrm in '_272_TspRouteLabFrm.pas' {_272_TspRouteLabForm};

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
  Application.CreateForm(T_272_TspRouteLabForm, _272_TspRouteLabForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _272_TspRouteLabForm.RunAutomation then
        begin
          Halt(_272_TspRouteLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_272_TspRouteLabForm.ExitCode);
end.
