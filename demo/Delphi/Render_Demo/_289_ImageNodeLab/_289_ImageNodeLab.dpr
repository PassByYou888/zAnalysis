program _289_ImageNodeLab;

{
  IMAGE NODE LAB  (demo 289)
  ==========================

  WHAT THIS DEMO DOES
  -------------------
  A 2D scene graph, used the way a game uses one, with pictures:

    RIG      one hull picture that turns, with three nozzle flames, a turret
             ring, a gun tube and a muzzle flash bolted to it.  Every part
             stores only a LOCAL transform; its world transform is
             parent.World * local, so turning the hull drags the whole rig.
    LOOSE    the same local values with no parents at all, drawn side by side
             with the rig: this is the bug the unit removes, made visible.
    FLYERS   pictures that fly their own closed-form paths in world space while
             the camera pans, each one rotated to its heading.
    PICK     the rig camera with the artwork removed: bounds circles, the view
             rectangle, three hit-test probes and the cull state of every node.

  WHY THE NODE UNIT EXISTS
  ------------------------
  An immediate-mode renderer draws a picture at screen coordinates.  A machine
  made of parts then needs every part's position recomputed by hand on every
  frame, in the parent's space, with degrees (not radians) and clockwise
  (not counter-clockwise).  Three silent failures follow: an offset applied in
  the wrong space, an angle unit mismatch, and a stale cached world transform
  after a parent moved.  A node tree removes the first two by construction and
  the third by invalidating the cache down the subtree; the terse readings in
  the run log check all three numerically.

  READINGS (written to <exe>_run.log)
    node:assets   which textures came from disk and which were painted
    node:chain    depth, child count and subtree size of a probe rig
    node:follow   world = parent.World * local, cross-checked by hand
    node:rotate   the same child after its parent turned
    node:matrix   Compose / Apply / Inverse / AngleDeg / ScaleFactor
    node:hit      the top-most node under a world point
    node:cull     inside and outside the view rectangle
    node:screen   WorldToScreen -> ScreenToWorld round trip
    node:detach   a detached child keeps its own transform
    node:sort     z ordering applied at attach time
    node:bounds   sprite radius from its own size, plain node reports zero
    node:state    ok only when every check passes

  FILES
    Reads and writes only beside the exe, every name prefixed with the exe name:
    <exe>_hull.png <exe>_plume.png <exe>_ring.png <exe>_tube.png
    <exe>_flash.png <exe>_flyer.png
    <exe>_data.json <exe>_run.log <exe>_screen.png <exe>_frame_NN.png
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _289_ImageNodeLabFrm in '_289_ImageNodeLabFrm.pas' {_289_ImageNodeLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_289_ImageNodeLabForm, _289_ImageNodeLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _289_ImageNodeLabForm.RunAutomation then
        begin
          Halt(_289_ImageNodeLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_289_ImageNodeLabForm.ExitCode);
end.
