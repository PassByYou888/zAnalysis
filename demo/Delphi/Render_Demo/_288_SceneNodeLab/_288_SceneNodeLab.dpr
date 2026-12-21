program _288_SceneNodeLab;

{
  SCENE NODE LAB  (demo 288)
  ==========================

  WHAT THIS DEMO DOES
  -------------------
  One turning picture on the left, and six panels that explain why nothing else
  on the page has to move by hand:

    STAGE     the ship spins; its plumes, both turrets, both barrels, both
              muzzle points, the drone and its ring all follow
    ASSEMBLY  the same rig held at angle 0 with the local offsets labelled
    TREE      the live Children[] array, printed in draw order
    PROBE     four live numbers: chain error, muzzle error, hit test, scale
    MATRIX    ship world, turret local, the product, and their difference
    SHOT      the pictures that fly: age, world position, heading

  WHY IT IS A SEPARATE PAGE
  -------------------------
  Z.DrawEngine is immediate mode: DrawPicture paints a rectangle and forgets it.
  A ship assembled from pictures therefore needs a scene graph the moment one
  part must move with another, which is the day the user asks for "a picture
  that turns with parts bound to it".  Z.DrawEngine.Node supplies exactly that:
  a node holds a local matrix, the world matrix is parent.World * local, cached
  and invalidated down the subtree.

  WHAT IS CHECKED
  ---------------
  The page recomputes the muzzle position from angles with plain sin/cos, in a
  different order than the node chain, and prints the maximum difference over 48
  transform pairs.  It does the same for the plume chain with a translated
  parent, for the screen mapping, for the z sort, for hit testing, for culling
  and for re-parenting.  All of it lands in <exe>_run.log.

  READINGS (written to <exe>_run.log)
    node:atlas    the sheet and where it came from
    node:tree     node and sprite counts, shots in flight
    node:spin     plume chain against plain trig, translated parent
    node:muzzle   muzzle point against plain trig, 48 pairs
    node:screen   ScreenCenter against WorldToScreen
    node:scale    a sprite under the camera zoom
    node:zorder   z sort and the hit test that follows it
    node:hit      hit test on the ship subtree
    node:cull     inside / outside by bound radius
    node:detach   Detach semantics, and the re-base that restores the position
    node:draw     milliseconds and sprite count per frame
    node:state    ok only when every check passes

  FILES
    reads / writes only beside the exe, every name prefixed with the exe name:
    <exe>_atlas.png, <exe>_data.json, <exe>_run.log, <exe>_screen.png
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _288_SceneNodeLabFrm in '_288_SceneNodeLabFrm.pas' {_288_SceneNodeLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_288_SceneNodeLabForm, _288_SceneNodeLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _288_SceneNodeLabForm.RunAutomation then
        begin
          Halt(_288_SceneNodeLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_288_SceneNodeLabForm.ExitCode);
end.
