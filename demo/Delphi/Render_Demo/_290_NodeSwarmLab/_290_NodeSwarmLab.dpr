program _290_NodeSwarmLab;

{
  NODE SWARM  (demo 290)
  ======================

  WHAT THIS DEMO SHOWS
  --------------------
  The same scene graph as demo 289, pushed until its structure is the point:

    FORMATION  one root node owns three ring nodes, and each ring owns a circle
               of pictures.  Turning the root turns 36 pictures, and none of
               them stores an absolute position: world = parent.World * local.
               Each ring carries its own angle and its own z band, so the inner
               ring paints on top of the outer one without a sort key per
               picture.
    SWARM      96 pictures that are roots, not children: each one wanders a
               bounded world on a closed-form path, and the scene's z order is
               rewritten every frame from the picture's y, so the swarm has
               depth.  This is the case that punishes a renderer: many small
               pictures, one texture, a fresh draw order every frame.
    FOLLOW     a hero picture on a long path and a camera that trails it by a
               fixed number of seconds.  Four landmark pictures are pinned in
               world space; if the camera were not doing its job they would
               move, so their screen positions are the proof.

  WHY A NODE TREE EARNS ITS KEEP HERE
  -----------------------------------
  The formation could be 36 hand-computed positions, and the swarm could be 96
  hand-computed positions plus a hand-written sort.  Both work until someone
  edits one number.  With a tree, the formation is "three rings under one root"
  and the sort is "z := round(y)" once per frame; the arithmetic that turns
  those two sentences into pixels lives in one place and is checked by the
  readings in the run log.

  READINGS (written to <exe>_run.log)
    node:assets     which pictures came from disk and which were painted
    node:form       ring count, picture count, root angle, parent links
    node:swarm      picture count, how many are inside the world box
    node:zorder     the draw order really is ascending y
    node:follow     camera position, hero position, measured lag in seconds
    node:landmark   screen positions of four world-pinned pictures
    node:draw       measured milliseconds for the whole page
    node:layout     row geometry at 1600x900 and at 1280x720
    node:state      ok only when every check passes

  FILES
    Reads and writes only beside the exe, every name prefixed with the exe name:
    <exe>_tile.png  <exe>_orb.png  <exe>_mark.png
    <exe>_data.json <exe>_run.log  <exe>_screen.png <exe>_frame_NN.png
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _290_NodeSwarmLabFrm in '_290_NodeSwarmLabFrm.pas' {_290_NodeSwarmLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_290_NodeSwarmLabForm, _290_NodeSwarmLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _290_NodeSwarmLabForm.RunAutomation then
        begin
          Halt(_290_NodeSwarmLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_290_NodeSwarmLabForm.ExitCode);
end.
