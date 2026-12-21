program _322_Coord3DLab;

{
  Render_Demo 322 - 3D Coordinate Lab.

  Port of S:\Render_Demo\_322_Coord3DLab, which the Delphi suite wrote against
  Z.DrawEngine.FMX.  The library it demonstrates, Z.DrawEngine.Coord3D, is pure
  software: a camera, a viewport and a depth sorted primitive list that emit
  ordinary 2D commands.  Nothing in it needs a GPU, so the page ports to
  Lazarus unchanged and then runs on either presenter this suite ships.

  Three panels, one library:
    01 DEPTH LADDER       the same plate at z -6 .. -22.  -Z is away from the
                          eye, so every plate is smaller; the projected height
                          of each one is measured and printed, which makes the
                          depth law checkable instead of merely visible.
    02 ORBIT / PAINTER    a shaded box, a floor grid and world axes under an
                          orbit camera, painted far to near.
    03 PICTURE PLANE      one real photograph on four 3D quads: three billboards
                          that recede, plus one fixed quad yawed -10 degrees.

  Live parameters: YAW, PITCH, FOV.  The host owns SPEED and ANIMATE, and the
  same host writes the run log, the snapshot and the exit screen.

  Files, all beside the exe and prefixed with the exe name:
    _322_Coord3DLab_photo.jpg   the photograph of the picture panel
    _322_Coord3DLab_run.log     append only trace, with the self check values
    _322_Coord3DLab_screen.png  the window at exit
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _322_Coord3DLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / 3D Coordinate Lab';

  Scene := NewCoord3DLabScene;
  { Design fixed: the page is authored in 1600 x 900 units and the view beside
    the deck is 1240 x 900.  Without this flag the backend maps one design unit
    to one surface pixel and the right edge of the page - the whole PICTURE
    PLANE panel - is simply cut off.  With it the backend fits the complete
    design box into the view, keeps the aspect ratio and letterboxes, which is
    exactly what the Delphi original did with its scaling matrix. }
  RunDemo(Scene, True);
end.
