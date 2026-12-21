program _282_ImageFitLab;

{
  IMAGE FIT LAB  (demo 282)
  =========================

  WHAT THIS DEMO DOES
  -------------------
  One source picture, drawn four times into four identical frames, each with a
  different placement policy: CONTAIN, COVER, STRETCH and TILE.  Every cell
  states the scale it used, the share of the picture it kept and what the
  placement cost.  The bottom strip carries the numbers, a map of the crop
  window and the source file itself.

  WHY IT IS A SEPARATE PAGE
  -------------------------
  All the earlier demos draw rasters that were built to fit their panel, so
  none of them ever had to answer "where does this picture go".  This page is
  the reference for that decision, and it is the only page in the suite that
  drives the engine's source / destination rectangle pair directly.

  THE CHAIN
    1  source     1024 x 640 synthesised once and written beside the exe as
                  <exe>_source.png.  A later run loads that file instead, so a
                  real photograph dropped there is drawn by this page
    2  geometry   per placement: a source rectangle and a destination rectangle.
                  COVER crops by asking for less source; TILE cuts its edge
                  cells by shortening their source rectangle.  Nothing relies on
                  a clip stack the engine does not have
    3  draw       TDrawEngine.DrawPicture, timed
    4  verify     the geometry is checked against the arithmetic definition of
                  each policy, and the log says so

  READINGS (written to <exe>_run.log)
    adt:fit      contain / cover scales, kept and cropped shares, deformation
    adt:tile     tile size, grid, cut edge tiles
    adt:draw     blit milliseconds
    adt:source   file or synthesised
    adt:state    ok only when every check passes

  FILES
    reads / writes only beside the exe, and every name starts with the exe
    prefix:  <exe>_source.png, <exe>_data.json, <exe>_run.log, <exe>_screen.png
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _282_ImageFitLabFrm in '_282_ImageFitLabFrm.pas' {_282_ImageFitLabForm};

{ Startup.  The form and the host write every file, and they only ever write
  beside the exe, so the program itself has no file plumbing left. }

begin
  Application.Initialize;
  Application.CreateForm(T_282_ImageFitLabForm, _282_ImageFitLabForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _282_ImageFitLabForm.RunAutomation then
        begin
          Halt(_282_ImageFitLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_282_ImageFitLabForm.ExitCode);
end.
