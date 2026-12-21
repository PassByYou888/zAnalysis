program _284_ImageAtlasLab;

{
  IMAGE ATLAS LAB  (demo 284)
  ===========================

  WHAT THIS DEMO DOES
  -------------------
  One 512 x 512 sheet, sixteen cells of 128 px.  The page draws it four ways,
  and every one of those ways is still the same single bitmap:

    ATLAS       the whole sheet, selected cell marked
    CELL        one cell cut out by its source rectangle
    NINE PATCH  the frame tile stretched: corners fixed, edges stretched
    SPIN        one cell rotated inside its destination box

  THE CHAIN
    1  sheet     built in this demo and saved beside the exe as
                 <exe>_atlas.png; loaded from there on later runs, so the
                 asset can be repainted by hand
    2  plan      PlanNine resolves a slice into nine source/destination pairs;
                 the painter and the log both read that one function
    3  draw      TDrawEngine.DrawPicture with source and destination
                 rectangles, and with an angle for the spin panel
    4  verify    the nine pieces must partition the destination exactly and the
                 rotated box must follow the cosine law; both adt: lines

  READINGS (written to <exe>_run.log)
    adt:atlas   sheet size, grid, provenance
    adt:cell    the selected cell's source rectangle
    adt:nine    slice sweep: corner kept, pieces summing to the destination
    adt:spin    angle sweep: the bounding box of a turned cell
    adt:draw    build and cell milliseconds
    adt:state   ok only when every check passes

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
  _284_ImageAtlasLabFrm in '_284_ImageAtlasLabFrm.pas' {_284_ImageAtlasLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_284_ImageAtlasLabForm, _284_ImageAtlasLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _284_ImageAtlasLabForm.RunAutomation then
        begin
          Halt(_284_ImageAtlasLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_284_ImageAtlasLabForm.ExitCode);
end.
