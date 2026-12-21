program _297_Chart_CameraLab;

{ Chart_Demo 297 - Camera Lab (Lazarus / FPC port).

  The one demo whose subject is the camera itself: two lens widths on the same
  pie, a donut cut open by the near plane, and a gauge row.

  Self contained by design: the only file read at startup is
  _297_Chart_CameraLab_data.json in the executable folder (created on first
  run), and closing the window writes _297_Chart_CameraLab_run.log plus
  _297_Chart_CameraLab_screen.png into that same folder.

  Keys: T next theme, Shift+T previous theme, R raster path, H hardware path,
  S screenshot now, ESC exit.
  Command line:
    --auto=<frames>  --mode=raster|hardware  --theme=<name>  --no-shot }

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Forms,
  ChartDemo.Host,
  _297_Chart_CameraLabForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Chart 297 CameraLab';
  Application.CreateForm(TCameraLabForm, CameraLabForm);
  Application.Run;
end.