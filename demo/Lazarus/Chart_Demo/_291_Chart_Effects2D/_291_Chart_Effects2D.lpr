program _291_Chart_Effects2D;

{ Chart_Demo 291 - 2D Effect Gallery (Lazarus / FPC port).

  Self contained by design: the only file read at startup is
  _291_Chart_Effects2D_data.json in the executable folder (created on first
  run), and closing the window writes _291_Chart_Effects2D_run.log plus
  _291_Chart_Effects2D_screen.png into that same folder.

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
  _291_Chart_Effects2DForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Chart 291 Effects2D';
  Application.CreateForm(TEffects2DForm, Effects2DForm);
  Application.Run;
end.
