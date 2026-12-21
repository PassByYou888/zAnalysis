program _292_Chart_Effects3D;

{ Chart_Demo 292 - 3D Effect Gallery (Lazarus / FPC port).

  Self contained by design: the only file read at startup is
  _292_Chart_Effects3D_data.json in the executable folder (created on first
  run), and closing the window writes _292_Chart_Effects3D_run.log plus
  _292_Chart_Effects3D_screen.png into that same folder.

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
  _292_Chart_Effects3DForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Chart 292 Effects3D';
  Application.CreateForm(TEffects3DForm, Effects3DForm);
  Application.Run;
end.
