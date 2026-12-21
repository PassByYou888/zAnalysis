program _289_Chart_Solid3D;

{ Chart_Demo 289 - Solid 3D Chart Gallery (Lazarus / FPC port).

  Self contained by design: the only file read at startup is
  _289_Chart_Solid3D_data.json in the executable folder (created on first run),
  and closing the window writes _289_Chart_Solid3D_run.log plus
  _289_Chart_Solid3D_screen.png into that same folder.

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
  _289_Chart_Solid3DForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Chart 289 Solid3D';
  Application.CreateForm(TSolid3DForm, Solid3DForm);
  Application.Run;
end.
