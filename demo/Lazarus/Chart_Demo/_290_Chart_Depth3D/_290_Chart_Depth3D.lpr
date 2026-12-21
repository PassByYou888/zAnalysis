program _290_Chart_Depth3D;

{ Chart_Demo 290 - Depth 3D Chart Gallery (Lazarus / FPC port).

  Self contained by design: the only file read at startup is
  _290_Chart_Depth3D_data.json in the executable folder (created on first run),
  and closing the window writes _290_Chart_Depth3D_run.log plus
  _290_Chart_Depth3D_screen.png into that same folder.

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
  _290_Chart_Depth3DForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Chart 290 Depth3D';
  Application.CreateForm(TDepth3DForm, Depth3DForm);
  Application.Run;
end.
