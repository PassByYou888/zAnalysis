program _285_Chart_Dashboard;

{ Chart_Demo 285 - Eleven Small Multiples (Lazarus / FPC port).

  Self contained by design: the only file read at startup is
  _285_Chart_Dashboard_data.json in the executable folder (created on first
  run), and closing the window writes _285_Chart_Dashboard_run.log plus
  _285_Chart_Dashboard_screen.png into that same folder.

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
  _285_Chart_DashboardForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Chart 285 Dashboard';
  Application.CreateForm(TDashboardForm, DashboardForm);
  Application.Run;
end.
