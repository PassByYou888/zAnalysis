program _280_Chart_Overview;

{ Chart_Demo 280 - Chart Capability Overview (Lazarus / FPC port).

  Self contained by design: the only file read at startup is
  _280_Chart_Overview_data.json in the executable folder (created on first
  run), and closing the window writes _280_Chart_Overview_run.log plus
  _280_Chart_Overview_screen.png into that same folder.

  Keys: T next theme, Shift+T previous theme, R raster path, H hardware path,
  S screenshot now, ESC exit.
  Command line (used by the automated suite check):
    --auto=<frames>             close after N painted frames
    --mode=raster|hardware      choose the render path
    --theme=<name>              start with a specific palette
    --no-shot                   skip the exit screenshot }

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Forms,
  ChartDemo.Host,
  _280_Chart_OverviewForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Chart 280 Overview';
  Application.CreateForm(TOverviewForm, OverviewForm);
  Application.Run;
end.
