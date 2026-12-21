program _282_Chart_Distribution;

{ Chart_Demo 282 - Distribution and Uncertainty (Lazarus / FPC port).

  Self contained by design: the only file read at startup is
  _282_Chart_Distribution_data.json in the executable folder (created on first
  run), and closing the window writes _282_Chart_Distribution_run.log plus
  _282_Chart_Distribution_screen.png into that same folder.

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
  _282_Chart_DistributionForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Chart 282 Distribution';
  Application.CreateForm(TDistributionForm, DistributionForm);
  Application.Run;
end.
