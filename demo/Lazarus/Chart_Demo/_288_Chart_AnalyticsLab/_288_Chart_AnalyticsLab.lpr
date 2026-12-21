program _288_Chart_AnalyticsLab;

{ Chart_Demo 288 - Analytics Workbench (Lazarus / FPC port).

  Self contained by design: the only file read at startup is
  _288_Chart_AnalyticsLab_data.json in the executable folder (created on first
  run), and closing the window writes _288_Chart_AnalyticsLab_run.log plus
  _288_Chart_AnalyticsLab_screen.png into that same folder.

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
  _288_Chart_AnalyticsLabForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Chart 288 AnalyticsLab';
  Application.CreateForm(TAnalyticsLabForm, AnalyticsLabForm);
  Application.Run;
end.
