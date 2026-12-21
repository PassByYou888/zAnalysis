program _281_Chart_Trends;

{ Chart_Demo 281 - Trends, Gaps and Stacking (Lazarus / FPC port).

  Self contained by design: the only file read at startup is
  _281_Chart_Trends_data.json in the executable folder (created on first run),
  and closing the window writes _281_Chart_Trends_run.log plus
  _281_Chart_Trends_screen.png into that same folder.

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
  _281_Chart_TrendsForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Chart 281 Trends';
  Application.CreateForm(TTrendsForm, TrendsForm);
  Application.Run;
end.
